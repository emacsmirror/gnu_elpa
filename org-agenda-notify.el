;;; org-agenda-notify.el --- Yet another alert package for org -*- lexical-binding: t -*-

;; Copyright (C) 2021-2026 Free Software Foundation, Inc.

;; Maintainer: Amy Pillow <amypillow@lavache.com>
;; Author: Amy Pillow <amypillow@lavaceh.com>
;;         Stanislav Ochotnický <sochotnicky@gmail.com>
;; Version: 1.1.2
;; File: org-agenda-notify.el
;; Package-Requires: ((emacs "27.1"))
;; Keywords: tools
;; URL: https://codeberg.org/strawburster/org-agenda-notify

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see
;; <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Yet another alert package for org mode.  Synchronously checks all
;; headings for alerts to send.
;;
;; This package also has the ability to show a persistent notification
;; for clocking in and out, send a notification for daily events
;; without a specified time, and repeat notifications for old events
;; which have not been completed yet.
;;
;; Enable it with "M-x org-agenda-notify-mode" or by adding
;;
;;     (org-agenda-notify-mode)
;;
;; To your init file.
;;
;; If you are using termux, to allow notification clicks to launch
;; Emacs, add `allow-external-apps' to ~/.termux/termux.properties:
;;
;;     allow-external-apps = true
;;
;; (you may have to create the file and/or directory)
;;
;; Then install and configure the Termux:API addon package, and
;; install termux-api from the pkg manager:
;;
;;     pkg install termux-api

;;;; SUMMARY

;; Customize the "org-agenda-notify" group in order to see all
;; available options.  By default, you will be notified for all
;; scheduled headings (`org-agenda-notify-include-scheduled') and
;; headings with a deadline (`org-agenda-notify-include-deadline')
;; within your agenda files.  If a heading only includes the date, you
;; will be notified at 09:00 on that date
;; (`org-agenda-notify-daily-alert').  If you don't mark a heading as
;; done, you will be repeatedly notified every 30 minutes after the
;; heading was due (`org-agenda-notify-overdue-alerts').

;;;; DATE and TIME SPECIFICATION

;; The time and date can be specified together in either a `SCHEDULED'
;; or `DEADLINE' cookie:
;;
;;     * Some event
;;       SCHEDULED: <2022-09-08 Thu 15:00>
;;     * Some deadline
;;       DEADLINE: <2022-09-08 Thu 08:30>
;;
;; If a date is given without a time, the alert will be sent according
;; to `org-agenda-notify-daily-alert' or the "ALERT_TIME" property of
;; a heading, which is 09:00 by default.  For example:
;;
;;     * TODO Something due on Wednesday
;;       DEADLINE: <2022-09-07 Wed>
;;
;; Will be alerted once a day from Sep 7 onward at 9am until it is
;; marked `DONE'.
;;
;; `SCHEDULED' and `DEADLINE' headings can also use the diary format
;; to specify which days they should be alerted:
;;
;;    * Diary sexp alert
;;      SCHEDULED: <%%(diary-cyclic 7 9 7 2022)>
;;
;; In this case the heading will be alerted every Wednesday from Sep 7
;; onward.  Note that overdue alerts cannot occur for diary headings,
;; so marking an diary heading as `DONE' will prevent all future
;; alerts.
;;
;; The time can also be specified plainly in the heading itself.  For
;; example:
;;
;;    * TODO Dentist at 3pm with Dr.  Gates
;;      SCHEDULED: <2022-09-07 Wed>
;;
;; Will be alerted at 15:00 on Sep 7.
;;
;; You can turn off plain style time specifications, in which case the
;; entry will be treated as a daily alert, by setting
;; `org-agenda-search-headline-for-time' to nil.
;;
;; Plain style time specifications are useful for diary-style
;; headings.  For a complete example, consider a workout schedule from
;; 7:30am-8am everyday consisting of walking on Mondays, Wednesdays,
;; and Fridays, stretching on Tuesdays Thursdays and Saturdays, and a
;; core workout on Sundays.
;;
;;     * Go for a walk 7:30am-8am
;;       SCHEDULED: <%%(or (diary-cyclic 7 9 5 2022) (diary-cyclic 7 9 7 2022) (diary-cyclic 7 9 9 2022)>
;;
;;     * Stretch 7:30am-8am
;;       SCHEDULED: <%%(or (diary-cyclic 7 9 6 2022) (diary-cyclic 7 9 8 2022) (diary-cyclic 7 9 10 2022)>
;;
;;     * Core workout 7:30am-8am
;;       SCHEDULED: <%%(diary-cyclic 7 9 4 2022)>
;;
;; Every day you will be alerted at 7:30am (depending on
;; `org-agenda-notify-alert-before' or "ALERT_BEFORE") with the type
;; of workout to do that day.

;;;; * AS a BACKGROUND PROCESS *

;; Look at the file `org-agenda-notify-script' for a demonstration of
;; how to run `org-agenda-notify' in a separate Emacs instance.  For
;; example, to run your script as a user systemd service, create a
;; service file at `~/.config/systemd/user/org-agenda-notify.service':
;;
;;     [Unit]
;;     Description=Org Agenda Notify
;;
;;     [Service]
;;     ExecStart=<abolute path to org-agenda-notify script>
;;     Restart=on-failure
;;
;;     [Install]
;;     WantedBy=default.target
;;
;; Launch this service with the commands:
;;
;;     systemctl --user enable --now org-agenda-notify
;;

;;; Code:

;;;; Requirements

(require 'org)
(require 'notifications)
(require 'server)
(require 'subr-x)
(require 'org-element)
(require 'org-clock)
(require 'org-agenda)
(require 'diary-lib)

;;;; Options

(defgroup org-agenda-notify nil
  "Customization options for org-agenda-notify."
  :group 'applications)

(defcustom org-agenda-notify-daemon-idle-time 5
  "Seconds of idle time to wait for before checking for alerts.
If nil, don't wait for idle time."
  :type '(choice (const :tag "Off" nil)
                 (integer :tag "Seconds")))

(defcustom org-agenda-notify-include-scheduled t
  "Include SCHEDULED headings."
  :type 'boolean)

(defcustom org-agenda-notify-include-deadline t
  "Include headings with a DEADLINE."
  :type 'boolean)

(defcustom org-agenda-notify-alert-title "Agenda"
  "Title for each alert.
Can also be set with the ALERT_TITLE property on a heading to
override this value."
  :type 'string)

(defcustom org-agenda-notify-alert-severity nil
  "Alert severity to use.
This can also be set with the ALERT_SEVERITY property on a heading to
override this value.  The defualt is `normal'.  The meaning of the value
will depend on the notification daemon.  On Linux, `low' and `normal'
will disappear after some time while `critical' will not.  On Termux for
Android, all notifications will not dissapear and `low' will not make a
sound while `normal' and `critical' will."
  :type '(choice (const :tag "default" nil)
                 (const critical)
                 (const normal)
                 (const low)))

(defcustom org-agenda-notify-alert-timeout -1
  "Alert timeout to use.

Default -1 lets the notification daemon decide how long to keep
the notification shown.  Special value 0 means no timeout and the
notification daemon will not dismiss the alert automatically.
Higher values are milliseconds until alerts are dismissed
automatically.

This can also be set with the ALERT_TIMEOUT property on a heading
to override this value."
  :type '(choice (const :tag "default" -1)
                 (const :tag "no timeout" 0)
                 (integer :tag "milliseconds")))

(defcustom org-agenda-notify-alert-before 0
  "Alert headings this many minutes before due time.

If it is a number, alert this many minutes before (or after for negative
values) either the SCHEDULED or DEADLINE time.  This does not affect
`org-agenda-notify-daily-alert' or ALERT_TIME property.

If it is a list, send an alert for each element that many minutes
before the SCHEDULED or DEADLINE time.

If nil, don't alert for any headlines.

Can also be set with the ALERT_BEFORE property on a heading to
override this value."
  :type '(choice (const :tag "Off" nil)
                 (integer :tag "Once" 0)
                 (repeat :tag "Multiple" (integer :tag "minutes"))))

(defcustom org-agenda-notify-daily-alert 9
  "If non-nil, alert headings without time at this time.
If nil, exclude headings without the time specified.

If it is a number (0-23), alert at the top of that hour.  If it
is a list, the first number is the hour (0-23) and the second
number is the minutes (0-59).

Can also be set with the ALERT_TIME property on a
heading to override this value like

* Alert at 2:30 PM
  SCHEDULED: <2021-10-22 Fri>
  :PROPERTIES:
  :ALERT_TIME: 14 30
  :END:"
  :type '(choice (const :tag "Off" nil)
                 (integer :tag "Hour")
                 (list (integer :tag "Hour" 9) (integer :tag "Minute" 0))))

(defcustom org-agenda-notify-todo-only nil
  "Only alert headings in a `todo' state."
  :type 'boolean)

(defcustom org-agenda-notify-todo-keywords-only nil
  "Only alert headings with the following `todo' keywords."
  :type '(repeat string)
  :group 'org-agenda-notify)

(defcustom org-agenda-notify-exclude-done t
  "Exclude headings in a `done' state."
  :type 'boolean)

(defcustom org-agenda-notify-overdue-alerts 30
  "If non-nil, alert overdue as specified here.

Requires `org-agenda-notify-exclude-done' to be non-nil.

If this is a number, it is the interval at which to resend an
alert after the heading is due but not in a `done' state.

If this is a list, each element represents an alert that will be
sent that many minutes after the heading is due.

Can also be set with the ALERT_OVERDUE property on the heading
to override this value."
  :type '(choice (const :tag "Off" nil)
                 (natnum :tag "Interval")
                 (repeat :tag "List" (natnum :tag "Minutes"))))

(defcustom org-agenda-notify-include-tags nil
  "Include headings with these tags.

Requires `org-agenda-notify-todo-only' to be non-nil.

List of tags to include on top of any headings in a `todo' state."
  :type '(choice (const :tag "Off" nil)
                 (repeat :tag "Tags" (string :tag "tag"))))

(defcustom org-agenda-notify-exclude-tags nil
  "List of tags to exclude."
  :type '(choice (const :tag "Off" nil)
                 (repeat :tag "Tags" (string :tag "tag"))))

(defcustom org-agenda-notify-only-tags nil
  "If non-nil, only include headings with a tag in this list."
  :type '(choice (const :tag "Off" nil)
                 (repeat :tag "Tags" (string :tag "tag"))))

(defcustom org-agenda-notify-persistent-clock nil
  "If non-nil, show a persistent notification while clocked in.
Respects `org-agenda-notify-todo-only',
`org-agenda-notify-exclude-done', `org-agenda-notify-exclude-tags' and
`org-agenda-notify-only-tags'."
  :type 'boolean)

(defcustom org-agenda-notify-max-actions 3
  "Maximum number of additional actions to display below a notification.

Each action will be mapped to a Org todo keyword that a headline can be
changed to.

The `org-done-keywords' actions are displayed first, followed by any
other todo keywords as space allows."
  :type 'natnum)

(defcustom org-agenda-notify-save-buffer t
  "If non-nil, save any buffers changed by a notification action."
  :type 'boolean)

;;;; Variables

(defvar org-agenda-notify-daemon-timer nil "Current timer for org-agenda-notify.")

(defconst org-agenda-notify-persistent-alert-id 599095367
  "The notification id for a persistent alert.

This value should stay constant and is used to control persistent
notifications.  Changing it will have no effect unless the id conflicts
with another notification.")

;;;; org-agenda-notify mode

;;;###autoload
(define-minor-mode org-agenda-notify-mode
  "Toggles sending alert notifications for org mode events."
  :global t
  :lighter " agenda-notify"
  (if org-agenda-notify-mode
      (progn
        (org-agenda-notify-daemon-start)
        (when org-agenda-notify-persistent-clock
          (add-hook 'org-clock-in-hook #'org-agenda-notify--clock-in)
          (add-hook 'org-clock-out-hook #'org-agenda-notify--clock-out)
          (if org-clock-current-task (org-agenda-notify--clock-in))))
    (org-agenda-notify-daemon-cancel)
    (remove-hook 'org-clock-in-hook #'org-agenda-notify--clock-in)
    (remove-hook 'org-clock-out-hook #'org-agenda-notify--clock-out)))

;;;; Commands

(defun org-agenda-notify-daemon-start (&optional timestamp)
  "Check all headings for alerts and set timer.

If TIMESTAMP is nil, will use the current time.  Will send all alerts
now and call this function again at the start of the next minute.  If
`org-agenda-notify-daemon-idle-time' is non-nil, wait until idle for
`org-agenda-notify-daemon-idle-time' seconds before checking."
  (interactive)
  (org-agenda-notify-check timestamp)
  (if org-agenda-notify-daemon-timer (cancel-timer org-agenda-notify-daemon-timer))
  (setq org-agenda-notify-daemon-timer
        (run-with-timer
         (- 60 (string-to-number (format-time-string "%S")))
         nil
         (lambda ()
           (if org-agenda-notify-daemon-idle-time
               (setq org-agenda-notify-daemon-timer
                     (run-with-idle-timer org-agenda-notify-daemon-idle-time
                                          nil
                                          #'org-agenda-notify-daemon-start
                                          (org-timestamp-from-time nil t)))
             (setq org-agenda-notify-daemon-timer nil)
             (org-agenda-notify-daemon-start))))))

(defun org-agenda-notify-daemon-cancel ()
  "Cancel the org-agenda-notify daemon if it is running."
  (interactive)
  (if org-agenda-notify-daemon-timer
      (setq org-agenda-notify-daemon-timer
            (cancel-timer org-agenda-notify-daemon-timer))))

(defun org-agenda-notify-check (&optional timestamp)
  "Send any alerts that should be sent for current minute.
Uses minute from TIMESTAMP if non-nil."
  (interactive)
  (unless timestamp
    (setq timestamp (org-timestamp-from-time nil t)))
  (org-map-entries
   (lambda ()
     (let ((heading (org-element-at-point)))
       (when (org-agenda-notify--should-alert heading timestamp)
         (org-agenda-notify--alert heading :marker (point-marker)))))
   nil 'agenda))

;;;; Utility expressions

(defun org-agenda-notify--check-heading (heading)
  "Determine if any alerts should be sent for HEADING."
  (let ((todo-type (org-element-property :todo-type heading))
        (tags (org-element-property :tags heading)))
    (not (or (and (stringp (org-element-property :title heading))
                  (string-empty-p (org-element-property :title heading)))
             (and org-agenda-notify-todo-only (and (not (eq 'todo todo-type))
                                          (not (seq-intersection org-agenda-notify-include-tags tags))))
             (and org-agenda-notify-todo-keywords-only
                  (not (seq-contains-p
                        org-agenda-notify-todo-keywords-only
                        (substring-no-properties (org-element-property :todo-keyword heading)))))
             (and org-agenda-notify-exclude-done (eq 'done todo-type))
             (seq-intersection org-agenda-notify-exclude-tags tags)
             (and org-agenda-notify-only-tags (not (seq-intersection org-agenda-notify-only-tags tags)))))))

(defun org-agenda-notify--should-alert (heading timestamp)
  "Check if HEADING should be alerted at the minute from TIMESTAMP."
  (let ((scheduled (org-element-property :scheduled heading))
        (deadline (org-element-property :deadline heading))
        due-dates)
    (when (org-agenda-notify--check-heading heading)
      (when (and org-agenda-notify-include-scheduled scheduled) (push scheduled due-dates))
      (when (and org-agenda-notify-include-deadline deadline) (push deadline due-dates))
      (catch 'should-alert
        (dolist (due due-dates)
          (org-agenda-notify--normalize-due heading due timestamp)
          (if (org-element-property :hour-start due)
              (let ((minutes-after (floor (float-time
                                           (time-subtract (org-timestamp-to-time timestamp)
                                                          (org-timestamp-to-time due)))
                                          60)))
                (if (or (member minutes-after (org-agenda-notify--get-alerts heading))
                        (and (> minutes-after 0)
                             org-agenda-notify-exclude-done
                             (not (eq 'diary (org-element-property :type due)))
                             (if-let* ((overdue-interval (org-agenda-notify--overdue-interval heading)))
                                 (= 0 (% minutes-after overdue-interval)))))
                    (throw 'should-alert t)))
            (if-let* ((daily-alert (org-agenda-notify--daily-alert heading)))
                (and (= (car daily-alert) (org-element-property :hour-start timestamp))
                     (= (cadr daily-alert) (org-element-property :minute-start timestamp))
                     (>= (org-element-property :year-start timestamp) (org-element-property :year-start due))
                     (>= (org-element-property :month-start timestamp) (org-element-property :month-start due))
                     (>= (org-element-property :day-start timestamp) (org-element-property :day-start due))
                     (throw 'should-alert t)))))))))

(defun org-agenda-notify--alert (heading &rest params)
  "Send alert for HEADING.
Various PARAMS can be set:

 :marker     Open marker when clicking on notification.
 :persistent Persist notification until dismissed or replaced.
 :replace    Replace the persistent notification if it exists.
 :title      Set the title explicitly."
  (if (string-suffix-p "Android" (string-trim (shell-command-to-string "uname -a")))
      (apply #'org-agenda-notify--alert-termux heading params)
    (apply #'org-agenda-notify--alert-dbus heading params)))

(defun org-agenda-notify--alert-dbus (heading &rest params)
  "Use the built in `notifications' package to send an alert for HEADING.
PARAMS are described in `org-agenda-notify--alert'."
  (let ((persistent (plist-get params :persistent)))
    (notifications-notify
     :title (or (plist-get params :title) (org-agenda-notify--alert-title heading))
     :body (org-agenda-notify--heading-title heading)
     :urgency (org-agenda-notify--severity heading)
     :actions `("default" "Open"
                ,@(when-let* ((state (org-get-todo-state))
                              ((member state org-not-done-keywords)))
                    (mapcan
                     (lambda (key)
                       (list key (concat "Mark " key)))
                     (seq-take
                      (append org-done-keywords
                              (remove state org-not-done-keywords))
                      org-agenda-notify-max-actions))))
     :on-action (lambda (id key)
                  (notifications-close-notification id)
                  (if-let*
                   ((marker (plist-get params :marker))
                    (buffer (marker-buffer marker))
                    ((or (and (buffer-live-p buffer)
                              (switch-to-buffer buffer))
                         (and (buffer-file-name buffer)
                              (find-file (buffer-file-name buffer))))))
                   (progn
                     (goto-char (marker-position marker))
                     (org-reveal)
                     (when (member key org-todo-keywords-1)
                       (org-todo key)
                       (when org-agenda-notify-save-buffer
                         (save-buffer)))
                     (when (or (and
                                (member key org-not-done-keywords)
                                (or (null org-agenda-notify-todo-keywords-only)
                                    (member key org-agenda-notify-todo-keywords-only)))
                               persistent)
                       (run-with-timer
                        0 nil
                        (lambda () (apply #'org-agenda-notify--alert-dbus heading params)))))
                   (notifications-notify
                    :title "Org agenda-notify - Error!"
                    :body (concat "Could not open the heading: "
                                  (org-agenda-notify--heading-title heading))
                    :urgency 'critical)))
     :timeout (if persistent 0 (org-agenda-notify--timeout heading))
     :replaces-id (if (or persistent (plist-get params :replace))
                      org-agenda-notify-persistent-alert-id))))

(defun org-agenda-notify--alert-termux (heading &rest params)
  "Use the `termux-notification' command to send an alert for HEADING.
PARAMS are described in `org-agenda-notify--alert'."
  (let* ((persistent (plist-get params :persistent))
         (id (number-to-string
              (if (or persistent (plist-get params :replace))
                  org-agenda-notify-persistent-alert-id
                (random (ash 1 31))))))
    (apply #'start-process "termux-notification" nil
           "termux-notification"
           "--group" "org-agenda-notify"
           "--title" (or (plist-get params :title)
                         (org-agenda-notify--alert-title heading))
           "--content" (org-agenda-notify--heading-title heading)
           (append
            (and persistent '("--ongoing"))
            (list "--id" id)
            (when-let* ((priority (org-agenda-notify--severity heading)))
              (cond
               ((string= priority "critical") '("--priority" "max"))
               ((string= priority "normal") '("--priority" "default"))
               ((string= priority "low") '("--priority" "low"))
               (t '("--priority" "high"))))
            (when-let*
                ((marker (plist-get params :marker))
                 (file (buffer-file-name (marker-buffer marker)))
                 (pos (marker-position marker))
                 (termux-action
                  `(lambda (&optional key)
                     (concat
                      ,(concat
                        "am startservice "
                        "-a com.termux.RUN_COMMAND "
                        "-e com.termux.RUN_COMMAND_PATH "
                        (if (server-running-p)
                            (executable-find "emacsclient")
                          (expand-file-name invocation-name invocation-directory))
                        " --esa com.termux.RUN_COMMAND_ARGUMENTS "
                        (when (server-running-p)
                          (concat (if (> (length (frame-list)) 1)
                                      "--no-wait,"
                                    "--tty,")
                                  "--socket-name," (expand-file-name "server" server-socket-dir) ","))
                        "--eval,'(org-agenda-notify--termux-notification-click "
                        id
                        " \"" file "\" "
                        (number-to-string pos))
                      (if (member key org-todo-keywords-1)
                          (concat " \"" key "\"")
                        " nil")
                      ,(if persistent " t" " nil")
                      ")' com.termux/.app.RunCommandService"))))
              `("--action" ,(funcall termux-action)
                ,@(let ((i 0))
                    (mapcan
                     (lambda (key)
                       (cl-incf i)
                       (list (format "--button%d" i) (concat "Mark " key)
                             (format "--button%d-action" i)
                             (funcall termux-action key)))
                     (when-let* ((state (org-element-property :todo-keyword heading))
                                 ((member state org-not-done-keywords)))
                       (seq-take
                        (append
                         org-done-keywords
                         (remove state org-not-done-keywords))
                        (max 3 org-agenda-notify-max-actions)))))))))))

(defun org-agenda-notify--termux-notification-click (id file pos keyword renotify)
  "Respond to notification ID click.

Open FILE at POS.  If KEYWORD is an org todo keyword, mark the heading
as KEYWORD.  If in a `done' state, or if RENOTIFY is nil, remove the
notification."
  (find-file file)
  (goto-char pos)
  (if (not (member keyword org-todo-keywords-1))
      (org-reveal)
    (org-todo keyword)
    (when org-agenda-notify-save-buffer
      (save-buffer))
    (when (> (length (frame-list)) 1)
      (delete-frame)))
  (when (and (not renotify)
             (or (member keyword org-done-keywords)
                 (and org-agenda-notify-todo-keywords-only
                      (not (member keyword org-agenda-notify-todo-keywords-only)))))
    (call-process "termux-notification-remove"
                  nil nil nil
                  (number-to-string id))))

(defun org-agenda-notify--get-alerts (heading)
  "Get all alerts relative to the due time for HEADING."
  (append
   (if-let* ((alert-before (org-element-property :ALERT_BEFORE heading)))
       (if (not (string= "nil" alert-before))
           (mapcar
            (lambda (a) (- (string-to-number a)))
            (split-string alert-before)))
     (if org-agenda-notify-alert-before
         (if (listp org-agenda-notify-alert-before)
             (mapcar #'- org-agenda-notify-alert-before)
           (list (- org-agenda-notify-alert-before)))))
   (if-let* ((overdue-alerts (org-element-property :ALERT_OVERDUE heading)))
       (if (and (not (string= "nil" overdue-alerts))
                (> (length (split-string overdue-alerts)) 1))
           (mapcar #'string-to-number (split-string overdue-alerts)))
     (if (and org-agenda-notify-overdue-alerts (listp org-agenda-notify-overdue-alerts))
         org-agenda-notify-overdue-alerts))))

(defun org-agenda-notify--normalize-due (heading due ts)
  "Normalize timestamp DUE according to HEADING and current time TS.

If DUE is a diary sexp, and DUE occurs on the day of TS, set the
month-start, day-start, and year-start properties of DUE to TS.

If HEADING includes a plain timestamp, set the hour-start and
minute-start properties of DUE accordingly."
  (when (not (org-element-property :hour-start due))
    (if (eq 'diary (org-element-property :type due))
        (let ((diary-sexp (and (string-match "<%%\\(([^>\n]+)\\)>"
                                             (org-element-property :raw-value due))
                               (match-string 1 (org-element-property :raw-value due)))))
          (when (diary-sexp-entry diary-sexp
                                  ""
                                  (list
                                   (org-element-property :month-start ts)
                                   (org-element-property :day-start ts)
                                   (org-element-property :year-start ts)))
            (org-element-put-property due :month-start
                                      (org-element-property :month-start ts))
            (org-element-put-property due :day-start
                                      (org-element-property :day-start ts))
            (org-element-put-property due :year-start
                                      (org-element-property :year-start ts)))))
    (when-let* ((txt (org-element-property :raw-value heading))
                (time (and org-agenda-search-headline-for-time
                           (string-match org-plain-time-of-day-regexp txt)
                           (org-get-time-of-day (match-string 1 txt)))))
      (org-element-put-property due :minute-start (% time 100))
      (org-element-put-property due :hour-start (/ time 100)))))

(defun org-agenda-notify--clock-in ()
  "Send persistent notification for clocking in."
  (let ((marker (car org-clock-history)))
    (save-window-excursion
      (with-current-buffer (marker-buffer marker)
        (save-excursion
          (goto-char (marker-position marker))
          (let ((heading (org-element-at-point)))
            (if (org-agenda-notify--check-heading heading)
                (org-agenda-notify--alert heading
                                 :title "Clocked in"
                                 :marker marker
                                 :persistent t))))))))

(defun org-agenda-notify--clock-out ()
  "Send notification for clocking out."
  (let ((marker (car org-clock-history)))
    (save-window-excursion
      (with-current-buffer (marker-buffer marker)
        (save-excursion
          (goto-char (marker-position marker))
          (let ((heading (org-element-at-point)))
            (if (org-agenda-notify--check-heading heading)
                (org-agenda-notify--alert heading
                                 :title "Clocked out"
                                 :marker marker
                                 :replace t))))))))

(defun org-agenda-notify--severity (heading)
  "Get the severity of alerts for HEADING."
  (if-let* ((prop (org-element-property :ALERT_SEVERITY heading)))
      (intern prop)
    org-agenda-notify-alert-severity))

(defun org-agenda-notify--timeout (heading)
  "Get the timeout of alerts for HEADING."
  (if-let* ((prop (org-element-property :ALERT_TIMEOUT heading)))
      (string-to-number prop)
    org-agenda-notify-alert-timeout))

(defun org-agenda-notify--alert-title (heading)
  "Get the alert title for HEADING."
  (or (org-element-property :ALERT_TITLE heading) org-agenda-notify-alert-title))

(defun org-agenda-notify--heading-title (heading)
  "Strip links from the title of HEADING."
  (with-temp-buffer
    (let ((title (org-element-property :title heading)))
      (when (listp title)
        (setq title (if (stringp (car title))
			                  (car title)
		                  (caddar title))))
      (insert (substring-no-properties title)))
    (goto-char (point-min))
    (while (re-search-forward org-link-bracket-re nil t)
      (let ((desc (match-string-no-properties 2)))
        (replace-match desc)))
    (buffer-string)))

(defun org-agenda-notify--overdue-interval (heading)
  "Get the overdue alert interval for HEADING, if enabled."
  (if-let* ((prop (org-element-property :ALERT_OVERDUE heading)))
      (when (and (not (string= "nil" prop))
		             (= 1 (length (split-string prop))))
        (string-to-number prop))
    (when (numberp org-agenda-notify-overdue-alerts)
      org-agenda-notify-overdue-alerts)))

(defun org-agenda-notify--daily-alert (heading)
  "Get the daily alert time for HEADING, if enabled."
  (if-let* ((prop (org-element-property :ALERT_TIME heading)))
      (unless (string= "nil" prop)
        (if (= 1 (length (split-string prop)))
            (list (string-to-number prop) 0)
          (mapcar #'string-to-number (split-string prop))))
    (if (numberp org-agenda-notify-daily-alert)
        (list org-agenda-notify-daily-alert 0)
      org-agenda-notify-daily-alert)))

(provide 'org-agenda-notify)

;;; org-agenda-notify.el ends here
