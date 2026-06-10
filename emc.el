;;; emc.el --- Tools to help focus on tasks and measure distraction time  -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2026  Marcin Borkowski

;; Author: Marcin Borkowski <mbork@mbork.pl>
;; Keywords: convenience

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; "Every Minute Counts": a global minor mode that gathers statistics about
;; the workday by hooking into Org mode clocking.  State is kept in
;; `emc-stretches', a chronological list of "stretches" (clock or break
;; intervals).  See CLAUDE.md for the data model.

;;; Code:

;;* Setup
(require 'cl-lib)
(require 'org-clock)

;;* Customization
(defgroup emc nil
  "Every Minute Counts: focus and distraction-time tracking."
  :group 'convenience
  :prefix "emc-")

(defcustom emc-categories
  `((work :goal 360 :efficiency 0.8 :character ?#)
    (exercise :goal 6 :character ?x)
    (eating :character ?+)
    (bathroom :character ?-)
    (unclassified :character ??)
    (break :character ?\s)
    (nil :character ?.))
  "A list of categories.
Each element's car is a category symbol, and cdr is a plist with
the following keys:
:goal - daily goal (minutes), optional,
:efficiency - target daily efficiency (as a fraction), optional,
:character - character to use in charts.
Must contain an `unclassified' entry (for unclassified but clocked time),
a `break' entry (for breaks) and a `nil' entry (for unclocked time)."
  :type 'sexp
  :group 'emc)

(defcustom emc-usual-work-end-time (* 60 16)
  "Time you usually finish work, in minutes after midnight."
  :type 'integer
  :group 'emc)

;;* Utilities
(defun time-to-unix (&optional time)
  "Return a proper (integer) time since the epoch."
  (floor (float-time time)))

(defun time-to-iso (&optional time)
  "Convert TIME to ISO-8601 string."
  (format-time-string "%FT%T" time))

(defalias 'iso-to-time 'parse-iso8601-time-string)

(defun iso-to-unix (time-string)
  "Convert an ISO 8601 time string to Unix time."
  (time-to-unix (iso-to-time time-string)))

(defun unix-to-iso (unix-time)
  "Convert Unix time to ISO 8601 time."
  (format-time-string "%FT%T" (seconds-to-time unix-time)))

(defun unix-to-minutes (unix-time)
  "Convert Unix time to minutes since the epoch."
  (floor unix-time 60))

(defun unix-to-time (unix-time)
  "Convert Unix time to Emacs time object."
  (seconds-to-time unix-time))

(defun unix-to-hour-and-minute (unix-time)
  "Get the hour and minute from UNIX-TIME.
Return them as a cons."
  (let ((time (decode-time unix-time)))
    (cons (decoded-time-hour time)
          (decoded-time-minute time))))

(defun emc--floor-to-minute (unix-time)
  "Floor UNIX-TIME (seconds since the epoch) down to a whole minute."
  (* 60 (floor unix-time 60)))

(defun emc--time-to-minute-unix (&optional time)
  "Return TIME (default now) as Unix seconds floored to the whole minute."
  (emc--floor-to-minute (float-time time)))

(defun emc--now ()
  "Return the current time as Unix seconds floored to the whole minute."
  (emc--time-to-minute-unix))

(defun emc-format-seconds (seconds)
  "Format SECONDS in a human-friendly way."
  (if (< seconds 3600)
      (format "%dmin" (/ seconds 60))
    (let ((h (/ seconds 3600))
          (min (/ (mod seconds 3600) 60)))
      (if (zerop min)
          (format "%dh" h)
        (format "%dh %dmin" h min)))))

(defun emc-format-percent (number total)
  "Format (/ NUMBER TOTAL) as a percentage, handling edge cases.
Round down to the nearest integer."
  (format "%d%%"
          (if (zerop total) 0
            (/ (* 100 number) total))))

(defun emc-notify (summary &optional body)
  "Show the user a notification with SUMMARY and BODY using notify-send."
  (call-process "notify-send" nil nil nil
                "-a" "Every Minute Counts"
                (format "%s" summary) (format "%s" (or body ""))))

;;* Data model
(defvar emc-stretches nil
  "Today's activity as a chronological list of stretches.
Each stretch is a vector [TYPE CATEGORY START END]:
TYPE is `:clock' or `:break'; CATEGORY is a category symbol (for
`:clock') or nil (for `:break'); START and END are Unix seconds floored
to the whole minute, END being nil while the stretch is in progress.
Only the last stretch may be unfinished.  New stretches are appended at
the end; finishing one edits the last stretch's END.")

;;** Accessors and constructor
(defsubst emc--stretch-type (stretch)
  "The type (`:clock' or `:break') of STRETCH."
  (aref stretch 0))

(defsubst emc--stretch-category (stretch)
  "The category symbol of STRETCH (nil for breaks)."
  (aref stretch 1))

(defsubst emc--stretch-start (stretch)
  "The start time of STRETCH (Unix seconds)."
  (aref stretch 2))

(defsubst emc--stretch-end (stretch)
  "The end time of STRETCH (Unix seconds), or nil if in progress."
  (aref stretch 3))

(defun emc--make-stretch (type category start end)
  "Make a stretch with TYPE, CATEGORY, START and END."
  (vector type category start end))

(defun emc--last-stretch ()
  "Return the most recent stretch, or nil if there is none."
  (car (last emc-stretches)))

;;** Modifying the stretch list (destructive, autosaving)
(defun emc--nappend-stretch (stretch)
  "Append STRETCH at the end of `emc-stretches' and save."
  (setq emc-stretches (append emc-stretches (list stretch)))
  (emc-save-current-data))

(defun emc--nremove-last-stretch ()
  "Remove the last stretch from `emc-stretches' and save."
  (setq emc-stretches (butlast emc-stretches))
  (emc-save-current-data))

(defun emc--nfinish-last-stretch (end)
  "Set the END of the last stretch and save."
  (let ((stretch (emc--last-stretch)))
    (when stretch
      (aset stretch 3 end)
      (emc-save-current-data))))

;;* Minor mode
(define-minor-mode emc-mode
  "Toggle a global mode for gathering stats about the workday."
  :init-value nil
  :global t
  :lighter " ⏲"
  (if emc-mode
      (progn
        (setq emc-stretches ())
        (emc--add-hooks))
    (when (org-clocking-p)
      (org-clock-out))
    (emc--remove-hooks)
    (emc-stop-idle-timer)
    (let ((last-stretch (emc--last-stretch)))
      (when (and last-stretch (null (emc--stretch-end last-stretch)))
        (emc--nfinish-last-stretch (emc--now))))
    (emc-save-current-data)
    (copy-file (expand-file-name emc-current-data-file emc-directory)
               (expand-file-name (format emc-historical-data-file (time-to-iso))
                                 emc-directory)
               t)))

;;* Org integration
(defun emc--add-hooks ()
  "Set up Org mode clocking hooks for EMC."
  (add-hook 'org-clock-in-hook #'emc-start-clock)
  (add-hook 'org-clock-cancel-hook #'emc-cancel-clock)
  (add-hook 'org-clock-out-hook #'emc-stop-clock))

(defun emc--remove-hooks ()
  "Remove Org mode clocking hooks for EMC."
  (remove-hook 'org-clock-in-hook #'emc-start-clock)
  (remove-hook 'org-clock-cancel-hook #'emc-cancel-clock)
  (remove-hook 'org-clock-out-hook #'emc-stop-clock))

(defun emc--get-category ()
  "Get the category of the Org element at point."
  (intern (or (org-entry-get (point) "emc_category" t)
              "unclassified")))

(defun emc-start-clock ()
  "Start a clock stretch.  Called from `org-clock-in-hook'."
  (emc--nappend-stretch
   (emc--make-stretch :clock
                      (emc--get-category)
                      (emc--time-to-minute-unix org-clock-start-time)
                      nil))
  (emc-stop-idle-timer))

(defun emc-cancel-clock ()
  "Remove the just-started clock stretch.  Called from `org-clock-cancel-hook'."
  (emc--nremove-last-stretch)
  (emc-start-idle-timer))

(defun emc-stop-clock ()
  "Finish the current clock stretch.  Called from `org-clock-out-hook'.
If the clock-out is in the same minute as the clock-in, drop the stretch."
  (let ((clock-out-time (emc--time-to-minute-unix org-clock-out-time))
        (last-stretch (emc--last-stretch)))
    (if (and last-stretch
             (= (emc--stretch-start last-stretch) clock-out-time))
        (emc--nremove-last-stretch)
      (emc--nfinish-last-stretch clock-out-time)))
  (emc-start-idle-timer))

(defun emc-break-start ()
  "Start a break."
  (interactive)
  (when (org-clocking-p)
    (org-clock-out))
  (emc--nappend-stretch (emc--make-stretch :break nil (emc--now) nil))
  (emc-stop-idle-timer)
  (emc--remove-hooks)
  (message "Break started."))

(defun emc-break-stop ()
  "Stop a break."
  (interactive)
  (when (org-clocking-p)
    (org-clock-out))
  (emc--nfinish-last-stretch (emc--now))
  (emc-start-idle-timer)
  (emc--add-hooks)
  (message "Break stopped."))

;;* Idle timer
(defcustom emc-allowed-idle-time (* 60 2)
  "Time (in seconds) the user is allowed to have nothing clocked.
When the user is idle longer, a notification is displayed periodically."
  :type 'integer
  :group 'emc)

(defvar emc-idle-user-timer nil
  "Timer used to show notifications about the user being idle.")

(defun emc-start-idle-timer ()
  "Start the idle timer."
  (setq emc-idle-user-timer
        (run-with-timer emc-allowed-idle-time 60 #'emc-check-for-idle-user)))

(defun emc-stop-idle-timer ()
  "Stop the idle timer."
  (when (timerp emc-idle-user-timer)
    (cancel-timer emc-idle-user-timer)))

(defun emc-check-for-idle-user ()
  "Check if nothing is clocked and notify the user if needed."
  (let ((emc-idle-time (- (time-to-seconds)
                          (time-to-seconds org-clock-out-time))))
    (emc-notify
     "Get back to work!"
     (format "You have had no active clock for %d minutes!"
             (/ emc-idle-time 60)))))

(provide 'emc)
;;; emc.el ends here
