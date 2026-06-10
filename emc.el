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

(provide 'emc)
;;; emc.el ends here
