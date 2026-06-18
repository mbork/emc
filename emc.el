;;; emc.el --- Focus on tasks and measure distraction time  -*- lexical-binding: t; -*-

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
(require 'parse-time)                   ; for `parse-iso8601-time-string'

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
    (break :character ?_ :stats-omit t)
    (unclocked :character ?.))
  "A list of categories.
Each element's car is a category symbol, and cdr is a plist with
the following keys:
:goal - daily goal (minutes), optional,
:efficiency - target daily efficiency (as a fraction), optional,
:character - character to use in charts,
:stats-omit - if non-nil, omit this category's row from the stats listing
  (it is summarized on its own line instead).
Must contain an `unclassified' entry (for unclassified but clocked time),
a `break' entry (for breaks) and an `unclocked' entry (for unclocked time)."
  :type 'sexp
  :group 'emc)

(defconst emc--required-categories '(unclassified break unclocked)
  "Categories `emc-categories' must contain for EMC to report correctly.")

(defun emc--missing-categories ()
  "Return the `emc--required-categories' that are absent from `emc-categories'."
  (cl-remove-if (lambda (category) (assq category emc-categories))
                emc--required-categories))

(defcustom emc-usual-work-end-time (* 60 16)
  "Time you usually finish work, in minutes after midnight."
  :type 'integer
  :group 'emc)

(defcustom emc-directory
  (locate-user-emacs-file "emc/")
  "The directory to save EMC data to."
  :type 'directory
  :group 'emc)

(defcustom emc-current-data-file "emc-current.el"
  "The name of the file with the current data.
This is useful for debugging and recovering from Emacs crashes."
  :type 'string
  :group 'emc)

(defcustom emc-historical-data-file "emc-history-%s.el"
  "The template of the name of the file with historical data.
This is useful for statistics."
  :type 'string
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
        (let ((missing (emc--missing-categories)))
          (when missing
            (display-warning
             'emc
             (format "`emc-categories' lacks required entries: %s.  EMC may misreport."
                     (mapconcat #'symbol-name missing ", ")))))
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
  "Get the category of the Org element at point.
A value that is not a category configured in `emc-categories' (e.g. a
typo or a never-configured name) falls back to `unclassified', so an
unknown category can never enter `emc-stretches'."
  (let ((category (intern (or (org-entry-get (point) "emc_category" t)
                              "unclassified"))))
    (if (assq category emc-categories)
        category
      'unclassified)))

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
  (if (emc--on-break-p emc-stretches)
      (message "Already on a break.")
    (when (org-clocking-p)
      (org-clock-out))
    (emc--nappend-stretch (emc--make-stretch :break nil (emc--now) nil))
    (emc-stop-idle-timer)
    (emc--remove-hooks)
    (message "Break started.")))

(defun emc-break-stop ()
  "Stop a break."
  (interactive)
  (if (not (emc--on-break-p emc-stretches))
      (message "Not on a break.")
    (emc--nfinish-last-stretch (emc--now))
    (emc-start-idle-timer)
    (emc--add-hooks)
    (message "Break stopped.")))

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

;;* Statistics
(defun emc--get-categories ()
  "Return the list of categories' names."
  (mapcar #'car emc-categories))

(defun emc--get-categories-with-zeros ()
  "Return an alist of categories and zeros."
  (mapcar (lambda (category)
            (cons (car category) 0))
          emc-categories))

(defun emc--on-break-p (stretches)
  "Return non-nil if the last stretch of STRETCHES is an unfinished break."
  (let ((last-stretch (car (last stretches))))
    (and last-stretch
         (eq (emc--stretch-type last-stretch) :break)
         (null (emc--stretch-end last-stretch)))))

(defun emc--close-stretches (stretches end-time)
  "Return a copy of STRETCHES with the last unfinished stretch closed at END-TIME.
The original STRETCHES are not modified."
  (if (null stretches)
      stretches
    (let* ((copy (mapcar #'copy-sequence stretches))
           (last-stretch (car (last copy))))
      (when (null (emc--stretch-end last-stretch))
        (aset last-stretch 3 end-time))
      copy)))

(defun emc--validate-data (stretches)
  "Return STRETCHES if they are valid, nil otherwise.
STRETCHES must be chronological.  Rules: only the last stretch may be
unfinished; within each stretch START <= END; each stretch starts no
earlier than the previous one ended; `:clock' categories must be known
and `:break' categories must be nil."
  (let ((categories (emc--get-categories))
        (valid t)
        (previous-end nil)
        (rest stretches))
    (while (and valid rest)
      (let* ((stretch (car rest))
             (type (emc--stretch-type stretch))
             (category (emc--stretch-category stretch))
             (start (emc--stretch-start stretch))
             (end (emc--stretch-end stretch))
             (is-last (null (cdr rest))))
        (cond
         ((not (memq type '(:clock :break)))
          (setq valid nil))
         ;; an unfinished stretch is only allowed as the last one
         ((and (null end) (not is-last))
          (setq valid nil))
         ;; type and category must agree
         ((and (eq type :clock) (not (memq category categories)))
          (setq valid nil))
         ((and (eq type :break) category)
          (setq valid nil))
         ;; this stretch must not start before the previous one ended
         ((and previous-end (< start previous-end))
          (setq valid nil))
         ;; within a finished stretch, the start must not follow the end
         ((and end (> start end))
          (setq valid nil)))
        (setq previous-end (or end start))
        (setq rest (cdr rest))))
    (and valid stretches)))

(defun emc--compute-stats (stretches end-time)
  "Compute stats from STRETCHES up to END-TIME.
STRETCHES must be chronological and closed (no nil ends).  Durations in
the result are in seconds.  Return a plist with keys :total-work-time,
:total-categories-time, :break-count, :total-break-length and
:unclocked-time."
  (let ((start-time (emc--stretch-start (car stretches)))
        (total-break-length 0)
        (break-count 0)
        (total-clocked 0)
        (total-categories-time (emc--get-categories-with-zeros)))
    (dolist (stretch stretches)
      (let ((type (emc--stretch-type stretch))
            (category (emc--stretch-category stretch))
            (duration (- (emc--stretch-end stretch)
                         (emc--stretch-start stretch))))
        (cond ((eq type :break)
               (cl-incf break-count)
               (cl-incf total-break-length duration))
              ((eq type :clock)
               (cl-incf total-clocked duration)
               (cl-incf (alist-get category total-categories-time) duration)))))
    (let* ((total-span (- end-time start-time))
           (total-work-time (- total-span total-break-length))
           (unclocked-time (- total-work-time total-clocked)))
      ;; `unclocked' is a real category row: clocked categories plus unclocked
      ;; partition the work time exactly.
      (setf (alist-get 'unclocked total-categories-time) unclocked-time)
      (list :total-work-time total-work-time
            :total-categories-time total-categories-time
            :break-count break-count
            :total-break-length total-break-length
            :unclocked-time unclocked-time))))

(defun emc--compute-category-info (category-name stats)
  "Generate CATEGORY-NAME info (from STATS)."
  (let* ((total-work-time (plist-get stats :total-work-time))
         (total-category-time
          (alist-get category-name
                     (plist-get stats :total-categories-time)))
         (goal (plist-get (alist-get category-name emc-categories)
                          :goal))
         (efficiency (plist-get (alist-get category-name emc-categories)
                                :efficiency))
         (rest-allowed
          (when efficiency
            (max 0.0
                 (/ (- total-category-time
                       (* efficiency total-work-time))
                    efficiency))))
         (work-needed
          (when efficiency
            (max 0.0
                 (/ (- (* efficiency total-work-time)
                       total-category-time)
                    (- 1 efficiency))))))
    (list :category-name category-name
          :total-work-time total-work-time
          :total-category-time total-category-time
          :goal goal
          :efficiency efficiency
          :rest-allowed rest-allowed
          :work-needed work-needed)))

;; This function uses destructuring so that the result of
;; `emc--compute-category-info' can be used as the sole argument.
(cl-defun emc--format-category-info
    ((&key category-name
           total-work-time total-category-time
           goal efficiency
           rest-allowed work-needed))
  "Format CATEGORY-NAME info for the user."
  (concat
   (if goal
       (format "%s - %s spent (%s of your goal of %s and %s of your work time so far)"
               category-name
               (emc-format-seconds total-category-time)
               (emc-format-percent total-category-time (* 60 goal))
               (emc-format-seconds (* 60 goal))
               (emc-format-percent total-category-time total-work-time))
     (format "%s - %s spent (%s of your work time so far)"
             category-name
             (emc-format-seconds total-category-time)
             (emc-format-percent total-category-time total-work-time)))
   (when (and rest-allowed (cl-plusp rest-allowed))
     (format "\n%s   %s"
             (make-string (length (symbol-name category-name)) ?\s)
             (format "You can rest for %s and still maintain efficiency of %s."
                     (emc-format-seconds rest-allowed)
                     (emc-format-percent efficiency 1))))
   (when (and work-needed (cl-plusp work-needed))
     (format "\n%s   %s"
             (make-string (length (symbol-name category-name)) ?\s)
             (format "You need %s of uninterrupted %s to get back to %s efficiency."
                     (emc-format-seconds work-needed)
                     category-name
                     (emc-format-percent efficiency 1))))))

;;* Chart
;; The chart is not displayed yet; the computation is here for the next step
;; (an hour-by-hour visualization).  A chart is a flat list mixing integers
;; (hour numbers) and conses (CATEGORY . MINUTES), read left to right; `break'
;; marks breaks and `unclocked' marks unclocked (idle) time.
(defun emc--append-to-chart (chart-so-far
                             category minutes
                             current-hour current-minute)
  "Append MINUTES of CATEGORY to CHART-SO-FAR.
Assume the last entry ended at CURRENT-HOUR:CURRENT-MINUTE.
CHART-SO-FAR is built in reverse."
  (if (zerop minutes)
      chart-so-far
    (let ((minutes-till-hour-end (- 60 current-minute)))
      (cond ((zerop minutes-till-hour-end)
             (emc--append-to-chart
              (cons (1+ current-hour) chart-so-far)
              category minutes
              (1+ current-hour) 0))
            ((<= minutes minutes-till-hour-end)
             (cons (cons category minutes) chart-so-far))
            (t
             (emc--append-to-chart
              (cons (1+ current-hour)
                    (emc--append-to-chart
                     chart-so-far
                     category minutes-till-hour-end
                     (1+ current-hour) 0))
              category (- minutes minutes-till-hour-end)
              (1+ current-hour) 0))))))

(defun emc--compute-chart (stretches end-time)
  "Compute an hour-by-hour chart from STRETCHES up to END-TIME.
STRETCHES must be chronological and closed.  Minutes of the first hour
before the first stretch are marked `:pad' (blank, not counted); gaps
between stretches and the time up to END-TIME are shown as `unclocked'."
  (let* ((start-time (emc--stretch-start (car stretches)))
         (start-hm (unix-to-hour-and-minute start-time))
         (hour (car start-hm))
         (minute (cdr start-hm))
         (chart (if (zerop minute)
                    (list hour)
                  (list (cons :pad minute) hour)))
         (cursor start-time))
    ;; Append MINUTES of CATEGORY at the current (hour . minute) position,
    ;; advancing it.  A position landing exactly on an hour boundary is kept
    ;; as minute 60 so the next append emits the hour marker.
    (cl-flet ((emit (category from-time to-time)
                (let ((minutes (/ (- to-time from-time) 60)))
                  (when (> minutes 0)
                    (setq chart (emc--append-to-chart
                                 chart category minutes hour minute))
                    (let ((total (+ (* 60 hour) minute minutes)))
                      (setq hour (/ total 60)
                            minute (% total 60))
                      (when (zerop minute)
                        (setq hour (1- hour)
                              minute 60)))))))
      (dolist (stretch stretches)
        (let ((s-start (emc--stretch-start stretch))
              (s-end (emc--stretch-end stretch))
              (category (if (eq (emc--stretch-type stretch) :break)
                            'break
                          (emc--stretch-category stretch))))
          (when (> s-start cursor)
            (emit 'unclocked cursor s-start)
            (setq cursor s-start))
          (emit category cursor s-end)
          (setq cursor s-end)))
      (when (> end-time cursor)
        (emit 'unclocked cursor end-time)))
    (reverse chart)))

(defun emc--category-character (category)
  "Return the display character for CATEGORY (`?\\?' if unknown).
The internal marker `:pad' (time before the workday begins) is blank."
  (cond ((eq category :pad) ?\s)
        (t (or (plist-get (alist-get category emc-categories) :character) ??))))

(defun emc--chart-legend ()
  "Return a legend line mapping chart characters to category names."
  (concat "  "
          (mapconcat (lambda (category)
                       (format "[%c] %s"
                               (emc--category-character (car category))
                               (car category)))
                     emc-categories
                     "  ")))

(defun emc--chart-hours (chart)
  "Parse CHART into a list of (HOUR BAR MINUTES-ALIST) entries.
BAR is the 60-character (or shorter, for a partial hour) string of category
characters; MINUTES-ALIST maps category to minutes spent that hour."
  (let ((hours nil) (hour nil) (bar "") (minutes nil))
    (dolist (item chart)
      (cond ((integerp item)
             (when hour
               (push (list hour bar minutes) hours))
             (setq hour item bar "" minutes nil))
            ((consp item)
             (let ((category (car item))
                   (count (cdr item)))
               (setq bar (concat bar (make-string count
                                                  (emc--category-character category))))
               (cl-incf (alist-get category minutes 0) count)))))
    (when hour
      (push (list hour bar minutes) hours))
    (nreverse hours)))

(defun emc--chart-number-width (minutes-alists)
  "Digits needed for the largest minute value across MINUTES-ALISTS."
  (let ((largest 1))
    (dolist (alist minutes-alists)
      (dolist (cell alist)
        (setq largest (max largest (cdr cell)))))
    (length (number-to-string largest))))

(defun emc--format-minute-cells (minutes-alist width)
  "Format MINUTES-ALIST as one fixed-width cell per category (zeros blank).
Each non-zero cell is the category's character immediately followed by the
count, right-padded in a WIDTH-digit field.  Trailing blanks are trimmed."
  (let ((cell-format (format "%%c%%-%dd " width))
        (blank (make-string (+ width 2) ?\s)))
    (string-trim-right
     (mapconcat
      (lambda (category)
        (let ((minutes (or (alist-get (car category) minutes-alist) 0)))
          (if (zerop minutes)
              blank
            (format cell-format (emc--category-character (car category)) minutes))))
      emc-categories
      ""))))

(defun emc--chart-totals (hours)
  "Sum minutes per category across all HOURS, returning an alist."
  (let ((totals nil))
    (dolist (h hours)
      (dolist (cell (nth 2 h))
        (cl-incf (alist-get (car cell) totals 0) (cdr cell))))
    totals))

(defun emc--format-chart (chart)
  "Format CHART (from `emc--compute-chart') as one bar per hour, with a legend.
Each minute is drawn with its category's character; a partial hour is padded
to 60 columns.  To the right of each bar are the minutes spent that hour on
each category (zeros omitted, the rest kept in aligned columns).  A final
row totals each category over the day."
  (let* ((hours (emc--chart-hours chart))
         (totals (emc--chart-totals hours))
         (width (emc--chart-number-width
                 (cons totals (mapcar (lambda (h) (nth 2 h)) hours))))
         (rows (mapcar (lambda (h)
                         (format "  %2d %-60s  %s"
                                 (nth 0 h) (nth 1 h)
                                 (emc--format-minute-cells (nth 2 h) width)))
                       hours)))
    (concat "Hourly chart\n\n"
            (emc--chart-legend) "\n\n"
            (mapconcat #'identity rows "\n")
            "\n"
            (format "  %2s %60s  %s" "" "total:"
                    (emc--format-minute-cells totals width))
            "\n")))

(defun emc--format-stretch-table (stretches end-time)
  "Format STRETCHES as an aligned table.
An unfinished last stretch is shown ending at END-TIME and marked ongoing."
  (let ((index 0))
    (concat
     "Stretches\n\n"
     (format "  %2s  %-11s  %-9s  %s\n" "#" "span" "length" "what")
     (format "  %2s  %-11s  %-9s  %s\n"
             "--" "-----------" "---------" "------------")
     (mapconcat
      (lambda (stretch)
        (cl-incf index)
        (let* ((start (emc--stretch-start stretch))
               (raw-end (emc--stretch-end stretch))
               (end (or raw-end end-time))
               (what (if (eq (emc--stretch-type stretch) :break)
                         "break"
                       (symbol-name (emc--stretch-category stretch)))))
          (format "  %2d  %s-%s  %-9s  %s%s"
                  index
                  (format-time-string "%R" (unix-to-time start))
                  (format-time-string "%R" (unix-to-time end))
                  (emc-format-seconds (- end start))
                  what
                  (if raw-end "" " (ongoing)"))))
      stretches
      "\n")
     "\n")))

;;* Display
(define-derived-mode emc--show-stats-mode special-mode "EMC Show Stats"
  "A simple major mode to show EMC stats."
  :interactive nil
  (setq-local buffer-stale-function
              (lambda (&optional _noconfirm)
                (unless revert-buffer-in-progress-p 'fast)))
  (setq-local revert-buffer-function
              (lambda (_ignore-auto _noconfirm)
                (emc--insert-stats)))
  (setq-local auto-revert-interval 20)
  (auto-revert-mode 1))

(defun emc--on-or-off (state)
  "Convert STATE (a Boolean) to a string \"on\" or \"off\"."
  (if state "on" "off"))

(defun emc--generate-stats (is-mode-on stretches now)
  "Generate clock stats text.
IS-MODE-ON says whether `emc-mode' is on, STRETCHES is the activity list
and NOW is the current Unix time."
  (let* ((now-min (emc--floor-to-minute now))
         ;; Work stop time: now when the mode is on, else the last stretch's
         ;; end.  Fall back to now if that end is missing (an unfinished
         ;; stretch while the mode is off), so END-TIME is never nil.
         (end-time (when stretches
                     (if is-mode-on
                         now-min
                       (or (emc--stretch-end (car (last stretches))) now-min))))
         (validated (when stretches
                      (emc--validate-data
                       (emc--close-stretches stretches end-time)))))
    (cond
     ((null stretches)
      (concat
       (format-time-string "%F %R\n\n" (unix-to-time now-min))
       (format "EMC mode is %s.\n\nNo activity recorded yet.\n"
               (emc--on-or-off is-mode-on))))
     ((null validated)
      (concat
       (format-time-string "%F %R\n\n" (unix-to-time now-min))
       (format "EMC mode is %s.\n\nRecorded data is invalid; cannot compute statistics.\n"
               (emc--on-or-off is-mode-on))))
     (t
      (let* ((stats (emc--compute-stats validated end-time))
             (start-time (emc--stretch-start (car validated))))
        (concat
         ;; current time
         (format-time-string "%F %R\n\n" (unix-to-time now-min))
         ;; EMC mode status
         (format "EMC mode is %s%s.\n\n"
                 (emc--on-or-off is-mode-on)
                 (if (and is-mode-on (emc--on-break-p stretches))
                     ", and you are having a break"
                   ""))
         ;; general info
         (format "Work started at %s"
                 (format-time-string "%R" (unix-to-time start-time)))
         (if is-mode-on
             "."
           (format " and stopped at %s."
                   (format-time-string "%R" (unix-to-time end-time))))
         (format "  Total work time: %s (%s with breaks).\n\n"
                 (emc-format-seconds (plist-get stats :total-work-time))
                 (emc-format-seconds (+ (plist-get stats :total-work-time)
                                        (plist-get stats :total-break-length))))
         ;; categories (those flagged `:stats-omit' are summarized separately)
         (mapconcat (lambda (category)
                      (emc--format-category-info
                       (emc--compute-category-info (car category) stats)))
                    (cl-remove-if (lambda (category)
                                    (plist-get (cdr category) :stats-omit))
                                  emc-categories)
                    "\n\n")
         ;; breaks
         (format "\n\nTime spent on %s breaks: %s.\n"
                 (plist-get stats :break-count)
                 (emc-format-seconds (plist-get stats :total-break-length)))
         ;; hour-by-hour chart
         "\n"
         (emc--format-chart (emc--compute-chart validated end-time))
         ;; table of all stretches
         "\n"
         (emc--format-stretch-table stretches end-time)))))))

(defun emc--insert-stats ()
  "Compute and reinsert stats in the current buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (emc--generate-stats emc-mode emc-stretches (emc--now)))
    (goto-char (point-min))))

(defun emc-show-stats ()
  "Show current stats."
  (interactive)
  (switch-to-buffer " *Every Minute Counts stats*" t)
  (emc--insert-stats)
  (emc--show-stats-mode))

;;* Persistence
(defun emc--serialize-stretch (stretch)
  "Serialize STRETCH to a string the loader can read back."
  (format "[%s %s %s %s]"
          (emc--stretch-type stretch)
          (emc--stretch-category stretch)
          (let ((start (emc--stretch-start stretch)))
            (if start
                (format ",(iso-to-unix \"%s\")" (unix-to-iso start))
              "nil"))
          (let ((end (emc--stretch-end stretch)))
            (if end
                (format ",(iso-to-unix \"%s\")" (unix-to-iso end))
              "nil"))))

(defun emc-save-current-data ()
  "Save the current state of EMC to `emc-current-data-file'.
Erase its previous contents (keeping a single backup)."
  (make-directory (expand-file-name emc-directory) t)
  (let ((file-name (expand-file-name emc-current-data-file emc-directory)))
    (with-temp-file file-name
      (insert ";; Current clock data for `Every Minute Counts'.  -*- lexical-binding: t; -*-\n")
      (insert ";; Do not edit manually.\n\n")
      (insert (format "(emc-mode %s)\n" (if emc-mode 1 0)))
      (insert (format "(setq emc-stretches\n      `(%s))\n"
                      (mapconcat #'emc--serialize-stretch
                                 emc-stretches
                                 "\n        ")))
      (setq buffer-file-name file-name)
      (set-buffer-modified-p nil)
      (backup-buffer))))

(provide 'emc)
;;; emc.el ends here
