;;; emc-test.el --- Tests for emc.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT tests for emc.el.  Run with:
;;   emacs --batch -l emc.el -l emc-test.el -f ert-run-tests-batch-and-exit

;;; Code:

;;* Setup
(require 'ert)
(require 'emc)

;;* Utilities
(ert-deftest emc-format-seconds/under-hour ()
  "Format seconds under an hour."
  (should (string= (emc-format-seconds (* 60 5)) "5min")))

(ert-deftest emc-format-seconds/integer-hours ()
  "Format seconds equal to an integer number of hours."
  (should (string= (emc-format-seconds (* 60 60 2)) "2h")))

(ert-deftest emc-format-seconds/mixed ()
  "Format seconds equal to a mixed number of hours and minutes."
  (should (string= (emc-format-seconds (+ (* 60 60 4) (* 60 25))) "4h 25min")))

(ert-deftest emc-format-percent ()
  "Format percent, including edge cases."
  (should (string= (emc-format-percent 5 10) "50%"))
  (should (string= (emc-format-percent 9999 10000) "99%"))
  (should (string= (emc-format-percent 0 1) "0%"))
  (should (string= (emc-format-percent 0 0) "0%")))

(ert-deftest emc--floor-to-minute ()
  "Floor a Unix time to the whole minute."
  (should (= (emc--floor-to-minute 7234) 7200))
  (should (= (emc--floor-to-minute 7234.9) 7200))
  (should (= (emc--floor-to-minute 7200) 7200)))

;;* Closing stretches
(ert-deftest emc--close-stretches/finished ()
  "Closing data whose last stretch is finished changes nothing."
  (let ((stretches (list (emc--make-stretch :clock 'work 100 200))))
    (should (equal (emc--close-stretches stretches 300) stretches))))

(ert-deftest emc--close-stretches/unfinished ()
  "Closing data fills the last stretch's nil end with END-TIME."
  (let ((stretches (list (emc--make-stretch :clock 'work 100 nil))))
    (should (equal (emc--close-stretches stretches 300)
                   (list (emc--make-stretch :clock 'work 100 300))))))

(ert-deftest emc--close-stretches/does-not-mutate ()
  "Closing data does not modify the original list."
  (let ((stretches (list (emc--make-stretch :clock 'work 100 nil))))
    (emc--close-stretches stretches 300)
    (should (null (emc--stretch-end (car stretches))))))

;;* Validation
(ert-deftest emc--validate-data/valid-during-clocking ()
  "Data ending with an unfinished clock stretch is valid."
  (let* ((emc-categories '((category)))
         (stretches (list (emc--make-stretch :clock 'category 100 200)
                          (emc--make-stretch :clock 'category 300 nil))))
    (should (equal (emc--validate-data stretches) stretches))))

(ert-deftest emc--validate-data/valid-during-break ()
  "Data ending with an unfinished break is valid."
  (let* ((emc-categories '((category)))
         (stretches (list (emc--make-stretch :clock 'category 100 200)
                          (emc--make-stretch :break nil 200 nil))))
    (should (equal (emc--validate-data stretches) stretches))))

(ert-deftest emc--validate-data/valid-finished ()
  "Fully finished data is valid."
  (let* ((emc-categories '((category)))
         (stretches (list (emc--make-stretch :clock 'category 100 200)
                          (emc--make-stretch :break nil 200 300)
                          (emc--make-stretch :clock 'category 300 400))))
    (should (equal (emc--validate-data stretches) stretches))))

(ert-deftest emc--validate-data/invalid-category ()
  "A clock stretch with an unknown category is invalid."
  (let* ((emc-categories '((work) (eat)))
         (stretches (list (emc--make-stretch :clock 'category 100 nil))))
    (should (null (emc--validate-data stretches)))))

(ert-deftest emc--validate-data/invalid-break-category ()
  "A break stretch with a non-nil category is invalid."
  (let* ((emc-categories '((work)))
         (stretches (list (emc--make-stretch :clock 'work 100 200)
                          (emc--make-stretch :break 'work 200 300))))
    (should (null (emc--validate-data stretches)))))

(ert-deftest emc--validate-data/invalid-two-unfinished ()
  "More than one unfinished stretch is invalid."
  (let* ((emc-categories '((work)))
         (stretches (list (emc--make-stretch :clock 'work 100 nil)
                          (emc--make-stretch :clock 'work 200 nil))))
    (should (null (emc--validate-data stretches)))))

(ert-deftest emc--validate-data/invalid-unfinished-not-last ()
  "An unfinished stretch that is not the last one is invalid."
  (let* ((emc-categories '((work)))
         (stretches (list (emc--make-stretch :clock 'work 100 nil)
                          (emc--make-stretch :clock 'work 200 300))))
    (should (null (emc--validate-data stretches)))))

(ert-deftest emc--validate-data/invalid-overlap ()
  "Stretches that overlap (start before the previous end) are invalid."
  (let* ((emc-categories '((work)))
         (stretches (list (emc--make-stretch :clock 'work 100 300)
                          (emc--make-stretch :clock 'work 200 400))))
    (should (null (emc--validate-data stretches)))))

(ert-deftest emc--validate-data/invalid-start-after-end ()
  "A stretch whose start follows its end is invalid."
  (let* ((emc-categories '((work)))
         (stretches (list (emc--make-stretch :clock 'work 300 200))))
    (should (null (emc--validate-data stretches)))))

;;* Category lookup
(ert-deftest emc--get-category/known ()
  "A configured category is returned as-is."
  (let ((emc-categories '((work) (unclassified))))
    (cl-letf (((symbol-function 'org-entry-get) (lambda (&rest _) "work")))
      (should (eq (emc--get-category) 'work)))))

(ert-deftest emc--get-category/absent-property ()
  "A task without the property is `unclassified'."
  (let ((emc-categories '((work) (unclassified))))
    (cl-letf (((symbol-function 'org-entry-get) (lambda (&rest _) nil)))
      (should (eq (emc--get-category) 'unclassified)))))

(ert-deftest emc--get-category/unknown-falls-back ()
  "An unconfigured category falls back to `unclassified'."
  (let ((emc-categories '((work) (unclassified))))
    (cl-letf (((symbol-function 'org-entry-get) (lambda (&rest _) "meeting")))
      (should (eq (emc--get-category) 'unclassified)))))

;;* Generating stats
(ert-deftest emc--generate-stats/invalid-data ()
  "Invalid data yields a message instead of an error."
  (let ((stretches (list (emc--make-stretch :clock 'nonexistent 100 200))))
    (should (string-match-p "invalid" (emc--generate-stats t stretches 300)))))

(ert-deftest emc--generate-stats/off-with-unfinished-stretch ()
  "Mode off with an unfinished last stretch must not crash.
END-TIME falls back to now rather than the (nil) stretch end."
  (let ((stretches (list (emc--make-stretch :clock 'work
                                            (iso-to-unix "2025-11-13T08:00") nil))))
    (should (stringp (emc--generate-stats nil stretches
                                          (iso-to-unix "2025-11-13T09:30"))))))

(ert-deftest emc--generate-stats/break-omitted-unclocked-shown ()
  "`unclocked' is a regular row; `break' is omitted and summarized separately."
  (let* ((stretches (list (emc--make-stretch :clock 'work
                                             (iso-to-unix "2025-11-13T08:00")
                                             (iso-to-unix "2025-11-13T09:00"))
                          (emc--make-stretch :break nil
                                             (iso-to-unix "2025-11-13T09:00")
                                             (iso-to-unix "2025-11-13T09:15"))
                          (emc--make-stretch :clock 'work
                                             (iso-to-unix "2025-11-13T09:20")
                                             (iso-to-unix "2025-11-13T09:45"))))
         (text (emc--generate-stats nil stretches (iso-to-unix "2025-11-13T09:45"))))
    (should (string-match-p "^unclocked - " text))
    (should-not (string-match-p "^break - " text))
    (should (string-match-p "Time spent on 1 breaks" text))
    (should-not (string-match-p "Unclocked time so far" text))))

;;* Required categories
(ert-deftest emc--missing-categories/default-config-valid ()
  "The default `emc-categories' satisfies the requirement."
  (should (null (emc--missing-categories))))

(ert-deftest emc--missing-categories/none-missing ()
  "When all required categories are present, nothing is missing."
  (let ((emc-categories '((work) (unclassified) (break) (unclocked))))
    (should (null (emc--missing-categories)))))

(ert-deftest emc--missing-categories/some-missing ()
  "Absent required categories are reported in order."
  (let ((emc-categories '((work) (unclassified))))
    (should (equal (emc--missing-categories) '(break unclocked)))))

;;* Statistics
(ert-deftest emc--compute-stats/during-clocking ()
  "Stats while clocking, mode on."
  (let* ((emc-categories '((category) (unclocked)))
         (stretches (list (emc--make-stretch
                           :clock 'category (iso-to-unix "2025-11-13T07:00") nil)))
         (end (iso-to-unix "2025-11-13T07:30"))
         (valid (emc--validate-data (emc--close-stretches stretches end))))
    (should (equal (emc--compute-stats valid end)
                   (list :total-work-time 1800
                         :total-categories-time '((category . 1800) (unclocked . 0))
                         :break-count 0
                         :total-break-length 0
                         :unclocked-time 0)))))

(ert-deftest emc--compute-stats/during-idle ()
  "Stats while idle (clocked out, mode on)."
  (let* ((emc-categories '((category) (unclocked)))
         (stretches (list (emc--make-stretch
                           :clock 'category
                           (iso-to-unix "2025-11-13T07:00")
                           (iso-to-unix "2025-11-13T07:20"))))
         (end (iso-to-unix "2025-11-13T07:30"))
         (valid (emc--validate-data (emc--close-stretches stretches end))))
    (should (equal (emc--compute-stats valid end)
                   (list :total-work-time 1800
                         :total-categories-time '((category . 1200) (unclocked . 600))
                         :break-count 0
                         :total-break-length 0
                         :unclocked-time 600)))))

(ert-deftest emc--compute-stats/with-break ()
  "Stats with a break between two clock stretches, mode off."
  (let* ((emc-categories '((category) (unclocked)))
         (stretches (list (emc--make-stretch
                           :clock 'category
                           (iso-to-unix "2025-11-13T06:00")
                           (iso-to-unix "2025-11-13T07:00"))
                          (emc--make-stretch
                           :break nil
                           (iso-to-unix "2025-11-13T07:00")
                           (iso-to-unix "2025-11-13T07:15"))
                          (emc--make-stretch
                           :clock 'category
                           (iso-to-unix "2025-11-13T07:15")
                           (iso-to-unix "2025-11-13T08:00"))))
         (end (iso-to-unix "2025-11-13T08:00"))
         (valid (emc--validate-data (emc--close-stretches stretches end))))
    (should (equal (emc--compute-stats valid end)
                   (list :total-work-time 6300
                         :total-categories-time '((category . 6300) (unclocked . 0))
                         :break-count 1
                         :total-break-length 900
                         :unclocked-time 0)))))

(ert-deftest emc--compute-stats/multi-category ()
  "Stats across two categories with a trailing idle gap, mode on."
  (let* ((emc-categories '((work) (eating) (unclocked)))
         (stretches (list (emc--make-stretch
                           :clock 'work
                           (iso-to-unix "2025-11-13T06:00")
                           (iso-to-unix "2025-11-13T07:00"))
                          (emc--make-stretch
                           :clock 'eating
                           (iso-to-unix "2025-11-13T07:00")
                           (iso-to-unix "2025-11-13T07:30"))))
         (end (iso-to-unix "2025-11-13T07:40"))
         (valid (emc--validate-data (emc--close-stretches stretches end))))
    (should (equal (emc--compute-stats valid end)
                   (list :total-work-time 6000
                         :total-categories-time '((work . 3600) (eating . 1800) (unclocked . 600))
                         :break-count 0
                         :total-break-length 0
                         :unclocked-time 600)))))

;;* Category info (percentages and efficiency)
(ert-deftest emc--compute-category-info/zero-rest ()
  "When efficiency is exactly as expected, zero rest is allowed."
  (let ((emc-categories '((work :goal 90 :efficiency 0.75)))
        (stats '( :total-work-time 3600
                  :total-categories-time ((work . 2700))
                  :break-count 0
                  :total-break-length 0
                  :unclocked-time 0)))
    (should (equal
             (emc--compute-category-info 'work stats)
             '( :category-name work
                :total-work-time 3600
                :total-category-time 2700
                :goal 90
                :efficiency 0.75
                :rest-allowed 0.0
                :work-needed 0.0)))))

(ert-deftest emc--compute-category-info/positive-rest ()
  "When ahead of the efficiency target, some rest is allowed."
  (let ((emc-categories '((work :goal 60 :efficiency 0.75)))
        (stats '( :total-work-time 3000
                  :total-categories-time ((work . 2700))
                  :break-count 0
                  :total-break-length 0
                  :unclocked-time 0)))
    (should (equal
             (emc--compute-category-info 'work stats)
             '( :category-name work
                :total-work-time 3000
                :total-category-time 2700
                :goal 60
                :efficiency 0.75
                :rest-allowed 600.0
                :work-needed 0.0)))))

(ert-deftest emc--compute-category-info/negative-rest ()
  "When behind the efficiency target, more work is needed."
  (let ((emc-categories '((work :goal 90 :efficiency 0.75)))
        (stats '( :total-work-time 3000
                  :total-categories-time ((work . 2100))
                  :break-count 0
                  :total-break-length 0
                  :unclocked-time 0)))
    (should (equal
             (emc--compute-category-info 'work stats)
             '( :category-name work
                :total-work-time 3000
                :total-category-time 2100
                :goal 90
                :efficiency 0.75
                :rest-allowed 0.0
                :work-needed 600.0)))))

;;* Chart: append-to-chart
(ert-deftest emc--append-to-chart/empty-zero ()
  "Append a zero interval to an empty chart."
  (should (equal (emc--append-to-chart '(8) 'work 0 8 0)
                 '(8))))

(ert-deftest emc--append-to-chart/empty-short ()
  "Append a short interval to an empty chart."
  (should (equal (emc--append-to-chart '(8) 'work 24 8 0)
                 '((work . 24) 8))))

(ert-deftest emc--append-to-chart/empty-long ()
  "Append a long interval to an empty chart."
  (should (equal (emc--append-to-chart '(8) 'work 72 8 0)
                 '((work . 12) 9 (work . 60) 8))))

(ert-deftest emc--append-to-chart/empty-very-long ()
  "Append a very long interval to a chart."
  (should (equal (emc--append-to-chart '(8) 'work 124 8 0)
                 '((work . 4) 10 (work . 60) 9 (work . 60) 8))))

(ert-deftest emc--append-to-chart/half-full-zero ()
  "Append a zero interval to a half-full chart."
  (should (equal (emc--append-to-chart '((work . 30) 8) 'work 0 8 30)
                 '((work . 30) 8))))

(ert-deftest emc--append-to-chart/half-full-short ()
  "Append a short interval to a half-full chart."
  (should (equal (emc--append-to-chart '((work . 30) 8) 'work 30 8 30)
                 '((work . 30) (work . 30) 8))))

(ert-deftest emc--append-to-chart/half-full-long ()
  "Append a long interval to a half-full chart."
  (should (equal (emc--append-to-chart '((work . 30) 8) 'work 32 8 30)
                 '((work . 2) 9 (work . 30) (work . 30) 8))))

(ert-deftest emc--append-to-chart/half-full-very-long ()
  "Append a very long interval to a half-full chart."
  (should (equal (emc--append-to-chart '((work . 58) 8) 'work 64 8 58)
                 '((work . 2) 10 (work . 60) 9 (work . 2) (work . 58) 8))))

(ert-deftest emc--append-to-chart/full-zero ()
  "Append a zero interval to a full chart."
  (should (equal (emc--append-to-chart '((work . 60) 8) 'work 0 8 60)
                 '((work . 60) 8))))

(ert-deftest emc--append-to-chart/full-short ()
  "Append a short interval to a full chart."
  (should (equal (emc--append-to-chart '((work . 60) 8) 'work 60 8 60)
                 '((work . 60) 9 (work . 60) 8))))

(ert-deftest emc--append-to-chart/full-long ()
  "Append a long interval to a full chart."
  (should (equal (emc--append-to-chart '((work . 60) 8) 'work 62 8 60)
                 '((work . 2) 10 (work . 60) 9 (work . 60) 8))))

(ert-deftest emc--append-to-chart/full-very-long ()
  "Append a very long interval to a full chart."
  (should (equal (emc--append-to-chart '((work . 60) 8) 'work 180 8 60)
                 '((work . 60) 11 (work . 60) 10 (work . 60) 9 (work . 60) 8))))

;;* Chart and table rendering
(ert-deftest emc--category-character ()
  "Category characters come from `emc-categories'."
  (should (= (emc--category-character 'work) ?#))
  (should (= (emc--category-character 'break) ?_))
  (should (= (emc--category-character 'unclocked) ?.))
  (should (= (emc--category-character :pad) ?\s))
  (should (= (emc--category-character 'no-such-category) ??)))

(ert-deftest emc--format-chart/full-hour ()
  "A full hour renders a 60-wide bar of the category character (no pipes)."
  (let ((text (emc--format-chart '(6 (work . 60)))))
    (should (string-match-p (concat "6 " (make-string 60 ?#)) text))
    (should-not (string-match-p "|" text))))

(ert-deftest emc--format-chart/partial-hour-padded ()
  "A partial hour is padded to 60 columns with spaces."
  (let* ((text (emc--format-chart '(10 (work . 5) (unclocked . 5))))
         (bar (concat (make-string 5 ?#) (make-string 5 ?.) (make-string 50 ?\s))))
    (should (string-match-p (concat "10 " bar) text))))

(ert-deftest emc--format-chart/minute-cells ()
  "Each hour row shows per-category minutes as glyph+number, zeros omitted."
  (let ((text (emc--format-chart '(6 (work . 40) (bathroom . 20)))))
    (should (string-match-p "#40" text))   ; work
    (should (string-match-p "-20" text))   ; bathroom (no :goal, still shown)
    ;; exercise is zero this hour, so there is no `x<number>' token
    (should-not (string-match-p "x[0-9]" text))))

(ert-deftest emc--format-chart/pre-start-blank ()
  "Pre-start padding renders as spaces (not `_') and is not counted as break."
  (let ((text (emc--format-chart '(6 (:pad . 20) (work . 40)))))
    (should (string-match-p (concat "6 " (make-string 20 ?\s) (make-string 40 ?#)) text))
    ;; no break token (`_' followed by a count) anywhere
    (should-not (string-match-p "_[0-9]" text))))

(ert-deftest emc--format-chart/total-row ()
  "The chart ends with a total row summing each category over the day."
  (let ((text (emc--format-chart '(8 (work . 60) 9 (work . 30) (bathroom . 30)))))
    (should (string-match-p "total:" text))
    (should (string-match-p "#90" text))    ; work total
    (should (string-match-p "-30" text))))  ; bathroom total

(ert-deftest emc--format-stretch-table/contents ()
  "The table lists every stretch and marks the ongoing one."
  (let* ((stretches (list
                     (emc--make-stretch :clock 'work
                                        (iso-to-unix "2025-11-13T08:00")
                                        (iso-to-unix "2025-11-13T10:00"))
                     (emc--make-stretch :break nil
                                        (iso-to-unix "2025-11-13T10:00")
                                        (iso-to-unix "2025-11-13T10:15"))
                     (emc--make-stretch :clock 'eating
                                        (iso-to-unix "2025-11-13T10:20") nil)))
         (text (emc--format-stretch-table stretches (iso-to-unix "2025-11-13T10:45"))))
    (should (string-match-p "08:00-10:00" text))
    (should (string-match-p "2h " text))
    (should (string-match-p "break" text))
    (should (string-match-p "10:20-10:45" text))
    (should (string-match-p "eating (ongoing)" text))))

;;* Chart: compute-chart
(ert-deftest emc--compute-chart/chart-1 ()
  "A full day with idle gaps and a break (mode on)."
  (let* ((stretches (list
                     (emc--make-stretch :clock 'work
                                        (iso-to-unix "2025-11-13T06:35")
                                        (iso-to-unix "2025-11-13T07:10"))
                     (emc--make-stretch :clock 'bathroom
                                        (iso-to-unix "2025-11-13T07:12")
                                        (iso-to-unix "2025-11-13T07:15"))
                     (emc--make-stretch :clock 'work
                                        (iso-to-unix "2025-11-13T07:15")
                                        (iso-to-unix "2025-11-13T07:55"))
                     (emc--make-stretch :break nil
                                        (iso-to-unix "2025-11-13T07:55")
                                        (iso-to-unix "2025-11-13T08:05"))
                     (emc--make-stretch :clock 'work
                                        (iso-to-unix "2025-11-13T08:05")
                                        (iso-to-unix "2025-11-13T10:05"))))
         (end (iso-to-unix "2025-11-13T10:10")))
    (should (equal (emc--compute-chart stretches end)
                   '(6 (:pad . 35) (work . 25)
                     7 (work . 10) (unclocked . 2) (bathroom . 3) (work . 40) (break . 5)
                     8 (break . 5) (work . 55)
                     9 (work . 60)
                     10 (work . 5) (unclocked . 5))))))

(ert-deftest emc--compute-chart/chart-2 ()
  "A clock stretch ending exactly on the hour, then another, then idle."
  (let* ((stretches (list
                     (emc--make-stretch :clock 'work
                                        (iso-to-unix "2025-11-13T06:00")
                                        (iso-to-unix "2025-11-13T07:00"))
                     (emc--make-stretch :clock 'bathroom
                                        (iso-to-unix "2025-11-13T07:00")
                                        (iso-to-unix "2025-11-13T07:04"))))
         (end (iso-to-unix "2025-11-13T07:10")))
    (should (equal (emc--compute-chart stretches end)
                   '(6 (work . 60) 7 (bathroom . 4) (unclocked . 6))))))

(ert-deftest emc--compute-chart/chart-3 ()
  "A short break between clock stretches."
  (let* ((stretches (list
                     (emc--make-stretch :clock 'work
                                        (iso-to-unix "2025-11-13T06:00")
                                        (iso-to-unix "2025-11-13T07:00"))
                     (emc--make-stretch :break nil
                                        (iso-to-unix "2025-11-13T07:00")
                                        (iso-to-unix "2025-11-13T07:01"))
                     (emc--make-stretch :clock 'bathroom
                                        (iso-to-unix "2025-11-13T07:01")
                                        (iso-to-unix "2025-11-13T07:04"))))
         (end (iso-to-unix "2025-11-13T07:10")))
    (should (equal (emc--compute-chart stretches end)
                   '(6 (work . 60) 7 (break . 1) (bathroom . 3) (unclocked . 6))))))

(provide 'emc-test)
;;; emc-test.el ends here
