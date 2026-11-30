;;; vidiot-gt-util-test.el --- Tests of vidiot-gt-util  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; This file is part of vidiot-gt.  See LICENSE.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; See vidiot-gt-test-helpers.el.

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'vidiot-gt-test-helpers)

;;; Table row parsing

(ert-deftest vidiot-gt-test/parse-table-row-valid ()
  (let ((row (vidiot-gt--parse-table-row
              "| 0 | watched | important | 7:13 | 2024-01-15 | [[https://www.youtube.com/watch?v=abc123][abc123]] | Some Title |")))
    (should (equal (cdr (assoc 'index row)) "0"))
    (should (equal (vidiot-gt-test--note row 0) "watched"))
    (should (equal (vidiot-gt-test--note row 1) "important"))
    (should (equal (cdr (assoc 'duration row)) "7:13"))
    (should (equal (cdr (assoc 'published row)) "2024-01-15"))
    (should (equal (cdr (assoc 'video-id row)) "abc123"))
    (should (equal (cdr (assoc 'title row)) "Some Title"))))

(ert-deftest vidiot-gt-test/parse-table-row-separator ()
  (should (null (vidiot-gt--parse-table-row "|---+---+---|"))))

(ert-deftest vidiot-gt-test/parse-table-row-too-few-cells ()
  (should (null (vidiot-gt--parse-table-row "| 0 | a | b |"))))

;;; Row generation

(ert-deftest vidiot-gt-test/video-to-row ()
  (let* ((video '((id . "abc123")
                  (title . "Hello")
                  (duration . "PT7M13S")
                  (published . "2024-01-15")
                  (url . "https://www.youtube.com/watch?v=abc123")))
         (row (vidiot-gt--video-to-row 5 video)))
    (should (equal (cdr (assoc 'index row)) "5"))
    (should (equal (vidiot-gt-test--note row 0) ""))
    (should (equal (vidiot-gt-test--note row 1) ""))
    (should (equal (cdr (assoc 'duration row)) "7:13"))
    (should (equal (cdr (assoc 'title row)) "Hello"))
    (should (equal (cdr (assoc 'video-id row)) "abc123"))))

(ert-deftest vidiot-gt-test/row-to-string-roundtrip ()
  (let* ((row `((index . "3")
                (notes . ("seen" "ok"))
                (duration . "1:02")
                (published . "2024-01-15")
                (url . "[[https://www.youtube.com/watch?v=abc123][abc123]]")
                (video-id . "abc123")
                (title . "T")))
         (s (vidiot-gt--generate-table-string (list row)))
         (parsed (with-temp-buffer
                   (insert s "\n")
                   (car (vidiot-gt--parse-table (point-min) (point-max))))))
    (should (equal (cdr (assoc 'index parsed)) "3"))
    (should (equal (vidiot-gt-test--note parsed 0) "seen"))
    (should (equal (vidiot-gt-test--note parsed 1) "ok"))
    (should (equal (cdr (assoc 'video-id parsed)) "abc123"))
    (should (equal (cdr (assoc 'title parsed)) "T"))))

;;; Merge logic

(ert-deftest vidiot-gt-test/merge-preserves-notes ()
  (let* ((old (list (vidiot-gt-test--mkrow "0" "watched" "important" "v1" "old-title-1")
                    (vidiot-gt-test--mkrow "1" "" "todo" "v2" "old-title-2")))
         (new (list (vidiot-gt-test--mkrow "0" "" "" "v1" "new-title-1")
                    (vidiot-gt-test--mkrow "1" "" "" "v2" "new-title-2")))
         (merged (vidiot-gt--merge-rows old new))
         (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r)) merged)))
    (should (equal (length merged) 2))
    (should (equal (vidiot-gt-test--note (cdr (assoc "v1" by-vid)) 0) "watched"))
    (should (equal (vidiot-gt-test--note (cdr (assoc "v1" by-vid)) 1) "important"))
    (should (equal (vidiot-gt-test--note (cdr (assoc "v2" by-vid)) 1) "todo"))
    ;; Titles refresh from the new fetch even though notes stick.
    (should (equal (cdr (assoc 'title (cdr (assoc "v1" by-vid)))) "new-title-1"))))

(ert-deftest vidiot-gt-test/merge-keeps-index-of-annotated-removed ()
  "An old row that is annotated and no longer in the fetch keeps its index."
  (let* ((old (list (vidiot-gt-test--mkrow "7" "keep" "" "gone" "removed-title")))
         (new (list (vidiot-gt-test--mkrow "0" "" "" "v1" "present-title")))
         (merged (vidiot-gt--merge-rows old new))
         (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r)) merged)))
    (should (equal (length merged) 2))
    (should (equal (cdr (assoc 'index (cdr (assoc "gone" by-vid)))) "7"))
    (should (equal (vidiot-gt-test--note (cdr (assoc "gone" by-vid)) 0) "keep"))
    (should (equal (cdr (assoc 'index (cdr (assoc "v1" by-vid)))) "0"))))

(ert-deftest vidiot-gt-test/merge-sorts-rows-by-index ()
  "Preserved rows sit among the fetched ones, ordered by index."
  (let* ((old (list (vidiot-gt-test--mkrow "1" "keep" "" "gone-1" "removed-1")
                    (vidiot-gt-test--mkrow "3" "keep" "" "gone-2" "removed-2")))
         (new (list (vidiot-gt-test--mkrow "0" "" "" "v0" "fetched-0")
                    (vidiot-gt-test--mkrow "2" "" "" "v2" "fetched-2")
                    (vidiot-gt-test--mkrow "4" "" "" "v4" "fetched-4")))
         (merged (vidiot-gt--merge-rows old new)))
    (should (equal (mapcar (lambda (r) (cdr (assoc 'index r))) merged)
                   '("0" "1" "2" "3" "4")))
    (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r))) merged)
                   '("v0" "gone-1" "v2" "gone-2" "v4")))))

(ert-deftest vidiot-gt-test/merge-sorts-legacy-na-rows-last ()
  "A legacy \"NA\" index from an older table sorts to the end, not the front."
  (let* ((old (list (vidiot-gt-test--mkrow "NA" "keep" "" "legacy" "old-na")))
         (new (list (vidiot-gt-test--mkrow "0" "" "" "v0" "fetched-0")))
         (merged (vidiot-gt--merge-rows old new)))
    (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r))) merged)
                   '("v0" "legacy")))))

(ert-deftest vidiot-gt-test/merge-drops-unannotated-removed ()
  "An old row that is NOT annotated and no longer in the fetch is dropped."
  (let* ((old (list (vidiot-gt-test--mkrow "0" "" "" "gone" "removed-title")))
         (new (list (vidiot-gt-test--mkrow "0" "" "" "v1" "present-title")))
         (merged (vidiot-gt--merge-rows old new))
         (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r)) merged)))
    (should (equal (length merged) 1))
    (should (null (assoc "gone" by-vid)))
    (should (equal (cdr (assoc 'index (cdr (assoc "v1" by-vid)))) "0"))))

(ert-deftest vidiot-gt-test/merge-note2-only-still-counts-as-annotated ()
  "An annotation in note2 alone is enough to preserve the row."
  (let* ((old (list (vidiot-gt-test--mkrow "0" "" "starred" "gone" "removed-title")))
         (new '())
         (merged (vidiot-gt--merge-rows old new))
         (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r)) merged)))
    (should (equal (length merged) 1))
    (should (equal (cdr (assoc 'index (cdr (assoc "gone" by-vid)))) "0"))
    (should (equal (vidiot-gt-test--note (cdr (assoc "gone" by-vid)) 1) "starred"))))

(ert-deftest vidiot-gt-test/merge-partial-seed ()
  ;; Old table only has some of the new videos; new videos still appear.
  (let* ((old (list (vidiot-gt-test--mkrow "2" "note-two" "" "v3" "old-3")
                    (vidiot-gt-test--mkrow "3" "note-three" "" "v4" "old-4")))
         (new (list (vidiot-gt-test--mkrow "0" "" "" "v1" "n1")
                    (vidiot-gt-test--mkrow "1" "" "" "v2" "n2")
                    (vidiot-gt-test--mkrow "2" "" "" "v3" "n3")
                    (vidiot-gt-test--mkrow "3" "" "" "v4" "n4")))
         (merged (vidiot-gt--merge-rows old new))
         (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r)) merged)))
    (should (equal (length merged) 4))
    ;; Preserved notes on the pre-seeded rows.
    (should (equal (vidiot-gt-test--note (cdr (assoc "v3" by-vid)) 0) "note-two"))
    (should (equal (vidiot-gt-test--note (cdr (assoc "v4" by-vid)) 0) "note-three"))
    ;; New rows come in with empty notes.
    (should (equal (vidiot-gt-test--note (cdr (assoc "v1" by-vid)) 0) ""))
    (should (equal (vidiot-gt-test--note (cdr (assoc "v2" by-vid)) 0) ""))))

;;; Number of note columns: `vidiot-gt-user-column-names'

(ert-deftest vidiot-gt-test/user-columns-are-named ()
  "The note columns are headed by `vidiot-gt-user-column-names', in order."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--header-cells)
                     '("#" "status" "date" "notes" "type" "duration" "published" "video" "title")))))
  (let ((vidiot-gt-user-column-names '("seen" "stars" "why")))
    (vidiot-gt-test--with-live nil
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
                "| # | seen | stars | why | type | duration | published | video | title |\n"
                "|---+------+-------+-----+------+----------+------+-------+-------|\n"
                "| 1 | y | 4 | fun | video | 10:00 | 2026-11-26 | "
                "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (cdr (assoc 'notes (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v2"))
                                                    (vidiot-gt-test--parsed-rows))))
                       '("y" "4" "fun")))))))

(ert-deftest vidiot-gt-test/old-note-headings-ask-like-renamed-ones ()
  "`note' is no longer a heading name: a table with it asks, like any renamed
heading, and keeps its headings."
  (vidiot-gt-test--with-live nil
    (vidiot-gt-test--answering t
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
                "| # | status | note | note | type | duration | published | video | title |\n"
                "|---+--------+------+------+------+----------+------+-------+-------|\n"
                "| 1 |  | seen |  | video | 10:00 | 2026-11-26 | "
                "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (= asked 1))
        (should (equal (vidiot-gt-test--header-cells)
                       '("#" "status" "note" "note" "type" "duration" "published" "video" "title")))))))

(ert-deftest vidiot-gt-test/user-column-heading-twice-is-an-error ()
  "A user column's name in more columns than the option has it is an error."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
              "| # | date | rating | type | duration | published | video | title |\n"
              "|---+--------+--------+------+----------+------+-------+-------|\n"
              "| 1 |  |  | video | 10:00 | 2026-11-26 | "
              "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n")
      (goto-char (point-min))
      (should-error (vidiot-gt-update-at-point) :type 'user-error))))

(ert-deftest vidiot-gt-test/user-column-name-may-not-clash ()
  "A user column may not take the name of one of vidiot-gt's own columns."
  (let ((vidiot-gt-user-column-names '("published" "notes")))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (error "should not have been called"))))
      (vidiot-gt-test--directive-should-error
       "https://www.youtube.com/playlist?list=PL_TEST"))))

(ert-deftest vidiot-gt-test/the-count-option-is-gone ()
  "The list of names replaces the number of note columns."
  (should-not (boundp 'vidiot-gt-user-columns))
  (should (equal (default-value 'vidiot-gt-user-column-names) '("date" "notes"))))

(ert-deftest vidiot-gt-test/parse-reads-notes-between-the-fixed-columns ()
  "A row's notes are the cells between its first and its last four,
however many there are."
  (dolist (case '(("| 3 | 7:13 | 2024-01-15 | [[https://www.youtube.com/watch?v=a][a]] | T |" nil)
                  ("| 3 | x | 7:13 | 2024-01-15 | [[https://www.youtube.com/watch?v=a][a]] | T |" ("x"))
                  ("| 3 | x | | z | w | 7:13 | 2024-01-15 | [[https://www.youtube.com/watch?v=a][a]] | T |"
                   ("x" "" "z" "w"))))
    (let ((row (vidiot-gt--parse-table-row (car case))))
      (should (equal (cdr (assoc 'notes row)) (cadr case)))
      (should (equal (cdr (assoc 'duration row)) "7:13"))
      (should (equal (cdr (assoc 'video-id row)) "a"))
      (should (equal (cdr (assoc 'title row)) "T")))))

(ert-deftest vidiot-gt-test/user-columns-zero ()
  "With no note columns, rows have six cells (with the status) and none is ever annotated."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 0)))
    (should (equal (length (split-string (vidiot-gt--row-to-string
                                          (vidiot-gt--video-to-row
                                           0 '((id . "a") (title . "T") (duration . "PT1M")
                                               (published . "2026-11-01")
                                               (url . "https://www.youtube.com/watch?v=a"))))
                                         "|" t))
                   7))
    (should (equal (vidiot-gt-test--ids-after-update
                    "https://www.youtube.com/playlist?list=PL_TEST"
                    (vidiot-gt-test--fake-videos vidiot-gt-test--three-videos))
                   '("v1" "v2" "v3")))
    (with-temp-buffer
      (should (equal (length (vidiot-gt-test--first-row-cells-after
                              (vidiot-gt-test--fake-videos vidiot-gt-test--three-videos)))
                     7)))))

(ert-deftest vidiot-gt-test/user-columns-more-adds-empty-columns ()
  "Raising the number adds empty note columns and keeps the notes there."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 3)))
    (should (equal (vidiot-gt-test--first-row-cells-after
                    (vidiot-gt-test--fake-videos '(("v1" "2026-11-01" "one")))
                    (concat (vidiot-gt-test--row-line "0" "seen" "v1" "one") "\n"))
                   '("0" "" "seen" "" "" "" "10:00" "2026-11-01"
                     "[[https://www.youtube.com/watch?v=v1][v1]]" "one")))))

(ert-deftest vidiot-gt-test/user-columns-third-note-annotates ()
  "A note in any note column keeps a row that left the fetch."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 3)))
    (should (equal (vidiot-gt-test--ids-after-update-seeded
                    "https://www.youtube.com/playlist?list=PL_TEST"
                    (vidiot-gt-test--fake-videos '(("v1" "2026-11-01" "one")))
                    (concat "| 0 |  |  | kept | 10:00 | 2026-10-01 | "
                            "[[https://www.youtube.com/watch?v=v0][v0]] | zero |\n"))
                   '("v0" "v1")))))

(ert-deftest vidiot-gt-test/user-columns-fewer-refuses-the-table ()
  "A table with more note columns than the option is not updated, nor fetched."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 1)))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (error "should not have been called"))))
      (with-temp-buffer
        (org-mode)
        (let ((before (concat "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n"
                              (vidiot-gt-test--row-line "0" "seen" "v1" "one") "\n")))
          (insert before)
          (goto-char (point-min))
          (let ((err (should-error (vidiot-gt-update-at-point) :type 'user-error)))
            (should (string-match-p "2 note columns.*vidiot-gt-user-column-names has 1"
                                    (error-message-string err))))
          (should (equal (buffer-string) before)))))))

(ert-deftest vidiot-gt-test/user-columns-refused-list-leaves-the-others ()
  "In `update-all' a refused list is reported and the other lists update."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 1))
        (messages nil))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _)
                 (vidiot-gt-test--fetch-result
                  (vidiot-gt-test--fake-videos '(("v9" "2026-11-01" "nine"))))))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (and fmt (apply #'format fmt args)) messages))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_WIDE\n"
                (vidiot-gt-test--row-line "0" "seen" "v1" "one") "\n\n"
                "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_OK\n")
        (vidiot-gt-update-all)
        (should (equal (sort (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                                     (vidiot-gt-test--parsed-rows))
                             #'string<)
                       '("v1" "v9")))
        (should (seq-some (lambda (m) (and m (string-match-p "list=PL_WIDE.*2 note columns" m)))
                          messages))))))

(ert-deftest vidiot-gt-test/async-user-columns-refused-at-start ()
  "In the background, a table with too many note columns is refused at once."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 1)))
    (vidiot-gt-test--with-async
        (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
      (with-temp-buffer
        (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
        (search-forward "| 0 |  |")
        (backward-char 1)
        (insert "seen")
        (goto-char (point-min))
        (should-error (vidiot-gt-update-at-point) :type 'user-error)
        (should (null vidiot-gt-test--async-queue))
        (should (null (vidiot-gt-test--jobs)))))))

(ert-deftest vidiot-gt-test/summary-user-columns ()
  "Summaries have the same note columns; a third note flows to its list."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 3)))
    (vidiot-gt-test--with-summary-clock
      (with-temp-buffer
        (org-mode)
        (insert "* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n"
                "| 0 |  |  |  | 10:00 | 2026-11-20 | [[https://www.youtube.com/watch?v=a1][a1]] | a one |\n\n"
                "* S\n#+VIDIOT-GT_SUMMARY:\n"
                "| [[vidiot-gt:a1][A]] |  |  | third | 10:00 | 2026-11-20 | "
                "[[https://www.youtube.com/watch?v=a1][a1]] | a one |\n")
        (vidiot-gt-test--update-summary)
        (goto-char (point-min))
        (should (equal (vidiot-gt-test--first-row-cells)
                       '("0" "" "" "" "third" "" "10:00" "2026-11-20"
                         "[[https://www.youtube.com/watch?v=a1][a1]]" "a one")))))))

(ert-deftest vidiot-gt-test/summary-user-columns-refused ()
  "A summary table with more note columns than the option is not rebuilt."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 1)))
    (vidiot-gt-test--with-summary-clock
      (with-temp-buffer
        (org-mode)
        ;; Source, keyword, two notes: one note too many for the option.
        (let ((before (concat "* S\n#+VIDIOT-GT_SUMMARY:\n"
                              "| [[vidiot-gt:a1][A]] | news | x | y | 10:00 | 2026-11-20 | "
                              "[[https://www.youtube.com/watch?v=a1][a1]] | a one |\n")))
          (insert before)
          (should-error (vidiot-gt-test--update-summary) :type 'user-error)
          (should (equal (buffer-string) before)))))))

;;; Header rows and the type column

(ert-deftest vidiot-gt-test/list-table-has-a-header ()
  "A list table starts with a header naming its columns, and a separator."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--header-cells)
                     '("#" "status" "date" "notes" "type" "duration" "published" "video" "title")))
      (forward-line 2)
      (should (looking-at "|-"))
      (should (equal (mapcar #'car (vidiot-gt-test--types)) '("v3" "v2" "v1"))))))

(ert-deftest vidiot-gt-test/type-tells-streams-from-videos ()
  "A video the API reports live-streaming details for is a stream; the
details come in the same request as the durations."
  (vidiot-gt-test--with-live '("v2")
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--types)
                     '(("v3" "video") ("v2" "stream") ("v1" "video"))))
      (let ((videos-urls (seq-filter (lambda (u) (string-match-p "/videos" u)) urls)))
        (should (= (length videos-urls) 1))
        (should (string-match-p "part=contentDetails%2CliveStreamingDetails" (car videos-urls)))))))

(ert-deftest vidiot-gt-test/type-filter ()
  "`:type=stream' keeps the streams, `:type=video' the videos; `:newest'
counts only those kept."
  (dolist (case '((":type=stream" ("v2"))
                  (":type=video" ("v3" "v1"))
                  (":type=video :newest=1" ("v3"))))
    (vidiot-gt-test--with-live '("v2")
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx " (car case) "\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (mapcar #'car (vidiot-gt-test--types)) (cadr case)))))))

(ert-deftest vidiot-gt-test/type-param-values ()
  "`:type' takes video or stream."
  (should (equal (cadr (vidiot-gt--parse-directive-args "https://www.youtube.com/@x :type=stream"))
                 '((type . "stream"))))
  (should (equal (car (vidiot-gt--parse-directive-args "https://www.youtube.com/@x :type=short"))
                 nil))
  (should (equal (vidiot-gt--parse-summary-args ":type=video") '(t ((type . "video"))))))

(ert-deftest vidiot-gt-test/header-table-reads-by-name ()
  "With a header, columns are found by name, whatever their order."
  (with-temp-buffer
    (insert "| title | # | video | published | duration | type | date | notes |\n"
            "|-------+---+-------+------+----------+------+------+------|\n"
            "| T | 4 | [[https://www.youtube.com/watch?v=a][a]] | 2026-11-20 | 1:00 | stream | x | y |\n")
    (let ((row (car (vidiot-gt--parse-table (point-min) (point-max)))))
      (should (equal (cdr (assoc 'index row)) "4"))
      (should (equal (cdr (assoc 'title row)) "T"))
      (should (equal (cdr (assoc 'video-id row)) "a"))
      (should (equal (cdr (assoc 'type row)) "stream"))
      (should (equal (cdr (assoc 'notes row)) '("x" "y")))
      (should (equal (length (vidiot-gt--parse-table (point-min) (point-max))) 1)))))

(ert-deftest vidiot-gt-test/old-table-gets-a-header-and-keeps-its-notes ()
  "A table without a header is read as before, and rewritten with one."
  (vidiot-gt-test--with-live '("v2")
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
              (vidiot-gt-test--row-line "1" "seen" "v2" "two" "2026-11-26") "\n"
              (vidiot-gt-test--row-line "0" "" "v0" "zero" "2026-11-01") "\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (car (vidiot-gt-test--header-cells)) "#"))
      (should (equal (vidiot-gt-test--note
                      (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v2"))
                                (vidiot-gt-test--parsed-rows))
                      0)
                     "seen"))
      (should (equal (vidiot-gt-test--types)
                     '(("v3" "video") ("v2" "stream") ("v1" "video")))))))

(ert-deftest vidiot-gt-test/unknown-header-column-is-refused ()
  "A header with a column vidiot-gt does not know is refused; nothing is written."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (let ((before (concat "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
                            "| # | note | rating | type | duration | published | video | title |\n"
                            "|---+------+--------+------+----------+------+-------+-------|\n"
                            "| 0 |  | 5 | video | 10:00 | 2026-11-25 | "
                            "[[https://www.youtube.com/watch?v=v1][v1]] | one |\n")))
        (insert before)
        (goto-char (point-min))
        (let ((err (should-error (vidiot-gt-update-at-point) :type 'user-error)))
          (should (string-match-p "rating" (error-message-string err))))
        (should (equal (buffer-string) before))))))

(ert-deftest vidiot-gt-test/header-note-columns-follow-the-option ()
  "A header's note columns count against `vidiot-gt-user-column-names' like any."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 1)))
    (vidiot-gt-test--with-live nil
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
                "| # | date | notes | type | duration | published | video | title |\n"
                "|---+------+------+------+----------+------+-------+-------|\n"
                "| 0 |  |  | video | 10:00 | 2026-11-25 | "
                "[[https://www.youtube.com/watch?v=v1][v1]] | one |\n")
        (goto-char (point-min))
        (should-error (vidiot-gt-update-at-point) :type 'user-error))))
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 3)))
    (vidiot-gt-test--with-live nil
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (vidiot-gt-test--header-cells)
                       '("#" "status" "date" "notes" "extra" "type" "duration" "published" "video" "title")))))))

(ert-deftest vidiot-gt-test/summary-has-a-header-and-copies-the-type ()
  "A summary has its own header, and its rows carry their list's type."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert "* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a :keyword=news\n"
              "| # | date | notes | type | duration | published | video | title |\n"
              "|---+------+------+------+----------+------+-------+-------|\n"
              "| 0 |  |  | stream | 10:00 | 2026-11-20 | "
              "[[https://www.youtube.com/watch?v=a1][a1]] | a one |\n\n"
              "* S\n#+VIDIOT-GT_SUMMARY:\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--header-cells 1)
                     '("source" "keyword" "status" "date" "notes" "type" "duration" "published" "video" "title")))
      (should (equal (car (vidiot-gt-test--summary-cells))
                     '("[[vidiot-gt:a1][A]]" "news" "" "" "" "stream" "10:00" "2026-11-20"
                       "[[https://www.youtube.com/watch?v=a1][a1]]" "a one"))))))

(ert-deftest vidiot-gt-test/summary-type-filter ()
  "A summary's `:type' selects rows by their type."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert "* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n"
              "| # | date | notes | type | duration | published | video | title |\n"
              "|---+------+------+------+----------+------+-------+-------|\n"
              "| 1 |  |  | stream | 10:00 | 2026-11-21 | "
              "[[https://www.youtube.com/watch?v=a2][a2]] | a two |\n"
              "| 0 |  |  | video | 10:00 | 2026-11-20 | "
              "[[https://www.youtube.com/watch?v=a1][a1]] | a one |\n\n"
              "* S\n#+VIDIOT-GT_SUMMARY: :type=stream\n")
      (vidiot-gt-test--update-summary)
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("a2"))))))

;;; Table formats: `vidiot-gt-list-format', `vidiot-gt-summary-format', `:format'

(ert-deftest vidiot-gt-test/parse-format ()
  "A format is a list of field codes; unknown or repeated codes are refused."
  (should (equal (vidiot-gt--parse-format "%# %n %t %l %d %v %T")
                 '(index notes type duration date video title)))
  (should (equal (vidiot-gt--parse-format "%s %k %n %v") '(source keyword notes video)))
  (should-error (vidiot-gt--parse-format "%# %x %v") :type 'user-error)
  (should-error (vidiot-gt--parse-format "%# %v %v") :type 'user-error))

(ert-deftest vidiot-gt-test/format-widths ()
  "A code may carry a width, <N>; the fields are the same, and the
widths come in field order, nil for a field without one."
  (should (equal (vidiot-gt--parse-format "%# %n<8> %v %T<40>") '(index notes video title)))
  (should (equal (vidiot-gt--format-widths "%# %n<8> %v %T<40>") '(nil 8 nil 40)))
  (should-error (vidiot-gt--parse-format "%# %v %T<x>") :type 'user-error))

(ert-deftest vidiot-gt-test/default-formats-narrow-the-long-columns ()
  "By default org shows titles 40 columns wide, and a summary's source 30."
  (should (equal (car (last (vidiot-gt--format-widths vidiot-gt-list-format))) 40))
  (should (equal (car (last (vidiot-gt--format-widths vidiot-gt-summary-format))) 40))
  (should (equal (car (vidiot-gt--format-widths vidiot-gt-summary-format)) 30)))

(defun vidiot-gt-test--cookie-rows ()
  "Return the cells of every width-cookie row in the buffer's tables."
  (save-excursion
    (goto-char (point-min))
    (let (acc)
      (while (re-search-forward "^|.*<[0-9]+>.*|$" nil t)
        (push (mapcar #'string-trim
                      (split-string (match-string-no-properties 0) "|" t))
              acc))
      (nreverse acc))))

(ert-deftest vidiot-gt-test/format-widths-write-a-cookie-row ()
  "A format with widths writes one org width-cookie row under the header:
org shows the column narrowed, the cells keep their text.  The row is
not read as a video, and an update writes it again, once."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx"
              " :format=\"%# %n<8> %v %T<30>\"\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--cookie-rows) '(("" "<8>" "<8>" "" "<30>"))))
      (should (= (length (vidiot-gt-test--parsed-rows)) 3))
      (goto-char (point-min))
      (search-forward "| 2 |")
      (insert " seen")
      (vidiot-gt-update-at-point t)
      (should (equal (vidiot-gt-test--cookie-rows) '(("" "<8>" "<8>" "" "<30>"))))
      (should (= (length (vidiot-gt-test--parsed-rows)) 3))
      (should (equal (vidiot-gt-test--note
                      (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v3"))
                                (vidiot-gt-test--parsed-rows))
                      0)
                     "seen")))))

(ert-deftest vidiot-gt-test/list-format-orders-the-columns ()
  "The list format chooses the columns and their order; the table reads back."
  (let ((vidiot-gt-list-format "%T %# %n %l %d %v"))
    (vidiot-gt-test--with-live nil
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (vidiot-gt-test--header-cells)
                       '("title" "#" "date" "notes" "duration" "published" "video")))
        (should (equal (vidiot-gt-test--first-row-cells)
                       '("three" "2" "" "" "10:00" "2026-11-27"
                         "[[https://www.youtube.com/watch?v=v3][v3]]")))
        ;; A note written in the reordered table survives the next update.
        (goto-char (point-min))
        (search-forward "| three | 2 |")
        (insert " seen")
        (vidiot-gt-update-at-point t)
        (should (equal (vidiot-gt-test--note
                        (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v3"))
                                  (vidiot-gt-test--parsed-rows))
                        0)
                       "seen"))))))

(ert-deftest vidiot-gt-test/format-param-overrides-the-option ()
  "`:format' on a directive sets that table's columns."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx"
              " :format=\"%# %v %n %T\"\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--header-cells) '("#" "video" "date" "notes" "title"))))))

(ert-deftest vidiot-gt-test/format-field-a-table-lacks-is-empty ()
  "A field the table does not have, such as a keyword in a list, is empty."
  (let ((vidiot-gt-list-format "%# %k %n %v %T"))
    (vidiot-gt-test--with-live nil
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (vidiot-gt-test--header-cells)
                       '("#" "keyword" "date" "notes" "video" "title")))
        (should (equal (nth 1 (vidiot-gt-test--first-row-cells)) ""))))))

(ert-deftest vidiot-gt-test/format-must-keep-the-video-notes-and-index ()
  "A format without the video link, the notes, or a list's index is refused,
before anything is fetched."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (dolist (bad '("%# %n %T" "%# %t %v %T" "%n %v %T"))
      (vidiot-gt-test--directive-should-error
       (format "https://www.youtube.com/playlist?list=PL_TEST :format=\"%s\"" bad))))
  ;; Without note columns, the format needs no %n.
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 0)))
    (should (equal (vidiot-gt-test--ids-after-update
                    "https://www.youtube.com/playlist?list=PL_TEST :format=\"%# %v %T\""
                    (vidiot-gt-test--fake-videos vidiot-gt-test--three-videos))
                   '("v1" "v2" "v3")))))

(ert-deftest vidiot-gt-test/summary-format ()
  "The summary format, or a summary's `:format', sets its columns."
  (vidiot-gt-test--with-summary-clock
    (let ((vidiot-gt-summary-format "%T %s %n %v"))
      (with-temp-buffer
        (vidiot-gt-test--two-lists)
        (insert "* S\n#+VIDIOT-GT_SUMMARY: :newest=1\n")
        (vidiot-gt-test--update-summary)
        (should (equal (vidiot-gt-test--header-cells 2) '("title" "source" "date" "notes" "video")))
        (should (equal (car (vidiot-gt-test--summary-cells))
                       '("b two" "[[vidiot-gt:b2][B]]" "" ""
                         "[[https://www.youtube.com/watch?v=b2][b2]]")))))
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :newest=1 :format=\"%s %n %v\"\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--header-cells 2) '("source" "date" "notes" "video"))))))

(ert-deftest vidiot-gt-test/summary-note-keeps-its-list-format ()
  "A note a summary copies into a list is written in that list's format."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert "* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a :format=\"%T %# %n %v\"\n"
              "| title | # | date | notes | video |\n"
              "|-------+---+------+------+-------|\n"
              "| a one | 0 |  |  | [[https://www.youtube.com/watch?v=a1][a1]] |\n\n"
              "* S\n#+VIDIOT-GT_SUMMARY:\n"
              (vidiot-gt-test--summary-line "[[vidiot-gt:a1][A]]" "watch" "a1" "a one" "2026-11-20")
              "\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--header-cells) '("title" "#" "date" "notes" "video")))
      (should (equal (vidiot-gt-test--first-row-cells)
                     '("a one" "0" "watch" "" "[[https://www.youtube.com/watch?v=a1][a1]]"))))))

(ert-deftest vidiot-gt-test/changing-the-format-rewrites-the-table ()
  "After the format changes, the table is read by its header and written in
the new format, its notes kept."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx"
              " :format=\"%T %v %n %#\"\n"
              ;; Written in the default format, with a note on v2.
              "| # | date | notes | type | duration | published | video | title |\n"
              "|---+------+------+------+----------+------+-------+-------|\n"
              "| 1 | seen |  | video | 10:00 | 2026-11-26 | "
              "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--header-cells) '("title" "video" "date" "notes" "#")))
      (should (member '("two" "[[https://www.youtube.com/watch?v=v2][v2]]" "seen" "" "1")
                      (mapcar (lambda (line) (mapcar #'string-trim (split-string line "|" t)))
                              (seq-filter (lambda (l) (string-match-p "\\[\\[" l))
                                          (split-string (buffer-string) "\n" t))))))))

(ert-deftest vidiot-gt-test/format-param-parses ()
  "`:format' takes a quoted format, on lists and summaries."
  (should (equal (cadr (vidiot-gt--parse-directive-args
                        "https://www.youtube.com/@x :format=\"%# %n %v %T\""))
                 '((format . "%# %n %v %T"))))
  (should (equal (vidiot-gt--parse-summary-args ":format=\"%s %n %v\"")
                 '(t ((format . "%s %n %v"))))))

;;; Headings the user changed, and rule lines

(ert-deftest vidiot-gt-test/renamed-headings-are-kept-after-asking ()
  "Headings that do not match, over the format's columns: after asking,
the table is read by the format and its headings stay as they are."
  (vidiot-gt-test--with-live nil
    (vidiot-gt-test--answering t
      (with-temp-buffer
        (vidiot-gt-test--custom-heading-buffer)
        (vidiot-gt-update-at-point)
        (should (= asked 1))
        (should (equal (vidiot-gt-test--header-cells)
                       '("#" "status" "watched" "note" "type" "duration" "published" "video" "title")))
        (should (equal (vidiot-gt-test--note
                        (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v2"))
                                  (vidiot-gt--parse-table-positionally-for-test))
                        0)
                       "yes"))
        ;; Nothing is remembered: the next update asks again.
        (vidiot-gt-update-at-point)
        (should (= asked 2))))))

(ert-deftest vidiot-gt-test/renamed-headings-refused-is-not-written ()
  "Answering no leaves the table alone, and nothing is fetched."
  (vidiot-gt-test--with-live nil
    (vidiot-gt-test--answering nil
      (with-temp-buffer
        (vidiot-gt-test--custom-heading-buffer)
        (let ((before (buffer-string)))
          (should-error (vidiot-gt-update-at-point) :type 'user-error)
          (should (equal (buffer-string) before))
          (should (null urls)))))))

(ert-deftest vidiot-gt-test/renamed-headings-over-other-columns-is-an-error ()
  "An unknown heading on a table whose columns differ from the format is an
error, with no question."
  (vidiot-gt-test--with-live nil
    (vidiot-gt-test--answering t
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
                "| # | watched | video | title |\n"
                "|---+---------+-------+-------|\n"
                "| 1 | yes | [[https://www.youtube.com/watch?v=v2][v2]] | two |\n")
        (goto-char (point-min))
        (should-error (vidiot-gt-update-at-point) :type 'user-error)
        (should (= asked 0))))))

(ert-deftest vidiot-gt-test/heading-errors ()
  "A known heading twice, a needed column missing, or a heading line without
its separator is an error."
  (vidiot-gt-test--with-live nil
    (vidiot-gt-test--answering t
      (dolist (table (list
                      (concat "| # | date | notes | published | published | video | title |\n"
                              "|---+------+------+------+------+-------+-------|\n"
                              "| 1 |  |  | 2026-11-26 | 2026-11-26 | "
                              "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n")
                      (concat "| # | date | notes | type | duration | published | title |\n"
                              "|---+------+------+------+----------+------+-------|\n"
                              "| 1 |  |  | video | 10:00 | 2026-11-26 | two |\n")
                      (concat "| # | date | notes | type | duration | published | video | title |\n"
                              "| 1 |  |  | video | 10:00 | 2026-11-26 | "
                              "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n")))
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n" table)
          (goto-char (point-min))
          (let ((before (buffer-string)))
            (should-error (vidiot-gt-update-at-point) :type 'user-error)
            (should (equal (buffer-string) before))))))))

(ert-deftest vidiot-gt-test/extra-cells-are-dropped-after-asking ()
  "A row with more cells than its header: after asking, the extra cells go."
  (dolist (answer '(t nil))
    (vidiot-gt-test--with-live nil
      (vidiot-gt-test--answering answer
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
                  "| # | date | notes | type | duration | published | video | title |\n"
                  "|---+------+------+------+----------+------+-------+-------|\n"
                  "| 1 |  |  | video | 10:00 | 2026-11-26 | "
                  "[[https://www.youtube.com/watch?v=v2][v2]] | two | stray |\n")
          (goto-char (point-min))
          (let ((before (buffer-string)))
            (if answer
                (progn (vidiot-gt-update-at-point)
                       (should (= asked 1))
                       (should-not (string-match-p "stray" (buffer-string))))
              (should-error (vidiot-gt-update-at-point) :type 'user-error)
              (should (equal (buffer-string) before)))))))))

(ert-deftest vidiot-gt-test/rule-lines-stay-between-their-rows ()
  "A rule line in the body stays between the same two rows, in either order."
  (dolist (case '(("" (v3 v2 rule v1))
                  (" :reverse=t" (v1 rule v2 v3))))
    (vidiot-gt-test--with-live nil
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx" (car case) "\n"
                "| # | date | notes | type | duration | published | video | title |\n"
                "|---+------+------+------+----------+------+-------+-------|\n"
                "| 1 |  |  | video | 10:00 | 2026-11-26 | [[https://www.youtube.com/watch?v=v2][v2]] | two |\n"
                "|---+------+------+------+----------+------+-------+-------|\n"
                "| 0 |  |  | video | 10:00 | 2026-11-25 | [[https://www.youtube.com/watch?v=v1][v1]] | one |\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point t)
        (should (equal (vidiot-gt-test--table-lines)
                       (mapcar (lambda (x) (if (eq x 'rule) 'rule (symbol-name x)))
                               (cadr case))))))))

(ert-deftest vidiot-gt-test/async-asks-before-the-work ()
  "In the background the question comes at the start; the write does not ask."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (vidiot-gt-test--answering t
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx\n"
                vidiot-gt-test--custom-heading-table)
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (= asked 1))
        (vidiot-gt-test--drain)
        (should (= asked 1))
        (should (null (vidiot-gt-test--jobs)))
        (should (equal (car (vidiot-gt-test--header-cells)) "#"))
        (should (equal (nth 2 (vidiot-gt-test--header-cells)) "watched"))))))

(ert-deftest vidiot-gt-test/questions-in-batch-are-errors ()
  "Batch Emacs cannot ask, so a question is an error there."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (vidiot-gt-test--custom-heading-buffer)
      (should-error (vidiot-gt-update-at-point) :type 'user-error))))

(ert-deftest vidiot-gt-test/summary-asks-before-rewriting-a-list ()
  "A summary that would rewrite a list with renamed headings asks first;
no means the summary is not rebuilt."
  (dolist (answer '(nil t))
    (vidiot-gt-test--with-summary-clock
      (vidiot-gt-test--answering answer
        (with-temp-buffer
          (org-mode)
          (insert "* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n"
                  "| # | status | watched | note | type | duration | published | video | title |\n"
                  "|---+--------+---------+------+------+----------+------+-------+-------|\n"
                  "| 0 |  |  |  | video | 10:00 | 2026-11-20 | "
                  "[[https://www.youtube.com/watch?v=a1][a1]] | a one |\n\n"
                  "* S\n#+VIDIOT-GT_SUMMARY:\n"
                  (vidiot-gt-test--summary-line "[[vidiot-gt:a1][A]]" "liked" "a1" "a one" "2026-11-20")
                  "\n")
          (let ((before (buffer-string)))
            (if (not answer)
                (progn (should-error (vidiot-gt-test--update-summary) :type 'user-error)
                       (should (equal (buffer-string) before)))
              (vidiot-gt-test--update-summary)
              (should (>= asked 1))
              (should (equal (nth 2 (vidiot-gt-test--header-cells)) "watched"))
              (should (equal (vidiot-gt-test--source-note "a1") "liked")))))))))

(ert-deftest vidiot-gt-test/update-all-asks-each-question-once ()
  "One `update-all' asks a question once, though both a summary and the
list itself read that list."
  (vidiot-gt-test--with-live nil
    (vidiot-gt-test--answering t
      (with-temp-buffer
        (org-mode)
        (insert "* S\n#+VIDIOT-GT_SUMMARY:\n\n"
                "* X\n#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
                vidiot-gt-test--custom-heading-table)
        (vidiot-gt-update-all)
        (should (= asked 1))))))

;;; The status field

(ert-deftest vidiot-gt-test/status-column-in-lists-and-summaries ()
  "Lists have a status column after the index, summaries after the keyword."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--header-cells)
                     '("#" "status" "date" "notes" "type" "duration" "published" "video" "title")))))
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY:\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--header-cells 2)
                     '("source" "keyword" "status" "date" "notes" "type" "duration"
                       "published" "video" "title"))))))

(ert-deftest vidiot-gt-test/table-without-status-gains-the-column ()
  "A table written before the status field is read by name and gains the
column on its next update, with no question; its notes are kept."
  (vidiot-gt-test--with-live nil
    (vidiot-gt-test--answering t
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
                "| # | date | notes | type | duration | published | video | title |\n"
                "|---+------+-------+------+----------+-----------+-------+-------|\n"
                "| 1 | 2026-11-28 | fun | video | 10:00 | 2026-11-26 | "
                "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (= asked 0))
        (should (equal (nth 1 (vidiot-gt-test--header-cells)) "status"))
        (should (equal (cdr (assoc 'notes (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v2"))
                                                    (vidiot-gt-test--parsed-rows))))
                       '("2026-11-28" "fun")))))))

(ert-deftest vidiot-gt-test/status-is-kept-and-keeps-its-row ()
  "A status survives the update, and keeps a row the fetch no longer has."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
              vidiot-gt-test--status-table)
      (goto-char (point-min))
      (vidiot-gt-update-at-point t)
      (should (equal (vidiot-gt-test--status-of "v2") "w"))
      (should (equal (vidiot-gt-test--status-of "gone") "i"))
      (should (equal (vidiot-gt-test--status-of "v1") "")))))

(ert-deftest vidiot-gt-test/format-without-status-refuses-a-table-with-one ()
  "A format may leave out %S, but not for a table where a row has a status."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx"
              " :format=\"%# %n %v %T\"\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should-not (member "status" (vidiot-gt-test--header-cells)))))
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (let ((before (concat "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx"
                            " :format=\"%# %n %v %T\"\n"
                            vidiot-gt-test--status-table)))
        (insert before)
        (goto-char (point-min))
        (should-error (vidiot-gt-update-at-point) :type 'user-error)
        (should (equal (buffer-string) before))))))

(ert-deftest vidiot-gt-test/summary-status-flows-to-its-list ()
  "A status set in a summary is copied to its list when the list has none;
a different one there keeps the summary row, marked."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert "* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n"
              "| # | status | date | notes | type | duration | published | video | title |\n"
              "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
              "| 1 |  |  |  | video | 10:00 | 2026-11-21 | [[https://www.youtube.com/watch?v=a2][a2]] | a two |\n"
              "| 0 | l |  |  | video | 10:00 | 2026-11-20 | [[https://www.youtube.com/watch?v=a1][a1]] | a one |\n\n"
              "* S\n#+VIDIOT-GT_SUMMARY:\n"
              "| source | keyword | status | date | notes | type | duration | published | video | title |\n"
              "|--------+---------+--------+------+-------+------+----------+-----------+-------+-------|\n"
              "| [[vidiot-gt:a2][A]] |  | w |  |  | video | 10:00 | 2026-11-21 | "
              "[[https://www.youtube.com/watch?v=a2][a2]] | a two |\n"
              "| [[vidiot-gt:a1][A]] |  | p |  |  | video | 10:00 | 2026-11-20 | "
              "[[https://www.youtube.com/watch?v=a1][a1]] | a one |\n")
      (vidiot-gt-test--update-summary)
      ;; a2: the list had no status, so it gets the summary's.
      (let ((list-rows (save-excursion
                         (goto-char (point-min))
                         (re-search-forward "^#\\+VIDIOT-GT_LIST:")
                         (cdr (vidiot-gt--table-at-directive))))
            (summary (vidiot-gt-test--summary-cells)))
        (should (equal (cdr (assoc 'status (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "a2"))
                                                     list-rows)))
                       "w"))
        ;; a1: the list says l, the summary p: the summary row stays, marked.
        (should (equal (cdr (assoc 'status (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "a1"))
                                                     list-rows)))
                       "l"))
        (should (seq-some (lambda (cells) (and (string-prefix-p "⚠" (car cells))
                                               (equal (nth 2 cells) "p")))
                          summary))))))

(ert-deftest vidiot-gt-test/status-codes ()
  "The status codes, upper or lower case alike; other text has no code."
  (dolist (case '(("w" watched) ("W" watched) ("i" ignore) ("p" in-progress)
                  ("l" later) ("d" dropped) ("F" favourite) ("" nil) ("seen it" nil)))
    (should (equal (vidiot-gt--status-code (car case)) (cadr case)))))

(ert-deftest vidiot-gt-test/status-is-not-a-user-column-name ()
  "`status' is vidiot-gt's own column name."
  (let ((vidiot-gt-user-column-names '("status" "notes")))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (error "should not have been called"))))
      (vidiot-gt-test--directive-should-error "https://www.youtube.com/playlist?list=PL_TEST"))))

;;; User columns placed one by one: %n1 %n2

(ert-deftest vidiot-gt-test/parse-format-user-columns-one-by-one ()
  "`%nK' names the K-th user column."
  (should (equal (vidiot-gt--parse-format "%# %n2 %v %n1 %T")
                 '(index (note . 2) video (note . 1) title)))
  (should (equal (vidiot-gt--parse-format "%# %n12 %v") '(index (note . 12) video))))

(ert-deftest vidiot-gt-test/user-columns-placed-apart ()
  "Columns placed apart are written where the format puts them, and read
back into the right note."
  (let ((vidiot-gt-list-format "%# %n2 %S %v %n1 %T"))
    (vidiot-gt-test--with-live nil
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (vidiot-gt-test--header-cells)
                       '("#" "notes" "status" "video" "date" "title")))
        ;; Write a date and a note into v3's row, then update again.
        (goto-char (point-min))
        (re-search-forward "^| 2 |")
        (let ((cells (vidiot-gt--line-cells)))
          (goto-char (nth 1 (nth 1 cells)))   ; the notes cell
          (insert "fun")
          (goto-char (nth 1 (nth 4 (vidiot-gt--line-cells)))) ; the date cell
          (insert "2026-11-29"))
        (vidiot-gt-update-at-point)
        (should (equal (cdr (assoc 'notes (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v3"))
                                                    (vidiot-gt-test--parsed-rows))))
                       '("2026-11-29" "fun")))))))

(ert-deftest vidiot-gt-test/user-columns-one-by-one-must-all-be-there ()
  "With %nK every user column appears once; mixing %n with %nK, or a K beyond
the columns, is refused."
  (dolist (bad '("%# %n1 %v %T"            ; notes missing
                 "%# %n %n1 %v %T"          ; mixed
                 "%# %n1 %n2 %n3 %v %T"     ; K beyond the two columns
                 "%# %n1 %n1 %n2 %v %T"))   ; twice
    (should-error (vidiot-gt--format-fields bad nil) :type 'user-error)))

(ert-deftest vidiot-gt-test/summary-user-columns-one-by-one ()
  "Summaries place user columns one by one too."
  (vidiot-gt-test--with-summary-clock
    (let ((vidiot-gt-summary-format "%s %n2 %v %n1"))
      (with-temp-buffer
        (vidiot-gt-test--two-lists)
        (insert "* S\n#+VIDIOT-GT_SUMMARY: :newest=1\n")
        (vidiot-gt-test--update-summary)
        (should (equal (vidiot-gt-test--header-cells 2) '("source" "notes" "video" "date")))))))

;;; Tables are written as plain text

(ert-deftest vidiot-gt-test/aligned-table-has-no-text-properties ()
  "The table text carries no properties: Org's alignment in the temporary
buffer (display spaces in Org 10) must not travel into the user's buffer."
  (let ((text (vidiot-gt--aligned-table
               (list (vidiot-gt-test--mkrow "0" "" "" "v1" "one")))))
    (should (equal (object-intervals text) nil))))

(ert-deftest vidiot-gt-test/written-table-has-no-display-properties ()
  "A table written into a buffer has no display properties from vidiot-gt."
  (vidiot-gt-test--with-live nil
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should-not (text-property-not-all (point-min) (point-max) 'display nil)))))

;;; vidiot-gt-util-test.el ends here
