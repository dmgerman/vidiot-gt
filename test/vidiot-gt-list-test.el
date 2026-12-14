;;; vidiot-gt-list-test.el --- Tests of vidiot-gt-list  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; This file is part of vidiot-gt.  See LICENSE.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; See vidiot-gt-test-helpers.el.

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'vidiot-gt-test-helpers)

;;; Buffer-level flow with mocked fetch

(ert-deftest vidiot-gt-test/update-at-point-inserts-table ()
  (let ((fetched (vidiot-gt-test--fake-fetched '("v1" "v2"))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (vidiot-gt-test--seed-buffer
         "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST"
         nil)
        (vidiot-gt-update-all)
        (goto-char (point-min))
        (should (search-forward "| 0 " nil t))
        (should (search-forward "v1" nil t))
        (goto-char (point-min))
        (should (search-forward "| 1 " nil t))
        (should (search-forward "v2" nil t))))))

(ert-deftest vidiot-gt-test/table-is-aligned-after-update ()
  "The inserted table is realigned, so every row has the same width."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v1" "2026-01-01" "short")
                   ("v2" "2026-01-02" "a considerably longer video title")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (goto-char (point-min))
      ;; The short title is padded out to the width of the long one,
      ;; which only happens if the table was realigned.
      (should (re-search-forward "| short +|$" nil t))
      (goto-char (point-min))
      (should (re-search-forward "| a considerably longer video title |$" nil t)))))

;;; Interactive `vidiot-gt-update-at-point'

(ert-deftest vidiot-gt-test/update-at-point-cmd-on-directive-line ()
  "Called with point on the directive line, the command updates that table."
  (let ((fetched (vidiot-gt-test--fake-fetched '("v1" "v2"))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        ;; Newest first: v2 above v1.
        (goto-char (point-min))
        (should (search-forward "v2" nil t))
        (should (search-forward "v1" nil t))))))

(ert-deftest vidiot-gt-test/update-at-point-cmd-from-table-body ()
  "Point inside the table immediately below its directive: the command
walks up to `org-table-begin' and finds the directive on the previous line."
  (let ((fetched (vidiot-gt-test--fake-fetched '("v1" "v2"))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
        (insert "| 0 |  |  | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v1][v1]] | stale-1 |\n")
        (insert "| 1 |  |  | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v2][v2]] | stale-2 |\n")
        ;; Put point on the second table row (well inside the table body).
        (forward-line -1)
        (vidiot-gt-update-at-point)
        ;; Newest first: v2 above v1.
        (goto-char (point-min))
        (should (search-forward "T-v2" nil t))
        (should (search-forward "T-v1" nil t))))))

(ert-deftest vidiot-gt-test/ctrl-c-ctrl-c-on-directive-line ()
  "With the hook installed, C-c C-c on a directive line updates its table."
  (let ((fetched (vidiot-gt-test--fake-fetched '("v1" "v2")))
        (org-ctrl-c-ctrl-c-hook '(vidiot-gt-ctrl-c-ctrl-c)))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST :newest=2\n")
        (goto-char (point-min))
        (org-ctrl-c-ctrl-c)
        ;; Newest first: v2 above v1.
        (goto-char (point-min))
        (should (search-forward "v2" nil t))
        (should (search-forward "v1" nil t))))))

(ert-deftest vidiot-gt-test/ctrl-c-ctrl-c-declines-elsewhere ()
  "Off a directive line the hook returns nil and makes no fetch, so a
table under a directive is left for Org to realign."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (&rest _) (error "Unexpected fetch"))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      (insert "| 0 |  |  | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v1][v1]] | t |\n")
      (forward-line -1)
      (should-not (vidiot-gt-ctrl-c-ctrl-c)))))

(ert-deftest vidiot-gt-test/update-at-point-cmd-errors-when-none ()
  "Point outside any directive/table combination signals a user-error."
  (with-temp-buffer
    (org-mode)
    (insert "* Just a heading\n\nSome text, no directive here.\n")
    (goto-char (point-max))
    (should-error (vidiot-gt-update-at-point) :type 'user-error)))

(ert-deftest vidiot-gt-test/update-at-point-cmd-errors-when-table-detached ()
  "A table whose immediate predecessor line is not a directive is rejected,
even if a matching directive exists further up in the buffer."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      ;; A blank line breaks the association -- the table below is no
      ;; longer immediately preceded by the directive.
      (insert "\n")
      (insert "| 0 |  |  | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v1][v1]] | orphan |\n")
      (forward-line -1)
      (should-error (vidiot-gt-update-at-point) :type 'user-error))))

(ert-deftest vidiot-gt-test/update-at-point-cmd-errors-when-only-random-text ()
  "Point on random prose (no table, no directive) signals user-error."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      (insert "| 0 |  |  | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v1][v1]] | x |\n")
      (insert "\n")
      (insert "Some prose well below the table.\n")
      (goto-char (point-max))
      (should-error (vidiot-gt-update-at-point) :type 'user-error))))

;;; Offset directive

(ert-deftest vidiot-gt-test/offset-directive-shifts-indices ()
  "`:offset=N' skips the first N fetched videos and starts the index at N."
  (let ((fetched (vidiot-gt-test--fake-fetched '("v1" "v2" "v3" "v4" "v5"))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:offset=2\n")
        (vidiot-gt-update-all)
        (let* ((rows (vidiot-gt-test--rows-by-index)))
          (should (equal (length rows) 3))
          (should (equal (cdr (assoc 'index (nth 0 rows))) "2"))
          (should (equal (cdr (assoc 'video-id (nth 0 rows))) "v3"))
          (should (equal (cdr (assoc 'index (nth 2 rows))) "4"))
          (should (equal (cdr (assoc 'video-id (nth 2 rows))) "v5")))))))

(ert-deftest vidiot-gt-test/offset-zero-behaves-like-none ()
  "`:offset=0' is a no-op: indices start at 0, all videos included."
  (let ((fetched (vidiot-gt-test--fake-fetched '("v1" "v2"))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:offset=0\n")
        (vidiot-gt-update-all)
        (goto-char (point-min))
        (should (search-forward "| 0 " nil t))
        (should (search-forward "v1" nil t))
        (goto-char (point-min))
        (should (search-forward "| 1 " nil t))
        (should (search-forward "v2" nil t))))))

(ert-deftest vidiot-gt-test/offset-with-space-before-colon ()
  "URL followed by whitespace then `:offset=N' is accepted."
  (let ((fetched (vidiot-gt-test--fake-fetched '("v1" "v2" "v3"))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST :offset=1\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (goto-char (point-min))
        ;; First row must be v2 at index 1 (v1 skipped).
        (should (search-forward "| 1 " nil t))
        (should (search-forward "v2" nil t))))))

;;; Malformed directive rejection

(ert-deftest vidiot-gt-test/directive-rejects-offset-with-space-instead-of-equals ()
  "`:offset 0' (space, not `=') is rejected before any API call is made."
  ;; Stub the fetch so a false-positive (silently reaching the API) shows
  ;; up as a distinct assertion failure, not a network timeout.
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :offset 0")))

(ert-deftest vidiot-gt-test/directive-rejects-trailing-garbage ()
  "A trailing extra token after the URL is rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST junk")))

(ert-deftest vidiot-gt-test/directive-rejects-trailing-garbage-after-offset ()
  "A trailing token after a well-formed `:offset=N' is rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:offset=0 junk")))

(ert-deftest vidiot-gt-test/directive-rejects-non-numeric-offset ()
  "`:offset=abc' is rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:offset=abc")))

(ert-deftest vidiot-gt-test/extract-playlist-id-stops-at-whitespace ()
  "Playlist-ID extraction never swallows trailing whitespace or offset text."
  (should (equal (vidiot-gt--extract-playlist-id
                  "https://www.youtube.com/playlist?list=PLABC123 :offset 0")
                 "PLABC123"))
  (should (equal (vidiot-gt--extract-playlist-id
                  "https://www.youtube.com/playlist?list=PLABC123:offset=5")
                 "PLABC123")))

;;; :min-length filter

(ert-deftest vidiot-gt-test/min-length-filters-short-videos ()
  "`:min-length=30' drops videos under 30 minutes and keeps the rest."
  (let ((fetched (vidiot-gt-test--fake-videos-with-durations
                  '(("v1" "PT5M") ("v2" "PT45M") ("v3" "PT10M")
                    ("v4" "PT1H") ("v5" "PT20M") ("v6" "PT35M")))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:min-length=30\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (let* ((rows (vidiot-gt-test--rows-by-index))
               (ids (mapcar (lambda (r) (cdr (assoc 'video-id r))) rows)))
          (should (equal ids '("v2" "v4" "v6"))))))))

(ert-deftest vidiot-gt-test/min-length-preserves-positional-indices ()
  "Surviving videos keep their original playlist positions as their index."
  (let ((fetched (vidiot-gt-test--fake-videos-with-durations
                  '(("v1" "PT5M") ("v2" "PT45M") ("v3" "PT10M")
                    ("v4" "PT1H") ("v5" "PT20M") ("v6" "PT35M")))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:min-length=30\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (let* ((rows (vidiot-gt-test--parsed-rows))
               (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r))
                               rows)))
          (should (equal (cdr (assoc 'index (cdr (assoc "v2" by-vid)))) "1"))
          (should (equal (cdr (assoc 'index (cdr (assoc "v4" by-vid)))) "3"))
          (should (equal (cdr (assoc 'index (cdr (assoc "v6" by-vid)))) "5")))))))

(ert-deftest vidiot-gt-test/min-length-combined-with-offset ()
  "Offset applies first; indices come from the offset-adjusted position."
  (let ((fetched (vidiot-gt-test--fake-videos-with-durations
                  '(("v1" "PT5M")  ; skipped by offset
                    ("v2" "PT45M") ; skipped by offset
                    ("v3" "PT10M") ; filtered by min-length
                    ("v4" "PT1H")  ; kept at index 3
                    ("v5" "PT20M") ; filtered by min-length
                    ("v6" "PT35M"))))) ; kept at index 5
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:offset=2:min-length=30\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (let* ((rows (vidiot-gt-test--parsed-rows))
               (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r))
                               rows)))
          (should (equal (length rows) 2))
          (should (equal (cdr (assoc 'index (cdr (assoc "v4" by-vid)))) "3"))
          (should (equal (cdr (assoc 'index (cdr (assoc "v6" by-vid)))) "5")))))))

(ert-deftest vidiot-gt-test/min-length-param-order-does-not-matter ()
  "Params can appear in either order after the URL."
  (let ((fetched (vidiot-gt-test--fake-videos-with-durations
                  '(("v1" "PT5M") ("v2" "PT45M") ("v3" "PT1H")))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:min-length=30:offset=1\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (let* ((rows (vidiot-gt-test--rows-by-index))
               (ids (mapcar (lambda (r) (cdr (assoc 'video-id r))) rows)))
          (should (equal ids '("v2" "v3"))))))))

(ert-deftest vidiot-gt-test/min-length-excludes-unknown-duration ()
  "A video whose duration is nil is excluded when a filter is active."
  (let ((fetched (vidiot-gt-test--fake-videos-with-durations
                  '(("v1" "PT45M") ("v2" nil) ("v3" "PT1H")))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:min-length=30\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (let* ((rows (vidiot-gt-test--rows-by-index))
               (ids (mapcar (lambda (r) (cdr (assoc 'video-id r))) rows)))
          (should (equal ids '("v1" "v3"))))))))

(ert-deftest vidiot-gt-test/min-length-zero-includes-everything ()
  "`:min-length=0' is a no-op: all videos included, unknown duration too."
  (let ((fetched (vidiot-gt-test--fake-videos-with-durations
                  '(("v1" "PT1M") ("v2" nil) ("v3" "PT2M")))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:min-length=0\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (let* ((rows (vidiot-gt-test--rows-by-index))
               (ids (mapcar (lambda (r) (cdr (assoc 'video-id r))) rows)))
          (should (equal ids '("v1" "v2" "v3"))))))))

(ert-deftest vidiot-gt-test/min-length-filtered-videos-with-old-notes-marked-na ()
  "Videos filtered out but present in the old table stay, with today's index."
  (let ((fetched (vidiot-gt-test--fake-videos-with-durations
                  '(("v-long" "PT45M") ("v-short" "PT5M")))))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:min-length=30\n")
        (insert "| 0 | oldnote | | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v-short][v-short]] | stale |\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (let* ((rows (vidiot-gt-test--parsed-rows))
               (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r))
                               rows)))
          ;; The long one is kept.
          (should (equal (cdr (assoc 'index (cdr (assoc "v-long" by-vid)))) "0"))
          ;; The short one is preserved with its annotation, and the
          ;; index the fetch gave it.
          (let ((s (cdr (assoc "v-short" by-vid))))
            (should s)
            (should (equal (cdr (assoc 'index s)) "1"))
            (should (equal (vidiot-gt-test--note s 0) "oldnote"))))))))

;;; :min-length malformed directive rejection

(ert-deftest vidiot-gt-test/directive-rejects-min-length-with-space ()
  "`:min-length 30' (space, not `=') is rejected, mirroring `:offset'."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :min-length 30")))

(ert-deftest vidiot-gt-test/directive-rejects-non-numeric-min-length ()
  "`:min-length=abc' is rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:min-length=abc")))

(ert-deftest vidiot-gt-test/directive-rejects-misspelled-param ()
  "A misspelled name is refused, not ignored as part of the URL."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (dolist (bad '("https://www.youtube.com/playlist?list=PL_TEST:offst=5"
                   "https://www.youtube.com/playlist?list=PL_TEST:newst=5"
                   "https://www.youtube.com/playlist?list=PL_TEST:minlength=5"))
      (vidiot-gt-test--directive-should-error bad))))

(ert-deftest vidiot-gt-test/directive-rejects-wrong-case-param ()
  "`:Offset=5' is refused: parameter names are lower case."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (dolist (bad '("https://www.youtube.com/playlist?list=PL_TEST:Offset=5"
                   "https://www.youtube.com/playlist?list=PL_TEST:NEWEST=5"
                   "https://www.youtube.com/playlist?list=PL_TEST :Since=20260101"))
      (vidiot-gt-test--directive-should-error bad))))

(ert-deftest vidiot-gt-test/directive-rejects-valueless-param ()
  "A name with no value is refused."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (dolist (bad '("https://www.youtube.com/playlist?list=PL_TEST:newest"
                   "https://www.youtube.com/playlist?list=PL_TEST:since="
                   "https://www.youtube.com/playlist?list=PL_TEST:match"))
      (vidiot-gt-test--directive-should-error bad))))

(ert-deftest vidiot-gt-test/directive-rejects-param-after-good-params ()
  "Unrecognized text is refused even when valid parameters precede it."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:newest=5:bogus=1")
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :match=\"About That\" :bogus")))

(ert-deftest vidiot-gt-test/directive-error-names-the-offending-text ()
  "The error quotes what could not be interpreted."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (let ((msg (should-error
                (with-temp-buffer
                  (org-mode)
                  (insert "#+VIDIOT-GT_LIST: "
                          "https://www.youtube.com/playlist?list=PL_TEST:Offset=5\n")
                  (goto-char (point-min))
                  (vidiot-gt-update-at-point))
                :type 'user-error)))
      (should (string-match-p ":Offset=5" (error-message-string msg))))))

(ert-deftest vidiot-gt-test/directive-accepts-url-with-query-parameters ()
  "A URL carrying its own query string is not mistaken for stray text."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST&si=abc123"
            (vidiot-gt-test--fake-videos '(("v1" "2026-01-01" "a"))))
           '("v1"))))

(ert-deftest vidiot-gt-test/parse-directive-args-reports-leftover ()
  "The parser returns the unparsed text so callers can report it."
  (should (equal (vidiot-gt--parse-directive-args
                  "https://www.youtube.com/playlist?list=PL_TEST:newest=5")
                 '("https://www.youtube.com/playlist?list=PL_TEST"
                   ((newest . 5)))))
  (should (equal (car (vidiot-gt--parse-directive-args
                       "https://www.youtube.com/playlist?list=PL_TEST:bogus=1"))
                 nil))
  (should (equal (cadr (vidiot-gt--parse-directive-args
                        "https://www.youtube.com/playlist?list=PL_TEST:bogus=1"))
                 "https://www.youtube.com/playlist?list=PL_TEST:bogus=1")))

(ert-deftest vidiot-gt-test/directive-rejects-unknown-param ()
  "An unrecognized `:foo=1' param is rejected, not silently ignored."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:foo=1")))

;;; :since and :match filters

(ert-deftest vidiot-gt-test/normalize-date ()
  "Both accepted date spellings normalize; implausible dates are rejected."
  (should (equal (vidiot-gt--normalize-date "20260101") "2026-01-01"))
  (should (equal (vidiot-gt--normalize-date "2026-01-01") "2026-01-01"))
  (should (null (vidiot-gt--normalize-date "20261301")))
  (should (null (vidiot-gt--normalize-date "20260132")))
  (should (null (vidiot-gt--normalize-date "20260100"))))

(ert-deftest vidiot-gt-test/since-keeps-videos-on-or-after-date ()
  "`:since' is inclusive of its own date and drops everything earlier."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST :since=20260101"
            (vidiot-gt-test--fake-videos
             '(("v1" "2025-12-31" "old")
               ("v2" "2026-01-01" "boundary")
               ("v3" "2026-06-15" "new"))))
           '("v2" "v3"))))

(ert-deftest vidiot-gt-test/since-accepts-dashed-date ()
  "`:since=YYYY-MM-DD' behaves identically to `:since=YYYYMMDD'."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST :since=2026-01-01"
            (vidiot-gt-test--fake-videos
             '(("v1" "2025-12-31" "old") ("v2" "2026-06-15" "new"))))
           '("v2"))))

(ert-deftest vidiot-gt-test/since-excludes-unknown-publication-date ()
  "A video whose publication date is unknown fails an active `:since'."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST :since=20260101"
            (vidiot-gt-test--fake-videos
             '(("v1" "N/A" "undated") ("v2" "2026-06-15" "new"))))
           '("v2"))))

(ert-deftest vidiot-gt-test/since-preserves-positional-indices ()
  "Surviving videos keep their playlist positions as their index."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v1" "2025-01-01" "a") ("v2" "2025-02-01" "b")
                   ("v3" "2026-03-01" "c")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:since=20260101\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (let ((rows (vidiot-gt-test--parsed-rows)))
        (should (equal (length rows) 1))
        (should (equal (cdr (assoc 'index (car rows))) "2"))))))

(ert-deftest vidiot-gt-test/match-filters-on-title-regexp ()
  "`:match' keeps only videos whose title matches the regexp."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST :match=\"About That\""
            (vidiot-gt-test--fake-videos
             '(("v1" "2026-01-01" "About That : tariffs")
               ("v2" "2026-01-02" "The National")
               ("v3" "2026-01-03" "Ask About That"))))
           '("v1" "v3"))))

(ert-deftest vidiot-gt-test/match-is-case-insensitive ()
  "Title matching ignores case."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST :match=\"about that\""
            (vidiot-gt-test--fake-videos
             '(("v1" "2026-01-01" "ABOUT THAT") ("v2" "2026-01-02" "other"))))
           '("v1"))))

(ert-deftest vidiot-gt-test/match-accepts-unquoted-token ()
  "A `:match' value without spaces needs no quotes."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST:match=National"
            (vidiot-gt-test--fake-videos
             '(("v1" "2026-01-01" "About That") ("v2" "2026-01-02" "The National"))))
           '("v2"))))

(ert-deftest vidiot-gt-test/match-supports-regexp-syntax ()
  "The value is a regexp, not a literal substring."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST :match=\"^Ep\\(isode\\)? [0-9]+\""
            (vidiot-gt-test--fake-videos
             '(("v1" "2026-01-01" "Episode 12: intro")
               ("v2" "2026-01-02" "Not Ep 3")
               ("v3" "2026-01-03" "Ep 7 finale"))))
           '("v1" "v3"))))

(ert-deftest vidiot-gt-test/since-and-match-combine-with-other-params ()
  "All four parameters apply together, in any order."
  (should (equal
           (vidiot-gt-test--ids-after-update
            (concat "https://www.youtube.com/playlist?list=PL_TEST"
                    " :match=\"About That\" :since=20260101 :offset=1")
            (vidiot-gt-test--fake-videos
             '(("v1" "2026-05-01" "About That : skipped by offset")
               ("v2" "2025-01-01" "About That : too old")
               ("v3" "2026-05-01" "The National")
               ("v4" "2026-05-01" "About That : kept"))))
           '("v4"))))

(ert-deftest vidiot-gt-test/since-filtered-video-with-old-notes-keeps-index ()
  "An annotated row filtered out by `:since' survives with its own index."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v-new" "2026-06-01" "new") ("v-old" "2020-01-01" "old")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:since=20260101\n")
      (insert "| 1 | oldnote | | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v-old][v-old]] | old |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (let* ((rows (vidiot-gt-test--parsed-rows))
             (by-vid (mapcar (lambda (r) (cons (cdr (assoc 'video-id r)) r))
                             rows))
             (old (cdr (assoc "v-old" by-vid))))
        (should old)
        (should (equal (cdr (assoc 'index old)) "1"))
        (should (equal (vidiot-gt-test--note old 0) "oldnote"))))))

;;; :since / :match malformed directive rejection

(ert-deftest vidiot-gt-test/directive-rejects-non-date-since ()
  "`:since=abc' and a 6-digit date are rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:since=abc")
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:since=202601")))

(ert-deftest vidiot-gt-test/directive-rejects-implausible-since-date ()
  "A well-shaped but impossible date (month 13) is rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:since=20261301")))

(ert-deftest vidiot-gt-test/directive-rejects-since-with-space ()
  "`:since 20260101' (space, not `=') is rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :since 20260101")))

(ert-deftest vidiot-gt-test/directive-rejects-unterminated-match-quote ()
  "A `:match' value with an unbalanced quote is rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :match=\"About That")))

(ert-deftest vidiot-gt-test/directive-rejects-unquoted-match-with-spaces ()
  "An unquoted multi-word `:match' value is rejected rather than truncated."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :match=About That")))

(ert-deftest vidiot-gt-test/directive-rejects-invalid-match-regexp ()
  "A syntactically invalid regexp is rejected before any API call."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :match=\"[unclosed\"")))

;;; Table binding: a directive only ever touches its own table

(ert-deftest vidiot-gt-test/unrelated-table-later-in-buffer-untouched ()
  "A directive with no table of its own must not use a later table.
Regression: the search scanned the whole buffer for the next table,
so an unrelated table further down was parsed, deleted, and replaced."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v1" "2026-01-01" "a")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      (insert "\n* Some other heading\n\n")
      (insert "| a | b |\n| c | d |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (let ((text (buffer-string)))
        ;; The unrelated table is unchanged.
        (should (string-match-p "| a | b |" text))
        (should (string-match-p "| c | d |" text))
        ;; And the fetched table landed under its own directive.
        (should (string-match-p
                 "VIDIOT-GT_LIST:.*\n| # .*\n|-.*\n\\(| .*<40>.*\n\\)?| 0 " text))))))

(ert-deftest vidiot-gt-test/unrelated-table-with-seven-columns-untouched ()
  "The guard does not depend on the other table having few columns."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v1" "2026-01-01" "a")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      (insert "\n* Notes\n\n")
      (insert "| 0 | mine | keep | 1:00 | 2020-01-01 | [[https://example.com][x]] | hand-written |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (string-match-p "hand-written" (buffer-string))))))

(ert-deftest vidiot-gt-test/blank-line-before-own-table-still-updates ()
  "A blank line between directive and its table is tolerated."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v1" "2026-01-01" "fresh")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      (insert "\n")
      (insert "| 0 | note | | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v1][v1]] | stale |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (let ((rows (vidiot-gt-test--parsed-rows)))
        ;; One table, refreshed in place -- not a second one appended.
        (should (equal (length rows) 1))
        (should (equal (cdr (assoc 'title (car rows))) "fresh"))
        (should (equal (vidiot-gt-test--note (car rows) 0) "note"))))))

(ert-deftest vidiot-gt-test/update-all-keeps-each-directive-to-its-own-table ()
  "With two directives in one buffer, each updates only its own table."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v1" "2026-01-01" "a") ("v2" "2026-01-02" "b")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_ONE\n")
      (insert "\n")
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TWO\n")
      (vidiot-gt-update-all)
      ;; Each directive (which now ends with its scrape time) is
      ;; followed by its own two-row table.
      (should (equal (length (vidiot-gt-test--parsed-rows)) 4))
      (goto-char (point-min))
      (should (re-search-forward "PL_ONE :scraped=[^\n]*\n| # .*\n|-.*\n\\(| .*<40>.*\n\\)?| 1 .*\n| 0 .*\n" nil t))
      (should (re-search-forward "PL_TWO :scraped=[^\n]*\n| # .*\n|-.*\n\\(| .*<40>.*\n\\)?| 1 .*\n| 0 .*\n" nil t)))))

;; A blank line is not a directive, and does not join two tables
;; (bead emacs-y6m): `[[:space:]]' matches a newline, so a pattern
;; starting with it could run on into the next line.

(ert-deftest vidiot-gt-test/blank-line-above-directive-is-not-the-directive ()
  "On a blank line above a directive, the update refuses and writes nothing."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (&rest _) (error "Unexpected fetch"))))
    (with-temp-buffer
      (org-mode)
      (insert "\n\n#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n"
              "| 0 | note | | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v1][v1]] | t |\n")
      (let ((before (buffer-string)))
        (goto-char (point-min))
        (should-error (vidiot-gt-update-at-point) :type 'user-error)
        (should (equal (buffer-string) before))))))

(ert-deftest vidiot-gt-test/ctrl-c-ctrl-c-declines-a-blank-line-above-a-directive ()
  "On a blank line above a directive the hook leaves C-c C-c to Org."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (&rest _) (error "Unexpected fetch"))))
    (with-temp-buffer
      (org-mode)
      (insert "\n#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      (goto-char (point-min))
      (should-not (vidiot-gt-ctrl-c-ctrl-c)))))

(ert-deftest vidiot-gt-test/directive-body-is-on-its-own-line ()
  "A directive with nothing after the colon does not take the next line."
  (with-temp-buffer
    (org-mode)
    (insert "#+VIDIOT-GT_LIST:\nhttps://www.youtube.com/playlist?list=PL_TEST\n")
    (goto-char (point-min))
    (should-not (looking-at (vidiot-gt--directive-regexp)))))

(ert-deftest vidiot-gt-test/update-leaves-the-table-after-a-blank-line ()
  "A table of the user's after a blank line is not part of the list's table."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v1" "2026-01-01" "fresh")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n"
              "| 0 | note | | 0:00 | 2020-01-01 | [[https://www.youtube.com/watch?v=v1][v1]] | stale |\n"
              "\n"
              "| mine | keep me |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (string-match-p "\n\n| mine | keep me |\n\\'" (buffer-string)))
      (should (equal (cdr (assoc 'title (car (vidiot-gt-test--parsed-rows)))) "fresh")))))

;;; :newest filter

(ert-deftest vidiot-gt-test/newest-keeps-last-n ()
  "`:newest=2' keeps the two newest videos, the tail of the fetched list."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST:newest=2"
            (vidiot-gt-test--fake-videos
             '(("v1" "2026-01-01" "a") ("v2" "2026-01-02" "b")
               ("v3" "2026-01-03" "c") ("v4" "2026-01-04" "d"))))
           '("v3" "v4"))))

(ert-deftest vidiot-gt-test/newest-keeps-absolute-indices ()
  "The kept videos keep their absolute positions, not 0..N-1."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos
                 '(("v1" "2026-01-01" "a") ("v2" "2026-01-02" "b")
                   ("v3" "2026-01-03" "c") ("v4" "2026-01-04" "d")))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:newest=2\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (mapcar (lambda (r) (cdr (assoc 'index r)))
                             (vidiot-gt-test--rows-by-index))
                     '("2" "3"))))))

(ert-deftest vidiot-gt-test/newest-counts-only-matching-videos ()
  "`:newest' combined with `:match' keeps the N newest that match."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST :newest=2 :match=\"About That\""
            (vidiot-gt-test--fake-videos
             '(("v1" "2026-01-01" "About That : one")
               ("v2" "2026-01-02" "About That : two")
               ("v3" "2026-01-03" "The National")
               ("v4" "2026-01-04" "About That : three")
               ("v5" "2026-01-05" "The National"))))
           '("v2" "v4"))))

(ert-deftest vidiot-gt-test/newest-combines-with-since-and-min-length ()
  "Every content filter applies before `:newest' takes the tail."
  (should (equal
           (vidiot-gt-test--ids-after-update
            (concat "https://www.youtube.com/playlist?list=PL_TEST"
                    " :newest=1 :since=20260101")
            (vidiot-gt-test--fake-videos
             '(("v1" "2025-01-01" "old") ("v2" "2026-02-01" "kept")
               ("v3" "2025-06-01" "also old"))))
           '("v2"))))

(ert-deftest vidiot-gt-test/newest-larger-than-playlist-keeps-everything ()
  "Asking for more videos than exist is not an error."
  (should (equal
           (vidiot-gt-test--ids-after-update
            "https://www.youtube.com/playlist?list=PL_TEST:newest=99"
            (vidiot-gt-test--fake-videos
             '(("v1" "2026-01-01" "a") ("v2" "2026-01-02" "b"))))
           '("v1" "v2"))))

(ert-deftest vidiot-gt-test/directive-rejects-newest-with-offset ()
  "`:offset' and `:newest' count from opposite ends and cannot be combined."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:offset=10:newest=5")))

(ert-deftest vidiot-gt-test/directive-rejects-non-numeric-newest ()
  "`:newest=abc' is rejected."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST:newest=abc")))

;;; Early-stopping pagination

(ert-deftest vidiot-gt-test/newest-stops-paginating-early ()
  "`:newest=2' stops after the first page instead of fetching every page."
  (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
            ((symbol-function 'vidiot-gt--fetch-json)
             (vidiot-gt-test--paged-stub
              '((("v9" "2026-03-01" "newest") ("v8" "2026-02-01" "next"))
                (("v1" "2020-01-01" "ancient")))
              9)))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:newest=2\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--pages-served) 1))
      (let ((rows (vidiot-gt-test--rows-by-index)))
        (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r))) rows)
                       '("v8" "v9")))
        ;; Absolute positions come from the API's reported total of 9.
        (should (equal (mapcar (lambda (r) (cdr (assoc 'index r))) rows)
                       '("7" "8")))))))

(ert-deftest vidiot-gt-test/since-stops-paginating-on-uploads-playlist ()
  "A page entirely older than `:since' ends pagination for an uploads playlist."
  (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
            ((symbol-function 'vidiot-gt--fetch-json)
             (vidiot-gt-test--paged-stub
              '((("v9" "2026-03-01" "recent"))
                (("v5" "2025-01-01" "old"))
                (("v1" "2020-01-01" "ancient")))
              9)))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=UU_TEST:since=20260101\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      ;; Page 2 is entirely older than the cutoff, so page 3 is never asked for.
      (should (equal (vidiot-gt-test--pages-served) 2))
      (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                             (vidiot-gt-test--parsed-rows))
                     '("v9"))))))

(ert-deftest vidiot-gt-test/since-fetches-every-page-of-manually-ordered-playlist ()
  "A non-uploads playlist may be out of date order, so `:since' fetches every page."
  (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
            ((symbol-function 'vidiot-gt--fetch-json)
             (vidiot-gt-test--paged-stub
              '((("v9" "2026-03-01" "recent"))
                (("v5" "2025-01-01" "old"))
                (("v1" "2026-06-01" "recent but late in the playlist")))
              3)))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:since=20260101\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--pages-served) 3))
      ;; The recent video listed after an old one is still found.
      (should (equal (sort (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                                   (vidiot-gt-test--parsed-rows))
                           #'string<)
                     '("v1" "v9"))))))

(ert-deftest vidiot-gt-test/complete-fetch-reports-exact-total ()
  "When every page is fetched, indices ignore an incorrect reported total."
  (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
            ((symbol-function 'vidiot-gt--fetch-json)
             (vidiot-gt-test--paged-stub
              '((("v2" "2026-01-02" "b") ("v1" "2026-01-01" "a")))
              4711)))                   ; deliberately wrong
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (mapcar (lambda (r) (cdr (assoc 'index r)))
                             (vidiot-gt-test--rows-by-index))
                     '("0" "1"))))))

;;; Scrape timestamp and incremental refresh

(ert-deftest vidiot-gt-test/scraped-param-parses ()
  "`:scraped=' takes a UTC timestamp and sits with the other parameters."
  (should (equal (vidiot-gt--parse-directive-args
                  "https://www.youtube.com/@x :newest=5 :scraped=2026-11-28T01:30:00Z")
                 '("https://www.youtube.com/@x"
                   ((newest . 5) (scraped . "2026-11-28T01:30:00Z"))))))

(ert-deftest vidiot-gt-test/scraped-param-rejects-bad-values ()
  "A timestamp that is malformed, out of range or not UTC is refused."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (dolist (bad '("2026-13-28T01:30:00Z"
                   "2026-11-28T25:30:00Z"
                   "2026-11-28"
                   "2026-11-28T01:30:00"
                   "yesterday"))
      (vidiot-gt-test--directive-should-error
       (concat "https://www.youtube.com/playlist?list=PL_TEST :scraped=" bad)))))

(ert-deftest vidiot-gt-test/directive-with-scraped ()
  "The scrape time is appended, or replaces the one already there."
  (should (equal (vidiot-gt--directive-with-scraped
                  "https://www.youtube.com/@x :newest=5" "2026-11-28T02:00:00Z")
                 "https://www.youtube.com/@x :newest=5 :scraped=2026-11-28T02:00:00Z"))
  (should (equal (vidiot-gt--directive-with-scraped
                  "https://www.youtube.com/@x :scraped=2026-11-01T00:00:00Z :newest=5"
                  "2026-11-28T02:00:00Z")
                 "https://www.youtube.com/@x :newest=5 :scraped=2026-11-28T02:00:00Z")))

(ert-deftest vidiot-gt-test/row-keep-p ()
  "Kept rows are filtered on their own cells, like fetched videos."
  (let ((row (vidiot-gt--parse-table-row
              (vidiot-gt-test--row-line "3" "" "v1" "About That: x" "2026-11-10"))))
    (should (vidiot-gt--row-keep-p row 0 nil nil))
    (should (vidiot-gt--row-keep-p row 10 "2026-11-10" "about that"))
    (should-not (vidiot-gt--row-keep-p row 11 nil nil))
    (should-not (vidiot-gt--row-keep-p row 0 "2026-11-11" nil))
    (should-not (vidiot-gt--row-keep-p row 0 nil "Other")))
  (should (equal (vidiot-gt--row-duration-seconds "1:02:03") 3723))
  (should (equal (vidiot-gt--row-duration-seconds "15:19") 919))
  (should (null (vidiot-gt--row-duration-seconds "N/A"))))

(ert-deftest vidiot-gt-test/first-scrape-records-timestamp ()
  "A directive without a scrape time gets a full scrape, then records it."
  (vidiot-gt-test--with-scrape
      '((("v2" "2026-11-27T10:00:00Z" "two") ("v1" "2026-11-20T10:00:00Z" "one")))
      2
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      ;; The first lookup also writes the channel down.
      (should (equal (vidiot-gt-test--first-line)
                     "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx :scraped=2026-11-28T02:00:00Z"))
      (should (equal (vidiot-gt-test--sorted-ids) '("v1" "v2"))))))

(ert-deftest vidiot-gt-test/failed-fetch-keeps-timestamp-and-table ()
  "When the fetch fails, neither the scrape time nor the table changes."
  (cl-letf (((symbol-function 'vidiot-gt--now) (lambda () "2026-11-28T02:00:00Z"))
            ((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "YouTube API error: quota"))))
    (with-temp-buffer
      (org-mode)
      (let ((before (concat "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST"
                            " :scraped=2026-11-20T00:00:00Z\n"
                            (vidiot-gt-test--row-line "0" "" "v1" "one") "\n")))
        (insert before)
        (goto-char (point-min))
        (should-error (vidiot-gt-update-at-point))
        (should (equal (buffer-string) before))))))

(ert-deftest vidiot-gt-test/incremental-stops-at-last-scrape ()
  "A channel refresh stops at the first page older than the last scrape.
It keeps every existing row, adds the new videos, and asks for
durations of the new videos only."
  (vidiot-gt-test--with-scrape vidiot-gt-test--three-pages 5
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table
       "https://www.youtube.com/@x/videos :scraped=2026-11-20T00:00:00Z")
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--scrape-log 'pages) 2))
      (should (equal (sort (copy-sequence (vidiot-gt-test--scrape-log 'duration-ids))
                           #'string<)
                     '("v4" "v5")))
      (should (equal (vidiot-gt-test--sorted-ids) '("v1" "v2" "v3" "v4" "v5" "vX")))
      (should (equal (vidiot-gt-test--first-line)
                     "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx :scraped=2026-11-28T02:00:00Z")))))

(ert-deftest vidiot-gt-test/incremental-new-rows-get-their-index ()
  "New rows are numbered after the existing ones, by playlist position."
  (vidiot-gt-test--with-scrape vidiot-gt-test--three-pages 5
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table
       "https://www.youtube.com/@x/videos :scraped=2026-11-20T00:00:00Z")
      (vidiot-gt-update-at-point)
      (let ((rows (vidiot-gt-test--parsed-rows)))
        (should (equal (mapcar (lambda (id)
                                 (cdr (assoc 'index
                                             (seq-find (lambda (r)
                                                         (equal (cdr (assoc 'video-id r)) id))
                                                       rows))))
                               '("v4" "v5"))
                       '("3" "4")))))))

(ert-deftest vidiot-gt-test/full-scrape-with-prefix ()
  "With a prefix argument every page is fetched, as on a first scrape.
Rows the playlist no longer has are dropped unless annotated."
  (vidiot-gt-test--with-scrape vidiot-gt-test--three-pages 5
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table
       "https://www.youtube.com/@x/videos :scraped=2026-11-20T00:00:00Z")
      (vidiot-gt-update-at-point t)
      (should (equal (vidiot-gt-test--scrape-log 'pages) 3))
      (should (equal (vidiot-gt-test--sorted-ids) '("v1" "v2" "v3" "v4" "v5")))
      (should (equal (vidiot-gt-test--first-line)
                     "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx :scraped=2026-11-28T02:00:00Z")))))

(ert-deftest vidiot-gt-test/incremental-ordinary-playlist-fetches-every-page ()
  "A manually ordered playlist has no safe early stop, but known videos
still get no duration lookup."
  (vidiot-gt-test--with-scrape vidiot-gt-test--three-pages 5
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table
       "https://www.youtube.com/playlist?list=PL_TEST :scraped=2026-11-20T00:00:00Z")
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--scrape-log 'pages) 3))
      (should (equal (sort (copy-sequence (vidiot-gt-test--scrape-log 'duration-ids))
                           #'string<)
                     '("v4" "v5"))))))

(ert-deftest vidiot-gt-test/incremental-applies-filters-to-kept-rows ()
  "Filters apply to the whole table: a kept row that fails them is dropped,
unless it is annotated."
  (vidiot-gt-test--with-scrape
      '((("d" "2026-11-27T10:00:00Z" "About That: new")
         ("a" "2026-11-01T10:00:00Z" "About That: old"))
        (("b" "2026-10-01T10:00:00Z" "Other")))
      3
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :match=\"About That\""
              " :scraped=2026-11-20T00:00:00Z\n"
              (vidiot-gt-test--row-line "0" "" "b" "Other") "\n"
              (vidiot-gt-test--row-line "0" "kept" "c" "Other") "\n"
              (vidiot-gt-test--row-line "1" "" "a" "About That: old") "\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--sorted-ids) '("a" "c" "d"))))))

(ert-deftest vidiot-gt-test/incremental-newest-counts-the-whole-table ()
  "`:newest' keeps the N newest of the existing and the new rows together."
  (vidiot-gt-test--with-scrape vidiot-gt-test--three-pages 5
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :newest=3"
              " :scraped=2026-11-20T00:00:00Z\n"
              (vidiot-gt-test--row-line "0" "" "v1" "one") "\n"
              (vidiot-gt-test--row-line "1" "" "v2" "two") "\n"
              (vidiot-gt-test--row-line "2" "" "v3" "three") "\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--sorted-ids) '("v3" "v4" "v5"))))))

(ert-deftest vidiot-gt-test/incremental-ignores-old-videos-the-table-lacks ()
  "On a refresh, a video older than the last scrape that the table lacks
is not new: it was left out before, so it gets no row and no lookup."
  (vidiot-gt-test--with-scrape
      '((("v6" "2026-11-27T10:00:00Z" "six") ("v5" "2026-11-26T10:00:00Z" "five")
         ("v2" "2026-11-09T10:00:00Z" "two"))
        (("v1" "2026-11-01T10:00:00Z" "one")))
      4
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :scraped=2026-11-26T12:00:00Z\n"
              (vidiot-gt-test--row-line "2" "" "v5" "five") "\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--scrape-log 'duration-ids) '("v6")))
      (should (equal (vidiot-gt-test--sorted-ids) '("v5" "v6"))))))

(ert-deftest vidiot-gt-test/durations-only-for-videos-passing-title-and-date ()
  "Durations are fetched only for videos that pass `:match' and `:since'."
  (vidiot-gt-test--with-scrape
      '((("h2" "2026-11-27T10:00:00Z" "Game Highlights")
         ("o1" "2026-11-27T09:00:00Z" "Press conference")
         ("h1" "2026-10-01T10:00:00Z" "Old Highlights")))
      3
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :match=Highlights :since=20261101\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--scrape-log 'duration-ids) '("h2")))
      (should (equal (vidiot-gt-test--sorted-ids) '("h2"))))))

(ert-deftest vidiot-gt-test/update-all-passes-the-prefix ()
  "`update-all' with a prefix argument does a full scrape of every list."
  (let ((calls nil))
    (cl-letf (((symbol-function 'vidiot-gt--update-at-point)
               (lambda (&optional full) (push full calls) t)))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x\n\n"
                "#+VIDIOT-GT_LIST: https://www.youtube.com/@y\n")
        (vidiot-gt-update-all t)
        (should (equal calls '(t t)))
        (setq calls nil)
        (vidiot-gt-update-all)
        (should (equal calls '(nil nil)))))))

(ert-deftest vidiot-gt-test/ctrl-c-ctrl-c-passes-the-prefix ()
  "\\[universal-argument] \\[org-ctrl-c-ctrl-c] on a directive does a full scrape."
  (let ((calls nil))
    (cl-letf (((symbol-function 'vidiot-gt--update-at-point)
               (lambda (&optional full) (push full calls) t)))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x\n")
        (goto-char (point-min))
        (let ((current-prefix-arg '(4)))
          (vidiot-gt-ctrl-c-ctrl-c))
        (should (equal calls '((4))))))))

;;; Asynchronous updates

(ert-deftest vidiot-gt-test/async-writes-what-sync-writes ()
  "An asynchronous update leaves the buffer exactly as a synchronous one."
  (dolist (directive '("https://www.youtube.com/@x/videos :scraped=2026-11-20T00:00:00Z"
                       "https://www.youtube.com/@x/videos"))
    (let ((sync (vidiot-gt-test--with-scrape vidiot-gt-test--three-pages 5
                  (with-temp-buffer
                    (vidiot-gt-test--seed-old-table directive)
                    (vidiot-gt-update-at-point)
                    (buffer-string))))
          (async (vidiot-gt-test--with-async
                     (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
                   (with-temp-buffer
                     (vidiot-gt-test--seed-old-table directive)
                     (vidiot-gt-update-at-point)
                     (vidiot-gt-test--drain)
                     (buffer-string)))))
      (should (equal async sync)))))

(ert-deftest vidiot-gt-test/async-returns-before-the-fetch ()
  "The command returns at once; the table is written when the answers arrive."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
      (let ((before (buffer-string)))
        (vidiot-gt-update-at-point)
        (should (equal (buffer-string) before))
        (should vidiot-gt-test--async-queue)
        (should (= (length (vidiot-gt-test--jobs)) 1))
        (should (string-match-p "updating"
                                (overlay-get (car (vidiot-gt-test--jobs)) 'before-string)))
        (should vidiot-gt-working-mode)
        (should (equal (vidiot-gt--working-lighter) " vidiot[1]"))
        (vidiot-gt-test--drain)
        (should (null (vidiot-gt-test--jobs)))
        (should-not vidiot-gt-working-mode)
        (should (equal (vidiot-gt-test--sorted-ids) '("v1" "v2" "v3" "v4" "v5")))))))

(ert-deftest vidiot-gt-test/async-keeps-edits-made-meanwhile ()
  "Text typed above and below the list while it updates is kept."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
      (vidiot-gt-update-at-point)
      (goto-char (point-min))
      (insert "* typed above\n")
      (goto-char (point-max))
      (insert "typed below\n")
      (vidiot-gt-test--drain)
      (should (string-prefix-p "* typed above\n#+VIDIOT-GT_LIST: " (buffer-string)))
      (should (string-suffix-p "\ntyped below\n" (buffer-string)))
      (should (equal (vidiot-gt-test--sorted-ids) '("v1" "v2" "v3" "v4" "v5"))))))

(ert-deftest vidiot-gt-test/async-keeps-a-note-typed-meanwhile ()
  "A note written in the table while it updates survives the update."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
      (vidiot-gt-update-at-point)
      (goto-char (point-min))
      (search-forward "| 1 |  |")
      (backward-char 1)
      (insert "seen")
      (vidiot-gt-test--drain)
      (should (equal (vidiot-gt-test--note (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v2"))
                                           (vidiot-gt-test--parsed-rows)) 0)
                     "seen")))))

(ert-deftest vidiot-gt-test/async-changed-directive-is-not-written ()
  "When the directive was edited during the update, nothing is written."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
      (vidiot-gt-update-at-point)
      (goto-char (point-min))
      (end-of-line)
      (insert " :newest=2")
      (let ((edited (buffer-string)))
        (vidiot-gt-test--drain)
        (should (equal (buffer-string) edited))
        (should (null (vidiot-gt-test--jobs)))))))

(ert-deftest vidiot-gt-test/async-deleted-directive-is-not-written ()
  "When the directive line was deleted during the update, nothing is written."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
      (vidiot-gt-update-at-point)
      (goto-char (point-min))
      (delete-region (point) (line-beginning-position 2))
      (let ((edited (buffer-string)))
        (vidiot-gt-test--drain)
        (should (equal (buffer-string) edited))))))

(ert-deftest vidiot-gt-test/async-killed-buffer-is-ignored ()
  "Answers that arrive after the buffer was killed are dropped quietly."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (let ((buffer (generate-new-buffer " *vidiot-gt-test*")))
      (with-current-buffer buffer
        (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
        (vidiot-gt-update-at-point))
      (kill-buffer buffer)
      (vidiot-gt-test--drain)
      (should (null vidiot-gt-test--async-queue)))))

(ert-deftest vidiot-gt-test/async-keeps-point-on-its-text ()
  "Point inside the table stays on the same text after the update."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
      (vidiot-gt-update-at-point)
      (goto-char (point-min))
      (search-forward "| two |")
      (backward-char 5)
      (should (looking-at "two |"))
      (vidiot-gt-test--drain)
      (should (looking-at "two")))))

(ert-deftest vidiot-gt-test/async-update-is-one-undo-step ()
  "One undo reverts the whole update: the table and the scrape time."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (buffer-enable-undo)
      (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
      (undo-boundary)
      (let ((before (buffer-string)))
        (vidiot-gt-update-at-point)
        (vidiot-gt-test--drain)
        (should-not (equal (buffer-string) before))
        (undo-boundary)
        (let ((last-command nil))
          (undo))
        (should (equal (buffer-string) before))))))

(ert-deftest vidiot-gt-test/async-second-update-of-a-directive-is-refused ()
  "Updating a directive whose update is still running is refused."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (vidiot-gt-test--seed-old-table "https://www.youtube.com/@x/videos")
      (vidiot-gt-update-at-point)
      (should-error (vidiot-gt-update-at-point) :type 'user-error)
      (should (= (length (vidiot-gt-test--jobs)) 1)))))

(ert-deftest vidiot-gt-test/async-update-all-runs-a-few-at-a-time ()
  "`update-all' runs at most `vidiot-gt-max-parallel' updates at once,
and reports once at the end."
  (let* ((names '("a" "b" "c" "d" "e"))
         (channels (mapcar (lambda (n) (list n (list (concat "v" n) "2026-11-27T10:00:00Z" n)))
                           names))
         (most 0)
         (last-message nil))
    (vidiot-gt-test--with-async (vidiot-gt-test--channel-responder channels)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq last-message (and fmt (apply #'format fmt args))))))
        (with-temp-buffer
          (org-mode)
          (dolist (n names)
            (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@" n "\n\n"))
          (let ((vidiot-gt-max-parallel 2))
            (vidiot-gt-update-all)
            (while vidiot-gt-test--async-queue
              (setq most (max most (seq-count (lambda (ov)
                                                (eq (overlay-get ov 'vidiot-gt-state) 'running))
                                              (vidiot-gt-test--jobs))))
              (vidiot-gt-test--drain 1)))
          (should (= most 2))
          (should (null (vidiot-gt-test--jobs)))
          (should (equal (vidiot-gt-test--sorted-ids) '("va" "vb" "vc" "vd" "ve")))
          (should (equal last-message "vidiot-gt: updated 5 of 5 lists")))))))

(ert-deftest vidiot-gt-test/async-a-failed-list-leaves-the-others ()
  "A list whose fetch fails is left as it was; the others are written."
  (let ((last-message nil))
    (vidiot-gt-test--with-async
        (vidiot-gt-test--channel-responder '(("a" ("va" "2026-11-27T10:00:00Z" "a"))))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq last-message (and fmt (apply #'format fmt args))))))
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@bad\n\n"
                  "#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n")
          (vidiot-gt-update-all)
          (vidiot-gt-test--drain)
          (should (equal (vidiot-gt-test--first-line)
                         "#+VIDIOT-GT_LIST: https://www.youtube.com/@bad"))
          (should (equal (vidiot-gt-test--sorted-ids) '("va")))
          (should (null (vidiot-gt-test--jobs)))
          (should (string-match-p "updated 1 of 2 lists; failed: @bad: YouTube API error: channel unavailable"
                                  last-message)))))))

(ert-deftest vidiot-gt-test/async-cancel-stops-every-update ()
  "`vidiot-gt-cancel' ends the running and queued updates; nothing is written."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--channel-responder '(("a" ("va" "2026-11-27T10:00:00Z" "a"))
                                           ("b" ("vb" "2026-11-27T10:00:00Z" "b"))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n\n"
              "#+VIDIOT-GT_LIST: https://www.youtube.com/@b\n")
      (let ((before (buffer-string))
            (vidiot-gt-max-parallel 1))
        (vidiot-gt-update-all)
        (vidiot-gt-cancel)
        (should (null (vidiot-gt-test--jobs)))
        (vidiot-gt-test--drain)
        (should (equal (buffer-string) before))))))

;;; Row order: newest first, `:reverse=t' for oldest first

(ert-deftest vidiot-gt-test/list-is-newest-first ()
  "A list's table shows the newest video first; indices keep their meaning."
  (should (equal (vidiot-gt-test--ids-in-order
                  "https://www.youtube.com/playlist?list=PL_TEST"
                  (vidiot-gt-test--fake-videos vidiot-gt-test--three-videos))
                 '(("2" "v3") ("1" "v2") ("0" "v1"))))
  (should (equal (vidiot-gt-test--ids-in-order
                  "https://www.youtube.com/playlist?list=PL_TEST :reverse=nil"
                  (vidiot-gt-test--fake-videos vidiot-gt-test--three-videos))
                 '(("2" "v3") ("1" "v2") ("0" "v1")))))

(ert-deftest vidiot-gt-test/list-reverse-is-oldest-first ()
  "`:reverse=t' shows the oldest video first."
  (should (equal (vidiot-gt-test--ids-in-order
                  "https://www.youtube.com/playlist?list=PL_TEST :reverse=t"
                  (vidiot-gt-test--fake-videos vidiot-gt-test--three-videos))
                 '(("0" "v1") ("1" "v2") ("2" "v3")))))

(ert-deftest vidiot-gt-test/reverse-changes-only-the-order ()
  "`:newest' still keeps the newest videos; `:reverse' only orders them."
  (should (equal (vidiot-gt-test--ids-in-order
                  "https://www.youtube.com/playlist?list=PL_TEST :newest=2 :reverse=t"
                  (vidiot-gt-test--fake-videos vidiot-gt-test--three-videos))
                 '(("1" "v2") ("2" "v3")))))

(ert-deftest vidiot-gt-test/reverse-rejects-other-values ()
  "`:reverse' takes t or nil only."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (dolist (bad '(":reverse=yes" ":reverse=1" ":reverse="))
      (vidiot-gt-test--directive-should-error
       (concat "https://www.youtube.com/playlist?list=PL_TEST " bad)))))

(ert-deftest vidiot-gt-test/refresh-puts-new-rows-first ()
  "A refresh adds its new rows at the top of a newest-first table."
  (vidiot-gt-test--with-scrape vidiot-gt-test--three-pages 5
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :scraped=2026-11-20T00:00:00Z\n"
              (vidiot-gt-test--row-line "2" "" "v3" "three") "\n"
              (vidiot-gt-test--row-line "1" "" "v2" "two") "\n"
              (vidiot-gt-test--row-line "0" "" "v1" "one") "\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r))) (vidiot-gt-test--parsed-rows))
                     '("v5" "v4" "v3" "v2" "v1"))))))

(ert-deftest vidiot-gt-test/point-follows-its-row-when-rows-move ()
  "An update that reorders the rows leaves point on the same row and cell."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _)
               (vidiot-gt-test--fetch-result
                (vidiot-gt-test--fake-videos vidiot-gt-test--three-videos)))))
    (with-temp-buffer
      (org-mode)
      ;; Oldest first, as tables were written before newest first.
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n"
              (vidiot-gt-test--row-line "0" "" "v1" "one") "\n"
              (vidiot-gt-test--row-line "1" "" "v2" "two") "\n"
              (vidiot-gt-test--row-line "2" "" "v3" "three") "\n")
      (goto-char (point-min))
      (search-forward "| tw")
      (vidiot-gt-update-at-point)
      (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r))) (vidiot-gt-test--parsed-rows))
                     '("v3" "v2" "v1")))
      (should (looking-at "o *|$"))
      (should (string-match-p "v=v2\\]" (buffer-substring (line-beginning-position)
                                                          (line-end-position)))))))

(ert-deftest vidiot-gt-test/summary-reverse-is-oldest-first ()
  "A summary's `:reverse=t' shows its rows oldest first; `:newest' still picks
the newest."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :newest=3 :reverse=t\n")
      (vidiot-gt-test--update-summary)
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("b1" "a2" "b2"))))))

(ert-deftest vidiot-gt-test/summary-args-take-reverse ()
  "A summary accepts `:reverse'."
  (vidiot-gt-test--with-summary-clock
    (should (equal (vidiot-gt--parse-summary-args ":reverse=t")
                   '(t ((reverse . "t")))))
    (should (equal (car (vidiot-gt--parse-summary-args ":reverse=maybe")) nil))))

;;; Remembered channel IDs: `:channel-id'

(ert-deftest vidiot-gt-test/channel-id-param-parses ()
  "`:channel-id' takes a channel ID; anything else is refused."
  (should (equal (vidiot-gt--parse-directive-args
                  "https://www.youtube.com/@x :channel-id=UClT2UAbC6j7TqOWurVhkuHQ")
                 '("https://www.youtube.com/@x" ((channel-id . "UClT2UAbC6j7TqOWurVhkuHQ")))))
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called")))
            ((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
             (lambda (_h) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error "https://www.youtube.com/@x :channel-id=PLabc")
    ;; A playlist URL names its playlist; a channel ID means nothing there.
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :channel-id=UCabc")))

(ert-deftest vidiot-gt-test/channel-id-is-used-without-a-lookup ()
  "With `:channel-id' no lookup is made; the tab's playlist comes from the ID."
  (dolist (case '(("https://www.youtube.com/@x/videos" "UULFabc")
                  ("https://www.youtube.com/@x/streams" "UULVabc")
                  ("https://www.youtube.com/@x" "UUabc")))
    (let ((requested nil))
      (cl-letf (((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
                 (lambda (_h) (error "should not have been called")))
                ((symbol-function 'vidiot-gt--fetch-all-videos)
                 (lambda (id &rest _)
                   (push id requested)
                   (vidiot-gt-test--fetch-result (vidiot-gt-test--fake-fetched '("v1"))))))
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_LIST: " (car case) " :channel-id=UCabc\n")
          (goto-char (point-min))
          (vidiot-gt-update-at-point)
          (should (equal requested (list (cadr case)))))))))

(ert-deftest vidiot-gt-test/channel-id-wins-over-the-handle ()
  "When both are there, `:channel-id' is used and the handle is not checked."
  (let ((requested nil))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
               (lambda (_h) (error "should not have been called")))
              ((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (id &rest _)
                 (push id requested)
                 (vidiot-gt-test--fetch-result (vidiot-gt-test--fake-fetched '("v1"))))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@someone-else :channel-id=UCabc\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal requested '("UUabc")))))))

(ert-deftest vidiot-gt-test/first-lookup-writes-the-channel ()
  "Without `:channel-id' the handle is looked up once and the ID written down;
the next update makes no lookup."
  (let ((lookups 0))
    (cl-letf (((symbol-function 'vidiot-gt--now) (lambda () "2026-11-29T18:00:00+09:00"))
              ((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
               (lambda (handle)
                 (setq lookups (1+ lookups))
                 (concat "UU" (substring handle 1))))
              ((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (_id &rest _)
                 (vidiot-gt-test--fetch-result (vidiot-gt-test--fake-fetched '("v1"))))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :newest=5\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (vidiot-gt-test--first-line)
                       (concat "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :newest=5"
                               " :channel-id=UCx :scraped=2026-11-29T18:00:00+09:00")))
        (vidiot-gt-update-at-point)
        (should (= lookups 1))))))

(ert-deftest vidiot-gt-test/async-channel-id-skips-the-lookup ()
  "In the background too, `:channel-id' means no lookup request."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (string-match-p "/playlistItems.*playlistId=UULFx"
                              (car (car vidiot-gt-test--async-queue))))
      (vidiot-gt-test--drain)
      (should (equal (vidiot-gt-test--sorted-ids) '("v1" "v2" "v3" "v4" "v5"))))))

(ert-deftest vidiot-gt-test/async-first-lookup-writes-the-channel ()
  "In the background, the looked-up ID is written with the table."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--uploads-responder vidiot-gt-test--three-pages 5)
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (string-match-p "/channels" (car (car vidiot-gt-test--async-queue))))
      (vidiot-gt-test--drain)
      (should (equal (vidiot-gt-test--first-line)
                     (concat "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos"
                             " :channel-id=UCx :scraped=2026-11-28T02:00:00Z"))))))

;;; A refresh renumbers the rows it fetches again

(ert-deftest vidiot-gt-test/refresh-renumbers-rows-it-fetches-again ()
  "When the playlist shrank, rows fetched again take today's index, so they
do not sort above newer videos; their status is kept."
  (vidiot-gt-test--with-scrape
      '((("v3" "2026-11-27T10:00:00Z" "three") ("v2" "2026-11-25T10:00:00Z" "two"))
        (("v1" "2026-11-01T10:00:00Z" "one")))
      3
    (with-temp-buffer
      (org-mode)
      ;; Written when the playlist was larger: v2 was 9, v1 was 8.
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx"
              " :scraped=2026-11-20T00:00:00Z\n"
              "| # | status | date | notes | type | duration | published | video | title |\n"
              "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
              "| 9 | w |  |  | video | 10:00 | 2026-11-25 | [[https://www.youtube.com/watch?v=v2][v2]] | two |\n"
              "| 8 |  |  | kept | video | 10:00 | 2026-11-01 | [[https://www.youtube.com/watch?v=v1][v1]] | one |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (mapcar (lambda (r) (list (cdr (assoc 'video-id r)) (cdr (assoc 'index r))
                                               (cdr (assoc 'status r))))
                             (vidiot-gt-test--parsed-rows))
                     '(("v3" "2" "") ("v2" "1" "w") ("v1" "0" "")))))))

(ert-deftest vidiot-gt-test/refresh-keeps-the-index-of-rows-not-fetched ()
  "A row the refresh does not reach keeps the index it had."
  (vidiot-gt-test--with-scrape
      '((("v3" "2026-11-27T10:00:00Z" "three") ("v2" "2026-11-10T10:00:00Z" "two")))
      3
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx"
              " :scraped=2026-11-20T00:00:00Z\n"
              "| # | status | date | notes | type | duration | published | video | title |\n"
              "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
              "| 0 | w |  |  | video | 10:00 | 2026-10-01 | [[https://www.youtube.com/watch?v=v0][v0]] | zero |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (cdr (assoc 'index (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "v0"))
                                                  (vidiot-gt-test--parsed-rows))))
                     "0")))))

(ert-deftest vidiot-gt-test/refresh-shifts-rows-not-fetched ()
  "Rows the refresh does not reach move as far as the oldest row it
fetched again, so they stay below the new videos (bead emacs-416)."
  (vidiot-gt-test--with-scrape
      '((("v5" "2026-11-27T10:00:00Z" "five") ("v4" "2026-11-25T10:00:00Z" "four"))
        (("v3" "2026-11-10T10:00:00Z" "three") ("v2" "2026-11-09T10:00:00Z" "two")))
      5
    (with-temp-buffer
      (org-mode)
      ;; Written when the playlist held six more videos: v4 was 8, v1 was 7.
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx"
              " :scraped=2026-11-26T00:00:00Z\n"
              "| # | status | date | notes | type | duration | published | video | title |\n"
              "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
              "| 8 | w |  |  | video | 10:00 | 2026-11-25 | [[https://www.youtube.com/watch?v=v4][v4]] | four |\n"
              "| 7 |  |  | kept | video | 10:00 | 2026-11-01 | [[https://www.youtube.com/watch?v=v1][v1]] | one |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (mapcar (lambda (r) (list (cdr (assoc 'video-id r)) (cdr (assoc 'index r))))
                             (vidiot-gt-test--parsed-rows))
                     '(("v5" "3") ("v4" "2") ("v1" "1")))))))

(ert-deftest vidiot-gt-test/refresh-newest-keeps-the-newest-after-a-shift ()
  "`:newest' keeps the newest videos, not old rows with a stale index."
  (vidiot-gt-test--with-scrape
      '((("v5" "2026-11-27T10:00:00Z" "five") ("v4" "2026-11-25T10:00:00Z" "four"))
        (("v3" "2026-11-10T10:00:00Z" "three") ("v2" "2026-11-09T10:00:00Z" "two")))
      5
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :newest=2 :channel-id=UCx"
              " :scraped=2026-11-26T00:00:00Z\n"
              "| # | status | date | notes | type | duration | published | video | title |\n"
              "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
              "| 8 |  |  |  | video | 10:00 | 2026-11-25 | [[https://www.youtube.com/watch?v=v4][v4]] | four |\n"
              "| 5 |  |  |  | video | 10:00 | 2026-11-01 | [[https://www.youtube.com/watch?v=v1][v1]] | one |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                             (vidiot-gt-test--parsed-rows))
                     '("v5" "v4"))))))

(ert-deftest vidiot-gt-test/refresh-shifts-annotated-rows-left-out ()
  "An annotated row that `:newest' leaves out is kept with its shifted index."
  (vidiot-gt-test--with-scrape
      '((("v5" "2026-11-27T10:00:00Z" "five") ("v4" "2026-11-25T10:00:00Z" "four"))
        (("v3" "2026-11-10T10:00:00Z" "three") ("v2" "2026-11-09T10:00:00Z" "two")))
      5
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :newest=2 :channel-id=UCx"
              " :scraped=2026-11-26T00:00:00Z\n"
              "| # | status | date | notes | type | duration | published | video | title |\n"
              "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
              "| 8 |  |  |  | video | 10:00 | 2026-11-25 | [[https://www.youtube.com/watch?v=v4][v4]] | four |\n"
              "| 7 | w |  |  | video | 10:00 | 2026-11-01 | [[https://www.youtube.com/watch?v=v1][v1]] | one |\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (should (equal (mapcar (lambda (r) (list (cdr (assoc 'video-id r)) (cdr (assoc 'index r))))
                             (vidiot-gt-test--parsed-rows))
                     '(("v5" "4") ("v4" "3") ("v1" "2")))))))

;;; Warning when indices change

(ert-deftest vidiot-gt-test/index-changes-lists-renumbered-videos ()
  "Only videos in both tables whose index differs are changes."
  (should (equal (vidiot-gt--index-changes
                  '(((index . "8") (video-id . "a"))
                    ((index . "7") (video-id . "b")))
                  '(((index . "9") (video-id . "c"))
                    ((index . "2") (video-id . "a"))
                    ((index . "7") (video-id . "b"))))
                 '(("a" "8" "2")))))

(ert-deftest vidiot-gt-test/refresh-warns-when-indices-change ()
  "A refresh that renumbers rows already in the table warns, once."
  (let ((warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type message &rest _)
                 (push (cons type message) warnings))))
      (vidiot-gt-test--with-scrape
          '((("v5" "2026-11-27T10:00:00Z" "five") ("v4" "2026-11-25T10:00:00Z" "four"))
            (("v3" "2026-11-10T10:00:00Z" "three") ("v2" "2026-11-09T10:00:00Z" "two")))
          5
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx"
                  " :scraped=2026-11-26T00:00:00Z\n"
                  "| # | status | date | notes | type | duration | published | video | title |\n"
                  "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
                  "| 8 | w |  |  | video | 10:00 | 2026-11-25 | [[https://www.youtube.com/watch?v=v4][v4]] | four |\n"
                  "| 7 |  |  | kept | video | 10:00 | 2026-11-01 | [[https://www.youtube.com/watch?v=v1][v1]] | one |\n")
          (goto-char (point-min))
          (vidiot-gt-update-at-point))))
    (should (= (length warnings) 1))
    (should (equal (car (car warnings)) '(vidiot-gt renumbered)))
    (should (string-match-p (regexp-quote "@x: the # of 2 videos already in the table changed (v4: 8 -> 2)")
                            (cdr (car warnings))))))

(ert-deftest vidiot-gt-test/refresh-does-not-warn-when-indices-stay ()
  "A refresh that adds videos and keeps the old indices does not warn."
  (let ((warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type message &rest _)
                 (push (cons type message) warnings))))
      (vidiot-gt-test--with-scrape
          '((("v5" "2026-11-27T10:00:00Z" "five") ("v4" "2026-11-25T10:00:00Z" "four"))
            (("v3" "2026-11-10T10:00:00Z" "three") ("v2" "2026-11-09T10:00:00Z" "two")))
          5
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx"
                  " :scraped=2026-11-26T00:00:00Z\n"
                  "| # | status | date | notes | type | duration | published | video | title |\n"
                  "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
                  "| 2 | w |  |  | video | 10:00 | 2026-11-25 | [[https://www.youtube.com/watch?v=v4][v4]] | four |\n"
                  "| 1 |  |  | kept | video | 10:00 | 2026-11-01 | [[https://www.youtube.com/watch?v=v1][v1]] | one |\n")
          (goto-char (point-min))
          (vidiot-gt-update-at-point))))
    (should-not warnings)))

;;; Fixture: a real org file's playlist section

(ert-deftest vidiot-gt-test/fixture-directives-parse ()
  "Every list directive in the fixture parses, and names the playlist it should."
  (let ((lists (vidiot-gt-test--fixture-lists)))
    (should (equal (mapcar (lambda (l)
                             (let ((url (car (vidiot-gt--parse-directive-args (car l)))))
                               (list (vidiot-gt--extract-channel-handle url)
                                     (vidiot-gt--channel-tab-playlist-id "UUx" url))))
                           lists)
                   '(("@NFL" "UULFx")
                     ("@CBCNews" "UULFx")
                     ("@sachactube" "UUx")
                     ("@sachactube" "UULVx")
                     ("@sachactube" "UULFx"))))
    (should (equal (mapcar (lambda (l)
                             (let ((params (cadr (vidiot-gt--parse-directive-args (car l)))))
                               (list (cdr (assq 'newest params))
                                     (cdr (assq 'match params)))))
                           lists)
                   '((15 "Highlights") (10 "About That") (30 nil) (10 nil) (20 nil))))))

(ert-deftest vidiot-gt-test/fixture-tables-parse ()
  "Every fixture row parses with a video ID, a duration and a date.
A duration may be N/A: the newest stream had none yet when it was fetched."
  (let ((lists (vidiot-gt-test--fixture-lists)))
    (should (equal (mapcar (lambda (l) (length (cdr l))) lists) '(15 11 30 10 20)))
    (dolist (row (apply #'append (mapcar #'cdr lists)))
      (let ((id (cdr (assoc 'video-id row))))
        (should (string-match-p "\\`[A-Za-z0-9_-]\\{11\\}\\'" id))
        (should (string-suffix-p (format "[%s]]" id) (cdr (assoc 'url row))))
        (should (string-match-p "\\`\\(N/A\\|[0-9]+\\(:[0-9][0-9]\\)\\{1,2\\}\\)\\'"
                                (cdr (assoc 'duration row))))
        (should (string-match-p "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\'"
                                (cdr (assoc 'published row))))))))

(ert-deftest vidiot-gt-test/fixture-video-ids-are-unique ()
  "No list repeats a video, and the streams and videos tabs share none."
  (dolist (n '(0 1 2 3 4))
    (let ((ids (vidiot-gt-test--fixture-ids n)))
      (should (= (length ids) (length (delete-dups (copy-sequence ids)))))))
  (should (null (seq-intersection (vidiot-gt-test--fixture-ids 3)
                                  (vidiot-gt-test--fixture-ids 4)))))

(ert-deftest vidiot-gt-test/fixture-all-uploads-holds-both-tabs ()
  "The all-uploads list holds the newest streams and videos of the same channel.
Its 30 rows cover all 10 rows of the streams list and the 5 newest
of the videos list; the rest are older streams and two shorts."
  (let ((all (vidiot-gt-test--fixture-ids 2))
        (streams (vidiot-gt-test--fixture-ids 3))
        (videos (vidiot-gt-test--fixture-ids 4)))
    (should (null (seq-difference streams all)))
    (should (equal (seq-intersection videos all) (last videos 5)))
    (should (= (length (seq-difference all (append streams videos))) 15))))

(ert-deftest vidiot-gt-test/fixture-tables-round-trip ()
  "Writing the parsed rows back out and parsing them again changes nothing."
  (dolist (l (vidiot-gt-test--fixture-lists))
    (let ((rows (cdr l)))
      (with-temp-buffer
        (insert (vidiot-gt--generate-table-string rows) "\n")
        (should (equal (vidiot-gt--parse-table (point-min) (point-max)) rows))))))

(ert-deftest vidiot-gt-test/fixture-note-survives-merge ()
  "The fixture's annotated row keeps its notes, refetched or not."
  (let* ((rows (cdr (nth 1 (vidiot-gt-test--fixture-lists))))
         (noted (lambda (rs)
                  (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) "JYGuQU4FeAw"))
                            rs)))
         (blank (lambda (r)
                  (mapcar (lambda (cell)
                            (if (eq (car cell) 'notes)
                                (cons 'notes (list "" ""))
                              (cons (car cell) (cdr cell))))
                          r))))
    (should (equal (vidiot-gt-test--note (funcall noted rows) 0) "yes, i watch it"))
    ;; Refetched without notes: the notes come back from the old row.
    (let ((merged (vidiot-gt--merge-rows rows (mapcar blank rows))))
      (should (equal (vidiot-gt-test--note (funcall noted merged) 0) "yes, i watch it"))
      (should (equal (vidiot-gt-test--note (funcall noted merged) 1) "No")))
    ;; Gone from the fetch: only the annotated row is kept.
    (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                           (vidiot-gt--merge-rows rows nil))
                   '("JYGuQU4FeAw")))))

(ert-deftest vidiot-gt-test/fixture-update-all-fetches-each-list ()
  "`update-all' on the fixture fetches each list's tab once and skips the summary."
  (let ((requested nil))
    (cl-letf (((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
               (lambda (handle) (concat "UU" (substring handle 1))))
              ((symbol-function 'vidiot-gt--fetch-all-videos)
               (lambda (id &rest _)
                 (push id requested)
                 (vidiot-gt-test--fetch-result nil))))
      (with-temp-buffer
        (insert-file-contents vidiot-gt-test--fixture)
        (org-mode)
        (vidiot-gt-update-all)
        (should (equal (nreverse requested)
                       '("UULFNFL" "UULFCBCNews" "UUsachactube"
                         "UULVsachactube" "UULFsachactube")))
        (goto-char (point-min))
        ;; The summary is rebuilt after the lists, and records when.
        (should (re-search-forward
                 "^#\\+VIDIOT-GT_SUMMARY: :since=-7d :last-updated=[-0-9T:+Z]+$" nil t))))))

(defun vidiot-gt-test--missing-playlist-responder ()
  "Return a responder whose playlist pages are not found."
  (lambda (url)
    (if (string-match-p "/playlistItems" url)
        (error "%s" vidiot-gt--not-found-message)
      (error "Unexpected request %s" url))))

(ert-deftest vidiot-gt-test/empty-channel-tab-is-an-empty-list ()
  "A channel with nothing in a tab has no playlist for it: the list is
empty, and the update succeeds."
  (let ((responder (vidiot-gt-test--missing-playlist-responder)))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--now) (lambda () "2026-11-28T02:00:00Z"))
              ((symbol-function 'vidiot-gt--fetch-json) (lambda (url) (funcall responder url))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (string-match-p ":scraped=" (vidiot-gt-test--first-line)))
        (should (equal (vidiot-gt-test--header-cells)
                       (vidiot-gt--columns nil)))
        (should (null (vidiot-gt-test--parsed-rows)))))))

(ert-deftest vidiot-gt-test/missing-playlist-is-an-error ()
  "A missing ordinary playlist is a mistake in the address: an error,
and nothing is written."
  (let ((responder (vidiot-gt-test--missing-playlist-responder)))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json) (lambda (url) (funcall responder url))))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PLgone\n")
        (goto-char (point-min))
        (should-error (vidiot-gt-update-at-point))
        (should (equal (buffer-string)
                       "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PLgone\n"))))))

(ert-deftest vidiot-gt-test/empty-channel-tab-in-the-background ()
  "In the background too, an empty channel tab is an empty list."
  (vidiot-gt-test--with-async (vidiot-gt-test--missing-playlist-responder)
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (vidiot-gt-test--drain)
      (should (string-match-p ":scraped=" (vidiot-gt-test--first-line)))
      (should (null (vidiot-gt-test--parsed-rows)))
      (should-not (vidiot-gt--jobs)))))

(ert-deftest vidiot-gt-test/update-report-says-a-refresh-fetches-only-new-videos ()
  "An ordinary update says it fetched only what came after the last scrape."
  (should (equal (vidiot-gt--update-report '(:incremental nil) 20 3)
                 "20 videos, 3 new"))
  (should (equal (vidiot-gt--update-report
                  '(:incremental t :scraped "2026-12-02T10:15:03+09:00") 20 0)
                 "20 videos, 0 new; only videos added since 2026-12-02T10:15:03+09:00 were fetched, C-u fetches all")))

;;; vidiot-gt-list-test.el ends here
