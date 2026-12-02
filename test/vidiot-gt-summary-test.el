;;; vidiot-gt-summary-test.el --- Tests of vidiot-gt-summary  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; This file is part of vidiot-gt.  See LICENSE.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; See vidiot-gt-test-helpers.el.

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'vidiot-gt-test-helpers)

;;; Summary lists

(ert-deftest vidiot-gt-test/summary-args-parse ()
  "A summary takes the content filters and `:scope', but no URL."
  (vidiot-gt-test--with-summary-clock
    (should (equal (vidiot-gt--parse-summary-args ":since=-7d :newest=5 :scope=subtree")
                   '(t ((since . "2026-11-21") (newest . 5) (scope . subtree)))))
    (should (equal (vidiot-gt--parse-summary-args "") '(t nil)))
    (should (equal (vidiot-gt--parse-summary-args ":scope=everything")
                   '(nil ":scope=everything")))
    (should (equal (car (vidiot-gt--parse-summary-args "https://www.youtube.com/@x"))
                   nil))))

(ert-deftest vidiot-gt-test/since-takes-a-number-of-days ()
  "`:since=-Nd' means N days before today, in lists and summaries."
  (vidiot-gt-test--with-summary-clock
    (should (equal (vidiot-gt--parse-directive-args "https://www.youtube.com/@x :since=-7d")
                   '("https://www.youtube.com/@x" ((since . "2026-11-21")))))
    (should (equal (cadr (vidiot-gt--parse-directive-args
                          "https://www.youtube.com/@x :since=-0d"))
                   '((since . "2026-11-28"))))))

(ert-deftest vidiot-gt-test/summary-rejects-bad-text ()
  "A malformed summary directive is refused."
  (vidiot-gt-test--with-summary-clock
    (dolist (bad '(":scope=everything" ":foo=1" "junk" ":since=-7"))
      (with-temp-buffer
        (vidiot-gt-test--two-lists)
        (insert "#+VIDIOT-GT_SUMMARY: " bad "\n")
        (should-error (vidiot-gt-test--update-summary) :type 'user-error)))))

(ert-deftest vidiot-gt-test/summary-copies-rows-newest-first ()
  "The summary copies every list row, newest first, linked to its list."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY:\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--summary-rows)
                     '(("b2" "[[vidiot-gt:b2][B]]" "")
                       ("a2" "[[vidiot-gt:a2][A]]" "")
                       ("b1" "[[vidiot-gt:b1][B]]" "")
                       ("a1" "[[vidiot-gt:a1][A]]" "")))))))

(ert-deftest vidiot-gt-test/summary-applies-its-filters ()
  "`:since', `:match' and `:newest' select the summary's rows."
  (vidiot-gt-test--with-summary-clock
    (dolist (case '((":since=-3d" ("b2" "a2"))
                    (":since=20261124 :match=two" ("b2" "a2"))
                    (":newest=3" ("b2" "a2" "b1"))
                    (":match=one :newest=1" ("b1"))))
      (with-temp-buffer
        (vidiot-gt-test--two-lists)
        (insert "* S\n#+VIDIOT-GT_SUMMARY: " (car case) "\n")
        (vidiot-gt-test--update-summary)
        (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) (cadr case)))))))

(ert-deftest vidiot-gt-test/summary-source-name ()
  "`:name' on a list overrides its heading as the summary's source name."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert (vidiot-gt-test--list-block
               "* A heading" "https://www.youtube.com/@a :name=\"Alpha\""
               '(("0" "" "a1" "a one" "2026-11-20")))
              (vidiot-gt-test--list-block
               nil "https://www.youtube.com/@b"
               '(("0" "" "b1" "b one" "2026-11-21")))
              "#+VIDIOT-GT_SUMMARY:\n")
      (vidiot-gt-test--update-summary)
      ;; The list after "* A heading" without :name takes that heading too.
      (should (equal (mapcar #'cadr (vidiot-gt-test--summary-rows))
                     '("[[vidiot-gt:b1][A heading]]" "[[vidiot-gt:a1][Alpha]]"))))))

(ert-deftest vidiot-gt-test/summary-first-copy-of-a-video-wins ()
  "A video in two lists appears once, from the first list in the buffer."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert (vidiot-gt-test--list-block
               "* All" "https://www.youtube.com/@x"
               '(("0" "" "v1" "one" "2026-11-20")))
              (vidiot-gt-test--list-block
               "* Streams" "https://www.youtube.com/@x/streams"
               '(("0" "" "v1" "one" "2026-11-20")
                 ("1" "" "v2" "two" "2026-11-21")))
              "* S\n#+VIDIOT-GT_SUMMARY:\n")
      (vidiot-gt-test--update-summary)
      (should (equal (mapcar #'cadr (vidiot-gt-test--summary-rows))
                     '("[[vidiot-gt:v2][Streams]]" "[[vidiot-gt:v1][All]]"))))))

(ert-deftest vidiot-gt-test/summary-scope-subtree ()
  "With `:scope=subtree' only the lists in the summary's subtree count."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert "* Group\n"
              (vidiot-gt-test--list-block
               "** A" "https://www.youtube.com/@a"
               '(("0" "" "a1" "a one" "2026-11-20")))
              "** S\n#+VIDIOT-GT_SUMMARY: :scope=subtree\n\n"
              "* Elsewhere\n"
              (vidiot-gt-test--list-block
               "** B" "https://www.youtube.com/@b"
               '(("0" "" "b1" "b one" "2026-11-21"))))
      (vidiot-gt-test--update-summary)
      ;; The summary's own heading is S, so its subtree is S alone; the
      ;; scope is the subtree of the heading the summary sits under.
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) nil)))
    (with-temp-buffer
      (org-mode)
      (insert "* Group\n#+VIDIOT-GT_SUMMARY: :scope=subtree\n\n"
              (vidiot-gt-test--list-block
               "** A" "https://www.youtube.com/@a"
               '(("0" "" "a1" "a one" "2026-11-20")))
              "* Elsewhere\n"
              (vidiot-gt-test--list-block
               "** B" "https://www.youtube.com/@b"
               '(("0" "" "b1" "b one" "2026-11-21"))))
      (vidiot-gt-test--update-summary)
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("a1"))))))

(ert-deftest vidiot-gt-test/summary-never-reads-a-summary ()
  "Rows of another summary are not sources."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* Old\n#+VIDIOT-GT_SUMMARY:\n"
              (vidiot-gt-test--summary-line "[[vidiot-gt:z9][Gone]]" "" "z9" "zed" "2026-11-27")
              "\n\n* S\n#+VIDIOT-GT_SUMMARY:\n")
      (vidiot-gt-test--update-summary 1)
      (should-not (assoc "z9" (vidiot-gt-test--summary-rows 1))))))

(ert-deftest vidiot-gt-test/summary-note-goes-to-an-empty-source ()
  "A note written in the summary is copied to its list row when that is empty."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY:\n"
              (vidiot-gt-test--summary-line "[[vidiot-gt:a2][A]]" "watch" "a2" "a two" "2026-11-26")
              "\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--source-note "a2") "watch"))
      (should (equal (assoc "a2" (vidiot-gt-test--summary-rows))
                     '("a2" "[[vidiot-gt:a2][A]]" "watch"))))))

(ert-deftest vidiot-gt-test/summary-row-copied-out-of-range-is-dropped ()
  "Once its note is in the list, a row the filters no longer select goes."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :since=20261125\n"
              (vidiot-gt-test--summary-line "[[vidiot-gt:a1][A]]" "old one" "a1" "a one" "2026-11-20")
              "\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--source-note "a1") "old one"))
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("b2" "a2"))))))

(ert-deftest vidiot-gt-test/summary-conflicting-note-stays-with-a-warning ()
  "A note that differs from a non-empty list note stays in the summary, marked."
  (let ((messages nil))
    (vidiot-gt-test--with-summary-clock
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (and fmt (apply #'format fmt args)) messages))))
        (with-temp-buffer
          (org-mode)
          (insert (vidiot-gt-test--list-block
                   "* A" "https://www.youtube.com/@a"
                   '(("0" "seen" "a1" "a one" "2026-11-20")))
                  "* S\n#+VIDIOT-GT_SUMMARY: :since=20261125\n"
                  (vidiot-gt-test--summary-line "[[vidiot-gt:a1][A]]" "liked" "a1" "a one" "2026-11-20")
                  "\n")
          (vidiot-gt-test--update-summary)
          (should (equal (vidiot-gt-test--source-note "a1") "seen"))
          (should (equal (vidiot-gt-test--summary-rows)
                         '(("a1" "⚠ [[vidiot-gt:a1][A]]" "liked"))))
          (should (seq-some (lambda (m) (and m (string-match-p "a1.*list has another note" m)))
                            messages)))))))

(ert-deftest vidiot-gt-test/summary-orphan-note-stays-with-a-warning ()
  "A noted row whose video is in no list stays in the summary, marked."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :newest=1\n"
              (vidiot-gt-test--summary-line "[[vidiot-gt:z9][Gone]]" "keep" "z9" "zed" "2026-11-01")
              "\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--summary-rows)
                     '(("b2" "[[vidiot-gt:b2][B]]" "")
                       ("z9" "⚠ [[vidiot-gt:z9][Gone]]" "keep")))))))

(ert-deftest vidiot-gt-test/summary-warning-clears-when-resolved ()
  "The warning goes once the summary's note and the list's note agree."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert (vidiot-gt-test--list-block
               "* A" "https://www.youtube.com/@a"
               '(("0" "liked" "a1" "a one" "2026-11-20")))
              "* S\n#+VIDIOT-GT_SUMMARY:\n"
              (vidiot-gt-test--summary-line "⚠ [[vidiot-gt:a1][A]]" "liked" "a1" "a one" "2026-11-20")
              "\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--summary-rows)
                     '(("a1" "[[vidiot-gt:a1][A]]" "liked")))))))

(ert-deftest vidiot-gt-test/summary-jump-to-source ()
  "From a summary row, the link and the command go to the list's row."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY:\n")
      (vidiot-gt-test--update-summary)
      (goto-char (point-min))
      (search-forward "[[vidiot-gt:b1]")
      (vidiot-gt-jump-to-source)
      (should (looking-at "| 0 .*v=b1\\]"))
      (goto-char (point-max))
      (vidiot-gt--follow-link "a2")
      (should (looking-at "| 1 .*v=a2\\]"))
      (should-error (vidiot-gt--follow-link "nope") :type 'user-error))))

(ert-deftest vidiot-gt-test/summary-update-is-one-undo-step ()
  "One undo reverts the summary and the notes it copied to the lists."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (buffer-enable-undo)
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY:\n"
              (vidiot-gt-test--summary-line "[[vidiot-gt:a2][A]]" "watch" "a2" "a two" "2026-11-26")
              "\n")
      (undo-boundary)
      (let ((before (buffer-string)))
        (vidiot-gt-test--update-summary)
        (undo-boundary)
        (let ((last-command nil))
          (undo))
        (should (equal (buffer-string) before))))))

(ert-deftest vidiot-gt-test/summary-ctrl-c-ctrl-c ()
  "\\[org-ctrl-c-ctrl-c] on a summary line rebuilds it."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :newest=1\n")
      (forward-line -1)
      (should (vidiot-gt-ctrl-c-ctrl-c))
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("b2"))))))

(ert-deftest vidiot-gt-test/summary-update-from-its-table ()
  "`update-at-point' inside a summary's table rebuilds that summary."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :newest=2\n"
              (vidiot-gt-test--summary-line "[[vidiot-gt:a1][A]]" "" "a1" "a one" "2026-11-20")
              "\n")
      (search-backward "a one")
      (vidiot-gt-update-at-point)
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("b2" "a2"))))))

(ert-deftest vidiot-gt-test/summary-prefix-copies-notes-then-refreshes ()
  "\\[universal-argument] on a summary copies its notes to the lists, refreshes
the lists, then rebuilds; a noted video the refresh no longer fetches is
kept by its list, so the summary keeps it too."
  (cl-letf (((symbol-function 'vidiot-gt--now) (lambda () "2026-11-28T02:00:00Z"))
            ((symbol-function 'vidiot-gt--async-p) (lambda () nil))
            ((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
             (lambda (handle) (concat "UU" (substring handle 1))))
            ((symbol-function 'vidiot-gt--fetch-all-videos)
             (vidiot-gt-test--refresh-stub '(("n1" "2026-11-27" "new one")))))
    (with-temp-buffer
      (org-mode)
      (insert (vidiot-gt-test--list-block
               "* A" "https://www.youtube.com/playlist?list=PLa"
               '(("0" "" "a1" "a one" "2026-11-20")))
              "* S\n#+VIDIOT-GT_SUMMARY:\n"
              (vidiot-gt-test--summary-line "[[vidiot-gt:a1][A]]" "keep" "a1" "a one" "2026-11-20")
              "\n")
      (vidiot-gt-test--update-summary 0 '(4))
      (should (equal (vidiot-gt-test--source-note "a1") "keep"))
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("n1" "a1"))))))

(ert-deftest vidiot-gt-test/update-all-rebuilds-summaries-after-lists ()
  "`update-all' refreshes the lists first, then rebuilds the summaries."
  (cl-letf (((symbol-function 'vidiot-gt--now) (lambda () "2026-11-28T02:00:00Z"))
            ((symbol-function 'vidiot-gt--async-p) (lambda () nil))
            ((symbol-function 'vidiot-gt--fetch-all-videos)
             (vidiot-gt-test--refresh-stub '(("n1" "2026-11-27" "new one")))))
    (with-temp-buffer
      (org-mode)
      (insert "* S\n#+VIDIOT-GT_SUMMARY:\n\n"
              (vidiot-gt-test--list-block
               "* A" "https://www.youtube.com/playlist?list=PLa" nil))
      (vidiot-gt-update-all)
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("n1"))))))

(ert-deftest vidiot-gt-test/async-update-all-rebuilds-summaries-at-the-end ()
  "In the background, summaries are rebuilt once every list is done."
  (let ((last-message nil))
    (vidiot-gt-test--with-async
        (vidiot-gt-test--channel-responder '(("a" ("va" "2026-11-27T10:00:00Z" "a"))))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq last-message (and fmt (apply #'format fmt args))))))
        (with-temp-buffer
          (org-mode)
          (insert "* S\n#+VIDIOT-GT_SUMMARY:\n\n* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n")
          (vidiot-gt-update-all)
          (should (null (vidiot-gt-test--summary-rows)))
          (vidiot-gt-test--drain)
          (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("va")))
          (should (null (vidiot-gt-test--jobs)))
          (should (equal last-message
                         "vidiot-gt: updated 1 of 1 lists, rebuilt 1 summary")))))))

(ert-deftest vidiot-gt-test/async-summary-prefix-waits-for-its-lists ()
  "In the background, \\[universal-argument] on a summary rebuilds it after
its lists are refreshed."
  (vidiot-gt-test--with-async
      (vidiot-gt-test--channel-responder '(("a" ("va" "2026-11-27T10:00:00Z" "a"))))
    (with-temp-buffer
      (org-mode)
      (insert "* S\n#+VIDIOT-GT_SUMMARY:\n\n* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n")
      (vidiot-gt-test--update-summary 0 '(4))
      (should (null (vidiot-gt-test--summary-rows)))
      (vidiot-gt-test--drain)
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("va")))
      (should (null (vidiot-gt-test--jobs))))))

(ert-deftest vidiot-gt-test/fixture-summary ()
  "The fixture's summary: the last week of every list, newest first, no repeats."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (insert-file-contents vidiot-gt-test--fixture)
      (org-mode)
      (vidiot-gt-test--update-summary)
      (let* ((rows (cdr (save-excursion
                          (goto-char (point-min))
                          (re-search-forward "^#\\+VIDIOT-GT_SUMMARY:")
                          (vidiot-gt--summary-table-at-directive))))
             (dates (mapcar (lambda (r) (cdr (assoc 'published r))) rows))
             (ids (mapcar (lambda (r) (cdr (assoc 'video-id r))) rows))
             (sources (delete-dups
                       (mapcar (lambda (r)
                                 (and (string-match "\\]\\[\\([^]]+\\)\\]\\]" (cdr (assoc 'index r)))
                                      (match-string 1 (cdr (assoc 'index r)))))
                               rows))))
        (should rows)
        (should (seq-every-p (lambda (d) (not (string< d "2026-11-21"))) dates))
        (should (equal dates (sort (copy-sequence dates) (lambda (a b) (string< b a)))))
        (should (= (length ids) (length (delete-dups (copy-sequence ids)))))
        ;; Sacha's all-uploads list comes before her streams and videos,
        ;; so it is the source of every video of hers.
        (should (member "Sacha Chua all" sources))
        (should-not (member "Sacha Chua streams" sources))
        (should (member "NFL highlights" sources))))))

;;; Keyword column in summaries

(ert-deftest vidiot-gt-test/keyword-param-is-one-word ()
  "A list takes `:keyword=WORD'; more than one word is refused."
  (should (equal (vidiot-gt--parse-directive-args "https://www.youtube.com/@a :keyword=news")
                 '("https://www.youtube.com/@a" ((keyword . "news")))))
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (vidiot-gt-test--directive-should-error
     "https://www.youtube.com/playlist?list=PL_TEST :keyword=\"two words\"")))

(ert-deftest vidiot-gt-test/summary-keyword-column-follows-the-source ()
  "Summary rows carry their list's keyword right after the source; a list
without one leaves the cell empty."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert (vidiot-gt-test--list-block
               "* A" "https://www.youtube.com/@a :keyword=news"
               '(("0" "" "a1" "a one" "2026-11-20")))
              (vidiot-gt-test--list-block
               "* B" "https://www.youtube.com/@b"
               '(("0" "" "b1" "b one" "2026-11-21")))
              "* S\n#+VIDIOT-GT_SUMMARY:\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--summary-cells)
                     '(("[[vidiot-gt:b1][B]]" "" "" "" "" "" "10:00" "2026-11-21"
                        "[[https://www.youtube.com/watch?v=b1][b1]]" "b one")
                       ("[[vidiot-gt:a1][A]]" "news" "" "" "" "" "10:00" "2026-11-20"
                        "[[https://www.youtube.com/watch?v=a1][a1]]" "a one"))))
      ;; List tables keep their own layout: no keyword column.
      (goto-char (point-min))
      (should (equal (vidiot-gt-test--first-row-cells)
                     '("0" "" "" "10:00" "2026-11-20"
                       "[[https://www.youtube.com/watch?v=a1][a1]]" "a one"))))))

(ert-deftest vidiot-gt-test/summary-reads-its-old-layout ()
  "A summary table written before the keyword column still gives up its notes."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert (vidiot-gt-test--list-block
               "* A" "https://www.youtube.com/@a :keyword=news"
               '(("0" "" "a1" "a one" "2026-11-20")))
              "* S\n#+VIDIOT-GT_SUMMARY:\n"
              ;; Old layout: source, two notes, then the four fixed cells.
              (vidiot-gt-test--summary-line "[[vidiot-gt:a1][A]]" "watch" "a1" "a one" "2026-11-20")
              "\n")
      (vidiot-gt-test--update-summary)
      (should (equal (vidiot-gt-test--source-note "a1") "watch"))
      (should (equal (car (vidiot-gt-test--summary-cells))
                     '("[[vidiot-gt:a1][A]]" "news" "" "watch" "" "" "10:00" "2026-11-20"
                       "[[https://www.youtube.com/watch?v=a1][a1]]" "a one"))))))

(ert-deftest vidiot-gt-test/summary-keyword-with-more-note-columns ()
  "The layout is told apart with any number of note columns."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 3)))
    (should (equal (vidiot-gt-test--note
                    (vidiot-gt--parse-summary-row
                     "| [[vidiot-gt:a][A]] | news | x | y | z | 1:00 | 2026-11-20 | [[https://www.youtube.com/watch?v=a][a]] | T |")
                    2)
                   "z"))
    (should (equal (cdr (assoc 'keyword
                               (vidiot-gt--parse-summary-row
                                "| [[vidiot-gt:a][A]] | news | x | y | z | 1:00 | 2026-11-20 | [[https://www.youtube.com/watch?v=a][a]] | T |")))
                   "news"))
    ;; One cell fewer: the old layout, without a keyword.
    (let ((old (vidiot-gt--parse-summary-row
                "| [[vidiot-gt:a][A]] | x | y | z | 1:00 | 2026-11-20 | [[https://www.youtube.com/watch?v=a][a]] | T |")))
      (should (equal (cdr (assoc 'keyword old)) ""))
      (should (equal (cdr (assoc 'notes old)) '("x" "y" "z"))))))

(ert-deftest vidiot-gt-test/summary-marked-row-keeps-its-keyword ()
  "A row kept with a warning keeps the keyword it had."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert "* S\n#+VIDIOT-GT_SUMMARY:\n"
              "| [[vidiot-gt:z9][Gone]] | old | keep |  | 10:00 | 2026-11-01 | "
              "[[https://www.youtube.com/watch?v=z9][z9]] | zed |\n")
      (vidiot-gt-test--update-summary)
      (should (equal (car (vidiot-gt-test--summary-cells))
                     '("⚠ [[vidiot-gt:z9][Gone]]" "old" "" "keep" "" "" "10:00" "2026-11-01"
                       "[[https://www.youtube.com/watch?v=z9][z9]]" "zed"))))))

;;; Times in local time; :last-updated on summaries

(ert-deftest vidiot-gt-test/now-is-local-time-with-offset ()
  "The time vidiot-gt writes is local, with its UTC offset, and exact."
  (let ((now (vidiot-gt--now)))
    (should (string-match-p
             "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]T[0-9][0-9]:[0-9][0-9]:[0-9][0-9][+-][0-9][0-9]:[0-9][0-9]\\'"
             now))
    (should (< (abs (float-time (time-subtract (encode-time (iso8601-parse now))
                                               (current-time))))
               5))))

(ert-deftest vidiot-gt-test/timestamps-take-an-offset ()
  "A scrape time may be in UTC (Z) or carry an offset; nothing else."
  (dolist (good '("2026-11-28T10:53:44+09:00" "2026-11-28T01:53:44Z" "2026-11-27T20:53:44-05:00"))
    (should (equal (cadr (vidiot-gt--parse-directive-args
                          (concat "https://www.youtube.com/@x :scraped=" good)))
                   `((scraped . ,good)))))
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (error "should not have been called"))))
    (dolist (bad '("2026-11-28T10:53:44+25:00" "2026-11-28T10:53:44+0900"
                   "2026-11-28T10:53:44+09:60" "2026-11-28T10:53:44 JST"))
      (vidiot-gt-test--directive-should-error
       (concat "https://www.youtube.com/playlist?list=PL_TEST :scraped=" bad)))))

(ert-deftest vidiot-gt-test/refresh-reads-an-offset-scrape-time ()
  "A scrape time with an offset is the same instant as its UTC form."
  (vidiot-gt-test--with-scrape vidiot-gt-test--three-pages 5
    (with-temp-buffer
      ;; 09:00 at +09:00 is 00:00 UTC, as in the UTC version of this test.
      (vidiot-gt-test--seed-old-table
       "https://www.youtube.com/@x/videos :scraped=2026-11-20T09:00:00+09:00")
      (vidiot-gt-update-at-point)
      (should (equal (vidiot-gt-test--scrape-log 'pages) 2))
      (should (equal (vidiot-gt-test--sorted-ids) '("v1" "v2" "v3" "v4" "v5" "vX"))))))

(ert-deftest vidiot-gt-test/days-before-today-count-from-the-local-date ()
  "`-Nd' counts from the date of now as written, in its own time zone."
  (dolist (case '(("2026-11-28T01:00:00+09:00" "-1d" "2026-11-27")
                  ("2026-11-27T20:00:00-05:00" "-0d" "2026-11-27")
                  ("2026-11-28T02:00:00Z" "-7d" "2026-11-21")
                  ("2026-03-01T08:00:00+09:00" "-1d" "2026-02-28")))
    (cl-letf (((symbol-function 'vidiot-gt--now) (lambda () (car case))))
      (should (equal (vidiot-gt--normalize-date (nth 1 case)) (nth 2 case))))))

(ert-deftest vidiot-gt-test/summary-records-last-updated ()
  "A rebuilt summary records when, and keeps its other parameters."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :newest=2\n")
      (vidiot-gt-test--update-summary)
      (goto-char (point-min))
      (re-search-forward "^#\\+VIDIOT-GT_SUMMARY:.*$")
      (should (equal (match-string 0)
                     "#+VIDIOT-GT_SUMMARY: :newest=2 :last-updated=2026-11-28T02:00:00Z"))
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("b2" "a2")))))
  (cl-letf (((symbol-function 'vidiot-gt--now) (lambda () "2026-11-29T18:00:00+09:00"))
            ((symbol-function 'vidiot-gt--async-p) (lambda () nil)))
    (with-temp-buffer
      (vidiot-gt-test--two-lists)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :last-updated=2026-11-28T02:00:00Z\n")
      (vidiot-gt-test--update-summary)
      (goto-char (point-min))
      (re-search-forward "^#\\+VIDIOT-GT_SUMMARY:.*$")
      (should (equal (match-string 0)
                     "#+VIDIOT-GT_SUMMARY: :last-updated=2026-11-29T18:00:00+09:00")))))

(ert-deftest vidiot-gt-test/last-updated-is-for-summaries-only ()
  "Lists record `:scraped'; `:last-updated' on a list is refused."
  (should (equal (car (vidiot-gt--parse-directive-args
                       "https://www.youtube.com/@x :last-updated=2026-11-28T02:00:00Z"))
                 nil))
  (should (equal (vidiot-gt--parse-summary-args ":last-updated=2026-11-28T10:00:00+09:00")
                 '(t ((last-updated . "2026-11-28T10:00:00+09:00"))))))

(ert-deftest vidiot-gt-test/refused-summary-keeps-its-time ()
  "A summary that is not rebuilt does not record a new time."
  (let ((vidiot-gt-user-column-names (vidiot-gt-test--names 1)))
    (vidiot-gt-test--with-summary-clock
      (with-temp-buffer
        (org-mode)
        (let ((before (concat "* S\n#+VIDIOT-GT_SUMMARY: :last-updated=2026-11-01T00:00:00Z\n"
                              "| [[vidiot-gt:a1][A]] | news | x | y | 10:00 | 2026-11-20 | "
                              "[[https://www.youtube.com/watch?v=a1][a1]] | a one |\n")))
          (insert before)
          (should-error (vidiot-gt-test--update-summary) :type 'user-error)
          (should (equal (buffer-string) before)))))))

;;; Summaries select by status: :hide and :show

(ert-deftest vidiot-gt-test/summary-hide-by-status ()
  "`:hide' leaves out the rows whose status is one of its codes, any case."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--status-lists)
      (insert "#+VIDIOT-GT_SUMMARY: :hide=\"wid\"\n")
      (vidiot-gt-test--update-summary)
      (should (equal (sort (mapcar #'car (vidiot-gt-test--summary-rows)) #'string<)
                     '("vf" "vl" "vn" "vp"))))))

(ert-deftest vidiot-gt-test/summary-show-by-status ()
  "`:show' keeps only the rows whose status is one of its codes."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--status-lists)
      (insert "#+VIDIOT-GT_SUMMARY: :show=pl\n")
      (vidiot-gt-test--update-summary)
      (should (equal (sort (mapcar #'car (vidiot-gt-test--summary-rows)) #'string<)
                     '("vl" "vp"))))))

(ert-deftest vidiot-gt-test/summary-show-and-hide-is-an-error ()
  "A summary takes `:show' or `:hide', not both."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--status-lists)
      (insert "#+VIDIOT-GT_SUMMARY: :show=pl :hide=w\n")
      (let ((before (buffer-string)))
        (should-error (vidiot-gt-test--update-summary) :type 'user-error)
        (should (equal (buffer-string) before))))))

(ert-deftest vidiot-gt-test/summary-newest-counts-after-the-status-filter ()
  "`:newest' picks the newest among the rows the status filter keeps."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (vidiot-gt-test--status-lists)
      (insert "#+VIDIOT-GT_SUMMARY: :hide=\"wid\" :newest=2\n")
      (vidiot-gt-test--update-summary)
      ;; Newest first: vn (11-16), vf (11-15); vd (11-14) is hidden.
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("vn" "vf"))))))

(ert-deftest vidiot-gt-test/summary-status-codes-are-checked ()
  "`:hide' and `:show' take status codes only."
  (vidiot-gt-test--with-summary-clock
    (should (equal (vidiot-gt--parse-summary-args ":hide=\"wid\" :show=pl")
                   '(t ((hide . "wid") (show . "pl")))))
    (dolist (bad '(":hide=xyz" ":show=\"w i\"" ":hide="))
      (should (equal (car (vidiot-gt--parse-summary-args bad)) nil)))))

(ert-deftest vidiot-gt-test/summary-marked-rows-are-never-hidden ()
  "A row kept with a warning stays, even when its status is hidden."
  (vidiot-gt-test--with-summary-clock
    (with-temp-buffer
      (org-mode)
      (insert "* S\n#+VIDIOT-GT_SUMMARY: :hide=w\n"
              "| source | keyword | status | date | notes | type | duration | published | video | title |\n"
              "|--------+---------+--------+------+-------+------+----------+-----------+-------+-------|\n"
              "| [[vidiot-gt:z9][Gone]] |  | w |  | keep | video | 10:00 | 2026-11-01 | "
              "[[https://www.youtube.com/watch?v=z9][z9]] | zed |\n")
      (vidiot-gt-test--update-summary)
      (should (equal (mapcar #'car (vidiot-gt-test--summary-rows)) '("z9"))))))

(ert-deftest vidiot-gt-test/lists-refuse-hide-and-show ()
  "`:hide' and `:show' are for summaries; lists keep every row."
  (should (equal (car (vidiot-gt--parse-directive-args "https://www.youtube.com/@x :hide=w")) nil)))

(ert-deftest vidiot-gt-test/summary-line-may-end-in-a-space ()
  "A space after the last parameter of a summary line is not text."
  (should (equal (vidiot-gt--parse-summary-args ":since=2026-11-25 :hide=\"wid\" ")
                 '(t ((since . "2026-11-25") (hide . "wid"))))))

;;; vidiot-gt-summary-test.el ends here
