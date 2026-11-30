;;; vidiot-gt-subscriptions-test.el --- Tests of vidiot-gt-subscriptions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; This file is part of vidiot-gt.  See LICENSE.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; See vidiot-gt-test-helpers.el.

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'vidiot-gt-test-helpers)

;;; The subscriptions table

(ert-deftest vidiot-gt-test/subscriptions-first-update ()
  "C-u reads the subscriptions; the update looks each channel up once and
fills the details and the latest upload."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions (vidiot-gt-test--reader-of vidiot-gt-test--channels)
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point '(4))
        (should (equal (vidiot-gt-test--header-cells)
                       '("channel" "keyword" "notes" "videos" "description" "last" "latest"
                         "subscribers" "channel-id")))
        (let ((alpha (vidiot-gt-test--subscription "@alpha")))
          (should (equal (cdr (assoc 'channel-id alpha)) "UCalpha"))
          (should (equal (cdr (assoc 'title alpha)) "Alpha Channel"))
          (should (equal (cdr (assoc 'url alpha)) "https://www.youtube.com/@alpha"))
          (should (equal (cdr (assoc 'videos alpha)) "42"))
          (should (equal (cdr (assoc 'subscribers alpha)) "1500"))
          (should (equal (cdr (assoc 'last alpha)) "2026-11-29"))
          (should (equal (cdr (assoc 'latest alpha)) "Latest of UCalpha"))
          ;; Its first line, whole.
          (should (equal (cdr (assoc 'description alpha))
                         "Long description of UCalpha that goes on.")))
        (should (string-match-p "^#\\+VIDIOT-GT_SUBSCRIPTIONS: :scraped=2026-11-30T09:00:00\\+09:00$"
                                (vidiot-gt-test--first-line)))))))

(ert-deftest vidiot-gt-test/subscriptions-key-lookup-keeps-the-line ()
  "Looking up the API key may change the match data (authinfo does);
the update still reads its own line."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions (vidiot-gt-test--reader-of vidiot-gt-test--channels)
      (cl-letf (((symbol-function 'vidiot-gt--get-api-key)
                 (lambda () (string-match "\\(x\\)?y" "y") "FAKE")))
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
          (goto-char (point-min))
          (vidiot-gt-update-at-point '(4))
          (should (vidiot-gt-test--subscription "@alpha")))))))

(ert-deftest vidiot-gt-test/subscriptions-relative-links ()
  "A reader may give a channel's link as it appears in the page (/@name);
the table links to the full address."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions
        (vidiot-gt-test--reader-of
         (mapcar (lambda (c) (append (list :url (concat "/" (plist-get c :handle))) c))
                 vidiot-gt-test--channels))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point '(4))
        (should (equal (cdr (assoc 'url (vidiot-gt-test--subscription "@alpha")))
                       "https://www.youtube.com/@alpha"))))))

(ert-deftest vidiot-gt-test/subscriptions-lookups-skip-without-recursion ()
  "Rows that already have a channel ID are passed over without a request
and without nesting a call per row, however many there are."
  (let* ((rows (mapcar (lambda (n) `((handle . ,(format "@c%d" n))
                                     (channel-id . ,(format "UC%d" n))))
                       (number-sequence 1 5000)))
         (result nil))
    (vidiot-gt--subscriptions-lookups
     rows nil
     (lambda (&rest _) (error "No lookup is needed"))
     (lambda (done) (setq result done)))
    (should (equal result rows))))

(ert-deftest vidiot-gt-test/subscription-handle-of-relative-link ()
  "A row whose link is relative to the site (/@name) still has a handle."
  (should (equal (vidiot-gt--extract-channel-handle "/@alpha") "@alpha"))
  (should (equal (vidiot-gt--extract-channel-handle "https://www.youtube.com/@alpha") "@alpha"))
  (should-not (vidiot-gt--extract-channel-handle "/watch?v=x")))

(ert-deftest vidiot-gt-test/subscription-handle-not-ascii ()
  "Handles may be in any script; their links are percent-encoded."
  (should (equal (vidiot-gt--extract-channel-handle
                  "https://www.youtube.com/@%E3%81%97%E3%81%AE%E3%81%9B%E3%82%93%E3%81%9B%E3%81%84")
                 "@しのせんせい"))
  (should (equal (vidiot-gt--extract-channel-handle "/@竹中大工道具館-d4k") "@竹中大工道具館-d4k"))
  (should (equal (vidiot-gt--extract-channel-handle "https://www.youtube.com/@alpha/videos")
                 "@alpha")))

(ert-deftest vidiot-gt-test/subscriptions-error-at-start-leaves-no-job ()
  "When starting a background update fails, its line is not left marked
as updating."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions (lambda (_callback _errback) (error "Reader failed"))
      (cl-letf (((symbol-function 'vidiot-gt--async-p) (lambda () t)))
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
          (goto-char (point-min))
          (should-error (vidiot-gt-update-at-point '(4)))
          (should-not (seq-find (lambda (o) (overlay-get o 'vidiot-gt-job))
                                (overlays-in (point-min) (point-max)))))))))

(ert-deftest vidiot-gt-test/subscriptions-cells-keep-their-text ()
  "Cells are not cut: org shows them narrowed, by the format's widths."
  (let ((cells (vidiot-gt--subscription-cells
                `((title . "A very long channel name, longer than forty columns")
                  (url . "https://www.youtube.com/@a") (keyword . "") (notes . nil)
                  (description . "Short") (latest . "日本語のとても長いタイトル、とても長い")))))
    (should (equal (car cells)
                   "[[https://www.youtube.com/@a][A very long channel name, longer than forty columns]]"))
    (should (member "日本語のとても長いタイトル、とても長い" cells))))

(ert-deftest vidiot-gt-test/subscriptions-default-widths ()
  "The default format narrows the channel, the description and the latest
title to 40 columns, with a width-cookie row."
  (should (equal (vidiot-gt--subscription-widths)
                 '(40 nil nil nil 40 nil 40 nil nil)))
  (should (string-match-p "^|-.*\n| <40> +| +| +| +| <40> +| +| <40> +| +| +|$"
                          (vidiot-gt--subscriptions-text nil))))

(ert-deftest vidiot-gt-test/subscriptions-own-note-columns ()
  "A subscriptions table has its own note columns, not those of lists;
a name of one of its own columns is refused."
  (let ((vidiot-gt-user-column-names '("a" "b" "c")))
    (should (equal (vidiot-gt--subscription-columns)
                   '("channel" "keyword" "notes" "videos" "description" "last" "latest"
                     "subscribers" "channel-id")))
    (let ((vidiot-gt-subscriptions-user-column-names '("seen" "notes")))
      (should (equal (vidiot-gt--subscription-columns)
                     '("channel" "keyword" "seen" "notes" "videos" "description" "last"
                       "latest" "subscribers" "channel-id")))
      (should (equal (vidiot-gt--subscription-cells
                      '((title . "A") (url . "u") (notes . ("x"))))
                     '("[[u][A]]" "" "x" "" "" "" "" "" "" ""))))
    (let ((vidiot-gt-subscriptions-user-column-names '("videos")))
      (should-error (vidiot-gt--subscription-columns) :type 'user-error))))

(ert-deftest vidiot-gt-test/subscriptions-update-without-prefix ()
  "Without C-u the reader is not called, and channels with an ID are not
looked up again: one details request and the feeds."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions (lambda (_cb _eb) (error "should not be called"))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n"
                "| channel | keyword | notes | videos | description | last | latest | subscribers | channel-id |\n"
                "|-\n"
                "| [[https://www.youtube.com/@alpha][Alpha Channel]] | emacs | good |  |  |  |  |  | UCalpha |\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should-not (seq-some (lambda (u) (string-match-p "forHandle" u)) requests))
        (should (= (seq-count (lambda (u) (string-match-p "/channels" u)) requests) 1))
        (let ((alpha (vidiot-gt-test--subscription "@alpha")))
          (should (equal (cdr (assoc 'keyword alpha)) "emacs"))
          (should (equal (cdr (assoc 'notes alpha)) '("good")))
          (should (equal (cdr (assoc 'videos alpha)) "42")))))))

(ert-deftest vidiot-gt-test/subscriptions-merge ()
  "A new subscription is added, a lost one is marked (not deleted), and one
that comes back loses its mark; marks and notes are kept."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions
        (vidiot-gt-test--reader-of (list (cadr vidiot-gt-test--channels)))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n"
                "| channel | keyword | notes | videos | description | last | latest | subscribers | channel-id |\n"
                "|-\n"
                "| [[https://www.youtube.com/@alpha][Alpha Channel]] | emacs | good |  |  |  |  |  | UCalpha |\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point '(4))
        (let ((alpha (vidiot-gt-test--subscription "@alpha")))
          (should (equal (cdr (assoc 'keyword alpha)) "emacs"))
          (should (cdr (assoc 'gone alpha)))
          (should (equal (cdr (assoc 'notes alpha)) '("good"))))
        (should (vidiot-gt-test--subscription "@beta"))
        ;; Alpha comes back.
        (let ((vidiot-gt-subscriptions-reader (vidiot-gt-test--reader-of vidiot-gt-test--channels)))
          (goto-char (point-min))
          (vidiot-gt-update-at-point '(4))
          (should-not (cdr (assoc 'gone (vidiot-gt-test--subscription "@alpha")))))))))

(ert-deftest vidiot-gt-test/subscriptions-prefix-without-reader ()
  "C-u needs a subscription reader."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions nil
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
        (goto-char (point-min))
        (should-error (vidiot-gt-update-at-point '(4)) :type 'user-error)))))

(ert-deftest vidiot-gt-test/subscriptions-failing-feed-leaves-its-row ()
  "A feed that fails leaves that channel's latest upload as it was."
  (let ((failing-feed "UCbeta"))
    (vidiot-gt-test--with-subscriptions (vidiot-gt-test--reader-of vidiot-gt-test--channels)
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point '(4))
        (should (equal (cdr (assoc 'last (vidiot-gt-test--subscription "@alpha"))) "2026-11-29"))
        (should (equal (cdr (assoc 'last (vidiot-gt-test--subscription "@beta"))) ""))))))

(ert-deftest vidiot-gt-test/async-subscriptions-match-sync ()
  "In the background the subscriptions table comes out as it does when blocking."
  (let* ((failing-feed nil)
         (sync (vidiot-gt-test--with-subscriptions (vidiot-gt-test--reader-of vidiot-gt-test--channels)
                 (with-temp-buffer
                   (org-mode)
                   (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
                   (goto-char (point-min))
                   (vidiot-gt-update-at-point '(4))
                   (buffer-string)))))
    (vidiot-gt-test--with-async (vidiot-gt-test--subscriptions-responder nil)
      (cl-letf (((symbol-function 'vidiot-gt--now) (lambda () "2026-11-30T09:00:00+09:00"))
                ((symbol-function 'vidiot-gt--fetch-feed-async)
                 (lambda (url callback errback)
                   (setq vidiot-gt-test--async-queue
                         (append vidiot-gt-test--async-queue (list (list url callback errback)))))))
        (let ((vidiot-gt-subscriptions-reader (vidiot-gt-test--reader-of vidiot-gt-test--channels))
              (vidiot-gt--time-zone "UTC0"))
          (with-temp-buffer
            (org-mode)
            (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
            (goto-char (point-min))
            (vidiot-gt-update-at-point '(4))
            (vidiot-gt-test--drain)
            (should (equal (buffer-string) sync))))))))

;;; The subscriptions format: `vidiot-gt-subscriptions-format'

(ert-deftest vidiot-gt-test/subscriptions-format-default ()
  "The default format gives the columns subscriptions tables have always had."
  (should (equal (vidiot-gt--subscription-columns)
                 '("channel" "keyword" "notes" "videos" "description" "last" "latest"
                   "subscribers" "channel-id"))))

(ert-deftest vidiot-gt-test/subscriptions-format-chooses-and-orders ()
  "A format chooses the columns and their order; the cells follow it."
  (let ((vidiot-gt-subscriptions-format "%c %d %T %k %n"))
    (should (equal (vidiot-gt--subscription-columns)
                   '("channel" "last" "latest" "keyword" "notes")))
    (should (equal (vidiot-gt--subscription-cells
                    '((title . "A") (url . "u") (keyword . "emacs") (notes . ("x"))
                      (last . "2026-11-29") (latest . "New video") (videos . "42")))
                   '("[[u][A]]" "2026-11-29" "New video" "emacs" "x")))))

(ert-deftest vidiot-gt-test/subscriptions-format-places-note-columns ()
  "%nK places the K-th note column on its own."
  (let ((vidiot-gt-subscriptions-user-column-names '("seen" "notes"))
        (vidiot-gt-subscriptions-format "%c %n2 %k %n1"))
    (should (equal (vidiot-gt--subscription-columns)
                   '("channel" "notes" "keyword" "seen")))
    (should (equal (vidiot-gt--subscription-cells
                    '((title . "A") (url . "u") (keyword . "k") (notes . ("s" "n"))))
                   '("[[u][A]]" "n" "k" "s")))))

(ert-deftest vidiot-gt-test/subscriptions-format-refuses-losing-data ()
  "A format without the channel, the keyword or the notes is refused: a
rewrite would lose them.  So is a code that is not a field."
  (dolist (format '("%k %n %V" "%c %n %V" "%c %k %V" "%c %k %n %x"))
    (let ((vidiot-gt-subscriptions-format format))
      (should-error (vidiot-gt--subscription-columns) :type 'user-error))))

(ert-deftest vidiot-gt-test/subscriptions-format-change-rewrites-table ()
  "A table written in another layout is read by its header and rewritten
in the format's; keywords and notes are kept."
  (let ((failing-feed nil)
        (vidiot-gt-subscriptions-format "%c %k %n %d %T %i"))
    (vidiot-gt-test--with-subscriptions (lambda (_cb _eb) (error "should not be called"))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n"
                "| channel | keyword | notes | videos | description | last | latest | subscribers | channel-id |\n"
                "|-\n"
                "| [[https://www.youtube.com/@alpha][Alpha Channel]] | emacs | good | 1 | d | | | 2 | UCalpha |\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (vidiot-gt-test--header-cells)
                       '("channel" "keyword" "notes" "last" "latest" "channel-id")))
        (let ((alpha (vidiot-gt-test--subscription "@alpha")))
          (should (equal (cdr (assoc 'keyword alpha)) "emacs"))
          (should (equal (cdr (assoc 'notes alpha)) '("good")))
          (should (equal (cdr (assoc 'last alpha)) "2026-11-29")))))))

;;; A reader that fails: the update ends, and nothing changes

(defconst vidiot-gt-test--subscriptions-table
  (concat "#+VIDIOT-GT_SUBSCRIPTIONS: :scraped=2026-11-01T09:00:00+09:00\n"
          "| channel | keyword | notes | videos | description | last | latest | subscribers | channel-id |\n"
          "|-\n"
          "| [[https://www.youtube.com/@alpha][Alpha Channel]] | emacs | good |  |  |  |  |  | UCalpha |\n")
  "A subscriptions table, updated once.")

(defmacro vidiot-gt-test--with-messages (&rest body)
  "Run BODY; return the messages it showed, oldest first."
  (declare (indent 0))
  `(let ((shown nil))
     (cl-letf (((symbol-function 'message)
                (lambda (format &rest args)
                  (when format (push (apply #'format format args) shown)))))
       ,@body)
     (nreverse shown)))

(ert-deftest vidiot-gt-test/subscriptions-reader-fails ()
  "A reader that fails leaves the table and :scraped as they were, and
says why."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions (vidiot-gt-test--failing-reader "the browser did not answer")
      (with-temp-buffer
        (org-mode)
        (insert vidiot-gt-test--subscriptions-table)
        (goto-char (point-min))
        (let ((shown (vidiot-gt-test--with-messages (vidiot-gt-update-at-point '(4)))))
          (should (equal (buffer-string) vidiot-gt-test--subscriptions-table))
          (should (seq-some (lambda (m) (string-match-p "not updated: the browser did not answer" m))
                            shown))
          (should-not requests))))))

(ert-deftest vidiot-gt-test/subscriptions-reader-fails-in-the-background ()
  "In the background, a failing reader ends the job: no line stays
updating, and nothing changes."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions (vidiot-gt-test--failing-reader "no answer")
      (cl-letf (((symbol-function 'vidiot-gt--async-p) (lambda () t)))
        (with-temp-buffer
          (org-mode)
          (insert vidiot-gt-test--subscriptions-table)
          (goto-char (point-min))
          (vidiot-gt-update-at-point '(4))
          (should-not (vidiot-gt--jobs))
          (should (equal (buffer-string) vidiot-gt-test--subscriptions-table)))))))

(ert-deftest vidiot-gt-test/subscriptions-reader-gives-no-channels ()
  "What is not a list of channels is a failure, not a table to write."
  (let ((failing-feed nil))
    (dolist (bad '("text" ("not a plist") ((:title "No address"))))
      (vidiot-gt-test--with-subscriptions (vidiot-gt-test--reader-of bad)
        (with-temp-buffer
          (org-mode)
          (insert vidiot-gt-test--subscriptions-table)
          (goto-char (point-min))
          (vidiot-gt-update-at-point '(4))
          (should (equal (buffer-string) vidiot-gt-test--subscriptions-table)))))))

(ert-deftest vidiot-gt-test/subscriptions-reader-answers-after-cancel ()
  "An answer that comes after the update was cancelled is ignored."
  (let* ((failing-feed nil)
         (later nil)
         (reader (lambda (callback _errback) (setq later callback))))
    (vidiot-gt-test--with-subscriptions reader
      (cl-letf (((symbol-function 'vidiot-gt--async-p) (lambda () t)))
        (with-temp-buffer
          (org-mode)
          (insert vidiot-gt-test--subscriptions-table)
          (goto-char (point-min))
          (vidiot-gt-update-at-point '(4))
          (should (vidiot-gt--jobs))
          (vidiot-gt-cancel)
          (funcall later vidiot-gt-test--channels)
          (should-not requests)
          (should (equal (buffer-string) vidiot-gt-test--subscriptions-table)))))))

(ert-deftest vidiot-gt-test/subscriptions-text-after-the-link ()
  "Text after the channel link is the user's: it is read with the row,
the link still gives the channel, and updates write it back."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions (vidiot-gt-test--reader-of vidiot-gt-test--channels)
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n"
                "| channel | keyword | notes | videos | description | last | latest | subscribers | channel-id |\n"
                "|-\n"
                "| [[https://www.youtube.com/@alpha][Alpha Channel]] *liked* | emacs |  |  |  |  |  |  | UCalpha |\n")
        (goto-char (point-min))
        (let ((alpha (vidiot-gt-test--subscription "@alpha")))
          (should (equal (cdr (assoc 'title alpha)) "Alpha Channel"))
          (should (equal (cdr (assoc 'after alpha)) "*liked*")))
        (vidiot-gt-update-at-point)
        (should (string-match-p
                 "^| \\[\\[https://www.youtube.com/@alpha\\]\\[Alpha Channel\\]\\] \\*liked\\* +| emacs "
                 (buffer-string)))
        ;; C-u: the reader gives the channel again; the text stays.
        (vidiot-gt-update-at-point '(4))
        (should (equal (cdr (assoc 'after (vidiot-gt-test--subscription "@alpha")))
                       "*liked*"))
        ;; A channel marked gone keeps it too, after its mark and link.
        (let ((vidiot-gt-subscriptions-reader
               (vidiot-gt-test--reader-of (list (cadr vidiot-gt-test--channels)))))
          (vidiot-gt-update-at-point '(4)))
        (should (string-match-p
                 "^| ⚠ \\[\\[https://www.youtube.com/@alpha\\]\\[Alpha Channel\\]\\] \\*liked\\* +|"
                 (buffer-string)))))))

;;; vidiot-gt-subscriptions-test.el ends here
