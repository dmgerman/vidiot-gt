;;; vidiot-gt-test.el --- Offline unit tests for vidiot-gt  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; This file is part of vidiot-gt.  See LICENSE.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Offline tests: pure helpers and merge logic exercised without any
;; network access.  Anything that reaches the YouTube API is stubbed at
;; the `vidiot-gt--fetch-json' seam.  Runs under `make test'.
;;
;; Live/integration tests live in `vidiot-gt-live-test.el' and are
;; opt-in via `make test-live'.

;;; Code:

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'vidiot-gt)

;; Dates in the tables are local dates; the suite pins the zone so its
;; results do not depend on where it runs (CI in UTC, the author in
;; Japan).  Tests about the zone bind it themselves.
(setq vidiot-gt--time-zone "UTC0")

;;; URL parsing

(ert-deftest vidiot-gt-test/extract-playlist-id ()
  (should (equal (vidiot-gt--extract-playlist-id
                  "https://www.youtube.com/playlist?list=PLABC123")
                 "PLABC123"))
  (should (equal (vidiot-gt--extract-playlist-id
                  "https://www.youtube.com/playlist?list=PLABC123&si=xyz")
                 "PLABC123"))
  (should (null (vidiot-gt--extract-playlist-id
                 "https://www.youtube.com/@someone/videos"))))

(ert-deftest vidiot-gt-test/extract-channel-handle ()
  (should (equal (vidiot-gt--extract-channel-handle
                  "https://www.youtube.com/@mynameisandong/videos")
                 "@mynameisandong"))
  (should (equal (vidiot-gt--extract-channel-handle
                  "https://www.youtube.com/@handle")
                 "@handle"))
  (should (null (vidiot-gt--extract-channel-handle
                 "https://www.youtube.com/playlist?list=PLABC"))))

(ert-deftest vidiot-gt-test/channel-tab-playlist-id ()
  "Each channel tab maps to its own playlist; anything else keeps the uploads."
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/videos")
                 "UULFabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/streams")
                 "UULVabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/shorts/")
                 "UUSHabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone")
                 "UUabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/playlists")
                 "UUabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/videosx")
                 "UUabc")))

(ert-deftest vidiot-gt-test/channel-tab-playlists-are-uploads-playlists ()
  "Tab playlists are ordered newest-first, so `:since' may stop early on them."
  (dolist (prefix '("UULF" "UULV" "UUSH"))
    (should (vidiot-gt--uploads-playlist-p (concat prefix "abc")))))

(ert-deftest vidiot-gt-test/update-fetches-the-tab-named-in-the-url ()
  "A channel URL fetches the playlist of the tab it names."
  (dolist (case '(("https://www.youtube.com/@someone/streams" . "UULVabc")
                  ("https://www.youtube.com/@someone/videos" . "UULFabc")
                  ("https://www.youtube.com/@someone" . "UUabc")))
    (let ((requested nil))
      (cl-letf (((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
                 (lambda (_handle) "UUabc"))
                ((symbol-function 'vidiot-gt--fetch-all-videos)
                 (lambda (id &rest _)
                   (push id requested)
                   (vidiot-gt-test--fetch-result
                    (vidiot-gt-test--fake-fetched '("v1"))))))
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_LIST: " (car case) "\n")
          (goto-char (point-min))
          (vidiot-gt-update-at-point)
          (should (equal requested (list (cdr case)))))))))

(ert-deftest vidiot-gt-test/extract-video-id ()
  (should (equal (vidiot-gt--extract-video-id
                  "https://www.youtube.com/watch?v=abc123")
                 "abc123"))
  (should (equal (vidiot-gt--extract-video-id
                  "https://www.youtube.com/watch?v=abc123&t=42s")
                 "abc123")))

;;; Duration and date formatting

(ert-deftest vidiot-gt-test/format-duration-nil ()
  (should (equal (vidiot-gt--format-duration nil) "N/A")))

(ert-deftest vidiot-gt-test/format-duration-seconds-only ()
  (should (equal (vidiot-gt--format-duration "PT45S") "0:45")))

(ert-deftest vidiot-gt-test/format-duration-mm-ss ()
  (should (equal (vidiot-gt--format-duration "PT7M13S") "7:13")))

(ert-deftest vidiot-gt-test/format-duration-hh-mm-ss ()
  (should (equal (vidiot-gt--format-duration "PT1H2M3S") "1:02:03"))
  (should (equal (vidiot-gt--format-duration "PT2H") "2:00:00")))

(ert-deftest vidiot-gt-test/format-date ()
  (should (equal (vidiot-gt--format-date "2024-01-15T10:30:00Z") "2024-01-15"))
  (should (equal (vidiot-gt--format-date nil) "N/A"))
  (should (equal (vidiot-gt--format-date "garbage") "N/A")))

(ert-deftest vidiot-gt-test/make-video-url ()
  (should (equal (vidiot-gt--make-video-url "abc123")
                 "https://www.youtube.com/watch?v=abc123")))

;;; Chunking

(ert-deftest vidiot-gt-test/chunk-list-empty ()
  (should (equal (vidiot-gt--chunk-list '() 3) '())))

(ert-deftest vidiot-gt-test/chunk-list-exact ()
  (should (equal (vidiot-gt--chunk-list '(1 2 3 4) 2)
                 '((1 2) (3 4)))))

(ert-deftest vidiot-gt-test/chunk-list-remainder ()
  (should (equal (vidiot-gt--chunk-list '(1 2 3 4 5) 2)
                 '((1 2) (3 4) (5)))))

;;; API URL construction

(ert-deftest vidiot-gt-test/api-url ()
  (let ((url (vidiot-gt--api-url "playlistItems"
                                  '(("part" . "snippet") ("key" . "K&Y")))))
    (should (string-prefix-p "https://www.googleapis.com/youtube/v3/playlistItems?" url))
    (should (string-match-p "part=snippet" url))
    ;; Ampersand in key must be hex-encoded, not treated as a param separator.
    (should (string-match-p "key=K%26Y" url))))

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

(defun vidiot-gt-test--note (row n)
  "Return the Nth note (from 0) of table ROW."
  (nth n (cdr (assoc 'notes row))))

(defun vidiot-gt-test--mkrow (index note1 note2 vid title)
  "Build a table row alist for tests, with notes NOTE1 and NOTE2."
  `((index . ,index)
    (notes . (,note1 ,note2))
    (duration . "0:00")
    (published . "2024-01-01")
    (url . ,(format "[[https://www.youtube.com/watch?v=%s][%s]]" vid vid))
    (video-id . ,vid)
    (title . ,title)))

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

;;; Fetch layer with mocked HTTP

(defun vidiot-gt-test--fetch-result (videos)
  "Shape VIDEOS as the (TOTAL . VIDEOS) `vidiot-gt--fetch-all-videos' returns.
A stubbed fetch always represents a complete fetch, so TOTAL is exact
and the first video sits at absolute position 0."
  (cons (length videos) videos))

(defun vidiot-gt-test--stub-response (playlist-response videos-response)
  "Return a `vidiot-gt--fetch-json' replacement.
PLAYLIST-RESPONSE is served for `playlistItems' URLs; VIDEOS-RESPONSE
for `videos' URLs.  Both are alists shaped like parsed JSON."
  (lambda (url)
    (cond
     ((string-match-p "/playlistItems" url) playlist-response)
     ((string-match-p "/videos" url) videos-response)
     (t (error "vidiot-gt-test: unexpected URL %s" url)))))

(defun vidiot-gt-test--playlist-item (video-id title published &optional added)
  "Build a playlistItems API item shaped like the real response.
PUBLISHED is the video's own publication time, carried in
`contentDetails.videoPublishedAt'.  ADDED is when the video was added
to the playlist, carried in `snippet.publishedAt'; it defaults to
PUBLISHED, which is what a channel's uploads playlist reports."
  `((snippet . ((title . ,title) (publishedAt . ,(or added published))))
    (contentDetails . ((videoId . ,video-id)
                       (videoPublishedAt . ,published)))))

(ert-deftest vidiot-gt-test/fetch-all-videos-mocked ()
  (let* ((playlist `((items . (,(vidiot-gt-test--playlist-item "v1" "Alpha" "2024-01-01T00:00:00Z")
                               ,(vidiot-gt-test--playlist-item "v2" "Beta"  "2024-01-02T00:00:00Z")))))
         (videos   `((items . (((id . "v1") (contentDetails . ((duration . "PT1M"))))
                               ((id . "v2") (contentDetails . ((duration . "PT2M"))))))))
         (result nil))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json)
               (vidiot-gt-test--stub-response playlist videos)))
      (setq result (vidiot-gt--fetch-all-videos "PL_TEST")))
    ;; A complete fetch reports an exact total.
    (should (equal (car result) 2))
    (should (equal (length (cdr result)) 2))
    ;; `--fetch-all-videos' reverses to oldest-first order.
    (should (equal (cdr (assoc 'id (car (cdr result)))) "v2"))
    (should (equal (cdr (assoc 'duration (car (cdr result)))) "PT2M"))))

(ert-deftest vidiot-gt-test/published-date-is-the-videos-not-the-playlists ()
  "The date column shows when the video was published, not when it was
added to the playlist.  On a hand-curated playlist those differ, and
`snippet.publishedAt' would show the day the playlist was built."
  (let* ((item (vidiot-gt-test--playlist-item
                "v1" "Old video"
                "2019-05-04T00:00:00Z"      ; published in 2019
                "2026-09-21T00:00:00Z"))    ; added to the playlist today
         (playlist `((items . (,item))))
         (videos '((items . (((id . "v1")
                              (contentDetails . ((duration . "PT1M")))))))))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json)
               (vidiot-gt-test--stub-response playlist videos)))
      (let ((video (car (cdr (vidiot-gt--fetch-all-videos "PL_TEST")))))
        (should (equal (cdr (assoc 'published video)) "2019-05-04"))))))

(ert-deftest vidiot-gt-test/published-date-falls-back-to-snippet ()
  "When the API omits `videoPublishedAt', the snippet date is used."
  (let* ((playlist '((items . (((snippet . ((title . "T")
                                            (publishedAt . "2020-02-02T00:00:00Z")))
                                (contentDetails . ((videoId . "v1"))))))))
         (videos '((items . (((id . "v1")
                              (contentDetails . ((duration . "PT1M")))))))))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json)
               (vidiot-gt-test--stub-response playlist videos)))
      (let ((video (car (cdr (vidiot-gt--fetch-all-videos "PL_TEST")))))
        (should (equal (cdr (assoc 'published video)) "2020-02-02"))))))

(ert-deftest vidiot-gt-test/since-filters-on-video-publication-date ()
  "`:since' compares against publication, not the playlist-add date.
A 2019 video added to the playlist today must not survive
`:since=20260101'."
  (let* ((old (vidiot-gt-test--playlist-item
               "v-old" "Old video"
               "2019-05-04T00:00:00Z" "2026-09-21T00:00:00Z"))
         (new (vidiot-gt-test--playlist-item
               "v-new" "New video"
               "2026-03-03T00:00:00Z" "2026-09-21T00:00:00Z"))
         (playlist `((items . (,old ,new))))
         (videos '((items . (((id . "v-old")
                              (contentDetails . ((duration . "PT1M"))))
                             ((id . "v-new")
                              (contentDetails . ((duration . "PT1M")))))))))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json)
               (vidiot-gt-test--stub-response playlist videos)))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:since=20260101\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                               (vidiot-gt-test--parsed-rows))
                       '("v-new")))))))

(ert-deftest vidiot-gt-test/fetch-api-error-signalled ()
  (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
            ((symbol-function 'url-retrieve-synchronously)
             (lambda (&rest _)
               (with-current-buffer (generate-new-buffer " *fake-http*")
                 (insert "HTTP/1.1 400 Bad Request\r\n\r\n"
                         "{\"error\": {\"message\": \"quota exceeded\"}}")
                 (current-buffer)))))
    (should-error (vidiot-gt--fetch-json "https://example/videos")
                  :type 'error)))

;;; Buffer-level flow with mocked fetch

(defun vidiot-gt-test--seed-buffer (directive-line rows)
  "Insert DIRECTIVE-LINE followed by ROWS (list of strings) into current buffer."
  (org-mode)
  (insert directive-line "\n")
  (dolist (r rows) (insert r "\n")))

(defun vidiot-gt-test--fake-fetched (ids)
  "Build a fake fetch result: one video per id in IDS, ordered as given."
  (let ((i 0))
    (mapcar (lambda (id)
              (prog1
                  `((id . ,id) (title . ,(format "T-%s" id))
                    (duration . ,(format "PT%dM" (1+ i)))
                    (published . "2024-01-01")
                    (url . ,(format "https://www.youtube.com/watch?v=%s" id)))
                (setq i (1+ i))))
            ids)))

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

(defun vidiot-gt-test--directive-should-error (line)
  "Insert LINE as a directive and assert `vidiot-gt-update-at-point'
signals a `user-error'."
  (with-temp-buffer
    (org-mode)
    (insert "#+VIDIOT-GT_LIST: " line "\n")
    (goto-char (point-min))
    (should-error (vidiot-gt-update-at-point) :type 'user-error)))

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

;;; ISO 8601 → seconds

(ert-deftest vidiot-gt-test/iso8601-to-seconds ()
  (should (equal (vidiot-gt--iso8601-to-seconds "PT45S") 45))
  (should (equal (vidiot-gt--iso8601-to-seconds "PT2M") 120))
  (should (equal (vidiot-gt--iso8601-to-seconds "PT7M13S") (+ (* 7 60) 13)))
  (should (equal (vidiot-gt--iso8601-to-seconds "PT1H2M3S")
                 (+ 3600 (* 2 60) 3)))
  (should (null (vidiot-gt--iso8601-to-seconds nil))))

;;; :min-length filter

(defun vidiot-gt-test--fake-videos-with-durations (specs)
  "Build fake fetched videos from SPECS, a list of (ID ISO-DURATION) pairs."
  (mapcar (lambda (spec)
            (let ((id (nth 0 spec))
                  (dur (nth 1 spec)))
              `((id . ,id) (title . ,(format "T-%s" id))
                (duration . ,dur)
                (published . "2024-01-01")
                (url . ,(format "https://www.youtube.com/watch?v=%s" id)))))
          specs))

(defun vidiot-gt-test--rows-by-index ()
  "Parse every table row in the buffer, ordered by index (oldest first).
Tests of what a table holds use this; the order a table shows its
rows in is tested on its own (see `vidiot-gt-test/list-is-newest-first')."
  (vidiot-gt--sort-rows (vidiot-gt-test--parsed-rows)))

(defun vidiot-gt-test--parsed-rows ()
  "Parse every table row in the current buffer as alists, in buffer order.
Each table is read as vidiot-gt reads it, so header rows are not rows."
  (save-excursion
    (goto-char (point-min))
    (let (acc)
      (while (re-search-forward "^[[:space:]]*|" nil t)
        (beginning-of-line)
        (let ((start (point)))
          (while (and (not (eobp)) (looking-at "^[[:space:]]*|"))
            (forward-line 1))
          (setq acc (append acc (vidiot-gt--parse-table start (point))))))
      acc)))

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
  "Videos filtered out but present in the old table keep their index."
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
          ;; The short one is preserved with the index and annotation it had.
          (let ((s (cdr (assoc "v-short" by-vid))))
            (should s)
            (should (equal (cdr (assoc 'index s)) "0"))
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

(defun vidiot-gt-test--fake-videos (specs)
  "Build fake fetched videos from SPECS, a list of (ID PUBLISHED TITLE)."
  (mapcar (lambda (spec)
            (let ((id (nth 0 spec))
                  (published (nth 1 spec))
                  (title (nth 2 spec)))
              `((id . ,id) (title . ,title)
                (duration . "PT10M")
                (published . ,published)
                (url . ,(format "https://www.youtube.com/watch?v=%s" id)))))
          specs))

(defun vidiot-gt-test--ids-after-update (directive-args fetched)
  "Run an update with DIRECTIVE-ARGS over FETCHED and return the row IDs."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: " directive-args "\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (mapcar (lambda (r) (cdr (assoc 'video-id r)))
              (vidiot-gt-test--rows-by-index)))))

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
                 "VIDIOT-GT_LIST:.*\n| # .*\n|-.*\n| 0 " text))))))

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
      (should (re-search-forward "PL_ONE :scraped=[^\n]*\n| # .*\n|-.*\n| 1 .*\n| 0 .*\n" nil t))
      (should (re-search-forward "PL_TWO :scraped=[^\n]*\n| # .*\n|-.*\n| 1 .*\n| 0 .*\n" nil t)))))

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

(defun vidiot-gt-test--paged-stub (pages total)
  "Return a `vidiot-gt--fetch-json' replacement serving PAGES in order.
PAGES is a list of lists of (ID PUBLISHED TITLE) specs, newest page
first, as the real API returns them.  TOTAL is reported as the
playlist's size.  The returned closure records how many playlistItems
requests it served in its `vidiot-gt-test--pages-served' property."
  (let ((remaining pages)
        (served 0))
    (lambda (url)
      (cond
       ((string-match-p "/playlistItems" url)
        (let* ((page (car remaining))
               (more (cdr remaining)))
          (setq served (1+ served)
                remaining more)
          (put 'vidiot-gt-test--pages-served 'count served)
          `((pageInfo . ((totalResults . ,total)))
            ,@(when more '((nextPageToken . "NEXT")))
            (items . ,(mapcar (lambda (spec)
                                (vidiot-gt-test--playlist-item
                                 (nth 0 spec)
                                 (nth 2 spec)
                                 (concat (nth 1 spec) "T00:00:00Z")))
                              page)))))
       ((string-match-p "/videos" url)
        '((items . nil)))
       (t (error "vidiot-gt-test: unexpected URL %s" url))))))

(defun vidiot-gt-test--pages-served ()
  "Return how many playlistItems pages the last paged stub served."
  (get 'vidiot-gt-test--pages-served 'count))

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

;;; Subtitles (WebVTT)

(defconst vidiot-gt-test--rolling-vtt
  (concat "WEBVTT\nKind: captions\nLanguage: en\n\n"
          "00:00:00.000 --> 00:00:02.990 align:start position:0%\n \n"
          "Good<00:00:00.320><c> morning.</c><00:00:01.400><c> It's</c>\n\n"
          "00:00:02.990 --> 00:00:03.000 align:start position:0%\n"
          "Good morning. It's\n \n\n"
          "00:00:03.000 --> 00:00:04.670 align:start position:0%\n"
          "Good morning. It's\n"
          "ah,<00:00:03.040><c> it's</c><00:00:03.280><c> good</c>\n")
  "Excerpt of YouTube automatic captions: a rolling two-line window.")

(ert-deftest vidiot-gt-test/strip-vtt-tags ()
  (with-temp-buffer
    (insert vidiot-gt-test--rolling-vtt)
    (should (equal (vidiot-gt-strip-vtt-tags (point-min) (point-max)) 12))
    (should-not (string-match-p "<" (buffer-string)))
    (should (string-match-p "^Good morning\\. It's$" (buffer-string)))
    (should (string-match-p "^00:00:03\\.000 --> " (buffer-string)))))

(ert-deftest vidiot-gt-test/strip-vtt-tags-region-only ()
  (with-temp-buffer
    (insert "a<c>b</c>\nc<c>d</c>\n")
    (should (equal (vidiot-gt-strip-vtt-tags (point-min) 11) 2))
    (should (equal (buffer-string) "ab\nc<c>d</c>\n"))))

(ert-deftest vidiot-gt-test/vtt-dedup-keeps-each-line-once ()
  (should (equal (vidiot-gt--vtt-dedup vidiot-gt-test--rolling-vtt)
                 (concat "WEBVTT\nKind: captions\nLanguage: en\n\n"
                         "00:00:00.000 --> 00:00:02.990 align:start position:0%\n"
                         "Good<00:00:00.320><c> morning.</c><00:00:01.400><c> It's</c>\n\n"
                         "00:00:03.000 --> 00:00:04.670 align:start position:0%\n"
                         "ah,<00:00:03.040><c> it's</c><00:00:03.280><c> good</c>\n"))))

(ert-deftest vidiot-gt-test/vtt-dedup-is-idempotent ()
  (let ((once (vidiot-gt--vtt-dedup vidiot-gt-test--rolling-vtt)))
    (should (equal (vidiot-gt--vtt-dedup once) once))))

(ert-deftest vidiot-gt-test/vtt-dedup-same-after-strip ()
  "Stripping before or after deduplicating gives the same result."
  (let ((strip (lambda (s)
                 (with-temp-buffer
                   (insert s)
                   (vidiot-gt-strip-vtt-tags (point-min) (point-max))
                   (buffer-string)))))
    (should (equal (vidiot-gt--vtt-dedup (funcall strip vidiot-gt-test--rolling-vtt))
                   (funcall strip (vidiot-gt--vtt-dedup vidiot-gt-test--rolling-vtt))))))

(ert-deftest vidiot-gt-test/dedup-vtt-lines-command ()
  (with-temp-buffer
    (insert vidiot-gt-test--rolling-vtt)
    (should (equal (vidiot-gt-dedup-vtt-lines (point-min) (point-max)) 6))
    (should (equal (buffer-string)
                   (vidiot-gt--vtt-dedup vidiot-gt-test--rolling-vtt)))
    (should (equal (vidiot-gt-dedup-vtt-lines (point-min) (point-max)) 0))))

;;; Scrape timestamp and incremental refresh

(defun vidiot-gt-test--scrape-stub (pages total)
  "Return a `vidiot-gt--fetch-json' replacement serving PAGES in order.
PAGES is a list of lists of (ID ADDED TITLE), newest page first.
ADDED is the full timestamp the item was added to the playlist, which
for a channel's uploads is also its publication time.  TOTAL is the
reported playlist size.  Every video gets a 10-minute duration.

The closure records the playlistItems pages it served and the video
IDs whose durations were asked for, readable with
`vidiot-gt-test--scrape-log'."
  (let ((remaining pages))
    (put 'vidiot-gt-test--scrape-log 'pages 0)
    (put 'vidiot-gt-test--scrape-log 'duration-ids nil)
    (lambda (url)
      (cond
       ((string-match-p "/playlistItems" url)
        (let ((page (car remaining))
              (more (cdr remaining)))
          (setq remaining more)
          (put 'vidiot-gt-test--scrape-log 'pages
               (1+ (get 'vidiot-gt-test--scrape-log 'pages)))
          `((pageInfo . ((totalResults . ,total)))
            ,@(when more '((nextPageToken . "NEXT")))
            (items . ,(mapcar (lambda (spec)
                                (vidiot-gt-test--playlist-item
                                 (nth 0 spec) (nth 2 spec) (nth 1 spec)))
                              page)))))
       ((string-match "/videos.*[?&]id=\\([^&]+\\)" url)
        (let ((ids (split-string (url-unhex-string (match-string 1 url)) ",")))
          (put 'vidiot-gt-test--scrape-log 'duration-ids
               (append (get 'vidiot-gt-test--scrape-log 'duration-ids) ids))
          `((items . ,(mapcar (lambda (id)
                                `((id . ,id) (contentDetails . ((duration . "PT10M")))))
                              ids)))))
       (t (error "vidiot-gt-test: unexpected URL %s" url))))))

(defun vidiot-gt-test--scrape-log (key)
  "Return what the last scrape stub recorded under KEY.
KEY is `pages' (playlistItems pages served) or `duration-ids'."
  (get 'vidiot-gt-test--scrape-log key))

(defun vidiot-gt-test--row-line (index note vid title &optional published)
  "Return an org table line for a row: INDEX, NOTE, VID, TITLE, PUBLISHED."
  (format "| %s | %s |  | 10:00 | %s | [[https://www.youtube.com/watch?v=%s][%s]] | %s |"
          index note (or published "2026-11-01") vid vid title))

(defmacro vidiot-gt-test--with-scrape (pages total &rest body)
  "Run BODY with the API stubbed to serve PAGES (see the scrape stub).
The channel `@x' resolves to the uploads playlist `UUx', and the
current time is 2026-11-28T02:00:00Z."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
             ((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
              (lambda (_handle) "UUx"))
             ((symbol-function 'vidiot-gt--now)
              (lambda () "2026-11-28T02:00:00Z"))
             ((symbol-function 'vidiot-gt--fetch-json)
              (vidiot-gt-test--scrape-stub ,pages ,total)))
     ,@body))

(defun vidiot-gt-test--sorted-ids ()
  "Return the video IDs of every table row in the buffer, sorted."
  (sort (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                (vidiot-gt-test--parsed-rows))
        #'string<))

(defun vidiot-gt-test--first-line ()
  "Return the first line of the current buffer."
  (save-excursion
    (goto-char (point-min))
    (buffer-substring-no-properties (point) (line-end-position))))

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

(defconst vidiot-gt-test--three-pages
  '((("v5" "2026-11-27T10:00:00Z" "five") ("v4" "2026-11-25T10:00:00Z" "four"))
    (("v3" "2026-11-10T10:00:00Z" "three") ("v2" "2026-11-09T10:00:00Z" "two"))
    (("v1" "2026-11-01T10:00:00Z" "one")))
  "Five uploads over three pages; v1 to v3 predate 2026-11-20.")

(defun vidiot-gt-test--seed-old-table (directive)
  "Insert DIRECTIVE and a table holding v1 to v3 plus vX, a row the playlist lacks."
  (org-mode)
  (insert "#+VIDIOT-GT_LIST: " directive "\n"
          (vidiot-gt-test--row-line "0" "" "v1" "one") "\n"
          (vidiot-gt-test--row-line "1" "" "v2" "two") "\n"
          (vidiot-gt-test--row-line "2" "" "v3" "three") "\n"
          (vidiot-gt-test--row-line "2" "" "vX" "gone") "\n")
  (goto-char (point-min)))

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
;;
;; `vidiot-gt--fetch-json-async' is replaced by a stub that only
;; queues each request; `vidiot-gt-test--drain' answers the queued
;; requests in order, as the network would, so a test can change the
;; buffer while an update is still running.

(defvar vidiot-gt-test--async-queue nil
  "Requests the async stub has queued: a list of (URL CALLBACK ERRBACK).")

(defvar vidiot-gt-test--responder nil
  "Function from a request URL to its parsed response, for the drain.
It signals an error for a request that should fail.")

(defmacro vidiot-gt-test--with-async (responder &rest body)
  "Run BODY with asynchronous updates whose requests RESPONDER answers.
The clock reads 2026-11-28T02:00:00Z.  Requests are answered only by
`vidiot-gt-test--drain'."
  (declare (indent 1))
  `(let ((vidiot-gt-test--async-queue nil)
         (vidiot-gt-test--responder ,responder))
     (cl-letf (((symbol-function 'vidiot-gt--async-p) (lambda () t))
               ((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
               ((symbol-function 'vidiot-gt--now) (lambda () "2026-11-28T02:00:00Z"))
               ((symbol-function 'vidiot-gt--fetch-json-async)
                (lambda (url callback errback)
                  (setq vidiot-gt-test--async-queue
                        (append vidiot-gt-test--async-queue
                                (list (list url callback errback)))))))
       ,@body)))

(defun vidiot-gt-test--drain (&optional limit)
  "Answer queued requests in order, at most LIMIT of them (default all).
Answers may queue further requests, which are answered in turn."
  (let ((answered 0))
    (while (and vidiot-gt-test--async-queue
                (or (null limit) (< answered limit)))
      (pcase-let ((`(,url ,callback ,errback) (car vidiot-gt-test--async-queue)))
        (setq vidiot-gt-test--async-queue (cdr vidiot-gt-test--async-queue))
        (setq answered (1+ answered))
        (pcase (condition-case err
                   (list 'ok (funcall vidiot-gt-test--responder url))
                 (error (list 'error (error-message-string err))))
          (`(ok ,response) (funcall callback response))
          (`(error ,message) (funcall errback message)))))))

(defun vidiot-gt-test--channel-responder (channels)
  "Return a responder for CHANNELS, an alist from handle to videos.
Handle NAME (without `@') resolves to the uploads playlist UUNAME,
served as one page of its (ID ADDED TITLE) videos; the handle `bad'
fails.  Every video lasts 10 minutes."
  (lambda (url)
    (cond
     ((string-match "/channels.*forHandle=%40\\([^&]+\\)" url)
      (let ((handle (match-string 1 url)))
        (when (equal handle "bad")
          (error "YouTube API error: channel unavailable"))
        `((items . (((contentDetails
                      . ((relatedPlaylists . ((uploads . ,(concat "UU" handle))))))))))))
     ((string-match "/playlistItems.*playlistId=UU\\([^&]+\\)" url)
      (let ((videos (cdr (assoc (match-string 1 url) channels))))
        `((pageInfo . ((totalResults . ,(length videos))))
          (items . ,(mapcar (lambda (spec)
                              (vidiot-gt-test--playlist-item
                               (nth 0 spec) (nth 2 spec) (nth 1 spec)))
                            videos)))))
     ((string-match "/videos.*[?&]id=\\([^&]+\\)" url)
      `((items . ,(mapcar (lambda (id)
                            `((id . ,id) (contentDetails . ((duration . "PT10M")))))
                          (split-string (url-unhex-string (match-string 1 url)) ",")))))
     (t (error "vidiot-gt-test: unexpected URL %s" url)))))

(defun vidiot-gt-test--uploads-responder (pages total)
  "Return a responder: `@x' is the channel UUx and its pages are PAGES.
PAGES and TOTAL are as for `vidiot-gt-test--scrape-stub'."
  (let ((stub (vidiot-gt-test--scrape-stub pages total)))
    (lambda (url)
      (if (string-match-p "/channels" url)
          '((items . (((contentDetails . ((relatedPlaylists . ((uploads . "UUx")))))))))
        (funcall stub url)))))

(defun vidiot-gt-test--jobs ()
  "Return the update jobs of the current buffer."
  (vidiot-gt--jobs (current-buffer)))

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
                                (overlay-get (car (vidiot-gt-test--jobs)) 'after-string)))
        (vidiot-gt-test--drain)
        (should (null (vidiot-gt-test--jobs)))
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

;;; Summary lists

(defun vidiot-gt-test--list-block (heading directive rows)
  "Return an org heading HEADING with a list DIRECTIVE and its ROWS.
ROWS are (INDEX NOTE ID TITLE DATE)."
  (concat (when heading (concat heading "\n"))
          "#+VIDIOT-GT_LIST: " directive "\n"
          (mapconcat (lambda (r)
                       (concat (vidiot-gt-test--row-line
                                (nth 0 r) (nth 1 r) (nth 2 r) (nth 3 r) (nth 4 r))
                               "\n"))
                     rows "")
          "\n"))

(defun vidiot-gt-test--summary-line (source note id title date)
  "Return a summary table line: SOURCE cell, NOTE, ID, TITLE, DATE."
  (format "| %s | %s |  | 10:00 | %s | [[https://www.youtube.com/watch?v=%s][%s]] | %s |"
          source note date id id title))

(defun vidiot-gt-test--summary-rows (&optional n)
  "Return (ID SOURCE-CELL NOTE1) for each row of the Nth summary (default 0)."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^#\\+VIDIOT-GT_SUMMARY:" nil nil (1+ (or n 0)))
    (mapcar (lambda (r) (list (cdr (assoc 'video-id r))
                              (cdr (assoc 'index r))
                              (vidiot-gt-test--note r 0)))
            (cdr (vidiot-gt--summary-table-at-directive)))))

(defun vidiot-gt-test--source-note (id)
  "Return the first note of the first list row for video ID."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^#\\+VIDIOT-GT_LIST:")
    (vidiot-gt-test--note
     (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) id))
               (apply #'append
                      (mapcar (lambda (pos)
                                (save-excursion
                                  (goto-char pos)
                                  (let ((vidiot-gt--answers 'all))
                                    (cdr (vidiot-gt--table-at-directive)))))
                              (vidiot-gt--directive-positions
                               (vidiot-gt--directive-regexp) (point-min) (point-max)))))
     0)))

(defmacro vidiot-gt-test--with-summary-clock (&rest body)
  "Run BODY at 2026-11-28T02:00:00Z, with every API call an error."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'vidiot-gt--now) (lambda () "2026-11-28T02:00:00Z"))
             ((symbol-function 'vidiot-gt--async-p) (lambda () nil))
             ((symbol-function 'vidiot-gt--fetch-json)
              (lambda (url) (error "No API call expected: %s" url)))
             ((symbol-function 'vidiot-gt--fetch-json-async)
              (lambda (url &rest _) (error "No API call expected: %s" url))))
     ,@body))

(defun vidiot-gt-test--two-lists ()
  "Insert lists A and B and a summary heading S (empty directive) after them."
  (org-mode)
  (insert (vidiot-gt-test--list-block
           "* A" "https://www.youtube.com/@a"
           '(("0" "" "a1" "a one" "2026-11-20")
             ("1" "" "a2" "a two" "2026-11-26")))
          (vidiot-gt-test--list-block
           "* B" "https://www.youtube.com/@b"
           '(("0" "" "b1" "b one" "2026-11-24")
             ("1" "" "b2" "b two" "2026-11-27")))))

(defun vidiot-gt-test--update-summary (&optional n full)
  "Update the Nth summary of the buffer (default 0), FULL as the prefix."
  (goto-char (point-min))
  (re-search-forward "^#\\+VIDIOT-GT_SUMMARY:" nil nil (1+ (or n 0)))
  (vidiot-gt-update-at-point full))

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

(defun vidiot-gt-test--refresh-stub (new)
  "Stub the list refresh: each list fetch returns NEW, an (ID DATE TITLE) list."
  (lambda (_id &rest _)
    (vidiot-gt-test--fetch-result (vidiot-gt-test--fake-videos new))))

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

;;; Row order: newest first, `:reverse=t' for oldest first

(defun vidiot-gt-test--ids-in-order (directive-args fetched)
  "Run an update with DIRECTIVE-ARGS over FETCHED; return the row IDs in order."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: " directive-args "\n")
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (mapcar (lambda (r) (list (cdr (assoc 'index r)) (cdr (assoc 'video-id r))))
              (vidiot-gt-test--parsed-rows)))))

(defconst vidiot-gt-test--three-videos
  '(("v1" "2026-11-01" "one") ("v2" "2026-11-02" "two") ("v3" "2026-11-03" "three"))
  "Three videos, oldest first, as a fetch returns them.")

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

;;; Number of note columns: `vidiot-gt-user-column-names'

(defun vidiot-gt-test--names (n)
  "Return N user column names: date, notes, extra."
  (seq-take '("date" "notes" "extra") n))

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

(defun vidiot-gt-test--first-row-cells ()
  "Return the trimmed cells of the first table row with a video link.
A header row and its separator are not such rows."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^|.*\\[\\[")
    (mapcar #'string-trim
            (split-string (buffer-substring-no-properties (line-beginning-position)
                                                          (line-end-position))
                          "|" t))))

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

(defun vidiot-gt-test--first-row-cells-after (fetched &optional seed)
  "Update a list over FETCHED, its table first SEED; return the first row's cells."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST\n" (or seed ""))
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (vidiot-gt-test--first-row-cells))))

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

(defun vidiot-gt-test--ids-after-update-seeded (directive-args fetched seed)
  "Like `vidiot-gt-test--ids-after-update', with SEED as the existing table."
  (cl-letf (((symbol-function 'vidiot-gt--fetch-all-videos)
             (lambda (_id &rest _) (vidiot-gt-test--fetch-result fetched))))
    (with-temp-buffer
      (org-mode)
      (insert "#+VIDIOT-GT_LIST: " directive-args "\n" seed)
      (goto-char (point-min))
      (vidiot-gt-update-at-point)
      (sort (mapcar (lambda (r) (cdr (assoc 'video-id r))) (vidiot-gt-test--parsed-rows))
            #'string<))))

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

;;; Keyword column in summaries

(defun vidiot-gt-test--summary-cells (&optional n)
  "Return the trimmed cells of each row of the Nth summary (default 0)."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^#\\+VIDIOT-GT_SUMMARY:" nil nil (1+ (or n 0)))
    (let ((bounds (car (vidiot-gt--table-at-directive))))
      (when bounds
        (mapcar (lambda (line)
                  (mapcar #'string-trim (split-string line "|" t)))
                ;; Rows only: not the header or its separator.
                (seq-filter (lambda (line) (string-match-p "\\[\\[" line))
                            (split-string (buffer-substring-no-properties
                                           (car bounds) (cdr bounds))
                                          "\n" t)))))))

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

;;; Header rows and the type column

(defun vidiot-gt-test--header-cells (&optional n)
  "Return the trimmed cells of the first line of the Nth table (default 0)."
  (save-excursion
    (goto-char (point-min))
    ;; A table starts at a `|' line that does not follow another one.
    (re-search-forward "^[[:space:]]*|")
    (beginning-of-line)
    (dotimes (_ (or n 0))
      (while (looking-at "^[[:space:]]*|") (forward-line 1))
      (re-search-forward "^[[:space:]]*|")
      (beginning-of-line))
    (mapcar #'string-trim
            (split-string (buffer-substring-no-properties (line-beginning-position)
                                                          (line-end-position))
                          "|" t))))

(defun vidiot-gt-test--live-responder (live-ids)
  "Return a responder for channel @x (UUx), one page of v1..v3, LIVE-IDS streams."
  (lambda (url)
    (cond
     ((string-match-p "/playlistItems" url)
      `((pageInfo . ((totalResults . 3)))
        (items . ,(mapcar (lambda (spec)
                            (vidiot-gt-test--playlist-item (nth 0 spec) (nth 2 spec) (nth 1 spec)))
                          '(("v3" "2026-11-27T10:00:00Z" "three")
                            ("v2" "2026-11-26T10:00:00Z" "two")
                            ("v1" "2026-11-25T10:00:00Z" "one"))))))
     ((string-match "/videos.*[?&]id=\\([^&]+\\)" url)
      `((items . ,(mapcar (lambda (id)
                            `((id . ,id)
                              (contentDetails . ((duration . "PT10M")))
                              ,@(when (member id live-ids)
                                  '((liveStreamingDetails
                                     . ((actualStartTime . "2026-11-26T10:00:00Z")))))))
                          (split-string (url-unhex-string (match-string 1 url)) ",")))))
     (t (error "vidiot-gt-test: unexpected URL %s" url)))))

(defmacro vidiot-gt-test--with-live (live-ids &rest body)
  "Run BODY with the API serving @x's three videos, LIVE-IDS among them streams."
  (declare (indent 1))
  `(let ((urls nil)
         (responder (vidiot-gt-test--live-responder ,live-ids)))
     (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
               ((symbol-function 'vidiot-gt--now) (lambda () "2026-11-28T02:00:00Z"))
               ((symbol-function 'vidiot-gt--fetch-json)
                (lambda (url) (push url urls) (funcall responder url))))
       ,@body)))

(defun vidiot-gt-test--types ()
  "Return (ID TYPE) for every row in the buffer, in buffer order."
  (mapcar (lambda (r) (list (cdr (assoc 'video-id r)) (cdr (assoc 'type r))))
          (vidiot-gt-test--parsed-rows)))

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

(defmacro vidiot-gt-test--answering (answer &rest body)
  "Run BODY answering every question with ANSWER; count them in `asked'."
  (declare (indent 1))
  `(let ((asked 0))
     (cl-letf (((symbol-function 'vidiot-gt--ask)
                (lambda (_question) (setq asked (1+ asked)) ,answer)))
       ,@body)))

(defconst vidiot-gt-test--custom-heading-table
  (concat "| # | status | watched | note | type | duration | published | video | title |\n"
          "|---+--------+---------+------+------+----------+------+-------+-------|\n"
          "| 1 |  | yes |  | video | 10:00 | 2026-11-26 | "
          "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n")
  "A list table whose headings the user renamed: `watched' for a note.")

(defun vidiot-gt-test--custom-heading-buffer ()
  "Insert a directive for @x over `vidiot-gt-test--custom-heading-table'."
  (org-mode)
  (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x :channel-id=UCx\n"
          vidiot-gt-test--custom-heading-table)
  (goto-char (point-min)))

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

(defun vidiot-gt--parse-table-positionally-for-test ()
  "Read the first table of the buffer by the list format's positions."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^#\\+VIDIOT-GT_LIST:")
    (let ((vidiot-gt--answers 'all))
      (cdr (vidiot-gt--table-at-directive)))))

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

(defun vidiot-gt-test--table-lines ()
  "Return the first table's data and rule lines, as (ID or rule), in order."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^|")
    (forward-line 1)                    ; past the header
    (forward-line 1)                    ; past its separator
    (cl-loop while (looking-at "^|")
             collect (if (looking-at "^|-")
                         'rule
                       (and (looking-at ".*v=\\([^]]+\\)\\]") (match-string 1)))
             do (forward-line 1))))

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

(defun vidiot-gt-test--status-of (id)
  "Return the status of the first row for video ID in the buffer."
  (cdr (assoc 'status (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) id))
                                (vidiot-gt-test--parsed-rows)))))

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

(defconst vidiot-gt-test--status-table
  (concat "| # | status | date | notes | type | duration | published | video | title |\n"
          "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
          "| 1 | w |  |  | video | 10:00 | 2026-11-26 | "
          "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n"
          "| 9 | i |  |  | video | 10:00 | 2026-10-01 | "
          "[[https://www.youtube.com/watch?v=gone][gone]] | gone |\n")
  "A list with a watched row (v2, fetched) and an ignored one the fetch lacks.")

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

;;; Summaries select by status: :hide and :show

(defun vidiot-gt-test--status-lists ()
  "Insert list A with one row per status (w i p l d f, a blank) and a summary heading."
  (org-mode)
  (insert "* A\n#+VIDIOT-GT_LIST: https://www.youtube.com/@a\n"
          "| # | status | date | notes | type | duration | published | video | title |\n"
          "|---+--------+------+-------+------+----------+-----------+-------+-------|\n")
  (seq-do-indexed
   (lambda (spec i)
     (insert (format "| %d | %s |  |  | video | 10:00 | 2026-11-%02d | [[https://www.youtube.com/watch?v=%s][%s]] | %s |\n"
                     i (car spec) (+ 10 i) (cadr spec) (cadr spec) (cadr spec))))
   '(("w" "vw") ("I" "vi") ("p" "vp") ("l" "vl") ("d" "vd") ("f" "vf") ("" "vn")))
  (insert "\n* S\n"))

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

;;; The API key from authinfo

(defmacro vidiot-gt-test--with-authinfo (entries &rest body)
  "Run BODY with `auth-source-search' answering from ENTRIES.
ENTRIES are plists (:host :user :secret); the search's arguments are
recorded in `searched'."
  (declare (indent 1))
  `(let ((searched nil))
     (cl-letf (((symbol-function 'auth-source-search)
                (lambda (&rest spec)
                  (setq searched spec)
                  (seq-take
                   (seq-filter (lambda (e)
                                 (and (equal (plist-get e :host) (plist-get spec :host))
                                      (or (not (plist-member spec :user))
                                          (equal (plist-get e :user) (plist-get spec :user)))))
                               ,entries)
                   1))))
       ,@body)))

(ert-deftest vidiot-gt-test/api-key-any-login-by-default ()
  "By default the key is found under machine youtube.com, whatever the login."
  (let ((vidiot-gt-api-key nil))
    (vidiot-gt-test--with-authinfo '((:host "youtube.com" :user "someone" :secret "KEY1"))
      (should (equal (default-value 'vidiot-gt-user-name) nil))
      (should (equal (vidiot-gt--get-api-key) "KEY1"))
      (should-not (plist-member searched :user)))))

(ert-deftest vidiot-gt-test/api-key-login-narrows-the-search ()
  "A set `vidiot-gt-user-name' only finds that login's key."
  (let ((vidiot-gt-api-key nil)
        (vidiot-gt-user-name "dmg"))
    (vidiot-gt-test--with-authinfo '((:host "youtube.com" :user "someone" :secret "KEY1")
                                     (:host "youtube.com" :user "dmg" :secret "KEY2"))
      (should (equal (vidiot-gt--get-api-key) "KEY2"))
      (should (equal (plist-get searched :user) "dmg")))))

(ert-deftest vidiot-gt-test/check-api-key-says-where-without-the-key ()
  "`vidiot-gt-check-api-key' says where the key comes from, never the key."
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (let ((vidiot-gt-api-key nil))
        (vidiot-gt-test--with-authinfo '((:host "youtube.com" :user "dmg" :secret "SECRET-1"))
          (vidiot-gt-check-api-key)))
      (let ((vidiot-gt-api-key "SECRET-2"))
        (vidiot-gt-test--with-authinfo nil
          (vidiot-gt-check-api-key)))
      (let ((vidiot-gt-api-key nil))
        (vidiot-gt-test--with-authinfo nil
          (vidiot-gt-check-api-key))))
    (setq messages (nreverse messages))
    (should (string-match-p "authinfo" (nth 0 messages)))
    (should (string-match-p "vidiot-gt-api-key" (nth 1 messages)))
    (should (string-match-p "not found" (nth 2 messages)))
    (should-not (seq-some (lambda (m) (string-match-p "SECRET" m)) messages))))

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

;;; Published dates in local time

(ert-deftest vidiot-gt-test/published-date-is-local ()
  "A publication time is shown as its date where you are."
  (dolist (case '(("JST-9" "2026-11-29T20:00:00Z" "2026-11-30")
                  ("UTC0" "2026-11-29T20:00:00Z" "2026-11-29")
                  ("EST5" "2026-11-30T03:00:00Z" "2026-11-29")
                  ("JST-9" "2026-11-29" "2026-11-29")))
    (let ((vidiot-gt--time-zone (car case)))
      (should (equal (vidiot-gt--format-date (nth 1 case)) (nth 2 case))))))

(ert-deftest vidiot-gt-test/fetched-row-has-the-local-date ()
  "A row fetched late in the UTC day carries the next day's date in Japan."
  (let ((vidiot-gt--time-zone "JST-9"))
    (vidiot-gt-test--with-scrape
        '((("v1" "2026-11-29T20:00:00Z" "one")))
        1
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (cdr (assoc 'published (car (vidiot-gt-test--parsed-rows))))
                       "2026-11-30"))))))

;;; The subscriptions table

(defconst vidiot-gt-test--channels
  '((:title "Alpha Channel" :handle "@alpha" :url "https://www.youtube.com/@alpha"
     :subscribers "1.2K subscribers" :description "About alpha.")
    (:title "Beta" :handle "@beta" :url "https://www.youtube.com/@beta"
     :subscribers "3K subscribers" :description "Beta things.\nSecond line."))
  "Two subscribed channels, as a subscription reader gives them.")

(defun vidiot-gt-test--subscriptions-responder (&optional failing-feed)
  "Return a responder for the channel lookups and details of @alpha and @beta.
@alpha is UCalpha, @beta UCbeta.  FAILING-FEED is a channel ID whose
feed fails."
  (lambda (url)
    (cond
     ((string-match "/channels.*forHandle=%40\\([^&]+\\)" url)
      `((items . (((id . ,(concat "UC" (match-string 1 url)))
                   (contentDetails . ((relatedPlaylists
                                       . ((uploads . ,(concat "UU" (match-string 1 url))))))))))))
     ((string-match "/channels.*[?&]id=\\([^&]+\\)" url)
      `((items . ,(mapcar (lambda (id)
                            `((id . ,id)
                              (snippet . ((title . ,(concat "Title " id))
                                          (description . ,(concat "Long description of " id
                                                                  " that goes on.\nAnd more."))))
                              (statistics . ((videoCount . "42") (subscriberCount . "1500")))))
                          (split-string (url-unhex-string (match-string 1 url)) ",")))))
     ((string-match "/feeds/videos.xml\\?channel_id=\\(.+\\)" url)
      (let ((id (match-string 1 url)))
        (when (equal id failing-feed) (error "Feed unavailable"))
        (list :published "2026-11-29T20:00:00+00:00" :title (concat "Latest of " id))))
     (t (error "vidiot-gt-test: unexpected URL %s" url)))))

(defmacro vidiot-gt-test--with-subscriptions (reader &rest body)
  "Run BODY with the API and feeds answered synchronously, READER as the reader."
  (declare (indent 1))
  `(let* ((requests nil)
          (responder (vidiot-gt-test--subscriptions-responder failing-feed))
          (vidiot-gt-subscriptions-reader ,reader)
          (vidiot-gt--time-zone "UTC0"))
     (cl-letf (((symbol-function 'vidiot-gt--async-p) (lambda () nil))
               ((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
               ((symbol-function 'vidiot-gt--now) (lambda () "2026-11-30T09:00:00+09:00"))
               ((symbol-function 'vidiot-gt--fetch-json)
                (lambda (url) (push url requests) (funcall responder url)))
               ((symbol-function 'vidiot-gt--fetch-feed)
                (lambda (url) (push url requests) (funcall responder url))))
       ,@body)))

(defun vidiot-gt-test--reader-of (channels)
  "Return a subscription reader that gives CHANNELS."
  (lambda (callback) (funcall callback channels)))

(defun vidiot-gt-test--subscription-rows ()
  "Return the rows of the subscriptions table, as alists by column name."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^#\\+VIDIOT-GT_SUBSCRIPTIONS:")
    (cdr (vidiot-gt--subscriptions-table-at-directive))))

(defun vidiot-gt-test--subscription (handle)
  "Return the subscriptions row for HANDLE."
  (seq-find (lambda (r) (equal (cdr (assoc 'handle r)) handle))
            (vidiot-gt-test--subscription-rows)))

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
          ;; One line, cut to `vidiot-gt-subscriptions-width' (40).
          (should (equal (cdr (assoc 'description alpha))
                         "Long description of UCalpha that goes o…")))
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
  (should (equal (vidiot-gt--subscription-handle "/@alpha") "@alpha"))
  (should (equal (vidiot-gt--subscription-handle "https://www.youtube.com/@alpha") "@alpha"))
  (should-not (vidiot-gt--subscription-handle "/watch?v=x")))

(ert-deftest vidiot-gt-test/subscription-handle-not-ascii ()
  "Handles may be in any script; their links are percent-encoded."
  (should (equal (vidiot-gt--subscription-handle
                  "https://www.youtube.com/@%E3%81%97%E3%81%AE%E3%81%9B%E3%82%93%E3%81%9B%E3%81%84")
                 "@しのせんせい"))
  (should (equal (vidiot-gt--subscription-handle "/@竹中大工道具館-d4k") "@竹中大工道具館-d4k"))
  (should (equal (vidiot-gt--subscription-handle "https://www.youtube.com/@alpha/videos")
                 "@alpha")))

(ert-deftest vidiot-gt-test/subscriptions-error-at-start-leaves-no-job ()
  "When starting a background update fails, its line is not left marked
as updating."
  (let ((failing-feed nil))
    (vidiot-gt-test--with-subscriptions (lambda (_callback) (error "Reader failed"))
      (cl-letf (((symbol-function 'vidiot-gt--async-p) (lambda () t)))
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_SUBSCRIPTIONS:\n")
          (goto-char (point-min))
          (should-error (vidiot-gt-update-at-point '(4)))
          (should-not (seq-find (lambda (o) (overlay-get o 'vidiot-gt-job))
                                (overlays-in (point-min) (point-max)))))))))

(ert-deftest vidiot-gt-test/subscriptions-narrow-cells ()
  "Channel names, descriptions and latest titles are cut to
`vidiot-gt-subscriptions-width' screen columns; wide characters count
twice."
  (let ((vidiot-gt-subscriptions-width 10))
    (let ((cells (vidiot-gt--subscription-cells
                  `((title . "A very long channel name") (url . "https://www.youtube.com/@a")
                    (keyword . "") (notes . nil) (last . "") (videos . "") (subscribers . "")
                    (channel-id . "")
                    (description . "Short")
                    (latest . "日本語のとても長いタイトル")))))
      (should (equal (car cells) "[[https://www.youtube.com/@a][A very lo…]]"))
      (should (member "Short" cells))
      (should (member "日本語の…" cells))
      (should (seq-every-p (lambda (c) (<= (string-width c) 10))
                           (list "A very lo…" "日本語の…"))))))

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
    (vidiot-gt-test--with-subscriptions (lambda (_cb) (error "should not be called"))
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

;;; Fixture: a real org file's playlist section

(defconst vidiot-gt-test--fixture
  (expand-file-name "fixtures/youtube-watching.org"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Playlist section of a real org file, with several lists and a note.")

(defun vidiot-gt-test--fixture-lists ()
  "Return (ARGS . ROWS) for each list directive in the fixture, in order.
ARGS is the directive's text after the keyword; ROWS its parsed table."
  (with-temp-buffer
    (insert-file-contents vidiot-gt-test--fixture)
    (org-mode)
    (let (acc)
      (while (re-search-forward "^#\\+VIDIOT-GT_LIST: \\(.+\\)$" nil t)
        (let ((args (match-string-no-properties 1))
              (bounds (save-excursion
                        (forward-line 1)
                        (vidiot-gt--find-table-after-point))))
          (push (cons args (when bounds
                             (vidiot-gt--parse-table (car bounds) (cdr bounds))))
                acc)))
      (nreverse acc))))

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

(defun vidiot-gt-test--fixture-ids (n)
  "Return the video IDs of the Nth list in the fixture."
  (mapcar (lambda (row) (cdr (assoc 'video-id row)))
          (cdr (nth n (vidiot-gt-test--fixture-lists)))))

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

(provide 'vidiot-gt-test)
;;; vidiot-gt-test.el ends here
