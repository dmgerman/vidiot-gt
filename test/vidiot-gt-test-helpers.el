;;; vidiot-gt-test-helpers.el --- Shared setup and helpers of the vidiot-gt tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; This file is part of vidiot-gt.  See LICENSE.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Offline tests: pure helpers and merge logic exercised without any
;; network access.  Anything that reaches the YouTube API is stubbed at
;; the `vidiot-gt--fetch-json' seam.  Every vidiot-gt-*-test.el file
;; requires this one; `make test' runs them all.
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

;;; Malformed directive rejection

(defun vidiot-gt-test--directive-should-error (line)
  "Insert LINE as a directive and assert `vidiot-gt-update-at-point'
signals a `user-error'."
  (with-temp-buffer
    (org-mode)
    (insert "#+VIDIOT-GT_LIST: " line "\n")
    (goto-char (point-min))
    (should-error (vidiot-gt-update-at-point) :type 'user-error)))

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

(defun vidiot-gt-test--refresh-stub (new)
  "Stub the list refresh: each list fetch returns NEW, an (ID DATE TITLE) list."
  (lambda (_id &rest _)
    (vidiot-gt-test--fetch-result (vidiot-gt-test--fake-videos new))))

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

;;; Number of note columns: `vidiot-gt-user-column-names'

(defun vidiot-gt-test--names (n)
  "Return N user column names: date, notes, extra."
  (seq-take '("date" "notes" "extra") n))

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

(defun vidiot-gt--parse-table-positionally-for-test ()
  "Read the first table of the buffer by the list format's positions."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^#\\+VIDIOT-GT_LIST:")
    (let ((vidiot-gt--answers 'all))
      (cdr (vidiot-gt--table-at-directive)))))

(defun vidiot-gt-test--table-lines ()
  "Return the first table's data and rule lines, as (ID or rule), in order."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^|")
    (forward-line 1)                    ; past the header
    (forward-line 1)                    ; past its separator
    (when (vidiot-gt--cookie-row-p (buffer-substring-no-properties
                                    (line-beginning-position) (line-end-position)))
      (forward-line 1))                 ; past the width cookies
    (cl-loop while (looking-at "^|")
             collect (if (looking-at "^|-")
                         'rule
                       (and (looking-at ".*v=\\([^]]+\\)\\]") (match-string 1)))
             do (forward-line 1))))

;;; The status field

(defun vidiot-gt-test--status-of (id)
  "Return the status of the first row for video ID in the buffer."
  (cdr (assoc 'status (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) id))
                                (vidiot-gt-test--parsed-rows)))))

(defconst vidiot-gt-test--status-table
  (concat "| # | status | date | notes | type | duration | published | video | title |\n"
          "|---+--------+------+-------+------+----------+-----------+-------+-------|\n"
          "| 1 | w |  |  | video | 10:00 | 2026-11-26 | "
          "[[https://www.youtube.com/watch?v=v2][v2]] | two |\n"
          "| 9 | i |  |  | video | 10:00 | 2026-10-01 | "
          "[[https://www.youtube.com/watch?v=gone][gone]] | gone |\n")
  "A list with a watched row (v2, fetched) and an ignored one the fetch lacks.")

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
  (lambda (callback _errback) (funcall callback channels)))

(defun vidiot-gt-test--failing-reader (message)
  "Return a subscription reader that fails with MESSAGE."
  (lambda (_callback errback) (funcall errback message)))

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

(defun vidiot-gt-test--fixture-ids (n)
  "Return the video IDs of the Nth list in the fixture."
  (mapcar (lambda (row) (cdr (assoc 'video-id row)))
          (cdr (nth n (vidiot-gt-test--fixture-lists)))))

(provide 'vidiot-gt-test)

(provide 'vidiot-gt-test-helpers)
;;; vidiot-gt-test-helpers.el ends here
