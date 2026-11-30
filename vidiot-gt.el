;;; vidiot-gt.el --- Update YouTube playlist tables in org-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2025, 2026 Daniel M. German <dmg@turingmachine.org>

;; Author: Daniel M. German <dmg@turingmachine.org>
;; Maintainer: Daniel M. German <dmg@turingmachine.org>
;; Assisted-by: Claude:claude-opus-4-7
;; Keywords: multimedia, hypermedia, tools
;; URL: https://github.com/dmgerman/vidiot-gt
;; Version: 1.0.0
;; Package-Requires: ((emacs "30.1"))

;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This package provides functionality to scan org-mode files for
;; #+VIDIOT-GT_LIST: directives and generate/update tables with
;; playlist video information using the YouTube Data API v3.
;;
;; Usage:
;;   1. Set your YouTube API key: M-x customize-variable vidiot-gt-api-key
;;   2. Add #+VIDIOT-GT_LIST: <playlist-url> to your org file
;;   3. Run M-x vidiot-gt-update-all
;;
;; The generated table includes:
;;   - Video index (0-based)
;;   - Two columns for manual notes
;;   - Video duration (HH:MM:SS)
;;   - Publication date (ISO format)
;;   - Video URL (org link)
;;   - Video title
;;
;; It also cleans up YouTube subtitle (WebVTT) files:
;; `vidiot-gt-strip-vtt-tags' removes the word-timing and span tags,
;; and `vidiot-gt-dedup-vtt-lines' removes the lines automatic
;; captions repeat from cue to cue.

;;; Code:

(require 'org)
(require 'url)
(require 'json)
(require 'xml)
(require 'iso8601)
(require 'auth-source)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;; Customization

(defgroup vidiot-gt nil
  "YouTube playlist integration for `org-mode'."
  :group 'multimedia
  :prefix "vidiot-gt-")

(defcustom vidiot-gt-api-key nil
  "YouTube Data API v3 key.

Ignored if authinfo has a valid key.  Only define it if you do not
use authinfo; see `vidiot-gt--get-api-key'.

Get one from https://console.developers.google.com/"
  :type '(choice (const :tag "Not set" nil)
                 (string :tag "API Key"))
  :group 'vidiot-gt)

(defcustom vidiot-gt-max-results 50
  "Maximum number of results to fetch per API request."
  :type 'integer
  :group 'vidiot-gt)

(defcustom vidiot-gt-host-key "youtube.com"
  "Host name used to find the API key in the authinfo file."
  :type 'string
  :group 'vidiot-gt)

(defcustom vidiot-gt-user-name nil
  "Login used to find the YouTube API key in the authinfo file.
nil means any login on the machine `vidiot-gt-host-key'."
  :type '(choice (const :tag "Any login" nil) string)
  :group 'vidiot-gt)

(defcustom vidiot-gt-directive "#+VIDIOT-GT_LIST"
  "Org-mode directive used to mark playlist/channel URLs for updating.
The directive should be followed by a colon and URL in org files."
  :type 'string
  :group 'vidiot-gt)

(defconst vidiot-gt--builtin-column-names
  '("#" "source" "keyword" "status" "type" "duration" "published" "video" "title")
  "The names of vidiot-gt's own columns.")

(defcustom vidiot-gt-user-column-names '("date" "notes")
  "The names of the columns yours to write in, which follow the first.
Their number is the number of such columns; nil means none.  A table
with more of them than this is not updated; one with fewer gets the
missing ones, empty.  A name may not be one of vidiot-gt's own column
names (#, source, keyword, type, duration, published, video, title)."
  :type '(repeat string)
  :group 'vidiot-gt)

(defun vidiot-gt--user-column-count ()
  "Return how many user columns tables have, after checking their names.
Signal `user-error' when a name in `vidiot-gt-user-column-names' is
one of vidiot-gt's own column names."
  (let ((clash (seq-filter (lambda (name) (member name vidiot-gt--builtin-column-names))
                           vidiot-gt-user-column-names)))
    (when clash
      (user-error "vidiot-gt: The names in vidiot-gt-user-column-names include %s, which vidiot-gt uses for its own column"
                  (mapconcat #'identity clash ", ")))
    (length vidiot-gt-user-column-names)))

(defcustom vidiot-gt-list-format "%# %S %n %t %l %d %v %T"
  "The columns of list tables, as field codes in order.
%# index, %s source, %k keyword, %S status, %n the note columns, %t type,
%l duration, %d date, %v video link, %T title.  A field a list does
not have (such as %k) is an empty column.  The format must hold %v,
%#, and %n unless `vidiot-gt-user-column-names' is nil.  A directive's
`:format' overrides it for that table."
  :type 'string
  :group 'vidiot-gt)

(defcustom vidiot-gt-summary-format "%s %k %S %n %t %l %d %v %T"
  "The columns of summary tables, as field codes in order.
The codes are those of `vidiot-gt-list-format'; a summary needs %v,
and %n unless `vidiot-gt-user-column-names' is nil.  A summary's `:format'
overrides it for that table."
  :type 'string
  :group 'vidiot-gt)

(defcustom vidiot-gt-summary-directive "#+VIDIOT-GT_SUMMARY"
  "Org-mode directive that marks a summary of the buffer's lists.
A summary's table is built from the rows of the `vidiot-gt-directive'
tables, without fetching anything."
  :type 'string
  :group 'vidiot-gt)

(defcustom vidiot-gt-subscriptions-directive "#+VIDIOT-GT_SUBSCRIPTIONS"
  "Org-mode directive that marks a table of subscribed channels."
  :type 'string
  :group 'vidiot-gt)

(defcustom vidiot-gt-subscriptions-width 40
  "Widest a subscriptions table shows a channel name, description or title.
In screen columns: a wide character, such as a Japanese one, counts
as two.  Longer text is cut and ends with an ellipsis."
  :type 'natnum
  :group 'vidiot-gt)

(defcustom vidiot-gt-subscriptions-user-column-names '("notes")
  "The names of the columns yours to write in, in subscriptions tables.
They follow the keyword column; nil means none.  Lists and summaries
take theirs from `vidiot-gt-user-column-names'.  A name may not be one
of the table's own column names (channel, keyword, videos,
description, last, latest, subscribers, channel-id)."
  :type '(repeat string)
  :group 'vidiot-gt)

(defvar vidiot-gt-subscriptions-reader nil
  "Function that reads the user's subscribed channels, or nil.
It is called with one argument, a function to call with the channels:
a list of plists with :title, :handle (@name), :url, :subscribers and
:description.  The YouTube API cannot list subscriptions without the
user's sign-in, so another package that can read them (from the user's
browser, for example) sets this.  \\[universal-argument] on a
subscriptions table calls it.")

(defcustom vidiot-gt-async t
  "When non-nil, the update commands fetch in the background.
Emacs stays usable while the lists update, and each table is written
when its fetch is done.  Batch Emacs always fetches synchronously."
  :type 'boolean
  :group 'vidiot-gt)

(defcustom vidiot-gt-max-parallel 4
  "How many lists `vidiot-gt-update-all' updates at once in the background."
  :type 'integer
  :group 'vidiot-gt)

(defcustom vidiot-gt-scrape-margin 86400
  "Seconds before the last scrape that a refresh still looks at.
A refresh of a channel stops at the first page whose videos were all
uploaded more than this long before the directive's `:scraped' time,
which allows for videos the API reports some time after their upload."
  :type 'integer
  :group 'vidiot-gt)

;;; Authentication

(defun vidiot-gt--authinfo-api-key ()
  "Return the API key in authinfo, or nil.
The entry is the one for machine `vidiot-gt-host-key' and, when
`vidiot-gt-user-name' is set, that login."
  (when-let* ((auth (car (apply #'auth-source-search
                                :host vidiot-gt-host-key
                                :require '(:secret)
                                :max 1
                                (when vidiot-gt-user-name
                                  (list :user vidiot-gt-user-name)))))
              (secret (plist-get auth :secret)))
    (if (functionp secret)
        (funcall secret)
      secret)))

(defun vidiot-gt--get-api-key ()
  "Get YouTube API key from authinfo or custom variable.
Checks auth-source first (see `vidiot-gt--authinfo-api-key'), then
falls back to `vidiot-gt-api-key'."
  (or (vidiot-gt--authinfo-api-key)
      vidiot-gt-api-key))

;;;###autoload
(defun vidiot-gt-check-api-key ()
  "Show where the YouTube API key comes from, but not the key.
Authinfo is searched first.  After editing the authinfo file, run
\[auth-source-forget-all-cached] so the new entry is read."
  (interactive)
  (cond
   ((vidiot-gt--authinfo-api-key)
    (message "vidiot-gt: API key found in authinfo (machine %s%s)"
             vidiot-gt-host-key
             (if vidiot-gt-user-name (format ", login %s" vidiot-gt-user-name) "")))
   (vidiot-gt-api-key
    (message "vidiot-gt: API key found in vidiot-gt-api-key"))
   (t
    (message "vidiot-gt: API key not found: no authinfo entry for machine %s%s, and vidiot-gt-api-key is not set"
             vidiot-gt-host-key
             (if vidiot-gt-user-name (format " login %s" vidiot-gt-user-name) "")))))

;;; Data Structures

;; Video: alist with keys
;;   'id         - YouTube video ID
;;   'title      - Video title
;;   'duration   - Duration in seconds
;;   'published  - Publication date (ISO format string)
;;   'url        - Full video URL

;; Table Row: alist with keys
;;   'index      - Video index or "NA" (in a summary: the source link)
;;   'notes      - The note columns (manual), a list of strings
;;   'duration   - Duration string (HH:MM:SS)
;;   'published  - Publication date (ISO)
;;   'url        - Video URL
;;   'video-id   - YouTube video ID
;;   'title      - Video title

;;; Utility Functions

(defun vidiot-gt--extract-playlist-id (url)
  "Extract playlist ID from URL.
Match the `list=' query parameter and stop at the first non-ID
character; YouTube playlist IDs are limited to letters, digits,
underscore, and dash.  Return nil when no ID is present."
  (when (string-match "list=\\([A-Za-z0-9_-]+\\)" url)
    (match-string 1 url)))

(defun vidiot-gt--extract-channel-handle (url)
  "Extract the @handle from a channel URL.
Match `youtube.com/@' and stop at any character not permitted in a
YouTube handle (letters, digits, underscore, dash, dot).  Return
the handle with its leading `@', or nil when URL is not a channel URL."
  (when (string-match "youtube\\.com/@\\([A-Za-z0-9_.-]+\\)" url)
    (concat "@" (substring-no-properties (match-string 1 url)))))

(defconst vidiot-gt--channel-tab-prefixes
  '(("videos" . "UULF")
    ("streams" . "UULV")
    ("shorts" . "UUSH"))
  "Playlist ID prefix for each channel tab, keyed by the tab's URL segment.
YouTube keeps one playlist per tab of a channel, named like the
uploads playlist but with a longer prefix: `UULF' holds the videos,
without shorts or live streams, `UULV' the live streams and `UUSH'
the shorts.")

(defun vidiot-gt--channel-tab-playlist-id (uploads-id url)
  "Return the playlist ID for the channel tab that URL names.
UPLOADS-ID is the channel's uploads playlist (`UU' followed by the
channel ID), which holds every upload.  When URL is a channel URL
ending in one of the tabs in `vidiot-gt--channel-tab-prefixes',
return that tab's playlist; otherwise return UPLOADS-ID."
  (let ((prefix (when (string-match
                       "youtube\\.com/@[A-Za-z0-9_.-]+/\\([a-z]+\\)\\(?:[/?#]\\|\\'\\)"
                       url)
                  (cdr (assoc (match-string 1 url)
                              vidiot-gt--channel-tab-prefixes)))))
    (if prefix
        (concat prefix (substring uploads-id 2))
      uploads-id)))

(defun vidiot-gt--extract-video-id (url)
  "Extract video ID from YouTube URL."
  (when (string-match "watch\\?v=\\([^&]+\\)" url)
    (match-string 1 url)))

(defun vidiot-gt--iso8601-to-seconds (iso8601-duration)
  "Parse ISO8601-DURATION (e.g., PT1H2M3S) into total seconds.
Return nil when ISO8601-DURATION is nil or unparseable."
  (when (and iso8601-duration
             (string-match
              "PT\\(?:\\([0-9]+\\)H\\)?\\(?:\\([0-9]+\\)M\\)?\\(?:\\([0-9]+\\)S\\)?"
              iso8601-duration))
    (let ((h (if (match-string 1 iso8601-duration)
                 (string-to-number (match-string 1 iso8601-duration)) 0))
          (m (if (match-string 2 iso8601-duration)
                 (string-to-number (match-string 2 iso8601-duration)) 0))
          (s (if (match-string 3 iso8601-duration)
                 (string-to-number (match-string 3 iso8601-duration)) 0)))
      (+ (* 3600 h) (* 60 m) s))))

(defun vidiot-gt--format-duration (iso8601-duration)
  "Convert ISO8601-DURATION (e.g., PT1H2M3S) to HH:MM:SS format.
Return \"N/A\" if ISO8601-DURATION is nil or invalid."
  (let ((total (vidiot-gt--iso8601-to-seconds iso8601-duration)))
    (if (not total)
        "N/A"
      (let ((hours (/ total 3600))
            (minutes (/ (% total 3600) 60))
            (seconds (% total 60)))
        (if (> hours 0)
            (format "%d:%02d:%02d" hours minutes seconds)
          (format "%d:%02d" minutes seconds))))))

(defun vidiot-gt--video-duration-seconds (video)
  "Return VIDEO's duration in seconds, or nil when unknown."
  (vidiot-gt--iso8601-to-seconds (cdr (assoc 'duration video))))

(defun vidiot-gt--video-keep-p (video min-length since match &optional type)
  "Return non-nil when VIDEO passes every active filter.

MIN-LENGTH is 0 (no filter) or a duration in minutes; a video is
kept when it lasts at least that long.  SINCE is nil or a
YYYY-MM-DD date; a video is kept when it was published on that date
or later.  MATCH is nil or a regexp; a video is kept when its title
matches, case-insensitively.  TYPE is nil or \"video\" or \"stream\";
a video is kept when it is of that type.

A video whose duration, publication date or type is unknown fails the
corresponding filter rather than being kept on a guess."
  (and (or (zerop min-length)
           (let ((secs (vidiot-gt--video-duration-seconds video)))
             (and secs (>= secs (* 60 min-length)))))
       (or (null since)
           (let ((published (cdr (assoc 'published video))))
             ;; `published' is "N/A" when unknown; compare only real
             ;; dates, which are fixed-width and so order lexically.
             (and published
                  (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'"
                                  published)
                  (not (string< published since)))))
       (or (null match)
           (let ((case-fold-search t))
             (string-match-p match (or (cdr (assoc 'title video)) ""))))
       (or (null type)
           (equal (cdr (assoc 'type video)) type))))

(defvar vidiot-gt--time-zone nil
  "The time zone of the dates in tables: nil for the local one.
The tests set it, so their dates do not depend on where they run.")

(defun vidiot-gt--format-date (iso8601-date)
  "Return the local date, YYYY-MM-DD, of ISO8601-DATE.
A time (the API gives UTC) is shown as the date where you are, in
`vidiot-gt--time-zone'; a bare date is kept.  Return \"N/A\" if
ISO8601-DATE is nil or invalid."
  (cond
   ((null iso8601-date) "N/A")
   ((string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}T" iso8601-date)
    (condition-case nil
        (format-time-string "%Y-%m-%d" (encode-time (iso8601-parse iso8601-date))
                            vidiot-gt--time-zone)
      (error (substring iso8601-date 0 10))))
   ((string-match "\\`\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)" iso8601-date)
    (match-string 1 iso8601-date))
   (t "N/A")))

(defun vidiot-gt--make-video-url (video-id)
  "Construct YouTube video URL from VIDEO-ID."
  (format "https://www.youtube.com/watch?v=%s" video-id))

;;; YouTube API Functions

(defun vidiot-gt--api-url (endpoint params)
  "Construct YouTube API URL for ENDPOINT with PARAMS."
  (let ((base-url (format "https://www.googleapis.com/youtube/v3/%s" endpoint))
        (param-string (mapconcat
                       (lambda (pair)
                         (format "%s=%s"
                                 (url-hexify-string (format "%s" (car pair)))
                                 (url-hexify-string (format "%s" (cdr pair)))))
                       params
                       "&")))
    (concat base-url "?" param-string)))

(defun vidiot-gt--read-json-response ()
  "Parse the JSON body of the HTTP response in the current buffer.
Signal an error carrying the API's message when the body is an API
error."
  ;; Set buffer encoding to UTF-8 to handle international characters correctly
  (set-buffer-multibyte t)
  (goto-char (point-min))
  (re-search-forward "^$")
  (decode-coding-region (point) (point-max) 'utf-8)
  (let* ((json-object-type 'alist)
         (json-array-type 'list)
         (json-key-type 'symbol)
         (response (json-read)))
    ;; Check for API errors
    (when (assoc 'error response)
      (let* ((error-info (cdr (assoc 'error response)))
             (message (cdr (assoc 'message error-info))))
        (error "YouTube API error: %s" message)))
    response))

(defun vidiot-gt--fetch-json (url)
  "Fetch and parse JSON from URL synchronously.
Returns parsed JSON or signals error."
  (let ((url-request-method "GET")
        (url-request-extra-headers '(("Content-Type" . "application/json"))))
    (with-current-buffer (url-retrieve-synchronously url t)
      (unwind-protect
          (vidiot-gt--read-json-response)
        (kill-buffer)))))

(defun vidiot-gt--fetch-json-async (url callback errback)
  "Fetch and parse JSON from URL in the background.
Call CALLBACK with the parsed response, or ERRBACK with a message
saying why there is none.  Return the buffer of the request, which
`vidiot-gt-cancel' kills to abandon it."
  (let ((url-request-method "GET")
        (url-request-extra-headers '(("Content-Type" . "application/json"))))
    (url-retrieve
     url
     (lambda (status)
       ;; An HTTP error (quota, bad key) still carries the API's JSON
       ;; explanation, so read the body first and fall back to the
       ;; transport error only when there is no body to read.
       (let ((outcome (condition-case err
                          (list 'ok (vidiot-gt--read-json-response))
                        (error (list 'error
                                     (if (and (plist-get status :error)
                                              (not (string-prefix-p
                                                    "YouTube API error"
                                                    (error-message-string err))))
                                         (format "%s" (plist-get status :error))
                                       (error-message-string err)))))))
         (kill-buffer (current-buffer))
         (pcase outcome
           (`(ok ,response) (funcall callback response))
           (`(error ,message) (funcall errback message)))))
     nil t t)))

(defun vidiot-gt--require-api-key ()
  "Return the API key, or signal an error saying how to set one."
  (or (vidiot-gt--get-api-key)
      (error "YouTube API key not set.  Use M-x customize-variable vidiot-gt-api-key or add to authinfo")))

(defun vidiot-gt--playlist-items-url (playlist-id &optional page-token)
  "Return the request URL for a page of PLAYLIST-ID's items.
Optional PAGE-TOKEN selects a page after the first."
  (let* ((params `(("part" . "snippet,contentDetails")
                   ("playlistId" . ,playlist-id)
                   ("maxResults" . ,(number-to-string vidiot-gt-max-results))
                   ("key" . ,(vidiot-gt--require-api-key))))
         (params (if page-token
                     (cons `("pageToken" . ,page-token) params)
                   params)))
    (vidiot-gt--api-url "playlistItems" params)))

(defun vidiot-gt--fetch-playlist-items (playlist-id &optional page-token)
  "Fetch playlist items for PLAYLIST-ID.
Optional PAGE-TOKEN for pagination."
  (vidiot-gt--fetch-json (vidiot-gt--playlist-items-url playlist-id page-token)))

(defun vidiot-gt--video-details-url (video-ids)
  "Return the request URL for the durations of VIDEO-IDS."
  (vidiot-gt--api-url "videos"
                      `(("part" . "contentDetails,liveStreamingDetails")
                        ("id" . ,(mapconcat #'identity video-ids ","))
                        ("key" . ,(vidiot-gt--require-api-key)))))

(defun vidiot-gt--fetch-video-details (video-ids)
  "Fetch video details (duration) for VIDEO-IDS list."
  (vidiot-gt--fetch-json (vidiot-gt--video-details-url video-ids)))

(defun vidiot-gt--uploads-url (handle)
  "Return the request URL for the channel HANDLE's uploads playlist."
  (vidiot-gt--api-url "channels"
                      `(("part" . "contentDetails")
                        ("forHandle" . ,handle)
                        ("key" . ,(vidiot-gt--require-api-key)))))

(defun vidiot-gt--uploads-from-response (response handle)
  "Return the uploads playlist ID in RESPONSE, the channel lookup of HANDLE."
  (let ((items (cdr (assoc 'items response))))
    (unless items
      (error "Channel not found: %s" handle))
    (let* ((channel (car items))
           (content-details (cdr (assoc 'contentDetails channel)))
           (related-playlists (cdr (assoc 'relatedPlaylists content-details)))
           (uploads (cdr (assoc 'uploads related-playlists))))
      (unless uploads
        (error "Could not find uploads playlist for channel: %s" handle))
      uploads)))

(defun vidiot-gt--fetch-uploads-playlist-id (handle)
  "Fetch the uploads playlist ID for a channel HANDLE.
HANDLE should be in the format @username."
  (vidiot-gt--uploads-from-response
   (vidiot-gt--fetch-json (vidiot-gt--uploads-url handle))
   handle))

(defun vidiot-gt--parse-video-from-item (item duration-alist)
  "Parse a video alist from playlist ITEM and DURATION-ALIST."
  (let* ((snippet (cdr (assoc 'snippet item)))
         (content-details (cdr (assoc 'contentDetails item)))
         (video-id (cdr (assoc 'videoId content-details)))
         (raw-title (cdr (assoc 'title snippet)))
         ;; Replace | with : to avoid breaking org table formatting
         (title (replace-regexp-in-string "|" ":" raw-title))
         ;; `contentDetails.videoPublishedAt' is when the video itself
         ;; was published.  `snippet.publishedAt' is when it was added
         ;; to this playlist -- the same instant for a channel's
         ;; uploads, but the date the playlist was built for a
         ;; hand-curated one.  Prefer the former; fall back only if the
         ;; API omits it.
         (published (or (cdr (assoc 'videoPublishedAt content-details))
                        (cdr (assoc 'publishedAt snippet))))
         (details (assoc (intern video-id) duration-alist))
         (duration (nth 1 details)))
    `((id . ,video-id)
      (title . ,title)
      (duration . ,duration)
      ;; Known only with the details: a video whose details were not
      ;; fetched (it cannot become a row) has no type.
      (type . ,(when details (if (nth 2 details) "stream" "video")))
      (published . ,(vidiot-gt--format-date published))
      (url . ,(vidiot-gt--make-video-url video-id))
      ;; When the video was added to this playlist (for a channel's
      ;; uploads, its upload time): what a refresh since the last
      ;; scrape compares against.
      (added . ,(cdr (assoc 'publishedAt snippet))))))

(defun vidiot-gt--chunk-list (list size)
  "Split LIST into chunks of SIZE elements."
  (let ((result '()))
    (while list
      (push (cl-subseq list 0 (min size (length list))) result)
      (setq list (nthcdr size list)))
    (nreverse result)))

(defun vidiot-gt--item-video-id (item)
  "Return the video ID carried by playlist ITEM."
  (cdr (assoc 'videoId (cdr (assoc 'contentDetails item)))))

(defun vidiot-gt--durations-from-response (response)
  "Return the details of the videos in RESPONSE, as an alist.
Each entry is (ID DURATION LIVE): ID a symbol, DURATION the ISO 8601
duration, LIVE non-nil when the video was a live stream (the API then
reports `liveStreamingDetails' for it; also for one live now or
upcoming)."
  (mapcar (lambda (item)
            (let* ((id (cdr (assoc 'id item)))
                   (content (cdr (assoc 'contentDetails item)))
                   (duration (cdr (assoc 'duration content))))
              (list (intern id) duration
                    (and (assoc 'liveStreamingDetails item) t))))
          (cdr (assoc 'items response))))

(defun vidiot-gt--fetch-durations (video-ids)
  "Return an alist mapping each of VIDEO-IDS (as a symbol) to its duration.
Requests are split into batches of 50, the API's per-call limit."
  (apply #'append
         (mapcar (lambda (chunk)
                   (vidiot-gt--durations-from-response
                    (vidiot-gt--fetch-video-details chunk)))
                 (vidiot-gt--chunk-list video-ids 50))))

(defun vidiot-gt--duration-ids (items skip-p)
  "Return the IDs of the videos in ITEMS whose duration is needed.
SKIP-P is a predicate on a video alist that has no duration yet; the
videos it accepts cannot become new rows, so they need none."
  (mapcar (lambda (video) (cdr (assoc 'id video)))
          (seq-remove (or skip-p #'ignore)
                      (mapcar (lambda (item)
                                (vidiot-gt--parse-video-from-item item nil))
                              items))))

(defun vidiot-gt--videos-from-items (items &optional skip-p)
  "Parse one page of playlist ITEMS into video alists.
Durations for the whole page are fetched in a single request, except
for the videos SKIP-P accepts (see `vidiot-gt--duration-ids')."
  (let* ((ids (vidiot-gt--duration-ids items skip-p))
         (duration-alist (when ids
                           (vidiot-gt--fetch-durations ids))))
    (mapcar (lambda (item)
              (vidiot-gt--parse-video-from-item item duration-alist))
            items)))

(defun vidiot-gt--unique-items (items seen)
  "Return (UNIQUE . SEEN): ITEMS without repeated videos, and the IDs seen.
SEEN lists the video IDs of earlier pages; an item whose video was
seen before, there or earlier on this page, is dropped."
  (let ((result (seq-reduce
                 (lambda (acc item)
                   (let ((id (vidiot-gt--item-video-id item)))
                     (if (member id (cdr acc))
                         acc
                       (cons (cons item (car acc)) (cons id (cdr acc))))))
                 items
                 (cons nil seen))))
    (cons (nreverse (car result)) (cdr result))))

(defun vidiot-gt--page-state-next (state response videos seen keep-p limit stop-page-p)
  "Return pagination STATE after one page.
RESPONSE is the page as the API returned it, VIDEOS its parsed new
videos and SEEN the video IDs seen so far.  KEEP-P, LIMIT and
STOP-PAGE-P decide whether this page ends the fetch, as described in
`vidiot-gt--fetch-all-videos'.  STATE is a plist, initially nil."
  (let* ((token (cdr (assoc 'nextPageToken response)))
         (kept (+ (or (plist-get state :kept) 0)
                  (if limit (seq-count (or keep-p #'always) videos) 0)))
         (complete (null token)))
    (list :chunks (cons videos (plist-get state :chunks))
          :fetched (+ (or (plist-get state :fetched) 0) (length videos))
          :kept kept
          :total (or (plist-get state :total)
                     (cdr (assoc 'totalResults (cdr (assoc 'pageInfo response)))))
          :seen seen
          :token token
          :complete complete
          :done (or complete
                    (and limit (>= kept limit))
                    (and stop-page-p (funcall stop-page-p videos))))))

(defun vidiot-gt--page-state-result (state)
  "Return (TOTAL . VIDEOS) for the finished pagination STATE."
  (let ((fetched (plist-get state :fetched))
        (reported-total (plist-get state :total)))
    (cons (if (or (plist-get state :complete) (null reported-total))
              fetched
            ;; A reported total below what we actually fetched would
            ;; push absolute positions negative; the fetch count is
            ;; the safer floor.
            (max reported-total fetched))
          ;; The chunks hold the pages newest-page-first, each page itself
          ;; newest-first; reversing both levels yields oldest-first.
          (cl-loop for chunk in (plist-get state :chunks) nconc (reverse chunk)))))

(defun vidiot-gt--fetch-all-videos (playlist-id &optional keep-p limit stop-page-p skip-p)
  "Fetch videos from PLAYLIST-ID, handling pagination.
Return (TOTAL . VIDEOS), where VIDEOS is a list of video alists
ordered oldest to newest, and TOTAL is the number of videos in the
whole playlist -- so the first element of VIDEOS is at absolute
position TOTAL minus the length of VIDEOS.

Pages arrive newest-first, so fetching can stop before the end of a
long playlist.  KEEP-P, LIMIT, and STOP-PAGE-P control that and are
pure optimizations: they only stop pagination sooner, and do not
determine what the caller keeps.

KEEP-P is a predicate on a video; fetching stops once LIMIT videos
satisfying it have been seen.  STOP-PAGE-P is called with each page's
videos and stops pagination when it returns non-nil.  With none of
them supplied, every page is fetched and TOTAL is an exact count;
otherwise TOTAL is the total the API reports.

SKIP-P is a predicate on a video: no duration is fetched for the
videos it accepts (see `vidiot-gt--videos-from-items')."
  (let ((state nil))
    (while (not (plist-get state :done))
      (let* ((response (vidiot-gt--fetch-playlist-items
                        playlist-id (plist-get state :token)))
             (unique (vidiot-gt--unique-items (cdr (assoc 'items response))
                                              (plist-get state :seen)))
             (videos (vidiot-gt--videos-from-items (car unique) skip-p)))
        (setq state (vidiot-gt--page-state-next
                     state response videos (cdr unique) keep-p limit stop-page-p))))
    (vidiot-gt--page-state-result state)))

(defun vidiot-gt--fetch-durations-async (video-ids request callback &optional found)
  "Fetch the durations of VIDEO-IDS with REQUEST, 50 at a time.
Call CALLBACK with the alist `vidiot-gt--fetch-durations' returns.
REQUEST is a function of a URL and a function to call with the
response.  FOUND holds the durations of earlier batches."
  (if (null video-ids)
      (funcall callback found)
    (funcall request
             (vidiot-gt--video-details-url (seq-take video-ids 50))
             (lambda (response)
               (vidiot-gt--fetch-durations-async
                (seq-drop video-ids 50) request callback
                (append found (vidiot-gt--durations-from-response response)))))))

(defun vidiot-gt--fetch-all-videos-async (playlist-id request callback
                                                      &optional keep-p limit stop-page-p skip-p
                                                      state)
  "Fetch videos from PLAYLIST-ID with REQUEST, without blocking.
Call CALLBACK with the (TOTAL . VIDEOS) that
`vidiot-gt--fetch-all-videos' would return for KEEP-P, LIMIT,
STOP-PAGE-P and SKIP-P.  REQUEST is a function of a URL and a function
to call with the response; failures are its business.  STATE is the
pagination state so far, nil for the first page."
  (funcall
   request
   (vidiot-gt--playlist-items-url playlist-id (plist-get state :token))
   (lambda (response)
     (let ((unique (vidiot-gt--unique-items (cdr (assoc 'items response))
                                            (plist-get state :seen))))
       (vidiot-gt--fetch-durations-async
        (vidiot-gt--duration-ids (car unique) skip-p)
        request
        (lambda (duration-alist)
          (let* ((videos (mapcar (lambda (item)
                                   (vidiot-gt--parse-video-from-item item duration-alist))
                                 (car unique)))
                 (next (vidiot-gt--page-state-next
                        state response videos (cdr unique) keep-p limit stop-page-p)))
            (if (plist-get next :done)
                (funcall callback (vidiot-gt--page-state-result next))
              (vidiot-gt--fetch-all-videos-async
               playlist-id request callback keep-p limit stop-page-p skip-p next)))))))))

;;; Table Parsing Functions

(defun vidiot-gt--find-table-after-point ()
  "Find the org table belonging to the directive just above point.
Return its (START . END) positions, or nil when the directive has no
table yet.

Only a table that follows point directly counts -- blank lines may
separate the two, nothing else.  The search deliberately does NOT
scan ahead for the next table in the buffer: a directive with no
table of its own would otherwise find an unrelated table further
down the file and delete it."
  (save-excursion
    (beginning-of-line)
    ;; Step over blank lines only.
    (while (and (not (eobp))
                (looking-at "^[[:space:]]*$"))
      (forward-line 1))
    (when (looking-at "^[[:space:]]*|")
      (let ((start (point)))
        ;; Find end of table
        (while (and (not (eobp))
                    (looking-at "^[[:space:]]*|"))
          (forward-line 1))
        (cons start (point))))))

(defun vidiot-gt--make-row (index keyword notes type duration published url title
                                 &optional status)
  "Return a table row alist from its cells.
INDEX is the first cell (a summary's source link), NOTES a list, TYPE,
DURATION, PUBLISHED, TITLE and STATUS strings.  KEYWORD is nil for a
list row (which has no keyword cell).  The video ID is read from URL,
an org link to the video."
  `((index . ,index)
    ,@(when keyword `((keyword . ,keyword)))
    (status . ,(or status ""))
    (notes . ,notes)
    (type . ,(or type ""))
    (duration . ,duration)
    (published . ,published)
    (url . ,url)
    (video-id . ,(when (and url (string-match "\\[\\[.*?v=\\([^]&]+\\)\\]\\[.*?\\]\\]" url))
                   (match-string 1 url)))
    (title . ,title)))

(defun vidiot-gt--parse-table-row (row-string &optional lead)
  "Parse an org table ROW-STRING into a table row alist.
Returns nil if row is a separator.  The first cell is the index (a
summary's source link), the last four are duration, date, link and
title, and the cells between are the notes, however many there are:
tables written with other `vidiot-gt-user-column-names' still parse.
LEAD, default 1, is how many cells come before the notes; with 2 the
second is the row's keyword (see `vidiot-gt--parse-summary-row')."
  (when (and row-string
             (string-match "^[[:space:]]*|" row-string)
             (not (string-match "^[[:space:]]*|-" row-string)))
    (let* ((cells (split-string row-string "|" t))
           (cells (mapcar #'string-trim cells))
           (n (length cells))
           (lead (or lead 1)))
      (when (>= n (+ lead 4))
        (vidiot-gt--make-row (nth 0 cells)
                             (when (= lead 2) (nth 1 cells))
                             (seq-subseq cells lead (- n 4))
                             ""
                             (nth (- n 4) cells)
                             (nth (- n 3) cells)
                             (nth (- n 2) cells)
                             (nth (- n 1) cells))))))

(defun vidiot-gt--parse-summary-row (row-string)
  "Parse ROW-STRING, a row of a summary table, into a table row alist.
A summary row is its source, its keyword, the notes and the four
fixed cells.  A row one cell shorter than that, for
`vidiot-gt-user-column-names', was written before summaries had a keyword
column: it is read without one, its keyword empty."
  (when (and row-string (string-match "^[[:space:]]*|" row-string))
    (let ((n (length (split-string row-string "|" t))))
      (if (= n (+ 1 (vidiot-gt--user-column-count) 4))
          (let ((row (vidiot-gt--parse-table-row row-string 1)))
            (when row
              (vidiot-gt--make-row (cdr (assoc 'index row)) ""
                                   (cdr (assoc 'notes row)) ""
                                   (cdr (assoc 'duration row))
                                   (cdr (assoc 'published row))
                                   (cdr (assoc 'url row))
                                   (cdr (assoc 'title row)))))
        (vidiot-gt--parse-table-row row-string 2)))))

(defun vidiot-gt--known-column-p (name)
  "Return non-nil when NAME is a column heading vidiot-gt knows.
That is one of its own columns, or one of `vidiot-gt-user-column-names'."
  (or (member name vidiot-gt--builtin-column-names)
      (member name vidiot-gt-user-column-names)))

(defconst vidiot-gt--format-codes
  '(("%#" . index) ("%s" . source) ("%k" . keyword) ("%S" . status) ("%n" . notes)
    ("%t" . type) ("%l" . duration) ("%d" . date) ("%v" . video) ("%T" . title))
  "The field codes of a table format, and the field each names.")

(defun vidiot-gt--parse-format (format)
  "Return the fields FORMAT names, in order.
A field is a symbol, or (note . K) for %nK, the K-th user column.
Signal `user-error' for a code that is not a field, or a field named
twice."
  (let ((fields (mapcar (lambda (code)
                          (cond
                           ((assoc code vidiot-gt--format-codes)
                            (cdr (assoc code vidiot-gt--format-codes)))
                           ((string-match "\\`%n\\([0-9]+\\)\\'" code)
                            (cons 'note (string-to-number (match-string 1 code))))
                           (t (user-error "vidiot-gt: Format %S: %s is not a field (%s %%n1 %%n2 ...)"
                                          format code
                                          (mapconcat #'car vidiot-gt--format-codes " ")))))
                        (split-string format "[[:space:]]+" t))))
    (when (/= (length fields) (length (delete-dups (copy-sequence fields))))
      (user-error "vidiot-gt: Format %S names a field twice" format))
    fields))

(defun vidiot-gt--format-fields (format summary)
  "Return the fields of FORMAT for a summary when SUMMARY, else a list.
Signal `user-error' when FORMAT leaves out a field that would lose
data: the video link (%v), the notes (%n, or every %nK, unless there
are no note columns), or a list's index (%#).  Also when it mixes %n
with %nK, or names a user column that does not exist."
  (let* ((fields (vidiot-gt--parse-format format))
         (count (vidiot-gt--user-column-count))
         (placed (mapcar #'cdr (seq-filter #'consp fields))))
    (when placed
      (when (memq 'notes fields)
        (user-error "vidiot-gt: Format %S has both %%n and %%nK; use one or the other" format))
      (let ((beyond (seq-remove (lambda (k) (<= 1 k count)) placed))
            (missing (seq-remove (lambda (k) (memq k placed))
                                 (number-sequence 1 count))))
        (when beyond
          (user-error "vidiot-gt: Format %S has %s, but there are %d user columns"
                      format (mapconcat (lambda (k) (format "%%n%d" k)) beyond " ") count))
        (when missing
          (user-error "vidiot-gt: Format %S leaves out %s, whose notes would be lost"
                      format (mapconcat (lambda (k) (format "%%n%d" k)) missing " ")))))
    (dolist (need (append '(video)
                          (when (and (> count 0) (null placed)) '(notes))
                          (unless summary '(index))))
      (unless (memq need fields)
        (user-error "vidiot-gt: Format %S leaves out %s, which the table needs"
                    format (car (rassq need vidiot-gt--format-codes)))))
    fields))

(defun vidiot-gt--table-fields (summary &optional format)
  "Return the fields of a table: FORMAT, or the option for SUMMARY or lists."
  (vidiot-gt--format-fields (or format (if summary vidiot-gt-summary-format
                                         vidiot-gt-list-format))
                            summary))

(defun vidiot-gt--field-names (field)
  "Return the header names of the columns of FIELD."
  (pcase field
    ('index '("#")) ('source '("source")) ('keyword '("keyword")) ('status '("status"))
    ('notes (copy-sequence vidiot-gt-user-column-names))
    (`(note . ,k) (list (nth (1- k) vidiot-gt-user-column-names)))
    ('type '("type")) ('duration '("duration")) ('date '("published"))
    ('video '("video")) ('title '("title"))))

(defun vidiot-gt--columns (summary &optional format)
  "Return the column names of a table: a summary when SUMMARY, else a list.
FORMAT, by default the option for that kind of table, sets them."
  (seq-mapcat #'vidiot-gt--field-names (vidiot-gt--table-fields summary format)))

(defun vidiot-gt--row-cells (line)
  "Return the trimmed cells of the table LINE."
  (mapcar #'string-trim (split-string line "|" t)))

(defun vidiot-gt--separator-p (line)
  "Return non-nil when LINE is a table separator, such as |---+---|."
  (string-match-p "\\`[[:space:]]*|-" line))

(defun vidiot-gt--notes-by-name (pairs &optional names)
  "Return the notes in PAIRS, (HEADING . CELL), in the order of the user columns.
The user columns are NAMES, by default `vidiot-gt-user-column-names'.
Each user column's note is the cell under its name, wherever the
format put it; a name used twice takes its cells in table order."
  (let ((names (or names vidiot-gt-user-column-names)))
    (seq-map-indexed
     (lambda (name i)
       (let ((earlier (seq-count (lambda (n) (equal n name)) (seq-take names i))))
         (or (cdr (nth earlier (seq-filter (lambda (p) (equal (car p) name)) pairs)))
             "")))
     names)))

(defun vidiot-gt--row-from-header (header cells &optional summary)
  "Return the row alist whose CELLS are under the column names HEADER.
In a SUMMARY row the first cell is the source; in a list row, the index."
  (let* ((pairs (cl-mapcar #'cons header
                           (append cells (make-list (max 0 (- (length header) (length cells)))
                                                    ""))))
         (get (lambda (name) (cdr (assoc name pairs)))))
    (vidiot-gt--make-row (funcall get (if summary "source" "#"))
                         (when summary (or (funcall get "keyword") ""))
                         (vidiot-gt--notes-by-name pairs)
                         (funcall get "type")
                         (funcall get "duration")
                         (funcall get "published")
                         (funcall get "video")
                         (funcall get "title")
                         (funcall get "status"))))

(defvar vidiot-gt--answers nil
  "The questions the user answered yes to for the update being done.
A list of question strings, or `all' to accept any (tests).  Reading a
table that needs an answer not in it signals `vidiot-gt-question'.")

(define-error 'vidiot-gt-question "vidiot-gt needs an answer")

(defun vidiot-gt--ask (question)
  "Ask QUESTION, a yes-or-no question; batch Emacs cannot, so refuse there."
  (when noninteractive
    (user-error "%s  (Batch Emacs cannot ask, so nothing was done)" question))
  (yes-or-no-p (concat question " ")))

(defun vidiot-gt--confirm (question)
  "Go on when the user answered yes to QUESTION, else signal it.
The command that reads the table catches the signal, asks, and reads
again: see `vidiot-gt--gather-answers'."
  (unless (or (eq vidiot-gt--answers 'all) (member question vidiot-gt--answers))
    (signal 'vidiot-gt-question (list question))))

(defun vidiot-gt--gather-answers (check &optional answers)
  "Run CHECK, ask the questions it signals, and return the answers given.
CHECK reads the tables an update will touch and changes nothing.  A
question answered no stops everything with a `user-error'.  ANSWERS
are those already given."
  (condition-case err
      (let ((vidiot-gt--answers answers))
        (funcall check)
        answers)
    ;; `all' accepts everything, so CHECK raises nothing to ask.
    (vidiot-gt-question
     (let ((question (cadr err)))
       (if (vidiot-gt--ask question)
           (vidiot-gt--gather-answers check (cons question answers))
         (user-error "vidiot-gt: Nothing done: %s" question))))))

(defun vidiot-gt--effective-header (header summary format label)
  "Return the column names to read a table with HEADER under.
They are HEADER itself when every name is known.  When some are not
but the table has as many columns as FORMAT gives (`vidiot-gt--columns'
for SUMMARY), the user is asked whether to read it by FORMAT, its
headings kept; otherwise, and for a name twice or a needed column
missing, signal `user-error'.  LABEL names the table."
  (let* ((allowed (lambda (name)
                    (max 1 (seq-count (lambda (n) (equal n name)) vidiot-gt-user-column-names))))
         (twice (seq-filter (lambda (name)
                              (> (seq-count (lambda (n) (equal n name)) header)
                                 (funcall allowed name)))
                            (delete-dups (copy-sequence header))))
         (unknown (seq-remove #'vidiot-gt--known-column-p header))
         (expected (vidiot-gt--columns summary format))
         (names (cond
                 ((null unknown) header)
                 ((= (length header) (length expected))
                  (vidiot-gt--confirm
                   (format "vidiot-gt: %s: the headings %s do not match the format; read the table by the format and keep its headings?"
                           label (mapconcat #'identity unknown ", ")))
                  expected)
                 (t (user-error "vidiot-gt: %s: the headings %s are not columns vidiot-gt knows, and the table's columns differ from the format"
                                label (mapconcat #'identity unknown ", ")))))
         (missing (seq-remove (lambda (name) (member name names))
                              (append '("video") (unless summary '("#"))))))
    (when (and (null unknown) twice)
      (user-error "vidiot-gt: %s: the headings name %s more than once"
                  label (mapconcat #'identity twice ", ")))
    (when missing
      (user-error "vidiot-gt: %s: the table has no %s column, which it needs"
                  label (mapconcat #'identity missing ", ")))
    names))

(defun vidiot-gt--row-older-p (a b summary)
  "Return non-nil when row A is older than row B.
In lists by index, in summaries (SUMMARY) by date."
  (if summary
      (string< (vidiot-gt--row-date-key a) (vidiot-gt--row-date-key b))
    (< (vidiot-gt--row-index-value a) (vidiot-gt--row-index-value b))))

(defun vidiot-gt--mark-rules (items summary)
  "Return the rows of ITEMS, each rule line kept on the rows around it.
ITEMS are rows and the symbol `rule', in table order; SUMMARY says
they are a summary's, whose rows are ordered by date.  The older of the
two rows a rule separates gets `rule-newer': a rule lies between it and
the next newer row, so the rule stays between them in either order.  A
rule before the first row or after the last has no such pair, and goes."
  (let ((rows (seq-filter #'consp items)))
    (seq-map-indexed
     (lambda (row i)
       (let* ((pos (seq-position items row #'eq))
              (marked (seq-some
                       (lambda (side)
                         (let* ((gap (if (eq side 'before)
                                         (and (> pos 0) (nth (1- pos) items))
                                       (nth (1+ pos) items)))
                                (other (if (eq side 'before)
                                           (and (> i 0) (nth (1- i) rows))
                                         (nth (1+ i) rows))))
                           (and (eq gap 'rule) other
                                (vidiot-gt--row-older-p row other summary))))
                       '(before after))))
         (if marked (append row (list (cons 'rule-newer t))) row)))
     rows)))

(defun vidiot-gt--parse-table (start end &optional parse-row summary format label)
  "Parse org table between START and END positions.
Returns list of table row alists.  A table whose first line is a
header (followed by a separator) is read by column name, in any order
\(see `vidiot-gt--effective-header' for headings that do not match).
The header, not the format, says where each column is, so a table
written in one format is read correctly after the format changes.
Rule lines in the body are kept on the rows around them
\(`vidiot-gt--mark-rules').  A row with more cells than headings needs
the user's yes to drop the extra cells.  A table without a header is
read line by line with PARSE-ROW, by default `vidiot-gt--parse-table-row'.
SUMMARY says the table is a summary's, FORMAT is its format (default:
the option) and LABEL names it in messages."
  (let* ((lines (split-string (buffer-substring-no-properties start end) "\n" t))
         (header (when (and (cdr lines)
                            (not (vidiot-gt--separator-p (car lines)))
                            (vidiot-gt--separator-p (cadr lines)))
                   (vidiot-gt--row-cells (car lines)))))
    (if header
        (let* ((label (or label "the table"))
               (names (vidiot-gt--effective-header header summary format label))
               (body (cddr lines))
               (items (mapcar (lambda (line)
                                (if (vidiot-gt--separator-p line)
                                    'rule
                                  (vidiot-gt--row-cells line)))
                              body)))
          (when (seq-some (lambda (cells) (and (consp cells) (> (length cells) (length names))))
                          items)
            (vidiot-gt--confirm
             (format "vidiot-gt: %s: some rows have more cells than headings; drop the extra cells?"
                     label)))
          (vidiot-gt--mark-rules
           (mapcar (lambda (item)
                     (if (eq item 'rule)
                         'rule
                       (vidiot-gt--row-from-header names item summary)))
                   items)
           summary))
      (vidiot-gt--parse-table-lines start end parse-row))))

(defun vidiot-gt--kept-header (bounds)
  "Return the headings of the table at BOUNDS when they are to be kept.
That is when they name a column vidiot-gt does not know: the user
agreed to read the table by the format and keep them."
  (when bounds
    (let ((lines (split-string (buffer-substring-no-properties (car bounds) (cdr bounds))
                               "\n" t)))
      (when (and (cdr lines)
                 (not (vidiot-gt--separator-p (car lines)))
                 (vidiot-gt--separator-p (cadr lines)))
        (let ((header (vidiot-gt--row-cells (car lines))))
          (when (seq-remove #'vidiot-gt--known-column-p header)
            header))))))

(defun vidiot-gt--parse-table-lines (start end &optional parse-row)
  "Parse the lines of the table between START and END with PARSE-ROW."
  (save-excursion
    (goto-char start)
    (let ((rows '()))
      (while (< (point) end)
        (let* ((line (buffer-substring-no-properties
                      (line-beginning-position)
                      (line-end-position)))
               (row (funcall (or parse-row #'vidiot-gt--parse-table-row) line)))
          (when row
            (push row rows)))
        (forward-line 1))
      (nreverse rows))))

;;; Table Generation Functions

(defun vidiot-gt--video-to-row (index video)
  "Convert VIDEO alist to table row alist with INDEX."
  (list (cons 'index (number-to-string index))
        (cons 'status "")
        (cons 'notes (make-list (vidiot-gt--user-column-count) ""))
        (cons 'type (or (cdr (assoc 'type video)) ""))
        (cons 'duration (vidiot-gt--format-duration (cdr (assoc 'duration video))))
        (cons 'published (cdr (assoc 'published video)))
        (cons 'url (format "[[%s][%s]]"
                           (cdr (assoc 'url video))
                           (cdr (assoc 'id video))))
        (cons 'video-id (cdr (assoc 'id video)))
        (cons 'title (cdr (assoc 'title video)))))

(defun vidiot-gt--pad-notes (notes)
  "Return NOTES with empty notes added up to the number of user columns."
  (append notes (make-list (max 0 (- (vidiot-gt--user-column-count) (length notes))) "")))

(defun vidiot-gt--row-to-string (row &optional fields)
  "Convert table ROW alist to org table row string, its cells FIELDS.
FIELDS defaults to the format for its kind of table: a summary row is
one with a keyword.  A field the row does not have is an empty cell;
the notes are padded to the number of user columns."
  (let* ((summary (assoc 'keyword row))
         (get (lambda (key) (cdr (assoc key row)))))
    (concat "| "
            (mapconcat
             (lambda (cell) (or cell ""))
             (seq-mapcat (lambda (field)
                       (pcase field
                         ('index (list (unless summary (funcall get 'index))))
                         ('source (list (when summary (funcall get 'index))))
                         ('keyword (list (funcall get 'keyword)))
                         ('status (list (funcall get 'status)))
                         ('notes (copy-sequence (vidiot-gt--pad-notes (funcall get 'notes))))
                         (`(note . ,k) (list (nth (1- k) (vidiot-gt--pad-notes (funcall get 'notes)))))
                         ('type (list (funcall get 'type)))
                         ('duration (list (funcall get 'duration)))
                         ('date (list (funcall get 'published)))
                         ('video (list (funcall get 'url)))
                         ('title (list (funcall get 'title)))))
                     (or fields (vidiot-gt--table-fields summary)))
             " | ")
            " |")))

(defun vidiot-gt--status-code (status)
  "Return the meaning of STATUS, a status cell, or nil when it has none.
Upper and lower case are alike: w watched, i ignore, p in progress,
l later, d dropped, f favourite.  Other text is kept, with no meaning."
  (pcase (downcase (string-trim (or status "")))
    ("w" 'watched) ("i" 'ignore) ("p" 'in-progress)
    ("l" 'later) ("d" 'dropped) ("f" 'favourite)))

(defun vidiot-gt--row-annotated-p (row)
  "Return non-nil when ROW has a status, or any of its notes is not empty.
Annotations are the user's signal that a row is worth keeping, with
the index it already has, even after it falls out of the current
fetch (via any of the directive filters, or removal from the
playlist)."
  (seq-some (lambda (mark) (and mark (not (string-empty-p mark))))
            (cons (cdr (assoc 'status row)) (cdr (assoc 'notes row)))))

(defun vidiot-gt--check-note-columns (rows label &optional fields)
  "Signal `user-error' when ROWS have more notes than there are user columns.
Also when FIELDS, the table's format, leave out the status while a row
has one: writing the table would lose it.  LABEL names their table in
the message."
  (when (and fields
             (not (memq 'status fields))
             (seq-some (lambda (row) (not (string-empty-p (or (cdr (assoc 'status row)) ""))))
                       rows))
    (user-error "vidiot-gt: %s: rows have a status, but the table's format has no %%S; add it, or the statuses would be lost"
                label))
  (let ((widest (seq-reduce (lambda (most row)
                              (max most (length (cdr (assoc 'notes row)))))
                            rows 0)))
    (when (> widest (vidiot-gt--user-column-count))
      (user-error "vidiot-gt: %s: the table has %d note columns, but vidiot-gt-user-column-names has %d; add names, or remove the extra columns"
                  label widest (vidiot-gt--user-column-count)))))

(defun vidiot-gt--row-index-value (row)
  "Return ROW's index as a number for sorting.
Rows whose index is not numeric -- a legacy \"NA\", or a hand-edited
cell -- sort last rather than ahead of position 0."
  (let ((index (cdr (assoc 'index row))))
    (if (and index (string-match-p "\\`[0-9]+\\'" index))
        (string-to-number index)
      most-positive-fixnum)))

(defun vidiot-gt--sort-rows (rows)
  "Return ROWS ordered by their index.
The sort is stable, so a preserved row and a fetched row that claim
the same position keep the order they were merged in."
  (sort (copy-sequence rows)
        (lambda (a b) (< (vidiot-gt--row-index-value a)
                         (vidiot-gt--row-index-value b)))))

(defun vidiot-gt--merge-rows (old-rows new-rows)
  "Merge OLD-ROWS with NEW-ROWS, preserving manual notes.

Every NEW-ROWS entry appears in the result with its notes merged in
from any matching OLD-ROWS entry (matched by video-id), and with the
index the current fetch assigned it.

An OLD-ROWS entry that has no counterpart in NEW-ROWS -- because it
was filtered out by a directive parameter or removed from the
playlist -- is kept in the result, keeping the index it already
carried, ONLY when it carries an annotation (see
`vidiot-gt--row-annotated-p').  Unannotated old rows that are no
longer fetched are dropped, so tightening a filter removes rows from
the table instead of accumulating them.

The result is ordered by index, so preserved rows appear between the
fetched ones instead of after all of them."
  (let* ((old-by-id (mapcar (lambda (row)
                              (cons (cdr (assoc 'video-id row)) row))
                            old-rows))
         (new-by-id (mapcar (lambda (row)
                              (cons (cdr (assoc 'video-id row)) row))
                            new-rows))
         (result '()))

    ;; Add all new rows, merging notes from old rows if they exist
    (dolist (new-pair new-by-id)
      (let* ((video-id (car new-pair))
             (new-row (cdr new-pair))
             (old-row (cdr (assoc video-id old-by-id))))
        (when old-row
          ;; Preserve the user's marks: the status and the notes
          (setcdr (assoc 'notes new-row) (cdr (assoc 'notes old-row)))
          (when (assoc 'status new-row)
            (setcdr (assoc 'status new-row) (or (cdr (assoc 'status old-row)) ""))))
        ;; And a rule line the old row had next to it.
        (push (if (and old-row (assoc 'rule-newer old-row) (not (assoc 'rule-newer new-row)))
                  (append new-row (list (cons 'rule-newer t)))
                new-row)
              result)))

    ;; Add old rows that are no longer in the fetch -- but ONLY if the
    ;; user annotated them.  They keep the index they were last given;
    ;; unannotated rows just disappear.
    (dolist (old-pair old-by-id)
      (let* ((video-id (car old-pair))
             (old-row (cdr old-pair)))
        (when (and (not (assoc video-id new-by-id))
                   (vidiot-gt--row-annotated-p old-row))
          (push old-row result))))

    (vidiot-gt--sort-rows (nreverse result))))

(defun vidiot-gt--generate-table-string (rows &optional summary format header)
  "Generate org table string from ROWS list: a header, a separator, the rows.
SUMMARY selects the columns of a summary table; FORMAT, by default the
option for that kind of table, sets them.  HEADER, when given, is
written as the headings instead of the format's names.  A rule line
goes between two rows when the older one has `rule-newer'."
  (let ((fields (vidiot-gt--table-fields summary format)))
    (concat "| " (mapconcat #'identity
                            (or header (seq-mapcat #'vidiot-gt--field-names fields))
                            " | ")
            " |\n"
            "|-\n"
            (mapconcat #'identity
                       (seq-map-indexed
                        (lambda (row i)
                          (let ((next (nth (1+ i) rows)))
                            (concat (vidiot-gt--row-to-string row fields)
                                    (when (and next
                                               (let ((older (if (vidiot-gt--row-older-p row next summary)
                                                                row next)))
                                                 (assoc 'rule-newer older)))
                                      "\n|-"))))
                        rows)
                       "\n"))))

;;; Update Functions

(defconst vidiot-gt--param-specs
  '(("offset"     . integer)
    ("newest"     . integer)
    ("min-length" . integer)
    ("since"      . date)
    ("match"      . regexp)
    ("name"       . text)
    ("keyword"    . word)
    ("reverse"    . boolean)
    ("channel-id" . channel)
    ("type"       . vtype)
    ("format"     . text)
    ("scraped"    . timestamp))
  "Directive parameters accepted after the URL, as (NAME . TYPE).
Each is written `:NAME=VALUE'; TYPE constrains the accepted VALUE
and is one of `integer', `date' (YYYYMMDD, YYYY-MM-DD, or -Nd for N
days before today), `regexp' (a bare token, or any text inside double
quotes), `text' (written like a regexp, but any text), `word' (one
bare word), `boolean' (t or nil), `timestamp' (a time with its zone,
such as 2026-11-28T10:53:44+09:00 or ...Z), or `channel' (a channel
ID, UC...), or `vtype' (video or stream).  `type' keeps the videos or
the streams; `format' sets the table's columns (see
`vidiot-gt-list-format').  `name' names the list in summaries, and
`keyword' is the
list's keyword there; `channel-id' is the channel of a channel URL,
written by vidiot-gt after its first lookup and used instead of the
handle; `reverse' t shows the table oldest first instead of newest
first; `scraped' is written by vidiot-gt itself after each
successful update.")

(defconst vidiot-gt--summary-param-specs
  '(("newest"     . integer)
    ("min-length" . integer)
    ("since"      . date)
    ("match"      . regexp)
    ("reverse"    . boolean)
    ("type"       . vtype)
    ("hide"       . codes)
    ("show"       . codes)
    ("format"     . text)
    ("scope"      . scope)
    ("last-updated" . timestamp))
  "Parameters a summary directive accepts, as (NAME . TYPE).
They are those of `vidiot-gt--param-specs' that select or order rows,
plus `scope' (`buffer' or `subtree'), `hide' and `show' (status
codes, see `vidiot-gt--status-code': leave out, or keep only, the rows
with those statuses) and `last-updated', which vidiot-gt writes after
each rebuild.")

(defun vidiot-gt--param-value-regexp (type)
  "Return the regexp matching the value of a parameter of TYPE.
The value is captured in group 1, except for the unquoted branch of
a `regexp' parameter, which is captured in group 2."
  (pcase type
    ('integer "\\([0-9]+\\)")
    ('date "\\([0-9]\\{8\\}\\|[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\|-[0-9]+d\\)")
    ((or 'regexp 'text 'codes) "\\(?:\"\\([^\"]*\\)\"\\|\\([^\"[:space:]]+\\)\\)")
    ('scope "\\([a-z]+\\)")
    ('boolean "\\(t\\|nil\\)")
    ('word "\\([^\"[:space:]]+\\)")
    ('channel "\\(UC[A-Za-z0-9_-]+\\)")
    ('vtype "\\([a-z]+\\)")
    ('timestamp (concat "\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}"
                        "T[0-9]\\{2\\}:[0-9]\\{2\\}:[0-9]\\{2\\}"
                        "\\(?:Z\\|[+-][0-9]\\{2\\}:[0-9]\\{2\\}\\)\\)"))))

(defun vidiot-gt--normalize-date (string)
  "Normalize STRING, a YYYYMMDD or YYYY-MM-DD date, to YYYY-MM-DD.
STRING may also be -Nd: the date N days before today (UTC).  Return
nil when STRING does not denote a plausible calendar date."
  (if (string-match "\\`-\\([0-9]+\\)d\\'" string)
      ;; Read the days before parsing the clock, which uses the match data.
      (let ((days (string-to-number (match-string 1 string))))
        ;; Today is the date of now as written, in its own time zone;
        ;; noon keeps the day arithmetic clear of any zone change.
        (format-time-string
         "%Y-%m-%d"
         (time-subtract (encode-time (iso8601-parse
                                      (concat (substring (vidiot-gt--now) 0 10)
                                              "T12:00:00Z")))
                        (* 86400 days))
         t))
    (vidiot-gt--normalize-calendar-date string)))

(defun vidiot-gt--normalize-calendar-date (string)
  "Normalize STRING, a YYYYMMDD or YYYY-MM-DD date, to YYYY-MM-DD.
Return nil when STRING does not denote a plausible calendar date."
  (let* ((digits (replace-regexp-in-string "-" "" string))
         (month (string-to-number (substring digits 4 6)))
         (day (string-to-number (substring digits 6 8))))
    (when (and (<= 1 month 12) (<= 1 day 31))
      (concat (substring digits 0 4) "-"
              (substring digits 4 6) "-"
              (substring digits 6 8)))))

(defun vidiot-gt--normalize-timestamp (string)
  "Return STRING, a time such as 2026-11-28T10:53:44+09:00, when plausible.
The zone is Z (UTC) or an offset +HH:MM / -HH:MM.  Return nil when the
date, the time of day or the offset is out of range."
  (and (vidiot-gt--normalize-calendar-date (substring string 0 10))
       (< (string-to-number (substring string 11 13)) 24)
       (< (string-to-number (substring string 14 16)) 60)
       (< (string-to-number (substring string 17 19)) 60)
       (or (= (length string) 20)
           (and (< (string-to-number (substring string 20 22)) 24)
                (< (string-to-number (substring string 23 25)) 60)))
       string))

(defun vidiot-gt--param-value (type raw)
  "Convert RAW, the text captured for a parameter of TYPE, to its value.
Return nil when RAW is not a valid value for TYPE."
  (pcase type
    ('integer (string-to-number raw))
    ('date (vidiot-gt--normalize-date raw))
    ((or 'text 'word 'channel) raw)
    ('vtype (car (member raw '("video" "stream"))))
    ;; Status codes: one or more of w i p l d f, in any case.
    ('codes (let ((codes (downcase raw)))
              (and (string-match-p "\\`[wipldf]+\\'" codes) codes)))
    ;; The value stays a string: nil here would mean "invalid".
    ('boolean raw)
    ('scope (car (member (intern raw) '(buffer subtree))))
    ('timestamp (vidiot-gt--normalize-timestamp raw))
    ;; A syntactically invalid regexp makes `string-match-p' signal
    ;; `invalid-regexp'; catching that here keeps the failure at
    ;; directive-parse time.
    ('regexp (condition-case nil
                 (progn (string-match-p raw "") raw)
               (invalid-regexp nil)))))

(defun vidiot-gt--strip-trailing-param (string &optional specs)
  "Strip one trailing `:name=value' parameter from STRING.
SPECS are the parameters recognized, by default `vidiot-gt--param-specs'.
Return (REMAINDER NAME . VALUE) on success, the symbol `invalid' when
a recognized name carries an out-of-range value (e.g. `:since=99999999'),
or nil when STRING does not end in a recognized parameter.

Names are matched case-sensitively: `:Offset=5' is not a recognized
parameter, and is refused rather than treated as `:offset=5'."
  (cl-loop with case-fold-search = nil ; `:Offset=5' is not `:offset=5'
           for (name . type) in (or specs vidiot-gt--param-specs)
           for re = (concat "[[:space:]]*:" (regexp-quote name) "="
                            (vidiot-gt--param-value-regexp type) "\\'")
           when (string-match re string)
           return (let* ((raw (or (match-string 1 string)
                                  (match-string 2 string)))
                         (start (match-beginning 0))
                         (value (vidiot-gt--param-value type raw)))
                    (if (null value)
                        'invalid
                      (cons (substring string 0 start)
                            (cons (intern name) value))))))

(defun vidiot-gt--url-token-p (token)
  "Return non-nil when TOKEN is a URL with no unconsumed text attached.

TOKEN is what remains of a directive once every recognized parameter
has been stripped, so it must be exactly the URL: one non-whitespace
token, and -- apart from the `://' of its scheme -- free of any colon.

A surviving colon means text that was meant as a parameter but does
not match one: a misspelling (`:offst=5'), the wrong case
\(`:Offset=5'), a missing value (`:since'), or a name this version
does not implement.  Such text is refused rather than ignored,
because ignoring it would silently produce a table for the unfiltered
playlist."
  (let ((without-scheme
         (replace-regexp-in-string "\\`[a-zA-Z][a-zA-Z0-9+.-]*://" "" token)))
    (and (string-match-p "\\`\\S-+\\'" token)
         (not (string-match-p ":" without-scheme)))))

(defun vidiot-gt--parse-directive-args (line)
  "Parse LINE (directive body after the colon) into (URL PARAMS).
PARAMS is an alist of (SYMBOL . VALUE) for each recognized
`:name=value' suffix in LINE; see `vidiot-gt--param-specs'.

Return (nil LEFTOVER) when LINE is malformed, where LEFTOVER is the
text that could not be interpreted -- as the URL, or as a recognized
parameter.  A fragment whose value does not match the shape its type
requires (`:offset=abc'), an unknown or misspelled name (`:foo=1',
`:Offset=5'), and a URL portion that is not a single non-whitespace
token all end up there."
  (let ((rest line)
        (params '())
        (bad nil)
        (done nil))
    (while (not (or bad done))
      (let ((stripped (vidiot-gt--strip-trailing-param rest)))
        (cond
         ((eq stripped 'invalid) (setq bad t))
         ((null stripped) (setq done t))
         (t (setq rest (car stripped))
            (push (cdr stripped) params)))))
    (setq rest (string-trim rest))
    (if (and (not bad) (vidiot-gt--url-token-p rest))
        (list rest params)
      (list nil rest))))

(defun vidiot-gt--strip-params (rest specs &optional params)
  "Strip every trailing parameter of SPECS from REST.
Return (REMAINDER PARAMS), PARAMS in the order they appear, or the
symbol `invalid' when one carries an invalid value.  PARAMS holds
those already stripped."
  (let ((stripped (vidiot-gt--strip-trailing-param rest specs)))
    (cond
     ((eq stripped 'invalid) 'invalid)
     ((null stripped) (list rest params))
     (t (vidiot-gt--strip-params (car stripped) specs
                                 (cons (cdr stripped) params))))))

(defun vidiot-gt--parse-summary-args (line)
  "Parse LINE, the body of a summary directive, into (t PARAMS).
PARAMS is an alist of the `vidiot-gt--summary-param-specs' in LINE.
Return (nil LEFTOVER) when LINE holds anything else, LEFTOVER being
the text that could not be read."
  (let ((stripped (vidiot-gt--strip-params line vidiot-gt--summary-param-specs)))
    (if (and (listp stripped)
             (string-empty-p (string-trim (car stripped))))
        (list t (cadr stripped))
      (list nil (string-trim (if (listp stripped) (car stripped) line))))))

(defun vidiot-gt--uploads-playlist-p (playlist-id)
  "Return non-nil when PLAYLIST-ID is a channel's uploads playlist.
Those IDs are the channel ID with its leading `UC' replaced by `UU',
and only they are guaranteed to be ordered newest-first."
  (string-prefix-p "UU" playlist-id))

(defun vidiot-gt--stop-page-function (playlist-id since)
  "Return a page predicate that ends a `:since' fetch early, or nil.

Pagination can stop once a whole page predates SINCE, but only when
PLAYLIST-ID is ordered by date: a manually ordered playlist may list
an old video before a recent one, and stopping there would silently
drop the rest.  Return nil in that case, so every page of such a
playlist is fetched."
  (when (and since (vidiot-gt--uploads-playlist-p playlist-id))
    (lambda (videos)
      (seq-every-p (lambda (video)
                     (let ((published (cdr (assoc 'published video))))
                       (and published
                            (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'"
                                            published)
                            (string< published since))))
                   videos))))

(defun vidiot-gt--now ()
  "Return the current local time with its UTC offset.
For example 2026-11-28T10:53:44+09:00: easy to read, and still exact
when the machine's time zone changes."
  (format-time-string "%Y-%m-%dT%H:%M:%S%:z"))

(defun vidiot-gt--directive-with-param (body name value)
  "Return directive BODY with its parameter NAME set to VALUE.
Any `:NAME=' already in BODY is removed, and the new one is appended
at the end."
  (string-trim
   (concat (string-trim
            (replace-regexp-in-string
             (concat "[[:space:]]*:" (regexp-quote name) "=[^[:space:]]*") "" body))
           " :" name "=" value)))

(defun vidiot-gt--directive-with-scraped (body time)
  "Return directive BODY with its scrape time set to TIME."
  (vidiot-gt--directive-with-param body "scraped" time))

(defun vidiot-gt--scrape-cutoff (scraped)
  "Return the time before which a refresh since SCRAPED stops looking.
That is SCRAPED, a UTC timestamp, minus `vidiot-gt-scrape-margin'."
  (time-subtract (encode-time (iso8601-parse scraped)) vidiot-gt-scrape-margin))

(defun vidiot-gt--added-before-p (video cutoff)
  "Return non-nil when VIDEO was added to its playlist before CUTOFF.
A video whose added time is unknown is not before anything."
  (let ((added (cdr (assoc 'added video))))
    (and added
         (time-less-p (encode-time (iso8601-parse added)) cutoff))))

(defun vidiot-gt--scrape-stop-function (playlist-id scraped)
  "Return a page predicate that ends a refresh at the last scrape, or nil.
Pagination stops at the first page whose videos were all added to
PLAYLIST-ID more than `vidiot-gt-scrape-margin' seconds before
SCRAPED.  As with `:since', only a playlist ordered newest-first can
stop early, so return nil for any other playlist."
  (when (and scraped (vidiot-gt--uploads-playlist-p playlist-id))
    (let ((cutoff (vidiot-gt--scrape-cutoff scraped)))
      (lambda (videos)
        (seq-every-p (lambda (video) (vidiot-gt--added-before-p video cutoff))
                     videos)))))

(defun vidiot-gt--any-stop-function (&rest stops)
  "Return a page predicate true when any of STOPS is; nil when STOPS are all nil."
  (let ((active (delq nil stops)))
    (when active
      (lambda (videos)
        (seq-some (lambda (stop) (funcall stop videos)) active)))))

(defun vidiot-gt--row-duration-seconds (duration)
  "Return the seconds in DURATION, a table cell such as 1:02:03 or 15:19.
Return nil when DURATION is not a time (N/A)."
  (when (and duration (string-match-p "\\`[0-9]+\\(:[0-9]+\\)+\\'" duration))
    (seq-reduce (lambda (total part) (+ (* 60 total) (string-to-number part)))
                (split-string duration ":")
                0)))

(defun vidiot-gt--row-keep-p (row min-length since match &optional type)
  "Return non-nil when table ROW passes every active filter.
MIN-LENGTH, SINCE, MATCH and TYPE are the filters of
`vidiot-gt--video-keep-p', applied to the row's cells instead of to a
fetched video."
  (vidiot-gt--video-keep-p
   `((title . ,(cdr (assoc 'title row)))
     (type . ,(cdr (assoc 'type row)))
     (published . ,(cdr (assoc 'published row)))
     (duration . ,(let ((secs (vidiot-gt--row-duration-seconds
                               (cdr (assoc 'duration row)))))
                    (when secs (format "PT%dS" secs)))))
   min-length since match type))

(defun vidiot-gt--directive-regexp ()
  "Return the regexp matching a directive line; group 1 is its body."
  (concat "^[[:space:]]*" (regexp-quote vidiot-gt-directive)
          ":[[:space:]]+\\(.+\\)$"))

(defun vidiot-gt--directive-plan (full)
  "Return the update plan for the directive on the line at point.
Return nil when the line is not a directive; signal `user-error' when
it is malformed.  FULL asks for a full scrape even when the directive
has a `:scraped' time.  The plan is a plist of the directive's BODY,
URL, parameters, PLAYLIST-ID or HANDLE, whether the update is
INCREMENTAL, and the SCRAPE-TIME to record."
  (save-excursion
    (beginning-of-line)
    (when (looking-at (vidiot-gt--directive-regexp))
      (let* ((line (string-trim (match-string 1)))
             (parsed (vidiot-gt--parse-directive-args line))
             (url (car parsed))
             (_ (unless url
                  (user-error
                   "%s: unrecognized text %S; expected a URL optionally followed by %s"
                   vidiot-gt-directive
                   (cadr parsed)
                   (mapconcat (lambda (spec) (format ":%s=..." (car spec)))
                              vidiot-gt--param-specs " / "))))
             (params (cadr parsed))
             (offset (or (cdr (assq 'offset params)) 0))
             (newest (cdr (assq 'newest params)))
             (scraped (cdr (assq 'scraped params)))
             (_ (when (and newest (> offset 0))
                  (user-error
                   "%s: :offset counts from the oldest video and :newest from the newest; use one or the other"
                   vidiot-gt-directive)))
             ;; Try to extract playlist ID, or get it from channel handle
             (playlist-id (vidiot-gt--extract-playlist-id url))
             (handle (unless playlist-id
                       (vidiot-gt--extract-channel-handle url)))
             (channel-id (cdr (assq 'channel-id params))))
        (unless (or playlist-id handle)
          (error "Could not extract playlist ID or channel handle from: %s" url))
        (when (and playlist-id channel-id)
          (user-error "%s: :channel-id is for channel URLs; %s is a playlist"
                      vidiot-gt-directive url))
        (list :body line
              :url url
              :offset offset
              :newest newest
              :min-length (or (cdr (assq 'min-length params)) 0)
              :since (cdr (assq 'since params))
              :match (cdr (assq 'match params))
              :reverse (equal (cdr (assq 'reverse params)) "t")
              :type (cdr (assq 'type params))
              :format (let ((format (or (cdr (assq 'format params)) vidiot-gt-list-format)))
                        (vidiot-gt--format-fields format nil)
                        format)
              :scraped scraped
              :incremental (and scraped (not full))
              ;; Taken before fetching, so a video uploaded during the
              ;; fetch is still newer than the recorded time.
              :scrape-time (vidiot-gt--now)
              :playlist-id playlist-id
              :handle handle
              :channel-id channel-id)))))

(defun vidiot-gt--uploads-of-channel (channel-id)
  "Return the uploads playlist of CHANNEL-ID: its ID with UU for UC."
  (concat "UU" (substring channel-id 2)))

(defun vidiot-gt--channel-of-uploads (uploads-id)
  "Return the channel whose uploads playlist is UPLOADS-ID."
  (concat "UC" (substring uploads-id 2)))

(defun vidiot-gt--known-playlist-id (plan)
  "Return the playlist PLAN fetches when no lookup is needed, or nil.
That is its playlist URL's ID, or, for a channel URL with
`:channel-id', the playlist of the URL's tab on that channel; the
handle is then not looked up, nor checked against the ID."
  (or (plist-get plan :playlist-id)
      (when (plist-get plan :channel-id)
        (vidiot-gt--channel-tab-playlist-id
         (vidiot-gt--uploads-of-channel (plist-get plan :channel-id))
         (plist-get plan :url)))))

(defun vidiot-gt--plan-label (plan)
  "Return a short name, for messages, of the list that PLAN is for."
  (or (plist-get plan :handle)
      (concat "list=" (plist-get plan :playlist-id))))

(defun vidiot-gt--announce-fetch (plan playlist-id)
  "Say that PLAYLIST-ID is being fetched, with the filters of PLAN."
  (let* ((offset (plist-get plan :offset))
         (newest (plist-get plan :newest))
         (min-length (plist-get plan :min-length))
         (since (plist-get plan :since))
         (match (plist-get plan :match))
         (active (delq nil
                       (list (when (plist-get plan :incremental)
                               (format "since last scrape %s" (plist-get plan :scraped)))
                             (when (> offset 0)
                               (format "skipping first %d" offset))
                             (when newest (format "newest %d" newest))
                             (when (> min-length 0)
                               (format ">=%d minutes" min-length))
                             (when since (format "since %s" since))
                             (when match (format "matching %s" match))))))
    (if active
        (message "Fetching playlist %s (%s)..."
                 playlist-id (mapconcat #'identity active ", "))
      (message "Fetching playlist %s..." playlist-id))))

(defun vidiot-gt--directive-label-and-format ()
  "Return (LABEL . FORMAT) for the list or summary directive on this line.
LABEL names its table in messages; FORMAT is its `:format', or nil."
  (save-excursion
    (beginning-of-line)
    (cond
     ((looking-at (vidiot-gt--summary-regexp))
      (let ((parsed (vidiot-gt--parse-summary-args (match-string 1))))
        (cons "the summary" (cdr (assq 'format (cadr parsed))))))
     ((looking-at (vidiot-gt--directive-regexp))
      (let* ((parsed (vidiot-gt--parse-directive-args (string-trim (match-string 1))))
             (url (or (car parsed) "")))
        (cons (or (vidiot-gt--extract-channel-handle url)
                  (let ((id (vidiot-gt--extract-playlist-id url)))
                    (and id (concat "list=" id)))
                  "the list")
              (cdr (assq 'format (cadr parsed))))))
     (t (cons "the table" nil)))))

(defun vidiot-gt--check-has-heading (bounds label)
  "Signal `user-error' when the table at BOUNDS opens with a bare heading.
LABEL names the table.  A bare heading is a first line without a video
link and no separator under it:
headings need the separator line."
  (when bounds
    (let ((lines (split-string (buffer-substring-no-properties (car bounds) (cdr bounds))
                               "\n" t)))
      (when (and (not (vidiot-gt--separator-p (car lines)))
                 (not (string-match-p "\\[\\[" (car lines)))
                 (not (and (cdr lines) (vidiot-gt--separator-p (cadr lines)))))
        (user-error "vidiot-gt: %s: the table's first line is not a video, and there is no separator line under it; headings need one"
                    label)))))

(defun vidiot-gt--table-at-directive ()
  "Return (BOUNDS . ROWS) for the table of the directive on this line.
BOUNDS is the table's (START . END), or nil when it has none yet.  On
a summary line this is `vidiot-gt--summary-table-at-directive'."
  (if (save-excursion (beginning-of-line) (looking-at (vidiot-gt--summary-regexp)))
      (vidiot-gt--summary-table-at-directive)
    (vidiot-gt--list-table-at-directive)))

(defun vidiot-gt--list-table-at-directive ()
  "Return (BOUNDS . ROWS) for the table of the list directive on this line."
  (let ((bounds (save-excursion
                  (forward-line 1)
                  (vidiot-gt--find-table-after-point)))
        (label-format (vidiot-gt--directive-label-and-format)))
    (vidiot-gt--check-has-heading bounds (car label-format))
    (cons bounds
          (when bounds
            (vidiot-gt--parse-table (car bounds) (cdr bounds) nil nil
                                    (cdr label-format) (car label-format))))))

(defun vidiot-gt--summary-table-at-directive ()
  "Return (BOUNDS . ROWS) for the table of the summary on this line.
Like `vidiot-gt--table-at-directive', its rows read as summary rows."
  (let ((bounds (save-excursion
                  (forward-line 1)
                  (vidiot-gt--find-table-after-point))))
    (vidiot-gt--check-has-heading bounds "the summary")
    (cons bounds
          (when bounds
            (vidiot-gt--parse-table (car bounds) (cdr bounds)
                                    #'vidiot-gt--parse-summary-row t
                                    (cdr (vidiot-gt--directive-label-and-format))
                                    "the summary")))))

(defun vidiot-gt--fetch-options (plan playlist-id known-ids)
  "Return, as a plist, the predicates for fetching PLAYLIST-ID for PLAN.
KNOWN-IDS are the videos the table held when the update started;
they matter only for an incremental update.  The plist holds KEEP-P,
LIMIT, STOP-P and SKIP-P for `vidiot-gt--fetch-all-videos', and
NOT-NEW-P, which tells the videos that must not become new rows."
  (let* ((incremental (plist-get plan :incremental))
         (min-length (plist-get plan :min-length))
         (since (plist-get plan :since))
         (match (plist-get plan :match))
         (cutoff (when incremental
                   (vidiot-gt--scrape-cutoff (plist-get plan :scraped))))
         ;; On a refresh, a video is new unless the table has it or it
         ;; predates the last scrape: then it was left out before (by
         ;; `:newest' or a filter) and stays out.
         (not-new-p (lambda (video)
                      (and incremental
                           (or (member (cdr (assoc 'id video)) known-ids)
                               (vidiot-gt--added-before-p video cutoff))))))
    (list :keep-p (lambda (video)
                    (vidiot-gt--video-keep-p video min-length since match
                                             (plist-get plan :type)))
          :limit (plist-get plan :newest)
          :stop-p (vidiot-gt--any-stop-function
                   (vidiot-gt--stop-page-function playlist-id since)
                   (when incremental
                     (vidiot-gt--scrape-stop-function
                      playlist-id (plist-get plan :scraped))))
          ;; A duration is only worth a request for a video that can
          ;; still become a row: a new one, passing the filters that
          ;; need no duration.
          :skip-p (lambda (video)
                    (or (funcall not-new-p video)
                        (not (vidiot-gt--video-keep-p video 0 since match))))
          :not-new-p not-new-p)))

(defun vidiot-gt--final-rows (plan options old-rows fetched)
  "Return (ROWS SURVIVORS FRESH): the table after fetching FETCHED.
PLAN and OPTIONS are as for `vidiot-gt--fetch-options'; OLD-ROWS is
the table as it is now.  ROWS is the new table, SURVIVORS the rows
the filters select, FRESH the rows added for new videos."
  (let* ((offset (plist-get plan :offset))
         (newest (plist-get plan :newest))
         (keep-p (plist-get options :keep-p))
         (not-new-p (plist-get options :not-new-p))
         (total (car fetched))
         (all-videos (cdr fetched))
         ;; Absolute position of the first fetched video: pagination
         ;; may have stopped early, in which case what we hold is
         ;; the tail of the playlist, not the whole of it.
         (base (max 0 (- total (length all-videos))))
         ;; Pair each video with its absolute index BEFORE
         ;; filtering, so positional indices remain meaningful
         ;; when a filter drops middle rows.
         (indexed (seq-map-indexed
                   (lambda (v i) (cons (+ base i) v))
                   all-videos))
         ;; On a refresh, videos already in the table keep their
         ;; row; only the new ones are added.
         (fresh-rows (mapcar (lambda (pair)
                               (vidiot-gt--video-to-row (car pair) (cdr pair)))
                             (seq-filter (lambda (pair)
                                           (and (not (funcall not-new-p (cdr pair)))
                                                (funcall keep-p (cdr pair))))
                                         indexed)))
         ;; Today's index of every fetched video.  A playlist that
         ;; shrank (videos removed) gives lower indices than an earlier
         ;; update did, so rows fetched again take today's, or they
         ;; would sort above newer videos.
         (fetched-index (mapcar (lambda (pair)
                                  (cons (cdr (assoc 'id (cdr pair)))
                                        (number-to-string (car pair))))
                                indexed))
         (renumbered (mapcar (lambda (row)
                               (let ((now (cdr (assoc (cdr (assoc 'video-id row)) fetched-index))))
                                 (if now
                                     (vidiot-gt--with-source-cell row now)
                                   row)))
                             old-rows))
         (kept-rows (when (plist-get plan :incremental)
                      (seq-filter (lambda (row)
                                    (vidiot-gt--row-keep-p
                                     row
                                     (plist-get plan :min-length)
                                     (plist-get plan :since)
                                     (plist-get plan :match)
                                     (plist-get plan :type)))
                                  renumbered)))
         (candidates (seq-filter
                      (lambda (row)
                        (>= (vidiot-gt--row-index-value row) offset))
                      (vidiot-gt--sort-rows (append kept-rows fresh-rows))))
         ;; Rows run oldest-first, so the N newest are the tail.
         (survivors (if newest
                        (last candidates newest)
                      candidates)))
    (list (if old-rows
              (vidiot-gt--merge-rows old-rows survivors)
            survivors)
          survivors
          fresh-rows)))

(defun vidiot-gt--aligned-table (rows &optional summary format header)
  "Return ROWS as the text of an org table aligned by `org-table-align'.
The table has a header row; SUMMARY selects a summary's columns and
FORMAT, by default the option for that kind of table, sets them.
HEADER, when given, are the headings to write."
  (vidiot-gt--align-table-text
   (concat (vidiot-gt--generate-table-string rows summary format header) "\n")))

(defun vidiot-gt--align-table-text (text)
  "Return TEXT, an org table, aligned by `org-table-align', without properties."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert text)
    (goto-char (point-min))
    (when (org-at-table-p)
      (org-table-align))
    ;; The text only: Org's alignment puts display properties on the
    ;; table (Org 10), computed for this buffer, not the user's.
    (buffer-substring-no-properties (point-min) (point-max))))

(defun vidiot-gt--line-cells ()
  "Return the cells of the table line at point, as (TEXT START BAR).
TEXT is the cell's trimmed text, START where that text begins and BAR
where the cell's opening `|' is, in buffer order."
  (save-excursion
    (let* ((bol (line-beginning-position))
           (line (buffer-substring-no-properties bol (line-end-position)))
           (bars (cl-loop for i from 0 below (length line)
                          when (eq (aref line i) ?|) collect i)))
      (cl-loop for (a b) on bars while b
               collect (let* ((raw (substring line (1+ a) b))
                              (lead (- (length raw) (length (string-trim-left raw)))))
                         (list (string-trim raw) (+ bol a 1 lead) (+ bol a)))))))

(defun vidiot-gt--row-anchor (pos)
  "Return where POS is, as (ID OCCURRENCE CELL TEXT OFFSET), or nil.
That is when POS is on a table row with a video: ID is the video,
OCCURRENCE how many rows with it come before in the buffer, CELL the
number of the cell POS is in, TEXT that cell's text and OFFSET how far
POS is from the start of the text.  Rows can move and columns appear
when a table is rewritten; the anchor finds the same text on the same
row afterwards, or failing that the same cell."
  (save-excursion
    (goto-char pos)
    (let* ((bol (line-beginning-position))
           (row (vidiot-gt--parse-table-row
                 (buffer-substring-no-properties bol (line-end-position))))
           (id (and row (cdr (assoc 'video-id row)))))
      (when id
        (let* ((cells (vidiot-gt--line-cells))
               ;; The cell POS is in: the last one opening at or before it.
               (index (or (cl-position-if (lambda (c) (> (nth 2 c) pos)) cells)
                          (length cells)))
               (here (nth (1- index) cells)))
          (when here
            (list id
                  (how-many (vidiot-gt--row-regexp id) (point-min) bol)
                  index
                  (car here)
                  (- pos (nth 1 here)))))))))

(defun vidiot-gt--row-regexp (id)
  "Return the regexp matching a table row whose link is to video ID."
  (format "^[[:space:]]*|.*v=%s\\]" (regexp-quote id)))

(defun vidiot-gt--anchor-position (anchor)
  "Return the position ANCHOR (see `vidiot-gt--row-anchor') now denotes, or nil."
  (pcase-let ((`(,id ,occurrence ,index ,text ,offset) anchor))
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward (vidiot-gt--row-regexp id) nil t (1+ occurrence))
        (beginning-of-line)
        (let* ((cells (vidiot-gt--line-cells))
               ;; The same text, when it says which cell (empty cells do not).
               (same (and (not (string-empty-p text))
                          (seq-find (lambda (c) (equal (car c) text)) cells)))
               (cell (or same (nth (1- index) cells))))
          (when cell
            (+ (nth 1 cell)
               (max 0 (min offset (if same (length text) (length (car cell))))))))))))

(defmacro vidiot-gt--keeping-point-on-rows (&rest body)
  "Run BODY, then put point back on the table row and cell it was on.
The same holds for every window showing the buffer.  A row whose
video is gone leaves point where BODY put it."
  (declare (indent 0) (debug t))
  (let ((anchors (make-symbol "anchors")))
    `(let ((,anchors (cons (cons nil (vidiot-gt--row-anchor (point)))
                           (mapcar (lambda (w) (cons w (vidiot-gt--row-anchor (window-point w))))
                                   (get-buffer-window-list nil nil t)))))
       (prog1 (progn ,@body)
         (mapc (lambda (pair)
                 (let ((pos (and (cdr pair) (vidiot-gt--anchor-position (cdr pair)))))
                   (when pos
                     (if (car pair)
                         (set-window-point (car pair) pos)
                       (goto-char pos)))))
               ,anchors)))))

(defun vidiot-gt--replace-table (bounds text)
  "Make TEXT the table of the directive on this line.
BOUNDS is where the table is now, nil when it has none.  The text is
replaced by difference, so point and markers stay on the text they
were on."
  (cond
   (bounds
    (let ((source (generate-new-buffer " *vidiot-gt-table*" t)))
      (unwind-protect
          (progn
            (with-current-buffer source (insert text))
            ;; A function as the source works with both the
            ;; Emacs 30 and the Emacs 31 signature.
            (replace-region-contents (car bounds) (cdr bounds)
                                     (lambda () source) 1.0))
        (kill-buffer source))))
   ((not (string-empty-p text))
    (save-excursion
      (end-of-line)
      (if (eobp)
          (insert "\n")
        (forward-line 1))
      (insert text)))))

(defun vidiot-gt--in-display-order (rows reverse)
  "Return ROWS ordered by index, in the order of a list table.
Newest (highest index) first, or oldest first when REVERSE is non-nil.
Rows with the same index keep their order."
  (sort (copy-sequence rows)
        (lambda (a b)
          (if reverse
              (< (vidiot-gt--row-index-value a) (vidiot-gt--row-index-value b))
            (> (vidiot-gt--row-index-value a) (vidiot-gt--row-index-value b))))))

(defun vidiot-gt--write-update (plan bounds rows)
  "Write ROWS as the table of the directive on this line, for PLAN.
BOUNDS is where the table is now, nil when it has none; see
`vidiot-gt--replace-table'.  The directive records PLAN's scrape
time.  The whole write is one undo step."
  (let ((table (vidiot-gt--aligned-table
                (vidiot-gt--in-display-order rows (plist-get plan :reverse))
                nil (plist-get plan :format) (vidiot-gt--kept-header bounds))))
    (with-undo-amalgamate
      (vidiot-gt--replace-table bounds table)
      ;; Record the scrape only now that the table is written.
      (save-excursion
        (beginning-of-line)
        (when (looking-at (vidiot-gt--directive-regexp))
          ;; Build the new body before matching again: building it
          ;; runs string functions that change the match data.
          (let ((body (vidiot-gt--directive-with-scraped
                       (let ((learned (plist-get plan :learned-channel-id)))
                         (if learned
                             (vidiot-gt--directive-with-param
                              (string-trim (match-string 1)) "channel-id" learned)
                           (string-trim (match-string 1))))
                       (plist-get plan :scrape-time))))
            (looking-at (vidiot-gt--directive-regexp))
            (replace-match body t t nil 1)))))))

(defun vidiot-gt--update-at-point (&optional full)
  "Update YouTube playlist table at current directive line.
Return t on success; return nil when point is not on a directive.
Signal `user-error' when the directive is malformed.

When the directive carries a `:scraped' time and FULL is nil, only
what is newer than that time is fetched: existing rows are kept, new
videos are added, and the filters apply to the combined table.
Otherwise (no scrape time yet, or FULL) the whole playlist is fetched
and rows it no longer has are dropped unless annotated.  After a
successful update the directive records the time it was scraped.

This fetches synchronously; see `vidiot-gt--start-update' for the
background version."
  (save-excursion
    (beginning-of-line)
    (let* ((plan (vidiot-gt--directive-plan full))
           ;; Every question comes now, before anything is fetched.
           (vidiot-gt--answers
            (if plan
                (vidiot-gt--gather-answers #'vidiot-gt--table-at-directive vidiot-gt--answers)
              vidiot-gt--answers)))
      (when plan
        (let* ((table (vidiot-gt--table-at-directive))
               (_ (vidiot-gt--check-note-columns (cdr table) (vidiot-gt--plan-label plan)
                                                 (vidiot-gt--table-fields nil (plist-get plan :format))))
               (uploads (unless (vidiot-gt--known-playlist-id plan)
                          (message "Fetching channel info for %s..." (plist-get plan :handle))
                          (vidiot-gt--fetch-uploads-playlist-id (plist-get plan :handle))))
               (plan (if uploads
                         (append (list :learned-channel-id
                                       (vidiot-gt--channel-of-uploads uploads))
                                 plan)
                       plan))
               (playlist-id
                (or (vidiot-gt--known-playlist-id plan)
                    (vidiot-gt--channel-tab-playlist-id uploads (plist-get plan :url))))
               (_ (vidiot-gt--announce-fetch plan playlist-id))
               (options (vidiot-gt--fetch-options
                         plan playlist-id
                         (mapcar (lambda (row) (cdr (assoc 'video-id row)))
                                 (cdr table))))
               (fetched (vidiot-gt--fetch-all-videos
                         playlist-id
                         (plist-get options :keep-p)
                         (plist-get options :limit)
                         (plist-get options :stop-p)
                         (plist-get options :skip-p)))
               (result (vidiot-gt--final-rows plan options (cdr table) fetched)))
          (vidiot-gt--write-update plan (car table) (car result))
          (message "Updated playlist with %d videos (%d new)"
                   (length (nth 1 result)) (length (nth 2 result)))
          t)))))

;;; Background updates
;;
;; Each update running in the background is an overlay on its
;; directive line.  The overlay holds the update's state -- `queued',
;; `running', `done' or `failed' -- with its plan, its batch (the
;; `vidiot-gt-update-all' run it belongs to, if any) and its open
;; request, and shows that the list is updating.  The fetch passes its
;; own state from callback to callback.

(defun vidiot-gt--async-p ()
  "Return non-nil when the update commands should fetch in the background.
Batch Emacs always fetches synchronously, so scripts finish their work."
  (and vidiot-gt-async (not noninteractive)))

(defun vidiot-gt--jobs (&optional buffer)
  "Return the background update overlays of BUFFER (default: current)."
  (with-current-buffer (or buffer (current-buffer))
    (seq-filter (lambda (ov) (overlay-get ov 'vidiot-gt-job))
                (overlays-in (point-min) (point-max)))))

(defun vidiot-gt--job-active-p (ov)
  "Return non-nil when job OV is queued, running or waiting.
A waiting job is a summary to rebuild once its batch's lists are done."
  (memq (overlay-get ov 'vidiot-gt-state) '(queued running waiting)))

(defun vidiot-gt--job-live-p (ov)
  "Return non-nil when job OV has not been cancelled or lost its buffer."
  (and (overlay-buffer ov) (vidiot-gt--job-active-p ov)))

(defun vidiot-gt--start-update (full &optional batch)
  "Create the background update of the directive on this line, and return it.
FULL is as for `vidiot-gt--update-at-point'.  With BATCH the update is
queued to run as part of that batch; otherwise it starts at once.
Signal `user-error' when the directive is malformed or already updating."
  (let* ((found (vidiot-gt--directive-plan full))
         (_ (unless found
              (user-error "Point is not on a %s directive" vidiot-gt-directive)))
         (_ (when (seq-some #'vidiot-gt--job-active-p
                            (seq-filter (lambda (ov) (overlay-get ov 'vidiot-gt-job))
                                        (overlays-in (line-beginning-position)
                                                     (line-end-position))))
              (user-error "vidiot-gt: %s is already updating" (vidiot-gt--plan-label found))))
         ;; Every question comes now, before the work; the answers go
         ;; with the job, so reading the table again later asks nothing.
         (plan (append (list :answers
                             (vidiot-gt--gather-answers
                              (lambda ()
                                (vidiot-gt--check-note-columns
                                 (cdr (vidiot-gt--table-at-directive))
                                 (vidiot-gt--plan-label found)
                                 (vidiot-gt--table-fields nil (plist-get found :format))))
                              vidiot-gt--answers))
                       found)))
    (vidiot-gt--require-api-key)
    ;; Front-advance: text typed at the start of the line goes before
    ;; the overlay, which stays on the directive.
    (let ((ov (make-overlay (line-beginning-position) (line-end-position) nil t nil)))
      (overlay-put ov 'vidiot-gt-job t)
      (overlay-put ov 'vidiot-gt-plan plan)
      (overlay-put ov 'vidiot-gt-batch batch)
      (overlay-put ov 'vidiot-gt-state 'queued)
      (overlay-put ov 'after-string
                   (propertize "  [vidiot-gt: updating...]" 'face 'shadow))
      (unless batch
        (vidiot-gt--run-job ov))
      ov)))

(defun vidiot-gt--job-request (ov url callback)
  "Request URL for job OV, and call CALLBACK with the response.
Nothing happens once OV is cancelled.  A failed request, or an error
in CALLBACK, ends the job as failed."
  (when (vidiot-gt--job-live-p ov)
    (overlay-put
     ov 'vidiot-gt-request
     (vidiot-gt--fetch-json-async
      url
      (lambda (response)
        (when (vidiot-gt--job-live-p ov)
          (condition-case err
              (funcall callback response)
            (error (vidiot-gt--job-finish ov (error-message-string err))))))
      (lambda (message)
        (when (vidiot-gt--job-live-p ov)
          (vidiot-gt--job-finish ov message)))))))

(defun vidiot-gt--run-job (ov)
  "Start the queued background update OV."
  (when (eq (overlay-get ov 'vidiot-gt-state) 'queued)
    (overlay-put ov 'vidiot-gt-state 'running)
    (let* ((plan (overlay-get ov 'vidiot-gt-plan))
           (request (lambda (url callback)
                      (vidiot-gt--job-request ov url callback)))
           (fetch
            (lambda (playlist-id &optional learned)
              (vidiot-gt--announce-fetch plan playlist-id)
              (let ((options
                     (vidiot-gt--fetch-options
                      plan playlist-id
                      (with-current-buffer (overlay-buffer ov)
                        (save-excursion
                          (goto-char (overlay-start ov))
                          (beginning-of-line)
                          (let ((vidiot-gt--answers (plist-get plan :answers)))
                            (mapcar (lambda (row) (cdr (assoc 'video-id row)))
                                    (cdr (vidiot-gt--table-at-directive)))))))))
                (vidiot-gt--fetch-all-videos-async
                 playlist-id request
                 (lambda (fetched)
                   (vidiot-gt--job-write ov (append (list :learned-channel-id learned)
                                                    options)
                                         fetched))
                 (plist-get options :keep-p)
                 (plist-get options :limit)
                 (plist-get options :stop-p)
                 (plist-get options :skip-p))))))
      (condition-case err
          (if (vidiot-gt--known-playlist-id plan)
              (funcall fetch (vidiot-gt--known-playlist-id plan))
            (funcall request
                     (vidiot-gt--uploads-url (plist-get plan :handle))
                     (lambda (response)
                       (let ((uploads (vidiot-gt--uploads-from-response
                                       response (plist-get plan :handle))))
                         (funcall fetch
                                  (vidiot-gt--channel-tab-playlist-id
                                   uploads (plist-get plan :url))
                                  (vidiot-gt--channel-of-uploads uploads))))))
        (error (vidiot-gt--job-finish ov (error-message-string err)))))))

(defun vidiot-gt--job-write (ov options fetched)
  "Write the FETCHED videos of job OV, fetched with OPTIONS, and finish it.
The table is written only when OV's directive still reads as it did
when the update started; it is read again now, so notes typed during
the update are kept."
  (with-current-buffer (overlay-buffer ov)
    (vidiot-gt--keeping-point-on-rows
     (save-excursion
      (goto-char (overlay-start ov))
      (beginning-of-line)
      (let* ((plan (overlay-get ov 'vidiot-gt-plan))
             (vidiot-gt--answers (plist-get plan :answers)))
        (if (and (looking-at (vidiot-gt--directive-regexp))
                 (equal (string-trim (match-string 1)) (plist-get plan :body)))
            (let* ((table (vidiot-gt--table-at-directive))
                   (_ (vidiot-gt--check-note-columns (cdr table) (vidiot-gt--plan-label plan)
                                                     (vidiot-gt--table-fields nil (plist-get plan :format))))
                   (result (vidiot-gt--final-rows plan options (cdr table) fetched)))
              (vidiot-gt--write-update
               (append (list :learned-channel-id (plist-get options :learned-channel-id))
                       plan)
               (car table) (car result))
              (vidiot-gt--job-finish ov nil
                                     (format "%d videos, %d new"
                                             (length (nth 1 result))
                                             (length (nth 2 result)))))
          (vidiot-gt--job-finish
           ov "the directive changed during the update, so it was not written")))))))

(defun vidiot-gt--job-finish (ov error &optional detail)
  "End job OV, a success when ERROR is nil and otherwise failed with ERROR.
DETAIL describes a success.  A job of a batch stays, marked, until
the whole batch is done; see `vidiot-gt--batch-advance'."
  (let ((batch (overlay-get ov 'vidiot-gt-batch))
        (buffer (overlay-buffer ov))
        (label (vidiot-gt--plan-label (overlay-get ov 'vidiot-gt-plan))))
    (if (null batch)
        (progn
          (delete-overlay ov)
          (if error
              (message "vidiot-gt: %s failed: %s" label error)
            (message "vidiot-gt: updated %s (%s)" label detail)))
      (overlay-put ov 'vidiot-gt-state (if error 'failed 'done))
      (overlay-put ov 'vidiot-gt-error error)
      (overlay-put ov 'after-string nil)
      (vidiot-gt--batch-advance buffer batch))))

(defun vidiot-gt--batch-advance (buffer batch)
  "Run the queued jobs of BATCH in BUFFER, up to `vidiot-gt-max-parallel'.
When none is left to run, rebuild the batch's waiting summaries, report
the batch and remove its overlays."
  (let* ((all (seq-filter (lambda (ov) (eq (overlay-get ov 'vidiot-gt-batch) batch))
                          (vidiot-gt--jobs buffer)))
         (summaries (seq-filter (lambda (ov) (overlay-get ov 'vidiot-gt-summary)) all))
         (jobs (seq-remove (lambda (ov) (overlay-get ov 'vidiot-gt-summary)) all))
         (state-p (lambda (state) (lambda (ov) (eq (overlay-get ov 'vidiot-gt-state) state))))
         (running (seq-count (funcall state-p 'running) jobs))
         (queued (seq-filter (funcall state-p 'queued) jobs))
         (failed (seq-filter (funcall state-p 'failed) jobs)))
    (if (or queued (> running 0))
        (progn
          (message "vidiot-gt: %d of %d lists done"
                   (- (length jobs) running (length queued)) (length jobs))
          (mapc #'vidiot-gt--run-job
                (seq-take queued (max 0 (- vidiot-gt-max-parallel running)))))
      (let ((rebuilt (seq-count #'vidiot-gt--rebuild-waiting-summary summaries)))
        (mapc #'delete-overlay all)
        (message "vidiot-gt: updated %d of %d lists%s%s"
               (- (length jobs) (length failed))
               (length jobs)
               (if (> rebuilt 0)
                   (format ", rebuilt %d summar%s" rebuilt (if (= rebuilt 1) "y" "ies"))
                 "")
               (if failed
                   (concat "; failed: "
                           (mapconcat (lambda (ov)
                                        (format "%s: %s"
                                                (vidiot-gt--plan-label
                                                 (overlay-get ov 'vidiot-gt-plan))
                                                (overlay-get ov 'vidiot-gt-error)))
                                      failed "; "))
                 ""))))))

;;;###autoload
(defun vidiot-gt-cancel ()
  "Cancel every background update in the current buffer.
Their open requests are abandoned and nothing more is written; tables
already written stay as they are."
  (interactive)
  (let ((jobs (seq-filter #'vidiot-gt--job-active-p (vidiot-gt--jobs))))
    (mapc (lambda (ov)
            (let ((request (overlay-get ov 'vidiot-gt-request)))
              (when (buffer-live-p request)
                (when (get-buffer-process request)
                  (delete-process (get-buffer-process request)))
                (kill-buffer request))))
          jobs)
    (mapc #'delete-overlay (vidiot-gt--jobs))
    (message "vidiot-gt: cancelled %d update%s"
             (length jobs) (if (= (length jobs) 1) "" "s"))))

(defun vidiot-gt--update-directive (full)
  "Update the directive on this line, in the background when enabled.
FULL is as for `vidiot-gt--update-at-point'; on a summary it means to
refresh the summary's lists first."
  (cond
   ((looking-at (vidiot-gt--summary-regexp))
    (vidiot-gt--update-summary full))
   ((looking-at (vidiot-gt--subscriptions-regexp))
    (vidiot-gt--update-subscriptions full))
   ((vidiot-gt--async-p)
    (vidiot-gt--start-update full))
   (t
    (unless (vidiot-gt--update-at-point full)
      (user-error "Failed to update playlist at point")))))

(defun vidiot-gt--any-directive-pattern ()
  "Return the regexp matching the start of a list or a summary directive."
  (concat "^[[:space:]]*\\(?:" (regexp-quote vidiot-gt-directive)
          "\\|" (regexp-quote vidiot-gt-summary-directive)
          "\\|" (regexp-quote vidiot-gt-subscriptions-directive) "\\):"))

;;;###autoload
(defun vidiot-gt-update-at-point (&optional full)
  "Update the single YouTube playlist table associated with point.
The directive must be reachable without stepping across unrelated
content.  Two shapes are recognized:

  1. Point is on a `vidiot-gt-directive' line -- update that table.
  2. Point is inside an org table whose line immediately above (the
     line at position (1- (org-table-begin))) is a `vidiot-gt-directive'
     line -- update that table.

Any other position, or a table whose immediate predecessor line is
not a directive, signals a `user-error'.

Only what is newer than the directive's last scrape is fetched; with
a prefix argument FULL, the whole playlist is scraped again.  When
`vidiot-gt-async' is non-nil the fetch runs in the background and the
table is written when it is done; `vidiot-gt-cancel' stops it.

On a summary (`vidiot-gt-summary-directive') the summary is rebuilt
from its lists; with FULL its lists are refreshed first."
  (interactive "P")
  (vidiot-gt--keeping-point-on-rows
    (vidiot-gt--update-at-point-command full)))

(defun vidiot-gt--update-at-point-command (full)
  "Do the work of `vidiot-gt-update-at-point' with FULL."
  (let ((pattern (vidiot-gt--any-directive-pattern)))
    (save-excursion
      (beginning-of-line)
      (cond
       ((looking-at pattern)
        (vidiot-gt--update-directive full))
       ((org-at-table-p)
        (goto-char (org-table-begin))
        (forward-line -1)
        (beginning-of-line)
        (unless (looking-at pattern)
          (user-error "Table is not immediately preceded by a %s directive"
                      vidiot-gt-directive))
        (vidiot-gt--update-directive full))
       (t
        (user-error "Point is neither on a %s directive nor in its table"
                    vidiot-gt-directive))))))

;;;###autoload
(defun vidiot-gt-ctrl-c-ctrl-c ()
  "Update the directive at point; a function for `org-ctrl-c-ctrl-c-hook'.
When point is on a `vidiot-gt-directive' line, run
`vidiot-gt-update-at-point' and return non-nil, which ends the
\\[org-ctrl-c-ctrl-c] dispatch.  Anywhere else return nil so Org
handles the key as usual; in particular, in a table below a directive
\\[org-ctrl-c-ctrl-c] still realigns the table rather than fetching.
With a prefix argument, the whole playlist is scraped again.

To enable:

  (add-hook \\='org-ctrl-c-ctrl-c-hook #\\='vidiot-gt-ctrl-c-ctrl-c)"
  (when (save-excursion
          (beginning-of-line)
          (looking-at (vidiot-gt--any-directive-pattern)))
    (vidiot-gt-update-at-point current-prefix-arg)
    t))

;;;###autoload
(defun vidiot-gt-update-all (&optional full)
  "Update all YouTube playlist tables in the current buffer.
Scans for directives matching `vidiot-gt-directive' and updates their
tables, each since its last scrape; with a prefix argument FULL, every
playlist is scraped again in full.  In the background (see
`vidiot-gt-async'), at most `vidiot-gt-max-parallel' lists update at
once, and one message reports them all at the end.

The buffer's summaries first copy their notes to the lists, and are
rebuilt once every list is updated."
  (interactive "P")
  (vidiot-gt--keeping-point-on-rows
    (let ((summaries
           ;; Each summary's questions are asked now, before any work,
           ;; and its notes go to its lists before they are updated.
           ;; Answers given for one summary hold for the next.
           (save-excursion
             (cdr (seq-reduce
                   (lambda (acc pos)
                     (goto-char pos)
                     (let* ((vidiot-gt--answers (if (eq vidiot-gt--answers 'all)
                                                    'all
                                                  (append (car acc) vidiot-gt--answers)))
                            (answers (vidiot-gt--summary-answers)))
                       (let ((vidiot-gt--answers answers))
                         (vidiot-gt--summary-push-notes))
                       (cons answers (append (cdr acc) (list (cons pos answers))))))
                   (vidiot-gt--directive-positions
                    (vidiot-gt--summary-regexp) (point-min) (point-max))
                   (cons nil nil))))))
      ;; What the summaries were told also holds for the lists, so no
      ;; question is asked twice in one command.
      (let ((vidiot-gt--answers
             (if (eq vidiot-gt--answers 'all)
                 'all
               (delete-dups (apply #'append vidiot-gt--answers
                                   (mapcar #'cdr summaries))))))
        (vidiot-gt--update-lists (point-min) (point-max) full summaries)))))

(defun vidiot-gt--update-lists (beg end full summaries)
  "Update the lists between BEG and END, then rebuild SUMMARIES.
FULL is as for `vidiot-gt--update-at-point'.  SUMMARIES are (POSITION
. ANSWERS) for summary directive lines, rebuilt with their answers
once the lists are done; in the background they wait for the batch."
  (let ((pattern (concat "^[[:space:]]*"
                         (regexp-quote vidiot-gt-directive)
                         ":")))
    (if (vidiot-gt--async-p)
        (let ((batch (make-symbol "vidiot-gt-batch"))
              (end-marker (copy-marker end)))
          (save-excursion
            (goto-char beg)
            (while (re-search-forward pattern end-marker t)
              (beginning-of-line)
              (condition-case err
                  (vidiot-gt--start-update full batch)
                (user-error (message "%s" (error-message-string err))))
              (forward-line 1))
            (mapc (lambda (summary)
                    (goto-char (car summary))
                    (vidiot-gt--wait-summary batch (cdr summary)))
                  summaries))
          (set-marker end-marker nil)
          (vidiot-gt--batch-advance (current-buffer) batch))
      (let ((markers (mapcar (lambda (summary)
                               (cons (copy-marker (car summary)) (cdr summary)))
                             summaries))
            (end-marker (copy-marker end)))
        (save-excursion
          (goto-char beg)
          (let ((count 0))
            (while (re-search-forward pattern end-marker t)
              (beginning-of-line)
              (condition-case err
                  (when (vidiot-gt--update-at-point full)
                    (setq count (1+ count)))
                ;; A refused list (malformed, too many note columns) is
                ;; reported; the other lists still update.
                (user-error (message "%s" (error-message-string err))))
              ;; Move past this directive to avoid re-processing
              (forward-line 1))
            (mapc (lambda (marker)
                    (goto-char (car marker))
                    (let ((vidiot-gt--answers (cdr marker)))
                      (vidiot-gt--rebuild-summary)))
                  markers)
            (mapc (lambda (marker) (set-marker marker nil))
                  (cons end-marker (mapcar #'car markers)))
            (message "Updated %d playlist%s%s" count (if (= count 1) "" "s")
                     (if markers
                         (format ", rebuilt %d summar%s" (length markers)
                                 (if (= (length markers) 1) "y" "ies"))
                       ""))))))))

;;; Summaries
;;
;; A summary is a directive whose table copies rows from the list
;; tables in its scope (the buffer, or its org subtree), newest first,
;; each row's first cell a `vidiot-gt:' link back to its list.  Notes
;; written in the summary are copied to the list row when that row has
;; none; a note that cannot be copied keeps its summary row, marked
;; with `vidiot-gt--warning-mark'.

(defconst vidiot-gt--warning-mark "⚠"
  "What starts the first cell of a summary row whose notes are not in a list.")

(defun vidiot-gt--summary-regexp ()
  "Return the regexp matching a summary line; group 1 is its body."
  (concat "^[[:space:]]*" (regexp-quote vidiot-gt-summary-directive) ":\\(.*\\)$"))

(defun vidiot-gt--directive-positions (regexp beg end)
  "Return the start of each line matching REGEXP between BEG and END."
  (save-excursion
    (goto-char beg)
    (cl-loop while (re-search-forward regexp end t)
             collect (line-beginning-position)
             do (forward-line 1))))

(defun vidiot-gt--summary-plan ()
  "Return the parameters of the summary on this line, as an alist.
Signal `user-error' when the line holds anything else."
  (save-excursion
    (beginning-of-line)
    (unless (looking-at (vidiot-gt--summary-regexp))
      (user-error "Point is not on a %s line" vidiot-gt-summary-directive))
    (let ((parsed (vidiot-gt--parse-summary-args (match-string 1))))
      (unless (car parsed)
        (user-error "%s: unrecognized text %S; expected %s"
                    vidiot-gt-summary-directive (cadr parsed)
                    (mapconcat (lambda (spec) (format ":%s=..." (car spec)))
                               vidiot-gt--summary-param-specs " / ")))
      (vidiot-gt--table-fields t (cdr (assq 'format (cadr parsed))))
      (when (and (assq 'show (cadr parsed)) (assq 'hide (cadr parsed)))
        (user-error "%s: give :show or :hide, not both" vidiot-gt-summary-directive))
      (cadr parsed))))

(defun vidiot-gt--summary-scope (params)
  "Return (BEG . END), the part of the buffer read by a summary with PARAMS.
That is the org subtree of the heading the summary is under, for
`:scope=subtree' when there is one, and the whole buffer otherwise."
  (if (and (eq (cdr (assq 'scope params)) 'subtree)
           (not (org-before-first-heading-p)))
      (save-excursion
        (org-back-to-heading t)
        (cons (point) (progn (org-end-of-subtree t t) (point))))
    (cons (point-min) (point-max))))

(defun vidiot-gt--source-label (params)
  "Return the name of the list at point, with directive PARAMS, in summaries.
It is the list's `:name', or the heading it is under, or its channel
or playlist."
  (replace-regexp-in-string
   "[][|]" " "
   (or (cdr (assq 'name params))
       (save-excursion
         (unless (org-before-first-heading-p)
           (org-back-to-heading t)
           (substring-no-properties (org-get-heading t t t t))))
       (let ((url (car (vidiot-gt--parse-directive-args
                        (save-excursion
                          (looking-at (vidiot-gt--directive-regexp))
                          (match-string 1))))))
         (or (vidiot-gt--extract-channel-handle url)
             (concat "list=" (vidiot-gt--extract-playlist-id url)))))))

(defun vidiot-gt--summary-sources (scope)
  "Return the lists in SCOPE, a (BEG . END), in buffer order.
Each is a plist of its LABEL, the START of its directive line, its
table BOUNDS and its ROWS.  Malformed directives are skipped."
  (delq nil
        (mapcar (lambda (pos)
                  (save-excursion
                    (goto-char pos)
                    (looking-at (vidiot-gt--directive-regexp))
                    (let ((parsed (vidiot-gt--parse-directive-args
                                   (string-trim (match-string 1)))))
                      (when (car parsed)
                        (let ((table (vidiot-gt--table-at-directive)))
                          (list :label (vidiot-gt--source-label (cadr parsed))
                                :keyword (or (cdr (assq 'keyword (cadr parsed))) "")
                                :format (cdr (assq 'format (cadr parsed)))
                                :start pos
                                :bounds (car table)
                                :rows (cdr table)))))))
                (vidiot-gt--directive-positions
                 (vidiot-gt--directive-regexp) (car scope) (cdr scope)))))

(defun vidiot-gt--row-notes (row)
  "Return the status of ROW followed by its notes, padded to the user columns.
The status travels between a summary and its lists as the notes do."
  (cons (or (cdr (assoc 'status row)) "")
        (vidiot-gt--pad-notes (cdr (assoc 'notes row)))))

(defun vidiot-gt--with-notes (row marks)
  "Return ROW with its status and notes replaced.
The new ones come from the list MARKS, a status followed by the notes,
as `vidiot-gt--row-notes' returns them."
  (mapcar (lambda (cell)
            (pcase (car cell)
              ('status (cons 'status (car marks)))
              ('notes (cons 'notes (cdr marks)))
              (_ (cons (car cell) (cdr cell)))))
          row))

(defun vidiot-gt--with-source-cell (row cell)
  "Return ROW with CELL as its first cell."
  (mapcar (lambda (c)
            (if (eq (car c) 'index)
                (cons 'index cell)
              (cons (car c) (cdr c))))
          row))

(defun vidiot-gt--summary-row-of (row source)
  "Return list ROW as a row of a summary: linked to SOURCE, with its keyword."
  (append (vidiot-gt--with-source-cell
           row (vidiot-gt--source-link (cdr (assoc 'video-id row))
                                       (plist-get source :label)))
          (list (cons 'keyword (plist-get source :keyword)))))

(defun vidiot-gt--source-row (id sources)
  "Return (SOURCE . ROW), the first row of SOURCES with video ID, or nil."
  (seq-some (lambda (source)
              (let ((row (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) id))
                                   (plist-get source :rows))))
                (when row (cons source row))))
            sources))

(defun vidiot-gt--note-status (row sources)
  "Return how the notes of summary ROW stand against its list in SOURCES.
`copy' when the list row has no notes, `same' when it has the same,
`conflict' when it has others, `orphan' when no list has the video."
  (let ((found (vidiot-gt--source-row (cdr (assoc 'video-id row)) sources)))
    (cond
     ((null found) 'orphan)
     ((equal (vidiot-gt--row-notes (cdr found)) (vidiot-gt--row-notes row)) 'same)
     ((not (vidiot-gt--row-annotated-p (cdr found))) 'copy)
     (t 'conflict))))

(defun vidiot-gt--summary-push-notes ()
  "Copy the notes of the summary on this line to lists with none.
Return the summary's annotated rows paired with their status (see
`vidiot-gt--note-status'), as it was before copying."
  (save-excursion
    (beginning-of-line)
    (let* ((params (vidiot-gt--summary-plan))
           (scope (vidiot-gt--summary-scope params))
           (sources (vidiot-gt--summary-sources scope))
           (own (cdr (vidiot-gt--summary-table-at-directive)))
           (_ (vidiot-gt--check-summary-note-columns own sources))
           (noted (seq-filter #'vidiot-gt--row-annotated-p own))
           (statuses (mapcar (lambda (row) (cons row (vidiot-gt--note-status row sources)))
                             noted))
           (copies (mapcar (lambda (pair)
                             (cons (cdr (assoc 'video-id (car pair)))
                                   (vidiot-gt--row-notes (car pair))))
                           (seq-filter (lambda (pair) (eq (cdr pair) 'copy)) statuses))))
      ;; Write the lists from the last up, so earlier positions hold.
      (mapc (lambda (source)
              (let ((rows (plist-get source :rows)))
                (when (seq-some (lambda (r) (assoc (cdr (assoc 'video-id r)) copies)) rows)
                  (goto-char (plist-get source :start))
                  (vidiot-gt--replace-table
                   (plist-get source :bounds)
                   (vidiot-gt--aligned-table
                    (mapcar (lambda (r)
                              (let ((copy (assoc (cdr (assoc 'video-id r)) copies)))
                                (if copy (vidiot-gt--with-notes r (cdr copy)) r)))
                            rows)
                    nil (plist-get source :format)
                    (vidiot-gt--kept-header (plist-get source :bounds)))))))
            (reverse sources))
      statuses)))

(defun vidiot-gt--check-summary-note-columns (rows sources)
  "Signal `user-error' unless summary ROWS and SOURCES fit the note columns.
A summary copies its lists' rows and writes notes into them, so one
list with more note columns than `vidiot-gt-user-column-names' stops the
summary before anything is written."
  (vidiot-gt--check-note-columns rows "the summary")
  (mapc (lambda (source)
          (vidiot-gt--check-note-columns (plist-get source :rows)
                                         (plist-get source :label)
                                         (vidiot-gt--table-fields nil (plist-get source :format))))
        sources))

(defun vidiot-gt--row-date-key (row)
  "Return the key of ROW for sorting by date, with unknown dates last."
  (let ((date (cdr (assoc 'published row))))
    (if (and date (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" date))
        date
      "")))

(defun vidiot-gt--newest-first (rows)
  "Return ROWS sorted by date, newest first; same-date rows keep their order."
  (sort (copy-sequence rows)
        (lambda (a b) (string< (vidiot-gt--row-date-key b) (vidiot-gt--row-date-key a)))))

(defun vidiot-gt--status-filter (rows params)
  "Filter ROWS by status, for a summary with PARAMS.
`:show' keeps only the rows whose status is one of its codes;
`:hide' leaves out those whose status is one of its codes.  A summary
has one or the other (see `vidiot-gt--summary-plan').  A status with
no code (blank, or other text) is never shown by `:show' and never
hidden by `:hide'."
  (let ((code (lambda (row)
                (let ((status (downcase (string-trim (or (cdr (assoc 'status row)) "")))))
                  (and (vidiot-gt--status-code status) status))))
        (show (cdr (assq 'show params)))
        (hide (cdr (assq 'hide params))))
    (seq-filter (lambda (row)
                  (let ((c (funcall code row)))
                    (and (or (null show) (and c (seq-contains-p show (aref c 0))))
                         (not (and hide c (seq-contains-p hide (aref c 0)))))))
                rows)))

(defun vidiot-gt--source-link (id label)
  "Return the first cell of a summary row for video ID from list LABEL."
  (format "[[vidiot-gt:%s][%s]]" id label))

(defun vidiot-gt--summary-rows (params sources statuses)
  "Return the rows of a summary with PARAMS over SOURCES.
STATUSES are the summary's annotated rows with their note status, as
`vidiot-gt--summary-push-notes' returns them: rows whose notes are not
in a list (`conflict', `orphan') are kept, marked."
  (let* ((copies (cdr (seq-reduce
                       (lambda (acc source)
                         (seq-reduce
                          (lambda (acc row)
                            (let ((id (cdr (assoc 'video-id row))))
                              (if (member id (car acc))
                                  acc
                                (cons (cons id (car acc))
                                      (cons (vidiot-gt--summary-row-of row source)
                                            (cdr acc))))))
                          (plist-get source :rows) acc))
                       sources (cons nil nil))))
         (selected (seq-filter (lambda (row)
                                 (vidiot-gt--row-keep-p
                                  row
                                  (or (cdr (assq 'min-length params)) 0)
                                  (cdr (assq 'since params))
                                  (cdr (assq 'match params))
                                  (cdr (assq 'type params))))
                               (vidiot-gt--newest-first (nreverse copies))))
         (by-status (vidiot-gt--status-filter selected params))
         (newest (cdr (assq 'newest params)))
         (chosen (if newest (seq-take by-status newest) by-status))
         (marked (mapcar (lambda (pair)
                           (let ((row (car pair)))
                             (vidiot-gt--with-source-cell
                              row (concat vidiot-gt--warning-mark " "
                                          (string-trim
                                           (string-remove-prefix
                                            vidiot-gt--warning-mark
                                            (cdr (assoc 'index row))))))))
                         (seq-filter (lambda (pair) (memq (cdr pair) '(conflict orphan)))
                                     statuses)))
         (marked-ids (mapcar (lambda (row) (cdr (assoc 'video-id row))) marked)))
    (vidiot-gt--newest-first
     (append (seq-remove (lambda (row) (member (cdr (assoc 'video-id row)) marked-ids))
                         chosen)
             marked))))

(defun vidiot-gt--summary-check ()
  "Read, changing nothing, the tables the summary on this line touches.
Its own table and the lists in its scope: reading them raises the
questions a rebuild needs answered (see `vidiot-gt--gather-answers')."
  (save-excursion
    (beginning-of-line)
    (let ((params (vidiot-gt--summary-plan)))
      (vidiot-gt--summary-table-at-directive)
      (vidiot-gt--summary-sources (vidiot-gt--summary-scope params)))))

(defun vidiot-gt--summary-answers ()
  "Ask, before any work, what the summary on this line needs answered.
Return the answers, on top of those already given."
  (vidiot-gt--gather-answers #'vidiot-gt--summary-check vidiot-gt--answers))

(defun vidiot-gt--rebuild-summary ()
  "Rebuild the summary on this line from its lists, copying notes first.
The whole rebuild, notes copied to lists included, is one undo step.
A list it would rewrite whose headings need an answer is asked about
first; no means the summary is not rebuilt."
  (save-excursion
    (beginning-of-line)
    (let ((start (point-marker))
          (vidiot-gt--answers (vidiot-gt--summary-answers)))
      (with-undo-amalgamate
        (let* ((statuses (vidiot-gt--summary-push-notes))
               (params (progn (goto-char start) (vidiot-gt--summary-plan)))
               (sources (vidiot-gt--summary-sources (vidiot-gt--summary-scope params)))
               (rows (vidiot-gt--summary-rows params sources statuses))
               (warned (seq-filter (lambda (pair) (memq (cdr pair) '(conflict orphan)))
                                   statuses)))
          (goto-char start)
          (let* ((own (vidiot-gt--summary-table-at-directive))
                 (ruled (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                                (seq-filter (lambda (r) (assoc 'rule-newer r)) (cdr own))))
                 (rows (mapcar (lambda (r)
                                 (if (and (member (cdr (assoc 'video-id r)) ruled)
                                          (not (assoc 'rule-newer r)))
                                     (append r (list (cons 'rule-newer t)))
                                   r))
                               rows)))
            (vidiot-gt--replace-table
             (car own)
             (if rows
                 (vidiot-gt--aligned-table
                  (if (equal (cdr (assq 'reverse params)) "t") (reverse rows) rows)
                  t (cdr (assq 'format params)) (vidiot-gt--kept-header (car own)))
               "")))
          ;; Record the rebuild on the summary line, in the same undo step.
          (goto-char start)
          (when (looking-at (vidiot-gt--summary-regexp))
            ;; Build the new body before matching again: building it
            ;; runs string functions that change the match data.
            (let ((body (concat " " (vidiot-gt--directive-with-param
                                     (string-trim (match-string 1))
                                     "last-updated" (vidiot-gt--now)))))
              (looking-at (vidiot-gt--summary-regexp))
              (replace-match body t t nil 1)))
          (message "vidiot-gt: summary of %d row%s%s"
                   (length rows) (if (= (length rows) 1) "" "s")
                   (if warned
                       (concat "; kept with a warning: "
                               (mapconcat (lambda (pair)
                                            (format "%s (%s)"
                                                    (cdr (assoc 'video-id (car pair)))
                                                    (if (eq (cdr pair) 'conflict)
                                                        "the list has another note"
                                                      "in no list")))
                                          warned ", "))
                     ""))))
      (set-marker start nil)
      t)))

(defun vidiot-gt--update-summary (full)
  "Rebuild the summary on this line; with FULL, refresh its lists first.
The notes are copied to the lists before they are refreshed, so a
noted video the refresh no longer fetches is kept by its list."
  (let ((params (vidiot-gt--summary-plan)))
    (if (not full)
        (vidiot-gt--rebuild-summary)
      (let ((vidiot-gt--answers (vidiot-gt--summary-answers)))
        (vidiot-gt--summary-push-notes)
        (let ((scope (vidiot-gt--summary-scope params)))
          (vidiot-gt--update-lists (car scope) (cdr scope) nil
                                   (list (cons (line-beginning-position)
                                               vidiot-gt--answers))))))))

(defun vidiot-gt--wait-summary (batch &optional answers)
  "Mark the summary on this line to be rebuilt when BATCH is done.
ANSWERS are the user's answers for it, given before the work."
  (let ((ov (make-overlay (line-beginning-position) (line-end-position) nil t nil)))
    (overlay-put ov 'vidiot-gt-job t)
    (overlay-put ov 'vidiot-gt-answers answers)
    (overlay-put ov 'vidiot-gt-summary t)
    (overlay-put ov 'vidiot-gt-batch batch)
    (overlay-put ov 'vidiot-gt-state 'waiting)
    (overlay-put ov 'after-string
                 (propertize "  [vidiot-gt: waiting for its lists...]" 'face 'shadow))
    ov))

(defun vidiot-gt--rebuild-waiting-summary (ov)
  "Rebuild the summary of the waiting job OV; return non-nil when rebuilt."
  (when (overlay-buffer ov)
    (with-current-buffer (overlay-buffer ov)
      (vidiot-gt--keeping-point-on-rows
        (save-excursion
          (goto-char (overlay-start ov))
          (beginning-of-line)
          (when (looking-at (vidiot-gt--summary-regexp))
            (condition-case err
                (let ((vidiot-gt--answers (overlay-get ov 'vidiot-gt-answers)))
                  (vidiot-gt--rebuild-summary))
              (error (message "vidiot-gt: summary not rebuilt: %s"
                              (error-message-string err))
                     nil))))))))

(defun vidiot-gt--follow-link (id &optional _arg)
  "Go to the list row of video ID: the target of a `vidiot-gt:' link."
  (let ((target (seq-some
                 (lambda (source)
                   (when (and (plist-get source :bounds)
                              (seq-find (lambda (r) (equal (cdr (assoc 'video-id r)) id))
                                        (plist-get source :rows)))
                     (save-excursion
                       (goto-char (car (plist-get source :bounds)))
                       (re-search-forward (format "v=%s\\]" (regexp-quote id))
                                          (cdr (plist-get source :bounds)))
                       (line-beginning-position))))
                 (vidiot-gt--summary-sources (cons (point-min) (point-max))))))
    (unless target
      (user-error "vidiot-gt: No list in this buffer has video %s" id))
    (goto-char target)
    (when (derived-mode-p 'org-mode)
      (org-reveal))))

(org-link-set-parameters "vidiot-gt" :follow #'vidiot-gt--follow-link)

;;;###autoload
(defun vidiot-gt-jump-to-source ()
  "Go from the summary row at point to the same video's row in its list.
The mark is set where point was, so \[pop-to-mark-command] returns."
  (interactive)
  (let ((row (vidiot-gt--parse-table-row
              (buffer-substring-no-properties (line-beginning-position)
                                              (line-end-position)))))
    (unless (and row (cdr (assoc 'video-id row)))
      (user-error "vidiot-gt: Point is not on a table row with a video"))
    (push-mark)
    (vidiot-gt--follow-link (cdr (assoc 'video-id row)))))

;;; Subscriptions
;;
;; A subscriptions directive's table lists the channels the user
;; subscribes to.  The list itself comes from `vidiot-gt-subscriptions-reader'
;; (the API cannot read it); each update fills in the channels'
;; details from the API (50 per request) and their latest upload from
;; their RSS feed, which costs no quota.  The keyword and notes
;; columns (`vidiot-gt-subscriptions-user-column-names') are the user's.

(defun vidiot-gt--subscriptions-regexp ()
  "Return the regexp matching a subscriptions line; group 1 is its body."
  (concat "^[[:space:]]*" (regexp-quote vidiot-gt-subscriptions-directive) ":\\(.*\\)$"))

(defun vidiot-gt--subscription-user-columns ()
  "Return `vidiot-gt-subscriptions-user-column-names', after checking them.
Signal `user-error' when one is a subscriptions table's own column."
  (let* ((own '("channel" "keyword" "videos" "description" "last" "latest" "subscribers"
                "channel-id"))
         (clash (seq-filter (lambda (name) (member name own))
                            vidiot-gt-subscriptions-user-column-names)))
    (when clash
      (user-error "vidiot-gt: The names in vidiot-gt-subscriptions-user-column-names include %s, which subscriptions tables use for their own column"
                  (mapconcat #'identity clash ", ")))
    vidiot-gt-subscriptions-user-column-names))

(defun vidiot-gt--subscription-columns ()
  "Return the column names of a subscriptions table."
  (append '("channel" "keyword") (vidiot-gt--subscription-user-columns)
          '("videos" "description" "last" "latest" "subscribers" "channel-id")))

(defun vidiot-gt--subscription-handle (url)
  "Return the @handle of channel URL, or nil.
The link may be relative to the site (/@name) and percent-encoded."
  (when (and url (string-match "\\(?:youtube\\.com\\|\\`\\)/\\(@[^/?#[:space:]]+\\)" url))
    (decode-coding-string (url-unhex-string (match-string 1 url)) 'utf-8)))

(defun vidiot-gt--one-line (text &optional width)
  "Return the first line of TEXT, trimmed, at most WIDTH (100) characters.
Characters that would break a table cell are replaced."
  (let* ((line (string-trim (car (split-string (or text "") "\n"))))
         (line (replace-regexp-in-string "[|]" ":" line))
         (width (or width 100)))
    (if (> (length line) width)
        (concat (substring line 0 (1- width)) "…")
      line)))

(defun vidiot-gt--subscription-row (pairs)
  "Return the subscription row whose (HEADING . CELL) are PAIRS."
  (let* ((get (lambda (name) (or (cdr (assoc name pairs)) "")))
         (channel (funcall get "channel"))
         (link (and (string-match "\\`\\(⚠ \\)?\\[\\[\\([^]]+\\)\\]\\[\\([^]]*\\)\\]\\]\\'" channel)
                    (list (match-string 1 channel) (match-string 2 channel)
                          (match-string 3 channel))))
         (url (nth 1 link)))
    `((title . ,(if link (nth 2 link) channel))
      (url . ,url)
      (handle . ,(vidiot-gt--subscription-handle url))
      (gone . ,(and (car link) t))
      (keyword . ,(funcall get "keyword"))
      (notes . ,(vidiot-gt--notes-by-name pairs (vidiot-gt--subscription-user-columns)))
      (last . ,(funcall get "last"))
      (latest . ,(funcall get "latest"))
      (videos . ,(funcall get "videos"))
      (subscribers . ,(funcall get "subscribers"))
      (description . ,(funcall get "description"))
      (channel-id . ,(funcall get "channel-id")))))

(defun vidiot-gt--subscriptions-table-at-directive ()
  "Return (BOUNDS . ROWS) for the table of the subscriptions line at point.
The table is read by the names in its header; a name vidiot-gt does
not know is refused with a `user-error'."
  (let ((bounds (save-excursion
                  (forward-line 1)
                  (vidiot-gt--find-table-after-point))))
    (cons bounds
          (when bounds
            (let* ((lines (split-string (buffer-substring-no-properties
                                         (car bounds) (cdr bounds))
                                        "\n" t))
                   (header (and (cdr lines) (vidiot-gt--separator-p (cadr lines))
                                (vidiot-gt--row-cells (car lines))))
                   (unknown (seq-remove (lambda (name)
                                          (member name (vidiot-gt--subscription-columns)))
                                        header)))
              (unless header
                (user-error "vidiot-gt: The subscriptions table has no header line"))
              (when unknown
                (user-error "vidiot-gt: The subscriptions table has columns vidiot-gt does not know: %s"
                            (mapconcat #'identity unknown ", ")))
              (mapcar (lambda (line)
                        (vidiot-gt--subscription-row
                         (cl-mapcar #'cons header (vidiot-gt--row-cells line))))
                      (seq-remove #'vidiot-gt--separator-p (cddr lines))))))))

(defun vidiot-gt--narrow (text)
  "Return TEXT cut to `vidiot-gt-subscriptions-width' screen columns."
  (truncate-string-to-width text vidiot-gt-subscriptions-width nil nil "…"))

(defun vidiot-gt--subscription-cells (row)
  "Return the cells of subscription ROW, in the order of the columns."
  (let ((get (lambda (key) (or (cdr (assoc key row)) ""))))
    (append (list (concat (if (cdr (assoc 'gone row)) "⚠ " "")
                          (format "[[%s][%s]]" (funcall get 'url)
                                  (vidiot-gt--narrow
                                   (replace-regexp-in-string "[][|]" " " (funcall get 'title)))))
                  (funcall get 'keyword))
            (seq-map-indexed (lambda (_name i) (or (nth i (cdr (assoc 'notes row))) ""))
                             (vidiot-gt--subscription-user-columns))
            (list (funcall get 'videos)
                  (vidiot-gt--narrow (funcall get 'description))
                  (funcall get 'last)
                  (vidiot-gt--narrow (vidiot-gt--one-line (funcall get 'latest)))
                  (funcall get 'subscribers)
                  (funcall get 'channel-id)))))

(defun vidiot-gt--subscriptions-text (rows)
  "Return the aligned text of a subscriptions table of ROWS, by title."
  (vidiot-gt--align-table-text
   (concat "| " (mapconcat #'identity (vidiot-gt--subscription-columns) " | ") " |\n"
           "|-\n"
           (mapconcat (lambda (row)
                        (concat "| " (mapconcat #'identity (vidiot-gt--subscription-cells row) " | ")
                                " |"))
                      (sort (copy-sequence rows)
                            (lambda (a b) (string< (downcase (cdr (assoc 'title a)))
                                                   (downcase (cdr (assoc 'title b))))))
                      "\n")
           "\n")))

(defun vidiot-gt--subscription-set (row &rest pairs)
  "Return ROW with the values PAIRS (KEY VALUE ...) set."
  (let ((changes (seq-partition pairs 2)))
    (append (mapcar (lambda (cell)
                      (let ((change (assq (car cell) (mapcar (lambda (c) (cons (car c) (cadr c)))
                                                             changes))))
                        (if change (cons (car cell) (cdr change)) (cons (car cell) (cdr cell)))))
                    row)
            (seq-remove (lambda (c) (assq (car c) row))
                        (mapcar (lambda (c) (cons (car c) (cadr c))) changes)))))

(defun vidiot-gt--channel-url (url)
  "Return URL, a channel's link, as a full address.
A link relative to the site, such as /@name, is made absolute."
  (if (string-prefix-p "/" (or url ""))
      (concat "https://www.youtube.com" url)
    url))

(defun vidiot-gt--subscriptions-merge (rows channels)
  "Return ROWS updated with CHANNELS, the user's subscriptions now.
A channel already in ROWS keeps its marks and details and takes the
channel's title and link; a new one is added; a row whose channel is
no longer among CHANNELS is marked `gone', not deleted."
  (let* ((key (lambda (handle) (downcase (or handle ""))))
         (kept (mapcar (lambda (row)
                         (let ((c (seq-find (lambda (c) (equal (funcall key (plist-get c :handle))
                                                               (funcall key (cdr (assoc 'handle row)))))
                                            channels)))
                           (if c
                               (vidiot-gt--subscription-set
                                row 'title (plist-get c :title) 'url (vidiot-gt--channel-url (plist-get c :url))
                                'gone nil)
                             (vidiot-gt--subscription-set row 'gone t))))
                       rows))
         (known (mapcar (lambda (row) (funcall key (cdr (assoc 'handle row)))) rows))
         (added (mapcar (lambda (c)
                          `((title . ,(plist-get c :title))
                            (url . ,(vidiot-gt--channel-url (plist-get c :url)))
                            (handle . ,(plist-get c :handle))
                            (gone . nil)
                            (keyword . "")
                            (notes . nil)
                            (last . "") (latest . "") (videos . "")
                            (subscribers . ,(string-trim
                                             (replace-regexp-in-string
                                              " subscribers?" "" (or (plist-get c :subscribers) ""))))
                            (description . ,(vidiot-gt--one-line (plist-get c :description)))
                            (channel-id . "")))
                        (seq-remove (lambda (c) (member (funcall key (plist-get c :handle)) known))
                                    channels))))
    (append kept added)))

(defun vidiot-gt--channels-url (ids)
  "Return the request URL for the details of the channels IDS."
  (vidiot-gt--api-url "channels"
                      `(("part" . "snippet,statistics")
                        ("id" . ,(mapconcat #'identity ids ","))
                        ("key" . ,(vidiot-gt--require-api-key)))))

(defun vidiot-gt--channel-details-from-response (response)
  "Return an alist from channel ID to its details, read from RESPONSE."
  (mapcar (lambda (item)
            (let ((snippet (cdr (assoc 'snippet item)))
                  (stats (cdr (assoc 'statistics item))))
              (list (cdr (assoc 'id item))
                    :description (cdr (assoc 'description snippet))
                    :videos (cdr (assoc 'videoCount stats))
                    :subscribers (cdr (assoc 'subscriberCount stats)))))
          (cdr (assoc 'items response))))

(defun vidiot-gt--feed-url (channel-id)
  "Return the RSS feed URL of CHANNEL-ID's uploads."
  (concat "https://www.youtube.com/feeds/videos.xml?channel_id=" channel-id))

(defun vidiot-gt--read-feed-response ()
  "Return the newest entry of the feed in the current buffer, as a plist.
The plist has :published and :title; signal an error when the response
is not a feed with an entry."
  (set-buffer-multibyte t)
  (goto-char (point-min))
  (unless (re-search-forward "^HTTP/[0-9.]+ 200" (line-end-position) t)
    (error "The feed is not available"))
  (re-search-forward "^$")
  (decode-coding-region (point) (point-max) 'utf-8)
  (unless (search-forward "<entry>" nil t)
    (error "The feed has no entries"))
  (let* ((entry-end (save-excursion (or (search-forward "</entry>" nil t) (point-max))))
         (field (lambda (tag)
                  (save-excursion
                    (when (re-search-forward (format "<%s>\\([^<]*\\)</%s>" tag tag) entry-end t)
                      (xml-substitute-special (match-string 1)))))))
    (list :published (funcall field "published") :title (funcall field "title"))))

(defun vidiot-gt--fetch-feed (url)
  "Return the newest entry of the feed at URL.
See `vidiot-gt--read-feed-response'."
  (with-current-buffer (url-retrieve-synchronously url t)
    (unwind-protect
        (vidiot-gt--read-feed-response)
      (kill-buffer))))

(defun vidiot-gt--fetch-feed-async (url callback errback)
  "Fetch the feed at URL in the background.
Call CALLBACK with its newest entry, or ERRBACK with a message.  Return
the buffer of the request."
  (url-retrieve
   url
   (lambda (_status)
     (let ((outcome (condition-case err
                        (list 'ok (vidiot-gt--read-feed-response))
                      (error (list 'error (error-message-string err))))))
       (kill-buffer (current-buffer))
       (pcase outcome
         (`(ok ,entry) (funcall callback entry))
         (`(error ,message) (funcall errback message)))))
   nil t t))

(defun vidiot-gt--subscription-with-details (row details feed)
  "Return subscription ROW with its DETAILS and FEED entry, when given.
DETAILS is the plist of `vidiot-gt--channel-details-from-response';
FEED that of `vidiot-gt--read-feed-response'.  Missing ones leave the
row as it was."
  (let* ((row (if details
                  (vidiot-gt--subscription-set
                   row
                   'description (vidiot-gt--one-line (plist-get details :description))
                   'videos (or (plist-get details :videos) "")
                   'subscribers (or (plist-get details :subscribers) ""))
                row)))
    (if (and feed (plist-get feed :published))
        (vidiot-gt--subscription-set
         row
         'last (vidiot-gt--format-date (plist-get feed :published))
         'latest (vidiot-gt--one-line (plist-get feed :title)))
      row)))

(defun vidiot-gt--subscriptions-details-sync (rows)
  "Return ROWS with channel IDs, details and latest uploads, fetched now.
A channel whose lookup or feed fails keeps what it had."
  (let* ((with-ids
          (mapcar (lambda (row)
                    (if (and (string-empty-p (cdr (assoc 'channel-id row)))
                             (cdr (assoc 'handle row)))
                        (let ((id (condition-case nil
                                      (vidiot-gt--channel-of-uploads
                                       (vidiot-gt--fetch-uploads-playlist-id
                                        (cdr (assoc 'handle row))))
                                    (error nil))))
                          (if id (vidiot-gt--subscription-set row 'channel-id id) row))
                      row))
                  rows))
         (ids (seq-remove #'string-empty-p
                          (mapcar (lambda (row) (cdr (assoc 'channel-id row))) with-ids)))
         (details (apply #'append
                         (mapcar (lambda (chunk)
                                   (condition-case nil
                                       (vidiot-gt--channel-details-from-response
                                        (vidiot-gt--fetch-json (vidiot-gt--channels-url chunk)))
                                     (error nil)))
                                 (vidiot-gt--chunk-list ids 50)))))
    (mapcar (lambda (row)
              (let ((id (cdr (assoc 'channel-id row))))
                (vidiot-gt--subscription-with-details
                 row
                 (cdr (assoc id details))
                 (unless (string-empty-p id)
                   (condition-case nil
                       (vidiot-gt--fetch-feed (vidiot-gt--feed-url id))
                     (error nil))))))
            with-ids)))

(defun vidiot-gt--subscriptions-details-async (rows request-json request-feed done)
  "Fetch the details of subscription ROWS in the background.
They are those `vidiot-gt--subscriptions-details-sync' fetches.
REQUEST-JSON and REQUEST-FEED are functions of a URL, a function to
call with the answer and one to call on failure.  Call DONE with the
rows at the end."
  (vidiot-gt--subscriptions-lookups
   rows nil request-json
   (lambda (with-ids)
     (let ((ids (seq-remove #'string-empty-p
                            (mapcar (lambda (row) (cdr (assoc 'channel-id row))) with-ids))))
       (vidiot-gt--subscriptions-batches
        (vidiot-gt--chunk-list ids 50) nil request-json
        (lambda (details)
          (vidiot-gt--subscriptions-feeds
           with-ids nil details request-feed done)))))))

(defun vidiot-gt--subscriptions-lookups (rows done-rows request then)
  "Look up the channel ID of each of ROWS lacking one, one after another.
DONE-ROWS are those done; REQUEST fetches; call THEN with all rows.
Rows needing no lookup are passed over at once, not one call each, so
a long list does not nest deeply."
  (let* ((needs (lambda (row) (and (string-empty-p (cdr (assoc 'channel-id row)))
                                   (cdr (assoc 'handle row)))))
         (skipped (seq-take-while (lambda (row) (not (funcall needs row))) rows))
         (rows (nthcdr (length skipped) rows))
         (done-rows (append (reverse skipped) done-rows)))
    (if (null rows)
        (funcall then (reverse done-rows))
      (let* ((row (car rows))
             (next (lambda (row)
                     (vidiot-gt--subscriptions-lookups (cdr rows) (cons row done-rows)
                                                       request then))))
        (funcall request (vidiot-gt--uploads-url (cdr (assoc 'handle row)))
                 (lambda (response)
                   (funcall next (vidiot-gt--subscription-set
                                  row 'channel-id
                                  (vidiot-gt--channel-of-uploads
                                   (vidiot-gt--uploads-from-response
                                    response (cdr (assoc 'handle row)))))))
                 (lambda (_message) (funcall next row)))))))

(defun vidiot-gt--subscriptions-batches (chunks found request then)
  "Fetch the details of the channel ID CHUNKS one after another.
FOUND holds those done; REQUEST fetches; call THEN with all details."
  (if (null chunks)
      (funcall then found)
    (let ((next (lambda (more)
                  (vidiot-gt--subscriptions-batches (cdr chunks) (append found more)
                                                    request then))))
      (funcall request (vidiot-gt--channels-url (car chunks))
               (lambda (response)
                 (funcall next (vidiot-gt--channel-details-from-response response)))
               (lambda (_message) (funcall next nil))))))

(defun vidiot-gt--subscriptions-feeds (rows done-rows details request then)
  "Fetch the feed of each of ROWS one after another and add DETAILS.
DONE-ROWS are those done; REQUEST fetches; call THEN with all rows."
  (if (null rows)
      (funcall then (reverse done-rows))
    (let* ((row (car rows))
           (id (cdr (assoc 'channel-id row)))
           (next (lambda (feed)
                   (vidiot-gt--subscriptions-feeds
                    (cdr rows)
                    (cons (vidiot-gt--subscription-with-details
                           row (cdr (assoc id details)) feed)
                          done-rows)
                    details request then))))
      (if (string-empty-p id)
          (funcall next nil)
        (funcall request (vidiot-gt--feed-url id) next (lambda (_message) (funcall next nil)))))))

(defun vidiot-gt--write-subscriptions (rows body time)
  "Write ROWS as the table of the subscriptions line at point, and TIME.
BODY is the line's text when the update started; nothing is written
when the line no longer reads so.  Marks and notes typed meanwhile
are kept: they are read from the table now."
  (when (and (looking-at (vidiot-gt--subscriptions-regexp))
             (equal (string-trim (match-string 1)) body))
    (let* ((table (vidiot-gt--subscriptions-table-at-directive))
           (current (cdr table))
           (rows (mapcar (lambda (row)
                           (let ((now (seq-find (lambda (r) (equal (cdr (assoc 'handle r))
                                                                   (cdr (assoc 'handle row))))
                                                current)))
                             (if now
                                 (vidiot-gt--subscription-set
                                  row 'keyword (cdr (assoc 'keyword now))
                                  'notes (cdr (assoc 'notes now)))
                               row)))
                         rows)))
      (with-undo-amalgamate
        (vidiot-gt--replace-table (car table) (vidiot-gt--subscriptions-text rows))
        (save-excursion
          (beginning-of-line)
          (looking-at (vidiot-gt--subscriptions-regexp))
          (let ((new (concat " " (vidiot-gt--directive-with-param
                                  (string-trim (match-string 1)) "scraped" time))))
            (looking-at (vidiot-gt--subscriptions-regexp))
            (replace-match new t t nil 1))))
      (message "vidiot-gt: %d subscriptions (%d no longer subscribed)"
               (length rows) (seq-count (lambda (r) (cdr (assoc 'gone r))) rows))
      t)))

(defun vidiot-gt--update-subscriptions (full)
  "Update the subscriptions table on this line.
Its channels' details and latest uploads are fetched again; with FULL
the list of subscriptions is first read with
`vidiot-gt-subscriptions-reader'.  In the background when enabled."
  (beginning-of-line)
  (unless (looking-at (vidiot-gt--subscriptions-regexp))
    (user-error "Point is not on a %s line" vidiot-gt-subscriptions-directive))
  (when (and full (not vidiot-gt-subscriptions-reader))
    (user-error "vidiot-gt: No subscription reader: set vidiot-gt-subscriptions-reader (browser-gt can)"))
  (let* ((body (string-trim (match-string 1)))
         (_key (vidiot-gt--require-api-key))
         (time (vidiot-gt--now))
         (rows (cdr (vidiot-gt--subscriptions-table-at-directive)))
         (start (point-marker))
         (with-channels
          (lambda (go)
            (if full
                (funcall vidiot-gt-subscriptions-reader
                         (lambda (channels)
                           (funcall go (vidiot-gt--subscriptions-merge rows channels))))
              (funcall go rows)))))
    (if (not (vidiot-gt--async-p))
        (funcall with-channels
                 (lambda (merged)
                   (save-excursion
                     (goto-char start)
                     (vidiot-gt--write-subscriptions
                      (vidiot-gt--subscriptions-details-sync merged) body time))))
      (let ((ov (make-overlay (line-beginning-position) (line-end-position) nil t nil)))
        (overlay-put ov 'vidiot-gt-job t)
        (overlay-put ov 'vidiot-gt-state 'running)
        (overlay-put ov 'after-string
                     (propertize "  [vidiot-gt: updating...]" 'face 'shadow))
        (let ((request
               (lambda (fetch)
                 (lambda (url ok fail)
                   (when (vidiot-gt--job-live-p ov)
                     (funcall fetch url
                              (lambda (answer) (when (vidiot-gt--job-live-p ov) (funcall ok answer)))
                              (lambda (message) (when (vidiot-gt--job-live-p ov)
                                                  (funcall fail message)))))))))
          ;; An error while starting (in the reader, say) ends the job.
          (condition-case err
              (funcall with-channels
                       (lambda (merged)
                         (vidiot-gt--subscriptions-details-async
                          merged
                          (funcall request #'vidiot-gt--fetch-json-async)
                          (funcall request #'vidiot-gt--fetch-feed-async)
                          (lambda (done)
                            (when (vidiot-gt--job-live-p ov)
                              (with-current-buffer (overlay-buffer ov)
                                (vidiot-gt--keeping-point-on-rows
                                  (save-excursion
                                    (goto-char (overlay-start ov))
                                    (beginning-of-line)
                                    (vidiot-gt--write-subscriptions done body time))))
                              (delete-overlay ov))))))
            (error (delete-overlay ov)
                   (signal (car err) (cdr err)))))))))

;;; Subtitle (WebVTT) Functions

(defconst vidiot-gt--vtt-tag-regexp "<[^>]+>"
  "Regexp matching a WebVTT markup tag.
Covers word-timing tags such as `<00:00:03.040>' and span tags such
as `<c>', `<c.colorE5E5E5>' and `</c>'.")

(defun vidiot-gt--vtt-line-text (line)
  "Return the caption text of LINE: tags removed, whitespace trimmed."
  (string-trim (replace-regexp-in-string vidiot-gt--vtt-tag-regexp "" line)))

;;;###autoload
(defun vidiot-gt-strip-vtt-tags (beg end)
  "Remove WebVTT markup tags from the text between BEG and END.
Interactively, act on the region when it is active and on the whole
buffer otherwise.  Removes word-timing tags such as `<00:00:03.040>'
and span tags such as `<c>' and `</c>'; cue timing lines and the
caption text itself are left alone.  Return the number of tags
removed, which is also reported when called interactively."
  (interactive (if (use-region-p)
                   (list (region-beginning) (region-end))
                 (list (point-min) (point-max))))
  (let ((count (or (save-excursion
                     (replace-regexp-in-region
                      vidiot-gt--vtt-tag-regexp "" beg end))
                   0)))
    (when (called-interactively-p 'any)
      (message "Removed %d VTT tag%s" count (if (= count 1) "" "s")))
    count))

(defun vidiot-gt--vtt-dedup-block (prev block)
  "Drop the caption lines of VTT BLOCK that repeat earlier text.
BLOCK is a list of lines; PREV is the text of the last caption line
kept so far, tags stripped.  A line is dropped when it is blank or its
text equals the last kept line's.  Return (PREV . LINES), with PREV
updated and LINES the lines to keep: nil for a cue left with no
caption text.  Blocks without a `-->' timing line (the WEBVTT header,
NOTE, STYLE) are kept unchanged."
  (let ((timing (cl-position-if (lambda (line) (string-search "-->" line))
                                block)))
    (if (not timing)
        (cons prev block)
      (let ((kept (seq-reduce
                   (lambda (acc line)
                     (let ((text (vidiot-gt--vtt-line-text line)))
                       (if (or (string-empty-p text) (equal text (car acc)))
                           acc
                         (cons text (cons line (cdr acc))))))
                   (seq-drop block (1+ timing))
                   (list prev))))
        (cons (car kept)
              (and (cdr kept)
                   (append (seq-take block (1+ timing))
                           (reverse (cdr kept)))))))))

(defun vidiot-gt--vtt-dedup (text)
  "Return VTT TEXT with repeated caption lines removed.
YouTube's automatic captions use a rolling two-line window: each line
is shown again as the first line of the next cue, and again in a short
\"hold\" cue between the two.  Every caption line is kept once, at its
first appearance, and cues left with no text are dropped together
with their timing line.  See `vidiot-gt--vtt-dedup-block'."
  (let* ((blocks (mapcar (lambda (block) (split-string block "\n"))
                         (split-string (string-trim-right text "\n+") "\n\n+")))
         (result (seq-reduce
                  (lambda (acc block)
                    (let ((r (vidiot-gt--vtt-dedup-block (car acc) block)))
                      (cons (car r)
                            (if (cdr r)
                                (cons (string-join (cdr r) "\n") (cdr acc))
                              (cdr acc)))))
                  blocks
                  (list nil))))
    (concat (string-join (reverse (cdr result)) "\n\n")
            (if (string-suffix-p "\n" text) "\n" ""))))

;;;###autoload
(defun vidiot-gt-dedup-vtt-lines (beg end)
  "Remove repeated caption lines from the WebVTT text between BEG and END.
Interactively, act on the region when it is active and on the whole
buffer otherwise.  YouTube's automatic captions repeat every line in
the following cues; this keeps each line once, at its first cue, and
deletes cues left empty.  The result is still WebVTT.  Lines are
compared with their markup tags stripped, so it works before or after
`vidiot-gt-strip-vtt-tags'.  Return the number of lines removed,
which is also reported when called interactively."
  (interactive (if (use-region-p)
                   (list (region-beginning) (region-end))
                 (list (point-min) (point-max))))
  (let* ((old     (buffer-substring-no-properties beg end))
         (new     (vidiot-gt--vtt-dedup old))
         (removed (- (length (split-string old "\n"))
                     (length (split-string new "\n")))))
    (unless (string= old new)
      (save-excursion
        (goto-char beg)
        (delete-region beg end)
        (insert new)))
    (when (called-interactively-p 'any)
      (message "Removed %d line%s" removed (if (= removed 1) "" "s")))
    removed))

(provide 'vidiot-gt)

;;; vidiot-gt.el ends here
