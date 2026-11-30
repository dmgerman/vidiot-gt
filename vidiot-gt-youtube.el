;;; vidiot-gt-youtube.el --- YouTube Data API, RSS feeds and URLs for vidiot-gt -*- lexical-binding: t; -*-

;; Copyright (C) 2025, 2026 Daniel M. German <dmg@turingmachine.org>

;; Author: Daniel M. German <dmg@turingmachine.org>
;; URL: https://github.com/dmgerman/vidiot-gt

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

;; The YouTube side of vidiot-gt: the API key (customization or
;; authinfo), parsing YouTube URLs, the Data API v3 requests (playlist
;; items, video durations, channels), synchronous and asynchronous,
;; and channels' RSS feeds.  Nothing here knows about org.

;;; Code:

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

(defun vidiot-gt--require-api-key ()
  "Return the API key, or signal an error saying how to set one."
  (or (vidiot-gt--get-api-key)
      (error "YouTube API key not set.  Use M-x customize-variable vidiot-gt-api-key or add to authinfo")))

;;; URLs, durations and dates

;; A video, as the API functions return it, is an alist with keys
;;   'id         - YouTube video ID
;;   'title      - Video title
;;   'duration   - Duration in seconds
;;   'published  - Publication date (ISO format string)
;;   'url        - Full video URL

(defun vidiot-gt--extract-playlist-id (url)
  "Extract playlist ID from URL.
Match the `list=' query parameter and stop at the first non-ID
character; YouTube playlist IDs are limited to letters, digits,
underscore, and dash.  Return nil when no ID is present."
  (when (string-match "list=\\([A-Za-z0-9_-]+\\)" url)
    (match-string 1 url)))

(defun vidiot-gt--extract-channel-handle (url)
  "Extract the @handle from a channel URL.
URL may be absolute (youtube.com/@name) or relative to the site
\(/@name), and percent-encoded; a handle may be in any script.  It
ends at a slash, `?', `#', `:' (where a directive's parameters
start) or whitespace.  Return the handle with its leading `@', or nil
when URL is not a channel URL."
  (when (and url (string-match "\\(?:youtube\\.com\\|\\`\\)/\\(@[^/?#:[:space:]]+\\)" url))
    (decode-coding-string (url-unhex-string (match-string 1 url)) 'utf-8)))

(defun vidiot-gt--channel-url (url)
  "Return URL, a channel's link, as a full address.
A link relative to the site, such as /@name, is made absolute."
  (if (string-prefix-p "/" (or url ""))
      (concat "https://www.youtube.com" url)
    url))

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

(defun vidiot-gt--uploads-playlist-p (playlist-id)
  "Return non-nil when PLAYLIST-ID is a channel's uploads playlist.
Those IDs are the channel ID with its leading `UC' replaced by `UU',
and only they are guaranteed to be ordered newest-first."
  (string-prefix-p "UU" playlist-id))

(defun vidiot-gt--uploads-of-channel (channel-id)
  "Return the uploads playlist of CHANNEL-ID: its ID with UU for UC."
  (concat "UU" (substring channel-id 2)))

(defun vidiot-gt--channel-of-uploads (uploads-id)
  "Return the channel whose uploads playlist is UPLOADS-ID."
  (concat "UC" (substring uploads-id 2)))

(defun vidiot-gt--make-video-url (video-id)
  "Construct YouTube video URL from VIDEO-ID."
  (format "https://www.youtube.com/watch?v=%s" video-id))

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

(defun vidiot-gt--now ()
  "Return the current local time with its UTC offset.
For example 2026-11-28T10:53:44+09:00: easy to read, and still exact
when the machine's time zone changes."
  (format-time-string "%Y-%m-%dT%H:%M:%S%:z"))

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

;;; YouTube Data API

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

(defconst vidiot-gt--not-found-message "YouTube API error: the playlist does not exist"
  "The message of the error for a playlist YouTube does not have.")

(defconst vidiot-gt--empty-page '((pageInfo (totalResults . 0)) (items))
  "A page of a playlist with no videos, the last.")

(defun vidiot-gt--empty-if-missing (playlist-id message)
  "Return an empty page when PLAYLIST-ID is missing, by the error MESSAGE.
Only for a channel's own playlists (its uploads, or a tab of them): a
channel without, say, any live streams has no playlist of them, which
means no videos, not a mistake.  Return nil otherwise."
  (and (vidiot-gt--uploads-playlist-p playlist-id)
       (equal message vidiot-gt--not-found-message)
       vidiot-gt--empty-page))

(defun vidiot-gt--read-json-response ()
  "Parse the JSON body of the HTTP response in the current buffer.
Signal an error carrying the API's message, without its HTML tags, when
the body is an API error; for a playlist the API does not have, the
message is `vidiot-gt--not-found-message'."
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
             (reasons (mapcar (lambda (e) (cdr (assoc 'reason e)))
                              (cdr (assoc 'errors error-info))))
             (message (replace-regexp-in-string
                       "<[^>]*>" "" (or (cdr (assoc 'message error-info)) ""))))
        (if (member "playlistNotFound" reasons)
            (error "%s" vidiot-gt--not-found-message)
          (error "YouTube API error: %s" message))))
    response))

(defun vidiot-gt--fetch (url reader)
  "Fetch URL synchronously, and return READER's result.
READER is called with no arguments in the buffer of the response, and
signals an error when the response is not what it expects."
  (with-current-buffer (url-retrieve-synchronously url t)
    (unwind-protect
        (funcall reader)
      (kill-buffer))))

(defun vidiot-gt--fetch-async (url reader callback errback)
  "Fetch URL in the background, and give READER's result to CALLBACK.
READER is as for `vidiot-gt--fetch'.  When it fails, call ERRBACK with
a message saying why.  Return the buffer of the request, which
`vidiot-gt-cancel' kills to abandon it."
  (url-retrieve
   url
   (lambda (status)
     ;; An HTTP error (quota, bad key) still carries the API's JSON
     ;; explanation, so read the body first and fall back to the
     ;; transport error only when the body did not explain it.
     (let ((outcome (condition-case err
                        (list 'ok (funcall reader))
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
   nil t t))

(defun vidiot-gt--fetch-json (url)
  "Fetch and parse JSON from URL synchronously.
Returns parsed JSON or signals error."
  (vidiot-gt--fetch url #'vidiot-gt--read-json-response))

(defun vidiot-gt--fetch-json-async (url callback errback)
  "Fetch and parse JSON from URL in the background.
Call CALLBACK with the parsed response, or ERRBACK with a message
saying why there is none.  Return the buffer of the request."
  (vidiot-gt--fetch-async url #'vidiot-gt--read-json-response callback errback))

(defun vidiot-gt--chunk-list (list size)
  "Split LIST into chunks of SIZE elements."
  (let ((result '()))
    (while list
      (push (cl-subseq list 0 (min size (length list))) result)
      (setq list (nthcdr size list)))
    (nreverse result)))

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
      (let* ((response (condition-case err
                           (vidiot-gt--fetch-playlist-items playlist-id (plist-get state :token))
                         (error
                          (or (and (null (plist-get state :token))
                                   (vidiot-gt--empty-if-missing playlist-id
                                                                (error-message-string err)))
                              (signal (car err) (cdr err))))))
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
to call with the response; failures are its business.  For the first
page it also gets a third argument, a function that turns a failure's
message into a response, or nil when it cannot: a channel's own
playlist that is missing is an empty one.  STATE is the pagination
state so far, nil for the first page."
  (apply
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
               playlist-id request callback keep-p limit stop-page-p skip-p next)))))))
   (unless state
     (list (lambda (message) (vidiot-gt--empty-if-missing playlist-id message))))))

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

;;; RSS feeds
;;
;; A channel's feed lists its latest uploads, and costs no quota.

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
  (vidiot-gt--fetch url #'vidiot-gt--read-feed-response))

(defun vidiot-gt--fetch-feed-async (url callback errback)
  "Fetch the feed at URL in the background.
Call CALLBACK with its newest entry, or ERRBACK with a message.  Return
the buffer of the request."
  (vidiot-gt--fetch-async url #'vidiot-gt--read-feed-response callback errback))

(provide 'vidiot-gt-youtube)
;;; vidiot-gt-youtube.el ends here
