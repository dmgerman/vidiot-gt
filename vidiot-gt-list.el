;;; vidiot-gt-list.el --- #+VIDIOT-GT_LIST: tables of a playlist or channel -*- lexical-binding: t; -*-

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

;; A list directive names a playlist or a channel; its table holds the
;; videos, refreshed since the last scrape, synchronously or as a
;; background job.

;;; Code:

(require 'url)
(require 'iso8601)
(require 'seq)
(require 'subr-x)
(require 'vidiot-gt-youtube)
(require 'vidiot-gt-util)

;;; Customization

(defcustom vidiot-gt-directive "#+VIDIOT-GT_LIST"
  "Org-mode directive used to mark playlist/channel URLs for updating.
The directive should be followed by a colon and URL in org files."
  :type 'string
  :group 'vidiot-gt)

(defcustom vidiot-gt-scrape-margin 86400
  "Seconds before the last scrape that a refresh still looks at.
A refresh of a channel stops at the first page whose videos were all
uploaded more than this long before the directive's `:scraped' time,
which allows for videos the API reports some time after their upload."
  :type 'integer
  :group 'vidiot-gt)

;;; Directive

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

(defun vidiot-gt--directive-regexp ()
  "Return the regexp matching a directive line; group 1 is its body."
  (concat "^[[:space:]]*" (regexp-quote vidiot-gt-directive)
          ":[[:space:]]+\\(.+\\)$"))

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
      (let ((stripped (vidiot-gt--strip-trailing-param rest vidiot-gt--param-specs)))
        (cond
         ((eq stripped 'invalid) (setq bad t))
         ((null stripped) (setq done t))
         (t (setq rest (car stripped))
            (push (cdr stripped) params)))))
    (setq rest (string-trim rest))
    (if (and (not bad) (vidiot-gt--url-token-p rest))
        (list rest params)
      (list nil rest))))

(defun vidiot-gt--directive-with-scraped (body time)
  "Return directive BODY with its scrape time set to TIME."
  (vidiot-gt--directive-with-param body "scraped" time))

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

(defun vidiot-gt--directive-label-and-format ()
  "Return (LABEL . FORMAT) for the list directive on this line.
LABEL names its table in messages; FORMAT is its `:format', or nil."
  (save-excursion
    (beginning-of-line)
    (cond
     ((looking-at (vidiot-gt--directive-regexp))
      (let* ((parsed (vidiot-gt--parse-directive-args (string-trim (match-string 1))))
             (url (or (car parsed) "")))
        (cons (or (vidiot-gt--extract-channel-handle url)
                  (let ((id (vidiot-gt--extract-playlist-id url)))
                    (and id (concat "list=" id)))
                  "the list")
              (cdr (assq 'format (cadr parsed))))))
     (t (cons "the table" nil)))))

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

;;; Fetching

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

(defun vidiot-gt--update-report (plan videos new)
  "Return how an update for PLAN went: VIDEOS in the table, NEW of them new.
An ordinary update says it only fetched what was added since the last
scrape, since a filter loosened since then lets no older video in."
  (concat (format "%d videos, %d new" videos new)
          (when (plist-get plan :incremental)
            (format "; only videos added since %s were fetched, C-u fetches all"
                    (plist-get plan :scraped)))))

(defun vidiot-gt--announce-fetch (plan playlist-id)
  "Say that PLAYLIST-ID is being fetched, with the filters of PLAN."
  (let* ((offset (plist-get plan :offset))
         (newest (plist-get plan :newest))
         (min-length (plist-get plan :min-length))
         (since (plist-get plan :since))
         (match (plist-get plan :match))
         (active (delq nil
                       (list (when (plist-get plan :incremental)
                               (format "only videos added since %s; C-u fetches all"
                                       (plist-get plan :scraped)))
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

;;; Writing

(defun vidiot-gt--refetch-shift (old-rows fetched-index)
  "Return how far the rows of OLD-ROWS that were not fetched again moved.
FETCHED-INDEX maps the ID of each fetched video to today's index.
The oldest row fetched again tells: the index it had minus today's.
A channel that removes old videos as it adds new ones keeps its
total about the same, so without this shift the rows an earlier
update wrote would keep indices above the newest videos.  Return 0
when no row was fetched again."
  (let ((moves (delq nil
                     (mapcar (lambda (row)
                               (let ((now (cdr (assoc (cdr (assoc 'video-id row)) fetched-index)))
                                     (before (vidiot-gt--row-index-value row)))
                                 (when (and now (< before most-positive-fixnum))
                                   (cons before (- before (string-to-number now))))))
                             old-rows))))
    (if moves
        (cdr (car (sort moves (lambda (a b) (< (car a) (car b))))))
      0)))

(defun vidiot-gt--index-changes (old-rows rows)
  "Return the videos of ROWS whose index is not the one OLD-ROWS gave them.
Each is (VIDEO-ID BEFORE AFTER), BEFORE and AFTER the index cells, in
the order of ROWS (oldest first).  Videos that OLD-ROWS lacks are new,
not changed."
  (delq nil
        (mapcar (lambda (row)
                  (let* ((id (cdr (assoc 'video-id row)))
                         (old (seq-find (lambda (o) (equal (cdr (assoc 'video-id o)) id))
                                        old-rows))
                         (before (and old (cdr (assoc 'index old))))
                         (after (cdr (assoc 'index row))))
                    (when (and old (not (equal before after)))
                      (list id before after))))
                rows)))

(defun vidiot-gt--warn-index-changes (plan old-rows rows)
  "Warn when ROWS, the new table of PLAN, renumbers videos of OLD-ROWS.
The playlist lost or reordered videos since the last update, so the
indices of rows that were not fetched again are estimates."
  (let* ((changes (vidiot-gt--index-changes old-rows rows))
         ;; Rows run oldest-first; name the newest, the table's top.
         (example (car (last changes))))
    (when changes
      (display-warning
       '(vidiot-gt renumbered)
       (format "%s: the # of %d video%s already in the table changed (%s: %s -> %s); \
the playlist lost or reordered videos, so the # of rows not fetched again \
is an estimate (C-u fetches all)"
               (vidiot-gt--plan-label plan)
               (length changes) (if (= (length changes) 1) "" "s")
               (nth 0 example) (nth 1 example) (nth 2 example))))))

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
         ;; would sort above newer videos.  The rows not fetched again
         ;; move as far as the oldest row that was.
         (fetched-index (mapcar (lambda (pair)
                                  (cons (cdr (assoc 'id (cdr pair)))
                                        (number-to-string (car pair))))
                                indexed))
         (shift (vidiot-gt--refetch-shift old-rows fetched-index))
         (renumbered (mapcar (lambda (row)
                               (let ((now (cdr (assoc (cdr (assoc 'video-id row)) fetched-index)))
                                     (before (vidiot-gt--row-index-value row)))
                                 (cond (now (vidiot-gt--with-source-cell row now))
                                       ((and (/= shift 0) (< before most-positive-fixnum))
                                        (vidiot-gt--with-source-cell
                                         row (number-to-string (max 0 (- before shift)))))
                                       (t row))))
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
    ;; The annotated rows left out are kept as renumbered too.
    (list (if old-rows
              (vidiot-gt--merge-rows renumbered survivors)
            survivors)
          survivors
          fresh-rows)))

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

;;; Updating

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
                (vidiot-gt--gather-answers #'vidiot-gt--list-table-at-directive vidiot-gt--answers)
              vidiot-gt--answers)))
      (when plan
        (let* ((table (vidiot-gt--list-table-at-directive))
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
          (vidiot-gt--warn-index-changes plan (cdr table) (car result))
          (message "Updated playlist: %s"
                   (vidiot-gt--update-report plan (length (nth 1 result))
                                             (length (nth 2 result))))
          t)))))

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
                                 (cdr (vidiot-gt--list-table-at-directive))
                                 (vidiot-gt--plan-label found)
                                 (vidiot-gt--table-fields nil (plist-get found :format))))
                              vidiot-gt--answers))
                       found)))
    (vidiot-gt--require-api-key)
    (let ((ov (vidiot-gt--make-job 'queued "queued..."
                                   'vidiot-gt-plan plan
                                   'vidiot-gt-label (vidiot-gt--plan-label plan)
                                   'vidiot-gt-run #'vidiot-gt--run-job
                                   'vidiot-gt-batch batch)))
      (unless batch
        (vidiot-gt--run-job ov))
      ov)))

(defun vidiot-gt--run-job (ov)
  "Start the queued background update OV."
  (when (eq (overlay-get ov 'vidiot-gt-state) 'queued)
    (overlay-put ov 'vidiot-gt-state 'running)
    (vidiot-gt--job-show ov "updating...")
    (let* ((plan (overlay-get ov 'vidiot-gt-plan))
           (request (lambda (url callback &optional recover)
                      (vidiot-gt--job-request ov url callback recover)))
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
                                    (cdr (vidiot-gt--list-table-at-directive)))))))))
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
            (let* ((table (vidiot-gt--list-table-at-directive))
                   (_ (vidiot-gt--check-note-columns (cdr table) (vidiot-gt--plan-label plan)
                                                     (vidiot-gt--table-fields nil (plist-get plan :format))))
                   (result (vidiot-gt--final-rows plan options (cdr table) fetched)))
              (vidiot-gt--write-update
               (append (list :learned-channel-id (plist-get options :learned-channel-id))
                       plan)
               (car table) (car result))
              (vidiot-gt--warn-index-changes plan (cdr table) (car result))
              (vidiot-gt--job-finish ov nil
                                     (vidiot-gt--update-report plan
                                                               (length (nth 1 result))
                                                               (length (nth 2 result)))))
          (vidiot-gt--job-finish
           ov "the directive changed during the update, so it was not written")))))))

(defun vidiot-gt--update-lists (beg end full finishers)
  "Update the lists between BEG and END, then call each of FINISHERS.
FULL is as for `vidiot-gt--update-at-point'.  A finisher is a function
of one argument: in the background it is called, once the lists'
jobs are queued, with their batch, and makes a job that waits for it
\(see `vidiot-gt--batch-advance'); otherwise it is called with nil
after the lists are updated, and does its work then.  Summaries are
rebuilt so (see `vidiot-gt--summary-finisher')."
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
              (forward-line 1)))
          (mapc (lambda (finish) (funcall finish batch)) finishers)
          (set-marker end-marker nil)
          (vidiot-gt--batch-advance (current-buffer) batch))
      (let ((end-marker (copy-marker end)))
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
            (mapc (lambda (finish) (funcall finish nil)) finishers)
            (set-marker end-marker nil)
            (message "Updated %d playlist%s%s" count (if (= count 1) "" "s")
                     (if finishers
                         (format ", rebuilt %d summar%s" (length finishers)
                                 (if (= (length finishers) 1) "y" "ies"))
                       ""))))))))

(provide 'vidiot-gt-list)
;;; vidiot-gt-list.el ends here
