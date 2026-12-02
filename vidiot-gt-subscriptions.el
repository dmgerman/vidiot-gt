;;; vidiot-gt-subscriptions.el --- #+VIDIOT-GT_SUBSCRIPTIONS: the channels subscribed to -*- lexical-binding: t; -*-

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

;; A subscriptions table lists the channels the user subscribes to,
;; with their latest upload.

;;; Code:

(require 'url)
(require 'json)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'vidiot-gt-youtube)
(require 'vidiot-gt-util)

(defcustom vidiot-gt-subscriptions-directive "#+VIDIOT-GT_SUBSCRIPTIONS"
  "Org-mode directive that marks a table of subscribed channels."
  :type 'string
  :group 'vidiot-gt)

(defconst vidiot-gt--subscription-format-codes
  '(("%c" . channel) ("%k" . keyword) ("%n" . notes) ("%V" . videos)
    ("%D" . description) ("%d" . last) ("%T" . latest) ("%u" . subscribers)
    ("%i" . channel-id))
  "The field codes of a subscriptions format, and the field each names.
A field's column is named after it.")

(defcustom vidiot-gt-subscriptions-format "%c<40> %k %n %V %D<40> %d %T<40> %u %i"
  "The columns of subscriptions tables, as field codes in order.
%c channel, %k keyword, %n the note columns (or %n1 %n2 ... one by
one), %V videos, %D description, %d date and %T title of the latest
upload, %u subscribers, %i channel ID.  A code may end in a width,
<N>: org shows the column N screen columns wide, the text kept whole
\(`org-table-shrink').  The format must hold %c, %k and the notes,
which a rewrite would otherwise lose.  Without %i each update looks
the channels' IDs up again, one request each."
  :type 'string
  :group 'vidiot-gt)

(defcustom vidiot-gt-subscriptions-user-column-names '("notes")
  "The names of the columns yours to write in, in subscriptions tables.
`vidiot-gt-subscriptions-format' places them; nil means none.  Lists
and summaries take theirs from `vidiot-gt-user-column-names'.  A name
may not be one of the table's own column names (channel, keyword,
videos, description, last, latest, subscribers, channel-id)."
  :type '(repeat string)
  :group 'vidiot-gt)

(defvar vidiot-gt-subscriptions-reader nil
  "Function that reads the user's subscribed channels, or nil.
It is called with two functions, CALLBACK and ERRBACK, and calls one
of them, now or later.  CALLBACK takes the channels: a list of plists
with :title, :handle (@name), :url, :subscribers and :description.
ERRBACK takes a message saying why there are none; the update then
ends and nothing changes.  The YouTube API cannot list subscriptions
without the user's sign-in, so another package that can read them
\(from the user's browser, for example) sets this.
\\[universal-argument] on a subscriptions table calls it.")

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
  (vidiot-gt--line-regexp vidiot-gt-subscriptions-directive))

(defun vidiot-gt--subscription-own-columns ()
  "Return the names of the columns of a subscriptions table that are not notes."
  (mapcar (lambda (code) (symbol-name (cdr code)))
          (seq-remove (lambda (code) (eq (cdr code) 'notes))
                      vidiot-gt--subscription-format-codes)))

(defun vidiot-gt--subscription-user-columns ()
  "Return `vidiot-gt-subscriptions-user-column-names', after checking them.
Signal `user-error' when one is a subscriptions table's own column."
  (let ((clash (seq-filter (lambda (name) (member name (vidiot-gt--subscription-own-columns)))
                           vidiot-gt-subscriptions-user-column-names)))
    (when clash
      (user-error "vidiot-gt: The names in vidiot-gt-subscriptions-user-column-names include %s, which subscriptions tables use for their own column"
                  (mapconcat #'identity clash ", ")))
    vidiot-gt-subscriptions-user-column-names))

(defun vidiot-gt--subscription-fields ()
  "Return the fields of `vidiot-gt-subscriptions-format', after checking it."
  (vidiot-gt--check-format vidiot-gt-subscriptions-format
                           (vidiot-gt--parse-format vidiot-gt-subscriptions-format
                                                    vidiot-gt--subscription-format-codes)
                           (length (vidiot-gt--subscription-user-columns))
                           '(channel keyword)
                           vidiot-gt--subscription-format-codes))

(defun vidiot-gt--subscription-field-names (field)
  "Return the names of the columns of FIELD of a subscriptions table."
  (pcase field
    ('notes (copy-sequence (vidiot-gt--subscription-user-columns)))
    (`(note . ,k) (list (nth (1- k) (vidiot-gt--subscription-user-columns))))
    (_ (list (symbol-name field)))))

(defun vidiot-gt--subscription-columns ()
  "Return the column names of a subscriptions table, in its format's order."
  (seq-mapcat #'vidiot-gt--subscription-field-names (vidiot-gt--subscription-fields)))

(defun vidiot-gt--subscription-widths ()
  "Return the width of each column of a subscriptions table; nil for none."
  (vidiot-gt--column-widths (vidiot-gt--subscription-fields)
                            (vidiot-gt--format-widths vidiot-gt-subscriptions-format)
                            #'vidiot-gt--subscription-field-names))

(defun vidiot-gt--one-line (text)
  "Return the first line of TEXT, trimmed, for a table cell.
Characters that would break the cell are replaced."
  (replace-regexp-in-string "[|]" ":" (string-trim (car (split-string (or text "") "\n")))))

(defun vidiot-gt--subscription-row (pairs)
  "Return the subscription row whose (HEADING . CELL) are PAIRS."
  (let* ((get (lambda (name) (or (cdr (assoc name pairs)) "")))
         (channel (funcall get "channel"))
         ;; The mark of a channel no longer subscribed, the link, and
         ;; the user's text after it.
         (link (and (string-match (concat "\\`\\(" (regexp-quote vidiot-gt--warning-mark)
                                          " \\)?\\[\\[\\([^]]+\\)\\]\\[\\([^]]*\\)\\]\\]"
                                          "\\(.*\\)\\'")
                                  channel)
                    (list (match-string 1 channel) (match-string 2 channel)
                          (match-string 3 channel) (string-trim (match-string 4 channel)))))
         (url (nth 1 link)))
    `((title . ,(if link (nth 2 link) channel))
      (after . ,(or (nth 3 link) ""))
      (url . ,url)
      (handle . ,(vidiot-gt--extract-channel-handle url))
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
                                          (or (member name (vidiot-gt--subscription-own-columns))
                                              (member name (vidiot-gt--subscription-user-columns))))
                                        header)))
              (unless header
                (user-error "vidiot-gt: The subscriptions table has no header line"))
              (when unknown
                (user-error "vidiot-gt: The subscriptions table has columns vidiot-gt does not know: %s"
                            (mapconcat #'identity unknown ", ")))
              (mapcar (lambda (line)
                        (vidiot-gt--subscription-row
                         (cl-mapcar #'cons header (vidiot-gt--row-cells line))))
                      (seq-remove (lambda (line) (or (vidiot-gt--separator-p line)
                                                    (vidiot-gt--cookie-row-p line)))
                                  (cddr lines))))))))

(defun vidiot-gt--subscription-cells (row)
  "Return the cells of subscription ROW, in the order of the columns."
  (let ((get (lambda (key) (or (cdr (assoc key row)) "")))
        (note (lambda (k) (or (nth (1- k) (cdr (assoc 'notes row))) ""))))
    (seq-mapcat
     (lambda (field)
       (pcase field
         ('channel
          (list (concat (if (cdr (assoc 'gone row)) (concat vidiot-gt--warning-mark " ") "")
                        (format "[[%s][%s]]" (funcall get 'url)
                                (replace-regexp-in-string "[][|]" " " (funcall get 'title)))
                        (if (string-empty-p (funcall get 'after)) ""
                          (concat " " (funcall get 'after))))))
         ('notes (mapcar note (number-sequence 1 (length (vidiot-gt--subscription-user-columns)))))
         (`(note . ,k) (list (funcall note k)))
         ('latest (list (vidiot-gt--one-line (funcall get 'latest))))
         (_ (list (funcall get field)))))
     (vidiot-gt--subscription-fields))))

(defun vidiot-gt--subscriptions-text (rows)
  "Return the aligned text of a subscriptions table of ROWS, by title.
When the format gives widths, their cookie row follows the separator."
  (vidiot-gt--align-table-text
   (concat "| " (mapconcat #'identity (vidiot-gt--subscription-columns) " | ") " |\n"
           "|-\n"
           (let ((cookies (vidiot-gt--cookie-row (vidiot-gt--subscription-widths))))
             (when cookies (concat cookies "\n")))
           (mapconcat (lambda (row)
                        (concat "| " (mapconcat #'identity (vidiot-gt--subscription-cells row) " | ")
                                " |"))
                      (sort (copy-sequence rows)
                            (lambda (a b) (string< (downcase (cdr (assoc 'title a)))
                                                   (downcase (cdr (assoc 'title b))))))
                      "\n")
           "\n")))

(defun vidiot-gt--channels-p (channels)
  "Return non-nil when CHANNELS is what a reader must give.
That is a list of plists, each with a :url or a :handle."
  (and (listp channels)
       (seq-every-p (lambda (c)
                      (and (consp c) (keywordp (car c))
                           (or (stringp (plist-get c :url))
                               (stringp (plist-get c :handle)))))
                    channels)))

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
                               (vidiot-gt--row-set
                                row 'title (plist-get c :title) 'url (vidiot-gt--channel-url (plist-get c :url))
                                'gone nil)
                             (vidiot-gt--row-set row 'gone t))))
                       rows))
         (known (mapcar (lambda (row) (funcall key (cdr (assoc 'handle row)))) rows))
         (added (mapcar (lambda (c)
                          `((title . ,(plist-get c :title))
                            (url . ,(vidiot-gt--channel-url (plist-get c :url)))
                            (handle . ,(plist-get c :handle))
                            (gone . nil)
                            (keyword . "") (after . "")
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

(defun vidiot-gt--subscription-with-details (row details feed)
  "Return subscription ROW with its DETAILS and FEED entry, when given.
DETAILS is the plist of `vidiot-gt--channel-details-from-response';
FEED that of `vidiot-gt--read-feed-response'.  Missing ones leave the
row as it was."
  (let* ((row (if details
                  (vidiot-gt--row-set
                   row
                   'description (vidiot-gt--one-line (plist-get details :description))
                   'videos (or (plist-get details :videos) "")
                   'subscribers (or (plist-get details :subscribers) ""))
                row)))
    (if (and feed (plist-get feed :published))
        (vidiot-gt--row-set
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
                          (if id (vidiot-gt--row-set row 'channel-id id) row))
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
                   (funcall next (vidiot-gt--row-set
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
                                 (vidiot-gt--row-set
                                  row 'keyword (cdr (assoc 'keyword now))
                                  'notes (cdr (assoc 'notes now))
                                  'after (cdr (assoc 'after now)))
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
          ;; GO gets the rows to update; FAIL a message, and then
          ;; nothing changes.
          (lambda (go fail)
            (if full
                (funcall vidiot-gt-subscriptions-reader
                         (lambda (channels)
                           (if (vidiot-gt--channels-p channels)
                               (funcall go (vidiot-gt--subscriptions-merge rows channels))
                             (funcall fail "the reader gave something that is not a list of channels")))
                         fail)
              (funcall go rows))))
         (failed (lambda (message)
                   (message "vidiot-gt: subscriptions not updated: %s" message))))
    (if (not (vidiot-gt--async-p))
        (funcall with-channels
                 (lambda (merged)
                   (save-excursion
                     (goto-char start)
                     (vidiot-gt--write-subscriptions
                      (vidiot-gt--subscriptions-details-sync merged) body time)))
                 failed)
      (let ((ov (vidiot-gt--make-job 'running "updating...")))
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
                         ;; A reader may answer after the job was cancelled.
                         (when (vidiot-gt--job-live-p ov)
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
                                (vidiot-gt--job-end ov))))))
                       (lambda (message)
                         (when (vidiot-gt--job-live-p ov)
                           (vidiot-gt--job-end ov)
                           (funcall failed message))))
            (error (vidiot-gt--job-end ov)
                   (signal (car err) (cdr err)))))))))

(provide 'vidiot-gt-subscriptions)
;;; vidiot-gt-subscriptions.el ends here
