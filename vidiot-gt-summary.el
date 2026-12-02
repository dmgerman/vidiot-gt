;;; vidiot-gt-summary.el --- #+VIDIOT-GT_SUMMARY: the newest rows of the lists -*- lexical-binding: t; -*-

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

;; A summary gathers the newest rows of the lists in a buffer, or in a
;; subtree, into one table linked back to them; notes written in it go
;; back to the lists.

;;; Code:

(require 'org)
(require 'seq)
(require 'subr-x)
(require 'vidiot-gt-youtube)
(require 'vidiot-gt-util)
(require 'vidiot-gt-list)

;;; Customization

(defcustom vidiot-gt-summary-directive "#+VIDIOT-GT_SUMMARY"
  "Org-mode directive that marks a summary of the buffer's lists.
A summary's table is built from the rows of the `vidiot-gt-directive'
tables, without fetching anything."
  :type 'string
  :group 'vidiot-gt)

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

;;; Summaries
;;
;; A summary is a directive whose table copies rows from the list
;; tables in its scope (the buffer, or its org subtree), newest first,
;; each row's first cell a `vidiot-gt:' link back to its list.  Notes
;; written in the summary are copied to the list row when that row has
;; none; a note that cannot be copied keeps its summary row, marked
;; with `vidiot-gt--warning-mark'.

(defun vidiot-gt--summary-regexp ()
  "Return the regexp matching a summary line; group 1 is its body."
  (vidiot-gt--line-regexp vidiot-gt-summary-directive))

(defun vidiot-gt--parse-summary-args (line)
  "Parse LINE, the body of a summary directive, into (t PARAMS).
PARAMS is an alist of the `vidiot-gt--summary-param-specs' in LINE.
Return (nil LEFTOVER) when LINE holds anything else, LEFTOVER being
the text that could not be read.  Space around LINE does not count."
  (let ((stripped (vidiot-gt--strip-params (string-trim line)
                                           vidiot-gt--summary-param-specs)))
    (if (and (listp stripped)
             (string-empty-p (string-trim (car stripped))))
        (list t (cadr stripped))
      (list nil (string-trim (if (listp stripped) (car stripped) line))))))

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

(defun vidiot-gt--summary-format-at-line ()
  "Return the `:format' of the summary directive on this line, or nil."
  (save-excursion
    (beginning-of-line)
    (when (looking-at (vidiot-gt--summary-regexp))
      (cdr (assq 'format (cadr (vidiot-gt--parse-summary-args (match-string 1))))))))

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
                                    (vidiot-gt--summary-format-at-line)
                                    "the summary")))))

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
                        (let ((table (vidiot-gt--list-table-at-directive)))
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
  (vidiot-gt--row-set row 'status (car marks) 'notes (cdr marks)))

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

;;; Updating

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
                                   (list (vidiot-gt--summary-finisher
                                          (line-beginning-position) vidiot-gt--answers))))))))

(defun vidiot-gt--summary-finisher (pos answers)
  "Return the finisher, for `vidiot-gt--update-lists', of the summary at POS.
Called with a batch, it makes the summary wait for it; called with
nil, it rebuilds the summary now.  ANSWERS are the user's answers for
it, given before the work."
  (let ((marker (copy-marker pos)))
    (lambda (batch)
      (save-excursion
        (goto-char marker)
        (if batch
            (vidiot-gt--wait-summary batch answers)
          (let ((vidiot-gt--answers answers))
            (vidiot-gt--rebuild-summary))))
      (set-marker marker nil))))

(defun vidiot-gt--wait-summary (batch &optional answers)
  "Mark the summary on this line to be rebuilt when BATCH is done.
ANSWERS are the user's answers for it, given before the work."
  (vidiot-gt--make-job 'waiting "waiting for its lists..."
                       'vidiot-gt-answers answers
                       'vidiot-gt-when-done #'vidiot-gt--rebuild-waiting-summary
                       'vidiot-gt-batch batch))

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

;;; Links back to the lists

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

(provide 'vidiot-gt-summary)
;;; vidiot-gt-summary.el ends here
