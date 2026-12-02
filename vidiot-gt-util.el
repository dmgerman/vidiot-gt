;;; vidiot-gt-util.el --- Org tables, directive parameters and background jobs for vidiot-gt -*- lexical-binding: t; -*-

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

;; What the directives share: reading and writing their org tables
;; (formats, columns, notes, merging rows, alignment, keeping point on
;; its row), parsing directive parameters, the questions asked before
;; a table is rewritten, and the background jobs (overlays on directive
;; lines, batches of them, cancelling).

;;; Code:

(require 'org)
(require 'json)
(require 'iso8601)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'vidiot-gt-youtube)

;;; Customization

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

(defcustom vidiot-gt-list-format "%# %S %n %t %l %d %v %T<40>"
  "The columns of list tables, as field codes in order.
%# index, %s source, %k keyword, %S status, %n the note columns, %t type,
%l duration, %d date, %v video link, %T title.  A code may end in a
width, <N>: org shows the column N screen columns wide, the text kept
whole (`org-table-shrink').  A field a list does not have (such as
%k) is an empty column.  The format must hold %v,
%#, and %n unless `vidiot-gt-user-column-names' is nil.  A directive's
`:format' overrides it for that table."
  :type 'string
  :group 'vidiot-gt)

(defcustom vidiot-gt-summary-format "%s<30> %k %S %n %t %l %d %v %T<40>"
  "The columns of summary tables, as field codes in order.
The codes are those of `vidiot-gt-list-format'; a summary needs %v,
and %n unless `vidiot-gt-user-column-names' is nil.  A summary's `:format'
overrides it for that table."
  :type 'string
  :group 'vidiot-gt)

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

;;; Rows
;;
;; A table row is an alist with keys
;;   'index      - Video index or "NA" (in a summary: the source link)
;;   'notes      - The note columns (manual), a list of strings
;;   'duration   - Duration string (HH:MM:SS)
;;   'published  - Publication date (ISO)
;;   'url        - Video URL
;;   'video-id   - YouTube video ID
;;   'title      - Video title

(defconst vidiot-gt--warning-mark "⚠"
  "What starts the first cell of a summary row whose notes are not in a list.")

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

(defun vidiot-gt--row-set (row &rest pairs)
  "Return ROW, an alist, with the values PAIRS (KEY VALUE ...) set.
A key ROW lacks is added at the end."
  (let ((changes (seq-partition pairs 2)))
    (append (mapcar (lambda (cell)
                      (let ((change (assq (car cell) (mapcar (lambda (c) (cons (car c) (cadr c)))
                                                             changes))))
                        (if change (cons (car cell) (cdr change)) (cons (car cell) (cdr cell)))))
                    row)
            (seq-remove (lambda (c) (assq (car c) row))
                        (mapcar (lambda (c) (cons (car c) (cadr c))) changes)))))

(defun vidiot-gt--with-source-cell (row cell)
  "Return ROW with CELL as its first cell."
  (vidiot-gt--row-set row 'index cell))

(defun vidiot-gt--row-date-key (row)
  "Return the key of ROW for sorting by date, with unknown dates last."
  (let ((date (cdr (assoc 'published row))))
    (if (and date (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" date))
        date
      "")))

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

;;; Formats and columns

(defun vidiot-gt--known-column-p (name)
  "Return non-nil when NAME is a column heading vidiot-gt knows.
That is one of its own columns, or one of `vidiot-gt-user-column-names'."
  (or (member name vidiot-gt--builtin-column-names)
      (member name vidiot-gt-user-column-names)))

(defconst vidiot-gt--format-codes
  '(("%#" . index) ("%s" . source) ("%k" . keyword) ("%S" . status) ("%n" . notes)
    ("%t" . type) ("%l" . duration) ("%d" . date) ("%v" . video) ("%T" . title))
  "The field codes of a table format, and the field each names.")

(defun vidiot-gt--format-items (format)
  "Return the items of FORMAT, in order, as (CODE . WIDTH).
A code may end in a width, <N>, the screen columns org shows the
column in; WIDTH is nil when it has none.  Signal `user-error' for a
width that is not a number."
  (mapcar (lambda (token)
            (cond
             ((string-match "\\`\\([^<]+\\)<\\([0-9]+\\)>\\'" token)
              (cons (match-string 1 token) (string-to-number (match-string 2 token))))
             ((string-search "<" token)
              (user-error "vidiot-gt: Format %S: %s: a width is <N>, N a number" format token))
             (t (cons token nil))))
          (split-string format "[[:space:]]+" t)))

(defun vidiot-gt--format-widths (format)
  "Return the width of each field of FORMAT, in order; nil for none."
  (mapcar #'cdr (vidiot-gt--format-items format)))

(defun vidiot-gt--column-widths (fields widths field-names)
  "Return the width of each column of the FIELDS, whose widths are WIDTHS.
FIELD-NAMES returns the column names of a field: a field of several
columns, such as the notes, gives its width to each."
  (seq-mapcat (lambda (pair)
                (make-list (length (funcall field-names (car pair))) (cdr pair)))
              (cl-mapcar #'cons fields widths)))

(defun vidiot-gt--cookie-row (widths)
  "Return the org width-cookie row for column WIDTHS, or nil when none has one.
Org shows a column with a <N> cookie N screen columns wide, the cell
text kept whole (`org-table-shrink')."
  (when (seq-some #'identity widths)
    (concat "| " (mapconcat (lambda (w) (if w (format "<%d>" w) "")) widths " | ") " |")))

(defun vidiot-gt--cookie-row-p (line)
  "Return non-nil when LINE is a row of org width or alignment cookies.
Its cells are cookies, such as <40>, <l> or <r10>, or empty; it is not
a row of the table's data."
  (let ((cells (and (not (vidiot-gt--separator-p line))
                    (string-match-p "\\`[[:space:]]*|" line)
                    (vidiot-gt--row-cells line))))
    (and (seq-some (lambda (c) (not (string-empty-p c))) cells)
         (seq-every-p (lambda (c) (or (string-empty-p c)
                                      (string-match-p "\\`<[lrc]?[0-9]*>\\'" c)))
                      cells))))

(defun vidiot-gt--parse-format (format &optional codes)
  "Return the fields FORMAT names, in order.
CODES are the field codes, by default `vidiot-gt--format-codes'.  A
field is a symbol, or (note . K) for %nK, the K-th user column; a
code's width (see `vidiot-gt--format-items') does not change it.
Signal `user-error' for a code that is not a field, or a field named
twice."
  (let* ((codes (or codes vidiot-gt--format-codes))
         (fields (mapcar (lambda (code)
                           (cond
                            ((assoc code codes)
                             (cdr (assoc code codes)))
                            ((string-match "\\`%n\\([0-9]+\\)\\'" code)
                             (cons 'note (string-to-number (match-string 1 code))))
                            (t (user-error "vidiot-gt: Format %S: %s is not a field (%s %%n1 %%n2 ...)"
                                           format code
                                           (mapconcat #'car codes " ")))))
                         (mapcar #'car (vidiot-gt--format-items format)))))
    (when (/= (length fields) (length (delete-dups (copy-sequence fields))))
      (user-error "vidiot-gt: Format %S names a field twice" format))
    fields))

(defun vidiot-gt--format-fields (format summary)
  "Return the fields of FORMAT for a summary when SUMMARY, else a list.
Signal `user-error' when FORMAT leaves out a field that would lose
data: the video link (%v), a list's index (%#), or the notes; see
`vidiot-gt--check-format'."
  (vidiot-gt--check-format format (vidiot-gt--parse-format format)
                           (vidiot-gt--user-column-count)
                           (cons 'video (unless summary '(index)))
                           vidiot-gt--format-codes))

(defun vidiot-gt--check-format (format fields count required codes)
  "Return FIELDS, those of FORMAT, after checking that they lose no data.
COUNT is the number of user columns, REQUIRED the fields the table
needs, and CODES the field codes, which name fields in messages.
Signal `user-error' when FIELDS leave out one of REQUIRED or the notes
\(%n, or every %nK, unless there are no note columns), mix %n with
%nK, or name a user column that does not exist."
  (let ((placed (mapcar #'cdr (seq-filter #'consp fields))))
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
    (dolist (need (append required
                          (when (and (> count 0) (null placed)) '(notes))))
      (unless (memq need fields)
        (user-error "vidiot-gt: Format %S leaves out %s, which the table needs"
                    format (car (rassq need codes)))))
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

(defun vidiot-gt--pad-notes (notes)
  "Return NOTES with empty notes added up to the number of user columns."
  (append notes (make-list (max 0 (- (vidiot-gt--user-column-count) (length notes))) "")))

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

;;; Questions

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

;;; Reading tables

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

(defun vidiot-gt--row-cells (line)
  "Return the trimmed cells of the table LINE."
  (mapcar #'string-trim (split-string line "|" t)))

(defun vidiot-gt--separator-p (line)
  "Return non-nil when LINE is a table separator, such as |---+---|."
  (string-match-p "\\`[[:space:]]*|-" line))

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
               (body (seq-remove #'vidiot-gt--cookie-row-p (cddr lines)))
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
               (row (unless (vidiot-gt--cookie-row-p line)
                      (funcall (or parse-row #'vidiot-gt--parse-table-row) line))))
          (when row
            (push row rows)))
        (forward-line 1))
      (nreverse rows))))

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

;;; Writing tables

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

(defun vidiot-gt--generate-table-string (rows &optional summary format header)
  "Generate org table string from ROWS list: a header, a separator, the rows.
When the format gives widths, their cookie row follows the separator.
SUMMARY selects the columns of a summary table; FORMAT, by default the
option for that kind of table, sets them.  HEADER, when given, is
written as the headings instead of the format's names.  A rule line
goes between two rows when the older one has `rule-newer'."
  (let* ((fields (vidiot-gt--table-fields summary format))
         (cookies (vidiot-gt--cookie-row
                   (vidiot-gt--column-widths
                    fields
                    (vidiot-gt--format-widths (or format (if summary vidiot-gt-summary-format
                                                           vidiot-gt-list-format)))
                    #'vidiot-gt--field-names))))
    (concat "| " (mapconcat #'identity
                            (or header (seq-mapcat #'vidiot-gt--field-names fields))
                            " | ")
            " |\n"
            "|-\n"
            (when cookies (concat cookies "\n"))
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
were on.  A table with width cookies is then shown narrowed."
  (let ((start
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
               (kill-buffer source))
             (car bounds)))
          ((not (string-empty-p text))
           (save-excursion
             (end-of-line)
             (if (eobp)
                 (insert "\n")
               (forward-line 1))
             (prog1 (point) (insert text)))))))
    (when (and start (seq-some #'vidiot-gt--cookie-row-p (split-string text "\n" t)))
      (save-excursion
        (goto-char start)
        (when (org-at-table-p)
          (org-table-shrink))))))

;;; Directive lines

(defun vidiot-gt--line-regexp (directive)
  "Return the regexp matching a DIRECTIVE line; group 1 is its body."
  (concat "^[[:space:]]*" (regexp-quote directive) ":\\(.*\\)$"))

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

(defun vidiot-gt--strip-trailing-param (string specs)
  "Strip one trailing `:name=value' parameter from STRING.
SPECS are the parameters recognized, as (NAME . TYPE).
Return (REMAINDER NAME . VALUE) on success, the symbol `invalid' when
a recognized name carries an out-of-range value (e.g. `:since=99999999'),
or nil when STRING does not end in a recognized parameter.

Names are matched case-sensitively: `:Offset=5' is not a recognized
parameter, and is refused rather than treated as `:offset=5'."
  (cl-loop with case-fold-search = nil ; `:Offset=5' is not `:offset=5'
           for (name . type) in specs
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

(defun vidiot-gt--directive-with-param (body name value)
  "Return directive BODY with its parameter NAME set to VALUE.
Any `:NAME=' already in BODY is removed, and the new one is appended
at the end."
  (string-trim
   (concat (string-trim
            (replace-regexp-in-string
             (concat "[[:space:]]*:" (regexp-quote name) "=[^[:space:]]*") "" body))
           " :" name "=" value)))

(defun vidiot-gt--directive-positions (regexp beg end)
  "Return the start of each line matching REGEXP between BEG and END."
  (save-excursion
    (goto-char beg)
    (cl-loop while (re-search-forward regexp end t)
             collect (line-beginning-position)
             do (forward-line 1))))

;;; Background jobs
;;
;; Each update running in the background is an overlay on its
;; directive line.  The overlay holds the job's state -- `queued',
;; `running', `waiting', `done' or `failed' --, its label for messages,
;; its batch (the `vidiot-gt-update-all' run it belongs to, if any) and
;; its open request, and shows that the table is updating.  Whoever
;; makes a job tells it how to run (`vidiot-gt-run') or, for a job
;; waiting for its batch, what to do then (`vidiot-gt-when-done'), so
;; nothing here knows what kind of table a job updates.

(defun vidiot-gt--async-p ()
  "Return non-nil when the update commands should fetch in the background.
Batch Emacs always fetches synchronously, so scripts finish their work."
  (and vidiot-gt-async (not noninteractive)))

(defface vidiot-gt-working
  '((t :inherit warning))
  "Face of the marker on a directive whose update is under way."
  :group 'vidiot-gt)

(defun vidiot-gt--job-show (ov text)
  "Show TEXT in the marker of job OV, or no marker when TEXT is nil.
The marker goes at the start of the directive line, where a long or
truncated line cannot push it out of sight."
  (overlay-put ov 'before-string
               (when text
                 (propertize (format "[vidiot-gt: %s] " text) 'face 'vidiot-gt-working))))

(defun vidiot-gt--make-job (state text &rest properties)
  "Return a new background job on this line, in STATE, showing TEXT.
PROPERTIES, NAME VALUE ..., are put on its overlay too."
  ;; Front-advance: text typed at the start of the line goes before
  ;; the overlay, which stays on the directive.
  (let ((ov (make-overlay (line-beginning-position) (line-end-position) nil t nil)))
    (overlay-put ov 'vidiot-gt-job t)
    (overlay-put ov 'vidiot-gt-state state)
    (vidiot-gt--job-show ov text)
    (mapc (lambda (pair) (overlay-put ov (car pair) (cadr pair)))
          (seq-partition properties 2))
    (vidiot-gt--jobs-changed (current-buffer))
    ov))

(defun vidiot-gt--job-end (ov)
  "Remove job OV, and with it its marker."
  (let ((buffer (overlay-buffer ov)))
    (delete-overlay ov)
    (vidiot-gt--jobs-changed buffer)))

(defun vidiot-gt--working-lighter ()
  "Return the mode-line count of this buffer's jobs under way."
  (let ((active (seq-count #'vidiot-gt--job-active-p (vidiot-gt--jobs))))
    (if (> active 0) (format " vidiot[%d]" active) "")))

(define-minor-mode vidiot-gt-working-mode
  "Show in the mode line how many vidiot-gt updates are under way.
The update commands turn it on while the buffer has updates in the
background, and off when they are done."
  :lighter (:eval (vidiot-gt--working-lighter)))

(defun vidiot-gt--jobs-changed (buffer)
  "Bring the mode-line count of jobs under way in BUFFER up to date."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (vidiot-gt-working-mode
       (if (seq-some #'vidiot-gt--job-active-p (vidiot-gt--jobs)) 1 -1))
      (force-mode-line-update))))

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

(defun vidiot-gt--job-request (ov url callback &optional recover)
  "Request URL for job OV, and call CALLBACK with the response.
Nothing happens once OV is cancelled.  A failed request, or an error
in CALLBACK, ends the job as failed, unless RECOVER, given the
failure's message, returns a response to use instead."
  (when (vidiot-gt--job-live-p ov)
    (let ((ok (lambda (response)
                (when (vidiot-gt--job-live-p ov)
                  (condition-case err
                      (funcall callback response)
                    (error (vidiot-gt--job-finish ov (error-message-string err))))))))
      (overlay-put
       ov 'vidiot-gt-request
       (vidiot-gt--fetch-json-async
        url ok
        (lambda (message)
          (when (vidiot-gt--job-live-p ov)
            (let ((response (and recover (funcall recover message))))
              (if response
                  (funcall ok response)
                (vidiot-gt--job-finish ov message))))))))))

(defun vidiot-gt--job-finish (ov error &optional detail)
  "End job OV, a success when ERROR is nil and otherwise failed with ERROR.
DETAIL describes a success.  A job of a batch stays, marked, until
the whole batch is done; see `vidiot-gt--batch-advance'."
  (let ((batch (overlay-get ov 'vidiot-gt-batch))
        (buffer (overlay-buffer ov))
        (label (overlay-get ov 'vidiot-gt-label)))
    (if (null batch)
        (progn
          (vidiot-gt--job-end ov)
          (if error
              (message "vidiot-gt: %s failed: %s" label error)
            (message "vidiot-gt: updated %s (%s)" label detail)))
      (overlay-put ov 'vidiot-gt-state (if error 'failed 'done))
      (overlay-put ov 'vidiot-gt-error error)
      (vidiot-gt--job-show ov nil)
      (vidiot-gt--batch-advance buffer batch)
      (vidiot-gt--jobs-changed buffer))))

(defun vidiot-gt--batch-advance (buffer batch)
  "Run the queued jobs of BATCH in BUFFER, up to `vidiot-gt-max-parallel'.
When none is left to run, finish the batch's waiting jobs (summaries),
report the batch and remove its overlays.  A queued job's
`vidiot-gt-run' property is the function that starts it, given the
job; a waiting job's `vidiot-gt-when-done' is a function of the job
that returns non-nil when it did its work."
  (let* ((all (seq-filter (lambda (ov) (eq (overlay-get ov 'vidiot-gt-batch) batch))
                          (vidiot-gt--jobs buffer)))
         (waiting-p (lambda (ov) (eq (overlay-get ov 'vidiot-gt-state) 'waiting)))
         (summaries (seq-filter waiting-p all))
         (jobs (seq-remove waiting-p all))
         (state-p (lambda (state) (lambda (ov) (eq (overlay-get ov 'vidiot-gt-state) state))))
         (running (seq-count (funcall state-p 'running) jobs))
         (queued (seq-filter (funcall state-p 'queued) jobs))
         (failed (seq-filter (funcall state-p 'failed) jobs)))
    (if (or queued (> running 0))
        (progn
          (message "vidiot-gt: %d of %d lists done"
                   (- (length jobs) running (length queued)) (length jobs))
          (mapc (lambda (ov) (funcall (overlay-get ov 'vidiot-gt-run) ov))
                (seq-take queued (max 0 (- vidiot-gt-max-parallel running)))))
      (let ((rebuilt (seq-count (lambda (ov) (funcall (overlay-get ov 'vidiot-gt-when-done) ov))
                                summaries)))
        (mapc #'vidiot-gt--job-end all)
        (message "vidiot-gt: updated %d of %d lists%s%s%s"
               (- (length jobs) (length failed))
               (length jobs)
               (if (> rebuilt 0)
                   (format ", rebuilt %d summar%s" rebuilt (if (= rebuilt 1) "y" "ies"))
                 "")
               (if (seq-some (lambda (ov) (plist-get (overlay-get ov 'vidiot-gt-plan) :incremental))
                             jobs)
                   " (only videos added since each list's last scrape; C-u fetches all)"
                 "")
               (if failed
                   (concat "; failed: "
                           (mapconcat (lambda (ov)
                                        (format "%s: %s"
                                                (overlay-get ov 'vidiot-gt-label)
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
    (mapc #'vidiot-gt--job-end (vidiot-gt--jobs))
    (message "vidiot-gt: cancelled %d update%s"
             (length jobs) (if (= (length jobs) 1) "" "s"))))

(provide 'vidiot-gt-util)
;;; vidiot-gt-util.el ends here
