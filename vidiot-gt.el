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

;; This package keeps org-mode tables of YouTube videos up to date,
;; using the YouTube Data API v3 and channels' RSS feeds:
;;
;;   #+VIDIOT-GT_LIST:          the videos of a playlist or a channel
;;   #+VIDIOT-GT_SUMMARY:       the newest rows of the buffer's lists
;;   #+VIDIOT-GT_SUBSCRIPTIONS: the channels subscribed to
;;
;; Usage:
;;   1. Set your YouTube API key: M-x customize-variable vidiot-gt-api-key
;;   2. Add #+VIDIOT-GT_LIST: <playlist-url> to your org file
;;   3. Run M-x vidiot-gt-update-all, or C-c C-c on the line
;;
;; Every table keeps the notes written in it across updates.  It also
;; cleans up YouTube subtitle (WebVTT) files:
;; `vidiot-gt-strip-vtt-tags' and `vidiot-gt-dedup-vtt-lines'.
;;
;; This file holds the commands and loads the rest; each file requires
;; only those below it:
;;
;;   vidiot-gt-subscriptions  #+VIDIOT-GT_SUBSCRIPTIONS
;;   vidiot-gt-summary        #+VIDIOT-GT_SUMMARY
;;   vidiot-gt-list           #+VIDIOT-GT_LIST
;;   vidiot-gt-util           org tables, directive lines, background jobs
;;   vidiot-gt-youtube        the API, RSS feeds and YouTube URLs
;;   vidiot-gt-vtt            subtitles (standalone)

;;; Code:

(require 'org)
(require 'seq)
(require 'vidiot-gt-youtube)
(require 'vidiot-gt-util)
(require 'vidiot-gt-list)
(require 'vidiot-gt-summary)
(require 'vidiot-gt-subscriptions)
(require 'vidiot-gt-vtt)

;;; Commands
;;
;; They work on any directive: each kind is told apart here.

(defun vidiot-gt--table-at-directive ()
  "Return (BOUNDS . ROWS) for the table of the directive on this line.
BOUNDS is the table's (START . END), or nil when it has none yet.  On
a summary line this is `vidiot-gt--summary-table-at-directive'."
  (if (save-excursion (beginning-of-line) (looking-at (vidiot-gt--summary-regexp)))
      (vidiot-gt--summary-table-at-directive)
    (vidiot-gt--list-table-at-directive)))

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
  "Return the regexp matching the start of any vidiot-gt directive line."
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
        (vidiot-gt--update-lists (point-min) (point-max) full
                                 (mapcar (lambda (summary)
                                           (vidiot-gt--summary-finisher (car summary)
                                                                        (cdr summary)))
                                         summaries))))))

(provide 'vidiot-gt)
;;; vidiot-gt.el ends here
