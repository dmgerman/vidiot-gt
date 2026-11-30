;;; vidiot-gt-vtt.el --- Clean up YouTube subtitle (WebVTT) files -*- lexical-binding: t; -*-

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

;; `vidiot-gt-strip-vtt-tags' removes the word-timing and span tags of
;; YouTube's automatic captions, and `vidiot-gt-dedup-vtt-lines' removes
;; the lines they repeat from cue to cue.  Standalone.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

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

(provide 'vidiot-gt-vtt)
;;; vidiot-gt-vtt.el ends here
