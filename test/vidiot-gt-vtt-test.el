;;; vidiot-gt-vtt-test.el --- Tests of vidiot-gt-vtt  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; This file is part of vidiot-gt.  See LICENSE.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; See vidiot-gt-test-helpers.el.

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'vidiot-gt-test-helpers)

;;; Subtitles (WebVTT)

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

;;; vidiot-gt-vtt-test.el ends here
