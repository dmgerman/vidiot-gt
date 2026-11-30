;;; vidiot-gt-youtube-test.el --- Tests of vidiot-gt-youtube  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; This file is part of vidiot-gt.  See LICENSE.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; See vidiot-gt-test-helpers.el.

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'vidiot-gt-test-helpers)

;;; URL parsing

(ert-deftest vidiot-gt-test/extract-playlist-id ()
  (should (equal (vidiot-gt--extract-playlist-id
                  "https://www.youtube.com/playlist?list=PLABC123")
                 "PLABC123"))
  (should (equal (vidiot-gt--extract-playlist-id
                  "https://www.youtube.com/playlist?list=PLABC123&si=xyz")
                 "PLABC123"))
  (should (null (vidiot-gt--extract-playlist-id
                 "https://www.youtube.com/@someone/videos"))))

(ert-deftest vidiot-gt-test/extract-channel-handle-stops-at-parameters ()
  "A directive's parameters may follow the handle with no tab between."
  (should (equal (vidiot-gt--extract-channel-handle "https://www.youtube.com/@user:offset=5")
                 "@user")))

(ert-deftest vidiot-gt-test/extract-channel-handle ()
  (should (equal (vidiot-gt--extract-channel-handle
                  "https://www.youtube.com/@mynameisandong/videos")
                 "@mynameisandong"))
  (should (equal (vidiot-gt--extract-channel-handle
                  "https://www.youtube.com/@handle")
                 "@handle"))
  (should (null (vidiot-gt--extract-channel-handle
                 "https://www.youtube.com/playlist?list=PLABC"))))

(ert-deftest vidiot-gt-test/channel-tab-playlist-id ()
  "Each channel tab maps to its own playlist; anything else keeps the uploads."
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/videos")
                 "UULFabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/streams")
                 "UULVabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/shorts/")
                 "UUSHabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone")
                 "UUabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/playlists")
                 "UUabc"))
  (should (equal (vidiot-gt--channel-tab-playlist-id
                  "UUabc" "https://www.youtube.com/@someone/videosx")
                 "UUabc")))

(ert-deftest vidiot-gt-test/channel-tab-playlists-are-uploads-playlists ()
  "Tab playlists are ordered newest-first, so `:since' may stop early on them."
  (dolist (prefix '("UULF" "UULV" "UUSH"))
    (should (vidiot-gt--uploads-playlist-p (concat prefix "abc")))))

(ert-deftest vidiot-gt-test/update-fetches-the-tab-named-in-the-url ()
  "A channel URL fetches the playlist of the tab it names."
  (dolist (case '(("https://www.youtube.com/@someone/streams" . "UULVabc")
                  ("https://www.youtube.com/@someone/videos" . "UULFabc")
                  ("https://www.youtube.com/@someone" . "UUabc")))
    (let ((requested nil))
      (cl-letf (((symbol-function 'vidiot-gt--fetch-uploads-playlist-id)
                 (lambda (_handle) "UUabc"))
                ((symbol-function 'vidiot-gt--fetch-all-videos)
                 (lambda (id &rest _)
                   (push id requested)
                   (vidiot-gt-test--fetch-result
                    (vidiot-gt-test--fake-fetched '("v1"))))))
        (with-temp-buffer
          (org-mode)
          (insert "#+VIDIOT-GT_LIST: " (car case) "\n")
          (goto-char (point-min))
          (vidiot-gt-update-at-point)
          (should (equal requested (list (cdr case)))))))))

;;; Duration and date formatting

(ert-deftest vidiot-gt-test/format-duration-nil ()
  (should (equal (vidiot-gt--format-duration nil) "N/A")))

(ert-deftest vidiot-gt-test/format-duration-seconds-only ()
  (should (equal (vidiot-gt--format-duration "PT45S") "0:45")))

(ert-deftest vidiot-gt-test/format-duration-mm-ss ()
  (should (equal (vidiot-gt--format-duration "PT7M13S") "7:13")))

(ert-deftest vidiot-gt-test/format-duration-hh-mm-ss ()
  (should (equal (vidiot-gt--format-duration "PT1H2M3S") "1:02:03"))
  (should (equal (vidiot-gt--format-duration "PT2H") "2:00:00")))

(ert-deftest vidiot-gt-test/format-date ()
  (should (equal (vidiot-gt--format-date "2024-01-15T10:30:00Z") "2024-01-15"))
  (should (equal (vidiot-gt--format-date nil) "N/A"))
  (should (equal (vidiot-gt--format-date "garbage") "N/A")))

(ert-deftest vidiot-gt-test/make-video-url ()
  (should (equal (vidiot-gt--make-video-url "abc123")
                 "https://www.youtube.com/watch?v=abc123")))

;;; Chunking

(ert-deftest vidiot-gt-test/chunk-list-empty ()
  (should (equal (vidiot-gt--chunk-list '() 3) '())))

(ert-deftest vidiot-gt-test/chunk-list-exact ()
  (should (equal (vidiot-gt--chunk-list '(1 2 3 4) 2)
                 '((1 2) (3 4)))))

(ert-deftest vidiot-gt-test/chunk-list-remainder ()
  (should (equal (vidiot-gt--chunk-list '(1 2 3 4 5) 2)
                 '((1 2) (3 4) (5)))))

;;; API URL construction

(ert-deftest vidiot-gt-test/api-url ()
  (let ((url (vidiot-gt--api-url "playlistItems"
                                  '(("part" . "snippet") ("key" . "K&Y")))))
    (should (string-prefix-p "https://www.googleapis.com/youtube/v3/playlistItems?" url))
    (should (string-match-p "part=snippet" url))
    ;; Ampersand in key must be hex-encoded, not treated as a param separator.
    (should (string-match-p "key=K%26Y" url))))

;;; Fetch layer with mocked HTTP

(ert-deftest vidiot-gt-test/fetch-all-videos-mocked ()
  (let* ((playlist `((items . (,(vidiot-gt-test--playlist-item "v1" "Alpha" "2024-01-01T00:00:00Z")
                               ,(vidiot-gt-test--playlist-item "v2" "Beta"  "2024-01-02T00:00:00Z")))))
         (videos   `((items . (((id . "v1") (contentDetails . ((duration . "PT1M"))))
                               ((id . "v2") (contentDetails . ((duration . "PT2M"))))))))
         (result nil))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json)
               (vidiot-gt-test--stub-response playlist videos)))
      (setq result (vidiot-gt--fetch-all-videos "PL_TEST")))
    ;; A complete fetch reports an exact total.
    (should (equal (car result) 2))
    (should (equal (length (cdr result)) 2))
    ;; `--fetch-all-videos' reverses to oldest-first order.
    (should (equal (cdr (assoc 'id (car (cdr result)))) "v2"))
    (should (equal (cdr (assoc 'duration (car (cdr result)))) "PT2M"))))

(ert-deftest vidiot-gt-test/published-date-is-the-videos-not-the-playlists ()
  "The date column shows when the video was published, not when it was
added to the playlist.  On a hand-curated playlist those differ, and
`snippet.publishedAt' would show the day the playlist was built."
  (let* ((item (vidiot-gt-test--playlist-item
                "v1" "Old video"
                "2019-05-04T00:00:00Z"      ; published in 2019
                "2026-09-21T00:00:00Z"))    ; added to the playlist today
         (playlist `((items . (,item))))
         (videos '((items . (((id . "v1")
                              (contentDetails . ((duration . "PT1M")))))))))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json)
               (vidiot-gt-test--stub-response playlist videos)))
      (let ((video (car (cdr (vidiot-gt--fetch-all-videos "PL_TEST")))))
        (should (equal (cdr (assoc 'published video)) "2019-05-04"))))))

(ert-deftest vidiot-gt-test/published-date-falls-back-to-snippet ()
  "When the API omits `videoPublishedAt', the snippet date is used."
  (let* ((playlist '((items . (((snippet . ((title . "T")
                                            (publishedAt . "2020-02-02T00:00:00Z")))
                                (contentDetails . ((videoId . "v1"))))))))
         (videos '((items . (((id . "v1")
                              (contentDetails . ((duration . "PT1M")))))))))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json)
               (vidiot-gt-test--stub-response playlist videos)))
      (let ((video (car (cdr (vidiot-gt--fetch-all-videos "PL_TEST")))))
        (should (equal (cdr (assoc 'published video)) "2020-02-02"))))))

(ert-deftest vidiot-gt-test/since-filters-on-video-publication-date ()
  "`:since' compares against publication, not the playlist-add date.
A 2019 video added to the playlist today must not survive
`:since=20260101'."
  (let* ((old (vidiot-gt-test--playlist-item
               "v-old" "Old video"
               "2019-05-04T00:00:00Z" "2026-09-21T00:00:00Z"))
         (new (vidiot-gt-test--playlist-item
               "v-new" "New video"
               "2026-03-03T00:00:00Z" "2026-09-21T00:00:00Z"))
         (playlist `((items . (,old ,new))))
         (videos '((items . (((id . "v-old")
                              (contentDetails . ((duration . "PT1M"))))
                             ((id . "v-new")
                              (contentDetails . ((duration . "PT1M")))))))))
    (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
              ((symbol-function 'vidiot-gt--fetch-json)
               (vidiot-gt-test--stub-response playlist videos)))
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/playlist?list=PL_TEST:since=20260101\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (mapcar (lambda (r) (cdr (assoc 'video-id r)))
                               (vidiot-gt-test--parsed-rows))
                       '("v-new")))))))

(ert-deftest vidiot-gt-test/fetch-api-error-signalled ()
  (cl-letf (((symbol-function 'vidiot-gt--get-api-key) (lambda () "FAKE"))
            ((symbol-function 'url-retrieve-synchronously)
             (lambda (&rest _)
               (with-current-buffer (generate-new-buffer " *fake-http*")
                 (insert "HTTP/1.1 400 Bad Request\n\n"
                         "{\"error\": {\"message\": \"quota exceeded\"}}")
                 (current-buffer)))))
    (should (equal (cadr (should-error (vidiot-gt--fetch-json "https://example/videos")
                                       :type 'error))
                   "YouTube API error: quota exceeded"))))

(defun vidiot-gt-test--api-error (body)
  "Return the message of the error reading the HTTP response BODY signals."
  (with-temp-buffer
    (insert "HTTP/1.1 404 Not Found\n\n" body)
    (condition-case err
        (progn (vidiot-gt--read-json-response) nil)
      (error (error-message-string err)))))

(ert-deftest vidiot-gt-test/api-error-playlist-not-found ()
  "A playlist YouTube does not have gives one known message, without HTML."
  (should (equal (vidiot-gt-test--api-error
                  (concat "{\"error\": {\"code\": 404, \"message\": \"The playlist identified with "
                          "the request's <code>playlistId</code> parameter cannot be found.\", "
                          "\"errors\": [{\"reason\": \"playlistNotFound\"}]}}"))
                 vidiot-gt--not-found-message)))

(ert-deftest vidiot-gt-test/api-error-without-html ()
  "An API error's message is plain text: its HTML tags are dropped."
  (should (equal (vidiot-gt-test--api-error
                  "{\"error\": {\"message\": \"Bad <code>key</code> given.\"}}")
                 "YouTube API error: Bad key given.")))

;;; ISO 8601 → seconds

(ert-deftest vidiot-gt-test/iso8601-to-seconds ()
  (should (equal (vidiot-gt--iso8601-to-seconds "PT45S") 45))
  (should (equal (vidiot-gt--iso8601-to-seconds "PT2M") 120))
  (should (equal (vidiot-gt--iso8601-to-seconds "PT7M13S") (+ (* 7 60) 13)))
  (should (equal (vidiot-gt--iso8601-to-seconds "PT1H2M3S")
                 (+ 3600 (* 2 60) 3)))
  (should (null (vidiot-gt--iso8601-to-seconds nil))))

;;; The API key from authinfo

(ert-deftest vidiot-gt-test/api-key-any-login-by-default ()
  "By default the key is found under machine youtube.com, whatever the login."
  (let ((vidiot-gt-api-key nil))
    (vidiot-gt-test--with-authinfo '((:host "youtube.com" :user "someone" :secret "KEY1"))
      (should (equal (default-value 'vidiot-gt-user-name) nil))
      (should (equal (vidiot-gt--get-api-key) "KEY1"))
      (should-not (plist-member searched :user)))))

(ert-deftest vidiot-gt-test/api-key-login-narrows-the-search ()
  "A set `vidiot-gt-user-name' only finds that login's key."
  (let ((vidiot-gt-api-key nil)
        (vidiot-gt-user-name "dmg"))
    (vidiot-gt-test--with-authinfo '((:host "youtube.com" :user "someone" :secret "KEY1")
                                     (:host "youtube.com" :user "dmg" :secret "KEY2"))
      (should (equal (vidiot-gt--get-api-key) "KEY2"))
      (should (equal (plist-get searched :user) "dmg")))))

(ert-deftest vidiot-gt-test/check-api-key-says-where-without-the-key ()
  "`vidiot-gt-check-api-key' says where the key comes from, never the key."
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (let ((vidiot-gt-api-key nil))
        (vidiot-gt-test--with-authinfo '((:host "youtube.com" :user "dmg" :secret "SECRET-1"))
          (vidiot-gt-check-api-key)))
      (let ((vidiot-gt-api-key "SECRET-2"))
        (vidiot-gt-test--with-authinfo nil
          (vidiot-gt-check-api-key)))
      (let ((vidiot-gt-api-key nil))
        (vidiot-gt-test--with-authinfo nil
          (vidiot-gt-check-api-key))))
    (setq messages (nreverse messages))
    (should (string-match-p "authinfo" (nth 0 messages)))
    (should (string-match-p "vidiot-gt-api-key" (nth 1 messages)))
    (should (string-match-p "not found" (nth 2 messages)))
    (should-not (seq-some (lambda (m) (string-match-p "SECRET" m)) messages))))

;;; Published dates in local time

(ert-deftest vidiot-gt-test/published-date-is-local ()
  "A publication time is shown as its date where you are."
  (dolist (case '(("JST-9" "2026-11-29T20:00:00Z" "2026-11-30")
                  ("UTC0" "2026-11-29T20:00:00Z" "2026-11-29")
                  ("EST5" "2026-11-30T03:00:00Z" "2026-11-29")
                  ("JST-9" "2026-11-29" "2026-11-29")))
    (let ((vidiot-gt--time-zone (car case)))
      (should (equal (vidiot-gt--format-date (nth 1 case)) (nth 2 case))))))

(ert-deftest vidiot-gt-test/fetched-row-has-the-local-date ()
  "A row fetched late in the UTC day carries the next day's date in Japan."
  (let ((vidiot-gt--time-zone "JST-9"))
    (vidiot-gt-test--with-scrape
        '((("v1" "2026-11-29T20:00:00Z" "one")))
        1
      (with-temp-buffer
        (org-mode)
        (insert "#+VIDIOT-GT_LIST: https://www.youtube.com/@x/videos :channel-id=UCx\n")
        (goto-char (point-min))
        (vidiot-gt-update-at-point)
        (should (equal (cdr (assoc 'published (car (vidiot-gt-test--parsed-rows))))
                       "2026-11-30"))))))

;;; vidiot-gt-youtube-test.el ends here
