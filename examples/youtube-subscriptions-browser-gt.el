;;; youtube-subscriptions-browser-gt.el --- Read your YouTube subscriptions for vidiot-gt  -*- lexical-binding: t; -*-

;; An example for your init file, not part of the vidiot-gt package.
;;
;; vidiot-gt cannot read your subscriptions with an API key: YouTube
;; needs your Google sign-in.  Your browser is signed in, and
;; youtube.com/feed/channels lists them all.  This reads that page
;; through browser-gt (https://github.com/dmgerman/browser-gt) and
;; gives the channels to vidiot-gt.
;;
;; Load it after vidiot-gt and browser-gt, or copy it into your init
;; file.  Then C-u C-c C-c on a #+VIDIOT-GT_SUBSCRIPTIONS: line opens
;; the page in your browser (unless a tab already shows it), scrolls it
;; to the end, reads the channels and updates the table.  When the page
;; cannot be read within five minutes, the update ends and the table
;; stays as it was.

;;; Code:

(require 'browser-gt)
(require 'seq)

(defconst my-youtube-scroll-js "
(function () {
  if (window.__vgScroll && !window.__vgScroll.done) return 'running';
  var st = window.__vgScroll = {done: false, rounds: 0, stable: 0, last: -1};
  (function step () {
    var n = document.querySelectorAll('ytd-channel-renderer').length;
    st.rounds++;
    if (n > 0 && n === st.last) st.stable++; else { st.stable = 0; st.last = n; }
    if (st.stable >= 5 || st.rounds > 400) { st.done = true; window.scrollTo(0, 0); return; }
    window.scrollTo(0, document.documentElement.scrollHeight);
    setTimeout(step, 1200);
  })();
  return 'started';
})()"
  "Scroll the channels page until no more channels load.")

(defconst my-youtube-read-js "
(function () {
  var text = function (r, sel) {
    var e = r.querySelector(sel);
    return e ? e.textContent.trim().replace(/\\s+/g, ' ') : '';
  };
  window.__vgData = JSON.stringify(
    [...document.querySelectorAll('ytd-channel-renderer')].map(function (r) {
      var a = r.querySelector('a#main-link');
      return {title: text(r, '#channel-title #text') || text(r, '#channel-title'),
              url: a ? a.getAttribute('href') : '',
              handle: text(r, '#subscribers'),       // YouTube's ids are misleading:
              subscribers: text(r, '#video-count'),  // the handle is in #subscribers
              description: text(r, '#description')};
    }));
  return String(window.__vgData.length);
})()"
  "Read the channels on the page; return the length of their JSON.")

(defun my-youtube-channels-tab ()
  "Return the browser tab showing youtube.com/feed/channels, or nil."
  (seq-find (lambda (tab)
              (string-match-p "youtube\\.com/feed/channels" (or (plist-get tab :url) "")))
            (browser-gt-browser-tabs)))

(defun my-youtube-eval (tab code)
  "Run the JavaScript CODE in TAB, and return its value."
  (plist-get (car (plist-get (browser-gt-request "EVAL_IN_ACTIVE_TAB"
                                                 (list :tabId (plist-get tab :id) :code code))
                             :result))
             :result))

(defun my-youtube-subscriptions (callback errback)
  "Read the channels you subscribe to from your browser; give them to CALLBACK.
When they cannot be read within five minutes, or reading fails, call
ERRBACK with a message instead.  For `vidiot-gt-subscriptions-reader'."
  (unless (my-youtube-channels-tab)
    (browser-gt-browse-url "https://www.youtube.com/feed/channels"))
  (my-youtube--step #'my-youtube--start callback errback (+ (float-time) 300)))

(defun my-youtube--step (fn callback errback deadline)
  "Call FN with CALLBACK, ERRBACK and DEADLINE in a second, until it is done.
FN returns non-nil when it is done; nil means try again.  An error, or
DEADLINE passing, calls ERRBACK with a message instead."
  (run-with-timer
   1 nil
   (lambda ()
     (condition-case err
         (cond
          ((> (float-time) deadline)
           (funcall errback "the browser did not show your subscriptions in time"))
          ((not (funcall fn callback errback deadline))
           (my-youtube--step fn callback errback deadline)))
       (error (funcall errback (format "reading the page failed: %s"
                                       (error-message-string err))))))))

(defun my-youtube--start (callback errback deadline)
  "Start scrolling the channels tab, then read it for CALLBACK.
ERRBACK and DEADLINE are as for `my-youtube--step'.  Return nil when
the tab is not ready, or does not answer yet."
  (let ((tab (my-youtube-channels-tab)))
    (when (and (equal (plist-get tab :status) "complete")
               (member (my-youtube-eval tab my-youtube-scroll-js) '("started" "running")))
      (my-youtube--step (lambda (callback _errback _deadline) (my-youtube--read tab callback))
                        callback errback deadline)
      t)))

(defun my-youtube--read (tab callback)
  "Once TAB has scrolled to the end, read its channels and give them to CALLBACK.
Return nil while it is still scrolling, or does not answer."
  (when (equal (my-youtube-eval tab "String(!!(window.__vgScroll && window.__vgScroll.done))")
               "true")
    (let* ((length (string-to-number (my-youtube-eval tab my-youtube-read-js)))
           (json (mapconcat (lambda (start)
                              (my-youtube-eval tab (format "window.__vgData.slice(%d, %d)"
                                                           start (+ start 20000))))
                            (number-sequence 0 (1- length) 20000)
                            "")))
      (funcall callback
               (mapcar (lambda (c)
                         (list :title (gethash "title" c) :url (gethash "url" c)
                               :handle (gethash "handle" c)
                               :subscribers (gethash "subscribers" c)
                               :description (gethash "description" c)))
                       (json-parse-string json :array-type 'list)))
      t)))

(setq vidiot-gt-subscriptions-reader #'my-youtube-subscriptions)

;;; youtube-subscriptions-browser-gt.el ends here
