;;; slacko-tests.el --- tests for slacko -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2025-2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: October 19, 2025
;; Keywords: tools tests
;; Homepage: https://github.com/agzam/slacko.el
;; Package-Requires: ((emacs "29.4"))
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for Slack search functionality
;;
;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'slacko)
(require 'slacko-specs)

(defun slacko-tests--match (text &optional permalink &rest fields)
  "A search result saying TEXT at PERMALINK, the last part of its link.
FIELDS go over the usual ones."
  (let ((match (list (cons 'username "test")
                     (cons 'user "U123")
                     (cons 'text text)
                     (cons 'channel (list (cons 'id "C456") (cons 'name "general")
                                          (cons 'is_channel t)))
                     (cons 'ts "1738226435.123456")
                     (cons 'permalink (concat "https://workspace.slack.com/archives/C456/"
                                              (or permalink "p1"))))))
    (dolist (field fields)
      (setf (alist-get (car field) match) (cdr field)))
    match))

(defun slacko-tests--response (matches &optional page pages total)
  "A search response carrying MATCHES, PAGE of PAGES, TOTAL of them."
  `((ok . t)
    (messages . ((matches . ,matches)
                 (total . ,total)
                 (paging . ((page . ,(or page 1)) (pages . ,(or pages 1))))))))

;; each spec in a buffer of its own: a spec before may leave a search
;; buffer current, and which branch runs depends on the current mode
(describe "slacko--follow-link"
  (it "constructs correct https URL from slack path"
    (with-temp-buffer
      (let* ((test-path "//workspace.slack.com/archives/C123/p456")
             (expected-url "https://workspace.slack.com/archives/C123/p456"))
        (spy-on 'browse-url)
        ;; on macOS the real timer would close the browser's active tab
        (spy-on 'run-at-time)
        (slacko--follow-link test-path)
        (expect 'browse-url :to-have-been-called-with expected-url))))

  (it "does not close tab when inhibit is nil"
    (with-temp-buffer
      (let ((slacko-inhibit-redirect-browser-tab nil)
            (test-path "//workspace.slack.com/archives/C123/p456"))
        (spy-on 'browse-url)
        (spy-on 'run-at-time)
        (slacko--follow-link test-path)
        (expect 'run-at-time :not :to-have-been-called))))

  (it "schedules tab close on macOS when inhibit is true"
    (with-temp-buffer
      (let ((slacko-inhibit-redirect-browser-tab t)
            (system-type 'darwin)
            (test-path "//workspace.slack.com/archives/C123/p456"))
        (spy-on 'browse-url)
        (spy-on 'run-at-time)
        (slacko--follow-link test-path)
        (expect 'run-at-time :to-have-been-called))))

  (it "closes the redirect tab once, half a second later, and brings Slack up"
    (with-temp-buffer
      (let ((slacko-inhibit-redirect-browser-tab t)
            (slacko-browser-name "Brave Browser")
            (slacko-close-tab-delay 0.5)
            (system-type 'darwin))
        (spy-on 'browse-url)
        (spy-on 'run-at-time)
        (spy-on 'call-process)
        (slacko--follow-link "//workspace.slack.com/archives/C123/p456")
        (pcase-let ((`(,delay ,repeat ,function) (spy-calls-args-for 'run-at-time 0)))
          (expect (list delay repeat) :to-equal '(0.5 nil))
          (funcall function))
        (expect 'call-process :to-have-been-called-with
                "osascript" nil nil nil "-l" "JavaScript" "-e"
                (concat "Application(\"Brave Browser\").windows[0].activeTab.close();"
                        " Application('Slack').activate();")))))

  (it "does not schedule tab close on non-macOS systems"
    (with-temp-buffer
      (let ((slacko-inhibit-redirect-browser-tab t)
            (system-type 'gnu/linux)
            (test-path "//workspace.slack.com/archives/C123/p456"))
        (spy-on 'browse-url)
        (spy-on 'run-at-time)
        (slacko--follow-link test-path)
        (expect 'run-at-time :not :to-have-been-called))))

  (it "opens a message's thread from a search buffer, other links in the app"
    (spy-on 'slacko-thread-capture)
    (spy-on 'slacko--open-in-slack)
    (with-temp-buffer
      (slacko-search-mode)
      (slacko--follow-link "//team.slack.com/archives/C1/p1738226435123456")
      (slacko--follow-link "//team.slack.com/archives/C1"))
    (expect 'slacko-thread-capture
            :to-have-been-called-with "https://team.slack.com/archives/C1/p1738226435123456")
    (expect 'slacko--open-in-slack
            :to-have-been-called-with "https://team.slack.com/archives/C1")
    (expect (spy-calls-count 'slacko--open-in-slack) :to-equal 1)))

(describe "slacko--message-permalink-p"
  (it "tells a message's link from a conversation's"
    (expect (slacko--message-permalink-p "//team.slack.com/archives/C1/p1738226435123456")
            :to-be-truthy)
    (expect (slacko--message-permalink-p "//team.slack.com/archives/C1") :to-be nil)
    (expect (slacko--message-permalink-p "//team.slack.com/team/U1") :to-be nil)))

(describe "slacko-open-in-slack"
  (it "opens the slack: link at point as the https link it stands for"
    (spy-on 'slacko--open-in-slack)
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "see [[slack://team.slack.com/archives/C1/p1][the thread]] here")
      (goto-char 10)
      (slacko-open-in-slack))
    (expect 'slacko--open-in-slack
            :to-have-been-called-with "https://team.slack.com/archives/C1/p1"))

  (it "refuses another link, and text that is no link"
    (spy-on 'slacko--open-in-slack)
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "[[https://example.com][x]] plain")
      (goto-char 3)
      (expect (slacko-open-in-slack) :to-throw 'user-error)
      (goto-char (point-max))
      (expect (slacko-open-in-slack) :to-throw 'user-error))
    (expect 'slacko--open-in-slack :not :to-have-been-called)))

(describe "slacko--parse-result"
  (it "parses basic channel message"
    (let* ((match `((username . "john_doe")
                    (user . "U123")
                    (text . "Hello world")
                    (channel . ((id . "C456")
                               (name . "general")
                               (is_channel . t)
                               (is_group . nil)
                               (is_im . nil)
                               (is_mpim . nil)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/C456/p1738226435123456")
                    (thread_ts . nil)))
           (result (slacko--parse-result match)))
      (expect (plist-get result :author) :to-equal "john_doe")
      (expect (plist-get result :author-id) :to-equal "U123")
      (expect (plist-get result :channel-name) :to-equal "general")
      (expect (plist-get result :channel-id) :to-equal "C456")
      (expect (plist-get result :conversation-type) :to-equal "Channel")
      (expect (plist-get result :host) :to-equal "workspace.slack.com")
      (expect (plist-get result :permalink)
              :to-equal "slack://workspace.slack.com/archives/C456/p1738226435123456")
      (expect (plist-get result :text) :to-equal "Hello world")
      (expect (plist-get result :level) :to-equal 1)))

  (it "identifies DM conversation type"
    (let* ((match `((username . "alice")
                    (user . "U789")
                    (text . "Private message")
                    (channel . ((id . "D123")
                               (name . nil)
                               (is_channel . nil)
                               (is_group . nil)
                               (is_im . t)
                               (is_mpim . nil)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/D123/p1738226435123456")
                    (thread_ts . nil)))
           (result (slacko--parse-result match)))
      (expect (plist-get result :conversation-type) :to-equal "DM")))

  (it "identifies Group DM conversation type"
    (let* ((match `((username . "bob")
                    (user . "U999")
                    (text . "Group chat")
                    (channel . ((id . "G456")
                               (name . "group-dm")
                               (is_channel . nil)
                               (is_group . nil)
                               (is_im . nil)
                               (is_mpim . t)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/G456/p1738226435123456")
                    (thread_ts . nil)))
           (result (slacko--parse-result match)))
      (expect (plist-get result :conversation-type) :to-equal "Group DM")))

  (it "identifies Private Channel conversation type"
    (let* ((match `((username . "charlie")
                    (user . "U111")
                    (text . "Private channel")
                    (channel . ((id . "G789")
                               (name . "private-channel")
                               (is_channel . nil)
                               (is_group . t)
                               (is_im . nil)
                               (is_mpim . nil)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/G789/p1738226435123456")
                    (thread_ts . nil)))
           (result (slacko--parse-result match)))
      (expect (plist-get result :conversation-type) :to-equal "Private Channel")))

  (it "handles missing username gracefully"
    (let* ((match `((username . nil)
                    (user . "U123")
                    (text . "Message")
                    (channel . ((id . "C456")
                               (name . "general")
                               (is_channel . t)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/C456/p1738226435123456")))
           (result (slacko--parse-result match)))
      (expect (plist-get result :author) :to-equal "Unknown")))

  (it "handles empty-string username gracefully"
    (let* ((match `((username . "")
                    (user . "U123")
                    (text . "Message")
                    (channel . ((id . "C456")
                               (name . "general")
                               (is_channel . t)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/C456/p1738226435123456")))
           (result (slacko--parse-result match)))
      (expect (plist-get result :author) :to-equal "Unknown")))

  (it "handles missing timestamp gracefully"
    (let* ((match `((username . "dave")
                    (user . "U222")
                    (text . "Message")
                    (channel . ((id . "C456")
                               (name . "general")
                               (is_channel . t)))
                    (ts . nil)
                    (permalink . "https://workspace.slack.com/archives/C456/p1738226435123456")))
           (result (slacko--parse-result match)))
      (expect (plist-get result :ts) :to-equal nil)))

  (it "passes raw text without mrkdwn conversion"
    (let* ((match `((username . "eve")
                    (user . "U333")
                    (text . "Check `code` here")
                    (channel . ((id . "C456")
                               (name . "general")
                               (is_channel . t)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/C456/p1738226435123456")))
           (result (slacko--parse-result match)))
      ;; Text should be raw mrkdwn, NOT converted
      (expect (plist-get result :text) :to-equal "Check `code` here")))

  (it "passes raw files from API"
    (let* ((match `((username . "frank")
                    (user . "U444")
                    (text . "See file")
                    (channel . ((id . "C456")
                               (name . "general")
                               (is_channel . t)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/C456/p1738226435123456")
                    (files . (((name . "test.png")
                               (permalink . "https://files.slack.com/test.png")
                               (size . 1024)
                               (pretty_type . "PNG"))))))
           (result (slacko--parse-result match)))
      (expect (plist-get result :files) :not :to-be nil)
      (expect (alist-get 'name (car (plist-get result :files)))
              :to-equal "test.png")))

  (it "extracts reactions from API response"
    (let* ((match `((username . "grace")
                    (user . "U555")
                    (text . "Nice!")
                    (channel . ((id . "C456")
                               (name . "general")
                               (is_channel . t)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/C456/p1738226435123456")
                    (reactions . (((name . "thumbsup") (count . 3))
                                  ((name . "heart") (count . 1))))))
           (result (slacko--parse-result match)))
      (expect (plist-get result :reactions) :not :to-be nil)
      (expect (length (plist-get result :reactions)) :to-equal 2)))

  (it "extracts share-info for shared messages"
    (let* ((match `((username . "hank")
                    (user . "U666")
                    (text . "")
                    (channel . ((id . "C456")
                               (name . "general")
                               (is_channel . t)))
                    (ts . "1738226435.123456")
                    (permalink . "https://workspace.slack.com/archives/C456/p1738226435123456")
                    (attachments . (((is_share . t)
                                     (author_name . "original_user")
                                     (author_id . "U999")
                                     (channel_id . "C789")
                                     (from_url . "https://workspace.slack.com/archives/C789/p1738000000000000")
                                     (text . "Original message"))))))
           (result (slacko--parse-result match)))
      (expect (plist-get result :share-info) :not :to-be nil)
      (expect (plist-get (plist-get result :share-info) :author-name)
              :to-equal "original_user")
      ;; Falls back to attachment text when main text is empty
      (expect (plist-get result :text) :to-equal "Original message")))

  (it "shares nothing for an attachment that is no share, such as a link preview"
    (let ((result (slacko--parse-result
                   (slacko-tests--match "see https://x.com" nil
                                        '(attachments . (((title . "X") (from_url . "https://x.com")
                                                          (text . "preview"))))))))
      (expect (plist-get result :share-info) :to-be nil)
      (expect (plist-get result :text) :to-equal "see https://x.com")))

  ;; json-read gives JSON false as :json-false, which is not nil
  (it "shares nothing for an attachment Slack marks as no share"
    (expect (plist-get (slacko--parse-result
                        (slacko-tests--match "hi" nil
                                             '(attachments . (((is_share . :json-false)
                                                               (text . "preview"))))))
                       :share-info)
            :to-be nil))

  (it "parses a result that holds nothing but a conversation"
    (expect (slacko--parse-result '((channel . ((id . "C1")))))
            :to-equal '(:author "Unknown" :author-id nil :text "" :ts nil :permalink ""
                        :level 1 :files nil :reactions nil :host nil :channel-name nil
                        :channel-id "C1" :conversation-type "Unknown" :share-info nil)))

  (it "turns any search result into a message the renderer takes"
    (stest/checking 'slacko--parse-result '(:spec-test-check/opts (:num-tests 100)))))

(describe "slacko--render-match"
  (it "returns what the reactions filler needs for the message"
    (with-temp-buffer
      (spy-on 'slacko-render-resolve-user-mentions :and-call-fake
              (lambda (_host text) text))
      (spy-on 'slacko-render-resolve-channel-mentions :and-call-fake
              (lambda (_host text) text))
      (let ((registration
             (slacko--render-match
              `((username . "test")
                (user . "U123")
                (text . "hi")
                (channel . ((id . "C456") (name . "general") (is_channel . t)))
                (ts . "1738226435.123456")
                (permalink . "https://workspace.slack.com/archives/C456/p123")))))
        (expect (nth 0 registration) :to-equal "workspace.slack.com")
        (expect (nth 1 registration) :to-equal "C456")
        (expect (nth 2 registration) :to-equal "1738226435.123456")
        (expect (marker-position (nth 3 registration)) :to-be-truthy)
        (expect (buffer-string) :to-match "hi"))))

  (it "returns nil for a message Slack says has no reactions"
    (with-temp-buffer
      (spy-on 'slacko-render-resolve-user-mentions :and-call-fake
              (lambda (_host text) text))
      (spy-on 'slacko-render-resolve-channel-mentions :and-call-fake
              (lambda (_host text) text))
      (expect (slacko--render-match
               `((username . "test")
                 (user . "U123")
                 (text . "hi")
                 (no_reactions . t)
                 (channel . ((id . "C456") (name . "general") (is_channel . t)))
                 (ts . "1738226435.123456")
                 (permalink . "https://workspace.slack.com/archives/C456/p123")))
              :to-be nil))))

(describe "slacko--display-results"
  (after-each
    ;; the buffer it switches to stays current for the specs after it
    (when-let* ((buffer (get-buffer slacko-search-buffer-name)))
      (kill-buffer buffer)))

  (it "replaces what the buffer showed, and shows it from the top"
    (let ((slacko--current-host "workspace.slack.com")
          (slacko--current-query "budget")
          (slacko--current-page nil)
          (slacko--total-pages nil))
      (spy-on 'slacko-reactions-setup)
      ;; the buffer of an earlier search: read-only, with reactions pending
      (with-current-buffer (get-buffer-create slacko-search-buffer-name)
        (slacko-search-mode)
        (let ((inhibit-read-only t))
          (insert "stale text"))
        (slacko-reactions-register "workspace.slack.com" "C1" "1.0" (point-min)))
      (slacko--display-results (slacko-tests--response nil))
      (with-current-buffer slacko-search-buffer-name
        (expect slacko-reactions--entries :to-be nil)
        (expect (buffer-string)
                :to-match
                (concat "\\`#\\+TITLE: Slack Search Results for: budget\n"
                        "#\\+DATE: [0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [0-9:]\\{8\\}\n\n"
                        "Total results: 0\n\n\\'"))
        (expect major-mode :to-be 'slacko-search-mode)
        (expect slacko-render-host :to-equal "workspace.slack.com")
        (expect (point) :to-equal (point-min))
        (expect (list slacko--current-page slacko--total-pages) :to-equal '(1 1)))
      (expect (window-buffer (selected-window)) :to-be (get-buffer slacko-search-buffer-name))
      (expect (window-start (selected-window)) :to-equal 1)))

  (it "shows a new search from the top in a window that had scrolled down"
    (let ((slacko--current-host "workspace.slack.com")
          (matches (mapcar (lambda (i) (slacko-tests--match (format "message %d" i)
                                                            (format "p%d" i)))
                           (number-sequence 1 8)))
          (original (window-buffer (selected-window))))
      (spy-on 'slacko-reactions-setup)
      (slacko--display-results (slacko-tests--response matches))
      (set-window-start (selected-window) 300)
      (switch-to-buffer original)
      (slacko--display-results (slacko-tests--response matches))
      (expect (window-start (selected-window)) :to-equal 1)))

  (it "keeps the indentation of what a message says"
    (let ((slacko--current-host "workspace.slack.com"))
      (spy-on 'slacko-reactions-setup)
      (slacko--display-results (slacko-tests--response (list (slacko-tests--match "a\n  b"))))
      (with-current-buffer slacko-search-buffer-name
        (expect major-mode :to-be 'slacko-search-mode)
        (expect (buffer-string) :to-match "\na\n  b\n"))))

  (it "appends a page below the one shown, leaving point where it was"
    (let ((slacko--current-host "workspace.slack.com")
          (slacko--current-query "budget")
          (slacko--current-page nil)
          (slacko--total-pages nil))
      (spy-on 'slacko-reactions-setup)
      (spy-on 'slacko--load-next-page)
      (slacko--display-results
       (slacko-tests--response (list (slacko-tests--match "first message")) 1 2 2))
      (with-current-buffer slacko-search-buffer-name
        (goto-char (point-min))
        (forward-line 2)
        (let ((point (point)))
          (slacko--display-results
           (slacko-tests--response (list (slacko-tests--match "second message" "p2")) 2 2 2)
           t)
          (expect (point) :to-equal point)
          (expect (buffer-string) :to-match "first message\\(.\\|\n\\)*second message\n\n\\'")
          (expect (how-many "^#\\+TITLE" (point-min) (point-max)) :to-equal 1)
          (expect (list slacko--current-page slacko--total-pages) :to-equal '(2 2))))))

  (it "fetches the page after an appended one, while there is one"
    (let ((slacko--current-host "workspace.slack.com"))
      (spy-on 'slacko-reactions-setup)
      (spy-on 'slacko--load-next-page)
      (slacko--display-results (slacko-tests--response nil 1 3))
      (expect 'slacko--load-next-page :not :to-have-been-called)
      (slacko--display-results (slacko-tests--response nil 2 3) t)
      (expect (spy-calls-count 'slacko--load-next-page) :to-equal 1)
      (slacko--display-results (slacko-tests--response nil 3 3) t)
      (expect (spy-calls-count 'slacko--load-next-page) :to-equal 1)))

  (it "registers only the messages whose reactions are missing"
    (let ((slacko--current-host "workspace.slack.com"))
      (spy-on 'slacko-reactions-setup)
      (slacko--display-results
       (slacko-tests--response
        (list (slacko-tests--match "with reactions" "p1"
                                   '(reactions . (((name . "eyes") (count . 1)))))
              (slacko-tests--match "without" "p2"))))
      (with-current-buffer slacko-search-buffer-name
        (expect (length slacko-reactions--entries) :to-equal 1))))

  (it "handles successful response with matches"
    (let* ((slacko--current-host "workspace.slack.com")
           (response `((ok . t)
                       (messages . ((matches . (((username . "test")
                                                  (user . "U123")
                                                  (text . "test message")
                                                  (channel . ((id . "C456")
                                                             (name . "general")
                                                             (is_channel . t)))
                                                  (ts . "1738226435.123456")
                                                  (permalink . "https://workspace.slack.com/archives/C456/p123"))))
                                    (total . 1)
                                    (paging . ((page . 1)
                                              (pages . 1)))))
                       (query . "test"))))
      ;; Stub to avoid API calls
      (spy-on 'slacko-reactions-setup)
      (spy-on 'slacko-render-resolve-user-mentions :and-call-fake
              (lambda (_host text) text))
      (spy-on 'slacko-render-resolve-channel-mentions :and-call-fake
              (lambda (_host text) text))
      (slacko--display-results response)
      (with-current-buffer slacko-search-buffer-name
        (let ((content (buffer-string)))
          (expect content :to-match "#\\+TITLE: Slack Search Results")
          (expect content :to-match "Total results: 1")
          (expect content :to-match "test message")))))

  (it "handles zero total gracefully"
    (let* ((slacko--current-host "workspace.slack.com")
           (response `((ok . t)
                       (messages . ((matches . nil)
                                    (total . 0)
                                    (paging . ((page . 1)
                                              (pages . 1))))))))
      (spy-on 'slacko-reactions-setup)
      (slacko--display-results response)
      (with-current-buffer slacko-search-buffer-name
        (let ((content (buffer-string)))
          (expect content :to-match "Total results: 0")))))

  (it "leaves reactions to be filled in rather than fetching them"
    (let* ((slacko--current-host "workspace.slack.com")
           (response `((ok . t)
                       (messages . ((matches . (((username . "test")
                                                  (user . "U123")
                                                  (text . "test message")
                                                  (channel . ((id . "C456")
                                                             (name . "general")
                                                             (is_channel . t)))
                                                  (ts . "1738226435.123456")
                                                  (permalink . "https://workspace.slack.com/archives/C456/p123"))))
                                    (total . 1)
                                    (paging . ((page . 1) (pages . 1))))))))
      (spy-on 'slacko-creds-api-request)
      (spy-on 'slacko-creds-api-request-async)
      (spy-on 'slacko-reactions-setup)
      (spy-on 'slacko-render-resolve-user-mentions :and-call-fake
              (lambda (_host text) text))
      (spy-on 'slacko-render-resolve-channel-mentions :and-call-fake
              (lambda (_host text) text))
      (slacko--display-results response)
      (expect 'slacko-creds-api-request :not :to-have-been-called)
      (expect 'slacko-creds-api-request-async :not :to-have-been-called)
      (expect 'slacko-reactions-setup :to-have-been-called)
      (with-current-buffer slacko-search-buffer-name
        (expect (length slacko-reactions--entries) :to-equal 1)
        (expect (plist-get (car slacko-reactions--entries) :channel)
                :to-equal "C456"))))

  (it "handles error response"
    (let* ((response `((ok . nil)
                       (error . "invalid_auth"))))
      (spy-on 'message)
      (slacko--display-results response)
      (expect 'message :to-have-been-called-with
              "Slack search failed: %s" "invalid_auth"))))

(describe "slacko-search"
  (it "runs a Consult session when Consult is installed"
    (spy-on 'slacko--consult-available-p :and-return-value t)
    (spy-on 'slacko-consult--search)
    (spy-on 'slacko--search-buffer)
    (spy-on 'read-string)
    (slacko-search nil "team.slack.com")
    (expect 'slacko-consult--search :to-have-been-called-with nil "team.slack.com")
    (expect 'slacko--search-buffer :not :to-have-been-called)
    (expect 'read-string :not :to-have-been-called))

  (it "asks for the query and fills a buffer without Consult"
    (spy-on 'slacko--consult-available-p :and-return-value nil)
    (spy-on 'slacko--search-buffer)
    (spy-on 'read-string :and-return-value "budget")
    (slacko-search nil "team.slack.com")
    (expect 'read-string :to-have-been-called-with "Search Slack: ")
    (expect 'slacko--search-buffer :to-have-been-called-with
            "budget" "team.slack.com"))

  (it "keeps taking a query from lisp callers"
    (spy-on 'slacko--consult-available-p :and-return-value nil)
    (spy-on 'slacko--search-buffer)
    (spy-on 'read-string)
    (slacko-search "budget" "team.slack.com")
    (expect 'read-string :not :to-have-been-called)
    (expect 'slacko--search-buffer :to-have-been-called-with
            "budget" "team.slack.com"))

  (it "asks which workspace to search only with a prefix argument"
    (spy-on 'slacko--prompt-host :and-return-value "chosen.slack.com")
    (spy-on 'slacko--consult-available-p :and-return-value t)
    (spy-on 'slacko-consult--search)
    (let ((current-prefix-arg '(4)))
      (call-interactively #'slacko-search))
    (expect 'slacko-consult--search :to-have-been-called-with
            nil "chosen.slack.com")
    (spy-on 'slacko--prompt-host)
    (call-interactively #'slacko-search)
    (expect 'slacko--prompt-host :not :to-have-been-called)))

(describe "slacko--search-buffer"
  (it "requests the first page and displays what comes back"
    (let ((slacko--current-page 7)
          (slacko--total-pages 9)
          (slacko--loading t)
          (slacko--current-host nil)
          (slacko--current-query nil))
      (spy-on 'slacko--make-request :and-return-value '((ok . t)))
      (spy-on 'slacko--display-results)
      (slacko--search-buffer "budget" "team.slack.com")
      (expect 'slacko--make-request :to-have-been-called-with "budget" 1)
      (expect 'slacko--display-results :to-have-been-called-with '((ok . t)) nil)
      (expect (list slacko--current-host slacko--current-query slacko--current-page
                    slacko--total-pages slacko--loading)
              :to-equal '("team.slack.com" "budget" 1 nil nil))))

  (it "displays nothing when the request failed"
    (spy-on 'slacko--make-request :and-return-value nil)
    (spy-on 'slacko--display-results)
    (slacko--search-buffer "budget")
    (expect 'slacko--display-results :not :to-have-been-called)))

(describe "slacko--available-hosts"
  :var (searches)
  (before-each
    (setq searches nil))

  (it "returns hosts from auth-source"
    (spy-on 'auth-source-search :and-call-fake
            (lambda (&rest spec)
              (push (list auth-sources auth-source-cache-expiry spec) searches)
              '((:host "teamA.slack.com") (:user "token") (:host "teamB.slack.com"))))
    (let ((slacko-creds-gpg-file "/tmp/fake.gpg")
          (slacko-creds--legacy-gpg-file "/tmp/other.gpg"))
      (expect (slacko--available-hosts)
              :to-equal '("teamA.slack.com" "teamB.slack.com"))
      (expect searches :to-equal '((("/tmp/fake.gpg") nil (:user "token" :max 10))))))

  (it "reads the legacy credentials file too, when it is another file"
    ;; no .gpg names: writing one would make EPA ask for a recipient
    (let* ((dir (make-temp-file "slacko-test-" t))
           (slacko-creds-gpg-file (expand-file-name "new.netrc" dir))
           (slacko-creds--legacy-gpg-file (expand-file-name "old.netrc" dir)))
      (unwind-protect
          (progn
            (write-region "" nil slacko-creds--legacy-gpg-file nil 'silent)
            (spy-on 'auth-source-search :and-call-fake
                    (lambda (&rest _) (push auth-sources searches) '((:host "a.slack.com"))))
            (slacko--available-hosts)
            (let ((slacko-creds-gpg-file slacko-creds--legacy-gpg-file))
              (slacko--available-hosts))
            (expect (reverse searches)
                    :to-equal (list (list slacko-creds-gpg-file slacko-creds--legacy-gpg-file)
                                    (list slacko-creds--legacy-gpg-file))))
        (delete-directory dir t))))

  (it "auto-refreshes when no hosts found"
    (let ((call-count 0)
          (slacko-creds-gpg-file "/tmp/fake.gpg")
          (slacko-creds--legacy-gpg-file "/tmp/other.gpg")
          (slacko-creds--last-refresh-time nil))
      (spy-on 'auth-source-search :and-call-fake
              (lambda (&rest spec)
                (push (list auth-source-cache-expiry spec) searches)
                (setq call-count (1+ call-count))
                (if (= call-count 1) nil
                  '((:host "refreshed.slack.com") (:user "token")))))
      (spy-on 'slacko-creds-refresh)
      (spy-on 'message)
      (expect (slacko--available-hosts)
              :to-equal '("refreshed.slack.com"))
      (expect 'slacko-creds-refresh :to-have-been-called)
      (expect 'message :to-have-been-called-with "No workspaces found, refreshing credentials...")
      (expect searches :to-equal '((nil (:user "token" :max 10)) (nil (:user "token" :max 10))))))

  (it "refreshes at most once a minute"
    (let ((slacko-creds-gpg-file "/tmp/fake.gpg")
          (slacko-creds--legacy-gpg-file "/tmp/other.gpg"))
      (spy-on 'auth-source-search)
      (spy-on 'slacko-creds-refresh)
      (let ((slacko-creds--last-refresh-time (time-subtract nil 30)))
        (expect (slacko--available-hosts) :to-be nil))
      ;; the clock is faked around the call alone: buttercup times specs with it
      (let ((slacko-creds--last-refresh-time (current-time)))
        (expect (cl-letf (((symbol-function 'time-subtract) (lambda (&rest _) 60)))
                  (slacko--available-hosts))
                :to-be nil)
        (expect 'slacko-creds-refresh :not :to-have-been-called)
        (cl-letf (((symbol-function 'time-subtract) (lambda (&rest _) 60.5)))
          (slacko--available-hosts))
        (expect 'slacko-creds-refresh :to-have-been-called)))))

(describe "slacko--prompt-host"
  (it "returns the only host without prompting"
    (spy-on 'slacko--available-hosts :and-return-value '("only.slack.com"))
    (spy-on 'completing-read)
    (expect (slacko--prompt-host) :to-equal "only.slack.com")
    (expect 'completing-read :not :to-have-been-called))

  (it "prompts when multiple hosts available"
    (spy-on 'slacko--available-hosts :and-return-value
            '("teamA.slack.com" "teamB.slack.com"))
    (spy-on 'completing-read :and-return-value "teamB.slack.com")
    (expect (slacko--prompt-host) :to-equal "teamB.slack.com")
    (expect 'completing-read :to-have-been-called-with
            "Slack workspace: " '("teamA.slack.com" "teamB.slack.com") nil t))

  (it "errors when no hosts available"
    (spy-on 'slacko--available-hosts :and-return-value nil)
    (expect (slacko--prompt-host) :to-throw 'error)))

(describe "slacko--default-host"
  (it "prefers slacko-default-host when set"
    (let ((slacko-default-host "custom.slack.com"))
      (spy-on 'slacko--available-hosts)
      (expect (slacko--default-host) :to-equal "custom.slack.com")
      (expect 'slacko--available-hosts :not :to-have-been-called)))

  (it "falls back to first available host"
    (let ((slacko-default-host nil))
      (spy-on 'slacko--available-hosts :and-return-value
              '("first.slack.com" "second.slack.com"))
      (expect (slacko--default-host) :to-equal "first.slack.com")))

  (it "errors when no hosts available"
    (let ((slacko-default-host nil))
      (spy-on 'slacko--available-hosts :and-return-value nil)
      (expect (slacko--default-host) :to-throw 'error))))

(describe "slacko--load-next-page"
  (it "asks for the page after the current one and appends it"
    (let ((slacko--current-query "budget")
          (slacko--current-page 1)
          (slacko--loading nil)
          (loading-while-asked 'not-asked))
      (spy-on 'slacko--make-request :and-call-fake
              (lambda (&rest _) (setq loading-while-asked slacko--loading) '((ok . t))))
      (spy-on 'slacko--display-results)
      (slacko--load-next-page)
      (expect 'slacko--make-request :to-have-been-called-with "budget" 2)
      (expect 'slacko--display-results :to-have-been-called-with '((ok . t)) t)
      (expect loading-while-asked :to-be t)
      (expect slacko--loading :to-be nil)))

  (it "asks nothing while a page is on its way, and shows nothing that failed"
    (let ((slacko--current-query "budget")
          (slacko--current-page 1)
          (slacko--loading t))
      (spy-on 'slacko--make-request)
      (slacko--load-next-page)
      (expect 'slacko--make-request :not :to-have-been-called))
    (let ((slacko--current-query "budget")
          (slacko--current-page 1)
          (slacko--loading nil))
      (spy-on 'slacko--make-request :and-return-value nil)
      (spy-on 'slacko--display-results)
      (slacko--load-next-page)
      (expect 'slacko--display-results :not :to-have-been-called))))

(describe "slacko--make-request"
  (it "searches the session's workspace, a page at a time"
    (let ((slacko--current-host "team.slack.com")
          (slacko-search-results-per-page 20))
      (spy-on 'slacko-creds-api-request :and-return-value '((ok . t)))
      (expect (slacko--make-request "budget" 3) :to-equal '((ok . t)))
      (expect 'slacko-creds-api-request :to-have-been-called-with
              "team.slack.com" "search.messages" '((query "budget") (count "20") (page "3")))))

  (it "searches the default workspace when the session names none"
    (let ((slacko--current-host nil))
      (spy-on 'slacko--default-host :and-return-value "default.slack.com")
      (spy-on 'slacko-creds-api-request)
      (slacko--make-request "q" 1)
      (expect (car (spy-calls-args-for 'slacko-creds-api-request 0))
              :to-equal "default.slack.com"))))

(describe "slacko--consult-available-p"
  (it "is t where Consult is installed, and nil where it is not"
    (assume (require 'consult nil t) "Consult is not installed")
    (expect (slacko--consult-available-p) :to-be t)
    ;; `require' as it behaves on an Emacs that never installed Consult
    (cl-letf* ((orig (symbol-function 'require))
               ((symbol-function 'require)
                (lambda (feature &optional filename noerror)
                  (if (eq feature 'consult)
                      (unless noerror (signal 'file-missing '("consult")))
                    (funcall orig feature filename noerror)))))
      (expect (slacko--consult-available-p) :to-be nil))))

(describe "slacko-search-mode-map"
  (it "follows the link at point with RET"
    (expect (lookup-key slacko-search-mode-map (kbd "RET"))
            :to-be #'org-open-at-point))

  (it "forces the Slack app with C-c C-o"
    (expect (lookup-key slacko-search-mode-map (kbd "C-c C-o"))
            :to-be #'slacko-open-in-slack))

  (it "binds no C-c LETTER, which is reserved for users"
    (expect (lookup-key slacko-search-mode-map (kbd "C-c o")) :to-be nil)))

;; Local Variables:
;; package-lint-main-file: "slacko.el"
;; read-symbol-shorthands: (("stest/" . "spec-test-"))
;; End:
;;; slacko-tests.el ends here
