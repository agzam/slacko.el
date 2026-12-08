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
(require 'slacko)

(describe "slacko--follow-link"
  (it "constructs correct https URL from slack path"
    (let* ((test-path "//workspace.slack.com/archives/C123/p456")
           (expected-url "https://workspace.slack.com/archives/C123/p456"))
      (spy-on 'browse-url)
      ;; on macOS the real timer would close the browser's active tab
      (spy-on 'run-at-time)
      (slacko--follow-link test-path)
      (expect 'browse-url :to-have-been-called-with expected-url)))

  (it "does not close tab when inhibit is nil"
    (let ((slacko-inhibit-redirect-browser-tab nil)
          (test-path "//workspace.slack.com/archives/C123/p456"))
      (spy-on 'browse-url)
      (spy-on 'run-at-time)
      (slacko--follow-link test-path)
      (expect 'run-at-time :not :to-have-been-called)))

  (it "schedules tab close on macOS when inhibit is true"
    (let ((slacko-inhibit-redirect-browser-tab t)
          (system-type 'darwin)
          (test-path "//workspace.slack.com/archives/C123/p456"))
      (spy-on 'browse-url)
      (spy-on 'run-at-time)
      (slacko--follow-link test-path)
      (expect 'run-at-time :to-have-been-called)))

  (it "does not schedule tab close on non-macOS systems"
    (let ((slacko-inhibit-redirect-browser-tab t)
          (system-type 'gnu/linux)
          (test-path "//workspace.slack.com/archives/C123/p456"))
      (spy-on 'browse-url)
      (spy-on 'run-at-time)
      (slacko--follow-link test-path)
      (expect 'run-at-time :not :to-have-been-called))))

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
      (expect (plist-get result :text) :to-equal "Original message"))))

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
    (expect 'read-string :to-have-been-called)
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
    (spy-on 'slacko--make-request :and-return-value '((ok . t)))
    (spy-on 'slacko--display-results)
    (slacko--search-buffer "budget" "team.slack.com")
    (expect 'slacko--make-request :to-have-been-called-with "budget" 1)
    (expect 'slacko--display-results :to-have-been-called-with '((ok . t)) nil)
    (expect slacko--current-host :to-equal "team.slack.com")
    (expect slacko--current-query :to-equal "budget"))

  (it "displays nothing when the request failed"
    (spy-on 'slacko--make-request :and-return-value nil)
    (spy-on 'slacko--display-results)
    (slacko--search-buffer "budget")
    (expect 'slacko--display-results :not :to-have-been-called)))

(describe "slacko--available-hosts"
  (it "returns hosts from auth-source"
    (spy-on 'auth-source-search :and-return-value
            '((:host "teamA.slack.com") (:host "teamB.slack.com")))
    (let ((slacko-creds-gpg-file "/tmp/fake.gpg")
          (slacko-creds--legacy-gpg-file "/tmp/other.gpg"))
      (expect (slacko--available-hosts)
              :to-equal '("teamA.slack.com" "teamB.slack.com"))))

  (it "auto-refreshes when no hosts found"
    (let ((call-count 0)
          (slacko-creds-gpg-file "/tmp/fake.gpg")
          (slacko-creds--legacy-gpg-file "/tmp/other.gpg")
          (slacko-creds--last-refresh-time nil))
      (spy-on 'auth-source-search :and-call-fake
              (lambda (&rest _)
                (setq call-count (1+ call-count))
                (if (= call-count 1) nil
                  '((:host "refreshed.slack.com")))))
      (spy-on 'slacko-creds-refresh)
      (expect (slacko--available-hosts)
              :to-equal '("refreshed.slack.com"))
      (expect 'slacko-creds-refresh :to-have-been-called))))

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
    (expect 'completing-read :to-have-been-called))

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
;; End:
;;; slacko-tests.el ends here
