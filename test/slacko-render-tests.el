;;; slacko-render-tests.el --- tests for slacko-render -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2025-2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: February 19, 2026
;; Keywords: tools tests
;; Homepage: https://github.com/agzam/slacko.el
;; Package-Requires: ((emacs "29.4"))
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for the unified message rendering module.
;;
;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'slacko-render)
(require 'slacko-specs)

(defun slacko-render-tests--response-buffer (body)
  "Buffer holding an HTTP response with BODY, point at its end."
  (let ((buffer (generate-new-buffer " *slacko-render-test-response*")))
    (with-current-buffer buffer
      (set-buffer-multibyte nil)
      (insert "HTTP/1.1 200 OK\r\nContent-Type: image/png\r\n\r\n" body))
    buffer))

;;; Buffer state

(describe "slacko-render-host"
  (it "survives the major-mode change that sets the buffer up"
    (with-temp-buffer
      (setq slacko-render-host "foo.slack.com")
      (kill-all-local-variables)
      (expect slacko-render-host :to-equal "foo.slack.com"))))

;;; Timestamp

(describe "slacko-render-format-timestamp"
  (it "formats a valid timestamp"
    (let ((slacko-render-timestamp-format "%Y-%m-%d %H:%M"))
      (expect (slacko-render-format-timestamp "1738226435.123456")
              :to-match "^[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [0-9]\\{2\\}:[0-9]\\{2\\}$")))

  (it "returns nil for nil input"
    (expect (slacko-render-format-timestamp nil) :to-be nil))

  (it "returns nil for non-string input"
    (expect (slacko-render-format-timestamp 12345) :to-be nil))

  (it "respects custom format"
    (let ((slacko-render-timestamp-format "%b %d at %I:%M %p"))
      (expect (slacko-render-format-timestamp "1738226435.123456")
              :to-match "at"))))

;;; Author Link

(describe "slacko-render--build-author-link"
  (it "builds org link when host and author-id available"
    (let ((link (slacko-render--build-author-link
                 "workspace.slack.com" "John" "U123")))
      (expect link :to-equal
              "[[slack://workspace.slack.com/team/U123][John]]")))

  (it "returns plain name when host is nil"
    (expect (slacko-render--build-author-link nil "John" "U123")
            :to-equal "John"))

  (it "returns plain name when author-id is nil"
    (expect (slacko-render--build-author-link "host" "John" nil)
            :to-equal "John"))

  (it "uses author-id when author is empty string"
    (expect (slacko-render--build-author-link
             "workspace.slack.com" "" "U123")
            :to-equal
            "[[slack://workspace.slack.com/team/U123][U123]]"))

  (it "uses author-id when author is nil"
    (expect (slacko-render--build-author-link
             "workspace.slack.com" nil "U123")
            :to-equal
            "[[slack://workspace.slack.com/team/U123][U123]]"))

  (it "falls back to Unknown when both author and author-id are nil"
    (expect (slacko-render--build-author-link "host" nil nil)
            :to-equal "Unknown"))

  (it "falls back to Unknown when author is empty and no author-id"
    (expect (slacko-render--build-author-link "host" "" nil)
            :to-equal "Unknown")))

;;; Channel Link

(describe "slacko-render--build-channel-link"
  (it "builds channel link for regular channel"
    (let ((link (slacko-render--build-channel-link
                 "workspace.slack.com" "general" "C456" "Channel")))
      (expect link :to-equal
              "[[slack://workspace.slack.com/archives/C456][#general]]")))

  (it "uses conversation type for DMs"
    (let ((link (slacko-render--build-channel-link
                 "workspace.slack.com" nil "D123" "DM")))
      (expect link :to-equal
              "[[slack://workspace.slack.com/archives/D123][DM]]")))

  (it "uses conversation type for Group DM"
    (let ((link (slacko-render--build-channel-link
                 "workspace.slack.com" "group-dm" "G456" "Group DM")))
      (expect link :to-equal
              "[[slack://workspace.slack.com/archives/G456][Group DM]]")))

  (it "returns nil when host is missing"
    (expect (slacko-render--build-channel-link nil "general" "C456" "Channel")
            :to-be nil))

  (it "returns nil when channel-id is missing"
    (expect (slacko-render--build-channel-link "host" "general" nil "Channel")
            :to-be nil)))

(describe "slacko-render--build-channel-link"
  (it "says unknown for a channel without a name"
    (expect (slacko-render--build-channel-link "host" nil "C456" "Channel")
            :to-equal "[[slack://host/archives/C456][#unknown]]")))

;;; File Size

(describe "slacko-render--format-file-size"
  (it "changes unit at a kibibyte and at a mebibyte"
    (expect (slacko-render--format-file-size 1023) :to-equal "1023 B")
    (expect (slacko-render--format-file-size 1024) :to-equal "1.0 KB")
    (expect (slacko-render--format-file-size (1- (* 1024 1024))) :to-equal "1024.0 KB")
    (expect (slacko-render--format-file-size (* 1024 1024)) :to-equal "1.0 MB"))

  (it "reads back as the size, to the precision it shows"
    (tc/checking "file size" 200
        [size (gen/one-of [(gen/choose 0 4096)
                           (gen/choose 0 (* 4 1024 1024))
                           (gen/choose 0 (* 64 1024 1024 1024))])]
      ;; half a shown digit off at most: 1280 B shows as 1.2 KB, rounded half to even
      (pcase-let* ((`(,number ,unit) (split-string (slacko-render--format-file-size size) " "))
                   (scale (pcase unit ("B" 1) ("KB" 1024) ("MB" (* 1024 1024)))))
        (expect (abs (- (* (string-to-number number) scale) size))
                :to-be-weakly-less-than (* 0.0500001 scale)))))

  (it "returns empty for nil"
    (expect (slacko-render--format-file-size nil) :to-equal "")))

;;; User Mention Resolution

(describe "slacko-render-resolve-user-mentions"
  (it "returns text unchanged when host is nil"
    (expect (slacko-render-resolve-user-mentions nil "Hello <@U123>!")
            :to-equal "Hello <@U123>!"))

  (it "returns text unchanged when no mentions"
    (expect (slacko-render-resolve-user-mentions "host" "Hello world")
            :to-equal "Hello world"))

  (it "returns nil unchanged"
    (expect (slacko-render-resolve-user-mentions "host" nil)
            :to-be nil))

  (it "resolves mentions using cache"
    ;; an id with letters in a row, as Slack's are: replace-match would
    ;; otherwise upcase the name to match the all-caps id it replaces
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (puthash "host:U026NQLSBLH" "Alice" slacko-render--user-cache)
      (expect (slacko-render-resolve-user-mentions "host" "Hi <@U026NQLSBLH>!")
              :to-equal "Hi @Alice!")))

  (it "resolves multiple mentions"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (puthash "host:U123" "Alice" slacko-render--user-cache)
      (puthash "host:U456" "Bob" slacko-render--user-cache)
      (expect (slacko-render-resolve-user-mentions
               "host" "<@U123> and <@U456>")
              :to-equal "@Alice and @Bob")))

  (it "keeps a backslash in a name"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (puthash "host:U123" "CORP\\jsmith" slacko-render--user-cache)
      (expect (slacko-render-resolve-user-mentions "host" "<@U123>")
              :to-equal "@CORP\\jsmith")))

  (it "resolves an Enterprise Grid user, whose id starts with W"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (puthash "host:W012A3CDE" "Grid User" slacko-render--user-cache)
      (expect (slacko-render-resolve-user-mentions "host" "hi <@W012A3CDE>")
              :to-equal "hi @Grid User")))

  (it "takes the name Slack sent with a mention, asking nobody"
    (spy-on 'slacko-creds-api-request)
    (expect (slacko-render-resolve-user-mentions "host" "hi <@U026NQLSBLH|alice>")
            :to-equal "hi @alice")
    (expect 'slacko-creds-api-request :not :to-have-been-called)))

(describe "slacko-render-resolve-broadcasts"
  (it "names a broadcast after its keyword, and a group by its label"
    (expect (slacko-render-resolve-broadcasts
             "<!here> <!channel> <!everyone> <!subteam^S0123|@infra> <!subteam^S0123>")
            :to-equal "@here @channel @everyone @infra @subteam"))

  (it "shows a date by the text Slack sent along"
    (expect (slacko-render-resolve-broadcasts "due <!date^1392734382^{date_short}|Feb 18, 2014>")
            :to-equal "due Feb 18, 2014"))

  (it "leaves text without broadcasts, and nil, as they are"
    (expect (slacko-render-resolve-broadcasts "a <https://x.com|link> & <@U1>")
            :to-equal "a <https://x.com|link> & <@U1>")
    (expect (slacko-render-resolve-broadcasts nil) :to-be nil)))

(defconst slacko-render-tests--mention-text
  (gen/fmap (lambda (parts) (string-join parts " "))
            (gen/list (gen/elements '("hi" "<@U026NQLSBLH>" "<@W012A3CDE>" "<@UAB12|al>"
                                      "<@UAB12|>" "<#C024BE7LR|general>" "<#C024BE7LR|>"
                                      "<#C024BE7LR>" "<#G0ABCDEF|secret>" "<!here>"
                                      "<!channel>" "<!subteam^S0123|@infra>" "<!subteam^S0123>"
                                      "<!date^1392734382^{date}|Feb 18>"))))
  "Words and every form of user, channel and broadcast mention Slack writes.")

(describe "resolving mentions"
  (it "resolves every mention whose name is known"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal))
          (slacko-render--channel-cache (make-hash-table :test 'equal)))
      (dolist (id '("U026NQLSBLH" "W012A3CDE" "UAB12"))
        (slacko-render-cache-user "host" id "someone"))
      (dolist (id '("C024BE7LR" "G0ABCDEF"))
        (slacko-render-cache-channel "host" `((id . ,id) (name . "chan"))))
      (spy-on 'slacko-creds-api-request)
      (tc/checking "mentions" 100 [text slacko-render-tests--mention-text]
        (expect (slacko-render-resolve-broadcasts
                 (slacko-render-resolve-channel-mentions
                  "host" (slacko-render-resolve-user-mentions "host" text)))
                :not :to-match "<[@#!]"))
      (expect 'slacko-creds-api-request :not :to-have-been-called))))

(describe "slacko-render-cache-user"
  (it "keeps no name for a person it cannot place, nor an empty one"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (expect (slacko-render-cache-user nil "U1" "Al") :to-be nil)
      (expect (slacko-render-cache-user "host" nil "Al") :to-be nil)
      (expect (slacko-render-cache-user "host" "U1" "") :to-be nil)
      (expect (hash-table-count slacko-render--user-cache) :to-equal 0))))

(describe "slacko-render-resolve-user"
  (it "asks users.info once and prefers the display name"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request :and-return-value
              '((ok . t) (user . ((name . "al") (real_name . "Alan Kay")
                                  (profile . ((display_name . "Al")))))))
      (expect (slacko-render-resolve-user "host" "U1") :to-equal "Al")
      (expect (slacko-render-resolve-user "host" "U1") :to-equal "Al")
      (expect (spy-calls-count 'slacko-creds-api-request) :to-equal 1)
      (expect (spy-calls-args-for 'slacko-creds-api-request 0)
              :to-equal '("host" "users.info" ((user "U1"))))))

  (it "falls back to the real name, then the user name, then the id"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request :and-call-fake
              (lambda (_host _endpoint params)
                (pcase (cadr (car params))
                  ("U1" '((ok . t) (user . ((name . "al") (real_name . "Alan Kay")
                                            (profile . ((display_name . "")))))))
                  ("U2" '((ok . t) (user . ((name . "bo") (real_name . "")))))
                  (_ '((ok . t) (user . ((name . ""))))))))
      (expect (slacko-render-resolve-user "host" "U1") :to-equal "Alan Kay")
      (expect (slacko-render-resolve-user "host" "U2") :to-equal "bo")
      (expect (slacko-render-resolve-user "host" "U3") :to-equal "U3")))

  (it "gives the id when Slack cannot be asked"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request :and-throw-error 'error)
      (expect (slacko-render-resolve-user "host" "U1") :to-equal "U1"))))

;;; Channel Mention Resolution

(describe "slacko-render-resolve-channel-mentions"
  (it "returns text unchanged when host is nil"
    (expect (slacko-render-resolve-channel-mentions
             nil "See <#C123|general>")
            :to-equal "See <#C123|general>"))

  (it "returns text unchanged when no mentions"
    (expect (slacko-render-resolve-channel-mentions "host" "Hello world")
            :to-equal "Hello world"))

  (it "uses inline name when provided"
    (expect (slacko-render-resolve-channel-mentions
             "host" "See <#C123|general>")
            :to-equal
            "See [[slack://host/archives/C123][#general]]"))

  (it "resolves empty name from cache"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (puthash "host:C024BE7LR" '((id . "C024BE7LR") (name . "random"))
               slacko-render--channel-cache)
      (expect (slacko-render-resolve-channel-mentions
               "host" "See <#C024BE7LR|>")
              :to-equal
              "See [[slack://host/archives/C024BE7LR][#random]]")))

  (it "resolves a mention without a name, and an old private channel's"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (puthash "host:C024BE7LR" '((id . "C024BE7LR") (name . "random"))
               slacko-render--channel-cache)
      (expect (slacko-render-resolve-channel-mentions
               "host" "See <#C024BE7LR> and <#G0ABCDEF|secret>")
              :to-equal
              (concat "See [[slack://host/archives/C024BE7LR][#random]]"
                      " and [[slack://host/archives/G0ABCDEF][#secret]]")))))

(describe "slacko-render-channel"
  (it "asks Slack once and remembers the answer"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request :and-return-value
              '((ok . t) (channel . ((id . "C123") (name . "general")))))
      (expect (slacko-render-channel "host" "C123")
              :to-equal '((id . "C123") (name . "general")))
      (expect (slacko-render-channel "host" "C123")
              :to-equal '((id . "C123") (name . "general")))
      (expect (spy-calls-count 'slacko-creds-api-request) :to-equal 1)
      (expect (spy-calls-args-for 'slacko-creds-api-request 0)
              :to-equal '("host" "conversations.info" ((channel "C123"))))))

  (it "returns nil when Slack cannot be asked"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request :and-throw-error 'error)
      (expect (slacko-render-channel "host" "C123") :to-be nil)))

  (it "asks nobody where a render must not block"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal))
          (slacko-render-resolve-mentions nil))
      (spy-on 'slacko-creds-api-request)
      (expect (slacko-render-channel "host" "C123") :to-be nil)
      (expect 'slacko-creds-api-request :not :to-have-been-called)))

  (it "returns nil when Slack has nothing to say"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request :and-return-value
              '((ok . :json-false) (error . "channel_not_found")))
      (expect (slacko-render-channel "host" "C123") :to-be nil)
      (expect (slacko-render-resolve-channel "host" "C123") :to-equal "C123"))))

(describe "slacko-render-cache-channel"
  (it "spares the lookup for a conversation already described"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request)
      (slacko-render-cache-channel "host" '((id . "C123") (name . "general")))
      (expect (slacko-render-resolve-channel "host" "C123") :to-equal "general")
      (expect 'slacko-creds-api-request :not :to-have-been-called)))

  (it "leaves what is cached alone"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (slacko-render-cache-channel "host" '((id . "C123") (name . "general")))
      (slacko-render-cache-channel "host" '((id . "C123") (name . "other")))
      (expect (slacko-render-resolve-channel "host" "C123") :to-equal "general")))

  (it "ignores a conversation without an id"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (expect (slacko-render-cache-channel "host" '((name . "general")))
              :to-be nil)
      (expect (hash-table-count slacko-render--channel-cache) :to-equal 0))))

(describe "slacko-render-cached-channel"
  (it "returns what is cached and asks nobody for the rest"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request)
      (slacko-render-cache-channel "host" '((id . "C123") (name . "general")))
      (expect (slacko-render-cached-channel "host" "C123")
              :to-equal '((id . "C123") (name . "general")))
      (expect (slacko-render-cached-channel "host" "C999") :to-be nil)
      (expect 'slacko-creds-api-request :not :to-have-been-called))))

(defun slacko-render-tests--answering (responses)
  "Spy `slacko-creds-api-request-async' to answer each request from RESPONSES.
RESPONSES maps a parameter value, such as a channel id, to the answer."
  (spy-on 'slacko-creds-api-request-async :and-call-fake
          (lambda (_host _endpoint params callback)
            (funcall callback (cdr (assoc (cadr (car params)) responses))))))

(describe "slacko-render-fetch-channels"
  (it "asks for every conversation at once and caches what Slack describes"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal))
          (continued nil))
      (slacko-render-tests--answering
       '(("C1" . ((ok . t) (channel . ((id . "C1") (name . "general")))))
         ("C2" . ((ok . :json-false) (error . "channel_not_found")))))
      (slacko-render-fetch-channels "host" '("C1" "C2")
                                    (lambda () (setq continued t)))
      (expect continued :to-be t)
      (expect (spy-calls-count 'slacko-creds-api-request-async) :to-equal 2)
      (expect (nth 1 (spy-calls-args-for 'slacko-creds-api-request-async 0))
              :to-equal "conversations.info")
      (expect (slacko-render-resolve-channel "host" "C1") :to-equal "general")
      (expect (slacko-render-cached-channel "host" "C2") :to-be nil)))

  (it "continues at once when there is nothing to ask"
    (let ((continued nil))
      (spy-on 'slacko-creds-api-request-async)
      (slacko-render-fetch-channels "host" nil (lambda () (setq continued t)))
      (expect continued :to-be t)
      (expect 'slacko-creds-api-request-async :not :to-have-been-called))))

(describe "slacko-render-fetch-users"
  (it "prefers the display name, then the real name, then the user name"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal))
          (continued nil))
      (slacko-render-tests--answering
       '(("U1" . ((ok . t) (user . ((name . "al")
                                    (profile . ((display_name . "Al")
                                                (real_name . "Alan Kay")))))))
         ("U2" . ((ok . t) (user . ((name . "bo")
                                    (profile . ((display_name . "")
                                                (real_name . "Bo Peep")))))))
         ("U3" . ((ok . t) (user . ((name . "cy") (profile . nil)))))
         ("U4" . nil)))
      (slacko-render-fetch-users "host" '("U1" "U2" "U3" "U4")
                                 (lambda () (setq continued t)))
      (expect continued :to-be t)
      (let ((args (spy-calls-args-for 'slacko-creds-api-request-async 0)))
        (expect (nth 1 args) :to-equal "users.info")
        (expect (nth 2 args) :to-equal '((user "U1"))))
      (expect (slacko-render-cached-user "host" "U1") :to-equal "Al")
      (expect (slacko-render-cached-user "host" "U2") :to-equal "Bo Peep")
      (expect (slacko-render-cached-user "host" "U3") :to-equal "cy")
      (expect (slacko-render-cached-user "host" "U4") :to-be nil))))

(describe "slacko-render--group-members"
  (it "reads the members out of the name Slack gives a group"
    (expect (slacko-render--group-members "mpdm-alice--bob--carol-1")
            :to-equal "alice, bob, carol"))

  (it "returns nil for anything else"
    (expect (slacko-render--group-members "general") :to-be nil)
    (expect (slacko-render--group-members nil) :to-be nil)))

(describe "slacko-render-conversation-label"
  (it "names a channel"
    (expect (slacko-render-conversation-label
             "host" '((id . "C1") (name . "general") (is_channel . t)))
            :to-equal "#general"))

  (it "names a one-to-one conversation after the other party"
    (spy-on 'slacko-render-resolve-user :and-return-value "natalie.see")
    (expect (slacko-render-conversation-label
             "host" '((id . "D1") (is_im . t) (user . "U090")))
            :to-equal "@natalie.see"))

  (it "takes the other party from the name when that is all there is"
    (spy-on 'slacko-render-resolve-user :and-call-fake
            (lambda (_host id) id))
    (expect (slacko-render-conversation-label
             "host" '((id . "D1") (is_im . t) (name . "U090")))
            :to-equal "@U090"))

  (it "names a group conversation after its members"
    (expect (slacko-render-conversation-label
             "host" '((id . "G1") (is_mpim . t)
                      (name . "mpdm-alice--bob--carol-1")))
            :to-equal "@alice, bob, carol"))

  (it "returns nil when there is no conversation to name"
    (expect (slacko-render-conversation-label "host" nil) :to-be nil)
    (expect (slacko-render-conversation-label "host" '((id . "C1"))) :to-be nil)))

;;; Message Rendering

(describe "slacko-render-message"
  :var (slacko-render-timestamp-format)
  (before-each
    (setq slacko-render-timestamp-format "%Y-%m-%d %H:%M")
    ;; Stub mention resolution to avoid API calls
    (spy-on 'slacko-render-resolve-user-mentions :and-call-fake
            (lambda (_host text) text))
    (spy-on 'slacko-render-resolve-channel-mentions :and-call-fake
            (lambda (_host text) text)))

  ;; org would read a group mention with a label as a link
  (it "writes broadcasts and group mentions as names"
    (with-temp-buffer
      (slacko-render-message
       '(:author "al" :text "<!here> ask <!subteam^S0123|@infra>" :ts nil
         :permalink "slack://h/p1" :level 1 :host "h"))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "* al | [[slack://h/p1][unknown date]]\n@here ask @infra\n\n")))

  (it "renders basic message with channel"
    (with-temp-buffer
      (let ((slacko-render-timestamp-format "%s.%3N"))
        (slacko-render-message
       '(:author "john_doe"
         :author-id "U123"
         :text "Hello world"
         :ts "1738226435.123456"
         :permalink "slack://workspace.slack.com/archives/C456/p123"
         :level 1
         :host "workspace.slack.com"
         :channel-name "general"
         :channel-id "C456"
         :conversation-type "Channel")))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal
              (concat "* [[slack://workspace.slack.com/team/U123][john_doe]]"
                      " | [[slack://workspace.slack.com/archives/C456][#general]]"
                      " | [[slack://workspace.slack.com/archives/C456/p123][1738226435.123]]\n"
                      "Hello world\n\n"))))

  (it "puts a message without a level at the top of the outline"
    (with-temp-buffer
      (slacko-render-message '(:author "al" :text "hi" :permalink "slack://h/p1"))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-match "\\`\\* al | ")))

  (it "says unknown date for a message without a timestamp"
    (with-temp-buffer
      (slacko-render-message '(:author "al" :text "hi" :permalink "slack://h/p1" :level 1))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "* al | [[slack://h/p1][unknown date]]\nhi\n\n")))

  (it "puts the share under the message's heading, whatever its level"
    (with-temp-buffer
      (let ((slacko-render-timestamp-format "%s"))
        (slacko-render-message
         '(:author "al" :text "look" :ts "1738226435.123456" :permalink "slack://h/p1"
           :level 2 :host "h"
           :share-info (:author-name "orig" :author-id "U9" :channel-id "C9"
                        :from-url "https://h/archives/C9/p1738000000123456"))))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal
              (concat "** al | [[slack://h/p1][1738226435]]\n"
                      "*** /Shared from [[slack://h/team/U9][orig]] | Posted in "
                      "[[slack://h/archives/C9][#C9]] | "
                      "[[slack://h/archives/C9/p1738000000123456][1738000000]]/\n"
                      "look\n\n"))))

  (it "renders a message as its own heading, a share as one below it"
    (let ((slacko-render-inline-images nil))
      (tc/checking "one heading" 100 [msg (s/gen :slacko/message)]
        (with-temp-buffer
          (delay-mode-hooks (org-mode))
          (slacko-render-message msg)
          (let ((level (plist-get msg :level)))
            (expect (org-element-map (org-element-parse-buffer) 'headline
                      (lambda (heading) (org-element-property :level heading)))
                    :to-equal
                    (cons level (and (plist-get (plist-get msg :share-info) :from-url)
                                     (list (1+ level))))))))))

  (it "renders any message the specs allow"
    (let ((slacko-render-inline-images nil))
      (with-temp-buffer
        (stest/checking 'slacko-render-message
                        '(:spec-test-check/opts (:num-tests 100))))))

  (it "renders message without channel"
    (with-temp-buffer
      (slacko-render-message
       '(:author "john_doe"
         :author-id "U123"
         :text "Thread reply"
         :ts "1738226435.123456"
         :permalink "slack://host/archives/C456/p123"
         :level 2
         :host "host"))
      (let ((output (buffer-string)))
        ;; Level 2 heading
        (expect output :to-match "^\\*\\* ")
        ;; No channel link
        (expect output :not :to-match "#general")
        ;; Text
        (expect output :to-match "Thread reply"))))

  (it "uses DM for conversation type in channel link"
    (with-temp-buffer
      (slacko-render-message
       '(:author "alice"
         :author-id "U789"
         :text "Private message"
         :ts "1738226435.123456"
         :permalink "slack://workspace.slack.com/archives/D123/p456"
         :level 1
         :host "workspace.slack.com"
         :channel-name nil
         :channel-id "D123"
         :conversation-type "DM"))
      (let ((output (buffer-string)))
        (expect output :to-match
                "\\[\\[slack://workspace.slack.com/archives/D123\\]\\[DM\\]\\]"))))

  (it "renders reactions"
    (with-temp-buffer
      (slacko-render-message
       `(:author "bob"
         :text "Nice!"
         :ts "1738226435.123456"
         :permalink "slack://host/archives/C456/p123"
         :level 1
         :host "host"
         :reactions (((name . "thumbsup") (count . 3))
                     ((name . "heart") (count . 1)))))
      (let ((output (buffer-string)))
        ;; count is preceded by a zero-width space (\u200B), not a regular space
        (expect output :to-match ":thumbsup:\u200B3")
        (expect output :to-match ":heart:\u200B1"))))

  (it "renders file attachments as links"
    (with-temp-buffer
      (let ((slacko-render-inline-images nil))
        (slacko-render-message
         `(:author "charlie"
           :text "See attached"
           :ts "1738226435.123456"
           :permalink "slack://host/archives/C456/p123"
           :level 1
           :host "host"
           :files (((name . "report.pdf")
                    (url_private . "https://files.slack.com/report.pdf")
                    (pretty_type . "PDF")
                    (size . 2048))))))
      (let ((output (buffer-string)))
        (expect output :to-match "report\\.pdf")
        (expect output :to-match "2\\.0 KB")
        (expect output :to-match "PDF"))))

  (it "handles missing author gracefully"
    (with-temp-buffer
      (slacko-render-message
       '(:text "Message"
         :ts "1738226435.123456"
         :permalink "slack://host/p123"
         :level 1))
      (let ((output (buffer-string)))
        (expect output :to-match "Unknown"))))

  (it "names an author with an empty name Unknown, still linking their id"
    (with-temp-buffer
      (slacko-render-message
       '(:author ""
         :author-id "U026NQLSBLH"
         :text "Message"
         :ts "1738226435.123456"
         :permalink "slack://host/p123"
         :level 1
         :host "host"))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-match "\\`\\* \\[\\[slack://host/team/U026NQLSBLH\\]\\[Unknown\\]\\] | ")))

  (it "converts mrkdwn to org"
    (with-temp-buffer
      (slacko-render-message
       '(:author "dave"
         :text "Check `code` here"
         :ts "1738226435.123456"
         :permalink "slack://host/p123"
         :level 1))
      (let ((output (buffer-string)))
        (expect output :to-match "~code~"))))

  (it "renders org heading at correct level"
    (with-temp-buffer
      (slacko-render-message
       '(:author "eve"
         :text "Test"
         :ts "1738226435.123456"
         :permalink "slack://host/p123"
         :level 3
         :host "host"))
      (let ((output (buffer-string)))
        (expect output :to-match "^\\*\\*\\* ")))))

(describe "slacko-render--insert-reactions"
  (it "inserts formatted reaction line"
    (with-temp-buffer
      (slacko-render--insert-reactions
       '(((name . "fire") (count . 5))
         ((name . "100") (count . 2))))
      ;; count is preceded by a zero-width space (\u200B) with display properties
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (expect text :to-equal ":fire:\u200B5  :100:\u200B2\n"))))

  (it "does nothing for nil reactions"
    (with-temp-buffer
      (slacko-render--insert-reactions nil)
      (expect (buffer-string) :to-equal ""))))

(describe "slacko-render--insert-files"
  (it "writes a line per file, with its size and type where known"
    (with-temp-buffer
      (let ((slacko-render-inline-images nil))
        (slacko-render--insert-files
         '(((name . "doc.pdf") (url_private . "https://files.slack.com/doc.pdf")
            (pretty_type . "PDF") (size . 512000))
           ((name . "notes") (permalink . "https://team.slack.com/files/F2") (size . 10))
           ((url_private . "https://files.slack.com/f3") (pretty_type . "Text"))
           ((name . "plain") (url_private . "https://files.slack.com/f4")))
         nil))
      (expect (buffer-string)
              :to-equal
              (concat "- [[https://files.slack.com/doc.pdf][doc.pdf]] (500.0 KB, PDF)\n"
                      "- [[https://team.slack.com/files/F2][notes]] (10 B)\n"
                      "- [[https://files.slack.com/f3][file]] (Text)\n"
                      "- [[https://files.slack.com/f4][plain]]\n"))))

  (it "names a file Slack gives no link for, a deleted one, without a link"
    (with-temp-buffer
      (let ((slacko-render-inline-images nil))
        (slacko-render--insert-files '(((id . "F1") (mode . "tombstone"))) nil))
      (expect (buffer-string) :to-equal "- file\n")))

  (it "shows an image inline, its link below it, and links what it cannot show"
    (spy-on 'slacko-render--insert-image :and-call-fake
            (lambda (file _host)
              (when (equal (alist-get 'name file) "shown.png")
                (insert "IMAGE\n")
                t)))
    (with-temp-buffer
      (let ((slacko-render-inline-images t))
        (slacko-render--insert-files
         '(((name . "shown.png") (mimetype . "image/png") (url_private . "u1"))
           ((name . "broken.png") (mimetype . "image/png") (url_private . "u2"))
           ((name . "doc.pdf") (mimetype . "application/pdf") (url_private . "u3")))
         "host"))
      (expect (buffer-string)
              :to-equal "IMAGE\n  /[[u1][shown.png]]/\n- [[u2][broken.png]]\n- [[u3][doc.pdf]]\n")
      (expect (spy-calls-count 'slacko-render--insert-image) :to-equal 2)))

  (it "links images while inline images are off or the workspace is unknown"
    (spy-on 'slacko-render--insert-image :and-return-value t)
    (with-temp-buffer
      (let ((slacko-render-inline-images nil))
        (slacko-render--insert-files '(((name . "a.png") (mimetype . "image/png") (url_private . "u"))) "host"))
      (let ((slacko-render-inline-images t))
        (slacko-render--insert-files '(((name . "b.png") (mimetype . "image/png") (url_private . "v"))) nil))
      (expect (buffer-string) :to-equal "- [[u][a.png]]\n- [[v][b.png]]\n")
      (expect 'slacko-render--insert-image :not :to-have-been-called))))

(describe "slacko-render--insert-share-info"
  (it "writes where the shared message came from as a sub-heading"
    (with-temp-buffer
      (let ((slacko-render-timestamp-format "%s.%3N"))
        (slacko-render--insert-share-info
         '(:author-name "orig" :author-id "U9" :channel-id "C9"
           :from-url "https://h.slack.com/archives/C9/p1738000000123456")
         "h.slack.com"))
      (expect (buffer-string)
              :to-equal
              (concat "** /Shared from [[slack://h.slack.com/team/U9][orig]]"
                      " | Posted in [[slack://h.slack.com/archives/C9][#C9]]"
                      " | [[slack://h.slack.com/archives/C9/p1738000000123456][1738000000.123]]/\n"))))

  (it "says Unknown and #unknown for what the share leaves out"
    (with-temp-buffer
      (let ((slacko-render-timestamp-format "%s"))
        (slacko-render--insert-share-info
         '(:author-id "U9" :from-url "https://h.slack.com/archives/C9/p1738000000123456")
         "h.slack.com"))
      (expect (buffer-string)
              :to-equal
              (concat "** /Shared from [[slack://h.slack.com/team/U9][Unknown]]"
                      " | Posted in #unknown"
                      " | [[slack://h.slack.com/archives/C9/p1738000000123456][1738000000]]/\n"))))

  (it "says unknown date for a link whose timestamp does not read"
    (with-temp-buffer
      (slacko-render--insert-share-info
       '(:author-name "orig" :from-url "https://h.slack.com/archives/C9/p12") nil)
      (expect (buffer-string)
              :to-equal
              (concat "** /Shared from orig | Posted in #unknown"
                      " | [[slack://h.slack.com/archives/C9/p12][unknown date]]/\n"))))

  (it "writes nothing without a link to the shared message"
    (with-temp-buffer
      (slacko-render--insert-share-info '(:author-name "orig") "h.slack.com")
      (slacko-render--insert-share-info
       '(:author-name "orig" :from-url "https://h.slack.com/files/F1") "h.slack.com")
      (slacko-render--insert-share-info nil "h.slack.com")
      (expect (buffer-string) :to-equal ""))))

(describe "slacko-render--image-url-for-file"
  (it "takes the 480 thumbnail, then the 360, the 720, then the file itself"
    (expect (slacko-render--image-url-for-file
             '((mimetype . "image/png") (thumb_360 . "t360") (thumb_480 . "t480")
               (thumb_720 . "t720") (url_private . "u")))
            :to-equal "t480")
    (expect (slacko-render--image-url-for-file
             '((mimetype . "image/png") (thumb_720 . "t720") (thumb_360 . "t360")
               (url_private . "u")))
            :to-equal "t360")
    (expect (slacko-render--image-url-for-file
             '((mimetype . "image/png") (thumb_720 . "t720") (url_private . "u")))
            :to-equal "t720")
    (expect (slacko-render--image-url-for-file '((mimetype . "image/png") (url_private . "u")))
            :to-equal "u"))

  (it "returns nil for a file that is no image"
    (expect (slacko-render--image-url-for-file
             '((mimetype . "application/pdf") (thumb_480 . "t480")))
            :to-be nil)
    (expect (slacko-render--image-url-for-file '((thumb_480 . "t480"))) :to-be nil)))

(describe "slacko-render--download-image"
  (it "fetches the image with the workspace's credentials and returns its bytes"
    (let (request buffer)
      (spy-on 'slacko-creds-get :and-call-fake
              (lambda (_host kind) (format "fake-%s" kind)))
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (url &rest args)
                (setq request (list url url-request-method url-request-extra-headers
                                    url-cookie-storage url-cookie-secure-storage args)
                      buffer (slacko-render-tests--response-buffer "PNGDATA"))))
      (expect (slacko-render--download-image "https://files.slack.com/x.png" "host")
              :to-equal "PNGDATA")
      (expect request
              :to-equal '("https://files.slack.com/x.png" "GET"
                          (("Authorization" . "Bearer fake-token")
                           ("Cookie" . "d=fake-cookie;"))
                          nil nil (t nil 15)))
      (expect (buffer-live-p buffer) :to-be nil)))

  (it "returns nil when the download fails"
    (spy-on 'slacko-creds-get :and-return-value "fake")
    (spy-on 'url-retrieve-synchronously :and-throw-error 'error)
    (expect (slacko-render--download-image "https://files.slack.com/x.png" "host")
            :to-be nil)
    (spy-on 'url-retrieve-synchronously :and-call-fake
            (lambda (&rest _)
              (let ((buffer (generate-new-buffer " *slacko-render-test-response*")))
                (with-current-buffer buffer (insert "HTTP/1.1 200 OK"))
                buffer)))
    (expect (slacko-render--download-image "https://files.slack.com/x.png" "host")
            :to-be nil)))

;; `assume' only cancels a spec from inside it: buttercup runs the spec
;; body even when a `before-each' assumption fails
(describe "slacko-render--insert-image"
  (it "inserts the image, with the file's name as its text"
    (assume (image-type-available-p 'pbm) "Emacs has no PBM support")
    (spy-on 'slacko-render--download-image :and-return-value "P1\n1 1\n1\n")
    (with-temp-buffer
      (expect (slacko-render--insert-image
               '((mimetype . "image/x-portable-bitmap") (thumb_480 . "t480") (name . "dot.pbm"))
               "host")
              :to-be t)
      (expect (buffer-substring-no-properties (point-min) (point-max)) :to-equal "[dot.pbm]\n")
      (let ((image (get-text-property (point-min) 'display)))
        (expect (image-property image :type) :to-be 'pbm)
        (expect (image-property image :max-width) :to-equal slacko-render-image-max-width)
        (expect (image-property image :scale) :to-equal 1.0))
      (expect 'slacko-render--download-image :to-have-been-called-with "t480" "host")))

  (it "calls an image without a name image"
    (assume (image-type-available-p 'pbm) "Emacs has no PBM support")
    (spy-on 'slacko-render--download-image :and-return-value "P1\n1 1\n1\n")
    (with-temp-buffer
      (slacko-render--insert-image '((mimetype . "image/png") (url_private . "u")) "host")
      (expect (buffer-substring-no-properties (point-min) (point-max)) :to-equal "[image]\n")))

  (it "inserts nothing when the image cannot be fetched"
    (spy-on 'slacko-render--download-image)
    (with-temp-buffer
      (expect (slacko-render--insert-image '((mimetype . "image/png") (url_private . "u")) "host")
              :to-be nil)
      (expect (buffer-string) :to-equal ""))))

(describe "slacko-render-setup-font-lock"
  (it "draws a quoted line with a bar"
    (with-temp-buffer
      (insert "│ quoted\n")
      (slacko-render-setup-font-lock)
      (font-lock-ensure)
      (expect (get-text-property 1 'face) :to-be 'slacko-mrkdwn-blockquote-bar-face)
      (expect (get-text-property 3 'face) :to-be 'slacko-mrkdwn-blockquote-face))))

(describe "slacko-render-setup-emoji"
  (it "turns emoji on where emojify is installed"
    ;; loaded first, or loading it would replace the spy
    (require 'slacko-emoji)
    (spy-on 'slacko-emoji--maybe-enable)
    (with-temp-buffer
      (slacko-render-setup-emoji))
    (expect 'slacko-emoji--maybe-enable :to-have-been-called))

  (it "turns nothing on, and signals nothing, where emojify is missing"
    (spy-on 'slacko-emoji--maybe-enable)
    (with-temp-buffer
      ;; `require' as it behaves for a package that is not installed
      (cl-letf* ((orig (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (feature &optional filename noerror)
                    (if (eq feature 'emojify)
                        (unless noerror (signal 'file-missing '("emojify")))
                      (funcall orig feature filename noerror)))))
        (expect (slacko-render-setup-emoji) :to-be nil)))
    (expect 'slacko-emoji--maybe-enable :not :to-have-been-called)))

;; Local Variables:
;; package-lint-main-file: "slacko.el"
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; slacko-render-tests.el ends here
