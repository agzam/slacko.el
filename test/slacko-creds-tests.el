;;; slacko-creds-tests.el --- tests for slacko-creds -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2025-2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Keywords: tools tests
;; Homepage: https://github.com/agzam/slacko.el
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for request building and response parsing.
;;
;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'subr-x)
(require 'test-check)
(require 'slacko-creds)

(defun slacko-creds-tests--response-buffer (body)
  "Buffer holding an HTTP response with BODY, as `url' delivers it.
Undecoded bytes in a unibyte buffer, headers separated by CRLF."
  (let ((buf (generate-new-buffer " *slacko-creds-test-response*")))
    (with-current-buffer buf
      (set-buffer-multibyte nil)
      (insert "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n")
      (insert (encode-coding-string body 'utf-8)))
    buf))

(defun slacko-creds-tests--form (data)
  "Fields of the form body DATA, decoded, in the order they were sent."
  (mapcar (lambda (field)
            (pcase-let ((`(,key ,value) (split-string field "=")))
              (list key (decode-coding-string (url-unhex-string value t) 'utf-8))))
          (split-string data "&")))

(describe "slacko-creds--api-url"
  (it "builds the endpoint URL with query parameters"
    (expect (slacko-creds--api-url "search.messages" '((query "hello") (page "1")))
            :to-equal "https://slack.com/api/search.messages?query=hello&page=1"))

  (it "escapes parameter values"
    ;; which characters `url-hexify-string' spares differs between Emacs
    ;; versions, so the escaping is checked by what it means, not by how
    ;; it is spelled
    (let* ((url (slacko-creds--api-url "search.messages" '((query "in:#dev a b"))))
           (query (cadr (split-string url "[?]"))))
      (expect (string-match-p "[ #]" query) :to-be nil)
      (expect (url-unhex-string (cadr (split-string query "=")))
              :to-equal "in:#dev a b")))

  (it "leaves the query out when there are no parameters"
    (expect (slacko-creds--api-url "emoji.list" nil)
            :to-equal "https://slack.com/api/emoji.list")))

(describe "slacko-creds--auth-headers"
  (it "carries the token and the session cookie"
    (spy-on 'slacko-creds-get :and-call-fake
            (lambda (_host kind) (format "fake-%s" kind)))
    (let ((headers (slacko-creds--auth-headers "team.slack.com")))
      (expect (alist-get "Authorization" headers nil nil #'equal)
              :to-equal "Bearer fake-token")
      (expect (alist-get "Cookie" headers nil nil #'equal)
              :to-equal "d=fake-cookie;")))

  (it "errors when the workspace has no token"
    (spy-on 'slacko-creds-get :and-call-fake
            (lambda (_host kind) (when (equal kind "cookie") "xoxd-1")))
    (expect (slacko-creds--auth-headers "team.slack.com")
            :to-throw 'error '("No credentials for team.slack.com.  Is this workspace logged in?")))

  (it "errors when the workspace has no cookie"
    (spy-on 'slacko-creds-get :and-call-fake
            (lambda (_host kind) (when (equal kind "token") "xoxc-1")))
    (expect (slacko-creds--auth-headers "team.slack.com")
            :to-throw 'error '("No cookie for team.slack.com.  Is this workspace logged in?"))))

(describe "slacko-creds--read-response"
  (it "parses the body as an alist"
    (let ((buf (slacko-creds-tests--response-buffer
                "{\"ok\":true,\"messages\":{\"total\":2}}")))
      (unwind-protect
          (let ((parsed (with-current-buffer buf (slacko-creds--read-response))))
            (expect (alist-get 'ok parsed) :to-be t)
            (expect (alist-get 'total (alist-get 'messages parsed)) :to-equal 2))
        (kill-buffer buf))))

  (it "decodes non-ASCII text"
    (let ((buf (slacko-creds-tests--response-buffer
                "{\"text\":\"caf\u00e9 \u4f60\u597d\"}")))
      (unwind-protect
          (let ((parsed (with-current-buffer buf (slacko-creds--read-response))))
            (expect (alist-get 'text parsed) :to-equal "caf\u00e9 \u4f60\u597d"))
        (kill-buffer buf))))

  (it "returns nil for an empty body"
    (let ((buf (slacko-creds-tests--response-buffer "")))
      (unwind-protect
          (expect (with-current-buffer buf (slacko-creds--read-response))
                  :to-be nil)
        (kill-buffer buf))))

  (it "returns nil for a truncated body"
    (let ((buf (slacko-creds-tests--response-buffer "{\"ok\":tr")))
      (unwind-protect
          (expect (with-current-buffer buf (slacko-creds--read-response))
                  :to-be nil)
        (kill-buffer buf))))

  (it "returns nil when there are no headers at all"
    (let ((buf (generate-new-buffer " *slacko-creds-test-response*")))
      (unwind-protect
          (expect (with-current-buffer buf (slacko-creds--read-response))
                  :to-be nil)
        (kill-buffer buf))))

  (it "returns nil when the headers never end"
    (let ((buf (generate-new-buffer " *slacko-creds-test-response*")))
      (unwind-protect
          (progn
            (with-current-buffer buf (insert "HTTP/1.1 200 OK"))
            (expect (with-current-buffer buf (slacko-creds--read-response))
                    :to-be nil))
        (kill-buffer buf)))))

(describe "slacko-creds-api-request-async"
  (before-each
    (spy-on 'slacko-creds-get :and-call-fake
            (lambda (_host kind) (format "fake-%s" kind))))

  (it "hands the parsed response to the callback and kills the request buffer"
    (let (result request-buffer)
      (spy-on 'url-retrieve :and-call-fake
              (lambda (_url callback &rest _)
                (setq request-buffer
                      (slacko-creds-tests--response-buffer "{\"ok\":true}"))
                (with-current-buffer request-buffer (funcall callback nil))
                request-buffer))
      (slacko-creds-api-request-async
       "team.slack.com" "search.messages" '((query "hi"))
       (lambda (data) (setq result data)))
      (expect (alist-get 'ok result) :to-be t)
      (expect (buffer-live-p request-buffer) :to-be nil)))

  (it "requests the endpoint URL with authenticated headers"
    (let (request)
      (spy-on 'url-retrieve :and-call-fake
              (lambda (url _callback &rest args)
                (setq request (list url url-request-method
                                    (alist-get "Authorization" url-request-extra-headers
                                               nil nil #'equal)
                                    url-cookie-storage url-cookie-secure-storage args))
                nil))
      (slacko-creds-api-request-async
       "team.slack.com" "search.messages" '((query "hi")) #'ignore)
      (expect request
              :to-equal '("https://slack.com/api/search.messages?query=hi" "GET"
                          "Bearer fake-token" nil nil (nil t t)))))

  (it "calls back with nil when the request errored"
    (let ((called 'not-called))
      (spy-on 'url-retrieve :and-call-fake
              (lambda (_url callback &rest _)
                (let ((buf (slacko-creds-tests--response-buffer "{\"ok\":true}")))
                  (with-current-buffer buf
                    (funcall callback '(:error (error connection-failed))))
                  buf)))
      (slacko-creds-api-request-async
       "team.slack.com" "search.messages" '((query "hi"))
       (lambda (data) (setq called data)))
      (expect called :to-be nil))))

(defmacro slacko-creds-tests--with-root-state (json &rest body)
  "Run BODY against a Slack data directory whose root-state.json holds JSON.
With JSON nil the directory has no such file."
  (declare (indent 1))
  `(let ((slacko-creds-slack-data-dir
          (file-name-as-directory (make-temp-file "slacko-data-" t))))
     (unwind-protect
         (progn
           (when ,json
             (make-directory (expand-file-name "storage" slacko-creds-slack-data-dir))
             (with-temp-file (expand-file-name "storage/root-state.json"
                                               slacko-creds-slack-data-dir)
               (insert ,json)))
           ,@body)
       (delete-directory slacko-creds-slack-data-dir t))))

(describe "slacko-creds--root-state-hosts"
  (it "takes each workspace's url, where an Enterprise Grid org lives"
    (slacko-creds-tests--with-root-state
        (concat "{\"workspaces\":{"
                "\"T1\":{\"domain\":\"team\",\"url\":\"https://team.slack.com/\"},"
                "\"E1\":{\"domain\":\"grid-acme\","
                "\"url\":\"https://grid-acme.enterprise.slack.com/\"}}}")
      (expect (slacko-creds--root-state-hosts)
              :to-have-same-items-as
              '("team.slack.com" "grid-acme.enterprise.slack.com"))))

  (it "falls back to the domain when a workspace has no url"
    (slacko-creds-tests--with-root-state
        "{\"workspaces\":{\"T1\":{\"domain\":\"team\"}}}"
      (expect (slacko-creds--root-state-hosts) :to-equal '("team.slack.com"))))

  (it "returns nil without the file"
    (slacko-creds-tests--with-root-state nil
      (expect (slacko-creds--root-state-hosts) :to-be nil)))

  (it "returns nil when the file does not parse"
    (slacko-creds-tests--with-root-state "{\"workspaces\":"
      (expect (slacko-creds--root-state-hosts) :to-be nil))))

(describe "slacko-creds--root-state-orgs"
  (it "orders the rest as the app does, those it gives no place last"
    (slacko-creds-tests--with-root-state
        (concat "{\"workspaces\":{"
                "\"T1\":{\"name\":\"one\",\"url\":\"https://one.slack.com/\",\"order\":1},"
                "\"T2\":{\"name\":\"two\",\"url\":\"https://two.slack.com/\",\"order\":0},"
                "\"T3\":{\"name\":\"three\",\"url\":\"https://three.slack.com/\"},"
                "\"T4\":{\"name\":\"four\",\"url\":\"https://four.slack.com/\",\"order\":2}}}")
      (expect (mapcar (lambda (org) (plist-get org :id)) (slacko-creds--root-state-orgs))
              :to-equal '("T2" "T1" "T4" "T3"))))

  (it "names each org and puts the one selected in the app first"
    (slacko-creds-tests--with-root-state
        (concat "{\"workspaces\":{"
                "\"T1\":{\"name\":\"team\",\"url\":\"https://team.slack.com/\",\"order\":0},"
                "\"T2\":{\"name\":\"other\",\"url\":\"https://other.slack.com/\",\"order\":1},"
                "\"E1\":{\"name\":\"Acme\",\"order\":2,"
                "\"url\":\"https://grid-acme.enterprise.slack.com/\"}},"
                "\"workspacesMeta\":{\"selectedWorkspaceId\":\"E1\"}}")
      (expect (slacko-creds--root-state-orgs)
              :to-equal
              '((:id "E1" :name "Acme" :host "grid-acme.enterprise.slack.com")
                (:id "T1" :name "team" :host "team.slack.com")
                (:id "T2" :name "other" :host "other.slack.com")))))

  (it "falls back to the host when an org has no name"
    (slacko-creds-tests--with-root-state
        "{\"workspaces\":{\"T1\":{\"domain\":\"team\"}}}"
      (expect (slacko-creds--root-state-orgs)
              :to-equal '((:id "T1" :name "team.slack.com" :host "team.slack.com")))))

  (it "leaves out an entry with neither url nor domain"
    (slacko-creds-tests--with-root-state
        "{\"workspaces\":{\"T1\":{\"name\":\"ghost\"}}}"
      (expect (slacko-creds--root-state-orgs) :to-be nil)))

  (it "returns nil without the file"
    (slacko-creds-tests--with-root-state nil
      (expect (slacko-creds--root-state-orgs) :to-be nil))))

(describe "slacko-creds-async-all"
  (it "calls back once, with every result in the order the functions came"
    (let ((callbacks nil)
          (calls nil))
      (slacko-creds-async-all
       (list (lambda (done) (push (cons 'a done) callbacks))
             (lambda (done) (push (cons 'b done) callbacks)))
       (lambda (results) (push results calls)))
      (funcall (alist-get 'b callbacks) "second")
      (expect calls :to-be nil)
      (funcall (alist-get 'a callbacks) "first")
      (expect calls :to-equal '(("first" "second")))))

  (it "keeps a failed result as nil in its place"
    (let ((result 'not-called))
      (slacko-creds-async-all
       (list (lambda (done) (funcall done nil))
             (lambda (done) (funcall done "ok")))
       (lambda (results) (setq result results)))
      (expect result :to-equal '(nil "ok"))))

  (it "calls back at once when there is nothing to wait for"
    (let ((result 'not-called))
      (slacko-creds-async-all nil (lambda (results) (setq result results)))
      (expect result :to-be nil))))

(describe "slacko-creds--discover-workspaces"
  (it "takes what root-state.json lists, without scanning IndexedDB"
    (spy-on 'slacko-creds--root-state-hosts :and-return-value '("team.slack.com"))
    (spy-on 'slacko-creds--indexeddb-hosts)
    (expect (slacko-creds--discover-workspaces) :to-equal '("team.slack.com"))
    (expect 'slacko-creds--indexeddb-hosts :not :to-have-been-called))

  (it "scans IndexedDB when root-state.json lists nothing"
    (spy-on 'slacko-creds--root-state-hosts :and-return-value nil)
    (spy-on 'slacko-creds--indexeddb-hosts :and-return-value '("team.slack.com"))
    (expect (slacko-creds--discover-workspaces) :to-equal '("team.slack.com"))))

(describe "slacko-creds--cached-hosts"
  (it "lists every host with a token in the credentials file"
    (spy-on 'slacko-creds--read-gpg-file :and-return-value
            (concat "machine a.slack.com login token password xoxc-a\n"
                    "machine a.slack.com login cookie password xoxd-a\n"
                    "machine b.enterprise.slack.com login token password xoxc-b\n"))
    (expect (slacko-creds--cached-hosts)
            :to-equal '("a.slack.com" "b.enterprise.slack.com")))

  (it "returns nil without a credentials file"
    (spy-on 'slacko-creds--read-gpg-file :and-return-value nil)
    (expect (slacko-creds--cached-hosts) :to-be nil)))

(describe "slacko-creds--extract-token-from-html"
  (it "reads the token off the workspace page"
    (let (request buffer)
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (url &rest args)
                (setq request (list url url-request-method url-request-extra-headers
                                    url-cookie-storage url-cookie-secure-storage args)
                      buffer (slacko-creds-tests--response-buffer
                              "<script>{\"api_token\":\"xoxc-123\",\"x\":1}</script>"))))
      (expect (slacko-creds--extract-token-from-html
               "grid-acme.enterprise.slack.com" "xoxd-1")
              :to-equal "xoxc-123")
      (expect request
              :to-equal '("https://grid-acme.enterprise.slack.com/" "GET"
                          (("Cookie" . "d=xoxd-1;")) nil nil (t nil 15)))
      (expect (buffer-live-p buffer) :to-be nil)))

  (it "returns nil for a page without a token"
    (spy-on 'url-retrieve-synchronously :and-call-fake
            (lambda (&rest _) (slacko-creds-tests--response-buffer "<html>signed out</html>")))
    (expect (slacko-creds--extract-token-from-html "team.slack.com" "xoxd-1") :to-be nil))

  (it "never sends the cookie to a host outside slack.com"
    (spy-on 'url-retrieve-synchronously)
    (dolist (host '("evil.com?.slack.com" "evil.com/.slack.com" "slack.com.evil.com"))
      (expect (slacko-creds--extract-token-from-html host "xoxd-1") :to-be nil))
    (expect 'url-retrieve-synchronously :not :to-have-been-called)))

(describe "slacko-creds--refresh-due-p"
  (it "is due when no refresh ever ran"
    (let ((slacko-creds--last-refresh-time nil))
      (expect (slacko-creds--refresh-due-p) :to-be-truthy)))

  (it "waits a minute after the last refresh"
    (let ((slacko-creds--last-refresh-time (time-subtract nil 30)))
      (expect (slacko-creds--refresh-due-p) :to-be nil))
    (let ((slacko-creds--last-refresh-time (time-subtract nil 61)))
      (expect (slacko-creds--refresh-due-p) :to-be-truthy)))

  (it "is due only once the minute is over"
    ;; the clock is faked around the call alone: buttercup times specs with it
    (let ((slacko-creds--last-refresh-time (current-time)))
      (expect (cl-letf (((symbol-function 'time-since) (lambda (_) 60)))
                (slacko-creds--refresh-due-p))
              :to-be nil)
      (expect (cl-letf (((symbol-function 'time-since) (lambda (_) 60.5)))
                (slacko-creds--refresh-due-p))
              :to-be-truthy))))

(describe "slacko-creds-refresh"
  (before-each
    (spy-on 'slacko-creds--decrypt-cookie :and-return-value "xoxd-1")
    (spy-on 'slacko-creds--extract-token-from-html :and-call-fake
            (lambda (host _cookie) (concat "xoxc-" host)))
    (spy-on 'slacko-creds--save-to-gpg)
    (spy-on 'slacko-creds--clear-cache))

  (it "also covers cached hosts the app no longer lists, and the host asked for"
    (spy-on 'slacko-creds--discover-workspaces :and-return-value
            '("team.slack.com" "grid-acme.enterprise.slack.com"))
    (spy-on 'slacko-creds--cached-hosts :and-return-value
            '("team.slack.com" "acme.slack.com"))
    (let ((slacko-creds--last-refresh-time nil))
      (slacko-creds-refresh "other.slack.com")
      (expect (mapcar #'car (car (spy-calls-args-for 'slacko-creds--save-to-gpg 0)))
              :to-have-same-items-as
              '("team.slack.com" "grid-acme.enterprise.slack.com"
                "acme.slack.com" "other.slack.com"))
      (expect 'slacko-creds--clear-cache :to-have-been-called)))

  (it "says what it does as it goes"
    (spy-on 'slacko-creds--discover-workspaces :and-return-value '("team.slack.com"))
    (spy-on 'slacko-creds--cached-hosts)
    (spy-on 'message)
    (let ((slacko-creds--last-refresh-time nil))
      (slacko-creds-refresh)
      (expect (mapcar #'car (spy-calls-all-args 'message))
              :to-equal '("Extracting Slack credentials..."
                          "Found %d workspace(s), cookie decrypted. Fetching tokens..."
                          "  ✓ %s"
                          "Done. %d workspace(s) updated."))))

  (it "stops before asking for tokens when the cookie does not decrypt"
    (spy-on 'slacko-creds--discover-workspaces :and-return-value '("team.slack.com"))
    (spy-on 'slacko-creds--cached-hosts)
    (spy-on 'slacko-creds--decrypt-cookie)
    (let ((slacko-creds--last-refresh-time nil))
      (expect (slacko-creds-refresh)
              :to-throw 'user-error '("Could not decrypt the Slack session cookie"))
      (expect 'slacko-creds--extract-token-from-html :not :to-have-been-called)
      (expect 'slacko-creds--save-to-gpg :not :to-have-been-called)))

  (it "counts as a refresh even when it fails"
    (spy-on 'slacko-creds--discover-workspaces :and-return-value nil)
    (spy-on 'slacko-creds--cached-hosts :and-return-value nil)
    (let ((slacko-creds--last-refresh-time nil))
      (expect (slacko-creds-refresh) :to-throw 'user-error)
      (expect (slacko-creds--refresh-due-p) :to-be nil))))

(describe "slacko-creds-get"
  (it "refreshes for a host it has nothing for, and asks for that host"
    (let ((slacko-creds--last-refresh-time nil)
          (lookups 0))
      (spy-on 'slacko-creds--auth-source-get :and-call-fake
              (lambda (&rest _)
                (setq lookups (1+ lookups))
                (when (< 1 lookups) "xoxc-new")))
      (spy-on 'slacko-creds-refresh)
      (spy-on 'message)
      (expect (slacko-creds-get "member.slack.com" "token") :to-equal "xoxc-new")
      (expect 'slacko-creds-refresh :to-have-been-called-with "member.slack.com")
      (expect 'message :to-have-been-called-with
              "No %s for %s, refreshing credentials..." "token" "member.slack.com")))

  (it "does not refresh twice within a minute"
    (let ((slacko-creds--last-refresh-time (current-time)))
      (spy-on 'slacko-creds--auth-source-get)
      (spy-on 'slacko-creds-refresh)
      (expect (slacko-creds-get "member.slack.com" "token") :to-be nil)
      (expect 'slacko-creds-refresh :not :to-have-been-called))))

(describe "slacko-creds-api-request with rejected credentials"
  :var (token responses sent on-send)
  (before-each
    (setq token "xoxc-dead" sent nil on-send nil)
    (spy-on 'slacko-creds-get :and-call-fake
            (lambda (_host kind) (if (equal kind "token") token "xoxd-1")))
    (spy-on 'url-retrieve-synchronously :and-call-fake
            (lambda (&rest _)
              (push (alist-get "Authorization" url-request-extra-headers nil nil #'equal)
                    sent)
              (when on-send (funcall on-send))
              (slacko-creds-tests--response-buffer (pop responses)))))

  (it "refreshes them and sends the request once more"
    (setq responses '("{\"ok\":false,\"error\":\"invalid_auth\"}" "{\"ok\":true}"))
    (spy-on 'slacko-creds-refresh :and-call-fake
            (lambda (&rest _) (setq token "xoxc-fresh")))
    (spy-on 'message)
    (let ((slacko-creds--last-refresh-time nil))
      (expect (alist-get 'ok (slacko-creds-api-request "team.slack.com" "auth.test" nil))
              :to-be t)
      (expect 'slacko-creds-refresh :to-have-been-called-with "team.slack.com")
      (expect 'message :to-have-been-called-with
              "Slack rejected the credentials for %s, refreshing..." "team.slack.com")
      (expect (reverse sent) :to-equal '("Bearer xoxc-dead" "Bearer xoxc-fresh"))))

  (it "resends what another request renewed, though a refresh is due"
    (setq responses '("{\"ok\":false,\"error\":\"invalid_auth\"}" "{\"ok\":true}")
          on-send (lambda () (setq token "xoxc-fresh")))
    (spy-on 'slacko-creds-refresh)
    (let ((slacko-creds--last-refresh-time nil))
      (expect (alist-get 'ok (slacko-creds-api-request "team.slack.com" "auth.test" nil))
              :to-be t)
      (expect 'slacko-creds-refresh :not :to-have-been-called)))

  (it "gives up when the refresh leaves the same credentials"
    (setq responses '("{\"ok\":false,\"error\":\"invalid_auth\"}"))
    (spy-on 'slacko-creds-refresh)
    (let ((slacko-creds--last-refresh-time nil))
      (expect (alist-get 'error (slacko-creds-api-request "team.slack.com" "auth.test" nil))
              :to-equal "invalid_auth")
      (expect (length sent) :to-equal 1)))

  (it "resends without a refresh when another request renewed them already"
    (setq responses '("{\"ok\":false,\"error\":\"invalid_auth\"}" "{\"ok\":true}")
          on-send (lambda () (setq token "xoxc-fresh")))
    (spy-on 'slacko-creds-refresh)
    (let ((slacko-creds--last-refresh-time (current-time)))
      (expect (alist-get 'ok (slacko-creds-api-request "team.slack.com" "auth.test" nil))
              :to-be t)
      (expect 'slacko-creds-refresh :not :to-have-been-called)
      (expect (reverse sent) :to-equal '("Bearer xoxc-dead" "Bearer xoxc-fresh"))))

  (it "passes other errors through"
    (setq responses '("{\"ok\":false,\"error\":\"channel_not_found\"}"))
    (spy-on 'slacko-creds-refresh)
    (let ((slacko-creds--last-refresh-time nil))
      (expect (alist-get 'error (slacko-creds-api-request
                                 "team.slack.com" "conversations.replies" nil))
              :to-equal "channel_not_found")
      (expect 'slacko-creds-refresh :not :to-have-been-called)
      (expect (length sent) :to-equal 1))))

(describe "slacko-creds-api-request with POST"
  :var (token responses sent)
  (before-each
    (setq token "xoxc-dead" sent nil)
    (spy-on 'slacko-creds-get :and-call-fake
            (lambda (_host kind) (if (equal kind "token") token "xoxd-1")))
    (spy-on 'url-retrieve-synchronously :and-call-fake
            (lambda (url &rest args)
              (push (list :url url
                          :method url-request-method
                          :data url-request-data
                          :headers url-request-extra-headers
                          :cookie-storage (list url-cookie-storage url-cookie-secure-storage)
                          :args args)
                    sent)
              (slacko-creds-tests--response-buffer (pop responses)))))

  (it "sends no cookie but the session's, and gives up after 15 seconds"
    (setq responses '("{\"ok\":true}"))
    (slacko-creds-api-request "team.slack.com" "users.info" '((user "U1")))
    (expect (plist-get (car sent) :cookie-storage) :to-equal '(nil nil))
    (expect (plist-get (car sent) :args) :to-equal '(t nil 15)))

  (it "sends the parameters as a form body, not in the URL"
    (setq responses '("{\"ok\":true}"))
    (slacko-creds-api-request "team.slack.com" "chat.postMessage"
                              '((channel "C1") (text "café & <b>\nnext")) t)
    (let ((request (car sent)))
      (expect (plist-get request :method) :to-equal "POST")
      (expect (plist-get request :url)
              :to-equal "https://slack.com/api/chat.postMessage")
      (expect (slacko-creds-tests--form (plist-get request :data))
              :to-equal '(("channel" "C1") ("text" "café & <b>\nnext")))))

  (it "declares the form once and keeps the credentials"
    (setq responses '("{\"ok\":true}"))
    (slacko-creds-api-request "team.slack.com" "chat.postMessage"
                              '((channel "C1")) t)
    (let ((headers (plist-get (car sent) :headers)))
      (expect (seq-filter (lambda (h) (equal (car h) "Content-Type")) headers)
              :to-equal '(("Content-Type" . "application/x-www-form-urlencoded")))
      (expect (alist-get "Authorization" headers nil nil #'equal)
              :to-equal "Bearer xoxc-dead")
      (expect (alist-get "Cookie" headers nil nil #'equal)
              :to-equal "d=xoxd-1;")))

  (it "posts once more when Slack rejected the credentials"
    (setq responses '("{\"ok\":false,\"error\":\"invalid_auth\"}" "{\"ok\":true}"))
    (spy-on 'slacko-creds-refresh :and-call-fake
            (lambda (&rest _) (setq token "xoxc-fresh")))
    (let ((slacko-creds--last-refresh-time nil))
      (expect (alist-get 'ok (slacko-creds-api-request
                              "team.slack.com" "chat.postMessage" '((channel "C1")) t))
              :to-be t)
      (expect (mapcar (lambda (request) (plist-get request :method)) sent)
              :to-equal '("POST" "POST"))
      (expect (alist-get "Authorization" (plist-get (car sent) :headers) nil nil #'equal)
              :to-equal "Bearer xoxc-fresh")))

  (it "sends a GET with the parameters in the URL otherwise"
    (setq responses '("{\"ok\":true}"))
    (slacko-creds-api-request "team.slack.com" "users.info" '((user "U1")))
    (let ((request (car sent)))
      (expect (plist-get request :method) :to-equal "GET")
      (expect (plist-get request :url)
              :to-equal "https://slack.com/api/users.info?user=U1")
      (expect (plist-get request :data) :to-be nil))))

(describe "slacko-creds-api-request-async with rejected credentials"
  :var (token responses sent)
  (before-each
    (setq token "xoxc-dead" sent nil)
    (spy-on 'slacko-creds-get :and-call-fake
            (lambda (_host kind) (if (equal kind "token") token "xoxd-1")))
    (spy-on 'url-retrieve :and-call-fake
            (lambda (_url callback &rest _)
              (push (alist-get "Authorization" url-request-extra-headers nil nil #'equal)
                    sent)
              (let ((buf (slacko-creds-tests--response-buffer (pop responses))))
                (with-current-buffer buf (funcall callback nil))
                buf))))

  (it "refreshes them and sends the request once more"
    (setq responses '("{\"ok\":false,\"error\":\"invalid_auth\"}" "{\"ok\":true}"))
    (spy-on 'slacko-creds-refresh :and-call-fake
            (lambda (&rest _) (setq token "xoxc-fresh")))
    (let ((slacko-creds--last-refresh-time nil)
          result)
      (slacko-creds-api-request-async "team.slack.com" "auth.test" nil
                                      (lambda (data) (setq result data)))
      (expect (alist-get 'ok result) :to-be t)
      (expect (reverse sent) :to-equal '("Bearer xoxc-dead" "Bearer xoxc-fresh"))))

  (it "still calls back when the refresh fails, and says why"
    (setq responses '("{\"ok\":false,\"error\":\"invalid_auth\"}"))
    (spy-on 'slacko-creds-refresh :and-call-fake
            (lambda (&rest _) (error "No valid credentials found")))
    ;; called through: what `message' returns must not pass for new headers
    (spy-on 'message :and-call-through)
    (let ((slacko-creds--last-refresh-time nil)
          (result 'not-called))
      (slacko-creds-api-request-async "team.slack.com" "auth.test" nil
                                      (lambda (data) (setq result data)))
      (expect (alist-get 'error result) :to-equal "invalid_auth")
      (expect (length sent) :to-equal 1)
      (expect 'message :to-have-been-called-with
              "Slack credentials refresh failed: %s" "No valid credentials found"))))

(defun slacko-creds-tests--passwords (contents)
  "The (HOST LOGIN PASSWORD) entries of netrc CONTENTS, in order."
  (seq-keep (lambda (line)
              (when (string-match "\\`machine \\(\\S-+\\) login \\(\\S-+\\) password \\(\\S-+\\)\\'"
                                  line)
                (list (match-string 1 line) (match-string 2 line) (match-string 3 line))))
            (split-string (or contents "") "\n")))

(describe "slacko-creds--update-gpg-entry"
  (it "adds an entry, and replaces one that is there"
    (expect (slacko-creds--update-gpg-entry nil "a.slack.com" "token" "x1")
            :to-equal "machine a.slack.com login token password x1")
    (expect (slacko-creds--update-gpg-entry
             "machine a.slack.com login token password x1\nmachine a.slack.com login cookie password d1\n"
             "a.slack.com" "token" "x2")
            :to-equal
            "machine a.slack.com login token password x2\nmachine a.slack.com login cookie password d1\n"))

  (it "keeps each host's latest password for each login, once"
    (tc/checking "netrc" 200
        [updates (gen/list (gen/tuple (gen/elements '("a.slack.com" "b.slack.com" "a.slack.co"))
                                      (gen/elements '("token" "cookie"))
                                      (gen/elements '("xoxc-1" "xoxc-2" "xoxd-3"))))]
      (let ((contents (seq-reduce (lambda (contents update)
                                    (slacko-creds--update-gpg-entry
                                     contents (aref update 0) (aref update 1) (aref update 2)))
                                  updates nil))
            (latest (seq-reduce (lambda (latest update)
                                  (cons (cons (list (aref update 0) (aref update 1)) (aref update 2))
                                        (assoc-delete-all (list (aref update 0) (aref update 1))
                                                          latest)))
                                updates nil)))
        (expect (sort (slacko-creds-tests--passwords contents)
                      (lambda (a b) (string< (format "%s" a) (format "%s" b))))
                :to-equal
                (sort (mapcar (lambda (entry) (append (car entry) (list (cdr entry)))) latest)
                      (lambda (a b) (string< (format "%s" a) (format "%s" b)))))))))

(describe "slacko-creds--read-gpg-file"
  (it "reads the credentials file, or nothing without one"
    (let ((slacko-creds-gpg-file (make-temp-file "slacko-creds-test-" nil ".txt" "machine x")))
      (unwind-protect
          (expect (slacko-creds--read-gpg-file) :to-equal "machine x")
        (delete-file slacko-creds-gpg-file))
      (expect (slacko-creds--read-gpg-file) :to-be nil))))

(describe "slacko-creds--save-to-gpg"
  (it "merges the new entries into the file and encrypts it for the key"
    ;; not a .gpg name: writing one would make EPA ask for a recipient
    (let* ((dir (make-temp-file "slacko-creds-test-" t))
           (slacko-creds-gpg-file (expand-file-name "creds.netrc" dir))
           plaintext command)
      (unwind-protect
          (progn
            (spy-on 'slacko-creds--read-gpg-file :and-return-value
                    "machine old.slack.com login token password xoxc-old")
            (spy-on 'slacko-creds--gpg-key :and-return-value "KEY1")
            (spy-on 'message)
            (spy-on 'call-process :and-call-fake
                    (lambda (program &rest args)
                      (setq command (cons program args)
                            plaintext (list (file-modes (car (last args)))
                                            (with-temp-buffer
                                              (insert-file-contents (car (last args)))
                                              (buffer-string))))
                      (write-region "encrypted" nil slacko-creds-gpg-file nil 'silent)
                      0))
            (slacko-creds--save-to-gpg '(("new.slack.com" "xoxc-new" "xoxd-new")))
            (expect plaintext
                    :to-equal
                    (list #o600
                          (concat "machine old.slack.com login token password xoxc-old\n"
                                  "machine new.slack.com login token password xoxc-new\n"
                                  "machine new.slack.com login cookie password xoxd-new\n")))
            (expect (butlast command)
                    :to-equal (list "gpg" nil nil nil "--batch" "--yes" "--quiet"
                                    "--recipient" "KEY1" "--output" slacko-creds-gpg-file
                                    "--encrypt"))
            (expect (file-exists-p (car (last command))) :to-be nil)
            (expect 'message :to-have-been-called-with
                    "Slack credentials saved to %s" slacko-creds-gpg-file))
        (delete-directory dir t))))

  (it "ends the file with one newline, however the old one ended"
    (let* ((dir (make-temp-file "slacko-creds-test-" t))
           (slacko-creds-gpg-file (expand-file-name "creds.netrc" dir))
           plaintext)
      (unwind-protect
          (progn
            (spy-on 'slacko-creds--read-gpg-file :and-return-value
                    (concat "machine a.slack.com login token password old\n"
                            "machine a.slack.com login cookie password oldc\n"))
            (spy-on 'slacko-creds--gpg-key :and-return-value "KEY1")
            (spy-on 'message)
            (spy-on 'call-process :and-call-fake
                    (lambda (&rest args)
                      (setq plaintext (with-temp-buffer
                                        (insert-file-contents (car (last args)))
                                        (buffer-string)))
                      (write-region "encrypted" nil slacko-creds-gpg-file nil 'silent)
                      0))
            (slacko-creds--save-to-gpg '(("a.slack.com" "new" "newc")))
            (expect plaintext
                    :to-equal (concat "machine a.slack.com login token password new\n"
                                      "machine a.slack.com login cookie password newc\n")))
        (delete-directory dir t))))

  ;; gpg gives a file it creates the umask's mode, and keeps an old one's
  (it "leaves the credentials file readable by its owner alone"
    (let* ((dir (make-temp-file "slacko-creds-test-" t))
           (slacko-creds-gpg-file (expand-file-name "creds.netrc" dir)))
      (unwind-protect
          (progn
            (write-region "old" nil slacko-creds-gpg-file nil 'silent)
            (set-file-modes slacko-creds-gpg-file #o644)
            (spy-on 'slacko-creds--read-gpg-file)
            (spy-on 'slacko-creds--gpg-key :and-return-value "KEY1")
            (spy-on 'message)
            (spy-on 'call-process :and-call-fake
                    (lambda (&rest _)
                      (write-region "encrypted" nil slacko-creds-gpg-file nil 'silent)
                      0))
            (slacko-creds--save-to-gpg '(("a.slack.com" "xoxc" "xoxd")))
            (expect (file-modes slacko-creds-gpg-file) :to-equal #o600))
        (delete-directory dir t))))

  (it "leaves the old credentials file in place when gpg fails"
    ;; not a .gpg name: writing one would make EPA ask for a recipient
    (let* ((dir (make-temp-file "slacko-creds-test-" t))
           (slacko-creds-gpg-file (expand-file-name "creds.netrc" dir)))
      (unwind-protect
          (progn
            (write-region "old" nil slacko-creds-gpg-file nil 'silent)
            (set-file-modes slacko-creds-gpg-file #o644)
            (spy-on 'slacko-creds--read-gpg-file)
            (spy-on 'slacko-creds--gpg-key :and-return-value "KEY1")
            (spy-on 'call-process :and-return-value 2)
            (expect (slacko-creds--save-to-gpg '(("a.slack.com" "xoxc" "xoxd")))
                    :to-throw 'error)
            (expect (file-exists-p slacko-creds-gpg-file) :to-be t)
            (expect (file-modes slacko-creds-gpg-file) :to-equal #o644))
        (delete-directory dir t))))

  (it "signals when gpg fails, leaving no plaintext behind"
    (let* ((dir (make-temp-file "slacko-creds-test-" t))
           (slacko-creds-gpg-file (expand-file-name "creds.gpg" dir))
           tmp)
      (unwind-protect
          (progn
            (spy-on 'slacko-creds--read-gpg-file)
            (spy-on 'slacko-creds--gpg-key :and-return-value "KEY1")
            (spy-on 'call-process :and-call-fake
                    (lambda (&rest args) (setq tmp (car (last args))) 2))
            (expect (slacko-creds--save-to-gpg '(("a.slack.com" "xoxc" "xoxd")))
                    :to-throw 'error '("GPG encryption failed (exit 2)"))
            (expect (file-exists-p tmp) :to-be nil))
        (delete-directory dir t)))))

(describe "slacko-creds--clear-cache"
  (it "forgets cached Slack lookups and the parsed credentials file, nothing else"
    (let ((password-data (make-hash-table :test #'equal))
          (slacko-creds-gpg-file "/tmp/slacko-test-creds.gpg")
          (slacko-creds--legacy-gpg-file "/tmp/slacko-test-legacy.gpg")
          (auth-source-netrc-cache (list (cons "/tmp/slacko-test-creds.gpg" nil)
                                         (cons "/tmp/slacko-test-legacy.gpg" nil)
                                         (cons "/tmp/other" nil)))
          (kept (list '(auth-source :host "example.com" :user "token")
                      '(auth-source :user "alice")
                      '(other :host "team.slack.com")
                      "plain")))
      (dolist (key (append (list '(auth-source :host "team.slack.com" :user "token")
                                 '(auth-source :user "cookie")
                                 '(auth-source :user "token" :max 10))
                           kept))
        (puthash key (copy-sequence "secret") password-data))
      (slacko-creds--clear-cache)
      (expect (hash-table-keys password-data) :to-have-same-items-as kept)
      (expect (mapcar #'car auth-source-netrc-cache) :to-equal '("/tmp/other")))))

(describe "slacko-creds--auth-source-get"
  (it "reads the secret from the credentials file, the legacy one too"
    ;; no .gpg names: writing one would make EPA ask for a recipient
    (let* ((dir (make-temp-file "slacko-creds-test-" t))
           (slacko-creds-gpg-file (expand-file-name "new.netrc" dir))
           (slacko-creds--legacy-gpg-file (expand-file-name "old.netrc" dir))
           searched)
      (unwind-protect
          (progn
            (write-region "" nil slacko-creds--legacy-gpg-file)
            (spy-on 'auth-source-search :and-call-fake
                    (lambda (&rest spec)
                      (setq searched (list auth-sources auth-source-cache-expiry spec))
                      (list (list :secret (lambda () "xoxc-1")))))
            (expect (slacko-creds--auth-source-get "team.slack.com" "token") :to-equal "xoxc-1")
            (expect searched
                    :to-equal (list (list slacko-creds-gpg-file slacko-creds--legacy-gpg-file)
                                    nil
                                    '(:host "team.slack.com" :user "token" :max 1))))
        (delete-directory dir t))))

  (it "leaves out a legacy file that is missing, and takes a plain secret"
    (let ((slacko-creds-gpg-file "/tmp/slacko-test-new.gpg")
          (slacko-creds--legacy-gpg-file "/tmp/slacko-test-missing.gpg")
          searched)
      (spy-on 'auth-source-search :and-call-fake
              (lambda (&rest _) (setq searched auth-sources) '((:secret "xoxd-1"))))
      (expect (slacko-creds--auth-source-get "team.slack.com" "cookie") :to-equal "xoxd-1")
      (expect searched :to-equal '("/tmp/slacko-test-new.gpg"))))

  (it "returns nil for a host it has nothing for"
    (spy-on 'auth-source-search)
    (expect (slacko-creds--auth-source-get "team.slack.com" "token") :to-be nil)))

(describe "slacko-creds--indexeddb-hosts"
  (it "lists the workspaces the app stored, without Slack's own hosts"
    (let ((slacko-creds-slack-data-dir "/data dir/"))
      (spy-on 'shell-command-to-string :and-return-value
              "app.slack.com\nfiles.slack.com\nteam.slack.com\nacme.slack.com\n")
      (expect (slacko-creds--indexeddb-hosts) :to-equal '("team.slack.com" "acme.slack.com"))
      (let ((command (car (spy-calls-args-for 'shell-command-to-string 0))))
        (expect command :to-match (regexp-quote "rg -aoN --no-filename '[a-z0-9-]+\\.slack\\.com' "))
        (expect command :to-match (regexp-quote (shell-quote-argument "/data dir/IndexedDB/"))))))

  (it "returns nil when it finds none"
    (spy-on 'shell-command-to-string :and-return-value "\n")
    (expect (slacko-creds--indexeddb-hosts) :to-be nil)))

(describe "slacko-creds--gpg-key"
  (it "takes the key set, and asks gpg for the default one otherwise"
    (let ((slacko-creds-gpg-key "ABC123"))
      (expect (slacko-creds--gpg-key) :to-equal "ABC123"))
    (let ((slacko-creds-gpg-key nil))
      (spy-on 'shell-command-to-string :and-return-value "0123ABCD\n")
      (expect (slacko-creds--gpg-key) :to-equal "0123ABCD")
      (expect (car (spy-calls-args-for 'shell-command-to-string 0))
              :to-match "\\`gpg --list-secret-keys ")))

  (it "says so when there is no key"
    (let ((slacko-creds-gpg-key nil))
      (spy-on 'shell-command-to-string :and-return-value "")
      (expect (slacko-creds--gpg-key) :to-throw 'user-error))))

(describe "slacko-creds--get-keychain-password"
  (it "reads the app's password off the Keychain"
    (let ((slacko-creds-keychain-service "Slack Safe Storage"))
      (spy-on 'shell-command-to-string :and-return-value "s3cret\n")
      (expect (slacko-creds--get-keychain-password) :to-equal "s3cret")
      (expect (car (spy-calls-args-for 'shell-command-to-string 0))
              :to-match (regexp-quote (shell-quote-argument "Slack Safe Storage")))))

  (it "signals when the Keychain gives nothing"
    (spy-on 'shell-command-to-string :and-return-value "")
    (expect (slacko-creds--get-keychain-password) :to-throw 'error)))

;; Local Variables:
;; package-lint-main-file: "slacko.el"
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; slacko-creds-tests.el ends here
