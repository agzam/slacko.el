;;; slacko-consult-tests.el --- tests for slacko-consult -*- lexical-binding: t; -*-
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
;;  Tests for Slack search in a Consult session.
;;
;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'slacko-consult)

;; Vertico is not installed for the tests; its count is let-bound here
(defvar vertico-count)
(defvar embark-general-map)

(defconst slacko-consult-tests--markup
  '(("hi" . "hi")
    ("<@U026NQLSBLH>" . "@alice")
    ("<@W012A3CDE|grid.user>" . "@grid.user")
    ("<@UAB12>" . "@bo")
    ("<@UZZZ99>" . "@UZZZ99")
    ("<#C024BE7LR|general>" . "#general")
    ("<#C024BE7LR>" . "#C024BE7LR")
    ("<#G0ABCDEF|>" . "#G0ABCDEF")
    ("<!here>" . "@here")
    ("<!subteam^S0ABC>" . "@subteam")
    ("<!subteam^S0ABC|@platform>" . "@platform")
    ("<https://x.com/A|the docs>" . "the docs")
    ("<https://x.com/B>" . "https://x.com/B")
    ("a &amp; b" . "a & b")
    ("&lt;tag&gt;" . "<tag>"))
  "Markup Slack writes into a message, and what a candidate shows of it.
Names of U026NQLSBLH and UAB12 are cached as alice and bo.")

(defun slacko-consult-tests--match (&rest overrides)
  "A search result, with OVERRIDES layered over the usual fields.
Built rather than quoted: a quoted literal would be the same object on
every call, and one test overriding a field would change every other
test's message."
  (let ((match (list (cons 'username "john_doe")
                     (cons 'user "U123")
                     (cons 'text "hello there")
                     (cons 'channel (list (cons 'id "C456")
                                          (cons 'name "general")
                                          (cons 'is_channel t)))
                     (cons 'ts "1738226435.123456")
                     (cons 'permalink
                           "https://team.slack.com/archives/C456/p1738226435123456"))))
    (dolist (override overrides)
      (setf (alist-get (car override) match) (cdr override)))
    match))

(defun slacko-consult-tests--response (matches &optional page pages)
  "A search response carrying MATCHES at PAGE of PAGES."
  `((ok . t)
    (messages . ((matches . ,matches)
                 (total . ,(length matches))
                 (paging . ((page . ,(or page 1))
                            (pages . ,(or pages 1))))))))

(describe "the Consult session"
  (it "is not a second command beside `slacko-search'"
    (expect (commandp 'slacko-consult--search) :to-be nil)
    (expect (commandp 'slacko-search) :to-be-truthy)))

(describe "slacko-consult--plain-text"
  (it "leaves an unknown mention as its id rather than asking Slack"
    (spy-on 'slacko-render-cached-user :and-return-value nil)
    (spy-on 'slacko-creds-api-request)
    (expect (slacko-consult--plain-text "hi <@U123>" "team.slack.com")
            :to-equal "hi @U123")
    (expect 'slacko-creds-api-request :not :to-have-been-called))

  (it "keeps backslashes in message text, they are not escapes"
    (expect (slacko-consult--plain-text
             "log <https://ci|x\\y\\1z> end" "team.slack.com")
            :to-equal "log x\\y\\1z end"))

  (it "folds a multi-line message onto one line"
    (expect (slacko-consult--plain-text "one\n\ntwo   three\t four" "team.slack.com")
            :to-equal "one two three four"))

  (it "survives a message without text"
    (expect (slacko-consult--plain-text nil "team.slack.com") :to-equal ""))

  (it "keeps the letter case of a name that replaces an all-caps id"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (slacko-render-cache-user "team.slack.com" "U026NQLSBLH" "alice")
      (expect (slacko-consult--plain-text "hi <@U026NQLSBLH> in <#C024BE7LR|general>"
                                          "team.slack.com")
              :to-equal "hi @alice in #general")))

  (it "keeps the letter case of a link's label"
    ;; upcasing changes a titlecase digraph such as ǅ, which counts as upper case
    (expect (slacko-consult--plain-text "<HTTPS://X.COM|ǅǅ>" "team.slack.com")
            :to-equal "ǅǅ"))

  (it "reads a group mention that comes without its handle"
    (expect (slacko-consult--plain-text "<!subteam^S1> ping" "team.slack.com")
            :to-equal "@subteam ping"))

  (it "shows every piece of Slack's markup as plain words"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (slacko-render-cache-user "team.slack.com" "U026NQLSBLH" "alice")
      (slacko-render-cache-user "team.slack.com" "UAB12" "bo")
      (tc/checking "markup" 100
          [pieces (gen/not-empty (gen/list (gen/elements slacko-consult-tests--markup)))]
        (expect (slacko-consult--plain-text (mapconcat #'car pieces " ") "team.slack.com")
                :to-equal (mapconcat #'cdr pieces " "))))))

(describe "slacko-consult--annotation"
  (it "indents the message under the candidate"
    (let ((slacko-consult-text-lines 2)
          (slacko-consult-text-width 40))
      (expect (slacko-consult--annotation "short message")
              :to-equal "  short message")))

  (it "stops at the line cap and says so"
    (let ((slacko-consult-text-lines 1)
          (slacko-consult-text-width 20))
      (let ((annotation (slacko-consult--annotation
                         (string-join (make-list 40 "word") " "))))
        (expect (length (split-string annotation "\n")) :to-equal 1)
        (expect annotation :to-match "…\\'"))))

  (it "returns nil when annotations are turned off"
    (let ((slacko-consult-text-lines 0))
      (expect (slacko-consult--annotation "anything") :to-be nil)))

  (it "returns nil for a message with no text"
    (let ((slacko-consult-text-lines 2))
      (expect (slacko-consult--annotation "   ") :to-be nil)))

  (it "wraps the message onto the lines it may take"
    (let ((slacko-consult-text-lines 2)
          (slacko-consult-text-width 20))
      (expect (slacko-consult--annotation "one two three four five six seven")
              :to-equal "  one two three four\n  five six seven")))

  (it "says when there is more than the lines it may take"
    (let ((slacko-consult-text-lines 1)
          (slacko-consult-text-width 20))
      (expect (slacko-consult--annotation "one two three four five six")
              :to-equal "  one two three four…"))))

(defun slacko-consult-tests--dm-match (partner author &optional username)
  "A direct message result from a conversation with PARTNER, written by AUTHOR.
USERNAME is what Slack calls the author."
  (let ((match (slacko-consult-tests--match)))
    (setf (alist-get 'user match) author)
    (setf (alist-get 'username match) (or username "the-author"))
    (setf (alist-get 'channel match)
          (list (cons 'id "D123")
                (cons 'name partner)
                (cons 'user partner)
                (cons 'is_im t)
                (cons 'is_channel :json-false)))
    match))

(describe "slacko-consult--channel-label"
  (it "names a channel"
    (expect (slacko-consult--channel-label
             "team.slack.com" '((id . "C1") (name . "general") (is_channel . t)))
            :to-equal "#general"))

  (it "names the person a direct message is with"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (slacko-render-cache-user "team.slack.com" "U090" "natalie.see")
      (expect (slacko-consult--channel-label
               "team.slack.com" '((id . "D1") (is_im . t) (user . "U090")))
              :to-equal "@natalie.see")))

  (it "shows the id rather than asking Slack for the name"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (spy-on 'slacko-creds-api-request)
      (expect (slacko-consult--channel-label
               "team.slack.com" '((id . "D1") (is_im . t) (user . "U090")))
              :to-equal "@U090")
      (expect 'slacko-creds-api-request :not :to-have-been-called)))

  (it "names the members of a group conversation"
    (expect (slacko-consult--channel-label
             "team.slack.com" '((id . "G1") (is_mpim . t)
                                (name . "mpdm-alice--bob--carol-1")))
            :to-equal "@alice, bob, carol"))

  (it "says nothing when Slack said nothing"
    (expect (slacko-consult--channel-label "team.slack.com" nil)
            :to-equal "")))

(describe "slacko-consult--learn-names"
  (it "takes the partner's name from a message the partner wrote"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (slacko-consult--learn-names
       (list (slacko-consult-tests--dm-match "U090" "U090" "natalie.see"))
       "team.slack.com")
      (expect (slacko-render-cached-user "team.slack.com" "U090")
              :to-equal "natalie.see")))

  (it "learns nothing from a message written by somebody else"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (slacko-consult--learn-names
       (list (slacko-consult-tests--dm-match "U090" "UME" "me"))
       "team.slack.com")
      (expect (slacko-render-cached-user "team.slack.com" "U090") :to-be nil)))

  (it "leaves a name that came from the profile alone"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (slacko-render-cache-user "team.slack.com" "U090" "Natalie See")
      (slacko-consult--learn-names
       (list (slacko-consult-tests--dm-match "U090" "U090" "natalie.see"))
       "team.slack.com")
      (expect (slacko-render-cached-user "team.slack.com" "U090")
              :to-equal "Natalie See")))

  (it "learns nothing from a channel message"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (slacko-consult--learn-names (list (slacko-consult-tests--match))
                                   "team.slack.com")
      (expect (hash-table-count slacko-render--user-cache) :to-equal 0)))

  (it "keeps the conversation each result comes from"
    (let ((slacko-render--channel-cache (make-hash-table :test 'equal)))
      (slacko-consult--learn-names (list (slacko-consult-tests--match)) "team.slack.com")
      (expect (alist-get 'name (slacko-render-cached-channel "team.slack.com" "C456"))
              :to-equal "general"))))

(describe "slacko-consult--unknown-partners"
  (it "lists each unknown person once"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (expect (slacko-consult--unknown-partners
               (list (slacko-consult-tests--dm-match "U090" "UME")
                     (slacko-consult-tests--dm-match "U090" "UME")
                     (slacko-consult-tests--dm-match "U091" "UME")
                     (slacko-consult-tests--match))
               "team.slack.com")
              :to-equal '("U090" "U091"))))

  (it "leaves out the people already known"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal)))
      (slacko-render-cache-user "team.slack.com" "U090" "natalie.see")
      (expect (slacko-consult--unknown-partners
               (list (slacko-consult-tests--dm-match "U090" "UME"))
               "team.slack.com")
              :to-be nil))))

(describe "slacko-consult--with-names"
  (it "asks nobody for a person who wrote one of the results"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal))
          (continued nil))
      (spy-on 'slacko-creds-api-request-async)
      (slacko-consult--with-names
       (list (slacko-consult-tests--dm-match "U090" "U090" "natalie.see"))
       "team.slack.com" (lambda () (setq continued t)))
      (expect continued :to-be t)
      (expect 'slacko-creds-api-request-async :not :to-have-been-called)))

  (it "continues at once when every conversation has a name"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal))
          (continued nil))
      (spy-on 'slacko-creds-api-request-async)
      (slacko-consult--with-names (list (slacko-consult-tests--match))
                                  "team.slack.com"
                                  (lambda () (setq continued t)))
      (expect continued :to-be t)
      (expect 'slacko-creds-api-request-async :not :to-have-been-called)))

  (it "asks for each unknown person once and continues when all have answered"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal))
          (continued 0)
          (callbacks nil))
      (spy-on 'slacko-creds-api-request-async :and-call-fake
              (lambda (_host _endpoint _params cb) (push cb callbacks) nil))
      (slacko-consult--with-names
       (list (slacko-consult-tests--dm-match "U090" "UME")
             (slacko-consult-tests--dm-match "U091" "UME"))
       "team.slack.com"
       (lambda () (setq continued (1+ continued))))
      (expect (length callbacks) :to-equal 2)
      (expect continued :to-equal 0)
      (funcall (nth 0 callbacks)
               '((ok . t) (user . ((name . "bob")
                                   (profile . ((display_name . "bobby")))))))
      (expect continued :to-equal 0)
      (funcall (nth 1 callbacks)
               '((ok . t) (user . ((name . "alice") (profile . nil)))))
      (expect continued :to-equal 1)
      (expect (slacko-render-cached-user "team.slack.com" "U091")
              :to-equal "bobby")
      (expect (slacko-render-cached-user "team.slack.com" "U090")
              :to-equal "alice")))

  (it "continues even when Slack refused to name the person"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal))
          (continued nil)
          (callback nil))
      (spy-on 'slacko-creds-api-request-async :and-call-fake
              (lambda (_host _endpoint _params cb) (setq callback cb) nil))
      (slacko-consult--with-names
       (list (slacko-consult-tests--dm-match "U090" "UME"))
       "team.slack.com"
       (lambda () (setq continued t)))
      (funcall callback nil)
      (expect continued :to-be t)
      (expect (slacko-render-cached-user "team.slack.com" "U090") :to-be nil))))

(describe "slacko-consult--candidate"
  (it "shows who said what, where and when"
    (let ((candidate (slacko-consult--candidate (slacko-consult-tests--match))))
      (expect candidate :to-match "john_doe")
      (expect candidate :to-match "#general")
      (expect candidate :to-match "hello there")))

  (it "carries the message and the raw result"
    (let* ((match (slacko-consult-tests--match))
           (candidate (slacko-consult--candidate match)))
      (expect (slacko-consult--match candidate) :to-equal match)
      (expect (plist-get (slacko-consult--message candidate) :channel-id)
              :to-equal "C456")))

  (it "hides the whole message on the candidate so filtering can reach it"
    (let* ((long (string-join (make-list 60 "needle") " "))
           (candidate (slacko-consult--candidate
                       (slacko-consult-tests--match (cons 'text long)))))
      (expect (string-match-p "needle needle" candidate) :to-be-truthy)
      (expect (text-property-any 0 (length candidate) 'invisible t candidate)
              :to-be-truthy)))

  (it "builds the annotation once, when the candidate is built"
    (let ((slacko-consult-text-lines 2))
      (expect (slacko-consult--annotate
               (slacko-consult--candidate (slacko-consult-tests--match)))
              :to-match "hello there")))

  (it "returns nothing for a candidate that carries no message"
    (expect (slacko-consult--message "") :to-be nil)
    (expect (slacko-consult--message nil) :to-be nil)
    (expect (slacko-consult--match "") :to-be nil)
    (expect (slacko-consult--match nil) :to-be nil)
    (expect (slacko-consult--annotate "plain") :to-equal ""))

  (it "lays out author, conversation, time and text in columns"
    (let ((slacko-render-timestamp-format "%s")
          (slacko-consult-text-lines 2))
      (let ((candidate (slacko-consult--candidate
                        (slacko-consult-tests--match
                         '(username . "a-very-long-author-name")
                         '(channel . ((id . "C1") (name . "a-very-long-channel-name")
                                      (is_channel . t)))
                         (cons 'text (make-string 90 ?x))))))
        (expect (substring-no-properties
                 candidate 0 (text-property-any 0 (length candidate) 'invisible t candidate))
                :to-equal (concat "a-very-long-autho…  #a-very-long-channe…  1738226435  "
                                  (make-string 79 ?x) "…"))
        (expect (slacko-consult--annotate candidate) :to-match "\\`\n  xxx"))))

  (it "cuts the text at 80 as soon as there is an annotation under it"
    (let ((slacko-consult-text-lines 1)
          (slacko-consult-text-width 100))
      (let ((candidate (slacko-consult--candidate
                        (slacko-consult-tests--match (cons 'text (make-string 90 ?z))))))
        (expect (substring-no-properties
                 candidate 0 (text-property-any 0 (length candidate) 'invisible t candidate))
                :to-match (concat "  " (make-string 79 ?z) "…\\'")))))

  (it "pads short columns, and gives the text the full width without annotations"
    (let ((slacko-render-timestamp-format "%s")
          (slacko-consult-text-lines 0)
          (slacko-consult-text-width 100))
      (let ((candidate (slacko-consult--candidate
                        (slacko-consult-tests--match '(username . "al") '(ts . nil)
                                                     (cons 'text (make-string 90 ?y))))))
        ;; columns of 18 and 20, two spaces after each, and an empty time
        (expect (substring-no-properties
                 candidate 0 (text-property-any 0 (length candidate) 'invisible t candidate))
                :to-equal (concat "al" (make-string 18 ?\s) "#general" (make-string 16 ?\s)
                                  (make-string 90 ?y)))
        (expect (slacko-consult--annotate candidate) :to-equal "")))))

(describe "slacko-consult--url"
  (it "turns the stored link back into the one Slack publishes"
    (expect (slacko-consult--url
             (slacko--parse-result (slacko-consult-tests--match)))
            :to-equal
            "https://team.slack.com/archives/C456/p1738226435123456"))

  (it "returns nil without a permalink"
    (expect (slacko-consult--url '(:permalink "")) :to-be nil)))

(describe "slacko-consult--dedup"
  (it "drops a message this search already showed"
    (let* ((slacko-consult--seen (make-hash-table :test 'equal))
           (rows (mapcar #'slacko-consult--candidate
                         (list (slacko-consult-tests--match)
                               (slacko-consult-tests--match)))))
      (expect (length (slacko-consult--dedup rows)) :to-equal 1)))

  (it "keeps messages that differ"
    (let* ((slacko-consult--seen (make-hash-table :test 'equal))
           (rows (mapcar #'slacko-consult--candidate
                         (list (slacko-consult-tests--match)
                               (slacko-consult-tests--match
                                '(permalink . "https://team.slack.com/archives/C456/p9"))))))
      (expect (length (slacko-consult--dedup rows)) :to-equal 2)))

  (it "keeps every message it cannot tell apart, having no link"
    (let* ((slacko-consult--seen (make-hash-table :test 'equal))
           (rows (mapcar #'slacko-consult--candidate
                         (list (slacko-consult-tests--match '(permalink . nil))
                               (slacko-consult-tests--match '(permalink . nil))))))
      (expect (length (slacko-consult--dedup rows)) :to-equal 2))))

(describe "slacko-consult--next-page"
  (it "asks for the page after this one"
    (let ((slacko-consult-max-pages 3))
      (expect (slacko-consult--next-page '((page . 1) (pages . 5))) :to-equal 2)))

  (it "stops at the last page Slack has"
    (let ((slacko-consult-max-pages 10))
      (expect (slacko-consult--next-page '((page . 2) (pages . 2))) :to-be nil)))

  (it "stops at the page cap"
    (let ((slacko-consult-max-pages 2))
      (expect (slacko-consult--next-page '((page . 2) (pages . 9))) :to-be nil)))

  (it "stops when Slack sent no paging at all"
    (expect (slacko-consult--next-page nil) :to-be nil)))

(describe "slacko-consult--receive"
  (it "sends the candidates downstream and asks for the next page"
    (let ((slacko-consult--seen (make-hash-table :test 'equal))
          (slacko-consult-max-pages 5)
          (delivered nil))
      (let ((next (slacko-consult--receive
                   (slacko-consult-tests--response
                    (list (slacko-consult-tests--match)) 1 3)
                   (lambda (rows) (setq delivered rows)))))
        (expect (length delivered) :to-equal 1)
        (expect next :to-equal 2))))

  (it "delivers nothing when every message was seen already"
    (let ((slacko-consult--seen (make-hash-table :test 'equal))
          (calls 0))
      (let ((async (lambda (_rows) (setq calls (1+ calls)))))
        (slacko-consult--receive
         (slacko-consult-tests--response (list (slacko-consult-tests--match)))
         async)
        (slacko-consult--receive
         (slacko-consult-tests--response (list (slacko-consult-tests--match)))
         async))
      (expect calls :to-equal 1)))

  ;; `message' called through: what it returns must not pass for a page
  (it "reports what Slack refused and stops paging"
    (spy-on 'message :and-call-through)
    (expect (slacko-consult--receive '((ok . :json-false) (error . "ratelimited"))
                                     #'ignore)
            :to-be nil)
    (expect 'message :to-have-been-called-with
            "Slack search failed: %s" "ratelimited"))

  (it "reports a request that never arrived"
    (spy-on 'message :and-call-through)
    (expect (slacko-consult--receive nil #'ignore) :to-be nil)
    (expect 'message :to-have-been-called-with "Slack search request failed")))

(describe "slacko-consult--fetch"
  (it "asks search.messages for that query and page"
    (let ((slacko-consult--host "team.slack.com")
          (slacko-consult-page-size 100))
      (spy-on 'slacko-creds-api-request-async)
      (slacko-consult--fetch "budget" 2 #'ignore 0 #'ignore)
      (let ((args (spy-calls-args-for 'slacko-creds-api-request-async 0)))
        (expect (nth 0 args) :to-equal "team.slack.com")
        (expect (nth 1 args) :to-equal "search.messages")
        (expect (nth 2 args) :to-equal '((query "budget")
                                         (count "100")
                                         (page "2"))))))

  (it "chains to the page after the one that arrived"
    (let ((slacko-consult--host "team.slack.com")
          (slacko-consult--seen (make-hash-table :test 'equal))
          (slacko-consult--generation 7)
          (slacko-consult-max-pages 5)
          (asked nil)
          (callback nil))
      (spy-on 'slacko-creds-api-request-async :and-call-fake
              (lambda (_host _endpoint _params cb) (setq callback cb) nil))
      (slacko-consult--fetch "q" 1 #'ignore 7 (lambda (page) (setq asked page)))
      (funcall callback (slacko-consult-tests--response
                         (list (slacko-consult-tests--match)) 1 4))
      (expect asked :to-equal 2)))

  (it "drops a response that belongs to an older search"
    (let ((slacko-consult--host "team.slack.com")
          (slacko-consult--generation 9)
          (delivered nil)
          (callback nil))
      (spy-on 'slacko-creds-api-request-async :and-call-fake
              (lambda (_host _endpoint _params cb) (setq callback cb) nil))
      (slacko-consult--fetch "q" 1 (lambda (rows) (setq delivered rows)) 8 #'ignore)
      (funcall callback (slacko-consult-tests--response
                         (list (slacko-consult-tests--match))))
      (expect delivered :to-be nil))))

(describe "slacko-consult--source"
  (it "starts a search when input arrives and flushes what was shown"
    (let ((slacko-consult--seen (make-hash-table :test 'equal))
          (actions nil))
      (spy-on 'slacko-consult--fetch)
      (let ((source (slacko-consult--source
                     (lambda (action) (push action actions)))))
        (funcall source "budget")
        (expect 'slacko-consult--fetch :to-have-been-called)
        (expect (nth 1 (spy-calls-args-for 'slacko-consult--fetch 0)) :to-equal 1)
        (expect actions :to-equal '(flush)))))

  (it "asks for nothing when the input is blank"
    (let ((slacko-consult--seen (make-hash-table :test 'equal)))
      (spy-on 'slacko-consult--fetch)
      (funcall (slacko-consult--source #'ignore) "   ")
      (expect 'slacko-consult--fetch :not :to-have-been-called)))

  (it "retires the old search before starting the next"
    (let ((slacko-consult--seen (make-hash-table :test 'equal))
          (slacko-consult--generation 0))
      (spy-on 'slacko-consult--fetch)
      (let ((source (slacko-consult--source #'ignore)))
        (funcall source "one")
        (funcall source "two")
        (expect slacko-consult--generation :to-equal 2))))

  (it "kills the request buffers it is still holding when torn down"
    (let ((slacko-consult--seen (make-hash-table :test 'equal))
          (buffer (generate-new-buffer " *slacko-consult-test-request*"))
          (passed nil))
      (spy-on 'slacko-consult--fetch :and-return-value buffer)
      (let ((source (slacko-consult--source
                     (lambda (action) (setq passed action)))))
        (funcall source "one")
        (funcall source 'destroy)
        (expect (buffer-live-p buffer) :to-be nil)
        (expect passed :to-be 'destroy))))

  (it "passes actions it does not handle straight through"
    (let ((seen nil))
      (funcall (slacko-consult--source (lambda (action) (setq seen action)))
               'setup)
      (expect seen :to-be 'setup)))

  (it "drops the search in flight when cancelled, and passes the cancel on"
    (let ((slacko-consult--seen (make-hash-table :test 'equal))
          (slacko-consult--generation 0)
          (buffer (generate-new-buffer " *slacko-consult-test-request*"))
          (passed nil))
      (spy-on 'slacko-consult--fetch :and-return-value buffer)
      (let ((source (slacko-consult--source (lambda (action) (setq passed action)))))
        (funcall source "one")
        (puthash "seen" t slacko-consult--seen)
        (funcall source 'cancel)
        (expect (buffer-live-p buffer) :to-be nil)
        (expect slacko-consult--generation :to-equal 2)
        (expect (hash-table-count slacko-consult--seen) :to-equal 0)
        (expect passed :to-be 'cancel)))))

(describe "slacko-consult--render-buffer"
  (it "renders the messages into a slacko-search-mode buffer"
    (let ((slacko-render-resolve-mentions nil)
          (name " *slacko-consult-test-render*"))
      (unwind-protect
          (with-current-buffer (slacko-consult--render-buffer
                                name (list (slacko-consult-tests--match))
                                "team.slack.com")
            (expect major-mode :to-be 'slacko-search-mode)
            (expect (buffer-string) :to-match "hello there")
            (expect (buffer-string) :to-match "john_doe")
            (expect slacko-reactions--entries :to-be nil))
        (kill-buffer name))))

  (it "registers the messages for reactions when asked to"
    (let ((slacko-render-resolve-mentions nil)
          (name " *slacko-consult-test-render*"))
      (unwind-protect
          (progn
            (spy-on 'slacko-reactions-setup)
            (with-current-buffer (slacko-consult--render-buffer
                                  name (list (slacko-consult-tests--match)
                                             (slacko-consult-tests--match
                                              '(permalink . "https://team.slack.com/archives/C456/p9")
                                              '(reactions . (((name . "eyes") (count . 1))))))
                                  "team.slack.com" t)
              (expect (length slacko-reactions--entries) :to-equal 1)
              (expect 'slacko-reactions-setup :to-have-been-called)))
        (kill-buffer name))))

  (it "renders afresh, for the workspace, from the top"
    (let ((slacko-render-resolve-mentions nil)
          (name " *slacko-consult-test-render*"))
      (unwind-protect
          (progn
            (slacko-consult--render-buffer name (list (slacko-consult-tests--match '(text . "old")))
                                           "team.slack.com")
            (with-current-buffer (slacko-consult--render-buffer
                                  name (list (slacko-consult-tests--match '(text . "new")))
                                  "team.slack.com")
              (expect (buffer-string) :not :to-match "^old$")
              (expect (buffer-string) :to-match "^new$")
              (expect slacko-render-host :to-equal "team.slack.com")
              (expect (point) :to-equal (point-min))))
        (kill-buffer name)))))

(describe "slacko-consult--preview-buffer"
  (it "renders the candidate's message without asking Slack for anything"
    (let ((slacko-render--user-cache (make-hash-table :test 'equal))
          (slacko-consult-preview-buffer-name " *slacko-consult-test-preview*"))
      (spy-on 'slacko-creds-api-request)
      (spy-on 'slacko-render--insert-image)
      (unwind-protect
          (with-current-buffer
              (slacko-consult--preview-buffer
               (slacko-consult--candidate
                (slacko-consult-tests--match
                 '(text . "ask <@U0UNKNOWN>")
                 '(files . (((name . "a.png") (mimetype . "image/png") (url_private . "u")))))))
            (expect (buffer-string) :to-match "ask @U0UNKNOWN")
            (expect (buffer-string) :to-match "\\[\\[u\\]\\[a\\.png\\]\\]")
            (expect slacko-render-host :to-equal "team.slack.com"))
        (kill-buffer slacko-consult-preview-buffer-name))
      (expect 'slacko-creds-api-request :not :to-have-been-called)
      (expect 'slacko-render--insert-image :not :to-have-been-called))))

(describe "slacko-consult--scale-vertico-count"
  (it "shrinks the candidate count by the lines each candidate takes"
    (let ((vertico-count 30)
          (slacko-consult-text-lines 2))
      (with-temp-buffer
        (slacko-consult--scale-vertico-count)
        (expect vertico-count :to-equal 10))
      (with-temp-buffer
        (let ((vertico-count 9))
          (slacko-consult--scale-vertico-count)
          (expect vertico-count :to-equal 4)))
      (with-temp-buffer
        (let ((slacko-consult-text-lines 1))
          (slacko-consult--scale-vertico-count))
        (expect vertico-count :to-equal 15))))

  (it "leaves a count set for the buffer, and one without annotations, alone"
    (let ((vertico-count 30))
      (with-temp-buffer
        (setq-local vertico-count 25)
        (let ((slacko-consult-text-lines 2))
          (slacko-consult--scale-vertico-count))
        (expect vertico-count :to-equal 25))
      (with-temp-buffer
        (let ((slacko-consult-text-lines 0))
          (slacko-consult--scale-vertico-count))
        (expect (local-variable-p 'vertico-count) :to-be nil)))))

(describe "slacko-consult--state"
  :var (state original)
  (before-each
    (setq original (get-buffer-create " *slacko-consult-test-original*"))
    (switch-to-buffer original)
    (setq state (slacko-consult--state))
    (funcall state 'setup nil))
  (after-each
    (when (buffer-live-p original) (kill-buffer original)))

  (it "previews the candidate under point in the window it started from"
    (let ((slacko-render-resolve-mentions nil)
          (slacko-consult-preview-buffer-name " *slacko-consult-test-preview*"))
      (funcall state 'preview (slacko-consult--candidate (slacko-consult-tests--match)))
      (expect (buffer-name (window-buffer (selected-window)))
              :to-equal " *slacko-consult-test-preview*")
      (expect (with-current-buffer (window-buffer (selected-window)) (buffer-string))
              :to-match "hello there")
      (funcall state 'preview "no message")
      (expect (window-buffer (selected-window)) :to-be original)))

  (it "puts the original buffer back on exit, and drops the preview"
    (let ((slacko-render-resolve-mentions nil)
          (slacko-consult-preview-buffer-name " *slacko-consult-test-preview*"))
      (funcall state 'preview (slacko-consult--candidate (slacko-consult-tests--match)))
      (let ((preview (window-buffer (selected-window))))
        (funcall state 'exit nil)
        (expect (window-buffer (selected-window)) :to-be original)
        (expect (buffer-live-p preview) :to-be nil))))

  (it "exits cleanly when the original buffer is gone"
    (kill-buffer original)
    (expect (funcall state 'exit nil) :not :to-throw))

  (it "opens the thread of the chosen candidate"
    (spy-on 'slacko-consult-open-thread)
    (funcall state 'return "chosen")
    (expect 'slacko-consult-open-thread :to-have-been-called-with "chosen")))

(describe "slacko-consult actions"
  (it "opens the thread the message belongs to"
    (spy-on 'slacko-thread-capture)
    (slacko-consult-open-thread
     (slacko-consult--candidate (slacko-consult-tests--match)))
    (expect 'slacko-thread-capture :to-have-been-called-with
            "https://team.slack.com/archives/C456/p1738226435123456"))

  (it "opens the message in the Slack app"
    (spy-on 'slacko--open-in-slack)
    (slacko-consult-open-in-slack
     (slacko-consult--candidate (slacko-consult-tests--match)))
    (expect 'slacko--open-in-slack :to-have-been-called-with
            "https://team.slack.com/archives/C456/p1738226435123456"))

  ;; a kill ring of their own: an earlier copy would pass for this one
  (it "copies the link"
    (let ((kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil))
      (spy-on 'message)
      (slacko-consult-copy-url
       (slacko-consult--candidate (slacko-consult-tests--match)))
      (expect kill-ring
              :to-equal '("https://team.slack.com/archives/C456/p1738226435123456"))
      (expect 'message :to-have-been-called-with
              "Copied %s" "https://team.slack.com/archives/C456/p1738226435123456")))

  (it "copies the text"
    (let ((kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil))
      (spy-on 'message)
      (slacko-consult-copy-text
       (slacko-consult--candidate (slacko-consult-tests--match)))
      (expect kill-ring :to-equal '("hello there"))
      (expect 'message :to-have-been-called-with "Copied message text")))

  (it "shows one message in a slacko-search-mode buffer"
    (let ((slacko-render-resolve-mentions nil))
      (spy-on 'pop-to-buffer)
      (spy-on 'slacko-reactions-setup)
      (slacko-consult-open-message
       (slacko-consult--candidate (slacko-consult-tests--match)))
      (let ((buffer (car (spy-calls-args-for 'pop-to-buffer 0))))
        (expect (buffer-name buffer) :to-equal slacko-search-buffer-name)
        (expect 'slacko-reactions-setup :to-have-been-called)
        (with-current-buffer buffer
          (expect (buffer-string) :to-match "hello there")))))

  (it "does nothing for a candidate with no message behind it"
    (spy-on 'slacko-thread-capture)
    (slacko-consult-open-thread "plain")
    (expect 'slacko-thread-capture :not :to-have-been-called)))

(defun slacko-consult-tests--reload ()
  "Load the source of `slacko-consult', never a .elc that may predate an edit."
  (load (locate-library "slacko-consult.el" t) nil t))

(describe "loading slacko-consult"
  (it "touches nothing of Embark's when Embark is loaded already"
    (assume (require 'embark nil t) "Embark is not installed")
    (let ((embark-keymap-alist nil)
          (embark-exporters-alist nil)
          (embark-default-action-overrides nil))
      (slacko-consult-tests--reload)
      (expect embark-keymap-alist :to-be nil)
      (expect embark-exporters-alist :to-be nil)
      (expect embark-default-action-overrides :to-be nil)))

  (it "queues nothing against a later Embark load"
    ;; `with-eval-after-load' pushes onto `after-load-alist' whether or
    ;; not the feature is loaded, so this catches the registration in
    ;; either order
    (let ((after-load-alist (copy-alist after-load-alist)))
      (slacko-consult-tests--reload)
      (expect (assq 'embark after-load-alist) :to-be nil))))

(describe "starting a session"
  (it "is what registers the category with Embark"
    (spy-on 'slacko-consult--embark-setup)
    (spy-on 'consult--read)
    (spy-on 'slacko--default-host :and-return-value "team.slack.com")
    (slacko-consult--search)
    (expect 'slacko-consult--embark-setup :to-have-been-called))

  (it "asks for a message of the workspace, a match required, in Slack's order"
    (assume (require 'consult nil t) "Consult is not installed")
    (spy-on 'slacko-consult--embark-setup)
    (spy-on 'consult--read)
    (slacko-consult--search "budget" "grid-acme.enterprise.slack.com")
    (let ((options (cdr (spy-calls-args-for 'consult--read 0))))
      (expect (plist-get options :prompt) :to-equal "Slack grid-acme: ")
      (expect (plist-get options :initial) :to-equal "budget")
      (expect (plist-get options :require-match) :to-be t)
      (expect (plist-member options :sort) :to-be-truthy)
      (expect (plist-get options :sort) :to-be nil)
      (expect (plist-get options :category) :to-be 'slacko-consult-result)
      (expect (plist-get options :annotate) :to-be #'slacko-consult--annotate)
      (expect (plist-get options :lookup) :to-be #'consult--lookup-member)
      (expect (plist-get options :history) :to-equal '(:input slacko-consult--history))))

  (it "refuses to start without Consult"
    ;; featurep faked around the call: it does not read a let-bound `features'
    (spy-on 'consult--read)
    (expect (cl-letf* ((orig (symbol-function 'featurep))
                       ((symbol-function 'featurep)
                        (lambda (feature &rest args)
                          (and (not (eq feature 'consult)) (apply orig feature args)))))
              (slacko-consult--search))
            :to-throw 'user-error)
    (expect 'consult--read :not :to-have-been-called)))

(describe "slacko-consult--embark-setup"
  (it "registers the category, its actions and its exporter"
    (assume (require 'embark nil t) "Embark is not installed")
    (let ((embark-keymap-alist nil)
          (embark-exporters-alist nil)
          (embark-default-action-overrides nil))
      ;; the keymap is global: an earlier setup would have set its parent
      (set-keymap-parent slacko-consult-embark-map nil)
      (slacko-consult--embark-setup)
      (expect (alist-get 'slacko-consult-result embark-keymap-alist)
              :to-be 'slacko-consult-embark-map)
      (expect (alist-get 'slacko-consult-result embark-exporters-alist)
              :to-be #'slacko-consult-embark-export)
      (expect (alist-get 'slacko-consult-result embark-default-action-overrides)
              :to-be #'slacko-consult-open-thread)
      (expect (keymap-parent slacko-consult-embark-map) :to-be embark-general-map)))

  (it "does nothing, and signals nothing, where Embark is missing"
    (let ((embark-keymap-alist nil))
      ;; `require' as it behaves on an Emacs that never installed Embark
      (cl-letf* ((orig (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (feature &optional filename noerror)
                    (if (eq feature 'embark)
                        (unless noerror (signal 'file-missing '("embark")))
                      (funcall orig feature filename noerror)))))
        (expect (slacko-consult--embark-setup) :to-be nil))
      (expect embark-keymap-alist :to-be nil))))

(describe "slacko-consult-embark-export"
  (it "renders every candidate into the search buffer"
    (let ((slacko-render-resolve-mentions nil)
          (candidates (mapcar #'slacko-consult--candidate
                              (list (slacko-consult-tests--match)
                                    (slacko-consult-tests--match
                                     '(text . "second message")
                                     '(permalink . "https://team.slack.com/archives/C456/p9"))))))
      (spy-on 'slacko-reactions-setup)
      (with-current-buffer (slacko-consult-embark-export candidates)
        (expect major-mode :to-be 'slacko-search-mode)
        (expect (buffer-string) :to-match "hello there")
        (expect (buffer-string) :to-match "second message")
        (expect (length slacko-reactions--entries) :to-equal 2))))

  (it "leaves the rendered buffer current, the buffer embark renames"
    (let ((slacko-render-resolve-mentions nil)
          (candidates (list (slacko-consult--candidate
                             (slacko-consult-tests--match)))))
      (spy-on 'slacko-reactions-setup)
      (with-current-buffer (get-buffer-create " slacko-test-origin")
        (slacko-consult-embark-export candidates)
        (expect major-mode :to-be 'slacko-search-mode)
        (expect (buffer-name) :to-equal slacko-search-buffer-name))))

  (it "renders only the candidates that carry a message, for their workspace"
    (let ((slacko-render-resolve-mentions nil))
      (spy-on 'slacko-reactions-setup)
      (with-current-buffer (slacko-consult-embark-export
                            (list (slacko-consult--candidate (slacko-consult-tests--match))
                                  "not a candidate"))
        (expect (how-many "^\\* " (point-min) (point-max)) :to-equal 1)
        (expect slacko-render-host :to-equal "team.slack.com")))))

;; Local Variables:
;; package-lint-main-file: "slacko.el"
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; slacko-consult-tests.el ends here
