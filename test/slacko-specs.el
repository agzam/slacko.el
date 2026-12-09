;;; slacko-specs.el --- Specs of the data Slacko passes around -*- lexical-binding: t; -*-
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
;;  The Slack API data the tests build messages from, alists as `json-read'
;;  makes them, and the message plist `slacko-render-message' takes.
;;
;;; Code:

(require 'map)
(require 'spec-test)
(require 'test-check)

(defun slacko-specs--alist (gen)
  "Generator of what GEN makes, plists, as alists with symbol keys."
  (gen/fmap (lambda (plist)
              (map-apply (lambda (key value) (cons (intern (substring (symbol-name key) 1)) value))
                         plist))
            gen))

(defmacro slacko-specs--alist-keys (&rest args)
  "A `s/keys' spec of ARGS that generates alists, the shape of Slack's JSON."
  `(s/with-gen (s/keys ,@args)
               (lambda () (slacko-specs--alist (s/gen (s/keys ,@args))))))

(defun slacko-specs--strings (&rest strings)
  "A spec of strings that generates STRINGS."
  (s/with-gen #'stringp (lambda () (gen/elements strings))))

;;; Slack's JSON

(s/def :slack/bool '(t :json-false))
(s/def :slack/user-id (slacko-specs--strings "U026NQLSBLH" "W012A3CDE" "U1"))
(s/def :slack/ts (s/with-gen #'stringp
                             (lambda ()
                               (gen/fmap (lambda (n) (format "%d.%06d" n (% n 999999)))
                                         (gen/choose 1500000000 1800000000)))))
(s/def :slack/text (slacko-specs--strings
                    "" "hi" "*b* `c` ~s~ <https://a.com|docs>" "* item\n** sub item"
                    "```\na\n  #+end_src\n* x\n```" "one\n\ntwo &amp; &lt;three&gt;"
                    "<!here> ask <!subteam^S0123|@infra>"))

(s/def :slack.channel/id (slacko-specs--strings "C024BE7LR" "D0123ABCD" "G0ABCDEF"))
(s/def :slack.channel/name (s/nilable (slacko-specs--strings "general" "" "mpdm-al--bo-1")))
(s/def :slack.channel/is_channel :slack/bool)
(s/def :slack.channel/is_group :slack/bool)
(s/def :slack.channel/is_im :slack/bool)
(s/def :slack.channel/is_mpim :slack/bool)
(s/def :slack/channel
  (slacko-specs--alist-keys
   :req-un [:slack.channel/id]
   :opt-un [:slack.channel/name :slack.channel/is_channel :slack.channel/is_group
            :slack.channel/is_im :slack.channel/is_mpim]))

(s/def :slack.file/name (slacko-specs--strings "report.pdf" "shot.png"))
(s/def :slack.file/url_private (slacko-specs--strings "https://files.slack.com/f"))
(s/def :slack.file/permalink (slacko-specs--strings "https://team.slack.com/files/F1"))
(s/def :slack.file/mimetype (slacko-specs--strings "application/pdf" "image/png"))
(s/def :slack.file/pretty_type (slacko-specs--strings "PDF" "PNG"))
(s/def :slack.file/size (s/int-in 0 5000000))
(s/def :slack/file
  (slacko-specs--alist-keys
   :opt-un [:slack.file/name :slack.file/url_private :slack.file/permalink
            :slack.file/mimetype :slack.file/pretty_type :slack.file/size]))
(s/def :slack/files (s/coll-of :slack/file :kind listp :max-count 2))

(s/def :slack.reaction/name (slacko-specs--strings "thumbsup" "+1" "eyes"))
(s/def :slack.reaction/count (s/int-in 1 20))
(s/def :slack/reaction
  (slacko-specs--alist-keys :req-un [:slack.reaction/name :slack.reaction/count]))
(s/def :slack/reactions (s/coll-of :slack/reaction :kind listp :max-count 3))

(s/def :slack.attachment/is_share '(t))
(s/def :slack.attachment/author_name (slacko-specs--strings "orig" ""))
(s/def :slack.attachment/author_id :slack/user-id)
(s/def :slack.attachment/channel_id :slack.channel/id)
(s/def :slack.attachment/from_url
  (slacko-specs--strings "https://team.slack.com/archives/C024BE7LR/p1738000000123456"))
(s/def :slack.attachment/text :slack/text)
(s/def :slack.attachment/fallback :slack/text)
(s/def :slack/attachment
  (slacko-specs--alist-keys
   :opt-un [:slack.attachment/is_share :slack.attachment/author_name
            :slack.attachment/author_id :slack.attachment/channel_id
            :slack.attachment/from_url :slack.attachment/text :slack.attachment/fallback]))

(s/def :slack.match/username (s/nilable (slacko-specs--strings "al" "" "Alan Kay")))
(s/def :slack.match/user :slack/user-id)
(s/def :slack.match/text :slack/text)
(s/def :slack.match/channel :slack/channel)
(s/def :slack.match/ts :slack/ts)
(s/def :slack.match/permalink
  (slacko-specs--strings "https://team.slack.com/archives/C024BE7LR/p1738226435123456"
                         "https://grid-acme.enterprise.slack.com/archives/D0123ABCD/p1738226435123456"))
(s/def :slack.match/attachments (s/coll-of :slack/attachment :kind listp :max-count 2))
(s/def :slack.match/files :slack/files)
(s/def :slack.match/reactions :slack/reactions)
(s/def :slack/search-match
  (slacko-specs--alist-keys
   :req-un [:slack.match/ts :slack.match/permalink :slack.match/channel]
   :opt-un [:slack.match/username :slack.match/user :slack.match/text
            :slack.match/attachments :slack.match/files :slack.match/reactions]))

(s/def :slack.message/user :slack/user-id)
(s/def :slack.message/ts :slack/ts)
(s/def :slack.message/text :slack/text)
(s/def :slack.message/files :slack/files)
(s/def :slack.message/reactions :slack/reactions)
(s/def :slack.message/attachments (s/coll-of :slack/attachment :kind listp :max-count 2))
(s/def :slack/message
  (slacko-specs--alist-keys
   :req-un [:slack.message/ts]
   :opt-un [:slack.message/user :slack.message/text :slack.message/files
            :slack.message/reactions :slack.message/attachments]))

(s/def :slack/host (slacko-specs--strings "team.slack.com" "grid-acme.enterprise.slack.com"))

;;; The message `slacko-render-message' takes

(s/def :slacko.share/author-name (s/nilable (slacko-specs--strings "orig" "")))
(s/def :slacko.share/author-id (s/nilable :slack/user-id))
(s/def :slacko.share/channel-id (s/nilable :slack.channel/id))
(s/def :slacko.share/from-url (s/nilable :slack.attachment/from_url))

(s/def :slacko.message/author (s/nilable (slacko-specs--strings "al" "" "Unknown")))
(s/def :slacko.message/author-id (s/nilable :slack/user-id))
(s/def :slacko.message/text :slack/text)
(s/def :slacko.message/ts (s/nilable :slack/ts))
(s/def :slacko.message/permalink
  (slacko-specs--strings "slack://team.slack.com/archives/C024BE7LR/p1738226435123456" ""))
(s/def :slacko.message/level (s/int-in 1 4))
(s/def :slacko.message/files (s/nilable :slack/files))
(s/def :slacko.message/reactions (s/nilable :slack/reactions))
(s/def :slacko.message/host (s/nilable :slack/host))
(s/def :slacko.message/channel-name (s/nilable (slacko-specs--strings "general" "")))
(s/def :slacko.message/channel-id (s/nilable :slack.channel/id))
(s/def :slacko.message/conversation-type '("DM" "Group DM" "Private Channel" "Channel" "Unknown"))
(s/def :slacko.message/share-info
  (s/nilable (s/keys :opt-un [:slacko.share/author-name :slacko.share/author-id
                              :slacko.share/channel-id :slacko.share/from-url])))
(s/def :slacko/message
  (s/keys :req-un [:slacko.message/author :slacko.message/text :slacko.message/ts
                   :slacko.message/permalink :slacko.message/level :slacko.message/host]
          :opt-un [:slacko.message/author-id :slacko.message/files :slacko.message/reactions
                   :slacko.message/channel-name :slacko.message/channel-id
                   :slacko.message/conversation-type :slacko.message/share-info]))

;;; The functions between them

(s/fdef slacko--parse-result
  :args (s/cat :match :slack/search-match)
  :ret :slacko/message)

(s/fdef slacko-thread--normalize-message
  :args (s/cat :msg :slack/message :host :slack/host
               :channel-id :slack.channel/id :level :slacko.message/level)
  :ret :slacko/message)

(s/fdef slacko-render-message
  :args (s/cat :msg :slacko/message)
  :ret markerp)

(provide 'slacko-specs)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-"))
;; End:
;;; slacko-specs.el ends here
