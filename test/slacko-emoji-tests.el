;;; slacko-emoji-tests.el --- tests for slacko-emoji -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2025-2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: February 19, 2025
;; Keywords: tools tests
;; Homepage: https://github.com/agzam/slacko.el
;; Package-Requires: ((emacs "29.4"))
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for slacko-emoji minor mode
;;
;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'slacko-emoji)
(require 'slacko)
(require 'slacko-thread)

(describe "slacko-emoji-mode without emojify"
  (it "names what is missing rather than failing on a void function"
    (with-temp-buffer
      ;; `require' as it behaves on an Emacs that never installed emojify
      (cl-letf* ((orig (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (feature &optional filename noerror)
                    (if (eq feature 'emojify)
                        (unless noerror (signal 'file-missing '("emojify")))
                      (funcall orig feature filename noerror)))))
        (expect (slacko-emoji-mode 1)
                :to-throw 'user-error '("Emoji display needs the emojify package")))
      (expect slacko-emoji-mode :to-be nil))))

(describe "slacko-emoji--shortcode-to-unicode"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "returns unicode for known emoji"
    (expect (slacko-emoji--shortcode-to-unicode ":smile:") :to-equal "😄"))

  (it "returns unicode for thumbsup"
    (expect (slacko-emoji--shortcode-to-unicode ":+1:") :to-equal "👍"))

  (it "returns unicode for heart"
    (expect (slacko-emoji--shortcode-to-unicode ":heart:") :to-equal "❤"))

  (it "returns nil for unknown shortcode"
    (expect (slacko-emoji--shortcode-to-unicode ":not_a_real_emoji_xyz:") :to-be nil))

  (it "returns nil for custom/workspace emoji"
    (expect (slacko-emoji--shortcode-to-unicode ":my_company_logo:") :to-be nil)))

(describe "slacko-emoji--emojify-region"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "places overlays on shortcodes in a buffer"
    (with-temp-buffer
      (insert "Hello :smile: world :fire: end")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let ((ovs (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                             (overlays-in (point-min) (point-max)))))
        (expect (length ovs) :to-equal 2)
        ;; check display properties
        (let ((sorted (sort ovs (lambda (a b) (< (overlay-start a) (overlay-start b))))))
          (expect (overlay-get (nth 0 sorted) 'display) :to-equal "😄")
          (expect (overlay-get (nth 1 sorted) 'display) :to-equal "🔥")))))

  (it "skips unknown shortcodes"
    (with-temp-buffer
      (insert "Hello :nonexistent_emoji: world")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let ((ovs (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                             (overlays-in (point-min) (point-max)))))
        (expect (length ovs) :to-equal 0))))

  (it "does not double-overlay the same shortcode"
    (with-temp-buffer
      (insert ":smile:")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let ((ovs (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                             (overlays-in (point-min) (point-max)))))
        (expect (length ovs) :to-equal 1))))

  (it "stores the shortcode on the overlay"
    (with-temp-buffer
      (insert ":thinking_face:")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let ((ov (car (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                                 (overlays-in (point-min) (point-max))))))
        (expect ov :not :to-be nil)
        (expect (overlay-get ov 'slacko-emoji-shortcode) :to-equal ":thinking_face:")
        (expect (overlay-get ov 'help-echo) :to-equal ":thinking_face:"))))

  (it "covers the shortcode alone as text is typed around it, and goes with it"
    (with-temp-buffer
      (insert ":smile:")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let ((ov (car (overlays-in (point-min) (point-max)))))
        (goto-char (point-min))
        (insert "a")
        (goto-char (point-max))
        (insert "b")
        (expect (buffer-substring (overlay-start ov) (overlay-end ov)) :to-equal ":smile:")
        (delete-region (overlay-start ov) (overlay-end ov))
        (expect (overlay-buffer ov) :to-be nil))))

  (it "lets a count overlay go with its digits"
    (with-temp-buffer
      (insert ":smile: 3")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let ((count (seq-find (lambda (ov) (overlay-get ov 'slacko-emoji-count))
                             (overlays-in (point-min) (point-max)))))
        (goto-char (point-max))
        (insert "0")
        (goto-char (overlay-start count))
        (insert "x")
        (expect (buffer-substring (overlay-start count) (overlay-end count)) :to-equal " 3")
        (delete-region (overlay-start count) (overlay-end count))
        (expect (overlay-buffer count) :to-be nil))))

  ;; a custom emoji downloads with `url-retrieve-synchronously', and the
  ;; reaction callbacks that run while it waits insert into this buffer
  (it "keeps going when a reaction line lands before point during a download"
    (with-temp-buffer
      (insert "a :party: b")
      (let ((emojify-emojis (make-hash-table)))
        (spy-on 'slacko-emoji--resolve :and-call-fake
                (lambda (shortcode _host)
                  (save-excursion (goto-char (point-min)) (insert "reaction\n"))
                  (concat "<" shortcode ">")))
        (slacko-emoji--emojify-region (point-min) (point-max))
        (let ((ov (car (overlays-in (point-min) (point-max)))))
          (expect (buffer-substring (overlay-start ov) (overlay-end ov)) :to-equal ":party:")
          (expect (overlay-get ov 'display) :to-equal "<:party:>")))))

  (it "draws the count after a download that ran searches of its own"
    (with-temp-buffer
      (insert ":party: 3")
      (let ((emojify-emojis (make-hash-table)))
        (spy-on 'slacko-emoji--resolve :and-call-fake
                (lambda (shortcode _host)
                  (string-match "\\(x\\)\\(y\\)\\(z\\)" "xyz")
                  (concat "<" shortcode ">")))
        (slacko-emoji--emojify-region (point-min) (point-max))
        (let ((count (seq-find (lambda (ov) (overlay-get ov 'slacko-emoji-count))
                               (overlays-in (point-min) (point-max)))))
          (expect (buffer-substring (overlay-start count) (overlay-end count)) :to-equal " 3")
          (expect (substring-no-properties (overlay-get count 'display))
                  :to-equal "\u200B3")))))

  (it "asks for each shortcode once, however often it appears"
    (with-temp-buffer
      (insert ":party: 3 :party: 1\n:smile: :party:")
      (let ((emojify-emojis (make-hash-table)))
        (spy-on 'slacko-emoji--resolve :and-call-fake
                (lambda (shortcode _host) (concat "<" shortcode ">")))
        (slacko-emoji--emojify-region (point-min) (point-max))
        (expect (sort (mapcar #'car (spy-calls-all-args 'slacko-emoji--resolve)) #'string<)
                :to-equal '(":party:" ":smile:"))
        (expect (seq-count (lambda (ov) (overlay-get ov 'slacko-emoji-shortcode))
                           (overlays-in (point-min) (point-max)))
                :to-equal 4)))))

(defconst slacko-emoji-tests--reaction-text
  (gen/fmap (lambda (words) (string-join words " "))
            (gen/list (gen/elements '(":smile:" ":party: 3" ":+1: 12" "word" "\n" ":fire:"))))
  "Words, shortcodes and reaction counts, over a few lines.")

(describe "emojifying while reactions arrive"
  (it "puts every overlay on its own shortcode, wherever the lines land"
    (tc/checking "arrivals" 100 [text slacko-emoji-tests--reaction-text
                                 lines (gen/list gen/nat)]
      (with-temp-buffer
        (insert text)
        (let ((emojify-emojis (make-hash-table))
              (shortcodes (how-many ":[a-z0-9_+-]+:" (point-min) (point-max))))
          ;; each resolve lands one reaction line at the start of a line
          (spy-on 'slacko-emoji--resolve :and-call-fake
                  (lambda (shortcode _host)
                    (when-let* ((line (nth (spy-calls-count 'slacko-emoji--resolve) lines)))
                      (save-excursion
                        (goto-char (point-min))
                        (forward-line line)
                        (insert "reaction\n")))
                    (concat "<" shortcode ">")))
          (slacko-emoji--emojify-region (point-min) (point-max))
          (let ((overlays (overlays-in (point-min) (point-max))))
            (expect (seq-remove (lambda (ov)
                                  (equal (buffer-substring-no-properties
                                          (overlay-start ov) (overlay-end ov))
                                         (or (overlay-get ov 'slacko-emoji-shortcode)
                                             (concat " " (substring (overlay-get ov 'display) 1)))))
                                overlays)
                    :to-equal nil)
            (expect (seq-count (lambda (ov) (overlay-get ov 'slacko-emoji-shortcode)) overlays)
                    :to-equal shortcodes)))))))

(describe "slacko-emoji--remove-overlays"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "removes all emoji overlays"
    (with-temp-buffer
      (insert ":smile: :fire: :heart:")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (expect (length (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                                  (overlays-in (point-min) (point-max))))
              :to-be-greater-than 0)
      (slacko-emoji--remove-overlays)
      (expect (length (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                                  (overlays-in (point-min) (point-max))))
              :to-equal 0))))

(describe "slacko-emoji-mode"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "enables and places overlays"
    (with-temp-buffer
      (insert ":smile: hello :fire:")
      (slacko-emoji-mode 1)
      (let ((ovs (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                             (overlays-in (point-min) (point-max)))))
        (expect (length ovs) :to-equal 2))
      (slacko-emoji-mode -1)))

  (it "disables and removes overlays"
    (with-temp-buffer
      (insert ":smile: hello :fire:")
      (slacko-emoji-mode 1)
      (slacko-emoji-mode -1)
      (let ((ovs (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                             (overlays-in (point-min) (point-max)))))
        (expect (length ovs) :to-equal 0))))

  (it "adds post-command-hook when enabled"
    (with-temp-buffer
      (slacko-emoji-mode 1)
      (expect (memq #'slacko-emoji--post-command post-command-hook) :not :to-be nil)
      (slacko-emoji-mode -1)
      (expect (memq #'slacko-emoji--post-command post-command-hook) :to-be nil))))

(describe "slacko-emoji reaction counts"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "renders count as superscript overlay covering space+digits"
    (with-temp-buffer
      (insert ":+1: 3")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let* ((all-ovs (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                                  (overlays-in (point-min) (point-max))))
             (emoji-ovs (seq-filter (lambda (ov) (overlay-get ov 'slacko-emoji-shortcode)) all-ovs))
             (count-ovs (seq-filter (lambda (ov) (overlay-get ov 'slacko-emoji-count)) all-ovs)))
        (expect (length emoji-ovs) :to-equal 1)
        (expect (length count-ovs) :to-equal 1)
        (expect (overlay-get (car emoji-ovs) 'display) :to-equal "👍")
        (expect (list (overlay-start (car emoji-ovs)) (overlay-end (car emoji-ovs)))
                :to-equal '(1 5))
        ;; count overlay covers " 3" (space + digits)
        (let* ((cov (car count-ovs))
               (display (overlay-get cov 'display)))
          (expect (buffer-substring (overlay-start cov) (overlay-end cov))
                  :to-equal " 3")
          (expect display :to-equal "\u200B3")
          (expect (get-text-property 1 'face display) :to-be 'slacko-render-reaction-count)
          (expect (get-text-property 1 'display display) :to-equal '(raise 0.3))
          (expect (overlay-get cov 'evaporate) :to-be t)))))

  (it "handles multiple reactions with counts"
    (with-temp-buffer
      (insert ":+1: 3  :heart: 1  :fire: 12")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let* ((all-ovs (seq-filter (lambda (ov) (eq (overlay-get ov 'category) 'slacko-emoji))
                                  (overlays-in (point-min) (point-max))))
             (count-ovs (seq-filter (lambda (ov) (overlay-get ov 'slacko-emoji-count)) all-ovs)))
        (expect (length count-ovs) :to-equal 3))))

  (it "does not create count overlay when no count follows"
    (with-temp-buffer
      (insert ":smile: hello")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let ((count-ovs (seq-filter (lambda (ov) (overlay-get ov 'slacko-emoji-count))
                                   (overlays-in (point-min) (point-max)))))
        (expect (length count-ovs) :to-equal 0)))))

(describe "auto-enable"
  (it "slacko-search-mode calls slacko-emoji--maybe-enable"
    (spy-on 'slacko-emoji--maybe-enable)
    (with-temp-buffer
      (slacko-search-mode)
      (expect 'slacko-emoji--maybe-enable :to-have-been-called)))

  (it "slacko-thread-mode calls slacko-emoji--maybe-enable"
    (spy-on 'slacko-emoji--maybe-enable)
    (with-temp-buffer
      (slacko-thread-mode)
      (expect 'slacko-emoji--maybe-enable :to-have-been-called))))

(describe "slacko-emoji reveal/conceal"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "reveals shortcode when overlay is at point"
    (with-temp-buffer
      (insert ":smile:")
      (slacko-emoji-mode 1)
      (goto-char (point-min))
      (let ((ov (slacko-emoji--overlay-at-point)))
        (expect ov :not :to-be nil)
        (slacko-emoji--reveal ov)
        (expect (overlay-get ov 'display) :to-be nil))
      (slacko-emoji-mode -1)))

  (it "conceals shortcode restoring the emoji display"
    (with-temp-buffer
      (insert ":smile:")
      (slacko-emoji-mode 1)
      (goto-char (point-min))
      (let ((ov (slacko-emoji--overlay-at-point)))
        (slacko-emoji--reveal ov)
        (expect slacko-emoji--revealed-overlays :to-equal (list ov))
        (slacko-emoji--conceal ov)
        (expect (overlay-get ov 'display) :to-equal "😄")
        (expect slacko-emoji--revealed-overlays :to-be nil))
      (slacko-emoji-mode -1)))

  (it "never reveals a count, nor a shortcode twice"
    (with-temp-buffer
      (insert ":smile: 3")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (let ((emoji (seq-find (lambda (ov) (overlay-get ov 'slacko-emoji-shortcode))
                             (overlays-in (point-min) (point-max))))
            (count (seq-find (lambda (ov) (overlay-get ov 'slacko-emoji-count))
                             (overlays-in (point-min) (point-max)))))
        (slacko-emoji--reveal count)
        (expect (overlay-get count 'display) :to-equal "\u200B3")
        (slacko-emoji--reveal emoji)
        (slacko-emoji--reveal emoji)
        (expect slacko-emoji--revealed-overlays :to-equal (list emoji)))))

  (it "reveals the shortcode under point and conceals the one left behind"
    (with-temp-buffer
      (insert ":smile: :fire:")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (goto-char 2)
      (slacko-emoji--post-command)
      (let ((smile (slacko-emoji--overlay-at-point)))
        (expect (overlay-get smile 'display) :to-be nil)
        (goto-char 10)
        (slacko-emoji--post-command)
        (expect (overlay-get smile 'display) :to-equal "😄")
        (expect (overlay-get (slacko-emoji--overlay-at-point) 'display) :to-be nil)
        (expect slacko-emoji--revealed-overlays
                :to-equal (list (slacko-emoji--overlay-at-point))))))

  (it "forgets what it revealed once the overlays are gone"
    (with-temp-buffer
      (insert ":smile:")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (goto-char (point-min))
      (slacko-emoji--reveal (slacko-emoji--overlay-at-point))
      (slacko-emoji--remove-overlays)
      (expect slacko-emoji--revealed-overlays :to-be nil))))

(describe "slacko-emoji-show-text-at-point"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "says which shortcode the emoji at point stands for"
    (spy-on 'message)
    (with-temp-buffer
      (insert ":smile: x")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (goto-char (point-min))
      (slacko-emoji-show-text-at-point)
      (goto-char (point-max))
      (slacko-emoji-show-text-at-point))
    (expect (spy-calls-all-args 'message)
            :to-equal '(("%s" ":smile:") ("No emoji at point")))))

(defun slacko-emoji-tests--settle ()
  "Run the emoji scans the current buffer's changes queued, until none is left."
  (when (fboundp 'slacko-emoji--scan-pending)
    (while (symbol-value 'slacko-emoji--pending)
      (funcall 'slacko-emoji--scan-pending (current-buffer)))))

(describe "slacko-emoji--after-change"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "shows the emojis of the lines a change touched"
    (with-temp-buffer
      (insert "keep :smile:\nnew :fire: here\nlast :heart:")
      (slacko-emoji--emojify-region (point-min) 13)
      (slacko-emoji--after-change 20 21 0)
      (slacko-emoji-tests--settle)
      (expect (mapcar (lambda (ov) (overlay-get ov 'slacko-emoji-shortcode))
                      (sort (overlays-in (point-min) (point-max))
                            (lambda (a b) (< (overlay-start a) (overlay-start b)))))
              :to-equal '(":smile:" ":fire:"))))

  (it "draws an edited shortcode afresh"
    (with-temp-buffer
      (insert "a :fire: b")
      (slacko-emoji--emojify-region (point-min) (point-max))
      (goto-char 4)
      (delete-char 4)
      (insert "heart")
      (slacko-emoji--after-change 4 9 4)
      (slacko-emoji-tests--settle)
      (let ((overlays (overlays-in (point-min) (point-max))))
        (expect (length overlays) :to-equal 1)
        (expect (overlay-get (car overlays) 'display) :to-equal "❤")
        (expect (overlay-get (car overlays) 'slacko-emoji-shortcode) :to-equal ":heart:"))))

  ;; an error out of a change hook makes Emacs drop every change hook of
  ;; the buffer, org's and font-lock's among them
  (it "keeps the buffer's change hooks when a scan fails"
    (with-temp-buffer
      (slacko-emoji-mode 1)
      (spy-on 'slacko-emoji--emojify-region :and-throw-error 'error)
      (spy-on 'message)
      (expect (insert "x") :not :to-throw)
      (slacko-emoji-tests--settle)
      (expect (memq #'slacko-emoji--after-change after-change-functions) :to-be-truthy)
      (expect (car (spy-calls-args-for 'message 0)) :to-equal "slacko-emoji: %s")
      (slacko-emoji-mode -1)))

  (it "scans as soon as the change is over"
    (with-temp-buffer
      (add-hook 'after-change-functions #'slacko-emoji--after-change nil t)
      (insert "x")
      (expect (time-less-p (timer--time slacko-emoji--timer) (time-add nil 0.5)) :to-be t)
      (cancel-timer slacko-emoji--timer)))

  (it "takes in text that lands at the end of a changed line before the scan"
    (with-temp-buffer
      (let ((emojify-emojis (make-hash-table)))
        (add-hook 'after-change-functions #'slacko-emoji--after-change nil t)
        (spy-on 'slacko-emoji--resolve :and-call-fake
                (lambda (shortcode _host) (concat "<" shortcode ">")))
        (insert ":fire:")
        ;; as from inside another change hook, where nothing queues it
        (let ((inhibit-modification-hooks t))
          (insert " :smile:"))
        (slacko-emoji-tests--settle)
        (expect (sort (seq-keep (lambda (ov) (overlay-get ov 'slacko-emoji-shortcode))
                                (overlays-in (point-min) (point-max)))
                      #'string<)
                :to-equal '(":fire:" ":smile:")))))

  ;; text inserted while a change hook runs runs no change hooks itself
  (it "draws the emojis of a line that lands while another downloads its emoji"
    (with-temp-buffer
      (let ((emojify-emojis (make-hash-table)))
        (add-hook 'after-change-functions #'slacko-emoji--after-change nil t)
        (spy-on 'slacko-emoji--resolve :and-call-fake
                (lambda (shortcode _host)
                  (when (equal shortcode ":party:")
                    (save-excursion (goto-char (point-max)) (insert ":fire: 2\n")))
                  (concat "<" shortcode ">")))
        (insert ":party: 1\n")
        (slacko-emoji-tests--settle)
        (expect (sort (seq-keep (lambda (ov) (overlay-get ov 'slacko-emoji-shortcode))
                                (overlays-in (point-min) (point-max)))
                      #'string<)
                :to-equal '(":fire:" ":party:"))))))

(describe "slacko-emoji-mode setup"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "loads emojify's table only when it is empty"
    (spy-on 'emojify-create-emojify-emojis)
    (with-temp-buffer
      (let ((emojify-emojis (make-hash-table :test #'equal)))
        (slacko-emoji-mode 1)
        (slacko-emoji-mode -1))
      (expect (spy-calls-count 'emojify-create-emojify-emojis) :to-equal 1)
      (let ((emojify-emojis (make-hash-table :test #'equal)))
        (puthash ":x:" (make-hash-table) emojify-emojis)
        (slacko-emoji-mode 1)
        (slacko-emoji-mode -1))
      (expect (spy-calls-count 'emojify-create-emojify-emojis) :to-equal 1)))

  (it "fetches the custom emojis of the buffer's workspace"
    (spy-on 'slacko-emoji--fetch-workspace-emojis)
    (with-temp-buffer
      (slacko-emoji-mode 1)
      (slacko-emoji-mode -1)
      (expect 'slacko-emoji--fetch-workspace-emojis :not :to-have-been-called)
      (setq-local slacko-render-host "team.slack.com")
      (slacko-emoji-mode 1)
      (slacko-emoji-mode -1)
      (expect 'slacko-emoji--fetch-workspace-emojis
              :to-have-been-called-with "team.slack.com")))

  (it "follows changes to the buffer while on, and stops when off"
    (with-temp-buffer
      (slacko-emoji-mode 1)
      (expect (local-variable-p 'after-change-functions) :to-be t)
      (expect (memq #'slacko-emoji--after-change after-change-functions) :to-be-truthy)
      (expect (memq #'slacko-emoji--after-change (default-value 'after-change-functions))
              :to-be nil)
      (slacko-emoji-mode -1)
      (expect (memq #'slacko-emoji--after-change after-change-functions) :to-be nil)))

  (it "drops the scan a change queued when it turns off"
    (with-temp-buffer
      (slacko-emoji-mode 1)
      (insert ":fire:")
      (let ((timer slacko-emoji--timer))
        (expect (timerp timer) :to-be t)
        (slacko-emoji-mode -1)
        (expect (memq timer timer-list) :to-be nil))
      (expect slacko-emoji--pending :to-be nil)
      (expect slacko-emoji--timer :to-be nil))))

(describe "slacko-emoji--maybe-enable"
  (it "turns the mode on in a graphical frame, and not in a terminal"
    (with-temp-buffer
      (spy-on 'display-graphic-p :and-return-value nil)
      (slacko-emoji--maybe-enable)
      (expect slacko-emoji-mode :to-be nil)
      (spy-on 'display-graphic-p :and-return-value t)
      (slacko-emoji--maybe-enable)
      (expect slacko-emoji-mode :to-be t)
      (slacko-emoji-mode -1))))

(defmacro slacko-emoji-tests--with-workspace (emojis &rest body)
  "Run BODY with team.slack.com's custom EMOJIS, an alist of name and value."
  (declare (indent 1))
  `(let ((slacko-emoji--workspace-emojis (make-hash-table :test #'equal))
         (slacko-emoji--workspace-fetched (make-hash-table :test #'equal))
         (table (make-hash-table :test #'equal)))
     (dolist (emoji ,emojis)
       (puthash (car emoji) (cdr emoji) table))
     (puthash "team.slack.com" table slacko-emoji--workspace-emojis)
     ,@body))

(describe "slacko-emoji--resolve-alias"
  (it "follows aliases to the image at the end of the chain"
    (slacko-emoji-tests--with-workspace
        '(("parrot" . "https://emoji/parrot.gif") ("bird" . "alias:parrot")
          ("fowl" . "alias:bird"))
      (expect (slacko-emoji--resolve-alias "fowl" "team.slack.com")
              :to-equal "https://emoji/parrot.gif")
      (expect (slacko-emoji--resolve-alias "nope" "team.slack.com") :to-be nil)
      (expect (slacko-emoji--resolve-alias "parrot" "other.slack.com") :to-be nil)))

  (it "follows four aliases and gives up at the fifth, so a loop ends"
    (slacko-emoji-tests--with-workspace
        '(("a0" . "alias:a1") ("a1" . "alias:a2") ("a2" . "alias:a3") ("a3" . "alias:a4")
          ("a4" . "https://emoji/a.png") ("b0" . "alias:a0") ("loop" . "alias:loop"))
      (expect (slacko-emoji--resolve-alias "a0" "team.slack.com") :to-equal "https://emoji/a.png")
      (expect (slacko-emoji--resolve-alias "b0" "team.slack.com") :to-be nil)
      (expect (slacko-emoji--resolve-alias "loop" "team.slack.com") :to-be nil))))

(describe "slacko-emoji--fetch-workspace-emojis"
  (it "asks emoji.list once and keeps what it lists"
    (slacko-emoji-tests--with-workspace nil
      (spy-on 'message)
      (spy-on 'slacko-creds-api-request :and-return-value
              '((ok . t) (emoji . ((parrot . "https://emoji/parrot.gif")
                                   (bird . "alias:parrot")))))
      (slacko-emoji--fetch-workspace-emojis "acme.slack.com")
      (slacko-emoji--fetch-workspace-emojis "acme.slack.com")
      (expect (spy-calls-count 'slacko-creds-api-request) :to-equal 1)
      (expect (spy-calls-args-for 'slacko-creds-api-request 0)
              :to-equal '("acme.slack.com" "emoji.list" nil))
      (expect (slacko-emoji--resolve-alias "bird" "acme.slack.com")
              :to-equal "https://emoji/parrot.gif")
      (expect 'message :to-have-been-called-with
              "Fetched %d custom emojis for %s" 2 "acme.slack.com")))

  (it "asks once a session, however the asking went"
    (slacko-emoji-tests--with-workspace nil
      (spy-on 'message)
      (spy-on 'slacko-creds-api-request :and-return-value
              '((ok . :json-false) (error . "missing_scope")))
      (slacko-emoji--fetch-workspace-emojis "acme.slack.com")
      (slacko-emoji--fetch-workspace-emojis "acme.slack.com")
      (expect (spy-calls-count 'slacko-creds-api-request) :to-equal 1)
      (expect (gethash "acme.slack.com" slacko-emoji--workspace-emojis) :to-be nil)
      ;; a new spy counts from zero
      (spy-on 'slacko-creds-api-request :and-throw-error 'error)
      (slacko-emoji--fetch-workspace-emojis "other.slack.com")
      (slacko-emoji--fetch-workspace-emojis "other.slack.com")
      (expect (spy-calls-count 'slacko-creds-api-request) :to-equal 1))))

(defmacro slacko-emoji-tests--with-cache (&rest body)
  "Run BODY with the emoji cache in a directory of its own, removed after."
  (declare (indent 0))
  `(let ((slacko-emoji-cache-directory (make-temp-file "slacko-emoji-test-" t)))
     (unwind-protect (progn ,@body)
       (delete-directory slacko-emoji-cache-directory t))))

(describe "slacko-emoji--download-emoji-image"
  (it "keeps the image under the workspace's directory and serves it from there"
    (slacko-emoji-tests--with-cache
      (let ((slacko-emoji-cache-directory (expand-file-name "not/yet" slacko-emoji-cache-directory))
            buffer request)
        (spy-on 'url-retrieve-synchronously :and-call-fake
                (lambda (&rest _)
                  (setq request (list url-request-method url-request-extra-headers
                                      url-cookie-storage url-cookie-secure-storage)
                        buffer (generate-new-buffer " *slacko-emoji-test-response*"))
                  (with-current-buffer buffer
                    (set-buffer-multibyte nil)
                    (insert "HTTP/1.1 200 OK\r\n\r\n\211PNG"))
                  buffer))
        (let ((path (slacko-emoji--download-emoji-image "https://emoji/p.png" "team.slack.com" "parrot")))
          (expect path :to-equal (expand-file-name "team.slack.com/parrot.png"
                                                   slacko-emoji-cache-directory))
          (expect (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally path)
                    (buffer-string))
                  :to-equal "\211PNG")
          (expect (buffer-live-p buffer) :to-be nil)
          (expect (slacko-emoji--download-emoji-image "https://emoji/p.png" "team.slack.com" "parrot")
                  :to-equal path)
          (expect (spy-calls-count 'url-retrieve-synchronously) :to-equal 1)
          (expect (spy-calls-args-for 'url-retrieve-synchronously 0)
                  :to-equal '("https://emoji/p.png" t nil 10))
          ;; the images are public: no credentials, no cookies
          (expect request :to-equal '("GET" nil nil nil))))))

  (it "keeps nothing when the download fails or comes back empty"
    (slacko-emoji-tests--with-cache
      (spy-on 'url-retrieve-synchronously :and-throw-error 'error)
      (expect (slacko-emoji--download-emoji-image "https://emoji/p.png" "team.slack.com" "a")
              :to-be nil)
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest _)
                (let ((buffer (generate-new-buffer " *slacko-emoji-test-response*")))
                  (with-current-buffer buffer (insert "HTTP/1.1 200 OK\r\n\r\n"))
                  buffer)))
      (expect (slacko-emoji--download-emoji-image "https://emoji/p.png" "team.slack.com" "b")
              :to-be nil)
      (expect (directory-files (expand-file-name "team.slack.com" slacko-emoji-cache-directory)
                               nil "\\.png\\'")
              :to-be nil))))

(describe "slacko-emoji--resolve"
  (before-all
    (unless (and (boundp 'emojify-emojis)
                 (hash-table-p emojify-emojis)
                 (> (hash-table-count emojify-emojis) 0))
      (emojify-create-emojify-emojis)))

  (it "draws a custom emoji of the workspace as an image the height of the text"
    (assume (image-type-available-p 'pbm) "Emacs has no PBM support")
    (let ((file (make-temp-file "slacko-emoji-test-" nil ".pbm" "P1\n1 1\n1\n")))
      (unwind-protect
          (slacko-emoji-tests--with-workspace '(("party" . "https://emoji/party.png"))
            (spy-on 'slacko-emoji--download-emoji-image :and-return-value file)
            (let ((image (slacko-emoji--resolve ":party:" "team.slack.com")))
              (expect (image-property image :file) :to-equal file)
              (expect (image-property image :ascent) :to-be 'center)
              (expect (image-property image :height) :to-equal (default-font-height)))
            (expect 'slacko-emoji--download-emoji-image
                    :to-have-been-called-with "https://emoji/party.png" "team.slack.com" "party"))
        (delete-file file))))

  (it "draws nothing it cannot find or show"
    (let ((file (make-temp-file "slacko-emoji-test-" nil ".txt" "not an image")))
      (unwind-protect
          (slacko-emoji-tests--with-workspace '(("party" . "https://emoji/party.png"))
            (spy-on 'slacko-emoji--download-emoji-image :and-return-value file)
            (expect (slacko-emoji--resolve ":party:" nil) :to-be nil)
            (expect (slacko-emoji--resolve ":nope:" "team.slack.com") :to-be nil)
            (expect (slacko-emoji--resolve ":party:" "team.slack.com") :to-be nil)
            (spy-on 'slacko-emoji--download-emoji-image)
            (expect (slacko-emoji--resolve ":party:" "team.slack.com") :to-be nil))
        (delete-file file)))))

;; Local Variables:
;; package-lint-main-file: "slacko.el"
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; slacko-emoji-tests.el ends here
