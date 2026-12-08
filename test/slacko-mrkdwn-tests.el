;;; slacko-mrkdwn-tests.el --- tests for slacko-mrkdwn.el -*- lexical-binding: t; -*-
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
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for Slack mrkdwn to org-mode conversion
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'slacko-mrkdwn)

(defconst slacko-mrkdwn-tests--word
  (gen/elements '("a" "cd" "/src" "5" "min," "x~y" "a~b~c"))
  "Words whose tildes sit between letters.")

(defconst slacko-mrkdwn-tests--no-closer-text
  (gen/fmap (lambda (tokens)
              (string-trim-left
               (mapconcat (lambda (parts) (mapconcat #'identity parts "")) tokens "")))
            (gen/list (gen/tuple (gen/elements '(" " "\t" "\n"))
                                 (gen/elements '("" "~"))
                                 (gen/elements '("" "a" "5" "/src" "(x)" "x," "$5" "..."
                                                 "x~y" "a~b~c")))))
  "Text whose tildes follow whitespace or a line start, or sit inside a word.")

(defconst slacko-mrkdwn-tests--prose
  (gen/elements '("" "run " " now" "see" ", " "(" ")" "\n"))
  "Text without markup.")

(defconst slacko-mrkdwn-tests--code
  (gen/fmap #'concat (gen/vector (gen/elements "a1 ~/.-*_\\") 1 12))
  "Content of inline code, with tildes anywhere in it.")

(defconst slacko-mrkdwn-tests--struck
  (gen/fmap (lambda (parts) (string-join (cons (aref parts 0) (aref parts 1)) " "))
            (gen/tuple slacko-mrkdwn-tests--word
                       (gen/list (gen/fmap (lambda (parts) (mapconcat #'identity parts ""))
                                           (gen/tuple (gen/elements '("" "~"))
                                                      slacko-mrkdwn-tests--word)))))
  "Text that fits between two tildes and holds no tilde that closes them.")

(defun slacko-mrkdwn-tests--marked (mark lead spans last trail)
  "LEAD, each text of SPANS and LAST between two MARKs, then TRAIL.
A span is a vector of its text and the separator after it."
  (concat lead
          (mapconcat (lambda (span) (concat mark (aref span 0) mark (aref span 1))) spans "")
          mark last mark trail))

(defun slacko-mrkdwn-tests--joined (separator gen)
  "Generator of what GEN makes, a list of strings, joined by SEPARATOR."
  (gen/fmap (lambda (parts) (string-join parts separator)) gen))

(defconst slacko-mrkdwn-tests--slack-inline
  (gen/one-of
   [(gen/elements '("a" "word" "x1" "Hi" "café" "&amp;" "&lt;b&gt;" "a&amp;b"))
    (gen/elements '("*b*" "*bold text*" "_i_" "_two words_" "~s~" "~gone now~"))
    (gen/elements '("`x`" "`a b`" "`1 &amp; 2`" "`&lt;p&gt;`" "`*x*`" "`_y_`"))
    (gen/elements '("<https://a.com/p?q=1&amp;r=2|docs>" "<https://a.com/x|*b* c>"
                    "<https://a.com/x>" "<mailto:a@b.c|mail>"))])
  "Inline mrkdwn as Slack sends it: words, emphasis, code, links, entities.
No mentions, which the renderer resolves before converting, and no org
emphasis that Slack has not, such as /x/ or =x=.")

(defconst slacko-mrkdwn-tests--code-line
  (gen/elements '("x = 1" "* item" "#+end_src" ",* c" ",#+x" "  #+end_src"
                  "  * sub" "#+begin_quote" "a &amp; b" "&lt;b&gt;" ""))
  "A line of code, often one org would read as its own markup.")

(defconst slacko-mrkdwn-tests--code-block
  (gen/fmap (lambda (parts)
              (format "```\n%s\n```"
                      (string-trim-right
                       (string-join (cons (aref parts 0) (aref parts 1)) "\n"))))
            (gen/tuple (gen/elements '("x = 1" "* item" "#+end_src" ",* c"))
                       (gen/list slacko-mrkdwn-tests--code-line)))
  "A code block on lines of its own, without a language.")

(defun slacko-mrkdwn-tests--lines (gen)
  "Generator of 2 to 8 lines that GEN makes, joined and trimmed.
Several lines a trial, since every trial pays for an org buffer."
  (gen/fmap (lambda (lines) (string-trim (string-join (append lines nil) "\n")))
            (gen/vector gen 2 8)))

(defconst slacko-mrkdwn-tests--message
  (slacko-mrkdwn-tests--lines
   (gen/frequency
    [[4 (gen/fmap (lambda (parts) (string-join (cons (aref parts 0) (aref parts 1)) " "))
                  (gen/tuple (gen/elements '("a" "Hi" "*b*"))
                             (gen/list slacko-mrkdwn-tests--slack-inline)))]
     [1 slacko-mrkdwn-tests--code-block]
     [1 (gen/return "")]]))
  "A Slack message of lines and code blocks.
A line starts with a word: one starting with &gt; is a quote, which reads
back as text, and one starting with stars is kept out of org's outline.")

(defconst slacko-mrkdwn-tests--org-text
  (slacko-mrkdwn-tests--lines
   (slacko-mrkdwn-tests--joined
    " "
    (gen/fmap
     (lambda (parts) (cons (aref parts 0) (aref parts 1)))
     (gen/tuple
      (gen/elements '("a" "Hi"))
      (gen/list
       (gen/elements '("word" "*b*" "_u_" "+s+" "~c~" "~a & b~" "~x<y~"
                       "[[https://a.com][A]]" "[[https://a.com/x]]"
                       "[[https://a.com][*b* c]]" "&" "<x>" "&amp;" ">")))))))
  "Org text with every markup `slacko-mrkdwn-from-org' translates both ways.
Italic and verbatim are left out: Slack has one italic, which reads back
as underline, and no verbatim.")

(describe "slacko-mrkdwn--convert-code-blocks"
  (it "converts multiline code block with language"
    (let ((input "```python\nprint('hello')\nprint('world')\n```"))
      (expect (slacko-mrkdwn--convert-code-blocks input)
              :to-equal "#+begin_src python\nprint('hello')\nprint('world')\n#+end_src")))

  (it "converts multiline code block without language"
    (let ((input "```\nsome code\nmore code\n```"))
      (expect (slacko-mrkdwn--convert-code-blocks input)
              :to-equal "#+begin_src text\nsome code\nmore code\n#+end_src")))

  (it "converts single-line code block without newlines"
    (let ((input "```export OHI_TOKEN='secret'```"))
      (expect (slacko-mrkdwn--convert-code-blocks input)
              :to-equal "#+begin_src text\nexport OHI_TOKEN='secret'\n#+end_src")))

  (it "converts code block starting on same line without language"
    (let ((input "```stream | project_types\ndiscovered_schema | data\n```"))
      (expect (slacko-mrkdwn--convert-code-blocks input)
              :to-equal "#+begin_src text\nstream | project_types\ndiscovered_schema | data\n#+end_src")))

  (it "does not treat first word as language without newline"
    (let ((input "```server: https://example.com:6448```"))
      (expect (slacko-mrkdwn--convert-code-blocks input)
              :not :to-match "#\\+begin_src server")))

  (it "handles multiple code blocks"
    (let* ((input "Text ```code1``` and ```python\ncode2\n``` end")
           (result (slacko-mrkdwn--convert-code-blocks input)))
      (expect result :to-match "#\\+begin_src")
      (expect result :to-match "code1")
      (expect result :to-match "code2")))

  (it "handles empty code blocks"
    (let ((input "``````"))
      (expect (slacko-mrkdwn--convert-code-blocks input)
              :to-equal "#+begin_src text\n\n#+end_src")))

  (it "trims whitespace from code content"
    (let ((input "```\n  code with spaces  \n```"))
      (expect (slacko-mrkdwn--convert-code-blocks input)
              :to-equal "#+begin_src text\ncode with spaces\n#+end_src")))

  (it "preserves internal whitespace and newlines"
    (let ((input "```\nline1\n\nline2\n  indented\n```"))
      (expect (slacko-mrkdwn--convert-code-blocks input)
              :to-match "line1\n\nline2\n  indented")))

  (it "comma-escapes lines org would read as a heading or a keyword"
    (expect (slacko-mrkdwn--convert-code-blocks "```\n* a\n#+b\nc\n```")
            :to-equal "#+begin_src text\n,* a\n,#+b\nc\n#+end_src")))

(describe "slacko-mrkdwn--convert-inline-code"
  (it "converts single backtick to org verbatim"
    (expect (slacko-mrkdwn--convert-inline-code "`code`")
            :to-equal "~code~"))

  (it "converts multiple inline code segments"
    (expect (slacko-mrkdwn--convert-inline-code "Use `foo` and `bar` here")
            :to-equal "Use ~foo~ and ~bar~ here"))

  (it "handles inline code with special characters"
    (expect (slacko-mrkdwn--convert-inline-code "`$variable` and `function()`")
            :to-equal "~$variable~ and ~function()~"))

  (it "does not convert backticks spanning multiple lines"
    (expect (slacko-mrkdwn--convert-inline-code "`code\nwith\nnewlines`")
            :to-equal "`code\nwith\nnewlines`"))

  (it "handles text without inline code"
    (expect (slacko-mrkdwn--convert-inline-code "regular text")
            :to-equal "regular text"))

  (it "handles empty string"
    (expect (slacko-mrkdwn--convert-inline-code "")
            :to-equal "")))

(describe "slacko-mrkdwn--convert-links"
  (it "converts Slack link with text"
    (expect (slacko-mrkdwn--convert-links "<https://example.com|Example>")
            :to-equal "[[https://example.com][Example]]"))

  (it "converts bare URL"
    (expect (slacko-mrkdwn--convert-links "<https://example.com>")
            :to-equal "[[https://example.com]]"))

  (it "converts multiple links"
    (let ((input "See <https://one.com|One> and <https://two.com>"))
      (expect (slacko-mrkdwn--convert-links input)
              :to-equal "See [[https://one.com][One]] and [[https://two.com]]")))

  (it "converts a bare URL that comes before a labeled one"
    (expect (slacko-mrkdwn--convert-links "<https://a.com> and <https://b.com|B>")
            :to-equal "[[https://a.com]] and [[https://b.com][B]]"))

  (it "handles links with complex URLs"
    (expect (slacko-mrkdwn--convert-links "<https://example.com/path?query=1&foo=bar|Link>")
            :to-equal "[[https://example.com/path?query=1&foo=bar][Link]]"))

  (it "handles text without links"
    (expect (slacko-mrkdwn--convert-links "regular text")
            :to-equal "regular text"))

  (it "handles empty string"
    (expect (slacko-mrkdwn--convert-links "")
            :to-equal "")))

(describe "slacko-mrkdwn--convert-strikethrough"
  (it "converts strikethrough to org format"
    (expect (slacko-mrkdwn--convert-strikethrough "~deleted text~")
            :to-equal "+deleted text+"))

  (it "converts multiple strikethrough segments"
    (expect (slacko-mrkdwn--convert-strikethrough "~one~ and ~two~")
            :to-equal "+one+ and +two+"))

  (it "does not convert tildes spanning multiple lines"
    (expect (slacko-mrkdwn--convert-strikethrough "~multi\nline~")
            :to-equal "~multi\nline~"))

  (it "handles text without strikethrough"
    (expect (slacko-mrkdwn--convert-strikethrough "regular text")
            :to-equal "regular text"))

  (it "strikes nothing between tildes glued to words"
    (expect (slacko-mrkdwn--convert-strikethrough "x~y~z")
            :to-equal "x~y~z"))

  (it "strikes nothing between tildes that face a space"
    (expect (slacko-mrkdwn--convert-strikethrough "~ spaced ~")
            :to-equal "~ spaced ~"))

  (it "does not open on a tilde glued to a word"
    (expect (slacko-mrkdwn--convert-strikethrough "x~y~ z")
            :to-equal "x~y~ z"))

  (it "keeps a run of tildes"
    (expect (slacko-mrkdwn--convert-strikethrough "notes\n~~~~~~\n~done~")
            :to-equal "notes\n~~~~~~\n+done+"))

  (it "strikes the same whatever buffer is current"
    (with-temp-buffer
      (text-mode)
      (expect (slacko-mrkdwn--convert-strikethrough "'~a~' and ~b~")
              :to-equal "'+a+' and +b+")))

  (it "does not close on a tilde that follows a space"
    (expect (slacko-mrkdwn--convert-strikethrough "~cd ~/src~ ok")
            :to-equal "+cd ~/src+ ok"))

  (it "strikes between punctuation and at line ends"
    (expect (slacko-mrkdwn--convert-strikethrough "(~a~), *~b~*.\n~c~")
            :to-equal "(+a+), *+b+*.\n+c+"))

  (it "strikes nothing inside inline code"
    (expect (slacko-mrkdwn--convert-strikethrough "`a ~b~ c` ~d~")
            :to-equal "`a ~b~ c` +d+"))

  (it "does not close on a tilde inside inline code"
    (expect (slacko-mrkdwn--convert-strikethrough "~a `b~ c` d~")
            :to-equal "+a `b~ c` d+"))

  (it "strikes nothing inside Slack's <...> markup"
    (expect (slacko-mrkdwn--convert-strikethrough "<https://x.com/~a~|~b~> ~c~")
            :to-equal "<https://x.com/~a~|~b~> +c+"))

  (it "keeps backslashes of inline code"
    (expect (slacko-mrkdwn--convert-strikethrough "`C:\\dir ~x` ~a~")
            :to-equal "`C:\\dir ~x` +a+")))

(describe "slacko-mrkdwn--convert-blockquotes"
  (it "converts single blockquote line"
    (expect (slacko-mrkdwn--convert-blockquotes "&gt; quoted text")
            :to-equal "│ quoted text"))

  (it "converts blockquote without space after marker"
    (expect (slacko-mrkdwn--convert-blockquotes "&gt;quoted text")
            :to-equal "│ quoted text"))

  (it "converts multiline blockquote"
    (expect (slacko-mrkdwn--convert-blockquotes "&gt; line one\n&gt; line two")
            :to-equal "│ line one\n│ line two"))

  (it "does not convert &gt; in the middle of a line"
    (expect (slacko-mrkdwn--convert-blockquotes "foo &gt; bar")
            :to-equal "foo &gt; bar"))

  (it "handles mixed quoted and unquoted lines"
    (expect (slacko-mrkdwn--convert-blockquotes "normal\n&gt; quoted\nnormal again")
            :to-equal "normal\n│ quoted\nnormal again")))

(describe "slacko-mrkdwn--decode-entities"
  (it "decodes &amp; last so double-encoded entities stay literal"
    (expect (slacko-mrkdwn--decode-entities "&amp;gt; &amp;lt; &amp;amp;")
            :to-equal "&gt; &lt; &amp;")))

(describe "slacko-mrkdwn-to-org"
  (it "handles nil input"
    (expect (slacko-mrkdwn-to-org nil)
            :to-be nil))

  (it "handles empty string"
    (expect (slacko-mrkdwn-to-org "")
            :to-equal ""))

  (it "converts code blocks before links"
    (let* ((input "```server: <https://example.com:6448>```")
           (result (slacko-mrkdwn-to-org input)))
      (expect result :to-match "#\\+begin_src")
      (expect result :to-match "<https://example.com:6448>")
      (expect result :not :to-match "\\[\\[https://example.com")))

  (it "converts links outside code blocks"
    (let* ((input "See <https://example.com|link> and ```code```")
           (result (slacko-mrkdwn-to-org input)))
      (expect result :to-match "\\[\\[https://example.com\\]\\[link\\]\\]")
      (expect result :to-match "#\\+begin_src")))

  (it "handles complex real-world example"
    (let* ((input "If you're using OHI:\n1. <https://devops.com|Console>\n2. Download config\n```server: <https://kubectl.example.com:6448>```\n3. Use `tunnel.sh` script")
           (result (slacko-mrkdwn-to-org input)))
      (expect result :to-match "\\[\\[https://devops.com\\]\\[Console\\]\\]")
      (expect result :to-match "#\\+begin_src")
      (expect result :to-match "server: <https://kubectl.example.com:6448>")
      (expect result :to-match "~tunnel.sh~")))

  (it "preserves formatting markers (bold, italic)"
    (let ((input "*bold* and _italic_ text"))
      (expect (slacko-mrkdwn-to-org input)
              :to-equal "*bold* and _italic_ text")))

  (it "handles mixed inline code and links"
    (let* ((input "Use `command` from <https://example.com|here>")
           (result (slacko-mrkdwn-to-org input)))
      (expect result :to-match "~command~")
      (expect result :to-match "\\[\\[https://example.com\\]\\[here\\]\\]")))

  (it "handles multiple code blocks with different content types"
    (let* ((input "First ```python\ncode1\n``` then ```code2``` and <https://link.com|link>")
           (result (slacko-mrkdwn-to-org input)))
      (expect result :to-match "#\\+begin_src python")
      (expect result :to-match "code1")
      (expect result :to-match "code2")
      (expect result :to-match "\\[\\[https://link.com\\]\\[link\\]\\]")))

  (it "handles code blocks with URLs that should not be converted"
    (let* ((input "Config:\n```\nserver: <https://example.com:8080>\n```\nSee also <https://docs.com|docs>")
           (result (slacko-mrkdwn-to-org input)))
      ;; URL inside code block should NOT be converted to org link
      (expect result :to-match "server: <https://example.com:8080>")
      (expect result :not :to-match "server: \\[\\[https://example.com:8080\\]\\]")
      ;; URL outside code block SHOULD be converted
      (expect result :to-match "\\[\\[https://docs.com\\]\\[docs\\]\\]")))

  (it "handles edge case with adjacent code and links"
    (let* ((input "```code```<https://link.com>")
           (result (slacko-mrkdwn-to-org input)))
      (expect result :to-match "#\\+begin_src")
      (expect result :to-match "\\[\\[https://link.com\\]\\]")))

  (it "handles nested formatting correctly"
    (let* ((input "Text with `inline code` and *bold `code`* and links <https://example.com>")
           (result (slacko-mrkdwn-to-org input)))
      (expect result :to-match "~inline code~")
      (expect result :to-match "~code~")
      (expect result :to-match "\\[\\[https://example.com\\]\\]")))

  (it "decodes &amp; in prose (user-reported example)"
    (let ((input "\"You can also, in all directives, specify keys after &amp; which will not be bound, for documentation or checking purposes.\""))
      (expect (slacko-mrkdwn-to-org input)
              :to-equal "\"You can also, in all directives, specify keys after & which will not be bound, for documentation or checking purposes.\"")))

  (it "decodes mid-line &gt;"
    (expect (slacko-mrkdwn-to-org "foo &gt; bar")
            :to-match "foo > bar"))

  (it "converts line-start &gt; to a quote bar before decoding inner entities"
    (expect (slacko-mrkdwn-to-org "&gt; quoted &amp; text")
            :to-equal "│ quoted & text"))

  (it "decodes entities inside inline code"
    (expect (slacko-mrkdwn-to-org "`a &amp;&amp; b`")
            :to-match "~a && b~"))

  (it "decodes entities inside code blocks"
    (let ((result (slacko-mrkdwn-to-org "```\nif (a &lt; b &amp;&amp; b &gt; c) {}\n```")))
      (expect result :to-match "#\\+begin_src")
      (expect result :to-match "if (a < b && b > c) {}")))

  (it "escapes a code line the way org reads it back"
    (expect (slacko-mrkdwn-to-org "```\n,* c\n```")
            :to-equal "#+begin_src text\n,,* c\n#+end_src")
    (expect (slacko-mrkdwn-to-org "```\na\n  #+end_src\nb\n```")
            :to-equal "#+begin_src text\na\n  ,#+end_src\nb\n#+end_src"))

  (it "keeps a line that starts with a star out of org's outline"
    (expect (slacko-mrkdwn-to-org "* item")
            :to-equal "\N{ZERO WIDTH SPACE}* item"))

  (it "keeps the letter case of what it converts"
    ;; upcasing changes a titlecase digraph such as ǅ, which counts as upper case
    (expect (slacko-mrkdwn-to-org "`ǅǅ` <HTTPS://X.COM|ǅ> <HTTPS://ǅ.COM> ~ǅǅ~")
            :to-equal "~ǅǅ~ [[HTTPS://X.COM][ǅ]] [[HTTPS://ǅ.COM]] +ǅǅ+"))

  (it "puts a code block back as it was, case and backslashes included"
    (expect (slacko-mrkdwn-to-org "Run:\n```\nprintf(\"%s\\n\", Name)\n```")
            :to-equal "Run:\n#+begin_src text\nprintf(\"%s\\n\", Name)\n#+end_src"))

  (describe "reads tildes the way Slack does"
    (it "keeps the tildes of home paths"
      (expect (slacko-mrkdwn-to-org "cd ~/src then ~/bin")
              :to-equal "cd ~/src then ~/bin"))

    (it "keeps the tildes of approximations"
      (expect (slacko-mrkdwn-to-org "about ~5 min, maybe ~10")
              :to-equal "about ~5 min, maybe ~10"))

    (it "keeps tildes inside a word"
      (expect (slacko-mrkdwn-to-org "x~y~z")
              :to-equal "x~y~z"))

    (it "keeps tildes that face a space"
      (expect (slacko-mrkdwn-to-org "~ spaced ~")
              :to-equal "~ spaced ~"))

    (it "keeps the tildes of inline code"
      (expect (slacko-mrkdwn-to-org "run `cp ~/a ~/b` now")
              :to-equal "run ~cp ~/a ~/b~ now"))

    (it "keeps the tildes of a link"
      (expect (slacko-mrkdwn-to-org "see <https://example.com/~user/|home> and ~/x~")
              :to-equal "see [[https://example.com/~user/][home]] and +/x+"))

    (it "strikes a word through"
      (expect (slacko-mrkdwn-to-org "a ~struck~ word")
              :to-equal "a +struck+ word"))

    (it "strikes two spans of one line through"
      (expect (slacko-mrkdwn-to-org "~a~ and ~b~")
              :to-equal "+a+ and +b+"))

    (it "does not pair the tildes of two inline code spans"
      (expect (slacko-mrkdwn-to-org "`~``~`")
              :to-equal "~~~~~~"))

    (it "does not close on a tilde that follows a space"
      (expect (slacko-mrkdwn-to-org "~a ~a~")
              :to-equal "+a ~a+"))

    (it "keeps text in which no tilde can close a strike-through"
      (tc/checking "no closing tilde" 100 [text slacko-mrkdwn-tests--no-closer-text]
        (expect (slacko-mrkdwn-to-org text) :to-equal text)))

    (it "keeps the content of inline code as it is"
      (tc/checking "inline code" 100 [spans (gen/list (gen/tuple slacko-mrkdwn-tests--prose
                                                                 slacko-mrkdwn-tests--code))
                                      tail slacko-mrkdwn-tests--prose]
        (expect (slacko-mrkdwn-to-org
                 (concat (mapconcat (lambda (span) (format "%s`%s`" (aref span 0) (aref span 1)))
                                    spans "")
                         tail))
                :to-equal
                (concat (mapconcat (lambda (span) (format "%s~%s~" (aref span 0) (aref span 1)))
                                   spans "")
                        tail))))

    (it "strikes through what sits between tildes at word boundaries"
      (tc/checking "struck" 100 [lead (gen/elements '("" "see " "a (" "x\n" "*" "_"))
                                 spans (gen/list
                                        (gen/tuple slacko-mrkdwn-tests--struck
                                                   (gen/elements '(" " " and " ", " ") (" "\n"))))
                                 last slacko-mrkdwn-tests--struck
                                 trail (gen/elements '("" " now" ")" ", ok" ".\nnext" "*" "_"))]
        (expect (slacko-mrkdwn-to-org (slacko-mrkdwn-tests--marked "~" lead spans last trail))
                :to-equal (slacko-mrkdwn-tests--marked "+" lead spans last trail))))))

(describe "slacko-mrkdwn-from-org"
  (it "turns org emphasis into Slack's"
    (expect (slacko-mrkdwn-from-org "*b* /i/ _u_ +s+")
            :to-equal "*b* _i_ _u_ ~s~"))

  (it "turns code and verbatim into backticks"
    (expect (slacko-mrkdwn-from-org "run ~make test~ or =make lint=")
            :to-equal "run `make test` or `make lint`"))

  (it "leaves alone what org does not read as markup"
    (expect (slacko-mrkdwn-from-org "a*b*c snake_case 1+1+2 C++ ~/path x+y+")
            :to-equal "a*b*c snake_case 1+1+2 C++ ~/path x+y+"))

  (it "turns links into Slack's, with and without a description"
    (expect (slacko-mrkdwn-from-org
             "[[https://a.com][A]] [[https://b.com]] https://c.com [[mailto:x@y.z][mail]]")
            :to-equal "<https://a.com|A> <https://b.com> <https://c.com> <mailto:x@y.z|mail>"))

  (it "sends a slack: link as the https link it stands for"
    (expect (slacko-mrkdwn-from-org "[[slack://team.slack.com/archives/C1/p1][here]]")
            :to-equal "<https://team.slack.com/archives/C1/p1|here>"))

  (it "keeps a link Slack cannot open as typed"
    (expect (slacko-mrkdwn-from-org "see [[file:notes.org][notes]]")
            :to-equal "see [[file:notes.org][notes]]"))

  (it "turns a src block into a code block without its language"
    (expect (slacko-mrkdwn-from-org "#+begin_src clojure\n(def a 1)\n,* x\n#+end_src\nafter")
            :to-equal "```\n(def a 1)\n* x\n```\nafter"))

  (it "turns a quote block into quoted lines"
    (expect (slacko-mrkdwn-from-org "#+begin_quote\nfirst *b*\nsecond\n#+end_quote\ntail")
            :to-equal "> first *b*\n> second\ntail"))

  (it "turns a line break into a newline"
    (expect (slacko-mrkdwn-from-org "one\\\\\ntwo")
            :to-equal "one\ntwo"))

  (it "escapes &, < and > in text and in code"
    (expect (slacko-mrkdwn-from-org "a < b & c > d =x<y= &amp;")
            :to-equal "a &lt; b &amp; c &gt; d `x&lt;y` &amp;amp;"))

  (it "keeps lists, headings and paragraphs as typed"
    (expect (slacko-mrkdwn-from-org "- one\n- two /x/\n\n* top\nlast")
            :to-equal "- one\n- two _x_\n\n* top\nlast"))

  (it "keeps the blank lines after a block"
    (expect (slacko-mrkdwn-from-org
             "#+begin_src\nx\n#+end_src\n\nafter\n#+begin_quote\nq\n#+end_quote\n\nlast")
            :to-equal "```\nx\n```\n\nafter\n> q\n\nlast"))

  (it "ends where the text ends, after a closing block too"
    (expect (slacko-mrkdwn-from-org "text\n#+begin_src\nx\n#+end_src\n")
            :to-equal "text\n```\nx\n```"))

  (it "starts where the text starts"
    (expect (slacko-mrkdwn-from-org "\n\nfoo") :to-equal "foo"))

  (it "returns plain text without properties"
    (expect (text-properties-at 0 (slacko-mrkdwn-from-org "plain words"))
            :to-be nil)))

(describe "slacko-mrkdwn round trips"
  (it "decodes what it escapes"
    (tc/checking "entities" 100
        [text (slacko-mrkdwn-tests--joined
               "" (gen/list (gen/elements '("&" "<" ">" ";" "amp" "lt" "gt" "#" "a" " "
                                            "&amp;" "&lt;" "&gt;"))))]
      (expect (slacko-mrkdwn--decode-entities (slacko-mrkdwn--escape text))
              :to-equal text)))

  (it "gives back the Slack message it turned into org"
    (tc/checking "mrkdwn" 30 [message slacko-mrkdwn-tests--message]
      (expect (slacko-mrkdwn-from-org (slacko-mrkdwn-to-org message))
              :to-equal message)))

  (it "gives back the org text it turned into mrkdwn"
    (tc/checking "org" 30 [text slacko-mrkdwn-tests--org-text]
      (expect (slacko-mrkdwn-to-org (slacko-mrkdwn-from-org text))
              :to-equal text)))

  (it "keeps every line of a message out of org's outline"
    (tc/checking "outline" 30
        [message (slacko-mrkdwn-tests--lines
                  (gen/one-of [(gen/elements '("* item" "** sub item" "*** " "*b* x"
                                               "a * b" "x"))
                               slacko-mrkdwn-tests--code-block]))]
      (expect (with-temp-buffer
                (delay-mode-hooks (org-mode))
                (insert (slacko-mrkdwn-to-org message))
                (org-element-map (org-element-parse-buffer) 'headline #'identity))
              :to-be nil))))

;; Local Variables:
;; package-lint-main-file: "slacko.el"
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; slacko-mrkdwn-tests.el ends here
