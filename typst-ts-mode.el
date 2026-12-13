;;; typst-ts-mode.el --- Tree Sitter support for Typst  -*- lexical-binding: t; -*-
;; Copyright (C) 2023-2025 The typst-ts-mode Project Contributors

;; Version: 0.12.3
;; Author: Ziqi Yang <mr.meowking@anche.no>
;; Maintainer: Ziqi Yang <mr.meowking@anche.no>
;;   Huan Nguyen <nguyenthieuhuan@gmail.com>
;; Keywords: typst languages tree-sitter
;; URL: https://codeberg.org/meow_king/typst-ts-mode
;; License: GNU General Public License >= 3
;; Package-Requires: ((emacs "29.1"))

;; This file is NOT part of Emacs.
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Tree Sitter Support for Typst

;;; Code:

(require 'cl-lib)
(require 'treesit)
(require 'outline)
(require 'elec-pair)
(require 'easymenu)

(require 'typst-ts-variables)
(require 'typst-ts-embedding-lang-settings)
(require 'typst-ts-core)
(require 'typst-ts-faces)
(require 'typst-ts-compile)
(require 'typst-ts-watch-mode)
(require 'typst-ts-edit-indirect)
(require 'typst-ts-editing)
(require 'typst-ts-lsp)
(require 'typst-ts-misc-commands)
(require 'typst-ts-transient)

;; ==============================================================================
;; Typst has three modes: markup, code and math.  The syntax table has
;; what holds in all of them; `typst-ts--syntax-propertize' corrects it
;; from the syntax tree where a character means different things.
(defvar typst-ts-syntax-table
  (let ((st (make-syntax-table)))
    ;; comment
    (modify-syntax-entry  ?/     ". 124b"  st)
    (modify-syntax-entry  ?*     ". 23"    st)
    (modify-syntax-entry  ?\n    "> b"     st)
    ;; "$" is a word character in the standard table, so word and sexp
    ;; motions took "y$" in "$x + y$" as one word.  The syntax tree pairs
    ;; the "$" of math (see `typst-ts--list-node-p').
    (modify-syntax-entry  ?$     "."       st)
    st))

(defun typst-ts--syntax-propertize (beg end)
  "Set the syntax of characters from BEG to END by the syntax tree.
A double quote delimits strings only in strings (in markup it is a quote),
\"/\" and \"*\" start and end comments only in comments (and not
in URLs or around strong text), and the backticks around raw text
delimit it like a string.  See `syntax-propertize-function'."
  (goto-char beg)
  (while (re-search-forward "[\"/*`]" end t)
    (let* ((pos (match-beginning 0))
           (char (char-after pos))
           (outer
            (treesit-parent-until
             (treesit-node-at pos 'typst)
             (lambda (n)
               (member (treesit-node-type n)
                       '("string" "comment" "raw_span" "raw_blck")))
             t))
           (type (treesit-node-type outer))
           (edge (and outer
                      (or (= pos (treesit-node-start outer))
                          (= pos (1- (treesit-node-end outer)))))))
      (pcase char
        (?\" (unless (equal type "string")
               (put-text-property pos (1+ pos) 'syntax-table
                                  (string-to-syntax "."))))
        ((or ?/ ?*) (unless (equal type "comment")
                      (put-text-property pos (1+ pos) 'syntax-table
                                         (string-to-syntax "."))))
        (?` (put-text-property pos (1+ pos) 'syntax-table
                               (string-to-syntax
                                (if (and edge (member type '("raw_span" "raw_blck")))
                                    "|"
                                  "."))))))))

(defun typst-ts--syntax-flush (ranges _parser)
  "Make syntax properties be set again where the tree changed, at RANGES.
Text before an edit can change meaning, for example the backtick
that a raw text closed later opens.  For `treesit-parser-add-notifier'."
  (when ranges
    (syntax-ppss-flush-cache (apply #'min (mapcar #'car ranges)))))

(defun typst-ts--syntax-reparse (&rest _)
  "Reparse now, so that `typst-ts--syntax-flush' sees the changes.
The parser reparses only when the tree is used, and `syntax-ppss'
does not use it for text it has already propertized.  For
`after-change-functions'."
  (when (treesit-parser-p treesit-primary-parser)
    (treesit-parser-root-node treesit-primary-parser)))

(defvar typst-ts-font-lock-settings
  (treesit-font-lock-rules
   :language 'typst
   :feature 'comment
   '((comment) @font-lock-comment-face)

   ;; `ref' should be placed before `shorthand' to render properly
   ;; e.g. @CitationKey[p.~7]
   :language 'typst
   :feature 'markup-basic  ; part 1
   '((ref "@" @typst-ts-markup-reference-indicator-face) @typst-ts--fontify-ref)

   :language 'typst
   :feature 'common
   '((shorthand) @typst-ts-shorthand-face
     (ERROR) @typst-ts-error-face)

   :language 'typst
   :feature 'markup-basic  ; part 2
   `(,@(if typst-ts-markup-header-same-height
           '((heading _ @typst-ts-markup-header-indicator-face (text) @typst-ts-markup-header-face))
         '((heading "=" @typst-ts-markup-header-indicator-face-1
                    (text) @typst-ts-markup-header-face-1)
           (heading "==" @typst-ts-markup-header-indicator-face-2
                    (text) @typst-ts-markup-header-face-2)
           (heading "===" @typst-ts-markup-header-indicator-face-3
                    (text) @typst-ts-markup-header-face-3)
           (heading "====" @typst-ts-markup-header-indicator-face-4
                    (text) @typst-ts-markup-header-face-4)
           (heading "=====" @typst-ts-markup-header-indicator-face-5
                    (text) @typst-ts-markup-header-face-5)
           (heading "======" @typst-ts-markup-header-indicator-face-6
                    (text) @typst-ts-markup-header-face-6)))
     (emph
      "_" @typst-ts-markup-emphasis-indicator-face
      (text) @typst-ts-markup-emphasis-face
      "_" @typst-ts-markup-emphasis-indicator-face)
     (strong
      "*" @typst-ts-markup-strong-indicator-face
      (text) @typst-ts-markup-strong-face
      "*" @typst-ts-markup-strong-indicator-face)
     (item
      "-" @typst-ts-markup-item-indicator-face)
     (term
      "/" @typst-ts-markup-term-indicator-face
      term: (text) @typst-ts-markup-term-term-face
      ":" @typst-ts-markup-term-indicator-face
      (text) @typst-ts-markup-term-description-face)
     (escape) @typst-ts-markup-escape-face
     (raw_span
      "`" @typst-ts-markup-rawspan-indicator-face
      (blob) @typst-ts-markup-rawspan-blob-face
      "`" @typst-ts-markup-rawspan-indicator-face)
     (raw_blck
      "```" @typst-ts-markup-rawblock-indicator-face
      (ident) :? @typst-ts-markup-rawblock-lang-face
      ;; NOTE let embedded language fontify blob
      ,@(if typst-ts-enable-raw-blocks-highlight
            '((blob) @typst-ts-highlight-raw-block-fn)
          '((blob) @typst-ts-markup-rawblock-blob-face))
      "```" @typst-ts-markup-rawblock-indicator-face)
     (label "<" @typst-ts-markup-label-indicator-face
            ">" @typst-ts-markup-label-indicator-face)
     (label) @typst-ts--fontify-label)

   :language 'typst
   :feature 'markup-standard
   '((linebreak) @typst-ts-markup-linebreak-face
     (url) @typst-ts-markup-url-face
     (quote) @typst-ts-markup-quote-face)

   ;; please note that some feature there also in the math mode
   :language 'typst
   :feature 'code-basic
   '("#" @typst-ts-code-indicator-face
     ;; "end" @typst-ts-code-indicator-face ;; "end" is nothing but only a indicator
     (string) @font-lock-string-face
     (bool) @font-lock-constant-face
     (none) @font-lock-constant-face
     (auto) @font-lock-constant-face

     (in ["in" "not"] @font-lock-keyword-face)
     (and "and" @font-lock-keyword-face)
     (or "or" @font-lock-keyword-face)
     (not "not" @font-lock-keyword-face)
     (let "let" @font-lock-keyword-face)
     (branch ["if" "else"] @font-lock-keyword-face)
     (while "while" @font-lock-keyword-face)
     (for ["for" "in"] @font-lock-keyword-face)
     (import "import" @font-lock-keyword-face)
     (as "as" @font-lock-keyword-face)
     (include "include" @font-lock-keyword-face)
     (show "show" @font-lock-keyword-face)
     (set "set" @font-lock-keyword-face)
     (context "context" @font-lock-keyword-face)
     (return "return" @font-lock-keyword-face)
     (flow ["break" "continue"] @font-lock-keyword-face)

     (call ;; function
      item: (ident) @font-lock-function-call-face)
     (call ;; method
      item: (field field: (ident) @font-lock-function-call-face))
     (tagged field: (ident) @font-lock-variable-name-face)
     (field field: (ident) @font-lock-constant-face))

   :language 'typst
   :feature 'code-standard
   '((ident) @font-lock-variable-use-face)

   :language 'typst
   :feature 'code-extended
   '((number) @font-lock-number-face

     (content ["[" "]"] @font-lock-punctuation-face)
     (sign ["+" "-"] @font-lock-operator-face)
     (add "+" @font-lock-operator-face)
     (sub "-" @font-lock-operator-face)
     (mul "*" @font-lock-operator-face)
     (div "/" @font-lock-operator-face)
     (cmp ["==" "<=" ">=" "!=" "<" ">"] @font-lock-operator-face)
     (wildcard) @font-lock-operator-face

     ["(" ")" "{" "}"] @font-lock-punctuation-face
     ["," ";" ".." ":" "sep"] @font-lock-punctuation-face
     "assign" @font-lock-punctuation-face
     (field "." @font-lock-punctuation-face))

   :language 'typst
   :feature 'math-basic
   '((math "$" @typst-ts-math-indicator-face))

   :language 'typst
   :feature 'math-standard  ; part 1
   '((symbol) @font-lock-constant-face
     (letter) @font-lock-constant-face)

   :language 'typst
   :feature 'math-standard  ; part 2
   :override 'append
   '((attach
      ["^" "_"] @typst-ts-script-char-face
      (_) @typst-ts-render-math-scripts-fn))

   :language 'typst
   :feature 'math-extended
   '((fraction "/" @font-lock-operator-face)
     (fac "!" @font-lock-operator-face)
     (attach ["^" "_"] @font-lock-operator-face)
     (align) @font-lock-operator-face)

   :language 'typst
   :feature 'math-standard  ; part 3
   :override 'append
   '((math) @typst-ts-math-face))

  "Font lock rules for `typst-ts-mode'.
If you want to enable/disable specific font lock feature, please change
`treesit-font-lock-level' or modify `typst-ts-font-lock-feature-list'.")

;; modified from Auctex
(defun typst-ts-unfontify-region (beg end &rest _ignored)
  "Unfontify region from BEG to END.
Also remove the display of math scripts, which
`typst-ts-render-math-scripts-fn' marks with `typst-ts-math-script',
whatever `typst-ts-math-script-display' makes it."
  (font-lock-default-unfontify-region beg end)
  (while (< beg end)
    (let ((next (next-single-property-change beg 'display nil end))
          (prop (get-text-property beg 'display)))
      (when (or (get-text-property beg 'typst-ts-math-script)
                (and (eq (car-safe prop) 'raise)
                     (null (cddr prop))))
        (remove-text-properties
         beg next '(display nil rear-nonsticky nil typst-ts-math-script nil)))
      (setq beg next))))


(defun typst-ts-render-math-scripts-fn (node _override _start _end)
  "Font lock function for math scripts.
NODE: see `treesit-font-lock-rules'."
  (let* ((ns (treesit-node-start node))
         (ne (treesit-node-end node))
         (prev-node-text (treesit-node-text (treesit-node-prev-sibling node)))
         (display-properties (pcase prev-node-text
                               ("_" (car typst-ts-math-script-display))
                               ("^" (cdr typst-ts-math-script-display))))
         (face (pcase prev-node-text
                 ("_" 'typst-ts-subscript-face)
                 ("^" 'typst-ts-superscript-face))))
    (add-text-properties
     ns ne
     `(
       rear-nonsticky (display)
       display ,display-properties
       typst-ts-math-script t))
    (add-face-text-property
     ns ne
     face)))

(defun typst-ts--fontify-label (node override start end)
  "Fontify the name of label NODE, between its < and >.
The grammar has no node for the name.  OVERRIDE, START and END are
as in `treesit-font-lock-rules'."
  (treesit-fontify-with-override
   (1+ (treesit-node-start node)) (1- (treesit-node-end node))
   'typst-ts-markup-label-face override start end))

(defun typst-ts--fontify-ref (node override start end)
  "Fontify the label of reference NODE, from after its @ to its supplement.
The grammar has no node for the label.  OVERRIDE, START and END are
as in `treesit-font-lock-rules'."
  (let ((content (car (treesit-filter-child
                       node (lambda (n) (equal (treesit-node-type n) "content"))))))
    (treesit-fontify-with-override
     (1+ (treesit-node-start node))
     (if content (treesit-node-start content) (treesit-node-end node))
     'typst-ts-markup-reference-face override start end)))

(defun typst-ts-highlight-raw-block-fn (blob-node _override _start _end)
  "A function used in function `typst-ts-font-lock-rules'.
This function assign `typst-ts-markup-rawblock-blob-face' to those raw block
whose language cannot be found or be loaded.
BLOB-NODE."
  (let* ((bns (treesit-node-start blob-node))
         (bne (treesit-node-end blob-node))
         (lang-node (treesit-node-prev-sibling blob-node))
         (lang-mode (and (equal (treesit-node-type lang-node) "ident")
                         (typst-ts-els-get-lang-mode
                          (treesit-node-text lang-node t)))))

    (if lang-mode
        (typst-ts-els-fontify-raw-block lang-mode bns bne)
      (put-text-property bns bne 'face 'typst-ts-markup-rawblock-blob-face))))

(defun typst-ts--list-node-p (node)
  "Return non-nil if NODE is a list for sexp motion.
That is a node between delimiters, like (...), [...], {...}, $...$,
\"...\", *...*, _..._, `...` or <...>, and embedded code #... (so
that the whole of #f(x)[y] is one sexp in markup)."
  (or (equal (treesit-node-type node) "code")
      (when-let* ((first (treesit-node-child node 0)))
        (and (member (treesit-node-type first)
                     '("(" "[" "{" "$" "\"" "*" "_" "`" "<"))
             (> (treesit-node-child-count node) 1)))))

(defun typst-ts--bare-bracket-p (node)
  "Return non-nil if NODE is a bracket of math call arguments.
In math, f(a, b) has no node around its arguments: the brackets are
children of the call, so the tree has no list there.  Sexp motion
from such a bracket uses the syntax table, which pairs it.  (The
grammar wraps some of these brackets in a node of the same type.)"
  (let ((type (treesit-node-type node))
        (parent (treesit-node-parent node)))
    (while (and parent (equal (treesit-node-type parent) type))
      (setq parent (treesit-node-parent parent)))
    (and (member type '("(" ")" "[" "]" "{" "}"))
         parent
         (member (treesit-node-type parent) '("call" "apply")))))

(defvar typst-ts-thing-settings
  `((typst
     (sexp (not ,(rx bos (or "source_file" "formula" "parbreak"
                             "section" "content" "linebreak" "space")
                     eos)))
     (list typst-ts--list-node-p)
     (sexp-default typst-ts--bare-bracket-p)
     (text ,(rx bos (or "text" "comment" "blob") eos))))
  "`treesit-thing-settings' for `typst-ts-mode'.
Lists are the delimited nodes (`typst-ts--list-node-p'), so they
include $...$, *...* and _..._; within a list, atoms such as
identifiers and words move as the syntax table says.
\\[treesit-cycle-sexp-thing] switches to moving over every node
\(`sexp') instead.")

(defconst typst-ts-font-lock-feature-list
  '((comment common)
    (markup-basic code-basic math-basic)
    (markup-standard code-standard math-standard)
    (code-extended math-extended)))


(defun typst-ts-indent--grand-parent-bol (_node parent _bol)
  "Return the grand parent beginning of line position.
NODE, PARENT and BOL see `treesit-simple-indent-rules'."
  (save-excursion
    (goto-char (treesit-node-start (treesit-node-parent parent)))
    (back-to-indentation)
    (point)))

(defun typst-ts-indent--no-node-section-container-p (node parent _bol)
  "Whether the current structure is nil -> parbreak -> container -> section.
NODE, PARENT and BOL see `treesit-simple-indent-rules'."
  (unless node
    (let* ((parent-type (treesit-node-type parent))
           (gp-node (treesit-node-parent parent))
           (gp-node-type (treesit-node-type gp-node))
           (ggp-node-type (treesit-node-type (treesit-node-parent gp-node))))
      (and
       (equal "parbreak" parent-type)
       (string-match-p typst-ts--container-node-types-regexp gp-node-type)
       (equal "section" ggp-node-type)))))

;; Math calls like cases(...), and lines in display math (also while it
;; is unclosed, or after a blank line), which the rules below would
;; leave at the indentation of the line before or at column 0.

(defun typst-ts-indent--math-call (node parent bol)
  "Return the math call whose arguments the line at BOL is part of.
NODE and PARENT are as in `treesit-simple-indent-rules'.  Math calls
like cases(...) have no node around their arguments, so the
container rules miss them."
  (let ((n (or node parent))
        found)
    (when (and (null node) parent
               (equal (treesit-node-type parent) "call")
               (< (treesit-node-start parent) bol))
      (setq found parent))
    (while (and n (not found))
      (let ((p (treesit-node-parent n)))
        (cond
         ((or (null p) (member (treesit-node-type n) '("math" "code")))
          (setq n nil))
         ((and (equal (treesit-node-type p) "call")
               (not (equal (treesit-node-field-name n) "item"))
               (< (treesit-node-start p) bol))
          (setq found p))
         (t (setq n p)))))
    ;; Only calls in math: code calls have their own container nodes.
    (and found
         (equal (treesit-node-type
                 (treesit-parent-until
                  found (lambda (x) (member (treesit-node-type x)
                                            '("math" "code")))))
                "math")
         found)))

(defun typst-ts-indent--math-call-first-arg (call)
  "Return the first argument of CALL if it is on the line of its \"(\"."
  (when-let* ((open (cl-find "(" (treesit-node-children call)
                             :key #'treesit-node-type :test #'equal))
              (arg (treesit-node-next-sibling open))
              ((not (equal (treesit-node-type arg) ")"))))
    (and (= (line-number-at-pos (treesit-node-start open))
            (line-number-at-pos (treesit-node-start arg)))
         arg)))

(defun typst-ts-indent--math-call-closing-p (node call)
  "Return non-nil if NODE is the closing parenthesis of CALL."
  (and node (equal (treesit-node-type node) ")")
       (treesit-node-eq (treesit-node-parent node) call)))

(defun typst-ts-indent--math-call-anchor (node parent bol)
  "Return the anchor for a line in the arguments of a math call.
That is the first argument when it follows the \"(\" on its line,
as in vec(a,, and else the indentation of the line where the call
starts.  NODE, PARENT and BOL are as in `treesit-simple-indent-rules'."
  (let* ((call (typst-ts-indent--math-call node parent bol))
         (first (typst-ts-indent--math-call-first-arg call)))
    (if (and first (not (typst-ts-indent--math-call-closing-p node call)))
        (treesit-node-start first)
      (save-excursion
        (goto-char (treesit-node-start call))
        (back-to-indentation)
        (point)))))

(defun typst-ts-indent--math-call-offset (node parent bol)
  "Return the indentation offset for a line in a math call.
Arguments go one step past the line where the call starts, unless
they line up with a first argument on the line of the \"(\"; the
closing parenthesis lines up with the line where the call starts.
NODE, PARENT and BOL are as in `treesit-simple-indent-rules'."
  (let ((call (typst-ts-indent--math-call node parent bol)))
    (if (or (typst-ts-indent--math-call-closing-p node call)
            (typst-ts-indent--math-call-first-arg call))
        0
      typst-ts-indent-offset)))

(defun typst-ts-indent--math-opener (node parent bol)
  "Return the opening \"$\" of display math that the line at BOL is in.
Only when that \"$\" is on an earlier line, and the math is the
innermost container of the line.  While the math is still unclosed,
the parser makes it an ERROR, so then count the \"$\" in the ERROR.
NODE and PARENT are as in `treesit-simple-indent-rules'."
  (let* ((start (or node parent (treesit-node-on bol bol)))
         (container (treesit-parent-until
                     start
                     (lambda (n)
                       (string-match-p
                        (concat "\\`\\(?:" typst-ts--container-node-types-regexp
                                "\\|ERROR\\)\\'")
                        (treesit-node-type n)))
                     t))
         (open
          (pcase (and container (treesit-node-type container))
            ("math" (treesit-node-start container))
            ("ERROR"
             (save-excursion
               (let ((dollars nil))
                 (goto-char (treesit-node-start container))
                 (while (re-search-forward "\\(?:^\\|[^\\]\\)\\(\\$\\)" bol t)
                   (push (match-beginning 1) dollars)
                   (goto-char (match-end 1)))
                 (and (cl-oddp (length dollars)) (car dollars))))))))
    (and open
         (< open (save-excursion (goto-char bol) (line-beginning-position)))
         open)))

(defun typst-ts-indent--math-opener-anchor (node parent bol)
  "Return the indentation of the line with the math's opening \"$\".
NODE, PARENT and BOL are as in `treesit-simple-indent-rules'."
  (save-excursion
    (goto-char (typst-ts-indent--math-opener node parent bol))
    (back-to-indentation)
    (point)))

(defun typst-ts-indent--math-opener-offset (_node _parent bol)
  "Return 0 for a line starting with the closing \"$\", else one step.
BOL is as in `treesit-simple-indent-rules'."
  (if (eq (char-after bol) ?$) 0 typst-ts-indent-offset))

(defvar typst-ts-indent-rules
  ;; debug tips:
  ;; use `typst-ts/util/setup-indent-debug-environment' function in `side/utils.el'
  ;; it basically does these (with some extra trivial stuffs):
  ;; 1. `toggle-debug-on-error' to make sure you indentation code error report
  ;; 2. enable `treesit--indent-verbose' to see what indentation rule matches
  ;; 3. `treesit-inspect-mode' or `treesit-inspect-node-at-point'

  ;; `indentation-test.typ' file is used for testing indentation.

  ;; no-node situation: often in insert mode > hit return at the line ending
  ;; `typst-ts-indent-line-function' is created for handling end of buffer
  ;;  edge cases

  ;; Note electric-pair-mode will auto insert newline character when condition meets
  ;; see `typst-ts-electric-pair-open-newline-between-pairs-psif'
  ;; It may be better to turn off `electric-pair-open-newline-between-pairs'
  `((typst
     ;; ((lambda (node parent bol)  ; NOTE
     ;;    (message "%s %s %s %s %s" node parent
     ;;             (treesit-node-parent parent)
     ;;             (treesit-node-parent (treesit-node-parent parent)) bol)
     ;;    nil)
     ;;  parent-bol 0)

     (typst-ts-indent--math-call typst-ts-indent--math-call-anchor
                                 typst-ts-indent--math-call-offset)
     (typst-ts-indent--math-opener typst-ts-indent--math-opener-anchor
                                   typst-ts-indent--math-opener-offset)

     ((and no-node (parent-is "source_file")) prev-line 0)
     ((parent-is "source_file") column-0 0)

     ((n-p-gp ,(regexp-opt '(")" "]" "}" "$"))
              ,typst-ts--container-node-types-regexp
              nil)
      parent-bol 0)

     ;; math
     ;; math align, example:
     ;; sum_(k=0)^n k
     ;;   &= 1 + ... + n \
     ((node-is "align") parent-bol typst-ts-indent-offset)

     ;; code field, example:
     ;; "a b c"
     ;;   .split(" ")
     ((n-p-gp "." "field" nil) parent-bol typst-ts-indent-offset)

     ((parent-is "comment") prev-adaptive-prefix 0)

     ;; item - child item
     ((and (node-is "item") (parent-is "item")) parent-bol
      typst-ts-indent-offset)

     ;; multi-line item
     ;; -  #[hi] foo
     ;;    bar
     ;; my try with `prev-adaptive-prefix' failed even after set the
     ;; `adaptive-fill-regexp'
     ((match nil "item" nil 2 nil)
      typst-ts--indentation-multiline-item-get-anchor 0)

     ;; item - new item content should follow its previous line's indentation
     ;; level
     ;; e.g.
     ;; -  hi | <- return (newline command)
     ((and no-node
           typst-ts--indentation-prev-line-is-item-p
           ;; not in container
           ;; example:
           ;; - hi
           ;;   hi #[
           ;;     - hello | <- return
           ;;   ]
           typst-ts--indentation-editing-not-inside-code-container-p)
      typst-ts--indentation-multiline-item-get-anchor_ 0)

     ;; raw block
     ;; whether normally or in insertion, the current node is always nil...
     ((n-p-gp nil "blob" "raw_blck")
      no-indent 0)

     ((match "```" "raw_blck" nil 2 3 )
      parent-bol 0)

     ;; inside container && container is direct child of "section" (headline)
     (typst-ts-indent--no-node-section-container-p
      great-grand-parent 0)
     ((n-p-gp nil ,typst-ts--container-node-types-regexp "section")
      grand-parent 0)

     ;; inside container
     ((and no-node (n-p-gp nil "parbreak" ,typst-ts--container-node-types-regexp))
      typst-ts-indent--grand-parent-bol typst-ts-indent-offset)
     ((parent-is ,typst-ts--container-node-types-regexp)
      parent-bol typst-ts-indent-offset)

     (no-node parent-bol 0)

     ((parent-is "ERROR") no-indent 0)

     ;; example: (item (text) (text) (text)) when `(text)' is in different line
     (catch-all prev-line 0)))
  "Tree-sitter indent rules for `typst-ts-mode'.")

(defun typst-ts--indentation-multiline-item-get-anchor (_node parent _bol)
  "Return the start of second child of PARENT."
  (treesit-node-start (treesit-node-child parent 1)))

(defun typst-ts--indentation-multiline-item-get-anchor_ (_node _parent _bol)
  "Return the start of second child of the current item.
This function is meant to be used when user hits a return key."
  (treesit-node-start
   (treesit-node-child
    (typst-ts-core-parent-util-type
     (treesit-node-at
      (save-excursion
        (forward-line -1)
        (back-to-indentation)
        (point)))
     "item" t)
    1)))

(defun typst-ts--indentation-prev-line-is-item-p (_node _parent _bol)
  "Detect whether the previous line is a item."
  (save-excursion
    (forward-line -1)
    (back-to-indentation)
    (typst-ts-core-parent-util-type
     (treesit-node-at (point))
     "item" t)))

(defun typst-ts--indentation-editing-not-inside-code-container-p
    (node parent _bol)
  "NODE, PARENT and BOL see `treesit-simple-indent-rules'."
  (let* ((gp-node (treesit-node-parent parent))
         (ggp-node (treesit-node-parent gp-node)))
    (not (and
          (null node)
          (equal (treesit-node-type parent) "parbreak")
          (equal (treesit-node-type gp-node) "content")
          (equal (treesit-node-type ggp-node) "code")))))


(defun typst-ts-comment-setup()
  "Setup comment related stuffs for `typst-ts-mode'."
  ;; stolen from `c-ts-common-comment-setup'
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip (rx (or (seq "/" (+ "/"))
                                         (seq "/" (+ "*")))
                                     (* (syntax whitespace))))
  (setq-local comment-end-skip
              (rx (* (syntax whitespace))
                  (group (or (syntax comment-end)
                             (seq (+ "*") "/"))))))

(defun typst-ts--imenu-function-defintion-p (node)
  "Whether NODE is a function defintion node."
  (let* ((parent-node (treesit-node-parent node))
         (grandparent-node (treesit-node-parent parent-node)))
    (and (equal (treesit-node-type node) "ident")
         (equal (treesit-node-type parent-node) "call")
         (equal (treesit-node-field-name parent-node) "pattern")
         (equal (treesit-node-type grandparent-node) "let"))))

(defun typst-ts--imenu-name-function (node)
  "Generate name of NODE for displaying in Imenu."
  (treesit-node-text node))

;; outline-minor-mode
(defconst typst-ts-outline-regexp "^[[:space:]]*\\(=+\\)"
  "Regexp identifying Typst header.")

(defconst typst-ts-outline-heading-alist
  '(("=" . 1) ("==" . 2) ("===" . 3) ("====" . 4) ("=====" . 5) ("======" . 6))
  "See `outline-heading-alist'.")

(defun typst-ts-outline-level ()
  "Return the level of the heading at point."
  (save-excursion
    (end-of-line)
    (if (re-search-backward typst-ts-outline-regexp nil t)
        (- (match-end 1) (match-beginning 1))
      0)))

(defvar-keymap typst-ts-mode-map
  "TAB" #'typst-ts-editing-cycle
  "RET" #'typst-ts-editing-return
  "C-c '" #'typst-ts-edit-indirect

  ;; DWIM
  "M-<up>" #'typst-ts-editing-meta-up
  "M-<down>" #'typst-ts-editing-meta-down
  "M-<left>" #'typst-ts-editing-meta-left
  "M-<right>" #'typst-ts-editing-meta-right

  ;; List editing
  "M-<return>" #'typst-ts-editing-meta-return

  ;; Compile commands
  "C-c C-c" #'typst-ts-compile
  "C-c C-S-C" #'typst-ts-compile-and-preview
  "C-c C-m" #'typst-ts-main-file-ask
  "C-c C-p" #'typst-ts-preview
  "C-c C-w" #'typst-ts-watch-mode

  ;; Other commands
  "C-c C-o" #'typst-ts-mc-open-at-point)

(easy-menu-define typst-ts-mode-menu typst-ts-mode-map
  "Menu for `typst-ts-mode'."
  '("Typst"
    ("Heading"
     ["Move Heading Up" typst-ts-editing-meta-up
      :active (typst-ts-editing-heading--at-point-p)
      :keys "M-<up>"]
     ["Move Heading Down" typst-ts-editing-meta-down
      :active (typst-ts-editing-heading--at-point-p)
      :keys "M-<down>"]
     "--"
     ["Lower Heading Level" typst-ts-editing-meta-left
      :active (typst-ts-editing-heading--at-point-p)
      :keys "M-<left>"]
     ["Increase Heading Level" typst-ts-editing-meta-right
      :active (typst-ts-editing-heading--at-point-p)
      :keys "M-<right>"])
    ("List"
     ["Toggle Indent" typst-ts-editing-cycle
      :active (typst-ts-editing-item--at-point-p)
      :keys "TAB"]
     ["Insert Item" typst-ts-editing-meta-return
      :active (typst-ts-editing-item--at-point-p)
      :keys "M-<return>"]
     ["Change List Type" typst-ts-editing-item-list-change-type
      :active (typst-ts-editing-item--at-point-p)]
     ["Renumber List" typst-ts-editing-item-list-renumber
      :active (typst-ts-editing-item--at-point-p)]
     "--"
     ["Move Item Up" typst-ts-editing-meta-up
      :active (typst-ts-editing-item--at-point-p)
      :keys "M-<up>"]
     ["Move Item Down" typst-ts-editing-meta-down
      :active (typst-ts-editing-item--at-point-p)
      :keys "M-<down>"])
    ("Table/Grid"
     ["Move Cell Up" typst-ts-editing-meta-up
      :active (typst-ts-editing-grid-cell--at-point-p)
      :keys "M-<up>"]
     ["Move Cell Down" typst-ts-editing-meta-down
      :active (typst-ts-editing-grid-cell--at-point-p)
      :keys "M-<down>"]
     ["Move Cell Left" typst-ts-editing-meta-left
      :active (typst-ts-editing-grid-cell--at-point-p)
      :keys "M-<left>"]
     ["Move Cell Right" typst-ts-editing-meta-right
      :active (typst-ts-editing-grid-cell--at-point-p)
      :keys "M-<right>"]
     "--"
     ["Move Row Up" typst-ts-editing-grid-row-up
      :active (typst-ts-editing-grid-cell--at-point-p)]
     ["Move Row Down" typst-ts-editing-grid-row-down
      :active (typst-ts-editing-grid-cell--at-point-p)])
    ("Compile"
     ["Compile" typst-ts-compile
      :key "C-c C-c"]
     ["Compile and Preview" typst-ts-compile-and-preview
      :key "C-c C-S-C"]
     ["Set Main File" typst-ts-main-file-ask
      :key "C-c C-m"]
     ["Preview" typst-ts-preview
      :key "C-c C-p"]
     ["Watch Mode" typst-ts-watch-mode
      :key "C-c C-w"]
     ["Export to Markdown" typst-ts-mc-export-to-markdown])
    ("Online"
     ["Search Symbol/Emoji" typst-ts-mc-search-typst-symbol]
     ["Recognize Handwritten Symbol" typst-ts-mc-recognize-typst-symbol]
     ["Search Packages" typst-ts-mc-search-package])
    ["Symbol/Emoji Picker" typst-ts-editing-symbol-picker]
    ["Follow Thing at Point" typst-ts-mc-open-at-point
     :key "C-c C-o"]
    ["Edit Code Block" typst-ts-edit-indirect
     :key "C-c '"]))

(defun typst-ts-indent-line-function ()
  "A simple wrapper of `treesit-indent' for handle indentation edge cases.
It is useful to handle end of buffer situation (please turn on `whitespace-mode'
to see that it's actually end of buffer).  Basically, if we are at the end of
buffer, the node, parent passed to our treesit indentation function will be nil,
source_file, which is not desired.
If we are before a '\n' character, then the node and its parent probably are
nil and parbreak."
  (when (eobp)
    (insert "\n")
    (backward-char))
  (treesit-indent))

(defun typst-ts-electric-pair-open-newline-between-pairs-psif ()
  "Open a line between \"$\" pairs, like Emacs does between brackets.
`electric-pair-open-newline-between-pairs-psif' pairs brackets by the
syntax table, where \"$\" is no bracket.  `typst-ts-mode' adds this
to `post-self-insert-hook' before `electric-indent-mode' indents, as
Emacs adds its own."
  (when (and electric-pair-mode
             (if (functionp electric-pair-open-newline-between-pairs)
                 (funcall electric-pair-open-newline-between-pairs)
               electric-pair-open-newline-between-pairs)
             (eq last-command-event ?\n)
             (< (1+ (point-min)) (point) (point-max))
             (eq (char-after) ?$)
             (eq (save-excursion
                   (skip-chars-backward "\t\s")
                   (char-before (1- (point))))
                 ?$))
    (save-excursion (newline 1 t))))

(defun typst-ts-check-grammar-version ()
  "Check typst tree sitter grammar version.
May not be correct(modified time can be the download time, copied time, etc.),
but it does help prevent some error cases."
  (when typst-ts-grammar-location
    (let ((min-time (time-convert typst-ts--grammar-minimum-version-timestamp nil))
          (mod-time
           (file-attribute-modification-time
            (file-attributes typst-ts-grammar-location))))
      (when (time-less-p mod-time min-time)
        (message
         (propertize
          (format "Please ensure that you have installed the latest \
typst tree sitter grammar (at least %s)!" (current-time-string min-time))
          'face '(:weight bold :foreground "firebrick")))))))

(defun typst-ts-set-compile-command ()
  "Set buffer-local `compile-command' for Typst compilation."
  (when-let* ((target-file (typst-ts-compile-get-target-file-argument)))
    (setq-local
     compile-command
     (format "%s compile %s %s"
             typst-ts-compile-executable-location
             (shell-quote-argument target-file)
             typst-ts-compile-options))))

(defun typst-ts-after-hook-function ()
  "Run after all hooks in `typst-ts-hook'."
  ;; Set Compile Command
  (ignore-errors
    (typst-ts-set-compile-command))
  ;; File-local variables are loaded after major mode setup, so update again.
  (add-hook 'hack-local-variables-hook #'typst-ts-set-compile-command nil t)

  ;; Although without enabling `outline-minor-mode' also works, enabling it
  ;; provides outline ellipsis (if you use `set-display-table-slot' to set)
  (outline-minor-mode t)

  (typst-ts-check-grammar-version))

;;;###autoload
(define-derived-mode typst-ts-mode text-mode "Typst"
  "Major mode for editing Typst, powered by tree-sitter."
  :group 'typst
  :syntax-table typst-ts-syntax-table
  :after-hook

  (typst-ts-after-hook-function)

  (unless (treesit-ready-p 'typst)
    (user-error "Tree-sitter for Typst isn't available"))

  (setq-local treesit-primary-parser (treesit-parser-create 'typst))
  (setq-local syntax-propertize-function #'typst-ts--syntax-propertize)
  (treesit-parser-add-notifier treesit-primary-parser #'typst-ts--syntax-flush)
  (add-hook 'after-change-functions #'typst-ts--syntax-reparse nil t)

  ;; Comments.
  (typst-ts-comment-setup)

  ;; Electric
  ;; Before `electric-indent-mode' indents, as Emacs runs
  ;; `electric-pair-open-newline-between-pairs-psif'.  Local functions
  ;; run after the global ones, at the t in the local value, unless
  ;; their depth is below its 0.
  (add-hook 'post-self-insert-hook
            #'typst-ts-electric-pair-open-newline-between-pairs-psif -50 t)
  ;; Item commands (`typst-ts-editing-cycle') and indentation rules
  ;; count columns in characters.
  (setq-local indent-tabs-mode nil)
  (setq-local
   ;; &: math align
   ;; .: code field
   electric-indent-chars (append "{}()[]$&." electric-indent-chars)
   electric-pair-pairs '((?\" . ?\")
                         (?\{ . ?\})
                         (?\( . ?\))
                         (?\[ . ?\])
                         (?\$ . ?\$)))

  ;; Font Lock
  (setq-local treesit-font-lock-settings typst-ts-font-lock-settings)
  ;; A "#!" first line, with a grammar that parses it (shebang node).
  (when (ignore-errors (treesit-query-compile 'typst '((shebang)) t))
    (setq-local treesit-font-lock-settings
                (append treesit-font-lock-settings
                        (treesit-font-lock-rules
                         :language 'typst
                         :feature 'comment
                         '((shebang) @font-lock-comment-face)))))
  (setq-local treesit-font-lock-feature-list typst-ts-font-lock-feature-list)

  ;; Indentation
  (setq-local treesit-simple-indent-rules typst-ts-indent-rules)

  ;; Imenu
  (setq-local treesit-simple-imenu-settings
              ;; Here we uses a trick. In the docs of
              ;; `treesit-simple-imenu-settings', the second parameter should
              ;; be a regexp string. However, it can be anything that
              ;; the PRED in `treesit-thing-settings' can be
              ;; For emacs 30, there are some restriction (second param must be
              ;; regexp string) when you use default settings for outline
              ;; (outline from imenu) see `treesit-major-mode-setup' and
              ;; `treesit-outline-predicate'
              `(("Functions" typst-ts--imenu-function-defintion-p nil
                 typst-ts--imenu-name-function)
                ("Headings" "^heading$" nil typst-ts--imenu-name-function)))

  (setq-local treesit-defun-type-regexp
              (regexp-opt '("let" "math")))

  ;; treesit-defun-name-function

  ;; Sexp, list, transpose, paren-matching and hideshow commands follow
  ;; the tree: `treesit-major-mode-setup' sets them up from these.
  (setq-local treesit-thing-settings typst-ts-thing-settings)

  ;; Outline (by regexp: `treesit-outline-predicate' on sections would
  ;; make a top-level heading cycle all the content after it)
  (setq-local outline-regexp typst-ts-outline-regexp)
  (setq-local outline-level #'typst-ts-outline-level)
  (setq-local outline-heading-alist typst-ts-outline-heading-alist)


  ;; tinymist: pin the main file when Eglot starts managing the buffer.
  (add-hook 'eglot-managed-mode-hook #'typst-ts-lsp-pin-main nil t)

  ;; auto fill function
  (setq-local normal-auto-fill-function #'typst-ts-editing-auto-fill-function)

  (treesit-major-mode-setup)

  ;; Fixed-pitch indentation under `variable-pitch-mode'.  After
  ;; `treesit-major-mode-setup': `font-lock-add-keywords' sets up
  ;; font-lock from `font-lock-defaults', which that sets.
  (font-lock-add-keywords
   nil '(("^[ \t]+" 0 (and typst-ts-fixed-pitch-indentation
                            (bound-and-true-p buffer-face-mode)
                            'fixed-pitch)
          append))
   t)

  (setq-local font-lock-unfontify-region-function #'typst-ts-unfontify-region)
  (setq-local indent-line-function #'typst-ts-indent-line-function)
  (setq-local edit-indirect-guess-mode-function
              #'typst-ts-edit-indirect--guess-mode)
  (yank-media-handler "image/png" #'typst-ts-editing-yank-png))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.typ\\'" . typst-ts-mode))

;; Build the grammar this mode is written against when Emacs installs
;; one (`treesit-install-language-grammar', `treesit-ensure-installed').
(unless (member typst-ts-grammar-recipe treesit-language-source-alist)
  (push typst-ts-grammar-recipe treesit-language-source-alist))


(provide 'typst-ts-mode)

;;; typst-ts-mode.el ends here
