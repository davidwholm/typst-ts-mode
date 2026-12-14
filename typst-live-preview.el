;;; typst-live-preview.el --- Inline math previews for typst-ts-mode -*- lexical-binding: t; -*-

;; Author: David Holmqvist
;; Keywords: typst, tex, tools
;; Package-Requires: ((emacs "30.1"))

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Inline SVG previews of Typst math in `typst-ts-mode' buffers, modelled
;; closely on Org 10's `org-latex-preview'.
;;
;; Fragments are found with tree-sitter (`math' nodes, and calls of
;; `typst-live-preview-code-functions' such as "#figure(...)"),
;; compiled in a single batch with the Typst CLI (one page per
;; fragment), and the resulting SVGs are placed over the source text
;; with overlays.  The preamble comes from the buffer and its main
;; file (`typst-main-file'), and display equations keep their number.
;;
;; The command `typst-live-preview' toggles or generates previews at
;; point, in the region, in the current section or in the whole buffer.
;; `typst-live-preview-place' places previews in any buffer, and
;; `typst-live-preview-edit' edits a fragment in a buffer of its own.
;;
;; Other major modes can hold previewable Typst too, through a Typst
;; parser restricted to parts of the buffer: see "Front ends" below.
;;
;; The minor mode `typst-live-preview-mode' makes previews interactive,
;; like `org-latex-preview-mode': the source of a preview shows while
;; point is inside it, edited fragments are regenerated when point
;; leaves them, and newly typed or yanked fragments are previewed.
;; While a fragment is edited, a live preview next to it follows the
;; edits, rendered by a long-running `typst watch' process.
;;
;; Pipeline (compare `org-latex-preview--create-image-async'):
;;
;;   collect fragment nodes ─> entries (BEG END VALUE)
;;   └─ `typst-live-preview-place': hash, use cache or queue
;;      └─ write batch .typ next to the source file (relative imports
;;         keep working), one `#tlp-frag(...)' page per fragment
;;         └─ typst compile --format svg ─> one SVG per page
;;            (live previews: typst watch, see "Watchers")
;;            └─ fragment errors?  mark them, recompile the rest
;;               └─ cache SVG (fg stand-in -> currentColor, marker
;;                  removed) and update the overlays.
;;
;; Geometry: each fragment is measured inside Typst with
;; `bottom-edge: "baseline"', and a tiny square in a stand-in color is
;; placed at that height.  Its position in the SVG gives the depth
;; below the baseline, hence the image :ascent, so inline math sits on
;; the text baseline.
;;
;; Overlay properties (same meaning as in `org-latex-preview'):
;;
;;   typst-live-preview-view-text  non-nil while the source is visible.
;;   typst-live-preview-state      `modified' once the text was edited.
;;   typst-live-preview-image      the image spec while text is shown.
;;   typst-live-preview-hidden-face  face used to color the SVG.
;;   typst-live-preview-key        hash of the newest requested render,
;;                                 used to drop stale results.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'treesit)

(declare-function project-root "project")
(defvar typst-ts-compile-executable-location)

(defgroup typst-live-preview nil
  "Inline previews of Typst math."
  :group 'typst-ts
  :prefix "typst-live-preview-")


;;;; User options

(defcustom typst-live-preview-appearance-options
  '(:background "Transparent" :font-size 11.0 :zoom 1.0)
  "Options for creating images from Typst fragments.
This is a property list with the following properties:
:background  The background color, or \"Transparent\".
             `default' means use the background of the default face.
             `auto' means use the background from the text face.
:font-size   The Typst text size, in pt, used for compilation.  Image
             heights are expressed relative to it, so it mostly
             matters for the relative size of fixed-size content.
:zoom        Factor applied to the displayed size of images.

The foreground always follows the face around the fragment, since
SVGs are rendered with \"currentColor\"."
  :type 'plist)

(defcustom typst-live-preview-executable
  (if (boundp 'typst-ts-compile-executable-location)
      typst-ts-compile-executable-location
    "typst")
  "The Typst executable."
  :type 'string)

(defcustom typst-live-preview-typst-args nil
  "Extra arguments passed to both `typst compile' and `typst eval'.
Use it for arguments that affect layout, such as \"--font-path\"
or \"--input\"."
  :type '(repeat string))

(defcustom typst-live-preview-preamble ""
  "Extra Typst source inserted after the buffer's own preamble.
The buffer preamble consists of the top-level import, let, set and
show statements of the buffer, see
`typst-live-preview-preamble-include-templates'."
  :type 'string)

(defcustom typst-live-preview-preamble-include-templates nil
  "Whether everything-show rules belong to the preview preamble.
Rules like \"#show: template.with(...)\" usually apply a document
template, which can add title pages or change page geometry, so
they are left out by default."
  :type 'boolean)

(defcustom typst-live-preview-root-function
  #'typst-live-preview-default-root
  "Function returning the Typst project root for the current buffer.
It is called with no arguments in the source buffer and must
return a directory that contains the buffer's file."
  :type 'function)

(defcustom typst-live-preview-cache 'persist
  "Where preview images are stored.
Either the symbol persist, to cache in
`typst-live-preview-persist-directory' across sessions, the symbol
temp, to cache in a temporary directory for the duration of the
Emacs session, or a directory name, used like persist."
  :type '(choice (const :tag "Persistent cache" persist)
                 (const :tag "Temporary directory" temp)
                 (directory :tag "Directory")))

(defcustom typst-live-preview-persist-directory
  (locate-user-emacs-file "var/typst-live-preview/")
  "Directory of the persistent preview cache."
  :type 'directory)

(defcustom typst-live-preview-persist-expiry 7
  "Days after which unused images are deleted from persistent caches.
nil means never."
  :type '(choice (const :tag "Never" nil)
                 (number :tag "Days")))

(defcustom typst-live-preview-code-functions '("figure" "table")
  "Functions whose markup-level calls are previewed as blocks.
Each entry is matched against the called name, such as \"figure\"
for \"#figure(...)\" or \"cetz.canvas\" for \"#cetz.canvas(...)\".
t means all functions."
  :type '(choice (const :tag "All functions" t)
                 (repeat string)))

(defcustom typst-live-preview-block-width nil
  "Page width for code fragment previews, as Typst source.
nil means auto, so content takes its natural width.  A length such
as \"15cm\" gives fractional widths and wrapping something to
work with."
  :type '(choice (const :tag "Natural width" nil)
                 (string :tag "Typst length")))

(defcustom typst-live-preview-block-padding "0.5em"
  "Space above and below the previews of display math and code, as Typst.
Content can reach outside its layout box, which would cut it off: the
name of an inference rule without premises (curryst) sticks out above
the rule, for example.  Inline math gets no padding, so that it does
not make lines taller."
  :type '(choice (const :tag "None" nil) (string :tag "Typst length")))

(defcustom typst-live-preview-numbered t
  "Whether display equations are rendered with their document number.
This only matters when the preamble numbers equations, as with
\"#set math.equation(numbering: \"(1)\")\"."
  :type 'boolean)

(defcustom typst-live-preview-process-active-indicator 'fringe
  "How to indicate that a fragment is being processed.
nil means no indication, fringe shows a triangle in the left
fringe, and face applies `typst-live-preview-processing-face'."
  :type '(choice (const :tag "No indicator" nil)
                 (const :tag "Fringe marker" fringe)
                 (const :tag "Processing face" face)))

(defcustom typst-live-preview-overlay-update-functions nil
  "Abnormal hook run after a preview overlay is updated.
Each function is called with the overlay.  The overlay's buffer
may not be current."
  :type 'hook)

(defcustom typst-live-preview-process-finish-functions nil
  "Abnormal hook run after a preview batch finishes.
Each function is called with the compile exit code and the batch
info plist, see `typst-live-preview--create-images-async'."
  :type 'hook)

(defcustom typst-live-preview-use-watch t
  "Whether live previews are rendered by a long-running Typst process.
When non-nil, the live previews of `typst-live-preview-mode' are
rendered by a `typst watch' process per project, which answers in
a fraction of the time a fresh `typst compile' takes.  See
`typst-live-preview-stop-watchers'."
  :type 'boolean)

(defcustom typst-live-preview-on-start t
  "Whether enabling `typst-live-preview-mode' previews the whole buffer."
  :type 'boolean)

(defcustom typst-live-preview-mode-track-inserts t
  "Whether `typst-live-preview-mode' previews newly inserted fragments.
When non-nil, fragments that are typed or yanked get a preview
once point leaves them.  Existing previews are always updated
after point moves out of an edited fragment."
  :type 'boolean)

(defcustom typst-live-preview-mode-ignored-commands nil
  "Movement commands that should not reveal the source of a preview.
When one of these commands moves point into a preview, the image
stays displayed.  See also `typst-live-preview-mode-ignore-scrolling'."
  :type '(repeat symbol))

(defcustom typst-live-preview-mode-ignore-scrolling t
  "Whether scrolling leaves previews closed.
Scrolling drags point along, often into a tall display preview,
which would then show its source.  When non-nil, commands whose
name contains \"scroll\", such as `mwheel-scroll',
`pixel-scroll-precision', `ultra-scroll' and `scroll-up-command',
are ignored like those of `typst-live-preview-mode-ignored-commands'."
  :type 'boolean)

(defcustom typst-live-preview-overlay-open-functions nil
  "Abnormal hook run after point enters a preview and its source shows.
Each function is called with the overlay."
  :type 'hook)

(defcustom typst-live-preview-overlay-close-functions nil
  "Abnormal hook run after point leaves a preview and its image shows.
Each function is called with the overlay."
  :type 'hook)

(defface typst-live-preview-processing-face '((t :inherit shadow))
  "Face for fragments whose preview is being generated.")


;;;; Internal constants and state

(defconst typst-live-preview--log-buffer "*Typst Preview Output*"
  "Name of the buffer holding Typst preview process output.")

(defconst typst-live-preview--temp-cache-dir
  (expand-file-name "typst-live-preview" (temporary-file-directory))
  "Directory used when `typst-live-preview-cache' is temp.")

(defconst typst-live-preview--live-cache-dir
  (expand-file-name "typst-live-preview-live" (temporary-file-directory))
  "Directory holding the intermediate images of live previews.")

(defconst typst-live-preview--max-live-cache-count 1024
  "Number of live preview images kept before the live cache is emptied.")

(defvar typst-live-preview--live-cache-count 0
  "Number of images in the live cache.")

(defvar typst-live-preview--live-p nil
  "Non-nil while a live preview is being requested.
Images produced for such requests go to the live cache.")

(defconst typst-live-preview--fg-standin "#000001"
  "Color replaced by \"currentColor\" in the produced SVGs.")

(defconst typst-live-preview--marker-color "#000002"
  "Color of the baseline marker drawn on each preview page.")

(defconst typst-live-preview--overlay-priority -80
  "Priority of preview overlays.")

(defconst typst-live-preview--ignored-faces '(whitespace-face)
  "Faces that should not affect the color of preview overlays.")

(defconst typst-live-preview--preamble-ancestor-types
  '("source_file" "section" "content" "parbreak")
  "Node types allowed above a code node for it to count as preamble.")

(defvar typst-live-preview-mode)
(defvar typst-live-preview--live-generator)
(defvar typst-main-file)
(declare-function typst-ts-mode "typst-ts-mode")
(declare-function typst-ts-compile-get-target-file "typst-ts-compile")

(defvar typst-live-preview--table nil
  "Hash table mapping fragment keys to (PATH . INFO).")

(defvar typst-live-preview--typst-version nil
  "Cached output of `typst --version'.")


;;;; Front ends
;;
;; Fragments are found with a Typst tree-sitter parser, but that
;; parser need not cover the whole buffer.  A front end is a major
;; mode that holds Typst in some parts of its buffers, such as Org
;; with Typst math: it creates a Typst parser restricted to those
;; parts with `treesit-parser-set-included-ranges', and sets the
;; variables below in its buffers.  Tree-sitter parses the included
;; ranges, joined in buffer order, as one Typst document, so the
;; statements before a fragment form its preamble as in a .typ file.
;;
;; A fragment is described by an entry (BEG END VALUE INVALID): its
;; bounds in the buffer, its Typst source, and whether it does not
;; parse.  Math VALUEs keep their dollar signs, and code VALUEs start
;; with "#".  A front end can add fragments that are not single nodes,
;; such as whole blocks of Typst, through the fragment functions.
;;
;; The defaults are the front end for `typst-ts-mode' buffers, where
;; a Typst parser covers the whole buffer.

(defvar-local typst-live-preview-parser-function
    #'typst-live-preview-default-parser
  "Function returning the Typst parser of the current buffer, or nil.
It is called with no arguments, often, so it should be cheap.  A
front end whose parser covers parts of the buffer should bring the
parser's ranges up to date before returning it.")

(defvar-local typst-live-preview-fragments-function
    #'typst-live-preview-default-fragments
  "Function returning the previewable fragments between BEG and END.
It is called with BEG and END, either of which may be nil for the
start or end of the buffer, and returns a list of entries (BEG END
VALUE INVALID) in buffer order, without invalid or empty fragments.")

(defvar-local typst-live-preview-fragment-at-function
    #'typst-live-preview-default-fragment-at
  "Function returning the entry of the fragment at POS, or nil.
It is called with POS.  A position right after the end of a
fragment also counts.  The fragment may be invalid, in which case
the INVALID element of the entry is non-nil.")

(defvar-local typst-live-preview-section-function
    #'typst-live-preview-default-section
  "Function returning the section at point as (BEG . END).
It is called with no arguments.  It decides what the section
commands of `typst-live-preview' act on.")

(defvar-local typst-live-preview-preamble-function
    #'typst-live-preview-default-preamble
  "Function returning the Typst preamble of the current buffer.
It is called with no arguments, in the buffer the fragments come
from.  The preamble is Typst source evaluated before all fragments.")

(defun typst-live-preview-default-parser ()
  "Return the first Typst tree-sitter parser of the current buffer, or nil."
  (car (treesit-parser-list nil 'typst)))

(defun typst-live-preview--parser ()
  "Return the Typst parser of the current buffer's fragments, or nil."
  (funcall typst-live-preview-parser-function))

(defun typst-live-preview--root-node ()
  "Return the root node of the Typst parser, or nil."
  (when-let* ((parser (typst-live-preview--parser)))
    (treesit-parser-root-node parser)))

(defun typst-live-preview--node-at (pos)
  "Return the Typst leaf node at POS, or the smallest node around POS.
`treesit-node-at' returns the node after POS when POS is in
whitespace, which, outside the ranges of a restricted parser, can
be a fragment far from POS.  Such a node does not count; the
smallest node spanning POS is returned instead.  Return nil if the
buffer has no Typst parser."
  (when-let* ((parser (typst-live-preview--parser))
              (node (treesit-node-at pos parser)))
    (if (<= (treesit-node-start node) pos (treesit-node-end node))
        node
      (treesit-node-on pos pos parser))))


;;;; Fragments, via tree-sitter
;;
;; A fragment is a `math' node, or a markup-level `code' node calling
;; one of `typst-live-preview-code-functions', such as "#figure(...)".
;; A fragment's value is its source text; the values of code
;; fragments keep their leading "#", which tells the two apart.

(defun typst-live-preview--math-type-p (node)
  "Return non-nil if NODE is a `math' node."
  (equal (treesit-node-type node) "math"))

(defun typst-live-preview--markup-level-p (node)
  "Return non-nil if NODE is not nested in code or math."
  (cl-loop for p = (treesit-node-parent node) then (treesit-node-parent p)
           while p
           always (member (treesit-node-type p)
                          typst-live-preview--preamble-ancestor-types)))

(defun typst-live-preview--code-fragment-p (node)
  "Return non-nil if NODE calls one of `typst-live-preview-code-functions'."
  (and typst-live-preview-code-functions
       (equal (treesit-node-type node) "code")
       (when-let* ((call (treesit-node-child node 0 t))
                   ((equal (treesit-node-type call) "call"))
                   (item (treesit-node-child-by-field-name call "item")))
         (or (eq typst-live-preview-code-functions t)
             (member (treesit-node-text item t)
                     typst-live-preview-code-functions)))
       (typst-live-preview--markup-level-p node)))

(defun typst-live-preview--fragment-node-p (node)
  "Return non-nil if NODE has the type of a fragment."
  (or (typst-live-preview--math-type-p node)
      (typst-live-preview--code-fragment-p node)))

(defun typst-live-preview--outermost-fragment (node)
  "Return the outermost fragment node containing NODE, or nil."
  (let (found)
    (while node
      (when (typst-live-preview--fragment-node-p node)
        (setq found node))
      (setq node (treesit-node-parent node)))
    found))

(defun typst-live-preview--empty-p (value)
  "Return non-nil if the math source VALUE is empty, like \"$ $\"."
  (string-match-p "\\`\\$[ \t\n\r]*\\$\\'" value))

(defun typst-live-preview-display-p (value)
  "Return non-nil if the math source VALUE is display (block) math.
Typst renders math as a block when there is whitespace after the
opening and before the closing dollar sign."
  (and (string-match-p "\\`\\$[ \t\n\r]" value)
       (string-match-p "[ \t\n\r]\\$\\'" value)))

(defun typst-live-preview--code-value-p (value)
  "Return non-nil if VALUE is the source of a code fragment."
  (string-prefix-p "#" value))

(defun typst-live-preview--block-value-p (value)
  "Return non-nil if VALUE is shown as a block: display math or code."
  (or (typst-live-preview--code-value-p value)
      (typst-live-preview-display-p value)))

(defun typst-live-preview--valid-fragment-p (node)
  "Return non-nil if the fragment NODE should be previewed."
  (and (typst-live-preview--fragment-node-p node)
       (not (treesit-node-check node 'has-error))
       (not (treesit-parent-until node #'typst-live-preview--fragment-node-p))
       (not (typst-live-preview--empty-p (treesit-node-text node t)))))

(defun typst-live-preview--node-entry (node)
  "Return the entry (BEG END VALUE INVALID) of the fragment NODE."
  (list (treesit-node-start node) (treesit-node-end node)
        (treesit-node-text node t)
        (treesit-node-check node 'has-error)))

(defun typst-live-preview-fragment-nodes (&optional beg end)
  "Return the previewable fragment nodes between BEG and END, in order."
  (when-let* ((root (typst-live-preview--root-node)))
    (cl-remove-if-not
     #'typst-live-preview--valid-fragment-p
     (treesit-query-capture root '([(math) (code)] @f) beg end t))))

(defun typst-live-preview-fragment-node-at (&optional pos)
  "Return the outermost fragment node at POS (default point), or nil.
A position right after the end of a fragment also counts."
  (let ((pos (or pos (point))))
    (or (typst-live-preview--outermost-fragment (typst-live-preview--node-at pos))
        (and (> pos (point-min))
             (when-let* ((node (typst-live-preview--outermost-fragment
                                (typst-live-preview--node-at (1- pos)))))
               (and (= (treesit-node-end node) pos) node))))))

(defun typst-live-preview-default-fragments (beg end)
  "Return the entries of the previewable fragment nodes between BEG and END."
  (mapcar #'typst-live-preview--node-entry
          (typst-live-preview-fragment-nodes beg end)))

(defun typst-live-preview-default-fragment-at (pos)
  "Return the entry of the outermost fragment node at POS, or nil."
  (when-let* ((node (typst-live-preview-fragment-node-at pos)))
    (typst-live-preview--node-entry node)))

(defun typst-live-preview-collect-fragments (&optional beg end)
  "Return the entries of the previewable fragments between BEG and END.
See `typst-live-preview-fragments-function'."
  (funcall typst-live-preview-fragments-function beg end))

(defun typst-live-preview-fragment-at (&optional pos)
  "Return the entry of the fragment at POS (default point), or nil.
See `typst-live-preview-fragment-at-function'."
  (funcall typst-live-preview-fragment-at-function (or pos (point))))

(defun typst-live-preview--section-bounds ()
  "Return (BEG . END) of the section at point.
See `typst-live-preview-section-function'."
  (funcall typst-live-preview-section-function))

(defun typst-live-preview-default-section ()
  "Return (BEG . END) of the innermost section at point, or the buffer."
  (if-let* ((node (treesit-parent-until
                   (typst-live-preview--node-at (point))
                   (lambda (n) (equal (treesit-node-type n) "section"))
                   t)))
      (cons (treesit-node-start node) (treesit-node-end node))
    (cons (point-min) (point-max))))


;;;; Context
;;
;; Fragment edit buffers (`typst-live-preview-edit') hold a single
;; fragment.  Their preamble, project root and equation numbering
;; come from the buffer the fragment belongs to, recorded in
;; `typst-live-preview--context'.

(defvar-local typst-live-preview--context nil
  "Plist describing where the fragments of this buffer come from.
:buffer is the source buffer and :equation-base the number of
display equations before the fragment in it.")

(defun typst-live-preview--context-buffer ()
  "Return the live source buffer of this buffer's fragments, or nil."
  (let ((buf (plist-get typst-live-preview--context :buffer)))
    (and (buffer-live-p buf) buf)))

(defun typst-live-preview--source-buffer ()
  "Return the buffer whose file, root and preamble apply here."
  (or (typst-live-preview--context-buffer) (current-buffer)))

(defun typst-live-preview--main-file ()
  "Return the main Typst file of the current buffer, if it is another file.
This is `typst-main-file', as resolved by `typst-ts-mode'."
  (when-let* ((file buffer-file-name)
              ((fboundp 'typst-ts-compile-get-target-file))
              (main (typst-ts-compile-get-target-file))
              ((not (file-equal-p main file)))
              ((file-readable-p main)))
    (expand-file-name main)))


;;;; Preamble
;;
;; The preamble is made of the markup-level import, let, set and show
;; statements of the main file (see `typst-main-file') and of the
;; buffer.  Relative import paths are rewritten relative to the
;; project root ("/dir/file.typ"), so they resolve wherever the batch
;; file is.

(defun typst-live-preview--preamble-node-p (node)
  "Return non-nil if the code NODE belongs to the preview preamble.
That is an import, let, set or show statement that is not nested
in code or math."
  (and (typst-live-preview--markup-level-p node)
       (when-let* ((stmt (treesit-node-child node 0 t)))
         (pcase (treesit-node-type stmt)
           ((or "import" "let" "set") t)
           ("show" (or typst-live-preview-preamble-include-templates
                       (treesit-node-child-by-field-name stmt "pattern")))))))

(defun typst-live-preview--statement-text (node dir root)
  "Return the text of the statement NODE for the preamble.
A relative import path is made relative to ROOT, resolving it from
DIR; both may be nil, in which case the text is left alone."
  (let ((text (treesit-node-text node t)))
    (or (when-let* ((dir) (root)
                    (stmt (treesit-node-child node 0 t))
                    ((equal (treesit-node-type stmt) "import"))
                    (str (treesit-node-child-by-field-name stmt "import"))
                    ((equal (treesit-node-type str) "string"))
                    (literal (treesit-node-text str t))
                    ((string-match "\\`\"\\([^\"\\\\]*\\)\"\\'" literal))
                    (path (match-string 1 literal))
                    ((not (string-match-p "\\`[/@]" path)))
                    (abs (expand-file-name path dir))
                    ((file-in-directory-p abs root))
                    (off (- (treesit-node-start str) (treesit-node-start node))))
          (concat (substring text 0 off)
                  (format "\"/%s\"" (file-relative-name abs root))
                  (substring text (+ off (length literal)))))
        text)))

(defun typst-live-preview--buffer-statements (dir root)
  "Return the preamble statements of the current buffer as a string.
DIR and ROOT are as in `typst-live-preview--statement-text'."
  (when-let* ((tree (typst-live-preview--root-node)))
    (mapconcat (lambda (node)
                 (concat (typst-live-preview--statement-text node dir root) "\n"))
               (cl-remove-if-not
                #'typst-live-preview--preamble-node-p
                (treesit-query-capture tree '((code) @c) nil nil t))
               "")))

(defvar typst-live-preview--file-preamble-cache (make-hash-table :test #'equal)
  "Map (FILE . ROOT) to (MODIFICATION-TIME . PREAMBLE).")

(defun typst-live-preview--file-statements (file root)
  "Return the preamble statements of the Typst FILE, for ROOT."
  (let* ((key (cons file root))
         (mtime (file-attribute-modification-time (file-attributes file)))
         (cached (gethash key typst-live-preview--file-preamble-cache)))
    (if (and cached (equal (car cached) mtime))
        (cdr cached)
      (let ((preamble (with-temp-buffer
                        (insert-file-contents file)
                        (treesit-parser-create 'typst)
                        (typst-live-preview--buffer-statements
                         (file-name-directory file) root))))
        (puthash key (cons mtime preamble) typst-live-preview--file-preamble-cache)
        preamble))))

(defun typst-live-preview-buffer-preamble ()
  "Return the Typst preamble for the fragments of the current buffer.
It comes from `typst-live-preview-preamble-function' in the buffer
the fragments come from."
  (with-current-buffer (typst-live-preview--source-buffer)
    (funcall typst-live-preview-preamble-function)))

(defun typst-live-preview-default-preamble ()
  "Return the preamble of a Typst buffer and its main file.
That is the preamble statements of the main file (see
`typst-main-file') and of the buffer, followed by
`typst-live-preview-preamble'."
  (let ((root (typst-live-preview--root))
        (dir (and buffer-file-name (file-name-directory buffer-file-name)))
        (main (typst-live-preview--main-file)))
    (concat (and main (typst-live-preview--file-statements main root))
            (typst-live-preview--buffer-statements dir root)
            typst-live-preview-preamble)))

(defun typst-live-preview--overrides (font-size)
  "Return the Typst source that sets up preview pages at FONT-SIZE pt.
It comes after the user preamble, so that it takes precedence.
Each fragment is a call to tlp-frag with its index, background,
page width, equation number (or none), vertical padding and body,
see `typst-live-preview-block-padding'.  It makes a page
holding the body, and a small square in
`typst-live-preview--marker-color' whose top is at the baseline,
which `typst-live-preview--read-svg' measures and removes."
  (format "
// typst-live-preview
#set page(width: auto, height: auto, margin: 0pt, fill: none,
          header: none, footer: none, numbering: none,
          background: none, foreground: none)
#set text(size: %spt, fill: rgb(%S),
          top-edge: \"bounds\", bottom-edge: \"bounds\")
#let tlp-frag(i, bg, width, n, pad, body) = page(
    fill: bg, width: width, margin: (x: 0pt, y: pad), context {
  let above = measure({ set text(bottom-edge: \"baseline\"); body })
  if n != none { counter(math.equation).update(n - 1) }
  place(top + left, dy: above.height,
        rect(width: 0.5pt, height: 0.5pt, stroke: none, fill: rgb(%S)))
  body
})
"
          font-size typst-live-preview--fg-standin
          typst-live-preview--marker-color))


;;;; Equation numbering
;;
;; When the preamble numbers equations, each display equation is
;; rendered with its number in the document: one more than the number
;; of display equations before it.  Overlays remember the number they
;; were rendered with, so that edits that shift the numbering can
;; re-render the equations after them (`typst-live-preview--renumber').

(defvar-local typst-live-preview--numbered nil
  "Non-nil if the last preamble used in this buffer numbers equations.")

(defun typst-live-preview--numbering-p (preamble)
  "Return non-nil if PREAMBLE numbers equations."
  (and typst-live-preview-numbered
       (string-match-p "math\\.equation" preamble)
       (string-match-p "numbering" preamble)
       t))

(defun typst-live-preview--equation-starts ()
  "Return the start positions of the display equations, in order."
  (when-let* ((root (typst-live-preview--root-node)))
    (mapcar #'treesit-node-start
            (cl-remove-if-not
             (lambda (node)
               (and (not (treesit-parent-until
                          node #'typst-live-preview--math-type-p))
                    (typst-live-preview-display-p (treesit-node-text node t))))
             (treesit-query-capture root '((math) @m) nil nil t)))))

(defun typst-live-preview--equation-number (pos starts)
  "Return the number of a display equation at POS, given STARTS.
STARTS is from `typst-live-preview--equation-starts'."
  (+ 1 (or (plist-get typst-live-preview--context :equation-base) 0)
     (cl-count-if (lambda (s) (< s pos)) starts)))

(defun typst-live-preview--renumber (&optional from)
  "Re-render the previewed equations after FROM whose number changed."
  (when (and typst-live-preview--numbered (typst-live-preview--parser))
    (let ((starts (typst-live-preview--equation-starts))
          entries)
      (dolist (ov (overlays-in (or from (point-min)) (point-max)))
        (when-let* (((typst-live-preview--overlay-p ov))
                    (n (overlay-get ov 'typst-live-preview-number))
                    ((/= n (typst-live-preview--equation-number
                            (overlay-start ov) starts)))
                    (entry (typst-live-preview-fragment-at (overlay-start ov)))
                    ((= (car entry) (overlay-start ov)))
                    ((not (nth 3 entry))))
          (push entry entries)))
      (when entries
        (typst-live-preview-place (sort entries #'car-less-than-car))))))


;;;; Overlays

(defun typst-live-preview--overlay-p (ov)
  "Return non-nil if OV is a preview overlay."
  (eq (overlay-get ov 'typst-live-preview) t))

(defun typst-live-preview--overlay-at (pos)
  "Return the preview overlay at POS, if any."
  (cl-find-if #'typst-live-preview--overlay-p (overlays-at pos)))

(defun typst-live-preview--ensure-overlay (beg end)
  "Return a preview overlay from BEG to END, reusing an existing one.
Other preview overlays overlapping the region are deleted."
  (let (ov)
    (dolist (o (overlays-in beg end))
      (when (typst-live-preview--overlay-p o)
        (if (or ov (not (and (= beg (overlay-start o))
                             (= end (overlay-end o)))))
            (delete-overlay o)
          (setq ov o)
          ;; Keep `display' and the stored image to avoid flicker
          ;; while regenerating; reset everything else.
          (overlay-put ov 'face nil)
          (overlay-put ov 'help-echo nil)
          (overlay-put ov 'before-string nil)
          (overlay-put ov 'typst-live-preview-state nil))))
    (unless ov
      (setq ov (make-overlay beg end nil 'front-advance))
      (overlay-put ov 'typst-live-preview t)
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'priority typst-live-preview--overlay-priority)
      (overlay-put ov 'modification-hooks
                   (list #'typst-live-preview--mark-overlay-modified))
      (overlay-put ov 'insert-in-front-hooks
                   (list #'typst-live-preview--insert-front-handler))
      (overlay-put ov 'insert-behind-hooks
                   (list #'typst-live-preview--insert-behind-handler))
      (run-hook-with-args 'typst-live-preview-overlay-update-functions ov))
    ov))

(defun typst-live-preview--mark-overlay-modified (ov after-p _beg _end &optional _len)
  "When AFTER-P, mark OV as modified and stop displaying its image."
  (when (and after-p
             (not (eq (overlay-get ov 'typst-live-preview-state) 'modified)))
    (overlay-put ov 'typst-live-preview-state 'modified)
    (overlay-put ov 'face nil)
    (overlay-put ov 'display nil)))

(defun typst-live-preview--insert-front-handler (ov after-p _beg end &optional _len)
  "Keep OV in step with text inserted at its front.
AFTER-P and END are as in `insert-in-front-hooks'."
  (when (and after-p (not undo-in-progress)
             (eq (overlay-get ov 'typst-live-preview-state) 'active))
    (move-overlay ov end (overlay-end ov))))

(defun typst-live-preview--insert-behind-handler (ov after-p beg _end &optional _len)
  "Keep OV in step with text inserted at its end.
AFTER-P and BEG are as in `insert-behind-hooks'."
  (when (and after-p (not undo-in-progress)
             (eq (overlay-get ov 'typst-live-preview-state) 'active))
    (move-overlay ov (overlay-end ov) beg)))

(defun typst-live-preview--indicate-processing (ov &optional on)
  "Show or hide (per ON) the processing indicator on OV."
  (pcase typst-live-preview-process-active-indicator
    ('fringe
     (overlay-put ov 'before-string
                  (and on (propertize "!" 'display
                                      '(left-fringe right-triangle fringe)))))
    ('face
     (overlay-put ov 'face (and on 'typst-live-preview-processing-face)))))

(defun typst-live-preview--face-around (start end)
  "Return the face(s) around the region START to END.
A face before START is preferred, then one at END, and finally
the default face."
  (let ((face (or (and (> start (point-min))
                       (not (eq (char-before start) ?\n))
                       (get-text-property (1- start) 'face))
                  (and (> (point-max) end)
                       (not (eq (char-after end) ?\n))
                       (get-text-property end 'face)))))
    (cond
     ((consp face)
      (append (cl-set-difference face typst-live-preview--ignored-faces)
              '(default)))
     ((and face (not (memq face typst-live-preview--ignored-faces)))
      (list face 'default))
     (t 'default))))

(defun typst-live-preview--update-overlay (ov path-info)
  "Make OV show the image described by PATH-INFO, (PATH . INFO).
INFO is a plist with :height and :depth (in em) and :errors."
  (let* ((zoom (or (plist-get typst-live-preview-appearance-options :zoom) 1.0))
         (path (car path-info))
         (height (plist-get (cdr path-info) :height))
         (depth (plist-get (cdr path-info) :depth))
         (errors (plist-get (cdr path-info) :errors))
         (image (and path
                     (list 'image :type 'svg :file path
                           :height (and height (cons (* height zoom) 'em))
                           :ascent (if (and depth height (> height 0))
                                       (round (* 100 (- 1 (/ (max 0.0 depth)
                                                             height))))
                                     'center)))))
    (overlay-put ov 'typst-live-preview-image image)
    (overlay-put ov 'typst-live-preview-hidden-face
                 (and image
                      (typst-live-preview--face-around
                       (overlay-start ov) (overlay-end ov))))
    (typst-live-preview--indicate-processing ov nil)
    (when errors
      (overlay-put ov 'before-string
                   (propertize "!" 'display
                               '(left-fringe exclamation-mark error)))
      (overlay-put ov 'help-echo errors))
    (unless (overlay-get ov 'typst-live-preview-view-text)
      (overlay-put ov 'display image)
      (overlay-put ov 'face (overlay-get ov 'typst-live-preview-hidden-face)))
    (run-hook-with-args 'typst-live-preview-overlay-update-functions ov)))

;;;###autoload
(defun typst-live-preview-clear-overlays (&optional beg end)
  "Remove preview overlays between BEG and END, or in the whole buffer.
Return the removed overlays."
  (let ((ovs (cl-remove-if-not #'typst-live-preview--overlay-p
                               (overlays-in (or beg (point-min))
                                            (or end (point-max))))))
    (mapc #'delete-overlay ovs)
    ovs))


;;;; Colors and hashing

(defun typst-live-preview--hex (color)
  "Return COLOR as a #RRGGBB string, or nil if it is unspecified."
  (when-let* ((color)
              ((not (string-prefix-p "unspecified" color)))
              (vals (color-values color)))
    (apply #'format "#%02x%02x%02x" (mapcar (lambda (v) (/ v 257)) vals))))

(defun typst-live-preview--background (beg end)
  "Return the #RRGGBB background for a fragment from BEG to END, or nil."
  (pcase (plist-get typst-live-preview-appearance-options :background)
    ((or 'nil "Transparent") nil)
    ('default (typst-live-preview--hex (face-attribute 'default :background)))
    ('auto (let ((face (typst-live-preview--face-around beg end)))
             (typst-live-preview--hex
              (face-attribute (if (consp face) (car face) face)
                              :background nil 'default))))
    (color (typst-live-preview--hex color))))

(defun typst-live-preview--version ()
  "Return the Typst version string."
  (or typst-live-preview--typst-version
      (setq typst-live-preview--typst-version
            (with-temp-buffer
              (call-process typst-live-preview-executable nil t nil "--version")
              (string-trim (buffer-string))))))

(defun typst-live-preview--file-stamps (value)
  "Return the modification times of the images VALUE includes.
These are the existing files named in \"image(...)\" calls, relative
to `default-directory', so that a preview is made anew when an image
it shows changes, such as a figure edited in Inkscape."
  (let ((pos 0) stamps)
    (while (string-match "image(\\s-*\"\\([^\"]+\\)\"" value pos)
      (let ((file (expand-file-name (match-string 1 value))))
        (when-let* ((attrs (file-attributes file)))
          (push (cons file (file-attribute-modification-time attrs)) stamps)))
      (setq pos (match-end 0)))
    (nreverse stamps)))

(defun typst-live-preview--hash (preamble value bg font-size &optional number)
  "Return the cache key for VALUE with PREAMBLE, BG, FONT-SIZE and NUMBER.
The key also covers the images VALUE includes, see
`typst-live-preview--file-stamps'."
  (sha1 (prin1-to-string
         (list (typst-live-preview--version) typst-live-preview-typst-args
               typst-live-preview-block-width
               (and (typst-live-preview--block-value-p value)
                    typst-live-preview-block-padding)
               preamble value bg font-size number
               (typst-live-preview--file-stamps value)))))


;;;; Cache
;;
;; Images are named after their key.  The temp and live caches only
;; live for the session, through `typst-live-preview--table'.  The
;; persistent caches (persist and directory names) also keep each
;; image's geometry in KEY.eld next to KEY.svg, so they survive
;; restarts; images unused for `typst-live-preview-persist-expiry'
;; days are deleted.

(defvar typst-live-preview--expired-p nil
  "Non-nil once expired images were deleted this session.")

(defun typst-live-preview--persistent-p (location)
  "Return non-nil if the cache LOCATION survives restarts."
  (or (eq location 'persist) (stringp location)))

(defun typst-live-preview--cache-dir (&optional location)
  "Return the directory for cache LOCATION, creating it if needed.
LOCATION is persist, temp, live or a directory name, and defaults
to `typst-live-preview-cache'."
  (let* ((location (or location typst-live-preview-cache))
         (dir (pcase location
                ('live typst-live-preview--live-cache-dir)
                ('persist (expand-file-name typst-live-preview-persist-directory))
                ((pred stringp) (expand-file-name location))
                (_ typst-live-preview--temp-cache-dir))))
    (unless (file-directory-p dir)
      (make-directory dir t))
    (when (and (typst-live-preview--persistent-p location)
               (not typst-live-preview--expired-p))
      (setq typst-live-preview--expired-p t)
      (typst-live-preview--expire dir))
    dir))

(defun typst-live-preview--expire (dir)
  "Delete images in DIR unused for `typst-live-preview-persist-expiry' days."
  (when (numberp typst-live-preview-persist-expiry)
    (let ((limit (- (float-time) (* 86400 typst-live-preview-persist-expiry))))
      (dolist (svg (directory-files dir t "\\.svg\\'" t))
        (when (< (float-time (file-attribute-modification-time
                              (file-attributes svg)))
                 limit)
          (delete-file svg)
          (let ((eld (concat (file-name-sans-extension svg) ".eld")))
            (when (file-exists-p eld) (delete-file eld))))))))

(defun typst-live-preview--read-persisted (key)
  "Return (PATH . INFO) for KEY from the persistent cache, or nil.
A found entry is added to the session table, and its image file
touched so that it does not expire."
  (when (typst-live-preview--persistent-p typst-live-preview-cache)
    (let* ((dir (typst-live-preview--cache-dir))
           (svg (expand-file-name (concat key ".svg") dir))
           (eld (expand-file-name (concat key ".eld") dir)))
      (when (and (file-exists-p svg) (file-exists-p eld))
        (when-let* ((info (ignore-errors
                            (with-temp-buffer
                              (insert-file-contents eld)
                              (read (current-buffer))))))
          (ignore-errors (set-file-times svg))
          (unless typst-live-preview--table
            (setq typst-live-preview--table (make-hash-table :test #'equal)))
          (puthash key (cons svg info) typst-live-preview--table))))))

(defun typst-live-preview--get-cached (key)
  "Return (PATH . INFO) cached for KEY, or nil."
  (or (when-let* ((typst-live-preview--table)
                  (entry (gethash key typst-live-preview--table)))
        (if (file-exists-p (car entry))
            entry
          (remhash key typst-live-preview--table)
          nil))
      (typst-live-preview--read-persisted key)))

(defun typst-live-preview--delete-image (path)
  "Delete the image PATH and its geometry file, if they exist."
  (dolist (file (list path (concat (file-name-sans-extension path) ".eld")))
    (when (file-exists-p file)
      (delete-file file))))

(defun typst-live-preview--remove-cached (key)
  "Remove the cache entry for KEY, deleting its image."
  (when-let* ((entry (typst-live-preview--get-cached key)))
    (remhash key typst-live-preview--table)
    (typst-live-preview--delete-image (car entry))))

(defun typst-live-preview--live-path-p (path)
  "Return non-nil if PATH is in the live cache."
  (string-prefix-p (file-name-as-directory typst-live-preview--live-cache-dir)
                   path))

(defun typst-live-preview--increment-live-cache ()
  "Count a new live cache entry, emptying the live cache when full."
  (when (> (cl-incf typst-live-preview--live-cache-count)
           typst-live-preview--max-live-cache-count)
    (when typst-live-preview--table
      (maphash (lambda (key entry)
                 (when (typst-live-preview--live-path-p (car entry))
                   (remhash key typst-live-preview--table)))
               typst-live-preview--table))
    (delete-directory typst-live-preview--live-cache-dir t)
    (setq typst-live-preview--live-cache-count 1)))

(defun typst-live-preview--store (key path info location)
  "Record PATH and INFO under KEY, persisting INFO if LOCATION persists.
Return (PATH . INFO)."
  (unless typst-live-preview--table
    (setq typst-live-preview--table (make-hash-table :test #'equal)))
  (when (typst-live-preview--persistent-p location)
    (let ((coding-system-for-write 'utf-8)
          (print-length nil)
          (print-level nil))
      (with-temp-file (concat (file-name-sans-extension path) ".eld")
        (prin1 info (current-buffer)))))
  (puthash key (cons path info) typst-live-preview--table))

(defun typst-live-preview--cache-image (key svg info &optional location)
  "Cache the SVG source under KEY with INFO in LOCATION.
Return (PATH . INFO).  LOCATION is as in
`typst-live-preview--cache-dir'."
  (let* ((location (or location typst-live-preview-cache))
         (path (expand-file-name (concat key ".svg")
                                 (typst-live-preview--cache-dir location)))
         (coding-system-for-write 'utf-8)
         (file-name-handler-alist nil)
         (write-region-inhibit-fsync t))
    (when (eq location 'live)
      (typst-live-preview--increment-live-cache))
    (with-temp-buffer
      (insert svg)
      (write-region nil nil path nil 0))
    (typst-live-preview--store key path info location)))

(defun typst-live-preview--promote (key)
  "Move the image cached for KEY from the live cache to the main cache.
Return the new (PATH . INFO), or nil if KEY was not in the live cache."
  (when-let* ((entry (typst-live-preview--get-cached key))
              ((typst-live-preview--live-path-p (car entry))))
    (let ((path (expand-file-name (file-name-nondirectory (car entry))
                                  (typst-live-preview--cache-dir))))
      (copy-file (car entry) path t)
      (typst-live-preview--store key path (cdr entry) typst-live-preview-cache))))

(defun typst-live-preview--clear-all-caches ()
  "Delete every cached image and return how many there were."
  (let ((n 0))
    (setq typst-live-preview--table nil)
    (dolist (dir (delete-dups
                  (list (typst-live-preview--cache-dir)
                        (typst-live-preview--cache-dir 'temp)
                        (typst-live-preview--cache-dir 'live))))
      (dolist (svg (directory-files dir t "\\.svg\\'" t))
        (typst-live-preview--delete-image svg)
        (cl-incf n)))
    n))


;;;; Placing previews

(defun typst-live-preview-default-root ()
  "Return the Typst root for the current buffer.
This is the project root if there is a project.  Otherwise it is
the directory of the main file (see `typst-main-file') if that
contains the buffer's file, and else the directory of the buffer's
file.  Return nil for buffers without a local file."
  (when-let* ((file (buffer-file-name))
              ((not (file-remote-p file)))
              (dir (file-name-directory file)))
    (or (when-let* ((pr (and (fboundp 'project-current)
                             (project-current nil dir))))
          (expand-file-name (project-root pr)))
        (when-let* ((main (typst-live-preview--main-file))
                    (main-dir (file-name-directory main))
                    ((file-in-directory-p dir main-dir)))
          main-dir)
        dir)))

(defun typst-live-preview--root ()
  "Return the Typst root for the fragments of the current buffer, or nil."
  (with-current-buffer (typst-live-preview--source-buffer)
    (when-let* ((root (funcall typst-live-preview-root-function)))
      (file-name-as-directory (expand-file-name root)))))

(defun typst-live-preview--font-size ()
  "Return the Typst text size for previews, in pt."
  (or (plist-get typst-live-preview-appearance-options :font-size) 11.0))

(defun typst-live-preview--fragment-number (value beg starts)
  "Return the equation number of the fragment VALUE at BEG, or nil.
STARTS is from `typst-live-preview--equation-starts', or nil when
equations are not numbered."
  (and starts (typst-live-preview-display-p value)
       (typst-live-preview--equation-number beg starts)))

;;;###autoload
(defun typst-live-preview-place (entries &optional preamble)
  "Preview the Typst fragments ENTRIES in the current buffer.
Each entry is a list (BEG END) or (BEG END VALUE), where VALUE is
the Typst source and defaults to the text between BEG and END.
VALUE is math including its dollar signs, or a code expression
starting with \"#\".

PREAMBLE is Typst source evaluated before the fragments; it
defaults to `typst-live-preview-buffer-preamble' in tree-sitter
Typst buffers, and to `typst-live-preview-preamble' elsewhere."
  (let* ((ts (typst-live-preview--parser))
         (preamble (or preamble
                       (if ts
                           (typst-live-preview-buffer-preamble)
                         typst-live-preview-preamble)))
         (numbered (and ts (typst-live-preview--numbering-p preamble)))
         (starts (and numbered (typst-live-preview--equation-starts)))
         (font-size (typst-live-preview--font-size))
         fragments)
    (setq typst-live-preview--numbered numbered)
    (dolist (entry entries)
      (pcase-let* ((`(,beg ,end ,provided . ,_) entry)
                   (value (or provided (buffer-substring-no-properties beg end)))
                   (bg (typst-live-preview--background beg end))
                   (number (and numbered
                                (typst-live-preview--fragment-number
                                 value beg (or starts '(0)))))
                   (key (typst-live-preview--hash preamble value bg font-size
                                                  number))
                   (ov (typst-live-preview--ensure-overlay beg end)))
        (overlay-put ov 'typst-live-preview-key key)
        (overlay-put ov 'typst-live-preview-number number)
        (if-let* ((path-info (typst-live-preview--get-cached key)))
            (typst-live-preview--update-overlay ov path-info)
          (unless (typst-live-preview--empty-p value)
            (push (list :string value :overlay ov :key key :bg bg
                        :number number)
                  fragments)))))
    (when fragments
      (typst-live-preview--create-images-async
       (nreverse fragments) preamble font-size))))


;;;; Compilation

(defun typst-live-preview--batch-dir (root)
  "Return the directory for the batch file, inside ROOT when possible.
Typst resolves relative paths from the input file, so the batch
file goes next to the source file."
  (with-current-buffer (typst-live-preview--source-buffer)
    (let ((dir (and buffer-file-name
                    (not (file-remote-p buffer-file-name))
                    (file-name-directory buffer-file-name))))
      (if (and dir root (file-writable-p dir)
               (file-in-directory-p dir root))
          dir
        (temporary-file-directory)))))

(defun typst-live-preview--write-batch (file fragments preamble font-size
                                             &optional tag)
  "Write the batch FILE for FRAGMENTS with PREAMBLE at FONT-SIZE.
Record each fragment's line range in the batch file as
:first-line and :last-line, and its index as :index.  With TAG, a
number, add a last page whose width in pt is TAG, which tells
which batch a set of pages came from."
  (let ((coding-system-for-write 'utf-8)
        (write-region-inhibit-fsync t)
        (i 0))
    (with-temp-buffer
      (insert preamble "\n" (typst-live-preview--overrides font-size))
      (dolist (frag fragments)
        (let* ((value (plist-get frag :string))
               (code (typst-live-preview--code-value-p value)))
          (cl-incf i)
          (plist-put frag :index i)
          (insert (format "#tlp-frag(%d, %s, %s, %s, %s,\n" i
                          (if-let* ((bg (plist-get frag :bg)))
                              (format "rgb(%S)" bg)
                            "none")
                          (or (and code typst-live-preview-block-width) "auto")
                          (or (plist-get frag :number) "none")
                          (or (and typst-live-preview-block-padding
                                   (typst-live-preview--block-value-p value)
                                   typst-live-preview-block-padding)
                              "0pt")))
          (plist-put frag :first-line (line-number-at-pos))
          ;; Code fragments are passed in code mode, without the "#".
          (insert (if code (substring value 1) value) "\n")
          (plist-put frag :last-line (line-number-at-pos))
          (insert ")\n")))
      (when tag
        (insert (format "#page(width: %dpt, height: 1pt)[]\n" tag)))
      (write-region nil nil file nil 0))))

(defun typst-live-preview--log (&rest strings)
  "Append STRINGS to the preview log buffer."
  (with-current-buffer (get-buffer-create typst-live-preview--log-buffer)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (apply #'insert strings))))

(defun typst-live-preview--command (subcommand root file out)
  "Return the Typst command line for SUBCOMMAND on FILE in ROOT.
SUBCOMMAND is \"compile\" or \"watch\", and OUT is the SVG base name."
  (append (list typst-live-preview-executable subcommand "--root" root
                "--diagnostic-format" "short" "--format" "svg")
          typst-live-preview-typst-args
          (list file (concat out "-{p}.svg"))))

(defun typst-live-preview--start (info)
  "Start compiling the batch INFO, calling `typst-live-preview--finish' after."
  (let* ((buf (generate-new-buffer " *typst-live-preview-compile*"))
         (cmd (typst-live-preview--command
               "compile" (plist-get info :root) (plist-get info :file)
               (plist-get info :out)))
         (default-directory (plist-get info :root)))
    (plist-put info :compile buf)
    (typst-live-preview--log "RUNNING: " (mapconcat #'shell-quote-argument cmd " ")
                             "\n")
    (make-process
     :name "typst-live-preview-compile"
     :buffer buf
     :command cmd
     :connection-type 'pipe
     :noquery t
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (plist-put info :compile-exit (process-exit-status proc))
         (typst-live-preview--finish info))))))

(defun typst-live-preview--create-images-async (fragments preamble font-size)
  "Render FRAGMENTS asynchronously with PREAMBLE at FONT-SIZE.

FRAGMENTS is a list of plists with the keys
  :string   the fragment source
  :overlay  the overlay placed over the fragment
  :key      the cache key
  :bg       the background color or nil
  :number   the equation number or nil.

The batch state lives in an info plist with the keys :fragments,
:preamble, :font-size, :buffer, :root, :dir (the batch directory),
:file (the batch .typ), :out (the SVG base name), :compile (the
output buffer), :compile-exit, :start-time, :watch (the watcher,
if any) and :cache-location (live when `typst-live-preview--live-p',
else `typst-live-preview-cache').

Live previews go to a watcher when `typst-live-preview-use-watch'
is non-nil, see `typst-live-preview--watch-request'."
  (unless (executable-find typst-live-preview-executable)
    (user-error "Cannot find the Typst executable %S"
                typst-live-preview-executable))
  (let* ((root (or (typst-live-preview--root)
                   (temporary-file-directory)))
         (dir (typst-live-preview--batch-dir root))
         (root (file-name-as-directory
                (if (file-in-directory-p dir root) root dir)))
         (info (list :fragments fragments :preamble preamble
                     :font-size font-size :buffer (current-buffer)
                     :root root :dir dir :start-time (float-time)
                     :cache-location (if typst-live-preview--live-p 'live
                                       typst-live-preview-cache))))
    (when typst-live-preview-process-active-indicator
      (dolist (frag fragments)
        (typst-live-preview--indicate-processing (plist-get frag :overlay) t)))
    (if (and typst-live-preview--live-p typst-live-preview-use-watch)
        (typst-live-preview--watch-request info)
      (let ((file (make-temp-file (expand-file-name ".typst-live-preview-" dir)
                                  nil ".typ")))
        (plist-put info :file file)
        (plist-put info :out (make-temp-name
                              (expand-file-name "typst-live-preview-"
                                                (temporary-file-directory))))
        (typst-live-preview--write-batch file fragments preamble font-size)
        (typst-live-preview--start info)))
    info))

(defun typst-live-preview--parse-errors (info)
  "Return an alist (LINE . MESSAGE) of batch-file errors for INFO.
Errors in other files get LINE nil."
  (let ((base (file-name-nondirectory (plist-get info :file)))
        errors)
    (with-current-buffer (plist-get info :compile)
      (goto-char (point-min))
      (while (re-search-forward
              "^\\(.*?\\):\\([0-9]+\\):\\([0-9]+\\): error: \\(.*\\)$" nil t)
        (push (cons (and (equal (file-name-nondirectory (match-string 1)) base)
                         (string-to-number (match-string 2)))
                    (match-string 4))
              errors)))
    (nreverse errors)))

(defun typst-live-preview--read-svg (file font-size)
  "Read the preview page FILE, rendered at FONT-SIZE pt.
Return (SVG . INFO).  SVG is the page source without its baseline
marker, with the foreground stand-in color replaced by
\"currentColor\".  INFO is a plist with :type, and :width, :height
and :depth in em; :depth is nil if the marker is missing."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8)
          (file-name-handler-alist nil))
      (insert-file-contents file))
    (let (width height baseline)
      (goto-char (point-min))
      (when (re-search-forward
             "viewBox=\"[-0-9.]+ [-0-9.]+ \\([0-9.]+\\) \\([0-9.]+\\)\"" nil t)
        (setq width (string-to-number (match-string 1))
              height (string-to-number (match-string 2))))
      (goto-char (point-min))
      (when (re-search-forward
             (concat "<path fill=\"" typst-live-preview--marker-color
                     "\"[^>]*?transform=\"translate([-0-9.e]+ \\([-0-9.e]+\\))\""
                     "[^>]*/>")
             nil t)
        (setq baseline (string-to-number (match-string 1)))
        (replace-match "" t t))
      (goto-char (point-min))
      (while (search-forward typst-live-preview--fg-standin nil t)
        (replace-match "currentColor" t t))
      (cons (buffer-string)
            (list :type 'svg
                  :width (and width (/ width font-size))
                  :height (and height (/ height font-size))
                  :depth (and height baseline
                              (/ (max 0.0 (- height baseline)) font-size))
                  :errors nil)))))

(defun typst-live-preview--cleanup (info)
  "Delete the temporary files and output buffer of INFO.
The batch file and pages of a watcher belong to the watcher."
  (unless (plist-get info :watch)
    (when-let* ((file (plist-get info :file)))
      (when (file-exists-p file) (delete-file file)))
    (when-let* ((out (plist-get info :out)))
      (dolist (svg (file-expand-wildcards (concat out "-*.svg") t))
        (delete-file svg))))
  (when-let* ((buf (plist-get info :compile)))
    (when-let* ((proc (get-buffer-process buf)))
      (when (process-live-p proc) (delete-process proc)))
    (kill-buffer buf)))

(defun typst-live-preview--place-fragment (info frag path-info)
  "Show PATH-INFO for FRAG of batch INFO, unless it has gone stale."
  (let ((ov (plist-get frag :overlay)))
    (when (and (overlay-buffer ov)
               (equal (overlay-get ov 'typst-live-preview-key)
                      (plist-get frag :key)))
      (with-current-buffer (plist-get info :buffer)
        (typst-live-preview--update-overlay ov path-info)))))

(defun typst-live-preview--stale-live-p (info ov)
  "Return non-nil if the live batch INFO no longer concerns OV.
Live previews are for the fragment being edited; once point has
left it, the preview made on leaving decides what it shows."
  (and (eq (plist-get info :cache-location) 'live)
       (not (overlay-get ov 'typst-live-preview-view-text))))

(defun typst-live-preview--fail-fragment (info frag)
  "Clear the overlay of FRAG of batch INFO after a failed render.
Without `typst-live-preview-mode' the overlay is deleted; with it,
a bare overlay is kept so the fragment is still tracked."
  (let ((ov (plist-get frag :overlay)))
    (when (and (overlay-buffer ov)
               (equal (overlay-get ov 'typst-live-preview-key)
                      (plist-get frag :key))
               (not (typst-live-preview--stale-live-p info ov)))
      (with-current-buffer (plist-get info :buffer)
        (if (overlay-get ov 'typst-live-preview-view-text)
            ;; Being edited: keep the overlay and any live preview,
            ;; and render again when point leaves.
            (progn
              (typst-live-preview--indicate-processing ov nil)
              (overlay-put ov 'typst-live-preview-state 'modified))
          (let ((beg (overlay-start ov)) (end (overlay-end ov)))
            (delete-overlay ov)
            (when typst-live-preview-mode
              (typst-live-preview--ensure-overlay beg end))))))))

(defun typst-live-preview--mark-error (info frag message)
  "Show MESSAGE as the error of FRAG of batch INFO, keeping its text."
  (let ((ov (plist-get frag :overlay)))
    (when (and (overlay-buffer ov)
               (equal (overlay-get ov 'typst-live-preview-key)
                      (plist-get frag :key))
               (not (typst-live-preview--stale-live-p info ov)))
      (with-current-buffer (plist-get info :buffer)
        (typst-live-preview--indicate-processing ov nil)
        (overlay-put ov 'display nil)
        (overlay-put ov 'face nil)
        (if (overlay-get ov 'typst-live-preview-view-text)
            ;; Being edited: keep the last good image for the live
            ;; preview, and render again when point leaves.
            (overlay-put ov 'typst-live-preview-state 'modified)
          ;; No image, so no face for one either: the source shows
          ;; as it is, with its fontification.
          (overlay-put ov 'typst-live-preview-image nil)
          (overlay-put ov 'typst-live-preview-hidden-face nil))
        (overlay-put ov 'before-string
                     (propertize "!" 'display
                                 '(left-fringe exclamation-mark error)))
        (overlay-put ov 'help-echo message)
        (run-hook-with-args 'typst-live-preview-overlay-update-functions ov)))))

(defun typst-live-preview--finish (info)
  "Handle the end of compiling batch INFO."
  (unwind-protect
      (if (eq (plist-get info :compile-exit) 0)
          (typst-live-preview--finish-success info)
        (typst-live-preview--finish-failure info))
    (when (buffer-live-p (plist-get info :buffer))
      (with-current-buffer (plist-get info :buffer)
        (run-hook-with-args 'typst-live-preview-process-finish-functions
                            (plist-get info :compile-exit) info)))
    (typst-live-preview--cleanup info)))

(defun typst-live-preview--finish-success (info)
  "Cache and place the images of the successful batch INFO.
Each fragment is one page, so fragment N is page N."
  (let ((font-size (plist-get info :font-size)))
    (dolist (frag (plist-get info :fragments))
      (let ((svg (format "%s-%d.svg" (plist-get info :out)
                         (plist-get frag :index))))
        (if (not (file-exists-p svg))
            (typst-live-preview--fail-fragment info frag)
          (pcase-let ((`(,content . ,pinfo)
                       (typst-live-preview--read-svg svg font-size)))
            (typst-live-preview--place-fragment
             info frag
             (typst-live-preview--cache-image
              (plist-get frag :key) content pinfo
              (plist-get info :cache-location)))))))))

(defun typst-live-preview--finish-failure (info)
  "Handle the failed batch INFO.
Errors located in fragments mark those fragments; the remaining
fragments are rendered again.  Any other error fails the batch."
  (let* ((errors (typst-live-preview--parse-errors info))
         (fragments (plist-get info :fragments))
         bad)
    (with-current-buffer (plist-get info :compile)
      (typst-live-preview--log (buffer-string)))
    (dolist (err errors)
      (let ((frag (and (car err)
                       (cl-find-if (lambda (f)
                                     (<= (plist-get f :first-line) (car err)
                                         (plist-get f :last-line)))
                                   fragments))))
        (if frag
            (plist-put frag :errors
                       (concat (and (plist-get frag :errors)
                                    (concat (plist-get frag :errors) "\n"))
                               (cdr err)))
          (push err bad))))
    (cond
     ((or bad (null errors))
      (message "Typst preview failed: %s (see %s)"
               (or (cdar bad) (format "exit code %s"
                                      (plist-get info :compile-exit)))
               (propertize typst-live-preview--log-buffer 'face 'warning))
      (dolist (frag fragments)
        (typst-live-preview--fail-fragment info frag)))
     (t
      (let (remaining)
        (dolist (frag fragments)
          (if-let* ((msg (plist-get frag :errors)))
              (typst-live-preview--mark-error info frag msg)
            (push (list :string (plist-get frag :string)
                        :overlay (plist-get frag :overlay)
                        :key (plist-get frag :key)
                        :bg (plist-get frag :bg)
                        :number (plist-get frag :number))
                  remaining)))
        (when (and remaining (buffer-live-p (plist-get info :buffer)))
          (with-current-buffer (plist-get info :buffer)
            (let ((typst-live-preview--live-p
                   (eq (plist-get info :cache-location) 'live)))
              (typst-live-preview--create-images-async
               (nreverse remaining)
               (plist-get info :preamble)
               (plist-get info :font-size))))))))))


;;;; Watchers
;;
;; A fresh `typst compile' spends most of its time starting up and
;; loading fonts.  For live previews, a long-running `typst watch'
;; process per project root and batch directory is kept instead: a
;; request rewrites its batch file (atomically, by renaming), and
;; the process recompiles in a few milliseconds and reports
;; "compiled successfully" or "compiled with errors" followed by the
;; diagnostics.  Requests are handled one at a time; a request made
;; while another is running waits, replacing any request already
;; waiting.  Watchers stop when the last buffer that used them
;; disables `typst-live-preview-mode' or is killed.
;;
;; A watcher is a plist with the keys :process, :file (the watched
;; batch file), :out (the SVG base name), :outdir, :key, :users (the
;; buffers using it), :count (requests made), :info (the running
;; request), :pending (the waiting request), :mark (where the running
;; request's output starts in the process buffer), :done-timer and
;; :timeout-timer.

(defvar typst-live-preview--watchers (make-hash-table :test #'equal)
  "Map (ROOT . DIR) to the watcher for that root and batch directory.")

(defconst typst-live-preview--watch-timeout 10
  "Seconds after which a watcher that has not answered is stopped.")

(defun typst-live-preview--watch-request (info)
  "Render the batch INFO with the watcher for its root and directory."
  (let* ((key (cons (plist-get info :root) (plist-get info :dir)))
         (w (gethash key typst-live-preview--watchers)))
    (if (not (and w (process-live-p (plist-get w :process))))
        (typst-live-preview--watch-create key info)
      (cl-pushnew (plist-get info :buffer) (plist-get w :users))
      (if (not (plist-get w :info))
          (typst-live-preview--watch-send w info)
        (when-let* ((old (plist-get w :pending)))
          (dolist (frag (plist-get old :fragments))
            (typst-live-preview--indicate-processing
             (plist-get frag :overlay) nil)))
        (plist-put w :pending info)))))

(defun typst-live-preview--watch-write (w info)
  "Write the batch INFO to the file of watcher W, atomically.
The batch is tagged (see `typst-live-preview--write-batch') with a
number that changes with each request, recorded in INFO as :tag."
  (let* ((file (plist-get w :file))
         (tmp (make-temp-file (concat file "-")))
         (tag (1+ (% (cl-incf (plist-get w :count)) 1000))))
    (plist-put info :file file)
    (plist-put info :out (plist-get w :out))
    (plist-put info :watch w)
    (plist-put info :tag tag)
    (typst-live-preview--write-batch
     tmp (plist-get info :fragments) (plist-get info :preamble)
     (plist-get info :font-size) tag)
    (rename-file tmp file t)))

(defun typst-live-preview--watch-arm (w info)
  "Make INFO the running request of watcher W."
  (plist-put w :info info)
  (with-current-buffer (process-buffer (plist-get w :process))
    (plist-put w :mark (point-max)))
  (plist-put w :timeout-timer
             (run-at-time typst-live-preview--watch-timeout nil
                          #'typst-live-preview--watch-stop w)))

(defun typst-live-preview--watch-send (w info)
  "Send the batch INFO to the idle watcher W."
  (typst-live-preview--watch-write w info)
  (typst-live-preview--watch-arm w info))

(defun typst-live-preview--watch-create (key info)
  "Start a watcher for KEY, (ROOT . DIR), with INFO as first request."
  (let* ((root (car key))
         (file (make-temp-file (expand-file-name ".typst-live-preview-watch-"
                                                 (cdr key))
                               nil ".typ"))
         (outdir (make-temp-file "typst-live-preview-watch-" t))
         (w (list :file file :outdir outdir
                  :out (expand-file-name "page" outdir)
                  :key key :count 0 :users (list (plist-get info :buffer))))
         (cmd (typst-live-preview--command "watch" root file (plist-get w :out)))
         (default-directory root))
    (typst-live-preview--watch-write w info)
    (typst-live-preview--log "WATCHING: "
                             (mapconcat #'shell-quote-argument cmd " ") "\n")
    (plist-put w :process
               (make-process
                :name "typst-live-preview-watch"
                :buffer (generate-new-buffer " *typst-live-preview-watch*")
                :command cmd
                :connection-type 'pipe
                :noquery t
                :filter (lambda (proc string)
                          (typst-live-preview--watch-filter w proc string))
                :sentinel (lambda (proc _event)
                            (unless (process-live-p proc)
                              (typst-live-preview--watch-died w)))))
    (puthash key w typst-live-preview--watchers)
    (typst-live-preview--watch-arm w info)
    w))

(defun typst-live-preview--watch-filter (w proc string)
  "Handle STRING from the process PROC of watcher W."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (goto-char (point-max))
      (insert string)
      ;; Diagnostics follow the status line, so wait for the output to
      ;; settle before reading it.
      (when (and (plist-get w :info)
                 (save-excursion
                   (goto-char (plist-get w :mark))
                   (re-search-forward "compiled \\(successfully\\|with\\)" nil t)))
        (when-let* ((timer (plist-get w :done-timer)))
          (cancel-timer timer))
        (plist-put w :done-timer
                   (run-at-time 0.03 nil #'typst-live-preview--watch-done w))))))

(defun typst-live-preview--watch-status (output)
  "Return (STATUS . START) for the last compile reported in OUTPUT.
STATUS is success or error, and START is where that compile's
output starts in OUTPUT.  Return nil if no compile has finished, or
if another one has started since: Typst can compile more than once
for one change of the batch file."
  (let ((case-fold-search nil))
    (with-temp-buffer
      (insert output)
      (goto-char (point-max))
      (when (re-search-backward
             "compiled \\(successfully\\|with \\(errors\\|warnings\\)\\)" nil t)
        (let ((status (if (equal (match-string 2) "errors") 'error 'success))
              (end (match-end 0)))
          (unless (save-excursion (goto-char end)
                                  (search-forward "compiling" nil t))
            (cons status
                  (if (search-backward "compiling" nil t) (1- (point)) 0))))))))

(defun typst-live-preview--svg-width (file)
  "Return the width in pt from the viewBox of the SVG FILE, or nil."
  (with-temp-buffer
    (insert-file-contents file nil 0 512)
    (when (re-search-forward "viewBox=\"[-0-9.]+ [-0-9.]+ \\([0-9.]+\\)" nil t)
      (string-to-number (match-string 1)))))

(defun typst-live-preview--watch-tag-ok-p (info)
  "Return non-nil if the pages of the watcher came from the batch INFO."
  (let ((page (format "%s-%d.svg" (plist-get info :out)
                      (1+ (length (plist-get info :fragments))))))
    (and (file-exists-p page)
         (when-let* ((width (typst-live-preview--svg-width page)))
           (< (abs (- width (plist-get info :tag))) 0.01)))))

(defun typst-live-preview--watch-done (w)
  "Finish the running request of watcher W, then send the waiting one.
Output that belongs to an earlier request is left alone: the
running request then waits for its own result."
  (when-let* ((info (plist-get w :info))
              (proc (plist-get w :process))
              ((buffer-live-p (process-buffer proc)))
              (output (with-current-buffer (process-buffer proc)
                        (buffer-substring-no-properties
                         (plist-get w :mark) (point-max))))
              (status (typst-live-preview--watch-status output))
              ((or (eq (car status) 'error)
                   (typst-live-preview--watch-tag-ok-p info))))
    (with-current-buffer (process-buffer proc)
      ;; Keep the process buffer small.
      (let ((inhibit-read-only t))
        (erase-buffer))
      (plist-put w :mark (point-min)))
    (cancel-timer (plist-get w :timeout-timer))
    (plist-put w :info nil)
    (plist-put info :compile-exit (if (eq (car status) 'error) 1 0))
    (let ((buf (generate-new-buffer " *typst-live-preview-compile*")))
      (with-current-buffer buf (insert (substring output (cdr status))))
      (plist-put info :compile buf))
    (unwind-protect
        (typst-live-preview--finish info)
      (when-let* ((next (plist-get w :pending)))
        (plist-put w :pending nil)
        (when (process-live-p proc)
          (typst-live-preview--watch-send w next))))))

(defun typst-live-preview--watch-stop (w)
  "Stop the watcher W."
  (let ((proc (plist-get w :process)))
    (if (process-live-p proc)
        (delete-process proc)
      (typst-live-preview--watch-died w))))

(defun typst-live-preview--watch-died (w)
  "Clean up after the process of watcher W ended.
Its running and waiting requests are compiled afresh."
  (when (eq (gethash (plist-get w :key) typst-live-preview--watchers) w)
    (remhash (plist-get w :key) typst-live-preview--watchers))
  (dolist (timer (list (plist-get w :done-timer) (plist-get w :timeout-timer)))
    (when timer (cancel-timer timer)))
  (let ((requests (delq nil (list (plist-get w :info) (plist-get w :pending)))))
    (plist-put w :info nil)
    (plist-put w :pending nil)
    (when-let* ((buf (process-buffer (plist-get w :process))))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (typst-live-preview--log (buffer-string)))
        (kill-buffer buf)))
    (when (file-exists-p (plist-get w :file))
      (delete-file (plist-get w :file)))
    (when (file-directory-p (plist-get w :outdir))
      (delete-directory (plist-get w :outdir) t))
    (dolist (info requests)
      (when (buffer-live-p (plist-get info :buffer))
        (with-current-buffer (plist-get info :buffer)
          (let ((typst-live-preview--live-p t)
                (typst-live-preview-use-watch nil))
            (typst-live-preview--create-images-async
             (mapcar (lambda (frag)
                       (list :string (plist-get frag :string)
                             :overlay (plist-get frag :overlay)
                             :key (plist-get frag :key)
                             :bg (plist-get frag :bg)
                             :number (plist-get frag :number)))
                     (plist-get info :fragments))
             (plist-get info :preamble) (plist-get info :font-size))))))))

(defun typst-live-preview--watch-release (&optional buffer)
  "Stop using watchers for BUFFER (default the current buffer).
Watchers left without users are stopped."
  (let ((buffer (or buffer (current-buffer)))
        idle)
    (maphash (lambda (_ w)
               (plist-put w :users (delq buffer (plist-get w :users)))
               (unless (cl-some #'buffer-live-p (plist-get w :users))
                 (push w idle)))
             typst-live-preview--watchers)
    (mapc #'typst-live-preview--watch-stop idle)))

(defun typst-live-preview-stop-watchers ()
  "Stop all Typst watch processes used for live previews."
  (interactive)
  (let (all)
    (maphash (lambda (_ w) (push w all)) typst-live-preview--watchers)
    (mapc #'typst-live-preview--watch-stop all)
    (when (called-interactively-p 'interactive)
      (message "Stopped %d Typst preview watcher%s"
               (length all) (if (= (length all) 1) "" "s")))))

(add-hook 'kill-emacs-hook #'typst-live-preview-stop-watchers)


;;;; `typst-live-preview-mode'
;;
;; Modelled on `org-latex-preview-mode'.  The position of point is
;; recorded before each command (`--handle-pre-cursor') and compared
;; after it (`--handle-post-cursor').  Moving into a preview "opens"
;; it: the image is hidden and the source shown.  Moving out "closes"
;; it: the image is shown again, or regenerated if the source was
;; edited, which `--mark-overlay-modified' (an overlay modification
;; hook) records in the `typst-live-preview-state' property.
;;
;; With `typst-live-preview-mode-track-inserts', the region changed by
;; each command is noted in `after-change-functions' and examined at
;; the start of the next `post-command-hook' run, once tree-sitter has
;; the new text.  New fragments get an overlay marked as modified; a
;; fragment containing point stays open until point leaves it, and
;; the others are previewed at once.
;;
;; Only the text changed by the command is examined, as in Org,
;; rather than the ranges tree-sitter reports as changed: typing an
;; unpaired "$" re-pairs every later dollar sign, and those ranges
;; would cover the rest of the buffer.

(defvar-local typst-live-preview--from-overlay nil
  "Non-nil if point was in a preview overlay before the command.")

(defvar-local typst-live-preview--marker nil
  "Marker at the position of point before the command.")

(defvar-local typst-live-preview--pending nil
  "Region changed since the last command, as (BEG-MARKER . END-MARKER).")

(defun typst-live-preview--move-into (ov)
  "Adjust point when moving into the multi-line overlay OV from below."
  (when (> (marker-position typst-live-preview--marker) (line-end-position))
    (goto-char (overlay-end ov))
    (goto-char (max (line-beginning-position) (overlay-start ov)))))

(defun typst-live-preview--handle-pre-cursor ()
  "Record the position of point relative to preview overlays.
This is meant for `pre-command-hook'."
  (setq typst-live-preview--from-overlay
        (and (typst-live-preview--overlay-at (point)) t))
  (set-marker typst-live-preview--marker (point)))

(defun typst-live-preview--handle-post-cursor ()
  "Open, close or generate previews according to the movement of point.
This is meant for `post-command-hook'."
  (typst-live-preview--process-changes)
  (let ((ov (typst-live-preview--overlay-at (point))))
    (cond
     ((and ov typst-live-preview--from-overlay)
      (cond
       ((invisible-p (point))           ; Folded away while open.
        (typst-live-preview--close-previous-overlay))
       ((or (overlay-get ov 'typst-live-preview-view-text) ; Same overlay.
            (= (point) typst-live-preview--marker)))
       (t                               ; Jumped between overlays.
        (typst-live-preview--close-previous-overlay)
        (typst-live-preview--open-this-overlay))))
     (ov
      (unless (invisible-p (point))
        (typst-live-preview--open-this-overlay)))
     (typst-live-preview--from-overlay
      (typst-live-preview--close-previous-overlay)))
    (set-marker typst-live-preview--marker (point))))

(defun typst-live-preview--ignored-command-p (command)
  "Return non-nil if COMMAND should not open the preview at point.
See `typst-live-preview-mode-ignored-commands' and
`typst-live-preview-mode-ignore-scrolling'."
  (or (memq command typst-live-preview-mode-ignored-commands)
      (and typst-live-preview-mode-ignore-scrolling
           (symbolp command)
           (string-search "scroll" (symbol-name command)))))

(defun typst-live-preview--open-this-overlay ()
  "Hide the image of the preview at point and show its source."
  (when-let* ((ov (typst-live-preview--overlay-at (point)))
              ((not (typst-live-preview--ignored-command-p this-command))))
    (overlay-put ov 'display nil)
    (overlay-put ov 'typst-live-preview-view-text t)
    (when-let* ((face (overlay-get ov 'face)))
      (overlay-put ov 'typst-live-preview-hidden-face face)
      (overlay-put ov 'face nil))
    (typst-live-preview--move-into ov)
    (setq typst-live-preview--from-overlay nil)
    (run-hook-with-args 'typst-live-preview-overlay-open-functions ov)))

(defun typst-live-preview--show-image (ov)
  "Make OV show its image, if it has one, instead of its source.
The face that colors the image applies only together with it: on
source text it would hide the fontification, as after an error."
  (let ((image (overlay-get ov 'typst-live-preview-image)))
    (overlay-put ov 'face (and image
                               (overlay-get ov 'typst-live-preview-hidden-face)))
    (overlay-put ov 'display image)))

(defun typst-live-preview--close-previous-overlay ()
  "Show the image of the preview at the position point came from.
The preview is regenerated first if its source was modified."
  (when-let* ((ov (typst-live-preview--overlay-at
                   (marker-position typst-live-preview--marker))))
    (overlay-put ov 'typst-live-preview-view-text nil)
    (if (eq (overlay-get ov 'typst-live-preview-state) 'modified)
        ;; A short timer lets Emacs handle pending input first, which
        ;; makes the regeneration feel quicker (as in Org).
        (run-at-time 0.01 nil #'typst-live-preview--regenerate-overlay ov)
      (typst-live-preview--show-image ov))
    (run-hook-with-args 'typst-live-preview-overlay-close-functions ov)))

(defun typst-live-preview--regenerate-overlay (ov &optional live)
  "Regenerate the preview of the fragment under the overlay OV.
If the text under OV is no longer a valid fragment, OV is deleted;
an empty fragment keeps a bare overlay so it is still tracked.

With LIVE, the fragment is being edited: an invalid or empty
fragment, or one whose bounds no longer match OV, is left alone so
the last preview stays visible, and images go to the live cache."
  (when-let* ((buf (overlay-buffer ov)))
    (with-current-buffer buf
      (pcase-let* ((start (overlay-start ov))
                   (entry (typst-live-preview-fragment-at start))
                   (`(,beg ,end ,value ,invalid) entry))
        ;; The fragment must still start at the overlay, give or take
        ;; a retyped opening "$" (inserted just before the overlay,
        ;; which is front-advance).  Otherwise a deleted "$" has
        ;; re-paired the dollar signs and this is some other span.
        ;; Once done, equations after it may need new numbers.
        (cond
         ((and live
               (or (null entry) invalid
                   (/= beg start)
                   (/= end (overlay-end ov))
                   (typst-live-preview--empty-p value))))
         (live
          (let ((typst-live-preview--live-p t))
            (typst-live-preview-place (list entry))))
         ((or (null entry) invalid
              (not (<= (1- start) beg start)))
          (delete-overlay ov))
         ((typst-live-preview--empty-p value)
          (delete-overlay ov)
          (typst-live-preview--ensure-overlay beg end))
         (t (typst-live-preview-place (list entry))))
        (unless live
          (typst-live-preview--renumber start))))))

(defun typst-live-preview--note-change (beg end _len)
  "Add the region from BEG to END to the pending changed region.
This is meant for `after-change-functions'."
  (when (or typst-live-preview-mode-track-inserts typst-live-preview--numbered)
    (if-let* ((p typst-live-preview--pending))
        (progn
          (when (< beg (car p)) (set-marker (car p) beg))
          (when (> end (cdr p)) (set-marker (cdr p) end)))
      (setq typst-live-preview--pending
            (cons (copy-marker beg) (copy-marker end t))))))

(defun typst-live-preview--maybe-track (entry pos)
  "Ensure the fragment of ENTRY has an overlay, marked as modified.
Return ENTRY if it should be previewed now, that is if POS is
outside it.  Return nil if POS is inside it, or if the fragment
already had an overlay.  An edited overlay that starts with the
fragment but ends elsewhere is moved to the fragment first."
  (let* ((beg (nth 0 entry))
         (end (nth 1 entry))
         (old (typst-live-preview--overlay-at beg)))
    ;; An edited overlay can fall short of its fragment, as when the
    ;; closing "$" is retyped just after it; stretch it to the fragment.
    (when (and old
               (eq (overlay-get old 'typst-live-preview-state) 'modified)
               (= (overlay-start old) beg)
               (/= (overlay-end old) end))
      (move-overlay old beg end)
      (setq old nil))
    (unless old
      (let ((ov (typst-live-preview--ensure-overlay beg end)))
        (overlay-put ov 'typst-live-preview-state 'modified)
        (if (<= beg pos end)
            (progn
              (overlay-put ov 'typst-live-preview-view-text t)
              ;; Pretend point came from inside the overlay, so that
              ;; leaving it regenerates the preview.
              (set-marker typst-live-preview--marker (min pos (1- end)))
              (setq typst-live-preview--from-overlay t)
              (when typst-live-preview--live-generator
                (funcall typst-live-preview--live-generator (current-buffer)))
              nil)
          entry)))))

(defun typst-live-preview--process-changes ()
  "Track and preview the fragments in the pending changed region.
Afterwards, re-render the equations whose number changed."
  (when-let* ((p typst-live-preview--pending))
    (setq typst-live-preview--pending nil)
    (let ((beg (marker-position (car p)))
          (end (marker-position (cdr p)))
          entries)
      (set-marker (car p) nil)
      (set-marker (cdr p) nil)
      (when (and beg end (typst-live-preview--parser))
        ;; A preview that spanned the change may have swallowed other
        ;; fragments (as after deleting a "$"), so look at all of it.
        (dolist (o (overlays-in (max (point-min) (1- beg))
                                (min (point-max) (1+ end))))
          (when (typst-live-preview--overlay-p o)
            (setq beg (min beg (overlay-start o))
                  end (max end (overlay-end o)))))
        (when typst-live-preview-mode-track-inserts
          (dolist (entry (typst-live-preview-collect-fragments
                          (max (point-min) (1- beg))
                          (min (point-max) (1+ end))))
            (when-let* ((entry (typst-live-preview--maybe-track entry (point))))
              (push entry entries)))
          (when entries
            (typst-live-preview-place (nreverse entries))))
        (typst-live-preview--renumber beg)))))

;;;; Live previews
;;
;; Modelled on Org's live previews.  When `typst-live-preview-mode'
;; is on and `typst-live-preview-mode-display-live' allows it, the
;; preview of the fragment being edited is shown next to it (inline
;; math) or under it (display math), using the `after-string' of its
;; overlay, and kept up to date as it is edited.  Alternatively it is
;; shown with Eldoc, see `typst-live-preview-mode-display-type'.
;;
;; - Opening an overlay (`typst-live-preview-overlay-open-functions')
;;   shows its current image in the `after-string'.
;; - Edits inside the open overlay call the buffer's generator, a
;;   debounced (`typst-live-preview-mode-update-delay') and throttled
;;   (`typst-live-preview-mode-update-throttle') call of
;;   `typst-live-preview--live-regenerate'.  The throttle follows the
;;   average time of the last three renders.
;; - Each updated image (`typst-live-preview-overlay-update-functions')
;;   replaces the one in the `after-string'.
;; - Intermediate images go to a rolling live cache.  Closing the
;;   overlay (`typst-live-preview-overlay-close-functions') removes the
;;   `after-string' and moves the final image to the main cache.
;; - While a fragment does not parse, or fails to compile, the last
;;   good image stays visible.

(defcustom typst-live-preview-mode-display-live t
  "Whether previews are updated while their fragment is edited.
Either t (always), nil (never), or a list of the contexts in which
to show live previews: inline, for inline math, and block, for
display math."
  :type '(choice (const :tag "Always" t)
                 (const :tag "Never" nil)
                 (set :tag "Contexts"
                      (const :tag "Inline math" inline)
                      (const :tag "Display math" block))))

(defcustom typst-live-preview-mode-display-type 'buffer
  "How live previews are displayed.
buffer shows them next to or under the fragment; eldoc shows them
with Eldoc, which must be on in the buffer."
  :type '(choice (const :tag "Next to the fragment" buffer)
                 (const :tag "With Eldoc" eldoc)))

(defcustom typst-live-preview-mode-update-delay 0.3
  "Idle time in seconds before a live preview is regenerated."
  :type 'number)

(defvar typst-live-preview-mode-update-throttle 0.5
  "Minimum time in seconds between live preview regenerations.
It is set buffer-locally from the average time of recent renders.")

(defvar-local typst-live-preview--live-docstring " "
  "String whose last character displays the live preview image.")

(defvar-local typst-live-preview--live-generator nil
  "Debounced and throttled live preview regenerator of this buffer.")

(defvar-local typst-live-preview--live-times nil
  "Vector of the durations of the last three live renders.")

(defvar-local typst-live-preview--live-times-index 0
  "Index of the next slot in `typst-live-preview--live-times'.")

(defun typst-live-preview--live-enabled-p (ov)
  "Return non-nil if the fragment under OV gets live previews."
  (or (eq typst-live-preview-mode-display-live t)
      (and (consp typst-live-preview-mode-display-live)
           (memq (if (typst-live-preview--block-p ov) 'block 'inline)
                 typst-live-preview-mode-display-live))))

(defun typst-live-preview--block-p (ov)
  "Return non-nil if OV covers display math or a code fragment."
  (typst-live-preview--block-value-p
   (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))))

(defun typst-live-preview--live-debounce (func duration)
  "Return FUNC debounced by DURATION seconds."
  (let (timer)
    (lambda (&rest args)
      (if (timerp timer)
          (timer-set-time timer (+ (float-time) duration))
        (setq timer (run-at-time duration nil
                                 (lambda ()
                                   (setq timer nil)
                                   (apply func args))))))))

(defun typst-live-preview--live-throttle (func)
  "Return FUNC throttled, with a trailing call.
FUNC takes a buffer, whose `typst-live-preview-mode-update-throttle'
sets the interval."
  (let (waiting)
    (lambda (buf)
      (unless waiting
        (funcall func buf)
        (setq waiting t)
        (run-at-time (if (buffer-live-p buf)
                         (buffer-local-value
                          'typst-live-preview-mode-update-throttle buf)
                       typst-live-preview-mode-update-throttle)
                     nil
                     (lambda ()
                       (setq waiting nil)
                       (funcall func buf)))))))

(defun typst-live-preview--live-regenerate (buf)
  "Regenerate the live preview of the edited fragment at point in BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when-let* ((ov (typst-live-preview--overlay-at (point)))
                  ((overlay-get ov 'typst-live-preview-view-text))
                  ((eq (overlay-get ov 'typst-live-preview-state) 'modified))
                  ((typst-live-preview--live-enabled-p ov)))
        (typst-live-preview--regenerate-overlay ov t)))))

(defun typst-live-preview--live-after-change (&rest _)
  "Request a live preview if the change is inside an open preview.
This is meant for `after-change-functions'."
  (when-let* ((gen typst-live-preview--live-generator)
              (ov (typst-live-preview--overlay-at (point)))
              ((overlay-get ov 'typst-live-preview-view-text)))
    (funcall gen (current-buffer))))

(defun typst-live-preview--live-update-props (image &optional box)
  "Make the live docstring display IMAGE, with a box when BOX."
  (let ((l (length typst-live-preview--live-docstring)))
    (put-text-property (1- l) l 'display image
                       typst-live-preview--live-docstring)
    (when box
      (put-text-property (1- l) l 'face '(:box t)
                         typst-live-preview--live-docstring))))

(defun typst-live-preview--live-reset-docstring (ov)
  "Make a fresh live docstring for OV, placed below it if it is a block.
The zero-width space makes the box around a block image render
correctly (as in Org)."
  (setq typst-live-preview--live-docstring
        (concat (and (typst-live-preview--block-p ov) "\n​") " ")))

(defun typst-live-preview--live-docstring-stale-p (ov)
  "Return non-nil if the live docstring is placed wrongly for OV.
Edits can turn display math into inline math and back."
  (not (eq (and (typst-live-preview--block-p ov) t)
           (string-prefix-p "\n" typst-live-preview--live-docstring))))

(defun typst-live-preview--live-setup-overlay (&optional ov)
  "Start showing the live preview of OV, by default the overlay at point."
  (when-let* ((ov (or ov (typst-live-preview--overlay-at (point))))
              (image (overlay-get ov 'typst-live-preview-image))
              ((typst-live-preview--live-enabled-p ov)))
    (when (and (eq typst-live-preview-mode-display-type 'buffer)
               (not (overlay-get ov 'after-string)))
      (typst-live-preview--live-reset-docstring ov)
      (overlay-put ov 'typst-live-preview-view-text t))
    (typst-live-preview--live-update-props image t)
    (when (eq typst-live-preview-mode-display-type 'buffer)
      (overlay-put ov 'after-string typst-live-preview--live-docstring))))

(defun typst-live-preview--live-update-overlay (ov)
  "Show the new image of OV in its live preview, if OV is being edited."
  (when (and (eq ov (typst-live-preview--overlay-at (point)))
             (overlay-get ov 'typst-live-preview-view-text))
    (if (or (overlay-get ov 'after-string)
            (eq typst-live-preview-mode-display-type 'eldoc))
        (when-let* ((image (overlay-get ov 'typst-live-preview-image)))
          (if (and (overlay-get ov 'after-string)
                   (typst-live-preview--live-docstring-stale-p ov))
              (progn
                (typst-live-preview--live-reset-docstring ov)
                (typst-live-preview--live-update-props image t))
            (typst-live-preview--live-update-props image))
          (when (overlay-get ov 'after-string)
            ;; Set it again so redisplay notices the new image.
            (overlay-put ov 'after-string typst-live-preview--live-docstring)))
      (typst-live-preview--live-setup-overlay ov))))

(defun typst-live-preview--live-clearout-overlay (ov)
  "Stop showing the live preview of OV, keeping its final image.
The final image moves from the live cache to the main cache."
  (overlay-put ov 'after-string nil)
  (when-let* ((key (overlay-get ov 'typst-live-preview-key))
              (path-info (typst-live-preview--promote key)))
    ;; A modified fragment is about to be regenerated, which finds the
    ;; promoted image; otherwise point the overlay at the moved file.
    (unless (eq (overlay-get ov 'typst-live-preview-state) 'modified)
      (typst-live-preview--update-overlay ov path-info))))

(defun typst-live-preview--live-record-time (exit-code info)
  "Track the duration of the live render INFO when EXIT-CODE is 0.
The throttle interval follows the average of the last three."
  (when (and (eq exit-code 0) (eq (plist-get info :cache-location) 'live))
    (aset typst-live-preview--live-times
          (% (cl-incf typst-live-preview--live-times-index) 3)
          (- (float-time) (plist-get info :start-time)))
    (setq-local typst-live-preview-mode-update-throttle
                (/ (apply #'+ (append typst-live-preview--live-times nil)) 3))))

(defun typst-live-preview--live-eldoc (&rest _)
  "Return the live preview at point for Eldoc, if any."
  (when-let* ((ov (typst-live-preview--overlay-at (point)))
              ((overlay-get ov 'typst-live-preview-view-text))
              ((overlay-get ov 'typst-live-preview-image)))
    typst-live-preview--live-docstring))

(defun typst-live-preview--live-update-eldoc (_ov)
  "Make Eldoc show the updated live preview."
  (when (and (bound-and-true-p eldoc-mode)
             (fboundp 'eldoc--invoke-strategy))
    (eldoc--invoke-strategy nil)))

(defun typst-live-preview--live-setup ()
  "Install the hooks for live previews in the current buffer."
  (setq typst-live-preview--live-docstring " "
        typst-live-preview--live-times (make-vector 3 0.5)
        typst-live-preview--live-times-index 0)
  (setq-local typst-live-preview-mode-update-throttle 0.5)
  (setq typst-live-preview--live-generator
        (typst-live-preview--live-debounce
         (typst-live-preview--live-throttle
          #'typst-live-preview--live-regenerate)
         typst-live-preview-mode-update-delay))
  (when (eq typst-live-preview-mode-display-type 'eldoc)
    (add-hook 'eldoc-documentation-functions
              #'typst-live-preview--live-eldoc nil t)
    (add-hook 'typst-live-preview-overlay-update-functions
              #'typst-live-preview--live-update-eldoc nil t))
  (add-hook 'typst-live-preview-overlay-open-functions
            #'typst-live-preview--live-setup-overlay nil t)
  (add-hook 'typst-live-preview-overlay-close-functions
            #'typst-live-preview--live-clearout-overlay nil t)
  (add-hook 'typst-live-preview-overlay-update-functions
            #'typst-live-preview--live-update-overlay nil t)
  (add-hook 'typst-live-preview-process-finish-functions
            #'typst-live-preview--live-record-time nil t)
  (add-hook 'after-change-functions
            #'typst-live-preview--live-after-change 90 t))

(defun typst-live-preview--live-teardown ()
  "Remove the hooks for live previews from the current buffer."
  (when-let* ((ov (typst-live-preview--overlay-at (point))))
    (typst-live-preview--live-clearout-overlay ov))
  (remove-hook 'eldoc-documentation-functions
               #'typst-live-preview--live-eldoc t)
  (remove-hook 'typst-live-preview-overlay-update-functions
               #'typst-live-preview--live-update-eldoc t)
  (remove-hook 'typst-live-preview-overlay-open-functions
               #'typst-live-preview--live-setup-overlay t)
  (remove-hook 'typst-live-preview-overlay-close-functions
               #'typst-live-preview--live-clearout-overlay t)
  (remove-hook 'typst-live-preview-overlay-update-functions
               #'typst-live-preview--live-update-overlay t)
  (remove-hook 'typst-live-preview-process-finish-functions
               #'typst-live-preview--live-record-time t)
  (remove-hook 'after-change-functions
               #'typst-live-preview--live-after-change t)
  (setq typst-live-preview--live-generator nil))

;;;###autoload
(define-minor-mode typst-live-preview-mode
  "Minor mode for automatic, interactive Typst math previews.

When on, the image of a preview is hidden while point is inside
its fragment, and regenerated when point leaves the fragment after
editing it.  Newly typed or yanked fragments are previewed too, see
`typst-live-preview-mode-track-inserts'.  With
`typst-live-preview-on-start', the whole buffer is previewed when
the mode is enabled."
  :group 'typst-live-preview
  (cond
   ((not typst-live-preview-mode)
    (remove-hook 'pre-command-hook #'typst-live-preview--handle-pre-cursor t)
    (remove-hook 'post-command-hook #'typst-live-preview--handle-post-cursor t)
    (remove-hook 'after-change-functions #'typst-live-preview--note-change t)
    (remove-hook 'kill-buffer-hook #'typst-live-preview--watch-release t)
    (typst-live-preview--live-teardown)
    (typst-live-preview--watch-release)
    (when-let* ((p typst-live-preview--pending))
      (set-marker (car p) nil)
      (set-marker (cdr p) nil)
      (setq typst-live-preview--pending nil)))
   ((not (typst-live-preview--parser))
    (setq typst-live-preview-mode nil)
    (message "typst-live-preview-mode needs a Typst tree-sitter parser"))
   (t
    (setq typst-live-preview--marker (point-marker))
    (add-hook 'pre-command-hook #'typst-live-preview--handle-pre-cursor nil t)
    (add-hook 'post-command-hook #'typst-live-preview--handle-post-cursor nil t)
    (add-hook 'after-change-functions #'typst-live-preview--note-change nil t)
    (add-hook 'kill-buffer-hook #'typst-live-preview--watch-release nil t)
    (typst-live-preview--handle-pre-cursor)
    (when typst-live-preview-mode-display-live
      (typst-live-preview--live-setup))
    (when typst-live-preview-on-start
      (typst-live-preview 'buffer)))))


;;;; Commands

(defun typst-live-preview--toggle (entry)
  "Toggle the preview of the fragment of ENTRY.
This works with `typst-live-preview-mode', should it be on."
  (let* ((beg (nth 0 entry))
         (end (nth 1 entry))
         (ov (typst-live-preview--overlay-at beg)))
    (cond
     ((not typst-live-preview-mode)
      (if (typst-live-preview-clear-overlays beg end)
          (message "Typst preview removed")
        (typst-live-preview-place (list entry))))
     ((not ov)
      (typst-live-preview-place (list entry))
      (message "Creating Typst preview"))
     ((eq (overlay-get ov 'typst-live-preview-state) 'modified)
      (typst-live-preview-place (list entry))
      (overlay-put ov 'typst-live-preview-view-text t))
     ((overlay-get ov 'display)
      (typst-live-preview-clear-overlays beg end)
      (message "Typst preview removed"))
     (t
      (overlay-put ov 'typst-live-preview-view-text t)
      (unless (overlay-get ov 'after-string)
        (typst-live-preview--show-image ov))))))

(defun typst-live-preview--preview-region (beg end)
  "Preview all fragments between BEG and END, visible ones first."
  (clear-image-cache)
  (let ((ws (if (window-live-p (get-buffer-window (current-buffer)))
                (max beg (min end (window-start)))
              beg)))
    (typst-live-preview-place
     (nconc (typst-live-preview-collect-fragments ws end)
            (and (< beg ws)
                 (cl-remove-if (lambda (e) (>= (nth 1 e) ws))
                               (typst-live-preview-collect-fragments beg ws)))))))

;;;###autoload
(defun typst-live-preview (&optional mode)
  "Generate or hide Typst math previews.

MODE is one of the symbols
- point: toggle the preview of the fragment at point
- region: preview all fragments in the region
- section: preview all fragments in the current section
- buffer: preview all fragments in the buffer
- clear-region, clear-section, clear-buffer: remove previews.

Interactively, MODE comes from the prefix argument:
- no prefix: toggle the fragment at point, or preview the region
  if active, or else the current section
- \\[universal-argument]: clear-region if the region is active, else clear-section
- \\[universal-argument] \\[universal-argument]: buffer
- \\[universal-argument] \\[universal-argument] \\[universal-argument]: clear-buffer"
  (interactive "P")
  (unless (typst-live-preview--parser)
    (user-error "No Typst tree-sitter parser in this buffer"))
  (when (and (display-graphic-p) (image-type-available-p 'svg))
    (let (entry)
      (unless (and mode (symbolp mode))
        (setq mode (pcase (car-safe mode)
                     (64 'clear-buffer)
                     (16 'buffer)
                     (4 (if (use-region-p) 'clear-region 'clear-section))
                     ((guard (use-region-p)) 'region)
                     (_ (if (setq entry (typst-live-preview-fragment-at))
                            'point 'section)))))
      (pcase mode
        ('buffer (typst-live-preview--preview-region (point-min) (point-max)))
        ('clear-buffer
         (typst-live-preview-clear-overlays)
         (message "Typst previews removed from buffer"))
        ('section
         (let ((b (typst-live-preview--section-bounds)))
           (typst-live-preview--preview-region (car b) (cdr b))))
        ('clear-section
         (let ((b (typst-live-preview--section-bounds)))
           (typst-live-preview-clear-overlays (car b) (cdr b))))
        ('region
         (typst-live-preview--preview-region (region-beginning) (region-end)))
        ('clear-region
         (typst-live-preview-clear-overlays (region-beginning) (region-end)))
        ('point
         (when-let* ((entry (or entry (typst-live-preview-fragment-at))))
           (typst-live-preview--toggle entry)))
        (bad (error "Invalid `typst-live-preview' mode: %S" bad))))))

;;;###autoload
(defun typst-live-preview-clear-cache (&optional beg end clear-all)
  "Clear cached previews of the fragments between BEG and END.
Interactively, act on the region if active, else the fragment at
point, else the whole buffer.  With CLEAR-ALL (interactively
\\[universal-argument]), clear the entire preview cache."
  (interactive
   (cond
    (current-prefix-arg (list nil nil t))
    ((use-region-p) (list (region-beginning) (region-end)))
    ((when-let* ((entry (typst-live-preview-fragment-at)))
       (list (nth 0 entry) (nth 1 entry))))
    (t (list nil nil))))
  (typst-live-preview-clear-overlays beg end)
  (if clear-all
      (message "Cleared %d Typst preview images"
               (typst-live-preview--clear-all-caches))
    (let* ((preamble (typst-live-preview-buffer-preamble))
           (font-size (typst-live-preview--font-size))
           (starts (and (typst-live-preview--numbering-p preamble)
                        (or (typst-live-preview--equation-starts) '(0)))))
      (dolist (entry (typst-live-preview-collect-fragments beg end))
        (pcase-let ((`(,b ,e ,value . ,_) entry))
          (typst-live-preview--remove-cached
           (typst-live-preview--hash
            preamble value (typst-live-preview--background b e) font-size
            (typst-live-preview--fragment-number value b starts)))))
      (message "Cleared Typst preview cache for %s"
               (if (or beg end) "region" "buffer")))))


;;;; Fragment edit buffers
;;
;; `typst-live-preview-edit' is the counterpart of `org-edit-special'
;; for a fragment: it copies the fragment into a buffer of its own in
;; `typst-ts-mode', where the fragment stays open with a live preview
;; that uses the preamble, root and equation numbering of the source
;; buffer.  Committing writes the text back and previews it there.

(defvar-local typst-live-preview--edit-markers nil
  "Markers (BEG . END) of the fragment being edited in its source buffer.")

(defvar-local typst-live-preview--edit-window-config nil
  "Window configuration from before the fragment edit buffer was shown.")

(defvar-keymap typst-live-preview-edit-mode-map
  :doc "Keymap of `typst-live-preview-edit-mode'."
  "C-c C-c" #'typst-live-preview-edit-commit
  "C-c '" #'typst-live-preview-edit-commit
  "C-c C-k" #'typst-live-preview-edit-abort)

(define-minor-mode typst-live-preview-edit-mode
  "Minor mode of fragment edit buffers, see `typst-live-preview-edit'."
  :lighter " Fragment"
  (when typst-live-preview-edit-mode
    (setq header-line-format
          (substitute-command-keys
           "Edit fragment: \\<typst-live-preview-edit-mode-map>\\[typst-live-preview-edit-commit] to commit, \\[typst-live-preview-edit-abort] to abort"))))

;;;###autoload
(defun typst-live-preview-edit ()
  "Edit the fragment at point in a separate buffer, with a live preview.
In that buffer, \\<typst-live-preview-edit-mode-map>\\[typst-live-preview-edit-commit] writes the fragment back and \\[typst-live-preview-edit-abort] discards
the changes."
  (interactive)
  (let* ((entry (or (typst-live-preview-fragment-at)
                    (user-error "No Typst fragment at point")))
         (beg (nth 0 entry))
         (end (nth 1 entry))
         (offset (- (point) beg))
         (source (current-buffer))
         (base (and typst-live-preview-numbered
                    (+ (or (plist-get typst-live-preview--context
                                      :equation-base)
                           0)
                       (cl-count-if (lambda (s) (< s beg))
                                    (typst-live-preview--equation-starts)))))
         (text (buffer-substring-no-properties beg end))
         (markers (cons (copy-marker beg) (copy-marker end t)))
         (config (current-window-configuration))
         (buf (generate-new-buffer
               (format "*Typst fragment: %s*" (buffer-name source))))
         inner)
    (with-current-buffer buf
      (insert text)
      ;; Mode hooks may enable `typst-live-preview-mode'; previews are
      ;; requested below, once the context is known.
      (let ((typst-live-preview-on-start nil))
        (typst-ts-mode)
        (setq typst-live-preview--context
              (list :buffer source :equation-base base))
        (unless typst-live-preview-mode
          (typst-live-preview-mode 1)))
      (typst-live-preview-edit-mode 1)
      (setq inner (and (string-prefix-p "$" (nth 2 entry))
                       (typst-live-preview--hide-math-delimiters)))
      (setq typst-live-preview--edit-markers markers
            typst-live-preview--edit-window-config config)
      (set-buffer-modified-p nil)
      (goto-char (min (point-max) (+ (point-min) offset)))
      (when inner
        (goto-char (max (car inner) (min (point) (cdr inner))))))
    (pop-to-buffer buf)
    ;; Open the fragment and request its live preview.
    (when-let* ((entry (typst-live-preview-fragment-at (point-min))))
      (typst-live-preview--handle-pre-cursor)
      (typst-live-preview--maybe-track entry (point)))))

(defun typst-live-preview--hide-math-delimiters ()
  "Hide the \"$\" around the math that fills the current buffer.
They stay in the buffer, read-only, so that it still parses as the
fragment.  For display math written over several lines, the whole
lines of the \"$\" are hidden.  Return (BEG . END) of the math
between them, or nil if there is none to show."
  (save-excursion
    (let ((open-end (progn (goto-char (1+ (point-min)))
                           (if (looking-at "[ \t]*\n")
                               (match-end 0)
                             (point))))
          (close-beg (progn (goto-char (1- (point-max)))
                            (if (looking-back "\n[ \t]*" (point-min))
                                (match-beginning 0)
                              (point)))))
      (when (< open-end close-beg)
        (with-silent-modifications
          ;; Text typed after the opening part or before the closing
          ;; part must neither inherit these properties nor be refused.
          (add-text-properties (point-min) open-end
                               '(invisible t read-only t
                                 rear-nonsticky t front-sticky t))
          (add-text-properties close-beg (point-max)
                               '(invisible t read-only t
                                 rear-nonsticky t)))
        (cons open-end close-beg)))))

(defun typst-live-preview--edit-finish (commit)
  "Close the fragment edit buffer, writing it back first if COMMIT."
  (unless typst-live-preview-edit-mode
    (user-error "Not in a fragment edit buffer"))
  (let* ((markers typst-live-preview--edit-markers)
         (source (marker-buffer (car markers)))
         (text (buffer-substring-no-properties (point-min) (point-max)))
         (changed (buffer-modified-p))
         (config typst-live-preview--edit-window-config))
    (set-buffer-modified-p nil)
    (kill-buffer)
    (when config
      (set-window-configuration config))
    (if (not (buffer-live-p source))
        (message "The source buffer of the fragment is gone")
      (with-current-buffer source
        (let ((beg (marker-position (car markers)))
              (end (marker-position (cdr markers))))
          (when (and commit changed)
            (save-excursion
              (goto-char beg)
              (delete-region beg end)
              (insert text)
              (setq end (point))))
          (when (and commit (typst-live-preview--parser)
                     (display-graphic-p))
            (typst-live-preview-place
             (typst-live-preview-collect-fragments beg end))
            (typst-live-preview--renumber beg)))))
    (set-marker (car markers) nil)
    (set-marker (cdr markers) nil)))

(defun typst-live-preview-edit-commit ()
  "Write the edited fragment back to its buffer and close the edit buffer."
  (interactive)
  (typst-live-preview--edit-finish t))

(defun typst-live-preview-edit-abort ()
  "Close the fragment edit buffer, discarding the changes."
  (interactive)
  (typst-live-preview--edit-finish nil))

(provide 'typst-live-preview)
;;; typst-live-preview.el ends here
