;;; org-typst-preview.el --- Typst previews in Org buffers -*- lexical-binding: t; -*-

;; Author: David Holmqvist
;; Keywords: typst, outlines, tools
;; Package-Requires: ((emacs "30.1"))

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Inline previews of the Typst in Org buffers, with the Org syntax
;; for Typst of our Org fork (branch typst):
;;
;; - "$...$" math, when `org-element-typst-math' is non-nil, as set
;;   by "#+STARTUP: typstmath" (a `typst-fragment');
;; - lines starting with a Typst call, like "#figure(...)" (a
;;   `typst-call', also only with Typst math);
;; - "#+begin_typst" blocks (a `typst-block');
;; - "#+typst:" lines, for statements such as "#import" and "#let".
;;
;; This is a front end of `typst-live-preview' (see "Front ends"
;; there).  A Typst tree-sitter parser covers just the Typst parts of
;; the buffer, which it parses, joined in buffer order, as one Typst
;; document: statements in "#+typst:" lines and blocks make up the
;; preamble, and equations are numbered across the buffer.  The
;; ranges of that parser are kept up to date with markers, and only
;; the elements around a change are scanned again.
;;
;; Math and calls are previewed like in Typst buffers, and a block is
;; previewed as a whole.  `org-typst-preview-mode' makes previews
;; interactive, like `org-latex-preview-mode', and takes over
;; `org-latex-preview' (C-c C-x C-l): on Typst it toggles the Typst
;; preview, elsewhere it does both kinds.  In the buffers of
;; `org-edit-special' (C-c '), the edited Typst is previewed live with
;; the preamble and equation numbers of the Org buffer.

;;; Code:

(require 'cl-lib)
(require 'treesit)
(require 'org)
(require 'org-element)
(require 'org-src)
(require 'typst-live-preview)

(declare-function org-latex-preview "org-latex-preview")

(defgroup org-typst-preview nil
  "Typst previews in Org buffers."
  :group 'typst-live-preview
  :prefix "org-typst-preview-")


;;;; Ranges
;;
;; Each range is a list (BEG END KIND OUTER-BEG OUTER-END) of markers
;; but KIND, one of the symbols fragment, call, keyword or block.
;; BEG and END delimit the Typst text given to the parser.  Lines of
;; Typst (calls, keywords and blocks) start with the newline before
;; them, so that they start a line in the joined document too.  For
;; blocks, OUTER-BEG and OUTER-END delimit the block from its
;; "#+begin_typst" to its "#+end_typst".

(defvar-local org-typst-preview--parser nil
  "The Typst parser of the buffer, restricted to its Typst ranges.")

(defvar-local org-typst-preview--ranges nil
  "The Typst ranges of the buffer, in buffer order.")

(defvar-local org-typst-preview--dirty t
  "Region changed since the ranges were updated.
Either nil, (BEG-MARKER . END-MARKER), or t for the whole buffer.")

(defvar-local org-typst-preview--math 'unset
  "The value of `org-element-typst-math' when the ranges were found.")

(defconst org-typst-preview--candidate-re
  "\\$\\|^[ \t]*#\\(?:\\+\\(?:begin_typst\\|typst:\\)\\|[A-Za-z_]\\)"
  "Regexp matching where Typst may start.")

(defconst org-typst-preview--verbatim-elements
  '(comment comment-block example-block export-block fixed-width
            latex-environment src-block typst-block typst-call)
  "Elements without objects, so without Typst math inside.")

(defun org-typst-preview--line-start (pos)
  "Return POS, or the position of the newline before it if any."
  (if (> pos (point-min)) (1- pos) pos))

(defun org-typst-preview--element-range (element)
  "Return the range, with positions, of the Typst ELEMENT, or nil."
  (let ((pa (org-element-post-affiliated element)))
    (pcase (org-element-type element)
      ('typst-call
       (list (org-typst-preview--line-start pa)
             (+ pa (length (org-element-property :value element)))
             'call))
      ('typst-block
       (save-excursion
         (let* ((cb (progn (goto-char pa) (line-beginning-position 2)))
                (oe (progn (goto-char (org-element-end element))
                           (skip-chars-backward " \r\t\n")
                           (point)))
                (ce (line-beginning-position)))
           (list (1- cb) (max (1- cb) ce) 'block pa oe))))
      ('keyword
       (when (equal (org-element-property :key element) "TYPST")
         (save-excursion
           (goto-char pa)
           (when (looking-at "[ \t]*#\\+typst:[ \t]*")
             (let ((vb (match-end 0))
                   (ve (min (point-max) (1+ (line-end-position)))))
               (and (< vb (line-end-position))
                    (list vb ve 'keyword))))))))))

(defun org-typst-preview--scan (beg end)
  "Return the Typst ranges between BEG and END, with positions, in order."
  (let ((case-fold-search t)
        (math org-element-typst-math)
        found)
    (save-excursion
      (goto-char beg)
      (while (and (< (point) end)
                  (re-search-forward org-typst-preview--candidate-re end t))
        (let ((mb (match-beginning 0))
              (me (match-end 0)))
          (if (eq (char-before me) ?$)
              (if (not math)
                  (goto-char me)
                (goto-char mb)
                (let ((context (org-element-context)))
                  (cond
                   ((and (org-element-type-p context 'typst-fragment)
                         (= (org-element-begin context) mb))
                    (let ((e (+ mb (length (org-element-property
                                            :value context)))))
                      (push (list mb e 'fragment) found)
                      (goto-char e)))
                   ((memq (org-element-type context)
                          org-typst-preview--verbatim-elements)
                    (goto-char (max me (org-element-end context))))
                   (t (goto-char me)))))
            (goto-char mb)
            (let* ((element (org-element-at-point))
                   (range (and element
                               (= (line-beginning-position)
                                  (save-excursion
                                    (goto-char (org-element-post-affiliated
                                                element))
                                    (line-beginning-position)))
                               (org-typst-preview--element-range element))))
              (if range
                  (progn (push range found)
                         (goto-char (max me (org-element-end element))))
                (goto-char me)))))))
    (nreverse found)))

(defun org-typst-preview--markers (ranges)
  "Turn the positions in RANGES into markers."
  (mapcar (lambda (r)
            (pcase-let ((`(,b ,e ,kind ,ob ,oe) r))
              (list (copy-marker b) (copy-marker e t) kind
                    (and ob (copy-marker ob)) (and oe (copy-marker oe t)))))
          ranges))

(defun org-typst-preview--free (ranges)
  "Make the markers of RANGES point nowhere."
  (dolist (r ranges)
    (dolist (m r)
      (when (markerp m) (set-marker m nil)))))

(defun org-typst-preview--range-bounds (range)
  "Return (BEG . END) of RANGE, including the block around it."
  (cons (marker-position (or (nth 3 range) (nth 0 range)))
        (marker-position (or (nth 4 range) (nth 1 range)))))

(defun org-typst-preview--change-bounds (pos)
  "Return (BEG . END) of the text to scan again after a change at POS.
That is the element at POS, or its line for greater elements, whose
other lines hold elements of their own."
  (save-excursion
    (goto-char pos)
    (let ((element (org-element-at-point)))
      (if (or (null element)
              (memq (org-element-type element) org-element-greater-elements))
          (cons (line-beginning-position)
                (min (point-max) (1+ (line-end-position))))
        (cons (org-element-begin element) (org-element-end element))))))

(defun org-typst-preview--rescan (beg end)
  "Find the Typst ranges between BEG and END again."
  (let* ((b (car (org-typst-preview--change-bounds beg)))
         (e (cdr (org-typst-preview--change-bounds end)))
         kept removed)
    ;; Ranges touching the region go, and their text is scanned too.
    (dolist (r org-typst-preview--ranges)
      (pcase-let ((`(,rb . ,re) (org-typst-preview--range-bounds r)))
        (if (or (>= rb re) (and (< rb e) (> re b))
                (and (= rb re) (<= b rb e)))
            (progn (push r removed)
                   (setq b (min b rb) e (max e re)))
          (push r kept))))
    (org-typst-preview--free removed)
    (setq org-typst-preview--ranges
          (sort (nconc (nreverse kept)
                       (org-typst-preview--markers
                        (org-typst-preview--scan b e)))
                (lambda (r1 r2) (< (nth 0 r1) (nth 0 r2)))))))

(defun org-typst-preview--update ()
  "Bring the ranges of the Typst parser up to date."
  (org-with-wide-buffer
   (let ((dirty org-typst-preview--dirty))
     (cond
      ((or (eq dirty t)
           (not (eq org-element-typst-math org-typst-preview--math)))
       (org-typst-preview--free org-typst-preview--ranges)
       (setq org-typst-preview--ranges
             (org-typst-preview--markers
              (org-typst-preview--scan (point-min) (point-max)))
             org-typst-preview--math org-element-typst-math))
      (dirty
       (let ((beg (marker-position (car dirty)))
             (end (marker-position (cdr dirty))))
         (set-marker (car dirty) nil)
         (set-marker (cdr dirty) nil)
         (org-typst-preview--rescan beg end))))
     (when (and (consp dirty) (markerp (car dirty)))
       (set-marker (car dirty) nil)
       (set-marker (cdr dirty) nil))
     (setq org-typst-preview--dirty nil)
     (let ((ranges (or (cl-loop for r in org-typst-preview--ranges
                                for b = (marker-position (nth 0 r))
                                for e = (marker-position (nth 1 r))
                                when (< b e) collect (cons b e))
                       ;; No ranges would mean the whole buffer.
                       (list (cons (point-min) (point-min))))))
       (unless (equal ranges (treesit-parser-included-ranges
                              org-typst-preview--parser))
         (treesit-parser-set-included-ranges org-typst-preview--parser
                                             ranges))))))

(defun org-typst-preview--note-change (beg end _len)
  "Add the region from BEG to END to the changed region.
This is meant for `after-change-functions'."
  (let ((dirty org-typst-preview--dirty))
    (cond
     ((eq dirty t))
     ((null dirty)
      (setq org-typst-preview--dirty (cons (copy-marker beg) (copy-marker end t))))
     (t
      (when (< beg (car dirty)) (set-marker (car dirty) beg))
      (when (> end (cdr dirty)) (set-marker (cdr dirty) end))))))


;;;; Front end

(defun org-typst-preview--parser-function ()
  "Return the Typst parser of the buffer, with up-to-date ranges."
  (when (and org-typst-preview--parser
             (treesit-parser-p org-typst-preview--parser))
    (when (or org-typst-preview--dirty
              (not (eq org-element-typst-math org-typst-preview--math)))
      (org-typst-preview--update))
    org-typst-preview--parser))

(defun org-typst-preview--blocks ()
  "Return the block ranges of the buffer."
  (cl-remove-if-not (lambda (r) (eq (nth 2 r) 'block))
                    org-typst-preview--ranges))

(defun org-typst-preview--block-entry (range)
  "Return the fragment entry of the block RANGE, or nil if it is empty."
  (let* ((cb (1+ (nth 0 range)))
         (ce (marker-position (nth 1 range)))
         (contents (and (< cb ce)
                        (org-unescape-code-in-string
                         (buffer-substring-no-properties cb ce)))))
    (when (and contents (string-match-p "[^ \t\n]" contents))
      (list (marker-position (nth 3 range)) (marker-position (nth 4 range))
            (concat "#[\n" contents "]")
            nil))))

(defun org-typst-preview--outside-blocks (entries blocks)
  "Return the fragment ENTRIES that do not lie in one of BLOCKS.
Both are in buffer order, so one pass over each suffices."
  (let (kept)
    (dolist (entry entries (nreverse kept))
      (while (and blocks (< (nth 4 (car blocks)) (nth 0 entry)))
        (pop blocks))
      (unless (and blocks
                   (<= (nth 3 (car blocks)) (nth 0 entry))
                   (<= (nth 1 entry) (nth 4 (car blocks))))
        (push entry kept)))))

(defun org-typst-preview--fragments (beg end)
  "Return the entries of the previewable fragments between BEG and END.
Blocks are previewed as a whole, so the fragments inside them are not."
  (when (org-typst-preview--parser-function)
    (let* ((beg (or beg (point-min)))
           (end (or end (point-max)))
           (blocks (org-typst-preview--blocks)))
      (sort (nconc
             (delq nil (mapcar #'org-typst-preview--block-entry
                               (cl-remove-if-not
                                (lambda (r) (and (< (nth 3 r) end)
                                                 (> (nth 4 r) beg)))
                                blocks)))
             (org-typst-preview--outside-blocks
              (typst-live-preview-default-fragments beg end) blocks))
            #'car-less-than-car))))

(defun org-typst-preview--fragment-at (pos)
  "Return the entry of the fragment at POS, or nil."
  (when (org-typst-preview--parser-function)
    (let ((blocks (org-typst-preview--blocks)))
      (if-let* ((block (cl-find-if (lambda (r) (<= (nth 3 r) pos (nth 4 r)))
                                   blocks)))
          (org-typst-preview--block-entry block)
        (typst-live-preview-default-fragment-at pos)))))

(defun org-typst-preview--section ()
  "Return (BEG . END) of the Org entry at point, or the buffer."
  (cons (if (org-before-first-heading-p) (point-min)
          (save-excursion
            (org-with-limited-levels (org-back-to-heading t) (point))))
        (org-with-limited-levels (org-entry-end-position))))

(defun org-typst-preview--preamble ()
  "Return the Typst preamble of the Org buffer.
That is the import, let, set and show statements of its Typst,
followed by `typst-live-preview-preamble'."
  (let ((root (typst-live-preview--root))
        (dir (and buffer-file-name (file-name-directory buffer-file-name))))
    (concat (typst-live-preview--buffer-statements dir root)
            typst-live-preview-preamble)))


;;;; Mode

(defconst org-typst-preview--front-end
  '((typst-live-preview-parser-function . org-typst-preview--parser-function)
    (typst-live-preview-fragments-function . org-typst-preview--fragments)
    (typst-live-preview-fragment-at-function . org-typst-preview--fragment-at)
    (typst-live-preview-section-function . org-typst-preview--section)
    (typst-live-preview-preamble-function . org-typst-preview--preamble)
    (typst-live-preview-code-functions . t))
  "The `typst-live-preview' variables set in Org buffers, with their values.")

;;;###autoload
(defun org-typst-preview (&optional arg)
  "Toggle or generate Typst and LaTeX previews.
On Typst math, a Typst call or a Typst block, toggle its preview.
On LaTeX, call `org-latex-preview'.  Otherwise, do both, with the
prefix argument ARG, in the region or section; see
`typst-live-preview' and `org-latex-preview'."
  (interactive "P" org-mode)
  (cond
   ((or arg (use-region-p))
    (org-latex-preview arg)
    (typst-live-preview arg))
   ((typst-live-preview-fragment-at)
    (typst-live-preview 'point))
   ((memq (org-element-type (org-element-context))
          '(latex-fragment latex-environment))
    (org-latex-preview))
   (t
    (org-latex-preview)
    (typst-live-preview))))

(defvar-keymap org-typst-preview-mode-map
  :doc "Keymap of `org-typst-preview-mode'."
  "<remap> <org-latex-preview>" #'org-typst-preview)

;;;###autoload
(define-minor-mode org-typst-preview-mode
  "Minor mode for interactive previews of the Typst in Org buffers.
It turns on `typst-live-preview-mode' with an Org front end, see
`org-typst-preview'."
  :group 'org-typst-preview
  (cond
   ((not org-typst-preview-mode)
    (typst-live-preview-mode -1)
    (typst-live-preview-clear-overlays)
    (remove-hook 'after-change-functions #'org-typst-preview--note-change t)
    (org-typst-preview--free org-typst-preview--ranges)
    (when (consp org-typst-preview--dirty)
      (set-marker (car org-typst-preview--dirty) nil)
      (set-marker (cdr org-typst-preview--dirty) nil))
    (when (and org-typst-preview--parser
               (treesit-parser-p org-typst-preview--parser))
      (treesit-parser-delete org-typst-preview--parser))
    (dolist (var (cons 'org-typst-preview--parser
                       (mapcar #'car org-typst-preview--front-end)))
      (kill-local-variable var))
    (setq org-typst-preview--ranges nil
          org-typst-preview--dirty t
          org-typst-preview--math 'unset))
   ((not (derived-mode-p 'org-mode))
    (setq org-typst-preview-mode nil)
    (message "org-typst-preview-mode only works in Org buffers"))
   ((not (treesit-language-available-p 'typst))
    (setq org-typst-preview-mode nil)
    (message "org-typst-preview-mode needs the Typst tree-sitter grammar"))
   (t
    (setq org-typst-preview--parser
          (treesit-parser-create 'typst nil t 'org-typst-preview)
          org-typst-preview--dirty t
          org-typst-preview--math 'unset)
    (pcase-dolist (`(,var . ,value) org-typst-preview--front-end)
      (set (make-local-variable var) value))
    (add-hook 'after-change-functions #'org-typst-preview--note-change nil t)
    (typst-live-preview-mode 1))))


;;;; Edit buffers
;;
;; `org-edit-special' edits Typst in a buffer of the major mode of
;; "typst" in `org-src-lang-modes', normally `typst-ts-mode', where
;; `typst-live-preview-mode' may be on.  Its previews then use the
;; preamble and the equation numbering of the Org buffer.  Math and
;; calls stay open, with a live preview.

(defvar org-src--beg-marker)
(defvar org-src--source-type)

(defun org-typst-preview--src-setup ()
  "Preview the Typst of an Org edit buffer in the context of its source.
This is meant for `org-src-mode-hook'."
  (when (and (memq org-src--source-type
                   '(typst-fragment typst-call typst-block))
             (bound-and-true-p typst-live-preview-mode)
             (markerp org-src--beg-marker))
    (let* ((source (marker-buffer org-src--beg-marker))
           (beg (marker-position org-src--beg-marker))
           (base (and (buffer-live-p source)
                      (with-current-buffer source
                        (and (bound-and-true-p org-typst-preview-mode)
                             (+ (or (plist-get typst-live-preview--context
                                               :equation-base)
                                    0)
                                (cl-count-if
                                 (lambda (s) (< s beg))
                                 (typst-live-preview--equation-starts))))))))
      (when base
        (setq typst-live-preview--context
              (list :buffer source :equation-base base))
        ;; Previews made before the context was known are redone.
        (typst-live-preview-clear-overlays)
        (if (eq org-src--source-type 'typst-block)
            (typst-live-preview 'buffer)
          (when-let* ((entry (typst-live-preview-fragment-at (point-min))))
            (typst-live-preview--handle-pre-cursor)
            (typst-live-preview--maybe-track
             entry (min (1+ (point-min)) (point-max)))))))))

(add-hook 'org-src-mode-hook #'org-typst-preview--src-setup)

(with-eval-after-load 'org-src
  (unless (assoc "typst" org-src-lang-modes)
    (add-to-list 'org-src-lang-modes '("typst" . typst-ts))))

(provide 'org-typst-preview)
;;; org-typst-preview.el ends here
