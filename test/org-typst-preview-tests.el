;;; org-typst-preview-tests.el --- Tests for org-typst-preview -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; These need our Org fork (branch typst) and the Typst grammar;
;; rendering tests also need a graphical Emacs and the typst
;; executable.  Run them like typst-live-preview-tests.el, with the
;; fork's lisp directory on `load-path'.

;;; Code:

(require 'ert)
(require 'org)
(require 'org-typst-preview)
(require 'typst-ts-mode nil t)
(require 'typst-live-preview-tests
         (expand-file-name "typst-live-preview-tests"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))

(defconst otp-test--text "#+STARTUP: typstmath
#+typst: #let a = 1

* Head
Prose costs \\$5, math $x^2$ and $ a + b $.

#figure[call]

#+begin_typst
#let b = 2
Block $y$ text.
#+end_typst

* Other
Last $z$.
"
  "An Org document with each kind of Typst.")

(defmacro otp-test--with (text &rest body)
  "Evaluate BODY in an Org buffer holding TEXT with `org-typst-preview-mode'.
The buffer is not previewed on start."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (and (treesit-language-available-p 'typst)
                       (boundp 'org-element-typst-math)))
     (with-temp-buffer
       (insert ,text)
       (let ((org-mode-hook nil)
             (typst-live-preview-on-start nil))
         (org-mode)
         (org-typst-preview-mode 1))
       (goto-char (point-min))
       ,@body)))

(defun otp-test--range-texts ()
  "Return the texts of the parser's ranges, trimmed."
  (mapcar (lambda (r) (string-trim (buffer-substring-no-properties
                                    (car r) (cdr r))))
          (treesit-parser-included-ranges
           (typst-live-preview--parser))))

(defun otp-test--fresh-ranges ()
  "Return the ranges of a full scan, as positions."
  (mapcar (lambda (r) (cons (nth 0 r) (nth 1 r)))
          (org-typst-preview--scan (point-min) (point-max))))

(defun otp-test--values ()
  "Return the values of the previewable fragments."
  (mapcar (lambda (e) (nth 2 e)) (typst-live-preview-collect-fragments)))

;;;; Ranges and fragments

(ert-deftest org-typst-preview-ranges ()
  (otp-test--with otp-test--text
    (should (equal (otp-test--range-texts)
                   '("#let a = 1" "$x^2$" "$ a + b $" "#figure[call]"
                     "#let b = 2\nBlock $y$ text." "$z$")))
    ;; Lines start with their newline in the joined document.
    (let ((ranges (treesit-parser-included-ranges (typst-live-preview--parser))))
      (should (eq (char-after (car (nth 3 ranges))) ?\n))
      (should (eq (char-after (car (nth 4 ranges))) ?\n)))))

(ert-deftest org-typst-preview-fragments ()
  (otp-test--with otp-test--text
    ;; The block is one fragment, the math in it is not.
    (should (equal (otp-test--values)
                   '("$x^2$" "$ a + b $" "#figure[call]"
                     "#[\n#let b = 2\nBlock $y$ text.\n]" "$z$")))
    ;; The block entry covers the block, from begin to end line.
    (search-forward "Block")
    (let ((entry (typst-live-preview-fragment-at)))
      (should (equal (buffer-substring (nth 0 entry) (nth 1 entry))
                     "#+begin_typst\n#let b = 2\nBlock $y$ text.\n#+end_typst")))
    ;; "\$5" is text, and so is the "#+typst:" statement.
    (goto-char (point-min))
    (search-forward "$5")
    (should-not (typst-live-preview-fragment-at (1- (point))))
    ;; Statements of "#+typst:" lines and blocks form the preamble.
    (let ((preamble (typst-live-preview-buffer-preamble)))
      (should (string-search "#let a = 1" preamble))
      (should (string-search "#let b = 2" preamble)))))

(ert-deftest org-typst-preview-sections ()
  (otp-test--with otp-test--text
    (search-forward "Prose")
    (let ((bounds (typst-live-preview--section-bounds)))
      (should (equal (buffer-substring (car bounds) (+ 6 (car bounds))) "* Head"))
      (should (string-prefix-p "* Other" (buffer-substring (cdr bounds) (point-max)))))))

(ert-deftest org-typst-preview-without-typst-math ()
  (otp-test--with (replace-regexp-in-string "typstmath" "latexmath" otp-test--text)
    ;; Blocks and "#+typst:" lines are Typst anyway.
    (should (equal (otp-test--range-texts)
                   '("#let a = 1" "#let b = 2\nBlock $y$ text.")))))

(ert-deftest org-typst-preview-incremental ()
  (dolist (edit
           (list
            ;; Text before everything.
            (lambda () (goto-char (point-min)) (insert "Hello\n"))
            ;; A new fragment in a paragraph.
            (lambda () (search-forward "Prose") (insert " $new$"))
            ;; Edits inside math.
            (lambda () (search-forward "x^2") (insert " + 1"))
            ;; Deleting a dollar sign re-pairs the others.
            (lambda () (search-forward "$x") (delete-char -2))
            ;; The block loses its end line, and gets it back.
            (lambda () (search-forward "#+end_typst") (replace-match "#+end_typsx"))
            (lambda ()
              (search-forward "#+end_typst") (replace-match "#+end_typsx")
              (typst-live-preview--parser)
              (search-backward "#+end_typsx") (replace-match "#+end_typst"))
            ;; A paragraph line becomes a call, and a call text.
            (lambda () (search-forward "Last") (replace-match "#f[last]\n"))
            (lambda () (search-forward "#figure") (replace-match "figure"))
            ;; A new block.
            (lambda () (search-forward "* Other\n")
              (insert "#+begin_typst\n$q$\n#+end_typst\n"))
            ;; Turning Typst math off.
            (lambda () (setq-local org-element-typst-math nil))))
    (otp-test--with otp-test--text
      (typst-live-preview--parser)
      (funcall edit)
      (goto-char (point-min))
      (let ((incremental (treesit-parser-included-ranges
                          (typst-live-preview--parser)))
            (fresh (or (cl-remove-if (lambda (r) (>= (car r) (cdr r)))
                                     (otp-test--fresh-ranges))
                       (list (cons (point-min) (point-min))))))
        (should (equal incremental fresh))))))

(ert-deftest org-typst-preview-command-dispatch ()
  (otp-test--with otp-test--text
    (let (calls)
      (cl-letf (((symbol-function 'org-latex-preview)
                 (lambda (&optional arg) (push (list 'latex arg) calls)))
                ((symbol-function 'typst-live-preview)
                 (lambda (&optional arg) (push (list 'typst arg) calls))))
        ;; On Typst: Typst only.
        (search-forward "x^2")
        (org-typst-preview)
        (should (equal calls '((typst point))))
        ;; Elsewhere: both.
        (setq calls nil)
        (goto-char (point-min))
        (search-forward "Prose")
        (org-typst-preview)
        (should (equal (reverse calls) '((latex nil) (typst nil))))
        ;; With a prefix argument: both, with it.
        (setq calls nil)
        (org-typst-preview '(4))
        (should (equal (reverse calls) '((latex (4)) (typst (4)))))))
    ;; C-c C-x C-l reaches it.
    (should (eq (key-binding (kbd "C-c C-x C-l")) #'org-typst-preview))))

(ert-deftest org-typst-preview-mode-off ()
  (otp-test--with otp-test--text
    (typst-live-preview--parser)
    (org-typst-preview-mode -1)
    (should-not typst-live-preview-mode)
    (should-not (treesit-parser-list nil 'typst 'org-typst-preview))
    (should (eq typst-live-preview-parser-function
                #'typst-live-preview-default-parser))))

;;;; Edit buffers

(ert-deftest org-typst-preview-edit-special ()
  (skip-unless (fboundp 'typst-ts-mode))
  (otp-test--with otp-test--text
    (let ((org-src-window-setup 'current-window)
          (typst-ts-mode-hook nil))
      ;; Math.
      (search-forward "$ a +")
      (org-edit-special)
      (unwind-protect
          (progn
            (should (eq major-mode 'typst-ts-mode))
            (should (equal (buffer-string) "$ a + b $")))
        (org-edit-src-abort))
      ;; Calls and blocks.
      (search-forward "#figure")
      (org-edit-special)
      (unwind-protect
          (should (equal (buffer-string) "#figure[call]\n"))
        (org-edit-src-abort))
      (search-forward "Block")
      (org-edit-special)
      (unwind-protect
          (should (equal (buffer-string) "#let b = 2\nBlock $y$ text.\n"))
        (org-edit-src-exit)))))

(ert-deftest org-typst-preview-edit-context ()
  (skip-unless (fboundp 'typst-ts-mode))
  (otp-test--with (concat otp-test--text
                          "#+typst: #set math.equation(numbering: \"(1)\")\n"
                          "Again $ c $ here.\n")
    (let ((org-src-window-setup 'current-window)
          (typst-ts-mode-hook nil)
          (org-src-mode-hook (list #'org-typst-preview--src-setup))
          (source (current-buffer)))
      (cl-letf (((symbol-function 'typst-live-preview-place) #'ignore))
        (search-forward "$ c")
        (org-edit-special)
        (unwind-protect
            (progn
              ;; Only the edit buffer's own mode is needed; turn it
              ;; on as `typst-ts-mode-hook' would.
              (let ((typst-live-preview-on-start nil))
                (typst-live-preview-mode 1))
              (org-typst-preview--src-setup)
              (should (eq (plist-get typst-live-preview--context :buffer)
                          source))
              ;; One display equation before it: "$ a + b $".
              (should (= 1 (plist-get typst-live-preview--context
                                      :equation-base))))
          (org-edit-src-abort))))))

;;;; Rendering

(ert-deftest org-typst-preview-render ()
  (skip-unless (and (display-graphic-p)
                    (executable-find typst-live-preview-executable)))
  (let* ((dir (file-name-as-directory (make-temp-file "otp-test-" t)))
         (typst-live-preview--table (make-hash-table :test #'equal))
         (typst-live-preview-cache (expand-file-name "cache/" dir))
         (typst-live-preview--expired-p t)
         (typst-live-preview-root-function (lambda () dir))
         (create-lockfiles nil))
    (unwind-protect
        (otp-test--with otp-test--text
          (setq buffer-file-name (expand-file-name "test.org" dir)
                default-directory dir)
          (unwind-protect
              (progn
                (typst-live-preview 'buffer)
                (should
                 (tlp-test--wait
                  (lambda ()
                    (let ((ovs (tlp-test--overlays)))
                      (and (= 5 (length ovs))
                           (cl-every #'tlp-test--settled-p ovs))))))
                (dolist (ov (tlp-test--overlays))
                  ;; "a" comes from "#+typst:", "b" from the block.
                  (should-not (overlay-get ov 'help-echo))
                  (should (eq (car (overlay-get ov 'display)) 'image))))
            (typst-live-preview--watch-release)
            (set-buffer-modified-p nil)
            (setq buffer-file-name nil)))
      (delete-directory dir t))))

(provide 'org-typst-preview-tests)
;;; org-typst-preview-tests.el ends here
