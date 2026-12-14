;;; typst-live-preview-tests.el --- Tests for typst-live-preview -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Tests that need the Typst tree-sitter grammar are skipped without
;; it, and tests that render are skipped without the typst executable.
;; Run them in a running Emacs with
;;
;;   (load "typst-live-preview-tests.el")
;;   (ert "^typst-live-preview-")
;;
;; or in batch from the top directory of typst-ts-mode, with the grammar
;; on `treesit-extra-load-path':
;;
;;   emacs -Q --batch -L . \
;;     -l test/typst-live-preview-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'typst-live-preview)
(require 'typst-ts-mode nil t)

;;;; Helpers

(defun tlp-test--grammar-p ()
  "Return non-nil if the Typst grammar is available."
  (treesit-language-available-p 'typst))

(defun tlp-test--typst-p ()
  "Return non-nil if previews can be rendered."
  (and (tlp-test--grammar-p)
       (executable-find typst-live-preview-executable)
       (fboundp 'typst-ts-mode)))

(defmacro tlp-test--with-parse (text &rest body)
  "Evaluate BODY in a temporary buffer holding TEXT, parsed as Typst."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (tlp-test--grammar-p))
     (with-temp-buffer
       (insert ,text)
       (treesit-parser-create 'typst)
       (goto-char (point-min))
       ,@body)))

(defmacro tlp-test--with-file (files text &rest body)
  "Evaluate BODY in a `typst-ts-mode' buffer for a file holding TEXT.
The file lives in a fresh temporary directory, which is the project
root and also holds FILES, an alist (NAME . CONTENTS).  Images are
cached in a temporary persistent cache, and the session cache table
is empty."
  (declare (indent 2) (debug t))
  `(progn
     (skip-unless (tlp-test--typst-p))
     (let* ((dir (file-name-as-directory (make-temp-file "tlp-test-" t)))
            (typst-live-preview--table (make-hash-table :test #'equal))
            (typst-live-preview-cache (expand-file-name "cache/" dir))
            (typst-live-preview--expired-p t)
            (typst-live-preview-root-function (lambda () dir))
            (create-lockfiles nil)
            (typst-ts-mode-hook nil))
       (pcase-dolist (`(,name . ,contents) ,files)
         (let ((file (expand-file-name name dir)))
           (make-directory (file-name-directory file) t)
           (with-temp-file file (insert contents))))
       (unwind-protect
           (with-temp-buffer
             (insert ,text)
             (setq buffer-file-name (expand-file-name "test.typ" dir)
                   default-directory dir)
             (typst-ts-mode)
             (set-buffer-modified-p nil)
             (goto-char (point-min))
             (unwind-protect
                 (progn ,@body)
               (typst-live-preview--watch-release)
               (set-buffer-modified-p nil)
               (setq buffer-file-name nil)))
         (delete-directory dir t)))))

(defun tlp-test--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass.
Return the value of PRED."
  (let ((end (+ (float-time) (or timeout 15))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun tlp-test--overlays ()
  "Return the preview overlays of the current buffer, in order."
  (sort (cl-remove-if-not #'typst-live-preview--overlay-p
                          (overlays-in (point-min) (point-max)))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun tlp-test--settled-p (ov)
  "Return non-nil if OV shows an image or an error."
  (or (overlay-get ov 'display)
      (overlay-get ov 'typst-live-preview-image)
      (overlay-get ov 'help-echo)))

(defun tlp-test--render-all ()
  "Preview the current buffer and wait for every overlay to settle."
  (typst-live-preview 'buffer)
  (should (tlp-test--wait
           (lambda ()
             (let ((ovs (tlp-test--overlays)))
               (and ovs (cl-every #'tlp-test--settled-p ovs)))))))

(defun tlp-test--text (ov)
  "Return the text under OV."
  (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))

;;;; Values

(ert-deftest typst-live-preview-display-p ()
  (should (typst-live-preview-display-p "$ x $"))
  (should (typst-live-preview-display-p "$\nx\n$"))
  (should-not (typst-live-preview-display-p "$x$"))
  (should-not (typst-live-preview-display-p "$ x$"))
  (should-not (typst-live-preview-display-p "$x $")))

(ert-deftest typst-live-preview-empty-and-code-values ()
  (should (typst-live-preview--empty-p "$$"))
  (should (typst-live-preview--empty-p "$ \n $"))
  (should-not (typst-live-preview--empty-p "$x$"))
  (should (typst-live-preview--code-value-p "#figure(x)"))
  (should-not (typst-live-preview--code-value-p "$x$"))
  (should (typst-live-preview--block-value-p "#table()"))
  (should (typst-live-preview--block-value-p "$ x $"))
  (should-not (typst-live-preview--block-value-p "$x$")))

(ert-deftest typst-live-preview-hash ()
  (let ((typst-live-preview--typst-version "typst test"))
    (should (equal (typst-live-preview--hash "p" "$x$" nil 11.0)
                   (typst-live-preview--hash "p" "$x$" nil 11.0)))
    (should-not (equal (typst-live-preview--hash "p" "$ x $" nil 11.0 1)
                       (typst-live-preview--hash "p" "$ x $" nil 11.0 2)))
    (should-not (equal (typst-live-preview--hash "p" "$x$" nil 11.0)
                       (typst-live-preview--hash "q" "$x$" nil 11.0)))
    (should-not (equal (typst-live-preview--hash "p" "$x$" "#ffffff" 11.0)
                       (typst-live-preview--hash "p" "$x$" nil 11.0)))))

(ert-deftest typst-live-preview-numbering-p ()
  (let ((typst-live-preview-numbered t))
    (should (typst-live-preview--numbering-p
             "#set math.equation(numbering: \"(1)\")\n"))
    (should-not (typst-live-preview--numbering-p "#set text(size: 11pt)\n")))
  (let ((typst-live-preview-numbered nil))
    (should-not (typst-live-preview--numbering-p
                 "#set math.equation(numbering: \"(1)\")\n"))))

;;;; Fragments

(ert-deftest typst-live-preview-collect-fragments ()
  (tlp-test--with-parse
      "A $x$ and $ y = 1 $ but $$ and $sqrt($ z $)$.
#figure(rect(), caption: [C])
#let f = figure(rect())
"
    (let ((typst-live-preview-code-functions '("figure")))
      (should (equal (mapcar (lambda (n) (treesit-node-text n t))
                             (typst-live-preview-collect-fragments))
                     '("$x$" "$ y = 1 $" "$sqrt($ z $)$"
                       "#figure(rect(), caption: [C])"))))
    (let ((typst-live-preview-code-functions nil))
      (should (= 3 (length (typst-live-preview-collect-fragments)))))))

(ert-deftest typst-live-preview-collect-skips-errors ()
  (tlp-test--with-parse "Good $x$ and bad $x^$ too.\n"
    (should (equal (mapcar (lambda (n) (treesit-node-text n t))
                           (typst-live-preview-collect-fragments))
                   '("$x$")))))

(ert-deftest typst-live-preview-fragment-at ()
  (tlp-test--with-parse "A $x + y$ b"
    (should-not (typst-live-preview-fragment-at 1))
    (should (equal (treesit-node-text (typst-live-preview-fragment-at 3) t)
                   "$x + y$"))
    (should (equal (treesit-node-text (typst-live-preview-fragment-at 6) t)
                   "$x + y$"))
    ;; Right after the closing dollar sign.
    (should (equal (treesit-node-text (typst-live-preview-fragment-at 10) t)
                   "$x + y$"))
    (should-not (typst-live-preview-fragment-at 11))))

(ert-deftest typst-live-preview-equation-number ()
  (tlp-test--with-parse "$ a $ text $b$ $ c $\n$ d $"
    (let ((starts (typst-live-preview--equation-starts)))
      (should (= 3 (length starts)))
      (should (= 1 (typst-live-preview--equation-number (nth 0 starts) starts)))
      (should (= 3 (typst-live-preview--equation-number (nth 2 starts) starts)))
      (let ((typst-live-preview--context '(:equation-base 4)))
        (should (= 5 (typst-live-preview--equation-number
                      (nth 0 starts) starts)))))))

;;;; Preamble

(ert-deftest typst-live-preview-buffer-preamble ()
  (tlp-test--with-parse "#import \"@preview/foo:0.1.0\": bar
#set text(size: 12pt)
#show: doc => doc
#show heading: set text(red)
#let half = $1/2$
#{ let nested = 1 }
Some text and $x$.
#figure(table(), caption: [T])
#let late = 2
"
    (let ((typst-live-preview-preamble "// extra")
          (typst-live-preview-preamble-include-templates nil))
      (should (equal (typst-live-preview-buffer-preamble)
                     "#import \"@preview/foo:0.1.0\": bar
#set text(size: 12pt)
#show heading: set text(red)
#let half = $1/2$
#let late = 2
// extra")))
    (let ((typst-live-preview-preamble "")
          (typst-live-preview-preamble-include-templates t))
      (should (string-match-p "#show: doc => doc"
                              (typst-live-preview-buffer-preamble))))))

(ert-deftest typst-live-preview-import-rewrite ()
  (tlp-test--with-parse "#import \"lib/defs.typ\": vv
#import \"/abs.typ\"
#import \"@preview/pkg:1.0.0\"
"
    (let* ((root (file-name-as-directory (make-temp-file "tlp-root-" t)))
           (dir (expand-file-name "ch/" root)))
      (unwind-protect
          (should (equal (typst-live-preview--buffer-statements dir root)
                         "#import \"/ch/lib/defs.typ\": vv
#import \"/abs.typ\"
#import \"@preview/pkg:1.0.0\"
"))
        (delete-directory root t)))))

;;;; Output

(ert-deftest typst-live-preview-read-svg ()
  (let ((file (make-temp-file "tlp-svg-" nil ".svg")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "<svg viewBox=\"0 0 22 11\" width=\"22pt\" height=\"11pt\">"
                    "<path fill=\"#000002\" fill-rule=\"nonzero\""
                    " transform=\"translate(0 8.8)\" d=\"M 0 0v 0.5h 0.5v -0.5Z \"/>"
                    "<g><use fill=\"#000001\"/></g></svg>"))
          (pcase-let ((`(,svg . ,info) (typst-live-preview--read-svg file 11.0)))
            (should-not (string-match-p "#000002" svg))
            (should-not (string-match-p "#000001" svg))
            (should (string-match-p "fill=\"currentColor\"" svg))
            (should (eq (plist-get info :type) 'svg))
            (should (< (abs (- (plist-get info :width) 2.0)) 1e-9))
            (should (< (abs (- (plist-get info :height) 1.0)) 1e-9))
            (should (< (abs (- (plist-get info :depth) 0.2)) 1e-9))))
      (delete-file file))))

(ert-deftest typst-live-preview-parse-errors ()
  (let ((buf (generate-new-buffer " tlp-errors")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (insert "/x/.typst-live-preview-abc.typ:14:13: error: unknown variable: ab\n"
                    "lib.typ:2:1: error: elsewhere\n"
                    "/x/.typst-live-preview-abc.typ:3:1: warning: ignored\n"))
          (should (equal (typst-live-preview--parse-errors
                          (list :file "/x/.typst-live-preview-abc.typ"
                                :compile buf))
                         '((14 . "unknown variable: ab")
                           (nil . "elsewhere")))))
      (kill-buffer buf))))

;;;; Cache

(ert-deftest typst-live-preview-persistent-cache ()
  (let* ((dir (file-name-as-directory (make-temp-file "tlp-cache-" t)))
         (typst-live-preview-cache dir)
         (typst-live-preview--expired-p t)
         (typst-live-preview--table (make-hash-table :test #'equal))
         (info '(:type svg :width 1.0 :height 1.0 :depth 0.25 :errors nil)))
    (unwind-protect
        (progn
          (typst-live-preview--cache-image "k1" "<svg/>" info)
          (should (file-exists-p (expand-file-name "k1.svg" dir)))
          (should (file-exists-p (expand-file-name "k1.eld" dir)))
          ;; A new session reads the image and its geometry from disk.
          (setq typst-live-preview--table nil)
          (should (equal (typst-live-preview--get-cached "k1")
                         (cons (expand-file-name "k1.svg" dir) info)))
          (typst-live-preview--remove-cached "k1")
          (should-not (file-exists-p (expand-file-name "k1.eld" dir)))
          (should-not (typst-live-preview--get-cached "k1")))
      (delete-directory dir t))))

(ert-deftest typst-live-preview-cache-expiry ()
  (let* ((dir (file-name-as-directory (make-temp-file "tlp-cache-" t)))
         (typst-live-preview-persist-expiry 7)
         (old (expand-file-name "old.svg" dir))
         (new (expand-file-name "new.svg" dir)))
    (unwind-protect
        (progn
          (dolist (f (list old new (expand-file-name "old.eld" dir)))
            (with-temp-file f (insert "x")))
          (set-file-times old (time-subtract nil (* 8 86400)))
          (typst-live-preview--expire dir)
          (should-not (file-exists-p old))
          (should-not (file-exists-p (expand-file-name "old.eld" dir)))
          (should (file-exists-p new)))
      (delete-directory dir t))))

(ert-deftest typst-live-preview-live-cache-promotion ()
  (let* ((dir (file-name-as-directory (make-temp-file "tlp-cache-" t)))
         (typst-live-preview-cache dir)
         (typst-live-preview--expired-p t)
         (typst-live-preview--table (make-hash-table :test #'equal))
         (info '(:type svg :width 1.0 :height 1.0 :depth 0.0 :errors nil)))
    (unwind-protect
        (let ((live (car (typst-live-preview--cache-image
                          "tlp-test-live" "<svg/>" info 'live))))
          (should (typst-live-preview--live-path-p live))
          (should (equal (car (typst-live-preview--promote "tlp-test-live"))
                         (expand-file-name "tlp-test-live.svg" dir)))
          (should (file-exists-p (expand-file-name "tlp-test-live.eld" dir)))
          (delete-file live))
      (delete-directory dir t))))

;;;; Watcher output

(ert-deftest typst-live-preview-watch-status ()
  ;; One finished compile.
  (let* ((out "[1] compiling ...\n[1] compiled successfully in 3 ms\n")
         (status (typst-live-preview--watch-status out)))
    (should (eq (car status) 'success))
    (should (string-prefix-p "compiling" (substring out (cdr status)))))
  (should (eq (car (typst-live-preview--watch-status
                    "compiling ...\ncompiled with warnings\n"))
              'success))
  ;; Typst compiled twice for one change: the last compile counts, and
  ;; its output starts at its own "compiling".
  (let* ((out (concat "compiling ...\ncompiled with errors\nf.typ:3:1: error: old\n"
                      "compiling ...\ncompiled with errors\nf.typ:3:1: error: new\n"))
         (status (typst-live-preview--watch-status out)))
    (should (eq (car status) 'error))
    (should-not (string-match-p "old" (substring out (cdr status))))
    (should (string-match-p "new" (substring out (cdr status)))))
  ;; A compile has started after the last result: not done yet.
  (should-not (typst-live-preview--watch-status
               "compiling ...\ncompiled successfully\ncompiling ...\n"))
  (should-not (typst-live-preview--watch-status "compiling ...\n")))

(ert-deftest typst-live-preview-watch-tag ()
  (let* ((out (make-temp-name (expand-file-name "tlp-tag-" temporary-file-directory)))
         (page (concat out "-2.svg"))
         (info (list :out out :tag 7 :fragments '((:string "$x$")))))
    (unwind-protect
        (progn
          (should-not (typst-live-preview--watch-tag-ok-p info))
          (with-temp-file page
            (insert "<svg viewBox=\"0 0 7 1\" width=\"7pt\"></svg>"))
          (should (typst-live-preview--watch-tag-ok-p info))
          (plist-put info :tag 8)
          (should-not (typst-live-preview--watch-tag-ok-p info)))
      (when (file-exists-p page) (delete-file page)))))

(ert-deftest typst-live-preview-stale-live-result ()
  ;; A live result arriving after point left the fragment must not
  ;; hide the preview made on leaving.
  (with-temp-buffer
    (insert "A $x$ b")
    (let* ((ov (typst-live-preview--ensure-overlay 3 6))
           (image '(image :type svg :file "/x.svg"))
           (frag (list :overlay ov :key "k")))
      (overlay-put ov 'typst-live-preview-key "k")
      (overlay-put ov 'display image)
      (typst-live-preview--mark-error
       (list :cache-location 'live :buffer (current-buffer)) frag "stale")
      (should (equal (overlay-get ov 'display) image))
      (should-not (overlay-get ov 'help-echo))
      ;; The same result for a fragment still being edited is shown.
      (overlay-put ov 'typst-live-preview-view-text t)
      (typst-live-preview--mark-error
       (list :cache-location 'live :buffer (current-buffer)) frag "error")
      (should (equal (overlay-get ov 'help-echo) "error")))))

;;;; Rendering

(ert-deftest typst-live-preview-render-buffer ()
  (tlp-test--with-file nil "Inline $x^2$ and $ integral_0^1 f $ end.\n"
    (tlp-test--render-all)
    (let ((ovs (tlp-test--overlays)))
      (should (= 2 (length ovs)))
      (dolist (ov ovs)
        (let ((image (overlay-get ov 'display)))
          (should (eq (car image) 'image))
          (should (file-exists-p (plist-get (cdr image) :file)))
          (should (consp (plist-get (cdr image) :height)))))
      ;; Inline math sits on the baseline.
      (should (integerp (plist-get (cdr (overlay-get (car ovs) 'display))
                                   :ascent))))
    ;; No batch files are left behind.
    (should-not (directory-files default-directory nil
                                 "\\`\\.typst-live-preview-"))))

(ert-deftest typst-live-preview-render-errors ()
  (tlp-test--with-file nil "Good $x$, bad $undefinedfoo$, good $y$.\n"
    (tlp-test--render-all)
    (let ((ovs (tlp-test--overlays)))
      (should (= 3 (length ovs)))
      (should (overlay-get (nth 0 ovs) 'display))
      (should-not (overlay-get (nth 1 ovs) 'display))
      (should (string-match-p "unknown variable"
                              (overlay-get (nth 1 ovs) 'help-echo)))
      (should (overlay-get (nth 2 ovs) 'display)))))

(ert-deftest typst-live-preview-render-imports ()
  (tlp-test--with-file '(("lib/defs.typ" . "#let vv(x) = $bold(#x)$\n"))
      "#import \"lib/defs.typ\": vv\nUse $vv(a)$.\n"
    (tlp-test--render-all)
    (let ((ov (car (tlp-test--overlays))))
      (should (overlay-get ov 'display))
      (should-not (overlay-get ov 'help-echo)))))

(ert-deftest typst-live-preview-render-numbered ()
  (tlp-test--with-file nil
      "#set math.equation(numbering: \"(1)\")\n$ a $\ntext\n$ b $\n"
    (tlp-test--render-all)
    (should (equal (mapcar (lambda (ov)
                             (overlay-get ov 'typst-live-preview-number))
                           (tlp-test--overlays))
                   '(1 2)))))

(ert-deftest typst-live-preview-render-figure ()
  (tlp-test--with-file nil
      "#figure(rect(width: 1cm, height: 1cm), caption: [Box])\n"
    (let ((typst-live-preview-code-functions '("figure")))
      (tlp-test--render-all)
      (let ((ov (car (tlp-test--overlays))))
        (should (string-prefix-p "#figure" (tlp-test--text ov)))
        (should (overlay-get ov 'display))))))

(ert-deftest typst-live-preview-render-main-file ()
  (tlp-test--with-file '(("main.typ" . "#let half = $1/2$\n"))
      "Use $half$.\n"
    (skip-unless (boundp 'typst-main-file))
    (setq-local typst-main-file "main.typ")
    (tlp-test--render-all)
    (let ((ov (car (tlp-test--overlays))))
      (should (overlay-get ov 'display))
      (should-not (overlay-get ov 'help-echo)))))

(ert-deftest typst-live-preview-watcher ()
  (tlp-test--with-file nil "Math $x$.\n"
    (let ((typst-live-preview-use-watch t)
          (typst-live-preview--live-p t))
      (typst-live-preview-place '((6 9)))
      (let ((ov (car (tlp-test--overlays))))
        (should (tlp-test--wait (lambda () (tlp-test--settled-p ov))))
        (should (typst-live-preview--live-path-p
                 (plist-get (cdr (overlay-get ov 'display)) :file)))
        ;; A second request goes to the same, warm process.
        (let ((w (gethash (cons default-directory default-directory)
                          typst-live-preview--watchers)))
          (should (process-live-p (plist-get w :process)))
          (typst-live-preview-place '((6 9 "$x^2$")))
          (should (tlp-test--wait
                   (lambda ()
                     (and (null (plist-get w :info))
                          (equal (overlay-get ov 'typst-live-preview-key)
                                 (file-name-base
                                  (plist-get (cdr (overlay-get ov 'display))
                                             :file)))))))
          (should (= 2 (plist-get w :count)))
          ;; Releasing the buffer stops the process and removes its files.
          (typst-live-preview--watch-release)
          (should (tlp-test--wait
                   (lambda () (not (process-live-p (plist-get w :process))))))
          (should-not (file-exists-p (plist-get w :file))))))))

(ert-deftest typst-live-preview-watcher-falls-back ()
  (tlp-test--with-file nil "Math $x$.\n"
    (let ((typst-live-preview-use-watch t)
          (typst-live-preview--live-p t))
      (typst-live-preview-place '((6 9)))
      (let ((ov (car (tlp-test--overlays)))
            (w (gethash (cons default-directory default-directory)
                        typst-live-preview--watchers)))
        ;; Kill the watcher before it answers: the request is compiled
        ;; afresh instead.
        (delete-process (plist-get w :process))
        (should (tlp-test--wait (lambda () (overlay-get ov 'display))))))))

(ert-deftest typst-live-preview-mode-edit-cycle ()
  (tlp-test--with-file nil "A $x$ b.\n"
    (let ((typst-live-preview-mode-display-live nil))
      (typst-live-preview-mode 1)
      (should (tlp-test--wait
               (lambda () (cl-some (lambda (o) (overlay-get o 'display))
                                   (tlp-test--overlays)))))
      (let ((ov (car (tlp-test--overlays)))
            (this-command 'forward-char))
        ;; Enter: the source shows.
        (run-hooks 'pre-command-hook)
        (goto-char 5)
        (run-hooks 'post-command-hook)
        (should (overlay-get ov 'typst-live-preview-view-text))
        (should-not (overlay-get ov 'display))
        ;; Edit, then leave: a new preview is made.
        (run-hooks 'pre-command-hook)
        (insert "^2")
        (run-hooks 'post-command-hook)
        (should (eq (overlay-get ov 'typst-live-preview-state) 'modified))
        (run-hooks 'pre-command-hook)
        (goto-char (point-max))
        (run-hooks 'post-command-hook)
        (should (tlp-test--wait
                 (lambda ()
                   (let ((o (car (tlp-test--overlays))))
                     (and o (equal (tlp-test--text o) "$x^2$")
                          (overlay-get o 'display)))))))
      (typst-live-preview-mode -1))))

(ert-deftest typst-live-preview-edit-hides-math-delimiters ()
  (dolist (case '(("A $x + y$ b.\n" 4 "x + y")
                  ("A\n$\n  x\n$\nb.\n" 6 "  x")))
    (pcase-let ((`(,text ,pos ,shown) case))
      (tlp-test--with-file nil text
        (let ((typst-live-preview-mode-display-live nil)
              (source (current-buffer)))
          (goto-char pos)
          (save-window-excursion
            (typst-live-preview-edit)
            (unwind-protect
                (progn
                  ;; Only the math shows, and point is in it.
                  (should (equal (string-trim-right
                                  (apply #'concat
                                         (cl-loop for i from (point-min) below (point-max)
                                                  unless (get-text-property i 'invisible)
                                                  collect (string (char-after i)))))
                                 shown))
                  (should-not (get-text-property (point) 'invisible))
                  ;; The "$" cannot be deleted, but text goes in at both ends.
                  (goto-char (point-min))
                  (should-error (delete-char 1) :type 'text-read-only)
                  (goto-char (next-single-property-change (point-min) 'invisible))
                  (insert "1 + ")
                  (should-not (get-text-property (1- (point)) 'invisible))
                  (goto-char (previous-single-property-change (point-max) 'invisible))
                  (insert " + 2")
                  (should-not (get-text-property (1- (point)) 'read-only))
                  (typst-live-preview-edit-commit))
              (when typst-live-preview-edit-mode
                (typst-live-preview-edit-abort))))
          (with-current-buffer source
            (should (string-match-p (regexp-quote
                                     (if (string-prefix-p "A $" text)
                                         "$1 + x + y + 2$"
                                       "$\n1 +   x + 2\n$"))
                                    (buffer-string)))))))))

(ert-deftest typst-live-preview-live-box-follows-block ()
  ;; The live box goes below display math and to the right of inline
  ;; math, following edits that turn one into the other.
  (tlp-test--with-file nil "A $ x + y $ b.\n"
    (let ((typst-live-preview-mode-display-live t)
          (typst-live-preview-mode-display-type 'buffer)
          (typst-live-preview-mode-update-delay 0.05)
          (this-command 'forward-char))
      (typst-live-preview-mode 1)
      (should (tlp-test--wait
               (lambda () (cl-some (lambda (o) (overlay-get o 'display))
                                   (tlp-test--overlays)))))
      (let ((ov (car (tlp-test--overlays))))
        (run-hooks 'pre-command-hook)
        (goto-char 6)
        (run-hooks 'post-command-hook)
        (should (string-prefix-p "\n" (overlay-get ov 'after-string)))
        ;; Delete the spaces inside the dollar signs: "$x + y$".
        (run-hooks 'pre-command-hook)
        (delete-region 4 5)
        (save-excursion (goto-char 9) (delete-char 1))
        (run-hooks 'post-command-hook)
        (should (equal (tlp-test--text ov) "$x + y$"))
        (should (tlp-test--wait
                 (lambda ()
                   (let ((after (overlay-get ov 'after-string)))
                     (and after (not (string-prefix-p "\n" after)))))))
        (run-hooks 'pre-command-hook)
        (goto-char (point-max))
        (run-hooks 'post-command-hook))
      (typst-live-preview-mode -1))))

(ert-deftest typst-live-preview-retyped-dollar-restores-previews ()
  ;; Deleting a closing "$" makes the fragment swallow the next one;
  ;; retyping it brings back both previews.
  (tlp-test--with-file nil "A $a + b$ text.\n\nMore $c_1$ words.\n"
    (let ((typst-live-preview-mode-display-live nil)
          (this-command 'forward-char)
          (shown (lambda ()
                   (sort (mapcar #'tlp-test--text
                                 (cl-remove-if-not
                                  (lambda (o) (overlay-get o 'display))
                                  (tlp-test--overlays)))
                         #'string<))))
      (cl-flet ((cmd (fn) (run-hooks 'pre-command-hook) (funcall fn)
                     (run-hooks 'post-command-hook)))
        (typst-live-preview-mode 1)
        (should (tlp-test--wait
                 (lambda () (equal (funcall shown) '("$a + b$" "$c_1$")))))
        (cmd (lambda () (goto-char 9) (delete-char 1)))
        (cmd (lambda () (goto-char (point-max))))
        (tlp-test--wait (lambda () nil) 1)
        (cmd (lambda () (goto-char 9) (insert "$")))
        (cmd (lambda () (goto-char (point-max))))
        (should (tlp-test--wait
                 (lambda () (equal (funcall shown) '("$a + b$" "$c_1$")))))
        (typst-live-preview-mode -1)))))

(ert-deftest typst-live-preview-ignored-commands ()
  (let ((typst-live-preview-mode-ignored-commands '(next-line))
        (typst-live-preview-mode-ignore-scrolling t))
    (should (typst-live-preview--ignored-command-p 'next-line))
    (should (typst-live-preview--ignored-command-p 'ultra-scroll))
    (should (typst-live-preview--ignored-command-p 'pixel-scroll-precision))
    (should-not (typst-live-preview--ignored-command-p 'forward-char))
    (should-not (typst-live-preview--ignored-command-p (lambda () nil)))
    (let ((typst-live-preview-mode-ignore-scrolling nil))
      (should-not (typst-live-preview--ignored-command-p 'mwheel-scroll)))))

(ert-deftest typst-live-preview-hash-images ()
  "The cache key of a fragment changes with the images it includes."
  (let* ((dir (file-name-as-directory (make-temp-file "tlp-test-" t)))
         (default-directory dir)
         (value "#figure(image(\"figures/a.pdf\"))"))
    (unwind-protect
        (progn
          (make-directory "figures")
          (write-region "1" nil "figures/a.pdf" nil 'silent)
          (set-file-times "figures/a.pdf" '(0 1))
          (let ((key (typst-live-preview--hash "" value "bg" 11)))
            (should (equal key (typst-live-preview--hash "" value "bg" 11)))
            (set-file-times "figures/a.pdf" '(0 2))
            (should-not (equal key (typst-live-preview--hash "" value "bg" 11)))))
      (delete-directory dir t))))

(ert-deftest typst-live-preview-failed-source-face ()
  "The source of a failed preview keeps its own faces when point leaves.
The face that colored the last image must not be put on the text."
  (with-temp-buffer
    (insert "$ x $ text")
    (let ((ov (typst-live-preview--ensure-overlay 1 6)))
      (overlay-put ov 'typst-live-preview-image nil)
      (overlay-put ov 'typst-live-preview-hidden-face '(fixed-pitch default))
      (overlay-put ov 'typst-live-preview-view-text t)
      (setq typst-live-preview--marker (copy-marker 3))
      (typst-live-preview--close-previous-overlay)
      (should-not (overlay-get ov 'face))
      (should-not (overlay-get ov 'display))
      ;; With an image, the face comes back with it.
      (overlay-put ov 'typst-live-preview-image '(image :type svg :data "<svg/>"))
      (overlay-put ov 'typst-live-preview-view-text t)
      (typst-live-preview--close-previous-overlay)
      (should (equal (overlay-get ov 'face) '(fixed-pitch default)))
      (should (overlay-get ov 'display)))))

(ert-deftest typst-live-preview-block-padding ()
  "Display math and code get vertical padding, inline math none."
  (let ((file (make-temp-file "tlp-batch-" nil ".typ"))
        (typst-live-preview-block-padding "0.5em"))
    (unwind-protect
        (progn
          (typst-live-preview--write-batch
           file (list (list :string "$x$") (list :string "$ x $")
                      (list :string "#figure[x]"))
           "" 11)
          (with-temp-buffer
            (insert-file-contents file)
            (should (search-forward "#tlp-frag(1, none, auto, none, 0pt," nil t))
            (should (search-forward "#tlp-frag(2, none, auto, none, 0.5em," nil t))
            (should (search-forward "#tlp-frag(3, none, auto, none, 0.5em," nil t))))
      (delete-file file))
    ;; The padding is part of the cache key of blocks only.
    (should-not (equal (typst-live-preview--hash "" "$ x $" "bg" 11)
                       (let ((typst-live-preview-block-padding nil))
                         (typst-live-preview--hash "" "$ x $" "bg" 11))))
    (should (equal (typst-live-preview--hash "" "$x$" "bg" 11)
                   (let ((typst-live-preview-block-padding nil))
                     (typst-live-preview--hash "" "$x$" "bg" 11))))))

;;;; Front ends
;;
;; A host buffer holds Typst between "{{" and "}}".  Its Typst parser
;; is restricted to those ranges and has a tag, so the default parser
;; function does not find it: only the front-end variables do.

(defconst tlp-test--host-text
  "Prose costs $5.\n{{#let a = 1\n}}Inline {{$x^2$}} and\n{{$ a + b $}}\n"
  "Host buffer text; the Typst ranges are between \"{{\" and \"}}\".")

(defun tlp-test--host-setup ()
  "Make the current buffer a host with a restricted Typst parser.
Return the parser."
  (let ((parser (treesit-parser-create 'typst nil t 'tlp-test-host))
        ranges)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "{{\\(\\(?:.\\|\n\\)*?\\)}}" nil t)
        (push (cons (match-beginning 1) (match-end 1)) ranges)))
    (treesit-parser-set-included-ranges parser (nreverse ranges))
    (setq-local typst-live-preview-parser-function (lambda () parser))
    parser))

(defun tlp-test--host-pos (string &optional offset)
  "Return the position of STRING in the buffer, plus OFFSET."
  (save-excursion
    (goto-char (point-min))
    (+ (search-forward string) (- (length string)) (or offset 0))))

(ert-deftest typst-live-preview-frontend-fragments ()
  (skip-unless (tlp-test--grammar-p))
  (with-temp-buffer
    (insert tlp-test--host-text)
    (tlp-test--host-setup)
    ;; Only the math in the ranges is found; "$5" is prose.
    (should (equal (mapcar (lambda (n) (treesit-node-text n t))
                           (typst-live-preview-collect-fragments))
                   '("$x^2$" "$ a + b $")))
    (should-not (typst-live-preview-fragment-at (tlp-test--host-pos "$5" 1)))
    (should-not (typst-live-preview-fragment-at (tlp-test--host-pos "Inline")))
    (should (equal (treesit-node-text
                    (typst-live-preview-fragment-at (tlp-test--host-pos "x^2" 1))
                    t)
                   "$x^2$"))
    ;; Whitespace inside display math belongs to it.
    (should (equal (treesit-node-text
                    (typst-live-preview-fragment-at (tlp-test--host-pos "$ a" 1))
                    t)
                   "$ a + b $"))
    ;; The statements in the ranges form the preamble.
    (should (string-search "#let a = 1" (typst-live-preview-buffer-preamble)))))

(ert-deftest typst-live-preview-frontend-functions ()
  (skip-unless (tlp-test--grammar-p))
  (with-temp-buffer
    (insert tlp-test--host-text)
    ;; Without a parser there is nothing to preview.
    (let ((typst-live-preview-on-start nil))
      (typst-live-preview-mode 1)
      (should-not typst-live-preview-mode)
      (should-error (typst-live-preview 'buffer) :type 'user-error)
      (tlp-test--host-setup)
      (typst-live-preview-mode 1)
      (should typst-live-preview-mode)
      (typst-live-preview-mode -1))
    (setq-local typst-live-preview-section-function (lambda () (cons 3 7)))
    (should (equal (typst-live-preview--section-bounds) '(3 . 7)))
    (setq-local typst-live-preview-preamble-function (lambda () "#let b = 2"))
    (should (equal (typst-live-preview-buffer-preamble) "#let b = 2"))))

(ert-deftest typst-live-preview-frontend-render ()
  (tlp-test--with-file nil tlp-test--host-text
    (mapc #'treesit-parser-delete (treesit-parser-list))
    (text-mode)
    (tlp-test--host-setup)
    (tlp-test--render-all)
    (let ((ovs (tlp-test--overlays)))
      (should (equal (mapcar #'tlp-test--text ovs) '("$x^2$" "$ a + b $")))
      ;; "a" is defined in the preamble, so both rendered.
      (dolist (ov ovs)
        (should-not (overlay-get ov 'help-echo))
        (should (eq (car (overlay-get ov 'display)) 'image))))))

(provide 'typst-live-preview-tests)
;;; typst-live-preview-tests.el ends here
