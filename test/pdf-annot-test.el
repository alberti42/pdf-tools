;; -*- lexical-binding: t -*-

(require 'ert)
(require 'pdf-annot)

;;; The table of a buffer's annotations

(defun pdf-annot-test-from-table (&optional pages)
  "Return what `pdf-annot-getannots' gives for PAGES, without the buffer."
  (mapcar (lambda (a) (assq-delete-all 'buffer (copy-sequence a)))
          (pdf-annot-getannots pages)))

(defun pdf-annot-test-from-server (&optional pages)
  "Return what the server holds for PAGES, in `pdf-annot-getannots' order."
  (reverse (pdf-info-getannots pages)))

(defmacro pdf-annot-test-with-pdf (&rest body)
  "Run BODY in test.pdf in `pdf-view-mode'."
  (declare (indent 0) (debug t))
  `(pdf-test-with-test-pdf
     (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode))
     ,@body))

(defun pdf-annot-test-add (page y)
  "Add a highlight on PAGE at height Y, as the commands do."
  (pdf-annot-add-annotation
   'highlight (list 0.1 y 0.5 (+ y 0.05)) nil page))

(ert-deftest pdf-annot-table-matches-the-server ()
  "After adds, edits and deletes, the table holds what the server holds.

Also for a change made with the low-level functions of pdf-info, and in
the server's order, which decides which of two overlapping annotations
a click hits."
  (pdf-annot-test-with-pdf
    (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
    (let ((a (pdf-annot-test-add 1 0.1))
          (b (pdf-annot-test-add 1 0.2)))
      (pdf-annot-test-add 2 0.3)
      (pdf-annot-put a 'color "#ff0000")
      (pdf-annot-delete b)
      (pdf-info-addannot 1 '(0.1 0.4 0.5 0.45) 'highlight)
      (pdf-info-editannot (pdf-annot-get-id a) '((contents . "a note")))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
      (should (equal (pdf-annot-test-from-server 1)
                     (pdf-annot-test-from-table 1)))
      (should (equal (pdf-annot-test-from-server '(2 . 3))
                     (pdf-annot-test-from-table '(2 . 3))))
      (should (equal "a note"
                     (pdf-annot-get (pdf-annot-getannot (pdf-annot-get-id a))
                                    'contents))))))

(ert-deftest pdf-annot-table-asks-the-server-once ()
  "Reading the annotations asks the server only the first time."
  (pdf-annot-test-with-pdf
    (pdf-annot-getannots)
    (let (queried)
      (cl-letf (((symbol-function 'pdf-info-query)
                 (lambda (cmd &rest _) (push cmd queried) nil)))
        (pdf-annot-getannots)
        (pdf-annot-getannots 1)
        (dolist (a (pdf-annot-getannots))
          (pdf-annot-getannot (pdf-annot-get-id a))))
      (should-not queried))))

(ert-deftest pdf-annot-table-is-read-again-after-a-close ()
  "After the document is closed, or the server restarted, the table is
read again: the server names the annotations anew when it opens the
document."
  (pdf-annot-test-with-pdf
    (pdf-annot-test-add 1 0.1)
    (pdf-annot-getannots)
    ;; Not saved: test.pdf is the repository's.  Closing drops the
    ;; annotation, and the table must no longer list it.
    (set-buffer-modified-p nil)
    (pdf-info-close)
    (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
    ;; Without unsaved changes: with them, the restart pushes them back,
    ;; which the tests of the resync check.
    (pdf-info-quit)
    (pdf-info-process-assert-running t)
    (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))))

(ert-deftest pdf-annot-table-is-shared-with-an-indirect-buffer ()
  "An indirect buffer and its base buffer have one document, and one table."
  (pdf-annot-test-with-pdf
    (pdf-annot-getannots)
    (let ((indirect (clone-indirect-buffer nil nil)))
      (unwind-protect
          (progn
            (with-current-buffer indirect
              (pdf-annot-test-add 1 0.1))
            (should (equal (pdf-annot-test-from-server)
                           (pdf-annot-test-from-table))))
        (with-current-buffer indirect
          (set-buffer-modified-p nil))
        (kill-buffer indirect)))))

(defun pdf-annot-test-rename (supported)
  "Rename a PDF whose annotation names change when it is reopened.
SUPPORTED says whether the server can rename an open document.  Return
non-nil if the table was read again."
  (require 'dired-aux)
  (let* ((dir (make-temp-file "pdf-annot-test-" t))
         (old (expand-file-name "a.pdf" dir))
         (new (expand-file-name "b.pdf" dir))
         buffer read)
    (unwind-protect
        (cl-letf (((symbol-function 'pdf-info-rename-supported-p)
                   (lambda () supported)))
          (pdf-info-quit nil t)
          (pdf-info-process-assert-running t)
          (copy-file (expand-file-name "test.pdf") old)
          (setq buffer (find-file-noselect old))
          (with-current-buffer buffer
            (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode))
            ;; The server names an annotation by its index on the page
            ;; when it reads the page.  After the first of two is
            ;; deleted, the second keeps its name until the server opens
            ;; the file again, which gives it the index of the first.
            (let ((first (pdf-annot-test-add 1 0.1)))
              (pdf-annot-test-add 1 0.2)
              (save-buffer)
              (pdf-annot-delete first))
            (save-buffer)
            (pdf-annot-getannots)
            (dired-rename-file old new nil)
            (should (equal new (buffer-file-name)))
            (let ((orig (symbol-function 'pdf-info-getannots)))
              (cl-letf (((symbol-function 'pdf-info-getannots)
                         (lambda (&rest args)
                           (setq read t)
                           (apply orig args))))
                (pdf-annot-getannots)))
            (should (equal (pdf-annot-test-from-server)
                           (pdf-annot-test-from-table)))
            read))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil)
          (let (kill-buffer-hook) (kill-buffer))))
      (pdf-info-quit nil t)
      (delete-directory dir t))))

(ert-deftest pdf-annot-table-is-kept-after-a-rename ()
  "The server renames the open document, which keeps the names, and the
table with them."
  (should-not (pdf-annot-test-rename t)))

(ert-deftest pdf-annot-table-is-read-again-after-a-rename-by-reopening ()
  "A server without the rename command closes the document and opens the
new file, which names the annotations anew, so the table is read again.

The document is closed under the old name while the buffer already
visits the new one."
  (should (pdf-annot-test-rename nil)))

;;; The changes not saved yet

(defmacro pdf-annot-test-with-copy (&rest body)
  "Run BODY in a copy of test.pdf in `pdf-view-mode', which may be saved."
  (declare (indent 0) (debug t))
  `(let* ((dir (make-temp-file "pdf-annot-test-" t))
          (file (expand-file-name "a.pdf" dir))
          ;; The crashes of earlier tests do not count.
          (pdf-info--crash-times nil)
          (pdf-info--stopped nil)
          buffer)
     (unwind-protect
         (progn
           (pdf-info-quit nil t)
           (pdf-info-process-assert-running t)
           (copy-file (expand-file-name "test.pdf") file)
           (setq buffer (find-file-noselect file))
           (with-current-buffer buffer
             (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode))
             ,@body))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (set-buffer-modified-p nil)
           (let (kill-buffer-hook) (kill-buffer))))
       (pdf-info-quit nil t)
       (delete-directory dir t))))

(defun pdf-annot-test-unsaved ()
  "Return the unsaved changes of the table as (STATUS PAGE TYPE)."
  (mapcar (pcase-lambda (`(,status ,_number ,a))
            (list status (alist-get 'page a) (alist-get 'type a)))
          (pdf-annot--table-unsaved (pdf-annot--table (current-buffer)))))

(ert-deftest pdf-annot-unsaved-changes-are-recorded ()
  "The table records each annotation added, edited or deleted since the
last save, with the version on file of the deleted and edited ones."
  (pdf-annot-test-with-copy
    (let ((a (pdf-annot-test-add 1 0.1))
          (b (pdf-annot-test-add 2 0.2)))
      (save-buffer)
      (should-not (pdf-annot-test-unsaved))
      (pdf-annot-put a 'contents "edited")
      (pdf-annot-delete b)
      (pdf-annot-test-add 3 0.3)
      (should (equal '((edited 1 highlight) (added 3 highlight)
                       (deleted 2 highlight))
                     (pdf-annot-test-unsaved)))
      ;; The version on file of the edited one.
      (should (equal ""
                     (alist-get 'contents
                                (nth 2 (assq 'edited (pdf-annot--table-unsaved
                                                      (pdf-annot--table
                                                       (current-buffer))))))))
      (save-buffer)
      (should-not (pdf-annot-test-unsaved)))))

(ert-deftest pdf-annot-modified-flag-follows-the-table ()
  "The buffer is modified exactly when the table has unsaved changes.

Also after a change made with the functions of pdf-info directly."
  (pdf-annot-test-with-copy
    (should-not (buffer-modified-p))
    (let ((a (pdf-annot-test-add 1 0.1)))
      (should (buffer-modified-p))
      ;; Deleting the one unsaved annotation leaves nothing to save.
      (pdf-annot-delete a))
    (should-not (buffer-modified-p))
    (pdf-info-addannot 1 '(0.1 0.4 0.5 0.45) 'highlight)
    (should (buffer-modified-p))
    (save-buffer)
    (should-not (buffer-modified-p))))

;;; The edit buffer of a deleted annotation

(ert-deftest pdf-annot-delete-closes-its-edit-buffer ()
  "Deleting an annotation closes the buffer that edits its contents.

The changes not committed are discarded without asking.  Deleting
another annotation leaves the buffer open."
  (pdf-annot-test-with-pdf
    (let* ((a (pdf-annot-test-add 1 0.1))
           (b (pdf-annot-test-add 1 0.2))
           (edit (pdf-annot-edit-contents-noselect a))
           (window (display-buffer edit)))
      (with-current-buffer edit (insert "not committed"))
      (pdf-annot-delete b)
      (should (buffer-live-p edit))
      (should (eq edit (window-buffer window)))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (error "Asked"))))
        (pdf-annot-delete a))
      (should-not (buffer-live-p edit)))))

(ert-deftest pdf-annot-delete-kills-its-edit-buffer-not-shown ()
  "Deleting an annotation kills its edit buffer also when no window shows it."
  (pdf-annot-test-with-pdf
    (let* ((a (pdf-annot-test-add 1 0.1))
           (edit (pdf-annot-edit-contents-noselect a)))
      (with-current-buffer edit (insert "not committed"))
      (pdf-annot-delete a)
      (should-not (buffer-live-p edit)))))

;;; Asking about the changes in the edit buffer

(ert-deftest pdf-annot-edit-contents-asks-only-for-changed-text ()
  "Opening another annotation asks only if the text was changed.

A character typed and deleted marks the edit buffer modified, but
leaves its text equal to the contents: nothing is asked.  A real
change is asked about."
  (pdf-annot-test-with-pdf
    (let* ((a (pdf-annot-test-add 1 0.1))
           (b (pdf-annot-test-add 1 0.2))
           (edit (pdf-annot-edit-contents-noselect a))
           (asked 0))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (cl-incf asked) nil)))
        (with-current-buffer edit
          (insert "x")
          (delete-char -1)
          (should (buffer-modified-p)))
        (pdf-annot-edit-contents-noselect b)
        (should (= asked 0))
        (with-current-buffer edit
          (insert "x"))
        (pdf-annot-edit-contents-noselect a)
        (should (= asked 1))))))

;;; Closing the edit buffer

(ert-deftest pdf-annot-edit-contents-commit-kills-the-buffer ()
  "C-c C-c commits the contents and kills the edit buffer."
  (pdf-annot-test-with-pdf
    (let* ((a (pdf-annot-test-add 1 0.1))
           (edit (pdf-annot-edit-contents-noselect a)))
      (display-buffer edit)
      (with-current-buffer edit
        (insert "a note")
        (call-interactively (key-binding (kbd "C-c C-c"))))
      (should-not (buffer-live-p edit))
      (should (equal "a note"
                     (pdf-annot-get (pdf-annot-getannot (pdf-annot-get-id a))
                                    'contents))))))

;;; Saving from the edit buffer

(ert-deftest pdf-annot-edit-contents-save-saves-the-pdf ()
  "C-x C-s in the edit buffer commits the contents and saves the PDF.

The edit buffer stays open.  Without a change to the contents the PDF
is saved too."
  (pdf-annot-test-with-copy
    (let* ((a (pdf-annot-test-add 1 0.1))
           (pdf (current-buffer))
           (edit (pdf-annot-edit-contents-noselect a)))
      (with-current-buffer edit
        (insert "a note")
        (call-interactively (key-binding (kbd "C-x C-s")))
        (should-not (buffer-modified-p)))
      (should (buffer-live-p edit))
      (should-not (buffer-modified-p pdf))
      (should (equal "a note"
                     (pdf-annot-get (pdf-annot-getannot (pdf-annot-get-id a))
                                    'contents)))
      (pdf-annot-test-add 1 0.2)
      (should (buffer-modified-p pdf))
      (with-current-buffer edit
        (call-interactively (key-binding (kbd "C-x C-s"))))
      (should-not (buffer-modified-p pdf)))))

;;; The major mode of the edit buffer

(ert-deftest pdf-annot-edit-contents-uses-the-major-mode-option ()
  "The edit buffer is in `pdf-annot-edit-contents-major-mode'.

Contents that start with a dollar sign do not change the mode."
  (pdf-annot-test-with-pdf
    (let ((a (pdf-annot-test-add 1 0.1)))
      (pdf-annot-put a 'contents "$x^2$")
      (let ((pdf-annot-edit-contents-major-mode 'text-mode))
        (with-current-buffer (pdf-annot-edit-contents-noselect a)
          (should (eq major-mode 'text-mode))
          (should pdf-annot-edit-contents-minor-mode)))
      (let ((pdf-annot-edit-contents-major-mode 'org-mode))
        (with-current-buffer (pdf-annot-edit-contents-noselect a)
          (should (eq major-mode 'org-mode))
          (should pdf-annot-edit-contents-minor-mode))))))

(ert-deftest pdf-annot-edit-contents-follows-major-mode-remap ()
  "On Emacs 30.1 and later the mode goes through `major-mode-remap'."
  (skip-unless (fboundp 'major-mode-remap))
  (pdf-annot-test-with-pdf
    (let ((a (pdf-annot-test-add 1 0.1))
          (pdf-annot-edit-contents-major-mode 'latex-mode)
          (major-mode-remap-alist '((latex-mode . text-mode))))
      (with-current-buffer (pdf-annot-edit-contents-noselect a)
        (should (eq major-mode 'text-mode))))))

(ert-deftest pdf-annot-edit-contents-warns-of-an-undefined-mode ()
  "A mode that is not defined gives a warning and `org-mode'."
  (pdf-annot-test-with-pdf
    (let ((a (pdf-annot-test-add 1 0.1))
          (pdf-annot-edit-contents-major-mode 'pdf-annot-test-no-such-mode)
          warned)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (_type message &rest _) (setq warned message))))
        (with-current-buffer (pdf-annot-edit-contents-noselect a)
          (should (eq major-mode 'org-mode))))
      (should (string-match-p "pdf-annot-test-no-such-mode" warned)))))

;;; The text of the tooltip

(ert-deftest pdf-annot-print-annotation-shows-a-formula-as-text ()
  "Contents that start with a dollar sign are shown as text, not as an image."
  (pdf-annot-test-with-pdf
    (let ((a (pdf-annot-test-add 1 0.1)))
      (pdf-annot-put a 'contents "$x^2$")
      (let ((text (pdf-annot-print-annotation
                   (pdf-annot-getannot (pdf-annot-get-id a)))))
        (should (string-suffix-p "\n$x^2$" text))
        (should-not (get-text-property (1- (length text)) 'display text))))))

;;; The child frame of an annotation

(ert-deftest pdf-annot-preview-header-default-joins-author-and-time ()
  "The default header is the author and time of the last change.

The subject is not shown.  A missing author is left out; a missing
time shows as \"No date\"."
  (let ((a `((type . text) (subject . "Hervorheben") (label . "Andrea")
             (modified . ,(encode-time 0 40 12 21 12 2026)))))
    (should (equal (format "Andrea; %s"
                           (current-time-string (alist-get 'modified a)))
                   (pdf-annot-preview-header-default a)))
    (setf (alist-get 'label a) nil)
    (should (equal (current-time-string (alist-get 'modified a))
                   (pdf-annot-preview-header-default a)))
    (setf (alist-get 'modified a) nil)
    (should (equal "No date" (pdf-annot-preview-header-default a)))))

;; A highlight that starts in the middle of line 1, covers line 2 and
;; ends halfway through line 3, with lines 20 pixels tall and gaps of
;; 4.
(ert-deftest pdf-annot-hotspot-strips-fill-the-gaps-between-lines ()
  "A strip fills the gap between two lines, over their overlap."
  (should (equal '((300 20 900 24) (100 44 400 48))
                 (pdf-annot--hotspot-strips
                  '((300 0 900 20) (100 24 900 44) (100 48 400 68))))))

(ert-deftest pdf-annot-hotspot-strips-only-between-close-lines ()
  "No strip between rectangles apart, side by side, or touching."
  ;; A gap taller than a line, e.g. the end of a column and the start
  ;; of the next.
  (should-not (pdf-annot--hotspot-strips '((100 0 400 20) (100 60 400 80))))
  ;; Side by side, no horizontal overlap.
  (should-not (pdf-annot--hotspot-strips '((100 0 400 20) (500 24 900 44))))
  ;; Touching or overlapping lines need no strip.
  (should-not (pdf-annot--hotspot-strips '((100 0 400 20) (100 20 400 40))))
  (should-not (pdf-annot--hotspot-strips '((100 0 400 20)))))

(ert-deftest pdf-annot-preview-hotspot-carries-the-annotation ()
  "The help text of a hotspot carries its annotation."
  (pdf-annot-test-with-pdf
    (let* ((a (pdf-annot-test-add 1 0.1))
           (help (plist-get (nth 2 (car (pdf-annot-create-hotspots
                                         a '(100 . 100))))
                            'help-echo)))
      (should (equal (pdf-annot-get-id a)
                     (pdf-annot-get-id (get-text-property 0 'pdf-annot help)))))))

(ert-deftest pdf-annot-preview-buffer-holds-the-contents ()
  "The buffer holds the contents in the major mode of the edit buffer.

The header goes in the header line, not in the text.  Contents
without text show the header as the text, and no header line."
  (unwind-protect
      (let ((pdf-annot-edit-contents-major-mode 'text-mode)
            (pdf-annot-preview-header-function (lambda (_a) "100% header")))
        (with-current-buffer (pdf-annot-preview--buffer
                              '((contents . "* a heading\n\n")))
          (should (equal "* a heading" (buffer-string)))
          (should (eq major-mode 'text-mode))
          (should buffer-read-only)
          ;; A space aligned to the text area, then the header.
          (should (equal '(space :align-to 0)
                         (get-text-property 0 'display
                                            (car header-line-format))))
          (should (equal "100%% header" (substring-no-properties
                                          (cadr header-line-format)))))
        (with-current-buffer (pdf-annot-preview--buffer
                              '((contents . "")))
          (should (equal "100% header" (buffer-string)))
          (should-not header-line-format)))
    (kill-buffer pdf-annot-preview--buffer-name)))

(ert-deftest pdf-annot-preview-buffer-mode-hook-runs-after-the-major-mode ()
  "The hook of the preview's minor mode runs after the major mode.
It runs again only when the major mode changes."
  (let ((pdf-annot-edit-contents-major-mode 'text-mode)
        (pdf-annot-preview-header-function #'ignore)
        (calls nil))
    (unwind-protect
        (let ((pdf-annot-preview-buffer-mode-hook
               (list (lambda ()
                       (when pdf-annot-preview-buffer-mode
                         (push major-mode calls))))))
          (pdf-annot-preview--buffer '((contents . "one")))
          (pdf-annot-preview--buffer '((contents . "two")))
          (should (equal '(text-mode) calls))
          (with-current-buffer pdf-annot-preview--buffer-name
            (should pdf-annot-preview-buffer-mode))
          (let ((pdf-annot-edit-contents-major-mode 'emacs-lisp-mode))
            (pdf-annot-preview--buffer '((contents . "three"))))
          (should (equal '(emacs-lisp-mode text-mode) calls)))
      (kill-buffer pdf-annot-preview--buffer-name))))

(ert-deftest pdf-annot-preview-major-mode-starts-at-the-beginning ()
  "The major mode of the preview is turned on with point at the start.
A mode that shows the source of the markup at point, e.g. with
`markdown-ts-appear-mode', would show that of the end otherwise."
  (let ((pdf-annot-edit-contents-major-mode 'text-mode)
        (pdf-annot-preview-header-function #'ignore)
        (point nil))
    (unwind-protect
        (let ((text-mode-hook (list (lambda () (setq point (point))))))
          (pdf-annot-preview--buffer '((contents . "one\ntwo")))
          (should (equal 1 point)))
      (kill-buffer pdf-annot-preview--buffer-name))))

(ert-deftest pdf-annot-preview-buffer-wraps-whatever-the-hook-does ()
  "The preview wraps at words and has no margins, whatever its hook does.
E.g. turning off `visual-line-mode' restores the truncation of the
major mode, and a mode can set margins."
  (let ((pdf-annot-edit-contents-major-mode 'text-mode)
        (pdf-annot-preview-header-function #'ignore))
    (unwind-protect
        (let ((pdf-annot-preview-buffer-mode-hook
               (list (lambda () (setq truncate-lines t word-wrap nil
                                      left-margin-width 1
                                      right-margin-width 2)))))
          (with-current-buffer (pdf-annot-preview--buffer
                                '((contents . "one")))
            (should-not truncate-lines)
            (should word-wrap)
            (should (= 0 left-margin-width))
            (should (= 0 right-margin-width))))
      (kill-buffer pdf-annot-preview--buffer-name))))

(ert-deftest pdf-annot-preview-padding-reads-pixels-and-fractions ()
  "An integer counts pixels; a float is a fraction of a column.
A number is the padding of both sides; a pair is (LEFT . RIGHT)."
  (cl-letf (((symbol-function 'frame-char-width) (lambda (&rest _) 8)))
    (let ((pdf-annot-preview-padding 0.5))
      (should (equal '(4 . 4) (pdf-annot-preview--padding nil))))
    (let ((pdf-annot-preview-padding 3))
      (should (equal '(3 . 3) (pdf-annot-preview--padding nil))))
    (let ((pdf-annot-preview-padding '(0.25 . 0)))
      (should (equal '(2 . 0) (pdf-annot-preview--padding nil))))))

(ert-deftest pdf-annot-preview-has-the-colors-of-a-buffer ()
  "The preview sets no colors of its own; its border is an option.
The frame takes its colors from the face `default', as a normal
frame does."
  (let* ((pdf-annot-preview-border-width 3)
         (parameters (pdf-annot-preview--parameters (selected-frame))))
    (should-not (assq 'background-color parameters))
    (should-not (assq 'foreground-color parameters))
    (should (equal 3 (alist-get 'child-frame-border-width parameters)))
    (should (equal 3 (alist-get 'internal-border-width parameters)))))

(ert-deftest pdf-annot-preview-waits-its-own-delay ()
  "The preview opens after `pdf-annot-preview-delay'.

`tooltip-delay' plays no part.  A preview of another annotation
closes at once.  A preview of the same annotation stays open where
it is: no timer shows it again."
  (let ((pdf-annot-preview-delay 2.5)
        (tooltip-delay 9)
        (tooltip-short-delay 9)
        (pdf-annot-preview--timer nil)
        (pdf-annot-preview--annotation '((id . annot-1-0)))
        delays hidden visible)
    (cl-letf (((symbol-function 'run-with-timer)
               (lambda (secs &rest _) (push secs delays) nil))
              ((symbol-function 'pdf-annot-preview--visible-p)
               (lambda () visible))
              ((symbol-function 'pdf-annot-preview-hide)
               (lambda () (setq hidden t))))
      (pdf-annot-preview--schedule '((id . annot-1-1)) (selected-frame))
      (setq visible t)
      (setq hidden nil)
      (pdf-annot-preview--schedule '((id . annot-1-0)) (selected-frame))
      (should-not hidden)
      (should (equal '(2.5) delays))
      (pdf-annot-preview--schedule '((id . annot-1-1)) (selected-frame))
      (should hidden))
    (should (equal '(2.5 2.5) delays))))

(ert-deftest pdf-annot-preview-parameters-override-the-defaults ()
  "The child frame sets the parameters of `default-frame-alist' that size it.

With (fullscreen . fullboth) in `default-frame-alist', the child
frame was as large as its parent."
  (let ((parameters (pdf-annot-preview--parameters (selected-frame))))
    (should (eq (selected-frame) (alist-get 'parent-frame parameters)))
    (dolist (default '((fullscreen . fullboth)
                       (right-divider-width . 6)
                       (bottom-divider-width . 6)))
      (should (assq (car default) parameters))
      (should-not (equal default (assq (car default) parameters))))))

(ert-deftest pdf-annot-preview-pixels-reads-frame-sizes ()
  "Sizes are columns or lines, a fraction of the parent, or pixels."
  (cl-letf (((symbol-function 'frame-char-width) (lambda (&rest _) 7))
            ((symbol-function 'frame-char-height) (lambda (&rest _) 15))
            ((symbol-function 'frame-native-width) (lambda (&rest _) 1000))
            ((symbol-function 'frame-native-height) (lambda (&rest _) 800)))
    (should (= 560 (pdf-annot-preview--pixels 80 nil nil t)))
    (should (= 150 (pdf-annot-preview--pixels 10 nil nil nil)))
    (should (= 400 (pdf-annot-preview--pixels 0.4 nil nil t)))
    (should (= 800 (pdf-annot-preview--pixels 1.0 nil nil nil)))
    (should (= 600 (pdf-annot-preview--pixels '(text-pixels . 600)
                                                  nil nil t)))))

(ert-deftest pdf-annot-preview-rooms-are-outside-the-box ()
  "The room on each side of a box excludes the box and the gap."
  ;; A frame of 1000 x 800 pixels, a gap of 8.
  (let ((rooms (pdf-annot-preview--rooms 1000 800 '(300 400 500 600) 8)))
    (should (= 192 (alist-get 'below rooms)))
    (should (= 392 (alist-get 'above rooms)))
    (should (= 492 (alist-get 'right rooms)))
    (should (= 292 (alist-get 'left rooms)))))

;; A highlight from the middle of line 1 to the middle of line 2,
;; lines 40 pixels tall, in a frame 2000 pixels wide; columns of 8,
;; lines of 16, a gap of 8.
(ert-deftest pdf-annot-preview-box-holds-the-lines-under-the-preview ()
  "Below or above, the box holds only the lines the preview lies under.

Beside, it holds all of them."
  (let ((rects '((500 0 900 40) (10 44 575 84))))
    ;; The pointer on line 1, right of the end of line 2: the preview
    ;; lies under line 1 only.
    (should (equal '(2 -8 908 48)
                   (pdf-annot-preview--box rects 1100 2000 800 20 8 16 8)))
    ;; The pointer on line 2: the preview lies under both lines.
    (should (equal '(2 -8 908 92)
                   (pdf-annot-preview--box rects 400 2000 300 64 8 16 8)))
    ;; Under no line: a line from the pointer.
    (should (equal '(2 48 583 80)
                   (pdf-annot-preview--box (cdr rects) 300 2000
                                           570 64 8 16 8)))))

(ert-deftest pdf-annot-preview-side-prefers-below-then-above-then-beside ()
  "Below if the preview fits, then above, then the wider side."
  (let ((rooms '((below . 200) (above . 300) (right . 100) (left . 400))))
    (should (eq 'below (pdf-annot-preview--side rooms 150 160)))
    (should (eq 'above (pdf-annot-preview--side rooms 250 160)))
    (should (eq 'left (pdf-annot-preview--side rooms 350 160)))
    ;; No side wide enough.
    (should-not (pdf-annot-preview--side rooms 350 500))))

(ert-deftest pdf-annot-preview-position-keeps-out-of-the-box ()
  "The preview is on one side of a box, moved to fit the frame.

It keeps a gap from the edges of the frame, and does not overlap
the box."
  ;; A frame of 1000 x 800 pixels, columns of 8, a gap of 8, and a
  ;; box from 300, 400 to 500, 600 around the pointer at 350, 450.
  (let ((box '(300 400 500 600)))
    (cl-flet ((pos (width height side)
                (pdf-annot-preview--position width height 1000 800
                                             350 450 8 box 8 side))
              (overlaps (position width height)
                (and (< (car position) (nth 2 box))
                     (< (nth 0 box) (+ (car position) width))
                     (< (cdr position) (nth 3 box))
                     (< (nth 1 box) (+ (cdr position) height)))))
      ;; Below the box, a column right of the pointer.
      (should (equal '(358 . 600) (pos 300 150 'below)))
      ;; Too wide for the right of the pointer: moved left.
      (should (equal '(292 . 600) (pos 700 150 'below)))
      ;; Above the box.
      (should (equal '(358 . 100) (pos 300 300 'above)))
      ;; Right of the box, its top at the pointer.
      (should (equal '(500 . 450) (pos 300 300 'right)))
      ;; Left of the box, as tall as the frame allows: moved up.
      (should (equal '(20 . 8) (pos 280 784 'left)))
      (dolist (case '((300 150 below) (300 300 above)
                      (300 300 right) (280 784 left)))
        (should-not (overlaps (apply #'pos case)
                              (nth 0 case) (nth 1 case)))))))

(ert-deftest pdf-annot-preview-show-help-takes-annotations-only ()
  "The help of an annotation schedules the frame; other help goes on.

Turning the mode off puts the previous `show-help-function' back."
  (let ((show-help-function #'ignore)
        (passed 'none)
        scheduled)
    (unwind-protect
        (cl-letf (((symbol-function 'pdf-annot-preview--schedule)
                   (lambda (a _frame) (setq scheduled a)))
                  ((symbol-function 'pdf-annot-preview--possible-p)
                   (lambda (_frame) t))
                  ((symbol-function 'mouse-pixel-position)
                   (lambda () (cons (selected-frame) (cons 10 10)))))
          (setq show-help-function (lambda (help) (setq passed help)))
          (pdf-annot-preview-mode 1)
          (should (eq show-help-function #'pdf-annot-preview--show-help))
          (funcall show-help-function
                   (propertize "Note\ntext" 'pdf-annot '((id . a1))))
          (should (equal '((id . a1)) scheduled))
          (should (eq passed 'none))
          (funcall show-help-function "a button")
          (should (equal "a button" passed))
          (funcall show-help-function nil)
          (should-not passed))
      (pdf-annot-preview-mode -1))
    (should-not (eq show-help-function #'pdf-annot-preview--show-help))
    (funcall show-help-function "again")
    (should (equal "again" passed))))

(ert-deftest pdf-annot-first-change-is-recorded-against-the-file ()
  "The table is read before the first change, so that change counts.

Here the first change edits an annotation the file has: without the
table read before it, the edited version would pass for the saved one."
  (pdf-annot-test-with-copy
    (let ((id (alist-get 'id (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15)
                                                'highlight))))
      (save-buffer)
      ;; A new table, as after a reopen, not read yet.
      (setq pdf-annot--table nil)
      (pdf-info-editannot id '((contents . "edited")))
      (should (equal '((edited 1 highlight)) (pdf-annot-test-unsaved)))
      (should (buffer-modified-p)))))

(ert-deftest pdf-annot-modified-flag-kept-by-a-table-read-late ()
  "A table read while the buffer had unsaved changes cannot know them, so
it never marks the buffer unmodified before a save."
  (pdf-annot-test-with-copy
    (let ((pdf-info-annotation-change-functions nil)
          (pdf-info-before-annotation-change-functions nil))
      ;; A change the table did not see, e.g. before pdf-annot was loaded.
      (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
      (set-buffer-modified-p t))
    (setq pdf-annot--table nil)
    (pdf-annot-delete (pdf-annot-test-add 1 0.2))
    (should (buffer-modified-p))))

(ert-deftest pdf-annot-asynchronous-change-is-recorded ()
  "A change asked for asynchronously is made synchronously and recorded.
The caller gets the answer, as for an asynchronous request."
  (pdf-annot-test-with-copy
    (let (got)
      (let ((pdf-info-asynchronous (lambda (status result)
                                     (setq got (list status result)))))
        (should-not (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)))
      (should (null (car got)))
      (should (eq 'highlight (alist-get 'type (cadr got))))
      (should (equal '((added 1 highlight)) (pdf-annot-test-unsaved)))
      (should (buffer-modified-p)))))

(ert-deftest pdf-annot-first-change-loads-the-table ()
  "In a fresh Emacs, the first change of an annotation is recorded.
Nothing but `pdf-view-mode' loads pdf-annot there: it does to look for
an automatic save of the annotations, and pdf-info would load it at the
first change."
  (let* ((dir (make-temp-file "pdf-annot-test-" t))
         (file (expand-file-name "a.pdf" dir))
         (emacs (expand-file-name invocation-name invocation-directory))
         (form
          `(progn
             (setq load-path ',load-path
                   pdf-info-epdfinfo-program ,pdf-info-epdfinfo-program)
             ;; pdf-tools loads pdf-view, not pdf-annot.
             (require 'pdf-tools)
             (let ((buffer (find-file-noselect ,file)))
               (with-current-buffer buffer
                 (pdf-view-mode)
                 (princ (format "loaded-before:%s\n" (featurep 'pdf-annot)))
                 (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
                 (princ (format "loaded-after:%s\n" (featurep 'pdf-annot)))
                 (princ (format "unsaved:%S\n"
                                (mapcar #'car (pdf-annot--table-unsaved
                                               (pdf-annot--table buffer)))))
                 (set-buffer-modified-p nil)
                 (pdf-info-quit nil t))))))
    (unwind-protect
        (progn
          (copy-file (expand-file-name "test.pdf") file)
          (let ((output (with-temp-buffer
                          (call-process emacs nil t nil "-Q" "--batch"
                                        "--eval" (prin1-to-string form))
                          (buffer-string))))
            (should (string-match-p "loaded-after:t" output))
            (should (string-match-p "unsaved:(added)" output))))
      (delete-directory dir t))))

(ert-deftest pdf-annot-table-that-lost-track-warns ()
  "A table that does not know the annotation changed is a bug: Emacs
warns, asks for a report, and keeps the buffer modified."
  (pdf-annot-test-with-copy
    (let ((a (pdf-annot-test-add 1 0.1))
          (warning-minimum-log-level :debug))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (save-buffer)
      ;; Lose track of it.
      (remhash (pdf-annot-get-id a)
               (pdf-annot--table-numbers (pdf-annot--table (current-buffer))))
      (pdf-info-editannot (pdf-annot-get-id a) '((contents . "x")))
      (should (buffer-modified-p))
      (should (string-match-p
               "alberti42/pdf-tools/issues"
               (with-current-buffer "*Warnings*" (buffer-string))))
      ;; The table read again cannot tell the edit from the file, so it
      ;; keeps the buffer modified.
      (pdf-annot-delete (pdf-annot-test-add 2 0.2))
      (should (buffer-modified-p)))))

;;; The resync after the server died

(defun pdf-annot-test-crash ()
  "Kill the server, and let its sentinel and the recovery run."
  (signal-process (pdf-info-process) 'SIGKILL)
  (dotimes (_ 20)
    (accept-process-output nil 0.05)))

(defun pdf-annot-test-saved-file (file)
  "Return the annotations FILE has on disk, as (PAGE TYPE CONTENTS)."
  (let ((copy (make-temp-file "pdf-annot-test-" nil ".pdf")))
    (unwind-protect
        (progn
          (copy-file file copy t)
          (prog1 (sort (mapcar (lambda (a)
                                 (list (alist-get 'page a) (alist-get 'type a)
                                       (alist-get 'contents a)))
                               (pdf-info-getannots nil copy))
                       (lambda (x y) (string< (format "%S" x) (format "%S" y))))
            (pdf-info-close copy)))
      (delete-file copy))))

(defun pdf-annot-test-make-changes ()
  "Edit, delete and add an annotation after a save; return what the
file should hold once saved again."
  (let ((a (pdf-annot-test-add 1 0.1)))
    (save-buffer)
    (pdf-annot-put a 'contents "edited")
    ;; One of test.pdf's own annotations.
    (pdf-annot-delete (cl-find 'squiggly (pdf-annot-getannots 2)
                               :key #'pdf-annot-get-type))
    (pdf-annot-test-add 3 0.3)
    (sort (mapcar (lambda (a)
                    (list (alist-get 'page a) (alist-get 'type a)
                          (alist-get 'contents a)))
                  (pdf-info-getannots))
          (lambda (x y) (string< (format "%S" x) (format "%S" y))))))

(ert-deftest pdf-annot-resync-restores-the-changes-after-a-crash ()
  "After the server dies, the changes not saved are pushed to the new one.
The buffer stays modified, and the next save writes them."
  (pdf-annot-test-with-copy
    (let* ((pdf-info-restart-process t)
           (warning-minimum-log-level :debug)
           (expected (pdf-annot-test-make-changes))
           (unsaved (pdf-annot-test-unsaved)))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (pdf-annot-test-crash)
      (should (pdf-info-running-p))
      (should (buffer-modified-p))
      (should (equal unsaved (pdf-annot-test-unsaved)))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
      (should (string-match-p "restored"
                              (with-current-buffer "*Warnings*" (buffer-string))))
      (save-buffer)
      (should (equal expected (pdf-annot-test-saved-file (buffer-file-name)))))))

(ert-deftest pdf-annot-resync-pairs-alike-annotations ()
  "Two annotations alike are paired in page order: deleting one of them
before the crash deletes one after it."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t))
      (pdf-annot-test-add 1 0.1)
      (pdf-annot-test-add 1 0.1)
      (save-buffer)
      (pdf-annot-delete (car (pdf-annot-getannots 1)))
      (pdf-annot-test-crash)
      (should (= 1 (length (pdf-info-getannots 1))))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table))))))

(ert-deftest pdf-annot-resync-restarts-without-asking ()
  "After a crash, the server starts again without asking, whatever
`pdf-info-restart-process' says, and gets the changes."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process nil)
          (unsaved (progn (pdf-annot-test-make-changes)
                          (pdf-annot-test-unsaved))))
      (pdf-annot-test-crash)
      (should (pdf-info-running-p))
      (should (equal unsaved (pdf-annot-test-unsaved)))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table))))))

(defun pdf-annot-test-bytes (file)
  "Return the bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(ert-deftest pdf-annot-resync-stops-after-the-crash-limit ()
  "After `pdf-info--crash-limit' crashes, the server is not started
again, by a save or any other request, until M-x pdf-info-restart-server.
The changes stay in Emacs, and are written to an .eld file, shown."
  (pdf-annot-test-with-copy
    (let* ((warning-minimum-log-level :debug)
           ;; Else a request would start the server: only the stop keeps
           ;; it down.
           (pdf-info-restart-process t)
           (file (buffer-file-name))
           (expected (pdf-annot-test-make-changes))
           (on-disk (pdf-annot-test-bytes file))
           (eld (concat file ".unsaved-annotations.eld")))
      (pdf-annot-test-crash)
      (pdf-annot-test-crash)
      (should (pdf-info-running-p))
      (should-not (file-exists-p eld))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (pdf-annot-test-crash)
      (should-not (pdf-info-running-p))
      (should (buffer-modified-p))
      (should (string-match-p (regexp-quote eld)
                              (with-current-buffer "*Warnings*" (buffer-string))))
      ;; The file is written and shown.
      (should (file-exists-p eld))
      (should (find-buffer-visiting eld))
      ;; No request starts the server, not a save either, which leaves
      ;; the file as it was.
      (should-error (pdf-info-number-of-pages))
      (should-error (save-buffer))
      (should-not (pdf-info-running-p))
      (should (equal on-disk (pdf-annot-test-bytes file)))
      (pdf-info-restart-server)
      (dotimes (_ 10) (accept-process-output nil 0.05))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
      (save-buffer)
      (should (equal expected (pdf-annot-test-saved-file file)))
      (kill-buffer (find-buffer-visiting eld)))))

(ert-deftest pdf-annot-unsaved-changes-written-and-applied ()
  "The unsaved changes written to a file put back the same changes."
  (pdf-annot-test-with-copy
    (let* ((expected (pdf-annot-test-make-changes))
           (unsaved (pdf-annot-test-unsaved))
           (eld (make-temp-file "pdf-annot-test-" nil ".eld")))
      (unwind-protect
          (progn
            (pdf-annot-write-unsaved eld)
            (revert-buffer t t)
            (should-not (pdf-annot-test-unsaved))
            (should-not (pdf-annot-apply-unsaved eld))
            (should (equal unsaved (pdf-annot-test-unsaved)))
            (should (buffer-modified-p))
            (save-buffer)
            (should (equal expected (pdf-annot-test-saved-file (buffer-file-name)))))
        (delete-file eld)))))

(ert-deftest pdf-annot-unsaved-file-has-a-format-version ()
  "A file of a format newer than this pdf-tools reads is refused."
  (pdf-annot-test-with-copy
    (let ((eld (make-temp-file "pdf-annot-test-" nil ".eld")))
      (unwind-protect
          (progn
            (pdf-annot-test-make-changes)
            (pdf-annot-write-unsaved eld)
            (with-temp-buffer
              (insert-file-contents eld)
              (should (search-forward ":pdf-tools-unsaved-annotations 1"
                                      nil t)))
            (with-temp-file eld
              (insert "(:pdf-tools-unsaved-annotations 99 :file \"x\" :changes nil)"))
            (should-error (pdf-annot-apply-unsaved eld) :type 'user-error))
        (delete-file eld)))))

(ert-deftest pdf-annot-resync-before-a-save ()
  "A save right after M-x pdf-info-restart-server, before the timer
that pushes the changes ran, pushes them first."
  (pdf-annot-test-with-copy
    (let ((expected (let ((pdf-info--crash-limit '(1 . 60)))
                      (prog1 (pdf-annot-test-make-changes)
                        (pdf-annot-test-crash)))))
      (when (find-buffer-visiting (concat (buffer-file-name)
                                          ".unsaved-annotations.eld"))
        (kill-buffer (find-buffer-visiting
                      (concat (buffer-file-name) ".unsaved-annotations.eld"))))
      (pdf-info-restart-server)
      (save-buffer)
      (should (equal expected (pdf-annot-test-saved-file (buffer-file-name)))))))

(ert-deftest pdf-annot-resync-runs-once-per-crash ()
  "The changes are pushed once, when the buffer reads its annotations
after a crash before the recovery after it runs."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (expected (pdf-annot-test-make-changes))
          (unsaved (pdf-annot-test-unsaved))
          (process (pdf-info-process)))
      (signal-process process 'SIGKILL)
      ;; Its sentinel runs, but not the timer of the recovery.
      (while (process-live-p process)
        (accept-process-output process 0.01 nil 1))
      (pdf-annot-getannots)
      (dotimes (_ 20)
        (accept-process-output nil 0.05))
      (should (equal unsaved (pdf-annot-test-unsaved)))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
      (save-buffer)
      (should (equal expected (pdf-annot-test-saved-file (buffer-file-name)))))))

(defun pdf-annot-test-other-program-writes (file)
  "Write FILE as another program would: FILE with a text note added on
page 5, and without the file attachment test.pdf has on page 4."
  (let ((other (make-temp-file "pdf-annot-test-" nil ".pdf")))
    (unwind-protect
        (progn
          (copy-file file other t)
          (pdf-info-addannot 5 '(0.5 0.5 0.55 0.55) 'text nil other)
          (pdf-info-delannot (alist-get 'id (car (pdf-info-getannots 4 other)))
                             other)
          (copy-file (pdf-info-save other) file t)
          (pdf-info-close other)
          (set-file-times file (time-add nil 10)))
      (delete-file other))))

(ert-deftest pdf-annot-resync-onto-a-file-changed-on-disk ()
  "If another program wrote the file, Emacs asks.  Yes puts the changes
on that version, keeping what the other program did."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (warning-minimum-log-level :debug)
          asked)
      (pdf-annot-test-make-changes)
      (let ((unsaved (pdf-annot-test-unsaved)))
        (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
        (pdf-annot-test-other-program-writes (buffer-file-name))
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (prompt _choices) (setq asked prompt) '(?p)))
                  ((symbol-function 'ask-user-about-supersession-threat)
                   #'ignore))
          (pdf-annot-test-crash))
        (should (string-match-p "changed on disk" asked))
        (should (equal unsaved (pdf-annot-test-unsaved)))
        (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
        ;; The other program's note is there, its attachment gone, and
        ;; no bug is reported.
        (should (cl-find 'text (pdf-info-getannots 5) :key (lambda (a) (alist-get 'type a))))
        (should-not (pdf-info-getannots 4))
        (should-not (string-match-p "issues"
                                    (with-current-buffer "*Warnings*"
                                      (buffer-string))))))))

(ert-deftest pdf-annot-resync-asks-once-while-timers-run ()
  "While Emacs asks about the file changed on disk, timers run; none of
them pushes the changes a second time, or asks again."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (asked 0))
      (pdf-annot-test-make-changes)
      (let ((unsaved (pdf-annot-test-unsaved)))
        (pdf-annot-test-other-program-writes (buffer-file-name))
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (&rest _)
                     (cl-incf asked)
                     ;; As while the user reads the question.
                     (dotimes (_ 10)
                       (accept-process-output nil 0.05))
                     '(?p)))
                  ((symbol-function 'ask-user-about-supersession-threat)
                   #'ignore))
          (pdf-annot-test-crash))
        (should (= 1 asked))
        (should (equal unsaved (pdf-annot-test-unsaved)))
        (should (equal (pdf-annot-test-from-server)
                       (pdf-annot-test-from-table)))))))

(ert-deftest pdf-annot-resync-drops-to-a-file-on-a-file-changed-on-disk ()
  "Dropping the changes shows the other program's version, and writes the
changes to an .eld file, which opens.  Applying it puts them back."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (eld (concat (buffer-file-name) ".unsaved-annotations.eld"))
          unsaved)
      (pdf-annot-test-make-changes)
      (setq unsaved (pdf-annot-test-unsaved))
      (pdf-annot-test-other-program-writes (buffer-file-name))
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (&rest _) '(?d)))
                ((symbol-function 'ask-user-about-supersession-threat)
                 #'ignore))
        (pdf-annot-test-crash))
      (should-not (buffer-modified-p))
      (should-not (pdf-annot-test-unsaved))
      (should (equal (pdf-annot-test-saved-file (buffer-file-name))
                     (sort (mapcar (lambda (a)
                                     (list (alist-get 'page a) (alist-get 'type a)
                                           (alist-get 'contents a)))
                                   (pdf-info-getannots))
                           (lambda (x y) (string< (format "%S" x)
                                                  (format "%S" y))))))
      (should (find-buffer-visiting eld))
      (kill-buffer (find-buffer-visiting eld))
      (should-not (pdf-annot-apply-unsaved eld))
      (should (equal unsaved (pdf-annot-test-unsaved))))))

(ert-deftest pdf-annot-resync-unmatched-annotation-is-a-bug ()
  "An annotation of the file that matches nothing after the reopen,
though no other program wrote the file, is a bug: Emacs warns and adds
it again, and the buffer stays modified."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (warning-minimum-log-level :debug))
      (let ((a (pdf-annot-test-add 1 0.1)))
        (save-buffer)
        (pdf-annot-test-add 3 0.3)
        ;; Make the version on file the table keeps for A differ from the file.
        (let* ((table (pdf-annot--table (current-buffer)))
               (number (gethash (pdf-annot-get-id a)
                                (pdf-annot--table-numbers table))))
          (setf (alist-get 'contents (gethash number (pdf-annot--table-saved table)))
                "not in the file")
          (setf (alist-get 'contents (gethash number (pdf-annot--table-annotations table)))
                "not in the file")))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (pdf-annot-test-crash)
      (should (buffer-modified-p))
      (should (string-match-p "alberti42/pdf-tools/issues"
                              (with-current-buffer "*Warnings*" (buffer-string))))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table))))))

(ert-deftest pdf-annot-resync-keeps-an-edit-another-program-removed ()
  "An edited annotation that another program removed from the file is
added again with the edit, and no bug is reported."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (warning-minimum-log-level :debug)
          (file (buffer-file-name)))
      (let ((a (pdf-annot-test-add 1 0.1)))
        (save-buffer)
        (pdf-annot-put a 'contents "edited"))
      ;; The other program removes it.
      (let ((other (make-temp-file "pdf-annot-test-" nil ".pdf")))
        (copy-file file other t)
        (pdf-info-delannot (alist-get 'id (car (pdf-info-getannots 1 other)))
                           other)
        (copy-file (pdf-info-save other) file t)
        (pdf-info-close other)
        (delete-file other)
        (set-file-times file (time-add nil 10)))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (&rest _) '(?p)))
                ((symbol-function 'ask-user-about-supersession-threat)
                 #'ignore))
        (pdf-annot-test-crash))
      (should (equal '((added 1 highlight)) (pdf-annot-test-unsaved)))
      (should (equal "edited"
                     (alist-get 'contents (car (pdf-info-getannots 1)))))
      (should-not (string-match-p "issues"
                                  (with-current-buffer "*Warnings*"
                                    (buffer-string)))))))

;; The table adds an annotation again after a crash and on a recovery.
(ert-deftest pdf-annot-table-adds-again-at-the-same-place ()
  "An annotation added again by the table keeps its markup edges, also
where they do not follow the text: selecting the text in them again
gave other edges, a line higher or lower."
  (pdf-annot-test-with-copy
    (let* ((size (pdf-info-pagesize 1))
           ;; Whole points, which the server keeps as they are, across
           ;; the lines of text.
           (markup-edges
            (mapcar (lambda (e)
                      (list (/ (nth 0 e) (float (car size)))
                            (/ (nth 1 e) (float (cdr size)))
                            (/ (nth 2 e) (float (car size)))
                            (/ (nth 3 e) (float (cdr size)))))
                    '((100 103 300 117) (100 117 200 131))))
           (again (pdf-annot--table-push-add
                   `((page . 1) (type . highlight)
                     (markup-edges . ,markup-edges)))))
      (should (cl-every (lambda (given read)
                          (cl-every (lambda (x y) (< (abs (- x y)) 1e-5))
                                    given read))
                        markup-edges
                        (alist-get 'markup-edges again))))))

;;; Auto-save

;; Emacs 28 added this variable.  Declared here, a `let' of it reaches
;; pdf-annot also in Emacs 27, where nothing else declares it.
(defvar kill-buffer-delete-auto-save-files)

(defun pdf-annot-test-auto-save-file ()
  "Return the auto-save file of the current buffer's annotations."
  (expand-file-name (concat "#" (file-name-nondirectory (buffer-file-name))
                            ".annotations.eld#")
                    (file-name-directory (buffer-file-name))))

(ert-deftest pdf-annot-auto-save-after-each-change ()
  "Each change writes the unsaved changes to #FILE.pdf.annotations.eld#;
a save deletes it, and so does undoing the only change."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t)
          (file (pdf-annot-test-auto-save-file)))
      (should (equal file (pdf-annot--auto-save-file-name)))
      (let ((a (pdf-annot-test-add 1 0.1)))
        (should (file-exists-p file))
        (with-temp-buffer
          (insert-file-contents file)
          (should (search-forward "written by the automatic save" nil t)))
        (pdf-annot-delete a))
      (should-not (file-exists-p file))
      (pdf-annot-test-add 1 0.2)
      (should (file-exists-p file))
      (save-buffer)
      (should-not (file-exists-p file)))))

(ert-deftest pdf-annot-auto-save-follows-auto-save-default ()
  "With `auto-save-default' nil, nothing is written."
  (pdf-annot-test-with-copy
    (let ((auto-save-default nil))
      (pdf-annot-test-add 1 0.1)
      (should-not (file-exists-p (pdf-annot-test-auto-save-file))))))

(ert-deftest pdf-annot-auto-save-follows-a-buffer-local-value ()
  "A buffer-local `auto-save-default', as the README sets it from
`pdf-view-mode-hook', applies to the PDF buffer only."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t))
      (setq-local auto-save-default nil)
      (pdf-annot-test-add 1 0.1)
      (should-not (file-exists-p (pdf-annot-test-auto-save-file)))
      (kill-local-variable 'auto-save-default)))
  (pdf-annot-test-with-copy
    (let ((auto-save-default nil))
      (setq-local auto-save-default t)
      (pdf-annot-test-add 1 0.1)
      (should (file-exists-p (pdf-annot-test-auto-save-file)))
      (kill-local-variable 'auto-save-default))))

(ert-deftest pdf-annot-auto-save-kept-on-revert-and-kill ()
  "A revert drops the changes and keeps the file, as Emacs keeps its own;
the next save does not delete it.  A kill keeps it too, unless
`kill-buffer-delete-auto-save-files' is non-nil and the answer is yes."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t)
          (file (pdf-annot-test-auto-save-file)))
      (pdf-annot-test-add 1 0.1)
      (revert-buffer t t)
      (should (file-exists-p file))
      (set-buffer-modified-p t)
      (save-buffer)
      (should (file-exists-p file))
      (pdf-annot-test-add 1 0.1)
      (set-buffer-modified-p nil)
      (let ((kill-buffer-delete-auto-save-files nil))
        (pdf-annot--auto-save-delete-on-kill))
      (should (file-exists-p file))
      (let ((kill-buffer-delete-auto-save-files t))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
          (pdf-annot--auto-save-delete-on-kill))
        (should (file-exists-p file))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (pdf-annot--auto-save-delete-on-kill)))
      (should-not (file-exists-p file)))))

(ert-deftest pdf-annot-auto-save-of-another-session-kept-on-save ()
  "A save deletes only the auto-save file the buffer wrote since it was
saved, as Emacs does: the file of an earlier session stays."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t)
          (file (pdf-annot-test-auto-save-file)))
      (pdf-annot-test-add 1 0.1)
      ;; Another session's file: this buffer did not write it.
      (setq pdf-annot--auto-saved nil)
      (save-buffer)
      (should (file-exists-p file))
      ;; With `delete-auto-save-files' nil, not even this buffer's.
      (let ((delete-auto-save-files nil))
        (pdf-annot-test-add 1 0.2)
        (save-buffer))
      (should (file-exists-p file))
      (pdf-annot-test-add 1 0.3)
      (save-buffer)
      (should-not (file-exists-p file)))))

(defmacro pdf-annot-test-after-emacs-died (&rest body)
  "Make changes in a copy of test.pdf, let Emacs die, and run BODY in a
buffer visiting the PDF again.  PDF is its file, EXPECTED the
annotations the changes give, UNSAVED the changes, FILE the auto-save
file.  The question `pdf-annot--auto-save-check' asks from a timer is
not asked: BODY calls `pdf-annot--auto-save-ask'."
  (declare (indent 0) (debug t))
  `(pdf-annot-test-with-copy
     (let* ((auto-save-default t)
            (pdf (buffer-file-name))
            (expected (pdf-annot-test-make-changes))
            (unsaved (pdf-annot-test-unsaved))
            (file (pdf-annot-test-auto-save-file))
            (timers nil))
       (should (file-exists-p file))
       ;; Emacs dies: the buffer goes without a save, nothing else runs.
       (set-buffer-modified-p nil)
       (let (kill-buffer-hook) (kill-buffer))
       ;; The next Emacs starts its own server.
       (pdf-info-quit nil t)
       (pdf-info-process-assert-running t)
       (set-file-times file (time-add nil 10))
       (cl-letf (((symbol-function 'run-at-time)
                  (lambda (_time _repeat function &rest args)
                    (push (cons function args) timers))))
         (with-current-buffer (let ((noninteractive nil))
                                (find-file-noselect pdf))
           (unless (derived-mode-p 'pdf-view-mode)
             (let ((noninteractive nil)) (pdf-view-mode)))
           (should (member (list 'pdf-annot--auto-save-ask (current-buffer))
                           timers))
           (should-not (buffer-modified-p))
           (unwind-protect
               (progn ,@body)
             (set-buffer-modified-p nil)
             (let (kill-buffer-hook) (kill-buffer))))))))

(ert-deftest pdf-annot-auto-save-recovered-after-emacs-died ()
  "After Emacs died with unsaved annotations, visiting the PDF asks
whether to recover them; yes puts them back, and the file stays until
the PDF is saved."
  (pdf-annot-test-after-emacs-died
    ;; Images of the pages as they were before the recovery.
    (dolist (page '(1 2 3 4))
      (pdf-cache-put-image page 100 "png"))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (pdf-annot--auto-save-ask (current-buffer)))
    (should (equal unsaved (pdf-annot-test-unsaved)))
    ;; The pages with changes are drawn again, not from those images.
    (should-not (pdf-cache-get-image 1 100))
    (should-not (pdf-cache-get-image 2 100))
    (should-not (pdf-cache-get-image 3 100))
    (should (pdf-cache-get-image 4 100))
    (should (buffer-modified-p))
    (should (file-exists-p file))
    (save-buffer)
    (should (equal expected (pdf-annot-test-saved-file pdf)))
    (should-not (file-exists-p file))))

(ert-deftest pdf-annot-auto-save-not-recovered-on-no ()
  "No leaves the buffer as it is and keeps the file, from which
`pdf-annot-recover-unsaved' still puts the changes back."
  (pdf-annot-test-after-emacs-died
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
      (pdf-annot--auto-save-ask (current-buffer)))
    (should-not (pdf-annot-test-unsaved))
    (should-not (buffer-modified-p))
    (should (file-exists-p file))
    (pdf-annot-recover-unsaved)
    (should (equal unsaved (pdf-annot-test-unsaved)))))

(ert-deftest pdf-annot-auto-save-only-a-message-in-batch ()
  "In batch Emacs, visiting a PDF with a newer auto-save file only says
so: nobody is there to answer."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t)
          (file (pdf-annot-test-auto-save-file))
          (timers nil)
          (messages nil))
      (pdf-annot-test-add 1 0.1)
      (set-file-times file (time-add nil 10))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest args) (push args timers)))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages))))
        (let ((noninteractive t))
          (pdf-annot--auto-save-check)))
      (should-not timers)
      (should (string-match-p "pdf-annot-recover-unsaved" (car messages))))))
