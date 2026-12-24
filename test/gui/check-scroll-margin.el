;;; check-scroll-margin.el --- The minibuffer does not move the page  -*- lexical-binding: t; -*-

;;; Commentary:

;; With `scroll-margin' 4, scrolls page 1 of test.pdf to nine positions,
;; with another window selected below it, without and with
;; `pixel-scroll-precision-mode'.  At each one the minibuffer opens,
;; grows by ten lines, and is quit with C-g.  Passes if the PDF window
;; keeps its start and vscroll while the minibuffer is open and after.
;; Before `pdf-roll-keep-window-start', redisplay started the window at
;; the margin below the page.  Needs a graphical frame.

;;; Code:

(load (expand-file-name "gui-helper" (file-name-directory load-file-name)) nil t)

(gui-check "check-scroll-margin"
  (setq scroll-margin 4)
  (set-frame-size nil 1400 900 t)
  (let ((buffer (gui-check-open (gui-check-test-pdf)))
        (window (selected-window))
        (ok t))
    (with-selected-window (split-window-right)
      (switch-to-buffer "*scratch*"))
    (select-window (split-window (frame-root-window)
                                 (- (* 11 (frame-char-height))) 'below t))
    (switch-to-buffer "*edit*")
    (cl-flet ((settle () (with-current-buffer buffer (gui-check-settle))))
      (settle)
      (dolist (precision '(-1 1))
        (pixel-scroll-precision-mode precision)
        (gui-check-log "--- pixel-scroll-precision-mode %S"
                       pixel-scroll-precision-mode)
        (dotimes (tenth 9)
          (let ((vscroll (with-current-buffer buffer
                           (/ (* tenth (cdr (pdf-view-displayed-page-size
                                             1 window)))
                              10))))
            (cl-flet ((check (when)
                        (let* ((got (cons (window-start window)
                                          (window-vscroll window t)))
                               (same (equal got (cons 1 vscroll))))
                          (gui-check-log "vscroll %d, %s: %S %s" vscroll when
                                         got (if same "ok" "WRONG"))
                          (unless same (setq ok nil)))))
              (with-selected-window window
                (pdf-roll-set-vscroll vscroll window))
              (settle)
              (check "before")
              (run-with-timer
               0.1 nil
               (lambda ()
                 (overlay-put (make-overlay (point-max) (point-max) nil t t)
                              'after-string
                              (apply #'concat (make-list 10 "\ncandidate")))))
              (run-with-timer
               0.3 nil
               (lambda ()
                 (check "minibuffer open")
                 (setq unread-command-events (list ?\C-g))))
              (condition-case nil (read-from-minibuffer "Input: ") (quit nil))
              (settle)
              (check "after C-g"))))))
    ok))

;;; check-scroll-margin.el ends here
