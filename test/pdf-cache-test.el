;; -*- lexical-binding: t; -*-

;; * ================================================================== *
;; * Tests for pdf-cache.el
;; * ================================================================== *

(require 'pdf-cache)
(require 'ert)

(ert-deftest pdf-cache-get-image ()
  (let (pdf-cache--image-cache)
    (should-not (pdf-cache-get-image 1 1))
    (setq pdf-cache--image-cache
          (list
           (pdf-cache--make-image 1 1 "1" nil)
           (pdf-cache--make-image 2 1 "2" nil)
           (pdf-cache--make-image 3 1 "3" nil)))
    (should (equal (pdf-cache-get-image 1 1) "1"))
    (should (equal pdf-cache--image-cache
                   (list
                    (pdf-cache--make-image 1 1 "1" nil)
                    (pdf-cache--make-image 2 1 "2" nil)
                    (pdf-cache--make-image 3 1 "3" nil))))
    (should (equal (pdf-cache-get-image 2 1) "2"))
    (should (equal pdf-cache--image-cache
                   (list
                    (pdf-cache--make-image 2 1 "2" nil)
                    (pdf-cache--make-image 1 1 "1" nil)
                    (pdf-cache--make-image 3 1 "3" nil))))
    (should-not (pdf-cache-get-image 4 1))))

(require 'cl-lib)

(defmacro pdf-cache-test-with-prefetch-buffer (&rest body)
  "Run BODY with real prefetch timers in an isolated buffer."
  (declare (indent 0) (debug t))
  `(let ((buffer (generate-new-buffer " *pdf-cache-prefetch-test*")) timers)
     (unwind-protect
         (cl-letf (((symbol-function 'pdf-util-assert-pdf-buffer) #'ignore))
           (with-current-buffer buffer ,@body))
       (dolist (timer timers) (cancel-timer timer))
       (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest pdf-cache-prefetch-kill-buffer-cancels-timer ()
  (pdf-cache-test-with-prefetch-buffer
    (pdf-cache-prefetch-minor-mode 1)
    (push pdf-cache--prefetch-timer timers)
    (should (memq (car timers) timer-idle-list))
    (kill-buffer buffer)
    (should-not (memq (car timers) timer-idle-list))))

(ert-deftest pdf-cache-prefetch-major-mode-change-cancels-timer ()
  (pdf-cache-test-with-prefetch-buffer
    (pdf-cache-prefetch-minor-mode 1)
    (push pdf-cache--prefetch-timer timers)
    (fundamental-mode)
    (should-not (memq (car timers) timer-idle-list))))

(ert-deftest pdf-cache-prefetch-repeat-enable-and-disable ()
  (pdf-cache-test-with-prefetch-buffer
    (dotimes (_ 3)
      (pdf-cache-prefetch-minor-mode 1)
      (push pdf-cache--prefetch-timer timers)
      (should (memq (car timers) timer-idle-list))
      (dolist (previous (cdr timers))
        (should-not (memq previous timer-idle-list))))
    (should (= 1 (cl-count #'pdf-cache--prefetch-cancel kill-buffer-hook)))
    (should (= 1 (cl-count #'pdf-cache--prefetch-cancel change-major-mode-hook)))
    (pdf-cache-prefetch-minor-mode -1)
    (should-not (memq (car timers) timer-idle-list))
    (should-not (memq #'pdf-cache--prefetch-cancel kill-buffer-hook))
    (should-not (memq #'pdf-cache--prefetch-cancel change-major-mode-hook))))

(ert-deftest pdf-cache-prefetch-buffer-timers-are-isolated ()
  (pdf-cache-test-with-prefetch-buffer
    (pdf-cache-prefetch-minor-mode 1)
    (push pdf-cache--prefetch-timer timers)
    (let ((first-timer (car timers)))
      (pdf-cache-test-with-prefetch-buffer
        (pdf-cache-prefetch-minor-mode 1)
        (push pdf-cache--prefetch-timer timers)
        (kill-buffer buffer)
        (should-not (memq (car timers) timer-idle-list))
        (should (memq first-timer timer-idle-list))))))

(ert-deftest pdf-cache-annotations-keep-the-page-size ()
  "Changing an annotation clears what it may change, not the page size."
  (with-temp-buffer
    (pdf-cache--data-put 'pagesize '(612 . 792) 2)
    (pdf-cache--data-put 'boundingbox '(0 0 1 1) 2)
    (pdf-cache--data-put 'boundingbox '(0 0 1 1) 3)
    (pdf-cache--clear-data-of-annotations
     (lambda (&rest _) '(((page . 2)) ((page . 3)))))
    (should (equal '(t 612 . 792) (pdf-cache--data-get 'pagesize 2)))
    (should-not (car (pdf-cache--data-get 'boundingbox 2)))
    (should-not (car (pdf-cache--data-get 'boundingbox 3)))))

(defmacro pdf-cache-test-with-prefetch-reply (&rest body)
  "Run BODY with test.pdf shown in the selected window and pages 2 to 4
waiting to be prefetched, page 2 sent to the server.  BODY gets
`window', the window, `buffer', the PDF buffer, and `reply', the
function the server's answer for page 2 is given to."
  (declare (indent 0) (debug t))
  `(pdf-test-with-test-pdf
     (pdf-view-mode)
     (let ((buffer (current-buffer))
           (window (selected-window))
           reply)
       (unwind-protect
           (cl-letf (((symbol-function 'pdf-info-renderpage)
                      (lambda (&rest _) (setq reply pdf-info-asynchronous) nil))
                     ((symbol-function 'pdf-view-create-page) #'ignore)
                     ((symbol-function 'image-size) #'ignore))
             (set-window-buffer window buffer)
             (setq pdf-cache--prefetch-pages (list 2 3 4))
             (pdf-cache--prefetch-pages window 100)
             (should reply)
             ,@body)
         (delete-other-windows window)))))

(ert-deftest pdf-cache-prefetch-keeps-the-page-after-the-window-changes ()
  "The page being prefetched is kept when another window is selected.
The pages left to prefetch are forgotten, so prefetching starts again."
  (pdf-cache-test-with-prefetch-reply
    (select-window (split-window window))
    (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
    (funcall reply nil "page 2")
    (with-current-buffer buffer
      (should (equal "page 2" (pdf-cache-lookup-image 2 100 100)))
      (should-not pdf-cache--prefetch-pages))))

(ert-deftest pdf-cache-prefetch-forgets-the-pages-after-an-error ()
  "After an error for the page being prefetched, the pages left are forgotten."
  (pdf-cache-test-with-prefetch-reply
    (funcall reply 'error "no such page")
    (with-current-buffer buffer
      (should-not (pdf-cache-lookup-image 2 100 100))
      (should-not pdf-cache--prefetch-pages))))

(ert-deftest pdf-cache-prefetch-drops-the-page-of-a-closed-document ()
  "A page prefetched before the document was closed is not cached.
The pages left to prefetch are forgotten."
  (pdf-cache-test-with-prefetch-reply
    (cl-incf pdf-view--document-generation)
    (funcall reply nil "old page 2")
    (with-current-buffer buffer
      (should-not (pdf-cache-lookup-image 2 100 100))
      (should-not pdf-cache--prefetch-pages))))

(ert-deftest pdf-cache-put-image-drops-the-least-recently-used ()
  "Outside `pdf-view-mode', the least recently used image is dropped."
  (with-temp-buffer
    (let ((pdf-cache-image-limit 2)
          pdf-cache--image-cache)
      (pdf-cache-put-image 1 100 "1")
      (pdf-cache-put-image 2 100 "2")
      (pdf-cache-get-image 1 100 100)
      (pdf-cache-put-image 3 100 "3")
      (should (equal '(3 1) (mapcar #'car pdf-cache--image-cache)))
      (let ((pdf-cache-image-limit 0))
        (pdf-cache-put-image 4 100 "4")
        (should-not pdf-cache--image-cache)))))

(ert-deftest pdf-cache-put-image-drops-an-unused-width-first ()
  "An image of a width no window needs is dropped before older ones.
An image with a hash value counts as needed."
  (pdf-test-with-test-pdf
    (pdf-view-mode)
    (set-window-buffer (selected-window) (current-buffer))
    (let ((pdf-cache-image-limit 3)
          (width (lambda (page)
                   (car (pdf-view-desired-image-size page (selected-window))))))
      (pdf-cache-clear-images)
      (pdf-cache-put-image 1 1 "hash" 'hash)
      (pdf-cache-put-image 1 (funcall width 1) "1")
      (pdf-cache-put-image 2 (1+ (funcall width 2)) "2, wider")
      (pdf-cache-put-image 3 (funcall width 3) "3")
      (should (equal '("3" "1" "hash")
                     (mapcar (lambda (image) (nth 2 image))
                             pdf-cache--image-cache)))
      (pdf-cache-put-image 4 (funcall width 4) "4")
      (should (equal '("4" "3" "1")
                     (mapcar (lambda (image) (nth 2 image))
                             pdf-cache--image-cache))))))
