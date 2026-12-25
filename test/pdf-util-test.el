;; -*- lexical-binding: t; -*-

;; * ================================================================== *
;; * Tests for pdf-util.el
;; * ================================================================== *

(require 'ert)

(ert-deftest pdf-util-seq-alignment ()
  (let ((s1 '(?a ?b ?c))
        (s2 '(?a ?b ?c ?d))
        (s3 '(-1 ?a ?b ?c))
        (s4 '(?e ?f ?g))
        (s5 '(?A ?B ?C))
        (s6 '(?b)))
    (should (equal '(2 . ((?a . ?a) (?b . ?b) (?c . ?c) (nil . ?d)))
                   (pdf-util-seq-alignment s1 s2)))

    (should (equal '(3 . ((?a . ?a) (?b . ?b) (?c . ?c) (nil . ?d)))
                   (pdf-util-seq-alignment s1 s2 nil 'prefix)))

    (should (equal '(3 . ((nil . -1) (?a . ?a) (?b . ?b) (?c . ?c)))
                   (pdf-util-seq-alignment s1 s3 nil 'suffix)))

    (should (equal '(3 . ((nil . -1) (?a . ?a) (?b . ?b) (?c . ?c)))
                   (pdf-util-seq-alignment s1 s3 nil 'infix)))

    (should (equal '(1 . ((nil . ?a) (?b . ?b) (nil . ?c)))
                   (pdf-util-seq-alignment s6 s1 nil 'infix)))

    (should (equal '(-3 . ((?a . ?e) (?b . ?f) (?c . ?g)))
                   (pdf-util-seq-alignment s1 s4 nil)))

    (should (equal '(3 . ((?a . ?e) (?b . ?f) (?c . ?g)))
                   (pdf-util-seq-alignment
                    s1 s4 (lambda (a b) 1))))
    (should (equal '(3 . ((?A . ?a) (?B . ?b) (?C  . ?c)))
                   (pdf-util-seq-alignment
                    s5 s1 (lambda (a b)
                            (if (equal (downcase a)
                                       (downcase b))
                                1
                              -1)))))))

(ert-deftest pdf-util-convert-reports-the-error-of-imagemagick ()
  "A failure of convert signals ImageMagick's error, without its warnings.
An error about a font names the option to set it in."
  (let ((program (make-temp-file "convert" nil ".sh"
                                 (concat "#!/bin/sh\n"
                                         "echo 'WARNING: The convert command is deprecated in IMv7' >&2\n"
                                         "echo >&2\n"
                                         "echo \"convert: unable to read font \\`' @ error/annotate.c/RenderFreetype/1704.\" >&2\n"
                                         "exit 1\n"))))
    (unwind-protect
        (let ((pdf-util-convert-program program))
          (set-file-modes program #o755)
          (should (equal (cadr (should-error (pdf-util-convert "in.png" "out.png")))
                         (concat "convert: unable to read font `'"
                                 (format-message
                                  " (name a font file with -font, e.g. in `%s')"
                                  'pdf-links-read-link-convert-commands)))))
      (delete-file program))))

(ert-deftest pdf-util-frame-screen ()
  (cl-letf* ((type 'ns)
             ((symbol-function 'framep-on-display) (lambda (&rest _) type))
             ((symbol-function 'frame-monitor-attributes)
              (lambda (&rest _)
                '((name . "Left") (geometry -1920 -100 1920 1080)))))
    (should (equal '(-960 440) (pdf-util-frame-screen)))
    (dolist (other '(t x pgtk w32 mac nil))
      (setq type other)
      (should-not (pdf-util-frame-screen)))))
