;;; test/tweeling-test.el --- The scan, the report and its keys  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:

;; The scan is a function of a directory, so these tests are a directory of
;; small files in and the clusters out.  What matters is not the exact numbers
;; -- those are in the report, where a person reads them -- but that a block
;; written twice is one cluster and not four, that a block written once is not
;; a cluster, and that the report says where.
;;
;;   emacs -Q --batch -l test/tweeling-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'cl-lib)
(require 'ert)

(add-to-list 'load-path
             (expand-file-name ".." (file-name-directory (file-truename load-file-name))))
(require 'tweeling)

(defun tweeling-test--temp-directory ()
  "Return a new empty temporary directory."
  (make-temp-file "tweeling-tests-project-" t))

;;
;; ====== What a project writes twice ======
;;
;; The scan is a function of a directory, so these tests are a directory
;; of small files in and the clusters out.  What matters is not the exact
;; numbers -- those are in the report, where a person reads them -- but
;; that a block written twice is one cluster and not four, that a block
;; written once is not a cluster, and that the report says where.
;;

(defconst tweeling-test--shared-block
  "(define (helper x y)
  (let* ((sum (+ x y))
         (product (* x y))
         (difference (- x y)))
    (when (> sum 100)
      (error \"too big: %s\" sum))
    (list sum product difference
          (string-append (number->string sum)
                         \"/\"
                         (number->string product)))))
"
  "A block of Scheme this configuration's tests copy into two files.")

(defmacro tweeling-test--with-project (files &rest body)
  "Run BODY in a temporary project holding FILES, an alist of name and text."
  (declare (indent 1))
  `(let ((directory (tweeling-test--temp-directory)))
     (unwind-protect
       (progn
         (dolist (entry ',files)
           (let ((file (expand-file-name (car entry) directory)))
             (make-directory (file-name-directory file) t)
             (with-temp-file file (insert (cdr entry)))))
         (let ((default-directory directory))
           (let (project-current)
             ,@body)))
       (delete-directory directory t))))

(ert-deftest tweeling/a-block-in-two-files-is-one-cluster ()
  (tweeling-test--with-project (("a.scm" . ";;; a\n(define-module (a))\n\n")
                                ("b.scm" . ";;; b\n(define-module (b))\n\n"))
    ;; The same block, written twice, and nothing else.
    (with-temp-file (expand-file-name "a.scm" default-directory)
      (insert ";;; a\n(define-module (a))\n\n" tweeling-test--shared-block))
    (with-temp-file (expand-file-name "b.scm" default-directory)
      (insert ";;; b\n(define-module (b))\n\n" tweeling-test--shared-block))
    (let ((runs (tweeling-scan default-directory)))
      (should (= 1 (length runs)))
      (let ((run (car runs)))
        (should (= 10 (plist-get run :length)))
        (should (= 2 (length (plist-get run :occurrences))))
        (should (= 10 (tweeling-wasted-lines run)))
        (should (equal (sort (mapcar (lambda (occurrence)
                                       (file-name-nondirectory (nth 0 occurrence)))
                                     (plist-get run :occurrences))
                             #'string<)
                       '("a.scm" "b.scm")))
        ;; The occurrence starts where the block does: line 4 of each file,
        ;; after the comment, the module and the blank line.
        (should (equal (sort (mapcar (lambda (occurrence)
                                       (list (file-name-nondirectory (nth 0 occurrence))
                                             (nth 1 occurrence) (nth 2 occurrence)))
                                     (plist-get run :occurrences))
                             (lambda (one two) (string< (car one) (car two))))
                       '(("a.scm" 4 13) ("b.scm" 4 13))))))))

(ert-deftest tweeling/a-block-written-once-is-not-a-cluster ()
  (tweeling-test--with-project (("a.scm" . ";;; a\n")
                                ("b.scm" . ";;; b\n"))
    (with-temp-file (expand-file-name "a.scm" default-directory)
      (insert ";;; a\n(define-module (a))\n\n" tweeling-test--shared-block))
    (with-temp-file (expand-file-name "b.scm" default-directory)
      (insert ";;; b\n(define (b-only) 1)\n"))
    (should-not (tweeling-scan default-directory))))

(ert-deftest tweeling/a-short-block-is-an-idiom-and-not-reported ()
  (tweeling-test--with-project (("a.el" . "(require 'cl-lib)\n")
                                ("b.el" . "(require 'cl-lib)\n"))
    (should-not (tweeling-scan default-directory))))

(ert-deftest tweeling/a-block-copied-inside-one-file-is-hidden-until-asked-for ()
  (let ((tweeling-across-files-only t))
    (tweeling-test--with-project (("a.scm" . ""))
      (with-temp-file (expand-file-name "a.scm" default-directory)
        (insert tweeling-test--shared-block "\n" tweeling-test--shared-block))
      (should-not (tweeling-scan default-directory))
      (let ((tweeling-across-files-only nil))
        (should (= 1 (length (tweeling-scan default-directory))))))))

(ert-deftest tweeling/indentation-is-not-a-difference ()
  "The same code indented differently is the same code."
  (tweeling-test--with-project (("a.scm" . "")
                                ("b.scm" . ""))
    (with-temp-file (expand-file-name "a.scm" default-directory)
      (insert "(define (helper x y)\n"
              "  (let* ((sum (+ x y))\n"
              "         (product (* x y))\n"
              "         (difference (- x y)))\n"
              "    (when (> sum 100)\n"
              "      (error \"too big\"))\n"
              "    (list sum product difference)))\n"))
    (with-temp-file (expand-file-name "b.scm" default-directory)
      (insert "(define (helper x y)\n"
              "      (let* ((sum (+ x y))\n"
              "   (product (* x y))\n"
              "               (difference (- x y)))\n"
              "  (when (> sum 100)\n"
              "      (error \"too big\"))\n"
              "      (list sum product difference)))\n"))
    (should (= 1 (length (tweeling-scan default-directory))))))

(ert-deftest tweeling/a-comment-is-not-code-and-is-not-compared ()
  "Two copies of a block are one cluster, whatever is said about them."
  (tweeling-test--with-project (("a.scm" . "")
                                ("b.scm" . ""))
    (with-temp-file (expand-file-name "a.scm" default-directory)
      (insert ";; the helper, written once\n    ;; and explained\n"
              tweeling-test--shared-block))
    (with-temp-file (expand-file-name "b.scm" default-directory)
      (insert ";;; a different explanation\n;;; of the same thing\n"
              tweeling-test--shared-block))
    (let ((runs (tweeling-scan default-directory)))
      (should (= 1 (length runs)))
      ;; The comment lines are not part of what is compared, so the
      ;; cluster is the code and starts where the code starts.
      (should-not (string-match-p "written once" (plist-get (car runs) :text))))))

(ert-deftest tweeling/the-report-says-where-and-how-much ()
  (let ((run (list :text "(a)\n(b)\n(c)" :length 3
                   :occurrences '(("/p/a.el" 10 12) ("/p/b.el" 40 42)))))
    (with-temp-buffer
      (tweeling-render (list run) "duplicated code · /p")
      (let ((text (buffer-string)))
        (should (string-match-p "1 cluster" text))
        (should (string-match-p "3 lines in 2 places" text))
        (should (string-match-p "3 lines wasted" text))
        (should (string-match-p "a\\.el:10-12" text))
        (should (string-match-p "b\\.el:40-42" text))
        ;; The excerpt is there, so a reader can tell at a glance whether
        ;; the block is worth opening.
        (should (string-match-p "(b)" text))
        ;; And every place is a button, which is what makes the report
        ;; something to act on rather than something to read.
        (goto-char (point-min))
        (should (next-button (point-min)))))))

(ert-deftest tweeling/an-empty-report-says-so ()
  (with-temp-buffer
    (tweeling-render nil "duplicated code · /p")
    (should (string-match-p "Nothing is written twice" (buffer-string)))))

(ert-deftest tweeling/the-report-has-a-mode-and-keys ()
  (with-temp-buffer
    (tweeling-report-mode)
    (should (derived-mode-p 'special-mode))
    (should (keymapp tweeling-report-mode-map))
    (should (eq (key-binding (kbd "n")) 'tweeling-next))
    (should (key-binding (kbd "s")))
    (should (key-binding (kbd "q")))))

(ert-deftest tweeling/the-report-walks-its-clusters ()
  (let ((one (list :text "(a)\n(b)" :length 2
                   :occurrences '(("/p/a.el" 1 2) ("/p/b.el" 1 2))))
        (two (list :text "(c)\n(d)" :length 2
                   :occurrences '(("/p/c.el" 5 6) ("/p/d.el" 5 6)))))
    (with-temp-buffer
      (tweeling-report-mode)
      (let ((inhibit-read-only t))
        (tweeling-render (list one two) "duplicated code · /p"))
      (goto-char (point-min))
      (should (equal (tweeling--clusters) '(1 2)))
      (tweeling-next)
      (should (equal (get-text-property (point) 'tweeling-cluster) 1))
      (tweeling-next)
      (should (equal (get-text-property (point) 'tweeling-cluster) 2))
      ;; The last cluster is the last one: walking past it says so rather
      ;; than moving nowhere, and walking back arrives at the first.
      (tweeling-next)
      (should (equal (get-text-property (point) 'tweeling-cluster) 2))
      (tweeling-next t)
      (should (equal (get-text-property (point) 'tweeling-cluster) 1)))))

(ert-deftest tweeling/the-scan-reads-what-is-code ()
  "A file that is not written to be read is not read."
  (tweeling-test--with-project (("a.scm" . "") ("image.png" . "not really a png"))
    (should (equal (mapcar #'file-name-nondirectory
                           (tweeling--candidate-files default-directory))
                   '("a.scm")))))

(provide 'tweeling-test)
;;; test/tweeling-test.el ends here
