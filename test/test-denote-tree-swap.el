;;; test-denote-tree-swap.el --- ERT tests for denote-tree-swap.el -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Real temp-directory notes: the swap renames files on disk.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'denote-tree-swap)

(defun denote-tree-test--make-org-note (dir id sig title)
  "Create a minimal org Denote note in DIR and return its path."
  (let ((file (expand-file-name
               (concat id "==" sig "--" (downcase (replace-regexp-in-string " " "-" title)) ".org")
               dir)))
    (with-temp-file file
      (insert "#+title:      " title "\n#+date:       [2024-01-01 Mon]\n"
              "#+identifier: " id "\n#+signature: " sig "\n#+filetags:   :test:\n\nBody.\n"))
    file))

(defun denote-tree-test--kill-dir-buffers (dir)
  "Kill every buffer visiting a file under DIR without prompting."
  (let ((kill-buffer-query-functions nil))
    (seq-do (lambda (buf)
              (when-let* ((f (buffer-file-name buf))
                          ((string-prefix-p (expand-file-name dir) (expand-file-name f))))
                (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
            (buffer-list))))

(defmacro denote-tree-swap-test--with-notes (specs &rest body)
  "Create notes from SPECS (ID SIG TITLE) in a temp dir and run BODY.
Binds `dir' and `hitl-plan-directory'."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "denote-tree-swap-test-" t))
          (hitl-plan-directory (expand-file-name "plans" dir))
          (denote-directory (list dir))
          (denote-sequence-scheme (quote alphanumeric))
          (denote-rename-confirmations nil))
     (unwind-protect
         (progn
           (seq-do (lambda (s) (apply #'denote-tree-test--make-org-note dir s)) ',specs)
           ,@body)
       (ignore-errors (denote-tree-test--kill-dir-buffers dir))
       (ignore-errors (delete-directory dir t)))))

(defun denote-tree-swap-test--sig (dir id)
  "Return the sequence of the note with identifier ID in DIR."
  (when-let* ((f (car (directory-files dir t (concat "\\`" id "==")))))
    (denote-retrieve-filename-signature f)))

(defun denote-tree-swap-test--file (dir id)
  (car (directory-files dir t (concat "\\`" id "=="))))

(ert-deftest denote-tree-swap-test/swaps-trees-of-different-depth ()
  "A non-sibling swap moves each subtree, fixing descendant alternation."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid")
       ("20240101T100200" "2" "B") ("20240101T100300" "2a" "B kid")
       ("20240101T100400" "2a1" "B grandkid"))
    (let ((plan (denote-tree-swap
                 (denote-tree-swap-test--file dir "20240101T100000")
                 (denote-tree-swap-test--file dir "20240101T100400"))))
      (should (eq (hitl-plan-status plan) 'complete))
      (should (equal "2a1" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "2a1a" (denote-tree-swap-test--sig dir "20240101T100100")))
      (should (equal "1" (denote-tree-swap-test--sig dir "20240101T100400")))
      (should (equal "2" (denote-tree-swap-test--sig dir "20240101T100200"))))))

(ert-deftest denote-tree-swap-test/resumable-by-hand-crank ()
  "Stepping one move at a time pauses, and resuming finishes the swap."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid")
       ("20240101T100200" "2" "B"))
    (let* ((applied nil)
           (hitl-plan-after-apply-functions
            (list (lambda (_file steps _plan) (setq applied steps))))
           (plan (denote-tree-swap
                  (denote-tree-swap-test--file dir "20240101T100000")
                  (denote-tree-swap-test--file dir "20240101T100200")
                  t)))
      (should (eq (hitl-plan-status plan) 'paused))
      (should (= 1 (length applied)))
      (should (equal "3" (denote-tree-swap-test--sig dir "20240101T100000")))
      (setq plan (hitl-plan-load (hitl-plan-id plan)))
      (should (eq (hitl-plan-status plan) 'paused))
      (hitl-plan-execute plan)
      (should (eq (hitl-plan-status plan) 'complete))
      (should (equal "2" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "2a" (denote-tree-swap-test--sig dir "20240101T100100")))
      (should (equal "1" (denote-tree-swap-test--sig dir "20240101T100200"))))))

(ert-deftest denote-tree-swap-test/move-is-idempotent-after-partial-rename ()
  "A move interrupted after renaming descendants finishes on rerun."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid"))
    (let ((target (list :id "20240101T100000" :from "1" :seq "5")))
      ;; Simulate the interruption: only the descendant was renamed.
      (denote-rename-file (denote-tree-swap-test--file dir "20240101T100100")
                          'keep-current 'keep-current "5a" 'keep-current 'keep-current)
      (denote-tree-swap--move (denote-tree-swap--resolve target))
      (should (equal "5" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "5a" (denote-tree-swap-test--sig dir "20240101T100100")))
      ;; Rerun is a no-op.
      (denote-tree-swap--move (denote-tree-swap--resolve target))
      (should (equal "5" (denote-tree-swap-test--sig dir "20240101T100000"))))))

(ert-deftest denote-tree-swap-test/refuses-ancestor-and-self ()
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid"))
    (let ((a (denote-tree-swap-test--file dir "20240101T100000"))
          (kid (denote-tree-swap-test--file dir "20240101T100100")))
      (should-error (denote-tree-swap-create-plan a kid) :type 'user-error)
      (should-error (denote-tree-swap-create-plan a a) :type 'user-error))))

(ert-deftest denote-tree-swap-test/rename-moves-only-its-own-note ()
  "A `rename' target moves one note and leaves its descendants alone."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid"))
    (denote-tree-swap--rename
     (denote-tree-swap--resolve (list :id "20240101T100000" :from "1" :seq "5")))
    (should (equal "5" (denote-tree-swap-test--sig dir "20240101T100000")))
    (should (equal "1a" (denote-tree-swap-test--sig dir "20240101T100100")))
    ;; Already at the target: a rerun is a no-op.
    (denote-tree-swap--rename
     (denote-tree-swap--resolve (list :id "20240101T100000" :from "1" :seq "5")))
    (should (equal "5" (denote-tree-swap-test--sig dir "20240101T100000")))
    ;; Somewhere unexpected: refuse rather than guess.
    (should-error
     (denote-tree-swap--rename
      (denote-tree-swap--resolve (list :id "20240101T100000" :from "9" :seq "7"))))))

(ert-deftest denote-tree-swap-test/reseq-plan-waits-for-execution ()
  "Creating a reseq plan renames nothing; executing it renames each note."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid")
       ("20240101T100200" "2" "B"))
    (let* ((root (denote-tree-swap-test--file dir "20240101T100000"))
           (reseq (denote-tree--recursive-reseq-plan root "3"))
           (plan (denote-tree-reseq-create-plan reseq "Renumber")))
      (should (eq (hitl-plan-domain plan) 'denote-tree))
      (should (= 2 (length (hitl-plan-steps plan))))
      (should (equal "1" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "1a" (denote-tree-swap-test--sig dir "20240101T100100")))
      (hitl-plan-execute plan)
      (should (eq (hitl-plan-status plan) 'complete))
      (should (equal "3" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "3a" (denote-tree-swap-test--sig dir "20240101T100100")))
      (should (equal "2" (denote-tree-swap-test--sig dir "20240101T100200"))))))

(ert-deftest denote-tree-swap-test/reseq-plan-remaps-folds-and-runs-hook ()
  "Executing a reseq plan follows folded sequences and fires the reseq hook once."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid"))
    (let* ((root (denote-tree-swap-test--file dir "20240101T100000"))
           (denote-tree-hierarchy-fold-sequences '("1a"))
           (calls nil)
           (denote-tree-after-reseq-functions
            (list (lambda (reseq) (push reseq calls))))
           (plan (denote-tree-reseq-create-plan
                  (denote-tree--recursive-reseq-plan root "3") "Renumber")))
      (hitl-plan-execute plan)
      (should (equal '("3a") denote-tree-hierarchy-fold-sequences))
      (should (= 1 (length calls)))
      (should (equal '("3a" "3")
                     (seq-map (lambda (pair) (denote-retrieve-filename-signature (car pair)))
                              (car calls)))))))

(ert-deftest denote-tree-swap-test/reseq-pauses-descendants-first-and-resumes ()
  "A saved reseq plan resumes without repeating completed descendant renames."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid")
       ("20240101T100200" "1a1" "A grandkid"))
    (let* ((root (denote-tree-swap-test--file dir "20240101T100000"))
           (denote-tree-hierarchy-fold-sequences '("1" "1a" "1a1"))
           (calls nil)
           (denote-tree-after-reseq-functions
            (list (lambda (reseq) (push reseq calls))))
           (plan (denote-tree-reseq-create-plan
                  (denote-tree--recursive-reseq-plan root "3") "Renumber")))
      (denote-tree-swap--execute-one plan)
      (should (eq (hitl-plan-status plan) 'paused))
      (should (equal "1" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "1a" (denote-tree-swap-test--sig dir "20240101T100100")))
      (should (equal "3a1" (denote-tree-swap-test--sig dir "20240101T100200")))
      (should (equal '("1" "1a" "3a1") denote-tree-hierarchy-fold-sequences))
      (should (= 1 (length calls)))
      (should (= 1 (length (car calls))))
      (setq plan (hitl-plan-load (hitl-plan-id plan)))
      (hitl-plan-execute plan)
      (should (eq (hitl-plan-status plan) 'complete))
      (should (equal "3" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "3a" (denote-tree-swap-test--sig dir "20240101T100100")))
      (should (equal "3a1" (denote-tree-swap-test--sig dir "20240101T100200")))
      (should (equal '("3" "3a" "3a1") denote-tree-hierarchy-fold-sequences))
      (should (= 2 (length calls)))
      (should (= 2 (length (car calls)))))))

(ert-deftest denote-tree-swap-test/reseq-failure-blocks-parent-until-retry ()
  "A changed descendant blocks its parent until the failed step is retried."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100100" "1a" "A kid"))
    (let* ((root (denote-tree-swap-test--file dir "20240101T100000"))
           (child (denote-tree-swap-test--file dir "20240101T100100"))
           (plan (denote-tree-reseq-create-plan
                  (denote-tree--recursive-reseq-plan root "3") "Renumber")))
      (denote-tree--apply-reseq-plan (list (cons child "9")))
      (hitl-plan-execute plan)
      (should (eq (hitl-plan-status plan) 'paused))
      (should (eq (hitl-plan-step-status (car (hitl-plan-steps plan))) 'failed))
      (should (equal "1" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "9" (denote-tree-swap-test--sig dir "20240101T100100")))
      (denote-tree--apply-reseq-plan
       (list (cons (denote-tree-swap-test--file dir "20240101T100100") "1a")))
      (hitl-plan-retry-step plan (hitl-plan-step-id (car (hitl-plan-steps plan))))
      (hitl-plan-execute plan)
      (should (eq (hitl-plan-status plan) 'complete))
      (should (equal "3" (denote-tree-swap-test--sig dir "20240101T100000")))
      (should (equal "3a" (denote-tree-swap-test--sig dir "20240101T100100"))))))

(ert-deftest denote-tree-swap-test/reseq-order-is-independent-of-file-order ()
  "Descendants precede parents even when the parent was created later."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100200" "1a" "A kid")
       ("20240101T100100" "1a1" "A grandkid"))
    (let* ((root (denote-tree-swap-test--file dir "20240101T100000"))
           (reseq (denote-tree--recursive-reseq-plan root "3"))
           (original (copy-tree reseq))
           (plan (denote-tree-reseq-create-plan reseq "Renumber")))
      (should (equal reseq original))
      (should (equal '("1a1" "1a" "1")
                     (seq-map (lambda (step)
                                (plist-get (hitl-plan-step-target step) :from))
                              (hitl-plan-steps plan)))))))

(ert-deftest denote-tree-swap-test/other-denote-tree-plans-do-not-fire-reseq-hook ()
  "A swap plan must not also run the reseq hook from the reseq after-apply hook."
  (denote-tree-swap-test--with-notes
      (("20240101T100000" "1" "A") ("20240101T100200" "2" "B"))
    (let* ((calls 0)
           (denote-tree-after-reseq-functions
            (list (lambda (_plan) (setq calls (1+ calls))))))
      (denote-tree-swap (denote-tree-swap-test--file dir "20240101T100000")
                        (denote-tree-swap-test--file dir "20240101T100200"))
      ;; one `move' per target runs the hook itself: three targets, three calls
      (should (= 3 calls)))))

(provide 'test-denote-tree-swap)
;;; test-denote-tree-swap.el ends here
