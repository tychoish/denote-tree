;;; test-denote-tree-views.el --- Optional dashboard integration -*- lexical-binding: t; -*-

;;; Commentary:
;; The hierarchy helpers remain usable without requiring dashux.

;;; Code:

(require 'ert)
(require 'denote-tree)

(ert-deftest denote-tree-views-copy-outline-overlays-and-narrowing ()
  (let ((source (generate-new-buffer " *outline-source*"))
        (target (generate-new-buffer " *outline-target*")))
    (unwind-protect
        (progn
          (with-current-buffer source
            (insert "parent\nchild\nother\n")
            (overlay-put (make-overlay 7 14) 'invisible 'outline)
            (narrow-to-region 8 14)
            (goto-char 10))
          (with-current-buffer target (insert "parent\nchild\nother\n"))
          (denote-tree-copy-hierarchy-overlays source target)
          (with-current-buffer target
            (should (buffer-narrowed-p))
            (should (= 8 (point-min)))
            (should (= 14 (point-max)))
            (should (= 10 (point)))
            (should (eq 'outline (overlay-get (car (overlays-in 8 14)) 'invisible))))
          (with-current-buffer source
            (widen)
            (remove-overlays))
          (with-current-buffer target
            (should (overlays-in 8 14))))
      (kill-buffer source)
      (kill-buffer target))))

(provide 'test-denote-tree-views)
;;; test-denote-tree-views.el ends here
