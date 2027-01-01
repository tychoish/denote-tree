;;; denote-tree-swap.el --- Resumable swap of two arbitrary Denote sequence subtrees -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (denote-tree "0.1.0") (hitl "0.1.0"))
;; Keywords: docs, denote, convenience, tools
;; URL: https://github.com/tychoish/denote-tree

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Swap any two sequence notes (with their descendants), not only siblings or
;; a parent and child as `denote-tree-swap-with-next' and friends do.
;;
;; The swap is a three-step `hitl-plan': park A at an unused top-level
;; sequence, move B into A's old position, then move A into B's old position.
;; Every step is idempotent and each subtree is renamed descendants-first with
;; the root last, so an interrupted step is recomputed from whatever remains
;; under the old prefix.  The plan is saved after every step, so a swap that
;; is interrupted (or paused after one step) resumes with
;; `hitl-plan-resume'.  Targets are Denote identifiers, which survive the
;; renames, rather than file names.
;;
;; The same `denote-tree' hitl domain hosts the confirmation flow for
;; multi-file reparent and renumber operations when
;; `denote-tree-reseq-confirmation' is `hitl': `denote-tree-reseq-review'
;; turns the renames into a plan with one `rename' step per note and opens
;; its review buffer, so nothing is renamed until the plan is executed.

;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)
(require 'denote)
(require 'denote-sequence)
(require 'denote-tree)
(require 'hitl-plan)

(declare-function denote-tree--recursive-reseq-plan "denote-tree")
(declare-function denote-tree--apply-reseq-plan "denote-tree")
(declare-function denote-tree--apply-repack-plan "denote-tree")
(declare-function denote-tree--fix-all-frontmatter-silent "denote-tree")
(declare-function denote-tree--hierarchy-remap-fold-sequence-many "denote-tree")
(declare-function denote-tree-redate "denote-tree" (file new-id &optional repo-scope))
(declare-function denote-tree-target-file "denote-tree")
(declare-function hitl-plan-execute-one "hitl-plan" (plan))
(declare-function hitl-plan-review "hitl-plan-ui" (plan-or-id &optional display))
(defvar denote-tree-after-reseq-functions)

(defun denote-tree-swap--file-for-id (id)
  "Return the current file for Denote identifier ID, or nil."
  (when (stringp id)
    (denote-get-path-by-id id)))

(defun denote-tree-swap--resolve (target)
  "Resolve swap TARGET (:id :from :seq) to the same plist plus :file, or nil."
  (when-let* ((file (denote-tree-swap--file-for-id (plist-get target :id))))
    (append (list :file file) target)))

(defun denote-tree-swap--format (target)
  "Return (FILE . LABEL) columns describing TARGET."
  (let ((id (plist-get target :id))
        (from (plist-get target :from))
        (seq (plist-get target :seq))
        (new-id (plist-get target :new-id)))
    (cons (if (plist-get target :repack)
              ""
            (or (denote-tree-swap--file-for-id id) id))
          (cond
           ((and from seq (plist-get target :repack))
            (format "%s → %s %s" from seq
                    (denote-retrieve-filename-title
                     (denote-tree-swap--file-for-id id))))
           ((and from seq) (format "%s → %s" from seq))
           (new-id (format "%s → %s" id new-id))
           (t (or (plist-get target :label)
                  (plist-get target :phrase)
                  id))))))

(defun denote-tree-swap--valid-id-p (id)
  "Return non-nil if ID is a valid Denote identifier YYYYMMDDTHHMMSS."
  (and (stringp id)
       (string-match-p "\\`[0-9]\\{8\\}T[0-9]\\{6\\}\\'" id)))

(defun denote-tree-swap--json-value (obj &rest keys)
  "Return the first value present in OBJ under any key in KEYS."
  (catch 'found
    (dolist (key keys)
      (when (map-contains-key obj key)
        (throw 'found (map-elt obj key))))
    nil))

(defun denote-tree-swap--sanitize-target (target)
  "Normalize an explicit MCP TARGET into a `denote-tree' target plist."
  (unless (or (hash-table-p target) (listp target))
    (user-error "Denote tree target must be an object: %S" target))
  (let ((id (denote-tree-swap--json-value target :id 'id "id")))
    (unless (denote-tree-swap--valid-id-p id)
      (user-error "Denote tree target requires valid `id': %S" id))
    (let ((plist (list :id id)))
      (dolist (spec '((:from :from from "from")
                      (:seq :seq seq "seq")
                      (:new-id :new-id :new_id new-id new_id "new-id" "new_id")
                      (:label :label label "label")
                      (:phrase :phrase phrase "phrase")
                      (:commit :commit commit "commit")))
        (when-let* ((val (apply #'denote-tree-swap--json-value target (cdr spec))))
          (when (stringp val)
            (setq plist (plist-put plist (car spec) val)))))
      plist)))

(defun denote-tree-swap--move (target)
  "Move TARGET's subtree from its :from sequence to its :seq sequence.
Does nothing when the root already sits at :seq.  The plan is rebuilt from
the notes still under :from, and applied descendants-first, so a rerun after
an interruption finishes only the remaining renames."
  (let* ((file (plist-get target :file))
         (from (plist-get target :from))
         (to (plist-get target :seq))
         (current (denote-retrieve-filename-signature file)))
    (cond
     ((equal current to)
      nil)
     ((not (equal current from))
      (error "Note %s is at %s, expected %s or %s" (plist-get target :id) current from to))
     (t
      (let ((plan (denote-tree--recursive-reseq-plan file to)))
        (denote-tree--apply-reseq-plan (reverse plan))
        (denote-tree--hierarchy-remap-fold-sequence-many
         (seq-map (lambda (pair)
                    (cons (denote-retrieve-filename-signature (car pair)) (cdr pair)))
                  plan))
        (run-hook-with-args 'denote-tree-after-reseq-functions plan))))))

(hitl-plan-register-domain 'denote-tree
  :label "Denote tree"
  :resolve-target #'denote-tree-swap--resolve
  :sanitize-target #'denote-tree-swap--sanitize-target
  :format-target #'denote-tree-swap--format
  :driver #'denote-tree-swap--driver)

(hitl-plan-register-op 'denote-tree 'move
  :label "move subtree"
  :apply (lambda (&rest _) (denote-tree-swap--move hitl-plan-current-target))
  :describe (lambda (&rest _) "move subtree to its target sequence"))

(defun denote-tree-swap--rename (target)
  "Rename only TARGET's note from its :from sequence to its :seq sequence.
Unlike `denote-tree-swap--move' this leaves descendants alone, since a
reseq plan carries one step for each note.  Does nothing when the note
already sits at :seq, so rerunning a step is safe."
  (let* ((file (plist-get target :file))
         (from (plist-get target :from))
         (to (plist-get target :seq))
         (current (denote-retrieve-filename-signature file)))
    (cond
     ((equal current to) nil)
     ((not (equal current from))
      (error "Note %s is at %s, expected %s or %s" (plist-get target :id) current from to))
     (t (denote-tree--apply-reseq-plan (list (cons file to)))))))

(hitl-plan-register-op 'denote-tree 'rename
  :label "rename note"
  :apply (lambda (&rest _) (denote-tree-swap--rename hitl-plan-current-target))
  :describe (lambda (&rest _) "rename note to its target sequence"))

(defun denote-tree-swap--repack (renames)
  "Atomically apply staged repack RENAMES.
Each element of RENAMES is `(ID FROM TO)'.  Entries already at TO are
skipped so reruns are idempotent; any remaining entry not at FROM signals
an error before staging begins."
  (let ((file-plan nil)
        (fold-map nil))
    (dolist (entry renames)
      (pcase-let ((`(,id ,from ,to) entry))
        (let* ((file (or (denote-tree-swap--file-for-id id)
                         (error "Cannot find note for identifier %s" id)))
               (current (denote-retrieve-filename-signature file)))
          (cond
           ((equal current to) nil)
           ((not (equal current from))
            (error "Note %s is at %s, expected %s or %s" id current from to))
           (t
            (push (cons file to) file-plan)
            (push (cons from to) fold-map))))))
    (when file-plan
      (setq file-plan (nreverse file-plan))
      (setq fold-map (nreverse fold-map))
      (denote-tree--hierarchy-remap-fold-sequence-many fold-map)
      (denote-tree--apply-repack-plan file-plan)
      (denote-tree--fix-all-frontmatter-silent)
      (run-hook-with-args 'denote-tree-after-reseq-functions file-plan))))

(defun denote-tree-swap--repack-describe (prefix renames)
  "Return a concise description for repacking RENAMES under PREFIX."
  (let* ((sample (seq-take renames 6))
         (summary (mapconcat (pcase-lambda (`(,_id ,from ,to))
                               (format "%s→%s" from to))
                             sample ", "))
         (more (if (> (length renames) (length sample)) ", ..." "")))
    (format "repack %d file%s under %s: %s%s"
            (length renames)
            (if (= (length renames) 1) "" "s")
            (or prefix "(root)")
            summary more)))

(hitl-plan-register-op 'denote-tree 'repack
  :label "repack children"
  :apply (lambda (_prefix renames) (denote-tree-swap--repack renames))
  :describe #'denote-tree-swap--repack-describe)

(defun denote-tree-swap--driver (plan op steps resolved)
  "Execute PLAN's OP over STEPS with RESOLVED targets."
  (ignore resolved)
  (if (eq (hitl-plan-op-name op) 'repack-item)
      (let* ((all (hitl-plan-steps plan))
             (pending (seq-filter (lambda (step)
                                    (eq (hitl-plan-step-status step) 'pending))
                                  all)))
        (unless (and (= (length pending) (length steps))
                     (seq-every-p (lambda (step)
                                    (memq (hitl-plan-step-status step) '(pending done)))
                                  all))
          (user-error "Repack requires all remaining items; partial execution is unsafe"))
        (let ((inhibit-quit t))
          (denote-tree-swap--repack
           (seq-map (lambda (step)
                      (let ((target (hitl-plan-step-target step)))
                        (list (plist-get target :id) (plist-get target :from)
                              (plist-get target :seq))))
                    pending)))
        (seq-do (lambda (step) (hitl-plan-run-step plan step op)) pending))
    (seq-do (lambda (step) (hitl-plan-run-step plan step op)) steps)))

(hitl-plan-register-op 'denote-tree 'repack-item
  :label "repack note"
  :apply (lambda (&rest _) nil)
  :describe (lambda (&rest _) "repack note"))

(defun denote-tree-swap--redate-from-json (json)
  "Convert JSON object into `(NEW-ID REPO-SCOPE)' for the `redate' op."
  (let ((new-id (denote-tree-swap--json-value
                 json :new_id :new-id 'new_id 'new-id "new_id" "new-id"))
        (repo-scope (denote-tree-swap--json-value
                     json :repo_scope :repo-scope 'repo_scope 'repo-scope
                     "repo_scope" "repo-scope")))
    (list new-id (and repo-scope (not (eq repo-scope :json-false))))))

(defun denote-tree-swap--redate-validate (new-id &optional _repo-scope)
  "Return a problem string when NEW-ID is not a valid Denote identifier."
  (unless (denote-tree-swap--valid-id-p new-id)
    (format "Invalid identifier (expected YYYYMMDDTHHMMSS): %S" new-id)))

(defun denote-tree-swap--redate-apply (new-id &optional repo-scope)
  "Redate `hitl-plan-current-target' to NEW-ID.
When REPO-SCOPE is non-nil (and not `:json-false'), also rewrites links in
git-tracked non-note files.  Returns nil when already at NEW-ID."
  (let* ((file (plist-get hitl-plan-current-target :file))
         (current (denote-retrieve-filename-identifier file))
         (scope (and repo-scope (not (eq repo-scope :json-false)))))
    (if (equal current new-id)
        nil
      (denote-tree-redate file new-id scope))))

(defun denote-tree-swap--redate-describe (new-id &optional repo-scope)
  "Return a short description of redating a note to NEW-ID.
Includes repo scope when REPO-SCOPE is non-nil."
  (format "redate → %s%s"
          new-id
          (if (and repo-scope (not (eq repo-scope :json-false)))
              " (repo)"
            "")))

(hitl-plan-register-op 'denote-tree 'redate
  :label "redate note"
  :queueable t
  :schema '((:name "new_id" :type "string"
                   :description "Target identifier (YYYYMMDDTHHMMSS)")
            (:name "repo_scope" :type "boolean"
                   :description "Also rewrite links in git-tracked non-note files"))
  :from-json #'denote-tree-swap--redate-from-json
  :validate #'denote-tree-swap--redate-validate
  :apply #'denote-tree-swap--redate-apply
  :describe #'denote-tree-swap--redate-describe)

(defun denote-tree-swap--target (file seq to)
  "Return a swap target plist moving FILE (at SEQ) to sequence TO."
  (list :id (denote-retrieve-filename-identifier file) :from seq :seq to))

(defun denote-tree-swap--redate-source-id (source)
  "Resolve redate SOURCE (a Denote identifier or file path) to an identifier."
  (cond
   ((denote-tree-swap--valid-id-p source) source)
   ((stringp source) (denote-retrieve-filename-identifier source))
   (t (user-error "Invalid redate source: %S" source))))

(defun denote-tree-swap--redate-step (entry repo-scope)
  "Build a `redate' hitl step plist from ENTRY and REPO-SCOPE.
ENTRY is a (FILE-OR-ID . NEW-ID) cons pair."
  (let* ((source (car entry))
         (new-id (cdr entry))
         (id (denote-tree-swap--redate-source-id source)))
    (unless (denote-tree-swap--valid-id-p id)
      (user-error "Cannot determine identifier for %S" source))
    (unless (denote-tree-swap--valid-id-p new-id)
      (user-error "Invalid target identifier (expected YYYYMMDDTHHMMSS): %S" new-id))
    (list :op (list 'redate new-id (and repo-scope (not (eq repo-scope :json-false))))
          :target (list :id id :new-id new-id))))

;;;###autoload
(defun denote-tree-redate-create-plan (entries &optional repo-scope description)
  "Return a saved, unexecuted hitl plan that redates ENTRIES.
ENTRIES is a list of (FILE-OR-ID . NEW-ID) pairs.  When REPO-SCOPE is
non-nil, each step also rewrites links in git-tracked non-note files.
DESCRIPTION overrides the default plan summary."
  (let ((scope (and repo-scope (not (eq repo-scope :json-false))))
        (steps (seq-map (lambda (entry)
                          (denote-tree-swap--redate-step entry repo-scope))
                        entries)))
    (hitl-plan-create
     :domain 'denote-tree
     :description (or description
                      (format "Redate %d note%s%s"
                              (length steps)
                              (if (= (length steps) 1) "" "s")
                              (if scope " (repo scope)" "")))
     :execution 'steps
     :steps steps)))

;;;###autoload
(defun denote-tree-redate-review (entries &optional repo-scope description)
  "Open a hitl review buffer for redating ENTRIES and return the plan.
Nothing is renamed until the plan is executed.  See
`denote-tree-redate-create-plan' for ENTRIES, REPO-SCOPE, and DESCRIPTION."
  (require 'hitl-plan-ui)
  (let ((plan (denote-tree-redate-create-plan entries repo-scope description)))
    (hitl-plan-review plan)
    plan))

;;;###autoload
(defun denote-tree-repack-create-plan (repack-plan prefix)
  "Return a saved, unexecuted hitl plan that atomically executes REPACK-PLAN.
REPACK-PLAN is a list of `(FILE . NEW-SEQ)' pairs from
`denote-tree--repack-plan'.  Review one step per file; the batch driver
rejects partial execution and stages every rename together.  PREFIX is
the parent sequence string, or nil for root."
  (unless repack-plan
    (user-error "Nothing to repack for %s" (or prefix "(root)")))
  (let ((steps (seq-map
                (pcase-lambda (`(,file . ,new-seq))
                  (list :id (denote-retrieve-filename-identifier file)
                        :from (denote-retrieve-filename-signature file)
                        :repack t
                        :seq new-seq))
                repack-plan)))
    (hitl-plan-create
     :domain 'denote-tree
     :description (format "Repack %d notes under %s" (length steps) (or prefix "(root)"))
     :execution 'bulk
     :metadata (list :repack t)
     :targets steps
     :ops '(repack-item))))

;;;###autoload
(defun denote-tree-repack-review (repack-plan prefix)
  "Open a hitl review buffer for REPACK-PLAN under PREFIX and return its plan.
The notes are renamed atomically only when the plan is executed from the
review buffer.  See `denote-tree-repack-create-plan' and
`denote-tree-reseq-confirmation'."
  (require 'hitl-plan-ui)
  (let ((plan (denote-tree-repack-create-plan repack-plan prefix)))
    (hitl-plan-review plan)
    plan))

;;;###autoload
(defun denote-tree-reseq-create-plan (reseq-plan operation-verb)
  "Return a saved, unexecuted hitl plan that carries out RESEQ-PLAN.
RESEQ-PLAN is a list of (FILE . NEW-SEQ) pairs from
`denote-tree--recursive-reseq-plan'; it gets one `rename' step per note,
descendants first.  A failed step pauses the plan before later renames.
OPERATION-VERB, such as \"Reparent\", starts the plan's description.
Once steps land, `denote-tree-swap--after-reseq' follows folded sequences
and runs `denote-tree-after-reseq-functions'."
  (hitl-plan-create
   :domain 'denote-tree
   :description (format "%s %d note%s" operation-verb (length reseq-plan)
                        (if (= (length reseq-plan) 1) "" "s"))
   :ops '((rename))
   :execution 'steps
   :metadata (list :reseq t)
   :targets (thread-last reseq-plan
              (seq-map (pcase-lambda (`(,file . ,new-seq))
                         (denote-tree-swap--target
                          file (denote-retrieve-filename-signature file) new-seq)))
              (seq-sort-by (lambda (target)
                             (denote-sequence-depth (plist-get target :from)))
                           #'>))))

;;;###autoload
(defun denote-tree-reseq-review (reseq-plan operation-verb)
  "Open a hitl review buffer for RESEQ-PLAN and return its plan.
The notes are renamed only when the plan is executed from the review
buffer.  See `denote-tree-reseq-create-plan' and
`denote-tree-reseq-confirmation'."
  (require 'hitl-plan-ui)
  (let ((plan (denote-tree-reseq-create-plan reseq-plan operation-verb)))
    (hitl-plan-review plan)
    plan))

(defun denote-tree-swap--after-reseq (_file steps plan)
  "Finish the renames STEPS of reseq PLAN just applied.
Remaps persisted folds from each old sequence to its new one and runs
`denote-tree-after-reseq-functions' once with the renamed (FILE . NEW-SEQ)
pairs.  Ignores plans that are not reseq plans in the `denote-tree' domain."
  (when (and (hitl-plan-in-domain-p plan 'denote-tree)
             (plist-get (hitl-plan-metadata plan) :reseq))
    (let ((targets (seq-map #'hitl-plan-step-target steps)))
      (denote-tree--hierarchy-remap-fold-sequence-many
       (seq-map (lambda (target) (cons (plist-get target :from) (plist-get target :seq)))
                targets))
      (run-hook-with-args
       'denote-tree-after-reseq-functions
       (seq-keep (lambda (target)
                   (when-let* ((file (denote-tree-swap--file-for-id (plist-get target :id))))
                     (cons file (plist-get target :seq))))
                 targets)))))

(add-hook 'hitl-plan-after-apply-functions #'denote-tree-swap--after-reseq)

(defun denote-tree-swap--execute-one (plan)
  "Execute the first step of a newly created swap PLAN and pause it."
  (if (fboundp 'hitl-plan-execute-one)
      (hitl-plan-execute-one plan)
    ;; Older hitl releases provide the step runner but not execute-one.
    (let ((step (car (hitl-plan-steps plan)))
          (inhibit-quit t))
      (setf (hitl-plan-status plan) 'paused)
      (hitl-plan-save plan)
      (hitl-plan-run-step plan step (hitl-plan-step-op step))
      (when quit-flag (setq quit-flag nil))
      (hitl-plan--run-after-apply plan nil)
      (hitl-plan-save plan))))

;;;###autoload
(defun denote-tree-swap-create-plan (file-a file-b)
  "Return a saved, unexecuted swap plan exchanging FILE-A and FILE-B subtrees.
Signal a `user-error' when either note lacks a sequence, both are the same
note, or one is an ancestor of the other.  See `denote-tree-swap'."
  (let ((seq-a (denote-retrieve-filename-signature file-a))
        (seq-b (denote-retrieve-filename-signature file-b)))
    (unless (and seq-a seq-b (denote-sequence-file-p file-a) (denote-sequence-file-p file-b))
      (user-error "Both notes must have a sequence"))
    (when (equal seq-a seq-b)
      (user-error "Cannot swap a note with itself"))
    (when (or (member file-b (denote-sequence-get-all-files-with-prefix seq-a))
              (member file-a (denote-sequence-get-all-files-with-prefix seq-b)))
      (user-error "Cannot swap %s and %s: one contains the other" seq-a seq-b))
    (let ((tmp (denote-sequence-get-new 'parent)))
      (hitl-plan-create
       :domain 'denote-tree
       :description (format "Swap %s and %s" seq-a seq-b)
       :ops '((move))
       :targets (list (denote-tree-swap--target file-a seq-a tmp)
                      (denote-tree-swap--target file-b seq-b seq-a)
                      (denote-tree-swap--target file-a tmp seq-b))))))

;;;###autoload
(defun denote-tree-swap (file-a file-b &optional step)
  "Swap the subtrees rooted at FILE-A and FILE-B, resumably.
The swap runs as a `hitl-plan', so an interruption leaves it paused and
saved; continue with `hitl-plan-resume'.  With prefix argument STEP, run
only the first step and stop, ready to resume with `hitl-plan-resume'."
  (interactive
   (list (denote-tree-target-file "Swap note: " t)
         (denote-tree-target-file "With note: " t)
         current-prefix-arg))
  (let ((plan (denote-tree-swap-create-plan file-a file-b)))
    (if step
        (denote-tree-swap--execute-one plan)
      (hitl-plan-execute plan))
    plan))

(provide 'denote-tree-swap)
;;; denote-tree-swap.el ends here
