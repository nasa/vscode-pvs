(in-package :pvs)

;; Fix issue on parsing after starting a pvsio session in server mode
(defmethod parse-file ((fileref string) &optional forced? no-message? typecheck?)
  "Invokes the parser on the given file.  If it has been parsed before, it
is in (current-pvs-files) and its write-date should match that in the
pvs-context.  forced? t says to ignore this, and parse anyway.  no-message?
t means don't give normal progress messages, and typecheck? says whether to
use binfiles."
  (unless *workspace-session* (initialize-workspaces))
  (with-pvs-file (fname) fileref
    (assert (current-pvs-context))
    (let* ((filename (pvs-filename fname))
         (*current-file* filename)
         (file (make-specpath filename))
         (cur-theories (get-theories file)))
      (cond ((not (file-exists-p file))
           (unless no-message?
             (pvs-message "PVS file ~a is not in the current context" filename)))
          ((and (not forced?)
              (gethash filename (current-pvs-files))
              (parsed-file? file))
           (unless no-message?
             (pvs-message "~a is already parsed" filename))
           cur-theories)
          ((and typecheck?
              (null cur-theories)
              (not forced?)
              (check-binfiles filename)
              ;;(valid-binfile? filename)
              (restore-theories filename))
           (let ((theories (get-theories filename)))
             (dolist (th theories)
             (remove-associated-buffers (id th)))
             ;; (assert (parsed-file? filename))
             ;; (assert (every #'parsed? theories))
             (values theories t)))
          ((adt-generated-file? filename)
           (let* ((fe (get-context-file-entry filename))
                (deps (if fe
                        (ce-dependencies fe)
                        (list (adt-generated-file? filename)))))
             (when deps
             (dolist (dep deps)
               (if typecheck?
                   (typecheck-file dep forced? nil nil no-message?)
                   (parse-file dep forced? no-message? typecheck?))))))
          (t (multiple-value-bind (new-theories th-diffs)
               (parse-file* filename file cur-theories forced? typecheck?)
             (assert (every #'datatype-or-module? new-theories))
             (when (eq forced? 'all)
               (parse-importchain new-theories typecheck?))
             (when th-diffs
               (dolist (elt th-diffs)
                 (remove-associated-buffers (id (car th-diffs)))))
             (assert (gethash (pvs-filename filename) (current-pvs-files)))
             (when (and *in-checker*
                      (some #'(lambda (cth)
                              (or (eq cth (current-theory))
                                (memq cth (all-importings (current-theory)))))
                          new-theories))
               (setq *context-modified* t))
             (dolist (sess *all-sessions*)
                   (when (proof-session? sess)
                 (let ((sess-th (module (formula-decl sess))))
                   (when (some #'(lambda (cth)
                               (or (eq cth sess-th)
                                 (memq cth (all-importings sess-th))))
                           new-theories)
                     (prover-step (id sess) "(lisp (setq *context-modified* t))")))))
             (values new-theories nil t)))))))