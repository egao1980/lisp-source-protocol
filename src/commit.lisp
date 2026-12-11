(in-package #:lisp-source-protocol)

;;; Diffs (diff-protocol :text engine) and atomic writes (cl-stack-pathlib)
;;; for verified plans.

(defun unified-diff (old new &key (path "source") (context 2))
  "Unified diff of OLD → NEW strings (line based), CONTEXT lines around each
hunk. Empty string when equal."
  (when (string= old new) (return-from unified-diff ""))
  (let ((d (diff-protocol:compute-diff (diff-protocol:find-diff-engine :text)
                                       old new :context context)))
    (with-output-to-string (out)
      (format out "--- a/~A~%+++ b/~A~%" path path)
      (diff-protocol:render-diff d :unified out))))

(defun write-file-atomically (path string &key expected-hash)
  "Write STRING (UTF-8) to PATH with cl-stack-pathlib: temp file in the same
directory, then rename. EXPECTED-HASH (a pathlib content hash, or :ABSENT)
must still match the file, else CONTENT-HASH-MISMATCH."
  (cl-stack-pathlib:write-text path string :atomic t :expected-hash expected-hash)
  path)

(defclass edit-result ()
  ((plan :initarg :plan :reader edit-result-plan)
   (parsed :initarg :parsed :reader edit-result-parsed
           :documentation "The re-read source after the edit.")
   (diff :initarg :diff :reader edit-result-diff)
   (written :initarg :written :reader edit-result-written-p)))

(defmethod print-object ((r edit-result) stream)
  (print-unreadable-object (r stream :type t)
    (format stream "~(~A~)~:[ (dry run)~;~] → ~A"
            (edit-plan-operation (edit-result-plan r)) (edit-result-written-p r)
            (parsed-source-hash (edit-result-parsed r)))))

(defun commit-plan (plan &key dry-run expected-hash)
  "Verify PLAN, then (unless DRY-RUN) write it to the source's path.
Signals STALE-SOURCE when EXPECTED-HASH or the file on disk no longer
matches the parsed text. Returns an EDIT-RESULT."
  (let* ((parsed (edit-plan-parsed plan))
         (path (parsed-source-path parsed)))
    (check-expected-hash parsed expected-hash)
    (let ((new (verify-plan plan))
          (disk-hash :absent))
      (when (and path (not dry-run) (probe-file path))
        ;; Hash first: a change after this point fails the write below.
        (setf disk-hash (cl-stack-pathlib:content-hash path))
        (let ((on-disk (text-hash (alexandria:read-file-into-string path :external-format :utf-8))))
          (check-expected-hash parsed on-disk)))
      (when (and path (not dry-run))
        (handler-case
            (write-file-atomically path (source-string (parsed-source-text new))
                                   :expected-hash disk-hash)
          (cl-stack-pathlib:content-hash-mismatch ()
            (error 'stale-source
                   :expected (parsed-source-hash parsed)
                   :actual (and (probe-file path)
                                (text-hash (alexandria:read-file-into-string
                                            path :external-format :utf-8)))
                   :path path))))
      (make-instance 'edit-result
                     :plan plan :parsed new :written (and path (not dry-run) t)
                     :diff (unified-diff (source-string (parsed-source-text parsed))
                                         (source-string (parsed-source-text new))
                                         :path (if path (file-namestring path) "source"))))))

(defun squash-plans (plans &key (operation :batch))
  "One plan, against the first plan's source, with the text of PLANS applied
in order. Each later plan must be made against the verified result of the one
before it (VERIFY-PLAN's value). Its one edit spans the text that changed;
its form delta is the sum of theirs. NIL for no plans."
  (when plans
    (let* ((first-parsed (edit-plan-parsed (first plans)))
           (old (source-string (parsed-source-text first-parsed)))
           (new (loop with text = old
                      for plan in plans
                      do (unless (string= text (source-string (parsed-source-text (edit-plan-parsed plan))))
                           (error "squash-plans: ~S is not made against the text the plan before it leaves" plan))
                         (setf text (plan-text plan))
                      finally (return text)))
           (prefix (or (mismatch old new) (length old)))
           (suffix (let ((m (mismatch old new :from-end t)))
                     ;; common tail, not overlapping the common head
                     (min (- (length old) (or m 0)) (- (length old) prefix) (- (length new) prefix)))))
      (make-instance 'edit-plan
                     :parsed first-parsed :operation operation
                     :form-delta (reduce #'+ plans :key #'edit-plan-form-delta)
                     :edits (if (string= old new)
                                '()
                                (list (make-text-edit prefix (- (length old) suffix)
                                                      (subseq new prefix (- (length new) suffix)))))))))
