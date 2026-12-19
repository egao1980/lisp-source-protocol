(in-package #:lisp-source-protocol/tests)

;;; Corpus: this system's own sources, plus every .lisp/.asd under
;;; $LISP_SOURCE_CORPUS when set (e.g. the whole workspace). Hidden
;;; directories (.qlot, .cl-repository, …) are skipped.

(defun own-files ()
  (let ((root (asdf:system-source-directory "lisp-source-protocol")))
    (append (directory (merge-pathnames "src/*.lisp" root))
            (directory (merge-pathnames "tests/*.lisp" root))
            (directory (merge-pathnames "*.asd" root)))))

(defun hidden-path-p (path)
  (some (lambda (part) (and (stringp part) (plusp (length part)) (char= (char part 0) #\.)))
        (rest (pathname-directory path))))

(defun corpus-files ()
  (let ((extra (uiop:getenv "LISP_SOURCE_CORPUS")))
    (append (own-files)
            (when (and extra (plusp (length extra)))
              (let ((dir (uiop:ensure-directory-pathname extra)))
                (remove-if #'hidden-path-p
                           (append (directory (merge-pathnames "**/*.lisp" dir) :resolve-symlinks nil)
                                   (directory (merge-pathnames "**/*.asd" dir) :resolve-symlinks nil))))))))

(deftest corpus-is-covered
  (let ((files (corpus-files))
        (uncovered '()))
    (dolist (f files)
      (when (first-uncovered (read-source-file f))
        (push (namestring f) uncovered)))
    (ok (plusp (length files)))
    (ok (null uncovered) (format nil "~D files fully covered~@[; not: ~{~A~^, ~}~]"
                                 (length files) (subseq uncovered 0 (min 5 (length uncovered)))))))

(deftest own-sources-read-clean
  (let ((unclean (loop for f in (own-files)
                       unless (parsed-source-clean-p (read-source-file f))
                         collect (namestring f))))
    (ok (null unclean) (format nil "own sources clean~@[; not: ~{~A~^, ~}~]" unclean))))

;;; Mutation: damage one paren inside a top-level form and check the other
;;; top-level forms survive byte-identical.

(defun mutate (string offset kind)
  (ecase kind
    (:delete (concatenate 'string (subseq string 0 offset) (subseq string (1+ offset))))
    (:insert (concatenate 'string (subseq string 0 offset) ")" (subseq string offset)))))

(defun mutation-sites (ps)
  "Offsets of inner parens of multi-line top-level lists: (offset . kind)."
  (let ((sites '())
        (s (source-string (parsed-source-text ps))))
    (dolist (f (parsed-source-forms ps))
      (when (and (eq (node-kind f) :list)
                 (find #\Newline s :start (node-start f) :end (node-end f)))
        (walk-nodes (lambda (n)
                      (when (and (eq (node-kind n) :list) (not (eq n f)))
                        (push (cons (1- (node-end n)) :delete) sites)
                        (push (cons (node-start n) :insert) sites)))
                    (list f))))
    (nreverse sites)))

(defun name-seed (pathname)
  "A sampling seed from PATHNAME's file name."
  (reduce (lambda (a c) (mod (+ (* a 31) (char-code c)) 2147483648))
          (file-namestring pathname) :initial-value 1980))

(deftest mutations-stay-local
  (let ((trials 0) (local 0) (detected 0) (near 0))
    (dolist (f (corpus-files))
      (let* ((string (uiop:read-file-string f))
             (ps (read-source string))
             ;; each file samples its own sites: a new or longer file elsewhere does
             ;; not change which sites this one gets
             (seed (name-seed f)))
        (when (parsed-source-clean-p ps)
          (let ((sites (coerce (mutation-sites ps) 'vector)))
            (dotimes (k (min 10 (length sites)))
              (destructuring-bind (offset . kind) (aref sites (mod (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648)) (length sites)))
                (let* ((owner (find-if (lambda (g) (< (node-start g) offset (node-end g)))
                                       (parsed-source-forms ps)))
                       (mp (read-source (mutate string offset kind)))
                       (mtexts (texts mp))
                       (imbalance (first (parsed-source-imbalances mp))))
                  (incf trials)
                  (when (every (lambda (g) (or (eq g owner)
                                               (member (node-text g) mtexts :test #'string=)))
                               (parsed-source-forms ps))
                    (incf local))
                  (when imbalance
                    (incf detected)
                    (when (<= (abs (- (offset-line-column (parsed-source-text mp)
                                                          (imbalance-fix-position imbalance))
                                      (offset-line-column (parsed-source-text ps) offset)))
                              2)
                      (incf near))))))))))
    (ok (plusp trials))
    (ok (>= (/ local trials) 99/100) (format nil "locality ~D/~D" local trials))
    (ok (>= (/ detected trials) 99/100) (format nil "detected ~D/~D" detected trials))
    (ok (>= (/ near trials) 3/4) (format nil "fix within 2 lines ~D/~D" near trials))))

;;; Random structural operations on clean files: every attempt either yields
;;; a clean, verified result or signals a typed EDIT-ERROR.

(defparameter *random-operations*
  (list (lambda (ps n) (delete-node ps n))
        (lambda (ps n) (wrap-node ps n "progn"))
        (lambda (ps n) (splice-node ps n))
        (lambda (ps n) (raise-node ps n))
        (lambda (ps n) (slurp-forward ps n))
        (lambda (ps n) (slurp-backward ps n))
        (lambda (ps n) (barf-forward ps n))
        (lambda (ps n) (barf-backward ps n))
        (lambda (ps n) (transpose-nodes ps n))
        (lambda (ps n) (insert-after ps n "(inserted 1)"))
        (lambda (ps n) (replace-node ps n "(replaced)"))
        (lambda (ps n) (replace-node ps n (format nil "(when x~%(a)~%(b))")))
        (lambda (ps n) (wrap-node ps n "let ((x 1))"))
        (lambda (ps n) (first (move-node ps n ps (first (parsed-source-forms ps)))))
        (lambda (ps n) (first (move-node ps n ps (car (last (parsed-source-forms ps))) :where :before)))))

(deftest random-operations-keep-files-clean
  (let ((seed 6577) (ok 0) (refused 0) (unclean '()))
    (flet ((next (n) (mod (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648)) n)))
      (dolist (f (corpus-files))
        (let ((ps (read-source-file f))
              (nodes '()))
          (when (parsed-source-clean-p ps)
            (walk-nodes (lambda (n) (when (and (expression-node-p n) (node-parent n)) (push n nodes)))
                        (parsed-source-nodes ps))
            (let ((nodes (coerce nodes 'vector)))
              (dotimes (k (min 20 (length nodes)))
                (let ((node (aref nodes (next (length nodes))))
                      (op (nth (next (length *random-operations*)) *random-operations*)))
                  (handler-case
                      (let ((new (verify-plan (funcall op ps node))))
                        (if (parsed-source-clean-p new)
                            (incf ok)
                            (push (namestring f) unclean)))
                    (edit-error () (incf refused))))))))))
    (ok (plusp ok) (format nil "~D verified, ~D refused" ok refused))
    (ok (null unclean) (format nil "no unclean results~@[: ~{~A~^, ~}~]" (subseq unclean 0 (min 3 (length unclean)))))))

;;; Random inserts and replaces whose code carries comments: a verified
;;; result keeps every comment, the file's and the code's.

(defparameter *commented-operations*
  (list (list (lambda (ps n) (insert-after ps n (format nil "(inserted 2) ; note a~%;; note b")))
              "; note a" ";; note b")
        (list (lambda (ps n) (insert-before ps n (format nil ";; note c~%(inserted 3) ; note d")))
              ";; note c" "; note d")
        (list (lambda (ps n) (replace-node ps n (format nil ";; note e~%(replaced 2) ; note f")))
              ";; note e" "; note f")
        (list (lambda (ps n) (insert-after ps n "#| note g |# (inserted 4)"))
              "#| note g |#"))
  "Edits whose code carries comments, each with the comment texts it writes.")

(defun comment-texts (nodes)
  "Text of every comment under NODES, without a ; comment's newline."
  (let ((texts '()))
    (walk-nodes (lambda (n)
                  (when (member (node-kind n) '(:comment :block-comment))
                    (push (string-right-trim '(#\Newline #\Return) (node-text n)) texts)))
                nodes)
    texts))

(deftest random-commented-edits-keep-comments
  "lisp-source-protocol#11: random edits with comments in their code. A
verified result is clean and holds every comment the file had (but those of
a replaced form) and every comment of the code."
  (let ((seed 2811) (ok 0) (refused 0) (lost '()) (unclean '()))
    (flet ((next (n) (mod (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648)) n)))
      (dolist (f (corpus-files))
        (let ((ps (read-source-file f))
              (nodes '()))
          (when (parsed-source-clean-p ps)
            (walk-nodes (lambda (n) (when (and (expression-node-p n) (node-parent n)) (push n nodes)))
                        (parsed-source-nodes ps))
            (let ((nodes (coerce nodes 'vector)))
              (dotimes (k (min 20 (length nodes)))
                (destructuring-bind (op &rest written) (nth (next (length *commented-operations*)) *commented-operations*)
                  (let* ((node (aref nodes (next (length nodes))))
                         (replaced (and (member ";; note e" written :test #'string=) (comment-texts (list node))))
                         (kept (set-difference (comment-texts (parsed-source-nodes ps)) replaced :test #'string=)))
                    (handler-case
                        (let* ((new (verify-plan (funcall op ps node)))
                               (text (source-string (parsed-source-text new))))
                          (cond ((not (parsed-source-clean-p new)) (push (namestring f) unclean))
                                ((notevery (lambda (c) (search c text)) (append written kept))
                                 (push (namestring f) lost))
                                (t (incf ok))))
                      (edit-error () (incf refused)))))))))))
    (ok (plusp ok) (format nil "~D verified, ~D refused" ok refused))
    (ok (null unclean) (format nil "no unclean results~@[: ~{~A~^, ~}~]" (subseq unclean 0 (min 3 (length unclean)))))
    (ok (null lost) (format nil "no comment lost~@[: ~{~A~^, ~}~]" (subseq lost 0 (min 3 (length lost)))))))
