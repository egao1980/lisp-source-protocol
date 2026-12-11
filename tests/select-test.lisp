(in-package #:lisp-source-protocol/tests)

;;; Selectors (0.3.0)

(defparameter *select-source*
  (lines "(in-package :demo)"
         "(defmacro with-thing ((var) &body body) `(let ((,var 1)) ,@body))"
         "(defun foo (a b)"
         "  \"Doc.\""
         "  (declare (ignore b))"
         "  (let ((x 1) (y 2))"
         "    (setf a x)"
         "    (setf a y))"
         "  (flet ((h (q) (declare (type fixnum q)) (* q 2)))"
         "    (h a)))"
         "(defmethod area ((c circle)) (* pi (r c) (r c)))"
         "(defmethod area ((s square)) (* (side s) (side s)))"
         "(with-upgradability ()"
         "  (defun upgrade-asdf () 1)"
         "  (defun bar () (handler-case (foo) (error (e) (print e) nil))))"
         "(with-thing (z) (defun inner () z) (print z))"
         "(defsystem \"x\" :version \"1\" :depends-on (\"a\" \"b\"))"
         "(defclass point () ((x :initarg :x) (y :initarg :y)) (:documentation \"P\"))"))

(defun select-text (selector &optional (source *select-source*))
  (node-text (locate (read-source source) selector)))

(defmacro with-project-macros ((ps) &body body)
  "BODY with the &body macros of PS learned, the indentation table restored after."
  `(unwind-protect (progn (learn-indentation (list ,ps)) ,@body)
     (reset-indentation)))

(deftest-parametrize select-steps
    ((selector expected)
     ;; head, definition, *, (x …), keyword, string
     ("defun foo/let" "(let ((x 1) (y 2))")
     ("defun foo/let/setf" nil)
     ("defun foo/let/setf[2]" "(setf a y)")
     ("defun foo//setf[1]" "(setf a x)")
     ("defun foo//setf[last]" "(setf a y)")
     ("defun foo//setf[-2]" "(setf a x)")
     ("defun foo/*[-1]" "(flet ")
     ("defun foo/*[1]" "defun")
     ("defclass point/(x …)" "(x :initarg :x)")
     ("defclass point/(y ...)" "(y :initarg :y)")
     ("defun foo//let/(y …)" "(y 2)")
     ("defsystem \"x\"/:depends-on" "(\"a\" \"b\")")
     ("defsystem \"x\"/:depends-on/\"b\"" "\"b\"")
     ("defmethod area (square)" "(defmethod area ((s square))")
     ("defmethod area (circle)//r[2]" "(r c)")
     ;; roles
     ("defun foo/@doc" "\"Doc.\"")
     ("defun foo/@decls" "(declare (ignore b))")
     ("defun foo/@args" "(a b)")
     ("defun foo/@body[1]" "(let ")
     ("defun foo/@body[2]" "(flet ")
     ("defun foo/let/@args" "((x 1) (y 2))")
     ("defun foo/let/@body[-1]" "(setf a y)")
     ("defun foo/flet/@body[1]" "(h a)")
     ("defun foo/flet/@args/h/@decls" "(declare (type fixnum q))")
     ("defun foo/flet/@args/(h …)/@body" "(* q 2)")
     ("defmethod area (circle)/@args" "((c circle))")
     ("defun bar//handler-case/@body" "(foo)")
     ("defun bar//handler-case/(error …)/@args" "(e)")
     ("defun bar//handler-case/(error …)/@body[1]" "(print e)")
     ("defclass point/@doc" "\"P\"")
     ("defclass point/@body[2]" "(y :initarg :y)")
     ;; #27: definitions inside a wrapper
     ("//defun upgrade-asdf" "(defun upgrade-asdf")
     ("defun upgrade-asdf" "(defun upgrade-asdf")
     ("with-upgradability/defun bar" "(defun bar")
     ("//print~L15" "(print e)"))
  (let ((ps (read-source *select-source*)))
    (if expected
        (ok (eql 0 (search expected (node-text (locate ps selector)))) selector)
        (ok (signals (locate ps selector) 'ambiguous-locator) selector))))

(deftest select-project-body-macro
  (let ((ps (read-source *select-source*)))
    (with-project-macros (ps)
      (ok (string= (node-text (locate ps "with-thing/@args")) "(z)"))
      (ok (string= (node-text (locate ps "with-thing/@body[-1]")) "(print z)"))
      (ok (string= (node-text (locate ps "defun inner")) "(defun inner () z)"))
      (ok (member "INNER" (mapcar #'outline-entry-name (outline ps)) :test #'equal)))))

(deftest outline-descends-into-wrappers
  (let ((names (mapcar #'outline-entry-name (outline (read-source *select-source*)))))
    (ok (member "UPGRADE-ASDF" names :test #'equal))
    (ok (member "BAR" names :test #'equal))))

(deftest select-near-line
  (let* ((source (lines "(defun a ()" "  (log 1)" "" "" "  (log 2)" "" "" "  (log 3))"))
         (ps (read-source source)))
    (ok (signals (locate ps "defun a/log") 'ambiguous-locator))
    (ok (string= (node-text (locate ps "defun a/log~L5")) "(log 2)"))
    (ok (string= (node-text (locate ps "defun a/log~L99")) "(log 3)"))
    (ok (string= (node-text (locate ps "defun a/log[1]~L8")) "(log 1)") "an exact match ignores the hint")
    ;; an earlier edit moved (log 2) from line 5 to 6: line 5 still picks it
    (let ((shifted (verify-plan (insert-before ps (locate ps "defun a/log[1]") "(note 0)"))))
      (ok (= 6 (nth-value 0 (lisp-source-protocol::node-line (locate shifted "defun a/log[2]")))))
      (ok (string= (node-text (locate shifted "defun a/log~L5")) "(log 2)")))))

(defun insert-text (source selector where code)
  (let ((ps (read-source source)))
    (multiple-value-bind (anchor side) (insertion-point ps selector where)
      (source-string (parsed-source-text (verify-plan (insert-at ps anchor side code)))))))

(deftest select-where-first-last
  (let ((source (lines "(defun f (x)" "  \"Doc.\"" "  (declare (ignore x))" "  (a)" "  (b))")))
    (ok (search (lines "  (declare (ignore x))" "  (z)" "  (a)")
                (insert-text source "defun f/@body" :first "(z)")))
    (ok (search (lines "  (b)" "  (z))") (insert-text source "defun f/@body" :last "(z)")))
    (ok (search "(x y)" (insert-text source "defun f/@args" :last "y")))
    (ok (search "(w x)" (insert-text source "defun f/@args" :first "w"))))
  ;; empty body: right after the lambda list / declarations
  (ok (search "(defun g () (z))" (insert-text "(defun g ())" "defun g/@body" :last "(z)")))
  (ok (search "(defun g (q))" (insert-text "(defun g ())" "defun g/@args" :first "q"))
      "an empty @args takes the code inside")
  ;; plain list: first right after the head, last after the last element
  (ok (search "(list z 1 2)" (insert-text "(list 1 2)" "list" :first "z")))
  (ok (search "(list 1 2 z)" (insert-text "(list 1 2)" "list" :last "z")))
  (ok (search "(list z)" (insert-text "(list)" "list" :first "z"))))

(deftest select-errors-name-the-step
  (let ((ps (read-source *select-source*)))
    (flet ((message (selector)
             (handler-case (progn (locate ps selector) nil)
               (locator-not-found (c)
                 (values (princ-to-string c) (locator-not-found-step c))))))
      (multiple-value-bind (text step) (message "defun foo//setq")
        (ok (eql step 2))
        (ok (search "step 2 (//setq)" text))
        (ok (search "defun foo//setf[1]" text)))
      (multiple-value-bind (text step) (message "defun fooo/let")
        (ok (eql step 1))
        (ok (search "close: defun foo" text)))
      (ok (search "defun foo/let" (message "defun foo/let[3]")) "an index miss lists the matches"))
    (ok (signals (parse-selector "defun foo/@nope") 'bad-selector))
    (ok (signals (parse-selector "defun foo//@body") 'bad-selector))
    (ok (signals (parse-selector "defun foo/let[0]") 'bad-selector))
    (let ((c (handler-case (locate ps "defmethod area") (ambiguous-locator (c) c))))
      (ok (search "defmethod area (circle)" (princ-to-string c))))))

(deftest-parametrize select-canonical-form
    ((selector canonical)
     ("defun foo//setf[2]" "defun foo//setf[2]")
     ("defun foo/@args" "defun foo/@args")
     ("defun foo/@doc" "defun foo/@doc")
     ("line:17" "defsystem \"x\"")
     ("defsystem \"x\"/:depends-on" "defsystem \"x\"/:depends-on")
     ("defmethod area (circle)" "defmethod area (circle)")
     ("//defun upgrade-asdf" "defun upgrade-asdf"))
  (let ((ps (read-source *select-source*)))
    (ok (equal (node-selector (if (find #\: selector :end (min 5 (length selector)))
                                  (locate ps (list :line (parse-integer selector :start 5)))
                                  (locate ps selector)))
               canonical)
        selector)))

(deftest node-selector-indexes-duplicate-definitions
  (let ((ps (read-source (lines "#+sbcl (defun impl () 1)" "#-sbcl (defun impl () 2)"))))
    (ok (equal (node-selector (locate ps '(:path 1 1))) "defun impl[2]"))))

(deftest node-selector-round-trips-over-the-corpus
  (let ((checked 0) (failed '()))
    (dolist (f (corpus-files))
      (let ((ps (read-source-file f)))
        (walk-nodes (lambda (n)
                      (let ((selector (node-selector n)))
                        (when selector
                          (incf checked)
                          (let ((back (handler-case (locate ps selector) (error () nil))))
                            (unless (and (eq back n) (equal (node-selector back) selector))
                              (push (format nil "~A: ~A" (file-namestring f) selector) failed))))))
                    (parsed-source-forms ps))))
    (ok (> checked 1000))
    (ok (null failed) (format nil "~D selectors round-trip~@[; not: ~{~A~^, ~}~]"
                              checked (subseq failed 0 (min 5 (length failed)))))))

(deftest old-locators-unchanged
  (let ((ps (read-source *select-source*)))
    (ok (eq (locate ps '(:definition "defun" "foo")) (locate ps "defun foo")))
    (ok (eq (locate ps '(:definition "defmethod" "area" "(circle)")) (locate ps "defmethod area (circle)")))
    (ok (eq (locate ps '(:definition "defun" "upgrade-asdf")) (locate ps "//defun upgrade-asdf")))
    (ok (eq (locate ps '(:either (:definition "defun" "nope") (:path 2))) (locate ps '(:path 2))))))
