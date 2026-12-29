(in-package #:lisp-source-protocol/tests)

(deftest-parametrize indent-rules
    ((input expected)
     ;; distinguished arguments and body
     ((lines "(defun foo (x)" "(let ((a 1)" "(b 2))" "(when x" "(print a))" "a))")
      (lines "(defun foo (x)" "  (let ((a 1)" "        (b 2))" "    (when x" "      (print a))" "    a))"))
     ;; function call: align with the first argument, or one past the paren
     ((lines "(list a" "b)") (lines "(list a" "      b)"))
     ((lines "(list" "a b)") (lines "(list" " a b)"))
     ;; keyword/value pairs after a leading argument
     ((lines "(make-instance 'foo :a 1" ":b 2)") (lines "(make-instance 'foo :a 1" "                    :b 2)"))
     ;; data
     ((lines "'(1 2" "3)") (lines "'(1 2" "  3)"))
     ((lines "(:a 1" ":b 2)") (lines "(:a 1" " :b 2)"))
     ;; keyword head in code: like a call, a keyword line like a plist
     ((lines "(:export #:a" "#:b)") (lines "(:export #:a" "         #:b)"))
     ((lines "(defpackage #:p" "(:use #:cl)" "(:export #:a" "#:b))")
      (lines "(defpackage #:p" "  (:use #:cl)" "  (:export #:a" "           #:b))"))
     ((lines "(:report (lambda (c s)" "(f c s)))") (lines "(:report (lambda (c s)" "           (f c s)))"))
     ((lines "((a b)" "(c d))") (lines "((a b)" " (c d))"))
     ;; local definitions and clauses
     ((lines "(flet ((f (x)" "(1+ x)))" "(f 1))") (lines "(flet ((f (x)" "         (1+ x)))" "  (f 1))"))
     ((lines "(handler-case (foo)" "(error (e)" "(print e)))")
      (lines "(handler-case (foo)" "  (error (e)" "    (print e)))"))
     ((lines "(handler-case (foo)" "((or a b) ()" "nil))") (lines "(handler-case (foo)" "  ((or a b) ()" "    nil))"))
     ;; unknown def / with- operators, package prefixes
     ((lines "(define-thing x y" "body)") (lines "(define-thing x y" "  body)"))
     ((lines "(bt2:with-lock-held (l)" "body)") (lines "(bt2:with-lock-held (l)" "  body)"))
     ;; strings, block comments and characters are not disturbed
     ((lines "(defun x ()" "\"doc" "   kept\"" "(f #\\( 1" "2))")
      (lines "(defun x ()" "  \"doc" "   kept\"" "  (f #\\( 1" "     2))"))
     ((lines "(progn" "#| a" "     b |#" "(f))") (lines "(progn" "  #| a" "     b |#" "  (f))"))
     ;; (:method …) options of defgeneric indent like defmethod
     ((lines "(defgeneric area (shape)" "(:documentation \"x\")" "(:method ((s square))" "(* (side s) (side s))))")
      (lines "(defgeneric area (shape)" "  (:documentation \"x\")" "  (:method ((s square))" "    (* (side s) (side s))))"))
     ((lines "(defgeneric area (shape)" "(:method" "((s square))" "(side s)))")
      (lines "(defgeneric area (shape)" "  (:method" "      ((s square))" "    (side s)))"))
     ((lines "(cl:defgeneric f (x)" "(:method ((x t)) (declare (ignore x))" "nil))")
      (lines "(cl:defgeneric f (x)" "  (:method ((x t)) (declare (ignore x))" "    nil))"))
     ;; elsewhere a (:method …) list is data
     ((lines "(list (:method a" "b))") (lines "(list (:method a" "               b))"))
     ;; CFFI definers: the name is the one distinguished argument
     ((lines "(defcstruct foo" ";; doc" "(a :pointer)" "(b :int))")
      (lines "(defcstruct foo" "  ;; doc" "  (a :pointer)" "  (b :int))"))
     ((lines "(defcfun (\"f\" %f) :int" "(x :int))") (lines "(defcfun (\"f\" %f) :int" "  (x :int))"))
     ;; LOOP keeps its clause layout
     ((lines "(loop for x in y" "      when x" "        collect x)") (lines "(loop for x in y" "      when x" "        collect x)")))
  (ok (equal (indent-code input) expected)))

(deftest-parametrize test-definers-indent-like-defun
    ;; lisp-mcp#81: FiveAM TEST and friends take their body at 2
    ((input expected)
     ((lines "(test name" "(is (= 1 1))" "(is t))") (lines "(test name" "  (is (= 1 1))" "  (is t))"))
     ((lines "(fiveam:test name" "(is t))") (lines "(fiveam:test name" "  (is t))"))
     ((lines "(5am:test name" "(is t))") (lines "(5am:test name" "  (is t))"))
     ((lines "(1+ a" "b)") (lines "(1+ a" "    b)"))
     ((lines "(1 2" "3)") (lines "(1 2" " 3)"))
     ((lines "(define-test name" "(is = 1 1))") (lines "(define-test name" "  (is = 1 1))"))
     ((lines "(def-suite s" ":description \"x\")") (lines "(def-suite s" "  :description \"x\")")))
  (ok (equal (let ((*indentation* (make-hash-table :test #'equal)))
               (reset-indentation)
               (indent-code input))
             expected)))

;;; #17: what SLIME does (Emacs 29 + slime-cl-indent.el, indent-region on the
;;; flush-left input; outputs copied from that oracle).
(deftest-parametrize slime-lambda-lists-and-specials
    ((input expected)
     :ids ("defun-after-key" "defun-plain" "defun-keyword-line" "destructuring-bind"
           "multiple-value-bind" "defmacro-body" "lambda-optional" "defmethod-qualifier"
           "unwind-protect" "named-lambda")
     ((lines "(defun f (a &key (b 1)" "(c 2))" "(foo))")
      (lines "(defun f (a &key (b 1)" "              (c 2))" "  (foo))"))
     ((lines "(defun g (a b" "c)" "(foo))")
      (lines "(defun g (a b" "          c)" "  (foo))"))
     ((lines "(defun k (a" "&optional b" "c)" "a)")
      (lines "(defun k (a" "          &optional b" "            c)" "  a)"))
     ((lines "(destructuring-bind (a b" "c) list" "(foo))")
      (lines "(destructuring-bind (a b" "                     c) list" "  (foo))"))
     ((lines "(multiple-value-bind (a b" "c) (values)" "a)")
      (lines "(multiple-value-bind (a b" "                      c) (values)" "  a)"))
     ((lines "(defmacro m ((a b) &body" "body)" "body)")
      (lines "(defmacro m ((a b) &body" "                     body)" "  body)"))
     ((lines "(lambda (x &optional" "y)" "x)")
      (lines "(lambda (x &optional" "             y)" "  x)"))
     ((lines "(defmethod h :around ((a integer)" "b)" "a)")
      (lines "(defmethod h :around ((a integer)" "                      b)" "  a)"))
     ((lines "(unwind-protect" "(foo)" "(cleanup))")
      (lines "(unwind-protect" "     (foo)" "  (cleanup))"))
     ((lines "(named-lambda walk (x)" "(print x))")
      (lines "(named-lambda walk (x)" "  (print x))")))
  (ok (equal expected (indent-code input)) (indent-code input)))

(deftest-parametrize parameter-init-forms-are-code
    ((input expected)
     :ids ("key-multiple-value-bind" "optional-let" "aux-call")
     ;; #34: the init form of an &optional / &key / &aux parameter indents as code
     ((lines "(defun f (directory &key (command 1)" "(cl-repo (multiple-value-bind (path found)"
             "(find-program \"x\")" "(and found path))))" "directory)")
      (lines "(defun f (directory &key (command 1)"
             "                      (cl-repo (multiple-value-bind (path found)"
             "                                   (find-program \"x\")"
             "                                 (and found path))))"
             "  directory)"))
     ((lines "(lambda (a &optional (x (let ((y 1))" "y)))" "x)")
      (lines "(lambda (a &optional (x (let ((y 1))" "                          y)))" "  x)"))
     ;; a destructuring parameter before any keyword stays a lambda list
     ((lines "(defmacro m ((a" "b) &aux (e (f" "g)))" "a)")
      (lines "(defmacro m ((a" "              b) &aux (e (f" "                          g)))" "  a)")))
  (ok (equal (indent-code input) expected))
  (ok (equal (indent-code expected) expected) "idempotent"))

;;; #21: LOOP clauses on flush-left input, as SLIME's lisp-indent-loop
;;; (slime-cl-indent.el, default lisp-loop-* settings). Expected outputs
;;; traced by hand through common-lisp-indent-loop-macro-1 (no Emacs on the
;;; build host); each comment names the rule that places the line.
(deftest-parametrize slime-loop-clauses
    ((input expected)
     :ids ("do-body" "do-ends-line" "do-alone" "when-and" "indented-subclause" "simple"
           "simple-split" "loop-ends-line" "in-defun" "comment-in-body" "if-else-finally"
           "being-using" "nested-body-form")
     ;; clauses under the first; forms after DO line up past it
     ((lines "(loop for x in list" "do (print x)" "(incf n))")
      (lines "(loop for x in list" "      do (print x)" "         (incf n))"))
     ;; DO ends the line: 2 past that line's indentation
     ((lines "(loop for x in list do" "(print x))")
      (lines "(loop for x in list do" "  (print x))"))
     ;; DO alone on its line: lisp-loop-body-forms-indentation 3 past it
     ((lines "(loop for x in list" "do" "(print x))")
      (lines "(loop for x in list" "      do" "         (print x))"))
     ;; WHEN indents its clause 2; AND takes the column of the clause above
     ((lines "(loop for x in list" "when (evenp x)" "collect x" "and do (print x))")
      (lines "(loop for x in list" "      when (evenp x)" "        collect x" "        and do (print x))"))
     ;; IN / USING / … go 2 past the clause they continue
     ((lines "(loop for x" "in list" "collect x)")
      (lines "(loop for x" "        in list" "      collect x)"))
     ;; simple loop: forms line up with the first one, or 2 in when split
     ((lines "(loop (foo)" "(bar))") (lines "(loop (foo)" "      (bar))"))
     ((lines "(loop" "(foo)" "(bar))") (lines "(loop" "  (foo)" "  (bar))"))
     ;; "(loop" ends its line: clauses 2 in
     ((lines "(loop" "for x in list" "collect x)") (lines "(loop" "  for x in list" "  collect x)"))
     ((lines "(defun f (list)" "(loop for x in list" "collect x))")
      (lines "(defun f (list)" "  (loop for x in list" "        collect x))"))
     ;; a ;; line in a DO body goes with the body
     ((lines "(loop for x in list" "do (print x)" ";; note" "(foo))")
      (lines "(loop for x in list" "      do (print x)" "         ;; note" "         (foo))"))
     ((lines "(loop for x in list" "if (evenp x)" "collect x into evens" "else" "collect x into odds"
             "finally (return (values evens odds)))")
      (lines "(loop for x in list" "      if (evenp x)" "        collect x into evens" "      else"
             "        collect x into odds" "      finally (return (values evens odds)))"))
     ((lines "(loop for k being the hash-keys of table" "using (hash-value v)" "collect (cons k v))")
      (lines "(loop for k being the hash-keys of table" "        using (hash-value v)" "      collect (cons k v))"))
     ((lines "(loop for x in list" "do (when x" "(print x))" "(foo))")
      (lines "(loop for x in list" "      do (when x" "           (print x))" "         (foo))")))
  (ok (equal expected (indent-code input)) (indent-code input)))

(deftest loop-layout-kept-when-not-flush-left
  ;; clauses right of the paren in the input: the input's layout is kept
  (ok (equal (indent-code (lines "(loop for x in y" "   do (f x)" "      (g x))"))
             (lines "(loop for x in y" "   do (f x)" "      (g x))")))
  ;; a moved form: same layout at the new column
  (ok (equal (indent-code (lines "(loop for x in y" "   do (f x))") :column 4 :input-column 0)
             (lines "(loop for x in y" "       do (f x))"))))

(deftest comment-column
  (let ((input (lines "(defun f ()" "; single" ";; double" "    ;;; triple" "(foo)) ; trailing")))
    ;; default: comment lines indent like code
    (ok (equal (indent-code input)
               (lines "(defun f ()" "  ; single" "  ;; double" "  ;;; triple" "  (foo)) ; trailing")))
    ;; Emacs lisp-indent-line: ; to comment-column, ;;; kept, ;; like code
    (let ((*comment-column* 40))
      (ok (equal (indent-code input)
                 (lines "(defun f ()" (concatenate 'string (make-string 40 :initial-element #\Space) "; single") "  ;; double" "    ;;; triple"
                        "  (foo)) ; trailing"))))))

(deftest indent-at-a-column
  (ok (equal (indent-code (lines "(when x" "(f))") :column 4) (lines "(when x" "      (f))")))
  ;; LOOP clauses move with the form
  (ok (equal (indent-code (lines "(loop for x in y" "      collect x)") :column 2 :input-column 0)
             (lines "(loop for x in y" "        collect x)"))))

(deftest set-indentation-specs
  (unwind-protect
       (progn
         (set-indentation "my-macro" '(4 4 &body))
         (ok (eql 2 (operator-indentation "pkg:my-macro")))
         (ok (equal (indent-code (lines "(my-macro a b" "c)")) (lines "(my-macro a b" "  c)")))
         (set-indentation "my-macro" nil)
         (ok (null (operator-indentation "my-macro"))))
    (reset-indentation)))

(deftest learn-indentation-from-defmacro
  (unwind-protect
       (let ((ps (read-source (lines "(defmacro define-widget (name (&key size) &body body) nil)"
                                     "(defmacro plain (a b) nil)"))))
         (ok (= 1 (learn-indentation (list ps))))
         (ok (eql 2 (operator-indentation "define-widget")))
         (ok (equal (indent-code (lines "(define-widget w (:size 1)" "(draw))"))
                    (lines "(define-widget w (:size 1)" "  (draw))"))))
    (reset-indentation)))

;; #30: a learned macro applies where its name resolves to it, not to a
;; same-named function (or macro) of another package
(deftest learned-indentation-is-per-package
  (unwind-protect
       (let ((alpha (read-source (lines "(defpackage #:alpha (:use #:cl) (:export #:json-object))"
                                        "(in-package #:alpha)"
                                        "(defmacro json-object (&body entries) `(list ,@entries))")))
             (beta (read-source (lines "(defpackage #:beta (:use #:cl) (:local-nicknames (#:a #:alpha)))"
                                       "(in-package #:beta)"
                                       "(defun json-object (&rest kvs) kvs)")))
             (gamma (read-source (lines "(defpackage #:gamma (:use #:cl #:alpha))")))
             (delta (read-source (lines "(defpackage #:delta (:use #:cl))"
                                        "(in-package #:delta)"
                                        "(defmacro json-object (name &body entries) `(list ,name ,@entries))")))
             (call (lines "(json-object \"a\" 1" "\"b\" 2)"))
             (aligned (lines "(json-object \"a\" 1" "             \"b\" 2)"))
             (body (lines "(json-object \"a\" 1" "  \"b\" 2)"))
             (one-arg (lines "(json-object" "    \"a\"" "  \"b\" 2)")))
         (ok (= 2 (learn-indentation (list alpha beta gamma delta))))
         (ok (eql 0 (operator-indentation "json-object" "ALPHA")))
         (ok (null (operator-indentation "json-object" "BETA")))
         (ok (eql 0 (operator-indentation "json-object" "GAMMA")) "used package")
         (ok (eql 0 (operator-indentation "a:json-object" "BETA")) "local nickname")
         (ok (eql 1 (operator-indentation "json-object" "DELTA")))
         (ok (null (operator-indentation "json-object" "OTHER")))
         (ok (eql 0 (operator-indentation "json-object" nil)) "no package: bare name")
         ;; each package indents its own way, and the result is a fixed point
         (loop for (package input expected) in (list (list "BETA" call aligned) (list "ALPHA" call body)
                                                     (list "DELTA" (lines "(json-object" "\"a\"" "\"b\" 2)") one-arg))
               do (let ((*indentation-package* package))
                    (ok (equal (indent-code input) expected) package)
                    (ok (equal (indent-code expected) expected) package)))
         ;; edits take the package from the file's IN-PACKAGE
         (flet ((edit (package)
                  (run-op (lines (format nil "(in-package #:~A)" package) "(defun f ()" "  (old))")
                          '(1 3) #'replace-node call)))
           (ok (equal (edit "beta")
                      (lines "(in-package #:beta)" "(defun f ()"
                             "  (json-object \"a\" 1" "               \"b\" 2))")))
           (ok (equal (edit "alpha")
                      (lines "(in-package #:alpha)" "(defun f ()"
                             "  (json-object \"a\" 1" "    \"b\" 2))")))))
    (reset-indentation)))

;; #59: *INDENTATION* keeps the packages of earlier calls, not their sources
(deftest learn-indentation-in-steps
  (let ((packages (list (read-source "(defpackage :alpha (:use :cl) (:export :guarded))")
                        (read-source "(defpackage :beta (:use :cl :alpha))")))
        (macros (read-source "(in-package :alpha) (defmacro guarded (x &body body) `(progn ,x ,@body))")))
    (flet ((learned ()
             (list (operator-indentation "guarded" "ALPHA") (operator-indentation "guarded" "BETA")
                   (operator-indentation "guarded" "GAMMA"))))
      (let ((*indentation* (make-hash-table :test #'equal)))
        (reset-indentation)
        (dolist (ps packages) (ok (= 0 (learn-indentation (list ps)))))
        (ok (= 1 (learn-indentation (list macros))))
        (ok (equal '(1 1 nil) (learned))))
      (let ((*indentation* (make-hash-table :test #'equal))
            (model (build-package-model packages)))
        (reset-indentation)
        (ok (= 1 (learn-indentation (list macros) :packages model)))
        (ok (equal '(1 1 nil) (learned)))
        ;; the model given is only read
        (learn-indentation (list (read-source "(defpackage :gamma (:use :alpha))")))
        (ok (equal '(1 1 1) (learned)))
        (ok (null (find-package-info model "GAMMA")))))))

(deftest edits-reindent-inserted-code
  (ok (equal (run-op (lines "(defun f ()" "  (old))") '(0 3) #'replace-node
                     (lines "(when x" "(foo)" "(bar))"))
             (lines "(defun f ()" "  (when x" "    (foo)" "    (bar)))")))
  ;; a multi-line form goes on its own line, as the body of the new head
  (ok (equal (run-op (lines "(defun f ()" "  (foo a" "       b))") '(0 3) #'wrap-node "when x")
             (lines "(defun f ()" "  (when x" "    (foo a" "         b)))")))
  (ok (equal (run-op (lines "(defun f ()" "  (foo a b))") '(0 3) #'wrap-node "when x")
             (lines "(defun f ()" "  (when x (foo a b)))")))
  (ok (equal (run-op (lines "(defun g (x)" "  \"Doc." "line two.\"" "  x)") '(0) #'wrap-node
                     "eval-when (:compile-toplevel :load-toplevel :execute)")
             (lines "(eval-when (:compile-toplevel :load-toplevel :execute)"
                    "  (defun g (x)" "    \"Doc." "line two.\"" "    x))")))
  (ok (equal (let ((*reindent* nil))
               (run-op (lines "(defun f ()" "  (old))") '(0 3) #'replace-node (lines "(a" " b)")))
             (lines "(defun f ()" "  (a" "   b))"))))

(defun move-text (source from to where)
  (let* ((ps (read-source source))
         (plans (move-node ps (node-at-path ps from) ps (node-at-path ps to) :where where)))
    (ok (= 1 (length plans)))
    (source-string (parsed-source-text (verify-plan (first plans))))))

(deftest-parametrize move-within-a-file
    ((source from to where expected)
     ("(a b c d)" '(0 1) '(0 3) :after "(a c d b)")
     ("(a b c d)" '(0 3) '(0 1) :before "(a d b c)")
     ("(a b c d)" '(0 1) '(0 2) :before "(a b c d)")
     ("(a (b c) d)" '(0 2) '(0 1 1) :after "(a (b c d))")
     ((lines "(defun a ()" "  1)" "" "(defun b ()" "  2)")
      '(0) '(1) :after
      (lines "(defun b ()" "  2)" "" "(defun a ()" "  1)"))
     ((lines ";; about a" "(a)" "" "(b)") '(0) '(1) :after (lines "(b)" "" ";; about a" "(a)"))
     ((lines "(b)" "" ";; about a" "(a)") '(1) '(0) :before (lines ";; about a" "(a)" "" "(b)"))
     ((lines "(let ()" "  (when x" "    (f)))" "(g)")
      '(0 2) '(1) :after
      (lines "(let ())" "(g)" "" "(when x" "  (f))")))
  (ok (equal (move-text source from to where) expected)))

(deftest move-between-files
  (let* ((a (read-source (lines "(in-package :x)" "" "(defun f ()" "  (g))" "" "(defun h () 1)") :path "a.lisp"))
         (b (read-source (lines "(in-package :x)" "" "(defun z () 0)") :path "b.lisp"))
         (plans (move-node a (node-at-path a '(1)) b (node-at-path b '(1)))))
    (ok (= 2 (length plans)))
    (ok (equal (source-string (parsed-source-text (verify-plan (first plans))))
               (lines "(in-package :x)" "" "(defun h () 1)")))
    (ok (equal (source-string (parsed-source-text (verify-plan (second plans))))
               (lines "(in-package :x)" "" "(defun z () 0)" "" "(defun f ()" "  (g))")))))

(deftest move-refuses-nonsense
  (let ((ps (read-source "(a (b c) d)")))
    (ok (signals (move-node ps (node-at-path ps '(0 1)) ps (node-at-path ps '(0 1 1)))
                 'edit-not-applicable))
    (ok (signals (move-node ps (node-at-path ps '(0 1)) ps (node-at-path ps '(0 1)))
                 'edit-not-applicable))))
