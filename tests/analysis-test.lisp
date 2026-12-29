(in-package #:lisp-source-protocol/tests)

(defparameter *pkg-source*
  (lines "(defpackage #:demo.core"
         "  (:use #:cl)"
         "  (:nicknames #:dc)"
         "  (:export #:frob #:widget #:widget-size #:+limit+ #:ghost))"
         "(defpackage #:demo.app"
         "  (:use #:cl #:demo.core)"
         "  (:import-from #:alexandria #:when-let)"
         "  (:shadow #:list)"
         "  (:local-nicknames (#:core #:demo.core)))"
         "(in-package #:demo.core)"
         "(defun frob (x) \"Frob X.\" x)"
         "(defclass widget () ((size :accessor widget-size)))"
         "(unless (boundp '+limit+) (defconstant +limit+ 3))"))

(defparameter *app-source*
  (lines "(in-package #:demo.app)"
         "(defun run () (frob 1) (core:frob 2) (dc:frob 3) (demo.core::frob 4) (when-let ((x 1)) x) (list 1))"))

(defun demo-model ()
  (let ((core (read-source *pkg-source*))
        (app (read-source *app-source*)))
    (values (build-package-model (list core app)) core app)))

(deftest-parametrize resolve-tokens
    ((text package expected-home)
     ("frob" "DEMO.APP" "DEMO.CORE")
     ("core:frob" "DEMO.APP" "DEMO.CORE")
     ("dc:frob" "DEMO.APP" "DEMO.CORE")
     ("when-let" "DEMO.APP" "ALEXANDRIA")
     ("list" "DEMO.APP" "DEMO.APP")
     ("car" "DEMO.APP" "COMMON-LISP")
     ("unknown" "DEMO.APP" "DEMO.APP")
     (":kw" "DEMO.APP" "KEYWORD"))
  (let* ((model (demo-model))
         (token (node-value (first (parsed-source-forms (read-source text))))))
    (ok (equal (resolve-symbol-token model token package) expected-home))))

(deftest package-at-tracks-in-package
  (let* ((ps (read-source (lines "(defun a ())" "(in-package :foo)" "(defun b ())")))
         (forms (parsed-source-forms ps)))
    (ok (equal (package-at ps (node-start (first forms))) "COMMON-LISP-USER"))
    (ok (equal (package-at ps (node-start (third forms))) "FOO"))))

(deftest references-across-files
  (multiple-value-bind (model core app) (demo-model)
    (let ((refs (find-references model "demo.core" "frob" (list core app))))
      ;; the export, the defun name, and four calls in RUN
      (ok (= 6 (length refs)))
      (ok (= 4 (count app refs :key #'car))))
    (ok (= 1 (length (find-definitions model "DC" "FROB" (list core app)))))
    (ok (null (find-references model "DEMO.APP" "FROB" (list core app))))))

(defun lint-kinds (source &rest args)
  (mapcar #'diagnostic-kind (apply #'lint (read-source source) args)))

(deftest-parametrize unused-variable
    ((source unused-count)
     ("(defun f (a b) a)" 1)
     ("(defun f (a b) (declare (ignore b)) a)" 0)
     ("(defun f (&key (a 1 a-p)) a)" 1)
     ("(let ((x 1) (y 2)) x)" 1)
     ("(let* ((x 1) (y x)) y)" 0)
     ("(let ((*print-base* 16)) (print 1))" 0)
     ("(defmethod m ((a t) b) 1)" 0)
     ("(flet ((g (u) 1)) (g 2))" 1)
     ("(destructuring-bind (a (b c)) l (list a b))" 1)
     ("(multiple-value-bind (q r) (floor 7 2) q)" 1)
     ("'(let ((x 1)) 2)" 0)
     ("`(let ((x 1)) ,y)" 0))
  (ok (= unused-count (count :unused-variable (lint-kinds source :rules '(:unused-variable))))))

(deftest exports-and-docstrings
  (multiple-value-bind (model core) (demo-model)
    (let ((kinds (mapcar (lambda (d) (cons (diagnostic-kind d) (diagnostic-message d)))
                         (lint core :model model :rules '(:undefined-export :missing-docstring)))))
      (ok (= 1 (count :undefined-export kinds :key #'car)) "only GHOST is undefined")
      (ok (search "GHOST" (cdr (find :undefined-export kinds :key #'car))))
      (ok (= 1 (count :missing-docstring kinds :key #'car)) "WIDGET has no docstring")
      (ok (search "WIDGET" (cdr (find :missing-docstring kinds :key #'car)))))))

(deftest restart-names-are-defined
  ;; #35: names established by RESTART-CASE / RESTART-BIND / WITH-SIMPLE-RESTART
  ;; or invoked by a quoted name count as defined
  (let* ((source (read-source
                  (lines "(defpackage #:p (:use #:cl) (:export #:keep-waiting #:interrupt #:skip #:again #:retry-it #:ghost))"
                         "(in-package #:p)"
                         "(defun f () (restart-case (g) (keep-waiting () nil) (interrupt () :report \"x\" nil)))"
                         "(defun h () (restart-bind ((skip (lambda () 1))) (with-simple-restart (again \"x\") (g))))"
                         "(defun k () (invoke-restart 'retry-it))")))
         (diagnostics (lint source :model (build-package-model (list source)) :rules '(:undefined-export))))
    (ok (= 1 (length diagnostics)) "only GHOST is undefined")
    (ok (search "GHOST" (diagnostic-message (first diagnostics))))))

(deftest struct-options-define-names
  ;; #49: DEFSTRUCT options name the accessors, constructors, copier and predicate
  (let* ((source (read-source
                  (lines "(defpackage #:p (:use #:cl) (:export #:td-name #:tdef-p #:new-td #:make-tdef #:copy-tdef"
                         "  #:span #:build-span #:span-p #:copy-span #:make-span #:raw #:is-raw #:ghost))"
                         "(in-package #:p)"
                         "(defstruct (tdef (:conc-name td-) (:constructor new-td (name)) (:constructor make-tdef)) name)"
                         "(defstruct (span (:conc-name nil) (:constructor build-span) (:copier nil)) span)"
                         "(defstruct (raw (:conc-name) (:predicate is-raw) (:copier copy-it)) raw)")))
         (messages (mapcar #'diagnostic-message
                           (lint source :model (build-package-model (list source)) :rules '(:undefined-export)))))
    (ok (= 3 (length messages)) "GHOST, COPY-SPAN and MAKE-SPAN are undefined")
    (dolist (name '("GHOST" "COPY-SPAN" "MAKE-SPAN"))
      (ok (find-if (lambda (m) (search name m)) messages) name))
    (dolist (name '("TD-NAME" "TDEF-P" "NEW-TD" "MAKE-TDEF" "COPY-TDEF" "SPAN" "BUILD-SPAN" "SPAN-P" "RAW" "IS-RAW"))
      (ok (notany (lambda (m) (search (format nil "exports ~A," name) m)) messages) name))))

(deftest missing-in-package
  (ok (member :missing-in-package (lint-kinds "(defun f () 1)" :rules '(:missing-in-package))))
  (ok (null (lint-kinds (lines "(in-package :x)" "(defun f () 1)") :rules '(:missing-in-package))))
  (ok (null (lint-kinds "(defpackage :x (:use :cl))" :rules '(:missing-in-package)))))

(deftest asd-missing-component
  (let* ((path (asdf:system-relative-pathname "lisp-source-protocol" "probe.asd"))
         (ps (read-source (lines "(defsystem \"probe\""
                                 "  :pathname \"src\""
                                 "  :components ((:file \"package\")"
                                 "               (:file \"no-such-file\")"
                                 "               (:module \"nested\" :components ((:file \"x\")))))")
                          :path (namestring path)))
         (diags (lint ps :rules '(:asd-missing-component))))
    (ok (= 2 (length diags)))
    (ok (every (lambda (d) (eq (diagnostic-kind d) :asd-missing-component)) diags))
    (ok (search "no-such-file.lisp" (diagnostic-message (first diags))))))

(deftest custom-lint-rule
  (defmethod run-lint-rule ((rule (eql :test-no-eval)) parsed context)
    (declare (ignore context))
    (let ((out '()))
      (walk-nodes (lambda (n)
                    (when (equal (node-head-name n) "EVAL")
                      (push (make-lint-diagnostic :test-no-eval :warning n "EVAL call") out)))
                  (parsed-source-forms parsed))
      out))
  (ok (equal (lint-kinds "(progn (eval x))" :rules '(:test-no-eval)) '(:test-no-eval))))

(deftest package-model-lists-packages
  (let* ((a (read-source "(defpackage #:zeta (:use #:cl) (:nicknames #:z))"))
         (b (read-source "(defpackage #:alpha (:use #:cl))"))
         (names (mapcar #'package-info-name (package-model-packages (build-package-model (list a b))))))
    (ok (equal names '("ALPHA" "ZETA")))))

;; #59: a package model kept the parsed tree of every source
(deftest package-info-says-where-the-form-is
  (let* ((source (lines ";; a comment" "(progn" "  (defpackage #:zeta (:use #:cl) (:nicknames #:z)))"))
         (info (find-package-info (build-package-model (list (read-source source :path "src/zeta.lisp"))) "z")))
    (ok (equal "src/zeta.lisp" (package-info-path info)))
    (ok (= 3 (package-info-line info)))
    (ok (= 2 (package-info-column info)))
    (ok (equal "(defpackage #:zeta (:use #:cl) (:nicknames #:z))"
               (subseq source (package-info-start info) (package-info-end info))))))

(deftest package-forms-of-a-source
  (ok (equal '("(defpackage :a)" "(uiop:define-package :b)")
             (mapcar #'node-text
                     (package-forms (read-source (lines "(defpackage :a)" "(in-package :a)" "(defun f ())"
                                                        "(eval-when (:execute) (uiop:define-package :b))")))))))

(deftest package-model-one-source-at-a-time
  (multiple-value-bind (whole core app) (demo-model)
    (let ((model (build-package-model '())))
      (ok (null (package-model-packages model)))
      (dolist (ps (list core app))
        (ok (eq model (add-package-source model ps))))
      (flet ((names (model)
               (mapcar (lambda (p) (list (package-info-name p) (package-info-exports p) (package-info-use p)))
                       (package-model-packages model))))
        (ok (equal (names whole) (names model))))
      (ok (= 6 (length (find-references model "DC" "FROB" (list core app)))))
      ;; the later source wins
      (add-package-source model (read-source "(defpackage :demo.core (:export :other))"))
      (ok (equal '("OTHER") (package-info-exports (find-package-info model "DEMO.CORE")))))))

(deftest package-model-from-kept-infos
  (multiple-value-bind (whole core app) (demo-model)
    (let ((model (build-package-model '()))
          (infos (package-infos core)))
      (ok (equal '("DEMO.CORE" "DEMO.APP") (mapcar #'package-info-name infos)))
      (dolist (info infos) (ok (eq model (add-package-info model info))))
      (ok (eq (first infos) (find-package-info model "dc")))
      (ok (equal (mapcar #'cdr (find-references whole "DC" "FROB" (list core app)))
                 (mapcar #'cdr (find-references model "DC" "FROB" (list core app))))))))

(deftest undefined-exports-with-a-model-of-the-project
  (let* ((packages "(defpackage :p (:export :here :there :nowhere))")
         (files (list packages "(defun here ())" "(defclass c () ((x :reader there)))"))
         (model (build-package-model '())))
    (dolist (file files) (add-package-source model (read-source file)))
    ;; read again: the model does not know this PARSED-SOURCE, nor need to
    (let ((found (lint (read-source packages) :model model :rules '(:undefined-export))))
      (ok (= 1 (length found)))
      (ok (search "NOWHERE" (diagnostic-message (first found))))
      (ok (= 0 (diagnostic-start (first found))))
      (ok (= (length packages) (diagnostic-end (first found)))))
    ;; a file the model was made without still counts its own names
    (ok (null (lint (read-source "(defpackage :q (:export :own)) (defun own ())")
                    :model model :rules '(:undefined-export))))))

#+sbcl
(deftest package-model-does-not-keep-its-sources
  (let ((model (build-package-model '()))
        (pointers '())
        (*indentation* (make-hash-table :test #'equal)))
    (reset-indentation)
    (flet ((add (n)
             (let ((ps (read-source (format nil "(defpackage :p~D (:export :x)) (in-package :p~:*~D) (defmacro m (&body b) b)" n))))
               (push (sb-ext:make-weak-pointer ps) pointers)
               (push (sb-ext:make-weak-pointer (first (parsed-source-forms ps))) pointers)
               (add-package-source model ps)
               (learn-indentation (list ps)))))
      (declare (notinline add))
      (dotimes (n 50) (add n)))
    (sb-ext:gc :full t)
    (ok (= 50 (length (package-model-packages model))))
    (ok (eql 0 (operator-indentation "m" "P7")))
    ;; the stack may still name a few
    (ok (< (count-if #'sb-ext:weak-pointer-value pointers) 10))))
