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
    ((locator expected)
     ;; string selectors: head, definition, *, (x …) pattern step, keyword, string
     ("defun foo/let" "(let ((x 1) (y 2))")
     ("defun foo/let/setf" nil)
     ("defun foo/*" nil)
     ("defclass point/(x ___)" "(x :initarg :x)")
     ("defclass point/(y __)" "(y :initarg :y)")
     ("defun foo//let/(y _)" "(y 2)")
     ("defun foo//(setf _ y)" "(setf a y)")
     ("defsystem \"x\"/:depends-on" "(\"a\" \"b\")")
     ("defsystem \"x\"/:depends-on/\"b\"" "\"b\"")
     ("defmethod area (square)" "(defmethod area ((s square))")
     ;; roles
     ("defun foo/@doc" "\"Doc.\"")
     ("defun foo/@decls" "(declare (ignore b))")
     ("defun foo/@args" "(a b)")
     ("defun foo/@body" nil)
     ("defun foo/let/@args" "((x 1) (y 2))")
     ("defun foo/flet/@body" "(h a)")
     ("defun foo/flet/@args/h/@decls" "(declare (type fixnum q))")
     ("defun foo/flet/@args/(h ___)/@body" "(* q 2)")
     ("defmethod area (circle)/@args" "((c circle))")
     ("defun bar//handler-case/@body" "(foo)")
     ("defun bar//handler-case/(error ___)/@args" "(e)")
     ("defclass point/@doc" "\"P\"")
     ;; #27: definitions inside a wrapper
     ("//defun upgrade-asdf" "(defun upgrade-asdf")
     ("defun upgrade-asdf" "(defun upgrade-asdf")
     ("with-upgradability/defun bar" "(defun bar")
     ;; patterns
     ("(defun foo ___)" "(defun foo (a b)")
     ("(defun foo ___ (:deep (:target (setf _ y))))" "(setf a y)")
     ("(defun foo _ ___ (:target (flet ___)))" "(flet ")
     ("(let ((x _) ___) ___)" "(let ((x 1) (y 2))")
     ("(error (e) (:target _) ___)" "(print e)")
     ("(defclass point _ (_ (:target (y ___))) ___)" "(y :initarg :y)")
     ("(defun foo (:args) (:doc) (:decls) (:target (let ___)) ___)" "(let ")
     ("(:quote (:documentation \"P\"))" "(:documentation \"P\")")
     ;; context and pick
     ("(:in \"defun foo\" (setf ___))" nil)
     ("(:in \"defun foo\" (:nth 1 (setf ___)))" "(setf a x)")
     ("(:in \"defun foo\" (:nth -1 (setf ___)))" "(setf a y)")
     ("(:in \"defun foo/let\" (:nth 2 (setf ___)))" "(setf a y)")
     ("(:in (defun foo ___) (:nth -2 (setf ___)))" "(setf a x)")
     ("(:in \"defmethod area (circle)\" (:nth 2 (r ___)))" "(r c)")
     ("(:in \"path:8\" (:target (y ___)))" "(y :initarg :y)")
     ("(:near 15 (print ___))" "(print e)")
     ("(:near 8 (:in \"defun foo\" (setf a _)))" "(setf a y)")
     ("(:in (defun foo ___) (:in (let ___) (setf a y)))" "(setf a y)"))
  (let ((ps (read-source *select-source*)))
    (if expected
        (ok (eql 0 (search expected (node-text (locate ps locator)))) locator)
        (ok (signals (locate ps locator) 'ambiguous-locator) locator))))

(deftest-parametrize pattern-holes
    ((pattern matches)
     ("(f _)" nil)
     ("(f __)" t)
     ("(f ___)" t)
     ("(f _ _ _)" t)
     ("(f __ 3)" t)
     ("(f ___ 2 ___)" t)
     ("(f ___ 1 ___ 3 ___)" t)
     ("(f ___ 4 ___)" nil)
     ("(f 1 __ 2 3)" nil)
     ("(g __)" nil)
     ("(g ___)" t)
     ("(:quote (f _ _ _))" nil))
  (let ((ps (read-source (lines "(f 1 2 3)" "(g)"))))
    (ok (eq matches (handler-case (and (locate ps pattern) t)
                      (locator-not-found () nil)))
        pattern)))

(deftest pattern-targets
  (let ((ps (read-source (lines "(f 1 (g 2 (h 3)) _)"))))
    (ok (string= (node-text (locate ps "(f _ (:target _) ___)")) "(g 2 (h 3))") "@ on _")
    (ok (string= (node-text (locate ps "(f _ (g _ (:target (h _))) ___)")) "(h 3)") "on a nested pattern")
    (ok (string= (node-text (locate ps "(f ___ (:deep (:target (h ___))))")) "(h 3)") "under (:deep …)")
    (ok (string= (node-text (locate ps "(f ___ (:quote _))")) "(f 1 (g 2 (h 3)) _)") "(:quote _) is the symbol _")
    (ok (string= (node-text (locate ps '(f 1 (g ___) _))) "(f 1 (g 2 (h 3)) _)") "a list given to LOCATE is a pattern")
    (ok (signals (locate ps "(f (:target _) (:target _) ___)") 'bad-selector) "one target")))

(deftest pattern-reading
  (let ((ps (read-source (lines "(foo 1)"))))
    (ok (signals (locate ps "(foo _) [2]") 'bad-selector) "nothing after the form")
    (ok (signals (locate ps "(foo _) ~L4") 'bad-selector))
    (ok (signals (locate ps "(foo _") 'bad-selector))
    (ok (signals (locate ps "(:nth 1)") 'bad-selector) "operator shape")
    (ok (signals (locate ps "(foo (:in \"x\" _))") 'bad-selector) "(:in …) wraps the whole pattern")
    (ok (signals (parse-selector "defun foo/let[2]") 'bad-selector) "no [n] in selectors")
    (ok (signals (parse-selector "defun foo/let~L4") 'bad-selector) "no ~L in selectors"))
  ;; never evaluated, nothing interned
  (let ((p (read-pattern "(foo #.(error \"x\") zz-pattern-sym-9 :zz-pattern-kw-9)")))
    (ok (equal (second p) '(:text "#.(error \"x\")")))
    (ok (null (symbol-package (third p))))
    (ok (null (find-symbol "ZZ-PATTERN-KW-9" :keyword)))
    (ok (null (find-symbol "ZZ-PATTERN-SYM-9" :lisp-source-protocol)))
    (ok (null (find-symbol "ZZ-PATTERN-SYM-9" :lisp-source-protocol/tests)))))

(deftest select-project-body-macro
  (let ((ps (read-source *select-source*)))
    (with-project-macros (ps)
      (ok (string= (node-text (locate ps "with-thing/@args")) "(z)"))
      (ok (string= (node-text (locate ps "(with-thing (:args) (:body (defun inner ___) (:target _)))")) "(print z)"))
      (ok (string= (node-text (locate ps "defun inner")) "(defun inner () z)"))
      (ok (member "INNER" (mapcar #'outline-entry-name (outline ps)) :test #'equal)))))

(deftest pattern-near-line
  (let* ((source (lines "(defun a ()" "  (log 1)" "" "" "  (log 2)" "" "" "  (log 3))"))
         (ps (read-source source)))
    (ok (signals (locate ps "defun a/log") 'ambiguous-locator))
    (ok (string= (node-text (locate ps "(:near 5 (:in \"defun a\" (log ___)))")) "(log 2)"))
    (ok (string= (node-text (locate ps "(:near 99 (log ___))")) "(log 3)"))
    (ok (string= (node-text (locate ps "(:nth 2 (:near 5 (log ___)))")) "(log 1)") "2nd nearest; a tie goes to the earlier")
    (ok (string= (node-text (locate ps "(:near 5 (:nth 1 (log ___)))")) "(log 1)") "near after a pick")
    ;; an earlier edit moved (log 2) from line 5 to 6: line 5 still finds it
    (let ((shifted (verify-plan (insert-before ps (locate ps "(:nth 1 (log ___))") "(note 0)"))))
      (ok (= 6 (lisp-source-protocol::node-line (locate shifted "(:nth 2 (log ___))"))))
      (ok (string= (node-text (locate shifted "(:near 5 (log ___))")) "(log 2)"))))
  (let ((ps (read-source "(a (b))")))
    (ok (string= (node-text (locate ps "(:near 1 (_ ___))")) "(a (b))") "same line: the enclosing form")))

(defparameter *asd-source*
  (lines "(defsystem \"x\""
         "  :components ((:file \"a\") (:file \"select\")"
         "               (:module \"m\" :components ((:file \"b\"))))"
         "  :depends-on ((:version \"y\" \">= 1\") (:feature :sbcl (:require :sb-posix)))"
         "  :doc (:body 1))"))

(deftest-parametrize keyword-headed-lists-are-data
    ((pattern found)
     ("(:file \"select\")" '("(:file \"select\")"))
     ("(:file _)" '("(:file \"a\")" "(:file \"select\")" "(:file \"b\")"))
     ("(:version \"y\" \">= 1\")" '("(:version \"y\" \">= 1\")"))
     ("(:version _ (:quote \">= 1\"))" '("(:version \"y\" \">= 1\")"))
     ("(:feature :sbcl (:require _))" '("(:feature :sbcl (:require :sb-posix))"))
     ("(:module _ ___ :components ((:target (:file _))))" '("(:file \"b\")"))
     ("((:quote :body) ___)" '("(:body 1)"))
     ("(:nth 2 (:file _))" '("(:file \"select\")"))
     ("(:frob _)" '()))
  (let ((ps (read-source *asd-source*)))
    (if found
        (ok (equal (mapcar #'node-text (pattern-nodes ps pattern)) found) pattern)
        (ok (signals (pattern-nodes ps pattern) 'locator-not-found) "data, not an unknown operator"))))

(deftest operator-errors-name-the-quoted-head
  (let ((ps (read-source *asd-source*)))
    (dolist (pattern '("(:nth 1)" "(:target 1 2)" "(:key 1 _)"))
      (let ((text (handler-case (progn (locate ps pattern) nil)
                    (bad-selector (c) (princ-to-string c)))))
        (ok (and text (search "((:quote :" text)) pattern)))))

(deftest-parametrize keyword-typo-hints
    ((pattern hint)
     ("(:targt (:file _))" "did you mean (:target …)?")
     ("(:file _ (:tagret _))" "did you mean (:target …)?")
     ("(:fil \"zz\")" nil))
  (let ((text (handler-case (progn (locate (read-source *asd-source*) pattern) "found")
                (locator-not-found (c) (princ-to-string c)))))
    (if hint
        (ok (search hint text) pattern)
        (ok (and (not (search "did you mean" text)) (search "no `(:fil …)`" text)) pattern))))

(deftest-parametrize keyword-headed-suggestions-round-trip
    ((locator printed)
     ("(:file \"select\")" "(:file \"select\")")
     ("(defsystem _ :components ((:target _) ___) ___)" "(:file \"a\")")
     ("((:quote :body) ___)" "((:quote :body) ___)")
     ("(:feature ___)" "(:feature ___)")
     ("(:module ___)" "(:module ___)"))
  (let* ((ps (read-source *asd-source*))
         (node (locate ps locator))
         (text (node-selector node)))
    (ok (equal text printed) locator)
    (ok (eq (locate ps text) node) "the printed pattern finds the node again")))

(deftest keyword-headed-nth-suggestion
  (let* ((ps (read-source (lines "(a (:file x) (:file x) (b (:file x)))")))
         (node (second (pattern-nodes ps "(:file x)")))
         (patterns (mapcar #'lisp-source-protocol::render-pattern (lisp-source-protocol::node-patterns node))))
    (ok (equal patterns '("(:file x)" "(:file ___)" "_")) "keyword heads keep their colon")
    (dolist (p patterns)
      (unless (string= p "_")
        (ok (eq (locate ps (format nil "(:nth 2 ~A)" p)) node) p)))
    (ok (eq (locate ps (node-selector node)) node) (node-selector node))))

(defun insert-text (source locator where code)
  (let ((ps (read-source source)))
    (multiple-value-bind (anchor side) (insertion-point ps locator where)
      (source-string (parsed-source-text (verify-plan (insert-at ps anchor side code)))))))

(deftest select-where-first-last
  (let ((source (lines "(defun f (x)" "  \"Doc.\"" "  (declare (ignore x))" "  (a)" "  (b))")))
    (ok (search (lines "  (declare (ignore x))" "  (z)" "  (a)")
                (insert-text source "defun f/@body" :first "(z)")))
    (ok (search (lines "  (b)" "  (z))") (insert-text source "defun f/@body" :last "(z)")))
    (ok (search (lines "  (b)" "  (z))") (insert-text source "(defun f (:args) (:target (:body)))" :last "(z)"))
        "a pattern's (:target (:body)) is a role target")
    (ok (search (lines "  (declare (ignore x))" "  (z)" "  (a)")
                (insert-text source "(defun f ___ (:target (:body)))" :first "(z)")))
    (ok (search "(x y)" (insert-text source "defun f/@args" :last "y")))
    (ok (search "(w x)" (insert-text source "defun f/@args" :first "w"))))
  ;; empty body: right after the lambda list / declarations
  (ok (search "(defun g () (z))" (insert-text "(defun g ())" "defun g/@body" :last "(z)")))
  (ok (search "(defun g (q))" (insert-text "(defun g ())" "defun g/@args" :first "q"))
      "an empty @args takes the code inside")
  ;; plain list: first right after the head, last after the last element
  (ok (search "(list z 1 2)" (insert-text "(list 1 2)" "(list ___)" :first "z")))
  (ok (search "(list 1 2 z)" (insert-text "(list 1 2)" "list" :last "z")))
  (ok (search "(list z)" (insert-text "(list)" "list" :first "z"))))

(deftest locate-errors-say-what-matched
  (let ((ps (read-source *select-source*)))
    (flet ((message (locator)
             (handler-case (progn (locate ps locator) nil)
               (locator-not-found (c)
                 (values (princ-to-string c) (locator-not-found-step c))))))
      (multiple-value-bind (text step) (message "defun foo//setq")
        (ok (eql step 2))
        (ok (search "step 2 (//setq)" text))
        (ok (search "(setf a x)" text)))
      (multiple-value-bind (text step) (message "defun fooo/let")
        (ok (eql step 1))
        (ok (search "close: (defun foo ___)" text)))
      (let ((text (message "(defun foo ___ (:deep (setq ___)))")))
        (ok (search "matched `(defun foo ___` but no `(setq ___)` inside it" text) "the deepest partial match")
        (ok (search "close: (defun foo ___)" text)))
      (ok (search "its context \"defun nope\" finds nothing" (message "(:in \"defun nope\" (setf ___))"))
          "a context that finds nothing is named first")
      (ok (search "(:nth 5 …) but 2 matches" (message "(:nth 5 (defmethod area ___))"))))
    (ok (signals (parse-selector "defun foo/@nope") 'bad-selector))
    (ok (signals (parse-selector "defun foo//@body") 'bad-selector))
    (ok (signals (locate ps "(:in \"defmethod area\" (r ___))") 'ambiguous-locator) "an ambiguous context")
    (let ((c (handler-case (locate ps "defmethod area") (ambiguous-locator (c) c))))
      (ok (search "(defmethod area ((s square)) ___)" (princ-to-string c))))))

(deftest-parametrize pattern-misses-report-close-matches
    ((pattern wanted)
     ("(:in (defun foo ___) (:deep (setq ___)))" "no `(setq …)`; close: (setf a x), (setf a y)")
     ("(:in (defun foo ___) (sett ___))" "no `(sett …)`; close: (setf a x), (setf a y)")
     ("(:in \"defun foo\" (sett ___))" "close: (setf a x), (setf a y)")
     ("(:in (defun foo ___) (let (zz) ___))" "matched `(let (` but not `zz` next")
     ("(:in (defun foo ___) (:in (flet ___) (sett ___)))" "No form matches")
     ("(:in (defun bar ___) (:in (let ___) (print ___)))" "its context (let ___) finds nothing")
     ("(:in (defun upgrade-asdf ___) (:decls))" "No form matches")
     ("(:nth 1 (:in (defun foo ___) (sett ___)))" "close: (setf a x), (setf a y)")
     ("(:in (defun foo ___) (:nth 1 (sett ___)))" "close: (setf a x), (setf a y)")
     ("(:near 3 (sett ___))" "close: (setf a x), (setf a y)")
     ("(:nth 1 (sett ___))" "close: (setf a x), (setf a y)")
     ("(:deep (sett ___))" "close: (setf a x), (setf a y)")
     ("(:target (sett ___))" "close: (setf a x), (setf a y)")
     ("(defun zzz (:args) ___)" "close: (defun foo ___)"))
  (let ((text (handler-case (progn (locate (read-source *select-source*) pattern) "found")
                (locator-not-found (c) (princ-to-string c)))))
    (ok (search wanted text) pattern)
    (ok (search pattern text) "the report names the pattern")))

(deftest-parametrize printed-patterns
    ((locator printed)
     ("defun foo" "(defun foo ___)")
     ("line:17" "(defsystem \"x\" ___)")
     ("//defun upgrade-asdf" "(defun upgrade-asdf ___)")
     ("defmethod area (circle)" "(defmethod area ((c circle)) ___)")
     ("(:in \"defun foo\" (:nth 2 (setf ___)))" "(setf a y)")
     ("defun foo/let" "(:nth -1 (let ___))")
     ("defun foo/@doc" "(:quote \"Doc.\")")
     ("defsystem \"x\"/:depends-on" "(\"a\" \"b\")")
     ("defclass point/(y ___)" "(y :initarg :y)"))
  (let ((ps (read-source *select-source*)))
    (ok (equal (node-selector (locate ps locator)) printed) locator)))

(deftest printed-pattern-picks-duplicate-definitions
  (let ((ps (read-source (lines "#+sbcl (defun impl () 1)" "#-sbcl (defun impl () 2)"))))
    (ok (equal (node-selector (locate ps '(:path 1 1))) "(:nth -1 (defun impl ___))"))))

(deftest printed-pattern-of-a-feature-expression
  "lisp-source-protocol#40: a #+/#- feature expression and its parts get a
selector (or NIL) without an error, and a printed one reads back."
  (let ((ps (read-source (lines "(a)" "" "#-(or cmucl dotcl) (b)" "" "(defun g ()" "  #+sbcl (list 1)" "  2)"))))
    (dolist (path '((1 0) (1 0 1) (2 3 0)))
      (let* ((node (node-at-path ps path))
             (printed (handler-case (node-selector node) (error (e) e))))
        (ok (not (typep printed 'error)) (format nil "~S: ~A" path printed))
        (when (stringp printed)
          (ok (eq (locate ps printed) node) (format nil "~S: ~A" path printed)))))))

(deftest printed-patterns-round-trip-over-the-corpus
  (let ((checked 0) (failed '()))
    (dolist (f (corpus-files))
      (let ((ps (read-source-file f)))
        (walk-nodes (lambda (n)
                      (let ((printed (node-selector n)))
                        (when printed
                          (incf checked)
                          (let ((back (handler-case (locate ps printed) (error () nil))))
                            (unless (and (eq back n) (equal (node-selector back) printed))
                              (push (format nil "~A: ~A" (file-namestring f) printed) failed))))))
                    (parsed-source-forms ps))))
    (ok (> checked 1000))
    (ok (null failed) (format nil "~D printed patterns round-trip~@[; not: ~{~A~^, ~}~]"
                              checked (subseq failed 0 (min 5 (length failed)))))))

(deftest selectors-and-their-patterns-agree-over-the-corpus
  (let ((checked 0) (failed '()))
    (dolist (f (corpus-files))
      (let ((ps (read-source-file f)))
        (walk-nodes (lambda (n)
                      (let ((selector (lisp-source-protocol::string-selector n)))
                        (when selector
                          (incf checked)
                          (let ((by-selector (handler-case (select-nodes ps selector) (error () :error)))
                                (by-pattern (handler-case (pattern-nodes ps (selector-pattern selector))
                                              (error () :error))))
                            (unless (and (equal by-selector (list n)) (equal by-pattern by-selector))
                              (push (format nil "~A: ~A" (file-namestring f) selector) failed))))))
                    (parsed-source-forms ps))))
    (ok (> checked 1000))
    (ok (null failed) (format nil "~D selectors agree with their patterns~@[; not: ~{~A~^, ~}~]"
                              checked (subseq failed 0 (min 5 (length failed)))))))

(defun printed-and-found (ps)
  "NODE-SELECTOR of each node of PS, and whether LOCATE finds that node by it."
  (let ((results '()))
    (walk-nodes (lambda (n)
                  (let ((printed (node-selector n)))
                    (push (list printed (and printed (eq n (locate ps printed)))) results)))
                (parsed-source-forms ps))
    results))

;; #52: the memos of the last root are shared by the threads of a server
(deftest selectors-of-several-threads
  (let* ((texts (loop for file from 0 below 4
                      collect (format nil "~{~A~%~}"
                                      (loop for i below 25
                                            collect (format nil "(defun f~D-~D (x) (list x (g x ~D) (g x ~D)))"
                                                            file i i (* file i))))))
         (expected (mapcar (lambda (text) (printed-and-found (read-source text))) texts))
         (shared (mapcar #'read-source texts))
         (threads (loop for thread below 8
                        collect (let ((thread thread))
                                  (stack-concurrency:make-thread
                                   (lambda ()
                                     (loop repeat 6
                                           for file = (mod thread 4) then (mod (1+ file) 4)
                                           always (equal (nth file expected)
                                                         (handler-case (printed-and-found (nth file shared))
                                                           (error (e) e))))))))))
    (ok (every #'stack-concurrency:join-thread threads))))

(deftest old-locators-unchanged
  (let ((ps (read-source *select-source*)))
    (ok (eq (locate ps '(:definition "defun" "foo")) (locate ps "defun foo")))
    (ok (eq (locate ps '(:definition "defun" "foo")) (locate ps "(defun foo ___)")))
    (ok (eq (locate ps '(:definition "defmethod" "area" "(circle)")) (locate ps "defmethod area (circle)")))
    (ok (eq (locate ps '(:definition "defun" "upgrade-asdf")) (locate ps "//defun upgrade-asdf")))
    (ok (eq (locate ps '(:path 8)) (locate ps "path:8")))
    (ok (eq (locate ps '(:line 3)) (locate ps "line:3")))
    (ok (eq (locate ps '(:either (:definition "defun" "nope") (:path 2))) (locate ps '(:path 2))))))

;;; #39: locator lists inside a pattern's context (read as pattern data)

(defparameter *locator-contexts*
  '("(:definition defun foo)"
    "(:definition \"defun\" \"foo\")"
    "(:definition defun |foo|)"
    "(:select \"defun foo\")"
    "(:either (:definition defun nope) (:definition defun foo))"
    "(:either (:select \"defun nope\") (:select \"defun foo\"))"
    "(:pattern (defun foo ___))"
    "(:path 2)"
    "(:line 3)")
  "Context locator lists that all find (defun foo …) in *SELECT-SOURCE*.")

(defparameter *context-shapes*
  '(("(:in ~A (setf a y))" "(setf a y)")
    ("(:in ~A (:nth 1 (setf ___)))" "(setf a x)")
    ("(:in ~A (:nth -1 (setf ___)))" "(setf a y)")
    ("(:nth 1 (:in ~A (setf ___)))" "(setf a x)")
    ("(:near 8 (:in ~A (setf a _)))" "(setf a y)")
    ("(:in ~A (:in (let ___) (setf a y)))" "(setf a y)")
    ("(:in (defun foo ___) (:in ~A (setf a y)))" "(setf a y)")
    ("(:in ~A (:in ~:*~A (setf a y)))" "(setf a y)")
    ("(:in ~A (:deep (h a)))" "(h a)")
    ("(:in ~A (flet ___))" "(flet ")
    ("(:in ~A (:target (let ___)))" "(let ")
    ("(:in ~A (let (:target (:args)) ___))" "((x 1) (y 2))")
    ("(:in ~A (flet ((h (:target (:args)) ___)) ___))" "(q)")
    ("(:in ~A (setf ___))" :ambiguous)
    ("(:in ~A (sett ___))" :not-found))
  "(format nil SHAPE context) and what it finds.")

(defun locate-outcome (ps locator)
  "NODE-TEXT of what LOCATOR finds, or :NOT-FOUND / :AMBIGUOUS / :BAD."
  (handler-case (node-text (locate ps locator))
    (ambiguous-locator () :ambiguous)
    (locator-not-found () :not-found)
    (bad-selector () :bad)))

(deftest locator-lists-as-contexts
  (let ((ps (read-source *select-source*)))
    (dolist (context *locator-contexts*)
      (loop for (shape expected) in *context-shapes*
            for locator = (format nil shape context)
            for outcome = (locate-outcome ps locator)
            do (ok (if (stringp expected)
                       (and (stringp outcome) (eql 0 (search expected outcome)))
                       (eq outcome expected))
                   (format nil "~A → ~S" locator outcome))))))

(deftest-parametrize locator-list-contexts-in-a-string-selector-file
    ((locator expected)
     ("(:in (:definition defmethod area (circle)) (:nth 2 (r ___)))" "(r c)")
     ("(:in (:definition \"defmethod\" \"area\" \"(circle)\") (:nth 2 (r ___)))" "(r c)")
     ("(:in (:definition defmethod area) (r ___))" :ambiguous)
     ("(:in (:select \"defun foo/let\") (:nth 2 (setf ___)))" "(setf a y)")
     ("(:in (:select \"defclass point\") (:target (y ___)))" "(y :initarg :y)")
     ("(:in (:definition defun nope) (setf a y))" :not-found)
     ("(:in (:select \"defun nope\") (setf a y))" :not-found))
  (ok (equal (locate-outcome (read-source *select-source*) locator) expected) locator))

(deftest-parametrize malformed-locator-lists-are-bad-selectors
    ((context)
     ("(:definition)")
     ("(:definition defun)")
     ("(:definition defun foo (x) extra)")
     ("(:select 3)")
     ("(:select \"defun foo\" \"let\")")
     ("(:select \"defun foo[\")")
     ("(:line)")
     ("(:line x)")
     ("(:line 3 :col 2)")
     ("(:offset)")
     ("(:offset x)")
     ("(:comment a)")
     ("(:comment 1 2 3)")
     ("(:path x)")
     ("(:path -1)")
     ("(:hash)")
     ("(:either (:path 0))")
     ("(:either (:definition) (:path 2))")
     ("(:pattern)"))
  (let ((ps (read-source *select-source*)))
    (dolist (shape '("(:in ~A (setf a y))" "(:nth 1 (:in ~A (setf ___)))"
                     "(:in (defun foo ___) (:in ~A (setf a y)))"))
      (let ((locator (format nil shape context)))
        (ok (eq (locate-outcome ps locator) :bad) locator)))))

(deftest-parametrize locator-lists-given-to-locate
    ((locator expected)
     ('(:definition defun foo) "(defun foo ")
     ('(:definition defmethod area (circle)) "(defmethod area ((c circle))")
     ('(:definition defun nope) :not-found)
     ('(:select "defun foo/let") "(let ")
     ('(:either (:definition defun nope) (:select "defun foo")) "(defun foo ")
     ('(:definition) :bad)
     ('(:select 3) :bad)
     ('(:line nil) :bad))
  (let ((outcome (locate-outcome (read-source *select-source*) locator)))
    (ok (if (stringp expected)
            (and (stringp outcome) (eql 0 (search expected outcome)))
            (eq outcome expected))
        (format nil "~S → ~S" locator outcome))))

(deftest outline-descends-into-wrappers
  (let ((names (mapcar #'outline-entry-name (outline (read-source *select-source*)))))
    (ok (member "UPGRADE-ASDF" names :test #'equal))
    (ok (member "BAR" names :test #'equal))))
