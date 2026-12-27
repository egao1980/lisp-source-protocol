(in-package #:lisp-source-protocol)

;;; Patterns and string selectors over the CST (0.4.0).
;;;
;;; A pattern is an S-expression with holes, the main locator:
;;;   (defun foo _ ___ (:target (let ___)))   _ one form, __ one or more, ___ any
;;;   (:in "defun foo" (:nth 2 (setf x _)))   context (:in C P) (:near LINE P), pick (:nth N P)
;;; A list headed by a keyword that is no operator is data: (:file "x"),
;;; (:feature :sbcl (:require _)). A keyword head an operator also names is
;;; quoted: ((:quote :body) ___) matches (:body 1 2). So is a locator kind
;;; (:path :line :either …) heading the C of (:in C P), else C is that locator.
;;; A string selector is the short form, steps joined by / and //:
;;;   (:select step …)        step = (axis test &key text)
;;;   axis   :child | :descendant
;;;   test   (:any) | (:head "LET") | (:definition "defun" "foo" [specializers])
;;;          | (:keyword "DEPENDS-ON") | (:string "x") | (:role :body) | (:pattern P)
;;; String form (PARSE-SELECTOR): "//defun x", "defclass p/(x ___)",
;;; "defsystem \"x\"/:depends-on", "defun f/@body". Children are expression
;;; children, #+/#- forms see-through. The root's children also include what
;;; top-level wrappers hold (TOP-LEVEL-FORMS).

;;; Roles

(defparameter *role-table*
  '((("DEFUN" "DEFMACRO" "DEFINE-COMPILER-MACRO" "DEFTYPE" "NAMED-LAMBDA") :args 2 :body 3 :doc t)
    (("DEFMETHOD") :args :method :body :method :doc t)
    (("DEFGENERIC") :args 2 :doc :option)
    (("LAMBDA") :args 1 :body 2 :doc t)
    (("LET" "LET*" "SYMBOL-MACROLET" "FLET" "LABELS" "MACROLET" "DOLIST" "DOTIMES"
      "HANDLER-BIND" "RESTART-BIND" "WITH-OPEN-FILE" "WITH-OUTPUT-TO-STRING")
     :args 1 :body 2)
    (("DESTRUCTURING-BIND" "MULTIPLE-VALUE-BIND" "WITH-SLOTS" "WITH-ACCESSORS") :args 1 :body 3)
    (("HANDLER-CASE" "RESTART-CASE") :body 1 :end 2)
    (("DEFCLASS" "DEFINE-CONDITION") :args 2 :slots 3 :doc :option)
    (("DEFVAR" "DEFPARAMETER" "DEFCONSTANT") :doc 3))
  "(operator-names . layout). Layout: :ARGS index of the lambda list or
bindings (:METHOD: DEFMETHOD's first list after the name); :BODY index where
the body starts (:METHOD: after the lambda list), :END where it stops; :DOC T
when the body may open with a docstring, an index for a fixed place, :OPTION
for a (:documentation …) option; :SLOTS index of the slot list (@body).
Other operators with an integer OPERATOR-INDENTATION N (project &body macros
included) take :BODY N+1.")

(defparameter +local-definition-roles+ '(:args 1 :body 2 :doc t)
  "A FLET / LABELS / MACROLET definition.")

(defparameter +clause-roles+ '(:args 1 :body 2)
  "A HANDLER-CASE / RESTART-CASE clause.")

(defun list-node-p (node) (and node (eq (node-kind node) :list)))

(defun flatten-conditionals (forms)
  "FORMS with each #+/#- form replaced by its branch."
  (loop for f in forms
        if (eq (node-kind f) :feature-conditional)
          append (flatten-conditionals (feature-conditional-forms f))
        else collect f))

(defun head-in-p (node names)
  (let ((head (node-head-name node)))
    (and head (member head names :test #'string-equal))))

(defun role-layout (form)
  "Role layout of list FORM (*ROLE-TABLE*), or NIL."
  (when (list-node-p form)
    (let* ((parent (node-parent form))
           (grandparent (and parent (node-parent parent)))
           (head (node-head-name form)))
      (cond ((and (list-node-p parent) (list-node-p grandparent)
                  (head-in-p grandparent '("FLET" "LABELS" "MACROLET"))
                  (eql 1 (position parent (node-forms grandparent))))
             +local-definition-roles+)
            ((and (list-node-p parent) (head-in-p parent '("HANDLER-CASE" "RESTART-CASE"))
                  (> (position form (node-forms parent)) 1))
             +clause-roles+)
            ((null head) nil)
            ((cdr (find head *role-table* :key #'first
                                          :test (lambda (h names) (member h names :test #'string-equal)))))
            (t (let ((n (operator-indentation head (node-package form))))
                 (when (integerp n)
                   ;; a project macro's first argument list: (with-thing (x) …)
                   (if (and (>= n 1) (list-node-p (second (node-forms form)))
                            (not (assoc head +standard-indentation+ :test #'string-equal)))
                       (list :args 1 :body (1+ n))
                       (list :body (1+ n))))))))))

(defun named-definition-name (form)
  "FORM's name when it is a definition step's target: a DEF… / DEFINE-…
head that is not a keyword, named by a symbol, a string or (setf x)."
  (let ((head (node-head-name form))
        (name (definition-name-node form)))
    (and head name (definition-operator-p head)
         (not (keyword-node-p (first (node-forms form))))
         (or (member (node-kind name) '(:symbol :string))
             (head-in-p name '("SETF")))
         (definition-name-string form))))

(defun declare-form-p (node) (head-in-p node '("DECLARE")))

(defun node-roles (form)
  "Plist of FORM's roles: :ARGS node, :DOC node, :DECLS nodes, :BODY nodes
without docstring and declarations, :SLOTS node, :BEFORE the node right
before the body. NIL when FORM has no layout."
  (let ((layout (role-layout form)))
    (when layout
      (let* ((forms (node-forms form))
             (args-at (getf layout :args))
             (args (if (eq args-at :method)
                       (find :list (cddr forms) :key #'node-kind)
                       (and args-at (nth args-at forms))))
             (body-at (if (eq (getf layout :body) :method)
                          (and args (1+ (position args forms)))
                          (getf layout :body)))
             (doc-spec (getf layout :doc))
             (slots-at (getf layout :slots))
             (roles '()))
        (when args (setf (getf roles :args) args))
        (cond ((integerp doc-spec)
               (let ((d (nth doc-spec forms)))
                 (when (string-node-value d) (setf (getf roles :doc) d))))
              ((eq doc-spec :option)
               (dolist (option (nthcdr 3 forms))
                 (when (and (list-node-p option)
                            (equalp (node-symbol-name (first (node-forms option))) "DOCUMENTATION")
                            (string-node-value (second (node-forms option))))
                   (setf (getf roles :doc) (second (node-forms option)))))))
        (when slots-at
          (let ((slots (nth slots-at forms)))
            (when (list-node-p slots)
              (setf (getf roles :slots) slots
                    (getf roles :body) (flatten-conditionals (node-forms slots))))))
        (when (and body-at (not slots-at))
          (let* ((end (getf layout :end))
                 (rest (subseq forms (min body-at (length forms))
                               (and end (min end (length forms)))))
                 (before (car (last (subseq forms 0 (min body-at (length forms))))))
                 (decls '())
                 (doc nil))
            (unless end
              (loop for f = (first rest)
                    while f
                    do (cond ((declare-form-p f) (push f decls))
                             ((and (eq doc-spec t) (null doc) (string-node-value f) (rest rest))
                              (setf doc f))
                             (t (return)))
                       (setf before f)
                       (pop rest)))
            (setf (getf roles :decls) (nreverse decls)
                  (getf roles :body) (flatten-conditionals rest)
                  (getf roles :before) before)
            (when doc (setf (getf roles :doc) doc))))
        roles))))

(defun role-nodes (form role)
  "Nodes FORM's ROLE (:BODY :ARGS :DOC :DECLS) names, in order."
  (let ((roles (node-roles form)))
    (ecase role
      (:body (getf roles :body))
      (:decls (getf roles :decls))
      ((:args :doc) (let ((n (getf roles role))) (and n (list n)))))))

;;; The top level

(defun wrapper-body (form)
  "Forms top-level FORM holds as top-level forms: PROGN / EVAL-WHEN / LOCALLY's,
or the body of a non-definition operator with one (LET, WITH-…, a project
&body macro such as ASDF's WITH-UPGRADABILITY), else NIL."
  (let ((head (node-head-name form)))
    (cond ((null head) nil)
          ((member head '("PROGN" "EVAL-WHEN" "LOCALLY") :test #'string-equal)
           (flatten-conditionals (rest (node-forms form))))
          ((definition-operator-p head) nil)
          (t (getf (node-roles form) :body)))))

(defvar *top-level-memo* nil
  "(root indentation-count forms . set) of the last TOP-LEVEL-FORMS call.")

(defun top-level-entry (root)
  (let ((memo *top-level-memo*)
        (count (hash-table-count *indentation*)))
    (if (and memo (eq (first memo) root) (eql (second memo) count))
        (cddr memo)
        (let ((out '())
              (set (make-hash-table :test #'eq)))
          (labels ((visit (forms)
                     (dolist (f (flatten-conditionals forms))
                       (push f out)
                       (setf (gethash f set) t)
                       (visit (wrapper-body f)))))
            (visit (node-forms root)))
          (let ((entry (cons (nreverse out) set)))
            (setf *top-level-memo* (list* root count entry))
            entry)))))

(defun top-level-forms (root)
  "ROOT's forms for selectors, outlines and definition locators: through
#+/#- branches and wrappers (WRAPPER-BODY), each wrapper before what it holds."
  (car (top-level-entry root)))

(defun node-root (node)
  (loop while (node-parent node) do (setf node (node-parent node)))
  node)

(defun step-children (node)
  "Children a / step looks at."
  (if (node-parent node)
      (flatten-conditionals (node-forms node))
      (top-level-forms node)))

(defun step-parent (node)
  "The node whose STEP-CHILDREN NODE is among, as selectors see it."
  (let ((p (node-parent node)))
    (loop while (and p (eq (node-kind p) :feature-conditional))
          do (setf p (node-parent p)))
    (cond ((null p) nil)
          ((null (node-parent p)) p)
          ((and (gethash p (cdr (top-level-entry (node-root p))))
                (member node (wrapper-body p)))
           (node-root p))
          (t p))))

(defvar *descendants-memo* nil "(node . descendants) of the last call.")

(defun step-descendants (node)
  "Expression nodes under NODE, pre-order, #+/#- forms see-through."
  (let ((memo *descendants-memo*))
    (if (eq (car memo) node)
        (cdr memo)
        (let ((out '()))
          (labels ((visit (forms)
                     (dolist (f (flatten-conditionals forms))
                       (push f out)
                       (visit (node-forms f)))))
            (visit (node-forms node)))
          (setf out (nreverse out)
                *descendants-memo* (cons node out))
          out))))

;;; Matching

(defun definition-match-p (form operator name &optional specializers)
  (let ((head (node-head-name form)))
    (and head (string-equal head (bare-operator-name operator))
         (let ((n (definition-name-string form)))
           (and n (or (string-equal n name)
                      (string= n (normalize-space name))
                      (and (not (find #\( name)) (string-equal n (bare-operator-name name))))))
         (or (null specializers)
             (equal (method-specializers-string form) (normalize-space specializers))))))

(defun step-head-name (node)
  "NODE's head for a head step: a list's operator; 'x is (quote x), #'f (function f)."
  (case (node-kind node)
    (:quote "QUOTE")
    (:function "FUNCTION")
    (t (node-head-name node))))

(defun test-match-p (test node)
  (ecase (first test)
    (:any t)
    (:head (let ((h (step-head-name node))) (and h (string-equal h (second test)))))
    (:definition (apply #'definition-match-p node (rest test)))
    (:string (and (eq (node-kind node) :string) (equal (node-value node) (second test))))))

(defun keyword-node-p (node)
  (and (eq (node-kind node) :symbol)
       (symbol-token-p (node-value node))
       (eq (symbol-token-package (node-value node)) :keyword)))

(defun keyword-values (node name)
  "Forms right after a :NAME keyword among NODE's children (NAME NIL: any)."
  (loop for (k v) on (flatten-conditionals (node-forms node))
        when (and v (keyword-node-p k)
                  (or (null name) (string-equal (node-symbol-name k) name)))
          collect v))

;;; Patterns: S-expression data with holes. Selectors and patterns share one
;;; engine: the same navigation (STEP-CHILDREN, STEP-DESCENDANTS,
;;; TOP-LEVEL-FORMS, KEYWORD-VALUES, ROLE-NODES) and picking (PICK-INDEX,
;;; PICK-NEAREST); a (x …) selector step is a pattern, and SELECTOR-PATTERN
;;; turns any selector into the pattern that reaches the same nodes.

(defparameter +pattern-operators+
  '(:target :deep :in :nth :near :quote :body :args :doc :decls
    :child :top :key :or :and :def :text))

(defparameter +role-operators+ '(:body :args :doc :decls))

(defparameter +navigation-operators+ '(:deep :child :top :key))

(defvar *literal* nil "True under (:quote …): holes and operators are plain data.")

(defun pattern-keyword-p (x)
  "X is a keyword in a pattern: a KEYWORD symbol, or one READ-PATTERN left uninterned."
  (and x (symbolp x) (or (keywordp x) (get x 'pattern-keyword) nil) t))

(defun pattern-op (p)
  "P's operator when P is an operator form such as (:target …), else NIL."
  (and (not *literal*) (consp p) (keywordp (first p))
       (find (first p) +pattern-operators+)))

(defun pattern-hole (p)
  "→ :ONE for _, :SOME for __ (one or more forms), :ANY for ___ (zero or
more), else NIL."
  (when (and p (symbolp p) (not *literal*) (not (pattern-keyword-p p)))
    (let ((name (symbol-name p)))
      (cond ((string= name "_") :one)
            ((string= name "__") :some)
            ((string= name "___") :any)))))

(defun pattern-elements (p)
  (loop for tail = p then (cdr tail) while (consp tail) collect (car tail)))

(defun render-pattern (p)
  "P as text: lower case, keywords with their colon, strings quoted."
  (cond ((null p) "nil")
        ((consp p) (format nil "(~{~A~^ ~})" (mapcar #'render-pattern (pattern-elements p))))
        ((pattern-keyword-p p) (format nil ":~(~A~)" (symbol-name p)))
        ((symbolp p) (string-downcase (symbol-name p)))
        (t (prin1-to-string p))))

(defun pattern-string (x)
  (if (stringp x) x (render-pattern x)))

(defun check-pattern (p &optional (source p))
  "P, when it is a well-formed pattern: at most one (:target …), and (:in …)
only around the whole pattern or inside another (:in …) / (:near …) /
(:nth …) there. A list headed by any other keyword is data. BAD-SELECTOR
otherwise; an operator's shape error names ((:quote :op) …), the literal head."
  (let ((targets 0))
    (labels ((fail (why) (error 'bad-selector :locator source :reason why))
             (bad (op why)
               (fail (format nil "~A; ((:quote ~A) …) matches a list headed by ~:*~A"
                             why (render-pattern op))))
             (arity (p n)
               (unless (= (length p) (1+ n))
                 (bad (first p) (format nil "(~A …) takes ~D argument~:P" (render-pattern (first p)) n))))
             (walk (p &optional outer)
               (when (consp p)
                 (unless (null (cdr (last p)))
                   (fail (format nil "~A is a dotted list" (render-pattern p))))
                 (let ((op (pattern-op p)))
                   (if (null op)
                       (mapc #'walk p)
                       (ecase op
                         (:target (incf targets) (arity p 1) (walk (second p)))
                         ((:deep :child :top :quote) (arity p 1)
                          (unless (eq op :quote) (walk (second p))))
                         (:in (arity p 2)
                              (unless outer
                                (bad op "(:in C P) wraps the whole pattern"))
                              (let ((c (second p)))
                                (unless (or (stringp c) (and (consp c) (find (first c) +locator-kinds+)))
                                  (walk c t)))
                              (walk (third p) t))
                         (:key (arity p 2)
                               (unless (pattern-keyword-p (second p))
                                 (bad op "(:key :name P) needs a keyword"))
                               (walk (third p)))
                         ((:nth :near) (arity p 2)
                          (unless (and (integerp (second p)) (/= 0 (second p)))
                            (bad op (format nil "(~A N P) needs a non-zero integer N" (render-pattern op))))
                          (walk (third p) outer))
                         ((:or :and)
                          (unless (rest p) (bad op (format nil "(~A …) needs a pattern" (render-pattern op))))
                          (mapc #'walk (rest p)))
                         (:def (unless (<= 3 (length p) 4)
                                 (bad op "(:def operator name [specializers])")))
                         (:text (unless (and (= (length p) 2) (stringp (second p)))
                                  (bad op "(:text \"…\")")))
                         ((:body :args :doc :decls) (mapc #'walk (rest p)))))))))
      (walk p t)
      (when (> targets 1) (fail "more than one (:target …)"))
      p)))

(defun operator-typo (p)
  "The operator a keyword head in P is one edit from (two for names past
three letters), as a hint string (\"did you mean (:target …)?\"), or NIL."
  (labels ((near-p (name op)
             (<= 1 (edit-distance name (symbol-name op)) (if (> (length name) 3) 2 1)))
           (walk (p)
             (when (and (consp p) (not (eq (pattern-op p) :quote)))
               (let ((h (first p)))
                 (or (and (pattern-keyword-p h) (not (pattern-op p))
                          (let ((op (find-if (lambda (op) (near-p (symbol-name h) op))
                                             +pattern-operators+)))
                            (and op (format nil "did you mean (~A …)?" (render-pattern op)))))
                     (some #'walk (pattern-elements p)))))))
    (walk p)))

(defun pattern-has-target-p (p)
  (and (consp p)
       (not (eq (pattern-op p) :quote))
       (or (eq (pattern-op p) :target)
           (some #'pattern-has-target-p (pattern-elements p)))))

;;; Reading a pattern string

(defun pattern-keyword (name)
  "The keyword NAME in a pattern without interning: the KEYWORD symbol when it
exists, else an uninterned symbol PATTERN-KEYWORD-P accepts."
  (or (find-symbol name :keyword)
      (let ((s (make-symbol name)))
        (setf (get s 'pattern-keyword) t)
        s)))

(defun node-pattern (node)
  "NODE as pattern data. Symbols come back uninterned (keywords: see
PATTERN-KEYWORD); #. and other forms with no data reading are (:text …)."
  (case (node-kind node)
    (:symbol
     (let ((name (node-symbol-name node)))
       (cond ((keyword-node-p node) (pattern-keyword name))
             ((string= name "NIL") nil)
             (t (make-symbol name)))))
    (:list (mapcar #'node-pattern (flatten-conditionals (node-forms node))))
    (:string (node-value node))
    ((:number :character) (node-value node))
    (:quote (list 'quote (node-pattern (first (node-forms node)))))
    (:function (list 'function (node-pattern (first (node-forms node)))))
    (t (list :text (node-text node)))))

(defun read-pattern (string)
  "STRING's one form as pattern data, read by READ-SOURCE: nothing is
evaluated (#. stays text) and no symbol is interned anywhere. BAD-SELECTOR
when it does not read, is unbalanced, or has anything after the form."
  (let* ((ps (read-source string))
         (forms (flatten-conditionals (parsed-source-forms ps))))
    (flet ((fail (why) (error 'bad-selector :locator string :reason why)))
      (when (parsed-source-imbalances ps) (fail "unbalanced pattern"))
      (unless (parsed-source-clean-p ps) (fail "the pattern does not read"))
      (unless (= 1 (length forms))
        (fail "a pattern is one form: write (:nth N P), (:near LINE P) inside it"))
      (check-pattern (node-pattern (first forms)) string))))

(defun string-locator (string)
  "STRING as a locator. (…) is a pattern (READ-PATTERN). Shorthand:
path:0.2.1, line:12[:col], offset:N, hash:H, comment:N[-M]; \"op name
[(specializers)]\" a definition; anything else a string selector. A name with
a slash (defun a/b) is the definition, or the selector when there is none."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) string))
         (colon (position #\: s)))
    (labels ((fail (why) (error 'bad-selector :locator string :reason why))
             (ints (text separator example)
               (loop with start = 0
                     for end = (position separator text :start start)
                     for part = (subseq text start end)
                     collect (if (and (plusp (length part)) (every #'digit-char-p part))
                                 (parse-integer part)
                                 (fail (format nil "write it as ~A, with nothing after it" example)))
                     while end do (setf start (1+ end))))
             (prefix-p (name) (and colon (string-equal (subseq s 0 colon) name)))
             (after () (subseq s (1+ colon)))
             (definition ()
               (let* ((space (position #\Space s))
                      (op (subseq s 0 space))
                      (rest (string-trim " " (subseq s space)))
                      (paren (position #\( rest))
                      (name (string-trim " " (if paren (subseq rest 0 paren) rest))))
                 (when (and (find-if (lambda (c) (member c '(#\Space #\Tab))) name)
                            (not (char= (char name 0) #\|)))
                   (fail (format nil "give one locator, e.g. \"~A ~A\"~@[ or \"~A\"~]" op (subseq name 0 (position #\Space name))
                                 (find-if (lambda (w) (alexandria:starts-with-subseq "path:" w))
                                          (uiop:split-string name :separator " ")))))
                 (if paren
                     (list :definition op name (subseq rest paren))
                     (list :definition op rest)))))
      (cond ((and (plusp (length s)) (char= (char s 0) #\())
             (list :pattern (read-pattern s)))
            ((prefix-p "path") (cons :path (ints (after) #\. "path:7 or path:0.2.1")))
            ((prefix-p "line")
             (destructuring-bind (line &optional (column 0) &rest more)
                 (ints (after) #\: "line:12 or line:12:4")
               (when more (fail "write it as line:12 or line:12:4"))
               (list :line line :column column)))
            ((prefix-p "offset") (list :offset (first (ints (after) #\, "offset:120"))))
            ((prefix-p "hash") (list :hash (after)))
            ((prefix-p "comment")
             (destructuring-bind (line &optional last &rest more)
                 (ints (after) #\- "comment:12 or comment:12-14")
               (when more (fail "write it as comment:12 or comment:12-14"))
               (list* :comment line (and last (list last)))))
            ((or (zerop (length s))
                 (find-if (lambda (c) (find c "@[~")) s)
                 (search "//" s)
                 (find (char s 0) "*:\"/")
                 (not (find #\Space s)))
             (parse-selector s))
            ((find #\/ s)
             (let ((old (handler-case (definition) (bad-selector () nil))))
               (if old (list :either old (parse-selector s)) (parse-selector s))))
            (t (definition))))))

(defun locator-list (locator)
  "LOCATOR, a list headed by one of +LOCATOR-KINDS+, checked and in the form
LOCATE resolves. Read as pattern data its symbols are uninterned: a
(:definition …) part that is not a string is its pattern text, a
(:select \"…\") string is parsed (PARSE-SELECTOR). BAD-SELECTOR when the list
has the wrong shape."
  (let ((args (rest locator)))
    (labels ((fail (why) (error 'bad-selector :locator locator :reason why))
             (count-in (min max example)
               (unless (and (null (cdr (last args))) (<= min (length args) max))
                 (fail (format nil "write it as ~A" example))))
             (index-p (x) (typep x '(integer 0)))
             (indexes (example)
               (unless (every #'index-p args)
                 (fail (format nil "write it as ~A, with non-negative integers" example))))
             (text (x) (if (stringp x) x (pattern-string x))))
      (count-in 0 most-positive-fixnum "(kind …)")
      (ecase (first locator)
        (:path (indexes "(:path 0 2 1)") locator)
        (:offset (count-in 1 1 "(:offset 120)") (indexes "(:offset 120)") locator)
        (:comment (count-in 1 2 "(:comment 12) or (:comment 12 14)")
                  (indexes "(:comment 12) or (:comment 12 14)") locator)
        (:line (unless (or (and (= (length args) 1) (index-p (first args)))
                           (and (= (length args) 3) (index-p (first args))
                                (eq (second args) :column) (index-p (third args))))
                 (fail "write it as (:line 12) or (:line 12 :column 4)"))
               locator)
        (:hash (count-in 1 1 "(:hash \"…\")") (list :hash (text (first args))))
        (:definition (count-in 2 3 "(:definition defun name) or (:definition defmethod name (specializers))")
                     (cons :definition (mapcar #'text args)))
        (:select (cond ((and (= (length args) 1) (stringp (first args)))
                        (parse-selector (first args)))
                       ((every #'consp args) locator)
                       (t (fail "write it as (:select \"defun foo/let\")"))))
        (:pattern (count-in 1 1 "(:pattern P)") locator)
        (:either (count-in 2 2 "(:either locator locator)")
                 (list :either (locator-form (first args)) (locator-form (second args))))))))

(defun locator-form (locator)
  "LOCATOR as LOCATE resolves it: a string through STRING-LOCATOR, a list
headed by a locator kind through LOCATOR-LIST, any other form a pattern."
  (cond ((stringp locator) (string-locator locator))
        ((and (consp locator) (find (first locator) +locator-kinds+)) (locator-list locator))
        (t (list :pattern locator))))

;;; Matching a pattern

(defvar *role-context* nil
  "The form whose role forms a (:child (:body)) step is looking at, or NIL.")

(defvar *tracking* nil "True while looking for the deepest partial match.")
(defvar *trail* '() "Pattern pieces matched so far, newest first (when tracking).")
(defvar *partial* nil "(depth matched-text wanted) of the deepest miss (when tracking).")

(defmacro with-trail ((piece) &body body)
  `(let ((*trail* (if *tracking* (cons ,piece *trail*) *trail*))) ,@body))

(defun trail-text (trail)
  (with-output-to-string (out)
    (let ((previous nil))
      (dolist (piece (reverse trail))
        (when (and previous (string/= previous "(")) (write-char #\Space out))
        (write-string piece out)
        (setf previous piece)))))

(defmacro note-miss (control &rest args)
  `(when *tracking* (record-miss (format nil ,control ,@args))))

(defun record-miss (wanted)
  (let ((depth (length *trail*)))
    (when (or (null *partial*) (> depth (first *partial*)))
      (setf *partial* (list depth (trail-text *trail*) wanted)))))

(defvar *picks* nil "EQ table: (:nth …) / (:near …) pattern → alist (pool . chosen).")

(defmacro with-picks (&body body)
  `(let ((*picks* (or *picks* (make-hash-table :test #'eq)))) ,@body))

(defun sort-nodes (nodes)
  (stable-sort (remove-duplicates nodes :test #'eq :from-end t) #'< :key #'node-start))

(defun match-atom (p node)
  "A pattern symbol matches a symbol of that name in any package, a keyword
included; a pattern keyword only a keyword."
  (cond ((pattern-keyword-p p)
         (and (keyword-node-p node) (string-equal (node-symbol-name node) (symbol-name p))))
        ((null p)
         (or (and (eq (node-kind node) :list) (null (node-forms node)))
             (and (eq (node-kind node) :symbol) (not (keyword-node-p node))
                  (string-equal (node-symbol-name node) "NIL"))))
        ((symbolp p)
         (and (eq (node-kind node) :symbol)
              (string-equal (node-symbol-name node) (symbol-name p))))
        ((stringp p) (and (eq (node-kind node) :string) (equal (node-value node) p)))
        (t (and (member (node-kind node) '(:number :character))
                (equal (prin1-to-string (node-value node)) (prin1-to-string p))))))

(defun match-node (p node pool)
  "→ (values ok targets): NODE matches pattern P; TARGETS are the nodes its
(:target …) marks. POOL is the list NODE came from, for (:nth …) / (:near …)."
  (let ((op (pattern-op p)))
    (cond ((pattern-hole p) (values t nil))
          (op (match-operator op p node pool))
          ((consp p) (match-list p node))
          (t (values (match-atom p node) nil)))))

(defun match-list (p node)
  (case (node-kind node)
    (:list (let ((forms (flatten-conditionals (node-forms node))))
             (with-trail ("(") (match-seq p forms node forms))))
    ((:quote :function)
     (if (and (= (length p) 2) (symbolp (first p))
              (string-equal (symbol-name (first p))
                            (if (eq (node-kind node) :quote) "QUOTE" "FUNCTION")))
         (match-node (second p) (first (node-forms node)) nil)
         (values nil nil)))
    (t (values nil nil))))

(defun role-span (parent role nodes)
  "→ (values ok members rest): ROLE's forms of PARENT, when they lie in NODES
(a role takes the forms before it too), and the nodes after them. An empty
@body takes everything left; an empty @doc or @decls nothing."
  (let ((members (role-nodes parent role)))
    (if (null members)
        (values t nil (if (eq role :body) nil nodes))
        (let ((tail (member (first members) nodes)))
          (if (and tail (>= (length tail) (length members)) (every #'eq members tail))
              (values t members (nthcdr (length members) tail))
              (values nil nil nil))))))

(defun match-seq (pats nodes parent pool)
  "Match element patterns PATS against NODES, the rest of PARENT's forms (POOL:
all of them). __ and ___ take as many forms as they can and give back; a
navigation form ((:deep …) (:child …) (:top …) (:key …)) constrains PARENT and
takes no form; a role takes its forms."
  (if (null pats)
      (if nodes
          (progn (note-miss "but the form goes on after it") (values nil nil))
          (values t nil))
      (let* ((p (first pats))
             (hole (pattern-hole p))
             (op (pattern-op p))
             (inner-op (and (eq op :target) (pattern-op (second p)))))
        (flet ((then (rest-nodes targets)
                 (with-trail ((render-pattern p))
                   (multiple-value-bind (ok more) (match-seq (rest pats) rest-nodes parent pool)
                     (if ok (values t (union targets more)) (values nil nil))))))
          (cond
            ((member hole '(:some :any))
             (let ((all (some #'pattern-has-target-p (rest pats)))
                   (least (if (eq hole :some) 1 0))
                   (ok nil)
                   (targets '()))
               (when (< (length nodes) least)
                 (note-miss "but the form ends before `__`"))
               (loop for k from (length nodes) downto least
                     do (multiple-value-bind (ok2 more) (then (nthcdr k nodes) nil)
                          (when ok2
                            (setf ok t targets (union targets more))
                            (unless all (return)))))
               (values ok targets)))
            ((or (find op +role-operators+) (find inner-op +role-operators+))
             (let ((role-p (if inner-op (second p) p)))
               (multiple-value-bind (ok members rest-nodes) (role-span parent (first role-p) nodes)
                 (if (not ok)
                     (progn (note-miss "but not its ~(~A~) next" (first role-p)) (values nil nil))
                     (multiple-value-bind (ok2 inner)
                         (if (rest role-p)
                             (with-trail ("(") (match-seq (rest role-p) members parent members))
                             (values t nil))
                       (if ok2
                           (then rest-nodes (union inner (and inner-op (copy-list members))))
                           (values nil nil)))))))
            ((find op +navigation-operators+)
             (let ((found (navigate parent p)))
               (if found
                   (then nodes (and (pattern-has-target-p p) found))
                   (progn (note-miss "but no `~A` ~A" (render-pattern (car (last p)))
                                     (case op (:deep "inside it") (:child "in it") (:top "at top level")
                                       (t (format nil "after ~A" (render-pattern (second p))))))
                     (values nil nil)))))
            ((null nodes)
             (note-miss "but the form ends before `~A`" (render-pattern p))
             (values nil nil))
            (t (multiple-value-bind (ok targets) (match-node p (first nodes) pool)
                 (if ok
                     (then (rest nodes) targets)
                     (progn (note-miss "but not `~A` next" (render-pattern p)) (values nil nil))))))))))

(defun pick-result (p pool)
  "The one result (:nth N P) / (:near LINE P) picks among P's results in POOL."
  (flet ((pick ()
           (let ((results (pattern-results (third p) pool)))
             (first (if (eq (first p) :nth)
                        (pick-index results (second p))
                        (pick-nearest results (second p)))))))
    (if *picks*
        (let ((cell (assoc pool (gethash p *picks*) :test #'eq)))
          (if cell
              (cdr cell)
              (let ((chosen (pick)))
                (push (cons pool chosen) (gethash p *picks*))
                chosen)))
        (pick))))

(defun match-operator (op p node pool)
  (ecase op
    (:target (if (match-node (second p) node pool) (values t (list node)) (values nil nil)))
    (:quote (let ((*literal* t)) (values (match-node (second p) node pool) nil)))
    (:or (let ((ok nil) (targets '()))
           (dolist (alt (rest p) (values ok targets))
             (multiple-value-bind (ok2 more) (match-node alt node pool)
               (when ok2 (setf ok t targets (union targets more)))))))
    (:and (let ((targets '()))
            (dolist (part (rest p) (values t targets))
              (multiple-value-bind (ok more) (match-node part node pool)
                (unless ok (return (values nil nil)))
                (setf targets (union targets more))))))
    (:def (destructuring-bind (operator name &optional specializers) (rest p)
            (values (definition-match-p node (pattern-string operator) (pattern-string name)
                      (and specializers (pattern-string specializers)))
                    nil)))
    (:text (values (equal (node-text node) (second p)) nil))
    ((:deep :child :top :key)
     (let ((found (navigate node p)))
       (values (and found t) (and (pattern-has-target-p p) found))))
    ((:body :args :doc :decls)
     (let ((parent (or *role-context* (step-parent node))))
       (values (and parent (member node (role-nodes parent op)) t) nil)))
    ((:nth :near)
     (let ((chosen (pick-result p pool)))
       (multiple-value-bind (ok targets) (match-node (third p) node pool)
         (cond ((not (and ok chosen)) (values nil nil))
               ((pattern-has-target-p (third p))
                (if (member chosen targets) (values t (list chosen)) (values nil nil)))
               (t (values (eq node chosen) nil))))))))

(defun pattern-results (p pool)
  "What P picks out of POOL, in file order: its (:target …) nodes, or the
nodes it matches."
  (let ((has (pattern-has-target-p p)) (out '()))
    (dolist (n pool)
      (multiple-value-bind (ok targets) (match-node p n pool)
        (when ok (if has (setf out (append targets out)) (push n out)))))
    (sort-nodes out)))

(defun pattern-head-like-p (p)
  "P picks lists by their head, like a (x …) step, so a / step with it also
looks into a bindings or slot list."
  (case (pattern-op p)
    ((:target :nth :near) (pattern-head-like-p (car (last p))))
    (:and (pattern-head-like-p (second p)))
    ((nil) (and (consp p) (first p) (symbolp (first p))
                (not (pattern-hole (first p))) (not (pattern-keyword-p (first p)))))
    (t nil)))

(defun pattern-role (p)
  "The role P tests at its core: (:target (:body)), (:nth 2 (:args)), (:and (:doc) …)."
  (let ((op (pattern-op p)))
    (cond ((find op +role-operators+) op)
          ((find op '(:target :nth :near)) (pattern-role (car (last p))))
          ((eq op :and) (pattern-role (second p))))))

;;; An index of a file's nodes by head, symbol or literal value, so that a
;;; search for (let ___) or (setf x _) looks only at what can match.

(defvar *index-memo* nil "(root . table) of the last ROOT-INDEX call.")

(defun node-key (node)
  (case (node-kind node)
    ((:list :quote :function) (let ((h (step-head-name node))) (and h (cons :head (string-upcase h)))))
    (:symbol (cons :symbol (string-upcase (node-symbol-name node))))
    (:string (cons :string (node-value node)))
    ((:number :character) (cons :atom (prin1-to-string (node-value node))))))

(defun pattern-key (p)
  "The NODE-KEY every node P matches has, or NIL when P does not fix one."
  (let ((op (pattern-op p)))
    (cond ((find op '(:nth :near :target)) (pattern-key (car (last p))))
          ((eq op :and) (some #'pattern-key (rest p)))
          ((or op (pattern-hole p) (null p)) nil)
          ((consp p) (let ((h (first p)))
                       (and h (symbolp h) (not (pattern-hole h))
                            (cons :head (string-upcase (symbol-name h))))))
          ((symbolp p) (cons :symbol (string-upcase (symbol-name p))))
          ((stringp p) (cons :string p))
          ((or (numberp p) (characterp p)) (cons :atom (prin1-to-string p))))))

(defun root-index (root)
  (let ((memo *index-memo*))
    (if (eq (car memo) root)
        (cdr memo)
        (let ((table (make-hash-table :test #'equal)))
          (dolist (n (reverse (step-descendants root)))
            (let ((key (node-key n)))
              (when key (push n (gethash key table)))))
          (setf *index-memo* (cons root table))
          table))))

(defun scope-pool (context p)
  "The nodes below CONTEXT a search for P looks at, in file order."
  (let* ((key (pattern-key p))
         (bucket (and key (gethash key (root-index (node-root context))))))
    (cond ((null key) (step-descendants context))
          ((null (node-parent context)) bucket)
          ((> (length bucket) 64) (step-descendants context))
          (t (let ((start (node-start context)) (end (node-end context)))
               (remove-if-not (lambda (n) (and (not (eq n context))
                                               (<= start (node-start n)) (<= (node-end n) end)))
                              bucket))))))

(defun navigate (context p)
  "Results of the navigation form P from CONTEXT, in file order: (:deep X) any
depth below, (:child X) a / step, (:top X) the top level, (:key :k X) the
value after :k. A (:child X) whose X is a role takes CONTEXT's role forms."
  (let* ((x (car (last p)))
         (role (and (eq (first p) :child) (pattern-role x)))
         (*role-context* (and role context)))
    (ecase (first p)
      (:deep (if (eq (pattern-op x) :key)
                 (let ((name (symbol-name (second x))))
                   (pattern-results (third x)
                                    (loop for n in (cons context (step-descendants context))
                                          append (keyword-values n name))))
                 (pattern-results x (scope-pool context x))))
      (:child (cond (role (pattern-results x (role-nodes context role)))
                    ((pattern-results x (step-children context)))
                    ((pattern-head-like-p x)
                     (let ((roles (node-roles context)))
                       (sort-nodes
                        (loop for container in (list (getf roles :args) (getf roles :slots))
                              when (list-node-p container)
                                append (pattern-results x (step-children container))))))))
      (:top (pattern-results x (top-level-forms (node-root context))))
      (:key (pattern-results x (keyword-values context (symbol-name (second p))))))))

(defun pattern-of (pattern)
  (cond ((stringp pattern) (read-pattern pattern))
        ((and (consp pattern) (eq (first pattern) :pattern)) (second pattern))
        (t pattern)))

(defun pattern-core (p)
  "P without the picking, context and navigation around it: what partial
matches try."
  (case (pattern-op p)
    ((:target :nth :near :deep :child :top :key) (pattern-core (car (last p))))
    (:in (pattern-core (third p)))
    (t p)))

(defun pattern-head-text (p)
  "The head of the list P's PATTERN-KEY comes from, as text (:file keeps its colon)."
  (let ((op (pattern-op p)))
    (cond ((find op '(:nth :near :target)) (pattern-head-text (car (last p))))
          ((eq op :and) (some (lambda (x) (and (pattern-key x) (pattern-head-text x))) (rest p)))
          ((and (null op) (consp p)) (render-pattern (first p))))))

(defun pattern-partials (root p &key (limit 5))
  "→ (values nodes detail): the forms below ROOT that P got furthest into,
best first, and what the best one matched before it failed. With none, the
forms whose head is like P's."
  (let ((core (pattern-core p)) (scored '()))
    (with-picks
      (dolist (n (step-descendants root))
        (let ((*tracking* t) (*trail* '()) (*partial* nil))
          (match-node core n nil)
          (when (and *partial* (> (first *partial*) 1))
            (push (cons n *partial*) scored)))))
    (setf scored (stable-sort (nreverse scored) #'> :key #'second))
    (if scored
        (values (mapcar #'first (subseq scored 0 (min limit (length scored))))
                (destructuring-bind (depth text wanted) (rest (first scored))
                  (declare (ignore depth))
                  (format nil "matched `~A` ~A" text wanted)))
        (let* ((key (pattern-key core))
               (similar (and (eq (car key) :head)
                             (remove-if-not (lambda (n)
                                              (let ((h (step-head-name n)))
                                                (and h (>= (length h) (min 3 (length (cdr key))))
                                                     (similar-name-p (cdr key) h))))
                                            (step-descendants root)))))
          (values (subseq similar 0 (min limit (length similar)))
                  (and similar (format nil "no `(~A …)`" (pattern-head-text core))))))))

(defun sort-by-distance (nodes line)
  "NODES nearest LINE first; a tie keeps file order (the enclosing form first)."
  (stable-sort (copy-list nodes) #'< :key (lambda (n) (abs (- (node-line n) line)))))

(defun context-node (parsed c whole &optional scope)
  "The one node context C finds: a string locator, a locator list or a
pattern. A pattern C is searched below SCOPE (the enclosing (:in …) context's
node) when there is one, else in the whole file."
  (handler-case
      (if (or (null scope) (stringp c) (and (consp c) (find (first c) +locator-kinds+)))
          (locate parsed (if (or (stringp c) (and (consp c) (find (first c) +locator-kinds+)))
                             c
                             (list :pattern c)))
          (let ((nodes (search-pattern parsed c scope (list :pattern c))))
            (cond ((null nodes)
                   (multiple-value-bind (close detail) (pattern-partials scope c)
                     (error 'locator-not-found :locator (list :pattern c) :close close :detail detail)))
                  ((rest nodes)
                   (restart-case (error 'ambiguous-locator :locator (list :pattern c) :candidates nodes)
                     (use-value (node)
                       :report "Use one of the candidate nodes"
                       node)))
                  (t (first nodes)))))
    (locator-not-found (e)
      (error 'locator-not-found :locator whole :close (locator-not-found-close e)
                                :detail (format nil "its context ~A finds nothing~@[: ~A~]"
                                                (if (stringp c) (prin1-to-string c) (render-pattern c))
                                                (locator-not-found-detail e))))))

(defun pattern-scope (parsed p whole &optional scope)
  "The node P's matches are searched below: the innermost (:in C …)
context's node, each context found inside the one around it; else SCOPE or
the file root."
  (case (pattern-op p)
    (:in (pattern-scope parsed (third p) whole (context-node parsed (second p) whole scope)))
    ((:nth :near) (pattern-scope parsed (third p) whole scope))
    (t (or scope (parsed-source-root parsed)))))

(defun search-pattern (parsed p scope whole)
  "→ (values nodes ordered): P's matches below SCOPE (NIL: the whole file);
ORDERED when (:near …) sorted them by distance."
  (case (pattern-op p)
    (:in (search-pattern parsed (third p) (context-node parsed (second p) whole scope) whole))
    (:near (values (sort-by-distance (search-pattern parsed (third p) scope whole) (second p)) t))
    (:nth (let* ((nodes (search-pattern parsed (third p) scope whole))
                 (picked (pick-index nodes (second p))))
            (when (and nodes (null picked))
              (error 'locator-not-found :locator whole :close (subseq nodes 0 (min 5 (length nodes)))
                                        :detail (format nil "(:nth ~D …) but ~D match~:[es~;~]"
                                                        (second p) (length nodes) (= 1 (length nodes)))))
            (values picked nil)))
    (t (values (with-picks
                 (navigate (or scope (parsed-source-root parsed))
                           (if (find (pattern-op p) '(:top :child :deep)) p (list :deep p))))
               nil))))

(defun keyed-matches (scope p)
  "P's matches below SCOPE, in file order."
  (with-picks (pattern-results p (scope-pool scope p))))

(defun pattern-nodes (parsed pattern)
  "Every node PATTERN — (:pattern P), P, or a string for READ-PATTERN —
reaches in PARSED, in file order (one node under (:near …)). Context
selectors say where P is searched, inside out: (:in C P) below the one node C
finds, (:near LINE P) ordered by distance from LINE; with none, the whole
file. (:nth N P) then picks one. Signals LOCATOR-NOT-FOUND naming a context
that found nothing, or with the deepest partial match of P, the forms that
came closest, and a hint for a keyword head one typo from an operator."
  (let* ((p (check-pattern (pattern-of pattern)))
         (whole (list :pattern p)))
    (multiple-value-bind (nodes ordered) (search-pattern parsed p nil whole)
      (cond ((null nodes)
             (multiple-value-bind (close detail) (pattern-partials (pattern-scope parsed p whole) p)
               (let ((hint (operator-typo p)))
                 (error 'locator-not-found :locator whole :close close
                                           :detail (if (and detail hint)
                                                       (format nil "~A; ~A" detail hint)
                                                       (or detail hint))))))
            (ordered (list (first nodes)))
            (t nodes)))))

(defun test-pattern (test)
  "The pattern a selector step TEST stands for (a :keyword step: its value, _)."
  (ecase (first test)
    ((:any :keyword) (make-symbol "_"))
    (:head (list (make-symbol (second test)) (make-symbol "___")))
    (:definition (list* :def (rest test)))
    (:string (second test))
    (:role (list (second test)))
    (:pattern (second test))))

(defun selector-pattern (selector)
  "The (:pattern P) locator that reaches what SELECTOR (parsed or a string)
reaches: each / step a (:child …), each // step a (:deep …), a keyword step
(:key :k …), a role step (:child (:body))."
  (let ((selector (if (stringp selector) (parse-selector selector) selector))
        (inner nil))
    (dolist (step (reverse (rest selector)) (list :pattern inner))
      (destructuring-bind (axis test &key &allow-other-keys) step
        (let* ((here (test-pattern test))
               (x (if inner (list :and here inner) (list :target here))))
          (setf inner
                (cond ((eq (first test) :keyword)
                       (let ((x (list :key (pattern-keyword (second test)) x)))
                         (if (eq axis :child) x (list :deep x))))
                      ((eq axis :child) (list :child x))
                      (t (list :deep x)))))))))

(defun step-candidates (context axis test)
  "Every node TEST matches from CONTEXT along AXIS, in order. A (:head x) step
that finds no child also looks into CONTEXT's @args / slot list: let/(x …).
A (:pattern P) step is (:child P) or (:deep P) from CONTEXT."
  (if (eq (first test) :pattern)
      (with-picks (navigate context (list (if (eq axis :child) :child :deep) (second test))))
      (ecase axis
        (:child
         (case (first test)
           (:keyword (keyword-values context (second test)))
           (:role (role-nodes context (second test)))
           (t (or (remove-if-not (lambda (n) (test-match-p test n)) (step-children context))
                  (when (eq (first test) :head)
                    (let ((roles (node-roles context)))
                      (loop for container in (list (getf roles :args) (getf roles :slots))
                            when (list-node-p container)
                              append (remove-if-not (lambda (n) (test-match-p test n))
                                                    (step-children container)))))))))
        (:descendant
         (case (first test)
           (:keyword (loop for n in (cons context (step-descendants context))
                           append (keyword-values n (second test))))
           (:role (error 'bad-selector :locator test :reason "a role step follows /, not //"))
           (t (remove-if-not (lambda (n) (test-match-p test n)) (step-descendants context))))))))

(defun pick-index (matches index)
  (let ((n (length matches)))
    (cond ((null index) matches)
          ((eq index :last) (last matches))
          ((plusp index) (let ((m (nth (1- index) matches))) (and m (list m))))
          (t (let ((k (+ n index))) (and (>= k 0) (list (nth k matches))))))))

(defun node-line (node)
  (values (offset-line-column (node-source node) (node-start node))))

(defun pick-nearest (nodes line)
  (if (and line (rest nodes))
      (list (first (stable-sort (copy-list nodes) #'<
                                :key (lambda (n) (abs (- (node-line n) line))))))
      nodes))

(defun select-step (contexts step)
  (destructuring-bind (axis test &key &allow-other-keys) step
    (let ((out '()))
      (dolist (c contexts)
        (dolist (n (step-candidates c axis test))
          (pushnew n out)))
      (stable-sort (nreverse out) #'< :key #'node-start))))

;;; Close matches for a step that found nothing

(defun edit-distance (a b)
  "Levenshtein distance, case-insensitive."
  (let ((row (make-array (1+ (length b)))))
    (dotimes (j (1+ (length b))) (setf (svref row j) j))
    (loop for i from 1 to (length a)
          do (let ((diagonal (svref row 0)))
               (setf (svref row 0) i)
               (loop for j from 1 to (length b)
                     do (let ((above (svref row j)))
                          (setf (svref row j)
                                (min (1+ above) (1+ (svref row (1- j)))
                                     (+ diagonal (if (char-equal (char a (1- i)) (char b (1- j))) 0 1))))
                          (setf diagonal above)))))
    (svref row (length b))))

(defun similar-name-p (wanted name)
  (and name
       (or (search wanted name :test #'char-equal)
           (search name wanted :test #'char-equal)
           (<= (edit-distance wanted name) (max 1 (min 3 (floor (length wanted) 3)))))))

(defun close-matches (contexts step &key (limit 10))
  "Nodes near what STEP asked for at its level: every match when only its
index missed, else similar names."
  (destructuring-bind (axis test &key &allow-other-keys) step
    (let* ((exact (loop for c in contexts
                        append (handler-case (step-candidates c axis test)
                                 (bad-selector () nil))))
           (pool (unless exact
                   (remove-duplicates
                    (loop for c in contexts
                          append (if (eq axis :child) (step-children c) (step-descendants c))))))
           (found
             (or exact
                 (ecase (first test)
                   (:definition
                    (flet ((def-p (n) (named-definition-name n)))
                      (let ((op (bare-operator-name (second test))) (name (third test)))
                        (or (remove-if-not (lambda (n) (and (equalp (node-head-name n) op)
                                                            (similar-name-p name (definition-name-string n))))
                                           pool)
                            (remove-if-not (lambda (n) (and (def-p n) (similar-name-p name (definition-name-string n))))
                                           pool)
                            (remove-if-not (lambda (n) (equalp (node-head-name n) op)) pool)))))
                   (:head (remove-if-not (lambda (n) (similar-name-p (second test) (node-head-name n))) pool))
                   (:keyword (loop for c in contexts
                                   append (if (eq axis :child)
                                              (keyword-values c nil)
                                              (loop for n in (cons c (step-descendants c))
                                                    append (keyword-values n nil)))))
                   (:string (remove :string pool :key #'node-kind :test-not #'eq))
                   ((:role :any) nil)))))
      (subseq found 0 (min limit (length found))))))

(defun selector-text (selector)
  "The string a parsed SELECTOR came from."
  (format nil "~{~A~}" (mapcar (lambda (step) (or (getf (cddr step) :text) "?")) (rest selector))))

(defun select-nodes (parsed selector)
  "Every node SELECTOR (a (:select …) locator or its string) reaches in
PARSED, in order. Signals LOCATOR-NOT-FOUND naming the first step that found
nothing, with close matches at that level."
  (let* ((selector (if (stringp selector) (parse-selector selector) selector))
         (contexts (list (parsed-source-root parsed))))
    (loop for step in (rest selector)
          for k from 1
          do (let ((next (select-step contexts step)))
               (unless next
                 (error 'locator-not-found :locator selector :step k
                                           :close (close-matches contexts step)))
               (setf contexts next)))
    contexts))

;;; Parsing

(defparameter +step-terminators+ '(#\/ #\[ #\~ #\Space #\Tab))

(defun parse-selector (string)
  "STRING as a (:select step …) locator; BAD-SELECTOR when it does not parse.
Syntax: steps joined by / (child) or // (any depth); a leading // starts
anywhere. A step is * | head | op name [(specializers)] | (pattern) | :keyword
| \"string\" | @body @args @doc @decls. No picks: wrap a pattern, (:nth N P)
or (:near LINE P)."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) string))
        (i 0)
        (steps '()))
    (labels ((peek (&optional (k 0))
               (and (< (+ i k) (length s)) (char s (+ i k))))
             (fail (why)
               (error 'bad-selector :locator string :reason why :position i))
             (skip-blanks ()
               (loop while (member (peek) '(#\Space #\Tab)) do (incf i)))
             (read-token (stops)
               (if (eql (peek) #\|)
                   (let ((end (position #\| s :start (1+ i))))
                     (unless end (fail "unclosed |"))
                     (prog1 (subseq s (1+ i) end) (setf i (1+ end))))
                   (let ((start i))
                     (loop while (and (peek) (not (member (peek) stops))) do (incf i))
                     (subseq s start i))))
             (read-balanced ()
               (let ((start i) (depth 0))
                 (loop (let ((c (peek)))
                         (cond ((null c) (fail "unclosed ("))
                               ((char= c #\() (incf depth))
                               ((char= c #\)) (decf depth)))
                         (incf i)
                         (when (zerop depth) (return (subseq s start i)))))))
             (read-string ()
               ;; → (values contents text-with-quotes)
               (let ((start i) (out (make-string-output-stream)))
                 (incf i)
                 (loop (let ((c (peek)))
                         (cond ((null c) (fail "unclosed \""))
                               ((char= c #\\) (incf i) (when (peek) (write-char (peek) out)) (incf i))
                               ((char= c #\") (incf i)
                                (return (values (get-output-stream-string out) (subseq s start i))))
                               (t (write-char c out) (incf i)))))))
             (read-test ()
               (let ((c (peek)))
                 (cond ((null c) (fail "a step is missing"))
                       ((and (char= c #\*) (member (peek 1) (cons nil +step-terminators+)))
                        (incf i) (list :any))
                       ((char= c #\@)
                        (incf i)
                        (let* ((word (read-token +step-terminators+))
                               (role (find word '(:body :args :doc :decls) :test #'string-equal)))
                          (unless role (fail (format nil "unknown role @~A; use @body, @args, @doc or @decls" word)))
                          (list :role role)))
                       ((char= c #\") (list :string (values (read-string))))
                       ((char= c #\:)
                        (incf i)
                        (let ((name (read-token +step-terminators+)))
                          (when (zerop (length name)) (fail "a keyword step needs a name"))
                          (list :keyword (string-upcase name))))
                       ((char= c #\()
                        (list :pattern (read-pattern (read-balanced))))
                       (t
                        (let ((op (read-token +step-terminators+)))
                          (when (zerop (length op)) (fail "a step is missing"))
                          (skip-blanks)
                          (if (or (null (peek)) (member (peek) '(#\/ #\[ #\~)))
                              (list :head (bare-operator-name op))
                              (let ((name (case (peek)
                                            (#\( (read-balanced))
                                            (#\" (nth-value 1 (read-string)))
                                            (t (read-token +step-terminators+)))))
                                (when (zerop (length name)) (fail "a definition step needs a name"))
                                (let ((after i))
                                  (skip-blanks)
                                  (if (eql (peek) #\()
                                      (list :definition (string-downcase op) name (read-balanced))
                                      (progn (setf i after)
                                             (list :definition (string-downcase op) name))))))))))))
      (let ((axis :child) (start 0))
        (cond ((and (eql (peek) #\/) (eql (peek 1) #\/)) (setf axis :descendant) (incf i 2))
              ((eql (peek) #\/) (incf i)))
        (loop
          (skip-blanks)
          (let ((test (read-test)))
            (when (member (peek) '(#\[ #\~))
              (fail "a selector has no [n] or ~L: pick with a pattern, (:nth N P) or (:near LINE P)"))
            (when (and (eq (first test) :role) (eq axis :descendant))
              (fail "a role step follows /, not //"))
            (push (list axis test :text (string-trim " " (subseq s start i))) steps))
          (skip-blanks)
          (setf start i)
          (cond ((null (peek)) (return))
                ((and (eql (peek) #\/) (eql (peek 1) #\/)) (setf axis :descendant) (incf i 2))
                ((eql (peek) #\/) (setf axis :child) (incf i))
                (t (fail (format nil "unexpected ~S" (peek))))))))
    (cons :select (nreverse steps))))

;;; Rendering: NODE-SELECTOR

(defun token-safe-p (string stops)
  (and (plusp (length string))
       (notany (lambda (c) (member c stops)) string)
       (not (find #\| string))))

(defparameter +render-stops+ '(#\/ #\[ #\] #\~ #\Space #\Tab #\Newline #\( #\) #\"))

(defun render-symbol-name (name)
  (let ((name (string-downcase name)))
    (if (and (token-safe-p name +render-stops+) (not (find (char name 0) ":@")))
        name
        (format nil "|~A|" name))))

(defun render-test (test)
  (ecase (first test)
    (:any "*")
    (:head (let ((name (string-downcase (second test))))
             (if (and (token-safe-p name +render-stops+)
                      (not (find (char name 0) ":@\"("))
                      (string/= name "*"))
                 name
                 (format nil "(~A ___)" (if (token-safe-p name '(#\Space #\Tab #\Newline #\)))
                                            name
                                            (format nil "|~A|" name))))))
    (:definition
     (destructuring-bind (op name &optional specializers) (rest test)
       (format nil "~A ~A~@[ ~A~]" (render-symbol-name op)
               (if (find (char name 0) "(\"") name (render-symbol-name name))
               specializers)))
    (:keyword (format nil ":~A" (render-symbol-name (second test))))
    (:string (with-output-to-string (out)
               (write-char #\" out)
               (loop for c across (second test)
                     do (when (member c '(#\" #\\)) (write-char #\\ out))
                        (write-char c out))
               (write-char #\" out)))
    (:role (format nil "@~(~A~)" (second test)))
    (:pattern (render-pattern (second test)))))

(defun node-tests (node)
  "Tests that may pick NODE out, most telling first."
  (let* ((head (step-head-name node))
         (name (named-definition-name node))
         (previous (let ((p (node-parent node)))
                     (and (list-node-p p)
                          (loop for (a b) on (flatten-conditionals (node-forms p))
                                when (eq b node) return a))))
         (tests '()))
    (when name
      (push (list :definition (string-downcase head) (string-downcase name)) tests)
      (when (string-equal head "DEFMETHOD")
        (let ((specializers (method-specializers-string node)))
          (when specializers
            (push (list :definition (string-downcase head) (string-downcase name) specializers) tests)))))
    (when (and previous (keyword-node-p previous))
      (push (list :keyword (node-symbol-name previous)) tests))
    (when head (push (list :head head) tests))
    (let ((v (and (eq (node-kind node) :string) (node-value node))))
      (when (and (stringp v) (<= (length v) 40) (not (find #\Newline v)))
        (push (list :string v) tests)))
    (push (list :any) tests)
    (case (node-kind node)
      (:list (push (list :role :args) tests))
      (:string (push (list :role :doc) tests)))
    tests))

(defun best-step (context node axis)
  "→ (values step-string score) for the cheapest step from CONTEXT that reaches
NODE alone along AXIS, or NIL. A definition step costs 0 (and ends the
search); * costs extra."
  (let ((best nil) (best-score nil))
    (dolist (test (reverse (node-tests node)))
      (let ((matches (handler-case (step-candidates context axis test)
                       (bad-selector () nil))))
        (when (and (eq (first matches) node) (null (rest matches)))
          (let* ((text (render-test test))
                 (score (case (first test)
                          (:definition 0)
                          (:role 1)
                          (t (+ (max 2 (min 12 (length text)))
                                (if (eq (first test) :any) 20 0))))))
            (when (or (null best) (< score best-score))
              (setf best text best-score score))
            (when (zerop score) (return))))))
    (values best best-score)))

(defun string-selector (node)
  "Shortest string selector that reaches NODE alone (cheapest by BEST-STEP's
score): child steps from the root, a step that skips a bindings or slot list,
or a // jump from an ancestor. NIL when there is none."
  (when (and (expression-node-p node) (node-parent node)
             (not (eq (node-kind node) :feature-conditional)))
    (let* ((chain (coerce (loop for n = node then (step-parent n)
                                while n collect n into up
                                finally (return (reverse up)))
                          'vector))
           (k (1- (length chain)))
           (text (make-array (1+ k) :initial-element nil))
           (cost (make-array (1+ k) :initial-element nil)))
      (when (node-parent (aref chain 0))
        (return-from string-selector nil))
      (setf (aref text 0) "" (aref cost 0) 0)
      (flet ((consider (i from step score separator)
               (when (and step (aref text from))
                 (let ((total (+ (aref cost from) score (length separator))))
                   (when (or (null (aref cost i)) (< total (aref cost i)))
                     (setf (aref cost i) total
                           (aref text i) (if (and (zerop from) (string= separator "/")
                                                  (char/= (char step 0) #\())
                                             step
                                             (concatenate 'string (aref text from) separator step))))))))
        (loop for i from 1 to k
              do (loop for from in (list (- i 1) (- i 2))
                       when (>= from 0)
                         do (multiple-value-bind (step score) (best-step (aref chain from) (aref chain i) :child)
                              (consider i from step score "/")))
                 (when (= i k)
                   (loop for from from 0 to (- k 2)
                         do (multiple-value-bind (step score) (best-step (aref chain from) (aref chain i) :descendant)
                              (consider i from step score "//"))))))
      (aref text k))))

;;; Printing a node: its shortest pattern

(defun literal-safe-p (p)
  "P reads back as the same pattern: no holes, operators, locator-kind heads
or odd symbols."
  (cond ((consp p) (and (not (pattern-op p)) (not (find (first p) +locator-kinds+))
                        (every #'literal-safe-p p)))
        ((null p) t)
        ((symbolp p)
         (let ((name (symbol-name p)))
           (and (not (pattern-hole p))
                (string= name (string-upcase name))
                (token-safe-p name '(#\( #\) #\" #\' #\` #\, #\; #\# #\Space #\Tab #\Newline #\Return)))))
        ((stringp p) (not (find #\Newline p)))
        (t (or (numberp p) (characterp p)))))

(defun head-pattern (node)
  "NODE's head as pattern data for printed patterns: a symbol, a keyword
(:file), ((:quote :body) …) for a keyword an operator or a locator kind (an
(:in (:path …) P) context) also names; NIL when it would not read back."
  (let ((head (step-head-name node))
        (first-form (and (list-node-p node) (first (flatten-conditionals (node-forms node))))))
    (cond ((null head) nil)
          ((and first-form (keyword-node-p first-form))
           (let ((k (pattern-keyword head)))
             (and (literal-safe-p (make-symbol head))
                  (if (or (find k +pattern-operators+) (find k +locator-kinds+)) (list :quote k) k))))
          ((literal-safe-p (make-symbol head)) (make-symbol head)))))

(defun literal-pattern (node &optional (limit 40))
  "NODE's own text as pattern data, when short and plain."
  (when (and node (<= (- (node-end node) (node-start node)) limit))
    (let ((p (node-pattern node)))
      (and (literal-safe-p p) p))))

(defun node-patterns (node)
  "Patterns that may pick NODE out: (op name ___) and (op name args ___) for
a definition, else its text as data when short and plain, and (head ___); _."
  (let* ((head-symbol (head-pattern node))
         (forms (flatten-conditionals (node-forms node)))
         (name (and head-symbol (symbolp head-symbol) (not (pattern-keyword-p head-symbol))
                    (named-definition-name node) (literal-pattern (second forms))))
         (out '()))
    (cond (name
           (push (list head-symbol name (make-symbol "___")) out)
           (let ((third (literal-pattern (third forms))))
             (when third
               (push (list head-symbol name third (make-symbol "___")) out))))
          (t (let ((literal (literal-pattern node)))
               (when literal (push literal out)))
             (when head-symbol (push (list head-symbol (make-symbol "___")) out))))
    (push (make-symbol "_") out)
    (nreverse out)))

(defun picked (text matches node &optional (extra 0))
  "→ (values text score): TEXT, or (:nth N TEXT) when MATCHES holds more than
NODE; NIL when NODE is not among them. Score: the length, plus 8 for a pick
and 4 per step from an end, plus EXTRA."
  (let ((k (position node matches))
        (n (length matches)))
    (cond ((null k) (values nil nil))
          ((= n 1) (values text (+ (length text) extra)))
          (t (let* ((index (if (and (= k (1- n)) (> k 0)) -1 (1+ k)))
                    (out (format nil "(:nth ~D ~A)" index text)))
               (values out (+ (length out) 8 (* 4 (1- (abs index))) extra)))))))

(defvar *selector-memo* nil
  "(root . table) of NODE-SELECTOR results for the last root. Threads share it:
read it once, use the table under *SELECTOR-LOCK*.")

(defvar *selector-lock* (stack-concurrency:make-lock :name "node selectors"))

(defun selector-table (root)
  (stack-concurrency:with-lock (*selector-lock*)
    (let ((memo *selector-memo*))
      (if (eq (car memo) root)
          (cdr memo)
          (let ((table (make-hash-table :test #'eq)))
            (setf *selector-memo* (cons root table))
            table)))))

(defun parent-shaped-pattern (node)
  "(head [name] _ … (:target _) ___): NODE by its place in its parent list,
the parent named by its head (and name, for a definition). NIL when the parent
is not such a list."
  (let ((parent (node-parent node)))
    (when (and parent (eq (node-kind parent) :list))
      (let* ((siblings (flatten-conditionals (node-forms parent)))
             (k (position node siblings))
             (head-symbol (head-pattern parent))
             (name (and head-symbol (symbolp head-symbol) (not (pattern-keyword-p head-symbol))
                        (named-definition-name parent) (literal-pattern (second siblings)))))
        (when (and k (plusp k) head-symbol)
          (append (loop for i below k
                        collect (cond ((zerop i) head-symbol)
                                      ((and (= i 1) name) name)
                                      (t (make-symbol "_"))))
                  (list (list :target (make-symbol "_")))
                  (and (< k (1- (length siblings))) (list (make-symbol "___")))))))))

(defun pattern-selector (node)
  (let ((best nil) (best-score nil)
        (patterns (node-patterns node))
        (root (node-root node)))
    (flet ((consider (text score)
             (when (and text (or (null best) (< score best-score)))
               (setf best text best-score score)))
           (extra (p) (if (pattern-hole p) 40 0)))
      (dolist (p patterns)
        (multiple-value-call #'consider (picked (render-pattern p) (keyed-matches root p) node (extra p))))
      (when (search "(:nth " best)
        (let ((shaped (parent-shaped-pattern node)))
          (when shaped
            (multiple-value-call #'consider
                                 (picked (render-pattern shaped) (keyed-matches root shaped) node)))))
      (when (search "(:nth " best)
        (loop with tried = 0
              for a = (node-parent node) then (node-parent a)
              while (and a (node-parent a) (< tried 3))
              unless (eq (node-kind a) :feature-conditional)
                do (let ((context (node-selector a)))
                     (when context
                       (incf tried)
                       (dolist (p patterns)
                         (multiple-value-bind (inner score)
                             (picked (render-pattern p) (keyed-matches a p) node (extra p))
                           (when inner
                             (consider (format nil "(:in ~A ~A)" context inner)
                                       (+ score (length context) 6)))))))))
      best)))

(defun node-selector (node)
  "NODE's shortest pattern, as text: (defun foo ___) for a definition, the
form itself or (head ___) when that is unique in the file, else (:nth N P),
(head … (:target _) ___) by its place in its parent, or (:in <an enclosing
form's pattern> P), whichever is cheaper. An atom prints as (:quote x), so
every result reads back as a pattern. NIL for trivia, the root and #+/#-
forms."
  (when (and (expression-node-p node) (node-parent node)
             (not (eq (node-kind node) :feature-conditional)))
    (let ((table (selector-table (node-root node))))
      (multiple-value-bind (text found)
          (stack-concurrency:with-lock (*selector-lock*) (gethash node table))
        (if found
            text
            (let* ((pattern (pattern-selector node))
                   (text (if (and pattern (char/= (char pattern 0) #\())
                             (format nil "(:quote ~A)" pattern)
                             pattern)))
              (stack-concurrency:with-lock (*selector-lock*)
                (setf (gethash node table) text))))))))

;;; Insertion by position: where first / last

(defun list-insertion (node where &key skip-head)
  (unless (list-node-p node)
    (error 'edit-not-applicable :operation :insert :node node :reason "where first/last needs a list"))
  (let* ((kids (flatten-conditionals (node-forms node)))
         (head (and skip-head (pop kids))))
    (cond ((and (null kids) head) (values head :after))
          ((null kids) (values node :into))
          ((eq where :first) (values (first kids) :before))
          (t (values (car (last kids)) :after)))))

(defun role-insertion (context role locator step where)
  (let ((roles (node-roles context)))
    (cond ((eq role :args)
           (let ((args (getf roles :args)))
             (unless args
               (error 'locator-not-found :locator locator :step step))
             (list-insertion args where)))
          ((and (eq role :body) (getf roles :slots))
           (list-insertion (getf roles :slots) where))
          ((null roles)
           (error 'locator-not-found :locator locator :step step))
          (t
           (let ((members (role-nodes context role)))
             (cond (members (if (eq where :first)
                                (values (first members) :before)
                                (values (car (last members)) :after)))
                   ((getf roles :before) (values (getf roles :before) :after))
                   (t (error 'locator-not-found :locator locator :step step))))))))

(defun pattern-role-target (p)
  "When P's (:target …) holds a role element of a list pattern, → (values Q
role): Q is P with the target on that list instead."
  (let ((role nil))
    (labels ((role-target-p (x)
               (and (eq (pattern-op x) :target)
                    (find (pattern-op (second x)) +role-operators+)))
             (walk (p)
               (cond ((atom p) p)
                     ((eq (pattern-op p) :quote) p)
                     ((and (null (pattern-op p)) (some #'role-target-p p))
                      (list :target (mapcar (lambda (x)
                                              (if (role-target-p x)
                                                  (progn (setf role (first (second x))) (second x))
                                                  x))
                                            p)))
                     (t (mapcar #'walk p)))))
      (let ((q (walk p)))
        (and role (values q role))))))

(defun insertion-point (parsed locator where)
  "Where WHERE (:FIRST or :LAST) puts new code in LOCATOR's target, as
values ANCHOR and SIDE: :BEFORE or :AFTER ANCHOR, or :INTO the empty list
ANCHOR. A role target (… /@body with no index, or a pattern's (:target (:body))
inside a list) takes its forms as the sequence: first before the first, last
after the last, both right after the docstring, declarations or lambda list
when there are none; @args and a defclass @body are the list itself. Any
other target must be a list: first goes right after its head (before the
second element), last after its last element."
  (check-type where (member :first :last))
  (let* ((locator (locator-form locator))
         (steps (and (eq (first locator) :select) (rest locator)))
         (final (car (last steps))))
    (multiple-value-bind (context role)
        (cond ((and final (eq (first (second final)) :role)
                    (null (getf (cddr final) :index)))
               (values (if (rest steps)
                           (locate parsed (cons :select (butlast steps)))
                           (parsed-source-root parsed))
                       (second (second final))))
              ((eq (first locator) :pattern)
               (multiple-value-bind (q role) (pattern-role-target (second locator))
                 (when role
                   (values (locate parsed (list :pattern q)) role)))))
      (if role
          (role-insertion context role locator (and steps (length steps)) where)
          (list-insertion (locate parsed locator) where :skip-head t)))))

(defun insert-at (parsed anchor side text)
  "Plan inserting the forms of TEXT at (ANCHOR SIDE), as INSERTION-POINT
returns them."
  (ecase side
    (:before (insert-before parsed anchor text))
    (:after (insert-after parsed anchor text))
    (:into (replace-node parsed anchor
                         (format nil "(~A)" (string-trim '(#\Space #\Tab #\Newline #\Return) text))))))
