(in-package #:lisp-source-protocol)

;;; Selectors: XPath-like paths over the CST (0.3.0).
;;;
;;;   (:select step …)        step = (axis test &key index near text)
;;;   axis   :child | :descendant
;;;   test   (:any) | (:head "LET") | (:definition "defun" "foo" [specializers])
;;;          | (:keyword "DEPENDS-ON") | (:string "x") | (:role :body)
;;;   index  1-based, negative from the end, or :last
;;;   near   a 1-based line: of several matches, the one starting nearest
;;;
;;; String form (PARSE-SELECTOR): "defun foo//let[2]", "//defun x",
;;; "defclass p/(x …)", "defsystem \"x\"/:depends-on", "defun f/@body[1]~L40".
;;; Children are expression children, #+/#- forms see-through. The root's
;;; children also include what top-level wrappers hold (TOP-LEVEL-FORMS).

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
            (t (let ((n (operator-indentation head)))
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

(defun test-match-p (test node)
  (ecase (first test)
    (:any t)
    (:head (let ((h (node-head-name node))) (and h (string-equal h (second test)))))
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

(defun step-candidates (context axis test)
  "Every node TEST matches from CONTEXT along AXIS, in order. A (:head x) step
that finds no child also looks into CONTEXT's @args / slot list: let/(x …)."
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
       (t (remove-if-not (lambda (n) (test-match-p test n)) (step-descendants context)))))))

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
  (destructuring-bind (axis test &key index near &allow-other-keys) step
    (let ((out '()))
      (dolist (c contexts)
        (dolist (n (pick-index (step-candidates c axis test) index))
          (pushnew n out)))
      (pick-nearest (stable-sort (nreverse out) #'< :key #'node-start) near))))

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
anywhere. A step is * | head | op name [(specializers)] | (head …) | :keyword
| \"string\" | @body @args @doc @decls, then [n] [last] [-n], then ~L<line>."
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
                        (incf i) (skip-blanks)
                        (let ((head (read-token '(#\Space #\Tab #\)))))
                          (when (zerop (length head)) (fail "(x …) needs a head symbol"))
                          (loop while (and (peek) (char/= (peek) #\))) do (incf i))
                          (unless (peek) (fail "unclosed ("))
                          (incf i)
                          (list :head (bare-operator-name head))))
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
                                             (list :definition (string-downcase op) name)))))))))))
             (read-index ()
               (incf i)
               (let ((word (string-trim " " (read-token '(#\])))))
                 (unless (eql (peek) #\]) (fail "unclosed ["))
                 (incf i)
                 (cond ((string-equal word "last") :last)
                       ((and (plusp (length word))
                             (every #'digit-char-p (string-left-trim "-" word))
                             (<= (count #\- word) 1)
                             (> (length (string-left-trim "-" word)) 0)
                             (/= 0 (parse-integer word)))
                        (parse-integer word))
                       (t (fail (format nil "bad index [~A]; use [n], [last] or [-n]" word)))))))
      (let ((axis :child) (start 0))
        (cond ((and (eql (peek) #\/) (eql (peek 1) #\/)) (setf axis :descendant) (incf i 2))
              ((eql (peek) #\/) (incf i)))
        (loop
          (skip-blanks)
          (let ((test (read-test)) (index nil) (near nil))
            (loop while (eql (peek) #\[) do (setf index (read-index)))
            (when (and (eql (peek) #\~) (member (peek 1) '(#\L #\l)))
              (incf i 2)
              (let ((from i))
                (loop while (and (peek) (digit-char-p (peek))) do (incf i))
                (when (= from i) (fail "~L needs a line number"))
                (setf near (parse-integer s :start from :end i))))
            (when (and (eq (first test) :role) (eq axis :descendant))
              (fail "a role step follows /, not //"))
            (push (list axis test :index index :near near
                        :text (string-trim " " (subseq s start i)))
                  steps))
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
                 (format nil "(~A …)" (if (token-safe-p name '(#\Space #\Tab #\Newline #\)))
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
    (:role (format nil "@~(~A~)" (second test)))))

(defun node-tests (node)
  "Tests that may pick NODE out, most telling first."
  (let* ((head (node-head-name node))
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
  "→ (values step-string score) for the cheapest step from CONTEXT to NODE
along AXIS, or NIL. A unique definition step costs 0 (and ends the search);
an index or * costs extra."
  (let ((best nil) (best-score nil))
    (dolist (test (reverse (node-tests node)))
      (let* ((matches (handler-case (step-candidates context axis test)
                        (bad-selector () nil)))
             (p (position node matches)))
        (when p
          (let* ((indexed (rest matches))
                 (text (if indexed
                           (format nil "~A[~D]" (render-test test) (1+ p))
                           (render-test test)))
                 (score (cond ((and (not indexed) (eq (first test) :definition)) 0)
                              ((and (not indexed) (eq (first test) :role)) 1)
                              (t (+ (max 2 (min 12 (length text)))
                                    (if indexed 6 0)
                                    (if (eq (first test) :any) 20 0))))))
            (when (or (null best) (< score best-score))
              (setf best text best-score score))
            (when (zerop score) (return))))))
    (values best best-score)))

(defun node-selector (node)
  "Shortest unique selector string for NODE (cheapest by BEST-STEP's score):
child steps from the root, a step that skips a bindings or slot list, or a
// jump from an ancestor. NIL for trivia, the root and #+/#- forms."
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
        (return-from node-selector nil))
      (setf (aref text 0) "" (aref cost 0) 0)
      (flet ((consider (i from step score separator)
               (when (and step (aref text from))
                 (let ((total (+ (aref cost from) score (length separator))))
                   (when (or (null (aref cost i)) (< total (aref cost i)))
                     (setf (aref cost i) total
                           (aref text i) (if (and (zerop from) (string= separator "/"))
                                             step
                                             (concatenate 'string (aref text from) separator step))))))))
        (loop for i from 1 to k
              do (loop for from in (list (- i 1) (- i 2))
                       when (>= from 0)
                         do (multiple-value-bind (step score) (best-step (aref chain from) (aref chain i) :child)
                              (consider i from step score "/")))
                 (when (= i k)
                   (loop for from from 1 to (- k 2)
                         do (multiple-value-bind (step score) (best-step (aref chain from) (aref chain i) :descendant)
                              (consider i from step score "//"))))))
      (aref text k))))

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

(defun insertion-point (parsed locator where)
  "Where WHERE (:FIRST or :LAST) puts new code in LOCATOR's target, as
values ANCHOR and SIDE: :BEFORE or :AFTER ANCHOR, or :INTO the empty list
ANCHOR. A role target (… /@body, no index) takes its forms as the sequence:
first before the first, last after the last, both right after the docstring,
declarations or lambda list when there are none; @args and a defclass @body
are the list itself. Any other target must be a list: first goes right after
its head (before the second element), last after its last element."
  (check-type where (member :first :last))
  (let* ((locator (if (stringp locator) (parse-selector locator) locator))
         (steps (and (eq (first locator) :select) (rest locator)))
         (final (car (last steps))))
    (if (and final (eq (first (second final)) :role)
             (null (getf (cddr final) :index)))
        (let* ((context (if (rest steps)
                            (locate parsed (cons :select (butlast steps)))
                            (parsed-source-root parsed)))
               (roles (node-roles context))
               (role (second (second final))))
          (cond ((eq role :args)
                 (let ((args (getf roles :args)))
                   (unless args
                     (error 'locator-not-found :locator locator :step (length steps)))
                   (list-insertion args where)))
                ((and (eq role :body) (getf roles :slots))
                 (list-insertion (getf roles :slots) where))
                ((null roles)
                 (error 'locator-not-found :locator locator :step (length steps)))
                (t
                 (let ((members (role-nodes context role)))
                   (cond (members (if (eq where :first)
                                      (values (first members) :before)
                                      (values (car (last members)) :after)))
                         ((getf roles :before) (values (getf roles :before) :after))
                         (t (error 'locator-not-found :locator locator :step (length steps))))))))
        (list-insertion (locate parsed locator) where :skip-head t))))

(defun insert-at (parsed anchor side text)
  "Plan inserting the forms of TEXT at (ANCHOR SIDE), as INSERTION-POINT
returns them."
  (ecase side
    (:before (insert-before parsed anchor text))
    (:after (insert-after parsed anchor text))
    (:into (replace-node parsed anchor
                         (format nil "(~A)" (string-trim '(#\Space #\Tab #\Newline #\Return) text))))))
