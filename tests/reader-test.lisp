(in-package #:lisp-source-protocol/tests)

(deftest-parametrize expression-kinds
    ((source kind)
     ("(a b)" :list)
     ("'x" :quote)
     ("`(a ,b)" :quasiquote)
     ("#'car" :function)
     ("#(1 2)" :vector)
     ("#\\a" :character)
     ("\"s\"" :string)
     ("foo" :symbol)
     ("#:foo" :symbol)
     ("pkg::foo" :symbol)
     ("42" :number)
     ("#x1F" :dispatch)
     ("#+sbcl x" :feature-conditional)
     ("#1=(a)" :label-definition))
  (let ((ps (read-source source :features '(:sbcl))))
    (ok (parsed-source-clean-p ps))
    (ok (eq (node-kind (first (parsed-source-forms ps))) kind))))

(deftest-parametrize trivia-kinds
    ((source kind)
     ("; c" :comment)
     ("#| b |#" :block-comment))
  (let ((ps (read-source source :features '(:sbcl))))
    (ok (equal (kinds ps) (list kind)))
    (ok (null (parsed-source-forms ps)))))

(deftest symbols-are-tokens-not-interned
  (let* ((name "LISP-SOURCE-PROTOCOL-TEST-NEVER-INTERNED")
         (ps (read-source (format nil "(no-such-package:~A ~:*~A)" name)))
         (forms (node-forms (first (parsed-source-forms ps)))))
    (ok (parsed-source-clean-p ps))
    (ok (null (find-symbol name :cl-user)))
    (ok (equal (symbol-token-package (node-value (first forms))) "NO-SUCH-PACKAGE"))
    (ok (eq (symbol-token-package (node-value (second forms))) :current))))

(deftest read-eval-is-never-evaluated
  (let ((signalled 0))
    (handler-bind ((read-time-eval-refused (lambda (c) (declare (ignore c)) (incf signalled))))
      (let ((ps (read-source "(a #.(error \"boom\") b)")))
        (ok (= signalled 1))
        (ok (= 3 (length (node-forms (first (parsed-source-forms ps))))))
        (ok (find :read-time-eval (parsed-source-diagnostics ps) :key #'diagnostic-kind))
        (ok (parsed-source-clean-p ps) "a #. warning does not make the file unclean")))))

(deftest sharp-s-is-not-constructed
  (let ((ps (read-source "#S(no-such-struct :a 1)")))
    (ok (parsed-source-clean-p ps))
    (ok (eq :dispatch (node-kind (first (parsed-source-forms ps)))))))

(deftest-parametrize implementation-character-names
    ((source)
     ("#\\Nul")
     ("#\\Esc")
     ("#\\uFEFF")
     ("#\\Space"))
  (ok (parsed-source-clean-p (read-source source))))

(deftest comments-inside-forms-are-children
  (let* ((ps (read-source (lines "(defun f ()" "  ;; note" "  1)")))
         (f (first (parsed-source-forms ps))))
    (ok (find :comment (node-children f) :key #'node-kind))
    (ok (= 4 (length (node-forms f))) "defun f () 1")))

(deftest paths-and-parents
  (let* ((ps (read-source "(a (b c)) (d)"))
         (c (node-at-path ps '(0 1 1))))
    (ok (string= (node-text c) "c"))
    (ok (equal (node-path c) '(0 1 1)))
    (ok (string= (node-text (node-parent c)) "(b c)"))))

(deftest outline-entries
  (let* ((ps (read-source (lines "(in-package :foo)"
                                 "(defun f (a &key b) \"Doc.\" a)"
                                 "(defmethod g ((x foo) y) x)"
                                 "(defclass k () () (:documentation \"K\"))"
                                 "(eval-when (:compile-toplevel) (defvar *v* 1 \"V\"))")))
         (entries (outline ps)))
    (ok (equal (mapcar #'outline-entry-kind entries)
               '("in-package" "defun" "defmethod" "defclass" "defvar")))
    (ok (equal (mapcar #'outline-entry-name entries) '("FOO" "F" "G" "K" "*V*")))
    (ok (equal (mapcar #'outline-entry-docstring entries) '(nil "Doc." nil "K" "V")))
    (ok (equal (outline-entry-lambda-list (second entries)) "(a &key b)"))
    (ok (every (lambda (e) (equal (outline-entry-package e) "FOO")) (rest entries)))))

(deftest script-header-line-is-not-read
  "A #! first line (Roswell .ros, sbcl --script) is not Lisp: the file reads
clean, the forms after it are found, and the text round-trips."
  (let* ((text (format nil "#!/bin/sh~%#|~%exec ros -Q -- $0 \"$@\"~%|#~%(defun main () 1)~%"))
         (ps (read-source text)))
    (ok (parsed-source-clean-p ps))
    (ok (= 1 (length (parsed-source-forms ps))))
    (ok (string= text (source-string (parsed-source-text ps))))))

(deftest overflowing-number-is-a-reader-error
  ;; lisp-mcp#32: 1d999 overflows FLOAT; it is a diagnostic on that token,
  ;; not an ARITHMETIC-ERROR out of READ-SOURCE
  (let* ((source (format nil "(defparameter *big* 1d999)~%(defun keep () :ok)~%"))
         (ps (read-source source)))
    (ok (= 2 (length (parsed-source-forms ps))))
    (ok (not (parsed-source-clean-p ps)))
    (let ((d (find :number-out-of-range (parsed-source-diagnostics ps) :key #'diagnostic-kind)))
      (ok d)
      (ok (and d (string= "1d999" (subseq source (diagnostic-start d) (diagnostic-end d))))))
    (ok (equal "(defun keep () :ok)" (node-text (second (parsed-source-forms ps)))))))

;; #57: 1.0e-10000000 took 51 s, its power of ten was worked out exactly.
(deftest-parametrize huge-exponents-read-at-once
    ((token value kinds)
     ("1.0e-10000000" 0f0 '())
     ("-1.0e-10000000" -0f0 '())
     ("1.0e10000000" 0 '(:number-out-of-range))
     ("+1.e+10000000" 0 '(:number-out-of-range))
     (".5E-10000000" 0f0 '())
     ("0.0e10000000" 0f0 '())
     ("0e-10000000" 0f0 '())
     ("1d-10000000" 0d0 '())
     ("1D10000000" 0 '(:number-out-of-range))
     ("1s-10000000" 0s0 '())
     ("1s10000000" 0 '(:number-out-of-range))
     ("1f-10000000" 0f0 '())
     ("1f10000000" 0 '(:number-out-of-range))
     ("1l-10000000" 0l0 '())
     ("1l10000000" 0 '(:number-out-of-range))
     ("1e-00000000000000000001" 1f-1 '())
     ("1e99999999999999999999999999" 0 '(:number-out-of-range)))
  (let* ((start (get-internal-real-time))
         (ps (read-source token))
         (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second))
         (node (first (parsed-source-forms ps))))
    (ok (< seconds 1/2))
    (ok (eq :number (node-kind node)))
    (ok (equal token (node-text node)))
    (ok (eql value (node-value node)))
    (ok (equal kinds (mapcar #'diagnostic-kind (parsed-source-diagnostics ps))))
    (dolist (d (parsed-source-diagnostics ps))
      (ok (= 0 (diagnostic-start d)))
      (ok (= (length token) (diagnostic-end d))))))

(deftest huge-exponent-with-as-many-digits-keeps-its-value
  ;; the exponent is only cut where the result cannot change
  (let ((zeros (make-string 6000 :initial-element #\0)))
    (ok (eql 1f0 (node-value (first (parsed-source-forms (read-source (format nil "1~A.0e-6000" zeros)))))))
    (ok (eql 1f0 (node-value (first (parsed-source-forms (read-source (format nil "0.~A1e6001" zeros)))))))))

(deftest huge-exponent-look-alikes-stay-symbols-and-integers
  (flet ((value (string) (node-value (first (parsed-source-forms (read-source string))))))
    (dolist (token '("x1e10000000" "e10000000" ".e10000000" "1e10000000x" "1.0e-10000000-" "1.2.3e10000000"))
      (ok (equal (string-upcase token) (symbol-token-name (value token)))))
    (ok (equal "1e10000000" (symbol-token-name (value "1\\e10000000"))))
    (let ((*read-base* 16))
      (ok (eql #x1e10000000 (value "1e10000000"))))))

(deftest text-hash-is-fnv-1a-64
  ;; published values, then code points past one and two octets
  (ok (equal "cbf29ce484222325" (text-hash "")))
  (ok (equal "af63dc4c8601ec8c" (text-hash "a")))
  (ok (equal "85944171f73967e8" (text-hash "foobar")))
  (ok (equal "cafe1c0c99cfda69" (text-hash (map 'string #'code-char '(#x1f600 #x20ac))))))
