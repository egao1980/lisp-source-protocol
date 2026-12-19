(in-package #:lisp-source-protocol/tests)

;;; Files in another readtable's syntax (lisp-mcp#135): an extension region is
;;; one opaque :OPAQUE form found by a simple rule, never a refusal. The text
;;; of a region is kept byte for byte; edits never unbalance the file.

(defun opaque-texts (ps)
  "Texts of the :OPAQUE nodes of PS, in source order."
  (let ((out '()))
    (walk-nodes (lambda (n) (when (eq (node-kind n) :opaque) (push (node-text n) out)))
                (parsed-source-nodes ps))
    (nreverse out)))

(defun diagnostic-kinds (ps &optional severity)
  (mapcar #'diagnostic-kind
          (remove-if-not (lambda (d) (or (null severity) (eq (diagnostic-severity d) severity)))
                         (parsed-source-diagnostics ps))))

(defun verified-text (plan)
  (source-string (parsed-source-text (verify-plan plan))))

(defparameter *wat-source*
  (lines "(in-package #:demo)"
         ""
         "(eval-when (:compile-toplevel :load-toplevel :execute)"
         "  (setf *readtable* (wasm-protocol:wat-readtable)))"
         ""
         "(defparameter *form*"
         "  '#w(func $Add (result i32) ;; kept )"
         "       (i32.const 42)))"
         ""
         "(defun add-module ()"
         "  (wat #w(module (func $Add (export \"add\") (result i32) (i32.const 0x2a)))))"
         ""))

;;; Reading

(deftest-parametrize unknown-dispatch-is-one-opaque-form
    ((source region)
     ("(f '#w(func $a ;; ) in a comment
  (i32.const 1)))" "#w(func $a ;; ) in a comment
  (i32.const 1))")
     ("(f #?\"a \\\" ${x} b\" y)" "#?\"a \\\" ${x} b\"")
     ("(f #@foo bar)" "#@foo")
     ("(f #{a (b \"}\") c} d)" "#{a (b \"}\") c}")
     ("(f #[1 2 [3]] d)" "#[1 2 [3]]")
     ("(f #2@(a b) c)" "#2@(a b)")
     ("#w(module)" "#w(module)"))
  (let ((ps (read-source source)))
    (ok (parsed-source-clean-p ps) "no reader error")
    (ok (equal (opaque-texts ps) (list region)))
    (ok (equal (diagnostic-kinds ps) '(:opaque-syntax)) "one note per region")
    (ok (equal (diagnostic-kinds ps :note) '(:opaque-syntax)))
    (ok (null (first-uncovered ps)) "lossless")))

(deftest opaque-node-value
  (let* ((ps (read-source "(f #w(a b))"))
         (node (node-at-path ps '(0 1)))
         (value (node-value node)))
    (ok (eq (node-kind node) :opaque))
    (ok (opaque-placeholder-p value))
    (ok (equal (opaque-placeholder-text value) "#w(a b)"))
    (ok (null (node-children node)) "no CST inside the region")
    (ok (search "read opaquely" (diagnostic-message (first (parsed-source-diagnostics ps)))))))

(deftest standard-dispatch-is-unchanged
  (let ((ps (read-source "(f #'g #(1 2) #\\a #:x #x1F #p\"a\" #+sbcl s #-sbcl t #| c |# #.(x))")))
    (ok (null (opaque-texts ps)))
    (ok (not (member :opaque-syntax (diagnostic-kinds ps))))))

(deftest plain-sources-have-no-opaque-forms
  (dolist (file (directory (asdf:system-relative-pathname "lisp-source-protocol" "src/*.lisp")))
    (let ((ps (read-source-file file)))
      (ok (null (opaque-texts ps)) (namestring file))
      (ok (not (member :opaque-syntax (diagnostic-kinds ps)))))))

(deftest excluded-branches-read-regions-too
  ;; #_ in a branch the features exclude: the branch gets a CST, #_NSLog one
  ;; opaque form in it; the file stays clean
  (let ((ps (read-source "#+ccl (foo (#_NSLog x))" :features '(:sbcl))))
    (ok (parsed-source-clean-p ps))
    (ok (equal (opaque-texts ps) '("#_NSLog")))))

(deftest-parametrize unterminated-region-is-an-error
    ((source)
     ("(f #w(a (b)")
     ("(f #?\"abc)")
     ((lines "(f #w(a (; ) ;) b))" "(g)")))
  (let ((ps (read-source source)))
    (ok (not (parsed-source-clean-p ps)) "the rule cannot find the end: not clean")))

(deftest wat-file-reads-clean
  (let ((ps (read-source *wat-source*)))
    (ok (parsed-source-clean-p ps))
    (ok (equal (opaque-texts ps)
               '("#w(func $Add (result i32) ;; kept )
       (i32.const 42))"
                 "#w(module (func $Add (export \"add\") (result i32) (i32.const 0x2a)))")))
    (ok (equal (last (mapcar #'outline-entry-name (outline ps)) 2) '("*FORM*" "ADD-MODULE"))
        "outline sees the definitions")
    (ok (eq (node-kind (locate ps "(defparameter *form* _)")) :list) "a pattern hole takes a region")
    (ok (equal (node-text (locate ps "(wat (:target _))"))
               "#w(module (func $Add (export \"add\") (result i32) (i32.const 0x2a)))"))))

;;; Readtable declarations

(deftest-parametrize readtable-declarations
    ((declaration selects)
     ("(in-readtable :interpol-syntax)" t)
     ("(named-readtables:in-readtable rutils:rutils-readtable)" t)
     ("(eval-when (:compile-toplevel :execute) (setf *readtable* (wasm-protocol:wat-readtable)))" t)
     ("(eval-when (:compile-toplevel) (setq *readtable* (make-syntax)))" t)
     ("(setf *readtable* (my:table))" t)
     ("(in-readtable :standard)" nil)
     ("(in-readtable :common-lisp)" nil)
     ("(setf *readtable* (copy-readtable nil))" nil)
     ("(defun in-readtable-p () t)" nil))
  (let* ((source (lines "[a b]" declaration "(f [a {b, c}] x)"))
         (ps (read-source source))
         (decl (third (parsed-source-forms ps))))
    (ok (null (readtable-declaration-at ps 0)) "nothing selected before")
    (if selects
        (progn
          (ok (parsed-source-clean-p ps))
          (ok (eq (readtable-declaration-at ps (length source)) decl))
          (ok (equal (opaque-texts ps) '("[a {b, c}]")) "brackets after the declaration only"))
        (progn
          (ok (null (readtable-declaration-at ps (length source))))
          (ok (null (opaque-texts ps)) "brackets stay standard constituents")))))

(deftest standard-readtable-switches-back
  (let* ((source (lines "(in-readtable :x)" "(f [a, b])" "(in-readtable :standard)" "(g [a b])"))
         (ps (read-source source)))
    (ok (parsed-source-clean-p ps))
    (ok (equal (opaque-texts ps) '("[a, b]")))
    (ok (null (readtable-declaration-at ps (length source))))))

(deftest brackets-without-declaration-are-standard
  (let ((ps (read-source "(f [a b] {c})")))
    (ok (parsed-source-clean-p ps))
    (ok (null (opaque-texts ps)))
    (ok (= 4 (length (node-forms (first (parsed-source-forms ps))))))))

;;; Editing

(deftest edits-around-regions-keep-them
  (let* ((ps (read-source *wat-source*))
         (regions (opaque-texts ps)))
    (flet ((keeps (text label)
             (ok (every (lambda (r) (search r text)) regions) label)))
      (keeps (verified-text (replace-node ps (locate ps "(in-package _)") "(in-package #:other)"))
             "replace before")
      (keeps (verified-text (insert-after ps (locate ps "(defparameter *form* _)") "(defvar *n* 1)"))
             "insert after")
      (keeps (verified-text (insert-before ps (locate ps "(defun add-module ___)") "(defvar *m* 2)"))
             "insert before")
      (keeps (verified-text (wrap-node ps (locate ps "(wat _)") "progn"))
             "wrap the form holding a region")
      (keeps (verified-text (first (rename-symbol (build-package-model (list ps)) "DEMO" "ADD-MODULE" "build")))
             "rename")
      (let ((plans (move-node ps (locate ps "(defparameter *form* _)")
                              ps (locate ps "(defun add-module ___)") :where :after)))
        (keeps (verified-text (first plans)) "move the form holding a region")))))

(deftest region-replaced-whole
  (let* ((ps (read-source *wat-source*))
         (node (locate ps "(wat (:target _))"))
         (text (verified-text (replace-node ps node "#w(module (func $b ;; )
  ))"))))
    (ok (search "(wat #w(module (func $b ;; )" text) "new region text written as given")
    (ok (not (search "(i32.const 0x2a)))" text)))))

(deftest region-lines-are-not-reindented
  (let* ((source (lines "(defparameter *x*" "  (list #w(a" "            b)))"))
         (ps (read-source source))
         (text (verified-text (wrap-node ps (locate ps "(list _)") "progn"))))
    (ok (search (lines "#w(a" "            b)") text) "the region's second line keeps its blanks")))

(deftest edit-code-in-extension-syntax
  (let* ((ps (read-source (lines "(in-readtable :x)" "(f [a, b])")))
         (text (verified-text (insert-after ps (locate ps "(f _)") "(g {c, d} #w(e))"))))
    (ok (search "(g {c, d} #w(e))" text)))
  (let ((ps (read-source "(f a)")))
    (ok (signals (replace-node ps (node-at-path ps '(0 1)) "#w(a") 'edit-input-unreadable)
        "a region with no end is refused")))

(deftest misread-region-never-written-worse
  ;; #?/a)b/ is one region to cl-interpol; the rule stops the token at ), so
  ;; the list closes early and the file reads with an error. Edits elsewhere
  ;; keep that text as it is; an edit that adds a problem is refused.
  (let* ((source (lines "(f #?/a)b/ c)" "" "(g)"))
         (ps (read-source source)))
    (ok (not (parsed-source-clean-p ps)))
    (let ((text (verified-text (replace-node ps (locate ps "(g)") "(h)"))))
      (ok (equal text (lines "(f #?/a)b/ c)" "" "(h)"))))
    (ok (signals (insert-after ps (locate ps "(g)") "(i #?\"x)") 'edit-error)
        "one more unterminated region is refused")))
