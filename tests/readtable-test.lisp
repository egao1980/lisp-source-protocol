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
      (keeps (verified-text (first (rename-symbol (build-package-model (list ps)) "DEMO" "ADD-MODULE" "build" (list ps))))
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

;;; lisp-mcp#137 neighbours: regions at any depth and in every awkward place
;;; read in bounded work. (The #137 crash itself was lisp-mcp reading a whole
;;; home directory; these pin the reader side.)

(defparameter *issue-137-source*
  (lines "(in-package :cl-user)"
         ""
         "(defun plain (x) (1+ x))"
         ""
         "(defvar *m* #w(module (func $f (result i32) (i32.const 0x1))))"
         ""
         "(defun after (y) (* 2 y))"
         ""))

(deftest issue-137-file-reads-clean
  (let ((ps (read-source *issue-137-source*)))
    (ok (parsed-source-clean-p ps))
    (ok (= 4 (length (parsed-source-forms ps))))
    (ok (equal (opaque-texts ps) '("#w(module (func $f (result i32) (i32.const 0x1)))")))
    (ok (null (first-uncovered ps)) "lossless")))

(defun nested-region (depth &optional (region "#w(a (b c))"))
  "REGION as the last element of DEPTH nested lists."
  (with-output-to-string (s)
    (dotimes (i depth) (format s "(f~D x " i))
    (write-string region s)
    (dotimes (i depth) (write-char #\) s))))

(deftest region-at-any-depth
  (loop for depth from 0 to 40
        for ps = (read-source (nested-region depth))
        do (ok (and (parsed-source-clean-p ps)
                    (= 1 (length (parsed-source-forms ps)))
                    (equal (opaque-texts ps) '("#w(a (b c))"))
                    (null (first-uncovered ps)))
               (format nil "depth ~D" depth))))

(deftest-parametrize regions-in-awkward-places
    ((source regions)
     ("(f #w(a))" '("#w(a)"))
     ("(f #w(a)#w(b))" '("#w(a)" "#w(b)"))
     ("(f #w(a) #@x #?\"s\" #{y})" '("#w(a)" "#@x" "#?\"s\"" "#{y}"))
     ((lines "(f)" "#w(a)") '("#w(a)"))
     ("#w(a)#w(b)" '("#w(a)" "#w(b)"))
     ("(f (g (h #w(a)) #w(b)) #w(c))" '("#w(a)" "#w(b)" "#w(c)"))
     ("#+sbcl (f #w(a)) #-sbcl (g #w(b))" '("#w(a)" "#w(b)"))
     ("`(f ,#w(a) ,@(g #w(b)) #w(c))" '("#w(a)" "#w(b)" "#w(c)"))
     ("'(#w(a) . #w(b))" '("#w(a)" "#w(b)")))
  (let ((ps (read-source source)))
    (ok (parsed-source-clean-p ps) source)
    (ok (equal (opaque-texts ps) regions) source)
    (ok (null (first-uncovered ps)) "lossless")))

(deftest-parametrize unterminated-at-eof-terminates
    ((source)
     ("#w(")
     ("(f #w")
     ("(f #w(a")
     ("(f (g #w(a (b")
     ("#?\"")
     ("(f #{a"))
  (let ((ps (read-source source)))
    (ok (not (parsed-source-clean-p ps)) source)))

(deftest many-regions
  (let* ((n 3000)
         (source (with-output-to-string (s)
                   (dotimes (i n) (format s "(defvar *v~D* #w(i32.const ~D))~%" i i))))
         (ps (read-source source)))
    (ok (parsed-source-clean-p ps))
    (ok (= n (length (opaque-texts ps))))
    (ok (= n (count :opaque-syntax (diagnostic-kinds ps))))))

(defun random-source (next depth)
  "A random mix of plain forms and regions, nested up to DEPTH. NEXT: a
function of N giving a pseudo-random integer below N."
  (flet ((pick (items) (elt items (funcall next (length items)))))
    (with-output-to-string (s)
      (labels ((emit (d)
                 (case (if (zerop d) (funcall next 6) (funcall next 9))
                   (0 (write-string (pick '("x" "12" ":k" "$f" "0x1" "'q" "#\\a" "\"str\"")) s))
                   (1 (write-string (pick '("#w(a (b) c)" "#?\"s ${x}\"" "#@tok" "#{y (z)}" "#[1 [2]]" "#2@(p q)")) s))
                   (2 (write-string (pick '("#'g" "#(1 2)" "#:u" "#x1F" "#| c |#")) s))
                   (3 (write-string (pick '("; note" "")) s) (terpri s))
                   (4 (write-string "#w(" s) (emit (max 0 (1- d))) (write-string ")" s))
                   (5 (write-string (pick '("`" "," ",@" "#+sbcl " "#-sbcl ")) s) (emit (max 0 (1- d))))
                   (t (write-char #\( s)
                      (dotimes (i (funcall next 5)) (emit (1- d)) (write-char #\Space s))
                      (write-char #\) s)))))
        (dotimes (i (1+ (funcall next 4))) (emit depth) (terpri s))))))

(deftest random-nestings-read-in-bounded-work
  ;; random nestings of regions and plain forms, also cut at a random point:
  ;; every read ends, conses (SBCL) at most a fixed multiple of its input,
  ;; and a clean read of an uncut source is lossless
  (let* ((seed 137)
         (next (lambda (n) (mod (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648)) n)))
         (worst 0))
    (dotimes (i 400)
      (let* ((whole (random-source next (funcall next 7)))
             (source (if (evenp i) whole (subseq whole 0 (funcall next (1+ (length whole))))))
             (before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
             (ps (read-source source))
             (consed (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 before)))
        (setf worst (max worst (floor consed (max 1 (length source)))))
        (unless (< consed (+ (* 1024 1024) (* 20000 (length source))))
          (fail (format nil "~D bytes consed for ~S" consed source)))
        (when (and (evenp i) (parsed-source-clean-p ps) (first-uncovered ps))
          (fail (format nil "not lossless: ~S" source)))))
    (ok t (format nil "400 random sources; at most ~D bytes consed per input character" worst))))
