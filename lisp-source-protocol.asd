(defsystem "lisp-source-protocol"
  :version "0.5.5"
  :description "Lossless Eclector CST, heuristic recovery and static analysis for Common Lisp source"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("eclector" "alexandria" "uiop"
               (:version "diff-protocol" "0.4.0") (:version "cl-stack-pathlib" "0.10.3") (:version "concurrency-protocol" "0.4.1"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "text")
               (:file "tokens")
               (:file "nodes")
               (:file "client")
               (:file "opaque")
               (:file "scan")
               (:file "reader")
               (:file "locate")
               (:file "outline")
               (:file "packages")
               (:file "lint")
               (:file "indent")
               (:file "edit")
               (:file "select")
               (:file "commit"))
  :in-order-to ((test-op (test-op "lisp-source-protocol/tests"))))

(defsystem "lisp-source-protocol/tests"
  :depends-on ("lisp-source-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "reader-test")
               (:file "recovery-test")
               (:file "locate-test")
               (:file "analysis-test")
               (:file "edit-test")
               (:file "conditional-test")
               (:file "indent-test")
               (:file "layout-test")
               (:file "comment-test")
               (:file "corpus-test")
               (:file "select-test")
               (:file "readtable-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
