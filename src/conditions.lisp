(in-package #:lisp-source-protocol)

(define-condition lisp-source-error (error) ()
  (:documentation "Root of lisp-source-protocol errors."))

(define-condition locator-error (lisp-source-error)
  ((locator :initarg :locator :reader locator-error-locator)))

(define-condition locator-not-found (locator-error)
  ((step :initarg :step :initform nil :reader locator-not-found-step
         :documentation "1-based index of the selector step that found nothing, or NIL.")
   (close :initarg :close :initform '() :reader locator-not-found-close
          :documentation "Nodes near what that step asked for, at its level."))
  (:report (lambda (c s)
             (let ((locator (locator-error-locator c))
                   (step (locator-not-found-step c)))
               (if (and (consp locator) (eq (first locator) :select))
                   (format s "No form matches selector ~S~@[: step ~A found nothing~]~@[; close: ~{~A~^, ~}~]"
                           (selector-text locator)
                           (and step (format nil "~D (~A)" step (getf (cddr (nth step locator)) :text)))
                           (loop for n in (locator-not-found-close c)
                                 collect (or (node-selector n) (format nil "path:~{~D~^.~}" (node-path n)))))
                   (format s "No form matches locator ~S" locator))))))

(define-condition ambiguous-locator (locator-error)
  ((candidates :initarg :candidates :reader ambiguous-locator-candidates))
  (:report (lambda (c s)
             (let ((locator (locator-error-locator c)))
               (format s "Locator ~S matches ~D forms: ~{~A~^, ~}"
                       (if (and (consp locator) (eq (first locator) :select)) (selector-text locator) locator)
                       (length (ambiguous-locator-candidates c))
                       (loop for n in (ambiguous-locator-candidates c)
                             repeat 10
                             collect (or (node-selector n) (format nil "path:~{~D~^.~}" (node-path n)))))))))

(define-condition bad-selector (locator-error)
  ((reason :initarg :reason :reader bad-selector-reason)
   (position :initarg :position :initform nil :reader bad-selector-position))
  (:report (lambda (c s)
             (format s "Bad selector ~S~@[ at ~D~]: ~A" (locator-error-locator c)
                     (bad-selector-position c) (bad-selector-reason c)))))

(define-condition read-time-eval-refused (condition)
  ((node :initarg :node :reader read-time-eval-refused-node))
  (:documentation "Signalled (not an error) for each #. form. The form is never evaluated.")
  (:report (lambda (c s)
             (declare (ignore c))
             (format s "Read-time evaluation (#.) refused"))))
