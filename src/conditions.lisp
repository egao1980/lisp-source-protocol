(in-package #:lisp-source-protocol)

(define-condition lisp-source-error (error) ()
  (:documentation "Root of lisp-source-protocol errors."))

(define-condition locator-error (lisp-source-error)
  ((locator :initarg :locator :reader locator-error-locator)))

(define-condition locator-not-found (locator-error)
  ((step :initarg :step :initform nil :reader locator-not-found-step
         :documentation "1-based index of the selector step that found nothing, or NIL.")
   (close :initarg :close :initform '() :reader locator-not-found-close
          :documentation "Nodes near what that step asked for, at its level.")
   (detail :initarg :detail :initform nil :reader locator-not-found-detail
           :documentation "For a pattern: how far the closest form matched, or NIL."))
  (:report (lambda (c s)
             (let ((locator (locator-error-locator c))
                   (step (locator-not-found-step c))
                   (close (loop for n in (locator-not-found-close c)
                                collect (or (node-selector n) (format nil "path:~{~D~^.~}" (node-path n))))))
               (case (and (consp locator) (first locator))
                 (:select
                  (format s "No form matches selector ~S~@[: step ~A found nothing~]~@[; close: ~{~A~^, ~}~]"
                          (selector-text locator)
                          (and step (format nil "~D (~A)" step (getf (cddr (nth step locator)) :text)))
                          close))
                 (:pattern
                  (format s "No form matches pattern ~A~@[: ~A~]~@[; close: ~{~A~^, ~}~]"
                          (render-pattern (second locator)) (locator-not-found-detail c) close))
                 (t (format s "No form matches locator ~S" locator)))))))

(define-condition ambiguous-locator (locator-error)
  ((candidates :initarg :candidates :reader ambiguous-locator-candidates))
  (:report (lambda (c s)
             (let ((locator (locator-error-locator c)))
               (format s "Locator ~A matches ~D forms: ~{~A~^, ~}"
                       (case (and (consp locator) (first locator))
                         (:select (format nil "~S" (selector-text locator)))
                         (:pattern (render-pattern (second locator)))
                         (t (format nil "~S" locator)))
                       (length (ambiguous-locator-candidates c))
                       (loop for n in (ambiguous-locator-candidates c)
                             repeat 10
                             collect (or (node-selector n) (format nil "path:~{~D~^.~}" (node-path n)))))))))

(define-condition bad-selector (locator-error)
  ((reason :initarg :reason :reader bad-selector-reason)
   (position :initarg :position :initform nil :reader bad-selector-position))
  (:documentation "A locator string or pattern that does not parse.")
  (:report (lambda (c s)
             (format s "Bad locator ~A~@[ at ~D~]: ~A"
                     (let ((l (locator-error-locator c)))
                       (if (stringp l) (prin1-to-string l) (render-pattern l)))
                     (bad-selector-position c) (bad-selector-reason c)))))

(define-condition read-time-eval-refused (condition)
  ((node :initarg :node :reader read-time-eval-refused-node))
  (:documentation "Signalled (not an error) for each #. form. The form is never evaluated.")
  (:report (lambda (c s)
             (declare (ignore c))
             (format s "Read-time evaluation (#.) refused"))))
