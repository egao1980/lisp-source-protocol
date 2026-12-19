(in-package #:lisp-source-protocol)

;;; Extension syntax (lisp-mcp#135). A file may use reader macros the
;;; standard readtable does not have: #w(...), #?"...", or [ ... ] after an
;;; IN-READTABLE. Their syntax is not understood; each such region is one
;;; :OPAQUE form whose end one simple rule finds, its text kept as written.
;;;
;;; The rule. A region starts at # [digits] C where C has no standard
;;; dispatch function, and, after a top-level form that selects a non-standard
;;; readtable, at a [ or { that starts a token. The region's body follows C
;;; (or is the bracket itself): ( [ { run through the matching closer of the
;;; same kind, " through the closing " (\ escapes), anything else through the
;;; end of the token. Inside a bracket group Lisp strings, ; and #| |#
;;; comments, #\x and \x are skipped. A body the rule cannot close is a reader
;;; error, OPAQUE-REGION-UNTERMINATED.

(define-condition opaque-region-unterminated (eclector.base:stream-position-reader-error)
  ((opener :initarg :opener :reader opaque-region-opener))
  (:report (lambda (c s)
             (format s "~A starts a region in a syntax the standard readtable does not have, ~
and the opaque rule finds no end for it: ( [ { and \" close as in Lisp"
                     (opaque-region-opener c)))))

(define-condition opaque-region-read (condition)
  ((start :initarg :start :reader opaque-region-start)
   (end :initarg :end :reader opaque-region-end)
   (text :initarg :text :reader opaque-region-text))
  (:documentation "Signalled when a region is read opaquely; READ-SEGMENT makes it a note."))

(defparameter +standard-dispatch-characters+
  "\\'(*:.bBoOxXrRcCaAsSpP+-|<=#)"
  "Sub-characters of # that are never opaque: the standard ones, and ) which
is an error in any readtable.")

(defun opaque-token-end-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed
              #\( #\) #\" #\' #\` #\, #\;)))

(defun opaque-group-end (string start end)
  "STRING[START] is one of ( [ { \". The offset after its matching closer
below END, or NIL."
  (let* ((open (char string start))
         (close (ecase open (#\( #\)) (#\[ #\]) (#\{ #\}) (#\" #\"))))
    (if (char= open #\")
        (loop with i = (1+ start)
              while (< i end)
              do (case (char string i)
                   (#\\ (incf i 2))
                   (#\" (return (1+ i)))
                   (t (incf i))))
        (let ((depth 0)
              (i start))
          (loop while (< i end)
                do (let ((c (char string i))
                         (d (and (< (1+ i) end) (char string (1+ i)))))
                     (cond ((char= c open) (incf depth) (incf i))
                           ((char= c close)
                            (incf i)
                            (when (zerop (decf depth)) (return i)))
                           ((char= c #\")
                            (setf i (or (opaque-group-end string i end) (return nil))))
                           ((char= c #\;)
                            (setf i (or (position #\Newline string :start i :end end) end)))
                           ((and (char= c #\#) (eql d #\|))
                            (let ((depth 1))
                              (incf i 2)
                              (loop while (and (< i end) (plusp depth))
                                    do (cond ((and (char= (char string i) #\|) (< (1+ i) end)
                                                   (char= (char string (1+ i)) #\#))
                                              (decf depth) (incf i 2))
                                             ((and (char= (char string i) #\#) (< (1+ i) end)
                                                   (char= (char string (1+ i)) #\|))
                                              (incf depth) (incf i 2))
                                             (t (incf i))))
                              (when (plusp depth) (return nil))))
                           ((and (char= c #\#) (eql d #\\)) (incf i 3))
                           ((char= c #\\) (incf i 2))
                           (t (incf i)))))))))

(defun opaque-body-end (string start end)
  "End of a region whose body starts at START, or NIL when it has none
below END."
  (let ((c (and (< start end) (char string start))))
    (if (member c '(#\( #\[ #\{ #\"))
        (opaque-group-end string start end)
        (or (position-if #'opaque-token-end-p string :start start :end end) end))))

(defun opaque-dispatch-body-start (string position end readtable)
  "POSITION is just after a #. When # [digits] C there has no dispatch
function in READTABLE, where the region's body starts: at C when C is [ { or
a double quote, else after C. NIL otherwise."
  (let* ((q (or (position-if-not #'digit-char-p string :start position :end end) end))
         (c (and (< q end) (char string q))))
    (when (and c
               (not (find c +standard-dispatch-characters+))
               (not (opaque-token-end-p c))
               (null (eclector.readtable:get-dispatch-macro-character readtable #\# c)))
      (if (find c "[{\"") q (1+ q)))))

(defun read-opaque-region (client stream start body-start)
  "Consume the region from START (absolute, at its first character) whose
body starts at BODY-START from STREAM; return its placeholder. lisp-mcp#137:
the stream only ever moves forward, past START: an end that would not is
treated as unterminated, so a reader loop around a region always progresses."
  (let* ((string (source-string (client-text client)))
         (end (client-segment-end client))
         (here (eclector.base:source-position client stream))
         (region-end (let ((e (opaque-body-end string body-start end)))
                       (and e (> e start) (>= e here) e))))
    (if (null region-end)
        (restart-case
            (error 'opaque-region-unterminated
                   :stream stream :stream-position here
                   :position-offset (- start here) :length (- body-start start)
                   :opener (subseq string start (min end (1+ body-start))))
          (eclector.base:recover ()
            :report "Read the region's opener alone."
            (let ((resume (min end (max body-start (1+ start) here))))
              (file-position stream (- resume (client-offset client)))
              (make-opaque-placeholder (subseq string start resume)))))
        (let ((text (subseq string start region-end)))
          (file-position stream (- region-end (client-offset client)))
          (signal 'opaque-region-read :start start :end region-end :text text)
          (make-opaque-placeholder text)))))

(defmethod eclector.reader:call-reader-macro :around
  ((client source-client) stream char readtable)
  (if (or (not (member char '(#\# #\[ #\{)))
          (eclector.reader:state-value client '*read-suppress*))
      (call-next-method)
      (let* ((here (eclector.base:source-position client stream))
             (body (if (char= char #\#)
                       (opaque-dispatch-body-start (source-string (client-text client)) here
                                                   (client-segment-end client) readtable)
                       (1- here))))
        (if body
            (read-opaque-region client stream (1- here) body)
            (call-next-method)))))

;;; Readtable declarations

(defun readtable-declaration-mode (node)
  "For a top-level NODE that selects a readtable: :STANDARD or :EXTENDED;
NIL for any other form. Recognised: IN-READTABLE in any package, and SETF /
SETQ of *READTABLE*, also inside EVAL-WHEN and PROGN."
  (let ((head (node-head-name node))
        (forms (and (eq (node-kind node) :list) (node-forms node))))
    (flet ((name-in (n names)
             (let ((name (node-symbol-name n)))
               (and name (member name names :test #'string-equal)))))
      (cond ((null head) nil)
            ((string-equal head "IN-READTABLE")
             (when (= 2 (length forms))
               (if (name-in (second forms) '("STANDARD" "COMMON-LISP"))
                   :standard
                   :extended)))
            ((member head '("SETF" "SETQ") :test #'string-equal)
             (when (and (= 3 (length forms)) (name-in (second forms) '("*READTABLE*")))
               (let* ((value (third forms))
                      (args (and (eq (node-kind value) :list) (rest (node-forms value)))))
                 (if (and (equal (node-head-name value) "COPY-READTABLE")
                          (= 1 (length args))
                          (name-in (first args) '("NIL")))
                     :standard
                     :extended))))
            ((string-equal head "EVAL-WHEN")
             (loop with mode = nil
                   for form in (cddr forms)
                   do (setf mode (or (readtable-declaration-mode form) mode))
                   finally (return mode)))
            ((string-equal head "PROGN")
             (loop with mode = nil
                   for form in (rest forms)
                   do (setf mode (or (readtable-declaration-mode form) mode))
                   finally (return mode)))))))

(defun note-readtable-declaration (client node)
  "Record NODE's readtable switch, if it is a declaration, at its end."
  (let ((mode (readtable-declaration-mode node)))
    (when (and mode (or (null (client-switches client))
                        (> (node-end node) (first (first (client-switches client))))))
      (push (list (node-end node) mode node) (client-switches client)))))

(defun switch-at (switches offset)
  "The last of SWITCHES (newest first, (offset mode node)) at or before OFFSET."
  (find-if (lambda (s) (<= (first s) offset)) switches))

(defvar *opaque-bracket-readtable* nil)

(defun opaque-bracket-readtable ()
  "Eclector's standard readtable with [ and { as non-terminating macro
characters, read opaquely by CALL-READER-MACRO's method."
  (or *opaque-bracket-readtable*
      (setf *opaque-bracket-readtable*
            (let ((table (eclector.readtable:copy-readtable eclector.reader:*readtable*)))
              (dolist (c '(#\[ #\{) table)
                (eclector.readtable:set-macro-character
                 table c (lambda (stream char) (declare (ignore stream char)) nil) t))))))

(defun client-readtable-at (client offset)
  "The Eclector readtable for a form starting at OFFSET."
  (if (eq (second (switch-at (client-switches client) offset)) :extended)
      (opaque-bracket-readtable)
      eclector.reader:*readtable*))
