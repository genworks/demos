;;;; -*- Mode: Lisp; Package: demos-common -*-

;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;;
;;;; Verbatim symbol definition source via the Lisp's own source
;;;; recording -- no wrapper macros, no advice.  Gendl define-objects
;;;; come from gdl:definition-source-string; functions, macros, classes,
;;;; structs, and variables use CCL source notes, Allegro source-file
;;;; info, or SBCL sb-introspect.

(in-package :demos-common)

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defun %whitespace-char-p (ch)
  "True when CH is whitespace between Lisp forms."
  (member ch '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun %skip-ws-and-comments (text pos)
  "Advance POS past whitespace, ; line comments, and nested #| ... |# block comments."
  (let ((i pos)
        (n (length text)))
    (loop while (< i n) do
      (let ((ch (char text i)))
        (cond ((%whitespace-char-p ch)
               (incf i))
              ((eql ch #\;)
               (let ((eol (position #\Newline text :start i)))
                 (setq i (if eol (1+ eol) n))))
              ((and (eql ch #\#) (< (1+ i) n) (eql (char text (1+ i)) #\|))
               (incf i 2)
               (let ((bdepth 1))
                 (loop while (and (< i n) (> bdepth 0)) do
                   (cond ((and (eql (char text i) #\#) (< (1+ i) n) (eql (char text (1+ i)) #\|))
                          (incf bdepth)
                          (incf i 2))
                         ((and (eql (char text i) #\|) (< (1+ i) n) (eql (char text (1+ i)) #\#))
                          (decf bdepth)
                          (incf i 2))
                         (t (incf i))))))
              (t (return-from %skip-ws-and-comments i)))))
    i))

(defun %scan-balanced-form (text start)
  "Return (values form-text end-pos) for the balanced s-expression starting at START in TEXT, or nil."
  (when (and (stringp text) (< start (length text)) (eql (char text start) #\())
    (let ((depth 0)
          (i start)
          (n (length text))
          (state :normal)
          (block-depth 0))
      (loop while (< i n) do
        (let ((ch (char text i)))
          (ecase state
            (:normal
             (case ch
               (#\( (incf depth))
               (#\) (decf depth)
                    (when (zerop depth)
                      (return-from %scan-balanced-form
                        (values (subseq text start (1+ i)) (1+ i)))))
               (#\" (setq state :string))
               (#\; (setq state :line-comment))
               (#\# (when (< (1+ i) n)
                      (case (char text (1+ i))
                        (#\\ (incf i 2))
                        (#\| (setq state :block-comment
                                    block-depth 1)
                             (incf i)))))))
            (:string
             (case ch
               (#\\ (incf i))
               (#\" (setq state :normal))))
            (:line-comment
             (when (eql ch #\Newline) (setq state :normal)))
            (:block-comment
             (cond ((and (eql ch #\#) (< (1+ i) n) (eql (char text (1+ i)) #\|))
                    (incf block-depth)
                    (incf i))
                   ((and (eql ch #\|) (< (1+ i) n) (eql (char text (1+ i)) #\#))
                    (decf block-depth)
                    (when (zerop block-depth) (setq state :normal))
                    (incf i))))))
        (incf i))
      nil)))

(defun %symbol-markers (symbol kinds)
  "List of lowercase top-level prefix markers for SYMBOL across KINDS."
  (let ((name (string-downcase (symbol-name symbol)))
        (markers nil))
    (dolist (k kinds (nreverse markers))
      (case k
        (:object
         (push (format nil "(define-object ~a" name) markers))
        (:macro
         (push (format nil "(defmacro ~a" name) markers))
        (:function
         (push (format nil "(defun ~a" name) markers)
         (push (format nil "(defgeneric ~a" name) markers)
         (push (format nil "(defmethod ~a" name) markers))
        (:class
         (push (format nil "(defclass ~a" name) markers))
        (:structure
         (push (format nil "(defstruct ~a" name) markers)
         (push (format nil "(defstruct (~a" name) markers))
        (:type
         (push (format nil "(deftype ~a" name) markers))
        (:variable
         (push (format nil "(defparameter ~a" name) markers)
         (push (format nil "(defvar ~a" name) markers)
         (push (format nil "(defconstant ~a" name) markers))))))

(defun %extract-form-from-string-by-markers (text markers)
  "Verbatim text of the first top-level form in TEXT starting with any marker in MARKERS."
  (when (and (stringp text) markers)
    (let ((n (length text))
          (best-pos nil))
      (dolist (marker markers)
        (let ((mlen (length marker)))
          (do ((pos (search marker text :test #'char-equal)
                    (search marker text :start2 (1+ pos) :test #'char-equal)))
              ((null pos))
            (when (and (or (zerop pos)
                           (eql (char text (1- pos)) #\Newline))
                       (or (>= (+ pos mlen) n)
                           (member (char text (+ pos mlen))
                                   '(#\Space #\Newline #\Return #\Tab #\( #\)))))
              (when (or (null best-pos) (< pos best-pos))
                (setq best-pos pos))
              (return)))))
      (when best-pos
        (%scan-balanced-form text best-pos)))))

(defun %extract-toplevel-form-text (file marker-or-markers)
  "Verbatim text of the top-level form starting with MARKER-OR-MARKERS in FILE."
  (when (and file (probe-file file))
    (let ((markers (if (listp marker-or-markers) marker-or-markers (list marker-or-markers)))
          (text (ignore-errors (uiop:read-file-string file :external-format :utf-8))))
      (%extract-form-from-string-by-markers text markers))))

(defun extract-symbol-source-from-string (text symbol &optional kind)
  "Read-only fallback: find SYMBOL's top-level form inside source string TEXT."
  (when (and (stringp text) (symbolp symbol))
    (let ((kinds (case kind
                   (:object '(:object))
                   (:macro '(:macro))
                   (:function '(:function))
                   (:class '(:class :structure :type))
                   (:structure '(:structure :class))
                   (:type '(:type :class :structure))
                   (:variable '(:variable))
                   (otherwise '(:object :macro :function :class :structure :type :variable)))))
      (%extract-form-from-string-by-markers text (%symbol-markers symbol kinds)))))

#+sbcl
(defun %sbcl-extract-at-offset (file offset)
  "Extract the balanced top-level form starting at character OFFSET in FILE.
The offset SBCL records counts characters, not bytes, so it indexes the
file's text and is never handed to file-position."
  (let ((text (ignore-errors (uiop:read-file-string file :external-format :utf-8))))
    (when (and (stringp text) (integerp offset) (<= 0 offset) (< offset (length text)))
      (let ((p (%skip-ws-and-comments text offset)))
        (when (and (< p (length text)) (eql (char text p) #\())
          (%scan-balanced-form text p))))))

#+sbcl
(defun %sbcl-last-balanced-form (slice)
  "Extract the final top-level balanced form in SLICE (skipping #+/#- prefixes)."
  (let ((i 0)
        (n (length slice))
        (last-form nil))
    (loop while (< i n) do
      (setq i (%skip-ws-and-comments slice i))
      (when (< i n)
        (cond ((eql (char slice i) #\()
               (multiple-value-bind (form next) (%scan-balanced-form slice i)
                 (if form
                     (setq last-form form i next)
                     (return))))
              ((and (eql (char slice i) #\#) (< (1+ i) n)
                    (member (char slice (1+ i)) '(#\+ #\-)))
               ;; Skip #+ / #- feature marker and its feature expression
               (incf i 2)
               (setq i (%skip-ws-and-comments slice i))
               (when (< i n)
                 (if (eql (char slice i) #\()
                     (multiple-value-bind (f next) (%scan-balanced-form slice i)
                       (declare (ignore f))
                       (setq i (or next n)))
                     (loop while (and (< i n)
                                      (not (%whitespace-char-p (char slice i)))
                                      (not (eql (char slice i) #\()))
                           do (incf i)))))
              (t
               (incf i)))))
    last-form))

#+sbcl
(defun %sbcl-extract-by-form-path (file form-path &optional markers)
  "Extract top-level form designated by SBCL FORM-PATH in FILE."
  (when (and (consp form-path) (integerp (first form-path)) (>= (first form-path) 0))
    (ignore-errors
      (let ((target (first form-path))
            (slice nil))
        (with-open-file (in file :direction :input :external-format :utf-8)
          (let ((*read-suppress* t)
                (*read-eval* nil)
                (eof (gensym)))
            (loop for idx from 0 to target
                  for start-pos = (file-position in)
                  for form = (read in nil eof)
                  for end-pos = (file-position in)
                  until (eq form eof)
                  when (= idx target)
                    do (file-position in start-pos)
                       (setq slice
                             (with-output-to-string (out)
                               (loop while (< (file-position in) end-pos)
                                     for ch = (read-char in nil nil)
                                     while ch do (write-char ch out)))))))
        (when slice
          (let ((top (%sbcl-last-balanced-form slice)))
            (or (and (cdr form-path) markers top
                     (%extract-form-from-string-by-markers top markers))
                top)))))))

#+sbcl
(defun %sbcl-extract-from-source (ds markers)
  "Extract verbatim definition text for SBCL definition-source DS."
  (when ds
    (let ((file (sb-introspect:definition-source-pathname ds)))
      (when (and file (probe-file file))
        (or (let ((off (sb-introspect:definition-source-character-offset ds)))
              (and (integerp off) (>= off 0)
                   (%sbcl-extract-at-offset file off)))
            (%sbcl-extract-by-form-path file (sb-introspect:definition-source-form-path ds) markers)
            (%extract-toplevel-form-text file markers))))))

#+sbcl
(defun %sbcl-definition-source-text (symbol kinds)
  "Extract verbatim source string for SYMBOL across SBCL introspect KINDS."
  (let ((markers (%symbol-markers symbol kinds)))
    (dolist (kind kinds)
      (let ((sources (ignore-errors (sb-introspect:find-definition-sources-by-name symbol kind))))
        (dolist (ds sources)
          (let ((text (%sbcl-extract-from-source ds markers)))
            (when text (return-from %sbcl-definition-source-text text))))))))

#+ccl
(defun %ccl-definition-source-text (symbol kinds)
  "Extract verbatim source string for SYMBOL from CCL definition sources."
  (let ((entries (ignore-errors (ccl:find-definition-sources symbol))))
    (dolist (entry entries)
      ;; an entry is ((definition-type . name) source ...); the type's name
      ;; is a symbol such as CL:VARIABLE or CCL::CONSTANT, matched by name
      (let* ((def-type (ignore-errors (ccl:definition-type-name (car (first entry)))))
             (note (second entry)))
        (when (and note
                   (or (null kinds)
                       (and def-type (member def-type kinds :test #'string-equal))))
          (let ((text (ignore-errors (ccl:source-note-text note))))
            (when text (return-from %ccl-definition-source-text text))))))))

(defun function-source-string (symbol)
  "Verbatim source text of SYMBOL's function or macro, from the implementation's
built-in source recording.  Nil when nothing is recorded."
  (when (symbolp symbol)
    (ignore-errors
      #+ccl
      (let* ((fn (or (macro-function symbol) (and (fboundp symbol) (fdefinition symbol))))
             (note (and fn (ccl:function-source-note fn))))
        (and note (ccl:source-note-text note)))
      #+allegro
      (let ((file (excl:source-file symbol :operator)))
        (and file
             (%extract-toplevel-form-text
              file (%symbol-markers symbol '(:function :macro)))))
      #+sbcl
      (or (%sbcl-definition-source-text symbol '(:function :generic-function :macro))
          (and (fboundp symbol)
               (%sbcl-extract-from-source
                (sb-introspect:find-definition-source (fdefinition symbol))
                (%symbol-markers symbol '(:function :macro)))))
      #-(or ccl allegro sbcl) nil)))

(defun symbol-definition-source-string (symbol &optional kind)
  "Verbatim source text of SYMBOL's definition from Lisp memory.
Optional KIND may be :object, :function, :macro, :variable, :class,
:structure, :type, or nil/:auto to detect automatically.
Returns (values source-string origin-label) or (values nil nil)."
  (when (symbolp symbol)
    (labels ((try-object ()
               (let ((src (ignore-errors (gdl:definition-source-string symbol))))
                 (when (stringp src)
                   (values src "gdl:definition-source-string"))))
             (try-macro ()
               (when (macro-function symbol)
                 #+ccl
                 (let ((note (ignore-errors (ccl:function-source-note (macro-function symbol)))))
                   (when (and note (ccl:source-note-text note))
                     (values (ccl:source-note-text note) "ccl:source-note")))
                 #+allegro
                 (let* ((file (ignore-errors (excl:source-file symbol :operator)))
                        (src (and file (%extract-toplevel-form-text file (%symbol-markers symbol '(:macro))))))
                   (when src (values src "excl:source-file")))
                 #+sbcl
                 (let ((src (or (%sbcl-definition-source-text symbol '(:macro))
                                (ignore-errors
                                  (%sbcl-extract-from-source
                                   (sb-introspect:find-definition-source (macro-function symbol))
                                   (%symbol-markers symbol '(:macro)))))))
                   (when src (values src "sb-introspect")))))
             (try-function ()
               (when (and (fboundp symbol) (not (macro-function symbol)))
                 (let ((src (function-source-string symbol)))
                   (when src
                     (values src
                             #+sbcl "sb-introspect"
                             #+ccl "ccl:source-note"
                             #+allegro "excl:source-file"
                             #-(or sbcl ccl allegro) "memory")))))
             (try-class-or-type ()
               #+sbcl
               (let ((src (%sbcl-definition-source-text symbol '(:class :structure :type))))
                 (when src (values src "sb-introspect")))
               #+ccl
               (let ((src (%ccl-definition-source-text symbol '(:class :structure :type))))
                 (when src (values src "ccl:source-note")))
               #+allegro
               (let* ((file (ignore-errors (excl:source-file symbol :type)))
                      (src (and file (%extract-toplevel-form-text file (%symbol-markers symbol '(:class :structure :type))))))
                 (when src (values src "excl:source-file"))))
             (try-variable ()
               #+sbcl
               (let ((src (%sbcl-definition-source-text symbol '(:variable :constant))))
                 (when src (values src "sb-introspect")))
               #+ccl
               (let ((src (%ccl-definition-source-text symbol '(:variable :constant))))
                 (when src (values src "ccl:source-note")))
               #+allegro
               (let* ((file (ignore-errors (excl:source-file symbol :variable)))
                      (src (and file (%extract-toplevel-form-text file (%symbol-markers symbol '(:variable))))))
                 (when src (values src "excl:source-file")))))
      (case kind
        (:object
         (multiple-value-bind (src origin) (try-object)
           (if src (values src origin) (try-class-or-type))))
        (:macro (try-macro))
        (:function (try-function))
        ((:class :structure :type) (try-class-or-type))
        (:variable (try-variable))
        ((nil :auto)
         (or (multiple-value-bind (s o) (try-object) (and s (return-from symbol-definition-source-string (values s o))))
             (multiple-value-bind (s o) (try-macro) (and s (return-from symbol-definition-source-string (values s o))))
             (multiple-value-bind (s o) (try-function) (and s (return-from symbol-definition-source-string (values s o))))
             (multiple-value-bind (s o) (try-class-or-type) (and s (return-from symbol-definition-source-string (values s o))))
             (multiple-value-bind (s o) (try-variable) (and s (return-from symbol-definition-source-string (values s o))))
             (values nil nil)))
        (otherwise (values nil nil))))))
