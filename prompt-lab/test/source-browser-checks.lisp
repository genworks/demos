;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;
;; Checks for demos-common's definition-source lookup (source-strings.lisp)
;; and the prompt lab's source browser (source-browser.lisp, deploy.lisp).
;; Load into a Lisp that has prompt-lab loaded (a development image, never
;; a public lab) and call
;;
;;   (prompt-lab::source-browser-run-checks)   ; files under /tmp/prompt-lab-sb-unit/
;;
;; It returns (:passed N :failed M :failures (...)).  The deployment roots
;; are rebound for the run, so the running lab's deployments are untouched.
;; With :base (the lab's address, prefix included) and :deployment (the
;; name of an open deployment there) the doors are asked over HTTP as well.
;;
;; Packages and symbols are named through the reader, never by an
;; upper-case string, so the file also runs where symbol names are lower
;; case (Allegro in modern mode).
;;

(in-package :prompt-lab)

(defparameter *source-browser-check-model*
  ";; a model for the source browser's checks -- naïve façade
(defvar *sb-var* 10 \"a var\")
(defparameter *sb-param* :ready \"a param\")
(defmacro sb-mac (x) `(+ ,x 1))
(defun sb-fn (x) (* x 3))
(defstruct sb-rec left right)
(defclass sb-cls () ((val :initarg :val)))
(define-object model (base-object)
  :input-slots ((w 12))
  :computed-slots ((twice (* 2 (the w)))))
;; a function of the lab's own under a name of this package: its source is
;; not this model's, and the page must not show it
(setf (symbol-function 'sb-borrowed) #'prompt-lab::deployment-path)
;; a symbol whose name is markup
(defun |sb\" onmouseover=\"alert(1)| () 1)
"
  "The model file the checks compile, as a deployment's and on its own.")

(defun %source-browser-check-symbol (name package)
  "The symbol of PACKAGE named NAME, whatever the image's case."
  (do-symbols (symbol package)
    (when (and (eq (symbol-package symbol) package) (string-equal (symbol-name symbol) name))
      (return symbol))))

(defun source-browser-run-checks (&key base deployment (dir "/tmp/prompt-lab-sb-unit/"))
  "Run the source browser's checks with their files under DIR; with BASE
and DEPLOYMENT, ask a running lab's doors too.  Returns (:passed N :failed
M :failures (...))."
  (let ((results nil))
    (macrolet ((check (name form)
                 `(push (cons ,name (handler-case (and ,form t)
                                      (error (e) (format nil "error: ~a" e))))
                        results)))
      (ignore-errors (uiop:delete-directory-tree (pathname dir) :validate t :if-does-not-exist :ignore))
      (ensure-directories-exist dir)

      ;; 1. demos-common's lookup, every kind, from a file compiled here
      (let ((src-file (merge-pathnames "sb-intro-check.lisp" dir))
            (package-form (read-from-string "(gwl:define-package :sb-check-tmp-pkg)"))
            (package-key (read-from-string ":sb-check-tmp-pkg")))
        (when (find-package package-key) (delete-package package-key))
        (eval package-form)
        (with-open-file (out src-file :direction :output :if-exists :supersede :external-format :utf-8)
          (format out ";; © 2026 — UTF-8 header check~%(in-package :sb-check-tmp-pkg)~%~a"
                  *source-browser-check-model*))
        (unwind-protect
             (progn
               (load (compile-file src-file))
               (let ((pkg (find-package package-key))
                     (body (uiop:read-file-string src-file :external-format :utf-8)))
                 (flet ((source (name &optional kind)
                          (demos-common:symbol-definition-source-string (%source-browser-check-symbol name pkg) kind)))
                   (check "function-source-string finds a defun"
                          (search "(defun sb-fn" (demos-common:function-source-string
                                                  (%source-browser-check-symbol "sb-fn" pkg))))
                   (multiple-value-bind (text origin) (source "model")
                     (check "symbol-definition-source-string extracts define-object"
                            (and (stringp text) (search "(define-object model" text)
                                 (equal origin "gdl:definition-source-string"))))
                   (loop for (name marker kind) in '(("sb-fn" "(defun sb-fn (x) (* x 3))" :function)
                                                    ("sb-mac" "(defmacro sb-mac (x) `(+ ,x 1))" :macro)
                                                    ("*sb-var*" "(defvar *sb-var* 10 \"a var\")" :variable)
                                                    ("*sb-param*" "(defparameter *sb-param* :ready \"a param\")" :variable)
                                                    ("sb-rec" "(defstruct sb-rec left right)" :class)
                                                    ("sb-cls" "(defclass sb-cls () ((val :initarg :val)))" :class))
                         do (multiple-value-bind (text origin) (source name kind)
                              ;; the whole form and nothing else: an offset
                              ;; counted in bytes lands elsewhere after the
                              ;; header's two-byte characters
                              (check (format nil "symbol-definition-source-string extracts ~a exactly" name)
                                     (and (equal text marker) (stringp origin))))))
                 (flet ((page (symbol)
                          (render-source-browser-page
                           :name "sb-check" :title "SB <b>Check</b>" :body body
                           :sha256 "deadbeef" :commits nil
                           :back-url "/d/sb-check" :base-path "/d/sb-check/source"
                           :kind "model" :package pkg :view "symbols" :symbol-param symbol)))
                   (let ((html (page "sb-fn")))
                     (check "symbols tab lists Objects, Functions, Macros, Variables, Classes"
                            (and (search "Objects (define-object)" html)
                                 (search "Functions (defun)" html)
                                 (search "Macros (defmacro)" html)
                                 (search "Parameters &amp; Vars" html)
                                 (search "Structs &amp; Classes" html)))
                     (check "symbols tab shows live memory badge and source"
                            (and (search "[from live Lisp memory:" html)
                                 (search "(defun sb-fn" html)
                                 (search "id=\"symbol-filter\"" html)))
                     (check "the title is escaped" (and (search "SB &lt;b&gt;Check" html) (not (search "<b>Check" html))))
                     (check "a symbol's name cannot close its attribute"
                            (not (search "\" onmouseover=\"" html))))
                   (let ((html (page "sb-borrowed")))
                     (check "a function borrowed from elsewhere shows no source of its own"
                            (and (search "sb-borrowed" html)
                                 (not (search "(defun deployment-path" html)))))
                   (check "a symbol of another package is not found by name"
                          (null (%find-package-symbol-by-name pkg "deployment-path"))))))
          (when (find-package package-key) (delete-package package-key))))

      ;; 2. Modular .asd + file reconstruction from explicit handover headers
      (let* ((explicit-src
               ";;;; ---- source/physics.lisp ----
(defparameter *g* 9.81)
(defparameter *banner* \"
;;; ---- source/fake-inside-string.lisp ----
\")

;;;; ---- source/../../etc/passwd ----
;;;; ==== source/app.lisp ====
(define-object app (prompt-lab:web-app)
  :input-slots ((title \"Demo\")))
")
             (parsed (parse-deployment-files "toy-app" explicit-src :title "Toy App" :kind "app")))
        (check "explicit markers yield modular system" (getf parsed :modular?))
        (check "synthesized .asd has serial t and :depends-on (:prompt-lab)"
               (let ((asd (lookup-deployment-virtual-file parsed "toy-app.asd")))
                 (and asd
                      (search "(asdf:defsystem #:toy-app" asd)
                      (search ":serial t" asd)
                      (search ":depends-on (:prompt-lab)" asd)
                      (search "(:file \"source/package\")" asd)
                      (search "(:file \"source/physics\")" asd)
                      (search "(:file \"source/app\")" asd))))
        (check "string literal containing marker does NOT create a fake file"
               (null (lookup-deployment-virtual-file parsed "source/fake-inside-string.lisp")))
        (check "file-ordering.sexp and package.lisp present"
               (and (lookup-deployment-virtual-file parsed "source/file-ordering.sexp")
                    (lookup-deployment-virtual-file parsed "source/package.lisp")
                    (lookup-deployment-virtual-file parsed "toy-app.lisp")))
        (check "a marker naming a path outside source/ makes no file"
               (every #'(lambda (entry)
                          (let ((name (car entry)))
                            (and (not (search ".." name)) (not (search "passwd" name))
                                 (not (eql 0 (position #\/ name))))))
                      (getf parsed :files)))
        (check "path traversal rejected by virtual file lookup"
               (and (null (lookup-deployment-virtual-file parsed "../../etc/passwd"))
                    (null (lookup-deployment-virtual-file parsed "/etc/passwd"))
                    (null (lookup-deployment-virtual-file parsed "source/../toy-app.asd"))
                    (null (lookup-deployment-virtual-file parsed "source%2Fapp.lisp"))
                    (null (lookup-deployment-virtual-file parsed "SOURCE/APP.LISP"))
                    (null (lookup-deployment-virtual-file parsed "")))))

      ;; 3. Section-banner handover reconstruction (;;; ---------------- Title ----------------)
      (let* ((sectioned-src
               ";;; ---------------- Core Math ----------------
(defun add2 (x) (+ x 2))

;;; ---------------- Web Interface ----------------
(define-object app (prompt-lab:web-app)
  :input-slots ((title \"Sectioned\")))
")
             (parsed (parse-deployment-files "sec-app" sectioned-src :title "Sec App" :kind "app")))
        (check "section banners yield modular system" (getf parsed :modular?))
        (check "section modules created with slugified names"
               (and (lookup-deployment-virtual-file parsed "source/core-math.lisp")
                    (lookup-deployment-virtual-file parsed "source/web-interface.lisp")
                    (lookup-deployment-virtual-file parsed "sec-app.asd"))))

      ;; 4. Monolithic fallback
      (let* ((mono-src "(define-object model (base-object) :objects ((b :type 'box)))")
             (parsed (parse-deployment-files "mono" mono-src :title "Mono" :kind "model")))
        (check "monolithic model sets :modular? nil" (not (getf parsed :modular?)))
        (check "monolithic model keeps mono.lisp and mono.asd"
               (and (lookup-deployment-virtual-file parsed "mono.lisp")
                    (lookup-deployment-virtual-file parsed "mono.asd"))))

      ;; 5. A deployment of its own: built by ensure-deployed, shown by source-page
      (let* ((*deployed-root* (namestring (merge-pathnames "deployed/" dir)))
             (*replay-root* (namestring (merge-pathnames "replays/" dir)))
             (*deployments?* t)
             (*deployed* (make-hash-table :test #'equal))
             (name "sb-check")
             (record (monocle:make-record (lab-house)
                                          :name name :title "Source Browser Check"
                                          :owner "test-owner" :payee "" :closed? nil
                                          :fields (list "kind" "model" "free" t))))
        (ensure-directories-exist (deployment-directory name))
        (write-text-file *source-browser-check-model* (merge-pathnames "model.lisp" (deployment-directory name)))
        (monocle:save-record! (lab-house) record)
        (unwind-protect
             (let ((deployed (ensure-deployed name)))
               (check "the deployment compiles and loads via ensure-deployed"
                      (and deployed (find-package (session-package-name deployed))))
               (let ((files (source-page name record))
                     (object (source-page name record :view "symbols" :symbol-param "model"))
                     (function (source-page name record :view "symbols" :symbol-param "sb-fn"))
                     (variable (source-page name record :view "symbols" :symbol-param "*sb-param*"))
                     (borrowed (source-page name record :view "symbols" :symbol-param "sb-borrowed"))
                     (outside (source-page name record :view "symbols" :symbol-param "deployment-path")))
                 (check "source-page System & Files renders"
                        (and (search "sb-check.asd" files)
                             (search "sb-check.lisp" files)
                             (search "Model Files" files)
                             (search "sb-ln" files)))
                 (check "source-page keeps the license and the complete-source statement"
                        (and (search "GNU Affero General Public License" files)
                             (search "Its complete source is the model file" files)
                             (search "source?download=model" files)))
                 (check "Symbols From Memory renders a define-object from gdl:definition-source-string"
                        (and (search "(define-object model" object)
                             (search "gdl:definition-source-string" object)))
                 (check "Symbols From Memory renders a defun"
                        (search "(defun sb-fn" function))
                 (check "Symbols From Memory renders a defparameter"
                        (search "(defparameter *sb-param*" variable))
                 (check "a borrowed function's source stays off the deployment's page"
                        (not (search "(defun deployment-path" borrowed)))
                 (check "a symbol of the lab's own package is not shown by name"
                        (not (search "(defun deployment-path" outside)))
                 (check "the page names no file of the host"
                        (notany #'(lambda (page) (or (search (namestring (truename dir)) page)
                                                     (search "/tmp/" page)))
                                (list files object function variable borrowed outside)))))
          (ignore-errors (drop-deployed! name))))

      ;; 6. Optional live HTTP checks when :base and :deployment are supplied
      (when (and base deployment)
        (flet ((get-page (query)
                 (multiple-value-bind (body status headers)
                     (net.aserve.client:do-http-request (format nil "~a/d/~a/source~a" base deployment query))
                   (list status (or (cdr (assoc :content-type headers)) "") body))))
          (destructuring-bind (status type body) (get-page "")
            (check "HTTP GET source -> 200 text/html"
                   (and (eql status 200) (search "text/html" type) (search "System &amp; Files" body))))
          (destructuring-bind (status type body) (get-page "?view=symbols")
            (check "HTTP GET source?view=symbols -> 200 text/html"
                   (and (eql status 200) (search "text/html" type) (search "Live Package Symbols" body))))
          (destructuring-bind (status type body) (get-page "?download=model")
            (check "HTTP GET source?download=model -> 200 text/plain"
                   (and (eql status 200) (search "text/plain" type) (plusp (length body)))))
          (destructuring-bind (status type body) (get-page (format nil "?file=~a.asd&raw=1" deployment))
            (check "HTTP GET source?file=<name>.asd&raw=1 -> 200 text/plain"
                   (and (eql status 200) (search "text/plain" type) (search "defsystem" body))))
          (dolist (file '("../../etc/passwd" "%2e%2e%2f%2e%2e%2fetc%2fpasswd" "/etc/passwd" "model.lisp"
                          "source/../../session.json" "..%252f..%252fetc%252fpasswd"))
            (destructuring-bind (status type body) (get-page (format nil "?file=~a&raw=1" file))
              (declare (ignore type body))
              (check (format nil "HTTP GET source?file=~a&raw=1 -> 404" file)
                     (eql status 404)))))))

    (list :passed (count-if #'(lambda (r) (eq (cdr r) t)) results)
          :failed (count-if-not #'(lambda (r) (eq (cdr r) t)) results)
          :failures (remove-if #'(lambda (r) (eq (cdr r) t)) (reverse results)))))
