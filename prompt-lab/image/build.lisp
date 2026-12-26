;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Build one deployment of the prompt lab as a saved image
;;;; (prompt-lab/source/image.lisp).  Run in a Gendl that can save an
;;;; image by loading systems from source (gdl:make-gdl-app with
;;;; :load-systems: SBCL, Clozure CL), with the sources and the deployed
;;;; root where it can read them.  It needs no network.
;;;;
;;;;   DEMOS_DIR      this repository's checkout
;;;;   MONOCLE_DIR    Monocle's checkout, unless the image's own Quicklisp
;;;;                  tree carries it
;;;;   DEPLOYED_ROOT  the deployed root holding the deployment's record
;;;;   DEPLOYMENT     the deployment's name
;;;;   IMAGE_DIR      where the application directory is written; replaced
;;;;                  when it exists
;;;;   HOUSE_SYSTEMS  the systems of this repository a record may stand on,
;;;;                  separated by spaces; none when unset
;;;;
;;;;   cd /opt/gendl && DEMOS_DIR=... DEPLOYED_ROOT=... DEPLOYMENT=... IMAGE_DIR=... \
;;;;     ./gdl/program/gdl-ccl -n -b --load <DEMOS_DIR>/prompt-lab/image/build.lisp
;;;;
;;;; The application directory holds the executable <name>-server and what
;;;; it serves from beside itself.  Started, it wants
;;;; PROMPT_LAB_DEPLOYED_ROOT; image.lisp lists the rest.

(in-package :gdl-user)

;;; Before any form below is read: the build names UIOP.
(unless (find-package :asdf) (load-quicklisp))

(defun build-setting (name &optional required?)
  (let* ((value (uiop:getenv name))
         (trimmed (and value (string-trim '(#\Space #\Tab #\Return #\Newline) value))))
    (cond ((and trimmed (plusp (length trimmed))) trimmed)
          (required? (error "Set ~a." name)))))

(defun build-system-directories (&rest roots)
  "Every directory holding an .asd file at, or one or two levels below,
each of ROOTS."
  (remove-duplicates
   (loop for root in roots
         when root
           append (loop for pattern in '("*.asd" "*/*.asd" "*/*/*.asd")
                        append (mapcar (lambda (asd)
                                         (namestring (make-pathname :name nil :type nil :version nil
                                                                    :defaults asd)))
                                       (directory (merge-pathnames pattern root)))))
   :test #'string= :from-end t))

(defun build-post-load-form (name root house-systems)
  "The form the child Lisp evaluates once the lab is loaded: deployment
NAME under ROOT compiled into it, standing on HOUSE-SYSTEMS at most.  The
Lisp that runs this file has no lab, so nothing of the lab's is named by
a symbol read here; the package and the function go as keywords, which
the child's own reader names as it names every symbol, whatever case it
keeps them in."
  `(uiop:symbol-call :prompt-lab :preload-deployment!
                     ,name :root ,root :house-systems ',house-systems))

(let* ((demos (uiop:ensure-directory-pathname (build-setting "DEMOS_DIR" t)))
       (monocle (let ((given (build-setting "MONOCLE_DIR")))
                  (and given (uiop:ensure-directory-pathname given))))
       (root (namestring (uiop:ensure-directory-pathname (build-setting "DEPLOYED_ROOT" t))))
       (name (build-setting "DEPLOYMENT" t))
       (destination (uiop:ensure-directory-pathname (build-setting "IMAGE_DIR" t)))
       (house-systems (let ((given (build-setting "HOUSE_SYSTEMS")))
                        (and given (remove "" (uiop:split-string given :separator " ,")
                                           :test #'string=)))))
  (format t "~&Building deployment ~a from ~a into ~a~%" name root destination)
  (format t "~&Image: ~a ~a, Gendl ~a~%"
          (lisp-implementation-type) (lisp-implementation-version) *gendl-version*)
  (finish-output)
  (gdl:make-gdl-app
   :application-name (format nil "~a-server" name)
   :destination-directory destination
   :overwrite? t
   :overwrite-validation-function t
   :application-source-home demos
   :system-directories (build-system-directories demos monocle)
   :load-systems (list "prompt-lab")
   ;; the page's own files, served from beside the executable
   :static-folders (list (cons (merge-pathnames "prompt-lab/static/" demos) "static/prompt-lab/")
                         (cons (merge-pathnames "css/" demos) "static/demos-css/"))
   ;; read in the child after the lab is loaded
   :post-load-form (build-post-load-form name root house-systems)
   :restart-app-function "prompt-lab:serve-deployment")
  (format t "~&Built ~a~%" destination)
  (finish-output))

(uiop:quit 0)
