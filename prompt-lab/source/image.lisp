;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :prompt-lab)

;;
;; A DEPLOYMENT AS A SAVED IMAGE.  A lab serves a deployment by compiling
;; its file on the first visit (deploy.lisp, ensure-deployed).  The other
;; way is here: the deployment is compiled ONCE, in a Lisp that is then
;; saved whole (Gendl's gdl:make-gdl-app), and what serves visitors is that
;; saved image, started with serve-deployment.  It answers the one
;; deployment it was built with and nothing else of the lab: no sheet, no
;; session, model, prompt or deploy door, no viewer, no agent.  It compiles
;; nothing at run time and reads no source.
;;
;;   build   (prompt-lab/image/build.lisp)  the lab's systems are loaded
;;           into a fresh Lisp, then (preload-deployment! NAME :root ...)
;;           compiles the deployment's file from its record, and the Lisp
;;           is saved with serve-deployment as its start function.
;;   run     the saved image is started with the deployed root it serves
;;           from in its environment; it publishes the deployment's own
;;           doors (publish-deployment-doors!) on Gendl's application
;;           server (gwl:run-app-server), which answers /_health.
;;
;; What stays outside the image, read at run time under the deployed root
;; (PROMPT_LAB_DEPLOYED_ROOT): the deployment's record, its files, the
;; purses, the grants and, where this runtime keeps them, the books.  The
;; record there may be newer than the image -- deployed again since: the
;; image says so in its log and serves what it was built with, until
;; whatever builds images has built the new one.
;;
;; The environment of a running image:
;;
;;   PROMPT_LAB_DEPLOYED_ROOT   the deployed root; required
;;   PROMPT_LAB_TOLL_PROVIDER   test, stripe, or unset: no toll is taken
;;   PROMPT_LAB_MESSAGES_URL    the gate, for a provider that needs one
;;   PROMPT_LAB_BOOKS           set: this runtime keeps the books itself
;;   PROMPT_LAB_HOSTING_METER   set: runs are reported to the gate's meter
;;   PROMPT_LAB_LAB_NAME        the lab's name at the gate
;;   HTTP_HOST, HTTP_PORT, GENDL_APP_DIR, GENDL_APP_IDLE_SECONDS
;;                              the application server's own
;;

(defun image-setting (name)
  "The environment's value for NAME, trimmed, or nil when unset or blank."
  (let ((value (uiop:getenv name)))
    (and value
         (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) value)))
           (and (plusp (length trimmed)) trimmed)))))

(defun preload-deployment! (name &key root house-systems)
  "Compile deployment NAME into this Lisp, which is then to be saved as an
image: called once, at build, after the lab's systems are loaded.  ROOT is
the deployed root holding its record and file.  HOUSE-SYSTEMS are the
names of the house's systems the builder allows a record to stand on; a
record naming any other stops the build.  Only a web app is built this
way.  Sets *image-deployment* and answers it."
  (when (image-deployment-name)
    (error "This Lisp already holds deployment ~a." (image-deployment-name)))
  ;; what the lab would load at its first use, loaded now: the saved image
  ;; loads nothing
  (raster-available?)
  (let ((image
          (let* ((*deployed-root* (if root
                                      (namestring (uiop:ensure-directory-pathname root))
                                      *deployed-root*))
                 (*house-systems* house-systems)
                 ;; the build is the builder's compute, not the author's hosting
                 (*hosting-meter?* nil)
                 (record (deployment-record name)))
            (unless record
              (error "There is no deployment ~a under ~a." name *deployed-root*))
            (unless (equal (gethash "kind" record) "app")
              (error "Deployment ~a is not a web app: only a web app is built into an image." name))
            (dolist (system (record-systems record))
              (unless (member system *house-systems* :test #'string=)
                (error "Deployment ~a stands on ~a, which this builder does not allow." name system))
              (uiop:symbol-call :asdf :load-system system))
            (let ((deployed (ensure-deployed name)))
              (unless (and deployed (app-defined? deployed))
                (error "Deployment ~a did not compile." name)))
            (list :name name :stamp (deployment-stamp name)))))
    (setq *image-deployment* image)))

(defun publish-deployment-doors! (server)
  "Publish on SERVER what a saved image's one deployment is reached by: its
address <prefix>/d/<name> with the side doors under it, the booths' doors
at the prefix, the files its page loads from this origin, and the lab's
form door ahead of gwl's.  Nothing else of the lab."
  (use-vendored-datastar!)
  (flet ((door (path function)
           (net.aserve:publish :path (format nil "~a/~a" *url-prefix* path)
                               :server server :function function)))
    (net.aserve:publish-directory :prefix (format nil "~a/static/" *url-prefix*)
                                  :server server
                                  :destination (namestring *static-directory*))
    (net.aserve:publish-directory :prefix (format nil "~a/app-static/demo/css/" *url-prefix*)
                                  :server server
                                  :destination (namestring *demos-css-directory*))
    (net.aserve:publish-prefix :prefix (format nil "~a/d/" *url-prefix*)
                               :server server :function #'deployed-door)
    (door "app-file" #'app-file-door)
    (door "toll-pay" #'toll-pay-door)
    (door "toll-return" #'toll-return-door)
    (door "host-topup" #'host-topup-door)
    (door "host-return" #'host-return-door)
    (door "host-settle" #'host-settle-door))
  ;; a page's own state is never set by a posted form (guards.lisp)
  (dolist (path *form-door-paths*)
    (net.aserve:publish :path path :server server :content-type "text/html" :function #'form-door))
  ;; a page instance that has expired finds its way back to the deployment
  (register-session-recovery!))

(defun serve-deployment ()
  "The start function of a saved image built with preload-deployment!:
take the settings from the environment, then serve the image's one
deployment on Gendl's application server until told to stop.  Signals an
error, which ends the process, when the image holds no deployment, no
deployed root is named or the root has no record of the deployment."
  (let* ((name (or (image-deployment-name)
                   (error "This image was built with no deployment in it.")))
         (root (or (image-setting "PROMPT_LAB_DEPLOYED_ROOT")
                   (error "Name the deployed root in PROMPT_LAB_DEPLOYED_ROOT.")))
         (provider (image-setting "PROMPT_LAB_TOLL_PROVIDER"))
         (gate (image-setting "PROMPT_LAB_MESSAGES_URL"))
         (lab-name (image-setting "PROMPT_LAB_LAB_NAME"))
         (program-home (let ((symbol (find-symbol (string '#:*gdl-program-home*) :glisp)))
                         (and symbol (boundp symbol) (symbol-value symbol))))
         (app-directory (let ((given (image-setting "GENDL_APP_DIR")))
                          (or (and given (probe-file (uiop:ensure-directory-pathname given)))
                              program-home))))
    (setq *deployed-root* (namestring (uiop:ensure-directory-pathname root))
          *deployments?* t
          ;; one deployment, on whatever host the request names
          *app-origin* nil
          *toll-provider* (cond ((equal provider "test") :test)
                                ((equal provider "stripe") :stripe)
                                (t nil))
          *books?* (and (image-setting "PROMPT_LAB_BOOKS") t)
          *hosting-meter?* (and (image-setting "PROMPT_LAB_HOSTING_METER") t)
          ;; read again from the root this process serves from
          *purses* nil
          *grants* nil)
    (when gate (setq *messages-url* gate))
    (when lab-name (setq *lab-name* lab-name))
    ;; the page's own files, staged beside the executable when it was built
    (when app-directory
      (let ((lab-static (probe-file (merge-pathnames "static/prompt-lab/" app-directory)))
            (demos-css (probe-file (merge-pathnames "static/demos-css/" app-directory))))
        (when lab-static (setq *static-directory* lab-static))
        (when demos-css (setq *demos-css-directory* demos-css))))
    (unless (deployment-record name)
      (error "There is no record of deployment ~a under ~a." name *deployed-root*))
    (let ((built (getf *image-deployment* :stamp))
          (now (deployment-stamp name)))
      (unless (equal built now)
        (format t "~&[~a] the record under ~a (~a) is not the one this image was built with (~a): serving what was built~%"
                name *deployed-root* now built)
        (finish-output)))
    (uiop:symbol-call :gwl '#:run-app-server
                      :name name
                      :publish #'publish-deployment-doors!
                      :warm-up (list (format nil "~a?d=~a" (deployment-path name) name)))))
