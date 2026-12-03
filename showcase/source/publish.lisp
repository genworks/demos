;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Publish routes (GWL publish-gwl-app over viewport-html-div), standalone
;;;; make-gdl-app server entry point, and automated self-test for the nine
;;;; interactive showcase demos.

(in-package :showcase-demos)

(defparameter *demos-dir*
  (let ((base (glisp:source-pathname)))
    (make-pathname :name nil :type nil
                   :directory (butlast (pathname-directory base) 2)
                   :defaults base))
  "Root directory of the demos repository, used to serve /demo/css/.")

(defun publish-one-showcase-demo! (demo &key server host)
  "Publish the GWL session app and STL/OpenUSD exports for DEMO."
  (let ((slug (getf demo :slug)))
    (demos-common:register-portal-demo! slug (getf demo :title))
    (gwl:publish-gwl-app
     (format nil "/demo/~a" slug) 'showcase-ui
     :make-object-args (list :demo-slug slug)
     :server server :host host)
    (net.aserve:publish
     :path (format nil "/demo/~a/export.stl" slug)
     :server server :host host
     :function (lambda (req ent) (handle-showcase-export demo :stl req ent)))
    (net.aserve:publish
     :path (format nil "/demo/~a/export.usda" slug)
     :server server :host host
     :function (lambda (req ent) (handle-showcase-export demo :usda req ent)))
    (net.aserve:publish
     :path (format nil "/demo/~a/export.usdz" slug)
     :server server :host host
     :function (lambda (req ent) (handle-showcase-export demo :usdz req ent)))))

(defun publish-showcase-demos! (&key host)
  "Publish all nine flagship interactive showcase demos under /demo/<slug>."
  (gwl:with-all-servers (server)
    (let ((css-dir (merge-pathnames "css/" *demos-dir*)))
      (when (probe-file (merge-pathnames "demos-style.css" css-dir))
        (net.aserve:publish-directory
         :prefix "/demo/css/" :server server :host host
         :destination (namestring css-dir))))
    (dolist (demo *showcase-demos*)
      (publish-one-showcase-demo! demo :server server :host host)))
  (mapcar (lambda (d) (format nil "/demo/~a" (getf d :slug))) *showcase-demos*))

(defun start-showcase-server (&key (port 9090) host)
  "Standalone runtime entry point compatible with make-gdl-app.
Starts Gendl's web server on PORT if not already running and publishes all
nine interactive showcase demos."
  (unless (and (boundp 'net.aserve:*wserver*)
               net.aserve:*wserver*
               (net.aserve:wserver-socket net.aserve:*wserver*))
    (let ((gwl:*http-port* port))
      (gendl:start-gendl!)))
  (let ((routes (publish-showcase-demos! :host host)))
    (format t "~&Showcase demos live on port ~a:~%~{  ~a~%~}"
            (or (and (boundp 'net.aserve:*wserver*)
                     net.aserve:*wserver*
                     (net.aserve:wserver-socket net.aserve:*wserver*)
                     (socket:local-port (net.aserve:wserver-socket net.aserve:*wserver*)))
                port)
            routes)
    routes))

(defun active-http-port ()
  "Return the listening TCP port of the active AllegroServe instance."
  (or (and (boundp 'net.aserve:*wserver*)
           net.aserve:*wserver*
           (net.aserve:wserver-socket net.aserve:*wserver*)
           (socket:local-port (net.aserve:wserver-socket net.aserve:*wserver*)))
      (and (boundp 'gwl:*http-port*) (integerp gwl:*http-port*) gwl:*http-port*)
      9090))

(defun binary-stl-triangle-count (octets)
  "Read the 32-bit little-endian triangle count from binary STL OCTETS."
  (when (and (vectorp octets) (>= (length octets) 84))
    (+ (aref octets 80)
       (ash (aref octets 81) 8)
       (ash (aref octets 82) 16)
       (ash (aref octets 83) 24))))

(defun http-get-following-redirect (url port)
  "Fetch URL (following one relative Location redirect on local PORT)."
  (multiple-value-bind (body status headers)
      (net.aserve.client:do-http-request url :method :get :timeout 30)
    (let ((loc (cdr (assoc :location headers))))
      (if (and (member status '(301 302 303 307)) loc)
          (let ((next-url (if (and (plusp (length loc)) (char= (char loc 0) #\/))
                              (format nil "http://127.0.0.1:~d~a" port loc)
                              loc)))
            (net.aserve.client:do-http-request next-url :method :get :timeout 30))
          (values body status headers)))))

(defun run-showcase-self-test (&key port slugs (check-stl? t) (check-usd? nil))
  "Verify showcase routes render through GWL viewport-html-div, preserve
:x3d-pose across parameter updates, return HTTP 200 after redirect, and
stream valid binary STL (and USDA when CHECK-USD? is true and OpenUSD is present)."
  (let ((p (or port (active-http-port)))
        (demos (if slugs
                   (remove-if-not (lambda (d) (member (getf d :slug) slugs :test #'string=))
                                  *showcase-demos*)
                   *showcase-demos*))
        (results '())
        (failures '()))
    (dolist (demo demos)
      (let* ((slug (getf demo :slug))
             (base (format nil "http://127.0.0.1:~d/demo/~a" p slug))
             (first-param (first (getf demo :params)))
             (pval (let ((def (getf first-param :default))
                         (hi (getf first-param :max))
                         (step (or (getf first-param :step) 1)))
                     (if (< (+ def step) hi) (+ def step) (- def step)))))
        (handler-case
            (progn
              ;; 1. Verify viewport-html-div + X_ITE Remembered-View protocol on live UI object
              (let* ((ui (make-object 'showcase-ui :demo-slug slug))
                     (vp (the-object ui viewport-area)))
                (unless (typep vp 'gwl:viewport-html-div)
                  (error "viewport-area is not a gwl:viewport-html-div"))
                (unless (eql (the-object vp image-format) :x-ite)
                  (error "viewport-area image-format is ~s, expected :x-ite" (the-object vp image-format)))
                (let ((sheet (the-object ui main-sheet)))
                  (unless (and (search "GWL_XITE" sheet)
                               (search "data-gwl-x-ite-mount" sheet)
                               (search "&lt;X3D " sheet))
                    (error "main-sheet missing X_ITE mount or helper for ~a" slug)))
                ;; Simulate navigated pose and update first parameter
                (the-object vp (set-slot! :x3d-pose
                                          (list :position '(120.0 230.0 340.0)
                                                :orientation '(0.1 0.9 0.2 -1.0)
                                                :center-of-rotation '(0.0 15.0 0.0)
                                                :field-of-view 0.785398
                                                :view-key :hero)))
                (the-object ui (control-for-spec first-param) (set-slot! :value pval))
                (unless (and (the-object ui readouts)
                             (the-object vp renderer user-view?)
                             (search "-view-user" (the-object vp renderer scene-document)))
                  (error "viewport-html-div lost remembered viewpoint on parameter update")))
              ;; 2. Live HTTP GET (redirect to /sessions/...)
              (multiple-value-bind (body status)
                  (http-get-following-redirect base p)
                (unless (and (eql status 200)
                             (search "data-gwl-x-ite-mount" body)
                             (search "GWL_XITE" body)
                             (search "</html>" body :test #'char-equal))
                  (error "page GET failed (status ~a, len ~a)" status (length body))))
              ;; 3. Binary STL export
              (let ((tris 0))
                (when (and check-stl? (stl-export-available?))
                  (multiple-value-bind (octets status)
                      (net.aserve.client:do-http-request
                          (format nil "~a/export.stl" base)
                        :method :get :format :binary :timeout 30)
                    (unless (eql status 200)
                      (error "export.stl status ~a" status))
                    (setf tris (or (binary-stl-triangle-count octets) 0))
                    (unless (and (plusp tris) (= (length octets) (+ 84 (* 50 tris))))
                      (error "export.stl invalid binary STL (bytes=~a, tris=~a)" (length octets) tris))))
                ;; 4. OpenUSD ASCII export (when supported)
                (when (and check-usd? (usd-export-available?))
                  (multiple-value-bind (body status)
                      (net.aserve.client:do-http-request
                          (format nil "~a/export.usda" base)
                        :method :get :timeout 30)
                    (unless (and (eql status 200) (search "#usda 1.0" body))
                      (error "export.usda failed (status ~a)" status))))
                (push (list slug :ok :stl-triangles tris) results)))
          (error (e)
            (push (list slug (princ-to-string e)) failures)))))
    (when failures
      (error "Showcase self-test failures: ~s" (nreverse failures)))
    (nreverse results)))
