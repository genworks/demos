;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Publish routes, standalone make-gdl-app server entry point, and
;;;; automated HTTP self-test for the nine interactive showcase demos.

(in-package :showcase-demos)

(defun publish-one-showcase-demo! (demo &key server host)
  "Publish the page, live build API, and STL/OpenUSD exports for DEMO."
  (let ((slug (getf demo :slug)))
    (net.aserve:publish
     :path (format nil "/demo/~a" slug)
     :server server :host host
     :function (lambda (req ent) (handle-showcase-page demo req ent)))
    (net.aserve:publish
     :path (format nil "/demo/~a/api/build" slug)
     :server server :host host
     :function (lambda (req ent) (handle-showcase-build demo req ent)))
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

(defun run-showcase-self-test (&key port slugs (check-stl? t) (check-usd? nil))
  "Verify showcase routes return HTTP 200, respond to a live parameter update
with valid X3D + readouts, and stream valid binary STL (and USDA when
CHECK-USD? is true and OpenUSD is present)."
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
             (pkey (getf first-param :key))
             (pval (let ((def (getf first-param :default))
                         (hi (getf first-param :max))
                         (step (or (getf first-param :step) 1)))
                     (if (< (+ def step) hi) (+ def step) (- def step)))))
        (handler-case
            (progn
              ;; 1. Page GET 200
              (multiple-value-bind (body status)
                  (net.aserve.client:do-http-request base :method :get :timeout 30)
                (unless (and (eql status 200)
                             (search "<x3d-canvas" body)
                             (search "<X3D " body)
                             (search "</html>" body :test #'char-equal))
                  (error "page GET failed (status ~a, len ~a)" status (length body))))
              ;; 2. Live parametric build POST 200
              (let* ((payload-ht (make-hash-table :test #'equal))
                     (params-ht (make-hash-table :test #'equal)))
                (setf (gethash pkey params-ht) pval
                      (gethash "params" payload-ht) params-ht
                      (gethash "theme" payload-ht) "dark")
                (multiple-value-bind (body status)
                    (net.aserve.client:do-http-request
                        (format nil "~a/api/build" base)
                      :method :post :timeout 30
                      :content-type "application/json"
                      :content (with-output-to-string (s) (yason:encode payload-ht s)))
                  (unless (eql status 200)
                    (error "api/build status ~a" status))
                  (let ((parsed (yason:parse body)))
                    (unless (and (hash-table-p parsed)
                                 (gethash "ok" parsed)
                                 (search "<X3D " (or (gethash "x3d" parsed) ""))
                                 (plusp (length (or (gethash "readouts" parsed) nil))))
                      (error "api/build invalid response for ~a" slug)))))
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
