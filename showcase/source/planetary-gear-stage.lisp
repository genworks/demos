;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;;
;;;; Parametric Planetary (Epicyclic) Gear Stage
;;;; Involute external sun and planet gears meshing inside an internal
;;;; ring gear, with automatic assembly-condition tooth selection.

(gdl:define-package :genworks.gallery.planetary-gear
  (:use :gdl :surf)
  (:export #:planetary-gear-stage))

(in-package :genworks.gallery.planetary-gear)

(defun gear-inv (phi)
  "Involute function inv(phi) = tan(phi) - phi."
  (- (tan phi) phi))

(defun choose-planetary-teeth (ratio nominal-sun &optional (planets 3))
  "Return (zs zp zr) for a ring-fixed, sun-in, carrier-out planetary stage.
Enforces ratio = 1 + zr/zs, coaxiality zr = zs + 2*zp, equal-spacing
assembly condition (zs + zr) divisible by PLANETS, and planet clearance."
  (let (best (best-score most-positive-double-float))
    (loop for zs from 10 to 90 do
      (let ((zp0 (/ (* (- ratio 2) zs) 2)))
        (dolist (zp (list (floor zp0) (ceiling zp0)
                          (1- (floor zp0)) (1+ (ceiling zp0))))
          (when (>= zp 10)
            (let* ((zr (+ zs (* 2 zp)))
                   (r (+ 1 (/ zr zs)))
                   (score (+ (/ (abs (- r ratio)) ratio)
                             (* 0.002 (abs (- zs nominal-sun))))))
              (when (and (zerop (mod (+ zs zr) planets))
                         (> (* (+ zs zp) (sin (/ pi planets))) (+ zp 2.5))
                         (< score best-score))
                (setq best (list zs zp zr) best-score score)))))))
    (or best (list 18 27 72))))

(defun gear-outline-points (z m alpha internal? cx cy rot z0 &key (n 2) (backlash (* 0.1 m)))
  "Closed polygon of an involute gear profile in the plane Z = Z0."
  (let* ((alpha (* alpha (/ pi 180)))
         (r (/ (* m z) 2d0))
         (rb (* r (cos alpha)))
         (lo (if internal? (- r m) (- r (* 1.25 m))))
         (hi (if internal? (+ r (* 1.25 m)) (+ r m)))
         (start (max lo rb))
         (thin (/ backlash (* 4 r)))
         (radii (append (when (< lo rb) (list lo))
                        (loop for i from 0 to n
                              collect (+ start (* i (/ (- hi start) n))))))
         (psi (lambda (rho)
                (let* ((rho (max rho rb))
                       (phi (acos (min 1d0 (/ rb rho))))
                       (v (+ (/ pi (* 2 z)) (gear-inv alpha) (- (gear-inv phi))
                             (if internal? thin (- thin)))))
                  (max v 0.005d0))))
         (pt (lambda (rho ang)
               (make-point (+ cx (* rho (cos ang))) (+ cy (* rho (sin ang))) z0)))
         (pts (loop for k from 0 below z
                    append
                    (let ((c (+ rot (/ (* 2 pi k) z))))
                      (append
                       (loop for rho in radii collect (funcall pt rho (- c (funcall psi rho))))
                       (loop for rho in (reverse radii) collect (funcall pt rho (+ c (funcall psi rho))))
                       (list (funcall pt lo (+ c (/ pi z)))))))))
    (append pts (list (first pts)))))

(define-object z-cylinder (cylinder-solid)
  :input-slots (x y z-bottom z-top radius)
  :computed-slots
  ((length (- (the z-top) (the z-bottom)))
   (center (make-point (the x) (the y) (/ (+ (the z-top) (the z-bottom)) 2)))
   (orientation (alignment :rear (make-vector 0 0 1)))))

(defun annular-gear-mesh-data (cx cy face-width pts &key inner-radius outer-radius)
  "Build a watertight annular prism mesh (values vertices triangles) between
CCW polygon PTS and a concentric circle of INNER-RADIUS or OUTER-RADIUS."
  (let* ((ring (if (and (> (length pts) 1)
                        (< (abs (- (get-x (first pts)) (get-x (car (last pts))))) 1d-9)
                        (< (abs (- (get-y (first pts)) (get-y (car (last pts))))) 1d-9))
                   (butlast pts)
                   pts))
         (m (length ring))
         (target-r (or inner-radius outer-radius))
         (cpts '())
         (cidx (make-array m))
         (prev-ang nil))
    (loop for p in ring
          for i from 0
          for ang = (atan (- (get-y p) cy) (- (get-x p) cx)) do
            (when (or (null prev-ang) (> (abs (- ang prev-ang)) 1d-7))
              (push (make-point (+ cx (* target-r (cos ang)))
                                (+ cy (* target-r (sin ang)))
                                0d0)
                    cpts)
              (setq prev-ang ang))
            (setf (aref cidx i) (1- (length cpts))))
    (setq cpts (nreverse cpts))
    (let* ((k (length cpts))
           (verts (make-array (* 2 (+ m k))))
           (tris '())
           (fw (float face-width 1d0)))
      (flet ((p-bot (i) i)
             (p-top (i) (+ m i))
             (c-bot (j) (+ (* 2 m) j))
             (c-top (j) (+ (* 2 m) k j)))
        (loop for p in ring
              for i from 0 do
                (setf (aref verts (p-bot i)) (make-point (get-x p) (get-y p) 0d0)
                      (aref verts (p-top i)) (make-point (get-x p) (get-y p) fw)))
        (loop for q in cpts
              for j from 0 do
                (setf (aref verts (c-bot j)) (make-point (get-x q) (get-y q) 0d0)
                      (aref verts (c-top j)) (make-point (get-x q) (get-y q) fw)))
        (dotimes (i m)
          (let* ((i2 (mod (1+ i) m))
                 (k1 (aref cidx i))
                 (k2 (aref cidx i2)))
            (cond
              (inner-radius
               (push (list (p-bot i) (p-bot i2) (p-top i2)) tris)
               (push (list (p-bot i) (p-top i2) (p-top i)) tris)
               (cond
                 ((/= k1 k2)
                  (push (list (c-bot k1) (c-top k2) (c-bot k2)) tris)
                  (push (list (c-bot k1) (c-top k1) (c-top k2)) tris)
                  (push (list (c-top k1) (p-top i) (p-top i2)) tris)
                  (push (list (c-top k1) (p-top i2) (c-top k2)) tris)
                  (push (list (c-bot k1) (p-bot i2) (p-bot i)) tris)
                  (push (list (c-bot k1) (c-bot k2) (p-bot i2)) tris))
                 (t
                  (push (list (c-top k1) (p-top i) (p-top i2)) tris)
                  (push (list (c-bot k1) (p-bot i2) (p-bot i)) tris))))
              (t
               (push (list (p-bot i) (p-top i2) (p-bot i2)) tris)
               (push (list (p-bot i) (p-top i) (p-top i2)) tris)
               (cond
                 ((/= k1 k2)
                  (push (list (c-bot k1) (c-bot k2) (c-top k2)) tris)
                  (push (list (c-bot k1) (c-top k2) (c-top k1)) tris)
                  (push (list (p-top i) (c-top k1) (c-top k2)) tris)
                  (push (list (p-top i) (c-top k2) (p-top i2)) tris)
                  (push (list (p-bot i) (c-bot k2) (c-bot k1)) tris)
                  (push (list (p-bot i) (p-bot i2) (c-bot k2)) tris))
                 (t
                  (push (list (p-top i) (c-top k1) (p-top i2)) tris)
                  (push (list (p-bot i) (p-bot i2) (c-bot k1)) tris))))))))
      (values verts (coerce (nreverse tris) 'vector)))))

(define-object spur-gear-solid (geom-base:mesh-solid)
  :input-slots (teeth module pressure-angle face-width x y rot bore-radius)
  :computed-slots
  ((crease-angle 0.55d0)
   (mesh-data
    (let ((pts (gear-outline-points (the teeth) (the module) (the pressure-angle)
                                    nil (the x) (the y) (the rot) 0d0 :n 2)))
      (multiple-value-list
       (annular-gear-mesh-data (the x) (the y) (the face-width) pts
                               :inner-radius (the bore-radius)))))
   (vertices (first (the mesh-data)))
   (triangles (second (the mesh-data)))))

(defun internal-gear-outline-points (z m alpha rot &key (n 2) (backlash (* 0.1 m)))
  "Closed involute bore polygon of an internal ring gear centered at the origin."
  (let* ((alpha (* alpha (/ pi 180)))
         (r (/ (* m z) 2d0))
         (rb (* r (cos alpha)))
         (r-tip (- r m))
         (r-root (+ r (* 1.30 m)))
         (start (max r-tip rb))
         (thin (/ backlash (* 4 r)))
         (radii (append (when (< r-tip rb) (list r-tip))
                        (loop for i from 0 to n
                              collect (+ start (* i (/ (- r-root start) n))))))
         (psi (lambda (rho)
                (let* ((rho (max rho rb))
                       (phi (acos (min 1d0 (/ rb rho))))
                       (space-half (+ (/ pi (* 2 z)) (gear-inv alpha) (- (gear-inv phi)) thin)))
                  (max 0.004d0 (- (/ pi z) space-half)))))
         (pt (lambda (rho a) (make-point (* rho (cos a)) (* rho (sin a)) 0d0))))
    (loop for k from 0 below z
          for ang = (+ rot (/ pi z) (* k (/ (* 2 pi) z)))
          append (append
                  (loop for rho in (reverse radii) collect (funcall pt rho (- ang (funcall psi rho))))
                  (loop for rho in radii collect (funcall pt rho (+ ang (funcall psi rho))))))))

(define-object ring-gear-solid (geom-base:mesh-solid)
  :input-slots (teeth module pressure-angle face-width rot outer-radius)
  :computed-slots
  ((crease-angle 0.55d0)
   (mesh-data
    (let ((pts (internal-gear-outline-points (the teeth) (the module)
                                             (the pressure-angle) (the rot) :n 2)))
      (multiple-value-list
       (annular-gear-mesh-data 0d0 0d0 (the face-width) pts
                               :outer-radius (the outer-radius)))))
   (vertices (first (the mesh-data)))
   (triangles (second (the mesh-data)))))

(define-object planetary-gear-stage (base-object)
  :input-slots
  (("Target reduction ratio, sun in, carrier out, ring fixed" ratio 5.0)
   ("Preferred sun tooth count" nominal-sun-teeth 18)
   ("Gear module, mm" module 2.0)
   ("Pressure angle, deg" pressure-angle 20.0)
   ("Gear face width, mm" face-width 22.0)
   ("Ring gear radial rim thickness, mm" rim-thickness 7.5)
   ("Carrier web thickness, mm" carrier-thickness 8.5)
   ("Axial clearance between carrier and gears, mm" carrier-gap 2.0)
   ("Output shaft stub length, mm" shaft-length 18.0))

  :computed-slots
  ((teeth (choose-planetary-teeth (the ratio) (the nominal-sun-teeth) 3))
   (sun-teeth (first (the teeth)))
   (planet-teeth (second (the teeth)))
   (ring-teeth (third (the teeth)))
   (actual-ratio (+ 1 (/ (the ring-teeth) (float (the sun-teeth)))))
   (center-distance (* (the module) (+ (the sun-teeth) (the planet-teeth)) 0.5))
   (planet-root-radius (* (the module) (- (/ (the planet-teeth) 2.0) 1.25)))
   (pin-radius (* 0.30 (the planet-root-radius)))
   (sun-bore-radius (* 0.36 (the module) (- (/ (the sun-teeth) 2.0) 1.25)))
   (ring-outer-radius (+ (* (the module) (+ (/ (the ring-teeth) 2.0) 1.25))
                         (the rim-thickness)))
   (planet-angles (list 0 (/ (* 2 pi) 3) (/ (* 4 pi) 3)))
   (carrier-top (- (the carrier-gap)))
   (carrier-bottom (- (the carrier-top) (the carrier-thickness)))
   (ring-rot (if (oddp (the planet-teeth)) 0 (/ pi (the ring-teeth)))))

  :objects
  ((sun :type 'spur-gear-solid
        :teeth (the sun-teeth) :module (the module)
        :pressure-angle (the pressure-angle) :face-width (the face-width)
        :x 0 :y 0 :rot 0 :bore-radius (the sun-bore-radius)
        :display-controls (list :color '(0.88 0.68 0.22) :shininess 0.75
                                :specular-color '(0.98 0.90 0.65)))
   (sun-shaft :type 'z-cylinder :x 0 :y 0
              :z-bottom -2 :z-top (+ (the face-width) 14)
              :radius (- (the sun-bore-radius) 0.1)
              :display-controls (list :color '(0.76 0.80 0.85) :shininess 0.85
                                      :specular-color '(0.95 0.97 1.0)))
   (planets :type 'spur-gear-solid :sequence (:size 3)
            :pass-down (module pressure-angle face-width)
            :teeth (the planet-teeth)
            :x (* (the center-distance) (cos (nth (the-child index) (the planet-angles))))
            :y (* (the center-distance) (sin (nth (the-child index) (the planet-angles))))
            :rot (let ((th (nth (the-child index) (the planet-angles)))
                       (zs (the sun-teeth)) (zp (the planet-teeth)))
                   (+ th pi (- (/ pi zp)) (/ (* th zs) zp)))
            :bore-radius (+ (the pin-radius) 0.25)
            :display-controls (list :color '(0.28 0.52 0.74) :shininess 0.72
                                    :specular-color '(0.75 0.88 0.98)))
   (ring :type 'ring-gear-solid
         :pass-down (module pressure-angle face-width)
         :teeth (the ring-teeth) :rot (the ring-rot)
         :outer-radius (the ring-outer-radius)
         :display-controls (list :color '(0.46 0.52 0.58) :shininess 0.68
                                 :specular-color '(0.85 0.90 0.96)))
   (carrier-plate :type 'z-cylinder :x 0 :y 0
                  :z-bottom (the carrier-bottom) :z-top (the carrier-top)
                  :radius (+ (the center-distance) (* 0.62 (the planet-root-radius)))
                  :display-controls (list :color '(0.72 0.24 0.20) :shininess 0.60
                                          :specular-color '(0.90 0.65 0.60)))
   (pins :type 'z-cylinder :sequence (:size 3)
         :x (* (the center-distance) (cos (nth (the-child index) (the planet-angles))))
         :y (* (the center-distance) (sin (nth (the-child index) (the planet-angles))))
         :z-bottom (the carrier-top) :z-top (+ (the face-width) 3.5)
         :radius (the pin-radius)
         :display-controls (list :color '(0.72 0.24 0.20) :shininess 0.60
                                 :specular-color '(0.90 0.65 0.60)))
   (shaft :type 'z-cylinder :x 0 :y 0
          :z-bottom (- (the carrier-bottom) (the shaft-length))
          :z-top (the carrier-bottom)
          :radius (* 1.25 (the sun-bore-radius))
          :display-controls (list :color '(0.72 0.24 0.20) :shininess 0.60
                                  :specular-color '(0.90 0.65 0.60)))))
