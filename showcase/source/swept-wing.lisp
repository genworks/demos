;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;;
;;;; Parametric Swept Transonic Wing with Blended Winglet & Turbofan
;;;; Multi-station NACA lofted wing with quarter-chord sweep, dihedral,
;;;; washout twist, upward blended winglet, translucent aerodynamic skin
;;;; revealing internal spars and ribs, and under-wing turbofan nacelle.

(gdl:define-package :genworks.gallery.swept-wing
  (:use :gdl :surf)
  (:export #:swept-wing))

(in-package :genworks.gallery.swept-wing)

(defun wing-naca-points (m p tt chord x-le y-pos z-pos twist-deg cant-deg &key (n 13))
  "Closed 3D NACA airfoil section positioned at (X-LE, Y-POS, Z-POS),
rotated by washout TWIST-DEG and winglet dihedral CANT-DEG."
  (let* ((tw (* twist-deg (/ pi 180.0d0)))
         (ctw (cos tw)) (stw (sin tw))
         (ca (* cant-deg (/ pi 180.0d0)))
         (cca (cos ca)) (sca (sin ca))
         (upper '()) (lower '()))
    (loop for i from 0 to n do
      (let* ((beta (* pi (/ (float i 1d0) n)))
             (xc (* 0.5d0 (- 1.0d0 (cos beta))))
             (yt (* 5.0d0 tt
                    (+ (* 0.2969d0 (sqrt (max 0d0 xc)))
                       (* -0.1260d0 xc) (* -0.3516d0 (expt xc 2))
                       (* 0.2843d0 (expt xc 3)) (* -0.1036d0 (expt xc 4)))))
             (yc (cond ((or (zerop m) (zerop p)) 0d0)
                       ((< xc p) (* (/ m (* p p)) (- (* 2.0d0 p xc) (* xc xc))))
                       (t (* (/ m (expt (- 1.0d0 p) 2))
                             (+ (- 1.0d0 (* 2.0d0 p)) (* 2.0d0 p xc) (- (* xc xc)))))))
             (dyc (cond ((or (zerop m) (zerop p)) 0d0)
                        ((< xc p) (* (/ (* 2.0d0 m) (* p p)) (- p xc)))
                        (t (* (/ (* 2.0d0 m) (expt (- 1.0d0 p) 2)) (- p xc)))))
             (ang (atan dyc)))
        (flet ((to-3d (u v)
                 (let* ((dx (* (- u 0.25d0) chord))
                        (dz (* v chord))
                        ;; Twist around quarter-chord
                        (xr (+ (* dx ctw) (* dz stw)))
                        (zr (+ (* (- dx) stw) (* dz ctw)))
                        ;; Cant angle rotates local Z into Y-Z plane for blended winglet
                        (yw (- y-pos (* zr sca)))
                        (zw (+ z-pos (* zr cca))))
                   (make-point (+ x-le (* 0.25d0 chord) xr) yw zw))))
          (push (to-3d (- xc (* yt (sin ang))) (+ yc (* yt (cos ang)))) upper)
          (push (to-3d (+ xc (* yt (sin ang))) (- yc (* yt (cos ang)))) lower))))
    (let ((pts (append (nreverse upper) (cdr lower))))
      (append pts (list (first pts))))))

(defun nacelle-ring-points (cx cy cz rx rz &key (n 32))
  "Closed elliptical/circular ring in the YZ plane at axial station CX."
  (loop for i from 0 to n
        for a = (* 2.0d0 pi (/ (float i 1d0) n))
        collect (make-point cx (+ cy (* rx (cos a))) (+ cz (* rz (sin a))))))

(define-object swept-wing (base-object)
  :input-slots
  (("Wing semi-span to winglet knee, m" semi-span 17.5)
   ("Root chord at fuselage junction, m" root-chord 5.4)
   ("Tip chord at winglet base, m" tip-chord 1.35)
   ("Quarter-chord sweep angle, deg" sweep-deg 28.0)
   ("Wing dihedral angle, deg" dihedral-deg 5.5)
   ("Aerodynamic washout twist at tip, deg" washout-deg -3.8)
   ("Blended winglet vertical height, m" winglet-height 2.4)
   ("Number of internal structural ribs" rib-count 14)
   ("Under-wing turbofan span fraction" engine-eta 0.34))

  :computed-slots
  ((sweep-rad (* (the sweep-deg) (/ pi 180.0d0)))
   (dihedral-rad (* (the dihedral-deg) (/ pi 180.0d0)))
   (taper-ratio (/ (the tip-chord) (the root-chord)))
   (wing-area-m2 (* 2.0 (* 0.5 (+ (the root-chord) (the tip-chord))) (the semi-span)))
   (aspect-ratio (/ (expt (* 2.0 (the semi-span)) 2) (the wing-area-m2)))
   ;; Main wing stations (eta 0..1) + 4 blended winglet transition stations
   (wing-specs
    (let ((b (the semi-span)) (cr (the root-chord)) (ct (the tip-chord))
          (tsw (tan (the sweep-rad))) (tdi (tan (the dihedral-rad)))
          (wo (the washout-deg)) (wh (the winglet-height)))
      (flet ((main-st (eta)
               (let* ((y (* eta b))
                      (c (if (< eta 0.30)
                             (+ cr (* (- (* 0.64 cr) cr) (/ eta 0.30)))
                             (+ (* 0.64 cr) (* (- ct (* 0.64 cr)) (/ (- eta 0.30) 0.70)))))
                      (x-qc (* y tsw))
                      (x-le (- x-qc (* 0.25 c)))
                      (z (* y tdi))
                      (tw (* wo eta))
                      (m (* 0.024 (- 1.0 (* 0.7 eta))))
                      (tt (+ (* 0.145 (- 1.0 eta)) (* 0.095 eta))))
                 (list m 0.40 tt c x-le y z tw 0.0))))
        (let* ((tip (main-st 1.0))
               (tx (fifth tip)) (ty (sixth tip)) (tz (seventh tip)) (tc (fourth tip)))
          (list (main-st 0.0)
                (main-st 0.15)
                (main-st 0.30)
                (main-st 0.55)
                (main-st 0.80)
                tip
                ;; Smoothly canted blended winglet transition
                (list 0.010 0.40 0.088 (* 0.84 tc) (+ tx 0.28) (+ ty 0.48) (+ tz (* 0.14 wh)) (- wo 0.4) 28.0)
                (list 0.008 0.40 0.082 (* 0.66 tc) (+ tx 0.72) (+ ty 0.86) (+ tz (* 0.44 wh)) (- wo 0.6) 60.0)
                (list 0.004 0.40 0.075 (* 0.46 tc) (+ tx 1.24) (+ ty 1.08) (+ tz (* 0.78 wh)) (- wo 0.8) 76.0)
                (list 0.000 0.40 0.068 (* 0.28 tc) (+ tx 1.62) (+ ty 1.20) (+ tz wh) (- wo 1.0) 80.0))))))
   ;; Engine center coordinates under wing at engine-eta
   (eng-y (* (the engine-eta) (the semi-span)))
   (eng-x (- (* (the eng-y) (tan (the sweep-rad))) 1.85))
   (eng-z (- (* (the eng-y) (tan (the dihedral-rad))) 1.15))
   (nacelle-profile
    '((-1.95 0.72 0.72) (-1.78 0.90 0.88) (-1.20 1.02 0.99)
      (-0.10 1.04 1.01) (1.05 0.96 0.94) (1.85 0.76 0.75)))
   (core-profile
    '((1.45 0.56 0.56) (2.10 0.48 0.48) (2.68 0.34 0.34))))

  :functions
  ((station-chord (eta)
     (let ((cr (the root-chord)) (ct (the tip-chord)))
       (if (< eta 0.30)
           (+ cr (* (- (* 0.64 cr) cr) (/ eta 0.30)))
           (+ (* 0.64 cr) (* (- ct (* 0.64 cr)) (/ (- eta 0.30) 0.70))))))
   (station-le-x (eta)
     (- (* eta (the semi-span) (tan (the sweep-rad)))
        (* 0.25 (the (station-chord eta)))))
   (station-z (eta)
     (* eta (the semi-span) (tan (the dihedral-rad)))))

  :objects
  (;; Sculpted aerodynamic translucent lofted wing + blended winglet skin
   (wing-skin :type 'lofted-surface
              :curves (list-elements (the wing-curves))
              :display-controls (list :color '(0.68 0.82 0.96)
                                      :specular-color '(0.98 0.99 1.0)
                                      :shininess 0.88 :transparency 0.46))
   ;; Internal structural front & rear wingbox spars (visible through skin)
   (front-spar :type 'box
               :center (let* ((p0 (make-point (+ (the (station-le-x 0.02)) (* 0.20 (the (station-chord 0.02))))
                                              (* 0.02 (the semi-span)) (the (station-z 0.02))))
                              (p1 (make-point (+ (the (station-le-x 0.96)) (* 0.22 (the (station-chord 0.96))))
                                              (* 0.96 (the semi-span)) (the (station-z 0.96)))))
                         (midpoint p0 p1))
               :orientation (let* ((p0 (make-point (+ (the (station-le-x 0.02)) (* 0.20 (the (station-chord 0.02))))
                                                   (* 0.02 (the semi-span)) (the (station-z 0.02))))
                                   (p1 (make-point (+ (the (station-le-x 0.96)) (* 0.22 (the (station-chord 0.96))))
                                                   (* 0.96 (the semi-span)) (the (station-z 0.96)))))
                              (alignment :right (subtract-vectors p1 p0)))
               :width (* 1.08 (the semi-span)) :length 0.14 :height 0.28
               :display-controls (list :color '(0.90 0.72 0.24) :shininess 0.82
                                       :specular-color '(1.0 0.94 0.70)))
   (rear-spar :type 'box
              :center (let* ((p0 (make-point (+ (the (station-le-x 0.02)) (* 0.64 (the (station-chord 0.02))))
                                             (* 0.02 (the semi-span)) (the (station-z 0.02))))
                             (p1 (make-point (+ (the (station-le-x 0.96)) (* 0.64 (the (station-chord 0.96))))
                                             (* 0.96 (the semi-span)) (the (station-z 0.96)))))
                        (midpoint p0 p1))
              :orientation (let* ((p0 (make-point (+ (the (station-le-x 0.02)) (* 0.64 (the (station-chord 0.02))))
                                                  (* 0.02 (the semi-span)) (the (station-z 0.02))))
                                  (p1 (make-point (+ (the (station-le-x 0.96)) (* 0.64 (the (station-chord 0.96))))
                                                  (* 0.96 (the semi-span)) (the (station-z 0.96)))))
                             (alignment :right (subtract-vectors p1 p0)))
              :width (* 1.02 (the semi-span)) :length 0.14 :height 0.22
              :display-controls (list :color '(0.90 0.72 0.24) :shininess 0.82
                                      :specular-color '(1.0 0.94 0.70)))
   ;; Internal structural wing ribs along span
   (ribs :type 'extruded-solid :sequence (:size (the rib-count))
         :profile (the (rib-curves (the-child index)))
         :axis-vector (make-vector 0 1 0)
         :distance 0.07
         :display-controls (list :color '(0.86 0.60 0.22) :shininess 0.75
                                 :specular-color '(1.0 0.88 0.65)))
   ;; Fuselage root barrel stub for structural context
   (fuselage-stub :type 'cylinder-solid
                  :center (make-point 0.6 -1.55 0.35)
                  :orientation (alignment :rear (make-vector 1 0 0))
                  :length 8.6 :radius 1.85
                  :display-controls (list :color '(0.84 0.88 0.93) :shininess 0.76
                                          :specular-color '(0.96 0.98 1.0)))
   (fuselage-belly :type 'box
                   :center (make-point 0.9 -0.15 -0.25)
                   :width 5.4 :length 1.4 :height 1.1
                   :display-controls (list :color '(0.36 0.44 0.56) :shininess 0.72))
   ;; Aerodynamic pylon slinging turbofan under the wingbox
   (pylon :type 'box
          :center (make-point (+ (the eng-x) 1.55) (the eng-y) (+ (the eng-z) 1.02))
          :orientation (alignment :rear (make-vector 1 0 0.14))
          :width 0.36 :length 2.85 :height 1.18
          :display-controls (list :color '(0.38 0.46 0.56) :shininess 0.76))
   ;; High-bypass turbofan nacelle (lofted exterior + metallic intake lip)
   (nacelle :type 'lofted-surface
            :curves (list-elements (the nacelle-curves))
            :display-controls (list :color '(0.88 0.92 0.96) :shininess 0.84
                                    :specular-color '(1.0 1.0 1.0)))
   (intake-lip :type 'torus
               :center (make-point (+ (the eng-x) -1.92) (the eng-y) (the eng-z))
               :major-radius 0.78 :radius 0.78 :minor-radius 0.085
               :orientation (alignment :top (make-vector 1 0 0))
               :display-controls (list :color '(0.80 0.84 0.90) :shininess 0.92
                                       :specular-color '(1.0 1.0 1.0)))
   (core-nozzle :type 'lofted-surface
                :curves (list-elements (the core-curves))
                :display-controls (list :color '(0.46 0.40 0.36) :shininess 0.82
                                        :specular-color '(0.88 0.80 0.74)))
   (exhaust-plug :type 'cone-solid
                 :center (make-point (+ (the eng-x) 2.95) (the eng-y) (the eng-z))
                 :orientation (alignment :rear (make-vector 1 0 0))
                 :length 0.95 :radius 0.24 :radius-1 0.02 :radius-2 0.24
                 :display-controls (list :color '(0.34 0.30 0.28) :shininess 0.80))
   (fan-spinner :type 'cone-solid
                :center (make-point (+ (the eng-x) -1.55) (the eng-y) (the eng-z))
                :orientation (alignment :rear (make-vector -1 0 0))
                :length 0.65 :radius 0.26 :radius-1 0.02 :radius-2 0.26
                :display-controls (list :color '(0.18 0.22 0.28) :shininess 0.82))
   (fan-blades :type 'box :sequence (:size 16)
               :center (let ((a (* (the-child index) (/ (* 2 pi) 16))))
                         (make-point (+ (the eng-x) -1.25)
                                     (+ (the eng-y) (* 0.48 (cos a)))
                                     (+ (the eng-z) (* 0.48 (sin a)))))
               :orientation (let ((a (* (the-child index) (/ (* 2 pi) 16))))
                              (alignment :right (make-vector 0 (cos a) (sin a))
                                         :top (make-vector 0.55 (- (* 0.83 (sin a))) (* 0.83 (cos a)))))
               :width 0.54 :length 0.22 :height 0.035
               :display-controls (list :color '(0.52 0.58 0.66) :shininess 0.88
                                       :specular-color '(0.95 0.98 1.0))))

  :hidden-objects
  ((wing-curves :type 'b-spline-curve :sequence (:size 10) :degree 2
                :control-points
                (destructuring-bind (m p tt c x-le y z tw cant)
                    (nth (the-child index) (the wing-specs))
                  (wing-naca-points m p tt c x-le y z tw cant)))
   (rib-curves :type 'b-spline-curve :sequence (:size (the rib-count)) :degree 1
               :control-points
               (let* ((eta (+ 0.05 (* (/ (float (the-child index) 1d0) (max 1 (1- (the rib-count)))) 0.90)))
                      (c (* 0.88 (the (station-chord eta))))
                      (x-le (+ (the (station-le-x eta)) (* 0.06 (the (station-chord eta)))))
                      (y (* eta (the semi-span)))
                      (z (the (station-z eta)))
                      (tw (* (the washout-deg) eta))
                      (tt (+ (* 0.12 (- 1.0 eta)) (* 0.08 eta))))
                 (wing-naca-points 0.018 0.40 tt c x-le y z tw 0.0 :n 9)))
   (nacelle-curves :type 'b-spline-curve :sequence (:size 6) :degree 2
                   :control-points
                   (destructuring-bind (dx ry rz) (nth (the-child index) (the nacelle-profile))
                     (nacelle-ring-points (+ (the eng-x) dx) (the eng-y) (the eng-z) ry rz)))
   (core-curves :type 'b-spline-curve :sequence (:size 3) :degree 2
                :control-points
                (destructuring-bind (dx ry rz) (nth (the-child index) (the core-profile))
                  (nacelle-ring-points (+ (the eng-x) dx) (the eng-y) (the eng-z) ry rz)))))
