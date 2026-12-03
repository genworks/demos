;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;;
;;;; Parametric Axial Gas Turbine Blisk & Nose Spinner
;;;; 14 radially arrayed NACA 4-digit airfoil blades lofted with nonlinear
;;;; aerodynamic twist, chord taper, and sweep, paired with a parabolic
;;;; ogive spinner, bolted hub flange, and stator shroud ring.

(gdl:define-package :genworks.gallery.turbine-rotor
  (:use :gdl :surf)
  (:export #:turbine-rotor))

(in-package :genworks.gallery.turbine-rotor)

(defun naca4-local-points (m p tt chord &key (n 12))
  "Closed 2D NACA 4-digit airfoil section in local YZ plane at blade origin."
  (let ((upper '())
        (lower '()))
    (loop for i from 0 to n do
      (let* ((beta (* pi (/ (float i 1d0) n)))
             (xc (* 0.5d0 (- 1.0d0 (cos beta))))
             (yt (* 5.0d0 tt
                    (+ (* 0.2969d0 (sqrt (max 0d0 xc)))
                       (* -0.1260d0 xc)
                       (* -0.3516d0 (expt xc 2))
                       (* 0.2843d0 (expt xc 3))
                       (* -0.1036d0 (expt xc 4)))))
             (yc (cond ((or (zerop m) (zerop p)) 0d0)
                       ((< xc p)
                        (* (/ m (* p p)) (- (* 2.0d0 p xc) (* xc xc))))
                       (t
                        (* (/ m (expt (- 1.0d0 p) 2))
                           (+ (- 1.0d0 (* 2.0d0 p)) (* 2.0d0 p xc) (- (* xc xc)))))))
             (dyc (cond ((or (zerop m) (zerop p)) 0d0)
                        ((< xc p)
                         (* (/ (* 2.0d0 m) (* p p)) (- p xc)))
                        (t
                         (* (/ (* 2.0d0 m) (expt (- 1.0d0 p) 2)) (- p xc)))))
             (ang (atan dyc)))
        (flet ((to-yz (u v)
                 (make-point 0.0d0 (* (- u 0.35d0) chord) (* v chord))))
          (push (to-yz (- xc (* yt (sin ang))) (+ yc (* yt (cos ang)))) upper)
          (push (to-yz (+ xc (* yt (sin ang))) (- yc (* yt (cos ang)))) lower))))
    (let ((pts (append (nreverse upper) (cdr lower))))
      (append pts (list (first pts))))))

(define-object turbine-blade (base-object)
  :input-slots (hub-radius tip-radius root-chord tip-chord
                root-twist-deg tip-twist-deg
                (color '(0.76 0.82 0.89)) (specular '(0.98 0.99 1.0)) (shininess 0.88))
  :computed-slots
  ((stations '(0.0d0 0.22d0 0.48d0 0.74d0 1.0d0))
   (span (- (the tip-radius) (the hub-radius))))
  :objects
  ((airfoil-surface :type 'lofted-surface
                    :curves (list-elements (the section-curves))
                    :display-controls (list :color (the color)
                                            :specular-color (the specular)
                                            :shininess (the shininess))))
  :hidden-objects
  ((section-curves :type 'b-spline-curve :local? t :sequence (:size 5) :degree 2
                   :center (let* ((s (nth (the-child index) (the stations)))
                                  (r (+ (* 0.96 (the hub-radius)) (* s (+ (* 0.04 (the hub-radius)) (the span)))))
                                  (sweep (* 14.0d0 (sin (* pi (- s 0.25d0))))))
                             (translate (the center) :right r :top sweep))
                   :orientation (let* ((s (nth (the-child index) (the stations)))
                                       (tw (+ (the root-twist-deg)
                                              (* (- (the tip-twist-deg) (the root-twist-deg))
                                                 (expt s 0.85d0)))))
                                  (alignment :right (the (:face-normal-vector :right))
                                             :rear (rotate-vector-d (the (:face-normal-vector :rear))
                                                                    tw
                                                                    (the (:face-normal-vector :right)))))
                   :control-points
                   (let* ((s (nth (the-child index) (the stations)))
                          ;; Camber morphs smoothly: NACA 4418 root -> 2412 mid -> 0009 tip
                          (m (* 0.042d0 (- 1.0d0 s)))
                          (p 0.40d0)
                          (tt (+ (* 0.18d0 (- 1.0d0 s)) (* 0.085d0 s)))
                          (chord (+ (* (the root-chord) (- 1.0d0 (* 0.35d0 s)))
                                    (* (the tip-chord) (* 0.35d0 s))
                                    (* 10.0d0 (sin (* pi s))))))
                     (naca4-local-points m p tt chord)))))

(define-object turbine-rotor (base-object)
  :input-slots
  (("Number of twisted NACA rotor blades" blade-count 14)
   ("Outer blade tip diameter, mm" outer-diameter 480.0)
   ("Hub-to-tip radius ratio" hub-ratio 0.34)
   ("Blade chord at hub root, mm" root-chord 76.0)
   ("Blade chord at swept tip, mm" tip-chord 58.0)
   ("Aerodynamic twist at hub root, deg" root-twist-deg 58.0)
   ("Aerodynamic twist at blade tip, deg" tip-twist-deg 14.0)
   ("Design shaft rotational speed, rpm" design-rpm 9500))

  :computed-slots
  ((tip-radius (/ (the outer-diameter) 2.0))
   (hub-radius (* (the tip-radius) (the hub-ratio)))
   (hub-length 96.0)
   (spinner-length 118.0)
   (tip-speed-ms (* (/ (the tip-radius) 1000.0) (* 2.0 pi (/ (the design-rpm) 60.0))))
   (annulus-area-cm2 (* pi (- (expt (/ (the tip-radius) 10.0) 2)
                              (expt (/ (the hub-radius) 10.0) 2))))
   (blade-solidity (/ (* (the blade-count) (* 0.5 (+ (the root-chord) (the tip-chord))))
                      (* pi (+ (the hub-radius) (the tip-radius)))))
   (spinner-stations '(0.0d0 0.18d0 0.38d0 0.60d0 0.80d0 0.94d0 1.0d0)))

  :objects
  ((blades :type 'turbine-blade :sequence (:size (the blade-count))
           :center (the center)
           :orientation (alignment :right (rotate-vector-d (the (:face-normal-vector :right))
                                                           (* (the-child index) (/ 360.0 (the blade-count)))
                                                           (the (:face-normal-vector :top)))
                                   :top (the (:face-normal-vector :top)))
           :pass-down (hub-radius tip-radius root-chord tip-chord root-twist-deg tip-twist-deg))
   (hub-drum :type 'cylinder-solid
             :center (translate (the center) :down 10.0)
             :orientation (alignment :rear (the (:face-normal-vector :top)))
             :length (the hub-length) :radius (the hub-radius)
             :inner-radius (* 0.42 (the hub-radius))
             :display-controls (list :color '(0.32 0.38 0.46) :shininess 0.80
                                     :specular-color '(0.85 0.90 0.96)))
   (hub-collar :type 'cylinder-solid
               :center (translate (the center) :top 36.0)
               :orientation (alignment :rear (the (:face-normal-vector :top)))
               :length 14.0 :radius (* 1.04 (the hub-radius))
               :inner-radius (* 0.88 (the hub-radius))
               :display-controls (list :color '(0.86 0.68 0.24) :shininess 0.85
                                       :specular-color '(1.0 0.92 0.68)))
   (spinner-cone :type 'revolved-surface
                 :curve (the spinner-profile)
                 :axis-point (translate (the center) :top 38.0)
                 :axis-vector (the (:face-normal-vector :top))
                 :display-controls (list :color '(0.20 0.27 0.36) :shininess 0.86
                                         :specular-color '(0.88 0.92 0.98)))
   (spinner-tip :type 'sphere
                :center (translate (the center) :top (+ 38.0 (the spinner-length)))
                :radius 9.5
                :display-controls (list :color '(0.90 0.72 0.26) :shininess 0.90
                                        :specular-color '(1.0 0.94 0.70)))
   (hub-bolts :type 'cylinder :sequence (:size 12)
              :center (let ((dir (rotate-vector-d (the (:face-normal-vector :right))
                                                  (* (the-child index) (/ 360.0 12))
                                                  (the (:face-normal-vector :top)))))
                        (translate-along-vector (translate (the center) :top 42.0)
                                                dir (* 0.76 (the hub-radius))))
              :orientation (alignment :rear (the (:face-normal-vector :top)))
              :length 12.0 :radius 4.5
              :display-controls (list :color '(0.90 0.72 0.26) :shininess 0.88
                                      :specular-color '(1.0 0.94 0.70)))
   (aft-shaft :type 'cylinder-solid
              :center (translate (the center) :down 86.0)
              :orientation (alignment :rear (the (:face-normal-vector :top)))
              :length 80.0 :radius (* 0.44 (the hub-radius))
              :display-controls (list :color '(0.58 0.64 0.70) :shininess 0.86
                                      :specular-color '(0.95 0.97 1.0)))
   ;; Sculpted aft stator diffuser ring framing the twisted rotor
   (stator-ring :type 'cylinder-solid
                :center (translate (the center) :down 54.0)
                :orientation (alignment :rear (the (:face-normal-vector :top)))
                :length 36.0
                :radius (+ (the tip-radius) 22.0)
                :inner-radius (+ (the tip-radius) 4.0)
                :display-controls (list :color '(0.24 0.36 0.50) :shininess 0.76
                                        :specular-color '(0.76 0.88 0.98)))
   (stator-flange :type 'cylinder-solid
                  :center (translate (the center) :down 68.0)
                  :orientation (alignment :rear (the (:face-normal-vector :top)))
                  :length 10.0
                  :radius (+ (the tip-radius) 36.0)
                  :inner-radius (+ (the tip-radius) 14.0)
                  :display-controls (list :color '(0.36 0.46 0.58) :shininess 0.78
                                          :specular-color '(0.85 0.92 1.0)))
   (stator-vanes :type 'box :sequence (:size 18)
                 :center (let ((dir (rotate-vector-d (the (:face-normal-vector :right))
                                                     (* (the-child index) (/ 360.0 18))
                                                     (the (:face-normal-vector :top))))
                               (rm (* 0.5 (+ (the hub-radius) (the tip-radius)))))
                           (translate-along-vector (translate (the center) :down 54.0) dir rm))
                 ;; Vane stagger: each vane's face normal leans 0.35 tangential
                 ;; to 0.94 axial.
                 :orientation (let* ((z-vec (the (:face-normal-vector :top)))
                                     (radial (rotate-vector-d (the (:face-normal-vector :right))
                                                              (* (the-child index) (/ 360.0 18))
                                                              z-vec))
                                     (tang (cross-vectors z-vec radial)))
                                (alignment :right radial
                                           :top (add-vectors (scalar*vector 0.94 z-vec)
                                                             (scalar*vector 0.35 tang))))
                 :width (- (the tip-radius) (the hub-radius) -8.0)
                 :length 26.0 :height 4.5
                 :display-controls (list :color '(0.48 0.56 0.65) :shininess 0.78
                                         :specular-color '(0.88 0.92 0.98))))

  :hidden-objects
  (;; Control points are local to the rotor (radius along x, height along
   ;; z); :local? t maps them through the rotor's center and orientation,
   ;; as the blade section curves do.
   (spinner-profile :type 'b-spline-curve :degree 2 :local? t
                    :control-points
                    (loop for u in (the spinner-stations)
                          for z = (+ 38.0 (* u (the spinner-length)))
                          for r = (max 3.0 (* (the hub-radius)
                                              (expt (max 0.001d0 (- 1.0d0 (expt u 1.55d0))) 0.58d0)))
                          collect (make-point r 0 z)))))
