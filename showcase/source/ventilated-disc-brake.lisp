;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;;
;;;; Parametric Ventilated Disc Brake & Floating Caliper
;;;; Solid-modeled 24-vane vented brake rotor with stud holes, hub,
;;;; bored hydraulic caliper housing, copper piston, and brake torque rules.

(gdl:define-package :genworks.gallery.disc-brake
  (:use :gdl :surf)
  (:export #:ventilated-disc-brake))

(in-package :genworks.gallery.disc-brake)

(defun pt (x y z) (make-point x y z))

(defun radial (deg)
  "Unit vector in the XZ plane, DEG measured from +Z (top) toward +X."
  (let ((a (* pi (/ deg 180))))
    (make-vector (sin a) 0 (cos a))))

(define-object ventilated-disc-brake (base-object)
  :input-slots
  (("Rotor outer diameter, mm" disc-diameter 310)
   ("Rotor total thickness, mm" disc-thickness 28)
   ("Friction ring radial width, mm" ring-width 56)
   ("Hydraulic piston diameter, mm" piston-diameter 57)
   ("Pad friction coefficient mu" mu 0.42)
   ("Pad friction surface area, cm^2" pad-area-cm2 52)
   ("Pad lining thickness, mm" lining-thickness 12)
   ("Running clearance per side, mm" clearance 0.3)
   ("Dynamic tire radius, mm" tire-radius 310)
   ("Hydraulic line pressure, bar" line-pressure-bar 60)
   ("Rotor rotation angle, deg" disc-angle-deg 12)
   ("Number of internal radial cooling vanes" vane-count 24))

  :computed-slots
  ((piston-area (* pi (expt (the piston-diameter) 2) 0.25))
   (clamping-force (* 0.1 (the line-pressure-bar) (the piston-area)))
   (effective-radius (* 0.5 (+ (the r-out) (the r-in))))
   (brake-factor (* 2 (the mu)))
   (brake-torque (/ (* (the brake-factor) (the clamping-force) (the effective-radius)) 1000))
   (braking-force (/ (the brake-torque) (/ (the tire-radius) 1000)))
   (pad-pressure (/ (the clamping-force) (* 100 (the pad-area-cm2))))
   (density 7850)
   (disc-volume (the disc-solid volume))
   (disc-mass (* (the disc-volume) 1e-9 (the density)))
   (r-out (/ (the disc-diameter) 2))
   (r-in (- (the r-out) (the ring-width)))
   (r-mean (the effective-radius))
   (half-t (/ (the disc-thickness) 2))
   (vane-gap (* 0.42 (the disc-thickness)))
   (ring-t (/ (- (the disc-thickness) (the vane-gap)) 2))
   (hat-r (- (the r-in) 3))
   (hat-top-y 45)
   (pcd-r 57.15)
   (pad-w (/ (* 100 (the pad-area-cm2)) (the ring-width)))
   (backing-t 6)
   (take-up-bar 2)
   (gap (* (the clearance) (max 0 (- 1 (/ (the line-pressure-bar) (the take-up-bar))))))
   (caliper-shift (- (the gap) (the clearance)))
   (pad-stack (+ (the half-t) (the gap) (the lining-thickness) (the backing-t)))
   (cal-w (max (+ (the pad-w) 10) (+ (the piston-diameter) 30)))
   (pin-x (+ (/ (the cal-w) 2) 22))
   (pin-z (+ (the r-mean) 15))
   (rest-stack (+ (the half-t) (the clearance) (the lining-thickness) (the backing-t)))
   (cal-z-lo (- (the r-mean) (/ (the ring-width) 2) 2))
   (cal-z-hi (+ (the r-out) 10))
   (housing-in (- (the rest-stack)))
   (housing-out (- (the housing-in) 46))
   (ring-center-y (+ (/ (the vane-gap) 2) (/ (the ring-t) 2)))
   (hat-wall-length (- (the hat-top-y) (/ (the vane-gap) 2)))
   (hat-wall-center-y (/ (+ (the hat-top-y) (/ (the vane-gap) 2)) 2))
   (housing-center (pt 0 (+ (- (the housing-in) 23) (the caliper-shift))
                       (/ (+ (the cal-z-hi) (the cal-z-lo)) 2))))

  :objects
  ((disc-solid :type 'subtracted-solid
               :brep (the disc-union)
               :other-brep (list-elements (the stud-holes))
               :display-controls (list :color '(0.62 0.67 0.72) :shininess 0.84
                                       :specular-color '(0.95 0.97 1.0)))
   (studs :type 'cylinder :sequence (:size 5) :radius 6 :length 40
          :center (translate-along-vector
                   (pt 0 (+ (the hat-top-y) 26) 0)
                   (radial (+ (the disc-angle-deg) 36 (* (the-child index) 72)))
                   (the pcd-r))
          :display-controls (list :color '(0.86 0.68 0.24) :shininess 0.80
                                  :specular-color '(0.98 0.90 0.65)))
   (hub-body :type 'cylinder :radius 34 :length 108 :center (pt 0 -22 0)
             :display-controls (list :color '(0.30 0.35 0.40) :shininess 0.65))
   (hub-flange :type 'cylinder :radius (- (the hat-r) 8) :length 12
               :center (pt 0 (- (the hat-top-y) 6) 0)
               :display-controls (list :color '(0.34 0.39 0.44) :shininess 0.70))
   (hub-nose :type 'cylinder :radius 30 :length 20
             :center (pt 0 (+ (the hat-top-y) 16) 0)
             :display-controls (list :color '(0.40 0.45 0.50) :shininess 0.75))
   (carrier-arms :type 'box :sequence (:size 2)
                 :width 20 :length 22
                 :height (- (+ (the pin-z) 12) (- (the cal-z-lo) 18))
                 :center (pt (* (if (zerop (the-child index)) -1 1) (the pin-x))
                             (- (+ (the rest-stack) 13))
                             (/ (+ (the pin-z) 12 (- (the cal-z-lo) 18)) 2))
                 :display-controls (list :color '(0.22 0.25 0.30) :shininess 0.55))
   (carrier-beam :type 'box :width (+ (* 2 (the pin-x)) 20) :length 22 :height 14
                 :center (pt 0 (- (+ (the rest-stack) 13)) (- (the cal-z-lo) 11))
                 :display-controls (list :color '(0.22 0.25 0.30) :shininess 0.55))
   (guide-pins :type 'cylinder :sequence (:size 2) :radius 6 :length 50
               :center (pt (* (if (zerop (the-child index)) -1 1) (the pin-x))
                           (- (+ (the rest-stack) 49))
                           (the pin-z))
               :display-controls (list :color '(0.84 0.88 0.92) :shininess 0.90))
   (pin-bosses :type 'cylinder :sequence (:size 2) :radius 11 :inner-radius 6 :length 26
               :center (pt (* (if (zerop (the-child index)) -1 1) (the pin-x))
                           (+ (- (+ (the rest-stack) 49)) (the caliper-shift))
                           (the pin-z))
               :display-controls (list :color '(0.78 0.16 0.14) :shininess 0.72
                                       :specular-color '(0.98 0.65 0.62)))
   (caliper-ears :type 'box :width (- (* 2 (the pin-x)) 22) :length 26 :height 16
                 :center (pt 0 (+ (- (+ (the rest-stack) 49)) (the caliper-shift))
                             (the pin-z))
                 :display-controls (list :color '(0.78 0.16 0.14) :shininess 0.72
                                         :specular-color '(0.98 0.65 0.62)))
   (housing-solid :type 'subtracted-solid
                  :brep (the housing-block)
                  :other-brep (the piston-bore)
                  :display-controls (list :color '(0.78 0.16 0.14) :shininess 0.72
                                          :specular-color '(0.98 0.65 0.62)))
   (bridge :type 'box :width (the cal-w)
           :length (+ 46 (* 2 (the rest-stack)) 14)
           :height 20
           :center (pt 0 (+ (/ (+ (+ (the rest-stack) 14) (the housing-out)) 2)
                            (the caliper-shift))
                       (+ (the cal-z-hi) 10))
           :display-controls (list :color '(0.78 0.16 0.14) :shininess 0.72
                                   :specular-color '(0.98 0.65 0.62)))
   (outboard-fingers :type 'box :width (the cal-w) :length 14
                     :height (- (the cal-z-hi) (the cal-z-lo))
                     :center (pt 0 (+ (the rest-stack) 7 (the caliper-shift))
                                 (/ (+ (the cal-z-hi) (the cal-z-lo)) 2))
                     :display-controls (list :color '(0.78 0.16 0.14) :shininess 0.72
                                             :specular-color '(0.98 0.65 0.62)))
   (piston :type 'cylinder :radius (/ (the piston-diameter) 2) :length 30
           :center (pt 0 (- (+ (the pad-stack) 15)) (the r-mean))
           :display-controls (list :color '(0.84 0.50 0.24) :shininess 0.85
                                   :specular-color '(0.98 0.82 0.64)))
   (inboard-lining :type 'box :width (the pad-w) :length (the lining-thickness)
                   :height (the ring-width)
                   :center (pt 0 (- (+ (the half-t) (the gap) (/ (the lining-thickness) 2)))
                               (the r-mean))
                   :display-controls (list :color '(0.85 0.68 0.28) :shininess 0.45))
   (inboard-backing :type 'box :width (+ (the pad-w) 8) :length (the backing-t)
                    :height (+ (the ring-width) 6)
                    :center (pt 0 (- (- (the pad-stack) (/ (the backing-t) 2))) (the r-mean))
                    :display-controls (list :color '(0.28 0.48 0.68) :shininess 0.70))
   (outboard-lining :type 'box :width (the pad-w) :length (the lining-thickness)
                    :height (the ring-width)
                    :center (pt 0 (+ (the half-t) (the gap) (/ (the lining-thickness) 2))
                                (the r-mean))
                    :display-controls (list :color '(0.85 0.68 0.28) :shininess 0.45))
   (outboard-backing :type 'box :width (+ (the pad-w) 8) :length (the backing-t)
                     :height (+ (the ring-width) 6)
                     :center (pt 0 (- (the pad-stack) (/ (the backing-t) 2)) (the r-mean))
                     :display-controls (list :color '(0.28 0.48 0.68) :shininess 0.70)))

  :hidden-objects
  ((ring-in-solid :type 'cylinder-solid
                  :radius (the r-out) :inner-radius (the r-in) :length (the ring-t)
                  :center (pt 0 (- (the ring-center-y)) 0))
   (ring-out-solid :type 'cylinder-solid
                   :radius (the r-out) :inner-radius (the r-in) :length (the ring-t)
                   :center (pt 0 (the ring-center-y) 0))
   (vane-solids :type 'box-solid :sequence (:size (the vane-count))
                :width (- (the ring-width) 4) :length (+ (the vane-gap) 1) :height 5
                :center (translate-along-vector
                         (pt 0 0 0)
                         (radial (+ (the disc-angle-deg) (* (the-child index) (/ 360.0 (the vane-count)))))
                         (the r-mean))
                :orientation (alignment :right (radial (+ (the disc-angle-deg) (* (the-child index) (/ 360.0 (the vane-count)))))
                                        :rear (make-vector 0 1 0)))
   (hat-neck-solid :type 'cylinder-solid
                   :radius (+ (the r-in) 2) :inner-radius (- (the hat-r) 6)
                   :length (- (the ring-t) 1)
                   :center (pt 0 (the ring-center-y) 0))
   (hat-wall-solid :type 'cylinder-solid
                   :radius (the hat-r) :inner-radius (- (the hat-r) 6)
                   :length (+ (the hat-wall-length) 3)
                   :center (pt 0 (+ (the hat-wall-center-y) 1.5) 0))
   (hat-face-solid :type 'cylinder-solid
                   :radius (the hat-r) :inner-radius 32 :length 6
                   :center (pt 0 (+ (the hat-top-y) 3) 0))
   (disc-union :type 'united-solid
               :brep (the ring-in-solid)
               :other-brep (append (list (the ring-out-solid)
                                         (the hat-neck-solid)
                                         (the hat-wall-solid)
                                         (the hat-face-solid))
                                   (list-elements (the vane-solids))))
   (stud-holes :type 'cylinder-solid :sequence (:size 5)
               :radius 7 :length 10
               :center (translate-along-vector
                        (pt 0 (+ (the hat-top-y) 3) 0)
                        (radial (+ (the disc-angle-deg) 36 (* (the-child index) 72)))
                        (the pcd-r)))
   (housing-block :type 'box-solid
                  :width (the cal-w) :length 46
                  :height (- (the cal-z-hi) (the cal-z-lo))
                  :center (the housing-center))
   (piston-bore :type 'cylinder-solid
                :radius (+ (/ (the piston-diameter) 2) 0.5) :length 35
                :center (pt 0 (+ (the housing-in) (the caliper-shift) -16.5) (the r-mean)))))
