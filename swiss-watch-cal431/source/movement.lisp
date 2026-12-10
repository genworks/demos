;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Cal. 431 movement contours, composite sub-assemblies, and top-level movement.

(in-package :swiss-watch-cal431)

;;; ---------------------------------------------------------------------------
;;; Plate, Bridge & Cock Contours (15 x 12 mm movement envelope)
;;; ---------------------------------------------------------------------------

(defun mainplate-contour ()
  "36-point smooth tonneau perimeter polygon for the 15 x 12 mm mainplate."
  (loop for i below 36
        for th = (* 2.0 pi (/ i 36.0))
        for ct = (cos th) for st = (sin th)
        collect (list (* 7.50 (signum ct) (expt (max 1.0e-9 (abs ct)) 0.88))
                      (* 6.00 (signum st) (expt (max 1.0e-9 (abs st)) 0.92)))))

(defun barrel-bridge-contour ()
  "Left-half barrel bridge polygon with S-curved third-wheel recess."
  (list (list -1.75 -5.42) (list -4.40 -4.92) (list -6.30 -3.25) (list -7.15 -0.80)
        (list -6.95  1.75) (list -5.85  3.80) (list -3.95  4.98) (list -1.85  5.15)
        (list -0.90  4.05) (list -1.10  2.45) (list -0.15  1.35) (list  0.42  0.35)
        (list -0.35 -0.55) (list  0.22 -1.95) (list -0.35 -3.25) (list -1.10 -4.35)))

(defun keyless-bridge-contour ()
  "Keyless works bridge finger polygon clear of the crown-wheel pocket."
  (list (list -3.15 3.65) (list -2.15 3.22) (list -0.82 3.72)
        (list -0.65 4.65) (list -2.05 4.95) (list -3.10 4.52)))

(defun train-bridge-contour ()
  "Lower-right angled going-train and pallet bridge polygon."
  (list (list -1.65 -5.45) (list 1.50 -5.25) (list 4.55 -4.15) (list 5.75 -2.60)
        (list  4.45 -1.30) (list 2.45 -1.90) (list 1.60 -2.40) (list 0.65 -3.20)
        (list -0.95 -3.80)))

(defun balance-cock-contour (bal-cx bal-cy)
  "Balance cock polygon: circular jewel boss around (BAL-CX, BAL-CY) and swept foot."
  (append
   (loop for i from 0 to 16
         for th = (+ (* 0.14 pi) (* 1.46 pi (/ i 16.0)))
         collect (list (+ bal-cx (* 1.12 (cos th)))
                       (+ bal-cy (* 1.12 (sin th)))))
   (list (list 4.05  0.15) (list 4.85 -1.45) (list 6.05 -2.00)
         (list 6.40 -0.45) (list 5.55  0.75) (list 4.55  1.42))))

(defun cap-jewel-plate-contour ()
  "18-point rotated elliptical cap-jewel clamp plate centered on the train bridge."
  (loop for i below 18
        for ang = (* 2.0 pi (/ i 18.0))
        for lx = (* 0.42 (cos ang))
        for ly = (* 0.90 (sin ang))
        for ca = (cos -0.58) for sa = (sin -0.58)
        collect (list (+ 3.35 (- (* lx ca) (* ly sa)))
                      (+ -2.55 (+ (* lx sa) (* ly ca))))))

(defparameter *jewel-locations*
  '((-0.25  0.35 2.04 2.22 0.34)
    (-0.35 -1.90 2.04 2.22 0.36)
    ( 1.55 -2.75 2.02 2.20 0.32)
    ( 3.62 -2.13 2.24 2.40 0.25))
  "Train and escapement synthetic ruby jewel specs (cx cy z0 z1 radius).")

(defparameter *fixed-screw-specs*
  '((-2.35  3.92 2.34 2.52 0.36 75.0)
    (-1.15  4.42 2.34 2.52 0.32 12.0)
    (-5.85  1.80 2.04 2.24 0.38 42.0)
    (-3.15 -4.65 2.04 2.24 0.42 15.0)
    (-0.95 -4.45 2.02 2.22 0.42 105.0)
    ( 3.10 -2.93 2.22 2.40 0.28 64.0)
    ( 4.85 -2.25 2.02 2.22 0.36 128.0)
    ( 5.55 -1.05 2.32 2.52 0.40 35.0))
  "Bridge and balance cock movement screw specs (cx cy z0 z1 radius slot-deg).")

;;; ---------------------------------------------------------------------------
;;; Sub-Assemblies Using Navarupa:tube & Parametric Parts
;;; ---------------------------------------------------------------------------

(define-object balance-cock-assembly (base-object)
  :input-slots ((bal-cx 3.10) (bal-cy 1.48) (scale 1.0) (z-offset 0.0) (dc '(:color (0.75 0.74 0.72))))
  :computed-slots ((display-controls (the dc)))
  :objects
  ((cock-body :type 'beveled-plate
              :polygon (balance-cock-contour (the bal-cx) (the bal-cy))
              :z0 1.98 :z1 2.42 :bevel 0.06
              :scale (the scale) :z-offset (the z-offset)
              :display-controls (the display-controls))
   (index-marks :type 'beveled-bar
                :sequence (:size 5)
                :x0 (+ (the bal-cx)
                       (* (if (= (the-child index) 2) 2.35 2.44)
                          (cos (* (+ -28.0 (* (- (the-child index) 2) 5.5)) (/ pi 180.0)))))
                :y0 (+ (the bal-cy)
                       (* (if (= (the-child index) 2) 2.35 2.44)
                          (sin (* (+ -28.0 (* (- (the-child index) 2) 5.5)) (/ pi 180.0)))))
                :x1 (+ (the bal-cx)
                       (* (if (= (the-child index) 2) 2.86 2.80)
                          (cos (* (+ -28.0 (* (- (the-child index) 2) 5.5)) (/ pi 180.0)))))
                :y1 (+ (the bal-cy)
                       (* (if (= (the-child index) 2) 2.86 2.80)
                          (sin (* (+ -28.0 (* (- (the-child index) 2) 5.5)) (/ pi 180.0)))))
                :z0 2.41 :z1 2.47 :width 0.07
                :scale (the scale) :z-offset (the z-offset)
                :display-controls (the display-controls))
   (plus-horiz :type 'beveled-bar :x0 5.25 :y0 0.62 :x1 5.55 :y1 0.62
               :z0 2.41 :z1 2.48 :width 0.06
               :scale (the scale) :z-offset (the z-offset) :display-controls (the display-controls))
   (plus-vert  :type 'beveled-bar :x0 5.40 :y0 0.47 :x1 5.40 :y1 0.77
               :z0 2.41 :z1 2.48 :width 0.06
               :scale (the scale) :z-offset (the z-offset) :display-controls (the display-controls))
   (minus-bar  :type 'beveled-bar :x0 4.92 :y0 -0.42 :x1 5.22 :y1 -0.42
               :z0 2.41 :z1 2.48 :width 0.06
               :scale (the scale) :z-offset (the z-offset) :display-controls (the display-controls))))

(define-object crown-wheel-assembly (base-object)
  :input-slots ((cx -4.80) (cy 2.75) (phase-deg 284.96) (scale 1.0) (z-offset 0.0)
                (dc '(:color (0.33 0.35 0.40))))
  :computed-slots ((display-controls (the dc)))
  :objects
  ((toothed-ring :type 'gear-wheel
                 :cx (the cx) :cy (the cy) :z0 2.15 :z1 2.48
                 :teeth 22 :r-root 0.98 :r-tip 1.28 :phase-deg (the phase-deg)
                 :scale (the scale) :z-offset (the z-offset)
                 :display-controls (the display-controls))
   (hub-ring :type 'navarupa:tube
             :outer-radius (* (the scale) 0.85)
             :inner-radius (* (the scale) 0.45)
             :height (* (the scale) 0.07)
             :segments 20
             :center (make-point (* (the scale) (the cx))
                                 (* (the scale) (the cy))
                                 (* (the scale) (+ 2.495 (the z-offset))))
             :display-controls (the display-controls))))

(define-object ratchet-wheel-assembly (base-object)
  :input-slots ((cx -3.55) (cy -0.35) (phase-deg 104.03) (scale 1.0) (z-offset 0.0)
                (dc '(:color (0.28 0.30 0.35))))
  :computed-slots ((display-controls (the dc)))
  :objects
  ((toothed-ring :type 'gear-wheel
                 :cx (the cx) :cy (the cy) :z0 2.15 :z1 2.48
                 :teeth 42 :r-root 2.04 :r-tip 2.34 :phase-deg (the phase-deg)
                 :scale (the scale) :z-offset (the z-offset)
                 :display-controls (the display-controls))
   (hub-ring :type 'navarupa:tube
             :outer-radius (* (the scale) 1.75)
             :inner-radius (* (the scale) 0.68)
             :height (* (the scale) 0.07)
             :segments 28
             :center (make-point (* (the scale) (the cx))
                                 (* (the scale) (the cy))
                                 (* (the scale) (+ 2.495 (the z-offset))))
             :display-controls (the display-controls))))

(define-object pallet-fork-assembly (base-object)
  :input-slots ((cx 2.55) (cy 0.25) (scale 1.0) (z-offset 0.0)
                (dc '(:color (0.82 0.84 0.88))))
  :computed-slots ((display-controls (the dc)))
  :objects
  ((lever-arm :type 'beveled-bar
              :x0 (the cx) :y0 (the cy)
              :x1 (+ (the cx) 0.52) :y1 (+ (the cy) 1.05)
              :z0 1.24 :z1 1.44 :width 0.20
              :scale (the scale) :z-offset (the z-offset)
              :display-controls (the display-controls))
   (pallet-yoke :type 'beveled-bar
                :x0 (- (the cx) 0.45) :y0 (- (the cy) 0.48)
                :x1 (+ (the cx) 0.45) :y1 (- (the cy) 0.48)
                :z0 1.24 :z1 1.44 :width 0.16
                :scale (the scale) :z-offset (the z-offset)
                :display-controls (the display-controls))
   (arbor-hub :type 'beveled-disk
              :cx (the cx) :cy (the cy) :z0 1.22 :z1 1.48 :radius 0.22 :segments 14
              :scale (the scale) :z-offset (the z-offset)
              :display-controls (the display-controls))))

(define-object balance-wheel-assembly (base-object)
  :input-slots ((cx 3.10) (cy 1.48) (scale 1.0) (z-offset 0.0)
                (dc '(:color (0.94 0.77 0.30))))
  :computed-slots ((display-controls (the dc)))
  :objects
  ((outer-rim :type 'navarupa:tube
              :outer-radius (* (the scale) 2.56)
              :inner-radius (* (the scale) 2.18)
              :height (* (the scale) 0.32)
              :segments 36
              :center (make-point (* (the scale) (the cx))
                                  (* (the scale) (the cy))
                                  (* (the scale) (+ 1.32 (the z-offset))))
              :display-controls (the display-controls))
   (center-hub :type 'beveled-disk
               :cx (the cx) :cy (the cy) :z0 1.08 :z1 1.60 :radius 0.42 :segments 16
               :scale (the scale) :z-offset (the z-offset)
               :display-controls (the display-controls))
   (spokes :type 'beveled-bar
           :sequence (:size 3)
           :x0 (+ (the cx) (* 0.425 (cos (+ 0.3 (* 2.0 pi (/ (the-child index) 3.0))))))
           :y0 (+ (the cy) (* 0.425 (sin (+ 0.3 (* 2.0 pi (/ (the-child index) 3.0))))))
           :x1 (+ (the cx) (* 2.175 (cos (+ 0.3 (* 2.0 pi (/ (the-child index) 3.0))))))
           :y1 (+ (the cy) (* 2.175 (sin (+ 0.3 (* 2.0 pi (/ (the-child index) 3.0))))))
           :z0 1.14 :z1 1.50 :width 0.21
           :scale (the scale) :z-offset (the z-offset)
           :display-controls (the display-controls))
   (poising-weights :type 'beveled-disk
                    :sequence (:size 12)
                    :cx (+ (the cx) (* 2.68 (cos (* 2.0 pi (/ (the-child index) 12.0)))))
                    :cy (+ (the cy) (* 2.68 (sin (* 2.0 pi (/ (the-child index) 12.0)))))
                    :z0 1.14 :z1 1.50 :radius 0.11 :segments 10
                    :scale (the scale) :z-offset (the z-offset)
                    :display-controls (the display-controls))))

(define-object shock-spring-assembly (base-object)
  :input-slots ((cx 3.10) (cy 1.48) (scale 1.0) (z-offset 0.0)
                (dc '(:color (0.93 0.75 0.28))))
  :computed-slots ((display-controls (the dc)))
  :objects
  ((collar :type 'navarupa:tube
           :outer-radius (* (the scale) 0.65)
           :inner-radius (* (the scale) 0.49)
           :height (* (the scale) 0.09)
           :segments 20
           :center (make-point (* (the scale) (the cx))
                               (* (the scale) (the cy))
                               (* (the scale) (+ 2.565 (the z-offset))))
           :display-controls (the display-controls))
   (lyre-arm-a :type 'beveled-bar
               :x0 (- (the cx) 0.56) :y0 (+ (the cy) 0.18)
               :x1 (- (the cx) 0.88) :y1 (+ (the cy) 0.62)
               :z0 2.52 :z1 2.61 :width 0.14
               :scale (the scale) :z-offset (the z-offset)
               :display-controls (the display-controls))
   (lyre-arm-b :type 'beveled-bar
               :x0 (- (the cx) 0.14) :y0 (+ (the cy) 0.56)
               :x1 (- (the cx) 0.42) :y1 (+ (the cy) 0.90)
               :z0 2.52 :z1 2.61 :width 0.14
               :scale (the scale) :z-offset (the z-offset)
               :display-controls (the display-controls))))

(define-object regulator-assembly (base-object)
  :input-slots ((cx 3.10) (cy 1.48) (angle-deg -28.0) (scale 1.0) (z-offset 0.0)
                (dc '(:color (0.15 0.22 0.38))))
  :computed-slots ((angle-rad (* (the angle-deg) (/ pi 180.0)))
                   (display-controls (the dc)))
  :objects
  ((collar :type 'navarupa:tube
           :outer-radius (* (the scale) 0.86)
           :inner-radius (* (the scale) 0.66)
           :height (* (the scale) 0.09)
           :segments 24
           :center (make-point (* (the scale) (the cx))
                               (* (the scale) (the cy))
                               (* (the scale) (+ 2.475 (the z-offset))))
           :display-controls (the display-controls))
   (pointer :type 'beveled-bar
            :x0 (+ (the cx) (* 0.80 (cos (the angle-rad))))
            :y0 (+ (the cy) (* 0.80 (sin (the angle-rad))))
            :x1 (+ (the cx) (* 2.75 (cos (the angle-rad))))
            :y1 (+ (the cy) (* 2.75 (sin (the angle-rad))))
            :z0 2.43 :z1 2.52 :width 0.14
            :scale (the scale) :z-offset (the z-offset)
            :display-controls (the display-controls))
   (tail :type 'beveled-bar
         :x0 (- (the cx) (* 0.80 (cos (the angle-rad))))
         :y0 (- (the cy) (* 0.80 (sin (the angle-rad))))
         :x1 (- (the cx) (* 1.14 (cos (the angle-rad))))
         :y1 (- (the cy) (* 1.14 (sin (the angle-rad))))
         :z0 2.43 :z1 2.52 :width 0.18
         :scale (the scale) :z-offset (the z-offset)
         :display-controls (the display-controls))))

(define-object ruby-jewels-group (base-object)
  :input-slots ((bal-cx 3.10) (bal-cy 1.48) (scale 1.0) (z-offset 0.0)
                (dc '(:color (0.68 0.02 0.16) :emissive-color (0.09 0.005 0.025))))
  :computed-slots ((specs (append *jewel-locations* (list (list (the bal-cx) (the bal-cy) 2.50 2.66 0.39))))
                   (display-controls (the dc)))
  :objects
  ((jewels :type 'beveled-disk
           :sequence (:size (length (the specs)))
           :cx (first (nth (the-child index) (the specs)))
           :cy (second (nth (the-child index) (the specs)))
           :z0 (third (nth (the-child index) (the specs)))
           :z1 (fourth (nth (the-child index) (the specs)))
           :radius (fifth (nth (the-child index) (the specs)))
           :segments 16
           :scale (the scale) :z-offset (the z-offset)
           :display-controls (the display-controls))))

(define-object jewel-chatons-group (base-object)
  :input-slots ((bal-cx 3.10) (bal-cy 1.48) (scale 1.0) (z-offset 0.0)
                (dc '(:color (0.90 0.74 0.30))))
  :computed-slots ((specs (append *jewel-locations* (list (list (the bal-cx) (the bal-cy) 2.50 2.66 0.39))))
                   (display-controls (the dc)))
  :objects
  ((chatons :type 'navarupa:tube
            :sequence (:size (length (the specs)))
            :outer-radius (* (the scale) (* 1.36 (fifth (nth (the-child index) (the specs)))))
            :inner-radius (* (the scale) (* 0.96 (fifth (nth (the-child index) (the specs)))))
            :height (* (the scale) (- (fourth (nth (the-child index) (the specs)))
                                      (third (nth (the-child index) (the specs)))))
            :segments 16
            :center (let ((sp (nth (the-child index) (the specs))))
                      (make-point (* (the scale) (first sp))
                                  (* (the scale) (second sp))
                                  (* (the scale) (+ (* 0.5 (+ (third sp) (fourth sp))) -0.04 (the z-offset)))))
            :display-controls (the display-controls))))

(define-object movement-screws-group (base-object)
  :input-slots ((crown-cx -4.80) (crown-cy 2.75) (ratchet-cx -3.55) (ratchet-cy -0.35)
                (scale 1.0) (z-offset 0.0) (dc '(:color (0.88 0.90 0.94))))
  :computed-slots ((specs (append (list (list (the ratchet-cx) (the ratchet-cy) 2.38 2.60 0.56 86.0)
                                        (list (the crown-cx) (the crown-cy) 2.38 2.58 0.42 92.0))
                                  *fixed-screw-specs*))
                   (display-controls (the dc)))
  :objects
  ((screws :type 'slotted-screw
           :sequence (:size (length (the specs)))
           :cx (first (nth (the-child index) (the specs)))
           :cy (second (nth (the-child index) (the specs)))
           :z0 (third (nth (the-child index) (the specs)))
           :z1 (fourth (nth (the-child index) (the specs)))
           :radius (fifth (nth (the-child index) (the specs)))
           :slot-deg (sixth (nth (the-child index) (the specs)))
           :scale (the scale) :z-offset (the z-offset)
           :display-controls (the display-controls))))

;;; ---------------------------------------------------------------------------
;;; Top-Level Parametric Watch Movement
;;; ---------------------------------------------------------------------------

(define-object swiss-watch-cal431 (base-object)
  :documentation (:description "Parametric 15 x 12 mm manual-wind miniature mechanical watch movement (Cal. 431 architecture) built from 20 named sub-assemblies and closed mesh-solid parts.")
  :input-slots
  (("Balance frequency in vibrations/hour (19800 = 2.75 Hz)" beat-rate-vph 19800)
   ("Balance wheel oscillation amplitude in degrees" balance-amplitude-deg 205.0)
   ("Regulator index trim (-5 slow to +5 fast)" regulator-trim 0.0)
   ("Vertical bridge inspection lift in mm" bridge-lift-mm 0.0)
   ("Crown winding speed in rpm (0 to park)" winding-speed-rpm 6.0)
   ("Overall movement scale factor (1.0 = 15 x 12 mm)" movement-scale 1.0))

  :computed-slots
  ((sc (max 0.25 (float (the movement-scale) 1.0)))
   (lift (max 0.0 (float (the bridge-lift-mm) 1.0)))
   (trim (max -5.0 (min 5.0 (float (the regulator-trim) 1.0))))
   (beat-hz (compute-beat-hz (the beat-rate-vph) (the trim)))
   (amp-deg (max 15.0 (min 300.0 (float (the balance-amplitude-deg) 1.0))))
   (crown-hz (compute-crown-hz (the winding-speed-rpm)))
   (ratchet-hz (compute-ratchet-hz (the crown-hz)))
   (reg-angle-deg (compute-regulator-angle-deg (the trim)))
   (bal-cx 3.10)
   (bal-cy 1.48)
   (ratchet-cx -3.55)
   (ratchet-cy -0.35)
   (crown-cx (+ (the ratchet-cx) (* 3.352 (cos 1.95477))))
   (crown-cy (+ (the ratchet-cy) (* 3.352 (sin 1.95477))))
   (third-cx 1.25)
   (third-cy -0.15)
   (esc-cx 2.55)
   (esc-cy -1.35)
   (pallet-cx 2.55)
   (pallet-cy 0.25)
   (crown-phase-deg (- 292.0 (* 0.43 (/ 360.0 22.0))))
   (ratchet-phase-deg (- 112.0 (* 0.93 (/ 360.0 42.0))))
   (display-controls (list :skybox '(:preset :horology-bench) :color '(0.68 0.67 0.64))))

  :objects
  ((mainplate
    :type 'beveled-plate
    :polygon (mainplate-contour) :z0 0.0 :z1 1.05 :bevel 0.09
    :scale (the sc)
    :display-controls (list :color '(0.37 0.39 0.44)))

   (rim-wall
    :type 'contour-wall
    :polygon (mainplate-contour) :wall-thickness 0.62 :z0 1.04 :z1 1.34
    :scale (the sc)
    :display-controls (list :color '(0.61 0.61 0.60)))

   (barrel-bridge
    :type 'beveled-plate
    :polygon (barrel-bridge-contour) :z0 1.34 :z1 2.14 :bevel 0.07
    :scale (the sc) :z-offset (* 0.80 (the lift))
    :display-controls (list :color '(0.73 0.72 0.70)))

   (keyless-bridge
    :type 'beveled-plate
    :polygon (keyless-bridge-contour) :z0 2.14 :z1 2.42 :bevel 0.05
    :scale (the sc) :z-offset (* 1.15 (the lift))
    :display-controls (list :color '(0.76 0.75 0.73)))

   (train-bridge
    :type 'beveled-plate
    :polygon (train-bridge-contour) :z0 1.34 :z1 2.12 :bevel 0.07
    :scale (the sc) :z-offset (* 0.80 (the lift))
    :display-controls (list :color '(0.70 0.69 0.67)))

   (balance-cock
    :type 'balance-cock-assembly
    :bal-cx (the bal-cx) :bal-cy (the bal-cy)
    :scale (the sc) :z-offset (* 1.35 (the lift))
    :dc (list :color '(0.75 0.74 0.72)))

   (winding-stem-crown
    :type 'fluted-crown
    :base-x -3.45 :base-y 5.20 :base-z 1.58 :dir-x -0.34 :dir-y 0.94
    :length 1.40 :radius 1.54 :flutes 24
    :scale (the sc)
    :display-controls (list :color '(0.84 0.83 0.81)
                            :kinematics (spin-kinematics
                                         (scaled-point-list -3.45 5.20 1.58 (the sc))
                                         '(-0.34017 0.94036 0.0)
                                         (* 3.0 (the crown-hz)))))

   (crown-wheel
    :type 'crown-wheel-assembly
    :cx (the crown-cx) :cy (the crown-cy) :phase-deg (the crown-phase-deg)
    :scale (the sc) :z-offset (* 1.15 (the lift))
    :dc (list :color '(0.33 0.35 0.40)
              :kinematics (spin-kinematics
                           (scaled-point-list (the crown-cx) (the crown-cy) 2.32 (the sc) (* 1.15 (the lift)))
                           '(0.0 0.0 1.0)
                           (the crown-hz))))

   (ratchet-wheel
    :type 'ratchet-wheel-assembly
    :cx (the ratchet-cx) :cy (the ratchet-cy) :phase-deg (the ratchet-phase-deg)
    :scale (the sc) :z-offset (* 1.15 (the lift))
    :dc (list :color '(0.28 0.30 0.35)
              :kinematics (spin-kinematics
                           (scaled-point-list (the ratchet-cx) (the ratchet-cy) 2.32 (the sc) (* 1.15 (the lift)))
                           '(0.0 0.0 1.0)
                           (the ratchet-hz))))

   (third-wheel
    :type 'gear-wheel
    :cx (the third-cx) :cy (the third-cy) :z0 1.14 :z1 1.42
    :teeth 48 :r-root 2.02 :r-tip 2.24 :r-hub 0.58 :spokes 5 :r-rim 1.78
    :scale (the sc)
    :display-controls (list :color '(0.92 0.74 0.27)
                            :kinematics (tick-kinematics
                                         (scaled-point-list (the third-cx) (the third-cy) 1.28 (the sc))
                                         '(0.0 0.0 1.0)
                                         (* 2.0 (the beat-hz))
                                         48.0 -0.5 0.40)))

   (escape-wheel
    :type 'gear-wheel
    :cx (the esc-cx) :cy (the esc-cy) :z0 1.12 :z1 1.38
    :teeth 15 :r-root 1.00 :r-tip 1.24 :r-hub 0.34 :spokes 4 :r-rim 0.86
    :scale (the sc)
    :display-controls (list :color '(0.89 0.70 0.24)
                            :kinematics (tick-kinematics
                                         (scaled-point-list (the esc-cx) (the esc-cy) 1.25 (the sc))
                                         '(0.0 0.0 1.0)
                                         (* 2.0 (the beat-hz))
                                         15.0 1.0 0.30)))

   (pallet-fork
    :type 'pallet-fork-assembly
    :cx (the pallet-cx) :cy (the pallet-cy)
    :scale (the sc)
    :dc (list :color '(0.82 0.84 0.88)
              :kinematics (oscillate-kinematics
                           (scaled-point-list (the pallet-cx) (the pallet-cy) 1.35 (the sc))
                           '(0.0 0.0 1.0)
                           (the beat-hz)
                           14.0 15.0)))

   (balance-wheel
    :type 'balance-wheel-assembly
    :cx (the bal-cx) :cy (the bal-cy)
    :scale (the sc)
    :dc (list :color '(0.94 0.77 0.30)
              :kinematics (oscillate-kinematics
                           (scaled-point-list (the bal-cx) (the bal-cy) 1.35 (the sc))
                           '(0.0 0.0 1.0)
                           (the beat-hz)
                           (the amp-deg))))

   (hairspring
    :type 'hairspring-coil
    :cx (the bal-cx) :cy (the bal-cy) :z0 1.62 :z1 1.82
    :r0 0.42 :r1 1.82 :turns 4.5 :thickness 0.08 :samples 96
    :scale (the sc) :z-offset (* 0.45 (the lift))
    :display-controls (list :color '(0.16 0.36 0.78)
                            :emissive-color '(0.02 0.05 0.14)
                            :kinematics (oscillate-kinematics
                                         (scaled-point-list (the bal-cx) (the bal-cy) 1.74 (the sc) (* 0.45 (the lift)))
                                         '(0.0 0.0 1.0)
                                         (the beat-hz)
                                         (* 0.45 (the amp-deg)))))

   (shock-spring
    :type 'shock-spring-assembly
    :cx (the bal-cx) :cy (the bal-cy)
    :scale (the sc) :z-offset (* 1.35 (the lift))
    :dc (list :color '(0.93 0.75 0.28)))

   (regulator-pointer
    :type 'regulator-assembly
    :cx (the bal-cx) :cy (the bal-cy) :angle-deg (the reg-angle-deg)
    :scale (the sc) :z-offset (* 1.35 (the lift))
    :dc (list :color '(0.15 0.22 0.38)))

   (cap-jewel-plate
    :type 'beveled-plate
    :polygon (cap-jewel-plate-contour) :z0 2.12 :z1 2.29 :bevel 0.04
    :scale (the sc) :z-offset (* 1.15 (the lift))
    :display-controls (list :color '(0.18 0.20 0.25)))

   (ruby-jewels
    :type 'ruby-jewels-group
    :bal-cx (the bal-cx) :bal-cy (the bal-cy)
    :scale (the sc) :z-offset (* 1.35 (the lift))
    :dc (list :color '(0.68 0.02 0.16) :emissive-color '(0.09 0.005 0.025)))

   (jewel-chatons
    :type 'jewel-chatons-group
    :bal-cx (the bal-cx) :bal-cy (the bal-cy)
    :scale (the sc) :z-offset (* 1.35 (the lift))
    :dc (list :color '(0.90 0.74 0.30)))

   (bridge-screws
    :type 'movement-screws-group
    :crown-cx (the crown-cx) :crown-cy (the crown-cy)
    :ratchet-cx (the ratchet-cx) :ratchet-cy (the ratchet-cy)
    :scale (the sc) :z-offset (* 1.40 (the lift))
    :dc (list :color '(0.88 0.90 0.94)))))
