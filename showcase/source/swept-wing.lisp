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

(defun naca-xz-points (m p tt chord &key (n 13))
  "Closed 2D NACA 4-digit airfoil points in local XZ plane around quarter-chord."
  (let ((upper '())
        (lower '()))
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
        (flet ((to-xz (u v)
                 (make-point (* (- u 0.25d0) chord) 0.0d0 (* v chord))))
          (push (to-xz (- xc (* yt (sin ang))) (+ yc (* yt (cos ang)))) upper)
          (push (to-xz (+ xc (* yt (sin ang))) (- yc (* yt (cos ang)))) lower))))
    (let ((pts (append (nreverse upper) (cdr lower))))
      (append pts (list (first pts))))))

(define-object wing-section (b-spline-curve)
  :input-slots (m (p 0.40d0) tt chord (n 13))
  :computed-slots
  ((local? t)
   (control-points (naca-xz-points (the m) (the p) (the tt) (the chord) :n (the n)))))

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
  ((sweep-rad (degrees-to-radians (the sweep-deg)))
   (dihedral-rad (degrees-to-radians (the dihedral-deg)))
   (sweep-tan (tan (the sweep-rad)))
   (dihedral-tan (tan (the dihedral-rad)))
   (taper-ratio (/ (the tip-chord) (the root-chord)))
   (wing-area-m2 (* 2.0 (* 0.5 (+ (the root-chord) (the tip-chord))) (the semi-span)))
   (aspect-ratio (/ (expt (* 2.0 (the semi-span)) 2) (the wing-area-m2)))
   ;; Main wing stations (eta 0..1) + 4 blended winglet transition stations
   (wing-specs
    (let ((b (the semi-span)) (wo (the washout-deg)) (wh (the winglet-height)))
      (flet ((main-st (eta)
               (let* ((c (the (station-chord eta)))
                      (x-qc (* eta b (the sweep-tan)))
                      (y (* eta b))
                      (z (the (station-z eta)))
                      (tw (* wo eta))
                      (m (* 0.024 (- 1.0 (* 0.7 eta))))
                      (tt (+ (* 0.145 (- 1.0 eta)) (* 0.095 eta))))
                 (list m 0.40 tt c x-qc y z tw 0.0))))
        (let* ((tip (main-st 1.0))
               (tx (fifth tip)) (ty (sixth tip)) (tz (seventh tip)) (tc (fourth tip)))
          (list (main-st 0.0)
                (main-st 0.15)
                (main-st 0.30)
                (main-st 0.55)
                (main-st 0.80)
                tip
                ;; Smoothly canted blended winglet transition (quarter-chord offsets)
                (list 0.010 0.40 0.088 (* 0.84 tc) (+ tx (* 0.25 (* 0.84 tc)) (- (* 0.25 tc)) 0.28)
                      (+ ty 0.48) (+ tz (* 0.14 wh)) (- wo 0.4) 28.0)
                (list 0.008 0.40 0.082 (* 0.66 tc) (+ tx (* 0.25 (* 0.66 tc)) (- (* 0.25 tc)) 0.72)
                      (+ ty 0.86) (+ tz (* 0.44 wh)) (- wo 0.6) 60.0)
                (list 0.004 0.40 0.075 (* 0.46 tc) (+ tx (* 0.25 (* 0.46 tc)) (- (* 0.25 tc)) 1.24)
                      (+ ty 1.08) (+ tz (* 0.78 wh)) (- wo 0.8) 76.0)
                (list 0.000 0.40 0.068 (* 0.28 tc) (+ tx (* 0.25 (* 0.28 tc)) (- (* 0.25 tc)) 1.62)
                      (+ ty 1.20) (+ tz wh) (- wo 1.0) 80.0))))))
   ;; Engine center coordinates under wing at engine-eta
   (eng-y (* (the engine-eta) (the semi-span)))
   (eng-x (- (* (the eng-y) (the sweep-tan)) 1.85))
   (eng-z (- (* (the eng-y) (the dihedral-tan)) 1.15))
   (eng-center (translate (the center)
                          :right (the eng-x) :rear (the eng-y) :top (the eng-z)))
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
     (- (* eta (the semi-span) (the sweep-tan))
        (* 0.25 (the (station-chord eta)))))
   (station-z (eta)
     (* eta (the semi-span) (the dihedral-tan)))
   (station-point (eta &optional (chord-frac 0.25))
     (translate (the center)
                :right (+ (the (station-le-x eta)) (* chord-frac (the (station-chord eta))))
                :rear (* eta (the semi-span))
                :top (the (station-z eta))))
   (station-orientation (twist-deg &optional (cant-deg 0.0))
     (let* ((x-vec (the (:face-normal-vector :right)))
            (y-vec (the (:face-normal-vector :rear)))
            (z-vec (the (:face-normal-vector :top)))
            ;; Twist about the spanwise axis, then cant about the streamwise
            ;; axis, applied alike to both frame vectors so they stay
            ;; orthogonal.
            (right-dir (rotate-vector-d (rotate-vector-d x-vec twist-deg y-vec)
                                        cant-deg x-vec))
            (top-dir (rotate-vector-d (rotate-vector-d z-vec twist-deg y-vec)
                                      cant-deg x-vec)))
       (alignment :right right-dir :top top-dir))))

  :objects
  (;; Sculpted aerodynamic translucent lofted wing + blended winglet skin
   (wing-skin :type 'lofted-surface
              :curves (list-elements (the wing-curves))
              :display-controls (list :color '(0.68 0.82 0.96)
                                      :specular-color '(0.98 0.99 1.0)
                                      :shininess 0.88 :transparency 0.46))
   ;; Internal structural front & rear wingbox spars (visible through skin)
   (front-spar :type 'box
               :center (midpoint (the (station-point 0.02 0.20))
                                 (the (station-point 0.96 0.22)))
               :orientation (alignment :right (subtract-vectors (the (station-point 0.96 0.22))
                                                                (the (station-point 0.02 0.20))))
               :width (* 1.08 (the semi-span)) :length 0.14 :height 0.28
               :display-controls (list :color '(0.90 0.72 0.24) :shininess 0.82
                                       :specular-color '(1.0 0.94 0.70)))
   (rear-spar :type 'box
              :center (midpoint (the (station-point 0.02 0.64))
                                (the (station-point 0.96 0.64)))
              :orientation (alignment :right (subtract-vectors (the (station-point 0.96 0.64))
                                                               (the (station-point 0.02 0.64))))
              :width (* 1.02 (the semi-span)) :length 0.14 :height 0.22
              :display-controls (list :color '(0.90 0.72 0.24) :shininess 0.82
                                      :specular-color '(1.0 0.94 0.70)))
   ;; Internal structural wing ribs along span
   (ribs :type 'extruded-solid :sequence (:size (the rib-count))
         :profile (the (rib-curves (the-child index)))
         :axis-vector (the (:face-normal-vector :rear))
         :distance 0.07
         :display-controls (list :color '(0.86 0.60 0.22) :shininess 0.75
                                 :specular-color '(1.0 0.88 0.65)))
   ;; Fuselage root barrel stub for structural context
   (fuselage-stub :type 'cylinder-solid
                  :center (translate (the center) :right 0.6 :front 1.55 :top 0.35)
                  :orientation (alignment :rear (the (:face-normal-vector :right)))
                  :length 8.6 :radius 1.85
                  :display-controls (list :color '(0.84 0.88 0.93) :shininess 0.76
                                          :specular-color '(0.96 0.98 1.0)))
   (fuselage-belly :type 'box
                   :center (translate (the center) :right 0.9 :front 0.15 :down 0.25)
                   :width 5.4 :length 1.4 :height 1.1
                   :display-controls (list :color '(0.36 0.44 0.56) :shininess 0.72))
   ;; Aerodynamic pylon slinging turbofan under the wingbox
   (pylon :type 'box
          :center (translate (the eng-center) :right 1.55 :top 1.02)
          ;; Pylon axis runs aft and climbs 0.14 per unit of length.
          :orientation (alignment :rear (add-vectors (the (:face-normal-vector :right))
                                                     (scalar*vector 0.14 (the (:face-normal-vector :top)))))
          :width 0.36 :length 2.85 :height 1.18
          :display-controls (list :color '(0.38 0.46 0.56) :shininess 0.76))
   ;; High-bypass turbofan nacelle (lofted exterior + metallic intake lip)
   (nacelle :type 'lofted-surface
            :curves (list-elements (the nacelle-curves))
            :display-controls (list :color '(0.88 0.92 0.96) :shininess 0.84
                                    :specular-color '(1.0 1.0 1.0)))
   (intake-lip :type 'torus
               :center (translate (the eng-center) :left 1.92)
               :major-radius 0.78 :radius 0.78 :minor-radius 0.085
               :orientation (alignment :top (the (:face-normal-vector :right)))
               :display-controls (list :color '(0.80 0.84 0.90) :shininess 0.92
                                       :specular-color '(1.0 1.0 1.0)))
   (core-nozzle :type 'lofted-surface
                :curves (list-elements (the core-curves))
                :display-controls (list :color '(0.46 0.40 0.36) :shininess 0.82
                                        :specular-color '(0.88 0.80 0.74)))
   (exhaust-plug :type 'cone-solid
                 :center (translate (the eng-center) :right 2.95)
                 :orientation (alignment :rear (the (:face-normal-vector :right)))
                 :length 0.95 :radius 0.24 :radius-1 0.02 :radius-2 0.24
                 :display-controls (list :color '(0.34 0.30 0.28) :shininess 0.80))
   (fan-spinner :type 'cone-solid
                :center (translate (the eng-center) :left 1.55)
                :orientation (alignment :rear (the (:face-normal-vector :left)))
                :length 0.65 :radius 0.26 :radius-1 0.02 :radius-2 0.26
                :display-controls (list :color '(0.18 0.22 0.28) :shininess 0.82))
   (fan-blades :type 'box :sequence (:size 16)
               :center (let ((radial (rotate-vector-d (the (:face-normal-vector :rear))
                                                      (* (the-child index) (/ 360.0 16))
                                                      (the (:face-normal-vector :right)))))
                         (translate-along-vector (translate (the eng-center) :left 1.25) radial 0.48))
               :orientation (let* ((x-vec (the (:face-normal-vector :right)))
                                   (radial (rotate-vector-d (the (:face-normal-vector :rear))
                                                            (* (the-child index) (/ 360.0 16))
                                                            x-vec))
                                   (tang (cross-vectors x-vec radial)))
                              ;; Blade pitch: the blade face normal leans toward
                              ;; the fan axis, 0.55 axial to 0.83 tangential.
                              (alignment :right radial
                                         :top (add-vectors (scalar*vector 0.55 x-vec)
                                                           (scalar*vector 0.83 tang))))
               :width 0.54 :length 0.22 :height 0.035
               :display-controls (list :color '(0.52 0.58 0.66) :shininess 0.88
                                       :specular-color '(0.95 0.98 1.0))))

  :hidden-objects
  ((unit-circle :type 'circular-curve
                :radius 1.0
                :center (make-point 0 0 0)
                :orientation (alignment :top (make-vector 1 0 0)))
   (wing-curves :type 'wing-section :sequence (:size 10) :degree 2
                :m (first (nth (the-child index) (the wing-specs)))
                :p (second (nth (the-child index) (the wing-specs)))
                :tt (third (nth (the-child index) (the wing-specs)))
                :chord (fourth (nth (the-child index) (the wing-specs)))
                :center (destructuring-bind (m p tt c x-qc y z tw cant)
                            (nth (the-child index) (the wing-specs))
                          (declare (ignore m p tt c tw cant))
                          (translate (the center) :right x-qc :rear y :top z))
                :orientation (destructuring-bind (m p tt c x-qc y z tw cant)
                                 (nth (the-child index) (the wing-specs))
                               (declare (ignore m p tt c x-qc y z))
                               (the (station-orientation tw cant))))
   (rib-curves :type 'wing-section :sequence (:size (the rib-count)) :degree 1 :n 9
               :m 0.018 :p 0.40
               :tt (let ((eta (+ 0.05 (* (/ (float (the-child index) 1d0)
                                            (max 1 (1- (the rib-count)))) 0.90))))
                     (+ (* 0.12 (- 1.0 eta)) (* 0.08 eta)))
               :chord (let ((eta (+ 0.05 (* (/ (float (the-child index) 1d0)
                                               (max 1 (1- (the rib-count)))) 0.90))))
                        (* 0.88 (the (station-chord eta))))
               ;; A rib spans 88% of the local chord, starting 6% aft of the
               ;; leading edge, so its quarter-chord sits at 0.06 + 0.25 * 0.88
               ;; of the local chord.
               :center (let ((eta (+ 0.05 (* (/ (float (the-child index) 1d0)
                                               (max 1 (1- (the rib-count)))) 0.90))))
                         (the (station-point eta (+ 0.06 (* 0.25 0.88)))))
               :orientation (let ((eta (+ 0.05 (* (/ (float (the-child index) 1d0)
                                                     (max 1 (1- (the rib-count)))) 0.90))))
                              (the (station-orientation (* (the washout-deg) eta)))))
   (nacelle-curves :type 'boxed-curve :sequence (:size 6)
                   :curve-in (the unit-circle)
                   :scale-x (third (nth (the-child index) (the nacelle-profile)))
                   :scale-y (second (nth (the-child index) (the nacelle-profile)))
                   :center (translate (the eng-center)
                                      :right (first (nth (the-child index) (the nacelle-profile))))
                   :orientation (alignment :top (the (:face-normal-vector :right))))
   (core-curves :type 'boxed-curve :sequence (:size 3)
                :curve-in (the unit-circle)
                :scale (second (nth (the-child index) (the core-profile)))
                :center (translate (the eng-center)
                                   :right (first (nth (the-child index) (the core-profile))))
                :orientation (alignment :top (the (:face-normal-vector :right))))))
