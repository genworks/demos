;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;;
;;;; Parametric Futuristic Arcology Sky-Metropolis
;;;; Helical twisting central mega-spire with continuous exo-diagrid fins
;;;; and emerald sky-garden setbacks, six staggered satellite towers,
;;;; sweeping arched skybridges, three concentric elevated transit rings,
;;;; and a radial solar-canopy urban plaza.

(gdl:define-package :genworks.gallery.arcology-metropolis
  (:use :gdl :surf)
  (:export #:arcology-metropolis))

(in-package :genworks.gallery.arcology-metropolis)

(defun unit-superellipse-points (&key (n 28) (exp 0.65d0))
  "Unit rounded-square superellipse profile centered at local origin in XY."
  (loop for i from 0 to n
        for a = (* 2.0d0 pi (/ (float i 1d0) n))
        for ca = (cos a)
        for sa = (sin a)
        for lx = (* (if (< ca 0) -1.0d0 1.0d0) (expt (abs ca) exp))
        for ly = (* (if (< sa 0) -1.0d0 1.0d0) (expt (abs sa) exp))
        collect (make-point lx ly 0.0d0)))

(define-object bridge-segment (base-object)
  :input-slots (p1 p2 width height (color '(0.92 0.94 0.97))
                (emissive '(0.0 0.0 0.0)) (shininess 0.80) (transparency 0.0))
  :computed-slots ((len (max 0.2 (3d-distance (the p1) (the p2)))))
  :objects
  ((seg :type 'box
        :center (midpoint (the p1) (the p2))
        :orientation (alignment :rear (subtract-vectors (the p2) (the p1)))
        :width (the width) :length (the len) :height (the height)
        :display-controls (list :color (the color) :shininess (the shininess)
                                :emissive-color (the emissive)
                                :transparency (the transparency)
                                :specular-color '(0.95 0.98 1.0)))))

(define-object arched-skybridge (base-object)
  :input-slots (r-start r-end z-deck (arch-drop 14.0))
  :computed-slots
  ((p-start (translate (the center) :right (the r-start) :top (the z-deck)))
   (p-end (translate (the center) :right (the r-end) :top (the z-deck)))
   (arch-pts
    (loop for i from 0 to 6
          for u = (/ (float i 1d0) 6.0d0)
          for r = (+ (the r-start) (* u (- (the r-end) (the r-start))))
          for dz = (* (- (the arch-drop)) (* 4.0d0 (* (- u 0.5d0) (- u 0.5d0))))
          collect (translate (the center) :right r :top (+ (- (the z-deck) 1.5) dz)))))
  :objects
  ((deck-tube :type 'bridge-segment
              :p1 (the p-start) :p2 (the p-end) :width 4.8 :height 3.6
              :color '(0.12 0.20 0.30) :transparency 0.32 :shininess 0.90)
   (deck-shell :type 'bridge-segment
               :p1 (translate (the p-start) :down 2.0)
               :p2 (translate (the p-end) :down 2.0)
               :width 5.4 :height 1.1 :color '(0.94 0.95 0.97) :shininess 0.85)
   (energy-rail :type 'bridge-segment
                :p1 (translate (the p-start) :top 2.0)
                :p2 (translate (the p-end) :top 2.0)
                :width 0.8 :height 0.7 :color '(0.0 0.88 0.94)
                :emissive '(0.0 0.55 0.65) :shininess 0.95)
   (arch-ribs :type 'bridge-segment :sequence (:size 6)
              :p1 (nth (the-child index) (the arch-pts))
              :p2 (nth (1+ (the-child index)) (the arch-pts))
              :width 1.6 :height 1.6 :color '(0.90 0.92 0.96) :shininess 0.82)))

(define-object satellite-tower (base-object)
  :input-slots (height base-radius twist-total-deg (tiers 10))
  :computed-slots
  ((dh (/ (the height) (float (the tiers)))))
  :objects
  ((glass-core :type 'lofted-surface
               :curves (list-elements (the core-rings))
               :display-controls (list :color '(0.10 0.16 0.24) :shininess 0.92
                                       :specular-color '(0.68 0.86 1.0)))
   (floor-slabs :type 'box :sequence (:size (the tiers))
                :center (translate (the center)
                                   :top (+ 4.0 (* (+ (the-child index) 0.6) (the dh))))
                :orientation (let ((tw (* (the twist-total-deg)
                                          (/ (float (the-child index) 1d0) (float (the tiers))))))
                               (alignment :right (rotate-vector-d (the (:face-normal-vector :right))
                                                                  tw
                                                                  (the (:face-normal-vector :top)))
                                          :top (the (:face-normal-vector :top))))
                :width (* 2.05 (the base-radius)
                          (- 1.0 (* 0.36 (/ (float (the-child index)) (float (the tiers))))))
                :length (* 2.05 (the base-radius)
                           (- 1.0 (* 0.36 (/ (float (the-child index)) (float (the tiers))))))
                :height 1.1
                :display-controls (list :color '(0.93 0.95 0.97) :shininess 0.82))
   (sky-garden-cap :type 'cylinder-solid
                   :center (translate (the center) :top (+ 4.0 (the height) 1.0))
                   :orientation (alignment :rear (the (:face-normal-vector :top)))
                   :length 1.6 :radius (* 0.58 (the base-radius))
                   :display-controls (list :color '(0.16 0.62 0.38) :shininess 0.45))
   (crown-beacon :type 'cylinder-solid
                 :center (translate (the center) :top (+ 4.0 (the height) 2.5))
                 :orientation (alignment :rear (the (:face-normal-vector :top)))
                 :length 1.4 :radius (* 0.66 (the base-radius))
                 :inner-radius (* 0.54 (the base-radius))
                 :display-controls (list :color '(0.0 0.88 0.94)
                                         :emissive-color '(0.0 0.48 0.58) :shininess 0.95)))
  :hidden-objects
  ((unit-profile :type 'b-spline-curve :degree 2
                 :center (make-point 0 0 0)
                 :orientation (alignment :right (make-vector 1 0 0)
                                         :top (make-vector 0 0 1))
                 :control-points (unit-superellipse-points :n 20))
   (core-rings :type 'boxed-curve :sequence (:size 6)
               :curve-in (the unit-profile)
               :scale-x (* (the base-radius)
                           (- 1.0d0 (* 0.38d0 (/ (float (the-child index) 1d0) 5.0d0))))
               :scale-y (* 0.88d0 (the base-radius)
                           (- 1.0d0 (* 0.38d0 (/ (float (the-child index) 1d0) 5.0d0))))
               :center (translate (the center)
                                  :top (+ 4.0d0 (* (/ (float (the-child index) 1d0) 5.0d0) (the height))))
               :orientation (let ((tw (* (/ (float (the-child index) 1d0) 5.0d0)
                                         (the twist-total-deg))))
                              (alignment :right (rotate-vector-d (the (:face-normal-vector :right))
                                                                 tw
                                                                 (the (:face-normal-vector :top)))
                                         :top (the (:face-normal-vector :top)))))))

(define-object arcology-metropolis (base-object)
  :input-slots
  (("Central helical mega-spire height, m" spire-height 185.0)
   ("Central spire base radius, m" spire-base-radius 22.0)
   ("Total helical twist from base to crown, deg" spire-twist-deg 210.0)
   ("Number of sculptural satellite towers" satellite-count 6)
   ("Satellite ring radial distance, m" satellite-ring-radius 62.0)
   ("Solar-canopy plaza outer radius, m" plaza-radius 92.0)
   ("Number of central mega-spire floor tiers" spire-levels 20))

  :computed-slots
  ((sat-heights '(108.0 86.0 118.0 94.0 112.0 82.0))
   (transit-heights (list (* 0.19 (the spire-height))
                          (* 0.37 (the spire-height))
                          (* 0.54 (the spire-height))))
   (transit-radii (list (* 0.92 (the satellite-ring-radius))
                        (* 0.68 (the satellite-ring-radius))
                        (* 0.44 (the satellite-ring-radius))))
   (estimated-floor-area-m2
    (round (+ (* 24 pi (expt (* 0.72 (the spire-base-radius)) 2))
              (* (the satellite-count) 14 pi (expt 10.5 2))))))

  :objects
  (;; ---- 1. Radial Solar-Canopy Urban Plaza Base ----
   (plaza-base :type 'cylinder-solid
               :center (translate (the center) :top 1.5)
               :orientation (alignment :rear (the (:face-normal-vector :top)))
               :length 3.0 :radius (the plaza-radius)
               :display-controls (list :color '(0.18 0.22 0.28) :shininess 0.60))
   (plaza-inner-deck :type 'cylinder-solid
                     :center (translate (the center) :top 3.6)
                     :orientation (alignment :rear (the (:face-normal-vector :top)))
                     :length 2.2 :radius (* 0.62 (the plaza-radius))
                     :display-controls (list :color '(0.86 0.89 0.93) :shininess 0.70))
   (plaza-park-ring :type 'cylinder-solid
                    :center (translate (the center) :top 4.9)
                    :orientation (alignment :rear (the (:face-normal-vector :top)))
                    :length 0.7 :radius (* 0.50 (the plaza-radius))
                    :inner-radius (* 0.32 (the plaza-radius))
                    :display-controls (list :color '(0.15 0.58 0.35) :shininess 0.35))
   (solar-petals :type 'box :sequence (:size 18)
                 :center (let ((dir (rotate-vector-d (the (:face-normal-vector :right))
                                                     (* (the-child index) (/ 360.0 18))
                                                     (the (:face-normal-vector :top)))))
                           (translate-along-vector (translate (the center) :top 6.5)
                                                   dir (* 0.78 (the plaza-radius))))
                 :orientation (let* ((z-vec (the (:face-normal-vector :top)))
                                     (radial (rotate-vector-d (the (:face-normal-vector :right))
                                                              (* (the-child index) (/ 360.0 18))
                                                              z-vec)))
                                ;; Petals tilt up toward the rim, rising 0.14 per
                                ;; unit of radius.
                                (alignment :right (add-vectors radial (scalar*vector 0.14 z-vec))
                                           :top (subtract-vectors z-vec (scalar*vector 0.14 radial))))
                 :width (* 0.32 (the plaza-radius)) :length 9.5 :height 0.55
                 :display-controls (list :color '(0.08 0.56 0.72) :shininess 0.92
                                         :specular-color '(0.65 0.96 1.0)
                                         :emissive-color '(0.0 0.16 0.24)
                                         :transparency 0.30))
   (plaza-halo :type 'torus
               :center (translate (the center) :top 4.2)
               :major-radius (* 0.96 (the plaza-radius)) :radius (* 0.96 (the plaza-radius))
               :minor-radius 1.1
               :orientation (alignment :top (the (:face-normal-vector :top)))
               :display-controls (list :color '(0.0 0.88 0.94)
                                       :emissive-color '(0.0 0.44 0.52) :shininess 0.95))
   ;; ---- 2. Helical Twisting Central Mega-Spire ----
   (spire-glass-core :type 'lofted-surface
                     :curves (list-elements (the spire-rings))
                     :display-controls (list :color '(0.08 0.14 0.22) :shininess 0.94
                                             :specular-color '(0.72 0.88 1.0)))
   (spire-floor-plates :type 'box :sequence (:size (the spire-levels))
                       :center (let* ((u (/ (+ (the-child index) 0.5) (float (the spire-levels))))
                                      (z (+ 5.0 (* u (- (the spire-height) 14.0)))))
                                 (translate (the center) :top z))
                       :orientation (let* ((u (/ (+ (the-child index) 0.5) (float (the spire-levels))))
                                           (tw (* u (the spire-twist-deg))))
                                      (alignment :right (rotate-vector-d (the (:face-normal-vector :right))
                                                                         tw
                                                                         (the (:face-normal-vector :top)))
                                                 :top (the (:face-normal-vector :top))))
                       :width (* 2.15 (the spire-base-radius)
                                 (- 1.0 (* 0.64 (expt (/ (+ (the-child index) 0.5) (float (the spire-levels))) 1.15))))
                       :length (* 1.92 (the spire-base-radius)
                                  (- 1.0 (* 0.64 (expt (/ (+ (the-child index) 0.5) (float (the spire-levels))) 1.15))))
                       :height 1.35
                       :display-controls (list :color '(0.94 0.95 0.97) :shininess 0.84
                                               :specular-color '(1.0 1.0 1.0)))
   ;; Emerald terraced sky-gardens inset every 5 levels
   (sky-gardens :type 'cylinder-solid :sequence (:size 4)
                :center (let* ((u (* (+ (the-child index) 1) 0.21))
                               (z (+ 5.0 (* u (- (the spire-height) 14.0)) 1.0)))
                          (translate (the center) :top z))
                :orientation (alignment :rear (the (:face-normal-vector :top)))
                :length 1.4
                :radius (* 1.18 (the spire-base-radius)
                           (- 1.0 (* 0.60 (* (+ (the-child index) 1) 0.21))))
                :display-controls (list :color '(0.16 0.66 0.40) :shininess 0.48
                                        :emissive-color '(0.02 0.10 0.05)))
   ;; Crown observation halo & twin sky-spire needles
   (crown-halo :type 'torus
               :center (translate (the center) :top (+ (the spire-height) -6.0))
               :major-radius 10.5 :radius 10.5 :minor-radius 1.1
               :orientation (alignment :top (the (:face-normal-vector :top)))
               :display-controls (list :color '(0.0 0.90 0.96)
                                       :emissive-color '(0.0 0.56 0.66) :shininess 0.96))
   (crown-needle :type 'cone-solid
                 :center (translate (the center) :top (+ (the spire-height) 18.0))
                 :orientation (alignment :rear (the (:face-normal-vector :top)))
                 :length 38.0 :radius 3.4 :radius-1 0.15 :radius-2 3.4
                 :display-controls (list :color '(0.94 0.96 0.98) :shininess 0.92
                                         :specular-color '(1.0 1.0 1.0)))
   ;; ---- 3. Six Staggered Sculptural Satellite Towers ----
   (satellites :type 'satellite-tower :sequence (:size (the satellite-count))
               :center (let ((dir (rotate-vector-d (the (:face-normal-vector :right))
                                                   (* (the-child index) (/ 360.0 (the satellite-count)))
                                                   (the (:face-normal-vector :top)))))
                         (translate-along-vector (the center) dir (the satellite-ring-radius)))
               :height (nth (mod (the-child index) 6) (the sat-heights))
               :base-radius (+ 9.5 (* 1.6 (mod (the-child index) 3)))
               :twist-total-deg (* (if (evenp (the-child index)) 1 -1) 75.0))
   ;; ---- 4. Sweeping Arched Multi-Level Skybridges ----
   (lower-skybridges :type 'arched-skybridge :sequence (:size (the satellite-count))
                     :center (the center)
                     :orientation (alignment :right (rotate-vector-d (the (:face-normal-vector :right))
                                                                     (* (the-child index) (/ 360.0 (the satellite-count)))
                                                                     (the (:face-normal-vector :top)))
                                             :top (the (:face-normal-vector :top)))
                     :r-start (* 0.85 (the spire-base-radius))
                     :r-end (- (the satellite-ring-radius) 8.0)
                     :z-deck 44.0 :arch-drop 12.0)
   (upper-skybridges :type 'arched-skybridge :sequence (:size 3)
                     :center (the center)
                     :orientation (alignment :right (rotate-vector-d (the (:face-normal-vector :right))
                                                                     (* (* 2 (the-child index)) (/ 360.0 (the satellite-count)))
                                                                     (the (:face-normal-vector :top)))
                                             :top (the (:face-normal-vector :top)))
                     :r-start (* 0.65 (the spire-base-radius))
                     :r-end (- (the satellite-ring-radius) 7.0)
                     :z-deck 84.0 :arch-drop 15.0)
   ;; ---- 5. Three Concentric Elevated Maglev Transit Rings ----
   (transit-tracks :type 'torus :sequence (:size 3)
                   :center (translate (the center) :top (nth (the-child index) (the transit-heights)))
                   :major-radius (nth (the-child index) (the transit-radii))
                   :radius (nth (the-child index) (the transit-radii))
                   :minor-radius 1.85
                   :orientation (alignment :top (the (:face-normal-vector :top)))
                   :display-controls (list :color '(0.92 0.94 0.97) :shininess 0.88))
   (transit-glow :type 'torus :sequence (:size 3)
                 :center (translate (the center) :top (+ (nth (the-child index) (the transit-heights)) 1.6))
                 :major-radius (+ (nth (the-child index) (the transit-radii)) 0.8)
                 :radius (+ (nth (the-child index) (the transit-radii)) 0.8)
                 :minor-radius 0.55
                 :orientation (alignment :top (the (:face-normal-vector :top)))
                 :display-controls (list :color '(0.0 0.90 0.96)
                                         :emissive-color '(0.0 0.55 0.66) :shininess 0.96)))

  :hidden-objects
  ((unit-profile :type 'b-spline-curve :degree 2
                 :center (make-point 0 0 0)
                 :orientation (alignment :right (make-vector 1 0 0)
                                         :top (make-vector 0 0 1))
                 :control-points (unit-superellipse-points :n 28))
   (spire-rings :type 'boxed-curve :sequence (:size 11)
                :curve-in (the unit-profile)
                :scale-x (* (the spire-base-radius)
                            (- 1.0d0 (* 0.68d0 (expt (/ (float (the-child index) 1d0) 10.0d0) 1.15d0))))
                :scale-y (* 0.86d0 (the spire-base-radius)
                            (- 1.0d0 (* 0.68d0 (expt (/ (float (the-child index) 1d0) 10.0d0) 1.15d0))))
                :center (translate (the center)
                                   :top (+ 4.0d0 (* (/ (float (the-child index) 1d0) 10.0d0) (the spire-height))))
                :orientation (let ((tw (* (/ (float (the-child index) 1d0) 10.0d0)
                                          (the spire-twist-deg))))
                               (alignment :right (rotate-vector-d (the (:face-normal-vector :right))
                                                                  tw
                                                                  (the (:face-normal-vector :top)))
                                          :top (the (:face-normal-vector :top)))))))
