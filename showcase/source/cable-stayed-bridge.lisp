;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;;
;;;; Parametric Cable-Stayed Suspension Bridge
;;;; Twin sculpted diamond A-frame concrete pylons, dual-plane semi-fan
;;;; arrays of tensioned steel stay cables, aerodynamic trapezoidal
;;;; box-girder road deck, river piers, and live derived steel metrics.

(gdl:define-package :genworks.gallery.cable-stayed-bridge
  (:use :gdl :surf)
  (:export #:cable-stayed-bridge))

(in-package :genworks.gallery.cable-stayed-bridge)

(defun strut-orientation (p1 p2)
  (alignment :rear (subtract-vectors p2 p1)))

(define-object bridge-strut (base-object)
  :input-slots (p1 p2 width height (color '(0.86 0.88 0.91)) (shininess 0.55))
  :computed-slots
  ((len (max 0.1 (3d-distance (the p1) (the p2)))))
  :objects
  ((beam :type 'box
         :center (midpoint (the p1) (the p2))
         :orientation (strut-orientation (the p1) (the p2))
         :width (the width) :length (the len) :height (the height)
         :display-controls (list :color (the color) :shininess (the shininess)
                                 :specular-color '(0.92 0.94 0.96)))))

(define-object stay-cable (base-object)
  :input-slots (p1 p2 (radius 0.24) (color '(0.90 0.94 0.98)))
  :computed-slots
  ((cable-length (3d-distance (the p1) (the p2)))
   (elevation-deg
    (let* ((d (subtract-vectors (the p2) (the p1)))
           (horiz (sqrt (+ (expt (get-x d) 2) (expt (get-y d) 2)))))
      (radians-to-degrees (atan (abs (get-z d)) (max 0.001 horiz))))))
  :objects
  ((strand :type 'cylinder
           :center (midpoint (the p1) (the p2))
           :orientation (strut-orientation (the p1) (the p2))
           :length (the cable-length) :radius (the radius)
           :display-controls (list :color (the color) :shininess 0.92
                                   :specular-color '(1.0 1.0 1.0)
                                   :emissive-color '(0.08 0.12 0.16)))))

(define-object diamond-pylon (base-object)
  :input-slots (x-pos pylon-height deck-z deck-width water-z)
  :computed-slots
  ((half-w (+ (* 0.5 (the deck-width)) 3.2))
   (base-w (* 0.72 (the half-w)))
   (crown-z (+ (the deck-z) (the pylon-height)))
   (neck-z (+ (the deck-z) (* 0.78 (the pylon-height))))
   (top-z (+ (the crown-z) 6.5))
   (leg-color '(0.86 0.88 0.91)))
  :objects
  (;; Concrete river caisson foundation
   (caisson :type 'box
            :center (make-point (the x-pos) 0 (- (the water-z) 2.5))
            :width 15.0 :length (+ (* 2 (the base-w)) 12.0) :height 7.0
            :display-controls (list :color '(0.46 0.50 0.55) :shininess 0.30))
   ;; Lower flared legs (caisson -> deck knee)
   (lower-legs :type 'bridge-strut :sequence (:size 2)
               :p1 (make-point (the x-pos) (* (if (zerop (the-child index)) -1 1) (the base-w)) (the water-z))
               :p2 (make-point (the x-pos) (* (if (zerop (the-child index)) -1 1) (the half-w)) (the deck-z))
               :width 4.8 :height 4.4 :color (the leg-color))
   ;; Upper converging A-frame legs (deck knee -> pylon neck)
   (upper-legs :type 'bridge-strut :sequence (:size 2)
               :p1 (make-point (the x-pos) (* (if (zerop (the-child index)) -1 1) (the half-w)) (the deck-z))
               :p2 (make-point (the x-pos) (* (if (zerop (the-child index)) -1 1) 1.5) (the neck-z))
               :width 4.2 :height 3.6 :color (the leg-color))
   ;; Upper anchor mast spire
   (anchor-mast :type 'box
                :center (make-point (the x-pos) 0 (* 0.5 (+ (the neck-z) (the top-z))))
                :width 4.8 :length 4.4 :height (- (the top-z) (the neck-z))
                :display-controls (list :color '(0.88 0.90 0.93) :shininess 0.60))
   ;; Architectural gold beacon cap at pylon apex
   (spire-cap :type 'cone-solid
              :center (make-point (the x-pos) 0 (+ (the top-z) 4.0))
              :orientation (alignment :rear (make-vector 0 0 1))
              :length 8.0 :radius 2.2 :radius-1 0.15 :radius-2 2.2
              :display-controls (list :color '(0.92 0.74 0.28) :shininess 0.88
                                      :specular-color '(1.0 0.95 0.72)))
   ;; Lower deck-support crossbeam & upper portal strut
   (deck-crossbeam :type 'box
                   :center (make-point (the x-pos) 0 (- (the deck-z) 2.2))
                   :width 4.4 :length (* 2 (the half-w)) :height 3.4
                   :display-controls (list :color '(0.78 0.82 0.86) :shininess 0.52))
   (upper-crossbeam :type 'box
                    :center (make-point (the x-pos) 0 (+ (the deck-z) (* 0.56 (the pylon-height))))
                    :width 3.6 :length (* 0.72 (the half-w)) :height 2.8
                    :display-controls (list :color '(0.78 0.82 0.86) :shininess 0.52))))

(define-object cable-stayed-bridge (base-object)
  :input-slots
  (("Clear main span between twin pylons, m" main-span 220.0)
   ("Side back-span length on each approach, m" side-span 96.0)
   ("Pylon height above road deck, m" pylon-height 78.0)
   ("Roadway deck elevation above water, m" deck-z 26.0)
   ("Aerodynamic box-girder deck width, m" deck-width 24.0)
   ("Stay cable pairs per pylon per side" cables-per-fan 7))

  :computed-slots
  ((water-z 0.0)
   (half-main (* 0.5 (the main-span)))
   (total-length (+ (the main-span) (* 2.0 (the side-span))))
   (cable-y (+ (* 0.5 (the deck-width)) 0.6))
   ;; Generate all stay cable endpoint pairs: 2 pylons x 2 spans x 2 planes x cables-per-fan
   (cable-specs
    (let ((specs '())
          (n (the cables-per-fan))
          (hm (the half-main))
          (ss (the side-span))
          (dz (the deck-z))
          (ph (the pylon-height))
          (cy (the cable-y)))
      (dolist (px (list (- hm) hm))
        (dolist (dir '(-1 1))
          (let* ((toward-center? (not (eql (> px 0) (> dir 0))))
                 (max-reach (if toward-center? (* 0.90 hm) (* 0.88 ss)))
                 (min-reach 18.0))
            (dotimes (i n)
              (let* ((frac (/ (float i 1d0) (max 1 (1- n))))
                     (ax (+ px (* dir (+ min-reach (* frac (- max-reach min-reach))))))
                     (az (+ dz (* (+ 0.58 (* 0.40 frac)) ph)))
                     (anchor-y (* 1.6 (- 1.0 (* 0.5 frac)))))
                (dolist (side '(-1 1))
                  (push (list (make-point px (* side anchor-y) az)
                              (make-point ax (* side cy) (+ dz 0.8)))
                        specs)))))))
      (nreverse specs)))
   (cable-count (length (the cable-specs)))
   (total-cable-length-m
    (reduce #'+ (mapcar (lambda (s) (3d-distance (first s) (second s)))
                        (the cable-specs))))
   (navigation-clearance-m (- (the deck-z) 3.2))
   ;; Cross-section of aerodynamic streamlined trapezoidal box-girder deck
   (deck-section-pts
    (let* ((hw (* 0.5 (the deck-width)))
           (bw (* 0.68 hw))
           (dz (the deck-z))
           (x0 (- (* 0.5 (the total-length)))))
      (list (make-point x0 (- hw) dz)
            (make-point x0 hw dz)
            (make-point x0 (+ hw 1.6) (- dz 0.8))
            (make-point x0 bw (- dz 3.0))
            (make-point x0 (- bw) (- dz 3.0))
            (make-point x0 (- (+ hw 1.6)) (- dz 0.8))
            (make-point x0 (- hw) dz)))))

  :objects
  (;; Twin sculpted diamond A-frame pylons
   (pylons :type 'diamond-pylon :sequence (:size 2)
           :x-pos (if (zerop (the-child index)) (- (the half-main)) (the half-main))
           :pass-down (pylon-height deck-z deck-width water-z))
   ;; Full dual-plane fan arrays of tensioned steel stay cables
   (cables :type 'stay-cable :sequence (:size (the cable-count))
           :p1 (first (nth (the-child index) (the cable-specs)))
           :p2 (second (nth (the-child index) (the cable-specs))))
   ;; Streamlined extruded box-girder road deck
   (deck-girder :type 'extruded-solid
                :profile (the deck-profile)
                :axis-vector (make-vector 1 0 0)
                :distance (the total-length)
                :display-controls (list :color '(0.36 0.42 0.50) :shininess 0.68
                                        :specular-color '(0.80 0.86 0.92)))
   ;; Asphalt roadway deck surface & glowing golden center median
   (roadway :type 'box
            :center (make-point 0 0 (+ (the deck-z) 0.18))
            :width (the total-length) :length (- (the deck-width) 2.2) :height 0.35
            :display-controls (list :color '(0.22 0.25 0.30) :shininess 0.35))
   (median :type 'box
           :center (make-point 0 0 (+ (the deck-z) 0.65))
           :width (the total-length) :length 1.0 :height 0.9
           :display-controls (list :color '(0.92 0.76 0.30) :shininess 0.72
                                   :emissive-color '(0.18 0.12 0.02)))
   (guardrails :type 'box :sequence (:size 2)
               :center (make-point 0 (* (if (zerop (the-child index)) -1 1)
                                        (- (* 0.5 (the deck-width)) 0.5))
                                   (+ (the deck-z) 0.95))
               :width (the total-length) :length 0.45 :height 1.2
               :display-controls (list :color '(0.80 0.85 0.90) :shininess 0.78))
   ;; End approach abutment piers
   (abutments :type 'box :sequence (:size 2)
              :center (make-point (* (if (zerop (the-child index)) -1 1)
                                     (- (* 0.5 (the total-length)) 6.0))
                                  0 (* 0.5 (- (the deck-z) 3.0)))
              :width 12.0 :length (+ (the deck-width) 4.0) :height (- (the deck-z) 3.0)
              :display-controls (list :color '(0.68 0.72 0.76) :shininess 0.38))
   ;; Translucent deep architectural water plane beneath the span
   (water-plane :type 'box
                :center (make-point 0 0 -1.0)
                :width (+ (the total-length) 50.0) :length 130.0 :height 1.2
                :display-controls (list :color '(0.07 0.22 0.36) :shininess 0.95
                                        :specular-color '(0.60 0.82 0.98)
                                        :transparency 0.32)))

  :hidden-objects
  ((deck-profile :type 'b-spline-curve :degree 1
                 :control-points (the deck-section-pts))))
