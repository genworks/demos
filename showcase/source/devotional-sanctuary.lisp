;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;;
;;;; Parametric Sacred Shikhara Temple Sanctuary (Nagara Architecture)
;;;; Classical Vedic/Nagara harmonic proportions: stepped cruciform jagati
;;;; stone plinth, grand ceremonial stairs, pillared mandapa hall with
;;;; corbeled phamsana roof, curvilinear pancharatha shikhara tower with
;;;; clustered urushringa sub-spires, fluted 24-rib amalaka, golden kalasha,
;;;; and four corner panchayatana shrines.

(gdl:define-package :genworks.gallery.devotional-sanctuary
  (:use :gdl :surf)
  (:export #:devotional-sanctuary))

(in-package :genworks.gallery.devotional-sanctuary)

(defun rekha-scale (u)
  "Classical Nagara curvilinear rekha taper profile for height fraction U in [0,1]."
  (- 1.0d0 (* 0.66d0 (expt (max 0.0d0 (min 1.0d0 u)) 1.65d0))))

(defun kalasha-mesh-data (cx cy z-base scale profile &key (n 16))
  "Build watertight revolved mesh (values vertices triangles) for a kalasha vase."
  (let* ((m (length profile))
         (vcount (+ (* m n) 2))
         (verts (make-array vcount))
         (tris (make-array (+ (* 2 n) (* 2 (1- m) n))))
         (bc-idx (* m n))
         (tc-idx (1+ bc-idx))
         (ti 0))
    (loop for (u r) in profile
          for j from 0
          for z = (+ z-base (* u scale))
          for rad = (* r scale) do
            (dotimes (i n)
              (let ((a (* 2.0d0 pi (/ (float i 1d0) n))))
                (setf (aref verts (+ (* j n) i))
                      (make-point (+ cx (* rad (cos a))) (+ cy (* rad (sin a))) z)))))
    (setf (aref verts bc-idx) (make-point cx cy (+ z-base (* (first (first profile)) scale)))
          (aref verts tc-idx) (make-point cx cy (+ z-base (* (first (car (last profile))) scale))))
    (flet ((vid (j i) (+ (* j n) (mod i n)))
           (tri (a b c) (setf (aref tris ti) (list a b c)) (incf ti)))
      (dotimes (i n)
        (tri bc-idx (vid 0 (1+ i)) (vid 0 i)))
      (dotimes (j (1- m))
        (dotimes (i n)
          (let ((a (vid j i)) (b (vid j (1+ i)))
                (c (vid (1+ j) (1+ i))) (d (vid (1+ j) i)))
            (tri a b c)
            (tri a c d))))
      (dotimes (i n)
        (tri tc-idx (vid (1- m) i) (vid (1- m) (1+ i)))))
    (values verts tris)))

(define-object fluted-amalaka (base-object)
  :input-slots (cx cy z-base radius height (rib-count 24)
                (stone-color '(0.84 0.72 0.56)))
  :computed-slots
  ((z-mid (+ (the z-base) (* 0.5 (the height)))))
  :objects
  ((core :type 'cylinder-solid
         :center (make-point (the cx) (the cy) (the z-mid))
         :orientation (alignment :rear (make-vector 0 0 1))
         :length (* 0.85 (the height)) :radius (* 0.82 (the radius))
         :display-controls (list :color '(0.68 0.56 0.42) :shininess 0.42))
   (ribs :type 'sphere :sequence (:size (the rib-count))
         :center (let ((a (* (the-child index) (/ (* 2.0d0 pi) (the rib-count))))
                       (rr (* 0.84 (the radius))))
                   (make-point (+ (the cx) (* rr (cos a)))
                               (+ (the cy) (* rr (sin a)))
                               (the z-mid)))
         :radius (* 0.52 (the height))
         :display-controls (list :color (the stone-color) :shininess 0.48
                                 :specular-color '(0.96 0.90 0.78)))))

(define-object golden-kalasha (base-object)
  :input-slots (cx cy z-base scale (segments 16))
  :computed-slots
  ((profile '((0.00 0.46) (0.14 0.30) (0.24 0.49) (0.34 0.62) (0.44 0.63)
              (0.54 0.56) (0.70 0.24) (0.84 0.32) (0.94 0.14) (1.00 0.04)))
   (gold '(0.94 0.76 0.18))
   (gold-spec '(1.0 0.96 0.72))
   (vase-mesh (multiple-value-list
               (kalasha-mesh-data (the cx) (the cy) (the z-base) (the scale)
                                  (the profile) :n (the segments)))))
  :objects
  ((vase :type 'geom-base:mesh-solid
         :vertices (first (the vase-mesh))
         :triangles (second (the vase-mesh))
         :crease-angle 1.2d0
         :display-controls (list :color (the gold) :shininess 0.92
                                 :specular-color (the gold-spec)
                                 :emissive-color '(0.12 0.08 0.01)))
   (spire-tip :type 'cone-solid
              :center (make-point (the cx) (the cy) (+ (the z-base) (* 1.32 (the scale))))
              :orientation (alignment :front (make-vector 0 0 1))
              :length (* 0.75 (the scale)) :radius (* 0.10 (the scale))
              :radius-1 (* 0.10 (the scale)) :radius-2 0
              :display-controls (list :color (the gold) :shininess 0.95
                                      :specular-color (the gold-spec)
                                      :emissive-color '(0.14 0.10 0.01)))))

(define-object shikhara-course (base-object)
  :input-slots (cx cy z-mid span height (sandstone '(0.80 0.66 0.50))
                (highlight '(0.88 0.78 0.64)) (shadow '(0.46 0.34 0.24)))
  :objects
  (;; Cruciform pancharatha plan: core square + cardinal projections + deep shadow neck
   (core :type 'box
         :center (make-point (the cx) (the cy) (the z-mid))
         :width (the span) :length (the span) :height (* 0.80 (the height))
         :display-controls (list :color (the sandstone) :shininess 0.36))
   (ratha-x :type 'box
            :center (make-point (the cx) (the cy) (the z-mid))
            :width (* 1.18 (the span)) :length (* 0.54 (the span)) :height (* 0.84 (the height))
            :display-controls (list :color (the highlight) :shininess 0.42))
   (ratha-y :type 'box
            :center (make-point (the cx) (the cy) (the z-mid))
            :width (* 0.54 (the span)) :length (* 1.18 (the span)) :height (* 0.84 (the height))
            :display-controls (list :color (the highlight) :shininess 0.42))
   (recess :type 'box
           :center (make-point (the cx) (the cy) (- (the z-mid) (* 0.44 (the height))))
           :width (* 0.90 (the span)) :length (* 0.90 (the span)) :height (* 0.22 (the height))
           :display-controls (list :color (the shadow) :shininess 0.22))))

(define-object urushringa-spire (base-object)
  :input-slots (cx cy z-base width height (tiers 7))
  :computed-slots
  ((dh (/ (the height) (float (the tiers))))
   (top-z (+ (the z-base) (the height)))
   (top-w (* (the width) (rekha-scale 1.0d0))))
  :objects
  ((courses :type 'shikhara-course :sequence (:size (the tiers))
            :cx (the cx) :cy (the cy)
            :z-mid (+ (the z-base) (* (+ (the-child index) 0.5) (the dh)))
            :span (* (the width) (rekha-scale (/ (+ (the-child index) 0.5) (float (the tiers)))))
            :height (the dh)
            :sandstone '(0.83 0.69 0.53) :highlight '(0.90 0.80 0.66))
   (crown :type 'fluted-amalaka
          :cx (the cx) :cy (the cy) :z-base (the top-z)
          :radius (* 0.58 (the top-w)) :height (* 0.34 (the top-w)) :rib-count 14)
   (finial :type 'golden-kalasha
           :cx (the cx) :cy (the cy)
           :z-base (+ (the top-z) (* 0.34 (the top-w)))
           :scale (* 0.52 (the top-w))
           :segments 10)))

(define-object devotional-sanctuary (base-object)
  :input-slots
  (("Sanctum (garbhagriha) base width, m" sanctum-width 11.0)
   ("Main shikhara tower height above plinth, m" shikhara-height 24.5)
   ("Number of curvilinear bhumi courses in main spire" spire-tiers 15)
   ("Jagati stone plinth total height, m" plinth-height 4.2)
   ("Mandapa colonnade hall length, m" mandapa-length 13.5)
   ("Number of flutes on main amalaka crown" amalaka-ribs 24))

  :computed-slots
  ((sw (the sanctum-width))
   (ph (the plinth-height))
   (sh (the shikhara-height))
   (sanctum-x -5.5)
   (mandapa-x (+ (the sanctum-x) (* 0.5 (the sw)) (* 0.5 (the mandapa-length)) 0.4))
   (shikhara-base-z (+ (the ph) 4.4))
   (shikhara-top-z (+ (the shikhara-base-z) (the sh)))
   (dh (/ (the sh) (float (the spire-tiers))))
   (neck-r (* 0.28 (the sw)))
   (amalaka-r (* 0.42 (the sw)))
   (amalaka-h (* 0.19 (the sw)))
   (total-height-m (+ (the shikhara-top-z) 1.0 (the amalaka-h) (* 0.42 (the sw))))
   (plinth-w (+ (the sw) (the mandapa-length) 14.0))
   (plinth-l (+ (the sw) 16.0))
   (sandstone '(0.78 0.65 0.51))
   (warm-stone '(0.86 0.75 0.60))
   (terracotta '(0.68 0.44 0.30))
   (deep-stone '(0.42 0.33 0.25))
   (pillar-coords
    (let ((mx (the mandapa-x)) (dx 4.6) (dy 4.6))
      (list (list (- mx dx) (- dy)) (list (- mx dx) (- (* 0.35 dy)))
            (list (- mx dx) (* 0.35 dy)) (list (- mx dx) dy)
            (list (+ mx dx) (- dy)) (list (+ mx dx) (- (* 0.35 dy)))
            (list (+ mx dx) (* 0.35 dy)) (list (+ mx dx) dy)
            (list mx (- dy)) (list mx dy)
            (list (- mx (* 0.35 dx)) (- dy)) (list (- mx (* 0.35 dx)) dy)
            (list (+ mx (* 0.35 dx)) (- dy)) (list (+ mx (* 0.35 dx)) dy))))
   (corner-shrine-coords
    (let ((x1 (- (the sanctum-x) 8.2))
          (x2 (+ (the mandapa-x) 8.8))
          (yy 10.6))
      (list (list x1 (- yy)) (list x1 yy) (list x2 (- yy)) (list x2 yy)))))

  :objects
  (;; ---- 1. Stepped Jagati Stone Plinth (3 harmonic terraces) ----
   (plinth-tier-1 :type 'box
                  :center (make-point 1.8 0 (* 0.22 (the ph)))
                  :width (+ (the plinth-w) 4.0) :length (+ (the plinth-l) 4.0)
                  :height (* 0.44 (the ph))
                  :display-controls (list :color '(0.64 0.54 0.44) :shininess 0.30))
   (plinth-shadow-1 :type 'box
                    :center (make-point 1.8 0 (* 0.50 (the ph)))
                    :width (+ (the plinth-w) 1.2) :length (+ (the plinth-l) 1.2)
                    :height (* 0.14 (the ph))
                    :display-controls (list :color (the deep-stone) :shininess 0.22))
   (plinth-tier-2 :type 'box
                  :center (make-point 1.8 0 (* 0.78 (the ph)))
                  :width (the plinth-w) :length (the plinth-l)
                  :height (* 0.44 (the ph))
                  :display-controls (list :color (the warm-stone) :shininess 0.38))
   ;; Grand ceremonial approach stairs on +X entrance axis
   (stairs :type 'box :sequence (:size 9)
           :center (let* ((i (the-child index))
                          (x-front (+ 1.8 (* 0.5 (the plinth-w)) 0.4 (* i 0.72)))
                          (h (* (the ph) (/ (- 9 i) 9.0))))
                     (make-point x-front 0 (* 0.5 h)))
           :width 0.85 :length 6.4
           :height (* (the ph) (/ (- 9 (the-child index)) 9.0))
           :display-controls (list :color (the warm-stone) :shininess 0.36))
   (stair-balustrades :type 'box :sequence (:size 2)
                      :center (make-point (+ 1.8 (* 0.5 (the plinth-w)) 3.2)
                                          (* (if (zerop (the-child index)) -1 1) 3.55)
                                          (* 0.42 (the ph)))
                      :width 6.8 :length 0.75 :height (* 0.84 (the ph))
                      :display-controls (list :color (the terracotta) :shininess 0.42))
   ;; ---- 2. Garbhagriha Sanctum Base & Wall Niches ----
   (sanctum-base :type 'shikhara-course
                 :cx (the sanctum-x) :cy 0 :z-mid (+ (the ph) 2.2)
                 :span (* 1.06 (the sw)) :height 4.4
                 :sandstone (the sandstone) :highlight (the warm-stone))
   (sanctum-belt :type 'box
                 :center (make-point (the sanctum-x) 0 (+ (the ph) 4.3))
                 :width (* 1.24 (the sw)) :length (* 1.24 (the sw)) :height 0.75
                 :display-controls (list :color (the terracotta) :shininess 0.45))
   ;; ---- 3. Soaring Curvilinear Pancharatha Shikhara Tower ----
   (shikhara-courses :type 'shikhara-course :sequence (:size (the spire-tiers))
                     :cx (the sanctum-x) :cy 0
                     :z-mid (+ (the shikhara-base-z) (* (+ (the-child index) 0.5) (the dh)))
                     :span (* (the sw) (rekha-scale (/ (+ (the-child index) 0.5) (float (the spire-tiers)))))
                     :height (the dh)
                     :sandstone (the sandstone) :highlight (the warm-stone))
   ;; Upper clustered Urushringa sub-spires (4 cardinal faces, 72% height)
   (urushringas-upper :type 'urushringa-spire :sequence (:size 4)
                      :cx (+ (the sanctum-x) (case (the-child index) (0 4.8) (1 -4.8) (t 0.0)))
                      :cy (case (the-child index) (2 4.8) (3 -4.8) (t 0.0))
                      :z-base (+ (the shikhara-base-z) (* 0.08 (the sh)))
                      :width (* 0.44 (the sw)) :height (* 0.66 (the sh)) :tiers 9)
   ;; Lower clustered Urushringa sub-spires (4 cardinal faces, 42% height)
   (urushringas-lower :type 'urushringa-spire :sequence (:size 4)
                      :cx (+ (the sanctum-x) (case (the-child index) (0 6.2) (1 -6.2) (t 0.0)))
                      :cy (case (the-child index) (2 6.2) (3 -6.2) (t 0.0))
                      :z-base (the shikhara-base-z)
                      :width (* 0.30 (the sw)) :height (* 0.40 (the sh)) :tiers 7)
   ;; Griva neck drum, deeply fluted 24-rib Amalaka crown, and golden Kalasha
   (griva-neck :type 'cylinder-solid
               :center (make-point (the sanctum-x) 0 (+ (the shikhara-top-z) 0.65))
               :orientation (alignment :rear (make-vector 0 0 1))
               :length 1.4 :radius (the neck-r)
               :display-controls (list :color (the deep-stone) :shininess 0.32))
   (main-amalaka :type 'fluted-amalaka
                 :cx (the sanctum-x) :cy 0 :z-base (+ (the shikhara-top-z) 1.2)
                 :radius (the amalaka-r) :height (the amalaka-h) :rib-count (the amalaka-ribs))
   (main-kalasha :type 'golden-kalasha
                 :cx (the sanctum-x) :cy 0
                 :z-base (+ (the shikhara-top-z) 1.2 (the amalaka-h))
                 :scale (* 0.38 (the sw)))
   ;; ---- 4. Pillared Mandapa Colonnade Hall & Phamsana Corbeled Roof ----
   (mandapa-floor :type 'box
                  :center (make-point (the mandapa-x) 0 (+ (the ph) 0.35))
                  :width (+ (the mandapa-length) 1.0) :length 11.4 :height 0.70
                  :display-controls (list :color (the warm-stone) :shininess 0.38))
   (mandapa-pillars :type 'cylinder-solid :sequence (:size 14)
                    :center (let ((p (nth (the-child index) (the pillar-coords))))
                              (make-point (first p) (second p) (+ (the ph) 3.0)))
                    :orientation (alignment :rear (make-vector 0 0 1))
                    :length 4.8 :radius 0.42
                    :display-controls (list :color (the warm-stone) :shininess 0.44))
   (mandapa-capitals :type 'box :sequence (:size 14)
                     :center (let ((p (nth (the-child index) (the pillar-coords))))
                               (make-point (first p) (second p) (+ (the ph) 5.5)))
                     :width 1.35 :length 1.35 :height 0.55
                     :display-controls (list :color (the terracotta) :shininess 0.45))
   (mandapa-entablature :type 'box
                        :center (make-point (the mandapa-x) 0 (+ (the ph) 6.1))
                        :width (+ (the mandapa-length) 0.4) :length 11.2 :height 0.85
                        :display-controls (list :color (the sandstone) :shininess 0.38))
   ;; 7-tier corbeled Phamsana pyramidal roof over the Mandapa
   (phamsana-tiers :type 'box :sequence (:size 7)
                   :center (make-point (the mandapa-x) 0
                                       (+ (the ph) 6.95 (* (the-child index) 0.92)))
                   :width (* (+ (the mandapa-length) 0.2) (- 1.0 (* 0.115 (the-child index))))
                   :length (* 11.0 (- 1.0 (* 0.115 (the-child index))))
                   :height 0.72
                   :display-controls (list :color (if (evenp (the-child index))
                                                      (the warm-stone)
                                                      (the terracotta))
                                           :shininess 0.42))
   (mandapa-amalaka :type 'fluted-amalaka
                    :cx (the mandapa-x) :cy 0 :z-base (+ (the ph) 13.3)
                    :radius 1.45 :height 0.85 :rib-count 16)
   (mandapa-kalasha :type 'golden-kalasha
                    :cx (the mandapa-x) :cy 0 :z-base (+ (the ph) 14.15)
                    :scale 1.85)
   ;; ---- 5. Four Corner Panchayatana Miniature Shrines ----
   (corner-shrines :type 'urushringa-spire :sequence (:size 4)
                   :cx (first (nth (the-child index) (the corner-shrine-coords)))
                   :cy (second (nth (the-child index) (the corner-shrine-coords)))
                   :z-base (the ph) :width 3.2 :height 8.4 :tiers 7)))
