;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;;;
;;;; Parametric Final Drive & Open Bevel-Gear Differential
;;;; Solid-modeled toothed bevel pinion, crown ring gear, spider and side
;;;; gears, hollow differential carrier cage, bearings, and cornering kinematics.

(gdl:define-package :genworks.gallery.bevel-differential
  (:use :gdl :surf)
  (:export #:bevel-differential))

(in-package :genworks.gallery.bevel-differential)

(defun gear-point (back axis ref spin axial-dist radius)
  "Point on a conical gear at AXIAL-DIST from BACK along AXIS, RADIUS, SPIN angle."
  (translate-along-vector
   (translate-along-vector back axis axial-dist)
   (rotate-vector ref spin axis)
   radius))

(define-object bevel-gear (base-object)
  :input-slots
  (back-center axis ref (spin 0) teeth r-back r-front face-len
   (color '(0.80 0.62 0.28)) (specular '(0.96 0.88 0.64)) (shininess 0.72))
  :computed-slots
  ((tooth-depth-back (* 0.52 (/ (* 2 pi (the r-back)) (the teeth))))
   (tooth-depth-front (* 0.52 (/ (* 2 pi (the r-front)) (the teeth))))
   (root-back (max 2.0 (- (the r-back) (the tooth-depth-back))))
   (root-front (max 1.5 (- (the r-front) (the tooth-depth-front))))
   (back-profile-pts
    (let ((p (/ (* 2 pi) (the teeth))) (ro (the r-back)) (ri (the root-back)) res)
      (dotimes (i (the teeth))
        (let ((t0 (+ (the spin) (* i p))))
          (dolist (pair (list (list 0.08 ro) (list 0.42 ro) (list 0.58 ri) (list 0.92 ri)))
            (push (gear-point (the back-center) (the axis) (the ref)
                              (+ t0 (* (first pair) p)) 0.0 (second pair))
                  res))))
      (let ((pts (nreverse res))) (append pts (list (first pts))))))
   (front-profile-pts
    (let ((p (/ (* 2 pi) (the teeth))) (ro (the r-front)) (ri (the root-front)) res)
      (dotimes (i (the teeth))
        (let ((t0 (+ (the spin) (* i p))))
          (dolist (pair (list (list 0.08 ro) (list 0.42 ro) (list 0.58 ri) (list 0.92 ri)))
            (push (gear-point (the back-center) (the axis) (the ref)
                              (+ t0 (* (first pair) p)) (the face-len) (second pair))
                  res))))
      (let ((pts (nreverse res))) (append pts (list (first pts))))))
   (volume (* (/ pi 3.0) (the face-len)
              (+ (* (the r-back) (the r-back))
                 (* (the r-back) (the r-front))
                 (* (the r-front) (the r-front))))))
  :objects
  ((tooth-flanks :type 'lofted-surface
                 :curves (list (the back-curve) (the front-curve))
                 :display-controls (list :color (the color)
                                         :specular-color (the specular)
                                         :shininess (the shininess)))
   (back-cap :type 'cylinder-solid
             :center (translate-along-vector (the back-center) (the axis) (* 0.14 (the face-len)))
             :orientation (alignment :rear (the axis))
             :length (* 0.28 (the face-len))
             :radius (* 0.98 (the root-back))
             :display-controls (list :color (the color)
                                     :specular-color (the specular)
                                     :shininess (the shininess)))
   (core-cone :type 'cone-solid
              :center (translate-along-vector (the back-center) (the axis) (/ (the face-len) 2.0))
              :orientation (alignment :rear (the axis))
              :length (the face-len)
              :radius (the root-back) :radius-1 (the root-front) :radius-2 (the root-back)
              :display-controls (list :color (the color)
                                      :specular-color (the specular)
                                      :shininess (the shininess))))
  :hidden-objects
  ((back-curve :type 'b-spline-curve :control-points (the back-profile-pts) :degree 1)
   (front-curve :type 'b-spline-curve :control-points (the front-profile-pts) :degree 1)))

(define-object bevel-differential (base-object)
  :input-slots
  (("Drive pinion tooth count" pinion-teeth 11)
   ("Crown ring gear tooth count" ring-teeth 41)
   ("Ring gear pitch diameter, mm" ring-pitch-diameter 200)
   ("Differential side gear teeth" side-teeth 16)
   ("Differential spider pinion teeth" spider-teeth 10)
   ("Input shaft torque, N m" input-torque 300)
   ("Input shaft speed, rpm" input-speed 2000)
   ("Axle track width, mm" track 1550)
   ("Dynamic tire radius, mm" tire-radius 310)
   ("Pinion rotation state, deg" pinion-angle-deg 0)
   ("Cornering radius, m (+ left bend, 0 straight)" corner-radius-m 12)
   ("Half-shaft display reach from centerline, mm" shaft-end 215))

  :computed-slots
  ((final-drive-ratio (/ (the ring-teeth) (float (the pinion-teeth))))
   (cage-speed (/ (the input-speed) (the final-drive-ratio)))
   (split (if (zerop (the corner-radius-m)) 0
              (/ (/ (the track) 2000.0) (the corner-radius-m))))
   (left-shaft-speed (* (the cage-speed) (- 1 (the split))))
   (right-shaft-speed (* (the cage-speed) (+ 1 (the split))))
   (spider-speed (* (- (the right-shaft-speed) (the cage-speed))
                    (/ (the side-teeth) (float (the spider-teeth)))))
   (half-shaft-torque (/ (* (the input-torque) (the final-drive-ratio)) 2))
   (road-speed-kmh (* (the cage-speed) 2 pi (/ (the tire-radius) 1000.0) 60 (/ 1000.0)))
   (gear-volume (+ (the pinion volume) (the ring-gear volume)
                   (the side-gear-left volume) (the side-gear-right volume)
                   (the (spiders 0) volume) (the (spiders 1) volume)))
   (gear-mass-kg (* (the gear-volume) 7850 1e-9))
   (pinion-angle (degrees-to-radians (the pinion-angle-deg)))
   (cage-angle (/ (the pinion-angle) (the final-drive-ratio)))
   (left-angle (* (the cage-angle) (- 1 (the split))))
   (right-angle (* (the cage-angle) (+ 1 (the split))))
   (spider-angle (* (- (the right-angle) (the cage-angle))
                    (/ (the side-teeth) (float (the spider-teeth)))))
   (xv (the (:face-normal-vector :right)))
   (yv (the (:face-normal-vector :rear)))
   (neg-xv (the (:face-normal-vector :left)))
   (rp (/ (the ring-pitch-diameter) 2.0))
   (rpp (* (the rp) (/ (the pinion-teeth) (float (the ring-teeth)))))
   ;; Ring pitch-cone angle.  The pinion's is its complement, 90 deg -
   ;; gamma-r, so the pinion uses cos-gr and sin-gr where its own sine
   ;; and cosine would go (the spiders do the same with gamma-s).
   (gamma-r (atan (the ring-teeth) (the pinion-teeth)))
   (sin-gr (sin (the gamma-r)))
   (cos-gr (cos (the gamma-r)))
   (face-rp (* 0.13 (the ring-pitch-diameter)))
   (ring-back-x 45)
   (apex-x (- (the ring-back-x) (the rpp)))
   (rs 32.0)
   (rsp (* (the rs) (/ (the spider-teeth) (float (the side-teeth)))))
   (gamma-s (atan (the side-teeth) (the spider-teeth)))
   (sin-gs (sin (the gamma-s)))
   (cos-gs (cos (the gamma-s)))
   (face-s 12)
   (pin-dir (rotate-vector (the yv) (the cage-angle) (the xv)))
   (cage-r 50))

  :objects
  ((pinion :type 'bevel-gear
           :back-center (translate (the center) :right (the apex-x) :front (the rp))
           :axis (the yv) :ref (the xv) :spin (the pinion-angle)
           :teeth (the pinion-teeth) :r-back (the rpp)
           :r-front (- (the rpp) (* (the face-rp) (the cos-gr)))
           :face-len (* (the face-rp) (the sin-gr))
           :color '(0.88 0.68 0.22) :specular '(0.98 0.90 0.65) :shininess 0.78)
   (input-shaft :type 'cylinder
                :center (translate (the center) :right (the apex-x) :front (+ (the rp) 58))
                :orientation (alignment :rear (the yv))
                :length 116 :radius 14
                :display-controls (list :color '(0.54 0.60 0.67) :shininess 0.75
                                        :specular-color '(0.88 0.92 0.98)))
   (input-flange :type 'cylinder
                 :center (translate (the center) :right (the apex-x) :front (+ (the rp) 121))
                 :orientation (alignment :rear (the yv))
                 :length 10 :radius 42
                 :display-controls (list :color '(0.36 0.42 0.48) :shininess 0.65
                                         :specular-color '(0.80 0.85 0.90)))
   (ring-gear :type 'bevel-gear
              :back-center (translate (the center) :right (the ring-back-x))
              :axis (the neg-xv) :ref (the yv) :spin (- (the cage-angle))
              :teeth (the ring-teeth) :r-back (the rp)
              :r-front (- (the rp) (* (the face-rp) (the sin-gr)))
              :face-len (* (the face-rp) (the cos-gr))
              :color '(0.74 0.50 0.24) :specular '(0.95 0.80 0.58) :shininess 0.75)
   (side-gear-left :type 'bevel-gear
                   :back-center (translate (the center) :left (the rsp))
                   :axis (the xv) :ref (the yv) :spin (the left-angle)
                   :teeth (the side-teeth) :r-back (the rs)
                   :r-front (- (the rs) (* (the face-s) (the sin-gs)))
                   :face-len (* (the face-s) (the cos-gs))
                   :color '(0.82 0.46 0.24) :specular '(0.96 0.76 0.56) :shininess 0.76)
   (side-gear-right :type 'bevel-gear
                    :back-center (translate (the center) :right (the rsp))
                    :axis (the neg-xv) :ref (the yv) :spin (- (the right-angle))
                    :teeth (the side-teeth) :r-back (the rs)
                    :r-front (- (the rs) (* (the face-s) (the sin-gs)))
                    :face-len (* (the face-s) (the cos-gs))
                    :color '(0.82 0.46 0.24) :specular '(0.96 0.76 0.56) :shininess 0.76)
   (spiders :type 'bevel-gear :sequence (:size 2)
            :back-center (translate-along-vector (the center) (the pin-dir)
                                                 (if (zerop (the-child index)) (the rs) (- (the rs))))
            :axis (scalar*vector (if (zerop (the-child index)) -1 1) (the pin-dir))
            :ref (the xv) :spin (the spider-angle)
            :teeth (the spider-teeth) :r-back (the rsp)
            :r-front (- (the rsp) (* (the face-s) (the cos-gs)))
            :face-len (* (the face-s) (the sin-gs))
            :color '(0.78 0.24 0.20) :specular '(0.96 0.70 0.65) :shininess 0.72)
   (cross-pin :type 'cylinder :center (the center)
              :orientation (alignment :rear (the pin-dir))
              :length (* 2 (+ (the rs) 12)) :radius 6
              :display-controls (list :color '(0.82 0.86 0.90) :shininess 0.88
                                      :specular-color '(1.0 1.0 1.0)))
   (cage-bars :type 'box :sequence (:size 4)
              :center (let ((dir (rotate-vector-d (the pin-dir)
                                                  (+ 45.0 (* (the-child index) 90.0))
                                                  (the xv))))
                        (translate-along-vector (the center) dir (the cage-r)))
              :orientation (alignment :right (the xv)
                                      :top (rotate-vector-d (the pin-dir)
                                                            (+ 45.0 (* (the-child index) 90.0))
                                                            (the xv)))
              :width 90 :length 14 :height 8
              :display-controls (list :color '(0.28 0.48 0.68) :shininess 0.70
                                      :specular-color '(0.75 0.88 0.98)))
   (cage-plate-left-solid :type 'cylinder-solid :center (translate (the center) :left 48)
                          :orientation (alignment :rear (the xv))
                          :length 6 :radius 58 :inner-radius 24
                          :display-controls (list :color '(0.28 0.48 0.68) :shininess 0.70
                                                  :specular-color '(0.75 0.88 0.98)))
   (cage-flange-solid :type 'cylinder-solid :center (translate (the center) :right (+ (the ring-back-x) 4))
                      :orientation (alignment :rear (the xv))
                      :length 8 :radius (* 0.82 (the rp)) :inner-radius 24
                      :display-controls (list :color '(0.28 0.48 0.68) :shininess 0.70
                                              :specular-color '(0.75 0.88 0.98)))
   (ring-bolts :type 'cylinder :sequence (:size 8)
               :center (let ((dir (rotate-vector-d (the pin-dir)
                                                   (* (the-child index) 45.0)
                                                   (the xv))))
                         (translate-along-vector (translate (the center) :right (+ (the ring-back-x) 11))
                                                 dir (* 0.74 (the rp))))
               :orientation (alignment :rear (the xv))
               :length 7 :radius 5
               :display-controls (list :color '(0.80 0.84 0.88) :shininess 0.85))
   (cage-hubs-solid :type 'cylinder-solid :sequence (:size 2)
                    :center (translate (the center) :right (if (zerop (the-child index)) -64 72))
                    :orientation (alignment :rear (the xv))
                    :length (if (zerop (the-child index)) 26 30) :radius 24 :inner-radius 12
                    :display-controls (list :color '(0.28 0.48 0.68) :shininess 0.70))
   (bearings-solid :type 'cylinder-solid :sequence (:size 2)
                   :center (translate (the center) :right (if (zerop (the-child index)) -68 76))
                   :orientation (alignment :rear (the xv))
                   :length 16 :radius 38 :inner-radius 24
                   :display-controls (list :color '(0.82 0.86 0.90) :shininess 0.88
                                           :specular-color '(0.98 0.98 1.0)))
   (half-shafts :type 'cylinder :sequence (:size 2)
                :center (translate (the center)
                                   :right (* (if (zerop (the-child index)) -1 1)
                                             (/ (+ (the rsp) (the shaft-end)) 2)))
                :orientation (alignment :rear (the xv))
                :length (- (the shaft-end) (the rsp)) :radius 12
                :display-controls (list :color '(0.54 0.60 0.67) :shininess 0.78
                                        :specular-color '(0.88 0.92 0.98)))
   (wheel-flanges :type 'cylinder :sequence (:size 2)
                  :center (translate (the center)
                                     :right (* (if (zerop (the-child index)) -1 1)
                                               (+ (the shaft-end) 4)))
                  :orientation (alignment :rear (the xv))
                  :length 8 :radius 52
                  :display-controls (list :color '(0.32 0.38 0.44) :shininess 0.68))))
