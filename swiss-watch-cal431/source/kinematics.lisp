;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Movement timing relationships and declarative WebGL2 kinematics specs.

(in-package :swiss-watch-cal431)

(defun compute-beat-hz (beat-rate-vph regulator-trim)
  "Effective balance oscillation frequency in Hz from VPH and regulator trim."
  (* (/ (max 3600.0 (min 72000.0 (float beat-rate-vph 1.0))) 7200.0)
     (+ 1.0 (* 0.045 (float regulator-trim 1.0)))))

(defun compute-crown-hz (winding-speed-rpm)
  "Crown wheel rotation rate in Hz from winding speed in rpm."
  (/ (max 0.0 (float winding-speed-rpm 1.0)) 60.0))

(defun compute-ratchet-hz (crown-hz)
  "Meshed ratchet wheel rate in Hz (22-tooth crown to 42-tooth ratchet)."
  (- (* (float crown-hz 1.0) (/ 22.0 42.0))))

(defun compute-regulator-angle-deg (regulator-trim)
  "Regulator pointer angle in degrees across the balance cock index scale."
  (+ -28.0 (* 2.8 (float regulator-trim 1.0))))

(defun scaled-point-list (x y z &optional (scale 1.0) (z-offset 0.0))
  "Return a 3-element coordinate list scaled by SCALE with vertical Z-OFFSET."
  (let ((sc (float scale 1.0)))
    (list (* sc (float x 1.0))
          (* sc (float y 1.0))
          (* sc (+ (float z 1.0) (float z-offset 1.0))))))

(defun spin-kinematics (pivot axis hz)
  "Continuous rotation specification plist."
  (list :mode :spin :pivot pivot :axis axis :hz (float hz 1.0)))

(defun tick-kinematics (pivot axis hz steps-per-rev step-ratio duty)
  "Escapement-stepped rotation specification plist."
  (list :mode :tick
        :pivot pivot
        :axis axis
        :hz (float hz 1.0)
        :steps-per-rev (float steps-per-rev 1.0)
        :step-ratio (float step-ratio 1.0)
        :duty (float duty 1.0)))

(defun oscillate-kinematics (pivot axis hz amplitude-deg &optional (phase-deg 0.0))
  "Sinusoidal oscillation specification plist."
  (list :mode :oscillate
        :pivot pivot
        :axis axis
        :hz (float hz 1.0)
        :amplitude-deg (float amplitude-deg 1.0)
        :phase-deg (float phase-deg 1.0)))
