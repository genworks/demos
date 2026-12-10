;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; General 2D planar polygon and closed triangle-mesh helpers.

(in-package :swiss-watch-cal431)

(defun hypot-xy (x y)
  "Euclidean norm of planar vector (X, Y)."
  (sqrt (+ (* x x) (* y y))))

(defun polygon-area-2d (pts)
  "Signed area of 2D polygon PTS (positive for counter-clockwise winding)."
  (let ((n (length pts))
        (a 0.0))
    (dotimes (i n (* 0.5 a))
      (let ((p (nth i pts))
            (q (nth (mod (1+ i) n) pts)))
        (incf a (- (* (first p) (second q))
                   (* (second p) (first q))))))))

(defun cross-2d (a b c)
  "Signed 2D cross product (B - A) x (C - A)."
  (- (* (- (first b) (first a)) (- (second c) (second a)))
     (* (- (second b) (second a)) (- (first c) (first a)))))

(defun point-in-triangle-2d-p (p a b c)
  "True when 2D point P lies inside or on the boundary of CCW triangle A-B-C."
  (let ((c1 (cross-2d a b p))
        (c2 (cross-2d b c p))
        (c3 (cross-2d c a p))
        (eps -1.0e-9))
    (and (>= c1 eps) (>= c2 eps) (>= c3 eps))))

(defun ear-clip-polygon-2d (raw-pts)
  "Triangulate simple planar polygon RAW-PTS by ear clipping.
Returns (values ccw-vertices triangle-index-triples)."
  (let* ((area (polygon-area-2d raw-pts))
         (ccw (if (minusp area) (reverse raw-pts) raw-pts))
         (n (length ccw))
         (idx (loop for i from 0 below n collect i))
         (tris '())
         (guard 0))
    (loop while (and (> (length idx) 3) (< guard 1000)) do
      (incf guard)
      (let ((m (length idx))
            (clipped nil))
        (dotimes (k m)
          (let* ((i0 (nth (mod (+ k m -1) m) idx))
                 (i1 (nth k idx))
                 (i2 (nth (mod (1+ k) m) idx))
                 (p0 (nth i0 ccw))
                 (p1 (nth i1 ccw))
                 (p2 (nth i2 ccw)))
            (when (> (cross-2d p0 p1 p2) 1.0e-9)
              (let ((ok t))
                (dolist (j idx)
                  (when (and (/= j i0) (/= j i1) (/= j i2)
                             (point-in-triangle-2d-p (nth j ccw) p0 p1 p2))
                    (setq ok nil)
                    (return)))
                (when ok
                  (push (list i0 i1 i2) tris)
                  (setq idx (remove i1 idx :count 1 :test #'=))
                  (setq clipped t)
                  (return))))))
        (unless clipped
          (return))))
    (when (= (length idx) 3)
      (push (list (first idx) (second idx) (third idx)) tris))
    (values ccw (nreverse tris))))

(defun inset-polygon-ccw-2d (ccw dist)
  "Offset CCW planar polygon CCW inward by DIST with miter clamping."
  (if (<= dist 1.0e-6)
      ccw
      (let ((n (length ccw))
            (out '()))
        (dotimes (i n (nreverse out))
          (let* ((p0 (nth (mod (+ i n -1) n) ccw))
                 (p1 (nth i ccw))
                 (p2 (nth (mod (1+ i) n) ccw))
                 (e1x (- (first p1) (first p0)))
                 (e1y (- (second p1) (second p0)))
                 (l1 (max 1.0e-9 (hypot-xy e1x e1y)))
                 (n1x (- (/ e1y l1)))
                 (n1y (/ e1x l1))
                 (e2x (- (first p2) (first p1)))
                 (e2y (- (second p2) (second p1)))
                 (l2 (max 1.0e-9 (hypot-xy e2x e2y)))
                 (n2x (- (/ e2y l2)))
                 (n2y (/ e2x l2))
                 (bx (+ n1x n2x))
                 (by (+ n1y n2y))
                 (bl (hypot-xy bx by)))
            (if (< bl 1.0e-4)
                (push (list (+ (first p1) (* dist n1x))
                            (+ (second p1) (* dist n1y)))
                      out)
                (let* ((ux (/ bx bl))
                       (uy (/ by bl))
                       (denom (max 0.45 (+ (* ux n1x) (* uy n1y))))
                       (d (min (* 2.2 dist) (/ dist denom))))
                  (push (list (+ (first p1) (* d ux))
                              (+ (second p1) (* d uy)))
                        out))))))))

(defun merge-mesh-data (parts)
  "Merge a list of (vertices-list triangles-list) pairs into one indexed mesh."
  (let ((verts '())
        (tris '())
        (voff 0))
    (dolist (part parts)
      (let ((pv (first part))
            (pt (second part)))
        (dolist (v pv) (push v verts))
        (dolist (tr pt)
          (push (list (+ voff (first tr))
                      (+ voff (second tr))
                      (+ voff (third tr)))
                tris))
        (incf voff (length pv))))
    (list (nreverse verts) (nreverse tris))))

(defun finalize-mesh-data (verts tris)
  "Convert list vertex/triangle pairs into simple-vectors."
  (list (coerce verts 'simple-vector)
        (coerce tris 'simple-vector)))

(defun transform-mesh-vertices (object raw-vertices &optional (scale 1.0) (z-offset 0.0))
  "Convert RAW-VERTICES ((x y z) ...) using SCALE, Z-OFFSET, and OBJECT local-to-global."
  (let* ((sc (float scale 1.0))
         (dz (float z-offset 1.0))
         (o (the-object object (local-to-global (make-point 0.0 0.0 0.0))))
         (px (the-object object (local-to-global (make-point 1.0 0.0 0.0))))
         (py (the-object object (local-to-global (make-point 0.0 1.0 0.0))))
         (pz (the-object object (local-to-global (make-point 0.0 0.0 1.0))))
         (ox (float (get-x o) 1.0))
         (oy (float (get-y o) 1.0))
         (oz (float (get-z o) 1.0))
         (uxx (- (float (get-x px) 1.0) ox))
         (uxy (- (float (get-y px) 1.0) oy))
         (uxz (- (float (get-z px) 1.0) oz))
         (vyx (- (float (get-x py) 1.0) ox))
         (vyy (- (float (get-y py) 1.0) oy))
         (vyz (- (float (get-z py) 1.0) oz))
         (wzx (- (float (get-x pz) 1.0) ox))
         (wzy (- (float (get-y pz) 1.0) oy))
         (wzz (- (float (get-z pz) 1.0) oz))
         (identity? (<= (max (abs ox) (abs oy) (abs oz)
                             (abs (- uxx 1.0)) (abs uxy) (abs uxz)
                             (abs vyx) (abs (- vyy 1.0)) (abs vyz)
                             (abs wzx) (abs wzy) (abs (- wzz 1.0)))
                        1.0e-12))
         (n (length raw-vertices))
         (out (make-array n)))
    (dotimes (i n out)
      (let* ((raw (elt raw-vertices i))
             (x (* sc (float (first raw) 1.0)))
             (y (* sc (float (second raw) 1.0)))
             (z (* sc (+ (float (third raw) 1.0) dz))))
        (setf (aref out i)
              (if identity?
                  (make-point x y z)
                  (make-point (+ ox (* x uxx) (* y vyx) (* z wzx))
                              (+ oy (* x uxy) (* y vyy) (* z wzy))
                              (+ oz (* x uxz) (* y vyz) (* z wzz)))))))))
