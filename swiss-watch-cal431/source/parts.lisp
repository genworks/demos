;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Parametric horological mesh-solid building blocks following Navarupa conventions.

(in-package :swiss-watch-cal431)

;;; ---------------------------------------------------------------------------
;;; 1. Beveled Plate
;;; ---------------------------------------------------------------------------

(defun %build-beveled-plate-mesh (polygon z0 z1 &optional (bevel 0.06))
  "Build a closed triangle mesh for a beveled planar plate over POLYGON from Z0 to Z1."
  (multiple-value-bind (ccw cap-tris) (ear-clip-polygon-2d polygon)
    (let* ((n (length ccw))
           (b (min (float bevel 1.0) (* 0.35 (- (float z1 1.0) (float z0 1.0)))))
           (zm (- (float z1 1.0) b))
           (top-pts (if (> b 1.0e-5) (inset-polygon-ccw-2d ccw b) ccw))
           (verts '())
           (tris '()))
      (dolist (p ccw) (push (list (first p) (second p) (float z0 1.0)) verts))
      (dolist (p ccw) (push (list (first p) (second p) zm) verts))
      (dolist (p top-pts) (push (list (first p) (second p) (float z1 1.0)) verts))
      (setq verts (nreverse verts))
      (dolist (tr cap-tris)
        (push (list (first tr) (third tr) (second tr)) tris))
      (dotimes (i n)
        (let* ((j (mod (1+ i) n))
               (b0 i) (b1 j)
               (m0 (+ n i)) (m1 (+ n j))
               (t0 (+ (* 2 n) i)) (t1 (+ (* 2 n) j)))
          (push (list b0 b1 m1) tris)
          (push (list b0 m1 m0) tris)
          (when (> b 1.0e-5)
            (push (list m0 m1 t1) tris)
            (push (list m0 t1 t0) tris))))
      (let ((top-off (if (> b 1.0e-5) (* 2 n) n)))
        (dolist (tr cap-tris)
          (push (list (+ top-off (first tr))
                      (+ top-off (second tr))
                      (+ top-off (third tr)))
                tris)))
      (list verts (nreverse tris)))))

(define-object beveled-plate (mesh-solid)
  :documentation (:description "Faceted closed plate with a beveled top rim extruded from a 2D polygon.")
  :input-slots
  (("List of 2D outline points ((x y) ...)." polygon nil)
   ("Base Z coordinate." z0 0.0)
   ("Top Z coordinate." z1 1.0)
   ("Top bevel chamfer distance." bevel 0.06)
   ("Uniform geometric scale factor." scale 1.0)
   ("Vertical Z offset in movement frame." z-offset 0.0))
  :computed-slots
  ((%mesh% (%build-beveled-plate-mesh (the polygon) (the z0) (the z1) (the bevel)))
   (vertices (transform-mesh-vertices self (first (the %mesh%)) (the scale) (the z-offset)))
   (triangles (coerce (second (the %mesh%)) 'simple-vector))))

;;; ---------------------------------------------------------------------------
;;; 2. Contour Wall (Inset Annular Wall Following Arbitrary Outer Polygon)
;;; ---------------------------------------------------------------------------

(defun %build-contour-wall-mesh (outer-polygon wall-thickness z0 z1)
  "Build a closed annular wall by insetting CCW OUTER-POLYGON by WALL-THICKNESS."
  (let* ((inner (inset-polygon-ccw-2d outer-polygon (float wall-thickness 1.0)))
         (segs (length outer-polygon))
         (zf0 (float z0 1.0))
         (zf1 (float z1 1.0))
         (verts (loop for p in outer-polygon
                      for q in inner
                      nconc (list (list (first p) (second p) zf0)
                                  (list (first p) (second p) zf1)
                                  (list (first q) (second q) zf0)
                                  (list (first q) (second q) zf1))))
         (tris '()))
    (dotimes (i segs)
      (let* ((j (mod (1+ i) segs))
             (o0 (* 4 i)) (o1 (* 4 j))
             (o0t (+ o0 1)) (o1t (+ o1 1))
             (i0 (+ o0 2)) (i1 (+ o1 2))
             (i0t (+ o0 3)) (i1t (+ o1 3)))
        (push (list o0 o1 o1t) tris) (push (list o0 o1t o0t) tris)
        (push (list i1 i0 i0t) tris) (push (list i1 i0t i1t) tris)
        (push (list i0t o0t o1t) tris) (push (list i0t o1t i1t) tris)
        (push (list o0 i0 i1) tris) (push (list o0 i1 o1) tris)))
    (list verts (nreverse tris))))

(define-object contour-wall (mesh-solid)
  :documentation (:description "Closed perimeter wall extruded vertically between an outer contour and its inward offset.")
  :input-slots
  (("CCW outer polygon points ((x y) ...)." polygon nil)
   ("Radial inward wall thickness." wall-thickness 0.62)
   ("Base Z coordinate." z0 1.04)
   ("Top Z coordinate." z1 1.34)
   ("Uniform geometric scale factor." scale 1.0)
   ("Vertical Z offset in movement frame." z-offset 0.0))
  :computed-slots
  ((%mesh% (%build-contour-wall-mesh (the polygon) (the wall-thickness) (the z0) (the z1)))
   (vertices (transform-mesh-vertices self (first (the %mesh%)) (the scale) (the z-offset)))
   (triangles (coerce (second (the %mesh%)) 'simple-vector))))

;;; ---------------------------------------------------------------------------
;;; 3. Beveled Disk & 4. Beveled Bar
;;; ---------------------------------------------------------------------------

(defun %build-beveled-disk-mesh (cx cy z0 z1 radius segments)
  "Build a closed beveled cylindrical disk mesh centered at (CX, CY)."
  (let* ((r (float radius 1.0))
         (zf0 (float z0 1.0))
         (zf1 (float z1 1.0))
         (pts (loop for i below segments
                    for ang = (* 2.0 pi (/ i segments))
                    collect (list (+ (float cx 1.0) (* r (cos ang)))
                                  (+ (float cy 1.0) (* r (sin ang)))))))
    (%build-beveled-plate-mesh pts zf0 zf1 (* 0.15 (- zf1 zf0)))))

(define-object beveled-disk (mesh-solid)
  :documentation (:description "Closed cylindrical disk with top edge bevel.")
  :input-slots
  (("Center X coordinate." cx 0.0)
   ("Center Y coordinate." cy 0.0)
   ("Base Z coordinate." z0 0.0)
   ("Top Z coordinate." z1 1.0)
   ("Disk radius." radius 1.0)
   ("Circumferential segments." segments 16)
   ("Uniform geometric scale factor." scale 1.0)
   ("Vertical Z offset in movement frame." z-offset 0.0))
  :computed-slots
  ((%mesh% (%build-beveled-disk-mesh (the cx) (the cy) (the z0) (the z1) (the radius) (the segments)))
   (vertices (transform-mesh-vertices self (first (the %mesh%)) (the scale) (the z-offset)))
   (triangles (coerce (second (the %mesh%)) 'simple-vector))))

(defun %build-beveled-bar-mesh (x0 y0 x1 y1 z0 z1 width &optional bevel)
  "Build a closed rectangular beveled bar from (X0, Y0) to (X1, Y1)."
  (let* ((dx (- (float x1 1.0) (float x0 1.0)))
         (dy (- (float y1 1.0) (float y0 1.0)))
         (l (max 1.0e-9 (hypot-xy dx dy)))
         (nx (- (/ dy l)))
         (ny (/ dx l))
         (hw (* 0.5 (float width 1.0)))
         (zf0 (float z0 1.0))
         (zf1 (float z1 1.0))
         (b (if bevel (float bevel 1.0) (* 0.15 (- zf1 zf0)))))
    (%build-beveled-plate-mesh
     (list (list (+ (float x0 1.0) (* (- hw) nx)) (+ (float y0 1.0) (* (- hw) ny)))
           (list (+ (float x1 1.0) (* (- hw) nx)) (+ (float y1 1.0) (* (- hw) ny)))
           (list (+ (float x1 1.0) (* hw nx))     (+ (float y1 1.0) (* hw ny)))
           (list (+ (float x0 1.0) (* hw nx))     (+ (float y0 1.0) (* hw ny))))
     zf0 zf1 b)))

(define-object beveled-bar (mesh-solid)
  :documentation (:description "Closed beveled rectangular bar between two 2D endpoints.")
  :input-slots
  (("Start X." x0 0.0)
   ("Start Y." y0 0.0)
   ("End X." x1 1.0)
   ("End Y." y1 0.0)
   ("Base Z coordinate." z0 0.0)
   ("Top Z coordinate." z1 1.0)
   ("Bar width." width 0.2)
   ("Optional bevel override." bevel nil)
   ("Uniform geometric scale factor." scale 1.0)
   ("Vertical Z offset in movement frame." z-offset 0.0))
  :computed-slots
  ((%mesh% (%build-beveled-bar-mesh (the x0) (the y0) (the x1) (the y1)
                                    (the z0) (the z1) (the width) (the bevel)))
   (vertices (transform-mesh-vertices self (first (the %mesh%)) (the scale) (the z-offset)))
   (triangles (coerce (second (the %mesh%)) 'simple-vector))))

;;; ---------------------------------------------------------------------------
;;; 5. Gear Wheel (Solid Toothed Wheel or Open Spoked Rim + Hub)
;;; ---------------------------------------------------------------------------

(defun %build-gear-wheel-mesh (cx cy z0 z1 teeth r-root r-tip
                               &key (phase-deg 0.0) (r-hub 0.0) (spokes 0) (r-rim 0.0))
  "Build a closed horological gear mesh (solid beveled disc or open spoked rim)."
  (let* ((fcx (float cx 1.0))
         (fcy (float cy 1.0))
         (zf0 (float z0 1.0))
         (zf1 (float z1 1.0))
         (fr-root (float r-root 1.0))
         (fr-tip (float r-tip 1.0))
         (fr-hub (float r-hub 1.0))
         (fr-rim (float r-rim 1.0))
         (phase (* (float phase-deg 1.0) (/ pi 180.0)))
         (dt (/ (* 2.0 pi) teeth))
         (pts (loop for k below teeth
                    for a0 = (+ phase (* k dt))
                    for t1 = (+ a0 (* 0.16 dt))
                    for t2 = (+ a0 (* 0.30 dt))
                    for t3 = (+ a0 (* 0.56 dt))
                    for t4 = (+ a0 (* 0.70 dt))
                    nconc (list (list (+ fcx (* fr-root (cos t1))) (+ fcy (* fr-root (sin t1))))
                                (list (+ fcx (* fr-tip (cos t2)))  (+ fcy (* fr-tip (sin t2))))
                                (list (+ fcx (* fr-tip (cos t3)))  (+ fcy (* fr-tip (sin t3))))
                                (list (+ fcx (* fr-root (cos t4))) (+ fcy (* fr-root (sin t4)))))))
         (parts '()))
    (cond
      ((and (> spokes 0) (> fr-rim 0.0) (> fr-hub 0.0))
       (let* ((ring-segs (max (* teeth 2) 36))
              (nv (length pts))
              (dz (- zf1 zf0))
              (zr0 (+ zf0 (* 0.08 dz)))
              (zr1 (- zf1 (* 0.08 dz)))
              (verts (loop for op in pts
                           for ang = (atan (- (second op) fcy) (- (first op) fcx))
                           for ipx = (+ fcx (* fr-rim (cos ang)))
                           for ipy = (+ fcy (* fr-rim (sin ang)))
                           nconc (list (list (first op) (second op) zr0)
                                       (list (first op) (second op) zr1)
                                       (list ipx ipy zr0)
                                       (list ipx ipy zr1))))
              (tris '()))
         (dotimes (i nv)
           (let* ((j (mod (1+ i) nv))
                  (o0 (* 4 i)) (o1 (* 4 j))
                  (o0t (+ o0 1)) (o1t (+ o1 1))
                  (i0 (+ o0 2)) (i1 (+ o1 2))
                  (i0t (+ o0 3)) (i1t (+ o1 3)))
             (push (list o0 o1 o1t) tris) (push (list o0 o1t o0t) tris)
             (push (list i1 i0 i0t) tris) (push (list i1 i0t i1t) tris)
             (push (list i0t o0t o1t) tris) (push (list i0t o1t i1t) tris)
             (push (list o0 i0 i1) tris) (push (list o0 i1 o1) tris)))
         (push (list verts (nreverse tris)) parts)
         (push (%build-beveled-disk-mesh fcx fcy (- zf0 (* 0.15 dz)) (+ zf1 (* 0.25 dz))
                                         fr-hub (max 16 (min 24 ring-segs)))
               parts)
         (let ((w (* 0.55 (min 0.24 (* 0.35 fr-hub)))))
           (dotimes (s spokes)
             (let* ((ang (* 2.0 pi (/ s spokes)))
                    (ca (cos ang)) (sa (sin ang))
                    (r-a (+ fr-hub 0.004))
                    (r-b (- fr-rim 0.004)))
               (push (%build-beveled-bar-mesh (+ fcx (* r-a ca)) (+ fcy (* r-a sa))
                                              (+ fcx (* r-b ca)) (+ fcy (* r-b sa))
                                              zf0 zf1 (* 2.0 w) 0.02)
                     parts))))
         (merge-mesh-data parts)))
      (t
       (%build-beveled-plate-mesh pts zf0 zf1 (* 0.14 (- zf1 zf0)))))))

(define-object gear-wheel (mesh-solid)
  :documentation (:description "Closed horological gear wheel, solid or spoked open rim.")
  :input-slots
  (("Center X coordinate." cx 0.0)
   ("Center Y coordinate." cy 0.0)
   ("Base Z coordinate." z0 0.0)
   ("Top Z coordinate." z1 0.3)
   ("Tooth count." teeth 24)
   ("Root circle radius." r-root 1.0)
   ("Tip circle radius." r-tip 1.2)
   ("Initial tooth phase in degrees." phase-deg 0.0)
   ("Center hub radius (0 for solid gear)." r-hub 0.0)
   ("Spoke count (0 for solid gear)." spokes 0)
   ("Inner rim radius for spoked gear." r-rim 0.0)
   ("Uniform geometric scale factor." scale 1.0)
   ("Vertical Z offset in movement frame." z-offset 0.0))
  :computed-slots
  ((%mesh% (%build-gear-wheel-mesh (the cx) (the cy) (the z0) (the z1)
                                   (the teeth) (the r-root) (the r-tip)
                                   :phase-deg (the phase-deg) :r-hub (the r-hub)
                                   :spokes (the spokes) :r-rim (the r-rim)))
   (vertices (transform-mesh-vertices self (first (the %mesh%)) (the scale) (the z-offset)))
   (triangles (coerce (second (the %mesh%)) 'simple-vector))))

;;; ---------------------------------------------------------------------------
;;; 6. Slotted Screw
;;; ---------------------------------------------------------------------------

(defun %build-slotted-screw-mesh (cx cy z0 z1 radius &optional (slot-deg 32.0))
  "Build a closed cheese-head movement screw with diametric screwdriver slot."
  (let* ((fcx (float cx 1.0))
         (fcy (float cy 1.0))
         (zf0 (float z0 1.0))
         (zf1 (float z1 1.0))
         (fr (float radius 1.0))
         (ang (* (float slot-deg 1.0) (/ pi 180.0)))
         (nx (- (sin ang)))
         (ny (cos ang))
         (w (* 0.19 fr))
         (zs (+ zf0 (* 0.48 (- zf1 zf0))))
         (bevel (* 0.18 (- zf1 zs))))
    (merge-mesh-data
     (list (%build-beveled-disk-mesh fcx fcy zf0 zs fr 18)
           (%build-beveled-plate-mesh
            (loop for i from 0 to 12
                  for th = (+ ang (* pi (/ i 12.0)))
                  collect (list (+ fcx (* 0.94 fr (cos th)) (* w nx))
                                (+ fcy (* 0.94 fr (sin th)) (* w ny))))
            zs zf1 bevel)
           (%build-beveled-plate-mesh
            (loop for i from 0 to 12
                  for th = (+ ang pi (* pi (/ i 12.0)))
                  collect (list (+ fcx (* 0.94 fr (cos th)) (* (- w) nx))
                                (+ fcy (* 0.94 fr (sin th)) (* (- w) ny))))
            zs zf1 bevel)))))

(define-object slotted-screw (mesh-solid)
  :documentation (:description "Closed slotted watch movement screw head.")
  :input-slots
  (("Center X coordinate." cx 0.0)
   ("Center Y coordinate." cy 0.0)
   ("Base Z coordinate." z0 2.0)
   ("Top Z coordinate." z1 2.2)
   ("Head radius." radius 0.36)
   ("Slot orientation angle in degrees." slot-deg 32.0)
   ("Uniform geometric scale factor." scale 1.0)
   ("Vertical Z offset in movement frame." z-offset 0.0))
  :computed-slots
  ((%mesh% (%build-slotted-screw-mesh (the cx) (the cy) (the z0) (the z1) (the radius) (the slot-deg)))
   (vertices (transform-mesh-vertices self (first (the %mesh%)) (the scale) (the z-offset)))
   (triangles (coerce (second (the %mesh%)) 'simple-vector))))

;;; ---------------------------------------------------------------------------
;;; 7. Hairspring Spiral Ribbon
;;; ---------------------------------------------------------------------------

(defun %build-hairspring-mesh (cx cy z0 z1 r0 r1 turns thick samples)
  "Build a closed Archimedean spiral ribbon mesh for a balance hairspring."
  (let* ((fcx (float cx 1.0))
         (fcy (float cy 1.0))
         (zf0 (float z0 1.0))
         (zf1 (float z1 1.0))
         (fr0 (float r0 1.0))
         (fr1 (float r1 1.0))
         (fturns (float turns 1.0))
         (fthick (float thick 1.0))
         (pts-in (loop for i to samples
                       for u = (/ (float i 1.0) samples)
                       for ang = (* fturns 2.0 pi u)
                       for r = (- (+ fr0 (* (- fr1 fr0) u)) (* 0.5 fthick))
                       collect (list (+ fcx (* r (cos ang))) (+ fcy (* r (sin ang))))))
         (pts-out (loop for i to samples
                        for u = (/ (float i 1.0) samples)
                        for ang = (* fturns 2.0 pi u)
                        for r = (+ (+ fr0 (* (- fr1 fr0) u)) (* 0.5 fthick))
                        collect (list (+ fcx (* r (cos ang))) (+ fcy (* r (sin ang))))))
         (verts (loop for pi0 in pts-in
                      for po0 in pts-out
                      nconc (list (list (first po0) (second po0) zf0)
                                  (list (first po0) (second po0) zf1)
                                  (list (first pi0) (second pi0) zf0)
                                  (list (first pi0) (second pi0) zf1))))
         (tris '()))
    (dotimes (i samples)
      (let* ((j (1+ i))
             (o0 (* 4 i)) (o1 (* 4 j))
             (o0t (+ o0 1)) (o1t (+ o1 1))
             (i0 (+ o0 2)) (i1 (+ o1 2))
             (i0t (+ o0 3)) (i1t (+ o1 3)))
        (push (list o0 o1 o1t) tris) (push (list o0 o1t o0t) tris)
        (push (list i1 i0 i0t) tris) (push (list i1 i0t i1t) tris)
        (push (list i0t o0t o1t) tris) (push (list i0t o1t i1t) tris)
        (push (list o0 i0 i1) tris) (push (list o0 i1 o1) tris)))
    (push (list 0 1 3) tris) (push (list 0 3 2) tris)
    (let ((e (* 4 samples)))
      (push (list e (+ e 2) (+ e 3)) tris)
      (push (list e (+ e 3) (+ e 1)) tris))
    (list verts (nreverse tris))))

(define-object hairspring-coil (mesh-solid)
  :documentation (:description "Closed Archimedean spiral ribbon balance spring.")
  :input-slots
  (("Center X coordinate." cx 0.0)
   ("Center Y coordinate." cy 0.0)
   ("Base Z coordinate." z0 1.62)
   ("Top Z coordinate." z1 1.82)
   ("Inner spiral radius." r0 0.42)
   ("Outer spiral radius." r1 1.82)
   ("Spiral turns." turns 4.5)
   ("Blade radial thickness." thickness 0.08)
   ("Polyline sample count." samples 96)
   ("Uniform geometric scale factor." scale 1.0)
   ("Vertical Z offset in movement frame." z-offset 0.0))
  :computed-slots
  ((%mesh% (%build-hairspring-mesh (the cx) (the cy) (the z0) (the z1)
                                   (the r0) (the r1) (the turns) (the thickness) (the samples)))
   (vertices (transform-mesh-vertices self (first (the %mesh%)) (the scale) (the z-offset)))
   (triangles (coerce (second (the %mesh%)) 'simple-vector))))

;;; ---------------------------------------------------------------------------
;;; 8. Fluted Winding Stem & Crown
;;; ---------------------------------------------------------------------------

(defun %build-fluted-crown-mesh (base-x base-y base-z dir-x dir-y len r-crown flutes)
  "Build a closed fluted winding crown + stem extending along planar direction (DIR-X, DIR-Y)."
  (let* ((bx (float base-x 1.0))
         (by (float base-y 1.0))
         (bz (float base-z 1.0))
         (dx (float dir-x 1.0))
         (dy (float dir-y 1.0))
         (flen (float len 1.0))
         (rc (float r-crown 1.0))
         (dl (max 1.0e-9 (hypot-xy dx dy)))
         (ux (/ dx dl))
         (uy (/ dy dl))
         (px (- uy))
         (py ux)
         (nv (* 2 flutes))
         (ring-specs
          (list (cons -0.40 (lambda (i) (declare (ignore i)) 0.34))
                (cons  0.65 (lambda (i) (declare (ignore i)) 0.34))
                (cons  0.68 (lambda (i) (declare (ignore i)) 0.62))
                (cons  1.15 (lambda (i) (declare (ignore i)) 0.62))
                (cons  1.25 (lambda (i) (if (evenp i) rc (* 0.84 rc))))
                (cons (+ 1.25 (* 0.85 flen)) (lambda (i) (if (evenp i) (* 1.02 rc) (* 0.86 rc))))
                (cons (+ 1.25 flen) (lambda (i) (declare (ignore i)) (* 0.68 rc)))))
         (verts
          (loop for spec in ring-specs
                for s = (car spec)
                for r-mod = (cdr spec)
                nconc (loop for i below nv
                            for ang = (* 2.0 pi (/ i nv))
                            for rr = (funcall r-mod i)
                            for c = (cos ang) for si = (sin ang)
                            collect (list (+ bx (* s ux) (* rr c px))
                                          (+ by (* s uy) (* rr c py))
                                          (+ bz (* rr si))))))
         (tris '()))
    (dotimes (r 6)
      (let ((b0 (* r nv))
            (b1 (* (1+ r) nv)))
        (dotimes (i nv)
          (let ((j (mod (1+ i) nv)))
            (push (list (+ b0 i) (+ b0 j) (+ b1 j)) tris)
            (push (list (+ b0 i) (+ b1 j) (+ b1 i)) tris)))))
    (let ((c0 (length verts))
          (c1 (1+ (length verts)))
          (top-base (* 6 nv)))
      (setq verts (append verts
                          (list (list (+ bx (* -0.40 ux)) (+ by (* -0.40 uy)) bz)
                                (list (+ bx (* (+ 1.38 flen) ux))
                                      (+ by (* (+ 1.38 flen) uy))
                                      bz))))
      (dotimes (i nv)
        (let ((j (mod (1+ i) nv)))
          (push (list c0 j i) tris)
          (push (list c1 (+ top-base i) (+ top-base j)) tris))))
    (list verts (nreverse tris))))

(define-object fluted-crown (mesh-solid)
  :documentation (:description "Closed fluted winding stem and crown assembly.")
  :input-slots
  (("Stem base X coordinate." base-x -3.45)
   ("Stem base Y coordinate." base-y 5.20)
   ("Stem axis Z coordinate." base-z 1.58)
   ("Axial unit direction X." dir-x -0.34)
   ("Axial unit direction Y." dir-y 0.94)
   ("Crown axial length." length 1.40)
   ("Crown outer radius." radius 1.54)
   ("Circumferential flute count." flutes 24)
   ("Uniform geometric scale factor." scale 1.0)
   ("Vertical Z offset in movement frame." z-offset 0.0))
  :computed-slots
  ((%mesh% (%build-fluted-crown-mesh (the base-x) (the base-y) (the base-z)
                                     (the dir-x) (the dir-y)
                                     (the length) (the radius) (the flutes)))
   (vertices (transform-mesh-vertices self (first (the %mesh%)) (the scale) (the z-offset)))
   (triangles (coerce (second (the %mesh%)) 'simple-vector))))
