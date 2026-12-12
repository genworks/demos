;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Interactive 3D X_ITE web framework for the ten flagship Gallery
;;;; parametric CAD and architecture models.

(in-package :showcase-demos)

(defparameter *showcase-source-dir*
  (let ((base (glisp:source-pathname)))
    (make-pathname :name nil :type nil :defaults base))
  "Directory containing the showcase model source files.")

(defparameter *source-cache* (make-hash-table :test #'equal)
  "Cache of model source strings keyed by filename, storing (write-date . text).")

;;; ------------------------------------------------------------------
;;; Modern-mode-safe symbol & feature detection
;;; ------------------------------------------------------------------

(defun find-symbol-ci (name package-designator)
  "Look up NAME in PACKAGE-DESIGNATOR across ANSI uppercase and modern lowercase images."
  (let ((pkg (find-package package-designator)))
    (when pkg
      (or (find-symbol (string-upcase name) pkg)
          (find-symbol (string-downcase name) pkg)))))

(defun geom-function (name)
  "Return the fbound symbol NAME in :geom-base, or NIL if unavailable."
  (let ((sym (find-symbol-ci name :geom-base)))
    (and sym (fboundp sym) sym)))

(defun stl-export-available? ()
  "True when this Gendl image carries native mesh STL export."
  (not (null (geom-function "STL-OCTETS"))))

(defun usd-export-available? ()
  "True when this Gendl image carries OpenUSD (.usda/.usdz) export."
  (and (or (geom-function "USD-STRING") (geom-function "WRITE-USD"))
       (or (geom-function "USDZ-OCTETS") (geom-function "WRITE-USDZ"))
       t))

(defun escape-html (text)
  "Escape HTML special characters for safe embedding in markup."
  (with-output-to-string (out)
    (loop for ch across (or text "")
          do (case ch
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (#\' (write-string "&#39;" out))
               (otherwise (write-char ch out))))))

(defun format-thousands (n)
  "Format integer N with US comma separators (e.g. 48,012)."
  (let* ((neg (< n 0))
         (digits (format nil "~d" (abs (round n))))
         (len (length digits)))
    (with-output-to-string (out)
      (when neg (write-char #\- out))
      (loop for i from 0 below len
            for rem = (- len i)
            do (when (and (> i 0) (zerop (mod rem 3)))
                 (write-char #\, out))
               (write-char (char digits i) out)))))

(defun read-source-file (filename)
  "Read showcase/source/FILENAME as UTF-8, cached by write-date."
  (let* ((path (merge-pathnames filename *showcase-source-dir*))
         (cached (gethash filename *source-cache*)))
    (cond
      ((probe-file path)
       (let ((mtime (or (file-write-date path) 0)))
         (if (and cached (eql (car cached) mtime))
             (cdr cached)
             (let ((text (uiop:read-file-string path :external-format :utf-8)))
               (setf (gethash filename *source-cache*) (cons mtime text))
               text))))
      (cached (cdr cached))
      (t (format nil ";; Source file ~a not found." filename)))))

(defun read-system-source (system-name)
  "Read ordered source/*.lisp files for sibling ASDF SYSTEM-NAME, cached by max write-date."
  (let* ((sys-dir (or (ignore-errors (asdf:system-source-directory system-name))
                      (let ((demos-root (uiop:pathname-parent-directory-pathname
                                         (uiop:pathname-parent-directory-pathname *showcase-source-dir*))))
                        (uiop:ensure-directory-pathname (merge-pathnames system-name demos-root)))))
         (order-file (and sys-dir (merge-pathnames "source/file-ordering.sexp" sys-dir)))
         (key (format nil "system:~a" system-name))
         (cached (gethash key *source-cache*)))
    (cond
      ((and order-file (probe-file order-file))
       (let* ((stems (with-open-file (in order-file :direction :input :external-format :utf-8)
                       (let ((*read-eval* nil)) (read in))))
              (paths (loop for stem in stems
                           for p = (merge-pathnames (format nil "source/~a.lisp" stem) sys-dir)
                           when (probe-file p) collect (cons stem p)))
              (mtime (loop for pair in paths maximize (or (file-write-date (cdr pair)) 0))))
         (if (and cached (eql (car cached) mtime))
             (cdr cached)
             (let ((text (with-output-to-string (out)
                           (loop for (stem . p) in paths
                                 for idx from 0
                                 do (when (> idx 0) (terpri out))
                                    (format out ";;;; --- source/~a.lisp ---~%~%" stem)
                                    (write-string (uiop:read-file-string p :external-format :utf-8) out)))))
               (setf (gethash key *source-cache*) (cons mtime text))
               text))))
      (cached (cdr cached))
      (t (format nil ";; Source files for system :~a not found." system-name)))))

(defun read-demo-source (demo)
  "Return displayed Gendl Lisp source for DEMO."
  (let ((sys (getf demo :source-system)))
    (if sys
        (read-system-source sys)
        (read-source-file (getf demo :source-file)))))

(defun line-count (text)
  (if (or (null text) (zerop (length text)))
      0
      (let ((n (count #\Newline text)))
        (if (char= (char text (1- (length text))) #\Newline) n (1+ n)))))

;;; ------------------------------------------------------------------
;;; Readout & Parameter Registry for all 10 Flagship Exhibits
;;; ------------------------------------------------------------------

(defun make-readout (label value &optional (unit ""))
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "label" ht) label
          (gethash "value" ht) value
          (gethash "unit" ht) (or unit ""))
    ht))

(defparameter *showcase-demos*
  (list
   (list
    :slug "devotional-sanctuary"
    :stl-sections 12
    :title "Sacred Shikhara Temple Sanctuary"
    :badge "Devotional Architecture"
    :subtitle "Classical Nagara temple geometry governed by harmonic proportions: stepped jagati plinth, pillared mandapa hall, curvilinear pancharatha shikhara tower, clustered urushringa sub-spires, fluted amalaka, and golden kalasha."
    :source-file "devotional-sanctuary.lisp"
    :package :genworks.gallery.devotional-sanctuary
    :class "DEVOTIONAL-SANCTUARY"
    :hero-view '(0.82 -1.0 0.42)
    :params
    '((:key "sanctum_width"   :slot :sanctum-width   :label "Sanctum Width"        :type :number  :default 11.0 :min 8.0  :max 16.0 :step 0.5 :unit "m")
      (:key "shikhara_height" :slot :shikhara-height :label "Shikhara Spire Height" :type :number  :default 24.5 :min 16.0 :max 36.0 :step 0.5 :unit "m")
      (:key "spire_tiers"     :slot :spire-tiers     :label "Bhumi Spire Tiers"    :type :integer :default 15   :min 9    :max 21   :step 1   :unit "tiers")
      (:key "plinth_height"   :slot :plinth-height   :label "Jagati Plinth Height" :type :number  :default 4.2  :min 2.5  :max 6.5  :step 0.1 :unit "m")
      (:key "mandapa_length"  :slot :mandapa-length  :label "Mandapa Hall Length"  :type :number  :default 13.5 :min 9.0  :max 19.0 :step 0.5 :unit "m")
      (:key "amalaka_ribs"    :slot :amalaka-ribs    :label "Amalaka Crown Flutes" :type :integer :default 24   :min 12   :max 32   :step 2   :unit "ribs"))
    :readouts-fn
    (lambda (m)
      (let* ((total-h (the-object m total-height-m))
             (dh (the-object m dh))
             (pw (the-object m plinth-w))
             (pl (the-object m plinth-l))
             (am-d (* 2.0 (the-object m amalaka-r)))
             (sh-top (the-object m shikhara-top-z)))
        (list (make-readout "Total Spire Height" (format nil "~,1f" total-h) "m")
              (make-readout "Course Rise (Bhumi)" (format nil "~,2f" dh) "m")
              (make-readout "Plinth Footprint" (format nil "~a" (format-thousands (round (* pw pl)))) "m²")
              (make-readout "Amalaka Diameter" (format nil "~,2f" am-d) "m")
              (make-readout "Shikhara Crown Elev." (format nil "~,1f" sh-top) "m")))))

   (list
    :slug "arcology-metropolis"
    :stl-sections 14
    :title "Arcology Sky-Metropolis"
    :badge "Futuristic Metropolis"
    :subtitle "Helical twisting superellipse mega-spire with continuous floor plates, emerald sky-garden setbacks, staggered satellite towers, arched skybridges, concentric transit rings, and a radial solar-canopy plaza."
    :source-file "arcology-metropolis.lisp"
    :package :genworks.gallery.arcology-metropolis
    :class "ARCOLOGY-METROPOLIS"
    :hero-view '(0.85 -1.0 0.55)
    :params
    '((:key "spire_height"          :slot :spire-height          :label "Mega-Spire Height"      :type :number  :default 185.0 :min 120.0 :max 260.0 :step 5.0  :unit "m")
      (:key "spire_base_radius"     :slot :spire-base-radius     :label "Spire Base Radius"      :type :number  :default 22.0  :min 15.0  :max 32.0  :step 1.0  :unit "m")
      (:key "spire_twist_deg"       :slot :spire-twist-deg       :label "Helical Twist"          :type :number  :default 210.0 :min 0.0   :max 360.0 :step 15.0 :unit "°")
      (:key "spire_levels"          :slot :spire-levels          :label "Mega-Spire Floor Tiers" :type :integer :default 20    :min 10    :max 30    :step 2    :unit "tiers")
      (:key "satellite_count"       :slot :satellite-count       :label "Satellite Towers"       :type :integer :default 6     :min 3     :max 8     :step 1    :unit "towers")
      (:key "satellite_ring_radius" :slot :satellite-ring-radius :label "Satellite Ring Radius"  :type :number  :default 62.0  :min 45.0  :max 80.0  :step 1.0  :unit "m")
      (:key "plaza_radius"          :slot :plaza-radius          :label "Solar Plaza Radius"     :type :number  :default 92.0  :min 75.0  :max 120.0 :step 2.0  :unit "m"))
    :readouts-fn
    (lambda (m)
      (let* ((gfa (the-object m estimated-floor-area-m2))
             (apex (+ (the-object m spire-height) 37.0))
             (twist-rate (/ (the-object m spire-twist-deg) (max 1.0 (the-object m spire-height))))
             (span (max 1.0 (- (the-object m satellite-ring-radius) (* 0.85 (the-object m spire-base-radius)) 8.0)))
             (plaza-area (round (* pi (expt (the-object m plaza-radius) 2)))))
        (list (make-readout "Gross Floor Area" (format-thousands gfa) "m²")
              (make-readout "Crown Apex Elevation" (format nil "~,1f" apex) "m")
              (make-readout "Helical Twist Rate" (format nil "~,2f" twist-rate) "°/m")
              (make-readout "Skybridge Clear Span" (format nil "~,1f" span) "m")
              (make-readout "Solar Plaza Area" (format-thousands plaza-area) "m²")))))

   (list
    :slug "turbine-rotor"
    :title "Axial Gas Turbine Blisk & Spinner"
    :badge "Energy & Propulsion"
    :subtitle "Twisted NACA 4-digit airfoil blades lofted across five radial stations with chord taper and sweep, radiating from a bolted hub drum, parabolic ogive nose spinner, and 18-vane aft stator diffuser."
    :source-file "turbine-rotor.lisp"
    :package :genworks.gallery.turbine-rotor
    :class "TURBINE-ROTOR"
    :hero-view '(0.72 -0.82 0.78)
    :params
    '((:key "blade_count"    :slot :blade-count    :label "Rotor Blade Count"  :type :integer :default 14    :min 8     :max 22    :step 1   :unit "blades")
      (:key "outer_diameter" :slot :outer-diameter :label "Tip Outer Diameter" :type :number  :default 480.0 :min 360.0 :max 620.0 :step 10  :unit "mm")
      (:key "hub_ratio"      :slot :hub-ratio      :label "Hub-to-Tip Ratio"   :type :number  :default 0.34  :min 0.24  :max 0.50  :step 0.02 :unit "")
      (:key "root_chord"     :slot :root-chord     :label "Root Blade Chord"   :type :number  :default 76.0  :min 50.0  :max 105.0 :step 2   :unit "mm")
      (:key "root_twist_deg" :slot :root-twist-deg :label "Root Twist Angle"   :type :number  :default 58.0  :min 35.0  :max 72.0  :step 1   :unit "°")
      (:key "tip_twist_deg"  :slot :tip-twist-deg  :label "Tip Twist Angle"    :type :number  :default 14.0  :min 4.0   :max 30.0  :step 1   :unit "°")
      (:key "design_rpm"     :slot :design-rpm     :label "Design Shaft Speed" :type :integer :default 9500  :min 4000  :max 16000 :step 250 :unit "RPM"))
    :readouts-fn
    (lambda (m)
      (let* ((tip-v (the-object m tip-speed-ms))
             (mach (/ tip-v 340.3))
             (annulus (the-object m annulus-area-cm2))
             (solidity (the-object m blade-solidity))
             (span (- (the-object m tip-radius) (the-object m hub-radius))))
        (list (make-readout "Blade Tip Speed" (format nil "~,1f" tip-v) "m/s")
              (make-readout "Tip Mach Number" (format nil "~,2f" mach) "Ma")
              (make-readout "Flow Annulus Area" (format-thousands (round annulus)) "cm²")
              (make-readout "Mean Blade Solidity" (format nil "~,2f" solidity) "")
              (make-readout "Aerodynamic Span" (format nil "~,1f" span) "mm")))))

   (list
    :slug "swept-wing"
    :title "Swept Transonic Wing & Turbofan"
    :badge "Aerospace"
    :subtitle "Multi-station NACA lofted transport wing combining quarter-chord sweep, dihedral, washout twist, and an upward blended winglet. Translucent skin reveals internal spars, airfoil ribs, and an under-wing turbofan nacelle."
    :source-file "swept-wing.lisp"
    :package :genworks.gallery.swept-wing
    :class "SWEPT-WING"
    :hero-view '(-0.78 -0.92 0.52)
    :params
    '((:key "semi_span"      :slot :semi-span      :label "Wing Semi-Span"        :type :number  :default 17.5 :min 12.0 :max 24.0 :step 0.5  :unit "m")
      (:key "sweep_deg"      :slot :sweep-deg      :label "Quarter-Chord Sweep"   :type :number  :default 28.0 :min 10.0 :max 42.0 :step 1.0  :unit "°")
      (:key "dihedral_deg"   :slot :dihedral-deg   :label "Dihedral Angle"        :type :number  :default 5.5  :min 0.0  :max 10.0 :step 0.5  :unit "°")
      (:key "winglet_height" :slot :winglet-height :label "Blended Winglet Height" :type :number  :default 2.4  :min 0.5  :max 4.0  :step 0.1  :unit "m")
      (:key "root_chord"     :slot :root-chord     :label "Root Chord"            :type :number  :default 5.4  :min 3.8  :max 7.2  :step 0.2  :unit "m")
      (:key "rib_count"      :slot :rib-count      :label "Internal Structural Ribs" :type :integer :default 14 :min 8    :max 22   :step 1    :unit "ribs")
      (:key "engine_eta"     :slot :engine-eta     :label "Turbofan Span Station" :type :number  :default 0.34 :min 0.22 :max 0.50 :step 0.02 :unit "η"))
    :readouts-fn
    (lambda (m)
      (let* ((span (* 2.0 (the-object m semi-span)))
             (area (the-object m wing-area-m2))
             (ar (the-object m aspect-ratio))
             (taper (the-object m taper-ratio))
             (ey (the-object m eng-y)))
        (list (make-readout "Full Wingspan" (format nil "~,1f" span) "m")
              (make-readout "Reference Wing Area" (format nil "~,1f" area) "m²")
              (make-readout "Aspect Ratio" (format nil "~,2f" ar) "")
              (make-readout "Taper Ratio" (format nil "~,2f" taper) "")
              (make-readout "Engine Span Position" (format nil "~,2f" ey) "m")))))

   (list
    :slug "cable-stayed-bridge"
    :title "Twin-Pylon Cable-Stayed Bridge"
    :badge "Civil Engineering"
    :subtitle "Twin diamond A-frame concrete pylons rising above an extruded trapezoidal box-girder road deck, anchoring dual-plane semi-fan arrays of tensioned steel stay cables with live strand takeoff."
    :source-file "cable-stayed-bridge.lisp"
    :package :genworks.gallery.cable-stayed-bridge
    :class "CABLE-STAYED-BRIDGE"
    :hero-view '(0.55 -1.0 0.34)
    :params
    '((:key "main_span"      :slot :main-span      :label "Main Clear Span"        :type :number  :default 220.0 :min 140.0 :max 340.0 :step 10.0 :unit "m")
      (:key "side_span"      :slot :side-span      :label "Side Approach Span"     :type :number  :default 96.0  :min 60.0  :max 140.0 :step 4.0  :unit "m")
      (:key "pylon_height"   :slot :pylon-height   :label "Pylon Height Above Deck" :type :number  :default 78.0  :min 48.0  :max 115.0 :step 2.0  :unit "m")
      (:key "deck_z"         :slot :deck-z         :label "Deck Elevation"         :type :number  :default 26.0  :min 16.0  :max 42.0  :step 1.0  :unit "m")
      (:key "deck_width"     :slot :deck-width     :label "Box-Girder Width"       :type :number  :default 24.0  :min 16.0  :max 36.0  :step 1.0  :unit "m")
      (:key "cables_per_fan" :slot :cables-per-fan :label "Cables per Fan"         :type :integer :default 7     :min 4     :max 11    :step 1    :unit "pairs"))
    :readouts-fn
    (lambda (m)
      (let* ((total-l (the-object m total-length))
             (cnt (the-object m cable-count))
             (strand (round (the-object m total-cable-length-m)))
             (clear (the-object m navigation-clearance-m))
             (h-ratio (/ (the-object m pylon-height) (max 1.0 (the-object m main-span)))))
        (list (make-readout "Total Bridge Length" (format-thousands (round total-l)) "m")
              (make-readout "Total Stay Cables" (format nil "~d" cnt) "strands")
              (make-readout "Total Steel Strand" (format-thousands strand) "m")
              (make-readout "Navigation Clearance" (format nil "~,1f" clear) "m")
              (make-readout "Pylon / Main Span" (format nil "~,2f" h-ratio) "")))))

   (list
    :slug "planetary-gear-stage"
    :title "Planetary Epicyclic Gear Stage"
    :badge "Automotive"
    :subtitle "Solid-modeled involute external sun and planet gears meshing inside an internal ring gear with carrier plate, planet pins, and output shaft. A declarative tooth solver automatically satisfies coaxiality, assembly divisibility, and clearance."
    :source-file "planetary-gear-stage.lisp"
    :package :genworks.gallery.planetary-gear
    :class "PLANETARY-GEAR-STAGE"
    :hero-view '(0.65 -0.80 0.85)
    :params
    '((:key "ratio"             :slot :ratio             :label "Target Reduction Ratio" :type :number  :default 5.0  :min 3.5  :max 7.5  :step 0.25 :unit ":1")
      (:key "nominal_sun_teeth" :slot :nominal-sun-teeth :label "Nominal Sun Teeth"      :type :integer :default 18   :min 12   :max 30   :step 1    :unit "T")
      (:key "module"            :slot :module            :label "Gear Module"            :type :number  :default 2.0  :min 1.25 :max 3.5  :step 0.25 :unit "mm")
      (:key "pressure_angle"    :slot :pressure-angle    :label "Pressure Angle"         :type :select  :default 20.0 :choices ((14.5 "14.5°") (20.0 "20.0°") (25.0 "25.0°")) :unit "°")
      (:key "face_width"        :slot :face-width        :label "Gear Face Width"        :type :number  :default 22.0 :min 12.0 :max 40.0 :step 2.0  :unit "mm")
      (:key "rim_thickness"     :slot :rim-thickness     :label "Ring Rim Thickness"     :type :number  :default 7.5  :min 4.0  :max 14.0 :step 0.5  :unit "mm"))
    :readouts-fn
    (lambda (m)
      (let* ((zs (the-object m sun-teeth))
             (zp (the-object m planet-teeth))
             (zr (the-object m ring-teeth))
             (ratio (the-object m actual-ratio))
             (cd (the-object m center-distance))
             (od (* 2.0 (the-object m ring-outer-radius))))
        (list (make-readout "Solved Teeth (S / P / R)" (format nil "~d / ~d / ~d" zs zp zr) "")
              (make-readout "Actual Reduction Ratio" (format nil "~,2f:1" ratio) "")
              (make-readout "Sun–Planet Center Dist." (format nil "~,2f" cd) "mm")
              (make-readout "Ring Outer Diameter" (format nil "~,1f" od) "mm")
              (make-readout "Assembly Check (Zs+Zr)%3" (format nil "~d (OK)" (mod (+ zs zr) 3)) "")))))

   (list
    :slug "bevel-differential"
    :title "Final Drive & Bevel Differential"
    :badge "Automotive"
    :subtitle "Toothed conical drive pinion, crown ring gear, differential side and spider gears, hollow carrier cage, and output half-shafts modeled from pitch-cone geometry with live cornering kinematics."
    :source-file "bevel-differential.lisp"
    :package :genworks.gallery.bevel-differential
    :class "BEVEL-DIFFERENTIAL"
    :hero-view '(0.72 -0.95 0.58)
    :params
    '((:key "pinion_teeth"        :slot :pinion-teeth        :label "Drive Pinion Teeth"     :type :integer :default 11   :min 9    :max 15   :step 1   :unit "T")
      (:key "ring_teeth"          :slot :ring-teeth          :label "Crown Ring Gear Teeth"  :type :integer :default 41   :min 31   :max 49   :step 2   :unit "T")
      (:key "ring_pitch_diameter" :slot :ring-pitch-diameter :label "Crown Pitch Diameter"   :type :number  :default 200  :min 160  :max 240  :step 5   :unit "mm")
      (:key "input_torque"        :slot :input-torque        :label "Input Shaft Torque"     :type :number  :default 300  :min 100  :max 600  :step 25  :unit "N·m")
      (:key "input_speed"         :slot :input-speed         :label "Input Shaft Speed"      :type :integer :default 2000 :min 500  :max 5000 :step 100 :unit "RPM")
      (:key "corner_radius_m"     :slot :corner-radius-m     :label "Cornering Radius (0=str.)" :type :number :default 12  :min 0    :max 40   :step 2   :unit "m")
      (:key "pinion_angle_deg"    :slot :pinion-angle-deg    :label "Pinion Rotation Angle"  :type :number  :default 0    :min 0    :max 360  :step 15  :unit "°"))
    :readouts-fn
    (lambda (m)
      (let* ((fdr (the-object m final-drive-ratio))
             (hst (the-object m half-shaft-torque))
             (ls (the-object m left-shaft-speed))
             (rs (the-object m right-shaft-speed))
             (sp (the-object m spider-speed))
             (kmh (the-object m road-speed-kmh))
             (mass (the-object m gear-mass-kg)))
        (list (make-readout "Final Drive Ratio" (format nil "~,2f:1" fdr) "")
              (make-readout "Half-Shaft Torque" (format-thousands (round hst)) "N·m")
              (make-readout "Left / Right Wheel RPM" (format nil "~a / ~a" (format-thousands (round ls)) (format-thousands (round rs))) "RPM")
              (make-readout "Spider Pinion Speed" (format nil "~,1f" sp) "RPM")
              (make-readout "Road Speed" (format nil "~,1f" kmh) "km/h")
              (make-readout "Gearset Steel Mass" (format nil "~,2f" mass) "kg")))))

   (list
    :slug "ventilated-disc-brake"
    :title "Ventilated Disc Brake & Caliper"
    :badge "Automotive"
    :subtitle "Boolean-subtracted ventilated cast-iron brake rotor with radial cooling vanes, lug stud holes, bored floating hydraulic caliper housing, and copper piston driven by hydraulic line pressure."
    :source-file "ventilated-disc-brake.lisp"
    :package :genworks.gallery.disc-brake
    :class "VENTILATED-DISC-BRAKE"
    :hero-view '(0.78 -0.82 0.48)
    :params
    '((:key "disc_diameter"     :slot :disc-diameter     :label "Rotor Outer Diameter" :type :number  :default 310  :min 260  :max 380  :step 10   :unit "mm")
      (:key "disc_thickness"    :slot :disc-thickness    :label "Rotor Thickness"      :type :number  :default 28   :min 22   :max 36   :step 2    :unit "mm")
      (:key "vane_count"        :slot :vane-count        :label "Internal Cooling Vanes" :type :integer :default 24 :min 16   :max 32   :step 2    :unit "vanes")
      (:key "piston_diameter"   :slot :piston-diameter   :label "Piston Diameter"      :type :number  :default 57   :min 42   :max 68   :step 1    :unit "mm")
      (:key "line_pressure_bar" :slot :line-pressure-bar :label "Hydraulic Line Pressure" :type :number :default 60  :min 0    :max 120  :step 5    :unit "bar")
      (:key "mu"                :slot :mu                :label "Pad Friction Coeff. μ" :type :number :default 0.42 :min 0.30 :max 0.55 :step 0.02 :unit "")
      (:key "disc_angle_deg"    :slot :disc-angle-deg    :label "Rotor Clocking Angle" :type :number  :default 12   :min 0    :max 72   :step 6    :unit "°"))
    :readouts-fn
    (lambda (m)
      (let* ((tq (the-object m brake-torque))
             (cf (the-object m clamping-force))
             (bf (the-object m braking-force))
             (mass (the-object m disc-mass))
             (pp (the-object m pad-pressure))
             (gap (the-object m gap)))
        (list (make-readout "Braking Torque" (format-thousands (round tq)) "N·m")
              (make-readout "Pad Clamping Force" (format-thousands (round cf)) "N")
              (make-readout "Tire Braking Force" (format-thousands (round bf)) "N")
              (make-readout "Rotor Cast-Iron Mass" (format nil "~,2f" mass) "kg")
              (make-readout "Pad Contact Pressure" (format nil "~,2f" pp) "MPa")
              (make-readout "Running Clearance" (format nil "~,2f" gap) "mm")))))

   (list
    :slug "double-wishbone-suspension"
    :stl-sections 14
    :title "Double-Wishbone (SLA) Suspension"
    :badge "Automotive"
    :subtitle "Short-long arm four-bar suspension corner solved at arbitrary bump or rebound travel via an embedded Newton-Raphson solver, computing dynamic camber, roll center, coil motion ratio, and wheel rate."
    :source-file "double-wishbone-suspension.lisp"
    :package :genworks.gallery.double-wishbone
    :class "DOUBLE-WISHBONE-SUSPENSION"
    :hero-view '(0.72 -0.92 0.42)
    :params
    '((:key "wheel_travel_mm"   :slot :wheel-travel-mm   :label "Bump / Rebound Travel" :type :number :default 25   :min -65  :max 75   :step 5    :unit "mm")
      (:key "static_camber_deg" :slot :static-camber-deg :label "Static Camber"         :type :number :default -1.2 :min -4.0 :max 1.0  :step 0.2  :unit "°")
      (:key "upper_inner_z"     :slot :upper-inner-z     :label "Upper Arm Pivot Z"     :type :number :default 560  :min 510  :max 610  :step 5    :unit "mm")
      (:key "damper_ratio"      :slot :damper-ratio      :label "Damper Arm Ratio"      :type :number :default 0.65 :min 0.45 :max 0.85 :step 0.05 :unit "")
      (:key "spring_rate"       :slot :spring-rate       :label "Coil Spring Rate"      :type :number :default 40   :min 25   :max 85   :step 5    :unit "N/mm")
      (:key "tire_diameter"     :slot :tire-diameter     :label "Tire Outer Diameter"   :type :number :default 630  :min 560  :max 700  :step 10   :unit "mm"))
    :readouts-fn
    (lambda (m)
      (let* ((camber (the-object m camber-angle-deg))
             (rc (the-object m roll-center-height-mm))
             (mr (the-object m motion-ratio))
             (wr (the-object m wheel-rate-n-per-mm))
             (sl (the-object m spring-length-mm))
             (wm (the-object m wheel-mass-kg)))
        (list (make-readout "Dynamic Camber" (format nil "~,2@f" camber) "°")
              (make-readout "Roll-Center Height" (format nil "~,1f" rc) "mm")
              (make-readout "Coil Motion Ratio" (format nil "~,3f" mr) "")
              (make-readout "Effective Wheel Rate" (format nil "~,1f" wr) "N/mm")
              (make-readout "Coil-Over Length" (format nil "~,1f" sl) "mm")
              (make-readout "Bored Wheel Mass" (format nil "~,2f" wm) "kg")))))

   ;; :center/:orientation placement moves the 69 leaf solids rigidly; :kinematics pivots and axes remain in local movement coordinates.
   (list
    :slug "swiss-watch-cal431"
    :stl-sections 16
    :title "Miniature Mechanical Watch Movement"
    :badge "Precision Horology"
    :subtitle "Parametric 15 × 12 mm manual-wind mechanical movement (Cal. 431 architecture) modeled as 69 closed mesh solids across 20 assemblies: mainplate, beveled bridges, crown and ratchet winding train, going train, 15-tooth escape wheel, pallet fork, balance wheel, flat spiral hairspring, shock spring, regulator, and ruby jewels."
    :source-system "swiss-watch-cal431"
    :package :swiss-watch-cal431
    :class "SWISS-WATCH-CAL431"
    :hero-view '(0.48 -0.85 0.72)
    :params
    '((:key "beat_rate_vph"         :slot :beat-rate-vph         :label "Balance Beat Rate"      :type :integer :default 19800 :min 14400 :max 36000 :step 600 :unit "vph")
      (:key "balance_amplitude_deg" :slot :balance-amplitude-deg :label "Balance Amplitude"      :type :number  :default 205.0 :min 60.0  :max 300.0 :step 5.0 :unit "°")
      (:key "regulator_trim"        :slot :regulator-trim        :label "Regulator Index Trim"   :type :number  :default 0.0   :min -5.0  :max 5.0   :step 0.5 :unit "div")
      (:key "bridge_lift_mm"        :slot :bridge-lift-mm        :label "Bridge Inspection Lift" :type :number  :default 0.0   :min 0.0   :max 4.0   :step 0.2 :unit "mm")
      (:key "winding_speed_rpm"     :slot :winding-speed-rpm     :label "Crown Winding Speed"    :type :number  :default 6.0   :min 0.0   :max 30.0  :step 1.0 :unit "rpm")
      (:key "movement_scale"        :slot :movement-scale        :label "Movement Scale Factor"  :type :number  :default 1.0   :min 0.5   :max 2.0   :step 0.1 :unit "×"))
    :readouts-fn
    (lambda (m)
      (let* ((sc (the-object m sc))
             (hz (the-object m beat-hz))
             (amp (the-object m amp-deg))
             (ratchet-rpm (abs (* 60.0 (the-object m ratchet-hz))))
             (reg-deg (the-object m reg-angle-deg)))
        (list (make-readout "Movement Envelope" (format nil "~,1f × ~,1f" (* 15.0 sc) (* 12.0 sc)) "mm")
              (make-readout "Balance Frequency" (format nil "~,2f" hz) "Hz")
              (make-readout "Effective Rate" (format-thousands (round (* 7200.0 hz))) "vph")
              (make-readout "Balance Amplitude" (format nil "~d" (round amp)) "°")
              (make-readout "Ratchet Wind Speed" (format nil "~,2f" ratchet-rpm) "rpm")
              (make-readout "Regulator Pointer" (format nil "~,1@f" reg-deg) "°")))))))

(defun find-showcase-demo (slug)
  "Return the showcase descriptor plist for SLUG, or NIL."
  (find slug *showcase-demos* :key (lambda (d) (getf d :slug)) :test #'string=))

;;; ------------------------------------------------------------------
;;; Parameter Parsing & Live Gendl Model Construction
;;; ------------------------------------------------------------------

(defun parse-number-string (raw)
  "Safely parse a numeric string without calling READ on arbitrary input."
  (cond
    ((numberp raw) raw)
    ((and (stringp raw) (plusp (length raw)))
     (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) raw)))
       (when (and (plusp (length trimmed))
                  (every (lambda (c) (find c "0123456789.-+eE")) trimmed))
         (let ((*read-eval* nil)
               (*read-default-float-format* 'double-float))
           (let ((val (ignore-errors (read-from-string trimmed))))
             (when (numberp val) val))))))
    (t nil)))

(defun coerce-param-value (spec raw)
  "Validate, clamp, and step-align RAW against parameter SPEC.
Integer parameters snap to their step grid; continuous float :number
parameters clamp to [min, max] without step-snapping (keeping :step as
the HTML spinner increment)."
  (let* ((type (getf spec :type))
         (default (getf spec :default))
         (num (parse-number-string raw)))
    (cond
      ((null num) default)
      ((eq type :select)
       (let* ((choices (getf spec :choices))
              (hit (find num choices :key #'first :test (lambda (a b) (< (abs (- a b)) 1d-4)))))
         (if hit (first hit) default)))
      (t
       (let* ((lo (getf spec :min))
              (hi (getf spec :max))
              (step (getf spec :step))
              (clamped (max lo (min hi num))))
         (if (eq type :integer)
             ;; Snap directly from the clamped value (half-up for :step > 1) rather than rounding twice.
             (if (and (integerp step) (> step 1))
                 (let* ((offset (- (rational clamped) lo))
                        (k (floor (+ offset (/ step 2)) step))
                        (snapped (+ lo (* step k))))
                   (max lo (min hi snapped)))
                 (floor (+ (rational clamped) 1/2)))
             (float clamped 1.0d0)))))))

(defun format-control-value (spec val)
  "Format coerced value VAL for display in a form input matching SPEC defaults."
  (if (and (numberp val)
           (integerp (getf spec :default))
           (integerp (getf spec :min))
           (integerp (getf spec :max))
           (= val (round val)))
      (round val)
      val))

(defun parse-demo-params (demo source)
  "Extract validated parameter values from SOURCE (a hash-table or query alist).
Returns two values: initarg plist for MAKE-OBJECT, and hash-table keyed by param key."
  (let ((initargs '())
        (vals (make-hash-table :test #'equal)))
    (dolist (spec (getf demo :params))
      (let* ((key (getf spec :key))
             (slot (getf spec :slot))
             (raw (cond
                    ((hash-table-p source) (gethash key source))
                    ((consp source) (cdr (assoc key source :test #'string=)))
                    (t nil)))
             (val (coerce-param-value spec raw)))
        (setf (gethash key vals) val)
        (push val initargs)
        (push slot initargs)))
    (values initargs vals)))

(defun build-showcase-model (demo-or-slug &optional param-source)
  "Instantiate the live Gendl model for DEMO-OR-SLUG with validated PARAM-SOURCE.
Returns (values model param-hash-table build-ms)."
  (let* ((demo (if (stringp demo-or-slug)
                   (or (find-showcase-demo demo-or-slug)
                       (error "Unknown showcase demo: ~a" demo-or-slug))
                   demo-or-slug))
         (t0 (get-internal-real-time))
         (cls (find-symbol-ci (getf demo :class) (getf demo :package))))
    (unless cls
      (error "Model class ~a not found in package ~a" (getf demo :class) (getf demo :package)))
    (multiple-value-bind (initargs param-table) (parse-demo-params demo param-source)
      (let* ((model (apply #'make-object cls initargs))
             (readouts (funcall (getf demo :readouts-fn) model))
             (ms (round (* 1000.0 (/ (- (get-internal-real-time) t0)
                                     internal-time-units-per-second)))))
        (values model param-table ms readouts)))))

;;; ------------------------------------------------------------------
;;; Export Helpers (STL; OpenUSD held pending bound)
;;; ------------------------------------------------------------------

(defun model-stl-bytes (model &key (sections 24))
  "Return binary STL octets for MODEL via Gendl's native mesh STL lens."
  (let ((fn (geom-function "STL-OCTETS")))
    (unless fn (error "STL export is not available on this Gendl image."))
    (multiple-value-bind (octets report) (funcall fn (list model) :units-scale 1 :sections sections)
      (declare (ignore report))
      octets)))

(defun model-usda-string (model)
  "Return OpenUSD ASCII (.usda) string for MODEL."
  (let ((str-fn (geom-function "USD-STRING"))
        (write-fn (geom-function "WRITE-USD")))
    (cond
      (str-fn (funcall str-fn model :representation :mesh))
      (write-fn
       (let ((tmp (merge-pathnames (format nil "showcase-~a.usda" (get-internal-real-time))
                                   (uiop:temporary-directory))))
         (unwind-protect
              (progn
                (funcall write-fn model tmp :representation :mesh)
                (uiop:read-file-string tmp :external-format :utf-8))
           (when (probe-file tmp) (ignore-errors (delete-file tmp))))))
      (t (error "OpenUSD export is not available on this Gendl image.")))))

(defun model-usdz-bytes (model)
  "Return OpenUSD AR package (.usdz) octets for MODEL."
  (let ((oct-fn (geom-function "USDZ-OCTETS"))
        (write-fn (geom-function "WRITE-USDZ")))
    (cond
      (oct-fn (funcall oct-fn model :representation :mesh))
      (write-fn
       (let ((tmp (merge-pathnames (format nil "showcase-~a.usdz" (get-internal-real-time))
                                   (uiop:temporary-directory))))
         (unwind-protect
              (progn
                (funcall write-fn model tmp :representation :mesh)
                (with-open-file (in tmp :element-type '(unsigned-byte 8))
                  (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
                    (read-sequence buf in)
                    buf)))
           (when (probe-file tmp) (ignore-errors (delete-file tmp))))))
      (t (error "OpenUSD AR export is not available on this Gendl image.")))))

;;; ------------------------------------------------------------------
;;; GWL Web UI (demo-ui-mixin + session-control-mixin + viewport-html-div)
;;; ------------------------------------------------------------------

(define-object showcase-number-control (gwl:number-form-control)
  :documentation
  (:description "Number form control bound to a showcase parameter descriptor plist."
   :author "Genworks International")
  :input-slots
  (spec
   (default (getf (the spec) :default))
   (min (getf (the spec) :min))
   (max (getf (the spec) :max))
   (step (getf (the spec) :step))
   (ajax-submit-on-change? t)
   (last-posted-differs? nil :settable)
   (sync-serial 0 :settable))
  :computed-slots
  ((sync-value-string
    (let ((v (the value)))
      (if (integerp v)
          (format nil "~d" v)
          (let ((*read-default-float-format* 'double-float))
            (format nil "~a" (float v 1.0d0)))))))
  :functions
  ((set-actual-slot!
    (new-value)
    (let* ((spec (the spec))
           (parsed (parse-number-string new-value))
           (clamped (format-control-value spec (coerce-param-value spec new-value)))
           (same? (and parsed (< (abs (- parsed clamped)) 1d-9))))
      (the (set-slot-if-needed! :last-posted-differs? (not same?) :infer-types? nil))
      (when (not same?)
        (the (set-slot! :sync-serial (1+ (the sync-serial)))))
      (the (set-slot-if-needed! :value clamped :infer-types? nil))))))

(define-object showcase-menu-control (gwl:menu-form-control)
  :documentation
  (:description "Menu selector form control bound to a showcase parameter descriptor plist."
   :author "Genworks International")
  :input-slots
  (spec
   (default (getf (the spec) :default))
   (size 1)
   (ajax-submit-on-change? t)
   (last-posted-differs? nil :settable)
   (sync-serial 0 :settable)
   (choice-plist
    (loop for (val lbl) in (getf (the spec) :choices)
          append (list val lbl))))
  :computed-slots
  ((sync-value-string
    (let* ((val (the value))
           (choices (getf (the spec) :choices))
           (hit (or (find val choices :key #'first :test (lambda (a b) (< (abs (- a b)) 1d-4)))
                    (first choices))))
      (format nil (the format-string) (first hit)))))
  :functions
  ((set-actual-slot!
    (new-value)
    (let* ((spec (the spec))
           (parsed (parse-number-string new-value))
           (coerced (coerce-param-value spec new-value))
           (same? (and parsed (< (abs (- parsed coerced)) 1d-4))))
      (the (set-slot-if-needed! :last-posted-differs? (not same?) :infer-types? nil))
      (when (not same?)
        (the (set-slot! :sync-serial (1+ (the sync-serial)))))
      (the (set-slot-if-needed! :value coerced :infer-types? nil))))))

(define-object showcase-view-control (gwl:menu-form-control)
  :documentation
  (:description "View selector form control bound to the active showcase viewport projection."
   :author "Genworks International")
  :functions
  ((set-actual-slot!
    (new-value)
    (the (set-slot-if-needed! :value new-value :infer-types? nil)))))

(define-object showcase-ui (demos-common:demo-ui-mixin
                            gwl:session-control-mixin
                            gwl:base-html-page)
  :documentation
  (:description "Interactive showcase UI powered by GWL's viewport-html-div
(:image-format :x-ite / :svg / :hidden-line), live parameter controls over gdlAjax,
derived engineering readouts, STL downloads, and live source code panes."
   :author "Genworks International")

  :input-slots
  ((demo-slug "ventilated-disc-brake")
   (view-projection-key :hero)
   (view-projection-vector
    (destructuring-bind (hx hy hz) (getf (the demo) :hero-view)
      (unitize-vector (make-vector hx hy hz))))
   (graphics-format-default :x-ite)
   (view-refresh-serial 0 :settable))

  :computed-slots
  ((demo (or (find-showcase-demo (the demo-slug))
             (first *showcase-demos*)))
   (title (format nil "~a — Live Interactive Gendl Demo" (getf (the demo) :title)))
   (use-x-ite? t)
   (use-x3dom? nil)
   (use-svgpanzoom? t)
   (param-specs (getf (the demo) :params))
   (number-specs (remove-if (lambda (s) (eq (getf s :type) :select)) (the param-specs)))
   (menu-specs (remove-if-not (lambda (s) (eq (getf s :type) :select)) (the param-specs)))
   (source-pane-objects
    (let ((sym (find-symbol-ci (getf (the demo) :class) (getf (the demo) :package))))
      (when sym (list sym))))
   (source-pane-functions nil)

   ;; Keep demo-ui-mixin's delayed visual rebuild overlay without stealing active focus on Tab/Shift+Tab/Enter,
   ;; serialize non-quiet /gdlAjax control posts through a single-flight coalescing queue (latest per field),
   ;; compute click offsets relative to the enclosing container at click time so DOM replacement cannot lose them,
   ;; bound stalled requests at 120 s (well above slowest model rebuilds), queue at most one automatic resend after
   ;; a lost initial post (skipped while actively editing that focused field; a resend's own failure queues no
   ;; further resend), attach the showcase-retry marker on resends and subsequent posts settling a control whose
   ;; prior reply failed or timed out (cleared on 2xx or another control's view refresh), and drop queued edits on reload.
   (busy-overlay-js "
(function () {
  var count = 0, overlay = null, pill = null, timer = null;
  var inFlight = false, nextNonQuietXhr = false, seq = 0;
  var inFlightCtrlId = null, inFlightPostedVal = null, inFlightSyncSerial = 0;
  var inFlightIsRetry = false, dispatchingRetry = false;
  var pendingQueue = new Map();
  var shadeMs = 450;
  var DEFAULT_TIMEOUT_MS = 120000;
  function inFlightTimeoutMs () {
    return (typeof window.__scInFlightTimeoutMs === 'number' && window.__scInFlightTimeoutMs > 0)
      ? window.__scInFlightTimeoutMs
      : DEFAULT_TIMEOUT_MS;
  }
  function ensureOverlay () {
    if (overlay) return overlay;
    overlay = document.createElement('div');
    overlay.id = 'demo-busy-overlay';
    overlay.setAttribute('style',
      'position:fixed;inset:0;z-index:9999;display:none;pointer-events:none;' +
      'background:transparent;transition:background-color 100ms;');
    pill = document.createElement('div');
    pill.setAttribute('style',
      'position:absolute;top:1.25rem;left:50%;transform:translateX(-50%);' +
      'background:#4f46e5;color:#fff;padding:0.4rem 1rem;' +
      'border-radius:9999px;font:500 0.875rem system-ui,sans-serif;' +
      'box-shadow:0 2px 8px rgba(0,0,0,0.25);display:none;');
    pill.textContent = 'Rebuilding\\u2026';
    overlay.appendChild(pill);
    document.body.appendChild(overlay);
    return overlay;
  }
  function shade () {
    timer = null;
    if (!overlay || overlay.style.display !== 'block') return;
    overlay.style.background = 'rgba(249,250,251,0.55)';
    overlay.style.backdropFilter = 'blur(1px)';
    pill.style.display = 'block';
  }
  function show () {
    var el = ensureOverlay();
    el.style.display = 'block';
    if (!timer) timer = setTimeout(shade, shadeMs);
  }
  function hide () {
    if (timer) { clearTimeout(timer); timer = null; }
    if (overlay) {
      overlay.style.display = 'none';
      overlay.style.background = 'transparent';
      overlay.style.backdropFilter = 'none';
      pill.style.display = 'none';
    }
  }
  function controlTarget (evt) {
    var t = evt && evt.target;
    if (t && t.id && (t.tagName === 'INPUT' || t.tagName === 'SELECT')) return t;
    return null;
  }
  function elemOffset (e) {
    var x = 0, y = 0;
    while (e) { x += e.offsetLeft || 0; y += e.offsetTop || 0; e = e.offsetParent; }
    return { x: x, y: y };
  }
  function snapshotEvt (evt) {
    if (!evt || !evt.target) return null;
    var tgt = evt.target.nodeType === 1 ? evt.target : evt.target.parentElement;
    if (!tgt || !tgt.isConnected) return null;
    var box = tgt;
    while (box && box.tagName !== 'DIV' && box.tagName !== 'BODY') box = box.parentNode;
    if (!box) return null;
    var pos = elemOffset(box);
    var ox = (typeof evt.clientX === 'number') ? (evt.clientX - pos.x) : undefined;
    var oy = (typeof evt.clientY === 'number') ? (evt.clientY - pos.y) : undefined;
    if (ox === undefined || oy === undefined) return null;
    return { target: { tagName: 'DIV', offsetLeft: 0, offsetTop: 0, offsetParent: null }, clientX: ox, clientY: oy };
  }
  function postKey (evt, params) {
    var t = controlTarget(evt);
    if (t) return 'id:' + t.id;
    if (evt && evt.target && evt.target.id) return 'id:' + evt.target.id;
    if (typeof params === 'string') {
      var m = params.match(/(?:^|&)args=([^&]*)/);
      if (m) return 'args:' + m[1];
    }
    return 'seq:' + (++seq);
  }
  var origGdlAjax = null;
  function sendImmediate (evt, params, asynch, quiet, ctrlId, postedVal, isRetry) {
    inFlight = true;
    nextNonQuietXhr = true;
    inFlightCtrlId = ctrlId || null;
    inFlightPostedVal = postedVal;
    inFlightIsRetry = Boolean(isRetry);
    var el = inFlightCtrlId ? document.getElementById(inFlightCtrlId) : null;
    inFlightSyncSerial = el ? Number(el.dataset.scAppliedSerial || '0') : 0;
    show();
    try {
      var needsRetryMarker = inFlightIsRetry || Boolean(el && el.dataset.scReplyLost === '1');
      var sendParams = (needsRetryMarker && typeof params === 'string' && params.indexOf('jsvals=') === -1)
        ? (params + '&jsvals=%22showcase-retry%22')
        : params;
      return origGdlAjax.call(window, evt, sendParams, asynch, quiet);
    } finally {
      if (nextNonQuietXhr) {
        nextNonQuietXhr = false;
        inFlight = false;
        inFlightCtrlId = null;
        inFlightPostedVal = null;
        inFlightSyncSerial = 0;
        inFlightIsRetry = false;
        if (count === 0 && pendingQueue.size === 0) hide();
      }
    }
  }
  function drainQueue () {
    while (!inFlight && pendingQueue.size > 0) {
      var first = pendingQueue.entries().next().value;
      pendingQueue.delete(first[0]);
      var job = first[1];
      if (job.autoRetryCtrlId) {
        var retryEl = document.getElementById(job.autoRetryCtrlId);
        if (retryEl && retryEl.isConnected) {
          if (retryEl === document.activeElement &&
              typeof job.failedPostedVal === 'string' &&
              retryEl.value !== job.failedPostedVal) {
            continue;
          }
          dispatchingRetry = true;
          try {
            retryEl.dispatchEvent(new Event('change', { bubbles: true }));
          } finally {
            dispatchingRetry = false;
          }
        }
        continue;
      }
      sendImmediate(job.evtSnap || null, job.params, job.asynch, job.quiet, job.ctrlId, job.postedVal, false);
    }
    if (!inFlight && count === 0 && pendingQueue.size === 0) hide();
  }
  window.__scHasPendingPost = function (id) {
    return pendingQueue.has('id:' + id);
  };
  window.__scIsInFlightFor = function (id) {
    return Boolean(inFlight && inFlightCtrlId && inFlightCtrlId === id);
  };
  window.__scIsQueueIdle = function () {
    return !inFlight && count === 0 && pendingQueue.size === 0;
  };
  window.__scInFlightTimeoutMs = DEFAULT_TIMEOUT_MS;
  var origOpen = XMLHttpRequest.prototype.open;
  XMLHttpRequest.prototype.open = function (method, url, asynch) {
    this._gdlAjax = typeof url === 'string' && url.indexOf('/gdlAjax') === 0;
    this._isAsync = (asynch !== false);
    this._isQueuedNonQuiet = false;
    this._scTimedOut = false;
    return origOpen.apply(this, arguments);
  };
  var origSend = XMLHttpRequest.prototype.send;
  XMLHttpRequest.prototype.send = function () {
    if (this._gdlAjax) {
      var xhr = this;
      count++;
      var isQ = false;
      var reqCtrlId = null, reqPostedVal = null, reqSyncSerial = 0, reqIsRetry = false;
      var reqTimer = null;
      if (nextNonQuietXhr) {
        isQ = true;
        this._isQueuedNonQuiet = true;
        nextNonQuietXhr = false;
        reqCtrlId = inFlightCtrlId;
        reqPostedVal = inFlightPostedVal;
        reqSyncSerial = inFlightSyncSerial;
        reqIsRetry = inFlightIsRetry;
        var tMs = inFlightTimeoutMs();
        if (this._isAsync) {
          try { this.timeout = tMs; } catch (e) {}
        }
        this.addEventListener('timeout', function () {
          xhr._scTimedOut = true;
        });
        reqTimer = setTimeout(function () {
          if (xhr.readyState !== 4) {
            xhr._scTimedOut = true;
            try { xhr.abort(); } catch (e) {}
          }
        }, tMs + 50);
      }
      this.addEventListener('loadend', function () {
        if (reqTimer) { clearTimeout(reqTimer); reqTimer = null; }
        count = Math.max(0, count - 1);
        if (isQ) {
          var ok = !xhr._scTimedOut && xhr.status >= 200 && xhr.status < 300;
          if (reqCtrlId) {
            var el = document.getElementById(reqCtrlId);
            if (el) {
              if (ok) {
                delete el.dataset.scReplyLost;
                if (Number(el.dataset.scAppliedSerial || '0') === reqSyncSerial) {
                  el.dataset.scLastSubmitted = reqPostedVal;
                }
              } else {
                // Reply failed or timed out: server state is now unknown; flag control so any settling post carries showcase-retry, and queue one auto-resend unless already pending or this request was itself a resend.
                el.dataset.scReplyLost = '1';
                delete el.dataset.scLastSubmitted;
                if (!pendingQueue.has('id:' + reqCtrlId)) {
                  delete el.dataset.scLastPosted;
                  if (!reqIsRetry) {
                    pendingQueue.set('id:' + reqCtrlId, {
                      autoRetryCtrlId: reqCtrlId,
                      failedPostedVal: reqPostedVal,
                      isRetry: true
                    });
                  }
                }
              }
            }
          }
          inFlight = false;
          inFlightCtrlId = null;
          inFlightPostedVal = null;
          inFlightSyncSerial = 0;
          inFlightIsRetry = false;
        }
        if (count === 0 && pendingQueue.size === 0) hide();
        if (!inFlight && pendingQueue.size > 0) setTimeout(drainQueue, 0);
      });
    }
    return origSend.apply(this, arguments);
  };
  window.addEventListener('DOMContentLoaded', function () {
    origGdlAjax = window.gdlAjax;
    if (!origGdlAjax) return;
    window.gdlAjax = function (evt, params, asynch, quiet) {
      if (quiet) return origGdlAjax.apply(this, arguments);
      var key = postKey(evt, params);
      var ct = controlTarget(evt);
      var ctrlId = ct ? ct.id : null;
      var postedVal = ct ? ct.value : null;
      if (!dispatchingRetry && (inFlight || pendingQueue.size > 0)) {
        pendingQueue.set(key, {
          params: params,
          asynch: asynch,
          quiet: quiet,
          evtSnap: snapshotEvt(evt),
          ctrlId: ctrlId,
          postedVal: postedVal
        });
        show();
        return;
      }
      return sendImmediate(evt, params, asynch, quiet, ctrlId, postedVal, dispatchingRetry);
    };
  });
})();
")

   (showcase-focus-js "
(function () {
  window.__scSyncControls = function () {
    var box = document.getElementById('sc-control-sync');
    if (!box) return;
    var items = box.querySelectorAll('.sc-sync-item');
    for (var i = 0; i < items.length; i++) {
      var it = items[i];
      var id = it.getAttribute('data-id');
      var val = it.getAttribute('data-val');
      var serial = Number(it.getAttribute('data-serial') || '0');
      var el = id && document.getElementById(id);
      if (!el) continue;
      var prevSerial = Number(el.dataset.scAppliedSerial || '0');
      if (serial <= prevSerial) continue;
      el.dataset.scAppliedSerial = String(serial);
      if (window.__scHasPendingPost && window.__scHasPendingPost(id)) {
        delete el.dataset.scPendingSync;
        continue;
      }
      if (el === document.activeElement &&
          el.dataset.scLastPosted !== undefined &&
          el.value !== el.dataset.scLastPosted) {
        el.dataset.scPendingSync = val;
        el.dataset.scLastSubmitted = val;
        continue;
      }
      delete el.dataset.scPendingSync;
      if (el.value !== val) {
        el.value = val;
        el.dataset.scLastPosted = val;
      }
      el.dataset.scLastSubmitted = val;
    }
  };
  window.__scOnViewRefreshed = function () {
    var form = document.getElementById('sc-controls-form');
    if (!form) return;
    var ctrls = form.querySelectorAll('input, select');
    for (var i = 0; i < ctrls.length; i++) {
      var ctrl = ctrls[i];
      if (window.__scIsInFlightFor && window.__scIsInFlightFor(ctrl.id)) continue;
      delete ctrl.dataset.scReplyLost;
    }
  };
  window.addEventListener('DOMContentLoaded', function () {
    var form = document.getElementById('sc-controls-form');
    if (!form) return;
    var ctrls = form.querySelectorAll('input, select');
    for (var i = 0; i < ctrls.length; i++) {
      ctrls[i].dataset.scLastPosted = ctrls[i].value;
      ctrls[i].dataset.scLastSubmitted = ctrls[i].value;
    }
    var box = document.getElementById('sc-control-sync');
    if (box) {
      var items = box.querySelectorAll('.sc-sync-item');
      for (var j = 0; j < items.length; j++) {
        var it = items[j];
        var id = it.getAttribute('data-id');
        var el = id && document.getElementById(id);
        if (el) el.dataset.scAppliedSerial = it.getAttribute('data-serial') || '0';
      }
    }
    form.addEventListener('submit', function (e) {
      e.preventDefault();
    });
    form.addEventListener('change', function (e) {
      var t = e.target;
      if (t && (t.tagName === 'INPUT' || t.tagName === 'SELECT')) {
        var busyForField = (window.__scIsInFlightFor && window.__scIsInFlightFor(t.id)) ||
                           (window.__scHasPendingPost && window.__scHasPendingPost(t.id));
        if (busyForField) {
          if (t.value === t.dataset.scLastPosted) {
            e.stopPropagation();
            return;
          }
        } else if (t.dataset.scPendingSync === undefined &&
                   t.value === t.dataset.scLastSubmitted) {
          e.stopPropagation();
          return;
        }
        t.dataset.scLastPosted = t.value;
        delete t.dataset.scPendingSync;
      }
    }, true);
    form.addEventListener('focusout', function (e) {
      var t = e.target;
      if (!t || (t.tagName !== 'INPUT' && t.tagName !== 'SELECT')) return;
      if (window.__scHasPendingPost && window.__scHasPendingPost(t.id)) return;
      if (window.__scIsInFlightFor && window.__scIsInFlightFor(t.id)) {
        if (t.value !== t.dataset.scLastPosted) {
          t.dispatchEvent(new Event('change', { bubbles: true }));
        }
        return;
      }
      if (t.dataset.scPendingSync !== undefined) {
        var val = t.dataset.scPendingSync;
        delete t.dataset.scPendingSync;
        if (t.value !== val) t.value = val;
        t.dataset.scLastPosted = val;
        t.dataset.scLastSubmitted = val;
        return;
      }
      if (t.value !== t.dataset.scLastSubmitted) {
        t.dispatchEvent(new Event('change', { bubbles: true }));
      }
    });
    form.addEventListener('keydown', function (e) {
      if (e.key !== 'Enter') return;
      var t = e.target;
      if (t && t.tagName === 'INPUT') {
        e.preventDefault();
        var busyForField = (window.__scIsInFlightFor && window.__scIsInFlightFor(t.id)) ||
                           (window.__scHasPendingPost && window.__scHasPendingPost(t.id));
        var sameInFlight = busyForField && t.value === t.dataset.scLastPosted;
        if (!sameInFlight &&
            (t.value !== t.dataset.scLastSubmitted ||
             t.dataset.scPendingSync !== undefined ||
             busyForField)) {
          t.dispatchEvent(new Event('change', { bubbles: true }));
        }
      }
    });
  });
})();
")

   (additional-header-content
    (string-append
     (call-next-method)
     (with-lhtml-string ()
       (:style (str "
.sc-badge{display:inline-flex;align-items:center;padding:0.2rem 0.65rem;border-radius:9999px;background:#eef2ff;border:1px solid #c7d2fe;color:#4338ca;font-size:0.75rem;font-weight:700;letter-spacing:0.03em;text-transform:uppercase}
.sc-switcher{padding:0.4rem 0.7rem;border-radius:0.375rem;border:1px solid #d1d5db;background:#fff;color:#111827;font-size:0.875rem}
.sc-dl-btn{display:inline-flex;align-items:center;justify-content:center;padding:0.5rem 0.9rem;border-radius:0.375rem;border:1px solid #d1d5db;background:#fff;color:#1f2937;font-size:0.875rem;font-weight:600;text-decoration:none}
.sc-dl-btn:hover{background:#f9fafb;border-color:#6366f1;color:#4338ca}
.sc-dl-btn-primary{background:#4f46e5;border-color:#4f46e5;color:#fff}
.sc-dl-btn-primary:hover{background:#4338ca;color:#fff}
"))
       (:script (str (the showcase-focus-js))))))

   ;; Overridden from demo-ui-mixin so the pane offers X_ITE Shaded / Wireframe / Hidden line.
   ;; The View <select> sits outside viewport-area so replies do not replace it or drop its focus.
   (viewport-toolbar-html
    (with-lhtml-string ()
      (:div :class "absolute right-1 top-1 z-10 flex overflow-hidden rounded bg-white/80 text-xs shadow backdrop-blur select-none"
            :data-sc-refresh-serial (princ-to-string (the view-refresh-serial))
        (dolist (choice '((:x-ite "Shaded") (:svg "Wireframe") (:hidden-line "Hidden line")))
          (let ((active? (eql (first choice) (the graphics-format))))
            (htm (:span :class (if active?
                                   "px-2 py-0.5 bg-indigo-600 text-white"
                                   "px-2 py-0.5 cursor-pointer text-gray-600 hover:text-indigo-700")
                        :title (if active? "The current graphics format" "Switch the graphics format")
                        :onclick (unless active?
                                   (the (gdl-ajax-call :function-key :set-graphics-format!
                                                       :arguments (list (first choice)))))
                        (str (second choice)))))))))

   ;; Coerce live control values into validated model initargs and query hash table.
   (param-state
    (let ((initargs '())
          (table (make-hash-table :test #'equal))
          (specs (the param-specs)))
      (dotimes (i (length specs))
        (let* ((spec (nth i specs))
               (ctrl (the (control-for-spec spec)))
               (raw (the-object ctrl value))
               (val (coerce-param-value spec raw)))
          (setf (gethash (getf spec :key) table) val)
          (push val initargs)
          (push (getf spec :slot) initargs)))
      (cons initargs table)))

   (model-initargs (car (the param-state)))
   (param-values-table (cdr (the param-state)))

   (model
    (let ((cls (find-symbol-ci (getf (the demo) :class) (getf (the demo) :package))))
      (unless cls
        (error "Model class ~a not found in package ~a"
               (getf (the demo) :class) (getf (the demo) :package)))
      (apply #'make-object cls (the model-initargs))))

   (objects (list (the model)))
   (readouts (funcall (getf (the demo) :readouts-fn) (the model)))

   (control-sync-entries
    (loop for spec in (the param-specs)
          for ctrl = (the (control-for-spec spec))
          for serial = (the-object ctrl sync-serial)
          for raw-id = (the-object ctrl id)
          for id-str = (cond ((stringp raw-id) raw-id)
                             ((symbolp raw-id) (symbol-name raw-id))
                             (t (princ-to-string raw-id)))
          when (the-object ctrl last-posted-differs?)
            collect (list id-str
                          (the-object ctrl sync-value-string)
                          serial)))

   (control-sync-html
    (with-lhtml-string ()
      (:span :id "sc-control-sync" :style "display:none"
        (dolist (item (the control-sync-entries))
          (destructuring-bind (id val serial) item
            (htm (:span :class "sc-sync-item"
                        :data-id (escape-html id)
                        :data-val (escape-html val)
                        :data-serial (format nil "~d" serial))))))))

   (export-query
    (let ((tbl (the param-values-table)))
      (with-output-to-string (s)
        (let ((first? t))
          (dolist (spec (the param-specs))
            (let* ((key (getf spec :key))
                   (val (gethash key tbl)))
              (unless first? (write-char #\& s))
              (setf first? nil)
              (format s "~a=~a" key val)))))))

   (body
    (let* ((demo (the demo))
           (slug (getf demo :slug))
           (title (getf demo :title))
           (badge (getf demo :badge))
           (subtitle (getf demo :subtitle))
           (src-label (let ((sys (getf demo :source-system)))
                        (if sys
                            (format nil "~a/source/*.lisp" sys)
                            (format nil "showcase/source/~a" (getf demo :source-file)))))
           (source-text (read-demo-source demo))
           (src-lines (line-count source-text)))
      (with-lhtml-string ()
        (:div :class "max-w-7xl mx-auto p-6"
          (:div :class "mb-4 flex flex-wrap items-center justify-between gap-4"
            (:div :class "flex items-center gap-4"
              (:a :href (format nil "/gallery/#exhibit-~a" slug)
                  :class "text-sm font-medium text-indigo-600 hover:text-indigo-500"
                  "← Back to Gallery")
              (when gwl:*developing?*
                (htm (:div :class "text-xs text-gray-500 [&_a]:text-indigo-600 [&_a]:font-medium [&_p]:m-0"
                       (str (the development-links))))))
            (:div :class "flex items-center gap-2"
              (:label :for "sc-switcher" :class "text-xs font-medium text-gray-500" "Showcase:")
              (:select :id "sc-switcher" :class "sc-switcher" :aria-label "Switch showcase demo"
                       :onchange (format nil "if(this.value){location.href='~a/demo/'+this.value;}"
                                         (or demos-common:*url-prefix* ""))
                (dolist (other *showcase-demos*)
                  (let ((oslug (getf other :slug))
                        (otitle (getf other :title)))
                    (htm (:option :value oslug :selected (when (string= oslug slug) "selected")
                                  (str (escape-html otitle)))))))))

          (:div :class "mb-6"
            (:div :class "flex flex-wrap items-center gap-3 mb-2"
              (:h1 :class "text-3xl font-bold text-gray-900" (str (escape-html title)))
              (:span :class "sc-badge" (str (escape-html badge))))
            (:p :class "text-base text-gray-600 max-w-5xl" (str (escape-html subtitle))))

          (:div :class "grid grid-cols-1 lg:grid-cols-3 gap-6"
            (:div :class "lg:col-span-2 space-y-6"
              (str (the (card :title "Interactive 3D Viewport"
                              :subtitle "Drag to orbit, scroll to zoom, right-drag to pan. Your custom viewpoint persists across parameter updates and reloads (use ↺ to reset view)."
                              :content (with-lhtml-string ()
                                         (:div :class "relative" :style "height: 540px;"
                                           (str (the viewport-area div))
                                           (:div :class "absolute left-1 top-1 z-20 flex items-center rounded bg-white/80 px-2 py-0.5 text-xs shadow backdrop-blur select-none"
                                             (:span :class "text-gray-600" "View")
                                             (str (the view-control form-control))))))))
              (str (the stats-section div)))

            (:div :class "space-y-6"
              (str (the (card :title "Parametric Controls"
                              :subtitle "Values rebuild the live Gendl model over gdlAjax while preserving your 3D viewpoint."
                              :content (with-lhtml-string ()
                                         (:div :class "p-6"
                                           (str (the control-form))
                                           (str (the control-sync-section div))
                                           (str (the download-section div)))))))))

          (:div :class "mt-6"
            (str (the (card :title "Gendl Source Code"
                            :subtitle (format nil "Reconstituted live object definition plus complete source (~a, ~d lines)."
                                              src-label src-lines)
                            :content (with-lhtml-string ()
                                       (str (the source-code-panes))
                                       (:details :class "border-t border-gray-200"
                                         (:summary :class "px-6 py-3 cursor-pointer select-none font-mono text-sm font-medium text-indigo-700 hover:bg-gray-50"
                                           (fmt "Full source: ~a (~d lines)" src-label src-lines))
                                         (:div :class "src-pane"
                                           (:pre (:code (str (escape-html source-text)))))))))))))))

   ;; Runtime slot keeps with-form-string's :on-submit non-constant for Allegro reachability checks.
   (controls-form-on-submit "return false;")

   (control-form
    (with-form-string (:id "sc-controls-form" :class "space-y-4" :on-submit (the controls-form-on-submit))
      (dolist (spec (the param-specs))
        (let* ((unit (or (getf spec :unit) ""))
               (lo (getf spec :min))
               (hi (getf spec :max))
               (label (if (and lo hi)
                          (format nil "~a (~a..~a~@[ ~a~])"
                                  (getf spec :label) lo hi (when (plusp (length unit)) unit))
                          (getf spec :label))))
          (htm (str (the (param-field label (the (control-for-spec spec))))))))))

   (stats-row
    (with-lhtml-string ()
      (progn (the view-refresh-serial) nil)
      (:div :class "bg-white rounded-lg shadow-lg overflow-hidden"
        (:div :class "px-6 py-4 bg-gray-50 border-b border-gray-200"
          (:h3 :class "text-lg font-medium text-gray-900" "Live Derived Engineering Readouts"))
        (:div :class "p-6 grid grid-cols-2 sm:grid-cols-3 gap-4"
          (dolist (r (the readouts))
            (htm (:div :class "rounded-md border border-gray-200 bg-gray-50 p-3"
                   (:div :class "text-xs text-gray-500" (str (escape-html (gethash "label" r))))
                   (:div :class "mt-1 text-lg font-bold text-gray-900 tabular-nums"
                     (str (escape-html (gethash "value" r)))
                     (let ((u (gethash "unit" r)))
                       (when (and u (plusp (length u)))
                         (htm (:span :class "ml-1 text-xs font-medium text-gray-500"
                                     (str (escape-html u))))))))))))))

   (download-buttons
    (let* ((refresh-serial (the view-refresh-serial))
           (slug (getf (the demo) :slug))
           (prefix (or demos-common:*url-prefix* ""))
           (qs (the export-query))
           (stl-ok? (stl-export-available?)))
      (declare (ignore refresh-serial))
      (flet ((dl (ext)
               (format nil "~a/demo/~a/export.~a?~a" prefix slug ext qs)))
        (with-lhtml-string ()
          (:div :class "mt-6 pt-6 border-t border-gray-200 space-y-3"
            (:div :class "text-xs font-semibold uppercase tracking-wider text-gray-500" "Export 3D Model")
            (:div :class "flex flex-wrap gap-2"
              (when stl-ok?
                (htm (:a :href (dl "stl") :download (format nil "~a.stl" slug)
                         :class "sc-dl-btn sc-dl-btn-primary" "Download .STL"))))
            (:p :class "text-xs text-gray-500"
                "Exports reflect your live parameter values from Gendl's native STL lens.")))))))

  :functions
  ((bump-view-refresh!
    ()
    (the (set-slot! :view-refresh-serial (1+ (the view-refresh-serial)))))

   (set-js-vals!
    (vals)
    (when (equal vals "showcase-retry")
      (the (bump-view-refresh!))))

   (control-for-spec (spec)
     (if (eq (getf spec :type) :select)
         (the (menu-controls (or (position spec (the menu-specs) :test #'eq) 0)))
         (the (number-controls (or (position spec (the number-specs) :test #'eq) 0))))))

  :objects
  ((view-control :type 'showcase-view-control
                 :default (the view-projection-key)
                 :size 1
                 :ajax-submit-on-change? t
                 :class "cursor-pointer text-xs text-gray-700"
                 :style "background:transparent;border:0;padding:0 0 0 0.25rem"
                 :choice-plist (list (the view-projection-key) "Default"
                                     :trimetric "Trimetric"
                                     :front "Front" :rear "Rear"
                                     :left "Left" :right "Right"
                                     :top "Top" :bottom "Bottom"))

   (number-controls :type 'showcase-number-control
                    :sequence (:size (length (the number-specs)))
                    :spec (nth (the-child index) (the number-specs)))

   (menu-controls :type 'showcase-menu-control
                  :sequence (:size (length (the menu-specs)))
                  :spec (nth (the-child index) (the menu-specs)))

   (control-sync-section :type 'gwl:base-html-div
                         :inner-html (the control-sync-html)
                         :js-to-eval (if (the control-sync-entries)
                                         "window.__scSyncControls && window.__scSyncControls();"
                                         ""))

   (stats-section :type 'gwl:base-html-div
                  :inner-html (the stats-row)
                  :js-to-eval "window.__scOnViewRefreshed && window.__scOnViewRefreshed();")

   (download-section :type 'gwl:base-html-div
                     :inner-html (the download-buttons)
                     :js-to-eval "window.__scOnViewRefreshed && window.__scOnViewRefreshed();")))

(defun handle-showcase-export (demo kind req ent)
  (let ((slug (getf demo :slug))
        (query (net.aserve:request-query req)))
    (cond
      ((and (eq kind :stl) (not (stl-export-available?)))
       (net.aserve:with-http-response (req ent :response net.aserve:*response-not-implemented*
                                               :content-type "text/plain; charset=utf-8")
         (net.aserve:with-http-body (req ent)
           (write-string "STL export is unavailable on this Gendl image." net.html.generator:*html-stream*))))
      ((and (member kind '(:usda :usdz)) (not (usd-export-available?)))
       (net.aserve:with-http-response (req ent :response net.aserve:*response-not-implemented*
                                               :content-type "text/plain; charset=utf-8")
         (net.aserve:with-http-body (req ent)
           (write-string "OpenUSD export is unavailable on this Gendl image." net.html.generator:*html-stream*))))
      (t
       (multiple-value-bind (model param-table build-ms readouts)
           (build-showcase-model demo query)
         (declare (ignore param-table build-ms readouts))
         (ecase kind
           (:stl
            (let ((octets (model-stl-bytes model :sections (or (getf demo :stl-sections) 24))))
              (net.aserve:with-http-response (req ent :content-type "model/stl" :format :binary)
                (setf (net.aserve:reply-header-slot-value req :content-disposition)
                      (format nil "attachment; filename=\"~a.stl\"" slug))
                (net.aserve:with-http-body (req ent)
                  (write-sequence octets net.html.generator:*html-stream*)))))
           (:usda
            (let ((text (model-usda-string model)))
              (net.aserve:with-http-response (req ent :content-type "model/vnd.usda; charset=utf-8")
                (setf (net.aserve:reply-header-slot-value req :content-disposition)
                      (format nil "attachment; filename=\"~a.usda\"" slug))
                (net.aserve:with-http-body (req ent)
                  (write-string text net.html.generator:*html-stream*)))))
           (:usdz
            (let ((octets (model-usdz-bytes model)))
              (net.aserve:with-http-response (req ent :content-type "model/vnd.usdz+zip" :format :binary)
                (setf (net.aserve:reply-header-slot-value req :content-disposition)
                      (format nil "attachment; filename=\"~a.usdz\"" slug))
                (net.aserve:with-http-body (req ent)
                  (write-sequence octets net.html.generator:*html-stream*)))))))))))
