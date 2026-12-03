;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Interactive 3D X_ITE web framework for the nine flagship Gallery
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

(defun line-count (text)
  (if (or (null text) (zerop (length text)))
      0
      (let ((n (count #\Newline text)))
        (if (char= (char text (1- (length text))) #\Newline) n (1+ n)))))

;;; ------------------------------------------------------------------
;;; Readout & Parameter Registry for all 9 Flagship Exhibits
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
    :category "architecture"
    :subtitle "Classical Nagara temple geometry governed by harmonic proportions: stepped jagati plinth, pillared mandapa hall, curvilinear pancharatha shikhara tower, clustered urushringa sub-spires, fluted amalaka, and golden kalasha."
    :source-file "devotional-sanctuary.lisp"
    :package :genworks.gallery.devotional-sanctuary
    :class "DEVOTIONAL-SANCTUARY"
    :hero-view '(0.82 -1.0 0.42)
    :default-theme :dark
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
    :category "architecture"
    :subtitle "Helical twisting superellipse mega-spire with continuous floor plates, emerald sky-garden setbacks, staggered satellite towers, arched skybridges, concentric transit rings, and a radial solar-canopy plaza."
    :source-file "arcology-metropolis.lisp"
    :package :genworks.gallery.arcology-metropolis
    :class "ARCOLOGY-METROPOLIS"
    :hero-view '(0.85 -1.0 0.55)
    :default-theme :dark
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
    :category "aero-energy"
    :subtitle "Twisted NACA 4-digit airfoil blades lofted across five radial stations with chord taper and sweep, radiating from a bolted hub drum, parabolic ogive nose spinner, and 18-vane aft stator diffuser."
    :source-file "turbine-rotor.lisp"
    :package :genworks.gallery.turbine-rotor
    :class "TURBINE-ROTOR"
    :hero-view '(0.72 -0.82 0.78)
    :default-theme :dark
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
              (make-readout "Flow Annulus Area" (format nil "~,0f" annulus) "cm²")
              (make-readout "Mean Blade Solidity" (format nil "~,2f" solidity) "")
              (make-readout "Aerodynamic Span" (format nil "~,1f" span) "mm")))))

   (list
    :slug "swept-wing"
    :title "Swept Transonic Wing & Turbofan"
    :badge "Aerospace"
    :category "aero-energy"
    :subtitle "Multi-station NACA lofted transport wing combining quarter-chord sweep, dihedral, washout twist, and an upward blended winglet. Translucent skin reveals internal spars, airfoil ribs, and an under-wing turbofan nacelle."
    :source-file "swept-wing.lisp"
    :package :genworks.gallery.swept-wing
    :class "SWEPT-WING"
    :hero-view '(-0.78 -0.92 0.52)
    :default-theme :dark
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
    :category "civil"
    :subtitle "Twin diamond A-frame concrete pylons rising above an extruded trapezoidal box-girder road deck, anchoring dual-plane semi-fan arrays of tensioned steel stay cables with live strand takeoff."
    :source-file "cable-stayed-bridge.lisp"
    :package :genworks.gallery.cable-stayed-bridge
    :class "CABLE-STAYED-BRIDGE"
    :hero-view '(0.55 -1.0 0.34)
    :default-theme :dark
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
        (list (make-readout "Total Bridge Length" (format nil "~,0f" total-l) "m")
              (make-readout "Total Stay Cables" (format nil "~d" cnt) "strands")
              (make-readout "Total Steel Strand" (format-thousands strand) "m")
              (make-readout "Navigation Clearance" (format nil "~,1f" clear) "m")
              (make-readout "Pylon / Main Span" (format nil "~,2f" h-ratio) "")))))

   (list
    :slug "planetary-gear-stage"
    :title "Planetary Epicyclic Gear Stage"
    :badge "Bosch Automotive Handbook"
    :category "automotive"
    :subtitle "Solid-modeled involute external sun and planet gears meshing inside an internal ring gear with united carrier plate and pins. A declarative tooth solver automatically satisfies coaxiality, assembly divisibility, and clearance."
    :source-file "planetary-gear-stage.lisp"
    :package :genworks.gallery.planetary-gear
    :class "PLANETARY-GEAR-STAGE"
    :hero-view '(0.65 -0.80 0.85)
    :default-theme :dark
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
    :badge "Bosch Automotive Handbook"
    :category "automotive"
    :subtitle "Toothed conical drive pinion, crown ring gear, differential side and spider gears, hollow carrier cage, and output half-shafts modeled from pitch-cone geometry with live cornering kinematics."
    :source-file "bevel-differential.lisp"
    :package :genworks.gallery.bevel-differential
    :class "BEVEL-DIFFERENTIAL"
    :hero-view '(0.72 -0.95 0.58)
    :default-theme :dark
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
              (make-readout "Half-Shaft Torque" (format nil "~,0f" hst) "N·m")
              (make-readout "Left / Right Wheel RPM" (format nil "~,0f / ~,0f" ls rs) "RPM")
              (make-readout "Spider Pinion Speed" (format nil "~,1f" sp) "RPM")
              (make-readout "Road Speed" (format nil "~,1f" kmh) "km/h")
              (make-readout "Gearset Steel Mass" (format nil "~,2f" mass) "kg")))))

   (list
    :slug "ventilated-disc-brake"
    :title "Ventilated Disc Brake & Caliper"
    :badge "Bosch Automotive Handbook"
    :category "automotive"
    :subtitle "Boolean-subtracted ventilated cast-iron brake rotor with radial cooling vanes, lug stud holes, bored floating hydraulic caliper housing, and copper piston driven by hydraulic line pressure."
    :source-file "ventilated-disc-brake.lisp"
    :package :genworks.gallery.disc-brake
    :class "VENTILATED-DISC-BRAKE"
    :hero-view '(0.78 -0.82 0.48)
    :default-theme :dark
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
    :badge "Bosch Automotive Handbook"
    :category "automotive"
    :subtitle "Short-long arm four-bar suspension corner solved at arbitrary bump or rebound travel via an embedded Newton-Raphson solver, computing dynamic camber, roll center, coil motion ratio, and wheel rate."
    :source-file "double-wishbone-suspension.lisp"
    :package :genworks.gallery.double-wishbone
    :class "DOUBLE-WISHBONE-SUSPENSION"
    :hero-view '(0.72 -0.92 0.42)
    :default-theme :dark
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
        (list (make-readout "Dynamic Camber" (format nil "~+,2f" camber) "°")
              (make-readout "Roll-Center Height" (format nil "~,1f" rc) "mm")
              (make-readout "Coil Motion Ratio" (format nil "~,3f" mr) "")
              (make-readout "Effective Wheel Rate" (format nil "~,1f" wr) "N/mm")
              (make-readout "Coil-Over Length" (format nil "~,1f" sl) "mm")
              (make-readout "Bored Wheel Mass" (format nil "~,2f" wm) "kg")))))))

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
         (let ((*read-eval* nil))
           (let ((val (ignore-errors (read-from-string trimmed))))
             (when (numberp val) val))))))
    (t nil)))

(defun coerce-param-value (spec raw)
  "Validate and clamp RAW against parameter SPEC."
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
              (clamped (max lo (min hi num))))
         (if (eq type :integer)
             (round clamped)
             (float clamped 1.0d0)))))))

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
;;; Studio-Lit Y-Up X3D 4.0 Document Generation for X_ITE
;;; ------------------------------------------------------------------

(defun model-x3d-document (model hero-view &key (theme :dark))
  "Emit a standalone Y-up X3D 4.0 document for MODEL with studio 3-point
lighting, hero + orthographic viewpoints, and a dark or light backdrop."
  (destructuring-bind (hx hy hz) hero-view
    (let* ((hero-vec (unitize-vector (make-vector hx hy hz)))
           (wd (make-object 'gwl:web-drawing
                            :object-roots (list model)
                            :view :hero
                            :projection-vector hero-vec
                            :view-vectors (list :hero hero-vec
                                                :front (make-vector 0 -1 0)
                                                :right (make-vector 1 0 0)
                                                :top (make-vector 0 0 1))))
           (viewpoints-xml
             (with-output-to-string (ss)
               (with-format (geom-base:x3d ss)
                 (write-the-object wd (viewpoints :y-up? t :navigation-info? nil)))))
           (geom-xml
             (with-output-to-string (ss)
               (with-format (geom-base:x3d ss)
                 (write-the-object model (cad-output-tree :header? nil)))))
           (rot-str (if (boundp 'geom-base::*z-up->y-up-rotation-string*)
                        geom-base::*z-up->y-up-rotation-string*
                        "1 0 0 -1.5707963267948966"))
           (dark? (not (eq theme :light)))
           (sky (if dark? "0.043 0.067 0.125" "0.935 0.953 0.976"))
           (ground (if dark? "0.024 0.039 0.075" "0.885 0.910 0.945")))
      (with-output-to-string (out)
        (write-string "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" out)
        (write-string "<X3D profile=\"Interchange\" version=\"4.0\"><head>" out)
        (write-string "<component name=\"Shape\" level=\"2\"/><component name=\"Navigation\" level=\"2\"/>" out)
        (when (or (search "<Text " geom-xml) (search "<Text>" geom-xml))
          (write-string "<component name=\"Text\" level=\"1\"/>" out))
        (write-string "</head><Scene>" out)
        (write-string "<NavigationInfo DEF=\"studio-nav\" type='\"EXAMINE\" \"ANY\"' headlight=\"true\" transitionTime=\"0.25\"></NavigationInfo>" out)
        (format out "<Background DEF=\"studio-bg\" skyColor=\"~a\" groundColor=\"~a\"></Background>" sky ground)
        ;; Three-point studio lighting (warm key, cool sky fill, subtle rim)
        (write-string "<DirectionalLight direction=\"-0.52 -0.74 -0.42\" intensity=\"0.95\" color=\"1.0 0.97 0.92\" ambientIntensity=\"0.22\"></DirectionalLight>" out)
        (write-string "<DirectionalLight direction=\"0.68 -0.22 0.68\" intensity=\"0.45\" color=\"0.78 0.88 1.0\" ambientIntensity=\"0.10\"></DirectionalLight>" out)
        (write-string "<DirectionalLight direction=\"0.12 0.58 0.80\" intensity=\"0.38\" color=\"0.95 0.96 1.0\"></DirectionalLight>" out)
        (write-string viewpoints-xml out)
        (format out "<Transform DEF=\"model-world\" rotation=\"~a\">" rot-str)
        (write-string geom-xml out)
        (write-string "</Transform></Scene></X3D>" out)))))

;;; ------------------------------------------------------------------
;;; Export Helpers (STL + Feature-Detected OpenUSD)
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
;;; Interactive Studio CSS & Client Script
;;; ------------------------------------------------------------------

(defparameter *showcase-css*
  ":root {
  --bg: #070b14;
  --surface: #0f172a;
  --surface-2: #162036;
  --rule: rgba(148, 163, 184, 0.22);
  --rule-soft: rgba(148, 163, 184, 0.13);
  --ink: #f8fafc;
  --ink-muted: #94a3b8;
  --ink-dim: #64748b;
  --accent: #6366f1;
  --accent-hi: #818cf8;
  --accent-bg: #4f46e5;
  --emerald: #34d399;
}
*, *::before, *::after { box-sizing: border-box; }
html, body {
  margin: 0; padding: 0;
  background: var(--bg); color: var(--ink);
  font-family: Inter, ui-sans-serif, system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif;
  -webkit-font-smoothing: antialiased;
  overflow-x: hidden;
}
a { color: var(--accent-hi); text-decoration: none; }
a:hover { text-decoration: underline; }

.sc-topbar {
  position: sticky; top: 0; z-index: 30;
  display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between;
  gap: 0.75rem 1.25rem;
  padding: 0.8rem 1.25rem;
  background: rgba(11, 17, 32, 0.92);
  backdrop-filter: blur(10px);
  border-bottom: 1px solid var(--rule);
}
.sc-topbar-left { display: flex; flex-wrap: wrap; align-items: center; gap: 0.75rem; min-width: 0; }
.sc-back {
  display: inline-flex; align-items: center; gap: 0.35rem;
  padding: 0.36rem 0.72rem; border-radius: 0.5rem;
  border: 1px solid var(--rule); background: var(--surface);
  color: var(--ink); font-size: 0.82rem; font-weight: 600;
  transition: border-color 0.15s, background-color 0.15s;
}
.sc-back:hover { border-color: var(--accent-hi); background: var(--surface-2); text-decoration: none; }
.sc-badge {
  display: inline-flex; align-items: center;
  padding: 0.2rem 0.62rem; border-radius: 9999px;
  font-size: 0.7rem; font-weight: 700; letter-spacing: 0.05em; text-transform: uppercase;
  color: #c7d2fe; background: rgba(99, 102, 241, 0.18); border: 1px solid rgba(129, 140, 248, 0.32);
}
.sc-title { margin: 0; font-size: 1.08rem; font-weight: 700; letter-spacing: -0.01em; color: var(--ink); }

.sc-topbar-right { display: flex; flex-wrap: wrap; align-items: center; gap: 0.6rem; }
.sc-switcher {
  max-width: 240px; padding: 0.38rem 0.65rem; border-radius: 0.5rem;
  border: 1px solid var(--rule); background: var(--surface); color: var(--ink);
  font-size: 0.82rem; font-weight: 500; cursor: pointer;
}
.sc-status {
  display: inline-flex; align-items: center; gap: 0.4rem;
  padding: 0.3rem 0.68rem; border-radius: 9999px;
  border: 1px solid rgba(52, 211, 153, 0.32); background: rgba(16, 185, 129, 0.12);
  color: #a7f3d0; font-size: 0.75rem; font-weight: 600; font-variant-numeric: tabular-nums;
}
.sc-status-dot { width: 7px; height: 7px; border-radius: 9999px; background: var(--emerald); }
.sc-status.is-busy { border-color: rgba(129, 140, 248, 0.45); background: rgba(99, 102, 241, 0.18); color: #e0e7ff; }
.sc-status.is-busy .sc-status-dot { background: var(--accent-hi); }

.sc-shell { max-width: 1480px; margin: 0 auto; padding: 1.1rem 1.25rem 2rem; }
.sc-subtitle { margin: 0 0 1rem; max-width: 68rem; font-size: 0.92rem; line-height: 1.55; color: var(--ink-muted); }

.sc-workspace {
  display: grid; grid-template-columns: minmax(0, 1fr) 360px;
  gap: 1.15rem; align-items: start;
}
@media (max-width: 980px) {
  .sc-workspace { grid-template-columns: minmax(0, 1fr); }
}

.sc-panel {
  border-radius: 0.9rem; border: 1px solid var(--rule);
  background: var(--surface); overflow: hidden;
  box-shadow: 0 12px 32px rgba(0, 0, 0, 0.35);
}
.sc-tabs {
  display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between;
  gap: 0.5rem; padding: 0.55rem 0.85rem;
  background: #0b1120; border-bottom: 1px solid var(--rule-soft);
}
.sc-tab-group { display: inline-flex; gap: 0.35rem; }
.sc-tab {
  padding: 0.42rem 0.85rem; border-radius: 0.48rem;
  border: 1px solid transparent; background: transparent;
  color: var(--ink-muted); font-size: 0.82rem; font-weight: 600; cursor: pointer;
  transition: background-color 0.15s, color 0.15s, border-color 0.15s;
}
.sc-tab:hover { color: var(--ink); background: rgba(148, 163, 184, 0.1); }
.sc-tab[aria-selected='true'] {
  color: #ffffff; background: var(--accent-bg); border-color: var(--accent-hi);
}

.sc-stage-wrap { position: relative; width: 100%; height: 540px; background: #0b1120; }
@media (max-width: 640px) {
  .sc-stage-wrap { height: 360px; }
}
.sc-stage-wrap[data-studio='light'] { background: #eef3f9; }
x3d-canvas#showcase-x3d { width: 100%; height: 100%; display: block; outline: none; }

.sc-view-bar {
  position: absolute; top: 0.7rem; left: 0.7rem; right: 0.7rem; z-index: 10;
  display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between;
  gap: 0.45rem; pointer-events: none;
}
.sc-btn-group {
  display: inline-flex; flex-wrap: wrap; overflow: hidden;
  border-radius: 0.5rem; border: 1px solid rgba(148, 163, 184, 0.28);
  background: rgba(11, 17, 32, 0.82); backdrop-filter: blur(8px);
  pointer-events: auto;
}
.sc-view-btn {
  padding: 0.34rem 0.64rem; border: 0; border-right: 1px solid rgba(148, 163, 184, 0.18);
  background: transparent; color: #e2e8f0; font-size: 0.74rem; font-weight: 600; cursor: pointer;
}
.sc-view-btn:last-child { border-right: 0; }
.sc-view-btn:hover { background: rgba(99, 102, 241, 0.32); color: #fff; }
.sc-view-btn.is-active { background: var(--accent-bg); color: #fff; }

.sc-orbit-hint {
  position: absolute; bottom: 0.65rem; left: 0.75rem; z-index: 10; pointer-events: none;
  padding: 0.24rem 0.62rem; border-radius: 9999px;
  background: rgba(11, 17, 32, 0.72); border: 1px solid rgba(148, 163, 184, 0.22);
  color: #cbd5e1; font-size: 0.72rem;
}
.sc-busy-pill {
  position: absolute; bottom: 0.65rem; right: 0.75rem; z-index: 12; pointer-events: none;
  padding: 0.28rem 0.78rem; border-radius: 9999px;
  background: var(--accent-bg); color: #fff; font-size: 0.76rem; font-weight: 600;
  box-shadow: 0 4px 14px rgba(0, 0, 0, 0.4);
  opacity: 0; transform: translateY(4px); transition: opacity 0.15s, transform 0.15s;
}
.sc-busy-pill.is-visible { opacity: 1; transform: translateY(0); }

.sc-source-panel[hidden], .sc-viewport-panel[hidden] { display: none !important; }
.sc-source-head {
  display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between;
  gap: 0.6rem; padding: 0.75rem 1rem;
  background: #0f172a; border-bottom: 1px solid var(--rule-soft);
}
.sc-source-meta { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace; font-size: 0.78rem; color: var(--ink-muted); }
.sc-source-actions { display: flex; flex-wrap: wrap; align-items: center; gap: 0.5rem; }
.sc-soon-pill {
  display: inline-flex; align-items: center; padding: 0.24rem 0.66rem; border-radius: 9999px;
  background: rgba(99, 102, 241, 0.14); border: 1px solid rgba(129, 140, 248, 0.28);
  color: #c7d2fe; font-size: 0.73rem; font-weight: 600;
}
.sc-copy-btn {
  padding: 0.38rem 0.8rem; border-radius: 0.45rem;
  border: 1px solid var(--accent-hi); background: var(--accent-bg); color: #fff;
  font-size: 0.78rem; font-weight: 600; cursor: pointer;
}
.sc-copy-btn:hover { background: #4338ca; }
.sc-source-pre {
  margin: 0; padding: 1rem 1.15rem; max-height: 500px; overflow: auto;
  background: #070b14; color: #dbeafe;
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-size: 0.8rem; line-height: 1.56; tab-size: 2; white-space: pre;
}

.sc-readouts-wrap { margin-top: 1.1rem; }
.sc-section-label {
  margin: 0 0 0.6rem; font-size: 0.74rem; font-weight: 700;
  letter-spacing: 0.06em; text-transform: uppercase; color: var(--ink-muted);
}
.sc-readouts-grid {
  display: grid; grid-template-columns: repeat(auto-fit, minmax(150px, 1fr));
  gap: 0.7rem;
}
.sc-metric {
  padding: 0.78rem 0.9rem; border-radius: 0.75rem;
  border: 1px solid var(--rule); background: var(--surface);
  transition: border-color 0.25s;
}
.sc-metric.is-flash { border-color: var(--accent-hi); }
.sc-metric-label { font-size: 0.73rem; color: var(--ink-muted); line-height: 1.3; }
.sc-metric-val {
  margin-top: 0.28rem; font-size: 1.18rem; font-weight: 700; color: var(--ink);
  font-variant-numeric: tabular-nums;
}
.sc-metric-unit { margin-left: 0.24rem; font-size: 0.78rem; font-weight: 500; color: var(--ink-muted); }

.sc-side { display: flex; flex-direction: column; gap: 1rem; }
.sc-card-head {
  display: flex; align-items: center; justify-content: space-between; gap: 0.5rem;
  padding: 0.8rem 1rem; background: #0b1120; border-bottom: 1px solid var(--rule-soft);
}
.sc-card-title { margin: 0; font-size: 0.92rem; font-weight: 700; color: var(--ink); }
.sc-reset-btn {
  padding: 0.26rem 0.62rem; border-radius: 0.42rem;
  border: 1px solid var(--rule); background: var(--surface); color: var(--ink-muted);
  font-size: 0.74rem; font-weight: 600; cursor: pointer;
}
.sc-reset-btn:hover { color: var(--ink); border-color: var(--accent-hi); }
.sc-controls-body { padding: 0.95rem 1rem; display: flex; flex-direction: column; gap: 0.92rem; }
.sc-ctrl-row { display: flex; flex-direction: column; gap: 0.34rem; }
.sc-ctrl-top { display: flex; align-items: baseline; justify-content: space-between; gap: 0.5rem; }
.sc-ctrl-label { font-size: 0.82rem; font-weight: 600; color: #e2e8f0; }
.sc-ctrl-val {
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-size: 0.8rem; font-weight: 700; color: #c7d2fe; font-variant-numeric: tabular-nums;
}
.sc-range {
  width: 100%; height: 6px; margin: 0.1rem 0; accent-color: #6366f1; cursor: pointer;
}
.sc-select {
  width: 100%; padding: 0.42rem 0.62rem; border-radius: 0.45rem;
  border: 1px solid var(--rule); background: #0b1120; color: var(--ink);
  font-size: 0.84rem; cursor: pointer;
}
.sc-ctrl-bounds {
  display: flex; justify-content: space-between; font-size: 0.69rem; color: var(--ink-dim);
  font-variant-numeric: tabular-nums;
}

.sc-export-body { padding: 0.95rem 1rem; display: flex; flex-direction: column; gap: 0.6rem; }
.sc-dl-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(96px, 1fr)); gap: 0.55rem; }
.sc-dl-btn {
  display: inline-flex; align-items: center; justify-content: center; gap: 0.35rem;
  padding: 0.55rem 0.72rem; border-radius: 0.5rem;
  border: 1px solid rgba(129, 140, 248, 0.38); background: rgba(99, 102, 241, 0.16);
  color: #e0e7ff; font-size: 0.8rem; font-weight: 700; text-align: center;
  transition: background-color 0.15s, border-color 0.15s;
}
.sc-dl-btn:hover { background: var(--accent-bg); border-color: var(--accent-hi); color: #fff; text-decoration: none; }
.sc-dl-btn-primary { background: var(--accent-bg); border-color: var(--accent-hi); color: #fff; }
.sc-dl-btn-primary:hover { background: #4338ca; }
.sc-export-note { margin: 0; font-size: 0.75rem; line-height: 1.45; color: var(--ink-muted); }
.sc-error-banner {
  margin-top: 0.6rem; padding: 0.55rem 0.75rem; border-radius: 0.5rem;
  background: rgba(220, 38, 38, 0.18); border: 1px solid rgba(248, 113, 113, 0.45);
  color: #fecaca; font-size: 0.8rem;
}
.sc-error-banner[hidden] { display: none !important; }
")

(defparameter *showcase-js*
  "(function () {
  var cfg = window.SHOWCASE_CONFIG || {};
  var slug = cfg.slug || '';
  var baseUrl = (cfg.urlPrefix || '') + '/demo/' + slug;
  var canvas = document.getElementById('showcase-x3d');
  var stageWrap = document.getElementById('sc-stage-wrap');
  var busyPill = document.getElementById('sc-busy-pill');
  var statusEl = document.getElementById('sc-status');
  var statusText = document.getElementById('sc-status-text');
  var errEl = document.getElementById('sc-error');
  var readoutsGrid = document.getElementById('sc-readouts-grid');
  var form = document.getElementById('sc-controls-form');
  var currentTheme = cfg.defaultTheme || 'dark';
  var xiteBrowser = null;
  var pendingTimer = null;
  var inFlight = 0;
  var requestSeq = 0;
  var hasLoadedOnce = false;

  function setBusy(on, label) {
    if (busyPill) {
      busyPill.textContent = label || 'Rebuilding model...';
      busyPill.classList.toggle('is-visible', !!on);
    }
    if (statusEl) statusEl.classList.toggle('is-busy', !!on);
    if (statusText && on) statusText.textContent = 'Rebuilding...';
  }

  function showError(msg) {
    if (!errEl) return;
    if (msg) {
      errEl.textContent = msg;
      errEl.hidden = false;
    } else {
      errEl.hidden = true;
    }
  }

  function collectParams() {
    var params = {};
    if (!form) return params;
    var els = form.querySelectorAll('[data-param-key]');
    for (var i = 0; i < els.length; i++) {
      var el = els[i];
      var key = el.getAttribute('data-param-key');
      var type = el.getAttribute('data-param-type');
      var v = parseFloat(el.value);
      if (!isNaN(v)) {
        params[key] = (type === 'integer') ? Math.round(v) : v;
      }
    }
    return params;
  }

  function formatParamValue(val, step, unit) {
    var s = String(step || '1');
    var decimals = 0;
    var dot = s.indexOf('.');
    if (dot >= 0) decimals = s.length - dot - 1;
    var txt = decimals > 0 ? Number(val).toFixed(decimals) : String(Math.round(val));
    return unit ? (txt + ' ' + unit) : txt;
  }

  function updateDownloadLinks(params) {
    var qs = new URLSearchParams();
    Object.keys(params).forEach(function (k) { qs.set(k, String(params[k])); });
    var query = qs.toString();
    var links = document.querySelectorAll('[data-export-ext]');
    for (var i = 0; i < links.length; i++) {
      var ext = links[i].getAttribute('data-export-ext');
      links[i].href = baseUrl + '/export.' + ext + (query ? ('?' + query) : '');
    }
  }

  function renderReadouts(readouts) {
    if (!readoutsGrid || !Array.isArray(readouts)) return;
    readoutsGrid.innerHTML = '';
    for (var i = 0; i < readouts.length; i++) {
      var r = readouts[i];
      var card = document.createElement('div');
      card.className = 'sc-metric is-flash';
      var lbl = document.createElement('div');
      lbl.className = 'sc-metric-label';
      lbl.textContent = r.label || '';
      var val = document.createElement('div');
      val.className = 'sc-metric-val';
      val.textContent = r.value || '';
      if (r.unit) {
        var u = document.createElement('span');
        u.className = 'sc-metric-unit';
        u.textContent = r.unit;
        val.appendChild(u);
      }
      card.appendChild(lbl);
      card.appendChild(val);
      readoutsGrid.appendChild(card);
    }
    setTimeout(function () {
      var cards = readoutsGrid.querySelectorAll('.sc-metric.is-flash');
      for (var j = 0; j < cards.length; j++) cards[j].classList.remove('is-flash');
    }, 450);
  }

  function waitForXite(cb, tries) {
    tries = tries || 0;
    if (window.X3D && typeof window.X3D.getBrowser === 'function' && canvas) {
      try {
        var b = window.X3D.getBrowser(canvas);
        if (b && typeof b.createX3DFromString === 'function') {
          xiteBrowser = b;
          cb(b);
          return;
        }
      } catch (e) {}
    }
    if (tries < 120) {
      setTimeout(function () { waitForXite(cb, tries + 1); }, 50);
    }
  }

  function captureCamera(browser) {
    try {
      var vp = browser.activeViewpoint;
      if (!vp || !hasLoadedOnce) return null;
      return {
        pos: vp.getUserPosition ? vp.getUserPosition().copy() : null,
        ori: vp.getUserOrientation ? vp.getUserOrientation().copy() : null,
        cor: vp.getUserCenterOfRotation ? vp.getUserCenterOfRotation().copy() : null
      };
    } catch (e) {
      return null;
    }
  }

  function applyThemeToScene(browser, theme) {
    if (!browser || !browser.currentScene) return;
    try {
      var bg = browser.currentScene.getNamedNode('studio-bg');
      if (bg) {
        if (theme === 'light') {
          bg.skyColor = new window.X3D.MFColor(new window.X3D.SFColor(0.935, 0.953, 0.976));
          bg.groundColor = new window.X3D.MFColor(new window.X3D.SFColor(0.885, 0.910, 0.945));
        } else {
          bg.skyColor = new window.X3D.MFColor(new window.X3D.SFColor(0.043, 0.067, 0.125));
          bg.groundColor = new window.X3D.MFColor(new window.X3D.SFColor(0.024, 0.039, 0.075));
        }
      }
    } catch (e) {}
  }

  function loadX3DString(x3dText, keepCamera) {
    waitForXite(function (browser) {
      var saved = keepCamera ? captureCamera(browser) : null;
      Promise.resolve(browser.createX3DFromString(x3dText)).then(function (scene) {
        return Promise.resolve(browser.replaceWorld(scene)).then(function () {
          applyThemeToScene(browser, currentTheme);
          if (saved && saved.pos && saved.ori && browser.activeViewpoint) {
            try {
              var vp = browser.activeViewpoint;
              if (vp.setPosition) vp.setPosition(saved.pos);
              if (vp.setOrientation) vp.setOrientation(saved.ori);
              if (saved.cor && vp.setCenterOfRotation) vp.setCenterOfRotation(saved.cor);
            } catch (e) {}
          } else {
            try { browser.viewAll(0); } catch (e) {}
          }
          hasLoadedOnce = true;
        });
      }).catch(function (err) {
        showError('3D viewer failed to load scene: ' + (err && err.message ? err.message : String(err)));
      });
    });
  }

  function rebuildLive(keepCamera) {
    var params = collectParams();
    updateDownloadLinks(params);
    var mySeq = ++requestSeq;
    inFlight++;
    setBusy(true, 'Rebuilding model...');
    showError('');
    fetch(baseUrl + '/api/build', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ params: params, theme: currentTheme })
    }).then(function (resp) {
      if (!resp.ok) throw new Error('Server returned HTTP ' + resp.status);
      return resp.json();
    }).then(function (data) {
      if (mySeq !== requestSeq) return;
      if (!data || !data.ok) throw new Error((data && data.error) || 'Model rebuild failed');
      renderReadouts(data.readouts);
      loadX3DString(data.x3d, keepCamera);
      if (statusText) statusText.textContent = 'Live Gendl · ' + data.buildMs + ' ms';
    }).catch(function (err) {
      if (mySeq === requestSeq) showError(err && err.message ? err.message : String(err));
    }).finally(function () {
      inFlight = Math.max(0, inFlight - 1);
      if (inFlight === 0) setBusy(false);
    });
  }

  function scheduleRebuild() {
    if (pendingTimer) clearTimeout(pendingTimer);
    pendingTimer = setTimeout(function () {
      pendingTimer = null;
      rebuildLive(true);
    }, 180);
  }

  // Wire parametric controls
  if (form) {
    var inputs = form.querySelectorAll('[data-param-key]');
    for (var i = 0; i < inputs.length; i++) {
      (function (el) {
        var key = el.getAttribute('data-param-key');
        var step = el.getAttribute('data-param-step');
        var unit = el.getAttribute('data-param-unit') || '';
        var badge = document.getElementById('sc-val-' + key);
        el.addEventListener('input', function () {
          if (badge) badge.textContent = formatParamValue(el.value, step, unit);
          scheduleRebuild();
        });
        el.addEventListener('change', function () {
          if (badge) badge.textContent = formatParamValue(el.value, step, unit);
          if (pendingTimer) { clearTimeout(pendingTimer); pendingTimer = null; }
          rebuildLive(true);
        });
      })(inputs[i]);
    }
  }

  // Reset defaults button
  var resetBtn = document.getElementById('sc-reset-defaults');
  if (resetBtn && form) {
    resetBtn.addEventListener('click', function () {
      var inputs = form.querySelectorAll('[data-param-key]');
      for (var i = 0; i < inputs.length; i++) {
        var el = inputs[i];
        var def = el.getAttribute('data-default');
        var key = el.getAttribute('data-param-key');
        var step = el.getAttribute('data-param-step');
        var unit = el.getAttribute('data-param-unit') || '';
        el.value = def;
        var badge = document.getElementById('sc-val-' + key);
        if (badge) badge.textContent = formatParamValue(def, step, unit);
      }
      rebuildLive(false);
    });
  }

  // Viewpoint preset buttons
  var viewBtns = document.querySelectorAll('[data-view-preset]');
  for (var v = 0; v < viewBtns.length; v++) {
    viewBtns[v].addEventListener('click', function () {
      var name = this.getAttribute('data-view-preset');
      waitForXite(function (browser) {
        try {
          if (name === 'reset') {
            var h = browser.currentScene.getNamedNode('view-hero');
            if (h) h.set_bind = true;
            browser.viewAll(0);
          } else {
            var vp = browser.currentScene.getNamedNode('view-' + name);
            if (vp) vp.set_bind = true;
            browser.viewAll(0);
          }
        } catch (e) {}
      });
    });
  }

  // Dark / Light studio backdrop toggle
  var themeBtns = document.querySelectorAll('[data-studio-theme]');
  for (var t = 0; t < themeBtns.length; t++) {
    themeBtns[t].addEventListener('click', function () {
      currentTheme = this.getAttribute('data-studio-theme') || 'dark';
      if (stageWrap) stageWrap.setAttribute('data-studio', currentTheme);
      for (var k = 0; k < themeBtns.length; k++) {
        themeBtns[k].classList.toggle('is-active', themeBtns[k] === this);
      }
      if (xiteBrowser) applyThemeToScene(xiteBrowser, currentTheme);
    });
  }

  // Viewport / Source tab switcher
  var tabBtns = document.querySelectorAll('[data-sc-tab]');
  var vpPanel = document.getElementById('sc-viewport-panel');
  var srcPanel = document.getElementById('sc-source-panel');
  for (var tb = 0; tb < tabBtns.length; tb++) {
    tabBtns[tb].addEventListener('click', function () {
      var which = this.getAttribute('data-sc-tab');
      for (var k = 0; k < tabBtns.length; k++) {
        tabBtns[k].setAttribute('aria-selected', tabBtns[k] === this ? 'true' : 'false');
      }
      if (vpPanel) vpPanel.hidden = (which !== 'viewport');
      if (srcPanel) srcPanel.hidden = (which !== 'source');
    });
  }

  // Copy source button
  var copyBtn = document.getElementById('sc-copy-source');
  var sourceEl = document.getElementById('sc-source-code');
  if (copyBtn && sourceEl) {
    copyBtn.addEventListener('click', function () {
      var text = sourceEl.textContent || '';
      function done() {
        copyBtn.textContent = 'Copied!';
        setTimeout(function () { copyBtn.textContent = 'Copy Source'; }, 1800);
      }
      if (navigator.clipboard && navigator.clipboard.writeText) {
        navigator.clipboard.writeText(text).then(done, function () { done(); });
      } else {
        done();
      }
    });
  }

  // Quick showcase switcher
  var switcher = document.getElementById('sc-switcher');
  if (switcher) {
    switcher.addEventListener('change', function () {
      if (this.value && this.value !== slug) {
        window.location.href = (cfg.urlPrefix || '') + '/demo/' + this.value;
      }
    });
  }

  // Load initial X3D scene embedded in the page
  var initialStore = document.getElementById('sc-initial-x3d');
  if (initialStore && initialStore.textContent) {
    loadX3DString(initialStore.textContent, false);
  }
  updateDownloadLinks(collectParams());
})();
")

;;; ------------------------------------------------------------------
;;; HTML Page Renderer
;;; ------------------------------------------------------------------

(defun format-param-display (spec val)
  (let* ((type (getf spec :type))
         (step (getf spec :step))
         (unit (or (getf spec :unit) ""))
         (num-str (cond
                    ((eq type :integer) (format nil "~d" (round val)))
                    ((and (numberp step) (< step 1))
                     (let ((dec (if (< step 0.1) 2 1)))
                       (format nil (if (= dec 2) "~,2f" "~,1f") (float val))))
                    (t (format nil "~,1f" (float val))))))
    (if (plusp (length unit))
        (format nil "~a ~a" num-str unit)
        num-str)))

(defun render-showcase-page (demo &optional param-source)
  "Render the complete interactive HTML page for DEMO."
  (let ((t0 (get-internal-real-time)))
    (multiple-value-bind (model param-table model-ms readouts)
        (build-showcase-model demo param-source)
      (declare (ignore model-ms))
      (let* ((slug (getf demo :slug))
             (title (getf demo :title))
             (badge (getf demo :badge))
             (subtitle (getf demo :subtitle))
             (src-file (getf demo :source-file))
             (source-text (read-source-file src-file))
             (src-lines (line-count source-text))
             (theme (or (getf demo :default-theme) :dark))
             (x3d-xml (model-x3d-document model (getf demo :hero-view) :theme theme))
             (build-ms (max 1 (round (* 1000.0 (/ (- (get-internal-real-time) t0)
                                                  internal-time-units-per-second)))))
           (prefix (or demos-common:*url-prefix* ""))
           (stl-ok? (stl-export-available?))
           (usd-ok? (usd-export-available?))
           (xite-src (format nil "~a/static/3rdpty/x_ite/x_ite.min.js" prefix))
           (config-json
             (with-output-to-string (s)
               (let ((ht (make-hash-table :test #'equal)))
                 (setf (gethash "slug" ht) slug
                       (gethash "urlPrefix" ht) prefix
                       (gethash "defaultTheme" ht) (string-downcase (symbol-name theme)))
                 (yason:encode ht s)))))
      (cl-who:with-html-output-to-string (out nil :prologue "<!DOCTYPE html>")
        (:html :lang "en"
          (:head
            (:meta :charset "utf-8")
            (:meta :name "viewport" :content "width=device-width, initial-scale=1")
            (:title (cl-who:fmt "~a — Live Interactive Gendl Demo" title))
            (:style (cl-who:str *showcase-css*))
            (:script :defer "defer" :src xite-src))
          (:body
            ;; Top navigation & switcher bar
            (:header :class "sc-topbar"
              (:div :class "sc-topbar-left"
                (:a :href "/gallery/" :class "sc-back" "← Back to Gallery")
                (:span :class "sc-badge" (cl-who:str (escape-html badge)))
                (:h1 :class "sc-title" (cl-who:str (escape-html title))))
              (:div :class "sc-topbar-right"
                (:select :id "sc-switcher" :class "sc-switcher" :aria-label "Switch showcase demo"
                  (dolist (other *showcase-demos*)
                    (let ((oslug (getf other :slug))
                          (otitle (getf other :title)))
                      (cl-who:htm
                       (:option :value oslug :selected (when (string= oslug slug) "selected")
                                (cl-who:str (escape-html otitle)))))))
                (:span :id "sc-status" :class "sc-status"
                  (:span :class "sc-status-dot")
                  (:span :id "sc-status-text" (cl-who:fmt "Live Gendl · ~d ms" build-ms)))))

            (:main :class "sc-shell"
              (:p :class "sc-subtitle" (cl-who:str (escape-html subtitle)))

              (:div :class "sc-workspace"
                ;; Left column: 3D Viewport / Source Code + Derived Engineering Readouts
                (:div
                  (:section :class "sc-panel"
                    (:div :class "sc-tabs"
                      (:div :class "sc-tab-group" :role "tablist"
                        (:button :type "button" :class "sc-tab" :role "tab"
                                 :data-sc-tab "viewport" :aria-selected "true"
                                 "Interactive 3D")
                        (:button :type "button" :class "sc-tab" :role "tab"
                                 :data-sc-tab "source" :aria-selected "false"
                                 (cl-who:fmt "Gendl Source (~d lines)" src-lines)))
                      (:span :class "sc-source-meta" (cl-who:str (escape-html src-file))))

                    ;; 3D X_ITE Viewport Panel
                    (:div :id "sc-viewport-panel" :class "sc-viewport-panel"
                      (:div :id "sc-stage-wrap" :class "sc-stage-wrap"
                            :data-studio (string-downcase (symbol-name theme))
                        (:div :class "sc-view-bar"
                          (:div :class "sc-btn-group" :role "group" :aria-label "Camera viewpoints"
                            (:button :type "button" :class "sc-view-btn" :data-view-preset "hero" "Hero")
                            (:button :type "button" :class "sc-view-btn" :data-view-preset "front" "Front")
                            (:button :type "button" :class "sc-view-btn" :data-view-preset "right" "Side")
                            (:button :type "button" :class "sc-view-btn" :data-view-preset "top" "Top")
                            (:button :type "button" :class "sc-view-btn" :data-view-preset "reset" "Reset"))
                          (:div :class "sc-btn-group" :role "group" :aria-label "Viewport studio backdrop"
                            (:button :type "button"
                                     :class (if (eq theme :dark) "sc-view-btn is-active" "sc-view-btn")
                                     :data-studio-theme "dark" "Dark")
                            (:button :type "button"
                                     :class (if (eq theme :light) "sc-view-btn is-active" "sc-view-btn")
                                     :data-studio-theme "light" "Light")))
                        (:|x3d-canvas| :id "showcase-x3d" :|splashScreen| "false" :|cache| "false")
                        (:div :class "sc-orbit-hint" "Drag to orbit · Scroll to zoom · Right-drag to pan")
                        (:div :id "sc-busy-pill" :class "sc-busy-pill" "Rebuilding model...")))

                    ;; Inspectable Gendl Source Panel
                    (:div :id "sc-source-panel" :class "sc-source-panel" :hidden "hidden"
                      (:div :class "sc-source-head"
                        (:span :class "sc-source-meta"
                               (cl-who:fmt "showcase/source/~a · ~d lines · ~a chars"
                                           src-file src-lines (format-thousands (length source-text))))
                        (:div :class "sc-source-actions"
                          (:span :class "sc-soon-pill" "Coming soon: open in Prompt Studio or Readymacs")
                          (:button :type "button" :id "sc-copy-source" :class "sc-copy-btn" "Copy Source")))
                      (:pre :class "sc-source-pre"
                        (:code :id "sc-source-code" (cl-who:str (escape-html source-text))))))

                  ;; Live Derived Engineering Readouts
                  (:section :class "sc-readouts-wrap" :aria-label "Derived engineering readouts"
                    (:h2 :class "sc-section-label" "Live Derived Engineering Readouts")
                    (:div :id "sc-readouts-grid" :class "sc-readouts-grid"
                      (dolist (r readouts)
                        (cl-who:htm
                         (:div :class "sc-metric"
                           (:div :class "sc-metric-label" (cl-who:str (escape-html (gethash "label" r))))
                           (:div :class "sc-metric-val"
                             (cl-who:str (escape-html (gethash "value" r)))
                             (let ((u (gethash "unit" r)))
                               (when (and u (plusp (length u)))
                                 (cl-who:htm (:span :class "sc-metric-unit" (cl-who:str (escape-html u)))))))))))))

                ;; Right column: Live Parametric Controls + Export Buttons
                (:aside :class "sc-side"
                  (:section :class "sc-panel"
                    (:div :class "sc-card-head"
                      (:h2 :class "sc-card-title" "Parametric Controls")
                      (:button :type "button" :id "sc-reset-defaults" :class "sc-reset-btn" "Reset"))
                    (:form :id "sc-controls-form" :class "sc-controls-body" :onsubmit "return false;"
                      (dolist (spec (getf demo :params))
                        (let* ((key (getf spec :key))
                               (label (getf spec :label))
                               (type (getf spec :type))
                               (def (getf spec :default))
                               (val (gethash key param-table def))
                               (unit (or (getf spec :unit) ""))
                               (step (getf spec :step))
                               (lo (getf spec :min))
                               (hi (getf spec :max))
                               (id (format nil "sc-ctrl-~a" key))
                               (val-id (format nil "sc-val-~a" key)))
                          (cl-who:htm
                           (:div :class "sc-ctrl-row"
                             (:div :class "sc-ctrl-top"
                               (:label :class "sc-ctrl-label" :for id (cl-who:str (escape-html label)))
                               (:span :id val-id :class "sc-ctrl-val"
                                      (cl-who:str (escape-html (format-param-display spec val)))))
                             (if (eq type :select)
                                 (cl-who:htm
                                  (:select :id id :class "sc-select"
                                           :data-param-key key :data-param-type "select"
                                           :data-param-step "0.1" :data-param-unit unit
                                           :data-default (format nil "~a" def)
                                    (dolist (ch (getf spec :choices))
                                      (cl-who:htm
                                       (:option :value (format nil "~a" (first ch))
                                                :selected (when (< (abs (- val (first ch))) 1d-4) "selected")
                                                (cl-who:str (escape-html (second ch))))))))
                                 (cl-who:htm
                                  (:input :type "range" :id id :class "sc-range"
                                          :min (format nil "~a" lo) :max (format nil "~a" hi)
                                          :step (format nil "~a" step) :value (format nil "~a" val)
                                          :data-param-key key
                                          :data-param-type (string-downcase (symbol-name type))
                                          :data-param-step (format nil "~a" step)
                                          :data-param-unit unit
                                          :data-default (format nil "~a" def))
                                  (:div :class "sc-ctrl-bounds"
                                    (:span (cl-who:fmt "~a~@[ ~a~]" lo (when (plusp (length unit)) unit)))
                                    (:span (cl-who:fmt "~a~@[ ~a~]" hi (when (plusp (length unit)) unit))))))))))
                      (:div :id "sc-error" :class "sc-error-banner" :hidden "hidden")))

                  (:section :class "sc-panel"
                    (:div :class "sc-card-head"
                      (:h2 :class "sc-card-title" "Export 3D Model"))
                    (:div :class "sc-export-body"
                      (:div :class "sc-dl-grid"
                        (when stl-ok?
                          (cl-who:htm
                           (:a :class "sc-dl-btn sc-dl-btn-primary" :data-export-ext "stl"
                               :href (format nil "~a/demo/~a/export.stl" prefix slug)
                               :download (format nil "~a.stl" slug)
                               "Download .STL")))
                        (when usd-ok?
                          (cl-who:htm
                           (:a :class "sc-dl-btn" :data-export-ext "usda"
                               :href (format nil "~a/demo/~a/export.usda" prefix slug)
                               :download (format nil "~a.usda" slug)
                               "Download .USDA")
                           (:a :class "sc-dl-btn" :data-export-ext "usdz"
                               :href (format nil "~a/demo/~a/export.usdz" prefix slug)
                               :download (format nil "~a.usdz" slug)
                               "Download .USDZ"))))
                      (:p :class "sc-export-note"
                          (cl-who:str
                           (if usd-ok?
                               "Exports reflect your current slider parameters directly from Gendl's native STL and OpenUSD lenses."
                               "Exports reflect your current slider parameters directly from Gendl's native STL lens."))))))))

            ;; Initial X3D XML payload embedded safely in a non-executed script block
            (:script :id "sc-initial-x3d" :type "text/plain"
              (cl-who:str x3d-xml))
            (:script (cl-who:fmt "window.SHOWCASE_CONFIG = ~a;" config-json))
            (:script (cl-who:str *showcase-js*)))))))))

;;; ------------------------------------------------------------------
;;; HTTP Request Handlers
;;; ------------------------------------------------------------------

(defun handle-showcase-page (demo req ent)
  (let* ((query (net.aserve:request-query req))
         (html (render-showcase-page demo query)))
    (net.aserve:with-http-response (req ent :content-type "text/html; charset=utf-8")
      (net.aserve:with-http-body (req ent)
        (write-string html net.html.generator:*html-stream*)))))

(defun handle-showcase-build (demo req ent)
  (let ((result (make-hash-table :test #'equal)))
    (handler-case
        (let* ((raw-body (net.aserve:get-request-body req))
               (parsed (when (and (stringp raw-body) (plusp (length raw-body)))
                         (ignore-errors (yason:parse raw-body))))
               (param-source (if (and (hash-table-p parsed) (hash-table-p (gethash "params" parsed)))
                                 (gethash "params" parsed)
                                 (or (and (hash-table-p parsed) parsed)
                                     (net.aserve:request-query req))))
               (theme-str (and (hash-table-p parsed) (gethash "theme" parsed)))
               (theme (if (and (stringp theme-str) (string-equal theme-str "light"))
                          :light :dark)))
          (let ((t0 (get-internal-real-time)))
            (multiple-value-bind (model param-table model-ms readouts)
                (build-showcase-model demo param-source)
              (declare (ignore model-ms))
              (let* ((x3d (model-x3d-document model (getf demo :hero-view) :theme theme))
                     (total-ms (max 1 (round (* 1000.0 (/ (- (get-internal-real-time) t0)
                                                          internal-time-units-per-second))))))
                (setf (gethash "ok" result) t
                      (gethash "slug" result) (getf demo :slug)
                      (gethash "buildMs" result) total-ms
                      (gethash "x3d" result) x3d
                      (gethash "readouts" result) readouts
                      (gethash "params" result) param-table)))))
      (error (e)
        (setf (gethash "ok" result) nil
              (gethash "error" result) (princ-to-string e))))
    (let ((json (with-output-to-string (s) (yason:encode result s))))
      (net.aserve:with-http-response (req ent :content-type "application/json; charset=utf-8")
        (net.aserve:with-http-body (req ent)
          (write-string json net.html.generator:*html-stream*))))))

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
