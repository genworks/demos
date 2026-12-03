;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :prompt-lab)

;;
;; Downloads: the model as files to keep.  One door,
;; <prefix>/api/download?session=<id>&format=<name> (or replay=<id>),
;; builds (make-object 'model) with its default inputs and answers the
;; file as an attachment:
;;
;;   pdf   a sheet of four views, by the drawing system's pdf lens
;;   svg   one trimetric view, by its svg lens
;;   png   the same view rasterised in process (raster.lisp): no
;;         Ghostscript, as for the render tool
;;   step  the model's solids, on an engine with them (*engine* :solid)
;;   iges  the same
;;   usda  the model as OpenUSD text (.usda), its mesh only, where the image's
;;         Gendl has the OpenUSD lens; a model with no faces is a 422
;;   usdz  the same as an OpenUSD archive (.usdz) for AR viewers
;;   stl   the model as one triangle mesh for 3D printing: binary STL in
;;         millimeters from any engine whose Gendl has the mesh writer
;;         (geom-base's stl-octets, every part with faces, checked as a
;;         slicer would see it, the check's words in the note); else, on a
;;         solids engine, the solids in STL's text form as before
;;
;; STEP and IGES (and STL on an image without the mesh writer) carry solids only: a primitive of the free engine's
;; kind (box, cylinder, cone, sphere, torus, global-polygon-projection) is
;; written as the solid of the same shape, made for the purpose, and kept
;; only when its bounding box is the primitive's own; what is already a
;; solid is written as it is; anything else is left out and named in
;; the X-Prompt-Lab-Note header.  Hidden lines are removed in the
;; drawings up to *hidden-lines-max-leaves*, as in the viewer.
;;
;; Who may: whoever may see the session (visible-to?).  Building the
;; model is a run, metered as the viewer's draw is: for the owner only.
;;

(defparameter *download-formats*
  '(("pdf" "application/pdf" "pdf" "PDF drawing")
    ("svg" "image/svg+xml" "svg" "SVG drawing")
    ("png" "image/png" "png" "PNG picture")
    ("step" "model/step" "stp" "STEP solids")
    ("iges" "model/iges" "igs" "IGES solids")
    ("stl" "model/stl" "stl" "STL for 3D printing")
    ("usda" "model/vnd.usda" "usda" "OpenUSD (.usda)")
    ("usdz" "model/vnd.usdz+zip" "usdz" "OpenUSD AR (.usdz)"))
  "Each: the format's name on the address, its content type, the file's
extension, and the label the page shows.")

(defparameter *download-png-pixels* 2400
  "Integer. The long side of a downloaded PNG, in pixels.")

(defparameter *download-pdf-views* :standard-4view
  "Keyword. The drawing system's views-config for the PDF sheet.")

(defparameter *hidden-lines-seconds* 20
  "Number. How long a downloaded drawing may spend removing hidden lines;
past it the drawing is written as the wireframe instead, with a note,
rather than holding the visitor and a worker.")

(defparameter *hidden-lines-gave-up-text*
  "Hidden lines are not removed in this drawing: removing them was taking too long for this model, so this is the wireframe."
  "The note a drawing carries when hidden-line removal ran past its time.")

(defun solids-available? ()
  "Whether this engine writes solids: the solids engine (*engine* :solid,
which has a solid modeller aboard) with a brep type defined.  A brep type
alone is not enough: open Gendl's surf defines the class too, and a free
lab that offered STEP, IGES and STL answered every such download 422."
  (let ((symbol (find-symbol (image-case "BREP") :surf)))
    (and (eq *engine* :solid) symbol (find-class symbol nil) t)))

(defun mesh-stl-function (name)
  "Gendl's mesh STL function NAME (geom-base/lenses/source/stl-mesh.lisp), or
nil on an image whose Gendl is older than it.  Looked up when asked, so the
lab loads on either."
  (let ((symbol (find-symbol (image-case name) :geom-base)))
    (and symbol (fboundp symbol) symbol)))

(defun mesh-stl-available? ()
  "Whether this image writes STL from any mesh, on any engine."
  (and (mesh-stl-function "STL-OCTETS") (mesh-stl-function "STL-REPORT-TEXT") t))

(defun usd-export-available? ()
  "Whether this image carries Gendl's pure-CL OpenUSD (.usda/.usdz) lens."
  (and (mesh-stl-function "WRITE-USD") (mesh-stl-function "WRITE-USDZ") t))

(defparameter *usd-formats* '("usda" "usdz")
  "The OpenUSD download formats.  The lab writes them from the model's mesh
alone (*usd-representation*), so they carry what STL carries: where a
deployment's prices do not name one, it costs what STL costs there
(stl-priced-format, deploy.lisp).")

(defun usd-format? (kind)
  "Whether KIND (a format's name or keyword) is one of *usd-formats*."
  (and (member (string-downcase (string kind)) *usd-formats* :test #'string=) t))

(defparameter *usd-representation* :mesh
  "Keyword. What the lab asks Gendl's OpenUSD lens to write for a solid:
:mesh, the tessellated shape.  The lens's own default also writes a solid's
exact boundary representation, which no lab or app download offers.")

(defun usd-faces? (file)
  "Whether the OpenUSD in FILE has a mesh with at least one face.  A .usdz
stores its layer uncompressed, so the text is read from either kind."
  (let* ((octets (with-open-file (in file :element-type '(unsigned-byte 8))
                   (let ((all (make-array (file-length in) :element-type '(unsigned-byte 8))))
                     (read-sequence all in)
                     all)))
         (mark (map '(vector (unsigned-byte 8)) #'char-code "faceVertexCounts = [")))
    (loop for start = 0 then (1+ at)
          for at = (search mark octets :start2 start)
          while at
          thereis (let ((next (+ at (length mark))))
                    (and (< next (length octets)) (/= (aref octets next) (char-code #\])))))))

(defun write-usd-download (kind objects file)
  "OBJECTS as OpenUSD in FILE: KIND \"usda\" the text layer, \"usdz\" the
archive Apple's AR viewer opens.  The mesh alone (*usd-representation*).
Values: true and nil; nil and a reason when OBJECTS are more than one (the
lens writes one object to a stage) or nothing of them has faces."
  (if (rest objects)
      (values nil (format nil "OpenUSD is written for one object at a time, and this download holds ~a."
                          (length objects)))
      (progn
        (funcall (mesh-stl-function (if (string= kind "usdz") "WRITE-USDZ" "WRITE-USD"))
                 (first objects) file :representation *usd-representation*)
        (if (usd-faces? file)
            (values t nil)
            (values nil (format nil "None of the model's parts has faces (only lines and points), so there is nothing to write as ~:@(~a~)."
                                kind))))))

(defparameter *stl-units-scale* 1
  "Number. Millimeters a model unit is, for STL: a slicer reads STL in
millimeters, and the lab's models are drawn in them.")

(defun stl-download-octets (objects)
  "OBJECTS as binary STL in millimeters, by Gendl's mesh writer.  Values:
the octets, the check's report (a plist), and the report in words."
  (multiple-value-bind (octets report)
      (funcall (mesh-stl-function "STL-OCTETS") objects :units-scale *stl-units-scale*)
    (values octets report (funcall (mesh-stl-function "STL-REPORT-TEXT") report))))

(defun download-formats ()
  "List of the formats this lab offers: the drawings everywhere, STEP and
IGES where there are solids and a STEP translator (Genworks GDL), STL
where there are solids or Gendl's mesh writer, PNG where the rasteriser is
aboard."
  (remove-if #'(lambda (entry)
                 (let ((name (first entry)))
                   (or (and (member name '("step" "iges") :test #'string=)
                            (not (solids-available?)))
                       ;; STEP and IGES go through a translator only Genworks
                       ;; GDL carries; open Gendl's solids write STL alone
                       (and (member name '("step" "iges") :test #'string=)
                            (not (member :genworks-gdl *features*)))
                       (and (string= name "stl")
                            (not (or (solids-available?) (mesh-stl-available?))))
                       (and (string= name "png") (not (raster-available?)))
                       (and (member name '("usda" "usdz") :test #'string=)
                            (not (usd-export-available?))))))
             *download-formats*))

(defun downloads-state ()
  "List of hash tables for the state door: each offered format's name and label."
  (mapcar #'(lambda (entry) (h "format" (first entry) "label" (fourth entry)))
          (download-formats)))


;;
;; Solids for STEP and IGES.
;;

(defun surf-type (name)
  "The class named NAME in surf (the image's case), or nil on an engine
without it."
  (let ((symbol (find-symbol (image-case name) :surf)))
    (and symbol (find-class symbol nil))))

(defun same-box? (a b)
  "Whether objects A and B have the same bounding box, to a millionth of
its size."
  (let* ((box-a (the-object a bounding-box))
         (box-b (the-object b bounding-box))
         (tolerance (max 1d-9 (* 1d-6 (3d-distance (first box-a) (second box-a))))))
    (and (< (3d-distance (first box-a) (first box-b)) tolerance)
         (< (3d-distance (second box-a) (second box-b)) tolerance))))

(defun full-circle? (object)
  (< (abs (- (the-object object arc) (* 2 pi))) 1d-9))

(defun primitive-solid (leaf)
  "The solid of LEAF's shape for a free-engine primitive, or nil."
  (flet ((make (type &rest inputs)
           (let ((class (surf-type type)))
             (when class
               (apply #'make-object (class-name class)
                      :center (the-object leaf center)
                      :orientation (the-object leaf orientation)
                      :display-controls (the-object leaf display-controls)
                      inputs)))))
    (typecase leaf
      ;; a cone is a cylinder, so it is asked first
      (cone (when (full-circle? leaf)
              (make "CONE-SOLID"
                    :length (the-object leaf length)
                    :radius-1 (the-object leaf radius-1)
                    :radius-2 (the-object leaf radius-2)
                    :inner-radius-1 (the-object leaf inner-radius-1)
                    :inner-radius-2 (the-object leaf inner-radius-2))))
      (cylinder (when (full-circle? leaf)
                  (make "CYLINDER-SOLID"
                        :length (the-object leaf length)
                        :radius (the-object leaf radius)
                        :inner-radius (the-object leaf inner-radius))))
      (torus (when (full-circle? leaf)
               (make "TORUS-SOLID"
                     :major-radius (the-object leaf major-radius)
                     :minor-radius (the-object leaf minor-radius)
                     :inner-minor-radius (the-object leaf inner-minor-radius))))
      ;; surf has no sphere solid: a whole sphere's surface, sewn into a
      ;; closed brep
      (sphere (let ((surface (surf-type "SPHERICAL-SURFACE"))
                    (brep (surf-type "BREP-FROM-SURFACE")))
                (when (and surface brep
                           (null (the-object leaf inner-radius))
                           (full-circle? leaf)
                           (zerop (the-object leaf start-horizontal-arc))
                           (< (abs (- (the-object leaf end-horizontal-arc) (* 2 pi))) 1d-9)
                           (< (abs (+ (the-object leaf start-vertical-arc) (/ pi 2))) 1d-9)
                           (< (abs (- (the-object leaf end-vertical-arc) (/ pi 2))) 1d-9))
                  (make-object (class-name brep)
                               :surface (make-object (class-name surface)
                                                     :radius (the-object leaf radius)
                                                     :center (the-object leaf center)
                                                     :orientation (the-object leaf orientation))
                               :sew-and-orient-brep? t
                               :display-controls (the-object leaf display-controls)))))
      (global-polygon-projection
       (let ((curve (surf-type "B-SPLINE-CURVE"))
             (extruded (surf-type "EXTRUDED-SOLID")))
         (when (and curve extruded)
           (make-object (class-name extruded)
                        :profile (make-object (class-name curve)
                                              :control-points (the-object leaf vertex-list)
                                              :degree 1)
                        :axis-vector (the-object leaf projection-vector)
                        :distance (the-object leaf projection-depth)
                        :display-controls (the-object leaf display-controls)))))
      (box (make "BOX-SOLID"
                 :width (the-object leaf width)
                 :length (the-object leaf length)
                 :height (the-object leaf height))))))

(defun model-solids (model)
  "Values: the solids to write for MODEL's leaves, and the leaves left out."
  (let ((brep (surf-type "BREP")) solids left-out)
    (dolist (leaf (the-object model leaves))
      (let ((solid (cond ((and brep (typep leaf brep)) leaf)
                         (t (let ((made (ignore-errors (primitive-solid leaf))))
                              (and made (ignore-errors (same-box? leaf made)) made))))))
        (if solid (push solid solids) (push leaf left-out))))
    (values (nreverse solids) (nreverse left-out))))

(defun reference-of (object)
  "OBJECT's reference from its root, (the (legs 1) post): gwl's own where
the image has it (gendl since 2026-09-30), its root-path printed otherwise."
  (let ((gwl (find-symbol (image-case "ROOT-PATH-REFERENCE") :gwl)))
    (if (and gwl (fboundp gwl))
        (funcall gwl object)
        (format nil "~(~s~)" (cons 'the (reverse (the-object object root-path)))))))

(defun left-out-note (solids left-out)
  "A line saying which leaves a STEP or IGES file leaves out, or nil."
  (when left-out
    (format nil "~a of ~a parts written as solids; left out: ~{~a~^, ~}~@[ and ~a more~]"
            (length solids) (+ (length solids) (length left-out))
            (mapcar #'(lambda (leaf)
                        (format nil "~a (~(~a~))" (reference-of leaf)
                                (ignore-errors (the-object leaf type))))
                    (subseq left-out 0 (min 5 (length left-out))))
            (when (> (length left-out) 5) (- (length left-out) 5)))))


;;
;; Writing.
;;

(defun drawn-within-time (draw hidden-lines file)
  "Call DRAW, a function of the hidden-lines setting that writes FILE, with
HIDDEN-LINES; when removing them runs past *hidden-lines-seconds*, call it
again with none, the wireframe, over what the first call began (a format
opens its file before it draws, and will not open one that exists).
Value: nil, or the note that says so."
  (if (null hidden-lines)
      (progn (funcall draw nil) nil)
      (handler-case (progn (with-deadline (*hidden-lines-seconds*) (funcall draw hidden-lines)) nil)
        (bt2:timeout ()
          (when (probe-file file) (ignore-errors (delete-file file)))
          (funcall draw nil)
          *hidden-lines-gave-up-text*))))

(defun write-download (kind model file)
  "MODEL written in KIND (a name from *download-formats*) to FILE.
Values: true, and a note for the visitor or nil; nil and a reason when
there is nothing to write."
  (let ((hidden-lines (when (<= (length (the-object model leaves)) *hidden-lines-max-leaves*)
                        :remove)))
    (cond ((string= kind "pdf")
           (values t (drawn-within-time
                      #'(lambda (hidden-lines)
                          (apply 'gdl-user::generate-multi-view-drawing
                                 :format :pdf :output-file file :object-roots (list model)
                                 :views-config *download-pdf-views*
                                 (when hidden-lines (list :hidden-lines hidden-lines))))
                      hidden-lines file)))
          ((member kind '("svg" "png") :test #'string=)
           (let ((svg (if (string= kind "svg") file (make-pathname :type "svg" :defaults file))))
             (unwind-protect
                  (let ((note (drawn-within-time
                               #'(lambda (hidden-lines)
                                   (apply 'gdl-user::generate-single-view-drawing
                                          :format :svg :output-file svg :object-roots (list model)
                                          :projection-vector :trimetric
                                          (when hidden-lines (list :hidden-lines hidden-lines))))
                               hidden-lines svg)))
                    (when (string= kind "png")
                      (let ((png (render-svg-to-png (uiop:read-file-string svg :external-format :utf-8)
                                                    :max-pixels *download-png-pixels*)))
                        (with-open-file (out file :direction :output :if-exists :supersede
                                                  :element-type '(unsigned-byte 8))
                          (write-sequence png out))))
                    (values t note))
               (when (and (string= kind "png") (probe-file svg))
                 (ignore-errors (delete-file svg))))))
          ;; STL from the mesh, on any engine with the writer
          ((and (string= kind "stl") (mesh-stl-available?))
           (write-stl-download (list model) file))
          ;; OpenUSD from the mesh (.usda, and .usdz for AR viewers)
          ((and (usd-format? kind) (usd-export-available?))
           (write-usd-download kind (list model) file))
          (t
           (multiple-value-bind (solids left-out) (model-solids model)
             (if (null solids)
                 (values nil (format nil "None of the model's ~a parts is a solid or the shape of one (a box, cylinder, cone, sphere, torus or extruded outline), so there is nothing to write as ~:@(~a~)."
                                     (length left-out) kind))
                 (progn
                   (cond ((string= kind "step")
                          (with-format (step file) (dolist (solid solids) (write-the-object solid cad-output))))
                         ((string= kind "iges")
                          (with-format (iges file) (dolist (solid solids) (write-the-object solid cad-output))))
                         (t
                          (with-format (stl file) (dolist (solid solids) (write-the-object solid cad-output)))))
                   ;; the stl lens warns and goes on when a solid does not
                   ;; tessellate, so a file may come out with no triangle
                   (if (and (string= kind "stl") (not (stl-facets? file)))
                       (values nil "None of the model's solids could be meshed, so there is nothing to write as STL.")
                       (values t (left-out-note solids left-out))))))))))

(defun write-stl-download (objects file)
  "OBJECTS as binary STL in FILE.  Values: true and the check's words; nil
and a reason when nothing of them has faces."
  (multiple-value-bind (octets report words) (stl-download-octets objects)
    (if (zerop (getf report :triangles))
        (values nil "None of the model's parts has faces (only lines and points), so there is nothing to write as STL.")
        (progn
          (with-open-file (out file :direction :output :element-type '(unsigned-byte 8)
                                    :if-exists :supersede :if-does-not-exist :create)
            (write-sequence octets out))
          (values t words)))))

(defun stl-facets? (file)
  "Whether the text STL in FILE holds at least one triangle."
  (with-open-file (in file)
    (loop for line = (read-line in nil nil)
          while line
          thereis (search "facet normal" line))))


;;
;; The door.
;;

(defun source-download (req ent session key deployed?)
  "Answer SESSION's model file, header and all, to its owner (KEY): the
author may take their own source at any time, open or closed, and needs to
declare or unlock nothing for it.  Anyone else, and a deployed model's
viewer, is told there is no such session.  Not metered: nothing runs."
  (let ((file (and (not deployed?)
                   (if (session-replay? session)
                       ;; an archived work: its owner is the record's, and its file
                       ;; the archive's, not the replay's scratch copy
                       (let* ((directory (archived-directory (session-id session)))
                              (json (and directory (read-record (merge-pathnames "session.json" directory)))))
                         (and json (stringp key) (equal (gethash "owner" json) key)
                              (merge-pathnames "model.lisp" directory)))
                       (and (owner? session key) (session-model-file session))))))
    (cond ((null file) (no-such-session req ent))
          ((not (probe-file file)) (refuse req ent "No model has been written in this session yet."))
          (t (respond-deployment req ent (uiop:read-file-string file :external-format :utf-8)
                                 :attachment (format nil "prompt-lab-~a.lisp" (session-id session)))))))

(defun line-diff (old new)
  "The lines of NEW against OLD as a list of (:same|:add|:del . line), by
the longest common subsequence; nil when the two are too big to compare
(the record then gives the counts alone)."
  (let* ((a (coerce old 'vector)) (b (coerce new 'vector))
         (n (length a)) (m (length b)))
    (when (<= (* (1+ n) (1+ m)) 4000000)
      (let ((table (make-array (list (1+ n) (1+ m)) :element-type 'fixnum :initial-element 0)))
        (loop for i from (1- n) downto 0
              do (loop for j from (1- m) downto 0
                       do (setf (aref table i j)
                                (if (string= (aref a i) (aref b j))
                                    (1+ (aref table (1+ i) (1+ j)))
                                    (max (aref table (1+ i) j) (aref table i (1+ j)))))))
        (let ((i 0) (j 0) (out nil))
          (loop while (or (< i n) (< j m))
                do (cond ((and (< i n) (< j m) (string= (aref a i) (aref b j)))
                          (push (cons :same (aref a i)) out) (incf i) (incf j))
                         ((and (< j m) (or (>= i n) (>= (aref table i (1+ j)) (aref table (1+ i) j))))
                          (push (cons :add (aref b j)) out) (incf j))
                         (t (push (cons :del (aref a i)) out) (incf i))))
          (nreverse out))))))

(defparameter *writer-labels*
  '(("agent" . "the lab's agent")
    ("own-agent" . "the author's own agent, over MCP")
    ("author" . "the author, by hand")
    ("terminal" . "the author, by hand in the terminal")
    ("seed" . "a file the session started from")
    ("lab" . "the lab itself, declaring the results the request names"))
  "How the authorship record names each writer (archive.lisp *model-writer*).")

(defun authorship-versions (directory log)
  "The versions kept in archive DIRECTORY, oldest first, each a plist (:number
:file :writer :time :sha256 :inferred): from versions.jsonl where it has the
version, else inferred from LOG (the record's log) by the last edit or tool
call at or before the file's date."
  (let ((rows (make-hash-table)))
    (ignore-errors
     (with-open-file (in (merge-pathnames "versions.jsonl" directory) :external-format :utf-8 :if-does-not-exist nil)
       (when in
         (loop for line = (read-line in nil nil) while line
               do (let ((row (ignore-errors (yason:parse line))))
                    (when (and (hash-table-p row) (integerp (gethash "version" row)))
                      (setf (gethash (gethash "version" row) rows) row)))))))
    (loop for path in (sort (mapcar #'namestring (directory (merge-pathnames "model-*.lisp" directory))) #'string<)
          for number from 1
          collect (let ((row (gethash number rows))
                        (text (ignore-errors (uiop:read-file-string path :external-format :utf-8))))
                    (if row
                        (list :number number :file (file-namestring path) :writer (gethash "writer" row)
                              :time (gethash "time" row) :sha256 (gethash "sha256" row) :text text)
                        (let* ((date (ignore-errors (file-write-date path)))
                               (event (and date
                                           (find-if #'(lambda (e)
                                                        (and (consp e) (realp (first e)) (<= (first e) (+ date 2))
                                                             (member (second e) '("reload" "tool") :test #'equal)))
                                                    (reverse (coerce (or log '()) 'list)))))
                               (said (and event (third event))))
                          (list :number number :file (file-namestring path)
                                :writer (cond ((null event) "agent")
                                              ((equal (second event) "tool") "agent")
                                              ((and (stringp said) (search "Reloaded from disk" said)) "terminal")
                                              ((and (stringp said) (search "Started from a model file" said)) "seed")
                                              (t "author"))
                                :time date :sha256 (and text (watch-sha256-hex text)) :inferred t :text text)))))))

;;
;; REVIEW MY EDITS.  An author may change the model file by hand -- in the
;; page's editor, or in the console beside it -- and until now the agent
;; learned of it only by reading the file at the next prompt.  The page's
;; 'Review my edits' asks for it outright: the lab loads an edit made in
;; the console that it has not compiled yet, works out what the author
;; changed since the last version another writer wrote (the authorship
;; record's versions), and puts that to the agent with the request to say
;; what each change does and whether it is sound.
;;

(defparameter *edits-review-characters* 6000
  "Integer.  At most this many characters of changed lines go with a
request to review the author's edits; the rest are counted.")

(defparameter *edits-review-text*
  "I changed the model file by hand since your last version.  Review my edits.~@[  These are the lines I changed (- taken out, + put in):~%~%~a~]~%~%Read the model as it stands now, check that it still builds, and tell me in plain words: what each of my changes does to the model, whether it is sound Gendl, and anything you would do differently.  Change nothing of mine unless it keeps the model from building or breaks a part; if you do change something, say what and why."
  "The request to review the author's hand edits; ~a takes the changed
lines, when they could be worked out.")

(defun terminal-edit-pending? (session)
  "Whether SESSION's model file on disk holds an edit the lab has not
loaded: it differs from the newest version the archive keeps or, without
an archive, is newer than what was compiled from it."
  (let ((file (session-model-file session))
        (kept (archive-directory session)))
    (and (probe-file file)
         (if kept
             (let ((newest (car (last (sort (mapcar #'namestring (directory (merge-pathnames "model-*.lisp" kept)))
                                            #'string<)))))
               (not (and newest (same-text-file? file newest))))
             (let ((fasl (make-pathname :type "fasl" :defaults file)))
               (or (not (probe-file fasl))
                   (> (file-write-date file) (file-write-date fasl))))))))

(defun reload-from-disk! (session)
  "Compile and load SESSION's model file as it is on disk, the author's
own edit made in the console, as the reload door does.  Values: true when
it loaded, and what the compiler said; nil and the reason when the session
is busy."
  (if (not (claim! session))
      (values nil "Wait for the agent to finish first.")
      (multiple-value-bind (blocks error?)
          (unwind-protect (let ((*model-writer* :terminal)) (load-model-file (touch session)))
            (setf (session-busy? session) nil))
        (let ((text (or (cdr (assoc "text" (first blocks) :test #'string=)) "")))
          (log-event session :reload "Reloaded from disk: ~a" text)
          (save-session! session)
          (values (not error?) text)))))

(defun hand-edit-lines (session)
  "What SESSION's author changed by hand since the last version another
writer wrote: the changed lines, each '+ ...' or '- ...', oldest change
first.  Second value: whether the newest version is the author's own at
all (true with no lines when the versions are too big to compare, or the
lab keeps no archive and only the log says so)."
  (let* ((kept (archive-directory session))
         (versions (and kept (authorship-versions kept nil)))
         (hand? #'(lambda (version) (member (getf version :writer) '("author" "terminal") :test #'equal)))
         (run (loop for version in (reverse versions) while (funcall hand? version) count t)))
    (cond ((null kept)
           ;; no versions to read: an edit of the author's own is the log's
           ;; last word on the file when nothing the agent ran came after it
           (let ((last (find-if #'(lambda (entry) (member (second entry) '(:reload :tool)))
                                (session-log session) :from-end t)))
             (values nil (and last (eq (second last) :reload)))))
          ((zerop run) (values nil nil))
          (t (let* ((base (nth run (reverse versions)))
                    (lines-of #'(lambda (version)
                                  (uiop:split-string (or (and version (getf version :text)) "")
                                                     :separator '(#\Newline))))
                    (diff (line-diff (funcall lines-of base) (funcall lines-of (car (last versions))))))
               (values (loop for (kind . line) in diff
                             unless (eq kind :same)
                               collect (format nil "~:[-~;+~] ~a" (eq kind :add) line))
                       t))))))

(defun edits-review-prompt (session)
  "The request that asks the agent to review the hand edits of SESSION's
author, or nil when the model file's newest version is not the author's
own."
  (multiple-value-bind (lines hand?) (hand-edit-lines session)
    (when hand?
      (format nil *edits-review-text*
              (and lines
                   (with-output-to-string (out)
                     (loop with room = *edits-review-characters*
                           for (line . more) on lines
                           do (decf room (1+ (length line)))
                              (when (minusp room)
                                (format out "(and ~d more changed lines)" (1+ (length more)))
                                (return))
                              (format out "~a~%" line))))))))

(defun authorship-text (id directory)
  "The authorship record of session ID from its archive DIRECTORY, Markdown:
the author's prompts, the uploads, each version with its writer, its hash
and its changes against the one before (hand edits marked), and the totals."
  (let* ((json (read-record (merge-pathnames "session.json" directory)))
         (log (and json (coerce (or (gethash "log" json) '()) 'list)))
         (versions (authorship-versions directory log))
         (totals (make-hash-table :test #'equal))
         (previous nil))
    (flet ((when-text (ut) (if (realp ut) (utc-time (round ut)) "time not kept"))
           (label (writer) (or (cdr (assoc writer *writer-labels* :test #'equal)) writer)))
      (with-output-to-string (out)
        (format out "# Authorship record: prompt-lab session ~a~%~%" id)
        (format out "What the author asked for, what the author wrote by hand and what an agent wrote, version by version, as the lab's archive keeps them; each version's SHA-256 is that of the file kept in the archive.  Writers marked 'inferred' are read from the session's log by time: the session predates the record kept with each version.~%~%")
        (format out "## The author's prompts~%~%")
        (let ((n 0))
          (dolist (e log)
            (when (and (consp e) (equal (second e) "prompt"))
              (format out "~d. ~a -- ~a~%" (incf n) (when-text (first e)) (third e))))
          (when (zerop n) (format out "None.~%")))
        (format out "~%## Files the author uploaded~%~%")
        (let ((any nil))
          (dolist (e log)
            (when (and (consp e) (equal (second e) "note") (stringp (third e)) (eql 0 (search "Uploaded " (third e))))
              (setq any t)
              (format out "- ~a -- ~a~%" (when-text (first e)) (third e))))
          (unless any (format out "None.~%")))
        (format out "~%## Versions~%")
        (dolist (v versions)
          (let* ((writer (getf v :writer))
                 (hand? (member writer '("author" "terminal") :test #'equal))
                 (lines (and (stringp (getf v :text)) (uiop:split-string (getf v :text) :separator '(#\Newline))))
                 (diff (line-diff (or previous '()) (or lines '())))
                 (added (count :add diff :key #'car))
                 (removed (count :del diff :key #'car)))
            (incf (gethash writer totals 0) added)
            (format out "~%### Version ~d -- ~a -- ~:[~;HAND EDIT: ~]~a~:[~; (inferred)~]~%~%"
                    (getf v :number) (when-text (getf v :time)) hand? (label writer) (getf v :inferred))
            (format out "File ~a, SHA-256 ~a.  ~d line~:p added, ~d removed against the version before.~%"
                    (getf v :file) (or (getf v :sha256) "not kept") added removed)
            (when (and diff (or (plusp added) (plusp removed)))
              (format out "~%```diff~%")
              (let ((shown 0))
                (dolist (d diff)
                  (unless (eq (car d) :same)
                    (when (< shown 400)
                      (format out "~a ~a~%" (if (eq (car d) :add) "+" "-") (cdr d)))
                    (incf shown)))
                (when (> shown 400) (format out "... ~d more changed lines~%" (- shown 400))))
              (format out "```~%"))
            (setq previous lines)))
        (when (null versions) (format out "~%No version of the model file was kept.~%"))
        (format out "~%## Totals~%~%Lines added, by writer, over every version:~%~%")
        (maphash #'(lambda (writer n) (format out "- ~a: ~d~%" (label writer) n)) totals)))))

(defun authorship-download (req ent session key deployed?)
  "Answer SESSION's authorship record to its owner (KEY), as the source
download does; anyone else, or a deployed model's viewer, is told there is
no such session."
  (let* ((replay? (session-replay? session))
         (directory (cond (deployed? nil)
                          (replay? (archived-directory (session-id session)))
                          (t (archive-directory session))))
         (json (and directory (read-record (merge-pathnames "session.json" directory))))
         (owner? (if replay?
                     (and json (stringp key) (equal (gethash "owner" json) key))
                     (owner? session key))))
    (cond ((not (and directory owner?)) (no-such-session req ent))
          ((not (probe-file (merge-pathnames "session.json" directory)))
           (refuse req ent "This session has no record in the archive yet."))
          (t (respond-deployment req ent (authorship-text (session-id session) directory)
                                 :attachment (format nil "authorship-~a.md" (session-id session)))))))

;;
;; THE DOWNLOAD CACHE (2026-11-19): a drawing with its hidden lines removed
;; can take seconds, and a second click on the same download paid them
;; again.  The door builds the model at its file's defaults, so the file
;; is the same while the model file is: kept by the session's package,
;; the format and when the model was last compiled, at most
;; *download-cache-size* of them, the oldest dropped.
;;

(defparameter *download-cache-size* 32
  "Integer.  How many downloaded files are kept for the next asker of the
same model in the same format.")

(defvar *download-cache* nil "Newest first: (key file note).")
(defvar *download-cache-lock* (bt:make-lock "prompt-lab download cache"))

(defvar *download-files* 0 "How many download files this Lisp has named.")

(defun download-file-name (directory type)
  "A file of TYPE in DIRECTORY that no other download of this Lisp's has
named.  Not RANDOM: on CCL each new thread starts from the same random
state, so two web workers draw the same numbers."
  (merge-pathnames (format nil "download-~d-~d.~a" (get-universal-time)
                           (bt:with-lock-held (*download-cache-lock*) (incf *download-files*))
                           type)
                   directory))

(defun download-cache-key (session kind)
  "What a download of SESSION's model in KIND depends on: its package, the
format, and when its model file was last compiled; nil when that is not
known."
  (let ((stamp (ignore-errors (file-write-date (make-pathname :type "fasl" :defaults (session-model-file session))))))
    (and stamp (list (package-name (session-package session)) kind stamp))))

(defun cached-download (key)
  "The file kept for KEY and its note, as (file note), or nil."
  (when key
    (bt:with-lock-held (*download-cache-lock*)
      (let ((entry (find key *download-cache* :key #'first :test #'equal)))
        (when (and entry (probe-file (second entry)))
          (setf *download-cache* (cons entry (remove entry *download-cache*)))
          (rest entry))))))

(defun keep-download! (key file note)
  "FILE, just written for KEY with NOTE, kept for the next asker: moved
among the kept files.  Value: where it is now."
  (let ((kept (download-file-name (merge-pathnames "prompt-lab-downloads/" (uiop:temporary-directory))
                                  (pathname-type file)))
        gone)
    (ensure-directories-exist kept)
    (rename-file file kept)
    (bt:with-lock-held (*download-cache-lock*)
      (push (list key kept note) *download-cache*)
      (when (> (length *download-cache*) *download-cache-size*)
        (setf gone (nthcdr *download-cache-size* *download-cache*)
              *download-cache* (subseq *download-cache* 0 *download-cache-size*))))
    (dolist (entry gone) (ignore-errors (delete-file (second entry))))
    kept))

(defun download-door (req ent)
  "GET <prefix>/api/download?session=<id>&format=<name> (or replay=<id>
for an archived session's replay; owner=<key> for a private one; or
deployed=<name> for a deployed model, with grant=<id> or the deployment's
cookie for a file that was paid for): the model as a file.  400 for a
format not offered, 402 for a deployed model's priced file without a
grant, 404 for no such session or no model, 422 when the format has
nothing to write (STEP of a model with no solids), 429 when the owner's
credits are spent.  A grant is spent when its file is served.  The same
model file in the same format is served from the file kept last time
(*download-cache*): nothing is built, so nothing is metered."
  (let* ((id (query-value req "session"))
         (replay (query-value req "replay"))
         (key (request-owner-key req))
         ;; deployed=<name>: a deployed model, for whoever may use it (deploy.lisp)
         (deployed (query-value req "deployed"))
         (session (cond ((stringp id) (find-session id))
                        ((stringp replay) (find-replay replay))
                        ((stringp deployed) (deployed-for-viewer deployed))))
         (kind (string-downcase (or (query-value req "format") "")))
         (entry (assoc kind (download-formats) :test #'string=))
         (record (and session (stringp deployed) (deployment-record deployed)))
         (grant (and record (request-grant req deployed)))
         ;; the file is served on a grant bought for it: spent when it goes out
         (on-grant? (and record (deployment-file-price record kind)
                         (not (and (stringp (or key (query-value req "owner")))
                                   (equal (gethash "owner" record) (or key (query-value req "owner")))))
                         (grant-admits? grant deployed kind))))
    (cond ((or (null session) (not (visible-to? session key))) (no-such-session req ent))
          ;; the model file itself: its author's, at any time, open or
          ;; closed, with nothing to unlock (the user's ruling, 2026-11-12)
          ((equal kind "source") (source-download req ent session key (stringp deployed)))
          ;; the authorship record: prompts, versions, writers, hashes (ruling 96)
          ((equal kind "authorship") (authorship-download req ent session key (stringp deployed)))
          ((null entry) (refuse req ent "No such download here: ~a." kind))
          ;; a deployed model's priced download: its owner's, or bought on its page
          ((and record (not (deployment-admits? record kind (or key (query-value req "owner")) grant)))
           (refuse req ent (net.aserve::make-resp 402 "Payment Required")
                   "This file costs ~a: buy it on the model's page."
                   (money-text (* (deployment-file-price record kind) *unit-cents*))))
          ((not (model-defined? session)) (refuse req ent "No model has been built in this session yet."))
          (t
           (let* ((cache-key (download-cache-key session kind))
                  (hit (cached-download cache-key)))
             (cond (hit
                    ;; a kept file costs nothing to serve, but a paused
                    ;; deployment serves nothing
                    (when (and record (deployment-stopped? deployed))
                      (return-from download-door
                        (refuse req ent net.aserve:*response-service-unavailable* "~a is paused: its hosting is spent." deployed))))
                   (t
                    ;; a deployed model's file is its author's compute (deploy.lisp, the hosting meter)
                    (when (and record (not (meter-deployment! deployed :run (model-volume session))))
                      (return-from download-door
                        (refuse req ent net.aserve:*response-service-unavailable* "~a is paused: its hosting is spent." deployed)))
                    (when (owner? session key)
                      (multiple-value-bind (ok? reason) (meter! session :run (model-volume session))
                        (unless ok?
                          (return-from download-door
                            (refuse req ent *response-too-many-requests* "~a" reason)))))))
             (let ((file (or (first hit) (download-file-name (uiop:temporary-directory) (third entry))))
                   (fresh? (not hit)))
               (unwind-protect
                    (multiple-value-bind (ok? note)
                        (if hit
                            (values t (second hit))
                            (handler-case
                                (with-time-limit (*render-seconds* "download")
                                  (let ((*package* (session-package session)))
                                    (write-download kind (make-model session) file)))
                              ;; a stack overflow too, answered as a 422 (agent.lisp)
                              (serious-condition (condition) (values nil (format nil "The model did not write: ~a" condition)))))
                      (if (not ok?)
                          (refuse req ent (net.aserve::make-resp 422 "Unprocessable Entity") "~a" note)
                          (progn
                            ;; kept for the next asker of the same file
                            (when (and fresh? cache-key)
                              (setf file (keep-download! cache-key file note)
                                    fresh? nil))
                            (when on-grant? (spend-grant! grant))
                            (net.aserve:with-http-response (req ent :content-type (second entry) :format :binary)
                              (setf (net.aserve:reply-header-slot-value req :content-disposition)
                                    ;; a deployment's file is named for it, nothing of the lab's
                                    (format nil "attachment; filename=\"~a.~a\""
                                            (if record deployed (format nil "prompt-lab-~a" (session-id session)))
                                            (third entry)))
                              (setf (net.aserve:reply-header-slot-value req :cache-control) "no-store")
                              (when note
                                (setf (net.aserve:reply-header-slot-value req :x-prompt-lab-note)
                                      (remove-if-not #'(lambda (c) (< 31 (char-code c) 127)) note)))
                              (net.aserve:with-http-body (req ent)
                                (with-open-file (in file :element-type '(unsigned-byte 8))
                                  (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8)))
                                        (out (net.aserve:request-reply-stream req)))
                                    (loop for count = (read-sequence buffer in)
                                          while (plusp count)
                                          do (write-sequence buffer out :end count)))))))))
                 (when (and fresh? (probe-file file)) (ignore-errors (delete-file file))))))))))
