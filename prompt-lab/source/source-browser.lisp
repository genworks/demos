;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :prompt-lab)

;;
;; Dual-mode source browser for open deployments (<prefix>/d/<name>/source):
;;   1. System & Files: reconstructs a modular .asd system and source/ files
;;      whenever handover section or file headers exist, or presents the
;;      single-file model cleanly when monolithic.
;;   2. Symbols From Memory: lists symbols defined in the deployment's live
;;      package by kind and shows each symbol's definition as the running
;;      Lisp records it (gdl:definition-source-string / sb-introspect /
;;      implementation source notes), with the model file's own text as the
;;      fallback when nothing is recorded.
;;
;; What a visitor can reach is fixed by the deployment, never by the request:
;; a file is one of the names parse-deployment-files made from the model
;; file's text (lookup-deployment-virtual-file; no request value is ever a
;; pathname), a symbol is one whose home is the deployment's own package, and
;; a definition the implementation reads back from a file is shown only when
;; that text is in the open model file (resolve-symbol-source), so a symbol
;; bound to a function from elsewhere in the image shows nothing of it.
;;

(defun %url-query-encode (string)
  "Percent-encode STRING as UTF-8 for a URL query parameter."
  (with-output-to-string (out)
    (loop for b across (babel:string-to-octets (or string "") :encoding :utf-8)
          for ch = (code-char b)
          do (if (or (and (<= (char-code #\A) b (char-code #\Z)))
                     (and (<= (char-code #\a) b (char-code #\z)))
                     (and (<= (char-code #\0) b (char-code #\9)))
                     (member ch '(#\- #\_ #\. #\~)))
                 (write-char ch out)
                 (format out "%~2,'0X" b)))))

(defun %safe-module-filename (raw)
  "Normalize RAW into a safe relative path under source/, or nil if invalid."
  (when (stringp raw)
    (let ((s (string-trim '(#\Space #\Tab #\Return) raw)))
      (when (and (>= (length s) 7) (string-equal "source/" s :end2 7))
        (setq s (subseq s 7)))
      (when (and (plusp (length s))
                 (not (string= s "."))
                 (not (string= s ".."))
                 (not (find #\/ s))
                 (not (find #\\ s))
                 (every #'(lambda (c) (or (alphanumericp c) (member c '(#\- #\_ #\.)))) s))
        (let ((lower (string-downcase s)))
          (cond ((or (and (> (length lower) 5) (string= ".lisp" lower :start2 (- (length lower) 5)))
                     (and (> (length lower) 4) (string= ".gdl" lower :start2 (- (length lower) 4))))
                 (format nil "source/~a" lower))
                ((not (find #\. lower))
                 (format nil "source/~a.lisp" lower))
                (t nil)))))))

(defun %parse-file-marker-line (line)
  "If LINE is a column-0 handover file delimiter, return normalized source/<file>, else nil."
  (when (and (>= (length line) 8)
             (string= ";;;" line :end2 3))
    (let* ((i (loop for p from 3 below (length line)
                    while (char= (char line p) #\;)
                    finally (return p)))
           (rest (string-trim '(#\Space #\Tab #\Return) (subseq line i))))
      (cond
        ;; ;;;; ---- source/physics.lisp ----  or  ;;; ==== source/app.lisp ====
        ((and (>= (length rest) 3)
              (or (string= "---" rest :end2 3)
                  (string= "===" rest :end2 3)))
         (let* ((delim (char rest 0))
                (after (string-left-trim (list delim #\Space #\Tab) rest))
                (end (position-if #'(lambda (c) (member c '(#\Space #\Tab))) after))
                (tok (if end (subseq after 0 end) after))
                (tail (if end (string-trim (list delim #\Space #\Tab) (subseq after end)) "")))
           (when (and (zerop (length tail))
                      (or (search "source/" tok :test #'char-equal)
                          (search ".lisp" tok :test #'char-equal)
                          (search ".gdl" tok :test #'char-equal)))
             (%safe-module-filename tok))))
        ;; ;;; source/physics.lisp -- description  or  ;;; physics.lisp -- description
        ((let ((sp (position #\Space rest)))
           (and sp
                (let ((tok (subseq rest 0 sp))
                      (after (string-left-trim '(#\Space #\Tab) (subseq rest (1+ sp)))))
                  (and (or (search ".lisp" tok :test #'char-equal)
                           (search ".gdl" tok :test #'char-equal))
                       (>= (length after) 2)
                       (string= "--" after :end2 2)
                       (%safe-module-filename tok))))))))))

(defun %parse-section-marker-line (line)
  "If LINE is a column-0 handover section banner (;;; ---- Title ----), return Title, else nil."
  (when (and (>= (length line) 10)
             (string= ";;;" line :end2 3)
             (not (%parse-file-marker-line line)))
    (let* ((i (loop for p from 3 below (length line)
                    while (char= (char line p) #\;)
                    finally (return p)))
           (rest (string-trim '(#\Space #\Tab #\Return) (subseq line i))))
      (when (and (>= (length rest) 4)
                 (or (string= "----" rest :end2 4)
                     (string= "====" rest :end2 4)))
        (let* ((delim (char rest 0))
               (trimmed (string-trim (list delim #\Space #\Tab) rest)))
          (when (>= (count-if #'alphanumericp trimmed) 2)
            trimmed))))))

(defun %slugify-section-title (title)
  "Turn a section heading into a clean lowercase module stem."
  (let* ((raw (with-output-to-string (out)
                (let ((dash? t))
                  (loop for ch across (string-downcase (or title ""))
                        do (cond ((alphanumericp ch)
                                  (write-char ch out)
                                  (setq dash? nil))
                                 ((not dash?)
                                  (write-char #\- out)
                                  (setq dash? t)))))))
         (trimmed (string-trim '(#\-) raw)))
    (cond ((zerop (length trimmed)) "section")
          ((> (length trimmed) 42)
           (string-right-trim '(#\-) (subseq trimmed 0 42)))
          (t trimmed))))

(defun %unique-module-stem (stem seen)
  "Return STEM or STEM-2, STEM-3... not yet in SEEN hash table, and record it."
  (let ((candidate stem)
        (n 2))
    (loop while (gethash candidate seen)
          do (setq candidate (format nil "~a-~d" stem n))
             (incf n))
    (setf (gethash candidate seen) t)
    candidate))

(defun %split-lines (text)
  "Split TEXT into lines without trailing CR characters."
  (let ((lines nil)
        (start 0)
        (len (length text)))
    (loop for nl = (position #\Newline text :start start)
          do (let* ((end (or nl len))
                    (trimmed (if (and (> end start) (char= (char text (1- end)) #\Return))
                                 (1- end)
                                 end)))
               (push (subseq text start trimmed) lines))
             (if nl
                 (setq start (1+ nl))
                 (return (nreverse lines))))))

(defun %join-lines (lines)
  "LINES as one string, a newline between each two."
  (with-output-to-string (out)
    (loop for (line . more) on lines
          do (write-string line out)
             (when more (write-char #\Newline out)))))

(defun %advance-lisp-line-state (line depth state block-depth)
  "Track Lisp paren DEPTH and reader STATE across LINE so string/comment lines never split."
  (let ((i 0)
        (n (length line)))
    (loop while (< i n) do
      (let ((ch (char line i)))
        (ecase state
          (:normal
           (case ch
             (#\( (incf depth))
             (#\) (when (plusp depth) (decf depth)))
             (#\" (setq state :string))
             (#\; (return))
             (#\# (when (< (1+ i) n)
                    (case (char line (1+ i))
                      (#\\ (incf i 2))
                      (#\| (setq state :block-comment
                                  block-depth 1)
                           (incf i)))))))
          (:string
           (case ch
             (#\\ (incf i))
             (#\" (setq state :normal))))
          (:block-comment
           (cond ((and (eql ch #\#) (< (1+ i) n) (eql (char line (1+ i)) #\|))
                  (incf block-depth)
                  (incf i))
                 ((and (eql ch #\|) (< (1+ i) n) (eql (char line (1+ i)) #\#))
                  (decf block-depth)
                  (when (zerop block-depth) (setq state :normal))
                  (incf i))))))
      (incf i))
    (values depth state block-depth)))

(defun %has-code-lines-p (lines)
  "True when LINES contains at least one non-blank line that is not only a handover comment."
  (some #'(lambda (l)
            (let ((tr (string-trim '(#\Space #\Tab #\Return) l)))
              (and (plusp (length tr))
                   (not (and (>= (length tr) 2) (string= ";;" tr :end2 2)
                             (search "Built from " tr))))))
        lines))

(defun %strip-edge-blank-lines (lines)
  "LINES without the blank lines at either end."
  (let* ((a (loop for rest on lines
                  while (zerop (length (string-trim '(#\Space #\Tab) (car rest))))
                  finally (return rest)))
         (b (nreverse (loop for rest on (reverse a)
                            while (zerop (length (string-trim '(#\Space #\Tab) (car rest))))
                            finally (return rest)))))
    b))

(defun %module-stem-from-relpath (relpath)
  "Extract module stem from source/<stem>.lisp or source/<stem>.gdl."
  (let* ((slash (position #\/ relpath :from-end t))
         (base (if slash (subseq relpath (1+ slash)) relpath))
         (dot (position #\. base :from-end t)))
    (if dot (subseq base 0 dot) base)))

(defun %ensure-in-package-header (name title-line body-text)
  "BODY-TEXT as a module of system NAME: as it is when it names its own
package, else under a mode line, TITLE-LINE and an in-package form."
  (let ((trimmed (string-left-trim '(#\Newline #\Return #\Space #\Tab) body-text)))
    (if (search "(in-package" trimmed :test #'char-equal)
        trimmed
        (format nil ";;;; -*- Mode: Lisp; Package: ~a -*-~%~@[;;; ~a~%~%~](in-package :~a)~%~%~a~%"
                name title-line name trimmed))))

(defun %synthesize-asd-text (name description kind component-files)
  "Synthesize a clean ASDF system definition for deployment NAME."
  (let ((deps (if (equal kind "app") "(:prompt-lab)" "(:gendl)")))
    (with-output-to-string (out)
      (format out ";;;; -*- coding: utf-8 -*-~%~%")
      (format out "(asdf:defsystem #:~a~%" name)
      (format out "  :description ~s~%" (or description (format nil "Gendl application ~a" name)))
      (format out "  :license ~s~%" "AGPL-3.0-or-later")
      (format out "  :serial t~%")
      (format out "  :depends-on ~a~%" deps)
      (format out "  :around-compile ~s~%" "gendl-asdf:around-compile")
      (format out "  :components~%  (")
      (loop for comp in component-files
            for i from 0
            do (when (plusp i) (format out "~%   "))
               (format out "(:file ~s)" comp))
      (format out "))~%"))))

(defun parse-deployment-files (name body &key title kind)
  "Parse deployment NAME's model BODY into virtual files and a synthesized .asd system.
Recognizes explicit handover file markers (e.g. ;;;; ---- source/<file>.lisp ----)
or handover section banners (e.g. ;;; ---------------- Title ----------------);
otherwise returns a clean monolithic view."
  (let* ((lines (%split-lines (or body "")))
         (file-splits nil)
         (section-splits nil)
         (depth 0)
         (state :normal)
         (block-depth 0))
    (loop for line in lines
          for idx from 0
          do (when (and (zerop depth) (eq state :normal))
               (let ((fmark (%parse-file-marker-line line)))
                 (if fmark
                     (push (cons idx fmark) file-splits)
                     (let ((smark (%parse-section-marker-line line)))
                       (when smark
                         (push (cons idx smark) section-splits))))))
             (multiple-value-setq (depth state block-depth)
               (%advance-lisp-line-state line depth state block-depth)))
    (setq file-splits (nreverse file-splits)
          section-splits (nreverse section-splits))
    (let* ((app? (or (equal kind "app")
                     (and (stringp body) (search "prompt-lab:web-app" body :test #'char-equal))))
           (eff-kind (if app? "app" (or kind "model")))
           (combined-name (format nil "~a.lisp" name))
           (combined-text (format nil ";; ~a -- deployed from the prompt lab.~%;; GNU Affero General Public License, version 3 or later.~%~%~a~%"
                                  (or title name) (or body "")))
           (asd-name (format nil "~a.asd" name)))
      (cond
        ;; Mode 1: explicit file markers, or >= 2 section banners
        ((or (>= (length file-splits) 1)
             (>= (length section-splits) 2))
         (let* ((splits (if (>= (length file-splits) 1) file-splits section-splits))
                (explicit? (>= (length file-splits) 1))
                (seen (make-hash-table :test #'equal))
                (modules nil)
                (first-idx (car (first splits)))
                (preamble (%strip-edge-blank-lines (subseq lines 0 first-idx))))
           (setf (gethash "package" seen) t)
           (when (%has-code-lines-p preamble)
             (let ((stem (%unique-module-stem "preamble" seen)))
               (push (list (format nil "source/~a.lisp" stem)
                           stem
                           (%ensure-in-package-header name "Shared definitions and data." (%join-lines preamble)))
                     modules)))
           (loop for (start-idx . label) in splits
                 for next-entry in (append (rest splits) (list nil))
                 for end-idx = (if next-entry (car next-entry) (length lines))
                 for chunk = (%strip-edge-blank-lines
                              (subseq lines (if explicit? (1+ start-idx) start-idx) end-idx))
                 do (if explicit?
                        (let* ((stem (%unique-module-stem (%module-stem-from-relpath label) seen))
                               (ext (if (and (> (length label) 4)
                                             (string-equal ".gdl" label :start2 (- (length label) 4)))
                                        "gdl"
                                        "lisp"))
                               (relpath (format nil "source/~a.~a" stem ext)))
                          (push (list relpath stem (%ensure-in-package-header name nil (%join-lines chunk)))
                                modules))
                        (let* ((stem (%unique-module-stem (%slugify-section-title label) seen))
                               (relpath (format nil "source/~a.lisp" stem)))
                          (push (list relpath stem (%ensure-in-package-header name label (%join-lines chunk)))
                                modules))))
           (setq modules (nreverse modules))
           (let* ((stems (cons "package" (mapcar #'second modules)))
                  (comp-files (cons "source/package"
                                    (mapcar #'(lambda (m) (format nil "source/~a" (second m))) modules)))
                  (asd-text (%synthesize-asd-text name title eff-kind comp-files))
                  (ordering-text (format nil "(~{~s~^ ~})~%" stems))
                  (pkg-text (format nil ";;;; -*- Mode: Lisp -*-~%~%(in-package :gdl-user)~%~%(gwl:define-package :~a)~%" name))
                  (files (append (list (cons asd-name asd-text)
                                       (cons "source/file-ordering.sexp" ordering-text)
                                       (cons "source/package.lisp" pkg-text))
                                 (mapcar #'(lambda (m) (cons (first m) (third m))) modules)
                                 (list (cons combined-name combined-text)))))
             (list :modular? t
                   :files files
                   :asd asd-text
                   :file-ordering ordering-text
                   :module-names stems))))
        ;; Mode 2: monolithic model
        (t
         (let* ((asd-text (%synthesize-asd-text name title eff-kind (list name)))
                (files (list (cons combined-name combined-text)
                             (cons asd-name asd-text))))
           (list :modular? nil
                 :files files
                 :asd asd-text
                 :file-ordering nil
                 :module-names (list name))))))))

(defun lookup-deployment-virtual-file (parsed relpath)
  "Strictly look up RELPATH in PARSED's virtual files whitelist; never hits the filesystem."
  (when (and parsed (stringp relpath))
    (cdr (assoc relpath (getf parsed :files) :test #'string=))))

(defun %classify-package-symbol (sym)
  "Classify SYM into one of :object, :class, :macro, :function, :variable, or nil."
  (cond ((ignore-errors (gdl:definition-source-string sym)) :object)
        ((find-class sym nil) :class)
        ((macro-function sym) :macro)
        ((and (fboundp sym) (not (special-operator-p sym))) :function)
        ((boundp sym) :variable)
        (t nil)))

(defun collect-package-symbols (package)
  "Collect symbols whose home package is PACKAGE, grouped and sorted by kind."
  (let ((objects nil) (functions nil) (macros nil) (variables nil) (classes nil))
    (when (packagep package)
      (do-symbols (sym package)
        (when (eq (symbol-package sym) package)
          (case (%classify-package-symbol sym)
            (:object (push sym objects))
            (:class (push sym classes))
            (:macro (push sym macros))
            (:function (push sym functions))
            (:variable (push sym variables))))))
    (flet ((sort-syms (lst)
             (sort lst #'string< :key #'(lambda (s) (string-downcase (symbol-name s))))))
      (list :objects (sort-syms objects)
            :functions (sort-syms functions)
            :macros (sort-syms macros)
            :variables (sort-syms variables)
            :classes (sort-syms classes)))))

(defun %find-package-symbol-by-name (package name)
  "Look up symbol strictly owned by PACKAGE matching NAME case-insensitively."
  (when (and (packagep package) (stringp name) (plusp (length name)))
    (do-symbols (sym package)
      (when (and (eq (symbol-package sym) package)
                 (string-equal (symbol-name sym) name))
        (return-from %find-package-symbol-by-name sym)))))

(defun resolve-symbol-source (symbol kind model-body)
  "Return (values text mode origin) for SYMBOL from live Lisp memory,
with read-only MODEL-BODY fallback only if the implementation did not record it.
A define-object comes from the definition Gendl keeps in memory.  Every
other kind is read back from whatever file the implementation recorded for
the definition, and a symbol of the deployment's package can be bound to a
function defined anywhere in the image; so that text is shown only when it
occurs in MODEL-BODY, the open source this page exists to show."
  (multiple-value-bind (mem-text mem-origin)
      (demos-common:symbol-definition-source-string symbol kind)
    (cond ((and (stringp mem-text)
                (or (equal mem-origin "gdl:definition-source-string")
                    (and (stringp model-body) (search mem-text model-body))))
           (values mem-text :memory mem-origin))
          (t
           (let ((fb (demos-common:extract-symbol-source-from-string model-body symbol kind)))
             (if (stringp fb)
                 (values fb :fallback "model.lisp")
                 (values nil :none nil)))))))

(defparameter *source-browser-css*
  "*{box-sizing:border-box}
body{font-family:system-ui,-apple-system,sans-serif;margin:0;color:#111827;background:#f9fafb;line-height:1.5}
.sb-wrap{max-width:78rem;margin:0 auto;padding:1.5rem 1rem 3rem}
.sb-head{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:flex-start;gap:1rem;margin-bottom:1rem}
.sb-head h1{font-size:1.4rem;margin:0 0 .25rem}
.sb-head>div{min-width:0}
.sb-sub{color:#4b5563;font-size:.9rem;margin:0;overflow-wrap:anywhere}
.sb-actions{display:flex;flex-wrap:wrap;gap:.5rem;align-items:center}
.sb-btn{display:inline-flex;align-items:center;gap:.35rem;padding:.4rem .75rem;border-radius:6px;border:1px solid #d1d5db;background:#fff;color:#1f2937;font-size:.83rem;font-weight:500;text-decoration:none;cursor:pointer}
.sb-btn:hover{background:#f3f4f6;border-color:#9ca3af}
.sb-btn-primary{background:#4f46e5;border-color:#4f46e5;color:#fff}
.sb-btn-primary:hover{background:#4338ca}
.sb-tabs{display:flex;gap:.25rem;border-bottom:1px solid #e5e7eb;margin-bottom:1rem}
.sb-tab{padding:.55rem 1rem;font-size:.9rem;font-weight:500;color:#4b5563;text-decoration:none;border-bottom:2px solid transparent;margin-bottom:-1px}
.sb-tab:hover{color:#111827}
.sb-tab.active{color:#4f46e5;border-bottom-color:#4f46e5;font-weight:600}
.sb-commits{background:#fff;border:1px solid #e5e7eb;border-radius:8px;padding:.6rem .9rem;margin-bottom:1rem;font-size:.84rem}
.sb-commits summary{cursor:pointer;font-weight:500;color:#374151}
.sb-commits ul{margin:.5rem 0 .2rem;padding-left:1.2rem}
.sb-grid{display:grid;grid-template-columns:18rem minmax(0,1fr);gap:1rem;align-items:start}
@media(max-width:860px){.sb-grid{grid-template-columns:1fr}}
.sb-side{background:#fff;border:1px solid #e5e7eb;border-radius:8px;overflow:hidden}
.sb-side-head{padding:.65rem .85rem;background:#f3f4f6;border-bottom:1px solid #e5e7eb;font-size:.8rem;font-weight:600;color:#374151;display:flex;justify-content:space-between;align-items:center}
.sb-filter-box{padding:.55rem .65rem;border-bottom:1px solid #e5e7eb}
.sb-filter{width:100%;padding:.4rem .55rem;border:1px solid #d1d5db;border-radius:6px;font-size:.84rem}
.sb-group-title{padding:.45rem .8rem .2rem;font-size:.72rem;font-weight:700;text-transform:uppercase;letter-spacing:.04em;color:#6b7280}
.sb-list{list-style:none;margin:0;padding:.25rem 0}
.sb-item a{display:flex;justify-content:space-between;align-items:center;gap:.4rem;padding:.35rem .8rem;font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:.81rem;color:#1f2937;text-decoration:none;word-break:break-word}
.sb-item a:hover{background:#f3f4f6}
.sb-item a.active{background:#eef2ff;color:#3730a3;font-weight:600}
.sb-meta{font-family:system-ui,sans-serif;font-size:.72rem;color:#6b7280;flex-shrink:0}
.sb-main{background:#fff;border:1px solid #e5e7eb;border-radius:8px;overflow:hidden;min-width:0}
.sb-main-head{padding:.65rem .9rem;background:#f3f4f6;border-bottom:1px solid #e5e7eb;display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:.6rem}
.sb-main-title{display:flex;flex-wrap:wrap;align-items:center;gap:.5rem;font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:.88rem;font-weight:600}
.sb-badge{font-family:system-ui,sans-serif;font-size:.74rem;font-weight:500;padding:.15rem .5rem;border-radius:9999px;background:#e0e7ff;color:#3730a3}
.sb-badge-mem{background:#dcfce7;color:#166534}
.sb-badge-fb{background:#fef3c7;color:#92400e}
.sb-code-wrap{overflow-x:auto;background:#fff}
.sb-code-table{width:100%;border-collapse:collapse;font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:.81rem;line-height:1.45}
.sb-ln{width:3.2rem;padding:.05rem .65rem;text-align:right;color:#9ca3af;background:#f9fafb;border-right:1px solid #e5e7eb;user-select:none;vertical-align:top}
.sb-lc{padding:.05rem .85rem;white-space:pre;vertical-align:top;color:#111827}
.sb-empty{padding:1.5rem;color:#4b5563;font-size:.9rem}
.sb-note{margin:0;padding:.6rem .8rem;border-top:1px solid #e5e7eb;color:#4b5563;font-size:.76rem}
")

(defparameter *source-browser-js*
  "document.addEventListener('DOMContentLoaded',function(){
  var btn=document.getElementById('sb-copy-btn');
  var code=document.getElementById('sb-code');
  if(btn&&code){
    btn.addEventListener('click',function(){
      var cells=code.querySelectorAll('.sb-lc');
      var lines=[];
      for(var i=0;i<cells.length;i++)lines.push(cells[i].textContent);
      var text=lines.join(String.fromCharCode(10));
      function done(){btn.textContent='Copied';setTimeout(function(){btn.textContent='Copy';},1500);}
      if(navigator.clipboard&&navigator.clipboard.writeText){
        navigator.clipboard.writeText(text).then(done,function(){});
      }else{
        var area=document.createElement('textarea');
        area.value=text;document.body.appendChild(area);area.select();
        try{document.execCommand('copy');done();}catch(e){}
        document.body.removeChild(area);
      }
    });
  }
  var filter=document.getElementById('symbol-filter');
  if(filter){
    filter.addEventListener('input',function(){
      var q=(filter.value||'').toLowerCase().trim();
      var groups=document.querySelectorAll('.sb-sym-group');
      groups.forEach(function(g){
        var items=g.querySelectorAll('.sb-item');
        var visible=0;
        items.forEach(function(li){
          var name=(li.getAttribute('data-sym')||'').toLowerCase();
          var show=!q||name.indexOf(q)!==-1;
          li.style.display=show?'':'none';
          if(show)visible++;
        });
        g.style.display=visible>0?'':'none';
      });
    });
  }
});")

(defun %render-numbered-code (text)
  "Render TEXT as a line-numbered code table.  The text goes out once: the
Copy button gathers it from the table's cells, so a large model is not
sent twice."
  (let ((lines (%split-lines (or text ""))))
    (with-lhtml-string ()
      (:div :class "sb-code-wrap"
        (:table :id "sb-code" :class "sb-code-table"
          (:tbody
           (loop for line in lines
                 for n from 1
                 do (htm (:tr (:td :class "sb-ln" (fmt "~d" n))
                              (:td :class "sb-lc" (esc line)))))))))))

(defun %default-browser-symbol (grouped)
  "Pick a sensible default symbol to display in Symbols From Memory mode."
  (let ((objs (getf grouped :objects)))
    (or (find "APP" objs :key #'symbol-name :test #'string-equal)
        (find "MODEL" objs :key #'symbol-name :test #'string-equal)
        (first objs)
        (first (getf grouped :functions))
        (first (getf grouped :macros))
        (first (getf grouped :classes))
        (first (getf grouped :variables)))))

(defun render-source-browser-page (&key name title body sha256 commits back-url base-path
                                        kind package view file-param symbol-param)
  "Render the dual-mode source browser page for deployment NAME."
  (let* ((symbols-view? (string-equal (or view "") "symbols"))
         (parsed (parse-deployment-files name body :title title :kind kind))
         (modular? (getf parsed :modular?))
         (files (getf parsed :files))
         (selected-file (if (and file-param (lookup-deployment-virtual-file parsed file-param))
                            file-param
                            (car (first files))))
         (selected-file-text (and selected-file (lookup-deployment-virtual-file parsed selected-file)))
         (grouped (and symbols-view? (collect-package-symbols package)))
         (selected-sym (and symbols-view?
                            (or (%find-package-symbol-by-name package symbol-param)
                                (%default-browser-symbol grouped))))
         (selected-kind (and selected-sym (%classify-package-symbol selected-sym)))
         (page-title (format nil "Source of ~a" (or title name))))
    (with-lhtml-string ()
      (:html
       (:head
        (:meta :charset "utf-8")
        (:meta :name "viewport" :content "width=device-width, initial-scale=1")
        (:link :rel "icon" :href *deployed-favicon*)
        (:title (esc page-title))
        (:style (str *source-browser-css*))
        (:script (str *source-browser-js*)))
       (:body
        (:div :class "sb-wrap"
          (:div :class "sb-head"
            (:div
             (:h1 (esc page-title))
             (:p :class "sb-sub"
                 "This application is free software under the GNU Affero General Public License, version 3 or later.  Its complete source is the model file and the components it runs on, each at the version listed below.  "
                 (fmt "Model file SHA-256: ~a" (or sha256 "not computed"))))
            (:div :class "sb-actions"
              (:a :class "sb-btn" :href (format nil "~a?download=model" base-path)
                  (esc (format nil "Download ~a.lisp" name)))
              (:a :class "sb-btn sb-btn-primary" :href (or back-url "/")
                  "Back to the application")))
          (:nav :class "sb-tabs"
            (:a :class (if symbols-view? "sb-tab" "sb-tab active")
                :href base-path
                (esc "System & Files"))
            (:a :class (if symbols-view? "sb-tab active" "sb-tab")
                :href (format nil "~a?view=symbols" base-path)
                "Symbols From Memory"))
          (:details :class "sb-commits"
            (:summary (fmt "Corresponding Source components (~d)" (length commits)))
            (:ul
             (:li "Model file: "
                  (:a :href (format nil "~a?download=model" base-path) (esc (format nil "~a.lisp" name)))
                  (fmt " (SHA-256 ~a)" (or sha256 "not computed")))
             (dolist (c commits)
               (htm (:li (esc (getf c :label))
                         (when (getf c :repository)
                           (htm ": " (:a :href (getf c :repository) (esc (getf c :repository)))))
                         (cond ((getf c :commit) (htm ", commit " (esc (getf c :commit))))
                               ((getf c :build) (htm (fmt ", build ~a (this image records no commit)" (getf c :build))))
                               (t (htm ", version not recorded in this image"))))))))
          (if symbols-view?
              ;; Tab 2: Symbols From Memory
              (let ((groups (list (list "Objects (define-object)" :object (getf grouped :objects))
                                  (list "Functions (defun)" :function (getf grouped :functions))
                                  (list "Macros (defmacro)" :macro (getf grouped :macros))
                                  (list "Parameters & Vars" :variable (getf grouped :variables))
                                  (list "Structs & Classes" :class (getf grouped :classes))))
                    (total (+ (length (getf grouped :objects))
                              (length (getf grouped :functions))
                              (length (getf grouped :macros))
                              (length (getf grouped :variables))
                              (length (getf grouped :classes)))))
                (htm
                 (:div :class "sb-grid"
                   (:aside :class "sb-side"
                     (:div :class "sb-side-head"
                       (:span "Live Package Symbols")
                       (:span :class "sb-meta" (fmt "~d" total)))
                     (:div :class "sb-filter-box"
                       (:input :type "search" :id "symbol-filter" :class "sb-filter"
                               :placeholder "Filter symbols..." :autocomplete "off"))
                     (if (zerop total)
                         (htm (:div :class "sb-empty" "No symbols loaded in memory for this deployment."))
                         (dolist (g groups)
                           (destructuring-bind (label gkind syms) g
                             (declare (ignore gkind))
                             (when syms
                               (htm
                                (:div :class "sb-sym-group"
                                  (:div :class "sb-group-title" (esc (format nil "~a (~d)" label (length syms))))
                                  (:ul :class "sb-list"
                                    (dolist (sym syms)
                                      (let* ((sname (string-downcase (symbol-name sym)))
                                             (active? (eq sym selected-sym)))
                                        (htm (:li :class "sb-item" :data-sym (escape-string sname)
                                                  (:a :class (if active? "active" "")
                                                      :href (format nil "~a?view=symbols&symbol=~a"
                                                                    base-path (%url-query-encode sname))
                                                      (esc sname))))))))))))))
                   (:section :class "sb-main"
                     (if selected-sym
                         (multiple-value-bind (src mode origin)
                             (resolve-symbol-source selected-sym selected-kind body)
                           (let ((sname (string-downcase (symbol-name selected-sym)))
                                 (kind-label (case selected-kind
                                               (:object "define-object")
                                               (:function "defun")
                                               (:macro "defmacro")
                                               (:variable "variable")
                                               (:class "struct / class")
                                               (otherwise "symbol"))))
                             (htm
                              (:div :class "sb-main-head"
                                (:div :class "sb-main-title"
                                  (:span (esc sname))
                                  (:span :class "sb-badge" (esc kind-label))
                                  (cond ((eq mode :memory)
                                         (htm (:span :class "sb-badge sb-badge-mem"
                                                     (fmt "[from live Lisp memory: ~a]" origin))))
                                        ((eq mode :fallback)
                                         (htm (:span :class "sb-badge sb-badge-fb"
                                                     (fmt "[source file fallback: ~a]" origin))))))
                                (when src
                                  (htm (:div :class "sb-actions"
                                         (:button :type "button" :id "sb-copy-btn" :class "sb-btn" "Copy")))))
                              (if src
                                  (htm (str (%render-numbered-code src)))
                                  (htm (:div :class "sb-empty"
                                             "Definition source is not recorded in memory for this symbol."))))))
                         (htm (:div :class "sb-empty" "Select a symbol from the sidebar to inspect its live definition.")))))))
              ;; Tab 1: System & Files
              (htm
               (:div :class "sb-grid"
                 (:aside :class "sb-side"
                   (:div :class "sb-side-head"
                     (:span (esc (if modular? "ASDF System & Modules" "Model Files")))
                     (:span :class "sb-meta" (fmt "~d" (length files))))
                   (:ul :class "sb-list"
                     (dolist (entry files)
                       (let* ((relpath (car entry))
                              (ftext (cdr entry))
                              (lcount (length (%split-lines ftext)))
                              (active? (string= relpath selected-file)))
                         (htm (:li :class "sb-item"
                                   (:a :class (if active? "active" "")
                                       :href (format nil "~a?file=~a" base-path (%url-query-encode relpath))
                                       (:span (esc relpath))
                                       (:span :class "sb-meta" (fmt "~dL" lcount))))))))
                   (when modular?
                     (htm (:p :class "sb-note"
                              (esc (format nil "These files are the model file divided at its own section markers, with a system definition written to match.  ~a.lisp is the model file whole, as this server compiled it." name))))))
                 (:section :class "sb-main"
                   (:div :class "sb-main-head"
                     (:div :class "sb-main-title"
                       (:span (esc (or selected-file "")))
                       (when (and modular? selected-file
                                  (> (length selected-file) 4)
                                  (string= ".asd" selected-file :start2 (- (length selected-file) 4)))
                         (htm (:span :class "sb-badge" "synthesized ASDF"))))
                     (:div :class "sb-actions"
                       (:button :type "button" :id "sb-copy-btn" :class "sb-btn" "Copy")
                       (:a :class "sb-btn"
                           :href (format nil "~a?file=~a&raw=1" base-path (%url-query-encode selected-file))
                           "Raw")
                       (:a :class "sb-btn"
                           :href (format nil "~a?file=~a&raw=1&download=1" base-path (%url-query-encode selected-file))
                           "Download")))
                   (str (%render-numbered-code (or selected-file-text "")))))))))))))
