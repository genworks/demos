;;
;; Checks for STL from the lab (export.lisp, deploy.lisp app-file-door,
;; kinds.lisp's downloads): a session's model as STL through the download
;; door, read back and checked as a slicer would; a web app's declared
;; downloads through its file door -- declared keys only, in their formats,
;; behind their toll, and kept when a deployment says they may be.  Load
;; into a Lisp that has prompt-lab loaded and published on a throwaway lab,
;; with Gendl's mesh STL writer (geom-base's stl-octets), and call
;;
;;   (prompt-lab::stl-run-checks :base "http://127.0.0.1:9080")
;;
;; Returns (:passed N :failed M :failures (...)).
;;

(in-package :prompt-lab)

(define-object stl-check-app (web-app)
  :input-slots
  ((downloads (list (list :key :part :label "Part" :object (the part))
                    (list :key :kept :label "Kept" :object (the part) :cache? t)
                    (list :key :paid :label "Paid" :object (the part) :toll :print)))
   (tolls (list (list :key :print :label "Print file" :cents 100 :uses 1))))
  :objects
  ((part :type 'sphere :radius 5)))

(defun %stl-test-get (url &key owner)
  "Values: the body (octets) and the status, and the headers."
  (multiple-value-bind (body status headers)
      (net.aserve.client:do-http-request url :format :binary
        :headers (and owner (list (cons "X-Prompt-Lab-Owner" owner))))
    (values body status headers)))

(defun %stl-test-report (octets)
  (funcall (find-symbol (image-case "STL-CHECK") :geom-base)
           (funcall (find-symbol (image-case "READ-STL") :geom-base)
                    (coerce octets '(simple-array (unsigned-byte 8) (*))))))

(defun stl-run-checks (&key base)
  (let ((results nil)
        (*max-sessions-per-address* nil))
    (macrolet ((check (name form)
                 `(push (cons ,name (handler-case (and ,form t)
                                      (error (e) (format nil "error: ~a" e))))
                        results)))
      (check "the image has the mesh writer" (mesh-stl-available?))
      (check "STL is offered on this engine" (assoc "stl" (download-formats) :test #'string=))
      ;; --- a session's model through the download door
      (let* ((session (open-session! "127.0.0.1" nil))
             (key (session-owner session)))
        (let ((*model-writer* :author))
          (write-model session "(define-object model (base-object)
  :objects ((block :type 'box :width 10 :length 10 :height 10)
            (post :type 'cylinder :radius 3 :length 20 :center (translate (the center) :right 20))))"))
        (multiple-value-bind (body status headers)
            (%stl-test-get (format nil "~a~a/api/download?session=~a&format=stl" base *url-prefix* (session-id session))
                           :owner key)
          (check "the model's STL: 200, model/stl"
                 (and (eql status 200) (search "model/stl" (cdr (assoc :content-type headers)))))
          (let ((report (ignore-errors (%stl-test-report body))))
            (check "... read back: two shells, both closed, nothing facing in"
                   (and report (= 2 (getf report :shells)) (= 2 (getf report :closed-shells))
                        (zerop (getf report :flipped))))
            (check "... the box and the post's volume, to half a percent"
                   (and report (< (abs (- (getf report :volume) (+ 1000 (* pi 9 20)))) (* 0.005 (+ 1000 (* pi 9 20)))))))
          (check "... the check's words in the note"
                 (search "closed" (or (cdr (assoc :x-prompt-lab-note headers)) "")))))
      ;; --- a web app's declared downloads
      (let* ((iid "STLCHECKAPP1")
             (app (make-object 'stl-check-app))
             (door (format nil "~a~a/app-file?iid=~a" base *url-prefix* iid)))
        (setf (gethash (make-keyword-sensitive iid) gwl::*instance-hash-table*) (list app))
        (unwind-protect
             (progn
               (multiple-value-bind (body status) (%stl-test-get (format nil "~a&format=stl&download=part" door))
                 (check "a declared download: 200" (eql status 200))
                 (check "... a closed shell"
                        (let ((report (ignore-errors (%stl-test-report body))))
                          (and report (= 1 (getf report :closed-shells) (getf report :shells))))))
               (check "an undeclared key: 404"
                      (eql 404 (nth-value 1 (%stl-test-get (format nil "~a&format=stl&download=nope" door)))))
               (check "a format the entry does not offer: 400"
                      (eql 400 (nth-value 1 (%stl-test-get (format nil "~a&format=pdf&download=part" door)))))
               (check "behind its toll, unpaid: 402"
                      (eql 402 (nth-value 1 (%stl-test-get (format nil "~a&format=stl&download=paid" door)))))
               (the-object app (grant-toll! :print))
               (check "... paid: 200"
                      (eql 200 (nth-value 1 (%stl-test-get (format nil "~a&format=stl&download=paid" door)))))
               (check "... its one use spent: 402 again"
                      (eql 402 (nth-value 1 (%stl-test-get (format nil "~a&format=stl&download=paid" door)))))
               (check "a session's preview keeps nothing, even an entry that may be kept"
                      (let ((before (length *download-cache*)))
                        (%stl-test-get (format nil "~a&format=stl&download=kept" door))
                        (= before (length *download-cache*)))))
          (remhash (make-keyword-sensitive iid) gwl::*instance-hash-table*)))
      ;; --- a deployment's cacheable entry is kept
      (let* ((iid "STLCHECKAPP2")
             (app (make-object 'stl-check-app :deployment-name "stl-check-deployment"))
             (door (format nil "~a~a/app-file?iid=~a" base *url-prefix* iid))
             (wanted (list "app-download" "stl-check-deployment"
                           (ignore-errors (deployment-stamp "stl-check-deployment")) "kept" "stl")))
        (setf (gethash (make-keyword-sensitive iid) gwl::*instance-hash-table*) (list app))
        (unwind-protect
             (progn
               (check "a deployment's cacheable entry: 200"
                      (eql 200 (nth-value 1 (%stl-test-get (format nil "~a&format=stl&download=kept" door)))))
               (check "... kept" (cached-download wanted))
               (check "... asked again: 200, from what was kept"
                      (let ((kept (first (cached-download wanted))))
                        (and (eql 200 (nth-value 1 (%stl-test-get (format nil "~a&format=stl&download=kept" door))))
                             (equal kept (first (cached-download wanted))))))
               (check "... an entry not marked for keeping is not kept"
                      (progn (%stl-test-get (format nil "~a&format=stl&download=part" door))
                             (not (cached-download (list "app-download" "stl-check-deployment"
                                                         (ignore-errors (deployment-stamp "stl-check-deployment"))
                                                         "part" "stl"))))))
          (remhash (make-keyword-sensitive iid) gwl::*instance-hash-table*))))
    (list :passed (count-if #'(lambda (r) (eq (cdr r) t)) results)
          :failed (count-if-not #'(lambda (r) (eq (cdr r) t)) results)
          :failures (remove-if #'(lambda (r) (eq (cdr r) t)) (reverse results)))))
