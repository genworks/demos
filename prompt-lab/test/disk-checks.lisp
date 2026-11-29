;;
;; Checks for the room on an author's disk (a private session's disk is
;; the author's, shared by every session of theirs): a command-line
;; session's files archived as a manifest when the deployment keeps them
;; at the private front (uploads.lisp archive-files!); the workspaces of
;; earlier sessions removed at a session's start, the archive kept
;; (session.lisp reap-earlier-workspaces!); and a full disk named as one
;; when the compiled model cannot be written (tools.lisp).  Load into a
;; throwaway Lisp that has prompt-lab loaded, and call
;;
;;   (prompt-lab::disk-run-checks)
;;   (prompt-lab::disk-full-checks "/full/")   ; a small filesystem of its own
;;
;; The lab's roots and its front setting are bound for the checks' length.
;; Each returns (:passed N :failed M :failures (...)).
;;

(in-package :prompt-lab)

(defmacro %disk-checks (&body body)
  `(let ((results nil))
     (macrolet ((check (name form)
                  `(push (cons ,name (handler-case (and ,form t)
                                       (error (e) (format nil "error: ~a" e))))
                         results)))
       ,@body)
     (list :passed (count-if #'(lambda (r) (eq (cdr r) t)) results)
           :failed (count-if-not #'(lambda (r) (eq (cdr r) t)) results)
           :failures (remove-if #'(lambda (r) (eq (cdr r) t)) (reverse results)))))

(defun %disk-test-file (session name octets)
  "Put a file named NAME holding OCTETS among SESSION's uploaded files."
  (let ((path (merge-pathnames name (the-object (session-shelf session) files-folder))))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence octets out))
    path))

(defun %disk-test-forget (session)
  "Drop SESSION from the live table and leave its directory, as a VM that
ended leaves it on the author's disk."
  (bt:with-lock-held (*sessions-lock*)
    (remhash (session-id session) *sessions*)))

(defun %disk-test-json (file)
  (and (probe-file file)
       (with-open-file (in file :external-format :utf-8) (yason:parse in))))

(defun disk-run-checks ()
  (let* ((root (format nil "/tmp/prompt-lab-disk-checks-~a/" (get-universal-time)))
         (*workspace-root* (format nil "~awork/" root))
         (*archive-root* (format nil "~aarchive/" root))
         (*deploy-front* nil)
         (*cli-session-ids* nil)
         (*max-sessions-per-address* nil)
         (png (concatenate '(vector (unsigned-byte 8)) #(137 80 78 71 13 10 26 10) (make-array 2000 :initial-element 7)))
         (text (babel:string-to-octets "hello" :encoding :utf-8)))
    (ensure-directories-exist *workspace-root*)
    (ensure-directories-exist *archive-root*)
    (unwind-protect
         (%disk-checks
           (let ((cli (open-session! "127.0.0.1" nil))
                 (sheet (open-session! "127.0.0.1" nil))
                 (live (open-session! "127.0.0.1" nil)))
             (check "three sessions opened" (and cli sheet live))
             ;; --- the manifest in place of a copy
             (bt:with-lock-held (*cli-session-ids-lock*) (push (session-id cli) *cli-session-ids*))
             (%disk-test-file cli "a.txt" text)
             (%disk-test-file cli "sky.png" png)
             (%disk-test-file sheet "drawing.png" png)
             (let ((*deploy-front* (list :url "http://front.example/vm" :id "pl-0000000000" :token "t")))
               (check "a command-line session under a front: its files are the deployment's"
                      (files-kept-at-front? cli))
               (check "... a sheet's session is not" (not (files-kept-at-front? sheet)))
               (archive-files! cli)
               (archive-files! sheet))
             (let* ((cli-archive (archive-directory cli))
                    (manifest (%disk-test-json (merge-pathnames "files-manifest.json" cli-archive)))
                    (entries (and (hash-table-p manifest) (gethash "files" manifest))))
               (check "the command line's archive holds a manifest of its two files" (= 2 (length entries)))
               (check "... with each file's SHA-256"
                      (equal (gethash "sha256" (find "a.txt" entries :key #'(lambda (e) (gethash "name" e)) :test #'equal))
                             (ironclad:byte-array-to-hex-string (ironclad:digest-sequence :sha256 text))))
               (check "... and its size" (eql 2008 (gethash "bytes" (find "sky.png" entries :key #'(lambda (e) (gethash "name" e)) :test #'equal))))
               (check "... and no second copy of them" (null (directory-files cli-archive))))
             (check "the sheet's archive keeps its file, as before"
                    (= 1 (length (directory-files (archive-directory sheet)))))
             (check "without a front, a command-line session's files are copied as before"
                    (not (files-kept-at-front? cli)))
             ;; --- the reap at a session's start
             ;; in a VM the front is set for its whole life: saves archive under it
             (let ((*deploy-front* (list :url "http://front.example/vm" :id "pl-0000000000" :token "t")))
               (save-session! cli) (save-session! sheet) (save-session! live))
             (dolist (s (list cli sheet))
               (with-open-file (out (merge-pathnames "model.fasl" (session-directory s))
                                    :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
                 (write-sequence (make-array 50000 :element-type '(unsigned-byte 8) :initial-element 1) out))
               (%disk-test-forget s))
             (multiple-value-bind (count kib) (reap-earlier-workspaces!)
               (check "the reap removed the two earlier workspaces" (eql count 2))
               (check "... and says what they held" (and (integerp kib) (> kib 100))))
             (check "... both directories gone"
                    (not (or (probe-file (session-directory cli)) (probe-file (session-directory sheet)))))
             (check "... a live session's untouched" (probe-file (session-directory live)))
             (check "... their records kept in the archive"
                    (and (probe-file (merge-pathnames "session.json" (archive-directory cli)))
                         (probe-file (merge-pathnames "session.json" (archive-directory sheet)))))
             (check "... the command line's archive still a manifest, no files"
                    (and (probe-file (merge-pathnames "files-manifest.json" (archive-directory cli)))
                         (null (directory-files (archive-directory cli)))))
             (check "... the sheet's file kept in its archive"
                    (= 1 (length (directory-files (archive-directory sheet)))))
             (check "a second reap finds nothing" (eql 0 (reap-earlier-workspaces!)))
             ;; a workspace whose uploads the archive lacks: they go to the archive first
             (let ((late (open-session! "127.0.0.1" nil)))
               (save-session! late)
               (%disk-test-file late "late.txt" text)
               (%disk-test-forget late)
               (reap-earlier-workspaces!)
               (check "an upload the archive lacked is kept there before its workspace goes"
                      (and (not (probe-file (session-directory late)))
                           (find "late.txt" (directory-files (archive-directory late))
                                 :key #'(lambda (f) (the-object f file-name)) :test #'equal))))
             ;; --- a full disk named as one
             (let ((fasl (make-pathname :type "fasl" :defaults (session-model-file live))))
               (check "a file error on the compiled file is the disk's"
                      (fasl-write-failure? (make-condition 'file-error :pathname fasl) fasl))
               (check "... one on another file is not"
                      (not (fasl-write-failure? (make-condition 'file-error :pathname "/elsewhere/x.lisp") fasl)))
               (check "... nor another kind of error"
                      (not (fasl-write-failure? (make-condition 'simple-error :format-control "x") fasl)))
               (check "the free room is asked of the disk" (integerp (disk-free-bytes fasl)))
               (check "the words say the disk may be full, and what is free"
                      (let ((words (disk-full-text fasl)))
                        (and (search "may be full" words) (search "free)" words)))))))
      (ignore-errors (uiop:delete-directory-tree (pathname root) :validate t)))))

(defun disk-full-checks (root)
  "On ROOT, a small filesystem of its own (a tmpfs): a session's model
compiled with the disk filled.  The answer names the full disk."
  (let* ((*workspace-root* (namestring (uiop:ensure-directory-pathname root)))
         (*archive-root* (format nil "/tmp/prompt-lab-disk-full-archive-~a/" (get-universal-time)))
         (*model-writer* :author)
         (*max-sessions-per-address* nil))
    (ensure-directories-exist *archive-root*)
    (unwind-protect
         (%disk-checks
           (let ((session (open-session! "127.0.0.1" nil)))
             (multiple-value-bind (blocks error?)
                 (write-model session "(define-object model (base-object) :computed-slots ((answer 42)))")
               (declare (ignore blocks))
               (check "with room, the model compiles" (not error?)))
             (ignore-errors (delete-file (make-pathname :type "fasl" :defaults (session-model-file session))))
             ;; fill what is left, keeping the filler (an aborted with-open-file would delete it)
             (let ((out (open (merge-pathnames "filler" *workspace-root*) :direction :output
                              :element-type '(unsigned-byte 8) :if-exists :supersede))
                   (buffer (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)))
               (handler-case (loop (write-sequence buffer out) (finish-output out))
                 (error () nil))
               (ignore-errors (close out)))
             (check "the disk is full" (let ((free (disk-free-bytes *workspace-root*))) (and free (< free 4096))))
             (multiple-value-bind (blocks error?) (load-model-file session)
               (let ((text (format nil "~{~a~}" (mapcar #'(lambda (b) (or (cdr (assoc "text" b :test #'equal)) "")) blocks))))
                 (check "full, the compile fails" error?)
                 (check "... and the answer says the disk may be full" (search "may be full" text))
                 (check "... naming the compiled file" (search "model.fasl" text))))))
      (ignore-errors (uiop:delete-directory-tree (pathname *archive-root*) :validate t)))))
