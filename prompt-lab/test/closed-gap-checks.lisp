;;
;; Checks that a closed-source deployment keeps what hides its source: the
;; session it came from stays private (A), its closed work cannot be made
;; public (B), a redeploy cannot change its source terms (C), and the
;; private front takes a closed deploy only from a session marked closed
;; when it opened (D).  Load into a Lisp that has prompt-lab loaded -- a
;; throwaway lab, never a public one -- and call
;;
;;   (prompt-lab::closed-gap-run-checks)                       ; A, B, C's rule
;;   (prompt-lab::closed-gap-run-checks :base "http://127.0.0.1:9080")
;;
;; With :base, the lab at that address must have its private front
;; published (publish-private-front!) over the spool and deployed root the
;; checks bind; the front's doors are then asked over HTTP as a session's
;; machine asks them.  The gate's author door and the payee's account are
;; answered by stand-ins for the length of those checks (nothing reaches a
;; gate or Stripe).  Files go under /tmp/prompt-lab-gaps-unit/.  Returns
;; (:passed N :failed M :failures (...)).
;;

(in-package :prompt-lab)

(defun %gap-write-deployment (name session-id closed? &key owner author)
  "A deployment record NAME, as the lab or the front keeps one, made from
SESSION-ID, closed or open."
  (let ((file (merge-pathnames "deployment.json" (deployment-directory name))))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (encode (h "name" name "title" name "kind" "app" "engine" (engine-name)
                               "session" session-id "owner" (or owner "") "author" (or author "")
                               "closed" (if closed? t 'yason:false)))
                    out))
    name))

(defun %gap-closed-session ()
  "A live session, opened closed-source (private, in the closed table)."
  (close-session-source! (make-session :address "127.0.0.1")))

(defun %gap-ask (url json)
  "POST JSON to URL.  Values: the answer (a hash table, or nil) and the status."
  (multiple-value-bind (body status)
      (net.aserve.client:do-http-request url :method :post
        :content (encode json) :content-type "application/json")
    (values (ignore-errors (yason:parse body)) status)))

(defun %gap-record-closed? (name)
  (let ((record (deployment-record name)))
    (and record (truthy? (gethash "closed" record)) t)))

(defun closed-gap-run-checks (&key base (dir "/tmp/prompt-lab-gaps-unit/"))
  (let ((results nil))
    (macrolet ((check (name form)
                 `(push (cons ,name (handler-case (and ,form t)
                                      (error (e) (format nil "error: ~a" e))))
                        results)))
      (ignore-errors (uiop:delete-directory-tree (pathname dir) :validate t :if-does-not-exist :ignore))
      ;; --- A and B, in a lab that keeps its own deployments
      (let ((*deployed-root* (format nil "~adeployed-lab/" dir))
            (*archive-root* (format nil "~aarchive/" dir))
            (*deploy-front* nil)
            (*deployments?* t)
            (*free-lab?* nil))
        (ensure-directories-exist *deployed-root*)
        (let* ((source (%gap-closed-session))
               (id (session-id source)))
          (%gap-write-deployment "gap-a" id t :owner (session-owner source))
          (check "the session is the source of a standing closed deployment"
                 (funcall 'closed-deployment? id))
          ;; A
          (check "A: its owner cannot make it public with the privacy switch"
                 (multiple-value-bind (done why) (set-privacy! source nil)
                   (and (null done) (stringp why))))
          (check "A: ... and it stays private and closed"
                 (and (session-private? source) (session-closed? source))))
        ;; B, on a session and deployment of its own, so that A's outcome
        ;; does not decide it
        (let* ((source (%gap-closed-session))
               (id (session-id source)))
          (%gap-write-deployment "gap-b" id t :owner (session-owner source))
          (check "B: the session is a closed work of its owner's"
                 (closed-work id (session-owner source)))
          (check "B: its closed work cannot be made public while the deployment stands"
                 (multiple-value-bind (notice why) (decide-closed-work! id (session-owner source) "public")
                   (and (null notice) (stringp why))))
          (check "B: ... and it stays private and closed"
                 (and (session-private? source) (session-closed? source))))
        ;; the same doors where no closed deployment stands: unchanged
        (let ((plain (make-session :address "127.0.0.1")))
          (setf (session-private? plain) t)
          (check "a private session with no closed deployment opens as before"
                 (and (set-privacy! plain nil) (not (session-private? plain)))))
        (let ((undeployed (%gap-closed-session)))
          (check "closed work with no deployment is made public as before"
                 (stringp (decide-closed-work! (session-id undeployed) (session-owner undeployed) "public")))))

      ;; --- C's rule, as both the lab and the front ask it
      (let ((open-record (h "name" "x" "closed" 'yason:false))
            (closed-record (h "name" "x" "closed" t)))
        (check "C: a closed deployment refuses an open redeploy"
               (stringp (terms-change-refusal "x" closed-record nil)))
        (check "C: an open deployment refuses a closed redeploy"
               (stringp (terms-change-refusal "x" open-record t)))
        (check "C: the same terms pass, closed and open"
               (and (null (terms-change-refusal "x" closed-record t))
                    (null (terms-change-refusal "x" open-record nil))))
        (check "C: a new name passes either way"
               (and (null (terms-change-refusal "x" nil t)) (null (terms-change-refusal "x" nil nil)))))

      ;; --- C and D at the private front, asked as a session's machine asks
      (when base
        (let* ((spool (format nil "~aspool/" dir))
               (root (format nil "~adeployed/" dir))
               (front (format nil "~a~a/api/vm" base *private-prefix*))
               (wallet "cccccccccccccccccccccccc")
               (id (format nil "pl-~a" (subseq (new-owner-key) 0 10)))
               (vm-token (new-owner-key))
               (kept-gate (fdefinition 'gate-post))
               (kept-account (fdefinition 'author-account))
               (kept-rates *runtime-rates-override*))
          (ensure-directories-exist (format nil "~arequests/" spool))
          (ensure-directories-exist (format nil "~aready/" spool))
          (ensure-directories-exist root)
          (setq *private-spool* spool *private-deployed-root* root)
          (write-private-request! id wallet vm-token :monetize t :standing "monetizing")
          (with-open-file (out (format nil "~aready/~a.json" spool id) :direction :output :if-exists :supersede)
            (write-string (encode (h "id" id "state" "up" "host" (format nil "~a.example" id))) out))
          (unwind-protect
               (progn
                 ;; stand-ins: the author is at the monetizing rung, the payee's
                 ;; account is ready
                 (setf (fdefinition 'gate-post)
                       #'(lambda (door object &rest more)
                           (if (equal door "author")
                               (h "monetize" t "private" t)
                               (apply kept-gate door object more))))
                 (setf (fdefinition 'author-account)
                       #'(lambda (payee &rest more) (declare (ignore payee more)) (values "acct_gap" nil t nil)))
                 ;; and the gate's runtime fees, made-up figures
                 (setq *runtime-rates-override*
                       (let ((rates (make-hash-table :test #'equal))
                             (base (make-hash-table :test #'equal)))
                         (setf (gethash "open" base) 5 (gethash "closed" base) 15
                               (gethash "base" rates) base)
                         rates))
                 (labels ((deploy (name session closed?)
                            (%gap-ask (format nil "~a/deploy" front)
                                      (h "id" id "token" vm-token "name" name "session" session
                                         "kind" "app" "closed" (if closed? t 'yason:false) "free" 'yason:false
                                         "payee" "author@example.com" "pot_percent" 0
                                         "model" "(define-object app (web-app))" "files" (vector))))
                          (mark (session)
                            (nth-value 1 (%gap-ask (format nil "~a/closed-session" front)
                                                   (h "id" id "token" vm-token "session" session))))
                          (stands (name) (with-private-house (deployment-record name)))
                          (closed-at-front? (name) (with-private-house (%gap-record-closed? name))))
                   ;; D
                   (check "D: a closed deploy from a session never marked closed is refused"
                          (and (not (eql 200 (nth-value 1 (deploy "gap-d" "sess-unmarked" t))))
                               (null (stands "gap-d"))))
                   (check "D: a session's machine marks a session closed"
                          (eql 200 (mark "sess-marked")))
                   (check "D: ... and a closed deploy from it is taken, closed"
                          (and (eql 200 (nth-value 1 (deploy "gap-d" "sess-marked" t)))
                               (closed-at-front? "gap-d")))
                   (check "D: another session's credentials cannot mark one"
                          (eql 403 (nth-value 1 (%gap-ask (format nil "~a/closed-session" front)
                                                          (h "id" id "token" (new-owner-key) "session" "sess-x")))))
                   (check "D: an open deploy is taken as before"
                          (and (eql 200 (nth-value 1 (deploy "gap-open" "sess-open" nil)))
                               (stands "gap-open") (not (closed-at-front? "gap-open"))))
                   (check "D: a session that has deployed open cannot be marked closed after"
                          (not (eql 200 (mark "sess-open"))))
                   ;; C
                   (check "C: the closed deployment refuses an open redeploy from another session"
                          (and (not (eql 200 (nth-value 1 (deploy "gap-d" "sess-other" nil))))
                               (closed-at-front? "gap-d")))
                   (mark "sess-marked-2")
                   (check "C: the open deployment refuses a closed redeploy from another session"
                          (and (not (eql 200 (nth-value 1 (deploy "gap-open" "sess-marked-2" t))))
                               (not (closed-at-front? "gap-open"))))
                   (check "C: the closed deployment takes a closed redeploy"
                          (and (eql 200 (nth-value 1 (deploy "gap-d" "sess-marked" t)))
                               (closed-at-front? "gap-d")))
                   ;; a closed deployment made before sessions were marked: its
                   ;; own session, never marked, still redeploys it closed
                   (with-private-house (%gap-write-deployment "gap-legacy" "sess-legacy" t :author wallet))
                   (check "D: a closed deployment from before marking redeploys from its own session"
                          (and (eql 200 (nth-value 1 (deploy "gap-legacy" "sess-legacy" t)))
                               (closed-at-front? "gap-legacy")))
                   (check "D: ... but not from another unmarked session"
                          (and (not (eql 200 (nth-value 1 (deploy "gap-legacy" "sess-stranger" t))))
                               (equal "sess-legacy" (with-private-house (gethash "session" (deployment-record "gap-legacy"))))))
                   ;; D, the session's machine: marking a session closed tells the front
                   (let* ((*deploy-front* (list :url front :id id :token vm-token))
                          (session (%gap-closed-session)))
                     (check "D: a session opened closed in a private lab is marked at the front"
                            (front-closed-session-marked? (session-id session) wallet)))))
            (setf (fdefinition 'gate-post) kept-gate
                  (fdefinition 'author-account) kept-account
                  *runtime-rates-override* kept-rates)))))
    (let ((failures (remove t results :key #'cdr)))
      (list :passed (count t results :key #'cdr)
            :failed (length failures)
            :failures (reverse failures)))))
