;;
;; Checks for ending a private session (private.lisp: /api/mine and
;; /api/vm/close; the sheet's end-session).  Load into a Lisp that has
;; prompt-lab loaded and the private front published over *private-spool*
;; (a throwaway lab, never a public one), the sheet too for the last
;; checks, and call
;;
;;   (prompt-lab::end-run-checks :base "http://127.0.0.1:9080")
;;
;; A session is filed in the spool and answered up as the hangar would;
;; the front's address and the session's own front setting are set for
;; the checks' length and put back.  Returns (:passed N :failed M
;; :failures (...)).
;;

(in-package :prompt-lab)

(defun %end-test-ask (method url &key json)
  "Values: the answer's JSON (a hash table, or nil) and the status."
  (multiple-value-bind (body status)
      (net.aserve.client:do-http-request url :method method
        :content (and json (encode json)) :content-type (and json "application/json"))
    (values (ignore-errors (yason:parse body)) status)))

(defun %end-test-session-up (wallet)
  "A private session of WALLET's filed in the spool and answered up: its id
and its token."
  (let ((id (format nil "pl-~a" (subseq (new-owner-key) 0 10)))
        (token (new-owner-key)))
    (write-private-request! id wallet token :monetize :free :standing "trusted")
    (with-open-file (out (format nil "~aready/~a.json" *private-spool* id) :direction :output :if-exists :supersede)
      (write-string (encode (h "id" id "state" "up" "host" (format nil "~a.example" id))) out))
    (values id token)))

(defun end-run-checks (&key base)
  (let ((results nil)
        (front-url *private-front-url*)
        (deploy-front *deploy-front*))
    (macrolet ((check (name form)
                 `(push (cons ,name (handler-case (and ,form t)
                                      (error (e) (format nil "error: ~a" e))))
                        results)))
      (ensure-directories-exist (format nil "~arequests/" *private-spool*))
      (ensure-directories-exist (format nil "~aready/" *private-spool*))
      (unwind-protect
           (let* ((front (format nil "~a~a/api" base *private-prefix*))
                  (wallet "cccccccccccccccccccccccc")
                  (other "dddddddddddddddddddddddd"))
             (setf *private-front-url* "http://front.example/")
             (multiple-value-bind (id token) (%end-test-session-up wallet)
               ;; --- /mine
               (multiple-value-bind (answer status) (%end-test-ask :post (format nil "~a/mine" front) :json (h "wallet" wallet))
                 (check "mine: the key's own session, up"
                        (and (eql status 200) (equal (gethash "id" answer) id) (equal (gethash "state" answer) "up")))
                 (check "mine: never the session's token" (and answer (not (search token (encode answer))))))
               (check "mine: another key's, nothing"
                      (let ((answer (%end-test-ask :post (format nil "~a/mine" front) :json (h "wallet" other))))
                        (and (hash-table-p answer) (null (gethash "id" answer)))))
               (check "mine: not a key, refused"
                      (eql 400 (nth-value 1 (%end-test-ask :post (format nil "~a/mine" front) :json (h "wallet" "x")))))
               (check "mine: nothing opened by asking"
                      (= 1 (count wallet (private-requests) :key #'(lambda (r) (gethash "wallet" r)) :test #'equal)))
               ;; --- /vm/close
               (check "vm/close: a wrong token is refused 403"
                      (eql 403 (nth-value 1 (%end-test-ask :post (format nil "~a/vm/close" front)
                                                           :json (h "id" id "token" (new-owner-key))))))
               (check "... and the session kept" (probe-file (private-file "requests" id)))
               (multiple-value-bind (answer status) (%end-test-ask :post (format nil "~a/vm/close" front)
                                                                   :json (h "id" id "token" token))
                 (check "vm/close: the session's own id and token end it"
                        (and (eql status 200) (eq (gethash "ok" answer) t) (null (probe-file (private-file "requests" id)))))
                 (check "... answering the front's own address" (equal (gethash "front" answer) "http://front.example/")))
               (check "mine: nothing once ended"
                      (null (gethash "id" (%end-test-ask :post (format nil "~a/mine" front) :json (h "wallet" wallet)))))
               (check "vm/close: again, refused"
                      (eql 403 (nth-value 1 (%end-test-ask :post (format nil "~a/vm/close" front)
                                                           :json (h "id" id "token" token))))))
             ;; --- the sheet's End this session, where the sheet is loaded
             (when (find-class 'lab-sheet nil)
               (multiple-value-bind (id token) (%end-test-session-up wallet)
                 (setf *deploy-front* (list :url (format nil "~a/vm" front) :id id :token token))
                 (let* ((session (open-session! "127.0.0.1" nil))
                        (key (session-owner session))
                        (before (%lock-test-sheets))
                        (sheet (progn (ignore-errors (net.aserve.client:do-http-request
                                                      (format nil "~a~a?session=~a" base *url-prefix* (session-id session))
                                                      :redirect nil))
                                      (first (set-difference (%lock-test-sheets) before)))))
                   (flet ((end (&rest plist)
                            (or (ignore-errors (net.aserve.client:do-http-request
                                                (format nil "~a/gdlAction?iid=~a&fn=end-session" base (the-object sheet instance-id))
                                                :method :post :content (encode (apply #'h plist)) :content-type "application/json"))
                                "")))
                     (end)
                     (check "End this session: without the session's key, refused, the session kept"
                            (probe-file (private-file "requests" id)))
                     (end "owner" "0123456789abcdef0123456789abcdef")
                     (check "... with a wrong key, refused, kept" (probe-file (private-file "requests" id)))
                     (let ((answer (end "owner" key)))
                       (check "... with the key, ended at the front" (null (probe-file (private-file "requests" id))))
                       (check "... and the browser sent to the front's page"
                              (and (search "front.example" answer) (search (format nil "ended=~a" id) answer)))))))))
        (setf *private-front-url* front-url *deploy-front* deploy-front)))
    (list :passed (count-if #'(lambda (r) (eq (cdr r) t)) results)
          :failed (count-if-not #'(lambda (r) (eq (cdr r) t)) results)
          :failures (remove-if #'(lambda (r) (eq (cdr r) t)) (reverse results)))))
