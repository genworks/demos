;;
;; Unit checks for THE LOCK (source/guards.lisp): the password file,
;; the token file and where an open lab leaves them.  Load into a Lisp
;; that has prompt-lab loaded (a dev ship's bridge, never a public lab)
;; and call
;;
;;   (prompt-lab::lock-run-checks)             ; files under /tmp/prompt-lab-lock-unit/
;;
;; It returns (:passed N :failed M :failures (...)).  The lock's specials
;; are rebound for every check, so the running lab is untouched and
;; nothing under /projects is written.
;;

(in-package :prompt-lab)

(defun %lock-test-write (file text)
  (with-open-file (out file :direction :output :if-exists :supersede :if-does-not-exist :create)
    (write-line text out))
  file)

(defun %lock-test-first-line (file)
  (with-open-file (in file :if-does-not-exist nil)
    (and in (string-trim '(#\Space #\Tab #\Return #\Newline) (or (read-line in nil) "")))))

(defun lock-run-checks (&key (dir "/tmp/prompt-lab-lock-unit/"))
  (let ((results nil))
    (macrolet ((check (name form)
                 `(push (cons ,name (handler-case (and ,form t)
                                      (error (e) (format nil "error: ~a" e))))
                        results)))
      (ignore-errors (uiop:delete-directory-tree (pathname dir) :validate t :if-does-not-exist :ignore))
      (let* ((pw (format nil "~aprompt-lab-password" dir))
             (tok (format nil "~aprompt-lab-unlock-token" dir))
             (shelf (format nil "~ashelf/prompt-lab-unlock-token" dir)))
        (ensure-directories-exist shelf)

        ;; --- where the token lives
        (check "the token lives beside a named password file"
               (let ((*password-file* pw)) (equal (unlock-token-file) tok)))
        (check "... else on the shelf"
               (let ((*password-file* nil) (*unlock-token-file* shelf)) (equal (unlock-token-file) shelf)))

        ;; --- locked: the password read, the token minted beside it
        (%lock-test-write pw "secret-1")
        (let ((*password* nil) (*unlock-token* nil) (*password-file* pw) (*unlock-token-file* shelf))
          (check "a password file locks the lab" (load-password!))
          (check "the password is the file's first line" (equal *password* "secret-1"))
          (check "the token is minted beside the password file"
                 (and (probe-file tok) (stringp *unlock-token*) (plusp (length *unlock-token*))))
          (check "the token file holds the token" (equal (%lock-test-first-line tok) *unlock-token*))
          (check "the shelf is untouched while a password file is named" (null (probe-file shelf))))

        ;; --- locked again: the token read back, not minted anew
        (let ((before (%lock-test-first-line tok)))
          (let ((*password* nil) (*unlock-token* nil) (*password-file* pw) (*unlock-token-file* shelf))
            (load-password!)
            (check "a restart reads the token back rather than minting anew" (equal *unlock-token* before))))

        ;; --- the password file gone: open, and the stale token beside it goes
        (delete-file pw)
        (let ((*password* nil) (*unlock-token* "stale") (*password-file* pw) (*unlock-token-file* shelf))
          (check "no password file: the lab is open" (null (load-password!)))
          (check "... and the stale token beside it is gone" (null (probe-file tok)))
          (check "... and no token is held" (null *unlock-token*)))

        ;; --- opened by naming no password file (the public workshop's init): the shelf's token goes
        (%lock-test-write shelf "shelf-token")
        (let ((*password* nil) (*unlock-token* nil) (*password-file* nil) (*unlock-token-file* shelf))
          (check "no password file named: the lab is open" (null (load-password!)))
          (check "... and the shelf's token is removed" (null (probe-file shelf))))

        ;; --- open with nothing to remove: quiet
        (let ((*password* nil) (*unlock-token* nil) (*password-file* nil) (*unlock-token-file* shelf))
          (check "open with no token file anywhere is quiet" (null (load-password!))))

        ;; --- a password from the init, no file named: locked, the token on the shelf
        (let ((*password* "from-init") (*unlock-token* nil) (*password-file* nil) (*unlock-token-file* shelf))
          (check "a password from the init locks the lab" (load-password!))
          (check "... and mints the token on the shelf"
                 (and (probe-file shelf) (equal (%lock-test-first-line shelf) *unlock-token*))))

        ;; --- admitted? follows the lock
        (let ((*password* nil)) (check "an open lab admits anyone" (admitted? nil)))
        (let ((*password* "x") (*unlock-token* "t")) (check "a password set is the lab locked" (locked?)))))
    (let ((failures (remove t (reverse results) :key #'cdr)))
      (list :passed (count t results :key #'cdr) :failed (length failures) :failures failures))))


;;
;; The lock over a locked lab's page instances (guards.lisp lock-filter),
;; asked over HTTP: needs the lab and its sheet published at BASE.  The lab
;; is locked for the checks' length -- its password and token set, then put
;; back -- since the filter reads them on the server's own threads.
;;
;;   (prompt-lab::lock-door-checks :base "http://127.0.0.1:9080")
;;

(defun %lock-test-ask (method url &key cookie json)
  "Values: the body (a string) and the status."
  (multiple-value-bind (body status)
      (net.aserve.client:do-http-request url :method method :redirect nil
        :headers (and cookie (list (cons "Cookie" (format nil "~a=~a" *unlock-cookie* cookie))))
        :content (and json (encode json)) :content-type (and json "application/json"))
    (values (if (stringp body) body "") status)))

(defun %lock-test-sheets ()
  (loop for v being the hash-values of gwl::*instance-hash-table*
        for o = (first v) when (and (find-class 'lab-sheet nil) (typep o 'lab-sheet)) collect o))

(defun lock-door-checks (&key base)
  (let ((results nil)
        (password *password*)
        (token *unlock-token*)
        (lock-instances *lock-instances?*))
    (macrolet ((check (name form)
                 `(push (cons ,name (handler-case (and ,form t)
                                      (error (e) (format nil "error: ~a" e))))
                        results)))
      (unwind-protect
           (let* ((cookie "lockdoorcheck0123456789abcdef012")
                  (before (progn (setf *password* "lock-door-check" *unlock-token* cookie *lock-instances?* t)
                                 (%lock-test-sheets)))
                  (sheet (progn (%lock-test-ask :get (format nil "~a~a" base *url-prefix*) :cookie cookie)
                                (first (set-difference (%lock-test-sheets) before))))
                  (iid (and sheet (the-object sheet instance-id)))
                  (page (format nil "~a/sessions/~a/index.html" base iid))
                  (action (format nil "~a/gdlAction?iid=~a&fn=shade-desk" base iid)))
             (check "a locked lab's sheet opens to its unlock cookie" iid)
             (check "the instance's own page, without the cookie: the unlock form"
                    (let ((body (%lock-test-ask :get page)))
                      (and (search "type=\"password\"" body) (not (search "plIid" body)))))
             (check "... with it, the page" (search "plIid" (%lock-test-ask :get page :cookie cookie)))
             (check "gdlAction without the cookie: 403"
                    (eql 403 (nth-value 1 (%lock-test-ask :post action :json (h)))))
             (check "... with it, answered"
                    (member (nth-value 1 (%lock-test-ask :post action :json (h) :cookie cookie)) '(200 204)))
             (check "gdlAjax without the cookie: 403"
                    (eql 403 (nth-value 1 (%lock-test-ask :post (format nil "~a/gdlAjax" base) :json (h "iid" iid)))))
             (check "gdlStream without the cookie: the unlock form, no stream"
                    (search "type=\"password\"" (%lock-test-ask :get (format nil "~a/gdlStream?iid=~a" base iid))))
             (check "toll-pay without the cookie: 403"
                    (eql 403 (nth-value 1 (%lock-test-ask :post (format nil "~a~a/toll-pay?iid=~a" base *url-prefix* iid)))))
             (check "doors with keys of their own stay outside: cli, vm-idle"
                    (notany #'lock-covered-path-p
                            (list (format nil "~a/api/cli/deploy" *url-prefix*) (format nil "~a/api/cli/file" *url-prefix*)
                                  (format nil "~a/api/vm-idle" *url-prefix*))))
             ;; a locked lab that serves deployed apps (a deployment's VM):
             ;; its instances are every visitor's
             (setf *lock-instances?* nil)
             (check "locked, instances not locked (a deployment's): the instance's page without a cookie"
                    (let ((body (%lock-test-ask :get page)))
                      (and (search "plIid" body) (not (search "type=\"password\"" body)))))
             (check "... gdlAction without the cookie answered"
                    (member (nth-value 1 (%lock-test-ask :post action :json (h))) '(200 204)))
             (check "... gdlStream without the cookie: not the unlock form"
                    (not (search "type=\"password\""
                                 (handler-case
                                     (glisp:with-deadline (3)
                                       (%lock-test-ask :get (format nil "~a/gdlStream?iid=~a" base iid)))
                                   (serious-condition () "")))))
             (check "... toll-pay without the cookie: not refused by the lock"
                    (not (search "This lab is private"
                                 (%lock-test-ask :post (format nil "~a~a/toll-pay?iid=~a" base *url-prefix* iid)))))
             (setf *password* nil)
             (check "an open lab: the instance's page without a cookie, as before"
                    (search "plIid" (%lock-test-ask :get page))))
        (setf *password* password *unlock-token* token *lock-instances?* lock-instances)))
    (list :passed (count-if #'(lambda (r) (eq (cdr r) t)) results)
          :failed (count-if-not #'(lambda (r) (eq (cdr r) t)) results)
          :failures (remove-if #'(lambda (r) (eq (cdr r) t)) (reverse results)))))
