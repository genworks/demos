;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :prompt-lab)

;;
;; Monetize: a session's owner deploys what the session built -- its
;; model, or its web app (kinds.lisp) -- at an address of its own,
;; <prefix>/d/<name>, for others to use.  A deployment is a COPY: the
;; model file as it was when deployed and a record of the terms, kept
;; where the reaper never looks, compiled on demand into a package of
;; its own as a replay is (browse.lisp).  The session goes on changing,
;; or goes away; the deployment stays until its owner deploys again or
;; takes it down.
;;
;; The source is open (served beside the deployment) or closed, as the
;; session chose when it opened.  Where money is taken is the author's
;; to decide: a web app's tollbooths (kinds.lisp), a deployed model's
;; price for a download.  Of what users pay the house keeps its hosting
;; and license fee (house-fee-percents: the gate's rates, by the source
;; terms and the runtime's Lisp, parameters.lisp) and the
;; author is owed the rest.  The lab keeps the terms and the books
;; (book-revenue!, revenue-report, payables).  No money moves yet: a
;; toll is a test payment (*toll-provider*), and a priced download opens
;; to its owner alone until a gateway stands behind it
;; (*deployment-payments?*).
;;
;; Every deployment and every line of the books names the engine and the
;; Lisp it ran on, so that what hosted applications earn can be reported
;; by runtime.
;;
;; The records, the tolls' declaration, the provider's seam and the books
;; are Monocle's (the monocle system); the lab is one house of it
;; (lab-house, parameters.lisp).  What is here is the lab's own: what it
;; deploys (a session's model file), how that runs (compiled into this
;; image), closed sessions, and the doors.
;;


;;
;; The record.
;;

(defun deployment-directory (name) (monocle:deployment-directory (lab-house) name))

(defun image-deployment-name ()
  "The name of the deployment this Lisp was saved with (*image-deployment*), or nil."
  (getf *image-deployment* :name))

(defun record-systems (record)
  "The house systems RECORD says its file stands on, a list of strings."
  (let ((systems (and record (gethash "systems" record))))
    (remove-if-not #'stringp (coerce (if (stringp systems) nil systems) 'list))))

(defun systems-refusal (systems)
  "Why a deployment may not name SYSTEMS as what its file stands on, or
nil: each must be a string and one of *house-systems*."
  (let ((systems (cond ((stringp systems) (list nil))
                       ((or (listp systems) (vectorp systems)) (coerce systems 'list))
                       (t (list nil)))))
    (cond ((member-if-not #'stringp systems)
           "A deployment names the systems it stands on as a list of names.")
          (t (let ((unknown (find-if-not #'(lambda (system) (member system *house-systems* :test #'string=))
                                         systems)))
               (and unknown
                    (format nil "This lab keeps no system named ~a for a deployment to stand on." unknown)))))))

(defun deployment-record (name)
  "The record of deployment NAME on this engine, a hash table, or nil.  In
a session that deploys through the private front (*deploy-front*), the
front's record of this author's deployment NAME."
  (cond ((image-deployment-name)
         ;; a saved image knows the one deployment it was built with
         (and (equal name (image-deployment-name))
              (monocle:deployment-record (lab-house) name)))
        (*deploy-front*
         (find name (front-deployments) :key #'(lambda (record) (gethash "name" record)) :test #'equal))
        (t (monocle:deployment-record (lab-house) name))))

(defun deployment-records ()
  "Every deployment of this engine, the newest first; through the private
front, this author's; in a saved image, its one."
  (cond ((image-deployment-name)
         (let ((record (deployment-record (image-deployment-name))))
           (and record (list record))))
        (*deploy-front* (front-deployments))
        (t (monocle:deployment-records (lab-house)))))

;;
;; A private session at the monetizing rung deploys through the private
;; front (private.lisp, *deploy-front*): its own disk keeps no deployment.
;; The front checks the author's standing at the gate, keeps the deployment
;; in the private deployed root, which the hangar flies, and keeps that
;; root's books.  The session's id and token are its credentials there.
;;

(defun front-post (door object)
  "POST OBJECT (a hash table) as JSON to the private front's session door
DOOR, with this session's id and token.  Values: the parsed answer (a hash
table, or nil) and the status."
  (setf (gethash "id" object) (getf *deploy-front* :id)
        (gethash "token" object) (getf *deploy-front* :token))
  (multiple-value-bind (status text)
      (post-json (format nil "~a/~a" (string-right-trim "/" (getf *deploy-front* :url)) door)
                 (encode object) :seconds *gate-seconds*)
    (let ((json (ignore-errors (yason:parse text))))
      (values (and (hash-table-p json) json) status))))

(defvar *front-deployments* nil
  "(universal-time . records): the private front's last word on this
author's deployments.")

(defun front-deployments (&key fresh?)
  "The deployments the private front keeps for this session's author, the
newest first (hash tables, each with its \"url\").  Asked again when the
last answer is five seconds old, or FRESH?; the last answer stands while
the front does not answer."
  (let ((kept *front-deployments*))
    (if (and kept (not fresh?) (< (- (get-universal-time) (car kept)) 5))
        (cdr kept)
        (multiple-value-bind (answer status) (ignore-errors (front-post "deployments" (h)))
          (if (and (eql status 200) answer)
              (let ((records (coerce (or (gethash "deployments" answer) #()) 'list)))
                (setq *front-deployments* (cons (get-universal-time) records))
                records)
              (cdr kept))))))

(defun deploy-through-front! (session &key name title blurb payee closed? pot-percent balance? free? accepted keep-files?)
  "Hand what SESSION built to the private front as deployment NAME.  The
front writes the terms itself; this sends the author's choices, the model
file and ACCEPTED, the texts the author ticked (terms-state), which the
front logs.  KEEP-FILES? asks the front to keep the deployment's files as
they are (keep_files) instead of the session's.  BALANCE? is no longer
read: every charging deployment's tolls are paid from a balance.  Values:
the record the front kept, or nil and the reason."
  (declare (ignore balance?))
  (multiple-value-bind (answer status)
      (ignore-errors
       (front-post "deploy" (apply #'h "name" name "title" (or title "") "blurb" (or blurb "") "payee" payee
                               "closed" (if closed? t 'yason:false)
                               "pot_percent" (if (realp pot-percent) pot-percent 0)
                               ;; tolls paid from a prepaid balance, always (balance-offered?)
                               "balance" t
                               ;; open and charging nothing (the front still wants it open)
                               "free" (if free? t 'yason:false)
                               "kind" (kind-name (session-kind session))
                               "session" (session-id session)
                               "owner" (session-owner session)
                               "accepted_terms" (or accepted (vector))
                               "model" (model-body session)
                               ;; the session's uploaded files, which an app reads
                               ;; (own-file) -- or none sent, the front keeping its own
                               (if keep-files?
                                   (list "keep_files" t)
                                   (list "files" (deploy-files-payload session))))))
    (cond ((and (eql status 200) answer (hash-table-p (gethash "deployment" answer)))
           (front-deployments :fresh? t)
           (gethash "deployment" answer))
          ((and answer (stringp (gethash "error" answer))) (values nil (gethash "error" answer)))
          (t (values nil "The private front did not answer; try again in a moment.")))))

(defun session-deployment (session)
  "The deployment made from SESSION, its record, or nil."
  (find (session-id session) (deployment-records)
        :key #'(lambda (record) (gethash "session" record)) :test #'equal))

(defun deployment-path (name)
  "Deployment NAME's address on the lab's own host, a path: <prefix>/d/<name>.
Every link from one of its pages to another of its doors uses this
form, which answers on whatever host the page is served from."
  (format nil "~a/d/~a" *url-prefix* name))

(defun deployment-url (name)
  "Where deployment NAME is reached from outside.  Under a per-deployment
origin (app-origin-pattern?) a web APP has a host of its own,
https://<name>.gen.works/ -- the proxy's root rule sends that host's
root on to deployment-path; a model, and every deployment where apps
share one apps host or the lab's own address, is at deployment-path."
  (let ((record (deployment-record name)))
    (cond ((and *deploy-front* record (stringp (gethash "url" record))) (gethash "url" record))
          ((and (app-origin-pattern?) record (equal (gethash "kind" record) "app"))
           (format nil "~a/" (app-origin-base name)))
          (t (deployment-path name)))))

(defun deployment-door-url (name door)
  "The address of DOOR -- toll-pay, toll-return, app-file, host-topup or
host-return -- for deployment NAME: under the deployment's own address,
<prefix>/d/<name>/<door>, where deployed-door answers it (below).  The
booth, the file links, the paused page and the way back from Stripe all
use this form when an instance serves a deployment, so that ONE rule at
the proxy for <prefix>/d/<name> carries the whole application to
wherever it runs -- a machine of its own (basilisk/firecracker, the
hangar) as well as this image.  The same doors answer at <prefix>/<door>
for the lab's own pages (a deployed model's viewer)."
  (format nil "~a/~a" (deployment-path name) door))

(defun door-url (name door)
  "deployment-door-url when NAME names a deployment, else the lab's own
<prefix>/<door>."
  (if (stringp name) (deployment-door-url name door) (format nil "~a/~a" *url-prefix* door)))

(defparameter *deployment-doors*
  '(("toll-pay" . toll-pay-door) ("toll-return" . toll-return-door) ("app-file" . app-file-door)
    ("host-topup" . host-topup-door) ("host-settle" . host-settle-door) ("host-return" . host-return-door))
  "Alist, the side doors a deployment's own address carries (deployment-door-url)
and the functions that answer them.")

;;
;; The apps' hosts carry what apps use.  Under the lab's prefix an app's
;; page reaches its deployment's address and side doors (<prefix>/d/<name>/),
;; a session's preview and the files it shows (<prefix>/app, <prefix>/app-files,
;; the side doors at the prefix), a deployed model's viewer and downloads
;; (deployed=), and the static trees; the rest of the prefix -- the sheet,
;; its listings, the lab's doors -- is the lab's own and answers on the
;; lab's hosts.  A filter on the web server, as the lock's is (guards.lisp),
;; sends a request for anything else under the prefix on an app's host to
;; a door that answers 404.
;;

(defparameter *house-host-labels* '("lab" "www" "api" "mail" "admin")
  "List of strings. Under a per-deployment *app-origin*, the first labels of
the hosts under the apps' domain that are the house's own, never an app's.
Each is also one of *reserved-deployment-names*, so no deployment takes
its host.  The reserved names that are NOT here -- the preview's label and
the apps host -- are hosts where pages that visitors' prompts wrote run,
and count as apps' hosts.")

(defun app-host? (host)
  "True when HOST (one host's name, plain-host-name) is an app's: under a
per-deployment *app-origin*, every host that fits its pattern, whatever
stands where the name does, but the house's own (*house-host-labels*);
under a single one, that host."
  (and (stringp host) (plusp (length host))
       (let* ((pattern (app-origin-host "{name}"))
              (at (and pattern (app-origin-pattern?) (search "{name}" pattern))))
         (if at
             (let* ((head (subseq pattern 0 at))
                    (tail (subseq pattern (+ at 6)))
                    (end (- (length host) (length tail))))
               (and (> end (length head))
                    (string= head host :end2 (length head))
                    (string= tail host :start2 end)
                    (not (member (subseq host (length head) end) *house-host-labels* :test #'string-equal))))
             (equal host pattern)))))

(defun apps-use? (rest deployed?)
  "True when REST, a request's path after the lab's prefix, is one an app's
page uses.  DEPLOYED? says the request names a deployment (deployed=), as
a deployed model's viewer and downloads do."
  (flet ((starts (s) (and (>= (length rest) (length s)) (string= s rest :end2 (length s)))))
    (and (or (starts "/d/")
             (starts "/static/") (starts "/app-static/") (starts "/sluice-static/")
             (member rest '("/app" "/app-files") :test #'string=)
             (and (> (length rest) 1) (char= (char rest 0) #\/)
                  (assoc (subseq rest 1) *deployment-doors* :test #'string=))
             (and deployed? (member rest '("/viewer" "/api/download") :test #'string=)))
         t)))

(defun request-names-deployment? (req)
  "True when REQ's address carries deployed=<name>.  Read from the address
itself: the filter runs ahead of every door and leaves the request's body
for the door to read.  A query that cannot be read names no deployment:
one with an escape cut short is not handed to the reader at all (it does
not come back from some of those), and whatever else the reader signals
is taken the same way."
  (let* ((query (net.uri:uri-query (net.aserve:request-uri req)))
         (value (and (stringp query) (well-escaped? query)
                     (cdr (assoc "deployed"
                                 (handler-case (net.aserve:form-urlencoded-to-query query)
                                   (serious-condition () nil))
                                 :test #'string-equal)))))
    (and (stringp value) (plusp (length value)))))

(defun well-escaped? (text)
  "True when every % in TEXT is followed by two hexadecimal digits."
  (loop for at = (position #\% text) then (position #\% text :start (+ at 3))
        while at
        always (and (< (+ at 2) (length text))
                    (digit-char-p (char text (+ at 1)) 16)
                    (digit-char-p (char text (+ at 2)) 16))))

(defun lab-address? (path)
  "The rest of PATH, a request's decoded path, after the lab's prefix when
PATH is the prefix or under it; else nil."
  (let ((end (length *url-prefix*)))
    (and (stringp path) (plusp end)
         (>= (length path) end)
         (string= *url-prefix* path :end2 end)
         (or (= (length path) end) (char= (char path end) #\/))
         (subseq path end))))

;;
;; The lab's pages live outside the prefix too: a page the lab makes is
;; served at /sessions/<instance>/, an address the web server answers on
;; every host.  An app's page and a deployed model's viewer live there as
;; well, so the address cannot be closed: the filter looks at whose page
;; the instance is.  (The calls a page makes after it has loaded name
;; their instance in the request's body, which the filter does not read.)
;;

(defun lab-own-page? (object)
  "True for a page that is the lab's own and no app's: the sheet, its
listing, and the viewer unless it shows a deployed model and nothing
else (a viewer that names a session or a replay shows that)."
  (flet ((a (type) (and (find-class type nil) (typep object type)))
         (named? (value) (and (stringp value) (plusp (length value)))))
    (and (or (a 'lab-sheet) (a 'lab-listing)
             (and (a 'viewer)
                  (not (and (named? (the-object object deployed-name))
                            (not (named? (the-object object session-id)))
                            (not (named? (the-object object replay-id)))))))
         t)))

(defun instance-address? (path)
  "The instance PATH, a request's decoded path, names when it is a page
instance's address, /sessions/<instance>/...; else nil."
  (and (stringp path) (> (length path) 10) (string= "/sessions/" path :end2 10)
       (let ((id (subseq path 10 (position #\/ path :start 10))))
         (and (<= 1 (length id) 128) id))))

(defun app-host-filter (req)
  "The web server's filter.  On an app's host, a request under the lab's
prefix for a path apps do not use, and a request for a page instance that
is the lab's own, go to lab-elsewhere-door.  So does one the filter fails
to judge: it lets nothing through that it could not read."
  (when (app-origin-for nil)
    (let* ((path (ignore-errors (net.aserve::request-decoded-uri-path req)))
           (rest (lab-address? path))
           (instance (and (not rest) (instance-address? path))))
      (when (and (or rest instance)
                 (handler-case
                     (and (app-host? (request-host req))
                          (if rest
                              (not (apps-use? rest (request-names-deployment? req)))
                              ;; the table's keys are keywords: a name that is none
                              ;; yet is no instance's, and is not made one here
                              (let* ((key (find-symbol instance :keyword))
                                     (page (and key (first (gethash key gwl::*instance-hash-table*)))))
                                (and page (lab-own-page? page)))))
                   ;; running out of room is no error, and is as much a
                   ;; failure to judge
                   (serious-condition () t)))
        (setf (net.aserve::request-decoded-uri-path req) "/lab-elsewhere"))))
  nil)

(defun lab-elsewhere-door (req ent)
  "What an app's host answers for the lab's own addresses: nothing is there."
  (respond-deployment req ent "Not found." :response net.aserve:*response-not-found*))

(defun publish-app-host-filter! ()
  "Put app-host-filter on every server, and the door it sends requests to."
  (gwl:with-all-servers (server)
    (net.aserve:publish :path "/lab-elsewhere" :server server :function #'lab-elsewhere-door)
    (pushnew 'app-host-filter (net.aserve:wserver-filters server))))

(defun deployment-priced? (record) (monocle:record-priced? record))

(defun deployment-state (record &key owner?)
  "RECORD as the doors answer it: the terms everyone may read, and for its
owner what is owed."
  (let ((name (gethash "name" record)))
    (h "name" name
       "url" (deployment-url name)
       "title" (gethash "title" record)
       "blurb" (gethash "blurb" record)
       "kind" (gethash "kind" record)
       "engine" (gethash "engine" record)
       "closed" (if (truthy? (gethash "closed" record)) t 'yason:false)
       "source_url" (unless (truthy? (gethash "closed" record))
                      (format nil "~a/source" (deployment-path name)))
       ;; the most any of its files costs, in the lab's unit, named for it
       (monocle:amount-field (lab-house) "price") (or (monocle:record-price record) 0)
       "fee_percent" (gethash "fee_percent" record)
       ;; what its author adds for the community pot, on top of the fee
       "pot_percent" (or (gethash "pot_percent" record) 0)
       ;; whether its users pay its tolls from a prepaid balance (the purse): every charging one
       "balance" (if (balance-offered? record) t 'yason:false)
       ;; a priced deployment opens to others once the gate takes payment
       "open" (if (or (not (deployment-priced? record)) *deployment-payments?*) t 'yason:false)
       "deployed" (gethash "deployed" record)
       "payee" (and owner? (gethash "payee" record)))))

(defvar *deploy-lock* (bt:make-lock "prompt-lab deployments"))

;;
;; Closed source is a session's choice, made as it opens and before its
;; first prompt: the session is then closed to watchers and kept out of
;; the listings, as a private one is, and what it deploys does not serve
;; its source.  How long it stays closed, and how its author decides, is
;; closed.lisp's: thirty days from when it opened, then public under the
;; GNU Affero General Public License unless hosted, declared or deleted.
;;

(defvar *closed-sessions* (make-hash-table :test #'equal)
  "Session id -> true, for the sessions opened closed-source.")

(defun session-closed? (session)
  (and (bt:with-lock-held (*kinds-lock*) (gethash (session-id session) *closed-sessions*))
       (session-private? session)))

(defun close-session-source! (session)
  "Mark SESSION, just opened, as closed-source: out of sight until it is
deployed or reverts.  In a private lab the front is told now, before the
session has deployed anything: the front takes a closed deployment only
from a session it was told of this way (private.lisp)."
  (bt:with-lock-held (*kinds-lock*) (setf (gethash (session-id session) *closed-sessions*) t))
  (setf (session-private? session) t)
  (when *deploy-front*
    (unless (eql 200 (nth-value 1 (ignore-errors (front-post "closed-session" (h "session" (session-id session))))))
      (log-event session :note "The private front could not be told that this session is closed source, so a deployment from it would be refused; open a new closed session to deploy closed.")))
  session)

(defun terms-change-refusal (name existing closed?)
  "Why a deploy as NAME under the source terms CLOSED? may not replace
EXISTING, NAME's record (or nil when there is none), or nil when it may.  A
deployment keeps the source terms it was made with: a redeploy, from any
session, under the other terms is refused."
  (when existing
    (let ((was (and (truthy? (gethash "closed" existing)) t)))
      (unless (eq was (and closed? t))
        (format nil "~a is deployed as ~:[open~;closed~] source, and this deploy is ~:[open~;closed~] source: a deployment keeps the source terms it was made with, so it cannot be deployed again under the other terms."
                name was closed?)))))

(defun closed-deployment? (id)
  "Whether session ID has completed the Monetize flow: a closed deployment
made from it stands."
  (find-if #'(lambda (record) (and (equal (gethash "session" record) id)
                                   (truthy? (gethash "closed" record))))
           (deployment-records)))

;;
;; The monetization story.  Nothing is deployed until what was built says
;; what it charges for: its TOLLS, which the visitor asks the agent for
;; in plain words and the agent writes into the source -- on a web app,
;; with the booths placed on its page (kinds.lisp); on a model, with
;; FILE-TOLLS saying which of its downloads cost what.  The tolls are
;; where a payment gateway plugs in (charge-toll!).
;;

(defvar *built-tolls* (make-hash-table :test #'equal)
  "Package name -> (stamp tolls file-tolls): what the object built there
declares, as of the compile the stamp dates.")

(defun built-tolls (session)
  "The tolls of what SESSION built -- its APP's, or its MODEL's -- and, a
second value, its file-tolls (a plist, download format to toll key).  Nil
when it declares none or does not build.  Read once per compile."
  (let* ((key (session-package-name session))
         (stamp (ignore-errors (file-write-date (make-pathname :type "fasl"
                                                               :defaults (session-model-file session)))))
         (kept (bt:with-lock-held (*kinds-lock*) (gethash key *built-tolls*))))
    (unless (and kept stamp (eql (first kept) stamp))
      (let* ((object (handler-case
                         (with-time-limit (*eval-seconds* "build")
                           (let ((symbol (built-symbol session)))
                             (and symbol (find-class symbol nil) (make-object symbol))))
                       ;; a stack overflow too: ignore-errors lets it through (agent.lisp)
                       (serious-condition () nil)))
             (tolls (and object (ignore-errors (remove-if-not #'valid-toll? (the-object object tolls)))))
             (file-tolls (and object tolls (ignore-errors (the-object object file-tolls)))))
        (setq kept (list stamp tolls (and (listp file-tolls) file-tolls)))
        (bt:with-lock-held (*kinds-lock*) (setf (gethash key *built-tolls*) kept))))
    (values (second kept) (third kept))))

(defun forget-built-tolls! (session)
  "The model file is being compiled again: what was read of the old one
goes.  (The stamp alone would not do: a file's date is in whole seconds,
and two compiles can share one.)"
  (bt:with-lock-held (*kinds-lock*) (remhash (session-package-name session) *built-tolls*)))

(defun monetizable? (session)
  "Whether what SESSION built has a monetization story: at least one toll
with a price, and for a model a download that toll stands on."
  (multiple-value-bind (tolls file-tolls) (ignore-errors (built-tolls session))
    (and (some #'(lambda (toll) (plusp (monocle:toll-price toll))) tolls)
         (or (eq (session-kind session) :app) (file-prices tolls file-tolls))
         t)))

(defun stl-priced-format (format named?)
  "The format whose price or toll FORMAT (a string) is sold at: FORMAT
itself when NAMED? (a function of a format's name: whether the deployment
prices it) says so, else \"stl\" for an OpenUSD format, which carries the
same mesh (*usd-formats*, export.lisp), else FORMAT.  So a deployment that
charges for STL does not give the same geometry away as .usda or .usdz, and
one whose STL is free gives those free too."
  (if (and (usd-format? format) (not (funcall named? format)))
      "stl"
      format))

(defun deployment-file-price (record format)
  "What deployed model RECORD asks for a download in FORMAT, in the lab's unit;
nil when that one is free.  An OpenUSD format the record's prices do not name
costs what its STL costs (stl-priced-format)."
  (monocle:record-file-price record
                             (stl-priced-format format #'(lambda (name) (monocle:record-file-price record name)))))

(defun file-toll-key (file-tolls kind)
  "The toll key FILE-TOLLS (a web app's plist, format keyword to toll key)
puts on download format KIND (a string), or nil when that one is free.  An
OpenUSD format it does not name stands behind STL's toll (stl-priced-format)."
  (flet ((named (name)
           (loop for (format toll) on file-tolls by #'cddr
                 when (and toll (string-equal format name)) return toll)))
    (named (stl-priced-format kind #'named))))

(defun deploy-session! (session &key name title blurb payee pot-percent balance? accepted (files :auto) systems)
  "Deploy what SESSION built as NAME.  Values: the record, or nil and the
reason.  It must have a monetization story (monetizable?).  Its source is
closed when the session was opened closed-source, else open, and a
deployment already standing as NAME keeps its own terms: a deploy under
the other terms is refused (terms-change-refusal).  POT-PERCENT
is the author's slider: points of every payment, on top of the fee, for
the lab's community pot.  BALANCE? is no longer read: the users of every
deployment that charges pay its tolls from a prepaid balance per visitor
(the purse), and a deployment with a toll above the largest pack sold is
refused (pack-refusal).  With the :stripe provider PAYEE must have a
Stripe account of its own, onboarded through the gate (author-account):
its id is kept in the record as connect_account.  Deploying again from
the same session under the same name replaces the copy and the terms.
Where the lab asks its texts to be accepted at a deployment (guards.lisp,
THE CLICKWRAP), every deployment waits for ACCEPTED; the caller logs it,
and a private session's front is sent the texts accepted, to log.
FILES says what becomes of the deployment's files (the session's uploads,
which the app reads): :session, exactly the session's files, none
included; :keep, the deployment's files as they are; :auto (the sheet's
Deploy), the session's files when it has any, else :keep -- a deploy that
names no files keeps what the deployment has.  SYSTEMS, a list of names,
are the house's own systems the file stands on (*house-systems*): kept in
the record as \"systems\" for whatever builds the deployment elsewhere, and
refused where the lab keeps no such system (systems-refusal)."
  (bt:with-lock-held (*deploy-lock*)
    (let* (;; the platform fee, read once from the gate's rates and pinned for
           ;; the whole deployment (parameters.lisp); a private lab's front
           ;; prices it there
           (*pinned-fee-percents* (and (not *deploy-front*) (house-fee-percents)))
           (closed? (session-closed? session))
           (name (and (stringp name) (string-downcase (string-trim " " name))))
           (existing (and (deployment-name? name) (deployment-record name)))
           (mine (session-deployment session))
           (app? (eq (session-kind session) :app))
           ;; a deployed MODEL's prices, by download; a web app keeps
           ;; tollbooths of its own on its page (kinds.lisp)
           (prices (unless app?
                     (multiple-value-bind (tolls file-tolls) (built-tolls session)
                       (file-prices tolls file-tolls))))
           (payee (clip-line payee 200))
           (symbol (ignore-errors (built-symbol session)))
           ;; FREE: open source that charges nothing, hosted at the house's
           ;; discretion within the hosting allowance (the user's rulings 44
           ;; and 50, 2026-11-12); a closed deployment always charges
           (free? (and (not closed?) (not (ignore-errors (monetizable? session)))))
           (keep-files? (case files
                          (:keep t)
                          (:session nil)
                          (t (null (session-files session)))))
           (account nil) (account-problem nil))
      ;; the author's account, where the gate takes the money
      (when (and (not free?) (eq *toll-provider* :stripe) (find #\@ payee))
        (multiple-value-bind (id url ready? why) (author-account payee)
          (declare (ignore url))
          (setq account (and ready? id)
                account-problem why)))
      (cond
        ((not *deployments?*) (values nil "This lab deploys nothing."))
        ;; never priced from a default: without the gate's rates, no deploy
        ((and (not *deploy-front*) (null *pinned-fee-percents*))
         (values nil "The platform fee could not be read just now, so nothing was deployed; try again in a moment."))
        ;; the clickwrap: the texts accepted at every deployment
        ((and (not accepted) (terms-required? :deploy))
         (values nil (terms-refusal :deploy)))
        ((not (and symbol (find-class symbol nil)))
         (values nil (format nil "There is nothing to deploy yet: build a ~:[model~;web app~] first." app?)))
        ;; every toll is paid from a balance bought in packs: none sold, or
        ;; a toll above the largest, and it could never be paid
        ((and (not free?) (pack-refusal session))
         (values nil (pack-refusal session)))
        ;; the house's systems a file stands on: only the ones this lab keeps,
        ;; and only where the lab writes the record itself
        ((and systems *deploy-front*)
         (values nil "A deployment from a private lab stands on its one file."))
        ((and systems (systems-refusal systems))
         (values nil (systems-refusal systems)))
        ((and closed? (not (monetizable? session)))
         (values nil (if app?
                         "A closed-source app hosted here charges its users, and this one charges for nothing yet.  Tell the agent what should cost money -- 'charge $3 for each STEP download', 'a day pass for $5 unlocks the results' -- and deploy when it has written the tollbooths."
                         "A closed-source model hosted here charges its users, and this one charges for nothing yet.  Tell the agent what should cost money -- 'charge $3 for each STEP download' -- and deploy when it has written that in.")))
        ((and *deploy-front* (not app?))
         (values nil "From a private lab, web apps deploy for now: ask the agent for a web app around the model."))
        ((not (deployment-name? name))
         (values nil "Give it a name for its address: 3 to 40 lower-case letters, digits and hyphens, a letter first."))
        ;; a name that is a host of its own under a per-deployment origin
        ;; must not be one the house uses (the preview's, www)
        ((or (member name *reserved-deployment-names* :test #'string=)
             ;; a private session's host is pl-<id> under the same domain (private.lisp)
             (and (>= (length name) 3) (string= "pl-" name :end2 3)))
         (values nil (format nil "The name ~a is reserved; choose another." name)))
        ;; a name is the session's that took it -- except through the
        ;; private front, which answers only this author's deployments
        ;; (deployment-record) and checks the author itself: there any
        ;; session of the author's, a Continue or a fresh one, replaces it
        ((and existing (not *deploy-front*) (not (equal (gethash "owner" existing) (session-owner session))))
         (values nil (format nil "The name ~a is taken; choose another." name)))
        ((and mine (not (equal (gethash "name" mine) name)))
         (values nil (format nil "This session is deployed as ~a: deploy under that name again, or take it down first."
                             (gethash "name" mine))))
        ;; the source terms stay what the deployment was made with
        ((terms-change-refusal name existing closed?)
         (values nil (terms-change-refusal name existing closed?)))
        ((and (null existing) (>= (length (deployment-records)) *max-deployments*))
         (values nil "This lab holds all the deployments it takes."))
        ((and (not free?) (not (and (find #\@ payee) (> (length payee) 5))))
         (values nil "Say where your share is to be paid: an email address we can reach you at."))
        ((and (not free?) (eq *toll-provider* :stripe) (null account))
         (values nil (or account-problem "Set up payouts with Stripe first: the button beside your email.")))
        (*deploy-front*
         (multiple-value-bind (saved reason)
             (deploy-through-front! session :name name :title title :blurb blurb :payee payee
                                            :closed? closed? :pot-percent pot-percent :balance? balance?
                                            :free? free? :keep-files? keep-files?
                                            :accepted (and accepted (terms-state :deploy)))
           (if (null saved)
               (values nil reason)
               (progn
                 (if free?
                     (log-event session :note "Deployed as ~a: ~a, open source, charging nothing: hosted free, at the house's discretion, within the monthly hosting allowance."
                                name (gethash "url" saved))
                     (log-event session :note "Deployed as ~a: ~a, ~:[open~;closed~] source; of what its users pay, ~a% is the platform fee; paid by card through Stripe to your account."
                                name (gethash "url" saved) closed? (gethash "fee_percent" saved)))
                 (funnel-count! "deploys")
                 saved))))
        (t
         (let* ((directory (deployment-directory name))
                ;; the terms as they stand today, what it runs on (revenue
                ;; is reported by runtime), a model's downloads that cost;
                ;; and the lab's own: the session it came from, its kind,
                ;; and the author's account at the gate
                (record (monocle:make-record (lab-house)
                                             :name name :title title :blurb blurb
                                             :owner (session-owner session) :payee payee
                                             :closed? closed? :file-prices prices :existing existing
                                             :pot-percent (and (realp pot-percent) pot-percent)
                                             :fields (append (list "session" (session-id session)
                                                                   "kind" (kind-name (session-kind session)))
                                                             (when account (list "connect_account" account))
                                                             ;; open and charging nothing: hosted free
                                                             (when free? (list "free" t))
                                                             ;; the house's systems its file stands on
                                                             (when systems (list "systems" (coerce systems 'list)))
                                                             ;; its tolls are paid from a prepaid balance, always
                                                             ;; (balance-offered?); kept in the record for a
                                                             ;; runtime that still reads the old switch
                                                             (list "balance" t)))))
           (ensure-directories-exist directory)
           (write-text-file (model-body session) (merge-pathnames "model.lisp" directory))
           ;; and a copy of the session's uploaded files, which an app reads
           ;; (own-file), unless the deployment keeps the ones it has
           (unless keep-files?
             (copy-files-into! (session-files session) (merge-pathnames "files/" directory)))
           (monocle:save-record! (lab-house) record)
           (register-deployment! name)
           (drop-deployed! name)
           (let ((saved (deployment-record name)))
             (if free?
                 (log-event session :note "Deployed as ~a: ~a, open source, charging nothing: hosted free, at the house's discretion, within the monthly hosting allowance."
                            name (deployment-url name))
                 (log-event session :note "Deployed as ~a: ~a, ~:[open~;closed~] source; of what its users pay, ~a% is the platform fee~@[ and ~a% goes to the community pot~]~:[~;; paid by card through Stripe to your account~]."
                            name (deployment-url name) closed? (house-fee-percent closed?)
                            (let ((pot (gethash "pot_percent" saved))) (and (realp pot) (plusp pot) pot))
                            account))
             (funnel-count! "deploys")
             saved)))))))

(defun withdraw-free-deployment! (name)
  "The house withdraws free hosting from deployment NAME: an open
deployment that charges nothing is taken down (the user's ruling 50, the
house's discretion).  The books keep whatever it booked.  Values: true, or
nil and the reason."
  (bt:with-lock-held (*deploy-lock*)
    (let ((record (and (deployment-name? name) (deployment-record name))))
      (cond ((null record) (values nil "There is no such deployment."))
            ((not (truthy? (gethash "free" record)))
             (values nil "That deployment is not hosted free; it charges its users."))
            (t (drop-deployed! name)
               (monocle:delete-deployment! (lab-house) name)
               (deregister-deployment! name)
               t)))))

(defun house-withdraw-door (req ent)
  "POST <prefix>/api/house/withdraw?name=<deployment>, a house door (guards.lisp
THE HOUSE'S DOORS): free hosting withdrawn, the deployment taken down."
  (let ((name (query-value req "name"))
        (refusal (house-door-refusal req)))
    (cond (refusal (refuse req ent (first refusal) "~a" (second refusal)))
          (t (multiple-value-bind (ok? reason) (withdraw-free-deployment! name)
               (if ok?
                   (respond-json req ent (h "withdrawn" name))
                   (refuse req ent "~a" reason)))))))

(defun undeploy! (name owner-key)
  "Take deployment NAME down for the holder of OWNER-KEY.  Values: true, or
nil and the reason.  The books keep what it earned."
  (bt:with-lock-held (*deploy-lock*)
    (let ((record (deployment-record name)))
      (cond ((null record) (values nil "There is no such deployment."))
            ((not (and (stringp owner-key) (equal (gethash "owner" record) owner-key)))
             (values nil "Only its owner may take a deployment down."))
            (*deploy-front*
             (multiple-value-bind (answer status) (ignore-errors (front-post "undeploy" (h "name" name)))
               (front-deployments :fresh? t)
               (if (eql status 200)
                   t
                   (values nil (or (and answer (gethash "error" answer))
                                   "The private front did not answer; try again in a moment.")))))
            (t (drop-deployed! name)
               (monocle:delete-deployment! (lab-house) name)
               (deregister-deployment! name)
               t)))))


;;
;; A deployment running: its model file compiled into a package of its
;; own, as a replay's is.  Never in *sessions*, never archived or metered.
;;

(defvar *deployed* (make-hash-table :test #'equal)
  "Deployment name -> the session struct its copy is compiled in.")

(defvar *deployed-lock* (bt:make-lock "prompt-lab deployed"))

(defvar *deployed-build-lock* (bt:make-lock "prompt-lab deployed builds"))

(defun drop-deployed! (name)
  (let ((deployed (bt:with-lock-held (*deployed-lock*)
                    (prog1 (gethash name *deployed*) (remhash name *deployed*)))))
    (when deployed
      ;; its background runs asked to end, and given a short grace (BACKGROUND WORK)
      (stop-background-runs! deployed)
      (forget-session-kind! deployed)
      (let ((package (find-package (session-package-name deployed))))
        (when package (ignore-errors (delete-package package))))
      (ignore-errors (uiop:delete-directory-tree (pathname (session-directory deployed))
                                                 :validate t :if-does-not-exist :ignore)))))

(defun ensure-deployed (name)
  "Deployment NAME ready to run: built when it is not, nil when there is
none or its file no longer compiles."
  (or (bt:with-lock-held (*deployed-lock*) (gethash name *deployed*))
      (bt:with-lock-held (*deployed-build-lock*)
        (or (bt:with-lock-held (*deployed-lock*) (gethash name *deployed*))
            (let* (;; a saved image compiles nothing: it serves what it was built with
                   (record (and *deployments?* (not (image-deployment-name)) (deployment-record name)))
                   (file (and record (merge-pathnames "model.lisp" (deployment-directory name))))
                   (source (and file (probe-file file)
                                (uiop:read-file-string file :external-format :utf-8))))
              (when (and record (plusp (length source)))
                (let* ((keyword (intern (string-upcase (format nil "pl-deployed-~a" name)) :keyword))
                       (package (progn (let ((old (find-package keyword))) (when old (delete-package old)))
                                       (eval `(gdl:define-package ,keyword))
                                       (find-package keyword)))
                       (deployed (make-session-internal
                                  :id name :package-name (package-name package) :replay? t
                                  :owner (gethash "owner" record)
                                  :directory (merge-pathnames (format nil "deployed-~a/" name) *replay-root*))))
                  (ensure-directories-exist (session-directory deployed))
                  (set-session-kind! deployed (if (equal (gethash "kind" record) "app") :app :model))
                  (multiple-value-bind (blocks error?) (write-model deployed source)
                    (declare (ignore blocks))
                    (unless error?
                      (bt:with-lock-held (*deployed-lock*)
                        (setf (gethash name *deployed*) deployed))
                      ;; the compile is the author's compute (meter-deployment!, below):
                      ;; a refusal marks the stop, which the first run then honours
                      (meter-deployment! name :compile (model-volume deployed))
                      deployed)))))))))

;;
;; A deployed MODEL's priced download is a toll keyed by its format
;; ("step"), paid on Stripe's page from the viewer's tile and answered by
;; a GRANT: an id the lab mints when the gate says the payment settled,
;; good for one download of that format of that deployment, kept in
;; *grants* and in <deployed-root>/grants.json (a restart keeps it),
;; handed to the visitor as grant=<id> on the viewer's address and in a
;; cookie, and spent by the download door when the file is served.  The
;; same doors as a web app's booth, told apart by deployed=<name>.
;;

(defvar *grants* nil
  "Hash table, grant id -> plist (:deployment :format :uses :made :payment);
read from the grants file on first use.")

(defvar *grants-lock* (bt:make-lock "prompt-lab grants"))

(defun grants-file () (merge-pathnames "grants.json" *deployed-root*))

(defun grants ()
  "The grants table, read from its file the first time."
  (bt:with-lock-held (*grants-lock*)
    (or *grants*
        (setf *grants*
              (let ((table (make-hash-table :test #'equal))
                    (json (ignore-errors (read-record (grants-file)))))
                (when (hash-table-p json)
                  (maphash #'(lambda (id g)
                               (when (hash-table-p g)
                                 (setf (gethash id table)
                                       (list :deployment (gethash "deployment" g) :format (gethash "format" g)
                                             :uses (gethash "uses" g) :made (gethash "made" g)
                                             :payment (gethash "payment" g)))))
                           json))
                table)))))

(defun save-grants! ()
  (bt:with-lock-held (*grants-lock*)
    (let ((table (make-hash-table :test #'equal)))
      (maphash #'(lambda (id g)
                   (setf (gethash id table)
                         (h "deployment" (getf g :deployment) "format" (getf g :format)
                            "uses" (getf g :uses) "made" (getf g :made) "payment" (getf g :payment))))
               *grants*)
      (write-text-file (with-output-to-string (out) (yason:encode table out)) (grants-file)))))

(defun grant-for-payment (payment)
  "The grant already minted for PAYMENT (the gate's id), or nil: one grant a
payment, however many times its return page is loaded."
  (grants)
  (bt:with-lock-held (*grants-lock*)
    (loop for id being the hash-keys of *grants* using (hash-value g)
          when (equal (getf g :payment) payment) return id)))

(defun mint-grant! (name format payment &key (uses 1))
  "A grant for USES downloads of FORMAT of deployment NAME, paid by PAYMENT
(the gate's id); its id -- the one minted before for that payment, if any."
  (or (grant-for-payment payment)
      (let ((id (new-owner-key)))
        (grants)
        (bt:with-lock-held (*grants-lock*)
          (setf (gethash id *grants*)
                (list :deployment name :format format :uses uses :made (get-universal-time) :payment payment)))
        (save-grants!)
        id)))

(defun grant-admits? (id name format)
  "Whether grant ID is live for FORMAT of deployment NAME."
  (and (stringp id) (stringp name)
       (let ((g (gethash id (grants))))
         (and g (equal (getf g :deployment) name) (string-equal (getf g :format) format)
              (let ((uses (getf g :uses))) (or (null uses) (plusp uses)))))))

(defun spend-grant! (id)
  "One download served on grant ID."
  (grants)
  (bt:with-lock-held (*grants-lock*)
    (let ((g (gethash id *grants*)))
      (when (and g (integerp (getf g :uses)) (plusp (getf g :uses)))
        (setf (getf g :uses) (1- (getf g :uses)))
        (setf (gethash id *grants*) g))))
  (save-grants!))

(defun grant-cookie (name) (format nil "pl-grant-~a" name))

(defun request-grant (req name)
  "The grant REQ names for deployment NAME: grant= on the query, else the
deployment's cookie."
  (or (query-value req "grant")
      (cdr (assoc (grant-cookie name) (net.aserve:get-cookie-values req) :test #'string=))))

(defun model-toll (record format)
  "The toll a deployed model's priced FORMAT stands behind: keyed by the
format, labelled by its name, priced as RECORD says, one use; nil for a
free format or one not offered."
  (let ((price (deployment-file-price record format))
        (entry (assoc format (download-formats) :test #'string=)))
    (when (and price entry)
      (list :key (intern (string-upcase format) :keyword) :label (fourth entry) (unit-key) price :uses 1))))

(defun model-toll-request (req)
  "For deployed=<name>&format=<f>: values (record format toll); or nil and
the reason."
  (let* ((name (query-value req "deployed"))
         (record (and (stringp name) *deployments?* (deployment-record name)))
         (format (string-downcase (or (query-value req "format") "")))
         (toll (and record (model-toll record format))))
    (cond ((null record) (values nil "There is no such deployment."))
          ((null toll) (values nil "That file is free here, or not offered."))
          (t (values record format toll)))))

(defun payment-id? (payment)
  (and (stringp payment) (< 3 (length payment) 200)
       (every #'(lambda (c) (or (alphanumericp c) (char= c #\_))) payment)))

(defun grant-and-go (req ent name format payment)
  "Mint the grant for FORMAT of deployment NAME paid by PAYMENT, hand it to
the visitor -- grant= on the model's page address, and the deployment's
cookie for a year -- and send them there."
  (let ((id (mint-grant! name format payment)))
    (net.aserve:with-http-response (req ent :response net.aserve:*response-found*)
      (setf (net.aserve:reply-header-slot-value req :location)
            (format nil "~a/viewer?deployed=~a&grant=~a" *url-prefix* name id))
      (setf (net.aserve:reply-header-slot-value req :cache-control) "no-store")
      (net.aserve:set-cookie-header req :name (grant-cookie name) :value id :path "/" :http-only t
                                    :expires (+ (get-universal-time) (* 365 86400)))
      (net.aserve:with-http-body (req ent)))))

(defun confirming-page (req ent back word)
  "The page shown while the gate waits for Stripe's word on a payment:
it asks again every few seconds."
  (respond-deployment
   req ent
   (with-lhtml-string ()
     (:html (:head (:meta :charset "utf-8")
                   (:meta :name "viewport" :content "width=device-width, initial-scale=1")
                   (:meta :http-equiv "refresh" :content "4")
                   (:link :rel "icon" :href *deployed-favicon*)
                   (:title "Confirming your payment"))
            (:body :style "font-family: system-ui, sans-serif; max-width: 36rem; margin: 3rem auto; padding: 0 1rem; line-height: 1.5"
                   (:h1 :style "font-size: 1.4rem" "Confirming your payment")
                   (:p "Stripe is telling us the payment went through.  This page asks again every few seconds; there is nothing more to do.")
                   (:p :style "color: #666" (esc (format nil "Status: ~a." (or word "pending"))))
                   (:p (:a :href back "Back")))))
   :type "text/html; charset=utf-8"))

(defun model-toll-return (req ent)
  "GET <prefix>/toll-return?deployed=&format=&payment=: the visitor is back
from Stripe; the grant is minted when the gate says the payment settled."
  (multiple-value-bind (record format toll) (model-toll-request req)
    (let ((payment (query-value req "payment")))
      (cond ((null record) (refuse req ent net.aserve:*response-not-found* "~a" format))
            ((not (payment-id? payment)) (refuse req ent "No payment named."))
            (t
             (let ((name (gethash "name" record)))
               (multiple-value-bind (paid? word) (monocle:settle-toll! (lab-house) name payment)
                 (cond ((not paid?)
                        (confirming-page req ent (format nil "~a/viewer?deployed=~a" *url-prefix* name) word))
                       ((not (paid-for-toll? word toll)) (refuse req ent "That payment was for something else."))
                       (t (grant-and-go req ent name format payment))))))))))

(defun paid-for-toll? (word toll)
  "True when WORD, the gate's answer about a settled payment
(settle-toll!'s second value), says it paid for TOLL (a toll's plist):
the payment was opened for the toll of that key.  A payment for something
else at the same deployment -- another toll, a pack of the balance --
pays for no toll, and neither does a yes that says nothing of the
payment."
  (and (hash-table-p word) (consp toll) (getf toll :key)
       (let ((paid (gethash "toll" word)))
         (and (stringp paid) (string-equal paid (string (getf toll :key)))))))

;;
;; THE PURSE: a prepaid balance per app per visitor, from which EVERY toll
;; of a deployed app or model is paid -- never a card charge of its own
;; (the user's rulings of 2026-12-01: packs of $10, $20, $50 and $100, no
;; typed amounts; unused balance kept, not refunded, never expiring; the
;; fee taken at the top-up; one balance per app per visitor).  A visitor
;; buys a PACK (offered-packs: *balance-packs* from the gate's least
;; top-up up) in ONE payment -- with the :stripe provider a destination
;; charge to the author like any toll, booked then, the card cost off the
;; top and the platform fee taken there; with :test a test payment taken
;; on the spot -- and the app's tolls draw on the purse with no card.  A
;; toll the purse does not cover sends the visitor to buy a pack first
;; (topup-first), and the toll is drawn the moment the pack is credited
;; (pay-carried-toll!).  The purse is the visitor's claim on that app
;; alone (named for it, nothing of the house), held here -- *purses*,
;; persisted in <deployed-root>/purses.json -- and handed over as the
;; cookie pl-purse-<name> and purse=<id> on the page's address.  A draw is
;; a line of its own in the books (kind draw: no money moves), for the
;; author's record of what each toll takes.  A payment credits ONE purse,
;; once (credit-purse!), by what the gate says it paid for, and the books
;; where this runtime keeps them (paid-pack-cents): the address the
;; visitor comes back on is never asked.  A pack refunded or disputed
;; at Stripe empties the purse it was credited to, once, on the runtime
;; that keeps the books and the purses both (take-back-refunded-packs!);
;; a hosted runtime's purses wait for the purse to move to the gate.
;;

(defvar *purses* nil
  "Hash table, purse id -> plist (:deployment :cents :made :topped :spent
:payments :emptied); read from the purses file on first use.  :payments
are the gate's ids of the packs credited, :emptied those of them whose
refund or dispute emptied the purse.")

(defvar *purses-lock* (bt:make-lock "prompt-lab purses"))

(defun purses-file () (merge-pathnames "purses.json" *deployed-root*))

(defun purses ()
  "The purses table, read from its file the first time."
  (bt:with-lock-held (*purses-lock*)
    (or *purses*
        (setf *purses*
              (let ((table (make-hash-table :test #'equal))
                    (json (ignore-errors (read-record (purses-file)))))
                (when (hash-table-p json)
                  (maphash #'(lambda (id p)
                               (when (hash-table-p p)
                                 (setf (gethash id table)
                                       (list :deployment (gethash "deployment" p) :cents (or (gethash "cents" p) 0)
                                             :made (gethash "made" p) :topped (or (gethash "topped" p) 0)
                                             :spent (or (gethash "spent" p) 0)
                                             :payments (coerce (or (gethash "payments" p) #()) 'list)
                                             :emptied (coerce (or (gethash "emptied" p) #()) 'list)))))
                           json))
                table)))))

(defun save-purses! ()
  (bt:with-lock-held (*purses-lock*)
    (let ((table (make-hash-table :test #'equal)))
      (maphash #'(lambda (id p)
                   (setf (gethash id table)
                         (h "deployment" (getf p :deployment) "cents" (getf p :cents) "made" (getf p :made)
                            "topped" (getf p :topped) "spent" (getf p :spent)
                            "payments" (coerce (getf p :payments) 'vector)
                            "emptied" (coerce (getf p :emptied) 'vector))))
               *purses*)
      (write-text-file (with-output-to-string (out) (yason:encode table out)) (purses-file)))))

(defun purse-cookie (name) (format nil "pl-purse-~a" name))

(defun request-purse (req name)
  "The purse REQ names for deployment NAME: purse= on the query, else the
deployment's cookie."
  (or (query-value req "purse")
      (cdr (assoc (purse-cookie name) (net.aserve:get-cookie-values req) :test #'string=))))

(defun find-purse (id name)
  "Purse ID's plist when it is deployment NAME's; nil otherwise."
  (and (stringp id) (stringp name)
       (let ((p (gethash id (purses))))
         (and p (equal (getf p :deployment) name) p))))

(defun purse-cents (id name)
  "What purse ID holds for deployment NAME, in cents; 0 for none."
  (let ((p (find-purse id name))) (if p (getf p :cents) 0)))

(defun credit-purse! (id name cents payment)
  "Put CENTS into purse ID of deployment NAME, paid by PAYMENT (the gate's
id), minting the purse when ID is not one of NAME's.  A payment credits
ONE purse, once: when a purse holds PAYMENT already -- the way back from
the payment page opened again, with or without its purse -- nothing is
credited and that purse is the answer.  Values: the purse's id, and true
when this call credited it."
  (purses)
  (let* ((fresh? nil)
         (id (bt:with-lock-held (*purses-lock*)
               (or (loop for held being the hash-keys of *purses* using (hash-value p)
                         when (member payment (getf p :payments) :test #'equal) return held)
                   (let* ((id (let ((p (and (stringp id) (gethash id *purses*))))
                                (if (and p (equal (getf p :deployment) name)) id (new-owner-key))))
                          (p (or (gethash id *purses*)
                                 (list :deployment name :cents 0 :made (get-universal-time) :topped 0 :spent 0
                                       :payments nil :emptied nil))))
                     (incf (getf p :cents) cents)
                     (incf (getf p :topped) cents)
                     (push payment (getf p :payments))
                     (setf (gethash id *purses*) p
                           fresh? t)
                     id)))))
    (when fresh? (save-purses!))
    (values id fresh?)))

(defun draw-purse! (id name cents)
  "Take CENTS from purse ID of deployment NAME; true when it held enough."
  (purses)
  (let ((drawn (bt:with-lock-held (*purses-lock*)
                 (let ((p (gethash id *purses*)))
                   (when (and p (equal (getf p :deployment) name) (>= (getf p :cents) cents))
                     (decf (getf p :cents) cents)
                     (incf (getf p :spent) cents)
                     (setf (gethash id *purses*) p)
                     t)))))
    (when drawn (save-purses!))
    drawn))

(defun empty-purse-paid-by! (payment)
  "A pack paid by PAYMENT (the gate's id) was refunded or disputed: empty
the purse it was credited to, once.  The purse's id, or nil when no purse
holds that payment or it was emptied for it already."
  (when (stringp payment)
    (purses)
    (let ((emptied (bt:with-lock-held (*purses-lock*)
                     (loop for id being the hash-keys of *purses* using (hash-value p)
                           when (and (member payment (getf p :payments) :test #'equal)
                                     (not (member payment (getf p :emptied) :test #'equal)))
                             do (setf (gethash id *purses*)
                                      (list* :cents 0 :emptied (cons payment (getf p :emptied))
                                             (alexandria:remove-from-plist p :cents :emptied)))
                             and return id))))
      (when emptied (save-purses!))
      emptied)))

(defun take-back-refunded-packs! (lines)
  "Of LINES, the lines just booked from the gate (monocle:settle-unbooked!),
each refund or dispute of a pack empties the purse the pack went into
(empty-purse-paid-by!).  The ids of the purses emptied."
  (loop for line in lines
        when (and (hash-table-p line)
                  (member (gethash "kind" line) '("refund" "dispute") :test #'equal))
          append (let ((id (empty-purse-paid-by! (gethash "payment" line)))) (and id (list id)))))

(defun balance-offered? (record)
  "Whether RECORD's users pay its tolls from a prepaid balance: every
deployment that charges.  There is no switch any more; a record written
with the author's old switch off reads as on."
  (and record (not (truthy? (gethash "free" record))) t))

(defun end-user-least-cents ()
  "The least an app's user tops up a balance by, in cents, as the gate's
rates say (end_user_topup_least_cents); nil when the gate names none."
  (let* ((rates (ignore-errors (gate-rates)))
         (least (and (hash-table-p rates) (gethash "end_user_topup_least_cents" rates))))
    (and (integerp least) (plusp least) least)))

(defun offered-packs ()
  "The packs sold here, in cents, the smallest first: *balance-packs* at or
above the gate's least top-up, every one of them when the gate names none."
  (let ((least (or (end-user-least-cents) 0)))
    (sort (remove-if #'(lambda (pack) (< pack least)) (copy-list *balance-packs*)) #'<)))

(defun pack? (cents) (and (integerp cents) (member cents (offered-packs)) t))

(defun covering-packs (cents)
  "The packs that cover CENTS (what a balance is short of a toll), the
smallest first."
  (remove-if #'(lambda (pack) (< pack cents)) (offered-packs)))

(defun toll-cents (toll)
  "What TOLL costs its payer, in cents."
  (let ((price (monocle:toll-price toll)))
    (if (realp price) (* price *unit-cents*) 0)))

(defun pack-refusal (session)
  "Why what SESSION built cannot take its tolls from a balance, or nil when
it can: no pack is sold here, or a toll costs more than the largest pack
(the user's ruling: no typed amounts, so such a toll could never be paid)."
  (let ((dearest (reduce #'max (mapcar #'toll-cents (or (ignore-errors (built-tolls session)) nil))
                         :initial-value 0))
        (packs (offered-packs)))
    (cond ((not (plusp dearest)) nil)
          ((null packs) "No top-up can be sold here just now, so no toll could be paid; nothing was deployed.")
          ((> dearest (reduce #'max packs))
           (format nil "A toll here costs ~a, and its users pay tolls from a balance topped up by at most ~a at a time: ask the agent to price each toll at ~a or less, and deploy again."
                   (money-text dearest) (money-text (reduce #'max packs)) (money-text (reduce #'max packs)))))))

(defun pack-toll (record pack)
  "The toll a PACK (cents) of RECORD's balance is bought at: keyed
:balance, labelled for the app, priced in the lab's unit."
  (list :key :balance
        :label (format nil "~a balance: ~a" (or (gethash "title" record) (gethash "name" record)) (money-text pack))
        (unit-key) (/ pack *unit-cents*)))

(defun hand-purse (req ent name id back &key grant)
  "Hand purse ID of deployment NAME to the visitor -- the cookie for a year,
purse= on the address -- and send them BACK; with GRANT, a deployed
model's file paid from it, that grant too (grant= and its cookie)."
  (net.aserve:with-http-response (req ent :response net.aserve:*response-found*)
    (setf (net.aserve:reply-header-slot-value req :location)
          (format nil "~a~apurse=~a~@[&grant=~a~]" back (if (find #\? back) "&" "?") id grant))
    (setf (net.aserve:reply-header-slot-value req :cache-control) "no-store")
    (net.aserve:set-cookie-header req :name (purse-cookie name) :value id :path "/" :http-only t
                                  :expires (+ (get-universal-time) (* 365 86400)))
    (when grant
      (net.aserve:set-cookie-header req :name (grant-cookie name) :value grant :path "/" :http-only t
                                    :expires (+ (get-universal-time) (* 365 86400))))
    (net.aserve:with-http-body (req ent))))

(defun carried-toll (req record app)
  "The toll a top-up was bought to pay, as REQ names it -- key= for APP's
booth, format= for deployed model RECORD's file -- or nil."
  (if app
      (let ((key (query-value req "key")))
        (and (stringp key)
             (find key (the-object app tolls)
                   :key #'(lambda (toll) (and (listp toll) (string (getf toll :key))))
                   :test #'string-equal)))
      (let ((format (query-value req "format")))
        (and (stringp format) (model-toll record (string-downcase format))))))

(defun carried-fields (toll app)
  "The query fields that name TOLL to the doors: key=<key> on APP, else
format=<format> (a deployed model's toll is keyed by its format)."
  (if app
      (format nil "key=~(~a~)" (getf toll :key))
      (format nil "format=~(~a~)" (getf toll :key))))

(defun pay-carried-toll! (req ent record app id back fresh?)
  "Purse ID of RECORD's deployment was credited: just now when FRESH?, else
before (the way back from the payment page opened again).  When a fresh
top-up was bought to pay a toll (carried-toll) that the purse now covers
and the visitor has not paid yet, draw it and grant it; then hand the
purse over and send the visitor BACK."
  (let* ((name (gethash "name" record))
         (toll (and fresh? (carried-toll req record app)))
         (unpaid? (and toll (not (and app (the-object app (toll-paid? (getf toll :key)))))))
         (drawn (and unpaid? (draw-toll! id name toll))))
    (cond ((and drawn app)
           (the-object app (grant-toll! (getf toll :key)))
           (hand-purse req ent name id back))
          (drawn
           (hand-purse req ent name id back
                       :grant (mint-grant! name (string-downcase (symbol-name (getf toll :key)))
                                           (draw-reference id))))
          (t (hand-purse req ent name id back)))))

(defun topup-first (req ent record app toll back)
  "The page for TOLL when the visitor's purse does not cover it: what it
costs, what the purse holds, and the packs that cover the difference, each
a button that buys that pack and pays the toll from it at once (carried
through the payment).  APP is the web app's page, or nil for a deployed
model's file; BACK the way back to it."
  (let* ((name (gethash "name" record))
         (title (or (gethash "title" record) name))
         (cents (toll-cents toll))
         (balance (purse-cents (request-purse req name) name))
         (packs (covering-packs (- cents balance)))
         (action (if app (door-url name "toll-pay") (format nil "~a/toll-pay" *url-prefix*))))
    (respond-deployment
     req ent
     (with-lhtml-string ()
       (:html (:head (:meta :charset "utf-8")
                     (:meta :name "viewport" :content "width=device-width, initial-scale=1")
                     (:link :rel "icon" :href *deployed-favicon*)
                     (:title "Top up to pay"))
              (:body :style "font-family: system-ui, sans-serif; max-width: 36rem; margin: 3rem auto; padding: 0 1rem; line-height: 1.5"
                     (:h1 :style "font-size: 1.4rem" "Top up to pay")
                     (:p (esc (format nil "~a costs ~a.  Payments here come from a balance kept for ~a; yours holds ~a."
                                      (getf toll :label) (money-text cents) title (money-text balance))))
                     (cond (packs
                            (htm (:p (esc (format nil "Add to it, and the ~a is paid from it at once:" (money-text cents))))
                                 (:p (dolist (pack packs)
                                       (htm (:form :method "post" :action action
                                                   :style "display:inline-block;margin:0 .5rem .5rem 0"
                                                   (if app
                                                       (htm (:input :type "hidden" :name "iid" :value (the-object app instance-id))
                                                            (:input :type "hidden" :name "key" :value (format nil "~(~a~)" (getf toll :key))))
                                                       (htm (:input :type "hidden" :name "deployed" :value name)
                                                            (:input :type "hidden" :name "format" :value (format nil "~(~a~)" (getf toll :key)))))
                                                   (:input :type "hidden" :name "pack" :value (format nil "~d" pack))
                                                   (:button :type "submit" :style "font:inherit;cursor:pointer;padding:.4rem .9rem"
                                                            (esc (format nil "Add ~a" (money-text pack))))))))
                                 (:p :style "color:#555;font-size:.9rem" (esc *balance-terms-text*))
                                 (unless (eq *toll-provider* :stripe)
                                   (htm (:p :style "color:#555;font-size:.9rem" "A test payment: no money moves.")))))
                           (t (htm (:p "No top-up can be sold here just now.  Try again later."))))
                     (:p (:a :href back (esc (format nil "Back to ~a" title)))))))
     :type "text/html; charset=utf-8")))

(defun purse-request (req)
  "What a purse top-up names: values (record back-url app) -- for a web
app's page (iid) or a deployed model's (deployed) -- or nil and the
reason.  BACK is where the visitor returns to, on this host."
  (let ((iid (query-value req "iid")) (deployed (query-value req "deployed")))
    (cond ((stringp deployed)
           (let ((record (and *deployments?* (deployment-record deployed))))
             (if record
                 (values record (format nil "~a/viewer?deployed=~a" *url-prefix* deployed) nil)
                 (values nil "There is no such deployment."))))
          (t
           (let* ((app (and (stringp iid) (first (gethash (make-keyword-sensitive iid) gwl::*instance-hash-table*))))
                  (name (and app (typep app 'web-app) (the-object app deployment-name)))
                  (record (and name (deployment-record name))))
             (if record
                 (values record (the-object app url) app)
                 (values nil "This page has expired; open the app again.")))))))

(defun purse-topup (req ent)
  "POST <prefix>/toll-pay with pack=<cents> (and iid= or deployed=): buy a
pack of the app's balance -- a destination charge to the author, like a
toll, through the gate; with the :test provider a test payment taken on
the spot.  With key= (an app's toll) or format= (a model's file) the
pack was bought to pay that toll, which is drawn from it once credited."
  (multiple-value-bind (record back app) (purse-request req)
    (let* ((pack (let ((p (query-value req "pack"))) (and p (ignore-errors (parse-integer p :junk-allowed t)))))
           (name (and record (gethash "name" record)))
           (toll (and record (carried-toll req record app))))
      (cond ((null record) (refuse req ent net.aserve:*response-not-found* "~a" back))
            ((not (balance-offered? record)) (refuse req ent "This app takes no payments."))
            ((not (pack? pack)) (refuse req ent "No such pack: the packs are ~{~a~^, ~}." (mapcar #'money-text (offered-packs))))
            ((null *toll-provider*) (refuse req ent net.aserve:*response-service-unavailable* "No payment can be taken here."))
            ((not (eq *toll-provider* :stripe))
             ;; a test payment, booked as one: the pack is credited at once
             (if (monocle:charge-toll! (lab-house) name (pack-toll record pack) :reference (format nil "purse:~a" name))
                 (let ((id (credit-purse! (request-purse req name) name pack
                                          ;; an id of its own, as the gate's are: a payment
                                          ;; credits one purse, and its refund empties that one
                                          (format nil "test:purse:~a:~a:~a" name (get-universal-time)
                                                  (subseq (new-owner-key) 0 8)))))
                   (when app (the-object app (set-slot! :purse-id id)))
                   (pay-carried-toll! req ent record app id back t))
                 (refuse req ent net.aserve:*response-service-unavailable* "No payment can be taken here.")))
            (t
             (let* ((origin (request-origin req))
                    ;; an app's way back is under its own address; a model's at the lab's
                    (return-url (format nil "~a~a?~a&pack=~a~@[&~a~]" origin (door-url (and app name) "toll-return")
                                        (if app (format nil "iid=~a" (query-value req "iid")) (format nil "deployed=~a" name))
                                        pack (and toll (carried-fields toll app)))))
               (multiple-value-bind (url reason status)
                   (monocle:open-toll :stripe (lab-house) name (pack-toll record pack) (format nil "purse:~a" name)
                                      :return-url return-url :cancel-url (concatenate 'string origin back))
                 (if url
                     (redirect-to req ent url)
                     (payment-not-opened req ent reason status back
                                         (format nil "Back to ~a" (or (gethash "title" record) name)))))))))))

(defun purse-return (req ent)
  "GET <prefix>/toll-return with pack=<cents> and payment=: back from
Stripe after buying a pack; credited to the visitor's purse when the
gate says the payment settled, and the purse handed over."
  (multiple-value-bind (record back app) (purse-request req)
    (let* ((pack (let ((p (query-value req "pack"))) (and p (ignore-errors (parse-integer p :junk-allowed t)))))
           (payment (query-value req "payment"))
           (name (and record (gethash "name" record))))
      (cond ((null record) (refuse req ent net.aserve:*response-not-found* "~a" back))
            ;; any pack this lab sells, whatever the gate's least says now:
            ;; one paid before the least was raised is still credited
            ((not (and (integerp pack) (member pack *balance-packs*))) (refuse req ent "No such pack."))
            ((not (payment-id? payment)) (refuse req ent "No payment named."))
            (t (multiple-value-bind (paid? word) (monocle:settle-toll! (lab-house) name payment)
                 (let ((cents (and paid? (paid-pack-cents name payment word))))
                   (cond ((not paid?) (confirming-page req ent back word))
                         ;; a payment that was no pack of this deployment's buys no
                         ;; balance, and neither does one nobody can vouch for
                         ((not (integerp cents)) (refuse req ent "No such pack."))
                         (t
                          (multiple-value-bind (id fresh?)
                              ;; what the payment was for, as the gate and the books
                              ;; say: never what the address says
                              (credit-purse! (request-purse req name) name cents payment)
                            (when app (the-object app (set-slot! :purse-id id)))
                            (pay-carried-toll! req ent record app id back fresh?)))))))))))

(defun paid-pack-cents (name payment &optional word)
  "What the pack of deployment NAME's balance that PAYMENT (the gate's id)
paid for cost, in cents.  Two can say: the gate, in its own answer about
the payment (WORD, settle-toll!'s second value: its deployment NAME, its
toll the balance, its cents), on every runtime; and this lab's books,
where the runtime keeps them and they hold the payment.  The gate's
figure is the one credited.  The address a visitor comes back on names a
pack too, and is never believed.  :none when either says PAYMENT was no
pack of NAME's (a toll, another deployment's); nil when neither can say."
  (let ((gate (gate-pack-cents name word))
        (books (booked-pack-cents name payment)))
    (cond ((or (eq gate :none) (eq books :none)) :none)
          (t (or gate books)))))

(defun gate-pack-cents (name word)
  "The cents of a pack of deployment NAME's balance as WORD, the gate's
answer about a settled payment, has them; :none when WORD is of another
payment than such a pack; nil when WORD is no answer of the gate's."
  (when (hash-table-p word)
    (let ((cents (gethash "cents" word)))
      (if (and (equal (gethash "deployment" word) name)
               (string-equal (let ((toll (gethash "toll" word))) (if (stringp toll) toll "")) "balance")
               (integerp cents) (plusp cents))
          cents
          :none))))

(defun booked-pack-cents (name payment)
  "The cents of a pack of deployment NAME's balance that PAYMENT paid for,
as this lab's books say; :none when the books hold PAYMENT and it was no
pack of NAME's; nil when they do not hold it (a runtime that keeps no
books)."
  (let ((line (find-if #'(lambda (line)
                           (and (equal (gethash "payment" line) payment) (monocle:payment-line? line)))
                       (ignore-errors (revenue-lines)))))
    (when line
      (let ((gross (gethash (monocle:amount-field (lab-house) "gross") line)))
        (if (and (equal (gethash "name" line) name)
                 (string-equal (or (gethash "toll" line) "") "balance")
                 (realp gross) (plusp gross))
            (round (* gross *unit-cents*))
            :none)))))

(defun draw-reference (id)
  "A reference of its own for one draw on purse ID: two draws in the same
second are two, each with its own line in the books and its own grant."
  (format nil "purse:~a:~a:~a" id (get-universal-time) (subseq (new-owner-key) 0 8)))

(defun draw-toll! (id name toll)
  "Pay TOLL at deployment NAME from purse ID when it holds enough: the draw
booked (a test line under a provider other than :stripe); ID, or nil."
  (when (and (find-purse id name) (draw-purse! id name (toll-cents toll)))
    (ignore-errors
     (monocle:book-draw! (lab-house) name (monocle:toll-price toll)
                         :toll (string-downcase (symbol-name (getf toll :key))) :purse id
                         :test? (not (eq *toll-provider* :stripe))
                         :reference (draw-reference id)))
    id))

(defun draw-for-toll! (req name toll)
  "Pay TOLL at deployment NAME from the purse REQ names when it holds
enough (draw-toll!): the purse's id, or nil."
  (draw-toll! (request-purse req name) name toll))

(defun deployment-admits? (record format owner-key &optional grant)
  "Whether a deployed model's download in FORMAT opens to a visitor holding
OWNER-KEY (or none) and GRANT (or none): a free format to everyone, a
priced one to its owner, and to a visitor whose GRANT is live for it --
bought on the model's page (model-toll-pay)."
  (or (not (deployment-file-price record format))
      (and (stringp owner-key) (equal (gethash "owner" record) owner-key))
      (grant-admits? grant (gethash "name" record) format)))

(defun payment-not-opened (req ent reason status back back-label)
  "The page for a payment the gate would not open: 429 and 'Not today'
when the gate refused it for the day (the caps at its pay door, cyclops
:pay-cap-author-cents-per-day and :pay-cap-cents-per-day), else 503.
Nothing of the house on it; a way BACK to the app."
  (let ((capped? (eql status 429)))
    (respond-deployment req ent
                        (deployment-page (if capped? "Not today" "The payment could not be opened")
                                         (list (if capped?
                                                   (format nil "No more can be paid here today: ~a." reason)
                                                   reason))
                                         :back back :back-label back-label)
                        :response (if capped? *response-too-many-requests* net.aserve:*response-service-unavailable*)
                        :type "text/html; charset=utf-8")))

(defun toll-pay-door (req ent)
  "POST <prefix>/toll-pay: a web app's booth (form: iid, key), a deployed
model's priced file (deployed, format), or a pack of an app's prepaid
balance (iid or deployed, pack=<cents>).  A toll is paid from the
visitor's purse; one the purse does not cover sends the visitor to buy a
pack first (topup-first), never to a card charge for the toll alone."
  (cond ((query-value req "pack") (purse-topup req ent))
        ((query-value req "deployed") (model-toll-pay req ent))
        (t
         (multiple-value-bind (app key toll) (toll-app req)
           (let ((record (and app (deployment-record (the-object app deployment-name)))))
             (cond ((null app) (refuse req ent net.aserve:*response-not-found* "~a" key))
                   ((null record) (refuse req ent net.aserve:*response-not-found* "There is no such deployment."))
                   ;; paid already on this visit: nothing to draw
                   ((the-object app (toll-paid? key)) (redirect-to req ent (the-object app url)))
                   ;; from the visitor's purse, when it holds enough
                   ((draw-for-toll! req (the-object app deployment-name) toll)
                    (the-object app (grant-toll! key))
                    (redirect-to req ent (the-object app url)))
                   ((null *toll-provider*)
                    (refuse req ent net.aserve:*response-service-unavailable* "No payment can be taken here."))
                   (t (topup-first req ent record app toll (the-object app url)))))))))

(defun toll-return-door (req ent)
  "GET <prefix>/toll-return: the visitor is back from Stripe -- a web app's
booth (iid, key, payment), a deployed model's file (deployed, format,
payment), or a pack of the balance (iid or deployed, pack, payment).
The grant or the credit is given when the gate says the payment settled
(its webhook) and the line is booked; until then a page that asks again
every few seconds."
  (cond ((query-value req "pack") (purse-return req ent))
        ((query-value req "deployed") (model-toll-return req ent))
        (t
         (multiple-value-bind (app key toll) (toll-app req)
           (let ((payment (query-value req "payment")))
             (cond ((null app) (refuse req ent net.aserve:*response-not-found* "~a" key))
                   ((not (payment-id? payment)) (refuse req ent "No payment named."))
                   ((the-object app (toll-paid? key)) (redirect-to req ent (the-object app url)))
                   (t
                    (multiple-value-bind (paid? word)
                        (monocle:settle-toll! (lab-house) (the-object app deployment-name) payment)
                      (cond ((not paid?) (confirming-page req ent (the-object app url) word))
                            ;; the payment the gate holds is for this toll, not
                            ;; for another of the app's or a pack of its balance
                            ((not (paid-for-toll? word toll))
                             (refuse req ent "That payment was for something else."))
                            (t
                             (the-object app (grant-toll! key))
                             (redirect-to req ent (the-object app url))))))))))))

(defun model-toll-pay (req ent)
  "POST <prefix>/toll-pay (deployed, format): a deployed model's priced
file -- drawn from the visitor's purse when it holds enough and the grant
handed over, else the visitor sent to buy a pack first (topup-first)."
  (multiple-value-bind (record format toll) (model-toll-request req)
    (if (null record)
        (refuse req ent net.aserve:*response-not-found* "~a" format)
        (let* ((name (gethash "name" record))
               (purse (draw-for-toll! req name toll)))
          (cond (purse (grant-and-go req ent name format (draw-reference purse)))
                ((null *toll-provider*)
                 (refuse req ent net.aserve:*response-service-unavailable* "No payment can be taken here."))
                (t (topup-first req ent record nil toll (format nil "~a/viewer?deployed=~a" *url-prefix* name))))))))

;;
;; AN APP'S OWN FILES (2026-11-22).  A web app may read the files its session
;; was given -- a corpus, a table -- and must find them wherever it runs: in
;; its session, in a deployment (which keeps a copy of the session's files
;; beside its model file, deploy.lisp), on a hosted VM (whose disk carries
;; that copy), in an archived replay.  A path the agent read off list_files
;; names the session's directory alone, and goes nowhere once deployed.  So
;; the app names a file by (prompt-lab:own-file "name"), or the directory
;; by (prompt-lab:own-files-directory): macros that take the package the
;; model file is compiled in -- a session's, a deployment's, a replay's
;; own -- and find whose it is when called.
;;

(defun own-files-session (package-name)
  "The session, deployment or replay whose model file compiles into the
package PACKAGE-NAME, or nil."
  (flet ((ours (session) (and session (equal (session-package-name session) package-name) session)))
    (or (ours *loading-session*)
        (bt:with-lock-held (*sessions-lock*)
          (loop for session being the hash-values of *sessions*
                thereis (ours session)))
        (bt:with-lock-held (*deployed-lock*)
          (loop for session being the hash-values of *deployed*
                thereis (ours session)))
        (bt:with-lock-held (*replays-lock*)
          (loop for session being the hash-values of *replays*
                thereis (ours session))))))

(defun own-files-folder (package-name)
  "The directory, a pathname, holding the uploaded files of whatever
compiles into PACKAGE-NAME: a deployment's copy (its package is
pl-deployed-<name>), a replay's archive (pl-replay-<id>), else the live
session's own; nil when the package is none of these."
  (let ((session (own-files-session package-name)))
    (when session
      (flet ((prefix? (prefix) (and (>= (length package-name) (length prefix))
                                    (string-equal prefix package-name :end2 (length prefix)))))
        (cond ((prefix? "pl-deployed-")
               (merge-pathnames "files/" (deployment-directory (session-id session))))
              ((prefix? "pl-replay-")
               (let ((directory (archived-directory (session-id session))))
                 (and directory (merge-pathnames "files/" directory))))
              (t (merge-pathnames "files/" (session-directory session))))))))

(defun own-file-path (package-name name)
  "The path, a string, of the uploaded file NAME of whatever compiles into
PACKAGE-NAME (own-files-folder); nil for a name that is not a plain file
name or a package that is no session's.  The file need not exist."
  (let ((folder (own-files-folder package-name))
        (safe (safe-file-name name)))
    (and folder safe (equal safe name)
         (namestring (merge-pathnames safe folder)))))

(defmacro own-file (name)
  "The path, a string, of the uploaded file NAME of the session, deployment
or replay this code is compiled in: where it is now, whether the app runs
in its session or deployed.  Nil for a name that is not a plain file name."
  `(own-file-path ,(package-name *package*) ,name))

(defmacro own-files-directory ()
  "The directory, a string ending in a slash, of the uploaded files of the
session, deployment or replay this code is compiled in."
  `(let ((folder (own-files-folder ,(package-name *package*))))
     (and folder (namestring folder))))

;;
;; BACKGROUND WORK (2026-12-03).  An app may do work after its reply -- a
;; pool of ready answers refilled, tomorrow's puzzle made the day before --
;; on a thread the lab starts for it: (prompt-lab:lab-background "label"
;; function), a macro that takes the package the model file is compiled in,
;; as own-file does.  The lab names the thread after the deployment or
;; session, holds each to *background-limit* runs at once, meters a
;; deployment's run as a page run (the author's compute), stops a run past
;; *background-seconds* (bt2:timeout signalled in it, as at any deadline of
;; the lab's), and starts none for code whose deployment is paused or gone.
;; Taking a deployment down, or deploying it again, asks its runs to end --
;; (prompt-lab:lab-background-stop?) turns true -- and waits
;; *background-grace-seconds* for them; no thread is ever destroyed.  A
;; watch reports, and only reports, runs that outlive their budget or their
;; deployment, and threads the lab did not start.
;;
;; WAITING.  A run that waits in a loop sleeps a tenth of a second or more a
;; turn.  Allegro CL without SMP (a Genworks GDL image built so) returns at
;; once from a sleep of 75 ms or less and switches to no other thread, so a
;; loop of such sleeps lets nothing else in the image run -- not the web
;; server, not the timer of the run's own deadline -- for as long as it
;; goes round.  lab-background-stop? yields: a run that asks it in that loop
;; holds nothing up, and ends when it is asked to or its time is spent.  One
;; that never asks is not stopped on that engine.
;;

(defstruct (background-run (:constructor make-background-run (session owner label)))
  "One background run: the session or deployment whose code started it
(SESSION, the struct), OWNER and LABEL as its thread's name says them, the
thread, when it started, whether it was asked to stop, and whether the
watch has reported it."
  session owner label (thread nil) (started (get-universal-time)) (stop? nil) (reported? nil))

(defvar *background-runs* nil
  "The background runs started and not yet seen to end, under *background-lock*.")

(defvar *background-lock* (bt:make-lock "prompt-lab background"))

(defvar *background-run* nil
  "In a background run's thread, that run.")

(defun background-run-alive? (run)
  "Whether RUN's thread runs, or is about to (a run is listed before its
thread is made)."
  (let ((thread (background-run-thread run)))
    (or (null thread) (bt:thread-alive-p thread))))

(defun background-run-over? (run)
  "Whether RUN is to end: asked to, or past its budget."
  (or (background-run-stop? run)
      (> (- (get-universal-time) (background-run-started run)) *background-seconds*)))

(defun deployed-session-name (session)
  "The deployment SESSION runs as, or nil for a session or a replay."
  (bt:with-lock-held (*deployed-lock*)
    (and (eq (gethash (session-id session) *deployed*) session) (session-id session))))

(defun forget-background-run! (run)
  (bt:with-lock-held (*background-lock*)
    (setf *background-runs* (delete run *background-runs*))))

(defun background-report! (control &rest arguments)
  "Say what the background work or its watch saw: on the room's error
output and in the monitor's audit log.  Reports only; the text."
  (let ((text (apply #'format nil control arguments)))
    (ignore-errors (format *error-output* "~&prompt-lab background: ~a~%" text))
    (ignore-errors (watch-event! :background nil :detail text))
    text))

(defun run-background (run function)
  "The body of RUN's thread: FUNCTION called within *background-seconds*."
  (let ((*background-run* run))
    (unwind-protect
         (handler-case (call-with-deadline *background-seconds* function)
           (bt2:timeout ()
             (background-report! "~a: ~a stopped after ~d seconds, its budget."
                                 (background-run-owner run) (background-run-label run) *background-seconds*))
           (serious-condition (condition)
             (background-report! "~a: ~a ended on an error: ~a"
                                 (background-run-owner run) (background-run-label run)
                                 (or (ignore-errors (clip-line (princ-to-string condition) 300)) "(unprintable)"))))
      (forget-background-run! run))))

(defun start-background-run (package-name label function)
  "lab-background's work: a thread running FUNCTION, of no arguments, for
the session or deployment whose code compiles into PACKAGE-NAME; nil when
none may start now (BACKGROUND WORK, above)."
  (let* ((session (own-files-session package-name))
         (name (and session (deployed-session-name session)))
         (caller *background-run*)
         (label (clip-line (if (stringp label) label (princ-to-string label)) 60)))
    (when (and session
               (or (functionp function) (and (symbolp function) (fboundp function)))
               ;; a run asked to end starts no other
               (not (and caller (background-run-over? caller)))
               (not (and name (deployment-stopped? name))))
      (let ((run (make-background-run session (or name (format nil "session ~a" (session-id session))) label)))
        (when (bt:with-lock-held (*background-lock*)
                (setf *background-runs* (delete-if-not #'background-run-alive? *background-runs*))
                (when (< (count session *background-runs* :key #'background-run-session) *background-limit*)
                  (push run *background-runs*)))
          (if (or
               ;; a deployment's run is the author's compute, as a page run is
               (and name (not (meter-deployment! name :run (deployment-volume name))))
               (not (setf (background-run-thread run)
                          (ignore-errors
                           (bt:make-thread #'(lambda () (run-background run function))
                                           :name (format nil "prompt-lab background ~a: ~a"
                                                         (background-run-owner run) label))))))
              (progn (forget-background-run! run) nil)
              (background-run-thread run)))))))

(defmacro lab-background (label function)
  "Start FUNCTION, of no arguments, on a thread of the lab's, for work the
reply need not wait for: the session, deployment or replay this code is
compiled in owns it.  Values: the thread, or nil when none may start now --
*background-limit* runs already going, the deployment paused or gone --
and the work then waits for a later call.  A run ends at
*background-seconds*; one doing several jobs asks lab-background-stop?
between them, and one that waits in a loop sleeps a tenth of a second or
more a turn (BACKGROUND WORK, above: WAITING)."
  `(start-background-run ,(package-name *package*) ,label ,function))

(defun lab-background-stop? ()
  "True in a background run that is to end: its deployment taken down or
deployed again, or its time spent.  A run doing several jobs asks between
them and returns when it is true.  Nil outside a background run.  Asking
also gives the lab's other threads their turn."
  (let ((run *background-run*))
    (when run
      ;; the lab's other threads get their turn (WAITING, above)
      (bt:thread-yield)
      (and (background-run-over? run) t))))

(defun stop-background-runs! (session &key (grace *background-grace-seconds*))
  "Ask SESSION's background runs to end (lab-background-stop?), then wait up
to GRACE seconds for their threads; never destroys one.  Values: how many
still run, each reported when GRACE was given (else the watch reports it)."
  (let ((runs (bt:with-lock-held (*background-lock*)
                (remove-if-not #'(lambda (run) (eq (background-run-session run) session)) *background-runs*))))
    (dolist (run runs) (setf (background-run-stop? run) t))
    (let ((until (+ (get-internal-real-time) (* grace internal-time-units-per-second))))
      (loop while (and (some #'background-run-alive? runs) (< (get-internal-real-time) until))
            do (sleep 0.1)))
    (let ((left (remove-if-not #'background-run-alive? runs)))
      (when (plusp grace)
        (dolist (run left)
          (setf (background-run-reported? run) t)
          (background-report! "~a: ~a still runs ~d seconds after it was asked to stop."
                              (background-run-owner run) (background-run-label run) grace)))
      (length left))))

;; THE WATCH.  Every *background-watch-seconds* it reports, once each, a run
;; asked to stop that has not, a run past its budget (its deadline did not
;; stop it), and a thread the lab did not start --
;; not among the threads alive when the watch began, not named as the
;; image's own (*background-quiet-thread-names*) -- that has lived through
;; two looks.  It stops nothing.

(defvar *background-watch-thread* nil)

(defvar *background-baseline* nil
  "The threads alive when the watch began: the image's own.")

(defvar *background-seen* nil
  "The threads the last look found that the lab did not start: an alist of
thread -> whether it was reported.")

(defun quiet-thread? (thread)
  (let ((name (or (ignore-errors (bt:thread-name thread)) "")))
    (some #'(lambda (quiet) (search quiet name :test #'char-equal)) *background-quiet-thread-names*)))

(defun background-sweep! ()
  "One look of the background watch (above).  Values: the reports it made."
  (let* ((now (get-universal-time))
         (runs (bt:with-lock-held (*background-lock*) (copy-list *background-runs*)))
         (reports nil))
    (flet ((report (&rest arguments) (push (apply #'background-report! arguments) reports)))
      (dolist (run runs)
        (let ((thread (background-run-thread run)))
          (when (and thread (bt:thread-alive-p thread) (not (background-run-reported? run)))
            (cond ((background-run-stop? run)
                   (setf (background-run-reported? run) t)
                   (report "~a: ~a was asked to stop and still runs." (background-run-owner run) (background-run-label run)))
                  ((> (- now (background-run-started run)) (+ *background-seconds* *background-watch-seconds*))
                   (setf (background-run-reported? run) t)
                   (report "~a: ~a has run ~d seconds, past its budget of ~d: it went on after the deadline."
                           (background-run-owner run) (background-run-label run)
                           (- now (background-run-started run)) *background-seconds*))))))
      (let* ((ours (mapcar #'background-run-thread runs))
             (others (remove-if #'(lambda (thread)
                                    (or (member thread ours) (member thread *background-baseline*)
                                        (eq thread (bt:current-thread)) (quiet-thread? thread)))
                                (bt:all-threads)))
             (before *background-seen*))
        (setf *background-seen*
              (loop for thread in others
                    for seen = (assoc thread before)
                    collect (cons thread
                                  (or (cdr seen)
                                      (and seen
                                           (progn (report "a thread the lab did not start, ~s, has run through two looks ~d seconds apart; background work goes through lab-background."
                                                          (or (ignore-errors (bt:thread-name thread)) "") *background-watch-seconds*)
                                                  t))))))))
    (nreverse reports)))

(defun start-background-watch! ()
  "Start the background watch in a thread of its own; a no-op when one runs."
  (unless (and *background-watch-thread* (bt:thread-alive-p *background-watch-thread*))
    (setf *background-baseline* (bt:all-threads)
          *background-watch-thread*
          (bt:make-thread #'(lambda ()
                              (loop (sleep *background-watch-seconds*)
                                    (handler-case (background-sweep!)
                                      ;; serious-condition, as every lab thread (agent.lisp)
                                      (serious-condition (condition)
                                        (format *error-output* "~&prompt-lab background watch: ~a~%" condition)))))
                          :name "prompt-lab background watch")))
  *background-watch-thread*)

;;
;; PUBLIC FILES.  An app's page may show some of its uploaded files to the
;; visitor's browser -- a texture, a skybox, a photo -- by naming them in
;; its public-files input (kinds.lisp).  Each is served at
;; <deployment>/files/<name>, and in the session's preview at
;; <prefix>/app-files?session=<id>&name=<name>; own-file-url gives the
;; address with ?v= the file's hash, so a changed file is a new address and
;; any address may be kept for good.  Closed unless opened: a name the app
;; does not list, a kind outside images and plain text (an SVG can carry
;; script), or an app that lists nothing, answers 404.
;;

(defparameter *public-file-text-types* '("txt" "csv" "md" "json")
  "List of strings. The text files an app may show a browser, by the name's
ending, served as plain text; any other text file is not served.")

(defvar *public-file-shas* (make-hash-table :test #'equal)
  "File path -> (write date . sha256 hex): a file's hash while it is unchanged.")

(defvar *public-file-lock* (bt:make-lock "prompt-lab public files"))

(defun public-file-sha (path)
  "The sha256, in hex, of the file at PATH, kept until the file changes; nil
when there is no such file."
  (let ((date (ignore-errors (file-write-date path)))
        (key (namestring path)))
    (when date
      (let ((kept (bt:with-lock-held (*public-file-lock*) (gethash key *public-file-shas*))))
        (if (and kept (eql (car kept) date))
            (cdr kept)
            (let ((sha (ironclad:byte-array-to-hex-string
                        (ironclad:digest-sequence :sha256 (alexandria:read-file-into-byte-vector path)))))
              (bt:with-lock-held (*public-file-lock*) (setf (gethash key *public-file-shas*) (cons date sha)))
              sha))))))

(defun public-file-type (name octets)
  "The media type file NAME (its bytes OCTETS) is served as, or nil when it is
not served: an image (PNG, JPEG, GIF, WebP), or plain text of
*public-file-text-types*."
  (multiple-value-bind (kind type) (sniff-kind name octets)
    (case kind
      (:image type)
      (:text (and (member (file-name-type name) *public-file-text-types* :test #'equal)
                  "text/plain; charset=utf-8")))))

(defun app-public-files (session)
  "The file names SESSION's web app lists in public-files, or nil."
  (when (and session (eq (session-kind session) :app) (app-defined? session))
    (let ((names (ignore-errors (the-object (make-object (app-symbol session)) public-files))))
      (and (listp names) (remove-if-not #'stringp names)))))

(defun serve-public-file (req ent session folder name)
  "Answer REQ with the file NAME under FOLDER when SESSION's app lists it in
public-files and it is a kind the lab serves; else 404.  Kept for good by
whoever asks (the address carries the hash), named by its hash (ETag), and
never sniffed into another kind."
  (let* ((safe (safe-file-name name))
         (path (and safe (equal safe name) folder (probe-file (merge-pathnames safe folder))))
         (octets (and path (member name (app-public-files session) :test #'string=)
                      (ignore-errors (alexandria:read-file-into-byte-vector path))))
         (type (and octets (public-file-type name octets))))
    (if (null type)
        (refuse req ent net.aserve:*response-not-found* "No such file here.")
        (let ((etag (format nil "\"~a\"" (public-file-sha path))))
          (if (equal (net.aserve:header-slot-value req :if-none-match) etag)
              (net.aserve:with-http-response (req ent :response net.aserve:*response-not-modified*)
                (setf (net.aserve:reply-header-slot-value req :etag) etag)
                (net.aserve:with-http-body (req ent)))
              (net.aserve:with-http-response (req ent :content-type type :format :binary)
                (setf (net.aserve:reply-header-slot-value req :etag) etag
                      (net.aserve:reply-header-slot-value req :cache-control) "public, max-age=31536000, immutable"
                      (net.aserve:reply-header-slot-value req :x-content-type-options) "nosniff")
                (net.aserve:with-http-body (req ent)
                  (write-sequence octets (net.aserve:request-reply-stream req)))))))))

(defun app-files-door (req ent)
  "GET <prefix>/app-files?session=<id>&name=<file>: a file the session's web
app shows, while it is previewed (serve-public-file).  Whoever may open the
session's app may have it, as at the app door."
  (let* ((id (query-value req "session"))
         (session (and (stringp id) (find-session id))))
    (cond ((not (on-app-origin? req)) (refuse req ent net.aserve:*response-not-found* "No such file here."))
          ((not (admitted? req)) (refuse req ent net.aserve:*response-forbidden* "This lab is private."))
          ((or (null session) (not (visible-to? session (or (query-value req "owner")
                                                            (look-token-key session (query-value req "look"))))))
           (refuse req ent net.aserve:*response-not-found* "No such file here."))
          (t (serve-public-file req ent session (the-object (session-shelf session) files-folder)
                                (query-value req "name"))))))

(defun own-file-url-for (package-name name)
  "The address a browser has the uploaded file NAME at, of whatever compiles
into PACKAGE-NAME, with ?v= the start of its hash: a deployment's
<deployment>/files/<name>, a session's <prefix>/app-files?session=..&name=..
while previewed.  Nil when there is no such file.  The page must also list
NAME in its public-files, or the address answers 404."
  (let* ((path (own-file-path package-name name))
         (sha (and path (probe-file path) (public-file-sha path)))
         (session (and sha (own-files-session package-name))))
    (flet ((prefix? (prefix) (and (>= (length package-name) (length prefix))
                                  (string-equal prefix package-name :end2 (length prefix)))))
      (when session
        (cond ((prefix? "pl-deployed-")
               (format nil "~a/files/~a?v=~a" (deployment-path (session-id session)) name (subseq sha 0 8)))
              ((prefix? "pl-replay-") nil)
              (t (format nil "~a/app-files?session=~a&name=~a&v=~a" *url-prefix* (session-id session) name (subseq sha 0 8))))))))

(defmacro own-file-url (name)
  "The address a visitor's browser fetches the uploaded file NAME at, of the
session, deployment or preview this code is compiled in (own-file-url-for):
for an image or text file the page lists in its public-files input."
  `(own-file-url-for ,(package-name *package*) ,name))

;;
;; Assets: files sent for the page (pl-deploy --file), not for the agent.
;; Their names are kept in the session's directory, and pending-attachments
;; (uploads.lisp) leaves them out of the conversation.
;;

(defun assets-file (session)
  (merge-pathnames "assets" (session-directory session)))

(defun asset-names (session)
  "The names of SESSION's files that are assets."
  (let ((file (assets-file session)))
    (and (probe-file file)
         (remove "" (uiop:split-string (uiop:read-file-string file) :separator '(#\Newline)) :test #'string=))))

(defun note-asset! (session name)
  "Count SESSION's file NAME among its assets."
  (unless (member name (asset-names session) :test #'string=)
    (with-open-file (out (assets-file session) :direction :output :if-exists :append :if-does-not-exist :create)
      (write-line name out))))

(defun copy-files-into! (files folder)
  "Make FOLDER hold exactly FILES (uploaded-file objects): a deployment's
copy of its session's files, replaced whole at every deployment."
  (when (probe-file folder)
    (dolist (old (directory (merge-pathnames "*.*" folder)))
      (ignore-errors (delete-file old))))
  (when files
    (ensure-directories-exist folder)
    (dolist (file files)
      (uiop:copy-file (the-object file file-path)
                      (merge-pathnames (the-object file file-name) folder)))))

(defun deploy-files-payload (session)
  "SESSION's uploaded files as a deployment sends them to the private
front: a vector of {name, data}, the bytes in base64."
  (coerce (mapcar #'(lambda (file)
                      (h "name" (the-object file file-name)
                         "data" (uiop:symbol-call :cl-base64 :usb8-array-to-base64-string
                                                  (alexandria:read-file-into-byte-vector (the-object file file-path)))))
                  (session-files session))
          'vector))

(defparameter *deploy-files-caps* '(:files 24 :total 10000000)
  "Plist. The most files a deployment carries, and their bytes in all.  The
command line's file door counts against these; a session's own uploads,
which a deploy from the sheet carries, stay under its upload caps
(*upload-caps*).  The bytes, base64, must fit the front's deploy door.")

(defun decode-deploy-files (files)
  "FILES, as deploy-files-payload sends them.  Values: a list of (name .
octets), or nil and the reason when they are not what a deployment may
carry."
  (let ((files (coerce (or files #()) 'list)) (total 0) (decoded nil))
    (cond ((> (length files) (getf *deploy-files-caps* :files))
           (values nil (format nil "A deployment carries at most ~a files." (getf *deploy-files-caps* :files))))
          (t
           (dolist (file files (values (nreverse decoded) nil))
             (let* ((name (and (hash-table-p file) (gethash "name" file)))
                    (data (and (hash-table-p file) (gethash "data" file)))
                    (octets (and (stringp data)
                                 (ignore-errors (uiop:symbol-call :cl-base64 :base64-string-to-usb8-array data)))))
               (cond ((not (and (stringp name) (equal (safe-file-name name) name)))
                      (return (values nil "A file's name is not one a deployment keeps.")))
                     ((null octets)
                      (return (values nil (format nil "The file ~a did not arrive whole." name))))
                     ((> (incf total (length octets)) (getf *deploy-files-caps* :total))
                      (return (values nil (format nil "A deployment's files may have ~a in all."
                                                  (size-label (getf *deploy-files-caps* :total))))))
                     (t (push (cons name octets) decoded)))))))))

(defun write-deploy-files! (files folder)
  "Make FOLDER hold exactly FILES, a list of (name . octets)."
  (when (probe-file folder)
    (dolist (old (directory (merge-pathnames "*.*" folder)))
      (ignore-errors (delete-file old))))
  (when files
    (ensure-directories-exist folder)
    (dolist (file files)
      (with-open-file (out (merge-pathnames (car file) folder) :direction :output
                                                               :if-exists :supersede
                                                               :element-type '(unsigned-byte 8))
        (write-sequence (cdr file) out)))))

(defun deployed-for-viewer (name)
  "The running deployment NAME for the viewer: a deployed model opens to
everyone."
  ;; the deployment's door metered the run and sends the visitor here;
  ;; a deployment whose hosting is spent (deployment-stopped?) shows nothing
  (and *deployments?* (deployment-record name) (not (deployment-stopped? name)) (ensure-deployed name)))

(defun deployed-for-download (name format owner-key)
  "The running deployment NAME for the download door, when the visitor may
have its file in FORMAT."
  (let ((record (and *deployments?* (deployment-record name))))
    (and record (deployment-admits? record format owner-key) (ensure-deployed name))))


;;
;; The books.  One line per payment, appended: what was paid, the house's
;; fee and the owner's share at the deployment's own terms, and the
;; engine and Lisp it ran on.  The gate calls for a line when it has
;; settled a payment; nothing here takes money.
;;

(defun revenue-file () (monocle:revenue-file (lab-house)))

(defun book-revenue! (name gross-cents &rest keys &key reference toll test? (card-cents 0))
  "Book a payment of GROSS-CENTS to deployment NAME in the lab's books
(monocle:book-revenue!, which says what each argument is).  Returns the
line booked."
  (declare (ignore reference toll test? card-cents))
  (apply #'monocle:book-revenue! (lab-house) name gross-cents keys))

(defun revenue-lines () (monocle:revenue-lines (lab-house)))

(defun payables (&key tests?)
  "What the books say each author is owed, all time: a list of plists
(:payee :name :payments :payee-cents), one per deployment."
  (monocle:payables (lab-house) :tests? tests?))

(defun earnings (name &key tests?)
  "What deployment NAME has taken, quarter by quarter, the latest first: a
list of plists (:year :quarter :payments :gross-cents :card-cents
:fee-cents :payee-cents)."
  (monocle:earnings (lab-house) name :tests? tests?))

(defun revenue-report (&key year quarter tests?)
  "The books summed by runtime -- the Lisp and the engine (\"gendl\", or
\"solid\" for one with the solids kernel) -- for YEAR and QUARTER (1-4,
UTC) when given: a list of plists (:lisp :engine :payments :gross-cents
:card-cents :fee-cents :fee-before-card-cents :payee-cents), one per
runtime.  Test payments are left out unless TESTS?."
  (monocle:revenue-report (lab-house) :year year :quarter quarter :tests? tests?))


;;
;; The doors.
;;

(defun deployments-off (req ent)
  (refuse req ent net.aserve:*response-not-found* "This lab deploys nothing."))

(defun deploy-door (req ent)
  "POST <prefix>/api/deploy {session, name, payee, title?, blurb?,
pot_percent?, turnstile?, accept_terms?, systems?}: the session's owner deploys what it built, once it charges
for something (monetizable?); answers the deployment.  systems: the
house's own systems its file stands on, where the lab keeps any
(*house-systems*).  Where the lab asks
its texts to be accepted (guards.lisp), accept_terms: true accepts them.  Its source is
closed when the session was opened closed-source.  Where a human check
stands it wants its token."
  (let* ((json (request-json req))
         (session (requested-session req json)))
    (cond ((not *deployments?*) (deployments-off req ent))
          ((null session) (no-such-session req ent))
          ((not (owner-request? req session json)) (not-yours req ent))
          (t (multiple-value-bind (ok? reason)
                 (topup-check! session (gethash "turnstile" json) (client-address req))
               (if (not ok?)
                   (refuse req ent net.aserve:*response-forbidden* "~a" reason)
                   (multiple-value-bind (record reason)
                       (deploy-session! session
                                        :name (gethash "name" json) :title (gethash "title" json)
                                        :blurb (gethash "blurb" json)
                                        :payee (gethash "payee" json)
                                        :pot-percent (gethash "pot_percent" json)
                                        :balance? (eq (gethash "balance" json) t)
                                        :systems (gethash "systems" json)
                                        :accepted (eq (gethash "accept_terms" json) t))
                     (if record
                         (progn
                           (accept-terms! :deploy :session session :address (client-address req) :via "deploy door")
                           (respond-json req ent (deployment-state record :owner? t)))
                         (refuse req ent "~a" reason)))))))))

(defun undeploy-door (req ent)
  "POST <prefix>/api/undeploy {name}, the owner's key in its header: take
the deployment down."
  (let ((json (request-json req)))
    (if (not *deployments?*)
        (deployments-off req ent)
        (multiple-value-bind (ok? reason)
            (undeploy! (and json (gethash "name" json)) (request-owner-key req json))
          (if ok?
              (respond-json req ent (h "ok" t))
              (refuse req ent "~a" reason))))))

;;
;; THE COMMAND LINE (prompt-lab/cli/pl-deploy).  In a private session's lab,
;; which deploys through the private front (*deploy-front*), a model file
;; from the author's own machine is saved and deployed exactly as the
;; sheet's Save and Deploy do it -- write-model, then deploy-session! --
;; under a command-line token the sheet made (private.lisp, COMMAND-LINE
;; TOKENS), which the front checks for this lab's author and the one
;; deployment it names.  The door stands outside the lab's own lock: the
;; token is its key, and it opens nothing but this.
;;
;;   <prefix>/api/cli/deploy   POST, Authorization: Bearer <token>,
;;                             {name, source, title?, blurb?, accept_terms?}
;;

(defvar *cli-sessions* (make-hash-table :test #'equal)
  "Deployment name -> the id of the session the command line saves it in,
for as long as this lab runs.")

(defvar *cli-session-ids* nil
  "The ids of the sessions the command line has opened here, for
cli-session?, under a lock of its own: the archive asks while the
sessions lock may be held.")

(defvar *cli-session-ids-lock* (bt:make-lock "prompt-lab cli session ids"))

(defun cli-session? (session)
  "Whether SESSION is one the command line opened to save a deployment in."
  (let ((id (session-id session)))
    (bt:with-lock-held (*cli-session-ids-lock*)
      (and (member id *cli-session-ids* :test #'equal) t))))

(defun files-kept-at-front? (session)
  "Whether SESSION's files are a deployment's, kept at the private front
with it: a command-line session's in a lab that deploys through the front.
Its archive keeps their manifest, not a second copy (archive-files!): the
author's disk is shared by every session of theirs."
  (and *deploy-front* (cli-session? session)))

(defun defines-app? (source)
  "Whether SOURCE has a (define-object app ...) in it."
  (let ((text (string-downcase source))
        (opener "(define-object"))
    (loop for start = (search opener text) then (search opener text :start2 (1+ start))
          while start
          thereis (let ((i (position-if-not #'(lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                            text :start (+ start (length opener)))))
                    (and i (<= (+ i 3) (length text))
                         (string= "app" text :start2 i :end2 (+ i 3))
                         (or (= (+ i 3) (length text))
                             (member (char text (+ i 3)) '(#\Space #\Tab #\Newline #\Return #\()))
                         t)))))

(defun text-figures (text)
  "Values: TEXT's size in UTF-8 bytes, its lines, its SHA-256 (hex)."
  (values (length (babel:string-to-octets text :encoding :utf-8))
          (+ (count #\Newline text)
             (if (and (plusp (length text)) (char/= (char text (1- (length text))) #\Newline)) 1 0))
          (watch-sha256-hex text)))

(defun model-size-refusal (model)
  "Why MODEL, a deployment's model text, is refused: a sentence saying so,
or nil for a string of 1 to *max-model-characters* characters."
  (cond ((not (and (stringp model) (plusp (length model))))
         "There is no model file to deploy.")
        ((> (length model) *max-model-characters*)
         (format nil "The model file is ~:d characters long, and a deployment takes at most ~:d."
                 (length model) *max-model-characters*))))

(defun cli-session (name address closed?)
  "The session the command line saves deployment NAME in: the one it had,
or a new one that builds a web app (closed source when CLOSED?).  Values:
the session, or nil, the reason and the response."
  (let* ((id (bt:with-lock-held (*sessions-lock*) (gethash name *cli-sessions*)))
         (session (and id (find-session id))))
    (if (and session (eq (session-kind session) :app))
        session
        (multiple-value-bind (session reason response) (open-session! address nil :closed? closed?)
          (when session
            (set-session-kind! session :app)
            (bt:with-lock-held (*cli-session-ids-lock*) (pushnew (session-id session) *cli-session-ids* :test #'equal))
            (log-event session :note "Opened for the command line, to deploy ~a." name)
            (bt:with-lock-held (*sessions-lock*) (setf (gethash name *cli-sessions*) (session-id session))))
          (values session reason response)))))

(defun cli-deploy-door (req ent)
  "POST <prefix>/api/cli/deploy (see THE COMMAND LINE above): the model file
SOURCE saved and deployed as NAME.  Answers {saved, deployment, replaced} --
saved being what the lab holds: bytes, lines, sha256, kind and the
compiler's words -- or {error, saved?}.  FILES, when sent, are the names of
the files the deployment is to hold, each sent first by cli/file (an empty
list: none); KEEP_FILES, or no FILES at all, keeps the deployment's own."
  (let* ((json (request-json req))
         (token (request-bearer req))
         (name (and json (gethash "name" json)))
         (source (and json (gethash "source" json)))
         (files (if (or (null json) (eq (gethash "keep_files" json) t) (not (nth-value 1 (gethash "files" json))))
                    :keep
                    (remove-if-not #'stringp (coerce (or (gethash "files" json) #()) 'list)))))
    (cond
      ((null *deploy-front*)
       (refuse req ent net.aserve:*response-not-found* "This lab takes no deployments from the command line; a private session's lab does."))
      ((null token)
       (refuse req ent net.aserve:*response-unauthorized* "Send the command-line token as an Authorization: Bearer header."))
      ((not (deployment-name? name))
       (refuse req ent "Name the deployment: 3 to 40 lower-case letters, digits and hyphens, a letter first."))
      ((not (and (stringp source) (plusp (length source))))
       (refuse req ent "Send the model file's text."))
      ((model-size-refusal source)
       (refuse req ent "~a" (model-size-refusal source)))
      ((not (defines-app? source))
       (refuse req ent "This file is not a web app: it has no (define-object app ...)."))
      (t
       (multiple-value-bind (answer status) (ignore-errors (front-post "cli-check" (h "cli_token" token "name" name)))
         (if (not (eql status 200))
             (refuse req ent net.aserve:*response-forbidden* "~a"
                     (or (and answer (gethash "error" answer)) "The private front did not answer; try again in a moment."))
             (cli-save-and-deploy! req ent json name source files)))))))

(defun cli-save-and-deploy! (req ent json name source files)
  "cli-deploy-door's work once the front has checked the token: save SOURCE
in the command line's session for deployment NAME, then deploy it with
FILES (:keep, or the names the deployment is to hold)."
  (flet ((field (key) (let ((value (gethash key json))) (and (stringp value) (plusp (length value)) value))))
    (let* ((existing (deployment-record name))
           (closed? (and existing (truthy? (gethash "closed" existing)))))
      (multiple-value-bind (session reason response) (cli-session name (client-address req) closed?)
        (cond
          ((null session) (refuse req ent response "~a" reason))
          ;; claimed, as the model door does: an edit in the same session at the same moment waits
          ((not (claim! session))
           (refuse req ent *response-too-many-requests* "The session this deployment is saved in is busy; try again in a moment."))
          (t
           (multiple-value-bind (blocks error?)
               (unwind-protect (let ((*model-writer* :author)) (write-model (touch session) source))
                 (setf (session-busy? session) nil))
             (let ((text (or (cdr (assoc "text" (first blocks) :test #'string=)) "")))
               (log-event session :reload "From the command line: ~a" text)
               (save-session! session)
               (multiple-value-bind (bytes lines sha) (text-figures (model-body session))
                 (let ((saved (h "bytes" bytes "lines" lines "sha256" sha
                                 "kind" (kind-name (session-kind session)) "text" text
                                 "session" (session-id session)))
                       (missing (and (listp files) (cli-missing-files session files))))
                   (cond
                     (error?
                      (respond-json req ent (h "error" "It did not compile and load as a web app; nothing was deployed." "saved" saved)
                                    net.aserve:*response-bad-request*))
                     ;; the files named for this deploy are sent first, by cli/file
                     (missing
                      (respond-json req ent (h "error" (format nil "Not sent before the deploy: ~{~a~^, ~}." missing) "saved" saved)
                                    net.aserve:*response-bad-request*))
                     (t
                      (when (listp files) (cli-keep-only-files! session files))
                      (multiple-value-bind (record reason)
                          (deploy-session! session :name name
                                                   :files (if (eq files :keep) :keep :session)
                                                   :title (or (field "title") (and existing (gethash "title" existing)))
                                                   :blurb (or (field "blurb") (and existing (gethash "blurb" existing)))
                                                   :payee (and existing (gethash "payee" existing))
                                                   :pot-percent (and existing (gethash "pot_percent" existing))
                                                   :balance? (and existing (truthy? (gethash "balance" existing)))
                                                   :accepted (eq (gethash "accept_terms" json) t))
                        (cond
                          (record
                           (accept-terms! :deploy :session session :address (client-address req) :via "command line")
                           (log-event session :note "Deployed as ~a from the command line." name)
                           (respond-json req ent (h "saved" saved "deployment" (deployment-state record :owner? t)
                                                    "replaced" (if existing t 'yason:false)
                                                    "files" (if (eq files :keep) "kept" (coerce files 'vector)))))
                          (t (respond-json req ent (h "error" reason "saved" saved) net.aserve:*response-bad-request*))))))))))))))))

;;
;; Files from the command line (pl-deploy --file): one a request, into the
;; command line's session for the deployment, ahead of the deploy that
;; names them.  An asset the page shows, so never handed to the agent.
;;

(defun cli-files-folder (session)
  (the-object (session-shelf session) files-folder))

(defun cli-missing-files (session names)
  "Of NAMES, those SESSION does not hold."
  (remove-if #'(lambda (name) (find-file session name)) names))

(defun cli-keep-only-files! (session names)
  "Leave SESSION holding only its files named in NAMES."
  (dolist (file (session-files session))
    (unless (member (the-object file file-name) names :test #'string=)
      (ignore-errors (delete-file (the-object file file-path))))))

(defun cli-file-door (req ent)
  "POST <prefix>/api/cli/file {name, file, data}: the file FILE (DATA, base64)
for deployment NAME, kept in the command line's session ahead of the deploy
that names it, in place of any file of that name.  The command-line token
as for cli/deploy.  Answers {file, bytes, sha256, type} or {error}."
  (let* ((json (request-json req))
         (token (request-bearer req))
         (name (and json (gethash "name" json)))
         (file (and json (gethash "file" json)))
         (data (and json (gethash "data" json)))
         (caps (getf *upload-caps* :paid))
         (octets (and (stringp data) (<= (length data) (* 3/2 (getf caps :bytes)))
                      (ignore-errors (uiop:symbol-call :cl-base64 :base64-string-to-usb8-array data)))))
    (cond
      ((null *deploy-front*)
       (refuse req ent net.aserve:*response-not-found* "This lab takes no deployments from the command line; a private session's lab does."))
      ((null token)
       (refuse req ent net.aserve:*response-unauthorized* "Send the command-line token as an Authorization: Bearer header."))
      ((not (deployment-name? name))
       (refuse req ent "Name the deployment: 3 to 40 lower-case letters, digits and hyphens, a letter first."))
      ((not (and (stringp file) (equal (safe-file-name file) file)))
       (refuse req ent "A file's name is letters, digits, dot, hyphen and underscore, 80 at most."))
      ((null octets)
       (refuse req ent "Send the file whole, base64, at most ~a." (size-label (getf caps :bytes))))
      ((> (length octets) (getf caps :bytes))
       (refuse req ent "~a has ~a; a file may have ~a." file (size-label (length octets)) (size-label (getf caps :bytes))))
      ((null (sniff-kind file octets))
       (refuse req ent "~a is not a kind of file the lab keeps: an image (PNG, JPEG, GIF, WebP), a PDF or a text file (~{~a~^, ~})."
               file *upload-text-types*))
      (t
       (multiple-value-bind (answer status) (ignore-errors (front-post "cli-check" (h "cli_token" token "name" name)))
         (if (not (eql status 200))
             (refuse req ent net.aserve:*response-forbidden* "~a"
                     (or (and answer (gethash "error" answer)) "The private front did not answer; try again in a moment."))
             (let* ((existing (deployment-record name))
                    (closed? (and existing (truthy? (gethash "closed" existing)))))
               (multiple-value-bind (session reason response) (cli-session name (client-address req) closed?)
                 (if (null session)
                     (refuse req ent response "~a" reason)
                     (let* ((others (remove file (session-files session) :key #'(lambda (f) (the-object f file-name)) :test #'string=))
                            (total (+ (length octets) (reduce #'+ (mapcar #'(lambda (f) (the-object f bytes)) others)))))
                       (cond
                         ((>= (length others) (getf *deploy-files-caps* :files))
                          (refuse req ent "A deployment carries at most ~a files." (getf *deploy-files-caps* :files)))
                         ((> total (getf *deploy-files-caps* :total))
                          (refuse req ent "A deployment's files may have ~a in all." (size-label (getf *deploy-files-caps* :total))))
                         (t
                          (let* ((path (merge-pathnames file (cli-files-folder session)))
                                 (tmp (make-pathname :type "tmp" :defaults path)))
                            (ensure-directories-exist path)
                            (with-open-file (out tmp :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
                              (write-sequence octets out))
                            (uiop:rename-file-overwriting-target tmp path)
                            (note-asset! session file)
                            (log-event session :note "From the command line: the file ~a (~a)." file (size-label (length octets)))
                            (respond-json req ent (h "file" file "bytes" (length octets)
                                                     "sha256" (public-file-sha path)
                                                     "type" (or (public-file-type file octets) ""))))))))))))))))

(defun cli-token-ask! (action name)
  "Ask the private front to make (ACTION \"make\") or revoke (\"revoke\") the
command-line token of deployment NAME.  Values: the answer and the status."
  (if *deploy-front*
      (ignore-errors (front-post "cli-token" (h "action" action "name" name)))
      (values nil nil)))

(defun deployments-door (req ent)
  "GET <prefix>/api/deployments: what is deployed on this engine, the
newest first."
  (if (not *deployments?*)
      (deployments-off req ent)
      (respond-json req ent (h "deployments" (map 'vector #'deployment-state (deployment-records))))))

(defun earnings-door (req ent)
  "GET <prefix>/api/earnings?name=<name>, with the owner's key (its header,
or owner=): what the deployment has taken, quarter by quarter -- the
payments, what they cost to take by card, the house's fee and the
author's share, which accumulates through a quarter and is paid out after
it -- and the same for its test payments, apart."
  (let* ((name (query-value req "name"))
         (key (or (request-owner-key req) (query-value req "owner")))
         (record (and *deployments?* (stringp name) (deployment-record name))))
    (cond ((null record) (refuse req ent net.aserve:*response-not-found* "There is no such deployment."))
          ((not (and (stringp key) (equal (gethash "owner" record) key))) (not-yours req ent))
          ;; the amounts are in the lab's unit and named for it: gross_rivets, gross_mites ...
          (t (flet ((quarters (sums)
                      (let ((house (lab-house)))
                        (flet ((amount (sum stem) (or (getf sum (monocle:amount-key house stem)) 0))
                               (field (stem) (monocle:amount-field house stem)))
                          (map 'vector #'(lambda (sum)
                                           (h "year" (getf sum :year) "quarter" (getf sum :quarter)
                                              "payments" (getf sum :payments)
                                              (field "gross") (amount sum :gross)
                                              (field "card") (amount sum :card)
                                              (field "fee") (amount sum :fee)
                                              (field "pot") (amount sum :pot)
                                              (field "yours") (amount sum :payee)))
                               sums)))))
               (let ((real (earnings name))
                     (all (earnings name :tests? t)))
                 (respond-json req ent
                               (h "name" name
                                  "unit" (units)
                                  "fee_percent" (gethash "fee_percent" record)
                                  "pot_percent" (or (gethash "pot_percent" record) 0)
                                  "payee" (gethash "payee" record)
                                  "quarters" (quarters real)
                                  ;; test payments included: no money moved for those
                                  "quarters_with_tests" (quarters all)
                                  "paid_out" "Held through each quarter, and paid out after it once the share owed has reached the house's minimum; a smaller sum carries to the next."))))))))

(defun app-download-entry (app name)
  "The entry of web app APP's downloads whose key is NAME, a string from a
request; nil when the app declares none of that name."
  (and (stringp name)
       (find-if #'(lambda (entry)
                    (let ((key (and (listp entry) (getf entry :key))))
                      (and key (string-equal (string key) name))))
                (let ((downloads (ignore-errors (the-object app downloads))))
                  (and (listp downloads) downloads)))))

(defun app-file-door (req ent)
  "GET <prefix>/app-file?iid=<instance>&format=<name>[&download=<key>]: a
web app's model as a file, as it stands in that visitor's instance of the
app -- the first of its objects, inputs and all (web-app's file-link,
kinds.lisp) -- or, with DOWNLOAD, the objects of the app's downloads entry
of that key, which must be declared and offer the format.  A toll the entry
names, or else the one file-tolls puts on the format (file-toll-key: an
OpenUSD format it does not name, STL's), answers 402 until
this visitor has paid it, and spends a use of the payment.  An entry marked
:cache? of a deployment is kept (*download-cache*, export.lisp) and served
again until the deployment is deployed anew."
  (let* ((iid (query-value req "iid"))
         (app (and (stringp iid)
                   (first (gethash (make-keyword-sensitive iid) gwl::*instance-hash-table*))))
         (app (and app (typep app 'web-app) app))
         (kind (string-downcase (or (query-value req "format") "")))
         (entry (assoc kind (download-formats) :test #'string=))
         (download-name (query-value req "download"))
         (download (and app download-name (app-download-entry app download-name)))
         (formats (and download
                       (mapcar #'(lambda (format) (string-downcase (string format)))
                               (or (getf download :formats) '(:stl)))))
         (key (and app entry
                   (or (and download (getf download :toll))
                       (file-toll-key (the-object app file-tolls) kind))))
         (objects (cond (download (let ((object (getf download :object)))
                                    (remove nil (if (listp object) object (list object)))))
                        (app (let ((first (first (the-object app objects)))) (and first (list first))))))
         (deployment (and app (the-object app deployment-name)))
         (cache-key (and download (getf download :cache?) deployment
                         (list "app-download" deployment (ignore-errors (deployment-stamp deployment))
                               (string-downcase (string (getf download :key))) kind))))
    (cond ((null app)
           (refuse req ent net.aserve:*response-not-found* "This page has expired; open the app again."))
          ((null entry) (refuse req ent "No such download here: ~a." kind))
          ((and download-name (null download))
           (refuse req ent net.aserve:*response-not-found* "This app offers no download of that name."))
          ((and download (not (member kind formats :test #'string=)))
           (refuse req ent "That download is not offered as ~:@(~a~)." kind))
          ((null objects) (refuse req ent "This app shows no model to download."))
          ((and key (not (the-object app (toll-paid? key))))
           (refuse req ent (net.aserve::make-resp 402 "Payment Required")
                   "This file is paid for on the app's page first."))
          (t
           (let ((hit (cached-download cache-key)))
             ;; writing the file runs the model: the author's compute (the
             ;; hosting meter, below); a kept file costs nothing but is not
             ;; served by a paused deployment either
             (when deployment
               (unless (if hit
                           (not (deployment-stopped? deployment))
                           (meter-deployment! deployment :run (deployment-volume deployment)))
                 (return-from app-file-door
                   (refuse req ent net.aserve:*response-service-unavailable* "This app is paused: its hosting is spent."))))
             (let ((file (or (first hit) (download-file-name (uiop:temporary-directory) (third entry))))
                   (fresh? (not hit)))
               (unwind-protect
                    (multiple-value-bind (ok? note)
                        (if hit
                            (values t (second hit))
                            (handler-case
                                (with-time-limit (*render-seconds* "download")
                                  (let ((*package* (symbol-package (the-object app type))))
                                    (cond ((and (string= kind "stl") (mesh-stl-available?))
                                           (write-stl-download objects file))
                                          ((usd-format? kind) (write-usd-download kind objects file))
                                          (t (write-download kind (first objects) file)))))
                              (serious-condition (condition) (values nil (format nil "The model did not write: ~a" condition)))))
                      (cond ((not ok?)
                             (refuse req ent (net.aserve::make-resp 422 "Unprocessable Entity") "~a" note))
                            (t
                             (when (and fresh? cache-key)
                               (setf file (keep-download! cache-key file note)
                                     fresh? nil))
                             (when key (the-object app (use-toll! key)))
                             (net.aserve:with-http-response (req ent :content-type (second entry) :format :binary)
                               (setf (net.aserve:reply-header-slot-value req :content-disposition)
                                     (format nil "attachment; filename=\"~a~@[-~a~].~a\""
                                             (or deployment "prompt-lab-app")
                                             (and download (string-downcase (string (getf download :key))))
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

(defun respond-deployment (req ent text &key (response net.aserve:*response-ok*) (type "text/plain; charset=utf-8")
                                    attachment)
  (net.aserve:with-http-response (req ent :response response :content-type type)
    (setf (net.aserve:reply-header-slot-value req :cache-control) "no-store"
          ;; an author's text is served as the type named here, never as a
          ;; page a browser guessed from its bytes
          (net.aserve:reply-header-slot-value req :x-content-type-options) "nosniff")
    (when attachment
      (setf (net.aserve:reply-header-slot-value req :content-disposition)
            (format nil "attachment; filename=\"~a\"" attachment)))
    (net.aserve:with-http-body (req ent :external-format :utf-8)
      (write-string text net.html.generator:*html-stream*))))

(defun deployment-page (title paragraphs &key back (back-label "Back"))
  "A small page for a deployment that cannot open, or a payment that could
not: TITLE, the PARAGRAPHS, and a way BACK (to the app itself) when
there is one.  Nothing of the house on it but the icon (*deployed-favicon*,
as on the app's own page): the deployment is its author's (the user's
ruling, 2026-10-14)."
  (with-lhtml-string ()
    (:html (:head (:meta :charset "utf-8")
                  (:meta :name "viewport" :content "width=device-width, initial-scale=1")
                  (:link :rel "icon" :href *deployed-favicon*)
                  (:title (esc title)))
           (:body :style "font-family: system-ui, sans-serif; max-width: 36rem; margin: 3rem auto; padding: 0 1rem; line-height: 1.5"
                  (:h1 :style "font-size: 1.4rem" (esc title))
                  (dolist (paragraph paragraphs) (htm (:p (esc paragraph))))
                  (when back (htm (:p (:a :href back (esc back-label)))))))))

;;
;; THE SOURCE PAGE (ruling 95): an open deployment's Corresponding Source, as
;; the GNU AGPL section 13 asks of a program offered over a network -- every
;; component the deployment runs, each with the commit it was loaded from,
;; the model file inline and as a download, at no charge.  The commits are
;; read when this file is LOADED (a checkout pulled later does not change
;; what runs until a restart), from each system's git checkout without a
;; subprocess (or, in a copy without .git such as a hangar VM's, from the
;; COMMIT file the copy was made with); Gendl, built into the image, from
;; GENDL_COMMIT or a COMMIT file beside the image's Gendl, else its build
;; number, said as such.
;;

(defparameter *component-repositories*
  '((:prompt-lab "The prompt lab" "https://github.com/genworks/demos")
    (:demos-common "demos-common" "https://github.com/genworks/demos")
    (:monocle "Monocle" "https://gitlab.common-lisp.net/clo/monocle")
    (:gendl "Gendl" "https://gitlab.common-lisp.net/gendl/gendl"))
  "List of (system label repository) for the source page.")

(defun git-head-commit (directory)
  "The commit checked out in the git repository holding DIRECTORY, read from
its .git (a directory, or a worktree's gitdir file), or nil."
  (ignore-errors
   (labels ((read-line-of (file) (with-open-file (in file :if-does-not-exist nil)
                                   (and in (string-trim '(#\Space #\Return #\Newline) (or (read-line in nil) "")))))
            (git-dir (dir)
              (loop for d = (uiop:ensure-directory-pathname dir) then (uiop:pathname-parent-directory-pathname d)
                    for dot = (merge-pathnames ".git" d)
                    repeat 12
                    do (cond ((uiop:directory-exists-p (uiop:ensure-directory-pathname dot))
                              (return (uiop:ensure-directory-pathname dot)))
                             ((probe-file dot)
                              (let ((line (read-line-of dot)))
                                (when (and line (eql 0 (search "gitdir: " line)))
                                  (return (uiop:ensure-directory-pathname (subseq line 8)))))))
                    until (equal d (uiop:pathname-parent-directory-pathname d)))))
     (let* ((dir (git-dir directory))
            (head (and dir (read-line-of (merge-pathnames "HEAD" dir)))))
       (cond ((null head) nil)
             ((eql 0 (search "ref: " head))
              (let ((ref (subseq head 5)))
                (or (read-line-of (merge-pathnames ref dir))
                    ;; a packed ref
                    (with-open-file (in (merge-pathnames "packed-refs" dir) :if-does-not-exist nil)
                      (and in (loop for line = (read-line in nil) while line
                                    when (let ((space (position #\Space line)))
                                           (and space (string= ref (string-trim '(#\Return) (subseq line (1+ space))))))
                                      return (subseq line 0 (position #\Space line))))))))
             (t head))))))

(defun copied-commit (directory)
  "The commit a COPY of a checkout records -- a COMMIT file at its root, as
the hosted rootfs writes one where it leaves .git behind -- found walking
up from DIRECTORY, or nil."
  (ignore-errors
   (loop for d = (uiop:ensure-directory-pathname directory) then (uiop:pathname-parent-directory-pathname d)
         repeat 4
         do (let ((text (ignore-errors (uiop:read-file-string (merge-pathnames "COMMIT" d)))))
              (when (and (stringp text) (plusp (length (string-trim '(#\Space #\Newline #\Return) text))))
                (return (string-trim '(#\Space #\Newline #\Return) text))))
         until (equal d (uiop:pathname-parent-directory-pathname d)))))

(defun gendl-commit ()
  "Gendl's commit as loaded: the HEAD of the checkout it was loaded from,
where it was loaded from one (a dev room's mounted tree, whose commit the
image's own record would misname); else as the image records it --
GENDL_COMMIT, else a COMMIT file beside the image's Gendl -- as (values
commit nil); else its build number as (values nil build)."
  (let ((checkout (ignore-errors
                   (let ((system (asdf:find-system :gendl nil)))
                     (and system (git-head-commit (asdf:system-source-directory system))))))
        (env (uiop:getenv "GENDL_COMMIT"))
        (file (ignore-errors (uiop:read-file-string "/opt/gendl/COMMIT"))))
    (cond (checkout (values checkout nil))
          ((and (stringp env) (plusp (length env))) (values (string-trim '(#\Space #\Newline) env) nil))
          ((and (stringp file) (plusp (length file))) (values (string-trim '(#\Space #\Newline #\Return) file) nil))
          (t (values nil (let ((v (find-symbol (string '#:*gendl-version*) :gendl)))
                           (and v (boundp v) (princ-to-string (symbol-value v)))))))))

(defparameter *image-commits-files* '("/opt/gendl/COMMITS" "/opt/genworks-gdl/COMMITS")
  "Where an image lists the repositories built into it, one line each:
name commit branch origin.")

(defparameter *image-commits-shown* '("quicklisp")
  "The repositories of an image's COMMITS the source page lists: the
bundled libraries' tree.  An image may record more (a build's every
checkout); those are not the page's to name.")

(defparameter *public-origin-hosts* '("gitlab.common-lisp.net" "github.com")
  "Hosts whose https addresses the source page links; an origin anywhere
else (a private forge, an ssh address) is shown as name and commit only.")

(defparameter *origin-mirrors* nil
  "Alist (origin . public address): a repository an image was built from
where it is private, and the public mirror carrying the same commits.  The
source page links the mirror for an origin that begins with the key (a
trailing .git ignored).  Empty until a mirror exists, so the page never
links an address that does not answer.")

(defun public-repository (origin)
  "Where the source page may send a reader for ORIGIN: its public mirror
(*origin-mirrors*), else ORIGIN itself when it is an https address on a
public host, else nil."
  (when (stringp origin)
    (flet ((bare (address) (if (and (> (length address) 4) (string= ".git" address :start2 (- (length address) 4)))
                               (subseq address 0 (- (length address) 4))
                               address)))
      (or (cdr (find-if #'(lambda (entry) (eql 0 (search (bare (car entry)) (bare origin)))) *origin-mirrors*))
          (and (some #'(lambda (host) (eql 0 (search (format nil "https://~a/" host) origin)))
                     *public-origin-hosts*)
               origin)))))

(defun image-commits ()
  "The repositories the image records beside Gendl (its COMMITS file) that
the source page shows -- those named in *image-commits-shown* --
as plists (:label :repository :commit), the repository only where it has
a public address (public-repository: a mirror, or a public host).
Gendl itself, and the checkouts the lab lists of its own, are left to
component-commits; anything else an image records is not the page's."
  (let ((text (some #'(lambda (file) (ignore-errors (uiop:read-file-string file))) *image-commits-files*)))
    (when (stringp text)
      (loop for line in (uiop:split-string text :separator '(#\Newline))
            for fields = (remove "" (uiop:split-string (string-trim '(#\Space #\Return #\Tab) line)
                                                        :separator '(#\Space #\Tab))
                                 :test #'string=)
            for (name commit nil origin) = fields
            when (and name commit (member name *image-commits-shown* :test #'string-equal))
              collect (list :label name :commit commit :repository (public-repository origin))))))

(defun component-commits ()
  "Each component of a deployment, a plist (:label :repository :commit
:build), as loaded: the lab's own list, then what the image records
beside Gendl (the bundled libraries' tree)."
  (append
   (mapcar #'(lambda (entry)
               (destructuring-bind (system label repository) entry
                 (if (eq system :gendl)
                     (multiple-value-bind (commit build) (gendl-commit)
                       (list :label label :repository repository :commit commit :build build))
                     (list :label label :repository repository
                           :commit (let ((dir (ignore-errors (asdf:system-source-directory system))))
                                     (and dir (or (git-head-commit dir) (copied-commit dir))))))))
           *component-repositories*)
   (image-commits)))

(defvar *loaded-commits* nil
  "The components' commits as this image loaded them (component-commits,
set at load), for the source page.")

(setq *loaded-commits* (ignore-errors (component-commits)))

(defun deployment-source-package (name)
  "The live package of open deployment NAME, built when it is not running
(ensure-deployed, the author's compute as at the deployment's own door);
nil for a stopped deployment and for one that no longer builds.  Only a
copy ensure-deployed answers for is read: a package a failed or unfinished
build left behind is not the deployment."
  (let ((deployed (and (not (deployment-stopped? name)) (ensure-deployed name))))
    (and deployed (find-package (session-package-name deployed)))))

(defun source-page (name record &key view file-param symbol-param)
  "The dual-mode source browser page of open deployment NAME (RECORD)."
  (let* ((file (merge-pathnames "model.lisp" (deployment-directory name)))
         (body (file-model-body file))
         (title (gethash "title" record))
         (kind (gethash "kind" record))
         (symbols-view? (string-equal (or view "") "symbols"))
         (package (and symbols-view? (deployment-source-package name))))
    (render-source-browser-page
     :name name
     :title title
     :body body
     :sha256 (watch-sha256-hex body)
     :commits *loaded-commits*
     :back-url (deployment-url name)
     :base-path (format nil "~a/source" (deployment-path name))
     :kind kind
     :package package
     :view view
     :file-param file-param
     :symbol-param symbol-param)))

(defun deployed-door (req ent)
  "GET <prefix>/d/<name>: the deployment, for whoever may use it -- a web
app as its own page, a model in the viewer.  <prefix>/d/<name>/source: an
open deployment's model file.  <prefix>/d/<name>/<door>, for the doors
of *deployment-doors*: the deployment's own side doors -- its booths
paid and the way back from Stripe, its files, hosting bought for it --
the same functions as <prefix>/<door>, under the deployment's address
(deployment-door-url)."
  (let* ((path (net.uri:uri-path (net.aserve:request-uri req)))
         (prefix (format nil "~a/d/" *url-prefix*))
         (rest (if (and (> (length path) (length prefix)) (string= prefix path :end2 (length prefix)))
                   (subseq path (length prefix))
                   ""))
         (slash (position #\/ rest))
         (name (subseq rest 0 slash))
         (what (and slash (string-right-trim "/" (subseq rest (1+ slash)))))
         (owner-key (query-value req "owner"))
         (record (and *deployments?* (deployment-record name))))
    (cond ((null record)
           (respond-deployment req ent (deployment-page "Nothing is deployed here" (list "There is no deployment of that name here."))
                         :response net.aserve:*response-not-found* :type "text/html; charset=utf-8"))
          ((equal what "source")
           (cond ((truthy? (gethash "closed" record))
                  (respond-deployment req ent "This deployment's source is closed." :response net.aserve:*response-not-found*))
                 ;; the model file itself, as a download
                 ((equal (query-value req "download") "model")
                  (respond-deployment req ent
                                      (format nil ";; ~a -- deployed from the prompt lab at ~a.~%;; GNU Affero General Public License, version 3 or later.~%~%~a"
                                              (gethash "title" record) (deployment-url name)
                                              (file-model-body (merge-pathnames "model.lisp" (deployment-directory name))))
                                      :attachment (format nil "~a.lisp" name)))
                 ;; raw virtual module / .asd file (strictly whitelist-checked against parsed files)
                 ((and (query-value req "file")
                       (member (query-value req "raw") '("1" "true" "yes") :test #'string-equal))
                  (let* ((relpath (query-value req "file"))
                         (body (file-model-body (merge-pathnames "model.lisp" (deployment-directory name))))
                         (parsed (parse-deployment-files name body
                                                         :title (gethash "title" record)
                                                         :kind (gethash "kind" record)))
                         (content (lookup-deployment-virtual-file parsed relpath)))
                    (if content
                        (let ((dl? (member (query-value req "download") '("1" "true" "yes") :test #'string-equal))
                              (slash (position #\/ relpath :from-end t)))
                          (respond-deployment req ent content
                                              :type "text/plain; charset=utf-8"
                                              :attachment (when dl? (if slash (subseq relpath (1+ slash)) relpath))))
                        (respond-deployment req ent "File not found." :response net.aserve:*response-not-found*))))
                 ;; the dual-mode source browser: System & Files + Symbols From Memory
                 (t (respond-deployment req ent
                                        (source-page name record
                                                     :view (query-value req "view")
                                                     :file-param (query-value req "file")
                                                     :symbol-param (query-value req "symbol"))
                                        :type "text/html; charset=utf-8"))))
          ;; a problem with the page, the payment or the author: the way
          ;; to the house, named here and nowhere on the page itself
          ((equal what "report")
           (respond-deployment req ent
                               (deployment-page (format nil "Report a problem with ~a" (gethash "title" record))
                                                (list (format nil "This page is hosted for its author by the service at ~a.  A problem with the page, a payment or a download: write to ~a, naming the page (~a) and what happened."
                                                              (or (ignore-errors (app-origin-host name)) "this address") *contact-address* (deployment-url name))
                                                      "A fault in the service's own code can be reported on its issue tracker: github.com/genworks/demos/issues.")
                                                :back (deployment-url name) :back-label "Back to the page")
                               :type "text/html; charset=utf-8"))
          ;; the deployment as an installable app (app.lisp)
          ((equal what "manifest.webmanifest")
           (deployment-manifest-door req ent name record))
          ;; a file the app shows a browser (PUBLIC FILES)
          ((and what (> (length what) 6) (string= "files/" what :end2 6))
           (let ((deployed (and (equal (gethash "kind" record) "app") (on-app-origin? req name)
                                (not (deployment-stopped? name)) (ensure-deployed name))))
             (if deployed
                 (serve-public-file req ent deployed (merge-pathnames "files/" (deployment-directory name)) (subseq what 6))
                 (respond-deployment req ent "Not found." :response net.aserve:*response-not-found*))))
          ;; the deployment's side doors under its own address
          ((and what (assoc what *deployment-doors* :test #'string=))
           (funcall (cdr (assoc what *deployment-doors* :test #'string=)) req ent))
          ((and what (plusp (length what)))
           (respond-deployment req ent "Not found." :response net.aserve:*response-not-found*))
          ;; a deployed web app is served on the apps' own origin only
          ((and (equal (gethash "kind" record) "app") (not (on-app-origin? req name)))
           (to-app-origin req ent name))
          (t
           (let ((deployed (ensure-deployed name)))
             (cond ((null deployed)
                    (respond-deployment req ent (deployment-page (gethash "title" record) (list "This deployment no longer builds on this host.  Its owner can deploy it again."))
                                  :response net.aserve:*response-internal-server-error* :type "text/html; charset=utf-8"))
                   ;; the page instance's own address carries the request's
                   ;; query, and d=<name> in it is how an instance that has
                   ;; expired finds its way back here (lab-session-recovery)
                   ((and (eq (session-kind deployed) :app) (app-defined? deployed)
                         (not (equal (query-value req "d") name)))
                    (net.aserve:with-http-response (req ent :response net.aserve:*response-found*)
                      (setf (net.aserve:reply-header-slot-value req :location)
                            (format nil "~a?d=~a~@[&owner=~a~]" (deployment-path name) name owner-key))
                      (net.aserve:with-http-body (req ent))))
                   ;; the run is the author's compute, metered against the
                   ;; deployment's hosting; spent, the deployment pauses (below)
                   ((not (meter-deployment! name :run (model-volume deployed)))
                    (paused-page req ent record (deployment-stopped? name)))
                   ((and (eq (session-kind deployed) :app) (app-defined? deployed))
                    (touch deployed)
                    ;; the instance knows which deployment it serves: its
                    ;; tollbooths book to it (kinds.lisp)
                    (gwl-make-object req ent (format nil "~s" (app-symbol deployed))
                                     ;; and the visitor's purse, from its cookie, so the booths can say the balance
                                     :make-object-args (list :deployment-name name
                                                             :purse-id (request-purse req name))))
                   (t
                    (touch deployed)
                    (net.aserve:with-http-response (req ent :response net.aserve:*response-found*)
                      (setf (net.aserve:reply-header-slot-value req :location)
                            (format nil "~a/viewer?deployed=~a~@[&owner=~a~]" *url-prefix* name
                                    (and (deployment-priced? record) owner-key)))
                      (net.aserve:with-http-body (req ent))))))))))

;;
;; A toll paid through the gate (*toll-provider* :stripe).  The booth is
;; a form (kinds.lisp, toll-button) that POSTs to <prefix>/toll-pay: the
;; door has Monocle open the payment at the gate's Connect door -- a
;; Checkout Session on the platform, the author's account the
;; destination and the name on the customer's statement -- and sends the
;; visitor to Stripe's page.  Back at <prefix>/toll-return the grant is
;; given only when the gate says the payment settled, which it knows from
;; Stripe's webhook, never from the visitor's return; the line is booked
;; then, with the card cost the charge's balance transaction reports, the
;; engine and the fee at the deployment's terms.  A visitor who paid and
;; never came back is booked by the sweep (sweep-toll-payments!, on the
;; reaper's thread), which asks the gate what is paid and unbooked for
;; this lab.
;;
;; The author's side: at deploy the payee email must have a Stripe
;; account of the author's own, made and onboarded through the gate
;; (author-account, the connect door); its id goes into the deployment's
;; record as connect_account, which the lab never serves.
;;

(defun gate-ask (door plist)
  "Ask the gate's side DOOR with PLIST (string keys and values): Monocle's
way in (lab-house's gate).  Values: the answer, a hash table, and the
status."
  (gate-post door (apply #'h plist)))

(defun request-origin (req)
  "The scheme and host the visitor's browser used, as the proxies
forwarded them: \"https://host\"."
  (flet ((header (value) (and (stringp value) (plusp (length value)) value)))
    (format nil "~a://~a"
            (or (header (net.aserve:header-slot-value req :x-forwarded-proto)) "http")
            (or (header (net.aserve:header-slot-value req :x-cyclops-forwarded-host))
                (header (net.aserve:header-slot-value req :host))
                "localhost"))))

(defun redirect-to (req ent url)
  (net.aserve:with-http-response (req ent :response net.aserve:*response-found*)
    (setf (net.aserve:reply-header-slot-value req :location) url)
    (setf (net.aserve:reply-header-slot-value req :cache-control) "no-store")
    (net.aserve:with-http-body (req ent))))

(defun toll-app (req)
  "The web app instance the request's iid= names, with the toll its key=
names: values (app key toll); or nil and the reason."
  (let* ((iid (query-value req "iid"))
         (app (and (stringp iid)
                   (first (gethash (make-keyword-sensitive iid) gwl::*instance-hash-table*))))
         (key-name (query-value req "key"))
         (toll (and app (typep app 'web-app) (stringp key-name)
                    (find key-name (the-object app tolls)
                          :key #'(lambda (toll) (and (listp toll) (string (getf toll :key))))
                          :test #'string-equal))))
    (cond ((or (null app) (not (typep app 'web-app)))
           (values nil "This page has expired; open the app again."))
          ((null toll) (values nil "No such toll here."))
          ((null (the-object app deployment-name))
           (values nil "This is the app's own preview: nothing is charged here."))
          (t (values app (getf toll :key) toll)))))

(defun sweep-toll-payments! ()
  "Book the toll payments the gate has settled for this lab that the books
lack (a visitor who paid and never came back), and tell the gate; a pack
refunded or disputed empties its purse (take-back-refunded-packs!).  The
lines booked.  Nothing without the :stripe provider."
  (when (eq *toll-provider* :stripe)
    (let ((lines (monocle:settle-unbooked! (lab-house))))
      (ignore-errors (take-back-refunded-packs! lines))
      lines)))

;;
;; The terms at the gate.  A deployment served in a machine of its own
;; runs its author's code there, and that machine opens its tolls; so the
;; gate charges at the terms THIS lab registered (monocle
;; register-deployment!), never at what the machine sends.  The lab
;; registers when it deploys and takes down, and its whole set again at
;; its start and every *register-sweep-seconds* on the reaper's thread;
;; the private front does the same for its root.  Only a lab holding the
;; registrar's token registers (*gate-registrar-token-file*), and only the
;; runtime that keeps the books.
;;

(defun registers? () (and *books?* (registrar-token) t))

(defun register-deployment! (name)
  "Register deployment NAME's terms at the gate; nothing where this lab
registers nothing.  A refusal is logged and the deploy stands: the next
sweep tries again."
  (when (registers?)
    (multiple-value-bind (ok why) (ignore-errors (monocle:register-deployment! (lab-house) name))
      (unless ok (format *error-output* "~&prompt-lab: terms of ~a not registered: ~a~%" name why))
      ok)))

(defun deregister-deployment! (name)
  (when (registers?)
    (ignore-errors (monocle:deregister-deployment! (lab-house) name))))

(defvar *registered-at* (make-hash-table :test #'equal)
  "Lab name -> when its whole set of terms was last registered.")

(defvar *registered-at-lock* (bt:make-lock "prompt-lab terms registered"))

(defun register-deployments! (&key force?)
  "Register the terms of every deployment of this lab (the house as it
stands: the private front binds its own) at the gate, replacing what the
gate held for it, when *register-sweep-seconds* have passed since the last
time or FORCE?.  Answers the number registered, or nil."
  (when (registers?)
    (let ((lab (deployment-lab-name)) (now (get-universal-time)))
      (when (or force? (>= (- now (bt:with-lock-held (*registered-at-lock*) (gethash lab *registered-at* 0)))
                                 *register-sweep-seconds*))
        (multiple-value-bind (count why) (ignore-errors (monocle:register-deployments! (lab-house)))
          (cond (count (bt:with-lock-held (*registered-at-lock*) (setf (gethash lab *registered-at*) now)))
                (t (format *error-output* "~&prompt-lab: terms of ~a not registered: ~a~%" lab why)))
          count)))))

(defun author-account (email &key create? return-url refresh-url)
  "The author's Stripe account for EMAIL, from the gate's connect door
(made when CREATE? and there is none).  Values: the account's id or nil,
an onboarding URL when the gate gave one (RETURN-URL and REFRESH-URL
asked for it), whether it is ready to be paid (details submitted and
charges enabled), and the reason when it is not.  A private session asks
through its front (*deploy-front*), which relays the gate's answer: the
gate's connect door answers its registrar alone."
  (multiple-value-bind (answer status)
      (let ((object (h "email" email
                       "create" (if create? t 'yason:false)
                       "return_url" (or return-url "")
                       "refresh_url" (or refresh-url "")
                       "lab" (monocle:house-lab-name (lab-house)))))
        (if *deploy-front* (front-post "connect" object) (gate-post "connect" object)))
    (let* ((account (and answer (gethash "account" answer)))
           (url (and answer (let ((url (gethash "url" answer)))
                              (and (stringp url) (plusp (length url)) url))))
           (ready? (and answer (eq (gethash "details_submitted" answer) t)
                        (eq (gethash "charges_enabled" answer) t))))
      (cond ((eql status 404)
             (values nil nil nil "No Stripe account for that address yet: set up payouts first."))
            ((not (and (eql status 200) (stringp account)))
             (values nil nil nil (or (ignore-errors (gethash "message" (gethash "error" answer)))
                                     "The gate did not answer about payouts; try again in a moment.")))
            (ready? (values account url t nil))
            (t (values account url nil "Payouts are not set up yet: finish Stripe's onboarding first."))))))

(defun connect-door (req ent)
  "POST <prefix>/api/connect {session, email, turnstile?}: the session's
owner sets up payouts -- the gate finds or makes their Stripe account for
EMAIL and answers an onboarding link.  Answers {account, ready, url,
email, reason}.  A lab without the :stripe provider answers 404."
  (let* ((json (request-json req))
         (session (requested-session req json))
         (email (and json (gethash "email" json))))
    (cond ((not (eq *toll-provider* :stripe))
           (refuse req ent net.aserve:*response-not-found* "This lab takes no card payments."))
          ((null session) (no-such-session req ent))
          ((not (owner-request? req session json)) (not-yours req ent))
          ((not (and (stringp email) (find #\@ email) (> (length email) 5)))
           (refuse req ent "Say your email address."))
          (t (multiple-value-bind (ok? reason)
                 (topup-check! session (gethash "turnstile" json) (client-address req))
               (if (not ok?)
                   (refuse req ent net.aserve:*response-forbidden* "~a" reason)
                   (let ((back (page-url req session)))
                     (multiple-value-bind (account url ready? why)
                         (author-account email :create? t
                                               :return-url (concatenate 'string back "&connect=1")
                                               :refresh-url (concatenate 'string back "&connect=refresh"))
                       (respond-json req ent (h "account" (or account "")
                                                "ready" (if ready? t 'yason:false)
                                                "url" (or url "")
                                                "email" email
                                                "reason" (or why "")))))))))))

;;
;; The upstream licensor's view of what accrues to it from the hosted
;; applications (step 8 of the Monetize build): the lab's books through
;; monocle:upstream-report, under RATES the house keeps in a private
;; file -- nothing of the arithmetic is in this repository -- behind a
;; token of its own, so the licensor's reader needs no lab password.
;; `<prefix>/api/royalty?token=` answers JSON, `<prefix>/royalty?token=`
;; a page; without the files both answer 404.  The books are this
;; host's; a house with several hosts reads each.
;;

(defvar *royalty-rates-file* nil
  "String or nil. The file holding the licensor's rates as monocle:upstream-report
reads them, a plist (:percent :lisp-match :attribution :minimum); set by
the stack's init, read at every request.  Nil: no royalty view here.")

(defvar *royalty-token-file* nil
  "String or nil. The file whose first line is the token that opens the
royalty view (token= on the query, or X-Prompt-Lab-Royalty).  Nil: no
royalty view here.")

(defun royalty-rates ()
  "The rates plist, read from *royalty-rates-file*; nil without one."
  (and (stringp *royalty-rates-file*)
       (ignore-errors
        (with-open-file (in *royalty-rates-file* :if-does-not-exist nil)
          (and in (let ((*read-eval* nil))
                    (let ((plist (read in nil nil)))
                      (and (consp plist) (evenp (length plist)) plist))))))))

(defun royalty-token ()
  (and (stringp *royalty-token-file*)
       (ignore-errors
        (with-open-file (in *royalty-token-file* :if-does-not-exist nil)
          (and in (let ((line (read-line in nil nil)))
                    (and (stringp line) (plusp (length (string-trim " " line))) (string-trim " " line))))))))

(defun royalty-admits? (req)
  (let ((token (royalty-token))
        (given (or (query-value req "token") (net.aserve:header-slot-value req :x-prompt-lab-royalty))))
    (and token (stringp given) (string= token given))))

(defun royalty-report (&key tests?)
  "The licensor's report from this host's books under the private rates;
nil without rates."
  (let ((rates (royalty-rates)))
    (and rates (monocle:upstream-report (lab-house) rates :tests? tests?))))

(defun dollars-of (units)
  "UNITS of the lab's unit as money, two places."
  (money-text (* units *unit-cents*)))

(defun royalty-door (req ent)
  "GET <prefix>/api/royalty?token=<token>[&tests=1]: the licensor's share
quarter by quarter, as JSON; 404 without the rates or the token."
  (cond ((not (and (royalty-rates) (royalty-token)))
         (refuse req ent net.aserve:*response-not-found* "No royalty view here."))
        ((not (royalty-admits? req))
         (refuse req ent net.aserve:*response-forbidden* "This view opens only with its token."))
        (t (let ((report (royalty-report :tests? (equal (query-value req "tests") "1"))))
             (respond-json req ent
                           (h "unit" (units) "cents_per_unit" *unit-cents*
                              "percent" (getf report :percent)
                              "other_half" (getf report :other-half)
                              "quarters" (map 'vector
                                              #'(lambda (q)
                                                  (h "year" (getf q :year) "quarter" (getf q :quarter)
                                                     "share" (getf q :share) "rounded" (getf q :rounded)
                                                     "carried_in" (getf q :carried-in) "payable" (getf q :payable)
                                                     "carried_out" (getf q :carried-out)
                                                     "rows" (map 'vector
                                                                 #'(lambda (row)
                                                                     (h "lisp" (getf row :lisp) "engine" (getf row :engine)
                                                                        "licensed" (if (getf row :licensed?) t 'yason:false)
                                                                        "payments" (getf row :payments) "refunds" (getf row :refunds)
                                                                        "base" (getf row :base) "attributable" (getf row :attributable)
                                                                        "share" (getf row :share)))
                                                                 (getf q :rows))))
                                              (getf report :quarters))))))))

(defun royalty-page (req ent)
  "GET <prefix>/royalty?token=<token>[&tests=1]: the same, as a page for
the licensor's reader."
  (cond ((not (and (royalty-rates) (royalty-token)))
         (respond-deployment req ent (deployment-page "Nothing here" (list "There is no royalty view on this host."))
                             :response net.aserve:*response-not-found* :type "text/html; charset=utf-8"))
        ((not (royalty-admits? req))
         (respond-deployment req ent (deployment-page "Not yours" (list "This page opens only with its token."))
                             :response net.aserve:*response-forbidden* :type "text/html; charset=utf-8"))
        (t
         (let* ((tests? (equal (query-value req "tests") "1"))
                (report (royalty-report :tests? tests?))
                (minimum (or (getf (royalty-rates) :minimum) 0)))
           (respond-deployment
            req ent
            (with-lhtml-string ()
              (:html (:head (:meta :charset "utf-8")
                            (:meta :name "viewport" :content "width=device-width, initial-scale=1")
                            (:link :rel "icon" :href *deployed-favicon*)
                            (:title "Hosted applications: the royalty accruing")
                            (:style "body{font-family:system-ui,sans-serif;max-width:60rem;margin:2rem auto;padding:0 1rem;line-height:1.45}table{border-collapse:collapse;margin:.5rem 0 1rem}th,td{border-bottom:1px solid #ddd;padding:.3rem .6rem;text-align:right}th:first-child,td:first-child,th:nth-child(2),td:nth-child(2){text-align:left}.muted{color:#666}"))
                     (:body
                      (:h1 :style "font-size:1.4rem" "Hosted applications: the royalty accruing")
                      (:p :class "muted"
                          (fmt "This host's books, read ~a.  The base is the house's fee before its share of the card cost, net of refunds and disputes; the share is ~a% of what is attributable, summed over each quarter and rounded once; a quarter under ~a is carried into the next.  Amounts in ~a (~a)."
                               (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time) 0)
                                 (declare (ignore s)) (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d UTC" y mo d h m))
                               (getf report :percent) (dollars-of minimum) (units) (dollars-of 1))
                          (when tests? (htm " " (:b "Test payments are included on this page."))))
                      (dolist (q (getf report :quarters))
                        (htm (:h2 :style "font-size:1.1rem;margin:1.2rem 0 .3rem" (fmt "~a Q~a" (getf q :year) (getf q :quarter)))
                             (:table
                              (:thead (:tr (:th "Runtime") (:th "Engine") (:th "Payments") (:th "Refunds") (:th "Base") (:th "Attributable") (:th "Share")))
                              (:tbody
                               (dolist (row (getf q :rows))
                                 (htm (:tr (:td (esc (getf row :lisp)))
                                           (:td (esc (getf row :engine)))
                                           (:td (fmt "~d" (getf row :payments)))
                                           (:td (fmt "~d" (getf row :refunds)))
                                           (:td (str (dollars-of (getf row :base))))
                                           (:td (if (getf row :licensed?) (str (dollars-of (getf row :attributable))) (htm (:span :class "muted" "no part"))))
                                           (:td (if (getf row :licensed?) (str (dollars-of (getf row :share))) (htm (:span :class "muted" "none")))))))))
                             (:p (fmt "Share for the quarter ~a, rounded ~a; carried in ~a; "
                                      (dollars-of (getf q :share)) (dollars-of (getf q :rounded)) (dollars-of (getf q :carried-in)))
                                 (if (plusp (getf q :payable))
                                     (htm (:b (fmt "payable ~a" (dollars-of (getf q :payable)))))
                                     (htm (fmt "carried out ~a" (dollars-of (getf q :carried-out))))))))
                      (:p :class "muted" (fmt "Not attributed of the licensed runtimes' fees, all time (the other half): ~a." (dollars-of (getf report :other-half))))
                      (:p :class "muted" "Runtimes the licensor has no part in are summed the same way and shown with no share."))))
            :type "text/html; charset=utf-8")))))

;;
;; THE HANGAR'S FEED (2026-10-22).  A hangar on another host (the fleet's
;; placement: balaram flies suzie's deployments) mirrors this lab's
;; deployed root through two doors, outside the lock and behind a token
;; of their own (*hangar-token-file*, as the royalty view's): the list of
;; this engine's deployments with a STAMP that changes when one is
;; deployed again, and one deployment's record and model file.  The
;; hangar fetches what is new or changed, drops what is gone, and flies
;; the rest (basilisk/firecracker/hangar/hangar-init).  Closed-source
;; deployments travel too: the hangar is the house's, not the public's.
;;

(defvar *hangar-token-file* nil
  "String or nil. The file whose first line is the token a hangar carries
to this lab's feed doors (X-Prompt-Lab-Hangar, or token= on the query).
Nil: no feed here.")

(defun hangar-token ()
  (and (stringp *hangar-token-file*)
       (ignore-errors
        (with-open-file (in *hangar-token-file* :if-does-not-exist nil)
          (and in (let ((line (read-line in nil nil)))
                    (and (stringp line) (plusp (length (string-trim " " line))) (string-trim " " line))))))))

(defun hangar-admits? (req)
  (let ((token (hangar-token))
        (given (or (query-value req "token") (net.aserve:header-slot-value req :x-prompt-lab-hangar))))
    (and token (stringp given) (string= token given))))

(defun deployment-stamp (name)
  "A short text that changes whenever deployment NAME is deployed again:
the record's deployed time and the model file's write date and length --
and once more when a record from before keys is given its key at the gate
(-k), so the hangar takes the record up again and its machine holds it."
  (let* ((record (deployment-record name))
         (file (merge-pathnames "model.lisp" (deployment-directory name)))
         (date (or (ignore-errors (file-write-date file)) 0))
         (length (or (ignore-errors (with-open-file (in file :element-type '(unsigned-byte 8)) (file-length in))) 0)))
    (format nil "~a-~a-~a~:[~;-k~]" (or (and record (gethash "deployed" record)) 0) date length
            (and record (monocle:record-gate-key record)))))

(defun hangar-deployments-door (req ent)
  "GET <prefix>/api/hangar/deployments, the hangar's token: this engine's
deployments -- name, kind, title, closed, deployed, stamp -- and the
lab's name and engine.  404 without a token file, 403 without the token."
  (cond ((not (hangar-token)) (refuse req ent net.aserve:*response-not-found* "No hangar feed here."))
        ((not (hangar-admits? req)) (refuse req ent net.aserve:*response-forbidden* "The feed opens only with its token."))
        (t (respond-json req ent
                         (h "lab" (deployment-lab-name) "engine" (engine-name)
                            "deployments" (map 'vector
                                                #'(lambda (record)
                                                    (let ((name (gethash "name" record)))
                                                      (h "name" name "kind" (gethash "kind" record)
                                                         "title" (gethash "title" record)
                                                         "closed" (if (truthy? (gethash "closed" record)) t 'yason:false)
                                                         "deployed" (gethash "deployed" record)
                                                         "stamp" (deployment-stamp name))))
                                                (deployment-records)))))))

(defun hangar-deployment-door (req ent)
  "GET <prefix>/api/hangar/deployment?name=<name>, the hangar's token: the
deployment's record (deployment.json as the lab keeps it) and its model
file's text, with the stamp."
  (let* ((name (query-value req "name"))
         (record (and (stringp name) (deployment-name? name) (deployment-record name)))
         (file (and record (merge-pathnames "model.lisp" (deployment-directory name)))))
    (cond ((not (hangar-token)) (refuse req ent net.aserve:*response-not-found* "No hangar feed here."))
          ((not (hangar-admits? req)) (refuse req ent net.aserve:*response-forbidden* "The feed opens only with its token."))
          ((not (and record file (probe-file file))) (refuse req ent net.aserve:*response-not-found* "There is no such deployment."))
          (t (respond-json req ent
                           (h "name" name "stamp" (deployment-stamp name)
                              "record" (or (read-record (merge-pathnames "deployment.json" (deployment-directory name))) record)
                              "model" (uiop:read-file-string file :external-format :utf-8)))))))

;;
;; HOSTING METERED AGAINST THE AUTHOR (step 9 of the Monetize build;
;; the user's point of 2026-10-14: a busy app with a free tier of its
;; own is what neither the revenue share nor an idle-stop covers).  A
;; deployment's compile (ensure-deployed) and every run -- a visit to an
;; app or a model, a download -- are measured by symbol volume as a
;; session's are (meter.lisp) and reported to the gate's host-meter
;; door, which books them against the deployment's hosting: the month's
;; free allowance first, then the credits bought for it.  When the gate
;; refuses, the deployment PAUSES: its page is the begging page, which
;; offers hosting -- bought from the house in one Checkout (the gate's
;; host-topup, the house's own sale; host-confirm credits it) by its
;; author, or anyone -- and the stop is lifted.  The gate's
;; stopped-since date is what the un-hosting rule counts from; nothing
;; here un-hosts.  A gate without the door, or none, meters nothing and
;; the deployment runs on.
;;

(defvar *stopped* (make-hash-table :test #'equal)
  "Deployment name -> the gate's hosting answer when it last refused, so
the page can say what is left; cleared when it serves again.")

;; deployed apps' request threads store here: locked, as every table a
;; request thread changes
(defvar *stopped-lock* (bt:make-lock "prompt-lab stopped deployments"))

(defun note-stopped! (name answer)
  "Deployment NAME refused by the gate with ANSWER, or (ANSWER nil) served again."
  (bt:with-lock-held (*stopped-lock*)
    (if answer (setf (gethash name *stopped*) answer) (remhash name *stopped*))))

(defun deployment-lab-name () (monocle:house-lab-name (lab-house)))

(defun hosting-ask (door name &rest plist)
  "Ask the gate's hosting DOOR about deployment NAME with PLIST, naming the
lab and the deployment and carrying the deployment's key, which a gate
that registers keys wants from whatever speaks for it.  Values as
gate-post's."
  (gate-post door (apply #'h "lab" (deployment-lab-name) "deployment" name
                         (append plist (monocle:deployment-key-plist (lab-house) name)))))

(defun meter-deployment! (name kind symbols)
  "Report to the gate that deployment NAME did KIND (:compile or :run)
over SYMBOLS symbols, against its author's hosting.  Values: true when
served -- or when there is nothing to meter, or no gate to meter it --
and nil with the gate's answer (a hash table) when the hosting is spent,
so the caller pauses the deployment."
  (if (or (not *hosting-meter?*) (not (integerp symbols)) (zerop symbols))
      t
      (handler-case
          (multiple-value-bind (json status)
              (hosting-ask "host-meter" name
                           "kind" (string-downcase (symbol-name kind))
                           "symbols" symbols "engine" (engine-name))
            (cond ((eql status 429)
                   (note-stopped! name (or json (h)))
                   (values nil json))
                  (t (note-stopped! name nil) t)))
        (error () t))))

(defun deployment-stopped? (name) (bt:with-lock-held (*stopped-lock*) (gethash name *stopped*)))

(defun deployment-volume (name)
  "The symbol volume of the running deployment NAME's model file: what a
run of it is metered at; 0 when it is not running."
  (let ((deployed (bt:with-lock-held (*deployed-lock*) (gethash name *deployed*))))
    (if deployed (model-volume deployed) 0)))

(defun hosting-balance (name)
  "The deployment's hosting as the gate says it, a hash table, or nil."
  (ignore-errors
   (multiple-value-bind (json status) (hosting-ask "host-balance" name)
     (and (eql status 200) (hash-table-p json) json))))

(defun hosting-offers (balance)
  "The packs of hosting the gate sells, (cents . credits) pairs, from a
balance answer; nil when it names none."
  (let ((amounts (and balance (coerce (or (gethash "topup_amounts" balance) #()) 'list)))
        (credits (and balance (coerce (or (gethash "topup_credits" balance) #()) 'list))))
    (loop for cents in amounts for n in (or credits amounts) collect (cons cents n))))

(defun paused-page (req ent record &optional balance)
  "The page a paused deployment answers: what is spent, and how to add
hosting for it."
  (let* ((name (gethash "name" record))
         (title (or (gethash "title" record) name))
         (balance (or balance (hosting-balance name)))
         (offers (hosting-offers balance)))
    (respond-deployment
     req ent
     (with-lhtml-string ()
       (:html (:head (:meta :charset "utf-8")
                     (:meta :name "viewport" :content "width=device-width, initial-scale=1")
                     (:link :rel "icon" :href *deployed-favicon*)
                     (:title (esc (format nil "~a is paused" title))))
              (:body :style "font-family: system-ui, sans-serif; max-width: 36rem; margin: 3rem auto; padding: 0 1rem; line-height: 1.5"
                     (:h1 :style "font-size: 1.4rem" (esc (format nil "~a is paused" title)))
                     (let ((due (and balance (gethash "minimum_due" balance))))
                       (if (and (realp due) (plusp due) (not (truthy? (gethash "dues_carried" balance))))
                           ;; a closed app's monthly minimums unpaid (rulings 49, 61): paid exactly, here
                           (htm (:p (esc (format nil "Its monthly minimum in platform fees was not met~@[ (to ~a)~]: ~a is due.  It runs again once that is paid."
                                                 (gethash "minimum_month" balance) (money-text due))))
                                (:form :method "post" :action (deployment-door-url name "host-settle")
                                       (:input :type "hidden" :name "deployed" :value name)
                                       (:button :type "submit" :style "font:inherit;cursor:pointer;padding:.3rem .8rem"
                                                (esc (format nil "Pay what is due: ~a" (money-text (max due 50)))))))
                           (htm (:p "Its hosting allowance for the month, and what was added for it, are spent: it runs again when hosting is added."))))
                     (when balance
                       (htm (:p :style "color: #666"
                                (esc (format nil "This month: ~a of ~a free credits used; ~a bought credits left."
                                             (round (or (gethash "free_used" balance) 0)) (or (gethash "free_credits" balance) 0)
                                             (round (or (gethash "credits" balance) 0)))))))
                     ;; hosting does not settle dues: no packs while dues stop it
                     (when (and offers
                                (not (let ((due (and balance (gethash "minimum_due" balance))))
                                       (and (realp due) (plusp due) (not (truthy? (gethash "dues_carried" balance)))))))
                       (htm (:p "Add hosting for it:")
                            (:p (dolist (offer offers)
                                  (htm (:form :method "post" :action (deployment-door-url name "host-topup") :style "display:inline;margin-right:.6rem"
                                              (:input :type "hidden" :name "deployed" :value name)
                                              (:input :type "hidden" :name "amount_cents" :value (format nil "~d" (car offer)))
                                              (:button :type "submit" :style "font:inherit;cursor:pointer;padding:.3rem .8rem"
                                                       (esc (format nil "~:d credits for ~a" (cdr offer) (money-text (car offer)))))))))))
                     (:p :style "color: #666" "Hosting credits pay for the compute its visitors use, and keep until they are used."))))
     :response net.aserve:*response-service-unavailable*
     :type "text/html; charset=utf-8")))

(defun host-topup-door (req ent)
  "POST <prefix>/host-topup (form: deployed, amount_cents): buy hosting
for a deployment at the gate and go to Stripe's page."
  (let* ((name (query-value req "deployed"))
         (record (and (stringp name) *deployments?* (deployment-record name)))
         (amount (let ((a (query-value req "amount_cents"))) (and a (ignore-errors (parse-integer a :junk-allowed t)))))
         (origin (request-origin req)))
    (cond ((null record) (refuse req ent net.aserve:*response-not-found* "There is no such deployment."))
          ((not (integerp amount)) (refuse req ent "Say how much."))
          (t
           (multiple-value-bind (answer status)
               (hosting-ask "host-topup" name
                            "title" (or (gethash "title" record) name)
                            "amount_cents" amount
                            "success_url" (format nil "~a~a?deployed=~a" origin (deployment-door-url name "host-return") name)
                            "cancel_url" (format nil "~a~a" origin (deployment-path name)))
             (let ((url (and answer (gethash "url" answer))))
               (if (and (eql status 200) (stringp url))
                   (redirect-to req ent url)
                   (respond-deployment req ent
                                       (deployment-page "Hosting could not be bought"
                                                        (list (or (ignore-errors (gethash "message" (gethash "error" answer)))
                                                                  "The gate did not answer; try again in a moment."))
                                                        :back (deployment-path name) :back-label (format nil "Back to ~a" (or (gethash "title" record) name)))
                                       :response net.aserve:*response-service-unavailable*
                                       :type "text/html; charset=utf-8"))))))))

(defun host-settle-door (req ent)
  "POST <prefix>/host-settle (form: deployed): pay exactly what a closed
deployment's unpaid monthly minimums come to, at the gate (its
host-settle, the house's own sale), and go to Stripe's page; back at the
return door the dues are settled and the app runs again."
  (let* ((name (query-value req "deployed"))
         (record (and (stringp name) *deployments?* (deployment-record name)))
         (origin (request-origin req)))
    (if (null record)
        (refuse req ent net.aserve:*response-not-found* "There is no such deployment.")
        (multiple-value-bind (answer status)
            (hosting-ask "host-settle" name
                         "title" (or (gethash "title" record) name)
                         "success_url" (format nil "~a~a?deployed=~a&settle=1" origin (deployment-door-url name "host-return") name)
                         "cancel_url" (format nil "~a~a" origin (deployment-path name)))
          (let ((url (and answer (gethash "url" answer))))
            (if (and (eql status 200) (stringp url))
                (redirect-to req ent url)
                (respond-deployment req ent
                                    (deployment-page "The minimum could not be paid"
                                                     (list (or (ignore-errors (gethash "message" (gethash "error" answer)))
                                                               "The gate did not answer; try again in a moment."))
                                                     :back (deployment-path name) :back-label (format nil "Back to ~a" (or (gethash "title" record) name)))
                                    :response net.aserve:*response-service-unavailable*
                                    :type "text/html; charset=utf-8")))))))

(defun host-return-door (req ent)
  "GET <prefix>/host-return?deployed=&checkout=[&settle=1]: back from
Stripe; the gate credits the deployment's hosting -- or, with settle, its
unpaid minimums -- once, and the deployment runs again."
  (let* ((name (query-value req "deployed"))
         (record (and (stringp name) *deployments?* (deployment-record name)))
         (checkout (query-value req "checkout")))
    (cond ((null record) (refuse req ent net.aserve:*response-not-found* "There is no such deployment."))
          ((not (payment-id? checkout)) (refuse req ent "No checkout named."))
          (t
           (multiple-value-bind (answer status)
               (hosting-ask "host-confirm" name "checkout" checkout)
             (let ((outcome (and answer (gethash "outcome" answer))))
               (when (member outcome '("credited" "already") :test #'equal)
                 (note-stopped! name nil))
               ;; the sale into the books: hosting bought on a licensed
               ;; runtime counts toward the licensor's base
               (when (equal outcome "credited")
                 (book-hosting-line! name checkout answer))
               (respond-deployment
                req ent
                (deployment-page (cond ((and (query-value req "settle") (member outcome '("credited" "already") :test #'equal))
                                        "The monthly minimum is paid")
                                       ((equal outcome "credited") "Hosting added")
                                       ((equal outcome "already") "Hosting was already added")
                                       ((equal outcome "unpaid") "The payment has not completed yet")
                                       ((equal outcome "expired") "The checkout expired unpaid")
                                       (t "Hosting could not be confirmed"))
                                 (list (cond ((and (query-value req "settle") (member outcome '("credited" "already") :test #'equal))
                                              (format nil "~a runs again." (or (gethash "title" record) name)))
                                             ((member outcome '("credited" "already") :test #'equal)
                                              (format nil "~a has ~a hosting credits now and runs again."
                                                      (or (gethash "title" record) name) (round (or (gethash "credits" answer) 0))))
                                             (t (or (and answer (gethash "text" answer)) (format nil "The gate answered ~a." status)))))
                                 :back (deployment-path name) :back-label (format nil "Open ~a" (or (gethash "title" record) name)))
                :type "text/html; charset=utf-8")))))))

(defun book-hosting-line! (name checkout answer)
  "Book the gate's word that hosting was bought for deployment NAME -- the
host-confirm ANSWER, outcome credited, for CHECKOUT (or a row of the
gate's host-pending list of credited purchases not yet booked) -- as a
line of kind hosting in the books (monocle book-hosting!): the whole
amount the house's, the card cost the gate's estimate, the credits
bought; then the gate is told (host-booked), so its list leaves it out.
Hosting bought on a licensed runtime counts toward the licensor's base
at the engine's attribution (the user's ruling, 2026-10-15: Allegro or
not is the test, the engine only the fraction).  Nothing booked when
the answer names no amount, nor on a runtime that keeps no books
(*books?*): the lab's sweep books it then.  A reference the books hold
already is not booked twice."
  (let ((amount (gethash "amount_cents" answer)))
    (when (and *books?* (realp amount) (plusp amount))
      (handler-case
          (let ((reference (let ((intent (gethash "intent" answer)))
                             (if (stringp intent) (format nil "stripe:~a" intent) (format nil "checkout:~a" checkout)))))
            (unless (monocle:booked? (lab-house) reference)
              (monocle:book-hosting! (lab-house) name (/ amount *unit-cents*)
                                     :card (/ (or (gethash "card_cents" answer) 0) *unit-cents*)
                                     :credits (gethash "credits_bought" answer)
                                     :reference reference))
            (gate-post "host-booked" (h "lab" (deployment-lab-name) "deployment" name "checkout" checkout))
            t)
        (error (condition) (format *error-output* "~&prompt-lab: hosting for ~a not booked: ~a~%" name condition) nil)))))

;;
;; A CLOSED deployment's monthly minimum (the user's rulings 49 and 61,
;; 2026-11-12).  A closed app hosted here brings the house at least the
;; gate's minimum (closed-minimum-cents, from its rates) in FEES a calendar
;; month, or what the house set for it ("minimum_cents", $0 included); an
;; open one owes none (ruling 44).  Once a month, for the month just
;; ended, its fees are reckoned from the books -- the fee the house keeps,
;; net of refunds and disputes, real payments only -- and what fell short is
;; told to the gate's host-minimum as that month's due, with the
;; deployment's author.  The gate keeps the dues: a monetizing author's
;; are carried, the app running on, up to the gate's limits; anyone
;; else's, or past those, stop the hosting until paid -- exactly, at the
;; paused page's 'Pay what is due' (the gate's host-settle).  A deployment
;; its dues have kept paused *closed-dues-takedown-days* is taken down
;; (sweep-unpaid-dues!): its code stays its author's and is wiped here.  A
;; deployment made during the month reckoned is not reckoned.  On the
;; reaper's thread where the books are kept, and the private front's
;; sweeper.
;;

(defun deployment-minimum (record)
  "The monthly minimum in cents of fees RECORD's deployment owes, or nil: a
closed deployment's own, else the gate's (closed-minimum-cents); an open
one, none."
  (when (truthy? (gethash "closed" record))
    (let ((own (gethash "minimum_cents" record)))
      (if (realp own) own (closed-minimum-cents)))))

(defun deployment-fees-cents (name from to)
  "The fees the house kept on deployment NAME from FROM to before TO, net of
refunds and disputes, real payments only, in cents."
  (let ((field (monocle::amount-field (lab-house) "fee"))
        (sum 0))
    (dolist (line (monocle:revenue-lines (lab-house)) sum)
      (let ((at (gethash "time" line)))
        (when (and (equal (gethash "name" line) name)
                   (not (truthy? (gethash "test" line)))
                   (or (monocle::payment-line? line) (monocle::refund-line? line))
                   (realp at) (<= from at) (< at to))
          (incf sum (* (or (gethash field line) 0) *unit-cents*)))))))

(defun minimums-file ()
  (merge-pathnames (format nil "minimums-reckoned-~a.txt" (engine-name)) *deployed-root*))

(defun reckon-closed-minimums! (&key (now (get-universal-time)) force?)
  "For the calendar month before NOW's, once (FORCE? again): each closed
deployment whose fees fell short of its minimum is told to the gate's
host-minimum with the shortfall as that month's due, and its author.  The
month reckoned is kept beside the books, so a restart does not reckon it
twice.  Answers the (name . due-cents) pairs the gate took."
  (when (and *deployments?* *books?*)
    (multiple-value-bind (s m h d month year) (decode-universal-time now 0)
      (declare (ignore s m h d))
      (let* ((prev-year (if (= month 1) (1- year) year))
             (prev-month (if (= month 1) 12 (1- month)))
             (key (format nil "~4,'0d-~2,'0d" prev-year prev-month))
             (from (encode-universal-time 0 0 0 1 prev-month prev-year 0))
             (to (encode-universal-time 0 0 0 1 month year 0))
             (file (minimums-file))
             (done (ignore-errors (string-trim '(#\Space #\Newline) (uiop:read-file-string file)))))
        (unless (and (not force?) (equal done key))
          ;; a month reckoned without the gate's minimum would be written down
          ;; as done with nothing reckoned: without it, the month waits
          (let ((reported nil) (failed (null (closed-minimum-cents))))
            (dolist (record (deployment-records))
              (let ((name (gethash "name" record))
                    (minimum (deployment-minimum record))
                    (deployed (gethash "deployed" record))
                    (author (let ((a (gethash "author" record))) (and (wallet-id? a) a))))
                (when (and (stringp name) (realp minimum) (plusp minimum) (realp deployed) (< deployed from))
                  (let ((due (ceiling (max 0 (- minimum (deployment-fees-cents name from to))))))
                    (when (plusp due)
                      (multiple-value-bind (answer status)
                          (ignore-errors (apply #'hosting-ask "host-minimum" name "due_cents" due "month" key
                                                (and author (list "author" author))))
                        (declare (ignore answer))
                        (if (eql status 200)
                            (push (cons name due) reported)
                            (setq failed t))))))))
            ;; a gate that did not take one is asked again at the next pass
            (unless failed
              (ensure-directories-exist file)
              (write-text-file key file))
            (nreverse reported)))))))

(defvar *dues-swept* 0 "When sweep-unpaid-dues! last asked the gate.")

(defun sweep-unpaid-dues! (&key (now (get-universal-time)) force?)
  "Once a day (FORCE? now): every closed deployment the gate says its dues
have kept paused *closed-dues-takedown-days* or more is taken down -- its
code stays its author's, and is wiped here -- and the house is told.
Answers the names taken down."
  (when (and *deployments?* *books?* (or force? (> (- now *dues-swept*) 86400)))
    (setq *dues-swept* now)
    (let ((down nil))
      (dolist (record (deployment-records))
        (let ((name (gethash "name" record)))
          (when (and (stringp name) (deployment-minimum record))
            (multiple-value-bind (answer status) (ignore-errors (hosting-ask "host-balance" name))
              (let ((due (and (eql status 200) (hash-table-p answer) (gethash "minimum_due" answer)))
                    (since (and (hash-table-p answer) (gethash "stopped_since" answer))))
                (when (and (realp due) (plusp due) (not (truthy? (gethash "dues_carried" answer)))
                           (realp since) (plusp since)
                           (> (- now since) (* *closed-dues-takedown-days* 86400)))
                  (bt:with-lock-held (*deploy-lock*)
                    (drop-deployed! name)
                    (monocle:delete-deployment! (lab-house) name)
                    (deregister-deployment! name))
                  (ignore-errors
                   (gate-post "alert" (h "title" "Prompt lab: a closed app taken down for unpaid dues"
                                         "text" (format nil "~a (~a lab): paused ~d days for ~a of unpaid monthly minimums; taken down, its code wiped here."
                                                        name (engine-name) (floor (- now since) 86400) (money-text due))
                                         "priority" "default" "tags" "wastebasket")))
                  (push name down)))))))
      (nreverse down))))

(defun ask-gate-payouts! (&key (now (get-universal-time)) force?)
  "Once a calendar month (FORCE? again): ask the gate to pay its authors
their month -- cyclops's connect-payouts door pays each author's account
whose available balance reaches the gate's minimum ($25), the rest waiting
for a later month (ruling 79: Stripe charges the platform $2 for each month
an account is paid, and a payout's own fee) -- where this lab takes tolls by
card.  The gate runs the pass once a month whoever asks; the month asked is
kept beside the books, so a restart does not ask again, and a gate that did
not answer is asked at the next pass.  Answers the gate's record (a hash
table) or nil."
  (when (and *deployments?* *books?* (eq *toll-provider* :stripe))
    (multiple-value-bind (s m h d month year) (decode-universal-time now 0)
      (declare (ignore s m h d))
      (let* ((key (format nil "~4,'0d-~2,'0d" year month))
             (file (merge-pathnames (format nil "payouts-asked-~a.txt" (engine-name)) *deployed-root*))
             (done (ignore-errors (string-trim '(#\Space #\Newline) (uiop:read-file-string file)))))
        (unless (and (not force?) (equal done key))
          (multiple-value-bind (answer status) (ignore-errors (gate-post "connect-payouts" (h) :seconds 120))
            (when (eql status 200)
              (ensure-directories-exist file)
              (write-text-file key file)
              answer)))))))

(defun set-deployment-minimum! (name cents)
  "The house sets deployment NAME's own monthly minimum to CENTS (0 waives
it), or back to the default with nil.  Answers the record, or nil."
  (bt:with-lock-held (*deploy-lock*)
    (let ((record (and (deployment-name? name) (deployment-record name))))
      (when record
        (if (realp cents)
            (setf (gethash "minimum_cents" record) cents)
            (remhash "minimum_cents" record))
        (monocle:save-record! (lab-house) record)
        record))))

(defun house-minimum-door (req ent)
  "POST <prefix>/api/house/minimum?name=<deployment>&cents=<n|default>, a
house door (guards.lisp THE HOUSE'S DOORS): a closed deployment's own monthly
minimum, $0 included, or back to the house's default."
  (let* ((name (query-value req "name"))
         (given (query-value req "cents"))
         (cents (cond ((equal given "default") nil)
                      (t (ignore-errors (parse-integer (or given ""))))))
         (refusal (house-door-refusal req)))
    (cond (refusal (refuse req ent (first refusal) "~a" (second refusal)))
          ((not (or (equal given "default") (and (integerp cents) (>= cents 0))))
           (refuse req ent "Say cents=N (0 or more) or cents=default."))
          (t (let ((record (set-deployment-minimum! name cents)))
               (if record
                   (respond-json req ent (h "name" name "minimum_cents" (deployment-minimum record)
                                            "closed" (if (truthy? (gethash "closed" record)) t 'yason:false)))
                   (refuse req ent net.aserve:*response-not-found* "There is no deployment ~a here." name)))))))

(defun sweep-hosting! ()
  "Confirm the hosting checkouts the gate still holds pending for this lab
and older than ten minutes -- a buyer who paid and never came back --
crediting and booking as the return door does; an unpaid one stays
pending until Stripe expires it.  And book the purchases the gate has
credited that nobody booked: those confirmed by a runtime that keeps no
books (*books?* nil, a hosted application in a machine of its own).  On
the reaper's thread.  Nothing without the meter, a gate without the
door, or a runtime without books."
  (when (and *hosting-meter?* *books?*)
    (multiple-value-bind (answer status) (ignore-errors (gate-post "host-pending" (h "lab" (deployment-lab-name))))
      (when (and (eql status 200) (hash-table-p answer))
        (dolist (row (coerce (or (gethash "pending" answer) #()) 'list))
          (let ((name (gethash "deployment" row))
                (checkout (gethash "checkout" row))
                (opened (gethash "opened" row)))
            (when (and (stringp name) (stringp checkout) (realp opened)
                       (> (- (get-universal-time) opened) 600))
              (multiple-value-bind (confirm status)
                  (hosting-ask "host-confirm" name "checkout" checkout)
                (when (and (eql status 200) (hash-table-p confirm) (equal (gethash "outcome" confirm) "credited"))
                  (note-stopped! name nil)
                  (book-hosting-line! name checkout confirm))))))
        ;; credited elsewhere, booked here
        (dolist (row (coerce (or (gethash "unbooked" answer) #()) 'list))
          (let ((name (gethash "deployment" row))
                (checkout (gethash "checkout" row)))
            (when (and (stringp name) (stringp checkout) (deployment-record name))
              (book-hosting-line! name checkout row))))))))
