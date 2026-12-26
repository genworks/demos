;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :prompt-lab)

;;
;; What a session builds: a geometry model (the object named MODEL, shown
;; in the viewer -- the lab as it always was, and the default), or a web
;; app (the object named APP, a GWL page served at an address of its own,
;; which may hold a MODEL and show it).  The visitor's switch beside the
;; prompt says which; the kind goes with each prompt and the session keeps
;; the last one.  It picks the agent's brief (agent.lisp) and its tools
;; (tools.lisp), and opens the session's package to GWL's symbols.
;;

(defparameter *kinds* '(:model :app)
  "List of keywords. What this lab offers to build, the default first:
:model, a geometry model, and :app, a GWL web app.  With one kind the
page shows no switch.")

(defparameter *kind-labels*
  '(:model "Geometry model"
    :app "Web app"
    :project "Your project")
  "Plist, kind -> what the page's switch calls it.")

(defun default-kind () (or (first *kinds*) :model))

(defun kind-name (kind) (string-downcase (symbol-name kind)))

(defun recorded-kind (name)
  "The kind a record names (\"app\", \"project\", \"model\"), whether or not
this lab offers it now; :model for anything else.  A :project session is
one that opened a visitor's project (project.lisp): never offered on the
page's switch, so not in *kinds*."
  (cond ((equal name "app") :app)
        ((equal name "project") :project)
        (t :model)))

(defun kind-label (kind) (or (getf *kind-labels* kind) (kind-name kind)))

(defun parse-kind (name)
  "The kind this lab offers that NAME (a string or a keyword) names, or
nil.  Compared, never interned: the name comes from a request."
  (and (or (stringp name) (keywordp name))
       (find name *kinds* :test #'string-equal)))

(defun kinds-state ()
  "The kinds as the config door reports them."
  (map 'vector #'(lambda (kind) (h "kind" (kind-name kind) "label" (kind-label kind))) *kinds*))

;; Kept beside the session struct rather than in it, like its lock: a
;; reload that adds a slot strands the sessions already in the table.
;; Keyed by the package's name, which a session, a replay of it and a
;; thumbnail's scratch build each have their own.
(defvar *session-kinds* (make-hash-table :test #'equal)
  "Package name -> the kind of the session, replay or scratch build there.")

(defvar *kinds-lock* (bt:make-lock "prompt-lab kinds"))

(defun session-kind (session)
  (or (bt:with-lock-held (*kinds-lock*)
        (gethash (session-package-name session) *session-kinds*))
      (default-kind)))

(defun set-session-kind! (session kind)
  "Make SESSION one that builds KIND.  A web app's source names GWL's
symbols bare, so its package is opened to them first."
  (when (eq kind :app)
    (open-package-to-gwl! (session-package session)))
  (bt:with-lock-held (*kinds-lock*)
    (setf (gethash (session-package-name session) *session-kinds*) kind))
  kind)

(defun forget-session-kind! (session)
  (bt:with-lock-held (*kinds-lock*)
    (remhash (session-package-name session) *session-kinds*)))


;;
;; A session's package is made like gdl-user (session.lisp).  A web app
;; wants what a GWL package has besides: GWL itself, the HTML generators
;; and the web server's names.  The package made by gwl:define-package
;; is the pattern; the session's own package is brought up to it in
;; place, so the model already written there stays.
;;

(defun gwl-package-pattern ()
  (or (find-package :pl-app-pattern)
      (progn (eval `(gwl:define-package :pl-app-pattern))
             (find-package :pl-app-pattern))))

(defun open-package-to-gwl! (package)
  "Have PACKAGE use every package a GWL package uses.  A symbol of its own
that would clash with one coming in gives way: the source that named it is
compiled again with the new meaning, and GDL's messages are keywords."
  (let* ((pattern (gwl-package-pattern))
         (missing (set-difference (package-use-list pattern) (package-use-list package))))
    (when missing
      (dolist (used missing)
        (do-external-symbols (symbol used)
          (multiple-value-bind (own status) (find-symbol (symbol-name symbol) package)
            (when (and (member status '(:internal :external))
                       (not (eq own symbol))
                       (not (member own (package-shadowing-symbols package))))
              (unintern own package)))))
      ;; what the pattern shadows with a symbol of its own (define-package)
      (shadow (loop for symbol in (package-shadowing-symbols pattern)
                    when (eq (symbol-package symbol) pattern)
                      collect (symbol-name symbol))
              package)
      (use-package missing package))
    package))


;;
;; The web app: the object named APP in the session package.
;;

(defun app-symbol (session)
  (find-symbol (image-case "APP") (session-package session)))

(defun app-defined? (session)
  (let ((symbol (ignore-errors (app-symbol session))))
    (and symbol (find-class symbol nil) t)))

(defun built-symbol (session)
  "The symbol of what SESSION is building: APP for a web app, else MODEL."
  (if (eq (session-kind session) :app) (app-symbol session) (model-symbol session)))

(defun built-name (session)
  (if (eq (session-kind session) :app) "APP" "MODEL"))

(defparameter *form-submit-script*
  "<script>document.addEventListener('submit',function(e){var f=e.target,a=(f&&f.getAttribute&&f.getAttribute('action'))||'';if(/(^|\\/)answer(\\?|$)/.test(a)){e.preventDefault();var el=document.activeElement;if(el&&f.contains(el)&&el.blur){el.blur();}}},true);</script>"
  "String.  What every web app's page carries in its head: a form of gwl's
(with-form-string, whose action is the classic form door) is never
submitted by the browser itself -- Enter in a lone field would post it --
since its fields already go by gdlAjax as they change; the field in hand
is let go (blur) so a value not yet sent goes now.  The lab's own forms,
which post to the lab's doors (a toll's pay button), are not touched.")

(defparameter *deployed-favicon* "/static/gwl/images/favicon.ico"
  "String. The icon a web app's page, and every page a deployment answers,
names in its head when the app names none of its own (its favicon-path):
the house's, the one every page of the image serves.")

(define-object web-app (demos-common:demo-ui-mixin session-control-mixin base-html-page)

  :documentation
  (:description "What a prompt-lab web app mixes in: a GWL page with the
demos' shared chrome (the stylesheet, the card and param-field helpers,
one standard viewport on the page's objects) that expires when its
visitor leaves.  The app supplies title, body, its form controls and
sections, and objects when it shows geometry."
   :author "Genworks International")

  :input-slots
  (("List of GDL objects the viewport (viewport-area) draws; nil for a
page without geometry."
    objects nil)
   ("List of plists, the app's tollbooths: what a visitor pays for.  Each
is (:key <keyword> :label <string> <unit-key> <integer>) with :uses <n>
(the payment covers n uses, spent with use-toll!) or :seconds <n> (it
covers that long), or neither (it covers this visit).  The price is in
the lab's own unit, under its key (:rivets, :mites: unit-key; an older
:cents is read the same), and may be computed from the model."
    tolls nil)
   ("Plist, download format keyword (:pdf :svg :png :step :iges :stl :usda :usdz) to
the key of the toll its file-link asks for; a format not named is free,
except :usda and :usdz: they carry the mesh :stl carries, and stand behind
the toll on :stl unless named themselves."
    file-tolls nil)
   ("List of plists, the files this page offers besides its first object:
each (:key <keyword> :label <string> :object <object or list of objects>
:formats <list, default (:stl)> :toll <toll key or nil> :cache? <boolean>).
(the (file-link :stl :download <key>)) links one.  Only a key named here is
served, and only in its formats.  The object is built when the file is
asked for: a child, or one made for the purpose.  :cache? t says the file
depends on nothing but its key (not on what this visitor has done), so a
deployment keeps it and serves it again until it is deployed anew."
    downloads nil)
   ("String or nil. The host the page is served on: the apps' own
(*app-origin*; under a per-deployment origin, this deployment's), so a
page a visitor's prompts wrote never runs as the lab; nil, any host,
where none is set."
    host (if (app-origin-pattern?)
             (and (the deployment-name) (app-origin-host (the deployment-name)))
             (app-origin-host)))
   ("String or nil. The deployment this instance serves (deploy.lisp), set
by its door; nil for the session's own preview, where a toll is paid
without money and nothing is booked."
    deployment-name nil)
   ("String or nil. The visitor's prepaid balance for this deployment (the
purse, deploy.lisp), from its cookie when the door made this page; set
again when they buy a pack."
    purse-id nil :settable)
   ("String. The page's icon: the house's (*deployed-favicon*) unless the
app names its own here."
    favicon-path *deployed-favicon*)
   ("List of strings. The uploaded files this page shows a visitor's browser,
by name: images (PNG, JPEG, GIF, WebP) or plain text, each at the address
(own-file-url name) gives.  A file not named here is never served."
    public-files nil))

  :computed-slots
  (;; the page takes no classic form posts (gwl's respond-to-forms?; an
   ;; image without the input reads this as a slot of the page's own)
   (respond-to-forms? nil)

   ;; what this visitor has paid: toll key -> (:at <time> [:uses n] [:until time])
   (payments nil :settable)

   ;; what their purse holds for this deployment, in cents
   (purse-cents (if (and (the purse-id) (the deployment-name))
                    (purse-cents (the purse-id) (the deployment-name))
                    0))

   ;; the demos' stylesheet from under the lab's own prefix (published
   ;; there by publish-prompt-lab!): the address the mixin would name is
   ;; published for the demos' own virtual hosts; and, for an open
   ;; deployment, the offer of its source at the foot of the page, as
   ;; its licence asks (source-offer-script)
   (additional-header-content
    (string-append
     (let ((demos-common:*url-prefix* (format nil "~a/app-static" *url-prefix*)))
       (call-next-method))
     (or (and (the deployment-name) (source-offer-script (the deployment-name))) "")
     ;; a deployment installs on a phone's home screen (app.lisp)
     (or (and (the deployment-name) (deployment-head-links (the deployment-name))) "")
     ;; a gwl form never posts by itself (Enter in a lone field)
     *form-submit-script*)))

  :functions
  (;; Tollbooths.  The app says what is paid for (tolls) and where the
   ;; booths stand (toll-button, toll-paid?, use-toll!, file-tolls); the
   ;; lab takes the payment (pay-toll!, below) and keeps the books.
   (toll (key) (find key (the tolls) :key #'(lambda (toll) (getf toll :key))))

   ("Boolean. Whether this visitor holds a payment for toll KEY that still
stands: uses left, time left, or made on this visit."
    toll-paid?
    (key)
    (let ((payment (getf (the payments) key)))
      (and payment
           (let ((uses (getf payment :uses)) (until (getf payment :until)))
             (and (or (null uses) (plusp uses))
                  (or (null until) (< (get-universal-time) until)))))))

   ("Void. Spend one use of the payment for toll KEY, where it counts uses."
    use-toll!
    (key)
    (let ((payment (getf (the payments) key)))
      (when (and payment (getf payment :uses))
        (let ((payments (copy-list (the payments))))
          (setf (getf payments key)
                (list* :uses (1- (getf payment :uses)) (alexandria:remove-from-plist payment :uses)))
          (the (set-slot! :payments payments))))))

   ("Void. Record a payment for toll KEY by this visitor: good for the
toll's :uses or :seconds, else this visit.  The lab calls it once a
payment is taken (pay-toll!, or the gate's settled word: deploy.lisp)."
    grant-toll!
    (key)
    (let ((toll (the (toll key))))
      (when toll
        (let ((payments (copy-list (the payments))))
          (setf (getf payments key)
                (append (list :at (get-universal-time))
                        (when (getf toll :uses) (list :uses (getf toll :uses)))
                        (when (getf toll :seconds)
                          (list :until (+ (get-universal-time) (getf toll :seconds))))))
          (the (set-slot! :payments payments))))))

   ;; called by the preview's button through gdlAjax: the price is the
   ;; toll's own, never the browser's.  A preview is granted and never
   ;; charged; a deployed page's toll is paid only from the visitor's
   ;; purse (deploy.lisp), never charged here on its own
   (pay-toll!
    (key)
    (let ((toll (the (toll key))))
      (when (and toll (not (the (toll-paid? key))))
        (when (if (the deployment-name)
                  (and (the purse-id) (draw-toll! (the purse-id) (the deployment-name) toll))
                  (charge-toll! self toll))
          (the (grant-toll! key))))))

   ("String of html. The booth for toll KEY: a button that pays it, or a
line saying it is paid.  Put it in a section, so it redraws when paid."
    toll-button
    (key)
    (let ((toll (the (toll key))))
      (with-lhtml-string ()
        (cond ((null toll) (htm (:span "(no such toll)")))
              ((the (toll-paid? key))
               (htm (:span :class "text-sm font-medium text-gray-700"
                           (fmt "Paid: ~a" (getf toll :label))
                           (let ((uses (getf (getf (the payments) key) :uses)))
                             (when uses (fmt " (~d left)" uses))))))
              ;; a deployed page: a form to the toll door (deploy.lisp,
              ;; toll-pay-door), which pays the toll from the visitor's
              ;; balance, or first sells a pack that covers it -- by card
              ;; on Stripe's page, or as a test payment; the price is said
              ;; in money, which is what is taken
              ((and *toll-provider* (the deployment-name))
               (let* ((record (deployment-record (the deployment-name)))
                      (cents (* (monocle:toll-price toll) *unit-cents*))
                      (balance (the purse-cents))
                      (from-balance? (>= balance cents)))
                 (htm (:form :method "post" :action (door-url (the deployment-name) "toll-pay") :style "display:inline"
                             (:input :type "hidden" :name "iid" :value (the instance-id))
                             (:input :type "hidden" :name "key" :value (format nil "~(~a~)" key))
                             (:button :type "submit"
                                      :class "inline-flex items-center rounded-md bg-indigo-600 px-3 py-1.5 text-sm font-semibold text-white shadow-sm hover:bg-indigo-700"
                                      (fmt "~a -- ~a~:[~; (from your balance)~]~a" (toll-money toll) (getf toll :label) from-balance?
                                           (toll-mode-note self))))
                      ;; the app's prepaid balance (the purse, deploy.lisp):
                      ;; what it holds, and the packs that top it up
                      (when (balance-offered? record)
                        (htm (:span :class "text-sm text-gray-600" :style "margin-left:.5rem"
                                    (fmt "Balance ~a.  Top up " (money-text balance))
                                    (dolist (pack (offered-packs))
                                      (htm (:form :method "post" :action (door-url (the deployment-name) "toll-pay") :style "display:inline"
                                                  (:input :type "hidden" :name "iid" :value (the instance-id))
                                                  (:input :type "hidden" :name "pack" :value (format nil "~d" pack))
                                                  (:button :type "submit" :class "underline" :style "font:inherit;cursor:pointer"
                                                           (str (money-text pack))))
                                           " "))))))))
              ;; the price is money here too: an app's users never see the
              ;; lab's own unit
              (t (htm (:button :type "button"
                               :class "inline-flex items-center rounded-md bg-indigo-600 px-3 py-1.5 text-sm font-semibold text-white shadow-sm hover:bg-indigo-700"
                               :onclick (the (gdl-ajax-call :function-key :pay-toll! :arguments (list key)))
                               (fmt "~a -- ~a~a" (toll-money toll)
                                    (getf toll :label)
                                    (toll-mode-note self)))))))))

   ("String of html. A link that downloads the first of objects as FORMAT
(:pdf :svg :png, :stl for 3D printing, :usda :usdz the same mesh as OpenUSD
where the lab offers them, and :step :iges on a solids engine)
as it stands now, inputs and all -- or, with DOWNLOAD, the entry of that key
in downloads.  A format named in file-tolls, or an entry's :toll, wants its
toll paid.  Under the deployment's own address when this instance serves
one (door-url, deploy.lisp), as the booth is."
    file-link
    (format &key label download)
    (with-lhtml-string ()
      (:a :class "text-sm font-medium text-indigo-600 hover:text-indigo-500"
          :href (format nil "~a?iid=~a&format=~(~a~)~@[&download=~(~a~)~]"
                        (door-url (the deployment-name) "app-file") (the instance-id) format download)
          (str (or label
                   (let ((entry (and download (find download (the downloads) :key #'(lambda (d) (getf d :key))))))
                     (and entry (getf entry :label)))
                   (format nil "~:@(~a~) file" format))))))))

;;
;; Taking a toll.  *toll-provider* (parameters.lisp) says how: :test
;; grants the payment on the spot and books it marked as a test, for a
;; lab with no payment gateway behind it; nil takes none.  A session's
;; own preview of its app (no deployment-name) is always granted and
;; never booked.  The taking is Monocle's (monocle:charge-toll!, whose
;; take-toll is where a payment provider is written).
;;

(defun toll-mode-note (app)
  (cond ((null (the-object app deployment-name)) " (preview: no charge)")
        ((eq *toll-provider* :test) " (test payment: no charge)")
        (t "")))

(defun money-text (cents &optional (currency *toll-currency*))
  "CENTS as money in CURRENCY: $3.00 for dollars, 3.00 EUR for another."
  (if (string-equal currency "usd")
      (format nil "$~,2f" (/ cents 100))
      (format nil "~,2f ~:@(~a~)" (/ cents 100) currency)))

(defun toll-money (toll)
  "TOLL's price as money, what its payer is charged: the price (cents, or
the lab's unit at *unit-cents*) in *toll-currency*."
  (money-text (* (monocle:toll-price toll) *unit-cents*)))

(defun source-offer-script (name)
  "For a deployment NAME, a script that puts a foot line on the page: for
an open deployment the offer of its source -- the GNU Affero General
Public License asks that the people who use it be offered it -- and for
every deployment a way to report a problem (the deployment's report
door, deploy.lisp), since the author is not always reachable and the
house hosts the page.  The page itself is the author's: the line names
nobody until it is followed.  Nil for no deployment."
  (let ((record (deployment-record name)))
    (when record
      (format nil "<script>document.addEventListener('DOMContentLoaded',function(){var p=document.createElement('p');p.style.cssText='margin:2rem 0 1rem;text-align:center;font-size:.8rem;color:#6b7280';p.innerHTML='~@[<a href=\"~a/source\" style=\"color:inherit;text-decoration:underline\">Source</a>, under the GNU Affero General Public License. ~]<a href=\"~a/report\" style=\"color:inherit;text-decoration:underline\">Report a problem</a>';document.body.appendChild(p)});</script>"
              (and (not (truthy? (gethash "closed" record))) (deployment-path name))
              (deployment-path name)))))

(defun charge-toll! (app toll)
  "Take TOLL from the visitor of APP.  True when it is paid."
  (monocle:charge-toll! (lab-house) (the-object app deployment-name) toll
                        :reference (the-object app instance-id)))

(defun app-staged? (session)
  "Whether SESSION's web app takes the lab page's stage, where a model's
drawing would be: the session builds a web app and has defined APP."
  (and session (eq (session-kind session) :app) (app-defined? session) t))

;;
;; The apps' own origin (*app-origin*): a page a visitor's prompts wrote is
;; served there and nowhere else, so its script never runs as the lab.
;;

(defun app-origin-pattern? ()
  "Whether *app-origin* names a host PER DEPLOYMENT: it carries {name},
which a deployment's name replaces -- \"https://{name}.gen.works\" puts
each hosted application on a host of its own, so no two share a
browser origin (cookies, localStorage, service workers apart)."
  (and (stringp *app-origin*) (search "{name}" *app-origin*) t))

(defun app-origin-for (name)
  "The apps' origin for deployment NAME -- the pattern filled in, or
*app-origin* itself when it names one host for every app; the preview's
origin (*app-preview-label* in place of a name) when NAME is nil.  Nil
when apps are served on the lab's own address."
  (when (and (stringp *app-origin*) (plusp (length *app-origin*)))
    (if (app-origin-pattern?)
        (let ((label (or name *app-preview-label*)))
          (with-output-to-string (out)
            (loop with start = 0
                  for at = (search "{name}" *app-origin* :start2 start)
                  do (write-string *app-origin* out :start start :end (or at (length *app-origin*)))
                     (when at (write-string label out))
                     (setq start (and at (+ at 6)))
                  while at)))
        *app-origin*)))

(defun app-origin-host (&optional name)
  "The host of the apps' origin for deployment NAME (the preview's when
NAME is nil), in lower case, without scheme or port; nil when apps are
served on the lab's own address."
  (let ((origin (app-origin-for name)))
    (when origin
      (let* ((start (let ((at (search "://" origin))) (if at (+ at 3) 0)))
             (end (or (position-if #'(lambda (c) (member c '(#\: #\/))) origin :start start)
                      (length origin))))
        (string-downcase (subseq origin start end))))))

(defun app-origin-base (&optional name)
  "The apps' origin for NAME (app-origin-for) without a trailing slash,
or the empty string."
  (let ((origin (app-origin-for name)))
    (if origin (string-right-trim "/" origin) "")))

(defun plain-host-name (value)
  "VALUE, what a Host header or a forwarded one says, as one host's name:
the first entry of a list that names any, in lower case, without its port
and without a trailing dot -- so that every spelling of a host is taken
for that host.  The empty string when VALUE names none."
  (flet ((plain (entry)
           (let ((entry (string-trim '(#\Space #\Tab) entry)))
             (string-downcase (string-right-trim "." (subseq entry 0 (position #\: entry)))))))
    (loop with start = 0
          for comma = (position #\, value :start start)
          for name = (plain (subseq value start comma))
          when (plusp (length name)) return name
          while comma
          do (setq start (1+ comma))
          finally (return ""))))

(defun request-host (req)
  "The host the visitor's browser asked for, as the proxies forwarded it,
else as the request itself names it: one host's name (plain-host-name)."
  (flet ((named (header)
           (let ((value (net.aserve:header-slot-value req header)))
             (if (stringp value) (plain-host-name value) ""))))
    (let ((forwarded (named :x-cyclops-forwarded-host)))
      (if (plusp (length forwarded)) forwarded (named :host)))))

(defun on-app-origin? (req &optional name)
  "True when REQ may be answered with a web app -- deployment NAME's, or
a session's preview when NAME is nil: it came to the apps' own host for
it, or none is set."
  (let ((host (app-origin-host name)))
    (or (null host) (string= (request-host req) host))))

(defun to-app-origin (req ent &optional name)
  "Answer REQ with a redirect to the apps' origin for deployment NAME (a
preview's when nil): the same path and query there -- or, under a
per-deployment origin, the ROOT of the deployment's own host, where the
proxy's root rule (cyclops :root-target-path) sends the visitor on to
the deployment."
  (let ((query (net.aserve:request-query req)))
    (net.aserve:with-http-response (req ent :response net.aserve:*response-found*)
      (setf (net.aserve:reply-header-slot-value req :location)
            (format nil "~a~a~@[?~a~]" (app-origin-base name)
                    (if (and name (app-origin-pattern?)) "/" (net.uri:uri-path (net.aserve:request-uri req)))
                    (and query (net.aserve:query-to-form-urlencoded query))))
      (net.aserve:with-http-body (req ent)))))

(defun app-doors-host (host)
  "The host the app doors are published for, given the lab's HOST: the
lab's and the apps' own, when both are named; else HOST.  Under a
per-deployment origin the hosts cannot be listed, so the doors answer
for HOST (nil: every host the server hears)."
  (let ((app (and (not (app-origin-pattern?)) (app-origin-host))))
    (if (and host app)
        (remove-duplicates (cons app (if (listp host) host (list host))) :test #'string-equal)
        host)))

(defun app-url (session &key owner-key)
  "Where SESSION's web app opens, on the apps' own origin when there is
one.  A private session's needs its owner's key on the address, as the
viewer's does."
  (format nil "~a~a/app?~:[session~;replay~]=~a~@[&owner=~a~]"
          (app-origin-base) *url-prefix* (session-replay? session) (session-id session) owner-key))


;;
;; A web app's package sees every exported name of Gendl, GWL and the web
;; server, so a definition in its source can land on one of them and
;; redefine it for the whole image.  Refused before the compiler sees it.
;;

(defparameter *defining-forms*
  '("defun" "defmacro" "defgeneric" "defmethod" "defvar" "defparameter" "defconstant"
    "defstruct" "defclass" "deftype" "define-object" "define-object-amendment"
    "define-format" "define-lens" "define-condition" "define-compiler-macro" "defsetf")
  "List of strings. The operators whose second element names what is defined.")

(defun own-symbol? (symbol package)
  "True when SYMBOL is a non-keyword symbol of PACKAGE's own."
  (and symbol (symbolp symbol) (not (keywordp symbol)) (eq (symbol-package symbol) package)))

(defun method-on-own-class? (form package)
  "True when the defmethod FORM specializes a required parameter on a class
whose name is PACKAGE's own: the method then runs only for that source's own
objects, whatever generic function it joins."
  (let ((lambda-list (find-if #'listp (cddr form))))   ; qualifiers are atoms
    (loop for param in lambda-list
          until (member param lambda-list-keywords)
          thereis (and (consp param) (own-symbol? (second param) package)))))

(defun foreign-definitions (session source)
  "The names SOURCE would define that are not the session package's own: a
list of strings, nil when there are none or SOURCE cannot be read (the
compiler says why).  A lens counts by its type, not its format; a method on
a generic function that already exists is the source's own when it is
specialized on a class of the source's own."
  (let ((*package* (session-package session))
        (*read-eval* nil)
        (found nil))
    (ignore-errors
     (with-input-from-string (in source)
       (loop for form = (read in nil in)
             until (eq form in)
             do (when (and (consp form) (symbolp (first form)) (consp (rest form))
                           (member (symbol-name (first form)) *defining-forms* :test #'string-equal))
                  (let* ((op (symbol-name (first form)))
                         (name (second form))
                         (symbol (cond ;; (define-lens (FORMAT TYPE) ...) defines TYPE's view
                                       ;; in FORMAT: the type must be the source's own
                                       ((and (string-equal op "define-lens") (consp name) (consp (rest name)))
                                        (second name))
                                       ((symbolp name) name)
                                       ;; (setf name), and defstruct's (name options...)
                                       ((and (consp name) (eq (first name) 'setf) (symbolp (second name)))
                                        (second name))
                                       ((and (consp name) (symbolp (first name))) (first name)))))
                    (when (and symbol (not (keywordp symbol))
                               (not (eq (symbol-package symbol) *package*))
                               ;; a method for the source's own class on a generic that
                               ;; exists: it joins the generic and never replaces a function
                               (not (and (string-equal op "defmethod")
                                         (let ((fname (if (consp name) name symbol)))
                                           (and (fboundp fname)
                                                (typep (fdefinition fname) 'generic-function)))
                                         (method-on-own-class? form *package*))))
                      (pushnew (format nil "~(~a~)" symbol) found :test #'string=)))))))
    (nreverse found)))


;;
;; check_app: what the harness sees of the page, so the agent's opinion of
;; its work is not the only check.
;;

(defun html-text (html &optional (limit 1200))
  "HTML without its tags, scripts and styles, its runs of space folded: what
the page says, cut at LIMIT characters."
  (let ((text (with-output-to-string (out)
                (let ((depth 0) (skip nil) (space? nil))
                  (loop for i from 0 below (length html)
                        for char = (char html i)
                        do (cond ((char= char #\<)
                                  (incf depth)
                                  (flet ((tag? (name) (let ((end (+ i 1 (length name))))
                                                        (and (<= end (length html))
                                                             (string-equal name html :start2 (1+ i) :end2 end)))))
                                    (cond ((or (tag? "script") (tag? "style")) (setq skip t))
                                          ((or (tag? "/script") (tag? "/style")) (setq skip nil))))
                                  (setq space? t))
                                 ((char= char #\>) (setq depth (max 0 (1- depth))))
                                 ((or (plusp depth) skip))
                                 ((member char '(#\space #\tab #\newline #\return)) (setq space? t))
                                 (t (when space? (write-char #\space out) (setq space? nil))
                                    (write-char char out))))))))
    (string-trim " " (if (> (length text) limit)
                         (format nil "~a ..." (subseq text 0 limit))
                         text))))

(defun check-app (session)
  ;; building the app runs the whole file (meter.lisp)
  (multiple-value-bind (ok? reason) (meter! session :run (model-volume session))
    (unless ok? (return-from check-app (meter-refusal reason))))
  (handler-case
      (with-time-limit (*eval-seconds* "build and check")
        (let ((symbol (app-symbol session)))
          (unless (and symbol (find-class symbol nil))
            (error "No APP is defined yet -- write one with write_model."))
          (let* ((app (make-object symbol))
                 (mixed? (typep app 'web-app))
                 (body (the-object app body))
                 (head (when mixed? (the-object app additional-header-content)))
                 (children (the-object app children))
                 (controls (remove-if-not #'(lambda (child) (typep child 'base-form-control)) children))
                 ;; the mixin's own View menu and viewport are not the app's to embed
                 (own-controls (remove :view-control controls
                                       :key #'(lambda (control) (first (the-object control root-path)))))
                 (sections (remove :viewport-area
                                   (remove-if-not #'(lambda (child) (typep child 'sheet-section)) children)
                                   :key #'(lambda (section) (first (the-object section root-path)))))
                 (name #'(lambda (object) (format nil "~(~a~)" (first (the-object object root-path)))))
                 (unplaced-controls (remove-if #'(lambda (control)
                                                   (search (format nil "~a" (the-object control id)) body))
                                               own-controls))
                 (unplaced-sections (remove-if #'(lambda (section) (search (the-object section dom-id) body))
                                               sections))
                 (quiet-controls (remove-if #'(lambda (control)
                                                (ignore-errors (the-object control ajax-submit-on-change?)))
                                            own-controls))
                 (objects (when mixed? (the-object app objects)))
                 (viewport? (and mixed? (search (the-object app viewport-area dom-id) body) t))
                 (leaves (loop for object in objects append (the-object object leaves)))
                 (broken (remove-if #'leaf-box leaves))
                 ;; the tollbooths: each a key, a label and a price, and
                 ;; every toll a file is put behind one of them
                 (tolls (when mixed? (the-object app tolls)))
                 (bad-tolls (remove-if-not #'monocle:toll-fault tolls))
                 (lost-tolls (when mixed?
                               (loop for (nil key) on (the-object app file-tolls) by #'cddr
                                     unless (find key tolls :key #'(lambda (toll) (and (listp toll) (getf toll :key))))
                                       collect key)))
                 (problem? (or (not mixed?) unplaced-controls unplaced-sections quiet-controls broken
                               bad-tolls lost-tolls
                               (and objects (not viewport?)) (and viewport? (null objects)))))
            (declare (ignore head))
            (values
             (list (text-result "~{~a~%~}"
                                (remove nil
                                        (list "APP builds and its page renders."
                                              (unless mixed?
                                                "ERROR: APP does not mix in prompt-lab:web-app; the lab serves only a page that does.")
                                              (format nil "Title: ~a." (ignore-errors (the-object app title)))
                                              (format nil "Form controls: ~:[none~;~:*~{~a~^, ~}~]."
                                                      (mapcar #'(lambda (control)
                                                                  (format nil "~a = ~s" (funcall name control)
                                                                          (ignore-errors (the-object control value))))
                                                              own-controls))
                                              (format nil "Sections (redrawn when what they read changes): ~:[none~;~:*~{~a~^, ~}~]."
                                                      (mapcar name sections))
                                              (when unplaced-controls
                                                (format nil "ERROR: not on the page (the body does not embed them): ~{~a~^, ~}."
                                                        (mapcar name unplaced-controls)))
                                              (when unplaced-sections
                                                (format nil "ERROR: sections the body does not embed with (str (the <section> div)): ~{~a~^, ~}."
                                                        (mapcar name unplaced-sections)))
                                              (when quiet-controls
                                                (format nil "ERROR: controls without :ajax-submit-on-change? t (a change would do nothing): ~{~a~^, ~}."
                                                        (mapcar name quiet-controls)))
                                              (cond ((and objects viewport?)
                                                     (format nil "Viewport: ~a object~:p, ~a leaves." (length objects) (length leaves)))
                                                    (objects "ERROR: objects is given but the body does not embed (the viewport-area div).")
                                                    (viewport? "ERROR: the body embeds the viewport but objects is empty.")
                                                    (t "No viewport (a page without geometry)."))
                                              (when (and tolls (not bad-tolls))
                                                (format nil "Tollbooths: ~{~a~^; ~}."
                                                        (mapcar #'(lambda (toll)
                                                                    (format nil "~(~a~) \"~a\" ~a~@[, ~a uses~]~@[, ~a s~]"
                                                                            (getf toll :key) (getf toll :label)
                                                                            (toll-money toll)
                                                                            (getf toll :uses) (getf toll :seconds)))
                                                                tolls)))
                                              (when bad-tolls
                                                (format nil "ERROR: every toll is (:key <keyword> :label <string> :cents <integer>), with :uses or :seconds if wanted: ~a."
                                                        (monocle:toll-fault (first bad-tolls))))
                                              (when lost-tolls
                                                (format nil "ERROR: file-tolls names tolls that tolls does not declare: ~{~(~a~)~^, ~}." lost-tolls))
                                              (when broken
                                                (format nil "ERROR: ~a of ~a leaves cannot compute their geometry (first: ~a)."
                                                        (length broken) (length leaves) (the-object (first broken) root-path)))
                                              (format nil "What the page says: ~a" (html-text body))))))
             (and problem? t)))))
    (error (condition)
      (values (list (text-result "APP does not build or render with default inputs: ~a" condition)) t))))


;;
;; The agent's brief for a web app (agent.lisp, system-text): how to work,
;; the rules, and a recipe proven by hand.
;;

(defparameter *app-recipe*
  "(define-object model (base-object)
  :input-slots ((plate-length 120) (plate-width 80) (plate-height 25))
  :computed-slots ((volume (* (the plate-length) (the plate-width) (the plate-height))))
  :objects
  ((plate :type 'box
          :length (the plate-length) :width (the plate-width) :height (the plate-height)
          :display-controls (list :color :steel-blue))))

(define-object app (prompt-lab:web-app)
  :input-slots
  ((title \"Plate sizer\")
   (objects (list (the model))))          ; what the viewport draws
  :computed-slots
  ((body
    (with-lhtml-string ()
      (:div :class \"max-w-5xl mx-auto p-8\"
        (:h1 :class \"text-3xl font-bold text-gray-900 mb-6\" \"Plate sizer\")
        (str (the (card :title \"Parameters\"
                        :content (with-lhtml-string ()
                                   (:div :class \"p-6\" (str (the control-form)))))))
        (str (the (card :title \"3D view\"
                        :content (with-lhtml-string ()
                                   (:div :class \"p-6 relative\" :style \"height: 500px;\"
                                     (str (the viewport-area div)))))))
        (str (the numbers-section div)))))
   (control-form
    (with-form-string (:class \"grid grid-cols-2 md:grid-cols-4 gap-6\")
      (str (the (param-field \"Length (mm)\" (the length-control))))
      (str (the (param-field \"Width (mm)\" (the width-control))))
      (str (the (param-field \"Finish\" (the finish-control))))))
   (numbers-card
    (the (card :title \"Numbers\"
               :content (with-lhtml-string ()
                          (:div :class \"p-6\"
                            (:p (fmt \"Volume: ~:d mm3, finish ~(~a~)\"
                                     (round (the model volume)) (the finish-control value)))))))))
  :objects
  ((length-control :type 'number-form-control
                   :default 120 :ajax-submit-on-change? t
                   :domain :number :min 20 :max 400 :step 10)
   (width-control :type 'number-form-control
                  :default 80 :ajax-submit-on-change? t
                  :domain :number :min 20 :max 400 :step 10)
   (finish-control :type 'menu-form-control
                   :default :plain :size 1 :ajax-submit-on-change? t
                   :choice-plist '(:plain \"Plain\" :painted \"Painted\"))
   (model :type 'model
          :plate-length (the length-control value)
          :plate-width (the width-control value))
   (numbers-section :type 'base-html-div :inner-html (the numbers-card))))"
  "String. A whole web app as the agent is to write one: a model, a page
with three controls, the viewport and a section.  Proven by hand before
it went into the brief; prove a change to it the same way.")

(defun app-brief ()
  "The opening of the system prompt for a session that builds a web app."
  (format nil "You are the agent of the ~a prompt lab, and this session builds a WEB APP.  A visitor describes a small web application in plain words; you build it as a working page in GWL, Gendl's web layer, in their session.  It is served live at an address of its own, which the lab's page links as 'Open the app', and the visitor sees the same source file in an editor.

How to work:
1. Decide the page: what the visitor enters (form controls), what is computed from it, what is shown, and whether it shows geometry.
2. write_model: the file holds one define-object named APP that mixes in prompt-lab:web-app, written after the recipe below, with whatever helper objects and functions it needs.  When the app shows geometry, that is a define-object named MODEL in the same file (millimetres, a colour on every part, as in the primer), built by (make-object 'model) with no arguments, and APP holds it as a child fed from its form controls and names it in objects.  An app without geometry (a calculator, a table, a report) has no MODEL and no viewport.
3. check_app: it builds APP, renders the page and reports its controls, its sections and what the page says~:[~;; with a MODEL, check_model too~].  Fix what is wrong.  Few, deliberate calls.
4. look_at_page, when you have it: once check_app is clean, it opens the page in a real browser at desktop and phone widths and shows you the screenshots, the console's errors, refused requests and, for a 3D viewport, whether it drew; give it click to see an update land.  Fix what it shows -- a page wider than a phone, text cut off, an error in the console -- and look once more.  One or two looks a build.
5. Finish with a short reply to the visitor: what the app does and how to use it, and that 'Open the app' opens it.  No code in the reply; the code is in their editor.

The recipe, a whole app (it has been run):

~a

Rules for the page:
- A change must show at once: every form control carries :ajax-submit-on-change? t, and there is no submit button.  Read a control with (the <control> value).
- An uploaded image the page shows (a photo, a texture, a skybox's faces): name the file in APP's public-files input, (public-files (list \"sky-px.jpg\")), and link it as (prompt-lab:own-file-url \"sky-px.jpg\"), which gives its address with ?v= its hash.  Nothing else is served, and nothing from another site.
- What changes with the inputs lives in a section: a child of type 'base-html-div whose :inner-html is the html, put on the page with (str (the <section> div)).  Html written straight into body is rendered once and never again.
- The control types: number-form-control (:domain :number, :min :max :step), text-form-control, menu-form-control (:choice-plist or :choice-list, :size 1 for a drop-down), checkbox-form-control, radio-form-control.  describe_object names their inputs.
- A form never posts by itself here: its fields go by gdlAjax as they change, and Enter in a field submits nothing, so give the page no submit button and do the work when a field's value changes.
- Every gdlAjax call that is not quiet holds the visitor's clicks until it answers, and shades the page with 'Rebuilding...' when that takes more than about half a second, so a call the page makes by itself -- from a timer, or as it loads -- would hold the visitor's clicks while it runs.  On a page that takes its updates over the stream (an APP that also mixes in datastar-mixin) write such a call (the (gdl-ajax-call :function-key :poll :quiet? t)): the stream draws what it changed.  A quiet call's own reply is never drawn, so on a page without the stream a call whose answer must show stays as it is, and the page polls as seldom as it can.  A call answering the visitor's own click or change is never quiet.
- Most apps do all their work in the reply.  Work the reply need not wait for (a pool of ready puzzles refilled, tomorrow's made the day before) goes on a thread the lab starts, never one of your own: (prompt-lab:lab-background \"pool\" (lambda () ...)) answers the thread, or nil when none may start now (two already run, or the app is paused), and the work then waits for a later call.  A run is stopped after a few minutes.  One that does several jobs asks (prompt-lab:lab-background-stop?) between them and returns when it is true: the lab asks that when the app is deployed again or taken down.  A run that waits in a loop sleeps a tenth of a second or more each turn, (sleep 0.1): a shorter sleep can return at once and let nothing else run.
- The mixin gives (the (card :title .. :subtitle .. :content <html string>)), (the (param-field <label> <control>)) and, for geometry, (the viewport-area div) on the list in objects, with its own Shaded / Wireframe / Hidden line switch and View menu.  Do not call page-intro.
- Files a visitor takes away: (the (file-link :stl :label \"STL for 3D printing\")) downloads the first of objects as a mesh a 3D printer's slicer reads, in millimeters, checked for closed shells (and :pdf :svg :png drawings, and, where the lab offers them, :usda :usdz, the same mesh as OpenUSD for AR viewers and 3D tools, one object a file).  To offer other things -- one part, a set of pieces at a chosen size -- declare them in APP's input-slots, (downloads (list (list :key :king :label \"King (STL)\" :object (the king) :cache? t))), and link each with (the (file-link :stl :download :king)).  The :object is built only when its file is asked for; :cache? t, for a file that depends on nothing the visitor did, lets a deployment keep it and serve it again.  Only what downloads declares is served.
- Html is cl-who: (str <string>) puts a string in, (fmt ..) a formatted one, (esc <string>) one that came from the visitor, and htm goes back to html inside a Lisp form.  Each of str, fmt and esc WRITES to the page itself, so never put one inside another: (fmt \"Hi ~~a\" (esc name)) and (str (esc name)) write the name twice.  For the visitor's words inside a formatted line, (fmt \"Hi ~~a\" (escape-string name)).  A table of results is :table with :thead and :tbody.
- Style with the classes the recipe uses (they are in the page's stylesheet; other utility classes may not be) and a :style attribute for anything else.
- The page loads nothing from another site and carries no script of yours unless the request cannot be met without one.
~:[- Charging, when the visitor asks for it, is done with tollbooths, placed wherever they say.  Declare them in APP's input-slots: (tolls (list (list :key :cad :label \"STEP download\" :cents 300 :uses 1))) -- with :uses n the payment covers n uses, with :seconds n it covers that long, with neither it covers this visit.  Prices are MONEY, in cents of the author's currency (~a): :cents 300 is $3.00, which the app's users pay by card at the author's prices; the ~a this visitor builds with here are the lab's own unit and never an app's users' -- an app's page never mentions them, nor the lab.  A price may be computed, from the model's size say.  (the (toll-button :cad)) is the booth, a pay button that turns into a paid line: put it in a section.  (the (toll-paid? :cad)) says whether to show what the toll guards, and (the (use-toll! :cad)) spends one use.  (the (file-link :step :label \"STEP file\")) is a link that downloads the first of objects as it stands, inputs and all (:pdf :svg :png anywhere, and :stl, a mesh for 3D printing; :usda :usdz, the same mesh as OpenUSD, where the lab offers them; :step :iges on a solids engine); name the format in (file-tolls (list :step :cad)) and the link wants that toll paid and spends a use of it (:usda and :usdz not named stand behind the toll on :stl).  The tollbooths are the app's payment points: the lab takes the payment at them.  Write no payment code of your own.  An app with at least one priced toll can be deployed with the Monetize button; say in your reply where the booths are, what they charge, and that Monetize now opens.~;- Nothing here is for sale: this is the free public lab, where everything made is public the moment it is made.  Write no tolls and no file-tolls; if the visitor asks to charge for something, say that charging opens in a private lab, a rung up the ladder from here.~2*~]
- Name your own objects and functions with names of your own: a definition named like something Lisp, Gendl or GWL already has (start, publish, header, title ...) is refused.
- Change a file that is already long with edit_model (one passage that occurs once in the file, replaced), not by writing it whole again.  A reply holds about 30,000 tokens in all, thinking included; one that runs out is lost entirely, nothing written.  A table of many rows (a database of foods, say) is built up over several edits, or the app asks for less.
- Never include an in-package form."
          *brand*
          (and (member :model *kinds*) t)
          *app-recipe*
          ;; the charging rule: the author's currency, and the lab's unit it is not
          ;; (none in a free public lab)
          *free-lab?* (string-upcase *toll-currency*) (units)))
