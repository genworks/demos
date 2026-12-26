;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-user)

(gwl:define-package :prompt-lab
    ;; Monocle keeps the deployments' records, the tolls and the books
    ;; (deploy.lisp); these of its names are used bare
    (:import-from :monocle
                  #:truthy? #:clip-line #:lisp-name
                  #:deployment-name? #:valid-toll? #:file-prices)
    (:export #:make-session
             #:find-session
             #:delete-session
             #:session-id
             #:session-package-name
             #:session-model-file
             #:tool-definitions
             #:run-tool
             #:primer-text
             #:run-prompt
             #:start-prompt!
             #:viewer
             #:web-app
             #:own-file
             #:own-file-url
             #:own-files-directory
             #:lab-background
             #:lab-background-stop?
             #:*kinds*
             #:*brand*
             #:*session-header*
             #:*app-origin*
             #:*app-preview-label*
             #:*reserved-deployment-names*
             #:*gitlab-url*
             #:*git-gate-url*
             #:*unit*
             #:*deployments?*
             #:*deployment-payments?*
             #:*closed-source?*
             #:*toll-provider*
             #:*lab-name*
             #:*hangar-token-file*
             #:*books?*
             #:payables
             #:book-revenue!
             #:revenue-report
             #:publish-prompt-lab!
             #:*house-systems*
             #:preload-deployment!
             #:serve-deployment
             #:*workspace-root*
             #:*url-prefix*
             #:*password*
             #:*password-file*
             #:*console-base*
             #:*external-agent?*
             #:*max-prompts-per-session*
             #:*render-tool?*
             #:*max-sessions-per-address*
             #:*max-prompts-per-address*
             #:*max-automated-prompts-per-day*
             #:*max-automated-prompts-per-address*
             #:*own-lab*
             #:*turnstile-site-key*
             #:*turnstile-verify-url*
             #:*turnstile-secret-file*
             #:*browsing?*
             #:*replays?*
             #:*uploads?*
             #:*upload-caps*
             #:*default-skin*))
