;;;; -*- coding: utf-8 -*-
;;;; Copyright © 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(gwl:define-package :showcase-demos
  (:documentation "Interactive 3D X_ITE web demos for the nine flagship Gallery parametric CAD and architecture models.")
  (:export #:*showcase-demos*
           #:find-showcase-demo
           #:build-showcase-model
           #:showcase-ui
           #:model-x3d-document
           #:publish-showcase-demos!
           #:start-showcase-server
           #:run-showcase-self-test))
