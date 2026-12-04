;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; load.lisp -- load Carom in-house, outside the Prompt Lab.
;;;
;;; The code is the cl-lite codebase in source/ (file-ordering.sexp gives the order;
;;; carom.asd beside this file is generated from the .sexp files).  Here it is compiled
;;; and loaded with cl-lite, which leaves the systems under it alone, and published at
;;; /carom:
;;;
;;;   (load "load.lisp")                  ; from the checkout's own directory
;;;
;;; in a Gendl room that has the prompt-lab system loaded.  Reload after edits; cl-lite
;;; recompiles what changed.  The single file the Prompt Lab deploys is built from the
;;; same files by build/handover.lisp.

(in-package :gdl-user)

(let ((here (directory-namestring (or *load-truename* *default-pathname-defaults*))))
  (gdl:cl-lite here))

(gwl:publish-gwl-app "/carom" (intern "APP" :carom))
