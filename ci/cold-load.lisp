;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; ci/cold-load.lisp -- load Carom on a COLD Gendl image, then smoke it.

(in-package :gdl-user)

(gendl:start-gendl!)
(load-quicklisp)

(defun env-dir (name &optional fallback)
  (let ((dir (or (uiop:getenv name) (and fallback (uiop:getenv fallback)))))
    (and dir (plusp (length dir)) (uiop:ensure-directory-pathname dir))))

(defparameter *carom-dir*
  (or (env-dir "CAROM_DIR" "CI_PROJECT_DIR")
      (error "Set CAROM_DIR or CI_PROJECT_DIR to the carom checkout.")))
(defparameter *demos-dir* (or (env-dir "DEMOS_DIR") (error "Set DEMOS_DIR to a demos checkout.")))
(defparameter *monocle-dir* (env-dir "MONOCLE_DIR"))

(defvar *failures* nil)

(defun step! (what thunk)
  (let ((start (get-internal-real-time)) (problem nil))
    (handler-case (unless (funcall thunk) (setq problem "check failed"))
      (error (e) (setq problem (format nil "~a: ~a" (type-of e) e))))
    (format t "~&~a ~a (~,1f s)~%" (if problem "FAIL" "ok  ") what
            (/ (- (get-internal-real-time) start) internal-time-units-per-second))
    (when problem
      (format t "      ~a~%" problem)
      (push (list what problem) *failures*))
    (null problem)))

(format t "~&Cold load of Carom from ~a~%Image: ~a ~a, Gendl ~a~%"
        *carom-dir* (lisp-implementation-type) (lisp-implementation-version) *gendl-version*)

(dolist (dir (remove nil (list *carom-dir* *demos-dir* *monocle-dir*)))
  (pushnew (namestring dir) ql:*local-project-directories* :test #'equalp))
(ql:register-local-projects)

(step! "the Prompt Lab"
       (lambda ()
         (let ((*compile-verbose* nil) (*load-verbose* nil))
           (handler-bind ((warning #'muffle-warning))
             (asdf:load-system :prompt-lab)))
         t))

(step! (if (uiop:getenv "CREATE_ASD") "carom.asd written by cl-lite, then carom by ASDF" "carom, by ASDF")
       (lambda ()
         (let ((warnings nil) (*compile-verbose* nil) (*load-verbose* nil))
           (handler-bind ((warning (lambda (w)
                                     (push (format nil "~a: ~a" (type-of w) w) warnings)
                                     (muffle-warning w))))
             (when (uiop:getenv "CREATE_ASD")
               (gdl:cl-lite *carom-dir* :create-asd-file? t)
               (asdf:clear-system :carom))
             (asdf:load-system :carom :force '(:carom)))
           (when warnings
             (error "~d warning~:p:~{~%        ~a~}" (length warnings) (reverse warnings)))
           (find-class (uiop:find-symbol* "APP" :carom)))))

(defun http-port ()
  (or (and (boundp 'gwl:*http-port*) (integerp gwl:*http-port*) gwl:*http-port*)
      (socket:local-port (net.aserve:wserver-socket gwl::*http-server*))))

(step! "the page at /carom"
       (lambda ()
         (gwl:publish-gwl-app "/carom" (uiop:find-symbol* "APP" :carom))
         (multiple-value-bind (body status)
             (net.aserve.client:do-http-request (format nil "http://127.0.0.1:~a/carom" (http-port))
               :redirect 5 :timeout 180)
           (unless (eql status 200) (error "/carom answered ~a" status))
           (dolist (mark '("</html>" "carom-root" "carom-2d-canvas" "carom-3d-canvas"))
             (unless (search mark body :test #'char-equal)
               (error "the page (~a characters) has no ~s" (length body) mark)))
           t)))

(defparameter *handover* "/tmp/carom-handover.lisp")

(step! "the handover: made and admitted"
       (lambda ()
         (load (merge-pathnames "build/handover.lisp" *carom-dir*))
         (uiop:symbol-call :carom-build :write-handover *handover* :root *carom-dir*
                           :commit (or (uiop:getenv "CI_COMMIT_SHA") "local"))
         (load (merge-pathnames "admit.lisp" *carom-dir*))
         (let ((r (uiop:symbol-call :carom-admit :check *handover*)))
           (format t "~&      ~s~%" r)
           (unless (and (getf r :admitted) (null (getf r :warnings)))
             (error "not admitted cleanly: ~s" r))
           t)))

(step! "the test suite"
       (lambda ()
         (load (merge-pathnames "tests.lisp" *carom-dir*))
         (let ((r (uiop:symbol-call :carom-tests :run-all)))
           (format t "~&      ~s~%" r)
           (unless (and (getf r :ok) (integerp (getf r :passed)) (plusp (getf r :passed)))
             (error "tests failed, or none ran: ~s" r))
           t)))

(format t "~&~:[Every step passed.~;~:*~d step~:p failed.~]~%" (and *failures* (length *failures*)))
(finish-output)
(uiop:quit (if *failures* 1 0))
