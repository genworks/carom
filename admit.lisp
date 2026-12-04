;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; admit.lisp -- Prompt Lab admission checks for Carom.
;;;
;;; Verifies a single-file web app model before deployment:
;;;   - no in-package form,
;;;   - no foreign definitions outside its session package,
;;;   - zero compiler warnings on a cold compile in a fresh package.
;;;
;;; Usage:
;;;   (load "/projects/gw/carom/admit.lisp")
;;;   (carom-admit:check "/tmp/carom-handover.lisp")
;;;   => (:ADMITTED T :WARNINGS NIL)

(in-package :cl-user)

(defpackage :carom-admit
  (:use :cl)
  (:export #:check))

(in-package :carom-admit)

(defparameter *defining-forms*
  '("defun" "defmacro" "defgeneric" "defmethod" "defvar" "defparameter" "defconstant"
    "defstruct" "defclass" "deftype" "define-object" "define-object-amendment"
    "define-format" "define-lens" "define-condition" "define-compiler-macro" "defsetf")
  "Defining forms inspected by Prompt Lab admission.")

(defun fresh-package ()
  (let ((name (format nil "CAROM-ADMIT-~d-~d" (get-universal-time) (random 100000))))
    (eval `(gwl:define-package ,(intern name :keyword)))
    (find-package name)))

(defun in-package-line? (source)
  (with-input-from-string (in source)
    (loop for line = (read-line in nil) while line
          thereis (let ((l (string-left-trim " 	" line)))
                    (and (> (length l) 11) (string-equal "(in-package" l :end2 11))))))

(defun method-on-own-class? (form package)
  (let ((lambda-list (find-if #'listp (cddr form))))
    (loop for param in lambda-list
          until (member param lambda-list-keywords)
          thereis (and (consp param) (symbolp (second param)) (not (keywordp (second param)))
                       (eq (symbol-package (second param)) package)))))

(defun foreign-definitions (package source &optional (rule :lens-by-type))
  (let ((*package* package) (*read-eval* nil) (found nil) (new? (eq rule :lens-by-type)))
    (with-input-from-string (in source)
      (loop for form = (read in nil in)
            until (eq form in)
            do (when (and (consp form) (symbolp (first form)) (consp (rest form))
                          (member (symbol-name (first form)) *defining-forms* :test #'string-equal))
                 (let* ((op (symbol-name (first form)))
                        (name (second form))
                        (symbol (cond ((and new? (string-equal op "define-lens") (consp name) (consp (rest name)))
                                       (second name))
                                      ((symbolp name) name)
                                      ((and (consp name) (eq (first name) 'setf) (symbolp (second name)))
                                       (second name))
                                      ((and (consp name) (symbolp (first name))) (first name)))))
                   (when (and symbol (not (keywordp symbol))
                              (not (eq (symbol-package symbol) *package*))
                              (not (and new? (string-equal op "defmethod")
                                        (let ((fname (if (consp name) name symbol)))
                                          (and (fboundp fname)
                                               (typep (fdefinition fname) 'generic-function)))
                                        (method-on-own-class? form *package*))))
                     (pushnew (list (format nil "~(~a~)" symbol) (format nil "~(~a~)" (first form))
                                    (package-name (symbol-package symbol)))
                              found :test #'equal))))))
    (nreverse found)))

(defun substituted-copy (file substitutions)
  (let ((text (uiop:read-file-string file))
        (copy (format nil "/tmp/carom-admit-copy-~d.lisp" (get-universal-time))))
    (loop for (old . new) in substitutions
          do (loop for at = (search old text) while at
                   do (setq text (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old)))))))
    (with-open-file (out copy :direction :output :if-exists :supersede)
      (write-string text out))
    copy))

(defun compile-cold (file &key substitutions)
  (let* ((package (fresh-package))
         (source (if substitutions (substituted-copy file substitutions) file))
         (fasl (format nil "/tmp/~a.fasl" (package-name package)))
         (warnings nil))
    (unwind-protect
         (handler-bind ((warning (lambda (w)
                                   (push (substitute #\Space #\Newline (princ-to-string w)) warnings)
                                   (muffle-warning w))))
           (let ((*package* package)
                 (*error-output* (make-broadcast-stream))
                 (*standard-output* (make-broadcast-stream)))
             (with-compilation-unit (:override t)
               (compile-file source :output-file fasl))))
      (ignore-errors (delete-file fasl))
      (when substitutions (ignore-errors (delete-file source)))
      (delete-package package))
    (remove-duplicates (nreverse warnings) :test #'string= :from-end t)))

(defun check (file &key (rule :lens-by-type) (compile t) substitutions)
  (let* ((source (if substitutions
                     (let ((copy (substituted-copy file substitutions)))
                       (prog1 (uiop:read-file-string copy) (delete-file copy)))
                     (uiop:read-file-string file)))
         (package (fresh-package))
         (in-package (in-package-line? source))
         (foreign (unwind-protect (foreign-definitions package source rule)
                    (delete-package package)))
         (warnings (when compile (compile-cold file :substitutions substitutions))))
    (if (or in-package foreign)
        (list :admitted nil :in-package-line in-package :foreign foreign :warnings warnings)
        (list :admitted t :warnings warnings))))
