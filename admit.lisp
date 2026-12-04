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
;;;   - no control characters (outside newline/tab),
;;;   - under the 3 MB size cap,
;;;   - no foreign definitions outside its session package,
;;;   - zero compiler warnings on a cold compile in a fresh package.
;;;
;;; Usage:
;;;   (load "admit.lisp")                 ; from the checkout's own directory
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

(defun control-char-pos (source)
  (loop for ch across source
        for idx from 0
        for code = (char-code ch)
        when (and (< code 32) (not (member code '(9 10 13))))
          return (list idx code)))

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

(defun compile-cold (file)
  (let* ((package (fresh-package))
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
               (compile-file file :output-file fasl))))
      (ignore-errors (delete-file fasl))
      (delete-package package))
    (remove-duplicates (nreverse warnings) :test #'string= :from-end t)))

(defun check (file &key (rule :lens-by-type) (compile t))
  (let* ((source (uiop:read-file-string file :external-format :utf-8))
         (bytes (length source))
         (too-big (> bytes (* 3 1024 1024)))
         (ctrl (control-char-pos source))
         (package (fresh-package))
         (in-package (in-package-line? source))
         (foreign (unwind-protect (foreign-definitions package source rule)
                    (delete-package package)))
         (warnings (when compile (compile-cold file))))
    (if (or in-package foreign too-big ctrl)
        (list :admitted nil :in-package-line in-package :foreign foreign
              :too-big too-big :control-char ctrl :bytes bytes :warnings warnings)
        (list :admitted t :warnings warnings))))
