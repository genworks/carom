;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; tests.lisp -- automated test suite for Carom.
;;;
;;;   (load "load.lisp")                ; from the checkout's own directory
;;;   (load "tests.lisp")
;;;   (carom-tests:run-all)

(in-package :cl-user)

(gdl:define-package :carom-tests
  (:export #:run-all))

(in-package :carom-tests)

(defvar *pass* 0)
(defvar *fail* 0)
(defvar *failures* nil)

(defmacro check (name form)
  `(handler-case
       (if ,form
           (incf *pass*)
           (progn (incf *fail*) (push (list ,name :failed) *failures*)))
     (error (e)
       (incf *fail*)
       (push (list ,name :error (princ-to-string e)) *failures*))))

(defun find-ball (balls id)
  (find id balls :key (lambda (b) (getf b :id))))

(defun test-physics ()
  (let ((tbl (gdl:make-object 'carom::billiard-table)))
    (check "table-dimensions"
           (and (= (the-object tbl carom::length) 2.54d0)
                (= (the-object tbl carom::width) 1.27d0)
                (= (the-object tbl carom::corner-r) 0.058d0)
                (= (the-object tbl carom::side-r) 0.052d0)
                (= (the-object tbl carom::ball-radius) 0.0285d0)
                (= (length (the-object tbl carom::pockets)) 6)))

    ;; Deterministic repeatability
    (let* ((balls (list (list :id 0 :x -0.5d0 :y 0.0d0 :active t)
                        (list :id 1 :x 0.0d0 :y 0.02d0 :active t)))
           (r1 (carom::cr-simulate-plist tbl balls '(:action :shoot :player-id "p1" :cue-origin (-0.5 0.0 0.76) :direction (1.0 0.03 0.0) :speed 2.4 :spin (0.2 -0.3))))
           (r2 (carom::cr-simulate-plist tbl balls '(:action :shoot :player-id "p1" :cue-origin (-0.5 0.0 0.76) :direction (1.0 0.03 0.0) :speed 2.4 :spin (0.2 -0.3)))))
      (check "deterministic-repeatability"
             (and (getf r1 :ok)
                  (equal (getf r1 :keyframes) (getf r2 :keyframes))
                  (equal (getf r1 :final-balls) (getf r2 :final-balls)))))

    ;; Straight collision
    (let* ((balls (list (list :id 0 :x -0.5d0 :y 0.0d0 :active t)
                        (list :id 1 :x -0.1d0 :y 0.0d0 :active t)))
           (res (carom::simulate-shot tbl balls :direction '(1.0 0.0 0.0) :speed 1.0d0 :spin '(0.0 0.0)))
           (b1 (find-ball (getf res :final-balls) 1)))
      (check "straight-collision"
             (and (eql (getf res :first-hit) 1)
                  (> (getf b1 :x) 0.1d0)
                  (some (lambda (e) (eq (getf e :type) :ball-hit)) (getf res :events)))))

    ;; Cushion bank
    (let* ((balls (list (list :id 0 :x 0.5d0 :y 0.0d0 :active t)))
           (res (carom::simulate-shot tbl balls :direction '(0.0 1.0 0.0) :speed 1.6d0 :spin '(0.0 0.0)))
           (ev (find :cushion-hit (getf res :events) :key (lambda (e) (getf e :type)))))
      (check "cushion-bank"
             (and ev
                  (eq (getf ev :wall) :top)
                  (member 0 (getf res :cushion-hit-balls)))))

    ;; Follow vs Stun vs Draw spin divergence
    (let* ((balls (list (list :id 0 :x -0.5d0 :y 0.0d0 :active t)
                        (list :id 1 :x -0.1d0 :y 0.0d0 :active t)))
           (r-stun (carom::simulate-shot tbl balls :direction '(1.0 0.0 0.0) :speed 1.0d0 :spin '(0.0 0.0)))
           (r-follow (carom::simulate-shot tbl balls :direction '(1.0 0.0 0.0) :speed 1.0d0 :spin '(0.0 0.9)))
           (r-draw (carom::simulate-shot tbl balls :direction '(1.0 0.0 0.0) :speed 1.0d0 :spin '(0.0 -0.9)))
           (x-stun (getf (find-ball (getf r-stun :final-balls) 0) :x))
           (x-follow (getf (find-ball (getf r-follow :final-balls) 0) :x))
           (x-draw (getf (find-ball (getf r-draw :final-balls) 0) :x)))
      (check "follow-draw-spin-divergence"
             (and (> x-follow (+ x-stun 0.15d0))
                  (< x-draw (- x-stun 0.05d0)))))

    ;; Left vs Right English cushion rebound divergence
    (let* ((balls (list (list :id 0 :x 0.5d0 :y 0.0d0 :active t)))
           (r-left (carom::simulate-shot tbl balls :direction '(0.0 1.0 0.0) :speed 2.2d0 :spin '(-0.9 0.0)))
           (r-right (carom::simulate-shot tbl balls :direction '(0.0 1.0 0.0) :speed 2.2d0 :spin '(0.9 0.0)))
           (x-left (getf (find-ball (getf r-left :final-balls) 0) :x))
           (x-right (getf (find-ball (getf r-right :final-balls) 0) :x)))
      (check "english-spin-divergence"
             (and (< x-left 0.0d0)
                  (> x-right 0.8d0)
                  (> (- x-right x-left) 1.0d0))))

    ;; Pocket capture
    (let* ((balls (list (list :id 0 :x 0.8d0 :y 0.25d0 :active t)
                        (list :id 3 :x 1.15d0 :y 0.53d0 :active t)))
           (res (carom::simulate-shot tbl balls :direction '(0.35 0.28 0.0) :speed 2.0d0 :spin '(0.0 0.0)))
           (b3 (find-ball (getf res :final-balls) 3)))
      (check "pocket-capture"
             (and (member 3 (getf res :pocketed))
                  (not (getf b3 :active))
                  (equal (getf b3 :pocket-id) "tr")
                  (some (lambda (e) (and (eq (getf e :type) :pocketed) (= (getf e :ball-id) 3)))
                        (getf res :events)))))

    ;; Scratch detection
    (let* ((balls (list (list :id 0 :x 0.9d0 :y 0.3d0 :active t)))
           (res (carom::simulate-shot tbl balls :direction '(0.37 0.335 0.0) :speed 1.8d0 :spin '(0.0 0.0)))
           (cue (find-ball (getf res :final-balls) 0)))
      (check "scratch-detection"
             (and (getf res :scratch?)
                  (not (getf cue :active))
                  (some (lambda (e) (eq (getf e :type) :scratch)) (getf res :events)))))))

(defun test-physics-roll-and-jaws ()
  (let ((tbl (gdl:make-object 'carom::billiard-table)))
    ;; (a) Lone ball stun / follow / draw ordering & no saturation (0.5 vs 1.0 distinct)
    (let* ((run-lone (lambda (sy)
                       (let* ((balls (list (list :id 0 :x -1.1d0 :y 0.0d0 :active t)))
                              (res (carom::simulate-shot tbl balls :direction '(1.0d0 0.0d0 0.0d0)
                                                         :speed 0.55d0 :spin (list 0.0d0 sy))))
                         (- (getf (find-ball (getf res :final-balls) 0) :x) -1.1d0))))
           (d-draw1 (funcall run-lone -1.0d0))
           (d-draw05 (funcall run-lone -0.5d0))
           (d-stun (funcall run-lone 0.0d0))
           (d-nat (funcall run-lone 0.4d0))
           (d-fol05 (funcall run-lone 0.5d0))
           (d-fol1 (funcall run-lone 1.0d0))
           ;; Also check post-contact cue-ball travel with 0.5 vs 1.0 draw
           (hit-balls (list (list :id 0 :x -0.6d0 :y 0.0d0 :active t)
                            (list :id 1 :x 0.4d0 :y 0.0d0 :active t)))
           (x-d05 (getf (find-ball (getf (carom::simulate-shot tbl hit-balls :direction '(1.0 0.0 0.0)
                                                              :speed 2.0d0 :spin '(0.0d0 -0.5d0))
                                         :final-balls)
                                   0)
                        :x))
           (x-d10 (getf (find-ball (getf (carom::simulate-shot tbl hit-balls :direction '(1.0 0.0 0.0)
                                                              :speed 2.0d0 :spin '(0.0d0 -1.0d0))
                                         :final-balls)
                                   0)
                        :x)))
      (check "lone-ball-spin-ordering"
             (and (< d-draw1 d-draw05 d-stun d-nat d-fol05 d-fol1)
                  (> (- d-fol1 d-fol05) 0.5d0)
                  (> (- x-d05 x-d10) 0.3d0))))

    ;; (b) Natural-roll strike (sy = 0.4) enters rolling immediately with zero sliding phase
    (let* ((balls (list (list :id 0 :x -1.0d0 :y 0.0d0 :active t)))
           (res (carom::simulate-shot tbl balls :direction '(1.0d0 0.0d0 0.0d0) :speed 0.50d0 :spin '(0.0d0 0.4d0)))
           (dx (- (getf (find-ball (getf res :final-balls) 0) :x) -1.0d0))
           (dur (getf res :duration))
           (a-roll (* (carom::cr-df (the-object tbl carom::rolling-friction))
                      (carom::cr-df (the-object tbl carom::gravity))))
           (eps (carom::cr-df (the-object tbl carom::stop-epsilon)))
           (analytic-dx (/ (- (* 0.50d0 0.50d0) (* eps eps)) (* 2.0d0 a-roll)))
           (analytic-dur (/ (- 0.50d0 eps) a-roll)))
      (check "natural-roll-zero-slide"
             (and (< (abs (- dx analytic-dx)) 0.002d0)
                  (< (abs (- dur analytic-dur)) 0.005d0))))

    ;; (c) 200-shot random full-rack stability sweep & 50-shot 12 m/s no-tunneling sweep
    (let ((oob 0) (overlap 0) (capped 0) (tunneled 0)
          (rack (carom::cr-rack-eight-ball))
          (r (carom::cr-df (the-object tbl carom::ball-radius)))
          (hl (carom::cr-df (the-object tbl carom::half-length)))
          (hw (carom::cr-df (the-object tbl carom::half-width))))
      (dotimes (i 200)
        (let* ((ang (* 0.45d0 (sin (* 1.7d0 i))))
               (spd (+ 1.0d0 (* 10.0d0 (abs (cos (* 2.3d0 i))))))
               (sx (* 0.8d0 (sin (* 3.1d0 i))))
               (sy (* 0.8d0 (cos (* 1.9d0 i))))
               (res (carom::simulate-shot tbl rack
                                          :direction (list (cos ang) (sin ang) 0.0d0)
                                          :speed spd :spin (list sx sy)))
               (active (remove-if-not (lambda (b) (getf b :active)) (getf res :final-balls))))
          (when (>= (getf res :duration) 23.99d0) (incf capped))
          (dolist (b active)
            (when (or (> (abs (getf b :x)) (+ hl 0.06d0))
                      (> (abs (getf b :y)) (+ hw 0.06d0)))
              (incf oob)))
          (loop for (a . rest) on active
                do (dolist (b rest)
                     (let ((dx (- (getf a :x) (getf b :x)))
                           (dy (- (getf a :y) (getf b :y))))
                       (when (< (sqrt (+ (* dx dx) (* dy dy))) (- (* 2.0d0 r) 0.001d0))
                         (incf overlap)))))))
      (dotimes (i 50)
        (let* ((off (* i 0.001d0))
               (balls (list (list :id 0 :x -0.8d0 :y 0.0d0 :active t)
                            (list :id 1 :x 0.0d0 :y off :active t)))
               (res (carom::simulate-shot tbl balls :direction '(1.0d0 0.0d0 0.0d0)
                                          :speed 12.0d0 :spin '(0.0d0 0.0d0))))
          (unless (eql (getf res :first-hit) 1) (incf tunneled))))
      (check "stability-200-and-no-tunnel-50"
             (and (zerop oob) (zerop overlap) (zerop capped) (zerop tunneled))))

    ;; (d) Exact shot determinism on complex jaw/rack shot
    (let* ((rack (carom::cr-rack-eight-ball))
           (r1 (carom::simulate-shot tbl rack :direction '(1.0d0 0.04d0 0.0d0) :speed 6.5d0 :spin '(0.4d0 -0.3d0)))
           (r2 (carom::simulate-shot tbl rack :direction '(1.0d0 0.04d0 0.0d0) :speed 6.5d0 :spin '(0.4d0 -0.3d0))))
      (check "exact-shot-determinism-with-jaws"
             (and (equal (getf r1 :keyframes) (getf r2 :keyframes))
                  (equal (getf r1 :events) (getf r2 :events))
                  (equal (getf r1 :final-balls) (getf r2 :final-balls)))))

    ;; (e) Pocket jaws: rail-hugged corner shot drops in; jaw clip rattles back out; slow ball hangs on lip
    (let* ((r (carom::cr-df (the-object tbl carom::ball-radius)))
           (hw (carom::cr-df (the-object tbl carom::half-width)))
           (b-hug (list (list :id 1 :x 0.0d0 :y (- hw r) :active t)
                        (list :id 0 :x -0.3d0 :y (- hw r) :active t)))
           (r-hug (carom::simulate-shot tbl b-hug :direction '(1.0d0 0.0d0 0.0d0) :speed 2.2d0 :spin '(0.0d0 0.0d0)))
           (b-clip (list (list :id 0 :x 0.95d0 :y 0.553d0 :active t)))
           (r-clip (carom::simulate-shot tbl b-clip :direction '(1.0d0 0.0d0 0.0d0) :speed 3.5d0 :spin '(0.0d0 0.0d0)))
           (b-hang (list (list :id 0 :x 1.05d0 :y 0.48d0 :active t)))
           (r-hang (carom::simulate-shot tbl b-hang :direction '(0.22d0 0.145d0 0.0d0) :speed 0.26d0 :spin '(0.0d0 0.4d0)))
           (c-hang (find-ball (getf r-hang :final-balls) 0)))
      (check "pocket-jaws-rail-hug-and-rattle"
             (and (member 1 (getf r-hug :pocketed))
                  (equal (getf (find-ball (getf r-hug :final-balls) 1) :pocket-id) "tr")
                  (not (getf r-clip :scratch?))
                  (getf (find-ball (getf r-clip :final-balls) 0) :active)
                  (member 0 (getf r-clip :cushion-hit-balls))
                  (not (getf r-hang :scratch?))
                  (getf c-hang :active)
                  (> (getf c-hang :x) 1.18d0))))))

(defun test-rules ()
  (let ((tbl (gdl:make-object 'carom::billiard-table)))
    ;; 8-ball rack
    (let ((r8 (carom::cr-rack-eight-ball)))
      (check "eight-ball-rack"
             (and (= (length r8) 16)
                  (= (getf (find-ball r8 0) :x) -0.635d0)
                  (= (getf (find-ball r8 1) :x) 0.635d0)
                  (= (getf (find-ball r8 8) :y) 0.0d0))))

    ;; 9-ball rack
    (let ((r9 (carom::cr-rack-nine-ball)))
      (check "nine-ball-rack"
             (and (= (length r9) 10)
                  (find-ball r9 1)
                  (find-ball r9 9))))

    ;; 8-ball open table claim
    (let* ((st (list :mode :eight-ball
                     :balls (list (list :id 0 :x 0.0d0 :y 0.0d0 :active t)
                                  (list :id 2 :x 0.5d0 :y 0.0d0 :active t)
                                  (list :id 8 :x -0.5d0 :y 0.3d0 :active t)
                                  (list :id 11 :x -0.5d0 :y -0.3d0 :active t))
                     :turn "p1" :break? nil :groups nil :ball-in-hand nil :phase :playing :winner nil :shot-count 1))
           (sim (list :ok t :first-hit 2 :pocketed '(2) :cushion-hit-balls '(2) :scratch? nil
                      :final-balls (list (list :id 0 :x 0.4d0 :y 0.0d0 :active t)
                                         (list :id 2 :x 1.27d0 :y 0.635d0 :active nil :pocket-id "tr")
                                         (list :id 8 :x -0.5d0 :y 0.3d0 :active t)
                                         (list :id 11 :x -0.5d0 :y -0.3d0 :active t))))
           (next (carom::cr-apply-shot-outcome tbl st sim "p1")))
      (check "eight-ball-claim-solid"
             (and (eq (carom::cr-player-group next "p1") :solid)
                  (eq (carom::cr-player-group next "p2") :stripe)
                  (equal (getf next :turn) "p1")
                  (eq (getf next :phase) :playing))))

    ;; 8-ball wrong first hit foul -> ball in hand
    (let* ((st (list :mode :eight-ball
                     :balls (list (list :id 0 :x 0.0d0 :y 0.0d0 :active t)
                                  (list :id 2 :x 0.5d0 :y 0.0d0 :active t)
                                  (list :id 8 :x -0.5d0 :y 0.3d0 :active t)
                                  (list :id 11 :x -0.5d0 :y -0.3d0 :active t))
                     :turn "p1" :break? nil :groups '(("p1" . :solid) ("p2" . :stripe))
                     :ball-in-hand nil :phase :playing :winner nil :shot-count 2))
           (sim (list :ok t :first-hit 11 :pocketed nil :cushion-hit-balls '(11) :scratch? nil
                      :final-balls (getf st :balls)))
           (next (carom::cr-apply-shot-outcome tbl st sim "p1")))
      (check "eight-ball-wrong-hit-foul"
             (and (equal (getf next :turn) "p2")
                  (eq (getf next :ball-in-hand) :anywhere)
                  (getf next :last-foul))))

    ;; 8-ball early loss & clean win
    (let* ((st-early (list :mode :eight-ball
                           :balls (list (list :id 0 :x 0.0d0 :y 0.0d0 :active t)
                                        (list :id 2 :x 0.5d0 :y 0.0d0 :active t)
                                        (list :id 8 :x 0.9d0 :y 0.2d0 :active t))
                           :turn "p1" :break? nil :groups '(("p1" . :solid) ("p2" . :stripe))
                           :ball-in-hand nil :phase :playing :winner nil :shot-count 3))
           (sim-8 (list :ok t :first-hit 8 :pocketed '(8) :cushion-hit-balls nil :scratch? nil
                        :final-balls (list (list :id 0 :x 0.8d0 :y 0.2d0 :active t)
                                           (list :id 2 :x 0.5d0 :y 0.0d0 :active t)
                                           (list :id 8 :x 1.27d0 :y 0.635d0 :active nil))))
           (res-early (carom::cr-apply-shot-outcome tbl st-early sim-8 "p1"))
           (st-clear (list :mode :eight-ball
                           :balls (list (list :id 0 :x 0.0d0 :y 0.0d0 :active t)
                                        (list :id 8 :x 0.9d0 :y 0.2d0 :active t)
                                        (list :id 11 :x -0.4d0 :y 0.2d0 :active t))
                           :turn "p1" :break? nil :groups '(("p1" . :solid) ("p2" . :stripe))
                           :ball-in-hand nil :phase :playing :winner nil :shot-count 5))
           (res-win (carom::cr-apply-shot-outcome tbl st-clear sim-8 "p1")))
      ;; 8-ball pocketed on the break with a scratch: re-spot, opponent's ball in hand
      ;; behind the head string, no winner.
      (let* ((rack (carom::cr-rack-eight-ball))
             (st-break (list :mode :eight-ball :balls rack :turn "p1" :break? t :groups nil
                             :ball-in-hand :behind-head-string :phase :playing :winner nil :shot-count 0))
             (sim-break (list :ok t :first-hit 1 :pocketed '(8) :cushion-hit-balls '(3 4 5) :scratch? t
                              :final-balls (mapcar (lambda (b)
                                                     (if (member (getf b :id) '(0 8))
                                                         (list :id (getf b :id) :x 1.27d0 :y 0.635d0 :active nil)
                                                         (copy-list b)))
                                                   rack)))
             (res-break (carom::cr-apply-shot-outcome tbl st-break sim-break "p1"))
             (eight (find-ball (getf res-break :balls) 8))
             (cue (find-ball (getf res-break :balls) 0)))
        (check "eight-ball-break-scratch-is-not-a-loss"
               (and (eq (getf res-break :phase) :playing)
                    (null (getf res-break :winner))
                    (equal (getf res-break :turn) "p2")
                    (eq (getf res-break :ball-in-hand) :behind-head-string)
                    (getf eight :active)
                    (getf cue :active)
                    (<= (getf cue :x) -0.635d0))))
      (check "eight-ball-early-loss"
             (and (eq (getf res-early :phase) :finished)
                  (equal (getf res-early :winner) "p2")))
      (check "eight-ball-clean-win"
             (and (eq (getf res-win :phase) :finished)
                  (equal (getf res-win :winner) "p1"))))

    ;; 9-ball lowest-hit foul & 9-ball foul respot & legal win
    (let* ((st9 (list :mode :nine-ball
                      :balls (list (list :id 0 :x 0.0d0 :y 0.0d0 :active t)
                                   (list :id 3 :x 0.3d0 :y 0.1d0 :active t)
                                   (list :id 9 :x 0.8d0 :y 0.2d0 :active t))
                      :turn "p1" :break? nil :groups nil :ball-in-hand nil :phase :playing :winner nil :shot-count 1))
           (sim-foul9 (list :ok t :first-hit 9 :pocketed '(9) :cushion-hit-balls nil :scratch? nil
                            :final-balls (list (list :id 0 :x 0.7d0 :y 0.2d0 :active t)
                                               (list :id 3 :x 0.3d0 :y 0.1d0 :active t)
                                               (list :id 9 :x 1.27d0 :y 0.635d0 :active nil))))
           (res-foul9 (carom::cr-apply-shot-outcome tbl st9 sim-foul9 "p1"))
           (st9-win (list :mode :nine-ball
                          :balls (list (list :id 0 :x 0.0d0 :y 0.0d0 :active t)
                                       (list :id 9 :x 0.8d0 :y 0.2d0 :active t))
                          :turn "p1" :break? nil :groups nil :ball-in-hand nil :phase :playing :winner nil :shot-count 4))
           (res-win9 (carom::cr-apply-shot-outcome tbl st9-win sim-foul9 "p1")))
      (check "nine-ball-foul-respot"
             (and (eq (getf res-foul9 :phase) :playing)
                  (equal (getf res-foul9 :turn) "p2")
                  (eq (getf res-foul9 :ball-in-hand) :anywhere)
                  (getf (find-ball (getf res-foul9 :balls) 9) :active)))
      (check "nine-ball-legal-win"
             (and (eq (getf res-win9 :phase) :finished)
                  (equal (getf res-win9 :winner) "p1"))))

    ;; Rail rule: a cushion the cue ball struck BEFORE its first contact does not count.
    ;; The cue banks off the top rail, then rolls softly into the 1, and nothing reaches a
    ;; rail afterwards: a foul.
    (let* ((balls (list (list :id 0 :x -0.6d0 :y 0.45d0 :active t)
                        (list :id 1 :x -0.48d0 :y 0.30d0 :active t)
                        (list :id 9 :x 0.9d0 :y -0.4d0 :active t)))
           (sim (carom::simulate-shot tbl balls :direction '(0.2d0 1.0d0 0.0d0) :speed 0.72d0 :spin '(0.0 0.0)))
           (st (list :mode :eight-ball :balls balls :turn "p1" :break? nil
                     :groups '(("p1" . :solid) ("p2" . :stripe))
                     :ball-in-hand nil :phase :playing :winner nil :shot-count 4))
           (next (carom::cr-apply-shot-outcome tbl st sim "p1")))
      (check "rail-before-contact-does-not-count"
             (and (eql (getf sim :first-hit) 1)
                  (null (getf sim :pocketed))
                  (member 0 (getf sim :cushion-hit-balls))
                  (null (getf sim :cushion-after-contact-balls))
                  (equal (getf next :turn) "p2")
                  (eq (getf next :ball-in-hand) :anywhere)
                  (search "rail" (or (getf next :last-foul) "")))))

    ;; Ball-in-hand placement validation & AI shot planner
    (let ((balls (list (list :id 0 :x -0.635d0 :y 0.0d0 :active t)
                       (list :id 1 :x 1.15d0 :y 0.53d0 :active t))))
      (check "ball-in-hand-validation"
             (and (carom::cr-valid-cue-placement-p tbl balls -0.8d0 0.1d0 :behind-head-string t)
                  (not (carom::cr-valid-cue-placement-p tbl balls 0.2d0 0.0d0 :behind-head-string t))
                  (not (carom::cr-valid-cue-placement-p tbl balls 1.15d0 0.53d0))
                  (not (carom::cr-valid-cue-placement-p tbl balls 2.0d0 0.0d0))))
      (let* ((st-ai (list :mode :eight-ball :balls balls :turn "p2" :break? nil :groups '(("p2" . :solid)) :ball-in-hand nil :phase :playing :shot-count 1))
             (plan (carom::cr-plan-ai-shot tbl st-ai "p2"))
             (sim (carom::simulate-shot tbl balls :direction (getf plan :direction) :speed (getf plan :speed) :spin (getf plan :spin))))
        (check "ai-shot-planner-sinks-hangar"
               (and (member 1 (getf sim :pocketed))))))))

(defun test-table-and-avatars ()
  (let* ((tname (carom::cr-fresh-table-name))
         (tbl (carom::cr-find-table tname :mode :eight-ball))
         (s1 (carom::cr-table-join! tbl "visitor-alpha" "p1"))
         (s2 (carom::cr-table-join! tbl "visitor-beta" "p2"))
         (s3 (carom::cr-table-join! tbl "visitor-gamma")))
    (check "table-join-seats"
           (and (equal s1 "p1")
                (equal s2 "p2")
                (eq s3 :taken)))

    ;; Out-of-turn shot rejected, in-turn shot succeeds
    (let ((bad-shot (carom::cr-table-shoot! tbl "visitor-beta" :direction '(1.0 0.0 0.0) :speed 2.0))
          (good-shot (carom::cr-table-shoot! tbl "visitor-alpha" :direction '(1.0 0.0 0.0) :speed 3.0)))
      (check "table-turn-enforcement"
             (and (not (getf bad-shot :ok))
                  (getf good-shot :ok)
                  (>= (getf good-shot :shot-seq) 1))))

    ;; Leave & rejoin
    (carom::cr-table-leave! tbl "visitor-beta")
    (let ((s3b (carom::cr-table-join! tbl "visitor-gamma")))
      (check "table-leave-and-rejoin" (equal s3b "p2")))

    ;; 15-20 Hz avatar pose buffer relay + JSON encoding
    (carom::cr-table-update-pose!
     tbl "visitor-alpha"
     (carom::cr-json-hash "head" #(0.1 1.55 1.1 0 0 0 1)
                          "leftHand" #(-0.15 0.9 0.3 0 0 0 1)
                          "rightHand" #(0.2 0.9 0.7 0 0 0 1)
                          "aiming" t
                          "cueOrigin" #(-0.635 0.8 0.0)
                          "cueDir" #(1.0 0.0 0.0)
                          "timestamp" 1234.5)
     :name "Alpha" :seat "p1")
    (carom::cr-table-update-pose!
     tbl "visitor-gamma"
     (carom::cr-json-hash "head" #(0.5 1.5 -1.1 0 1 0 0)
                          "aiming" yason:false
                          "timestamp" 1234.6)
     :name "Gamma" :seat "p2")
    (let* ((for-gamma (carom::cr-table-poses-json tbl "visitor-gamma"))
           (st-json (carom::cr-table-state-json tbl :visitor-id "visitor-alpha"))
           (encoded (with-output-to-string (s) (yason:encode st-json s))))
      (check "avatar-pose-relay"
             (and (= (length for-gamma) 1)
                  (stringp (gethash "playerId" (aref for-gamma 0)))
                  (eq (gethash "aiming" (aref for-gamma 0)) t)
                  (> (length encoded) 200)))
      ;; The relay must not hand other viewers a visitor's key (the key seats its holder),
      ;; and the avatar's id must stay the same from one pose to the next.
      (carom::cr-table-update-pose! tbl "visitor-alpha" (carom::cr-json-hash "timestamp" 1300.0) :name "Alpha" :seat "p1")
      (let ((again (carom::cr-table-poses-json tbl "visitor-gamma"))
            (encoded-poses (with-output-to-string (s) (yason:encode (carom::cr-table-poses-json tbl) s))))
        (check "avatar-relay-hides-visitor-keys"
               (and (not (search "visitor-alpha" encoded-poses))
                    (not (search "visitor-gamma" encoded-poses))
                    (equal (gethash "playerId" (aref again 0))
                           (gethash "playerId" (aref for-gamma 0)))))))))

(defun test-seat-security ()
  ;; A visitor whose key is "computer" must not hold the computer's seat.
  (let ((tbl (carom::cr-find-table (carom::cr-fresh-table-name) :mode :eight-ball)))
    (carom::cr-table-join! tbl "visitor-human" "p1")
    (carom::cr-table-seat-computer! tbl "p2")
    (check "computer-seat-not-claimable-by-key"
           (and (equal (carom::cr-table-seat-of tbl "visitor-human") "p1")
                (null (carom::cr-table-seat-of tbl "computer"))
                (equal (carom::cr-holder-name (the-object tbl carom::p2-holder)
                                              (the-object tbl carom::p2-computer?))
                       "Computer")))
    (carom::cr-table-leave! tbl "computer")
    (check "computer-seat-not-vacated-by-key"
           (the-object tbl carom::p2-computer?))
    ;; Only a seated player re-racks: a watcher's request is refused and changes nothing.
    (carom::cr-table-shoot! tbl "visitor-human" :direction '(1.0 0.0 0.0) :speed 3.0)
    (let* ((seq (the-object tbl carom::shot-seq))
           (by-watcher (carom::cr-table-new-game! tbl "visitor-watcher"))
           (seq-after-watcher (the-object tbl carom::shot-seq))
           (by-player (carom::cr-table-new-game! tbl "visitor-human")))
      (check "rerack-only-by-a-seated-player"
             (and (not (getf by-watcher :ok))
                  (= seq seq-after-watcher)
                  (getf by-player :ok)
                  (= (the-object tbl carom::shot-seq) (1+ seq))
                  (getf (the-object tbl carom::game-state) :break?))))))

(defun test-input-hardening ()
  ;; What a browser may send in place of numbers: strings, objects, NIL, huge integers.
  ;; None may signal; each takes its default or is refused.
  (let ((tbl (carom::cr-find-table (carom::cr-fresh-table-name) :mode :practice))
        (obj (make-hash-table :test 'equal)))
    (carom::cr-table-join! tbl "visitor-solo" "p1")
    (let ((results
            (list (carom::cr-table-shoot! tbl "visitor-solo" :direction "abc" :speed "fast" :spin obj)
                  (carom::cr-table-shoot! tbl "visitor-solo" :direction (list (expt 10 400) 1d300) :speed (expt 10 400) :spin (list "x" nil))
                  (carom::cr-table-shoot! tbl "visitor-solo" :direction (vector 0 0 0) :speed -5 :spin (vector 9 9)))))
      (check "shot-inputs-sanitized"
             (every (lambda (r) (getf r :ok)) results)))
    (check "placement-inputs-sanitized"
           (let ((r (carom::cr-table-place-cue-ball! tbl "visitor-solo" "left" (expt 10 400))))
             (and (listp r) (not (getf r :ok)))))
    (check "pose-inputs-sanitized"
           (progn
             (carom::cr-table-update-pose!
              tbl "visitor-solo"
              (carom::cr-json-hash "head" (vector (expt 10 400) "a" nil obj 1 2 3)
                                   "leftHand" "not-a-vector"
                                   "aiming" "yes"
                                   "timestamp" (expt 10 400)))
             (let ((p (aref (carom::cr-table-poses-json tbl) 0)))
               (and (every #'numberp (gethash "head" p))
                    (eq (gethash "aiming" p) yason:false)))))))

(defun test-table-registry-cap ()
  ;; The registry never grows past its cap: unseated idle tables give way, then it refuses.
  (let ((carom::*cr-tables* (make-hash-table :test 'equal))
        (carom::*cr-max-tables* 3))
    (let ((t1 (carom::cr-find-table "cap-one"))
          (t2 (carom::cr-find-table "cap-two"))
          (t3 (carom::cr-find-table "cap-three")))
      (carom::cr-table-join! t1 "visitor-cap1" "p1")
      (carom::cr-table-join! t2 "visitor-cap2" "p1")
      (let ((refused (carom::cr-find-table "cap-four")))
        (the-object t3 (set-slot! :last-active (- (get-universal-time) 3600)))
        (let ((admitted (carom::cr-find-table "cap-five")))
          (check "table-registry-cap"
                 (and t1 t2 t3
                      (null refused)
                      admitted
                      (null (carom::cr-lookup-table "cap-three"))
                      (carom::cr-lookup-table "cap-one")
                      (= (hash-table-count carom::*cr-tables*) 3))))))))

(defun test-ai-step-once ()
  ;; Two browsers at a vs-computer table both ask for the computer's turn after the same
  ;; shot: only the first ask plays.
  (let ((tbl (carom::cr-find-table (carom::cr-fresh-table-name) :mode :eight-ball)))
    (carom::cr-table-join! tbl "visitor-ai-human" "p1")
    (carom::cr-table-seat-computer! tbl "p2")
    (let ((st (copy-list (the-object tbl carom::game-state))))
      (setf (getf st :turn) "p2" (getf st :break? ) nil (getf st :ball-in-hand) nil (getf st :shot-count) 1)
      (the-object tbl (set-slot! :game-state st)))
    (let* ((seen (the-object tbl carom::shot-seq))
           (first-ask (carom::cr-table-maybe-ai-shot! tbl :expect-seq seen))
           (seq-after-first (the-object tbl carom::shot-seq))
           (second-ask (progn
                         ;; still the computer's turn (as after a ball it pocketed)
                         (let ((st (copy-list (the-object tbl carom::game-state))))
                           (setf (getf st :turn) "p2" (getf st :phase) :playing)
                           (the-object tbl (set-slot! :game-state st)))
                         (carom::cr-table-maybe-ai-shot! tbl :expect-seq seen))))
      (check "ai-step-plays-once-per-position"
             (and (getf first-ask :ok)
                  (= seq-after-first (1+ seen))
                  (not (getf second-ask :ok))
                  (= (the-object tbl carom::shot-seq) seq-after-first))))
    ;; A shot planned against an older position is refused.
    (check "stale-shot-refused"
           (let ((r (carom::cr-table-shoot! tbl "visitor-ai-human" :direction '(1.0 0.0 0.0) :speed 2.0
                                            :expect-seq (1- (the-object tbl carom::shot-seq)))))
             (and (not (getf r :ok)) (getf r :stale))))))

(defun test-seat-labels ()
  ;; A seated player who gave no name is a player, not an open seat.
  (let ((tbl (carom::cr-find-table (carom::cr-fresh-table-name) :mode :eight-ball)))
    (carom::cr-table-join! tbl "visitor-named" "p1")
    (carom::cr-remember-name "visitor-named" "Ada")
    (carom::cr-table-join! tbl "visitor-unnamed" "p2")
    (let* ((seats (gethash "seats" (carom::cr-table-state-json tbl :visitor-id "visitor-named")))
           (p1 (gethash "p1" seats))
           (p2 (gethash "p2" seats)))
      (check "unnamed-seated-player-not-shown-open"
             (and (equal (gethash "name" p1) "Ada")
                  (equal (gethash "name" p2) "Player 2")
                  (equal (carom::cr-holder-name (the-object tbl carom::p2-holder) nil "Open Seat" "Player 2")
                         "Player 2")
                  (equal (carom::cr-holder-name nil nil "Open Seat" "Player 2") "Open Seat"))))))

(defun max-fraction-digits (text)
  "The longest run of digits after a decimal point in TEXT."
  (let ((best 0) (run nil))
    (loop for ch across text
          do (cond ((char= ch #\.) (setf run 0))
                   ((and run (digit-char-p ch)) (incf run) (setf best (max best run)))
                   (t (setf run nil))))
    best))

(defun test-shot-payload ()
  ;; A hard break is the biggest replay a player downloads.  Keyframe
  ;; numbers go out with at most four decimals (single-floats once printed
  ;; as 0.10199999809265137), which keeps the break under 120 KB.
  (let* ((tbl (make-object 'carom::billiard-table))
         (sim (carom::simulate-shot tbl (carom::cr-rack-balls :eight-ball)
                                    :direction '(1.0d0 0.01d0 0.0d0) :speed 9.0d0 :spin '(0.0 0.0)))
         (shot (carom::cr-shot-to-json 1 "p1" sim :speed 9.0 :direction '(1.0 0.01 0.0)))
         (all (with-output-to-string (s) (yason:encode shot s)))
         (frames (with-output-to-string (s) (yason:encode (gethash "keyframes" shot) s))))
    (check "break-payload-compact"
           (and (< (length all) 120000)
                (<= (max-fraction-digits frames) 4)))))

(defun test-copy-link-app-url ()
  (let ((js (carom::cr-page-js "poll()" "arrive()" "link()" "k" "ak" "n" "t")))
    (check "copy-link-uses-app-entry"
           (and (search "caromShareUrl" js)
                (search "/prompt-lab/d/" js)
                (search "/prompt-lab/app" js)
                (not (search "var u = new URL(window.location.href);" js))))))

(defun test-vr-table-and-cue-js ()
  (let ((js3 carom::*cr-3d-js*)
        (js-all carom::*cr-client-js*))
    (check "table-surface-no-z-fighting"
           (and (search "precision highp float;" js3)
                (not (search "precision mediump float;" js3))
                (search "H - 0.068" js3)
                (not (search "H - 0.055" js3))
                (search "H + 0.0125" js3)
                (search "0.055" js3)
                (search "H + 0.0025" js3)
                (search "H + 0.004" js3)
                (search "H + 0.006" js3)
                (search "H + 0.008" js3)))
    (check "vr-cue-controls-and-placard"
           (and (search "strokeOffset" js3)
                (search "strokeMinOffset" js3)
                (search "smoothVStroke" js3)
                (search "rTrigPrev" js3)
                (search "dualGripUsed" js3)
                (search "aimAng - Math.PI * 0.5" js3)
                (search "bridgeSnapped" js3)
                (search "oneHand" js3)
                (search "pointerRay" js3)
                (search "getVrPlacardTexture" js3)
                (search "setSpin" js-all)))))

(defun run-all ()
  (setf *pass* 0 *fail* 0 *failures* nil)
  (test-physics)
  (test-physics-roll-and-jaws)
  (test-rules)
  (test-table-and-avatars)
  (test-seat-security)
  (test-input-hardening)
  (test-table-registry-cap)
  (test-ai-step-once)
  (test-shot-payload)
  (test-seat-labels)
  (test-copy-link-app-url)
  (test-vr-table-and-cue-js)
  (let ((res (list :ok (zerop *fail*)
                   :passed *pass*
                   :failed *fail*
                   :total (+ *pass* *fail*)
                   :failures (nreverse *failures*))))
    (format t "~&Carom tests: ~d of ~d passed (~d failed)~%" *pass* (+ *pass* *fail*) *fail*)
    (when *failures*
      (format t "  Failures: ~s~%" (getf res :failures)))
    res))
