;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; physics.lisp -- Regulation 9ft billiard table and deterministic sub-stepped 2D physics solver.
;;; Carom, WebXR Billiards in Gendl.

(in-package :carom)

(defparameter *cr-table-length* 2.54d0
  "Regulation 9ft slate playing surface length in meters (X in [-1.27, +1.27]).")

(defparameter *cr-table-width* 1.27d0
  "Regulation 9ft slate playing surface width in meters (Y in [-0.635, +0.635]).")

(defparameter *cr-table-height* 0.76d0
  "Table slate surface height above the floor in meters.")

(defparameter *cr-ball-radius* 0.0285d0
  "Standard 57 mm billiard ball radius in meters.")

(defparameter *cr-corner-pocket-radius* 0.058d0
  "Corner pocket capture circle radius in meters.")

(defparameter *cr-side-pocket-radius* 0.052d0
  "Side pocket capture circle radius in meters.")

(define-object billiard-table ()
  :documentation
  (:description "Regulation 9ft 2:1 slate billiard table model with 6 pocket bounding
circles, ball radius, cushion restitution, and friction coefficients."
   :author "Genworks International")
  :input-slots
  ((length *cr-table-length*)
   (width *cr-table-width*)
   (surface-height *cr-table-height*)
   (ball-radius *cr-ball-radius*)
   (corner-r *cr-corner-pocket-radius*)
   (side-r *cr-side-pocket-radius*)
   (cushion-restitution 0.78d0)
   (ball-restitution 0.95d0)
   (sliding-friction 0.20d0)
   (rolling-friction 0.015d0)
   (gravity 9.81d0)
   (substep-dt 0.002d0)
   (keyframe-dt 0.024d0)
   (stop-epsilon 0.005d0)
   (max-steps 12000))
  :computed-slots
  ((half-length (* 0.5d0 (the length)))
   (half-width (* 0.5d0 (the width)))
   (pockets
    (let ((hl (the half-length))
          (hw (the half-width))
          (cr (the corner-r))
          (sr (the side-r)))
      (list
       (list :id "tl" :x (- hl) :y hw    :r cr :kind :corner)
       (list :id "tr" :x hl     :y hw    :r cr :kind :corner)
       (list :id "bl" :x (- hl) :y (- hw) :r cr :kind :corner)
       (list :id "br" :x hl     :y (- hw) :r cr :kind :corner)
       (list :id "tm" :x 0.0d0  :y hw    :r sr :kind :side)
       (list :id "bm" :x 0.0d0  :y (- hw) :r sr :kind :side))))))

(defstruct cr-sim-ball
  (id 0 :type fixnum)
  (x 0.0d0 :type double-float)
  (y 0.0d0 :type double-float)
  (vx 0.0d0 :type double-float)
  (vy 0.0d0 :type double-float)
  (spin-side 0.0d0 :type double-float)
  (spin-long 0.0d0 :type double-float)
  (aim-dx 0.0d0 :type double-float)
  (aim-dy 0.0d0 :type double-float)
  (cue-hit-count 0 :type fixnum)
  (active t)
  (pocket-id nil))

(defun cr-df (x)
  "Coerce number X to double-float."
  (coerce x 'double-float))

(defun cr-num (x default &optional (lo -1.0d3) (hi 1.0d3))
  "X as a double-float clamped to [LO, HI] when X is a real number of sane size, else DEFAULT.
For values that arrive from a browser: strings, objects, NIL and huge integers become DEFAULT."
  (if (and (realp x) (< (abs x) 1.0d15))
      (cr-clamp (coerce x 'double-float) (cr-df lo) (cr-df hi))
      default))

(defun cr-num-list (v n default &optional (lo -1.0d3) (hi 1.0d3))
  "The first N elements of list or vector V as numbers (see CR-NUM), or DEFAULT when V is not
a list or vector (a string is not one) of at least N elements."
  (if (and (or (listp v) (vectorp v)) (not (stringp v)) (>= (length v) n))
      (loop for i below n
            collect (cr-num (elt v i) 0.0d0 lo hi))
      default))

(defun cr-round4 (x)
  "Round number X to 4 decimal places for compact JSON keyframes.
The result stays a double-float: the JSON writer prints every float as a
double, so a single-float such as 0.102 went out as 0.10199999809265137."
  (/ (fround (* (cr-df x) 10000.0d0)) 10000.0d0))

(defun cr-round3 (x)
  "Round number X to 3 decimal places, as a double-float (see cr-round4)."
  (/ (fround (* (cr-df x) 1000.0d0)) 1000.0d0))

(defun cr-clamp (val lo hi)
  (max lo (min hi val)))

(defun cr-normalize-2d (dx dy)
  (let* ((fx (cr-df dx))
         (fy (cr-df dy))
         (len (sqrt (+ (* fx fx) (* fy fy)))))
    (if (> len 1.0d-9)
        (values (/ fx len) (/ fy len) len)
        (values 1.0d0 0.0d0 0.0d0))))

(defun cr-clamp-spin (sx sy)
  "Clamp normalized cue tip offset (SX SY) inside the unit circle."
  (let* ((x (cr-clamp (cr-df sx) -1.0d0 1.0d0))
         (y (cr-clamp (cr-df sy) -1.0d0 1.0d0))
         (r2 (+ (* x x) (* y y))))
    (if (> r2 1.0d0)
        (let ((inv (/ 1.0d0 (sqrt r2))))
          (values (* x inv) (* y inv)))
        (values x y))))

(defun cr-make-sim-balls (balls)
  "Build a vector of CR-SIM-BALL from a list of ball plists (:id n :x x :y y :active t/nil)."
  (map 'vector
       (lambda (b)
         (make-cr-sim-ball
          :id (getf b :id)
          :x (cr-df (getf b :x 0.0d0))
          :y (cr-df (getf b :y 0.0d0))
          :active (if (member :active b) (and (getf b :active) t) t)
          :pocket-id (getf b :pocket-id)))
       balls))

(defun cr-snapshot-frame (time sim-balls &optional prev-coords)
  "Capture compact frame (T ((ID X Y) ...))."
  (let ((entries nil))
    (loop for b across sim-balls
          when (cr-sim-ball-active b)
            do (let* ((id (cr-sim-ball-id b))
                      (rx (cr-round4 (cr-sim-ball-x b)))
                      (ry (cr-round4 (cr-sim-ball-y b)))
                      (prev (and prev-coords (gethash id prev-coords))))
                 (when (or (null prev)
                           (> (abs (- rx (car prev))) 0.0002)
                           (> (abs (- ry (cdr prev))) 0.0002))
                   (when prev-coords
                     (setf (gethash id prev-coords) (cons rx ry)))
                   (push (list id rx ry) entries))))
    (when entries
      (list (cr-round3 time) (nreverse entries)))))

(defun cr-export-balls (sim-balls)
  "Convert simulation vector back to clean ball plists."
  (loop for b across sim-balls
        collect (list :id (cr-sim-ball-id b)
                      :x (cr-df (cr-sim-ball-x b))
                      :y (cr-df (cr-sim-ball-y b))
                      :active (cr-sim-ball-active b)
                      :pocket-id (cr-sim-ball-pocket-id b))))

(defun cr-in-pocket-mouth-p (x y pockets)
  "True when (X, Y) lies inside any pocket capture circle."
  (loop for p in pockets
        for px = (cr-df (getf p :x))
        for py = (cr-df (getf p :y))
        for pr = (cr-df (getf p :r))
        for dx = (- x px)
        for dy = (- y py)
        when (<= (+ (* dx dx) (* dy dy)) (* pr pr))
          return p))

(defun cr-apply-cushion-bounce! (b nx ny rest-c cushion-hits-ht wall-key time events-ref &optional after-contact-ht)
  "Reflect ball B against cushion with inward unit normal (NX, NY) and English spin transfer.
Records B in CUSHION-HITS-HT, and in AFTER-CONTACT-HT when that is given (the caller gives it
once the cue ball has struck an object ball)."
  (let* ((vx (cr-sim-ball-vx b))
         (vy (cr-sim-ball-vy b))
         ;; Tangent pointing to shooter's right when looking into the wall
         (tx (- ny))
         (ty nx)
         (vn (+ (* vx nx) (* vy ny))))
    (when (< vn 0.0d0)
      (let* ((impact (abs vn))
             ;; Right english (spin-side > 0) kicks along (tx, ty)
             (spin-kick (* 0.34d0 (cr-sim-ball-spin-side b) (min 1.0d0 (/ impact 1.5d0))))
             (vt (+ (* vx tx) (* vy ty) spin-kick))
             (new-vn (* (- vn) rest-c)))
        (setf (cr-sim-ball-vx b) (+ (* new-vn nx) (* vt tx))
              (cr-sim-ball-vy b) (+ (* new-vn ny) (* vt ty))
              (cr-sim-ball-spin-side b) (* (cr-sim-ball-spin-side b) 0.55d0)
              (cr-sim-ball-spin-long b) (* (cr-sim-ball-spin-long b) 0.65d0))
        (setf (gethash (cr-sim-ball-id b) cushion-hits-ht) t)
        (when after-contact-ht
          (setf (gethash (cr-sim-ball-id b) after-contact-ht) t))
        (let ((last-wall (car (cdr wall-key))))
          (when (or (null last-wall) (> (- time last-wall) 0.03d0))
            (push (list :type :cushion-hit
                        :ball-id (cr-sim-ball-id b)
                        :wall (car wall-key)
                        :x (cr-round4 (cr-sim-ball-x b))
                        :y (cr-round4 (cr-sim-ball-y b))
                        :speed (cr-round3 impact)
                        :time (cr-round3 time))
                  (car events-ref))))))))

(defun simulate-shot (table balls &key action player-id cue-origin direction speed spin)
  "Run deterministic sub-stepped 2D billiards physics for a shot on TABLE.
Accepts (:action :shoot :player-id ID :cue-origin (x y z) :direction (dx dy dz) :speed S :spin (sx sy)).
Returns plist (:ok t :player-id ... :keyframes (...) :events (...) :final-balls (...)
               :first-hit id-or-nil :pocketed (...) :cushion-hit-balls (...)
               :cushion-after-contact-balls (...) :scratch? bool :duration sec).
:cushion-after-contact-balls names the balls that struck a cushion after the cue ball's first
contact with an object ball, which is what the rail rule counts."
  (declare (ignore action cue-origin))
  (let* ((sim (cr-make-sim-balls balls))
         (cue (find 0 sim :key #'cr-sim-ball-id))
         (r (cr-df (the-object table ball-radius)))
         (hl (cr-df (the-object table half-length)))
         (hw (cr-df (the-object table half-width)))
         (pockets (the-object table pockets))
         (rest-b (cr-df (the-object table ball-restitution)))
         (rest-c (cr-df (the-object table cushion-restitution)))
         (mu-slide (cr-df (the-object table sliding-friction)))
         (mu-roll (cr-df (the-object table rolling-friction)))
         (grav (cr-df (the-object table gravity)))
         (dt (cr-df (the-object table substep-dt)))
         (kf-dt (cr-df (the-object table keyframe-dt)))
         (eps (cr-df (the-object table stop-epsilon)))
         (max-steps (the-object table max-steps)))
    (unless (and cue (cr-sim-ball-active cue))
      (return-from simulate-shot
        (list :ok nil :error "Cue ball is not active on the table."
              :keyframes nil :events nil :final-balls (cr-export-balls sim))))
    (destructuring-bind (dir-x dir-y) (cr-num-list direction 2 '(1.0d0 0.0d0) -10.0d0 10.0d0)
     (destructuring-bind (spin-x spin-y) (cr-num-list spin 2 '(0.0d0 0.0d0) -1.0d0 1.0d0)
      (multiple-value-bind (dx dy)
        (cr-normalize-2d dir-x dir-y)
      (multiple-value-bind (sx sy)
          (cr-clamp-spin spin-x spin-y)
        (let* ((spd (cr-num speed 2.0d0 0.05d0 12.0d0))
               (prev-coords (make-hash-table :test 'eql))
               (keyframes nil)
               (events-ref (list nil))
               (wall-times (make-hash-table :test 'equal))
               (cushion-hits-ht (make-hash-table :test 'eql))
               (cushion-after-ht (make-hash-table :test 'eql))
               (pocketed nil)
               (scratch? nil)
               (first-hit nil)
               (sim-time 0.0d0)
               (next-kf kf-dt)
               (min-x (+ (- hl) r))
               (max-x (- hl r))
               (min-y (+ (- hw) r))
               (max-y (- hw r))
               (diam (* 2.0d0 r))
               (diam2 (* diam diam)))
          ;; Initialize cue ball velocity & spin
          (setf (cr-sim-ball-vx cue) (* dx spd)
                (cr-sim-ball-vy cue) (* dy spd)
                (cr-sim-ball-spin-side cue) (* sx spd 0.95d0)
                (cr-sim-ball-spin-long cue) (* sy spd 1.35d0)
                (cr-sim-ball-aim-dx cue) dx
                (cr-sim-ball-aim-dy cue) dy)
          ;; Frame t = 0 with all active balls
          (let ((f0 (cr-snapshot-frame 0.0d0 sim prev-coords)))
            (when f0 (push f0 keyframes)))
          ;; Sub-stepped integration loop
          (dotimes (step max-steps)
            (setf sim-time (* (1+ step) dt))
            ;; 1. Integrate positions, apply swerve & friction
            (let ((any-moving nil))
              (loop for b across sim
                    when (cr-sim-ball-active b)
                      do (let* ((vx (cr-sim-ball-vx b))
                                (vy (cr-sim-ball-vy b))
                                (sp2 (+ (* vx vx) (* vy vy)))
                                (sp (sqrt sp2)))
                           (when (> sp 0.0d0)
                             (setf any-moving t)
                             ;; Gentle swerve from side english when ball is sliding
                             (let ((ss (cr-sim-ball-spin-side b)))
                               (when (> (abs ss) 0.01d0)
                                 (let* ((ux (/ vx sp))
                                        (uy (/ vy sp))
                                        ;; Perpendicular right-hand vector
                                        (px uy)
                                        (py (- ux))
                                        (swerve-acc (* 0.045d0 ss (min 1.0d0 (/ sp 2.5d0)))))
                                   (incf vx (* px swerve-acc dt))
                                   (incf vy (* py swerve-acc dt))
                                   (setf (cr-sim-ball-spin-side b)
                                         (* ss (max 0.0d0 (- 1.0d0 (* 0.45d0 dt))))))))
                             ;; Longitudinal spin relaxation (follow/draw gradual curve & friction)
                             (let* ((sl (cr-sim-ball-spin-long b))
                                    (sliding? (> (abs sl) 0.05d0))
                                    (mu (if sliding? (+ (* 0.4d0 mu-slide) (* 0.6d0 mu-roll)) mu-roll))
                                    (ux (/ vx sp))
                                    (uy (/ vy sp))
                                    (dv-fric (* mu grav dt))
                                    (dv-spin (if sliding?
                                                 (* (if (> sl 0.0d0) 1.0d0 -1.0d0)
                                                    (min (* 0.25d0 mu-slide grav dt) (abs sl)))
                                                 0.0d0)))
                               (when sliding?
                                 (setf (cr-sim-ball-spin-long b)
                                       (* sl (max 0.0d0 (- 1.0d0 (* 0.28d0 dt))))))
                               (let ((new-sp (max 0.0d0 (+ (- sp dv-fric) dv-spin))))
                                 (if (<= new-sp eps)
                                     (setf (cr-sim-ball-vx b) 0.0d0
                                           (cr-sim-ball-vy b) 0.0d0
                                           (cr-sim-ball-spin-side b) 0.0d0
                                           (cr-sim-ball-spin-long b) 0.0d0)
                                     (setf (cr-sim-ball-vx b) (* ux new-sp)
                                           (cr-sim-ball-vy b) (* uy new-sp)))))
                             ;; Advance position
                             (incf (cr-sim-ball-x b) (* (cr-sim-ball-vx b) dt))
                             (incf (cr-sim-ball-y b) (* (cr-sim-ball-vy b) dt)))))
              ;; 2. Pocket capture check (must run before cushion clamp!)
              (loop for b across sim
                    when (cr-sim-ball-active b)
                      do (let ((hit-p (cr-in-pocket-mouth-p (cr-sim-ball-x b) (cr-sim-ball-y b) pockets)))
                           (when hit-p
                             (let ((sp (sqrt (+ (* (cr-sim-ball-vx b) (cr-sim-ball-vx b))
                                                (* (cr-sim-ball-vy b) (cr-sim-ball-vy b)))))
                                   (bid (cr-sim-ball-id b))
                                   (pid (getf hit-p :id)))
                               (setf (cr-sim-ball-active b) nil
                                     (cr-sim-ball-vx b) 0.0d0
                                     (cr-sim-ball-vy b) 0.0d0
                                     (cr-sim-ball-pocket-id b) pid)
                               (if (= bid 0)
                                   (progn
                                     (setf scratch? t)
                                     (push (list :type :scratch
                                                 :ball-id 0
                                                 :pocket-id pid
                                                 :x (cr-round4 (getf hit-p :x))
                                                 :y (cr-round4 (getf hit-p :y))
                                                 :speed (cr-round3 sp)
                                                 :time (cr-round3 sim-time))
                                           (car events-ref)))
                                   (progn
                                     (push bid pocketed)
                                     (push (list :type :pocketed
                                                 :ball-id bid
                                                 :pocket-id pid
                                                 :x (cr-round4 (getf hit-p :x))
                                                 :y (cr-round4 (getf hit-p :y))
                                                 :speed (cr-round3 sp)
                                                 :time (cr-round3 sim-time))
                                           (car events-ref))))))))
              ;; 3. Cushion rebound checks
              (loop for b across sim
                    when (cr-sim-ball-active b)
                      do (let ((bx (cr-sim-ball-x b))
                               (by (cr-sim-ball-y b))
                               (bid (cr-sim-ball-id b)))
                           (when (< bx min-x)
                             (setf (cr-sim-ball-x b) min-x)
                             (let* ((k (list bid :left))
                                    (wt (list :left (gethash k wall-times))))
                               (cr-apply-cushion-bounce! b 1.0d0 0.0d0 rest-c cushion-hits-ht wt sim-time events-ref
                                                         (and first-hit cushion-after-ht))
                               (setf (gethash k wall-times) sim-time)))
                           (when (> bx max-x)
                             (setf (cr-sim-ball-x b) max-x)
                             (let* ((k (list bid :right))
                                    (wt (list :right (gethash k wall-times))))
                               (cr-apply-cushion-bounce! b -1.0d0 0.0d0 rest-c cushion-hits-ht wt sim-time events-ref
                                                         (and first-hit cushion-after-ht))
                               (setf (gethash k wall-times) sim-time)))
                           (when (< by min-y)
                             (setf (cr-sim-ball-y b) min-y)
                             (let* ((k (list bid :bottom))
                                    (wt (list :bottom (gethash k wall-times))))
                               (cr-apply-cushion-bounce! b 0.0d0 1.0d0 rest-c cushion-hits-ht wt sim-time events-ref
                                                         (and first-hit cushion-after-ht))
                               (setf (gethash k wall-times) sim-time)))
                           (when (> by max-y)
                             (setf (cr-sim-ball-y b) max-y)
                             (let* ((k (list bid :top))
                                    (wt (list :top (gethash k wall-times))))
                               (cr-apply-cushion-bounce! b 0.0d0 -1.0d0 rest-c cushion-hits-ht wt sim-time events-ref
                                                         (and first-hit cushion-after-ht))
                               (setf (gethash k wall-times) sim-time)))))
              ;; 4. Pairwise ball-ball rigid-body collisions
              (let ((n (length sim)))
                (dotimes (i n)
                  (let ((bi (aref sim i)))
                    (when (cr-sim-ball-active bi)
                      (loop for j from (1+ i) below n
                            for bj = (aref sim j)
                            when (cr-sim-ball-active bj)
                              do (let* ((dx-b (- (cr-sim-ball-x bj) (cr-sim-ball-x bi)))
                                        (dy-b (- (cr-sim-ball-y bj) (cr-sim-ball-y bi)))
                                        (d2 (+ (* dx-b dx-b) (* dy-b dy-b))))
                                   (when (< d2 diam2)
                                     (let* ((d (max 1.0d-9 (sqrt d2)))
                                            (nx (/ dx-b d))
                                            (ny (/ dy-b d))
                                            (overlap (* 0.5d0 (- diam d))))
                                       ;; Separate overlapping balls symmetrically
                                       (decf (cr-sim-ball-x bi) (* nx overlap))
                                       (decf (cr-sim-ball-y bi) (* ny overlap))
                                       (incf (cr-sim-ball-x bj) (* nx overlap))
                                       (incf (cr-sim-ball-y bj) (* ny overlap))
                                       (let* ((rvx (- (cr-sim-ball-vx bi) (cr-sim-ball-vx bj)))
                                              (rvy (- (cr-sim-ball-vy bi) (cr-sim-ball-vy bj)))
                                              (rel (+ (* rvx nx) (* rvy ny))))
                                         (when (> rel 0.0d0)
                                           (let ((imp (* 0.5d0 (+ 1.0d0 rest-b) rel)))
                                             (decf (cr-sim-ball-vx bi) (* imp nx))
                                             (decf (cr-sim-ball-vy bi) (* imp ny))
                                             (incf (cr-sim-ball-vx bj) (* imp nx))
                                             (incf (cr-sim-ball-vy bj) (* imp ny))
                                             ;; Record first object ball hit by cue ball
                                             (when (and (null first-hit)
                                                        (or (= (cr-sim-ball-id bi) 0)
                                                            (= (cr-sim-ball-id bj) 0)))
                                               (setf first-hit (if (= (cr-sim-ball-id bi) 0)
                                                                   (cr-sim-ball-id bj)
                                                                   (cr-sim-ball-id bi))))
                                             ;; Apply follow/draw & throw when cue ball strikes first ball
                                             (let ((cball (cond ((= (cr-sim-ball-id bi) 0) bi)
                                                                ((= (cr-sim-ball-id bj) 0) bj)))
                                                   (oball (cond ((= (cr-sim-ball-id bi) 0) bj)
                                                                ((= (cr-sim-ball-id bj) 0) bi))))
                                               (when (and cball oball (zerop (cr-sim-ball-cue-hit-count cball)))
                                                 (incf (cr-sim-ball-cue-hit-count cball))
                                                 (let* ((sl (cr-sim-ball-spin-long cball))
                                                        (ss (cr-sim-ball-spin-side cball))
                                                        (adx (cr-sim-ball-aim-dx cball))
                                                        (ady (cr-sim-ball-aim-dy cball))
                                                        (follow-dv (* 0.58d0 sl)))
                                                   ;; Follow (sl > 0) or Draw (sl < 0) impulse along cue aim axis
                                                   (incf (cr-sim-ball-vx cball) (* adx follow-dv))
                                                   (incf (cr-sim-ball-vy cball) (* ady follow-dv))
                                                   (setf (cr-sim-ball-spin-long cball) (* sl 0.25d0))
                                                   ;; Tangential throw on object ball from side english
                                                   (let ((tx (- ny))
                                                         (ty nx)
                                                         (throw-dv (* 0.04d0 ss)))
                                                     (incf (cr-sim-ball-vx oball) (* tx throw-dv))
                                                     (incf (cr-sim-ball-vy oball) (* ty throw-dv))))))
                                             (push (list :type :ball-hit
                                                         :ball-a (cr-sim-ball-id bi)
                                                         :ball-b (cr-sim-ball-id bj)
                                                         :x (cr-round4 (* 0.5d0 (+ (cr-sim-ball-x bi) (cr-sim-ball-x bj))))
                                                         :y (cr-round4 (* 0.5d0 (+ (cr-sim-ball-y bi) (cr-sim-ball-y bj))))
                                                         :speed (cr-round3 rel)
                                                         :time (cr-round3 sim-time))
                                                   (car events-ref)))))))))))))
              ;; 5. Emit keyframe at keyframe-dt cadence
              (when (>= sim-time next-kf)
                (let ((kf (cr-snapshot-frame sim-time sim prev-coords)))
                  (when kf (push kf keyframes)))
                (incf next-kf kf-dt))
              ;; 6. Early exit when all balls have come to rest
              (unless any-moving
                (let ((kf (cr-snapshot-frame sim-time sim prev-coords)))
                  (when kf (push kf keyframes)))
                (return))))
          (let ((cushion-balls nil)
                (after-balls nil))
            (maphash (lambda (k v) (declare (ignore v)) (push k cushion-balls)) cushion-hits-ht)
            (maphash (lambda (k v) (declare (ignore v)) (push k after-balls)) cushion-after-ht)
            (list :ok t
                  :player-id (or player-id "p1")
                  :keyframes (nreverse keyframes)
                  :events (nreverse (car events-ref))
                  :final-balls (cr-export-balls sim)
                  :first-hit first-hit
                  :pocketed (nreverse pocketed)
                  :cushion-hit-balls (sort cushion-balls #'<)
                  :cushion-after-contact-balls (sort after-balls #'<)
                  :scratch? scratch?
                  :duration (cr-round3 sim-time))))))))))

(defun cr-simulate-plist (table balls plist)
  "Convenience wrapper accepting (:action :shoot :player-id ... :cue-origin ... :direction ... :speed ... :spin ...)."
  (simulate-shot table balls
                 :action (getf plist :action)
                 :player-id (getf plist :player-id)
                 :cue-origin (getf plist :cue-origin)
                 :direction (getf plist :direction)
                 :speed (getf plist :speed)
                 :spin (getf plist :spin)))
