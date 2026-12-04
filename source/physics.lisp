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
  (:description "Regulation 9ft 2:1 slate billiard table model with 6 jawed pockets,
recessed drop circles, ball radius, cushion restitution, and friction coefficients."
   :author "Genworks International")
  :input-slots
  ((length *cr-table-length*)
   (width *cr-table-width*)
   (surface-height *cr-table-height*)
   (ball-radius *cr-ball-radius*)
   (corner-r *cr-corner-pocket-radius*)
   (side-r *cr-side-pocket-radius*)
   (corner-mouth-setback 0.082d0)
   (side-mouth-half 0.0645d0)
   (cushion-restitution 0.78d0)
   (ball-restitution 0.95d0)
   (sliding-friction 0.20d0)
   (rolling-friction 0.015d0)
   (spin-friction 0.35d0)
   (cushion-friction 0.25d0)
   (ball-friction 0.022d0)
   (gravity 9.81d0)
   (substep-dt 0.002d0)
   (keyframe-dt 0.024d0)
   (stop-epsilon 0.005d0)
   (max-steps 12000))
  :computed-slots
  ((half-length (* 0.5d0 (the length)))
   (half-width (* 0.5d0 (the width)))
   (pockets
    (cr-make-pockets (the half-length) (the half-width)
                     (the corner-r) (the side-r)
                     (the corner-mouth-setback) (the side-mouth-half)))))

(defstruct cr-sim-ball
  (id 0 :type fixnum)
  (x 0.0d0 :type double-float)
  (y 0.0d0 :type double-float)
  (vx 0.0d0 :type double-float)
  (vy 0.0d0 :type double-float)
  (wx 0.0d0 :type double-float)
  (wy 0.0d0 :type double-float)
  (wz 0.0d0 :type double-float)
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

(defun cr-make-pockets (hl hw cr sr &optional (d-c 0.082d0) (d-s 0.0645d0))
  "Build the 6 pocket descriptors with jaw segments and recessed drop circles.
Corner and side drop-circle offsets/radii and inner throat jaw points scale
proportionally from CR (baseline 0.058 m) and SR (baseline 0.052 m) alongside
the mouth half-spans D-C and D-S (default side mouth 0.129 m = 5.08 in)."
  (let ((c-scale (/ (cr-df cr) 0.058d0))
        (s-scale (/ (cr-df sr) 0.052d0))
        (corners `(("tl" -1.0d0  1.0d0)
                   ("tr"  1.0d0  1.0d0)
                   ("bl" -1.0d0 -1.0d0)
                   ("br"  1.0d0 -1.0d0)))
        (sides `(("tm"  1.0d0)
                 ("bm" -1.0d0))))
    (append
     (loop for (id sx sy) in corners
           collect (list :id id
                         :x (* sx hl)
                         :y (* sy hw)
                         :r cr
                         :kind :corner
                         :drop-x (* sx (+ hl (* 0.012d0 c-scale)))
                         :drop-y (* sy (+ hw (* 0.012d0 c-scale)))
                         :drop-r (* 0.048d0 c-scale)
                         :jaw-1 (list (* sx (- hl d-c)) (* sy hw)
                                      (* sx (- hl (* 0.015d0 c-scale))) (* sy (+ hw (* 0.055d0 c-scale))))
                         :jaw-2 (list (* sx hl) (* sy (- hw d-c))
                                      (* sx (+ hl (* 0.055d0 c-scale))) (* sy (- hw (* 0.015d0 c-scale))))))
     (loop for (id sy) in sides
           collect (list :id id
                         :x 0.0d0
                         :y (* sy hw)
                         :r sr
                         :kind :side
                         :drop-x 0.0d0
                         :drop-y (* sy (+ hw (* 0.022d0 s-scale)))
                         :drop-r (* 0.045d0 s-scale)
                         :jaw-1 (list (- d-s) (* sy hw)
                                      (* -0.044d0 s-scale) (* sy (+ hw (* 0.058d0 s-scale))))
                         :jaw-2 (list d-s (* sy hw)
                                      (* 0.044d0 s-scale) (* sy (+ hw (* 0.058d0 s-scale)))))))))

(defun cr-in-pocket-mouth-p (x y pockets)
  "True when (X, Y) lies inside any pocket's recessed drop circle."
  (loop for p in pockets
        for px = (cr-df (or (getf p :drop-x) (getf p :x)))
        for py = (cr-df (or (getf p :drop-y) (getf p :y)))
        for pr = (cr-df (or (getf p :drop-r) (getf p :r)))
        for dx = (- x px)
        for dy = (- y py)
        when (<= (+ (* dx dx) (* dy dy)) (* pr pr))
          return p))

(defun cr-apply-cushion-bounce! (b nx ny r rest-c cushion-friction cushion-hits-ht wall-key time events-ref &optional after-contact-ht)
  "Reflect ball B against cushion/jaw with inward unit normal (NX, NY) and spin friction.
Records B in CUSHION-HITS-HT, and in AFTER-CONTACT-HT when that is given (once the cue ball
has struck an object ball)."
  (let* ((vx (cr-sim-ball-vx b))
         (vy (cr-sim-ball-vy b))
         (wx (cr-sim-ball-wx b))
         (wy (cr-sim-ball-wy b))
         (wz (cr-sim-ball-wz b))
         ;; Tangent pointing to shooter's right when looking into the wall
         (tx (- ny))
         (ty nx)
         (vn (+ (* vx nx) (* vy ny))))
    (when (< vn 0.0d0)
      (let* ((impact (- vn))
             (vt (+ (* vx tx) (* vy ty)))
             (new-vn (* impact rest-c))
             (jn (- new-vn vn))
             ;; Cushion nose contacts ball slightly above center (0.25 R).
             ;; Uses R as horizontal lever arm vs sqrt(R^2 - h^2) and decouples jt from normal-impulse slip (second-order).
             (hc (* 0.25d0 r))
             (v-rel-t (- vt (* r wz) (* hc (+ (* wx nx) (* wy ny)))))
             (denom (+ 1.0d0 (* 2.5d0 (+ 1.0d0 (/ (* hc hc) (* r r))))))
             (max-jt (* cushion-friction jn))
             (jt (cr-clamp (- (/ v-rel-t denom)) (- max-jt) max-jt))
             (new-vt (+ vt jt))
             (inv-i (/ 2.5d0 (* r r))))
        (setf (cr-sim-ball-vx b) (+ (* new-vn nx) (* new-vt tx))
              (cr-sim-ball-vy b) (+ (* new-vn ny) (* new-vt ty)))
        (incf (cr-sim-ball-wx b) (* inv-i (- (* hc jn tx) (* hc jt nx))))
        (incf (cr-sim-ball-wy b) (* inv-i (- (* hc jn ty) (* hc jt ny))))
        (decf (cr-sim-ball-wz b) (* (/ 2.5d0 r) jt))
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

(defun cr-collide-segment! (b ax ay bx by r rest-c cushion-fric cushion-hits-ht wall-times time events-ref pid jaw-idx &optional after-contact-ht)
  "Collide ball B with line segment (AX, AY)-(BX, BY)."
  (let* ((cx (cr-sim-ball-x b))
         (cy (cr-sim-ball-y b))
         (abx (- bx ax))
         (aby (- by ay))
         (ab2 (+ (* abx abx) (* aby aby))))
    (when (> ab2 1.0d-12)
      (let* ((u (cr-clamp (/ (+ (* (- cx ax) abx) (* (- cy ay) aby)) ab2) 0.0d0 1.0d0))
             (px (+ ax (* u abx)))
             (py (+ ay (* u aby)))
             (dx (- cx px))
             (dy (- cy py))
             (d2 (+ (* dx dx) (* dy dy))))
        (when (< d2 (* r r))
          (let* ((d (sqrt d2))
                 (nx (if (> d 1.0d-12) (/ dx d) (- (/ aby (sqrt ab2)))))
                 (ny (if (> d 1.0d-12) (/ dy d) (/ abx (sqrt ab2))))
                 (k (list (cr-sim-ball-id b) :jaw pid jaw-idx))
                 (wt (list :jaw (gethash k wall-times))))
            (setf (cr-sim-ball-x b) (+ px (* nx r))
                  (cr-sim-ball-y b) (+ py (* ny r)))
            (cr-apply-cushion-bounce! b nx ny r rest-c cushion-fric cushion-hits-ht wt time events-ref after-contact-ht)
            (setf (gethash k wall-times) time)))))))

(defun cr-collide-pocket-jaws! (b pockets hl hw d-c r rest-c cushion-fric cushion-hits-ht wall-times time events-ref &optional after-contact-ht)
  "Check jaw-segment collisions for active ball B when near any pocket region."
  (let ((bx (cr-sim-ball-x b))
        (by (cr-sim-ball-y b)))
    (when (or (> (abs bx) (- hl d-c r))
              (> (abs by) (- hw d-c r)))
      (dolist (p pockets)
        (let ((px (cr-df (getf p :x)))
              (py (cr-df (getf p :y)))
              (pid (getf p :id)))
          (when (and (< (abs (- bx px)) 0.16d0)
                     (< (abs (- by py)) 0.16d0))
            (let ((j1 (getf p :jaw-1))
                  (j2 (getf p :jaw-2)))
              (when j1
                (cr-collide-segment! b (first j1) (second j1) (third j1) (fourth j1)
                                     r rest-c cushion-fric cushion-hits-ht wall-times time events-ref pid 1 after-contact-ht))
              (when j2
                (cr-collide-segment! b (first j2) (second j2) (third j2) (fourth j2)
                                     r rest-c cushion-fric cushion-hits-ht wall-times time events-ref pid 2 after-contact-ht)))))))))

(defun cr-step-ball-motion! (b r mu-slide mu-roll spin-fric grav dt eps)
  "Advance ball B by one substep DT using sliding/rolling friction and spin decay.
Returns T while the ball is still in motion."
  (let* ((vx (cr-sim-ball-vx b))
         (vy (cr-sim-ball-vy b))
         (wx (cr-sim-ball-wx b))
         (wy (cr-sim-ball-wy b))
         (wz (cr-sim-ball-wz b))
         (ux (- vx (* r wy)))
         (uy (+ vy (* r wx)))
         (u-mag (sqrt (+ (* ux ux) (* uy uy))))
         (sp (sqrt (+ (* vx vx) (* vy vy))))
         (a-slide (* mu-slide grav))
         (a-roll (* mu-roll grav))
         (du-step (* 3.5d0 a-slide dt))
         (moving nil))
    (cond
      ((> u-mag du-step)
       (setf moving t)
       (let* ((inv-u (/ 1.0d0 u-mag))
              (uhx (* ux inv-u))
              (uhy (* uy inv-u))
              (dv (* a-slide dt))
              (dw (* (/ 2.5d0 r) dv)))
         (decf vx (* dv uhx))
         (decf vy (* dv uhy))
         (decf wx (* dw uhy))
         (incf wy (* dw uhx))))
      ((> u-mag 1.0d-9)
       (let* ((t-slide (/ u-mag (* 3.5d0 a-slide)))
              (t-roll (max 0.0d0 (- dt t-slide)))
              (inv-u (/ 1.0d0 u-mag))
              (uhx (* ux inv-u))
              (uhy (* uy inv-u))
              (dv-s (* a-slide t-slide)))
         (decf vx (* dv-s uhx))
         (decf vy (* dv-s uhy))
         (let ((sp-mid (sqrt (+ (* vx vx) (* vy vy)))))
           (if (<= sp-mid eps)
               (setf vx 0.0d0 vy 0.0d0 wx 0.0d0 wy 0.0d0)
               (let ((new-sp (max 0.0d0 (- sp-mid (* a-roll t-roll)))))
                 (if (<= new-sp eps)
                     (setf vx 0.0d0 vy 0.0d0 wx 0.0d0 wy 0.0d0)
                     (let ((scale (/ new-sp sp-mid)))
                       (setf moving t
                             vx (* vx scale)
                             vy (* vy scale)
                             wx (- (/ vy r))
                             wy (/ vx r)))))))))
      ((> sp eps)
       (let ((new-sp (max 0.0d0 (- sp (* a-roll dt)))))
         (if (<= new-sp eps)
             (setf vx 0.0d0 vy 0.0d0 wx 0.0d0 wy 0.0d0)
             (let ((scale (/ new-sp sp)))
               (setf moving t
                     vx (* vx scale)
                     vy (* vy scale)
                     wx (- (/ vy r))
                     wy (/ vx r))))))
      (t
       (setf vx 0.0d0 vy 0.0d0 wx 0.0d0 wy 0.0d0)))
    ;; Exponential vertical spin decay (tuned simplification of Coulomb cloth drilling torque)
    (let ((new-wz (* wz (max 0.0d0 (- 1.0d0 (* spin-fric dt))))))
      (setf wz (if (< (abs new-wz) 0.05d0) 0.0d0 new-wz)))
    (setf (cr-sim-ball-vx b) vx
          (cr-sim-ball-vy b) vy
          (cr-sim-ball-wx b) wx
          (cr-sim-ball-wy b) wy
          (cr-sim-ball-wz b) wz)
    (when moving
      (incf (cr-sim-ball-x b) (* vx dt))
      (incf (cr-sim-ball-y b) (* vy dt)))
    moving))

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
         (d-c (cr-df (the-object table corner-mouth-setback)))
         (d-s (cr-df (the-object table side-mouth-half)))
         (pockets (the-object table pockets))
         (rest-b (cr-df (the-object table ball-restitution)))
         (rest-c (cr-df (the-object table cushion-restitution)))
         (mu-slide (cr-df (the-object table sliding-friction)))
         (mu-roll (cr-df (the-object table rolling-friction)))
         (spin-fric (cr-df (the-object table spin-friction)))
         (cushion-fric (cr-df (the-object table cushion-friction)))
         (ball-fric (cr-df (the-object table ball-friction)))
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
               (c-bound-y (- hw d-c))
               (c-bound-x (- hl d-c))
               (diam (* 2.0d0 r))
               (diam2 (* diam diam)))
          ;; Initialize cue ball velocity & 3D angular velocity from solid-sphere tip offset
          (let ((omega-t (* 2.5d0 sy (/ spd r)))
                (omega-z (* 2.5d0 sx (/ spd r))))
            (setf (cr-sim-ball-vx cue) (* dx spd)
                  (cr-sim-ball-vy cue) (* dy spd)
                  (cr-sim-ball-wx cue) (* (- dy) omega-t)
                  (cr-sim-ball-wy cue) (* dx omega-t)
                  (cr-sim-ball-wz cue) omega-z))
          ;; Frame t = 0 with all active balls
          (let ((f0 (cr-snapshot-frame 0.0d0 sim prev-coords)))
            (when f0 (push f0 keyframes)))
          ;; Sub-stepped integration loop
          (dotimes (step max-steps)
            (setf sim-time (* (1+ step) dt))
            ;; 1. Integrate positions with sliding/rolling friction & spin decay
            (let ((any-moving nil))
              (loop for b across sim
                    when (cr-sim-ball-active b)
                      do (when (cr-step-ball-motion! b r mu-slide mu-roll spin-fric grav dt eps)
                           (setf any-moving t)))
              ;; 2. Pocket drop check (recessed drop circles)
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
                                     (cr-sim-ball-wx b) 0.0d0
                                     (cr-sim-ball-wy b) 0.0d0
                                     (cr-sim-ball-wz b) 0.0d0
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
              ;; 3. Straight rail cushion rebounds (outside pocket mouth openings) & pocket jaws
              (loop for b across sim
                    when (cr-sim-ball-active b)
                      do (let ((bx (cr-sim-ball-x b))
                               (by (cr-sim-ball-y b))
                               (bid (cr-sim-ball-id b))
                               (after-ht (and first-hit cushion-after-ht)))
                           (when (and (< bx min-x) (< (abs by) c-bound-y))
                             (setf (cr-sim-ball-x b) min-x)
                             (let* ((k (list bid :left))
                                    (wt (list :left (gethash k wall-times))))
                               (cr-apply-cushion-bounce! b 1.0d0 0.0d0 r rest-c cushion-fric cushion-hits-ht wt sim-time events-ref after-ht)
                               (setf (gethash k wall-times) sim-time)))
                           (when (and (> bx max-x) (< (abs by) c-bound-y))
                             (setf (cr-sim-ball-x b) max-x)
                             (let* ((k (list bid :right))
                                    (wt (list :right (gethash k wall-times))))
                               (cr-apply-cushion-bounce! b -1.0d0 0.0d0 r rest-c cushion-fric cushion-hits-ht wt sim-time events-ref after-ht)
                               (setf (gethash k wall-times) sim-time)))
                           (when (and (< by min-y) (< (abs bx) c-bound-x) (> (abs bx) d-s))
                             (setf (cr-sim-ball-y b) min-y)
                             (let* ((k (list bid :bottom))
                                    (wt (list :bottom (gethash k wall-times))))
                               (cr-apply-cushion-bounce! b 0.0d0 1.0d0 r rest-c cushion-fric cushion-hits-ht wt sim-time events-ref after-ht)
                               (setf (gethash k wall-times) sim-time)))
                           (when (and (> by max-y) (< (abs bx) c-bound-x) (> (abs bx) d-s))
                             (setf (cr-sim-ball-y b) max-y)
                             (let* ((k (list bid :top))
                                    (wt (list :top (gethash k wall-times))))
                               (cr-apply-cushion-bounce! b 0.0d0 -1.0d0 r rest-c cushion-fric cushion-hits-ht wt sim-time events-ref after-ht)
                               (setf (gethash k wall-times) sim-time)))
                           (cr-collide-pocket-jaws! b pockets hl hw d-c r rest-c cushion-fric cushion-hits-ht wall-times sim-time events-ref after-ht)))
              ;; 4. Pairwise ball-ball rigid-body collisions with cut/English throw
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
                                       (decf (cr-sim-ball-x bi) (* nx overlap))
                                       (decf (cr-sim-ball-y bi) (* ny overlap))
                                       (incf (cr-sim-ball-x bj) (* nx overlap))
                                       (incf (cr-sim-ball-y bj) (* ny overlap))
                                       (let* ((rvx (- (cr-sim-ball-vx bi) (cr-sim-ball-vx bj)))
                                              (rvy (- (cr-sim-ball-vy bi) (cr-sim-ball-vy bj)))
                                              (rel (+ (* rvx nx) (* rvy ny))))
                                         (when (> rel 0.0d0)
                                           (let* ((imp (* 0.5d0 (+ 1.0d0 rest-b) rel))
                                                  (tx (- ny))
                                                  (ty nx)
                                                  (v-rel-t (+ (* rvx tx) (* rvy ty)
                                                              (* r (+ (cr-sim-ball-wz bi) (cr-sim-ball-wz bj)))))
                                                  (max-jt (* ball-fric imp))
                                                  (jt (cr-clamp (/ v-rel-t 7.0d0) (- max-jt) max-jt))
                                                  (dwz (* (/ 2.5d0 r) jt)))
                                             (decf (cr-sim-ball-vx bi) (+ (* imp nx) (* jt tx)))
                                             (decf (cr-sim-ball-vy bi) (+ (* imp ny) (* jt ty)))
                                             (incf (cr-sim-ball-vx bj) (+ (* imp nx) (* jt tx)))
                                             (incf (cr-sim-ball-vy bj) (+ (* imp ny) (* jt ty)))
                                             (decf (cr-sim-ball-wz bi) dwz)
                                             (decf (cr-sim-ball-wz bj) dwz)
                                             (when (and (null first-hit)
                                                        (or (= (cr-sim-ball-id bi) 0)
                                                            (= (cr-sim-ball-id bj) 0)))
                                               (setf first-hit (if (= (cr-sim-ball-id bi) 0)
                                                                   (cr-sim-ball-id bj)
                                                                   (cr-sim-ball-id bi))))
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
