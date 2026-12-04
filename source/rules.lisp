;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; rules.lisp -- 8-ball, 9-ball, Solo Practice rules, ball-in-hand, and AI shot planner.
;;; Carom, WebXR Billiards in Gendl.

(in-package :carom)

(defun cr-normalize-mode (mode)
  "Normalize MODE string or keyword to :eight-ball, :nine-ball, or :practice."
  (cond ((member mode '(:eight-ball :nine-ball :practice)) mode)
        ((stringp mode)
         (let ((m (string-downcase (string-trim " " mode))))
           (cond ((or (string= m "9-ball") (string= m "nine-ball") (string= m "9")) :nine-ball)
                 ((or (string= m "practice") (string= m "solo")) :practice)
                 (t :eight-ball))))
        (t :eight-ball)))

(defun cr-mode-label (mode)
  (ecase (cr-normalize-mode mode)
    (:eight-ball "8-Ball")
    (:nine-ball "9-Ball")
    (:practice "Solo Practice")))

(defun cr-ball-group (id)
  "Return :cue, :solid, :eight, or :stripe for ball ID."
  (cond ((= id 0) :cue)
        ((<= 1 id 7) :solid)
        ((= id 8) :eight)
        (t :stripe)))

(defun cr-other-player (pid)
  (if (equal pid "p1") "p2" "p1"))

(defun cr-rack-eight-ball (&optional (r *cr-ball-radius*))
  "Return regulation 16-ball 8-ball rack with cue ball at head spot (-0.635, 0)
and 15 object balls racked at foot spot (+0.635, 0)."
  (let* ((d (+ (* 2.0d0 r) 0.0006d0))
         (row-dx (* d (sqrt 0.75d0)))
         (apex-x 0.635d0)
         ;; Classic balanced triangle ordering: 1 at apex, 8 at row-3 center,
         ;; back corners one stripe (15) and one solid (7).
         (ids '(1
                9 3
                10 8 4
                5 11 2 14
                15 6 12 13 7))
         (balls (list (list :id 0 :x -0.635d0 :y 0.0d0 :active t :pocket-id nil)))
         (idx 0))
    (dotimes (row 5)
      (let ((bx (+ apex-x (* row row-dx))))
        (dotimes (col (1+ row))
          (let ((by (* (- col (* 0.5d0 row)) d))
                (id (nth idx ids)))
            (incf idx)
            (push (list :id id :x bx :y by :active t :pocket-id nil) balls)))))
    (sort balls #'< :key (lambda (b) (getf b :id)))))

(defun cr-rack-nine-ball (&optional (r *cr-ball-radius*))
  "Return regulation 10-ball 9-ball diamond rack with 1-ball at apex and 9-ball in center."
  (let* ((d (+ (* 2.0d0 r) 0.0006d0))
         (row-dx (* d (sqrt 0.75d0)))
         (apex-x 0.635d0)
         (rows '((1)
                 (2 3)
                 (4 9 5)
                 (6 7)
                 (8)))
         (balls (list (list :id 0 :x -0.635d0 :y 0.0d0 :active t :pocket-id nil))))
    (loop for row-ids in rows
          for row-idx from 0
          for bx = (+ apex-x (* row-idx row-dx))
          for cnt = (length row-ids)
          do (loop for id in row-ids
                   for col from 0
                   for by = (* (- col (* 0.5d0 (1- cnt))) d)
                   do (push (list :id id :x bx :y by :active t :pocket-id nil) balls)))
    (sort balls #'< :key (lambda (b) (getf b :id)))))

(defun cr-rack-balls (mode &optional (r *cr-ball-radius*))
  "Build initial ball list for MODE (:eight-ball, :nine-ball, or :practice)."
  (case (cr-normalize-mode mode)
    (:nine-ball (cr-rack-nine-ball r))
    (t (cr-rack-eight-ball r))))

(defun cr-active-object-balls (balls)
  (remove-if-not (lambda (b) (and (getf b :active) (> (getf b :id) 0))) balls))

(defun cr-lowest-active-ball (balls)
  (let ((obj (cr-active-object-balls balls)))
    (when obj
      (reduce #'min obj :key (lambda (b) (getf b :id))))))

(defun cr-remaining-in-group (balls group)
  (remove-if-not (lambda (b)
                   (and (getf b :active)
                        (eq (cr-ball-group (getf b :id)) group)))
                 balls))

(defun cr-valid-cue-placement-p (table balls x y &key behind-head-string)
  "True when (X, Y) is a valid cue-ball placement on TABLE without overlapping BALLS."
  (let* ((fx (cr-df x))
         (fy (cr-df y))
         (r (cr-df (the-object table ball-radius)))
         (hl (cr-df (the-object table half-length)))
         (hw (cr-df (the-object table half-width)))
         (min-d (+ (* 2.0d0 r) 0.001d0))
         (min-d2 (* min-d min-d)))
    (and (<= (abs fx) (- hl r 0.001d0))
         (<= (abs fy) (- hw r 0.001d0))
         (or (not behind-head-string)
             (<= fx -0.635d0))
         (every (lambda (b)
                  (or (not (getf b :active))
                      (= (getf b :id) 0)
                      (let ((dx (- fx (cr-df (getf b :x))))
                            (dy (- fy (cr-df (getf b :y)))))
                        (>= (+ (* dx dx) (* dy dy)) min-d2))))
                balls))))

(defun cr-find-safe-cue-spot (table balls &key behind-head-string)
  "Find a valid non-overlapping cue-ball spot on TABLE."
  (let ((candidates '((-0.635d0 0.0d0) (-0.635d0 0.25d0) (-0.635d0 -0.25d0)
                      (-0.90d0 0.0d0) (-0.90d0 0.30d0) (-0.90d0 -0.30d0)
                      (-0.40d0 0.0d0) (0.0d0 0.0d0))))
    (or (loop for (cx cy) in candidates
              when (cr-valid-cue-placement-p table balls cx cy :behind-head-string behind-head-string)
                return (list cx cy))
        (loop for gx from -1.1d0 to (if behind-head-string -0.65d0 1.1d0) by 0.08d0
              do (loop for gy from -0.50d0 to 0.50d0 by 0.08d0
                       when (cr-valid-cue-placement-p table balls gx gy :behind-head-string behind-head-string)
                         do (return-from cr-find-safe-cue-spot (list gx gy))))
        (list -0.635d0 0.0d0))))

(defun cr-place-cue-ball-in-list (table balls x y &key behind-head-string)
  "Return (VALUES updated-balls ok?) placing cue ball at (X, Y) if valid."
  (if (cr-valid-cue-placement-p table balls x y :behind-head-string behind-head-string)
      (values
       (mapcar (lambda (b)
                 (if (= (getf b :id) 0)
                     (list :id 0 :x (cr-df x) :y (cr-df y) :active t :pocket-id nil)
                     (copy-list b)))
               balls)
       t)
      (values balls nil)))

(defun cr-respot-ball (table balls id)
  "Return updated BALLS list with ball ID re-spotted near the foot spot (+0.635, 0)."
  (let* ((r (cr-df (the-object table ball-radius)))
         (hl (cr-df (the-object table half-length)))
         (step (+ (* 2.0d0 r) 0.002d0))
         (min-d2 (* (+ (* 2.0d0 r) 0.001d0) (+ (* 2.0d0 r) 0.001d0)))
         (spot-x
          (loop for sx from 0.635d0 below (- hl r) by step
                when (every (lambda (b)
                              (or (not (getf b :active))
                                  (= (getf b :id) id)
                                  (let ((dx (- sx (cr-df (getf b :x))))
                                        (dy (- 0.0d0 (cr-df (getf b :y)))))
                                    (>= (+ (* dx dx) (* dy dy)) min-d2))))
                            balls)
                  return sx
                finally (return 0.635d0))))
    (mapcar (lambda (b)
              (if (= (getf b :id) id)
                  (list :id id :x spot-x :y 0.0d0 :active t :pocket-id nil)
                  (copy-list b)))
            balls)))

(defun cr-ensure-cue-ball-active (table balls &key behind-head-string)
  "If cue ball is inactive (after a scratch), place it at a safe spot for ball-in-hand."
  (let ((cue (find 0 balls :key (lambda (b) (getf b :id)))))
    (if (and cue (getf cue :active))
        balls
        (destructuring-bind (sx sy)
            (cr-find-safe-cue-spot table balls :behind-head-string behind-head-string)
          (mapcar (lambda (b)
                    (if (= (getf b :id) 0)
                        (list :id 0 :x sx :y sy :active t :pocket-id nil)
                        (copy-list b)))
                  balls)))))

(defun cr-initial-game-state (&key (mode :eight-ball) table)
  "Create an initial game-state plist for MODE."
  (let* ((m (cr-normalize-mode mode))
         (r (if table (cr-df (the-object table ball-radius)) *cr-ball-radius*)))
    (list :mode m
          :balls (cr-rack-balls m r)
          :turn "p1"
          :break? t
          :groups nil
          :ball-in-hand :behind-head-string
          :phase :playing
          :winner nil
          :shot-count 0
          :last-foul nil
          :status-text (format nil "~a racked. Player 1 to break." (cr-mode-label m)))))

(defun cr-player-group (state player-id)
  (let ((groups (getf state :groups)))
    (cdr (assoc player-id groups :test #'equal))))

(defun cr-assign-groups (player-id group)
  (let ((other (cr-other-player player-id))
        (other-g (if (eq group :solid) :stripe :solid)))
    (list (cons player-id group)
          (cons other other-g))))

(defun cr-apply-shot-outcome (table prev-state sim-result &optional (shooter (getf prev-state :turn)))
  "Compute the next game-state plist after SIM-RESULT finishes on TABLE."
  (let* ((mode (cr-normalize-mode (getf prev-state :mode)))
         (prev-balls (getf prev-state :balls))
         (next-balls (copy-tree (getf sim-result :final-balls)))
         (first-hit (getf sim-result :first-hit))
         (pocketed (getf sim-result :pocketed))
         ;; The rail rule asks for a cushion AFTER the cue ball's first contact; a sim result
         ;; made without that key (a hand-built one) falls back to every cushion hit.
         (cushion-balls (getf sim-result :cushion-after-contact-balls
                              (getf sim-result :cushion-hit-balls)))
         (scratch? (getf sim-result :scratch?))
         (break? (getf prev-state :break?))
         (groups (getf prev-state :groups))
         (other (cr-other-player shooter))
         (shot-count (1+ (or (getf prev-state :shot-count) 0))))
    (ecase mode
      (:practice
       (let* ((re-balls (if scratch?
                            (cr-ensure-cue-ball-active table next-balls)
                            next-balls))
              (msg (cond (scratch? "Scratch in practice — cue ball in hand.")
                         (pocketed (format nil "Pocketed ~{~d~^, ~}. Keep shooting!" pocketed))
                         (first-hit (format nil "Contacted ball ~d." first-hit))
                         (t "Shot complete."))))
         (list :mode :practice
               :balls re-balls
               :turn "p1"
               :break? nil
               :groups nil
               :ball-in-hand (when scratch? :anywhere)
               :phase :playing
               :winner nil
               :shot-count shot-count
               :last-foul (when scratch? "Scratch")
               :status-text msg)))
      (:eight-ball
       (let* ((my-group (cr-player-group prev-state shooter))
              (my-rem-before (when my-group (cr-remaining-in-group prev-balls my-group)))
              (shooting-eight? (and my-group (null my-rem-before)))
              (foul-reason
               (cond (scratch? "Scratch")
                     ((null first-hit) "No object ball contacted")
                     ((and (null pocketed) (null cushion-balls)) "No rail or pocket after contact")
                     (break? nil)
                     ((null my-group)
                      (when (= first-hit 8) "Hit 8-ball first on open table"))
                     (shooting-eight?
                      (when (/= first-hit 8) "Must strike the 8-ball first"))
                     (t
                      (unless (eq (cr-ball-group first-hit) my-group)
                        (format nil "Wrong first ball hit (~d)" first-hit)))))
              (eight-pocketed? (member 8 pocketed))
              (non-eight-pocketed (remove 8 pocketed)))
         (cond
           ;; 8-ball pocketed on break: re-spot 8-ball unless scratched
           ((and break? eight-pocketed? (not scratch?))
            (let ((re-balls (cr-respot-ball table next-balls 8)))
              (list :mode :eight-ball
                    :balls re-balls
                    :turn shooter
                    :break? nil
                    :groups nil
                    :ball-in-hand nil
                    :phase :playing
                    :winner nil
                    :shot-count shot-count
                    :last-foul nil
                    :status-text "8-ball pocketed on break and re-spotted. Table open!")))
           ;; 8-ball pocketed on the break with a scratch: not a loss of game.  The 8 is
           ;; re-spotted and the opponent takes ball in hand behind the head string.
           ((and break? eight-pocketed?)
            (let ((re-balls (cr-ensure-cue-ball-active table (cr-respot-ball table next-balls 8)
                                                       :behind-head-string t)))
              (list :mode :eight-ball
                    :balls re-balls
                    :turn other
                    :break? nil
                    :groups nil
                    :ball-in-hand :behind-head-string
                    :phase :playing
                    :winner nil
                    :shot-count shot-count
                    :last-foul "Scratch on the break"
                    :status-text (format nil "Scratch on the break; the 8-ball is re-spotted. ~a has ball in hand behind the head string."
                                         (if (equal other "p1") "Player 1" "Player 2")))))
           ;; 8-ball pocketed after break (or on break scratch)
           (eight-pocketed?
            (let* ((won? (and (not break?) shooting-eight? (null foul-reason)))
                   (win-id (if won? shooter other))
                   (re-balls (cr-ensure-cue-ball-active table next-balls)))
              (list :mode :eight-ball
                    :balls re-balls
                    :turn win-id
                    :break? nil
                    :groups groups
                    :ball-in-hand nil
                    :phase :finished
                    :winner win-id
                    :shot-count shot-count
                    :last-foul foul-reason
                    :status-text (if won?
                                     (format nil "~a sinks the 8-ball cleanly and wins!"
                                             (if (equal win-id "p1") "Player 1" "Player 2"))
                                     (format nil "8-ball foul (~a)! ~a wins!"
                                             (or foul-reason "8-ball pocketed early")
                                             (if (equal win-id "p1") "Player 1" "Player 2"))))))
           ;; Foul without 8-ball drop
           (foul-reason
            (let* ((bih (if break? :behind-head-string :anywhere))
                   (re-balls (cr-ensure-cue-ball-active table next-balls :behind-head-string break?)))
              (list :mode :eight-ball
                    :balls re-balls
                    :turn other
                    :break? nil
                    :groups groups
                    :ball-in-hand bih
                    :phase :playing
                    :winner nil
                    :shot-count shot-count
                    :last-foul foul-reason
                    :status-text (format nil "Foul (~a). ~a has ball in hand."
                                         foul-reason
                                         (if (equal other "p1") "Player 1" "Player 2")))))
           ;; Legal shot
           (t
            (let* ((new-groups
                    (cond (groups groups)
                          ((and (not break?) non-eight-pocketed)
                           (let ((g (cr-ball-group (first non-eight-pocketed))))
                             (when (member g '(:solid :stripe))
                               (cr-assign-groups shooter g))))
                          (t nil)))
                   (shooter-g (cdr (assoc shooter new-groups :test #'equal)))
                   (scored-own?
                    (if shooter-g
                        (some (lambda (id) (eq (cr-ball-group id) shooter-g)) non-eight-pocketed)
                        (not (null non-eight-pocketed))))
                   (next-turn (if scored-own? shooter other))
                   (msg (cond ((and (null groups) new-groups)
                               (format nil "~a claims ~(~a~)s and continues."
                                       (if (equal shooter "p1") "Player 1" "Player 2")
                                       shooter-g))
                              (scored-own?
                               (format nil "Pocketed ~{~d~^, ~}. ~a shoots again."
                                       non-eight-pocketed
                                       (if (equal shooter "p1") "Player 1" "Player 2")))
                              (t
                               (format nil "~a's turn."
                                       (if (equal next-turn "p1") "Player 1" "Player 2"))))))
              (list :mode :eight-ball
                    :balls next-balls
                    :turn next-turn
                    :break? nil
                    :groups new-groups
                    :ball-in-hand nil
                    :phase :playing
                    :winner nil
                    :shot-count shot-count
                    :last-foul nil
                    :status-text msg))))))
      (:nine-ball
       (let* ((target-id (cr-lowest-active-ball prev-balls))
              (foul-reason
               (cond (scratch? "Scratch")
                     ((null first-hit) "No object ball contacted")
                     ((and target-id (/= first-hit target-id))
                      (format nil "Must hit lowest ball (~d) first" target-id))
                     ((and (null pocketed) (null cushion-balls))
                      "No rail or pocket after contact")))
              (nine-pocketed? (member 9 pocketed)))
         (cond
           ;; Legal 9-ball pocketed -> WIN!
           ((and nine-pocketed? (null foul-reason))
            (list :mode :nine-ball
                  :balls next-balls
                  :turn shooter
                  :break? nil
                  :groups nil
                  :ball-in-hand nil
                  :phase :finished
                  :winner shooter
                  :shot-count shot-count
                  :last-foul nil
                  :status-text (format nil "~a pockets the 9-ball legally and wins!"
                                       (if (equal shooter "p1") "Player 1" "Player 2"))))
           ;; Foul (respot 9-ball if pocketed on foul)
           (foul-reason
            (let* ((b1 (if nine-pocketed? (cr-respot-ball table next-balls 9) next-balls))
                   (b2 (cr-ensure-cue-ball-active table b1)))
              (list :mode :nine-ball
                    :balls b2
                    :turn other
                    :break? nil
                    :groups nil
                    :ball-in-hand :anywhere
                    :phase :playing
                    :winner nil
                    :shot-count shot-count
                    :last-foul foul-reason
                    :status-text (format nil "Foul (~a). ~a has ball in hand."
                                         foul-reason
                                         (if (equal other "p1") "Player 1" "Player 2")))))
           ;; Legal shot without 9-ball win
           (t
            (let ((next-turn (if pocketed shooter other)))
              (list :mode :nine-ball
                    :balls next-balls
                    :turn next-turn
                    :break? nil
                    :groups nil
                    :ball-in-hand nil
                    :phase :playing
                    :winner nil
                    :shot-count shot-count
                    :last-foul nil
                    :status-text (if pocketed
                                     (format nil "Pocketed ~{~d~^, ~}. ~a shoots again."
                                             pocketed
                                             (if (equal shooter "p1") "Player 1" "Player 2"))
                                     (format nil "~a's turn (target: ~d-ball)."
                                             (if (equal next-turn "p1") "Player 1" "Player 2")
                                             (or (cr-lowest-active-ball next-balls) 9))))))))))))

(defun cr-legal-target-ids (state)
  "Return list of legal first-contact ball IDs for the current player."
  (let* ((mode (cr-normalize-mode (getf state :mode)))
         (balls (getf state :balls))
         (turn (getf state :turn)))
    (ecase mode
      (:practice
       (mapcar (lambda (b) (getf b :id)) (cr-active-object-balls balls)))
      (:nine-ball
       (let ((low (cr-lowest-active-ball balls)))
         (when low (list low))))
      (:eight-ball
       (let ((grp (cr-player-group state turn)))
         (cond ((null grp)
                (let ((non8 (remove-if (lambda (b) (= (getf b :id) 8)) (cr-active-object-balls balls))))
                  (if non8
                      (mapcar (lambda (b) (getf b :id)) non8)
                      (list 8))))
               (t
                (let ((rem (cr-remaining-in-group balls grp)))
                  (if rem
                      (mapcar (lambda (b) (getf b :id)) rem)
                      (list 8))))))))))

(defun cr-segment-clear-p (x1 y1 x2 y2 balls ignore-ids radius)
  "True when the swept cylinder of RADIUS from (X1,Y1) to (X2,Y2) misses all active BALLS except IGNORE-IDS."
  (let* ((dx (- x2 x1))
         (dy (- y2 y1))
         (len2 (+ (* dx dx) (* dy dy)))
         (thresh (* 2.0d0 radius 0.96d0))
         (thresh2 (* thresh thresh)))
    (if (< len2 1.0d-9)
        t
        (every (lambda (b)
                 (or (not (getf b :active))
                     (member (getf b :id) ignore-ids)
                     (let* ((bx (cr-df (getf b :x)))
                            (by (cr-df (getf b :y)))
                            (t-proj (/ (+ (* (- bx x1) dx) (* (- by y1) dy)) len2)))
                       (if (or (<= t-proj 0.01d0) (>= t-proj 0.99d0))
                           t
                           (let* ((cx (+ x1 (* t-proj dx)))
                                  (cy (+ y1 (* t-proj dy)))
                                  (ex (- bx cx))
                                  (ey (- by cy)))
                             (>= (+ (* ex ex) (* ey ey)) thresh2))))))
               balls))))

(defun cr-plan-ai-shot (table state &optional (player-id (getf state :turn)))
  "Plan a shot for computer opponent PLAYER-ID on TABLE given STATE.
Returns plist (:cue-origin ... :direction ... :speed ... :spin ... :place-cue (x y) or nil)."
  (let* ((balls (getf state :balls))
         (r (cr-df (the-object table ball-radius)))
         (hl (cr-df (the-object table half-length)))
         (hw (cr-df (the-object table half-width)))
         (pockets (the-object table pockets))
         (cue (find 0 balls :key (lambda (b) (getf b :id))))
         (cx (if cue (cr-df (getf cue :x)) -0.635d0))
         (cy (if cue (cr-df (getf cue :y)) 0.0d0))
         (targets (cr-legal-target-ids state))
         (bih (getf state :ball-in-hand))
         (break? (getf state :break?)))
    (when (and break? (= (or (getf state :shot-count) 0) 0))
      (return-from cr-plan-ai-shot
        (list :player-id player-id
              :cue-origin (list cx cy (the-object table surface-height))
              :direction (list 1.0d0 0.015d0 0.0d0)
              :speed 4.6d0
              :spin (list 0.0d0 0.1d0)
              :place-cue nil)))
    (let ((best-score -1.0d9)
          (best-plan nil))
      (dolist (tid targets)
        (let* ((tb (find tid balls :key (lambda (b) (getf b :id))))
               (tx (cr-df (getf tb :x)))
               (ty (cr-df (getf tb :y))))
          (dolist (p pockets)
            (let* ((px (cr-df (getf p :x)))
                   (py (cr-df (getf p :y))))
              (multiple-value-bind (ptx pty t-dist)
                  (cr-normalize-2d (- px tx) (- py ty))
                (when (> t-dist 0.01d0)
                  (let* ((gx (- tx (* ptx 2.0d0 r)))
                         (gy (- ty (* pty 2.0d0 r))))
                    (when (and (< (abs gx) (- hl r 0.005d0))
                               (< (abs gy) (- hw r 0.005d0)))
                      ;; If ball-in-hand, test placing cue ball straight behind ghost ball
                      (let* ((use-cx (if bih (- gx (* ptx 0.35d0)) cx))
                             (use-cy (if bih (- gy (* pty 0.35d0)) cy))
                             (valid-bih? (or (not bih)
                                             (cr-valid-cue-placement-p
                                              table balls use-cx use-cy
                                              :behind-head-string (eq bih :behind-head-string)))))
                        (when valid-bih?
                          (multiple-value-bind (cdx cdy c-dist)
                              (cr-normalize-2d (- gx use-cx) (- gy use-cy))
                            (let ((cos-cut (+ (* cdx ptx) (* cdy pty))))
                              (when (and (> c-dist 0.02d0) (> cos-cut 0.25d0))
                                (let ((c-clear (cr-segment-clear-p use-cx use-cy gx gy balls (list 0 tid) r))
                                      (t-clear (cr-segment-clear-p tx ty px py balls (list 0 tid) r)))
                                  (when (and c-clear t-clear)
                                    (let ((score (- (* cos-cut 4.0d0) (+ c-dist t-dist))))
                                      (when (> score best-score)
                                        (let* ((v-obj (sqrt (+ 0.81d0 (* 0.54d0 t-dist))))
                                               (v-imp (/ v-obj (* 0.975d0 cos-cut)))
                                               (spd (cr-clamp (* 1.4d0 (sqrt (+ (* v-imp v-imp) (* 0.2943d0 c-dist))))
                                                              1.35d0 4.2d0)))
                                          (setf best-score score
                                                best-plan
                                                (list :player-id player-id
                                                      :cue-origin (list use-cx use-cy (the-object table surface-height))
                                                      :direction (list cdx cdy 0.0d0)
                                                      :speed spd
                                                      :spin (list 0.0d0 0.0d0)
                                                      :place-cue (when bih (list use-cx use-cy))))))))))))))))))))))
      (or best-plan
          ;; Fallback: aim at nearest legal target ball
          (let* ((nearest-id (first targets))
                 (tb (and nearest-id (find nearest-id balls :key (lambda (b) (getf b :id)))))
                 (use-cx (if bih
                             (first (cr-find-safe-cue-spot table balls :behind-head-string (eq bih :behind-head-string)))
                             cx))
                 (use-cy (if bih
                             (second (cr-find-safe-cue-spot table balls :behind-head-string (eq bih :behind-head-string)))
                             cy)))
            (multiple-value-bind (dx dy)
                (if tb
                    (cr-normalize-2d (- (cr-df (getf tb :x)) use-cx)
                                     (- (cr-df (getf tb :y)) use-cy))
                    (values 1.0d0 0.0d0))
              (list :player-id player-id
                    :cue-origin (list use-cx use-cy (the-object table surface-height))
                    :direction (list dx dy 0.0d0)
                    :speed 1.9d0
                    :spin (list 0.0d0 0.0d0)
                    :place-cue (when bih (list use-cx use-cy)))))))))
