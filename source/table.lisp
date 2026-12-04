;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; table.lisp -- Thread-safe room/table registry, seating, shot execution, and 15-20 Hz avatar pose relay.
;;; Carom, WebXR Billiards in Gendl.

(in-package :carom)

(defparameter *cr-max-tables* 300)
(defparameter *cr-max-names* 4000)
(defparameter *cr-idle-seconds* (* 12 3600))
(defparameter *cr-pose-ttl-seconds* 15.0d0)

(defvar *cr-tables-lock* (bt:make-lock "carom-tables"))
(defvar *cr-tables* (make-hash-table :test 'equal))

(defvar *cr-names-lock* (bt:make-lock "carom-names"))
(defvar *cr-names* (make-hash-table :test 'equal))

(defvar *cr-table-seq* 0)

(defun cr-bool (val)
  "Convert Lisp boolean VAL to Yason JSON boolean (T or YASON:FALSE)."
  (if val t yason:false))

(defun cr-json-hash (&rest pairs)
  "Build an equal hash table from key-value PAIRS for Yason JSON encoding."
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun cr-valid-key? (k)
  "True for a valid visitor key string (6-64 safe characters)."
  (and (stringp k)
       (<= 6 (length k) 64)
       (every (lambda (c) (or (alphanumericp c) (char= c #\-) (char= c #\_))) k)))

(defun cr-clean-name (raw)
  "Normalize a room/table name to lowercase alphanumeric and hyphens."
  (let ((s (with-output-to-string (out)
             (when (stringp raw)
               (loop for c across raw
                     do (cond ((or (alphanumericp c) (char= c #\-))
                               (write-char (char-downcase c) out))
                              ((or (char= c #\Space) (char= c #\_))
                               (write-char #\- out))))))))
    (let ((trimmed (string-trim "-" s)))
      (if (plusp (length trimmed))
          (subseq trimmed 0 (min 32 (length trimmed)))
          "table-1"))))

(defun cr-fresh-table-name ()
  "Generate a friendly unique table slug."
  (let ((adjs '("amber" "brass" "cedar" "emerald" "ivory" "maple" "royal" "velvet" "walnut"))
        (nouns '("break" "carom" "cue" "pocket" "rack" "slate" "table" "bank")))
    (bt:with-lock-held (*cr-tables-lock*)
      (incf *cr-table-seq*)
      (loop for attempt from 0 below 40
            for candidate = (format nil "~a-~a-~d"
                                    (nth (mod (+ *cr-table-seq* attempt) (length adjs)) adjs)
                                    (nth (mod (+ (* 3 *cr-table-seq*) attempt) (length nouns)) nouns)
                                    (+ 10 (mod (+ (* 7 *cr-table-seq*) attempt) 89)))
            unless (gethash candidate *cr-tables*)
              return candidate
            finally (return (format nil "table-~d" *cr-table-seq*))))))

(defun cr-remember-name (visitor name)
  "Associate display NAME with VISITOR key."
  (when (and (cr-valid-key? visitor) (stringp name))
    (let ((clean (string-trim " " name)))
      (when (plusp (length clean))
        (let ((trimmed (subseq clean 0 (min 24 (length clean)))))
          (bt:with-lock-held (*cr-names-lock*)
            (when (>= (hash-table-count *cr-names*) *cr-max-names*)
              (clrhash *cr-names*))
            (unless (equal trimmed (gethash visitor *cr-names*))
              (setf (gethash visitor *cr-names*) trimmed)
              t)))))))

(defun cr-holder-name (holder &optional computer? (empty-label "Open") (unnamed-label "Player"))
  "Display name for a seat's HOLDER: EMPTY-LABEL when nobody holds it, the
visitor's chosen name, or UNNAMED-LABEL for a player who gave none."
  (cond (computer? "Computer")
        ((null holder) empty-label)
        ((eq holder :computer) "Computer")
        ((not (stringp holder)) unnamed-label)
        (t (or (bt:with-lock-held (*cr-names-lock*) (gethash holder *cr-names*))
               unnamed-label))))

(defun cr-mono-seconds ()
  "Monotonic-ish wall seconds as double-float."
  (/ (coerce (get-internal-real-time) 'double-float)
     (coerce internal-time-units-per-second 'double-float)))

(define-object carom-table ()
  :documentation
  (:description "Thread-safe shared billiards table holding game state, seats,
shot history/keyframes, and 15-20 Hz multiplayer avatar pose buffer."
   :author "Genworks International")
  :input-slots
  ((name "table-1")
   (initial-mode :eight-ball))
  :computed-slots
  ((tbl-lock (bt:make-lock "carom-table"))
   (p1-holder nil :settable)
   (p1-computer? nil :settable)
   (p2-holder nil :settable)
   (p2-computer? nil :settable)
   (game-state (cr-initial-game-state :mode (the initial-mode) :table (the billiard)) :settable)
   (shot-seq 0 :settable)
   (last-shot nil :settable)
   (poses (make-hash-table :test 'equal))
   (watchers nil :settable)
   (created-at (get-universal-time))
   (last-active (get-universal-time) :settable))
  :objects
  ((billiard :type 'billiard-table)))

(defun cr-lookup-table (name)
  (let ((clean (cr-clean-name name)))
    (bt:with-lock-held (*cr-tables-lock*)
      (gethash clean *cr-tables*))))

(defparameter *cr-full-notice* "Every table is busy right now; please try again in a few minutes."
  "What a visitor reads when the registry is full and no table can be made.")

(defparameter *cr-unseated-idle-seconds* 600
  "A table with no one seated, idle this long, may give way to a new table when the
registry is full.")

(defun cr-table-unseated-p (tbl)
  "True when no visitor (computer seats aside) holds a seat at TBL."
  (not (or (stringp (the-object tbl p1-holder)) (stringp (the-object tbl p2-holder)))))

(defun cr-find-table (name &key (mode :eight-ball))
  "Find or create shared CAROM-TABLE named NAME.  The registry holds at most *cr-max-tables*:
when it is full, tables idle past *cr-idle-seconds*, and unseated tables idle past
*cr-unseated-idle-seconds*, are dropped; if it is still full, no table is made and the
answer is NIL."
  (let ((clean (cr-clean-name name)))
    (bt:with-lock-held (*cr-tables-lock*)
      (or (gethash clean *cr-tables*)
          (progn
            (when (>= (hash-table-count *cr-tables*) *cr-max-tables*)
              (let ((now (get-universal-time))
                    (stale nil))
                (maphash (lambda (k tbl)
                           (let ((idle (- now (the-object tbl last-active))))
                             (when (or (> idle *cr-idle-seconds*)
                                       (and (> idle *cr-unseated-idle-seconds*)
                                            (cr-table-unseated-p tbl)))
                               (push k stale))))
                         *cr-tables*)
                (dolist (k stale) (remhash k *cr-tables*))))
            (when (< (hash-table-count *cr-tables*) *cr-max-tables*)
              (setf (gethash clean *cr-tables*)
                    (make-object 'carom-table :name clean :initial-mode mode))))))))

(defun cr-live-tables ()
  "Return list of (name . tbl) sorted newest-active first."
  (let ((rows nil)
        (now (get-universal-time)))
    (bt:with-lock-held (*cr-tables-lock*)
      (maphash (lambda (k tbl)
                 (when (or (the-object tbl p1-holder)
                           (the-object tbl p2-holder)
                           (< (- now (the-object tbl last-active)) 1800))
                   (push (cons k tbl) rows)))
               *cr-tables*))
    (sort rows #'> :key (lambda (r) (the-object (cdr r) last-active)))))

(defun cr-live-counts ()
  "Return (values active-humans table-count)."
  (let ((tables (cr-live-tables))
        (humans 0))
    (dolist (pair tables)
      (let ((tbl (cdr pair)))
        (when (and (the-object tbl p1-holder) (not (the-object tbl p1-computer?)))
          (incf humans))
        (when (and (the-object tbl p2-holder) (not (the-object tbl p2-computer?)))
          (incf humans))))
    (values humans (length tables))))

(defun cr-seat-of-unlocked (tbl visitor)
  (when (stringp visitor)
    (cond ((equal visitor (the-object tbl p1-holder)) "p1")
          ((equal visitor (the-object tbl p2-holder)) "p2")
          (t nil))))

(defun cr-table-seat-of (tbl visitor)
  "Return 'p1', 'p2', or NIL for VISITOR on TBL (call without holding tbl-lock)."
  (when visitor
    (bt:with-lock-held ((the-object tbl tbl-lock))
      (cr-seat-of-unlocked tbl visitor))))

(defun cr-table-watch! (tbl page)
  (bt:with-lock-held ((the-object tbl tbl-lock))
    (unless (member page (the-object tbl watchers) :test #'eq)
      (the-object tbl (set-slot! :watchers (cons page (the-object tbl watchers)))))))

(defun cr-table-unwatch! (tbl page)
  (bt:with-lock-held ((the-object tbl tbl-lock))
    (when (member page (the-object tbl watchers) :test #'eq)
      (the-object tbl (set-slot! :watchers (remove page (the-object tbl watchers) :test #'eq))))))

(defun cr-notify-watchers! (tbl &optional except-page)
  (let ((pages (bt:with-lock-held ((the-object tbl tbl-lock))
                 (copy-list (the-object tbl watchers)))))
    (dolist (pg pages)
      (unless (eq pg except-page)
        (ignore-errors (gwl:sheet-changed! pg))))))

(defun cr-table-join! (tbl visitor &optional preferred-seat)
  "Seat VISITOR at TBL as 'p1' or 'p2'. Returns assigned seat or :taken."
  (prog1
      (bt:with-lock-held ((the-object tbl tbl-lock))
        (the-object tbl (set-slot! :last-active (get-universal-time)))
        (let ((cur (cr-seat-of-unlocked tbl visitor)))
          (cond (cur cur)
                ((and (or (null preferred-seat) (equal preferred-seat "p1"))
                      (null (the-object tbl p1-holder)))
                 (the-object tbl (set-slot! :p1-holder visitor))
                 (the-object tbl (set-slot! :p1-computer? nil))
                 "p1")
                ((and (or (null preferred-seat) (equal preferred-seat "p2"))
                      (null (the-object tbl p2-holder)))
                 (the-object tbl (set-slot! :p2-holder visitor))
                 (the-object tbl (set-slot! :p2-computer? nil))
                 "p2")
                ((and (null preferred-seat) (null (the-object tbl p1-holder)))
                 (the-object tbl (set-slot! :p1-holder visitor))
                 (the-object tbl (set-slot! :p1-computer? nil))
                 "p1")
                (t :taken))))
    (cr-notify-watchers! tbl)))

(defun cr-table-seat-computer! (tbl &optional (seat "p2"))
  "Seat computer opponent in SEAT ('p1' or 'p2').  The seat's holder is the keyword
:COMPUTER, which no visitor key (a string) can equal, so no visitor can claim it."
  (bt:with-lock-held ((the-object tbl tbl-lock))
    (the-object tbl (set-slot! :last-active (get-universal-time)))
    (if (equal seat "p1")
        (progn
          (the-object tbl (set-slot! :p1-holder :computer))
          (the-object tbl (set-slot! :p1-computer? t))
          "p1")
        (progn
          (the-object tbl (set-slot! :p2-holder :computer))
          (the-object tbl (set-slot! :p2-computer? t))
          "p2"))))

(defun cr-table-leave! (tbl visitor)
  "Remove VISITOR from their seat and avatar pose buffer on TBL."
  (bt:with-lock-held ((the-object tbl tbl-lock))
    (when (equal visitor (the-object tbl p1-holder))
      (the-object tbl (set-slot! :p1-holder nil))
      (the-object tbl (set-slot! :p1-computer? nil))
      (remhash "p1" (the-object tbl poses)))
    (when (equal visitor (the-object tbl p2-holder))
      (the-object tbl (set-slot! :p2-holder nil))
      (the-object tbl (set-slot! :p2-computer? nil))
      (remhash "p2" (the-object tbl poses)))
    (remhash visitor (the-object tbl poses))
    (the-object tbl (set-slot! :last-active (get-universal-time))))
  (cr-notify-watchers! tbl))

(defun cr-table-new-game! (tbl visitor &optional mode)
  "Re-rack TBL in MODE (default keeps current mode), when VISITOR holds one of its seats.
Returns (:ok t) or (:ok nil :error text)."
  (let ((res
          (bt:with-lock-held ((the-object tbl tbl-lock))
            (if (not (cr-seat-of-unlocked tbl visitor))
                (list :ok nil :error "Only a seated player can re-rack this table.")
                (let* ((st (the-object tbl game-state))
                       (m (if mode (cr-normalize-mode mode) (cr-normalize-mode (getf st :mode)))))
                  (the-object tbl (set-slot! :game-state (cr-initial-game-state :mode m :table (the-object tbl billiard))))
                  (the-object tbl (set-slot! :last-shot nil))
                  (the-object tbl (set-slot! :shot-seq (1+ (the-object tbl shot-seq))))
                  (the-object tbl (set-slot! :last-active (get-universal-time)))
                  (list :ok t))))))
    (when (getf res :ok) (cr-notify-watchers! tbl))
    res))

(defun cr-table-place-cue-ball! (tbl shooter-or-visitor x y)
  "Place cue ball at (X, Y) when ball-in-hand is active for SHOOTER-OR-VISITOR."
  (prog1
      (bt:with-lock-held ((the-object tbl tbl-lock))
        (let* ((x (cr-num x nil -2.0d0 2.0d0))
               (y (cr-num y nil -2.0d0 2.0d0))
               (st (the-object tbl game-state))
               (mode (cr-normalize-mode (getf st :mode)))
               (bih (getf st :ball-in-hand))
               (seat (or (cr-seat-of-unlocked tbl shooter-or-visitor)
                         (when (member shooter-or-visitor '("p1" "p2") :test #'equal)
                           shooter-or-visitor)))
               (turn (getf st :turn)))
          (cond ((not (eq (getf st :phase) :playing))
                 (list :ok nil :error "Game is already finished."))
                ((and (not (eq mode :practice)) (not (equal seat turn)))
                 (list :ok nil :error "Not your turn."))
                ((not bih)
                 (list :ok nil :error "Ball in hand is not active."))
                ((not (and x y))
                 (list :ok nil :error "Invalid cue ball position."))
                (t
                 (multiple-value-bind (new-balls valid?)
                     (cr-place-cue-ball-in-list
                      (the-object tbl billiard) (getf st :balls) x y
                      :behind-head-string (eq bih :behind-head-string))
                   (if valid?
                       (let ((next (copy-list st)))
                         (setf (getf next :balls) new-balls)
                         (the-object tbl (set-slot! :game-state next))
                         (the-object tbl (set-slot! :last-active (get-universal-time)))
                         (list :ok t :x (cr-round4 x) :y (cr-round4 y)))
                       (list :ok nil :error "Invalid cue ball position.")))))))
    (cr-notify-watchers! tbl)))

(defun cr-event-to-json (ev)
  "Convert a physics event plist to a Yason JSON hash table."
  (cr-json-hash
   "type" (string-downcase (symbol-name (getf ev :type)))
   "ballId" (or (getf ev :ball-id) (getf ev :ball-a) 0)
   "ballA" (or (getf ev :ball-a) :null)
   "ballB" (or (getf ev :ball-b) :null)
   "wall" (if (getf ev :wall) (string-downcase (symbol-name (getf ev :wall))) :null)
   "pocketId" (or (getf ev :pocket-id) :null)
   "x" (or (getf ev :x) 0.0)
   "y" (or (getf ev :y) 0.0)
   "speed" (or (getf ev :speed) 0.0)
   "time" (or (getf ev :time) 0.0)))

(defun cr-shot-to-json (seq shooter sim-res &key speed spin direction)
  (cr-json-hash
   "seq" seq
   "shooter" shooter
   "speed" (cr-round3 (or speed 2.0))
   "spin" (coerce (or spin '(0.0 0.0)) 'vector)
   "direction" (coerce (or direction '(1.0 0.0 0.0)) 'vector)
   "duration" (or (getf sim-res :duration) 0.0)
   "firstHit" (or (getf sim-res :first-hit) :null)
   "pocketed" (coerce (or (getf sim-res :pocketed) nil) 'vector)
   "scratch" (cr-bool (getf sim-res :scratch?))
   "keyframes" (coerce (or (getf sim-res :keyframes) nil) 'vector)
   "events" (coerce (mapcar #'cr-event-to-json (or (getf sim-res :events) nil)) 'vector)))

(defun cr-table-shoot! (tbl shooter-or-visitor &key cue-origin direction speed spin expect-seq)
  "Execute an authoritative shot on TBL for SHOOTER-OR-VISITOR ('p1', 'p2', or visitor key).
Returns plist (:ok t/nil :error ... :shot-seq ... :shot-json ... :state ...).
With EXPECT-SEQ, the shot is taken only while the table's shot-seq is still that number."
  (let* ((direction (append (cr-num-list direction 2 '(1.0d0 0.0d0) -10.0d0 10.0d0) (list 0.0d0)))
         (speed (cr-num speed 2.0d0 0.05d0 12.0d0))
         (spin (cr-num-list spin 2 '(0.0d0 0.0d0) -1.0d0 1.0d0))
         (res
         (bt:with-lock-held ((the-object tbl tbl-lock))
           (let* ((st (the-object tbl game-state))
                  (mode (cr-normalize-mode (getf st :mode)))
                  (turn (getf st :turn))
                  (seat (or (cr-seat-of-unlocked tbl shooter-or-visitor)
                            (when (member shooter-or-visitor '("p1" "p2") :test #'equal)
                              shooter-or-visitor))))
             (cond ((and expect-seq (not (eql expect-seq (the-object tbl shot-seq))))
                    (list :ok nil :stale t :error "The table has moved on since this shot was planned."))
                   ((not (eq (getf st :phase) :playing))
                    (list :ok nil :error "Game is finished. Rack a new game to play."))
                   ((and (not (eq mode :practice)) (not seat))
                    (list :ok nil :error "Join a seat to shoot."))
                   ((and (not (eq mode :practice)) (not (equal seat turn)))
                    (list :ok nil :error "Wait for your turn."))
                   (t
                    (let* ((shooter (if (eq mode :practice) "p1" seat))
                           (sim (simulate-shot (the-object tbl billiard) (getf st :balls)
                                               :action :shoot :player-id shooter
                                               :cue-origin cue-origin
                                               :direction direction
                                               :speed speed
                                               :spin spin)))
                      (if (not (getf sim :ok))
                          sim
                          (let* ((next-st (cr-apply-shot-outcome (the-object tbl billiard) st sim shooter))
                                 (seq (1+ (the-object tbl shot-seq)))
                                 (shot-json (cr-shot-to-json seq shooter sim
                                                             :speed speed :spin spin :direction direction)))
                            (the-object tbl (set-slot! :game-state next-st))
                            (the-object tbl (set-slot! :shot-seq seq))
                            (the-object tbl (set-slot! :last-shot shot-json))
                            (the-object tbl (set-slot! :last-active (get-universal-time)))
                            (list :ok t :shot-seq seq :shot-json shot-json :state next-st))))))))))
    (when (getf res :ok)
      (cr-notify-watchers! tbl))
    res))

(defun cr-table-maybe-ai-shot! (tbl &key expect-seq)
  "If it is currently a computer seat's turn on TBL, plan and execute its shot.
Every browser at the table asks for the computer's turn when its replay of the last shot
ends, so the asks race; with EXPECT-SEQ (the shot-seq the asker has seen) only the first
ask for a given position plays, and the shot is taken only if the table has not moved on
between planning and shooting."
  (let ((plan-info
         (bt:with-lock-held ((the-object tbl tbl-lock))
           (let* ((st (the-object tbl game-state))
                  (seq (the-object tbl shot-seq))
                  (turn (getf st :turn))
                  (comp? (if (equal turn "p1")
                             (the-object tbl p1-computer?)
                             (the-object tbl p2-computer?))))
             (when (and (eq (getf st :phase) :playing) comp?
                        (or (null expect-seq) (eql expect-seq seq)))
               (let ((plan (cr-plan-ai-shot (the-object tbl billiard) st turn)))
                 (when (getf plan :place-cue)
                   (multiple-value-bind (new-balls ok?)
                       (cr-place-cue-ball-in-list
                        (the-object tbl billiard) (getf st :balls)
                        (first (getf plan :place-cue))
                        (second (getf plan :place-cue))
                        :behind-head-string (eq (getf st :ball-in-hand) :behind-head-string))
                     (when ok?
                       (let ((next (copy-list st)))
                         (setf (getf next :balls) new-balls)
                         (the-object tbl (set-slot! :game-state next))))))
                 (list turn plan seq)))))))
    (if plan-info
        (destructuring-bind (turn plan seq) plan-info
          (cr-table-shoot! tbl turn
                           :cue-origin (getf plan :cue-origin)
                           :direction (getf plan :direction)
                           :speed (getf plan :speed)
                           :spin (getf plan :spin)
                           :expect-seq seq))
        (list :ok nil :skipped t))))

(defun cr-sanitize-vec (v len default)
  "Normalize numeric array/list V to a vector of LEN single-floats."
  (let ((nums (cr-num-list v len nil -100.0d0 100.0d0)))
    (if nums
        (coerce (mapcar #'cr-round4 nums) 'vector)
        default)))

(defun cr-table-update-pose! (tbl player-id pose-ht &key name seat)
  "Update avatar pose buffer for PLAYER-ID in table-relative coordinates."
  (when (and player-id (hash-table-p pose-ht))
    (let ((now (cr-mono-seconds))
          (head (cr-sanitize-vec (gethash "head" pose-ht) 7 #(0.0 1.45 1.1 0.0 0.0 0.0 1.0)))
          (lh (cr-sanitize-vec (gethash "leftHand" pose-ht) 7 #(-0.2 1.05 0.8 0.0 0.0 0.0 1.0)))
          (rh (cr-sanitize-vec (gethash "rightHand" pose-ht) 7 #(0.2 1.05 0.8 0.0 0.0 0.0 1.0)))
          (aiming (eq (gethash "aiming" pose-ht) t))
          (cue-origin (cr-sanitize-vec (gethash "cueOrigin" pose-ht) 3 #(-0.635 0.0 0.76)))
          (cue-dir (cr-sanitize-vec (gethash "cueDir" pose-ht) 3 #(1.0 0.0 0.0)))
          (ts (cr-num (gethash "timestamp" pose-ht) 0.0d0 0.0d0 1.0d13)))
      (bt:with-lock-held ((the-object tbl tbl-lock))
        (let* ((poses (the-object tbl poses))
               (stale nil)
               (old (gethash player-id poses))
               ;; The id other viewers see: opaque, never the visitor's key, which is
               ;; what seats a visitor and must stay with its owner.
               (avatar-id (or (getf old :avatar-id)
                              (format nil "av-~36r" (random (expt 36 10))))))
          (setf (gethash player-id poses)
                (list :player-id player-id
                      :avatar-id avatar-id
                      :seat (or seat (cr-seat-of-unlocked tbl player-id))
                      :name (or name (cr-holder-name player-id nil "Player"))
                      :head head
                      :left-hand lh
                      :right-hand rh
                      :aiming aiming
                      :cue-origin cue-origin
                      :cue-dir cue-dir
                      :timestamp ts
                      :updated-at now))
          ;; Prune stale poses
          (maphash (lambda (k v)
                     (when (> (- now (or (getf v :updated-at) 0.0d0)) *cr-pose-ttl-seconds*)
                       (push k stale)))
                   poses)
          (dolist (k stale) (remhash k poses)))))))

(defun cr-table-poses-json (tbl &optional exclude-id)
  "Return vector of active remote avatar pose hash tables on TBL."
  (let ((now (cr-mono-seconds))
        (out nil))
    (bt:with-lock-held ((the-object tbl tbl-lock))
      (let ((poses (the-object tbl poses)))
        (maphash (lambda (k v)
                   (when (and (not (equal k exclude-id))
                              (<= (- now (or (getf v :updated-at) 0.0d0)) *cr-pose-ttl-seconds*))
                     (push (cr-json-hash
                            "playerId" (getf v :avatar-id)
                            "seat" (or (getf v :seat) :null)
                            "name" (or (getf v :name) "Player")
                            "head" (getf v :head)
                            "leftHand" (getf v :left-hand)
                            "rightHand" (getf v :right-hand)
                            "aiming" (cr-bool (getf v :aiming))
                            "cueOrigin" (getf v :cue-origin)
                            "cueDir" (getf v :cue-dir)
                            "timestamp" (getf v :timestamp))
                           out)))
                 poses)))
    (coerce (nreverse out) 'vector)))

(defun cr-table-state-json (tbl &key visitor-id (include-last-shot t))
  "Build full JSON-serializable state hash table for TBL."
  (bt:with-lock-held ((the-object tbl tbl-lock))
    (let* ((st (the-object tbl game-state))
           (b (the-object tbl billiard))
           (p1 (the-object tbl p1-holder))
           (p1c (the-object tbl p1-computer?))
           (p2 (the-object tbl p2-holder))
           (p2c (the-object tbl p2-computer?))
           (my-seat (cr-seat-of-unlocked tbl visitor-id))
           (groups (getf st :groups))
           (balls-vec
            (coerce
             (mapcar (lambda (ball)
                       (cr-json-hash
                        "id" (getf ball :id)
                        "x" (cr-round4 (getf ball :x))
                        "y" (cr-round4 (getf ball :y))
                        "active" (cr-bool (getf ball :active))
                        "pocketId" (or (getf ball :pocket-id) :null)))
                     (getf st :balls))
             'vector))
           (pockets-vec
            (coerce
             (mapcar (lambda (pk)
                       (cr-json-hash
                        "id" (getf pk :id)
                        "x" (cr-round4 (getf pk :x))
                        "y" (cr-round4 (getf pk :y))
                        "r" (cr-round4 (getf pk :r))
                        "kind" (string-downcase (symbol-name (getf pk :kind)))))
                     (the-object b pockets))
             'vector)))
      (cr-json-hash
       "ok" t
       "tableName" (the-object tbl name)
       "mode" (ecase (cr-normalize-mode (getf st :mode))
                  (:eight-ball "8-ball")
                  (:nine-ball "9-ball")
                  (:practice "practice"))
       "modeLabel" (cr-mode-label (getf st :mode))
       "phase" (string-downcase (symbol-name (getf st :phase)))
       "turn" (getf st :turn)
       "winner" (or (getf st :winner) :null)
       "ballInHand" (if (getf st :ball-in-hand)
                        (string-downcase (symbol-name (getf st :ball-in-hand)))
                        :null)
       "statusText" (or (getf st :status-text) "")
       "shotSeq" (the-object tbl shot-seq)
       "shotCount" (or (getf st :shot-count) 0)
       "mySeat" (or my-seat :null)
       "computerTurn" (cr-bool (and (eq (getf st :phase) :playing)
                                      (if (equal (getf st :turn) "p1") p1c p2c)))
       "groups" (cr-json-hash
                   "p1" (let ((g (cdr (assoc "p1" groups :test #'equal))))
                          (if g (string-downcase (symbol-name g)) :null))
                   "p2" (let ((g (cdr (assoc "p2" groups :test #'equal))))
                          (if g (string-downcase (symbol-name g)) :null)))
       "seats" (cr-json-hash
                  "p1" (cr-json-hash "occupied" (cr-bool p1)
                                       "computer" (cr-bool p1c)
                                       "name" (cr-holder-name p1 p1c "Open" "Player 1"))
                  "p2" (cr-json-hash "occupied" (cr-bool p2)
                                       "computer" (cr-bool p2c)
                                       "name" (cr-holder-name p2 p2c "Open" "Player 2")))
       "dimensions" (cr-json-hash
                       "length" (the-object b length)
                       "width" (the-object b width)
                       "height" (the-object b surface-height)
                       "ballRadius" (the-object b ball-radius))
       "pockets" pockets-vec
       "balls" balls-vec
       "lastShot" (if (and include-last-shot (the-object tbl last-shot))
                      (the-object tbl last-shot)
                      :null)))))
