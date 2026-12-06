;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; app.lisp -- Prompt Lab web-app object (datastar-mixin prompt-lab:web-app) and action handlers.
;;; Carom, WebXR Billiards in Gendl.

(in-package :carom)

(define-object app (datastar-mixin prompt-lab:web-app)
  :documentation
  (:description "Carom WebXR Billiards web application serving 2D Canvas, 3D WebGL2,
and WebXR multiplayer tables over Gendl and Prompt Lab."
   :author "Genworks International")
  :input-slots
  ((title "Carom — The Games Room Billiards")
   (favicon-type "image/svg+xml")
   (favicon-path *cr-favicon-data-uri*)
   (objects nil)
   (datastar-actions '(:api-state :api-shoot :api-place-ball :api-pose :api-ai-step :api-new-game)))
  :computed-slots
  ((use-x-ite? nil)
   (use-x3dom? nil)
   (use-svgpanzoom? nil)
   (additional-header-content
    (string-append (call-next-method)
                   (the datastar-head-content)
                   "<style>#demo-busy-overlay{display:none !important}</style>"))
   (bound-key nil :settable)
   (visitor-id (or (the bound-key)
                   (let ((k (the key-control value)))
                     (and (cr-valid-key? k) k))))
   (my-table-name nil :settable)
   (show-games nil :settable)
   (games-seen 0 :settable)
   (notice "" :settable)
   (beat 0 :settable)
   (shared (when (the my-table-name) (cr-lookup-table (the my-table-name))))
   (beat-html
    (with-lhtml-string ()
      (:span :style "display:none" :data-beat (format nil "~d" (the beat)))))
   (meta-html
    (let* ((tbl (the shared))
           (me (the visitor-id))
           (tname (and tbl (the-object tbl name)))
           (seat (and tbl me (cr-table-seat-of tbl me)))
           (st (and tbl (the-object tbl game-state)))
           (mode-label (if st (cr-mode-label (getf st :mode)) "8-Ball"))
           (p1-name (if tbl (cr-holder-name (the-object tbl p1-holder) (the-object tbl p1-computer?) "Open Seat" "Player 1") "Player 1"))
           (p2-name (if tbl (cr-holder-name (the-object tbl p2-holder) (the-object tbl p2-computer?) "Open Seat" "Player 2") "Open Seat")))
      (the beat)
      (the notice)
      (with-lhtml-string ()
        (:div :id "carom-table-meta"
              :data-table (or tname "")
              :data-seat (or seat "")
              (when tbl
                (htm
                 (:div :class "cr-topbar"
                   (:div :class "cr-top-group"
                     (:span :class "cr-badge" (fmt "Table: ~a" (cr-esc tname)))
                     (:span :class "cr-badge" (str (cr-esc mode-label)))
                     (:span :id "carom-turn-badge" :class "cr-badge cr-badge-turn" "Ready")
                     (:span :class "cr-badge"
                            (fmt "1: ~a " (cr-esc p1-name))
                            (:span :id "carom-p1-group" ""))
                     (:span :class "cr-badge"
                            (fmt "2: ~a " (cr-esc p2-name))
                            (:span :id "carom-p2-group" "")))
                   (:div :class "cr-top-group"
                     (:div :class "cr-seg" :role "group" :aria-label "View mode"
                       (:button :type "button" :class "cr-btn cr-btn-dark cr-active" :data-carom-view "2d" :aria-pressed "true" "2D Top-Down")
                       (:button :type "button" :class "cr-btn cr-btn-dark" :data-carom-view "3d" :aria-pressed "false" "3D WebGL2"))
                     (:button :type "button" :id "carom-vr-btn" :class "cr-btn cr-btn-brass cr-btn-sm" "Enter VR")
                     (:button :type "button" :id "carom-sound-btn" :class "cr-btn cr-btn-dark cr-btn-sm" :aria-pressed "true" "Sound: On")
                     (:button :type "button" :class "cr-btn cr-btn-dark cr-btn-sm" :onclick "window.caromCopyLink&&window.caromCopyLink(this)" "Copy Link")
                     (:button :type "button" :class "cr-btn cr-btn-dark cr-btn-sm"
                              :onclick (the (gdl-ajax-call :function-key :rerack-table :form-controls (list (the act-key-control))))
                              "Re-rack")
                     (:button :type "button" :class "cr-btn cr-btn-dark cr-btn-sm"
                              :onclick (the (gdl-ajax-call :function-key :leave-table :form-controls (list (the act-key-control))))
                              "Leave"))))))
              (when (plusp (length (the notice)))
                (htm (:p :style "color:#991b1b;font-weight:600;margin:6px 0" (str (cr-esc (the notice)))))))))
   (games-html
    (progn
      (the games-seen)
      (if (not (the show-games))
          ""
          (let ((tables (cr-live-tables)))
            (with-lhtml-string ()
              (:div :class "cr-games-box"
                (:div :style "display:flex;justify-content:space-between;align-items:center;gap:10px"
                  (:h2 :style "margin:0;font-size:20px;color:#3e2723" "Live Tables")
                  (:button :type "button" :class "cr-btn cr-btn-sm"
                           :onclick (the (gdl-ajax-call :function-key :hide-games!)) "Close"))
                (if (null tables)
                    (htm (:p :class "cr-note" "No active tables right now. Start a game above!"))
                    (htm
                     (:table :class "cr-games-tbl"
                       (:thead (:tr (:th "Table") (:th "Mode") (:th "Players") (:th "Action")))
                       (:tbody
                        (dolist (entry tables)
                          (let* ((tname (car entry))
                                 (tbl (cdr entry))
                                 (st (the-object tbl game-state))
                                 (p1 (the-object tbl p1-holder))
                                 (p2 (the-object tbl p2-holder))
                                 (p1n (cr-holder-name p1 (the-object tbl p1-computer?) "Open" "Player 1"))
                                 (p2n (cr-holder-name p2 (the-object tbl p2-computer?) "Open" "Player 2"))
                                 (open? (or (null p1) (null p2))))
                            (htm
                             (:tr
                              (:td (:strong (str (cr-esc tname))))
                              (:td (str (cr-esc (cr-mode-label (getf st :mode)))))
                              (:td (fmt "~a vs ~a" (cr-esc p1n) (cr-esc p2n)))
                              (:td
                               (:div :style "display:flex;gap:6px;flex-wrap:wrap"
                                 (:button :type "button" :class "cr-btn cr-btn-sm"
                                          :onclick (the (gdl-ajax-call :function-key :watch-table
                                                                       :arguments (list tname)
                                                                       :form-controls (list (the key-control))))
                                          "Watch")
                                 (when open?
                                   (htm
                                    (:button :type "button" :class "cr-btn cr-btn-primary cr-btn-sm"
                                             :onclick (the (gdl-ajax-call :function-key :take-open-seat
                                                                          :arguments (list tname)
                                                                          :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                                             "Take Seat")))))))))))))))))))
   (name-form
    (with-form-string (:class "grid gap-3")
      (str (the (param-field "Your name (optional)" (the name-control))))))
   (mode-form
    (with-form-string (:class "grid gap-3")
      (str (the (param-field "Game rules" (the mode-control))))))
   (join-form
    (with-form-string (:class "grid gap-3")
      (str (the (param-field "Table name" (the table-control))))))
   (body
    (with-lhtml-string ()
      (:div :id "carom-root" :class "cr-wrap" :data-init (the datastar-stream-attribute)
        (:style (str *cr-css*))
        ;; Landing Hero
        (:div :id "carom-hero" :class "cr-hero"
          (:div :class "cr-banner"
            (str *cr-hero-svg*)
            (:p :class "cr-subtitle" "The Games Room")
            (:h1 :class "cr-title" "Carom")
            (:p :class "cr-pitch"
                "Regulation 9-foot billiards in your browser. Play 8-Ball, 9-Ball, or Solo Practice in crisp 2D, 3D WebGL2, or walk around the table in a WebXR headset with multiplayer avatars.")
            (multiple-value-bind (people tables) (cr-live-counts)
              (when (plusp people)
                (htm (:span :class "cr-live-pill"
                            (fmt "~d ~:*~[people~;person~:;people~] at ~d table~:p right now" people tables))))))
          (:div :class "cr-grid"
            (:div :class "cr-card"
              (:h2 "Play Solo or vs Computer")
              (str (the mode-form))
              (:div :style "display:flex;flex-direction:column;gap:8px;margin-top:12px"
                (:button :type "button" :id "carom-play-ai-btn" :class "cr-btn cr-btn-primary cr-btn-lg"
                         :onclick (the (gdl-ajax-call :function-key :play-vs-computer
                                                      :form-controls (list (the key-control) (the act-key-control) (the name-control) (the mode-control))))
                         "Play vs Computer")
                (:button :type "button" :id "carom-play-solo-btn" :class "cr-btn cr-btn-lg"
                         :onclick (the (gdl-ajax-call :function-key :play-solo
                                                      :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                         "Solo Practice Table"))
              (:p :class "cr-note" "Instant regulation rack with English spin, follow/draw, and positional audio."))
            (:div :class "cr-card"
              (:h2 "Play with Friends")
              (str (the name-form))
              (:div :style "margin-top:12px"
                (:button :type "button" :id "carom-new-table-btn" :class "cr-btn cr-btn-brass cr-btn-lg"
                         :onclick (the (gdl-ajax-call :function-key :new-table
                                                      :form-controls (list (the key-control) (the act-key-control) (the name-control) (the mode-control))))
                         "New Multiplayer Table"))
              (:p :class "cr-note" "Opens a shared table with a link to send. VR and desktop players share the same room with live avatars.")
              (:details :style "margin-top:12px"
                (:summary :style "cursor:pointer;font-size:14.5px;font-weight:600;color:#5d4037" "Join or watch a table by name")
                (:div :style "margin-top:8px"
                  (str (the join-form))
                  (:div :style "display:flex;flex-wrap:wrap;gap:8px;margin-top:8px"
                    (:button :type "button" :class "cr-btn cr-btn-sm cr-btn-primary"
                             :onclick (the (gdl-ajax-call :function-key :join-named
                                                          :form-controls (list (the key-control) (the act-key-control) (the name-control) (the table-control))))
                             "Join Table")
                    (:button :type "button" :class "cr-btn cr-btn-sm"
                             :onclick (the (gdl-ajax-call :function-key :watch-named
                                                          :form-controls (list (the key-control) (the name-control) (the table-control))))
                             "Watch"))))))
          (:div :style "margin-top:8px;display:flex;justify-content:center;gap:10px;flex-wrap:wrap"
            (:button :type "button" :class "cr-btn"
                     :onclick (the (gdl-ajax-call :function-key :show-games!))
                     "Live Tables"))
          (:p :class "cr-free" "Free to play. No ads. No account. Nothing to install."))
        ;; Live Games Lobby
        (str (the games-section div))
        ;; Table metadata section (patched by server)
        (:div :id "carom-meta-wrap" (str (the meta-section div)))
        ;; Persistent 2D / 3D / WebXR Viewport Shell (never wiped by section patches)
        (:div :id "carom-table-shell" :style "display:none"
          (:div :class "cr-stage"
            (:div :id "carom-2d-wrap" :class "cr-canvas-box"
              (:canvas :id "carom-2d-canvas"))
            (:div :id "carom-3d-wrap" :style "display:none"
              (:div :class "cr-3d-subbar"
                (:div :style "display:flex;flex-wrap:wrap;gap:6px;align-items:center"
                  (:span "Camera:")
                  (:button :type "button" :class "cr-btn cr-btn-dark cr-btn-sm" :data-carom-cam "cue" "Cue")
                  (:button :type "button" :class "cr-btn cr-btn-dark cr-btn-sm" :data-carom-cam "top" "Overhead")
                  (:button :type "button" :class "cr-btn cr-btn-dark cr-btn-sm" :data-carom-cam "side" "Side")
                  (:button :type "button" :class "cr-btn cr-btn-dark cr-btn-sm" :data-carom-cam "corner" "Corner"))
                (:div :style "display:flex;flex-wrap:wrap;gap:8px;align-items:center"
                  (:label :for "carom-xr-hz" "VR Hz:")
                  (:select :id "carom-xr-hz" :style "min-height:34px;font-size:13px;background:#1f1610;color:#fef3c7;border-color:#92400e"
                    (:option :value "auto" "Auto (90 Hz)")
                    (:option :value "72" "72 Hz")
                    (:option :value "90" "90 Hz")
                    (:option :value "120" "120 Hz"))
                  (:span :id "carom-vr-note" "Drag to orbit, click felt to aim · VR: Right Trigger point & release, Left Trigger + Right Hand stroke, A/X placard")))
              (:div :class "cr-canvas-box"
                (:canvas :id "carom-3d-canvas")))
            (:div :class "cr-controls"
              (:div :class "cr-ctrl-group"
                (:label :for "carom-power-slider" :style "font-weight:700;color:#3e2723" "Power")
                (:input :type "range" :id "carom-power-slider" :min "5" :max "100" :value "55" :style "width:150px")
                (:span :id "carom-power-val" :style "font-weight:700;min-width:44px" "55%")
                (:button :type "button" :id "carom-shoot-btn" :class "cr-btn cr-btn-primary" "Shoot"))
              (:div :class "cr-spin-wrap"
                (:div :id "carom-spin-pad" :class "cr-spin-pad" :title "Cue tip offset (English / Follow / Draw)"
                  (:div :id "carom-spin-dot" :class "cr-spin-dot"))
                (:div
                  (:div :id "carom-spin-label" :style "font-size:13.5px;font-weight:600;color:#3e2723" "English: (0, 0)")
                  (:button :type "button" :id "carom-spin-reset" :class "cr-btn cr-btn-sm" :style "margin-top:4px" "Center Tip")))))
          (:div :class "cr-status-bar"
            (:span :id "carom-live-status" :style "font-weight:600;color:#1f2937" "Ready at the table.")
            (:span :style "font-size:13px;color:#6b7280" "Aim by clicking/dragging on table · Drag back near cue ball or click Shoot")))
        (:p :class "cr-colophon" "Built with Gendl · Free & Open Source (AGPL-3.0) · The Games Room")
        ;; Hidden visitor & action key inputs
        (:div :style "display:none"
          (str (the key-control html-string))
          (str (the act-key-control html-string)))
        (str (the beat-section div))
        (:script (str *cr-client-js*))
        (:script
         (str (let ((all (list (the key-control) (the act-key-control) (the name-control) (the table-control))))
                (cr-page-js
                 (the (gdl-ajax-call :function-key :poll :quiet? t :form-controls (list (the key-control))))
                 (the (gdl-ajax-call :function-key :arrive :quiet? t :form-controls all))
                 (the (gdl-ajax-call :function-key :arrive-by-link :quiet? t :form-controls all))
                 (symbol-name (the key-control id))
                 (symbol-name (the act-key-control id))
                 (symbol-name (the name-control id))
                 (symbol-name (the table-control id))))))))))
  :functions
  ((key-ok? ()
     (let ((k (the key-control value))
           (b (the bound-key)))
       (cond ((null b) (when (cr-valid-key? k) (the (set-slot! :bound-key k))) t)
             ((equal k b) t)
             (t (the-object (the key-control) (set-slot! :value b)) nil))))
   (act-ok? ()
     (and (the (key-ok?))
          (let ((ak (the act-key-control value)))
            (and (cr-valid-key? ak) (equal ak (the visitor-id))))))
   (register-name! ()
     (let ((me (the visitor-id))
           (n (string-trim " " (or (the name-control value) ""))))
       (when (and me (plusp (length n)))
         (cr-remember-name me n))))
   (switch-table! (name)
     (let ((old (the shared)))
       (when (and old (not (equal name (the my-table-name))))
         (cr-table-unwatch! old self)))
     (the (set-slot! :my-table-name name))
     (when (the shared)
       (cr-table-watch! (the shared) self))
     (the (set-slot! :beat (1+ (the beat)))))
   (arrive ()
     (when (the (key-ok?))
       (the (register-name!))
       (let ((raw (string-trim " " (or (the table-control value) ""))))
         (when (plusp (length raw))
           (the (switch-table! (cr-clean-name raw))))))
     nil)
   (arrive-by-link ()
     (when (the (key-ok?))
       (the (register-name!))
       (let ((raw (string-trim " " (or (the table-control value) ""))))
         (when (plusp (length raw))
           (let ((tname (cr-clean-name raw)))
             (unless (cr-find-table tname)
               (the (set-slot! :notice *cr-full-notice*)))
             (the (switch-table! tname))
             (let ((tbl (the shared))
                   (me (the visitor-id)))
               (when (and tbl me)
                 (cr-table-join! tbl me)))))))
     nil)
   (play-solo ()
     (when (the (act-ok?))
       (the (register-name!))
       (let* ((me (the visitor-id))
              (tname (cr-fresh-table-name))
              (tbl (cr-find-table tname :mode :practice)))
         (if (null tbl)
             (the (set-slot! :notice *cr-full-notice*))
             (progn
               (cr-table-join! tbl me "p1")
               (the (switch-table! tname))
               (the (set-slot! :notice ""))))))
     nil)
   (play-vs-computer ()
     (when (the (act-ok?))
       (the (register-name!))
       (let* ((me (the visitor-id))
              (mode (cr-normalize-mode (the mode-control value)))
              (tname (cr-fresh-table-name))
              (tbl (cr-find-table tname :mode mode)))
         (if (null tbl)
             (the (set-slot! :notice *cr-full-notice*))
             (progn
               (cr-table-join! tbl me "p1")
               (cr-table-seat-computer! tbl "p2")
               (the (switch-table! tname))
               (the (set-slot! :notice ""))))))
     nil)
   (new-table ()
     (when (the (act-ok?))
       (the (register-name!))
       (let* ((me (the visitor-id))
              (mode (cr-normalize-mode (the mode-control value)))
              (tname (cr-fresh-table-name))
              (tbl (cr-find-table tname :mode mode)))
         (if (null tbl)
             (the (set-slot! :notice *cr-full-notice*))
             (progn
               (cr-table-join! tbl me "p1")
               (the (switch-table! tname))
               (the (set-slot! :notice ""))))))
     nil)
   (join-named ()
     (when (the (act-ok?))
       (the (register-name!))
       (let* ((me (the visitor-id))
              (tname (cr-clean-name (the table-control value)))
              (tbl (cr-find-table tname)))
         (if (null tbl)
             (the (set-slot! :notice *cr-full-notice*))
             (let ((seat (cr-table-join! tbl me)))
               (the (switch-table! tname))
               (the (set-slot! :notice (if (eq seat :taken) "Table is full; watching." "")))))))
     nil)
   (watch-named ()
     (when (the (key-ok?))
       ;; Watching looks a table up; it never makes one.
       (let ((tname (cr-clean-name (the table-control value))))
         (if (cr-lookup-table tname)
             (progn
               (the (switch-table! tname))
               (the (set-slot! :notice "Watching table.")))
             (the (set-slot! :notice (format nil "No table named ~a right now." tname))))))
     nil)
   (rerack-table ()
     (when (and (the (act-ok?)) (the shared))
       (let ((res (cr-table-new-game! (the shared) (the visitor-id))))
         (the (set-slot! :notice (or (getf res :error) ""))))
       (the (set-slot! :beat (1+ (the beat)))))
     nil)
   (leave-table ()
     (when (and (the (act-ok?)) (the shared))
       (cr-table-leave! (the shared) (the visitor-id))
       (cr-table-unwatch! (the shared) self)
       (the (set-slot! :my-table-name nil))
       (the (set-slot! :notice ""))
       (the (set-slot! :beat (1+ (the beat)))))
     nil)
   (show-games! ()
     (the (set-slot! :games-seen (1+ (the games-seen))))
     (the (set-slot! :show-games t))
     nil)
   (hide-games! ()
     (the (set-slot! :show-games nil))
     nil)
   (watch-table (name)
     (when (and (stringp name) (cr-lookup-table name))
       (the (set-slot! :show-games nil))
       (the (switch-table! (cr-clean-name name)))
       (the (set-slot! :notice "Watching table.")))
     nil)
   (take-open-seat (name)
     (when (the (act-ok?))
       (the (register-name!))
       (let ((tbl (and (stringp name) (cr-lookup-table name)))
             (me (the visitor-id)))
         (when (and tbl me)
           (let ((seat (cr-table-join! tbl me)))
             (the (set-slot! :show-games nil))
             (the (switch-table! (cr-clean-name name)))
             (the (set-slot! :notice (if (eq seat :taken) "Seat was taken; watching." "")))))))
     nil)
   (poll ()
     (the (set-slot! :beat (1+ (the beat))))
     (when (the show-games) (the (set-slot! :games-seen (1+ (the games-seen)))))
     nil)
   (session-clean-up ()
     (ignore-errors
       (let ((tbl (the shared)))
         (when tbl
           (cr-table-unwatch! tbl self)
           (when (the visitor-id) (cr-table-leave! tbl (the visitor-id))))))
     nil)
   ;; ---- Datastar JSON Action Endpoints (/gdlAction?iid=...&fn=...) ----
   (reply-json! (payload)
     (gwl:sheet-reply! self (gwl:datastar-signals-event (list (cons "caromReply" payload)))))
   (api-state (signals)
     (declare (ignore signals))
     (let ((tbl (the shared)))
       (if tbl
           (the (reply-json! (cr-table-state-json tbl :visitor-id (the visitor-id) :include-last-shot t)))
           (the (reply-json! (cr-json-hash "ok" yason:false "error" "No active table"))))))
   (api-shoot (signals)
     (let ((tbl (the shared))
           (me (the visitor-id)))
       (if (null tbl)
           (the (reply-json! (cr-json-hash "ok" yason:false "error" "No active table")))
           ;; What the browser sent, made into numbers within bounds here; anything else
           ;; (a string, an object, a huge number) takes the default.
           (let* ((co (cr-num-list (gethash "cueOrigin" signals) 3 '(-0.635d0 0.0d0 0.76d0) -10.0d0 10.0d0))
                  (dir (cr-num-list (gethash "direction" signals) 3 '(1.0d0 0.0d0 0.0d0) -10.0d0 10.0d0))
                  (spd (cr-num (gethash "speed" signals) 2.2d0 0.05d0 12.0d0))
                  (spn (cr-num-list (gethash "spin" signals) 2 '(0.0d0 0.0d0) -1.0d0 1.0d0))
                  (res (cr-table-shoot! tbl me :cue-origin co :direction dir :speed spd :spin spn))
                  (st-json (cr-table-state-json tbl :visitor-id me :include-last-shot t)))
             (the (reply-json!
                   (cr-json-hash
                    "ok" (cr-bool (getf res :ok))
                    "error" (or (getf res :error) :null)
                    "shotSeq" (or (getf res :shot-seq) (the-object tbl shot-seq))
                    "state" st-json)))))))
   (api-place-ball (signals)
     (let ((tbl (the shared))
           (me (the visitor-id)))
       (if (null tbl)
           (the (reply-json! (cr-json-hash "ok" yason:false "error" "No active table")))
           (let* ((x (or (gethash "x" signals) -0.635))
                  (y (or (gethash "y" signals) 0.0))
                  (res (cr-table-place-cue-ball! tbl me x y))
                  (st-json (cr-table-state-json tbl :visitor-id me :include-last-shot nil)))
             (the (reply-json!
                   (cr-json-hash
                    "ok" (cr-bool (getf res :ok))
                    "error" (or (getf res :error) :null)
                    "state" st-json)))))))
   (api-pose (signals)
     (let ((tbl (the shared))
           (me (the visitor-id)))
       (if (null tbl)
           (the (reply-json! (cr-json-hash "ok" yason:false)))
           (let* ((pid (or me (the instance-id)))
                  (seat (cr-table-seat-of tbl me))
                  (pname (cr-holder-name me nil "Player")))
             (cr-table-update-pose! tbl pid signals :name pname :seat seat)
             (the (reply-json!
                   (cr-json-hash
                    "ok" t
                    "shotSeq" (the-object tbl shot-seq)
                    "poses" (cr-table-poses-json tbl pid))))))))
   (api-ai-step (signals)
     (let ((tbl (the shared))
           (seen (gethash "shotSeq" signals)))
       (if (null tbl)
           (the (reply-json! (cr-json-hash "ok" yason:false)))
           (progn
             (cr-table-maybe-ai-shot! tbl :expect-seq (and (integerp seen) seen))
             (the (reply-json!
                   (cr-json-hash
                    "ok" t
                    "state" (cr-table-state-json tbl :visitor-id (the visitor-id) :include-last-shot t))))))))
   (api-new-game (signals)
     (let ((tbl (the shared)))
       (if (null tbl)
           (the (reply-json! (cr-json-hash "ok" yason:false)))
           (let* ((mode (gethash "mode" signals))
                  (res (cr-table-new-game! tbl (the visitor-id) (and (stringp mode) mode))))
             (the (reply-json!
                   (cr-json-hash
                    "ok" (cr-bool (getf res :ok))
                    "error" (or (getf res :error) :null)
                    "state" (cr-table-state-json tbl :visitor-id (the visitor-id) :include-last-shot nil)))))))))
  :objects
  ((act-key-control :type 'text-form-control :default "" :domain :string)
   (key-control :type 'text-form-control :default "" :domain :string :ajax-submit-on-change? t)
   (name-control :type 'text-form-control :default "" :domain :string :ajax-submit-on-change? t)
   (table-control :type 'text-form-control :default "" :domain :string :ajax-submit-on-change? t)
   (mode-control :type 'menu-form-control
                 :default "8-ball" :domain :string :size 1 :ajax-submit-on-change? t
                 :choice-plist '("8-ball" "8-Ball" "9-ball" "9-Ball" "practice" "Solo Practice"))
   (meta-section :type 'base-html-div :inner-html (the meta-html))
   (games-section :type 'base-html-div :inner-html (the games-html))
   (beat-section :type 'base-html-div :inner-html (the beat-html))))
