# Carom

WebXR Billiards & Multiplayer Avatars for **The Games Room**, built in Common Lisp on [Gendl](https://gendl.org/) (`billiards.gen.works`).

## Features

- **Authoritative Gendl Physics & Rules (`source/physics.lisp`, `source/rules.lisp`):**
  - Regulation 9-foot (2.54 m × 1.27 m) 2:1 slate `billiard-table` with 6 jawed pocket mouths and recessed drop circles (`0.058 m` / `0.052 m` reference pockets), `0.0285 m` balls, cushion restitution, and solid-sphere sliding/rolling friction.
  - Deterministic sub-stepped 2D solver with 3D ball angular velocity accepting `(:action :shoot :player-id ... :cue-origin ... :direction ... :speed ... :spin ...)` with normalized `[-1, 1]` follow, draw, and English tip offset (for a level cue, side spin acts at cushion rebounds and ball-ball cut throw rather than mid-table swerve), outputting compact trajectory keyframes and positional audio events.
  - **8-Ball**, **9-Ball**, **Solo Practice**, ball-in-hand placement, and a computer AI shot planner.
- **Multiplayer Room & Avatar Relay (`source/table.lisp`):**
  - Thread-safe shared table registry, seat management, and `gdlAction` JSON endpoints.
  - Table-relative avatar pose buffer (`head`, `leftHand`, `rightHand`, `aiming`, `cueOrigin`, `cueDir`, `timestamp`) over same-origin `gdlAction` requests: about 18 Hz while the 3D view is up or another player's avatar is live, 2 Hz otherwise.
- **Zero-CDN 2D / 3D WebGL2 / WebXR Client (`source/client-js.lisp`, `source/page.lisp`, `source/app.lisp`):**
  - **2D Top-Down Canvas:** aim raycast, phantom ghost cue ball, pull-back stroke or slider + button, English tip selector, and ball-in-hand placement.
  - **3D Orbit WebGL2:** self-contained WebGL2 renderer with walnut/brass rails, tournament green baize, procedural 16-ball textures, rolling physics, orbit/zoom, and cursor raycast aiming.
  - **WebXR `immersive-vr` (90/120 Hz):** table-anchored `y = 0.76 m` coordinates, thumbstick snap-turn + arc floor teleportation, dual-grip Table Grab-Rotate, two-hand Lock-and-Stroke cue mechanic with haptic impulse, and cross-play desktop/VR multiplayer avatars.
  - **Positional Web Audio:** synthesized cue strikes, stereo-panned ball clacks, cushion thuds, and pocket drops.

## Loading Locally

In a Gendl Lisp image with `:prompt-lab` available, from the checkout's own directory:

```lisp
(load "load.lisp")
```

This compiles and loads the codebase in `source/` and publishes the application at `/carom`.

Run the automated test suite:

```lisp
(load "tests.lisp")
(carom-tests:run-all)
```

`ci/cold-load.lisp` runs the same suite on a cold Gendl image, as the pipeline does.

Build and verify the Prompt Lab handover file:

```lisp
(load "build/handover.lisp")
(carom-build:write-handover "/tmp/carom-handover.lisp")
(load "admit.lisp")
(carom-admit:check "/tmp/carom-handover.lisp")
;; => (:ADMITTED T :WARNINGS NIL)
```

## Regenerating the ASDF System File

Never hand-edit `carom.asd`. Update the `.sexp` metadata files and regenerate via:

```lisp
(gdl:cl-lite "./" :create-asd-file? t)
```

## License

Copyright (c) 2026 Genworks International.
Licensed under the GNU Affero General Public License v3.0 or later (`AGPL-3.0-or-later`). See [LICENSE](LICENSE).
