# Carom

WebXR Billiards & Multiplayer Avatars for **The Games Room**, built in Common Lisp on [Gendl](https://gendl.org/) (`billiards.gen.works`).

## Features

- **Authoritative Gendl Physics & Rules (`source/physics.lisp`, `source/rules.lisp`):**
  - Regulation 9-foot (2.54 m × 1.27 m) 2:1 slate `billiard-table` with 6 pocket bounding circles (`0.058 m` corner, `0.052 m` side), `0.0285 m` balls, cushion restitution, and sliding/rolling friction.
  - Deterministic sub-stepped 2D solver accepting `(:action :shoot :player-id ... :cue-origin ... :direction ... :speed ... :spin ...)` with normalized `[-1, 1]` follow, draw, and English tip offset, outputting compact trajectory keyframes and positional audio events.
  - **8-Ball**, **9-Ball**, **Solo Practice**, ball-in-hand placement, and a computer AI shot planner.
- **Multiplayer Room & 15–20 Hz Avatar Relay (`source/table.lisp`):**
  - Thread-safe shared table registry, seat management, and `gdlAction` JSON endpoints.
  - 15–20 Hz table-relative avatar pose buffer (`head`, `leftHand`, `rightHand`, `aiming`, `cueOrigin`, `cueDir`, `timestamp`) with same-origin AJAX/poll transport and optional WebSocket upgrade.
- **Zero-CDN 2D / 3D WebGL2 / WebXR Client (`source/client-js.lisp`, `source/page.lisp`, `source/app.lisp`):**
  - **2D Top-Down Canvas:** aim raycast, phantom ghost cue ball, pull-back stroke or slider + button, English tip selector, and ball-in-hand placement.
  - **3D Orbit WebGL2:** self-contained WebGL2 renderer with walnut/brass rails, tournament green baize, procedural 16-ball textures, rolling physics, orbit/zoom, and cursor raycast aiming.
  - **WebXR `immersive-vr` (90/120 Hz):** table-anchored `y = 0.76 m` coordinates, thumbstick snap-turn + arc floor teleportation, dual-grip Table Grab-Rotate, two-hand Lock-and-Stroke cue mechanic with haptic impulse, and cross-play desktop/VR multiplayer avatars.
  - **Positional Web Audio:** synthesized cue strikes, stereo-panned ball clacks, cushion thuds, and pocket drops.

## Loading Locally

In a Gendl Lisp image with `:prompt-lab` available:

```lisp
(load "/projects/gw/carom/load.lisp")
```

Run the automated test suite:

```lisp
(load "/projects/gw/carom/tests.lisp")
(carom-tests:run-all)
```

Build and verify the Prompt Lab handover file:

```lisp
(load "/projects/gw/carom/build/handover.lisp")
(carom-build:write-handover "/tmp/carom-handover.lisp")
(load "/projects/gw/carom/admit.lisp")
(carom-admit:check "/tmp/carom-handover.lisp")
```

## License

GNU Affero General Public License v3.0 or later (`AGPL-3.0-or-later`).
