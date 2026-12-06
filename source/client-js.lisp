;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; client-js.lisp -- Zero-CDN 2D Canvas, 3D WebGL2, WebXR 90Hz, Positional Web Audio,
;;; and Multiplayer Avatar client engine.
;;; Carom, WebXR Billiards in Gendl.

(in-package :carom)

(defparameter *cr-audio-js* "
const CaromAudio = (function() {
  let ctx = null;
  let enabled = true;
  let noiseBuf = null;

  function ensureCtx() {
    if (!enabled) return null;
    if (!ctx) {
      const AC = window.AudioContext || window.webkitAudioContext;
      if (!AC) return null;
      try {
        ctx = new AC();
        noiseBuf = ctx.createBuffer(1, Math.floor(ctx.sampleRate * 0.12), ctx.sampleRate);
        const data = noiseBuf.getChannelData(0);
        for (let i = 0; i < data.length; i++) data[i] = Math.random() * 2 - 1;
      } catch (e) { ctx = null; }
    }
    if (ctx && ctx.state === 'suspended') {
      try { ctx.resume(); } catch (e) {}
    }
    return ctx;
  }

  function makePanner(c, x) {
    if (typeof c.createStereoPanner === 'function') {
      const p = c.createStereoPanner();
      p.pan.value = Math.max(-0.9, Math.min(0.9, (x || 0) / 1.27));
      p.connect(c.destination);
      return p;
    }
    return c.destination;
  }

  function playCueStrike(speed) {
    const c = ensureCtx();
    if (!c) return;
    const now = c.currentTime;
    const vol = Math.min(0.45, Math.max(0.08, (speed || 1.5) / 8.0));
    const osc = c.createOscillator();
    const g = c.createGain();
    osc.type = 'triangle';
    osc.frequency.setValueAtTime(220, now);
    osc.frequency.exponentialRampToValueAtTime(75, now + 0.055);
    g.gain.setValueAtTime(vol, now);
    g.gain.exponentialRampToValueAtTime(0.001, now + 0.065);
    osc.connect(g);
    g.connect(c.destination);
    osc.start(now);
    osc.stop(now + 0.07);

    if (noiseBuf) {
      const src = c.createBufferSource();
      src.buffer = noiseBuf;
      const bp = c.createBiquadFilter();
      bp.type = 'bandpass';
      bp.frequency.value = 1400;
      bp.Q.value = 2.0;
      const ng = c.createGain();
      ng.gain.setValueAtTime(vol * 0.5, now);
      ng.gain.exponentialRampToValueAtTime(0.001, now + 0.035);
      src.connect(bp); bp.connect(ng); ng.connect(c.destination);
      src.start(now); src.stop(now + 0.04);
    }
  }

  function playBallClack(speed, x) {
    const c = ensureCtx();
    if (!c) return;
    const now = c.currentTime;
    const vol = Math.min(0.55, Math.max(0.04, (speed || 1.0) / 6.0));
    const dest = makePanner(c, x);
    [2450, 4150].forEach((freq, idx) => {
      const osc = c.createOscillator();
      const g = c.createGain();
      osc.type = 'sine';
      osc.frequency.setValueAtTime(freq, now);
      osc.frequency.exponentialRampToValueAtTime(freq * 0.88, now + 0.045);
      g.gain.setValueAtTime(vol * (idx === 0 ? 0.7 : 0.45), now);
      g.gain.exponentialRampToValueAtTime(0.001, now + 0.05);
      osc.connect(g); g.connect(dest);
      osc.start(now); osc.stop(now + 0.055);
    });
  }

  function playCushionThud(speed, x) {
    const c = ensureCtx();
    if (!c) return;
    const now = c.currentTime;
    const vol = Math.min(0.4, Math.max(0.03, (speed || 1.0) / 6.5));
    const dest = makePanner(c, x);
    const osc = c.createOscillator();
    const g = c.createGain();
    osc.type = 'sine';
    osc.frequency.setValueAtTime(145, now);
    osc.frequency.exponentialRampToValueAtTime(48, now + 0.09);
    g.gain.setValueAtTime(vol, now);
    g.gain.exponentialRampToValueAtTime(0.001, now + 0.095);
    osc.connect(g); g.connect(dest);
    osc.start(now); osc.stop(now + 0.1);
  }

  function playPocketDrop(x) {
    const c = ensureCtx();
    if (!c) return;
    const now = c.currentTime;
    const dest = makePanner(c, x);
    [0, 0.075].forEach((dt, idx) => {
      const osc = c.createOscillator();
      const g = c.createGain();
      osc.type = 'triangle';
      osc.frequency.setValueAtTime(idx === 0 ? 190 : 120, now + dt);
      osc.frequency.exponentialRampToValueAtTime(60, now + dt + 0.08);
      g.gain.setValueAtTime(0.28, now + dt);
      g.gain.exponentialRampToValueAtTime(0.001, now + dt + 0.09);
      osc.connect(g); g.connect(dest);
      osc.start(now + dt); osc.stop(now + dt + 0.1);
    });
  }

  return {
    setEnabled(v) { enabled = !!v; },
    isEnabled() { return enabled; },
    unlock() { ensureCtx(); },
    playCueStrike,
    playBallClack,
    playCushionThud,
    playPocketDrop
  };
})();
")

(defparameter *cr-transport-js* "
const CaromTransport = (function() {
  let ws = null;
  let wsReady = false;
  let seqId = 1;
  const pendingWs = new Map();

  function parseSignalsFromSse(text) {
    if (!text) return null;
    const lines = text.split(String.fromCharCode(10));
    let last = null;
    for (let i = 0; i < lines.length; i++) {
      const ln = lines[i].trim();
      if (ln.indexOf('data: signals ') === 0) {
        try {
          const obj = JSON.parse(ln.slice(14));
          if (obj && obj.caromReply !== undefined) last = obj.caromReply;
        } catch (e) {}
      }
    }
    return last;
  }

  function initWebSocket() {
    const url = window.CAROM_WS_URL;
    if (!url || typeof WebSocket === 'undefined') return;
    try {
      ws = new WebSocket(url);
      ws.onopen = () => { wsReady = true; };
      ws.onclose = () => { wsReady = false; ws = null; };
      ws.onerror = () => { wsReady = false; };
      ws.onmessage = (ev) => {
        try {
          const msg = JSON.parse(ev.data);
          if (msg.reqId && pendingWs.has(msg.reqId)) {
            const p = pendingWs.get(msg.reqId);
            pendingWs.delete(msg.reqId);
            p.resolve(msg.reply || msg);
          } else if (msg.state && typeof window.caromOnState === 'function') {
            window.caromOnState(msg.state);
          }
        } catch (e) {}
      };
    } catch (e) { wsReady = false; }
  }

  async function callAction(fnName, payload) {
    const body = Object.assign({ reqId: seqId++ }, payload || {});
    if (ws && wsReady) {
      return new Promise((resolve, reject) => {
        const id = body.reqId;
        pendingWs.set(id, { resolve, reject });
        setTimeout(() => {
          if (pendingWs.has(id)) {
            pendingWs.delete(id);
            reject(new Error('WebSocket timeout'));
          }
        }, 8000);
        ws.send(JSON.stringify({ fn: fnName, payload: body }));
      }).catch(() => postGdlAction(fnName, body));
    }
    return postGdlAction(fnName, body);
  }

  async function postGdlAction(fnName, body) {
    const iid = (typeof window.gdliid !== 'undefined' && window.gdliid) ? window.gdliid : '';
    if (!iid) return { ok: false, error: 'Session not ready' };
    const url = '/gdlAction?iid=' + encodeURIComponent(iid) + '&fn=' + encodeURIComponent(fnName);
    const resp = await fetch(url, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(body)
    });
    if (resp.status === 204) return { ok: true };
    if (!resp.ok) return { ok: false, error: 'HTTP ' + resp.status };
    const text = await resp.text();
    const reply = parseSignalsFromSse(text);
    return reply || { ok: true };
  }

  return {
    init: initWebSocket,
    callAction,
    getState: () => callAction('api-state', {}),
    shoot: (shot) => callAction('api-shoot', shot),
    placeBall: (x, y) => callAction('api-place-ball', { x, y }),
    sendPose: (pose) => callAction('api-pose', pose),
    aiStep: (seenSeq) => callAction('api-ai-step', { shotSeq: seenSeq }),
    newGame: (mode) => callAction('api-new-game', { mode })
  };
})();
")

(defparameter *cr-2d-js* "
const Carom2DView = (function() {
  const BALL_COLORS = {
    0: '#faf8f0', 1: '#eab308', 2: '#2563eb', 3: '#dc2626', 4: '#7c3aed',
    5: '#ea580c', 6: '#15803d', 7: '#7f1d1d', 8: '#18181b',
    9: '#eab308', 10: '#2563eb', 11: '#dc2626', 12: '#7c3aed',
    13: '#ea580c', 14: '#15803d', 15: '#7f1d1d'
  };
  let canvas = null;
  let ctx = null;
  let dragMode = null; // 'aim' | 'pull' | 'place'
  let pullDist = 0;

  function metrics() {
    if (!canvas) return null;
    const w = canvas.width;
    const h = canvas.height;
    const pad = Math.min(w, h) * 0.085;
    const scale = Math.min((w - 2 * pad) / 2.54, (h - 2 * pad) / 1.27);
    return { w, h, cx: w * 0.5, cy: h * 0.5, scale };
  }

  function toCanvas(x, y, m) {
    return [m.cx + x * m.scale, m.cy - y * m.scale];
  }

  function toTable(px, py, m) {
    return [(px - m.cx) / m.scale, -(py - m.cy) / m.scale];
  }

  function resize() {
    if (!canvas) return;
    const rect = canvas.getBoundingClientRect();
    if (rect.width < 10 || rect.height < 10) return;
    const dpr = Math.min(window.devicePixelRatio || 1, 2);
    const nw = Math.round(rect.width * dpr);
    const nh = Math.round(rect.height * dpr);
    if (canvas.width !== nw || canvas.height !== nh) {
      canvas.width = nw;
      canvas.height = nh;
    }
  }

  function computeAimRaycast(balls, aimAngle, r) {
    const cue = balls.find(b => b.id === 0 && b.active);
    if (!cue) return null;
    const dx = Math.cos(aimAngle);
    const dy = Math.sin(aimAngle);
    const hl = 1.27 - r;
    const hw = 0.635 - r;
    let bestT = 10.0;
    let hitBall = null;
    // Ray-rail intersection
    if (dx > 1e-6) bestT = Math.min(bestT, (hl - cue.x) / dx);
    if (dx < -1e-6) bestT = Math.min(bestT, (-hl - cue.x) / dx);
    if (dy > 1e-6) bestT = Math.min(bestT, (hw - cue.y) / dy);
    if (dy < -1e-6) bestT = Math.min(bestT, (-hw - cue.y) / dy);
    // Ray-ball intersection (swept radius 2*r)
    const R2 = (2 * r) * (2 * r);
    for (let i = 0; i < balls.length; i++) {
      const b = balls[i];
      if (!b.active || b.id === 0) continue;
      const ocx = b.x - cue.x;
      const ocy = b.y - cue.y;
      const proj = ocx * dx + ocy * dy;
      if (proj <= 0) continue;
      const d2 = ocx * ocx + ocy * ocy - proj * proj;
      if (d2 < R2) {
        const thc = Math.sqrt(R2 - d2);
        const tHit = proj - thc;
        if (tHit > 0.001 && tHit < bestT) {
          bestT = tHit;
          hitBall = b;
        }
      }
    }
    const gx = cue.x + dx * bestT;
    const gy = cue.y + dy * bestT;
    let objDir = null;
    if (hitBall) {
      const nx = hitBall.x - gx;
      const ny = hitBall.y - gy;
      const nl = Math.hypot(nx, ny) || 1;
      objDir = [nx / nl, ny / nl];
    }
    return { cue, gx, gy, hitBall, objDir, dx, dy };
  }

  function drawBall(x, y, id, rPx) {
    const col = BALL_COLORS[id] || '#ccc';
    const isStripe = id >= 9;
    // Soft shadow
    ctx.beginPath();
    ctx.arc(x + rPx * 0.14, y + rPx * 0.16, rPx * 1.02, 0, Math.PI * 2);
    ctx.fillStyle = 'rgba(0,0,0,0.35)';
    ctx.fill();

    ctx.save();
    ctx.beginPath();
    ctx.arc(x, y, rPx, 0, Math.PI * 2);
    ctx.clip();

    if (isStripe) {
      ctx.fillStyle = '#faf8f0';
      ctx.fillRect(x - rPx, y - rPx, rPx * 2, rPx * 2);
      ctx.fillStyle = col;
      ctx.fillRect(x - rPx, y - rPx * 0.52, rPx * 2, rPx * 1.04);
    } else {
      ctx.fillStyle = col;
      ctx.fillRect(x - rPx, y - rPx, rPx * 2, rPx * 2);
    }

    if (id > 0) {
      ctx.beginPath();
      ctx.arc(x, y, rPx * 0.44, 0, Math.PI * 2);
      ctx.fillStyle = '#faf8f0';
      ctx.fill();
      ctx.fillStyle = '#111827';
      ctx.font = 'bold ' + Math.max(8, Math.round(rPx * 0.72)) + 'px system-ui, sans-serif';
      ctx.textAlign = 'center';
      ctx.textBaseline = 'middle';
      ctx.fillText(String(id), x, y + 0.5);
    }

    // Specular highlight
    const grad = ctx.createRadialGradient(
      x - rPx * 0.32, y - rPx * 0.34, rPx * 0.08,
      x, y, rPx
    );
    grad.addColorStop(0, 'rgba(255,255,255,0.55)');
    grad.addColorStop(0.45, 'rgba(255,255,255,0.0)');
    grad.addColorStop(1, 'rgba(0,0,0,0.28)');
    ctx.fillStyle = grad;
    ctx.fillRect(x - rPx, y - rPx, rPx * 2, rPx * 2);
    ctx.restore();
  }

  function render(appState) {
    if (!canvas || !ctx || !appState) return;
    resize();
    const m = metrics();
    if (!m) return;
    const s = m.scale;
    const tw = 2.54 * s;
    const th = 1.27 * s;
    const rail = 0.085 * s;
    const r = (appState.dimensions && appState.dimensions.ballRadius) || 0.0285;
    const rPx = Math.max(4, r * s);

    ctx.clearRect(0, 0, m.w, m.h);
    // Warm room backdrop
    ctx.fillStyle = '#1d1410';
    ctx.fillRect(0, 0, m.w, m.h);

    // Outer walnut frame
    const rx = m.cx - tw * 0.5 - rail;
    const ry = m.cy - th * 0.5 - rail;
    const rw = tw + rail * 2;
    const rh = th + rail * 2;
    ctx.fillStyle = '#4a2c1a';
    ctx.beginPath();
    if (ctx.roundRect) ctx.roundRect(rx, ry, rw, rh, 14);
    else ctx.rect(rx, ry, rw, rh);  // Safari before 16 has no roundRect
    ctx.fill();
    ctx.strokeStyle = '#b8860b';
    ctx.lineWidth = 2;
    ctx.stroke();

    // Inner rail lip
    ctx.fillStyle = '#0f3d23';
    ctx.fillRect(m.cx - tw * 0.5 - 4, m.cy - th * 0.5 - 4, tw + 8, th + 8);

    // Tournament green baize
    const feltGrad = ctx.createRadialGradient(m.cx, m.cy, tw * 0.05, m.cx, m.cy, tw * 0.72);
    feltGrad.addColorStop(0, '#1f7a49');
    feltGrad.addColorStop(1, '#12502f');
    ctx.fillStyle = feltGrad;
    ctx.fillRect(m.cx - tw * 0.5, m.cy - th * 0.5, tw, th);

    // Head string & spots
    const hsX = m.cx - 0.635 * s;
    ctx.strokeStyle = 'rgba(255,255,255,0.22)';
    ctx.lineWidth = 1.2;
    ctx.beginPath();
    ctx.moveTo(hsX, m.cy - th * 0.5);
    ctx.lineTo(hsX, m.cy + th * 0.5);
    ctx.stroke();

    [[hsX, m.cy], [m.cx + 0.635 * s, m.cy]].forEach(([sx, sy]) => {
      ctx.beginPath();
      ctx.arc(sx, sy, 3.2, 0, Math.PI * 2);
      ctx.fillStyle = 'rgba(255,255,255,0.45)';
      ctx.fill();
    });

    // Brass rail diamond sights
    ctx.fillStyle = '#d4af37';
    [-0.9525, -0.635, -0.3175, 0.3175, 0.635, 0.9525].forEach(dx => {
      const sx = m.cx + dx * s;
      [m.cy - th * 0.5 - rail * 0.48, m.cy + th * 0.5 + rail * 0.48].forEach(sy => {
        ctx.beginPath(); ctx.arc(sx, sy, 2.8, 0, Math.PI * 2); ctx.fill();
      });
    });
    [-0.3175, 0, 0.3175].forEach(dy => {
      const sy = m.cy - dy * s;
      [m.cx - tw * 0.5 - rail * 0.48, m.cx + tw * 0.5 + rail * 0.48].forEach(sx => {
        ctx.beginPath(); ctx.arc(sx, sy, 2.8, 0, Math.PI * 2); ctx.fill();
      });
    });

    // 6 pockets
    const pockets = appState.pockets || [];
    pockets.forEach(pk => {
      const [px, py] = toCanvas(pk.x, pk.y, m);
      const pr = (pk.r || 0.055) * s;
      ctx.beginPath();
      ctx.arc(px, py, pr * 1.15, 0, Math.PI * 2);
      ctx.fillStyle = '#9a7122';
      ctx.fill();
      ctx.beginPath();
      ctx.arc(px, py, pr, 0, Math.PI * 2);
      ctx.fillStyle = '#09090b';
      ctx.fill();
    });

    const balls = appState.renderBalls || appState.balls || [];
    const canAim = appState.canShoot && !appState.animating;

    // Aim raycast + phantom ghost ball
    if (canAim) {
      const ray = computeAimRaycast(balls, appState.aimAngle, r);
      if (ray) {
        const [cx0, cy0] = toCanvas(ray.cue.x, ray.cue.y, m);
        const [gx0, gy0] = toCanvas(ray.gx, ray.gy, m);
        ctx.save();
        ctx.setLineDash([6, 6]);
        ctx.strokeStyle = 'rgba(255, 248, 220, 0.78)';
        ctx.lineWidth = 1.8;
        ctx.beginPath(); ctx.moveTo(cx0, cy0); ctx.lineTo(gx0, gy0); ctx.stroke();
        ctx.setLineDash([]);

        // Phantom ghost ball
        ctx.beginPath();
        ctx.arc(gx0, gy0, rPx, 0, Math.PI * 2);
        ctx.strokeStyle = 'rgba(251, 191, 36, 0.85)';
        ctx.lineWidth = 1.6;
        ctx.stroke();

        // Object ball target vector
        if (ray.hitBall && ray.objDir) {
          const [tx0, ty0] = toCanvas(ray.hitBall.x, ray.hitBall.y, m);
          const [tx1, ty1] = toCanvas(
            ray.hitBall.x + ray.objDir[0] * 0.28,
            ray.hitBall.y + ray.objDir[1] * 0.28, m
          );
          ctx.strokeStyle = 'rgba(251, 191, 36, 0.9)';
          ctx.lineWidth = 2.0;
          ctx.beginPath(); ctx.moveTo(tx0, ty0); ctx.lineTo(tx1, ty1); ctx.stroke();
        }

        // Cue stick behind cue ball
        const pull = (dragMode === 'pull' ? pullDist : 0) + 0.045;
        const tipDist = r + pull;
        const buttDist = tipDist + 1.25;
        const [sx0, sy0] = toCanvas(ray.cue.x - ray.dx * tipDist, ray.cue.y - ray.dy * tipDist, m);
        const [sx1, sy1] = toCanvas(ray.cue.x - ray.dx * buttDist, ray.cue.y - ray.dy * buttDist, m);
        ctx.lineCap = 'round';
        ctx.strokeStyle = '#d4a373';
        ctx.lineWidth = Math.max(4, rPx * 0.45);
        ctx.beginPath(); ctx.moveTo(sx0, sy0); ctx.lineTo(sx1, sy1); ctx.stroke();
        ctx.strokeStyle = '#3e2723';
        ctx.lineWidth = Math.max(5, rPx * 0.56);
        const [mx, my] = toCanvas(ray.cue.x - ray.dx * (tipDist + 0.68), ray.cue.y - ray.dy * (tipDist + 0.68), m);
        ctx.beginPath(); ctx.moveTo(mx, my); ctx.lineTo(sx1, sy1); ctx.stroke();
        ctx.restore();
      }
    }

    // Remote multiplayer aim overlays
    (appState.remotePoses || []).forEach(rp => {
      if (rp.aiming && rp.cueOrigin && rp.cueDir) {
        const [ox, oy] = toCanvas(rp.cueOrigin[0], -rp.cueOrigin[2], m);
        const [ex, ey] = toCanvas(rp.cueOrigin[0] + rp.cueDir[0] * 0.55, -(rp.cueOrigin[2] + rp.cueDir[2] * 0.55), m);
        ctx.save();
        ctx.strokeStyle = 'rgba(56, 189, 248, 0.65)';
        ctx.setLineDash([4, 4]);
        ctx.lineWidth = 1.6;
        ctx.beginPath(); ctx.moveTo(ox, oy); ctx.lineTo(ex, ey); ctx.stroke();
        ctx.fillStyle = 'rgba(56, 189, 248, 0.9)';
        ctx.font = 'bold 11px system-ui, sans-serif';
        ctx.fillText(rp.name || 'Player', ox + 8, oy - 8);
        ctx.restore();
      }
    });

    // Balls
    balls.forEach(b => {
      if (!b.active) return;
      const [bx, by] = toCanvas(b.x, b.y, m);
      drawBall(bx, by, b.id, rPx);
    });

    // Ball-in-hand cue highlight ring
    if (appState.ballInHand && canAim) {
      const cue = balls.find(b => b.id === 0 && b.active);
      if (cue) {
        const [bx, by] = toCanvas(cue.x, cue.y, m);
        ctx.beginPath();
        ctx.arc(bx, by, rPx * 1.45, 0, Math.PI * 2);
        ctx.strokeStyle = '#fbbf24';
        ctx.lineWidth = 2;
        ctx.stroke();
      }
    }
  }

  function bind(el, callbacks) {
    canvas = el;
    ctx = canvas ? canvas.getContext('2d') : null;
    if (!canvas || !ctx) return;

    function pointerPos(ev) {
      const rect = canvas.getBoundingClientRect();
      const dpr = canvas.width / Math.max(1, rect.width);
      const px = (ev.clientX - rect.left) * dpr;
      const py = (ev.clientY - rect.top) * dpr;
      const m = metrics();
      return toTable(px, py, m);
    }

    canvas.addEventListener('pointerdown', (ev) => {
      CaromAudio.unlock();
      const st = callbacks.getState();
      if (!st || !st.canShoot || st.animating) return;
      const [tx, ty] = pointerPos(ev);
      const cue = (st.balls || []).find(b => b.id === 0 && b.active);
      if (!cue) return;
      const distCue = Math.hypot(tx - cue.x, ty - cue.y);
      if (st.ballInHand && distCue < 0.09) {
        dragMode = 'place';
      } else if (ev.shiftKey || distCue < 0.12) {
        dragMode = 'pull';
        pullDist = 0;
      } else {
        dragMode = 'aim';
        callbacks.setAim(Math.atan2(ty - cue.y, tx - cue.x));
      }
      canvas.setPointerCapture(ev.pointerId);
    });

    canvas.addEventListener('pointermove', (ev) => {
      const st = callbacks.getState();
      if (!st) return;
      const [tx, ty] = pointerPos(ev);
      callbacks.onCursorTable(tx, ty);
      if (!dragMode || !st.canShoot || st.animating) return;
      const cue = (st.balls || []).find(b => b.id === 0 && b.active);
      if (!cue) return;
      if (dragMode === 'aim') {
        callbacks.setAim(Math.atan2(ty - cue.y, tx - cue.x));
      } else if (dragMode === 'pull') {
        const dx = Math.cos(st.aimAngle);
        const dy = Math.sin(st.aimAngle);
        const back = -((tx - cue.x) * dx + (ty - cue.y) * dy);
        pullDist = Math.max(0, Math.min(0.45, back));
        if (pullDist > 0.02) {
          const pwr = Math.min(1.0, Math.max(0.08, pullDist / 0.40));
          callbacks.setPower(pwr);
        }
      } else if (dragMode === 'place') {
        callbacks.previewCuePlace(tx, ty);
      }
    });

    canvas.addEventListener('pointerup', (ev) => {
      if (!dragMode) return;
      const mode = dragMode;
      const pulled = pullDist;
      dragMode = null;
      pullDist = 0;
      const [tx, ty] = pointerPos(ev);
      if (mode === 'place') {
        callbacks.commitCuePlace(tx, ty);
      } else if (mode === 'pull' && pulled > 0.05) {
        callbacks.shoot();
      }
    });
  }

  return { bind, render, resize };
})();
")

(defparameter *cr-3d-js* "
const Carom3DView = (function() {
  let canvas = null;
  let gl = null;
  let prog = null;
  let uLoc = {};
  let meshes = {};
  let textures = {};
  let ballQuats = {};
  let prevBallPos = {};
  let glOk = false;
  let lastError = '';

  // Orbit camera state
  const cam = { yaw: -Math.PI * 0.5, pitch: 0.48, dist: 2.35, tx: 0, ty: 0.78, tz: 0 };
  let orbitDrag = null;
  let cursorTablePos = [0, 0];
  let cursorAimActive = false;

  // WebXR state
  const xr = {
    supported: false,
    session: null,
    refSpace: null,
    hzPref: 'auto',
    supportedRates: null,
    targetRate: null,
    actualRate: null,
    rig: { x: -1.85, y: 0, z: 0, yaw: -Math.PI * 0.5 },
    tableTf: { x: 0, y: 0, z: 0, yaw: 0 },
    snapCooldown: false,
    teleportArc: null,
    dualGripPrev: null,
    bridgeLocked: false,
    bridgeSnapped: false,
    lockedBridgePos: null,
    lockedDir: null,
    prevRearProj: null,
    lockedRearProj0: null,
    strokeOffset: 0,
    strokeMinOffset: 0,
    smoothVStroke: 0,
    oneHand: { active: false, canceled: false, rTrigPrev: false, lockedAngle: 0, lockedDir3: [1, 0, 0], startHandPos: null, power: 0.35, holdTime: 0 },
    pointerRay: null,
    showPlacard: true,
    placardBtnPrev: false,
    gripSpinPrev: false,
    dualGripUsed: false,
    spinTouched: false,
    lastCueOrigin: null,
    lastCueDir: null,
    prevFrameTime: 0,
    strokeCooldownUntil: 0,
    hands: { left: null, right: null }
  };

  // Smoothed remote multiplayer avatars
  const smoothedAvatars = new Map();
  let lastFrameTs = 0;
  let fpsCount = 0;
  let fpsLast = 0;
  let currentFps = 0;

  // ---- Minimal Mat4 / Vec3 / Quat Math ----
  function v3Sub(a, b) { return [a[0]-b[0], a[1]-b[1], a[2]-b[2]]; }
  function v3Add(a, b) { return [a[0]+b[0], a[1]+b[1], a[2]+b[2]]; }
  function v3Scale(a, s) { return [a[0]*s, a[1]*s, a[2]*s]; }
  function v3Dot(a, b) { return a[0]*b[0] + a[1]*b[1] + a[2]*b[2]; }
  function v3Cross(a, b) { return [a[1]*b[2]-a[2]*b[1], a[2]*b[0]-a[0]*b[2], a[0]*b[1]-a[1]*b[0]]; }
  function v3Len(a) { return Math.hypot(a[0], a[1], a[2]); }
  function v3Norm(a) { const l = v3Len(a); return l > 1e-7 ? [a[0]/l, a[1]/l, a[2]/l] : [0,0,-1]; }
  function v3Lerp(a, b, t) { return [a[0]+(b[0]-a[0])*t, a[1]+(b[1]-a[1])*t, a[2]+(b[2]-a[2])*t]; }
  function v3RotQ(q, v) {
    const [qx, qy, qz, qw] = q;
    const [vx, vy, vz] = v;
    const tx = 2 * (qy * vz - qz * vy);
    const ty = 2 * (qz * vx - qx * vz);
    const tz = 2 * (qx * vy - qy * vx);
    return [
      vx + qw * tx + (qy * tz - qz * ty),
      vy + qw * ty + (qz * tx - qx * tz),
      vz + qw * tz + (qx * ty - qy * tx)
    ];
  }
  function pulseHaptic(handIn, intensity, durationMs) {
    try {
      if (handIn && handIn.gp && handIn.gp.hapticActuators && handIn.gp.hapticActuators[0]) {
        handIn.gp.hapticActuators[0].pulse(intensity, durationMs);
      }
    } catch (e) {}
  }

  function qNlerp(a, b, t) {
    let dot = a[0]*b[0] + a[1]*b[1] + a[2]*b[2] + a[3]*b[3];
    const s = dot < 0 ? -1 : 1;
    const r = [a[0]+(b[0]*s-a[0])*t, a[1]+(b[1]*s-a[1])*t, a[2]+(b[2]*s-a[2])*t, a[3]+(b[3]*s-a[3])*t];
    const l = Math.hypot(r[0], r[1], r[2], r[3]) || 1;
    return [r[0]/l, r[1]/l, r[2]/l, r[3]/l];
  }

  function qMul(a, b) {
    return [
      a[3]*b[0] + a[0]*b[3] + a[1]*b[2] - a[2]*b[1],
      a[3]*b[1] - a[0]*b[2] + a[1]*b[3] + a[2]*b[0],
      a[3]*b[2] + a[0]*b[1] - a[1]*b[0] + a[2]*b[3],
      a[3]*b[3] - a[0]*b[0] - a[1]*b[1] - a[2]*b[2]
    ];
  }

  function qFromAxisAngle(ax, ay, az, ang) {
    const h = ang * 0.5;
    const s = Math.sin(h);
    return [ax * s, ay * s, az * s, Math.cos(h)];
  }

  function m4Ident() {
    return new Float32Array([1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,0,1]);
  }

  function m4Mul(a, b) {
    const out = new Float32Array(16);
    for (let c = 0; c < 4; c++) {
      for (let r = 0; r < 4; r++) {
        out[c*4 + r] =
          a[0*4 + r]*b[c*4 + 0] +
          a[1*4 + r]*b[c*4 + 1] +
          a[2*4 + r]*b[c*4 + 2] +
          a[3*4 + r]*b[c*4 + 3];
      }
    }
    return out;
  }

  function m4Persp(fovy, aspect, near, far) {
    const f = 1.0 / Math.tan(fovy * 0.5);
    const nf = 1.0 / (near - far);
    return new Float32Array([
      f/aspect, 0, 0, 0,
      0, f, 0, 0,
      0, 0, (far+near)*nf, -1,
      0, 0, (2*far*near)*nf, 0
    ]);
  }

  function m4LookAt(eye, center, up) {
    const f = v3Norm(v3Sub(center, eye));
    const s = v3Norm(v3Cross(f, up));
    const u = v3Cross(s, f);
    return new Float32Array([
      s[0], u[0], -f[0], 0,
      s[1], u[1], -f[1], 0,
      s[2], u[2], -f[2], 0,
      -v3Dot(s, eye), -v3Dot(u, eye), v3Dot(f, eye), 1
    ]);
  }

  function m4TRS(pos, quat, scale) {
    const [x,y,z] = pos;
    const [qx,qy,qz,qw] = quat || [0,0,0,1];
    const [sx,sy,sz] = scale || [1,1,1];
    const x2=qx+qx, y2=qy+qy, z2=qz+qz;
    const xx=qx*x2, xy=qx*y2, xz=qx*z2;
    const yy=qy*y2, yz=qy*z2, zz=qz*z2;
    const wx=qw*x2, wy=qw*y2, wz=qw*z2;
    return new Float32Array([
      (1-(yy+zz))*sx, (xy+wz)*sx, (xz-wy)*sx, 0,
      (xy-wz)*sy, (1-(xx+zz))*sy, (yz+wx)*sy, 0,
      (xz+wy)*sz, (yz-wx)*sz, (1-(xx+yy))*sz, 0,
      x, y, z, 1
    ]);
  }

  function m4Normal3(m) {
    const a00=m[0],a01=m[1],a02=m[2], a10=m[4],a11=m[5],a12=m[6], a20=m[8],a21=m[9],a22=m[10];
    const b01 = a22*a11 - a12*a21;
    const b11 = -a22*a10 + a12*a20;
    const b21 = a21*a10 - a11*a20;
    let det = a00*b01 + a01*b11 + a02*b21;
    if (Math.abs(det) < 1e-8) return new Float32Array([1,0,0, 0,1,0, 0,0,1]);
    det = 1.0 / det;
    return new Float32Array([
      b01*det, b11*det, b21*det,
      (-a22*a01 + a02*a21)*det, (a22*a00 - a02*a20)*det, (-a21*a00 + a01*a20)*det,
      (a12*a01 - a02*a11)*det, (-a12*a00 + a02*a10)*det, (a11*a00 - a01*a10)*det
    ]);
  }

  function m4Invert(m) {
    const inv = new Float32Array(16);
    inv[0]=m[5]*m[10]*m[15]-m[5]*m[11]*m[14]-m[9]*m[6]*m[15]+m[9]*m[7]*m[14]+m[13]*m[6]*m[11]-m[13]*m[7]*m[10];
    inv[4]=-m[4]*m[10]*m[15]+m[4]*m[11]*m[14]+m[8]*m[6]*m[15]-m[8]*m[7]*m[14]-m[12]*m[6]*m[11]+m[12]*m[7]*m[10];
    inv[8]=m[4]*m[9]*m[15]-m[4]*m[11]*m[13]-m[8]*m[5]*m[15]+m[8]*m[7]*m[13]+m[12]*m[5]*m[11]-m[12]*m[7]*m[9];
    inv[12]=-m[4]*m[9]*m[14]+m[4]*m[10]*m[13]+m[8]*m[5]*m[14]-m[8]*m[6]*m[13]-m[12]*m[5]*m[10]+m[12]*m[6]*m[9];
    inv[1]=-m[1]*m[10]*m[15]+m[1]*m[11]*m[14]+m[9]*m[2]*m[15]-m[9]*m[3]*m[14]-m[13]*m[2]*m[11]+m[13]*m[3]*m[10];
    inv[5]=m[0]*m[10]*m[15]-m[0]*m[11]*m[14]-m[8]*m[2]*m[15]+m[8]*m[3]*m[14]+m[12]*m[2]*m[11]-m[12]*m[3]*m[10];
    inv[9]=-m[0]*m[9]*m[15]+m[0]*m[11]*m[13]+m[8]*m[1]*m[15]-m[8]*m[3]*m[13]-m[12]*m[1]*m[11]+m[12]*m[3]*m[9];
    inv[13]=m[0]*m[9]*m[14]-m[0]*m[10]*m[13]-m[8]*m[1]*m[14]+m[8]*m[2]*m[13]+m[12]*m[1]*m[10]-m[12]*m[2]*m[9];
    inv[2]=m[1]*m[6]*m[15]-m[1]*m[7]*m[14]-m[5]*m[2]*m[15]+m[5]*m[3]*m[14]+m[13]*m[2]*m[7]-m[13]*m[3]*m[6];
    inv[6]=-m[0]*m[6]*m[15]+m[0]*m[7]*m[14]+m[4]*m[2]*m[15]-m[4]*m[3]*m[14]-m[12]*m[2]*m[7]+m[12]*m[3]*m[6];
    inv[10]=m[0]*m[5]*m[15]-m[0]*m[7]*m[13]-m[4]*m[1]*m[15]+m[4]*m[3]*m[13]+m[12]*m[1]*m[7]-m[12]*m[3]*m[5];
    inv[14]=-m[0]*m[5]*m[14]+m[0]*m[6]*m[13]+m[4]*m[1]*m[14]-m[4]*m[2]*m[13]-m[12]*m[1]*m[6]+m[12]*m[2]*m[5];
    inv[3]=-m[1]*m[6]*m[11]+m[1]*m[7]*m[10]+m[5]*m[2]*m[11]-m[5]*m[3]*m[10]-m[9]*m[2]*m[7]+m[9]*m[3]*m[6];
    inv[7]=m[0]*m[6]*m[11]-m[0]*m[7]*m[10]-m[4]*m[2]*m[11]+m[4]*m[3]*m[10]+m[8]*m[2]*m[7]-m[8]*m[3]*m[6];
    inv[11]=-m[0]*m[5]*m[11]+m[0]*m[7]*m[9]+m[4]*m[1]*m[11]-m[4]*m[3]*m[9]-m[8]*m[1]*m[7]+m[8]*m[3]*m[5];
    inv[15]=m[0]*m[5]*m[10]-m[0]*m[6]*m[9]-m[4]*m[1]*m[10]+m[4]*m[2]*m[9]+m[8]*m[1]*m[6]-m[8]*m[2]*m[5];
    let det = m[0]*inv[0]+m[1]*inv[4]+m[2]*inv[8]+m[3]*inv[12];
    if (Math.abs(det) < 1e-8) return null;
    det = 1.0 / det;
    for (let i = 0; i < 16; i++) inv[i] *= det;
    return inv;
  }

  function quatFromDir(dir) {
    // Rotate +Y axis onto unit dir
    const d = v3Norm(dir);
    const up = [0, 1, 0];
    const dot = v3Dot(up, d);
    if (dot > 0.9999) return [0, 0, 0, 1];
    if (dot < -0.9999) return [1, 0, 0, 0];
    const c = v3Cross(up, d);
    const q = [c[0], c[1], c[2], 1 + dot];
    const l = Math.hypot(q[0], q[1], q[2], q[3]) || 1;
    return [q[0]/l, q[1]/l, q[2]/l, q[3]/l];
  }

  // ---- Geometry Builders ----
  function uploadMesh(pos, norm, uv, idx) {
    const vao = gl.createVertexArray();
    gl.bindVertexArray(vao);
    const bp = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, bp);
    gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(pos), gl.STATIC_DRAW);
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 0, 0);

    const bn = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, bn);
    gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(norm), gl.STATIC_DRAW);
    gl.enableVertexAttribArray(1);
    gl.vertexAttribPointer(1, 3, gl.FLOAT, false, 0, 0);

    const bu = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, bu);
    gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(uv), gl.STATIC_DRAW);
    gl.enableVertexAttribArray(2);
    gl.vertexAttribPointer(2, 2, gl.FLOAT, false, 0, 0);

    const bi = gl.createBuffer();
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, bi);
    gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, new Uint16Array(idx), gl.STATIC_DRAW);
    gl.bindVertexArray(null);
    return { vao, count: idx.length };
  }

  function makeBox() {
    const faces = [
      [[0,0,1], [-0.5,-0.5,0.5], [0.5,-0.5,0.5], [0.5,0.5,0.5], [-0.5,0.5,0.5]],
      [[0,0,-1], [0.5,-0.5,-0.5], [-0.5,-0.5,-0.5], [-0.5,0.5,-0.5], [0.5,0.5,-0.5]],
      [[0,1,0], [-0.5,0.5,0.5], [0.5,0.5,0.5], [0.5,0.5,-0.5], [-0.5,0.5,-0.5]],
      [[0,-1,0], [-0.5,-0.5,-0.5], [0.5,-0.5,-0.5], [0.5,-0.5,0.5], [-0.5,-0.5,0.5]],
      [[1,0,0], [0.5,-0.5,0.5], [0.5,-0.5,-0.5], [0.5,0.5,-0.5], [0.5,0.5,0.5]],
      [[-1,0,0], [-0.5,-0.5,-0.5], [-0.5,-0.5,0.5], [-0.5,0.5,0.5], [-0.5,0.5,-0.5]]
    ];
    const p=[], n=[], u=[], idx=[];
    faces.forEach((f, fi) => {
      const nrm = f[0];
      for (let i=1; i<=4; i++) { p.push(...f[i]); n.push(...nrm); }
      u.push(0,0, 1,0, 1,1, 0,1);
      const b = fi * 4;
      idx.push(b, b+1, b+2, b, b+2, b+3);
    });
    return uploadMesh(p, n, u, idx);
  }

  function makeSphere(stacks, slices) {
    const p=[], n=[], u=[], idx=[];
    for (let i=0; i<=stacks; i++) {
      const v = i / stacks;
      const phi = v * Math.PI;
      for (let j=0; j<=slices; j++) {
        const uu = j / slices;
        const theta = uu * Math.PI * 2;
        const x = -Math.cos(theta) * Math.sin(phi);
        const y = Math.cos(phi);
        const z = Math.sin(theta) * Math.sin(phi);
        p.push(x, y, z); n.push(x, y, z); u.push(uu, v);
      }
    }
    for (let i=0; i<stacks; i++) {
      for (let j=0; j<slices; j++) {
        const a = i*(slices+1) + j;
        const b = a + slices + 1;
        idx.push(a, b, a+1, b, b+1, a+1);
      }
    }
    return uploadMesh(p, n, u, idx);
  }

  function makeCylinder(segs, rTop, rBot) {
    const p=[], n=[], u=[], idx=[];
    for (let i=0; i<=segs; i++) {
      const t = (i / segs) * Math.PI * 2;
      const ct = Math.cos(t), st = Math.sin(t);
      p.push(ct*rTop, 0.5, st*rTop); n.push(ct, 0, st); u.push(i/segs, 1);
      p.push(ct*rBot, -0.5, st*rBot); n.push(ct, 0, st); u.push(i/segs, 0);
    }
    for (let i=0; i<segs; i++) {
      const a = i*2;
      idx.push(a, a+1, a+2, a+1, a+3, a+2);
    }
    // Top cap
    const tc = p.length / 3;
    p.push(0, 0.5, 0); n.push(0, 1, 0); u.push(0.5, 0.5);
    for (let i=0; i<=segs; i++) {
      const t = (i/segs)*Math.PI*2;
      p.push(Math.cos(t)*rTop, 0.5, Math.sin(t)*rTop); n.push(0,1,0); u.push(0.5,0.5);
    }
    for (let i=0; i<segs; i++) idx.push(tc, tc+1+i+1, tc+1+i);
    return uploadMesh(p, n, u, idx);
  }

  // ---- Procedural Textures ----
  function uploadCanvasTex(c, clamp) {
    const t = gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D, t);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, c);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.LINEAR_MIPMAP_LINEAR);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.LINEAR);
    if (clamp) {
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
    }
    gl.generateMipmap(gl.TEXTURE_2D);
    return t;
  }

  function makeBallTexture(id) {
    const COLS = {
      0:'#faf8f0', 1:'#eab308', 2:'#2563eb', 3:'#dc2626', 4:'#7c3aed',
      5:'#ea580c', 6:'#15803d', 7:'#7f1d1d', 8:'#18181b',
      9:'#eab308', 10:'#2563eb', 11:'#dc2626', 12:'#7c3aed',
      13:'#ea580c', 14:'#15803d', 15:'#7f1d1d'
    };
    const c = document.createElement('canvas');
    c.width = 256; c.height = 128;
    const g = c.getContext('2d');
    if (id === 0) {
      g.fillStyle = '#fbf8ef';
      g.fillRect(0, 0, 256, 128);
      g.fillStyle = '#c81e1e';
      [[64,64],[192,64],[128,28],[128,100]].forEach(([px,py]) => {
        g.beginPath(); g.arc(px, py, 5, 0, Math.PI*2); g.fill();
      });
    } else if (id >= 9) {
      g.fillStyle = '#faf7ed';
      g.fillRect(0, 0, 256, 128);
      g.fillStyle = COLS[id];
      g.fillRect(0, 32, 256, 64);
    } else {
      g.fillStyle = COLS[id];
      g.fillRect(0, 0, 256, 128);
    }
    if (id > 0) {
      [64, 192].forEach(cx => {
        g.beginPath(); g.arc(cx, 64, 21, 0, Math.PI*2);
        g.fillStyle = '#faf7ed'; g.fill();
        g.fillStyle = '#111827';
        g.font = 'bold 24px system-ui, sans-serif';
        g.textAlign = 'center'; g.textBaseline = 'middle';
        g.fillText(String(id), cx, 65);
      });
    }
    return uploadCanvasTex(c, false);
  }

  function makeFeltTexture() {
    const c = document.createElement('canvas');
    c.width = 256; c.height = 128;
    const g = c.getContext('2d');
    const gr = g.createRadialGradient(128, 64, 10, 128, 64, 150);
    gr.addColorStop(0, '#1f7a49');
    gr.addColorStop(1, '#145532');
    g.fillStyle = gr;
    g.fillRect(0, 0, 256, 128);
    g.fillStyle = 'rgba(255,255,255,0.03)';
    for (let i = 0; i < 600; i++) {
      g.fillRect((i * 73) % 256, (i * 41) % 128, 2, 1);
    }
    // Head string
    g.strokeStyle = 'rgba(255,255,255,0.22)';
    g.lineWidth = 1.5;
    g.beginPath(); g.moveTo(64, 0); g.lineTo(64, 128); g.stroke();
    // Foot & head spots
    g.fillStyle = 'rgba(255,255,255,0.45)';
    [[64,64],[192,64]].forEach(([sx,sy]) => {
      g.beginPath(); g.arc(sx, sy, 2.5, 0, Math.PI*2); g.fill();
    });
    return uploadCanvasTex(c, true);
  }

  function makeWalnutTexture() {
    const c = document.createElement('canvas');
    c.width = 128; c.height = 128;
    const g = c.getContext('2d');
    g.fillStyle = '#4e2d1b';
    g.fillRect(0, 0, 128, 128);
    for (let y = 0; y < 128; y += 3) {
      g.fillStyle = (y % 6 === 0) ? 'rgba(30,14,6,0.28)' : 'rgba(110,64,34,0.18)';
      g.fillRect(0, y, 128, 2);
    }
    return uploadCanvasTex(c, false);
  }

  const nameplateCache = new Map();
  function getNameplateTexture(name, isTurn) {
    const key = name + '|' + (isTurn ? '1' : '0');
    if (nameplateCache.has(key)) return nameplateCache.get(key);
    const c = document.createElement('canvas');
    c.width = 256; c.height = 64;
    const g = c.getContext('2d');
    g.fillStyle = isTurn ? '#2b1f0e' : '#18181b';
    g.fillRect(0, 0, 256, 64);
    g.strokeStyle = isTurn ? '#fbbf24' : '#9ca3af';
    g.lineWidth = 5;
    g.strokeRect(3, 3, 250, 58);
    g.fillStyle = isTurn ? '#fef3c7' : '#f3f4f6';
    g.font = 'bold 26px system-ui, sans-serif';
    g.textAlign = 'center'; g.textBaseline = 'middle';
    g.fillText((name || 'Player').slice(0, 14), 128, 33);
    const t = uploadCanvasTex(c, true);
    nameplateCache.set(key, t);
    return t;
  }

  function getVrPlacardTexture() {
    if (textures.vrPlacard) return textures.vrPlacard;
    const c = document.createElement('canvas');
    c.width = 1024; c.height = 320;
    const g = c.getContext('2d');
    // Flip Y so canvas top maps to +Y on makeBox() with UNPACK_FLIP_Y_WEBGL = false
    g.translate(0, c.height);
    g.scale(1, -1);
    g.fillStyle = '#17120e';
    g.fillRect(0, 0, 1024, 320);
    g.strokeStyle = '#b48432';
    g.lineWidth = 6;
    g.strokeRect(8, 8, 1008, 304);
    g.fillStyle = '#fde68a';
    g.font = 'bold 30px system-ui, sans-serif';
    g.textAlign = 'left';
    g.textBaseline = 'middle';
    g.fillText('QUEST VR CONTROLS', 34, 48);
    g.fillStyle = '#d6d3d1';
    g.font = '22px system-ui, sans-serif';
    g.textAlign = 'right';
    g.fillText('Right A / Left X: Toggle Placard', 990, 48);
    g.strokeStyle = 'rgba(180,132,50,0.45)';
    g.lineWidth = 2;
    g.beginPath(); g.moveTo(34, 78); g.lineTo(990, 78); g.stroke();
    const lines = [
      'Right Trigger: Point, Hold & Release to Shoot   |   Right Grip or B: Cancel',
      'Left Trigger + Right Hand: 2-Hand Pool Stroke (auto-aligns near cue ball)',
      'Left Grip + Left Stick: Adjust English / Spin   |   Left Stick: Teleport',
      'Right Stick: Snap Turn   |   Both Grips: Move / Rotate Table'
    ];
    g.textAlign = 'left';
    g.fillStyle = '#f5f5f4';
    g.font = '24px system-ui, sans-serif';
    lines.forEach((ln, idx) => {
      g.fillText(ln, 34, 122 + idx * 48);
    });
    textures.vrPlacard = uploadCanvasTex(c, true);
    return textures.vrPlacard;
  }

  function initGL() {
    if (!canvas) return false;
    try {
      gl = canvas.getContext('webgl2', { antialias: true, alpha: false, xrCompatible: true });
      if (!gl) { lastError = 'WebGL2 unavailable'; return false; }

      const vsSrc = `#version 300 es
        layout(location=0) in vec3 aPos;
        layout(location=1) in vec3 aNorm;
        layout(location=2) in vec2 aUv;
        uniform mat4 uProj;
        uniform mat4 uView;
        uniform mat4 uModel;
        uniform mat3 uNormalMat;
        out vec3 vWorldPos;
        out vec3 vNorm;
        out vec2 vUv;
        void main() {
          vec4 wp = uModel * vec4(aPos, 1.0);
          vWorldPos = wp.xyz;
          vNorm = normalize(uNormalMat * aNorm);
          vUv = aUv;
          gl_Position = uProj * uView * wp;
        }`;

      const fsSrc = `#version 300 es
        precision highp float;
        in vec3 vWorldPos;
        in vec3 vNorm;
        in vec2 vUv;
        uniform vec4 uColor;
        uniform int uUseTex;
        uniform sampler2D uTex;
        uniform int uUnlit;
        uniform vec3 uCamPos;
        out vec4 fragColor;
        void main() {
          vec4 base = uColor;
          if (uUseTex == 1) {
            base *= texture(uTex, vUv);
          }
          if (uUnlit == 1) {
            fragColor = base;
            return;
          }
          vec3 N = normalize(vNorm);
          vec3 V = normalize(uCamPos - vWorldPos);
          vec3 L1 = normalize(vec3(0.0, 2.25, 0.0) - vWorldPos);
          vec3 L2 = normalize(vec3(1.5, 2.0, 1.6) - vWorldPos);
          float d1 = max(dot(N, L1), 0.0);
          float d2 = max(dot(N, L2), 0.0) * 0.35;
          vec3 H1 = normalize(L1 + V);
          float spec = pow(max(dot(N, H1), 0.0), 54.0) * 0.55;
          float fres = pow(1.0 - max(dot(N, V), 0.0), 3.0) * 0.16;
          float hemi = 0.28 + 0.14 * (N.y * 0.5 + 0.5);
          vec3 lit = base.rgb * (hemi + d1 * 0.78 + d2) + vec3(spec + fres);
          fragColor = vec4(lit, base.a);
        }`;

      function compile(type, src) {
        const s = gl.createShader(type);
        gl.shaderSource(s, src);
        gl.compileShader(s);
        if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) {
          throw new Error(gl.getShaderInfoLog(s) || 'Shader error');
        }
        return s;
      }

      const vs = compile(gl.VERTEX_SHADER, vsSrc);
      const fs = compile(gl.FRAGMENT_SHADER, fsSrc);
      prog = gl.createProgram();
      gl.attachShader(prog, vs);
      gl.attachShader(prog, fs);
      gl.linkProgram(prog);
      if (!gl.getProgramParameter(prog, gl.LINK_STATUS)) {
        throw new Error(gl.getProgramInfoLog(prog) || 'Program link error');
      }

      ['uProj','uView','uModel','uNormalMat','uColor','uUseTex','uTex','uUnlit','uCamPos'].forEach(n => {
        uLoc[n] = gl.getUniformLocation(prog, n);
      });

      meshes.box = makeBox();
      meshes.sphere = makeSphere(16, 24);
      meshes.cyl = makeCylinder(18, 0.5, 0.5);
      meshes.cue = makeCylinder(14, 0.25, 0.5);
      textures.felt = makeFeltTexture();
      textures.walnut = makeWalnutTexture();
      textures.balls = {};
      for (let id = 0; id <= 15; id++) textures.balls[id] = makeBallTexture(id);

      glOk = true;
      lastError = '';
      return true;
    } catch (e) {
      glOk = false;
      lastError = e.message || String(e);
      return false;
    }
  }

  function drawMesh(mesh, model, color, tex, unlit) {
    gl.bindVertexArray(mesh.vao);
    gl.uniformMatrix4fv(uLoc.uModel, false, model);
    gl.uniformMatrix3fv(uLoc.uNormalMat, false, m4Normal3(model));
    gl.uniform4fv(uLoc.uColor, color);
    gl.uniform1i(uLoc.uUnlit, unlit ? 1 : 0);
    if (tex) {
      gl.activeTexture(gl.TEXTURE0);
      gl.bindTexture(gl.TEXTURE_2D, tex);
      gl.uniform1i(uLoc.uTex, 0);
      gl.uniform1i(uLoc.uUseTex, 1);
    } else {
      gl.uniform1i(uLoc.uUseTex, 0);
    }
    gl.drawElements(gl.TRIANGLES, mesh.count, gl.UNSIGNED_SHORT, 0);
  }

  function updateBallRoll(balls) {
    const r = 0.0285;
    for (let i = 0; i < balls.length; i++) {
      const b = balls[i];
      if (!b.active) continue;
      const wx = b.x;
      const wz = -b.y;
      const prev = prevBallPos[b.id];
      if (!ballQuats[b.id]) ballQuats[b.id] = [0, 0, 0, 1];
      if (prev) {
        const dx = wx - prev[0];
        const dz = wz - prev[1];
        const dist = Math.hypot(dx, dz);
        if (dist > 1e-5) {
          const ax = dz / dist;
          const az = -dx / dist;
          const dq = qFromAxisAngle(ax, 0, az, dist / r);
          ballQuats[b.id] = qMul(dq, ballQuats[b.id]);
        }
      }
      prevBallPos[b.id] = [wx, wz];
    }
  }

  function renderTableAndBalls(appState, worldTfMat, dt) {
    const H = 0.76;
    const r = 0.0285;
    const tableM = (x, y, z, q, sx, sy, sz) => m4Mul(worldTfMat, m4TRS([x, y, z], q, [sx, sy, sz]));

    // Room floor
    drawMesh(meshes.box, tableM(0, -0.02, 0, null, 12.0, 0.04, 12.0), [0.14, 0.11, 0.09, 1], null, false);

    // Table legs & slate apron
    [[-1.08, -0.48], [1.08, -0.48], [-1.08, 0.48], [1.08, 0.48]].forEach(([lx, lz]) => {
      drawMesh(meshes.box, tableM(lx, H * 0.45, lz, null, 0.12, H * 0.9, 0.12), [0.34, 0.20, 0.12, 1], textures.walnut, false);
    });
    drawMesh(meshes.box, tableM(0, H - 0.068, 0, null, 2.66, 0.11, 1.39), [0.36, 0.21, 0.12, 1], textures.walnut, false);

    // Green baize slate surface
    drawMesh(meshes.box, tableM(0, H - 0.005, 0, null, 2.54, 0.01, 1.27), [1, 1, 1, 1], textures.felt, false);

    // 4 Walnut rails (bottom H - 0.015 overlaps apron top H - 0.013 cleanly, top stays H + 0.040)
    drawMesh(meshes.box, tableM(0, H + 0.0125, -0.695, null, 2.80, 0.055, 0.12), [0.55, 0.34, 0.20, 1], textures.walnut, false);
    drawMesh(meshes.box, tableM(0, H + 0.0125,  0.695, null, 2.80, 0.055, 0.12), [0.55, 0.34, 0.20, 1], textures.walnut, false);
    drawMesh(meshes.box, tableM(-1.33, H + 0.0125, 0, null, 0.12, 0.055, 1.27), [0.55, 0.34, 0.20, 1], textures.walnut, false);
    drawMesh(meshes.box, tableM( 1.33, H + 0.0125, 0, null, 0.12, 0.055, 1.27), [0.55, 0.34, 0.20, 1], textures.walnut, false);

    const brass = [0.85, 0.68, 0.24, 1];
    [[-1.33,-0.695],[1.33,-0.695],[-1.33,0.695],[1.33,0.695]].forEach(([cx,cz]) => {
      drawMesh(meshes.box, tableM(cx, H + 0.041, cz, null, 0.125, 0.006, 0.125), brass, null, false);
    });
    [-0.9525,-0.635,-0.3175,0.3175,0.635,0.9525].forEach(dx => {
      [-0.695, 0.695].forEach(dz => {
        drawMesh(meshes.box, tableM(dx, H + 0.041, dz, null, 0.014, 0.004, 0.014), brass, null, false);
      });
    });

    // 6 Leather/brass pockets (crisp positive clearances above felt H for Quest depth buffers)
    (appState.pockets || []).forEach(pk => {
      const px = pk.x, pz = -pk.y, pr = (pk.r || 0.055) * 2.0;
      drawMesh(meshes.cyl, tableM(px, H + 0.004, pz, null, pr * 1.15, 0.004, pr * 1.15), brass, null, false);
      drawMesh(meshes.cyl, tableM(px, H + 0.006, pz, null, pr * 0.96, 0.004, pr * 0.96), [0.05,0.05,0.06,1], null, true);
    });

    // Balls + contact shadows
    const balls = appState.renderBalls || appState.balls || [];
    updateBallRoll(balls);
    gl.enable(gl.BLEND);
    gl.blendFunc(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA);
    for (let i = 0; i < balls.length; i++) {
      const b = balls[i];
      if (!b.active) continue;
      drawMesh(meshes.cyl, tableM(b.x, H + 0.0025, -b.y, null, r*2.1, 0.002, r*2.1), [0,0,0,0.36], null, true);
    }
    gl.disable(gl.BLEND);

    for (let i = 0; i < balls.length; i++) {
      const b = balls[i];
      if (!b.active) continue;
      drawMesh(meshes.sphere, tableM(b.x, H + r, -b.y, ballQuats[b.id], r, r, r), [1,1,1,1], textures.balls[b.id] || null, false);
    }

    // Cue stick, aim raycast line, phantom cue ball, and English HUD
    if (appState.canShoot && !appState.animating) {
      const cue = balls.find(b => b.id === 0 && b.active);
      if (cue) {
        let dirX, dirZ;
        if (xr.session && xr.lockedDir && xr.bridgeLocked) {
          const d2 = v3Norm([xr.lockedDir[0], 0, xr.lockedDir[2]]);
          dirX = d2[0]; dirZ = d2[2];
        } else if (xr.session && xr.oneHand.active) {
          dirX = Math.cos(xr.oneHand.lockedAngle);
          dirZ = -Math.sin(xr.oneHand.lockedAngle);
        } else {
          dirX = Math.cos(appState.aimAngle);
          dirZ = -Math.sin(appState.aimAngle);
        }

        // Raycast onto balls/rails for aim line & ghost ball
        let bestT = 2.6;
        const dx = dirX, dy = -dirZ;
        const hl = 1.27 - r, hw = 0.635 - r;
        if (dx > 1e-6) bestT = Math.min(bestT, (hl - cue.x) / dx);
        if (dx < -1e-6) bestT = Math.min(bestT, (-hl - cue.x) / dx);
        if (dy > 1e-6) bestT = Math.min(bestT, (hw - cue.y) / dy);
        if (dy < -1e-6) bestT = Math.min(bestT, (-hw - cue.y) / dy);
        const R2 = (2*r)*(2*r);
        for (let i = 0; i < balls.length; i++) {
          const ob = balls[i];
          if (!ob.active || ob.id === 0) continue;
          const ocx = ob.x - cue.x, ocy = ob.y - cue.y;
          const proj = ocx*dx + ocy*dy;
          if (proj <= 0) continue;
          const d2 = ocx*ocx + ocy*ocy - proj*proj;
          if (d2 < R2) {
            const th = proj - Math.sqrt(R2 - d2);
            if (th > 0.001 && th < bestT) bestT = th;
          }
        }
        // Dotted aim raycast dots (clear H + 0.008 above felt)
        const dots = Math.min(28, Math.max(3, Math.floor(bestT / 0.07)));
        for (let k = 1; k <= dots; k++) {
          const dist = (k / dots) * bestT;
          drawMesh(meshes.sphere, tableM(cue.x + dx*dist, H + 0.008, -(cue.y + dy*dist), null, 0.005, 0.005, 0.005), [1, 0.95, 0.72, 1], null, true);
        }
        // Phantom ghost ball
        gl.enable(gl.BLEND);
        gl.blendFunc(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA);
        drawMesh(meshes.sphere, tableM(cue.x + dx*bestT, H + r, -(cue.y + dy*bestT), null, r*0.98, r*0.98, r*0.98), [1, 0.85, 0.25, 0.35], null, true);
        gl.disable(gl.BLEND);

        // Cue stick (slides realistically during 2-hand stroke and pulls back during 1-hand charge)
        let cueStickDir = [dirX, -0.06, dirZ];
        let cueDirNorm = v3Norm(cueStickDir);
        let cueOrigin;
        if (xr.session && xr.bridgeLocked && xr.lockedDir) {
          cueStickDir = xr.lockedDir;
          cueDirNorm = v3Norm(cueStickDir);
          const cuePos3 = [cue.x, H + r, -cue.y];
          const restTip = xr.bridgeSnapped
            ? v3Sub(cuePos3, v3Scale(cueDirNorm, r + 0.035))
            : v3Add(xr.lockedBridgePos, v3Scale(cueDirNorm, 0.14));
          const slidTip = v3Add(restTip, v3Scale(cueDirNorm, xr.strokeOffset || 0));
          cueOrigin = v3Sub(slidTip, v3Scale(cueDirNorm, 0.69));
        } else if (xr.session && xr.oneHand.active) {
          const back = 0.03 + (xr.oneHand.power || 0) * 0.34;
          const pullTip = [cue.x - dirX * (r + back), H + r + 0.012 + back * 0.06, -cue.y - dirZ * (r + back)];
          cueOrigin = v3Sub(pullTip, v3Scale(cueDirNorm, 0.69));
        } else {
          const restTip = [cue.x - dirX * (r + 0.035), H + r + 0.012, -cue.y - dirZ * (r + 0.035)];
          cueOrigin = v3Sub(restTip, v3Scale(cueDirNorm, 0.69));
        }
        xr.lastCueOrigin = cueOrigin;
        xr.lastCueDir = cueDirNorm;
        const cueQ = quatFromDir(cueStickDir);
        drawMesh(meshes.cue, tableM(cueOrigin[0], cueOrigin[1], cueOrigin[2], cueQ, 0.022, 1.38, 0.022), [0.82, 0.62, 0.38, 1], textures.walnut, false);

        // Visible 3D power bar oriented across aim axis so it reads broadside from behind the cue
        if (xr.session && xr.oneHand.active) {
          const pwr = Math.max(0.05, Math.min(1.0, xr.oneHand.power || 0));
          const aimAng = xr.oneHand.lockedAngle;
          const rightX = -dirZ, rightZ = dirX;
          const barQ = qFromAxisAngle(0, 1, 0, aimAng - Math.PI * 0.5);
          const barPos = [cue.x - dirX * 0.34, H + 0.17, -cue.y - dirZ * 0.34];
          drawMesh(meshes.box, tableM(barPos[0], barPos[1], barPos[2], barQ, 0.28, 0.018, 0.018), [0.12, 0.10, 0.09, 1], null, true);
          const fillLen = Math.max(0.012, 0.26 * pwr);
          const off = -0.13 + fillLen * 0.5;
          const fillCol = pwr < 0.5
            ? [0.25 + pwr * 1.4, 0.90, 0.35 - pwr * 0.3, 1]
            : [0.96, 0.90 - (pwr - 0.5) * 1.3, 0.20, 1];
          drawMesh(meshes.box, tableM(barPos[0] + rightX * off, barPos[1], barPos[2] + rightZ * off, barQ, fillLen, 0.022, 0.022), fillCol, null, true);
        }

        // In-VR 1-hand aim pointer ray & felt reticle while hovering
        if (xr.session && !xr.bridgeLocked && xr.pointerRay) {
          const pr = xr.pointerRay;
          const mid = v3Scale(v3Add(pr.origin, pr.hit), 0.5);
          const rayQ = quatFromDir(pr.dir);
          gl.enable(gl.BLEND);
          gl.blendFunc(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA);
          drawMesh(meshes.cyl, tableM(mid[0], mid[1], mid[2], rayQ, 0.004, pr.t, 0.004), [0.45, 0.88, 1.0, 0.32], null, true);
          drawMesh(meshes.cyl, tableM(pr.hit[0], H + 0.006, pr.hit[2], null, 0.072, 0.0025, 0.072), [0.35, 0.95, 1.0, 0.42], null, true);
          gl.disable(gl.BLEND);
          drawMesh(meshes.cyl, tableM(pr.hit[0], H + 0.0075, pr.hit[2], null, 0.016, 0.003, 0.016), [1.0, 0.92, 0.40, 1], null, true);
        }

        // In-VR cue-ball English HUD indicator (offset higher & sideways so aim dots stay unobstructed)
        if (xr.session) {
          const sx = appState.spin ? appState.spin[0] : 0;
          const sy = appState.spin ? appState.spin[1] : 0;
          const rightX = -dirZ, rightZ = dirX;
          const ex = cue.x - rightX * 0.14;
          const ey = H + 0.24;
          const ez = -cue.y - rightZ * 0.14;
          drawMesh(meshes.sphere, tableM(ex, ey, ez, null, 0.028, 0.028, 0.028), [0.96, 0.94, 0.88, 1], null, true);
          drawMesh(meshes.sphere, tableM(ex + rightX * (sx * 0.021) - dirX * 0.024, ey + sy * 0.021, ez + rightZ * (sx * 0.021) - dirZ * 0.024, null, 0.0075, 0.0075, 0.0075), [0.88, 0.15, 0.15, 1], null, true);
        }
      }
    }

    // Remote multiplayer avatars with lerp/nlerp interpolation
    const alpha = Math.min(1.0, 1.0 - Math.exp(-16.0 * Math.max(0.001, dt)));
    const activeIds = new Set();
    (appState.remotePoses || []).forEach(rp => {
      activeIds.add(rp.playerId);
      const tgtHeadPos = rp.head ? [rp.head[0], rp.head[1], rp.head[2]] : [0, 1.45, 1.1];
      const tgtHeadQ = rp.head ? [rp.head[3], rp.head[4], rp.head[5], rp.head[6]] : [0,0,0,1];
      const tgtLh = rp.leftHand ? [rp.leftHand[0], rp.leftHand[1], rp.leftHand[2]] : [-0.2, 1.05, 0.8];
      const tgtRh = rp.rightHand ? [rp.rightHand[0], rp.rightHand[1], rp.rightHand[2]] : [0.2, 1.05, 0.8];
      let cur = smoothedAvatars.get(rp.playerId);
      if (!cur) {
        cur = { headPos: tgtHeadPos, headQ: tgtHeadQ, lh: tgtLh, rh: tgtRh, rp };
        smoothedAvatars.set(rp.playerId, cur);
      } else {
        cur.headPos = v3Lerp(cur.headPos, tgtHeadPos, alpha);
        cur.headQ = qNlerp(cur.headQ, tgtHeadQ, alpha);
        cur.lh = v3Lerp(cur.lh, tgtLh, alpha);
        cur.rh = v3Lerp(cur.rh, tgtRh, alpha);
        cur.rp = rp;
      }
      const isTurn = (rp.seat && rp.seat === appState.turn);
      // Bust: walnut shoulders + brass collar + head sphere
      drawMesh(meshes.box, tableM(cur.headPos[0], cur.headPos[1] - 0.30, cur.headPos[2], null, 0.34, 0.24, 0.18), [0.38, 0.22, 0.13, 1], textures.walnut, false);
      drawMesh(meshes.cyl, tableM(cur.headPos[0], cur.headPos[1] - 0.16, cur.headPos[2], null, 0.14, 0.05, 0.14), brass, null, false);
      drawMesh(meshes.sphere, tableM(cur.headPos[0], cur.headPos[1], cur.headPos[2], cur.headQ, 0.11, 0.13, 0.12), [0.92, 0.88, 0.80, 1], null, false);
      // Articulated hands
      drawMesh(meshes.sphere, tableM(cur.lh[0], cur.lh[1], cur.lh[2], null, 0.042, 0.042, 0.042), isTurn ? [0.98, 0.82, 0.35, 1] : [0.85, 0.78, 0.68, 1], null, false);
      drawMesh(meshes.sphere, tableM(cur.rh[0], cur.rh[1], cur.rh[2], null, 0.042, 0.042, 0.042), isTurn ? [0.98, 0.82, 0.35, 1] : [0.85, 0.78, 0.68, 1], null, false);
      // Floating nameplate
      const npTex = getNameplateTexture(rp.name || 'Player', isTurn);
      drawMesh(meshes.box, tableM(cur.headPos[0], cur.headPos[1] + 0.24, cur.headPos[2], null, 0.38, 0.095, 0.01), [1,1,1,1], npTex, true);
      // Bridged cue stick when aiming
      if (rp.aiming && rp.cueOrigin && rp.cueDir) {
        const cQ = quatFromDir(rp.cueDir);
        drawMesh(meshes.cue, tableM(rp.cueOrigin[0], rp.cueOrigin[1], rp.cueOrigin[2], cQ, 0.02, 1.32, 0.02), [0.35, 0.78, 0.96, 1], null, false);
      }
    });
    for (const k of Array.from(smoothedAvatars.keys())) {
      if (!activeIds.has(k)) smoothedAvatars.delete(k);
    }

    // XR controller hands, controls placard & teleport arc
    if (xr.session) {
      if (xr.showPlacard) {
        drawMesh(meshes.box, tableM(1.68, H + 0.38, 0, qFromAxisAngle(0, 1, 0, -Math.PI * 0.5), 1.15, 0.36, 0.012), [1, 1, 1, 1], getVrPlacardTexture(), true);
      }
      const cueBall = balls.find(b => b.id === 0 && b.active);
      [xr.hands.left, xr.hands.right].forEach((h, idx) => {
        if (!h) return;
        let col = [0.9, 0.75, 0.3, 1];
        if (idx === 0) {
          if (xr.bridgeLocked) col = [0.25, 0.95, 0.45, 1];
          else if (cueBall && appState.canShoot && !appState.animating && v3Len(v3Sub([cueBall.x, H + r, -cueBall.y], h.pos)) <= 0.35) {
            col = [0.35, 0.92, 0.78, 1];
          }
        } else if (xr.oneHand.active) {
          col = [0.35, 0.85, 1.0, 1];
        }
        drawMesh(meshes.sphere, tableM(h.pos[0], h.pos[1], h.pos[2], h.quat, 0.036, 0.036, 0.036), col, null, false);
      });
      if (xr.teleportArc) {
        const pts = xr.teleportArc;
        for (let i = 0; i < pts.length; i++) {
          drawMesh(meshes.sphere, m4TRS(pts[i], null, [0.018, 0.018, 0.018]), [0.2, 0.9, 1.0, 1], null, true);
        }
        const end = pts[pts.length - 1];
        drawMesh(meshes.cyl, m4TRS([end[0], 0.01, end[2]], null, [0.35, 0.01, 0.35]), [0.2, 0.9, 1.0, 1], null, true);
      }
    }
  }

  function resizeDesktop() {
    if (!canvas || xr.session) return;
    const rect = canvas.getBoundingClientRect();
    if (rect.width < 10 || rect.height < 10) return;
    const dpr = Math.min(window.devicePixelRatio || 1, 2);
    const w = Math.round(rect.width * dpr);
    const h = Math.round(rect.height * dpr);
    if (canvas.width !== w || canvas.height !== h) {
      canvas.width = w; canvas.height = h;
    }
  }

  function getDesktopEye() {
    const cp = Math.cos(cam.pitch), sp = Math.sin(cam.pitch);
    const cy = Math.cos(cam.yaw), sy = Math.sin(cam.yaw);
    return [
      cam.tx + cam.dist * cp * cy,
      cam.ty + cam.dist * sp,
      cam.tz + cam.dist * cp * sy
    ];
  }

  function renderDesktop(appState, ts) {
    if (!glOk && !initGL()) return;
    if (xr.session) return;
    resizeDesktop();
    const dt = lastFrameTs ? Math.min(0.1, (ts - lastFrameTs) * 0.001) : 0.016;
    lastFrameTs = ts;
    fpsCount++;
    if (ts - fpsLast >= 1000) { currentFps = fpsCount; fpsCount = 0; fpsLast = ts; }

    gl.bindFramebuffer(gl.FRAMEBUFFER, null);
    gl.viewport(0, 0, canvas.width, canvas.height);
    gl.enable(gl.DEPTH_TEST);
    gl.clearColor(0.08, 0.06, 0.05, 1.0);
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
    gl.useProgram(prog);

    const aspect = canvas.width / Math.max(1, canvas.height);
    const proj = m4Persp(0.82, aspect, 0.05, 40.0);
    const eye = getDesktopEye();
    const view = m4LookAt(eye, [cam.tx, cam.ty, cam.tz], [0, 1, 0]);

    gl.uniformMatrix4fv(uLoc.uProj, false, proj);
    gl.uniformMatrix4fv(uLoc.uView, false, view);
    gl.uniform3fv(uLoc.uCamPos, eye);

    renderTableAndBalls(appState, m4Ident(), dt);
  }

  // ---- WebXR 90/120 Hz + Lock-and-Stroke + Teleport + Dual-Grip ----
  function pickXrRate(rates, pref) {
    if (!rates || !rates.length) return null;
    const nums = Array.from(rates).map(Number).filter(v => !isNaN(v) && v > 0).sort((a,b) => a - b);
    if (!nums.length) return null;
    if (pref === 'auto') {
      const n90 = nums.find(v => Math.abs(v - 90) < 0.5);
      return n90 || nums[nums.length - 1];
    }
    const want = parseFloat(pref);
    const match = nums.find(v => Math.abs(v - want) < 0.5);
    return match || nums[nums.length - 1];
  }

  function worldToTable(pos, quat) {
    // Apply inverse tableTf (yaw around Y, translation)
    const dx = pos[0] - xr.tableTf.x;
    const dz = pos[2] - xr.tableTf.z;
    const c = Math.cos(-xr.tableTf.yaw), s = Math.sin(-xr.tableTf.yaw);
    const tx = dx*c + dz*s;
    const tz = -dx*s + dz*c;
    const tq = quat ? qMul(qFromAxisAngle(0, 1, 0, -xr.tableTf.yaw), quat) : [0,0,0,1];
    return { pos: [tx, pos[1] - xr.tableTf.y, tz], quat: tq };
  }

  function rigToWorld(p, q) {
    const c = Math.cos(xr.rig.yaw), s = Math.sin(xr.rig.yaw);
    const wx = xr.rig.x + p.x * c + p.z * s;
    const wz = xr.rig.z - p.x * s + p.z * c;
    const wq = qMul(qFromAxisAngle(0, 1, 0, xr.rig.yaw), [q.x, q.y, q.z, q.w]);
    return { pos: [wx, xr.rig.y + p.y, wz], quat: wq };
  }

  function onXRFrame(ts, frame, getStateFn, callbacks) {
    const session = frame.session;
    const dt = xr.prevFrameTime ? Math.min(0.1, (ts - xr.prevFrameTime) * 0.001) : 0.011;
    xr.prevFrameTime = ts;

    // Frame rate negotiation once supportedFrameRates is available
    if (!xr.rateNegotiated && session.supportedFrameRates && typeof session.updateTargetFrameRate === 'function') {
      xr.rateNegotiated = true;
      xr.supportedRates = Array.from(session.supportedFrameRates);
      const chosen = pickXrRate(xr.supportedRates, xr.hzPref);
      if (chosen) {
        xr.targetRate = chosen;
        session.updateTargetFrameRate(chosen).then(() => {
          xr.actualRate = session.frameRate || chosen;
        }).catch(() => {});
      }
    }
    if (session.frameRate) xr.actualRate = session.frameRate;

    const pose = frame.getViewerPose(xr.refSpace);
    const glLayer = session.renderState.baseLayer;
    if (pose && glLayer) {
      const appState = getStateFn();
      // Read controller poses & inputs
      let leftIn = null, rightIn = null;
      for (const src of session.inputSources) {
        const space = src.gripSpace || src.targetRaySpace;
        if (!space) continue;
        const gpPose = frame.getPose(space, xr.refSpace);
        if (!gpPose) continue;
        const w = rigToWorld(gpPose.transform.position, gpPose.transform.orientation);
        const rel = worldToTable(w.pos, w.quat);
        let rayOrigin = rel.pos;
        let rayDir = v3Norm(v3RotQ(rel.quat, [0, 0, -1]));
        if (src.targetRaySpace) {
          const trPose = frame.getPose(src.targetRaySpace, xr.refSpace);
          if (trPose) {
            const tw = rigToWorld(trPose.transform.position, trPose.transform.orientation);
            const trel = worldToTable(tw.pos, tw.quat);
            rayOrigin = trel.pos;
            rayDir = v3Norm(v3RotQ(trel.quat, [0, 0, -1]));
          }
        }
        const info = {
          src,
          worldPos: w.pos,
          pos: rel.pos,
          quat: rel.quat,
          rayOrigin,
          rayDir,
          gp: src.gamepad
        };
        if (src.handedness === 'left') leftIn = info;
        else if (src.handedness === 'right') rightIn = info;
      }
      xr.hands.left = leftIn;
      xr.hands.right = rightIn;

      // Toggle controls legend placard via Right A or Left X (buttons[4])
      const placardBtn = !!((rightIn && rightIn.gp && rightIn.gp.buttons[4] && rightIn.gp.buttons[4].pressed) ||
                            (leftIn && leftIn.gp && leftIn.gp.buttons[4] && leftIn.gp.buttons[4].pressed));
      if (placardBtn && !xr.placardBtnPrev) {
        xr.showPlacard = !xr.showPlacard;
        pulseHaptic(rightIn || leftIn, 0.2, 15);
      }
      xr.placardBtnPrev = placardBtn;

      const lGrip = !!(leftIn && leftIn.gp && leftIn.gp.buttons[1] && leftIn.gp.buttons[1].pressed);
      const rGrip = !!(rightIn && rightIn.gp && rightIn.gp.buttons[1] && rightIn.gp.buttons[1].pressed);
      const rTrig = !!(rightIn && rightIn.gp && rightIn.gp.buttons[0] && rightIn.gp.buttons[0].pressed);
      const rTrigRising = rTrig && !xr.oneHand.rTrigPrev;

      // Snap turn (right stick X)
      if (rightIn && rightIn.gp && rightIn.gp.axes.length >= 3) {
        const ax = rightIn.gp.axes[2];
        if (Math.abs(ax) > 0.65 && !xr.snapCooldown) {
          xr.rig.yaw += (ax > 0 ? -Math.PI / 6 : Math.PI / 6);
          xr.snapCooldown = true;
        } else if (Math.abs(ax) < 0.3) {
          xr.snapCooldown = false;
        }
      }

      // Left Grip + Left Stick adjusts English/spin; exiting dual-grip in either order preserves spin
      if (lGrip && !xr.gripSpinPrev) {
        xr.spinTouched = false;
        xr.dualGripUsed = rGrip;
      }
      if (lGrip && rGrip) {
        xr.dualGripUsed = true;
      }
      if (lGrip && !rGrip && !xr.dualGripUsed && leftIn && leftIn.gp) {
        xr.teleportArc = null;
        const axes = leftIn.gp.axes || [];
        const ax = axes.length >= 3 ? axes[2] : 0;
        const ay = axes.length >= 4 ? axes[3] : 0;
        const mag = Math.hypot(ax, ay);
        if (mag > 0.15) {
          const sx = mag > 1 ? ax / mag : ax;
          const sy = mag > 1 ? -ay / mag : -ay;
          if (callbacks.setSpin) callbacks.setSpin(sx, sy);
          xr.spinTouched = true;
        } else if (leftIn.gp.buttons[3] && leftIn.gp.buttons[3].pressed) {
          if (callbacks.setSpin) callbacks.setSpin(0, 0);
          xr.spinTouched = true;
        }
      } else {
        if (xr.gripSpinPrev && !lGrip) {
          if (!xr.spinTouched && !xr.dualGripUsed && callbacks.setSpin) {
            callbacks.setSpin(0, 0);
          }
          xr.dualGripUsed = false;
          xr.spinTouched = false;
        }
        // Arc Floor Teleport (left stick forward when Left Grip not held)
        if (!lGrip && leftIn && leftIn.gp && leftIn.gp.axes.length >= 4) {
          const ay = leftIn.gp.axes[3];
          if (ay < -0.55) {
            const fwd = v3Norm(v3Sub(
              [leftIn.worldPos[0], leftIn.worldPos[1], leftIn.worldPos[2]],
              [xr.rig.x, leftIn.worldPos[1] + 0.1, xr.rig.z]
            ));
            const pts = [];
            let p0 = leftIn.worldPos.slice();
            let v0 = [fwd[0]*4.0, 1.4, fwd[2]*4.0];
            for (let i = 0; i < 18; i++) {
              const t = i * 0.045;
              const px = p0[0] + v0[0]*t;
              const py = p0[1] + v0[1]*t - 4.9*t*t;
              const pz = p0[2] + v0[2]*t;
              pts.push([px, Math.max(0.01, py), pz]);
              if (py <= 0.01) break;
            }
            xr.teleportArc = pts;
          } else if (xr.teleportArc) {
            const end = xr.teleportArc[xr.teleportArc.length - 1];
            xr.rig.x = end[0];
            xr.rig.z = end[2];
            xr.teleportArc = null;
          }
        }
      }
      xr.gripSpinPrev = lGrip;

      // Dual-grip Table Grab-Rotate (small-room mode)
      if (lGrip && rGrip) {
        const mid = v3Scale(v3Add(leftIn.worldPos, rightIn.worldPos), 0.5);
        const ang = Math.atan2(rightIn.worldPos[2] - leftIn.worldPos[2], rightIn.worldPos[0] - leftIn.worldPos[0]);
        if (xr.dualGripPrev) {
          xr.tableTf.x += mid[0] - xr.dualGripPrev.mid[0];
          xr.tableTf.z += mid[2] - xr.dualGripPrev.mid[2];
          xr.tableTf.yaw += ang - xr.dualGripPrev.ang;
        }
        xr.dualGripPrev = { mid, ang };
        if (xr.oneHand.active) {
          xr.oneHand.active = false;
          xr.oneHand.canceled = true;
        }
      } else {
        xr.dualGripPrev = null;
      }

      const cue = (appState.balls || []).find(b => b.id === 0 && b.active);
      const cuePos3 = cue ? [cue.x, 0.76 + 0.0285, -cue.y] : null;

      // Two-hand Lock-and-Stroke Cue Mechanic (Left Trigger lock + Right Hand stroke)
      if (leftIn && rightIn && appState.canShoot && !appState.animating && !(lGrip && rGrip)) {
        const lTrig = !!(leftIn.gp && leftIn.gp.buttons[0] && leftIn.gp.buttons[0].pressed);
        if (lTrig) {
          if (xr.oneHand.active) {
            xr.oneHand.active = false;
            xr.oneHand.canceled = true;
          }
          if (!xr.bridgeLocked) {
            xr.bridgeLocked = true;
            xr.lockedBridgePos = leftIn.pos.slice();
            const rawDir = v3Norm(v3Sub(leftIn.pos, rightIn.pos));
            if (cuePos3) {
              const toCue = v3Sub(cuePos3, xr.lockedBridgePos);
              const dCue = v3Len(toCue);
              if (dCue <= 0.35 && dCue > 0.02 && v3Dot(rawDir, v3Norm(toCue)) > 0.0) {
                xr.lockedDir = v3Norm(toCue);
                xr.bridgeSnapped = true;
              } else {
                xr.lockedDir = rawDir;
                xr.bridgeSnapped = false;
              }
            } else {
              xr.lockedDir = rawDir;
              xr.bridgeSnapped = false;
            }
            xr.lockedRearProj0 = v3Dot(rightIn.pos, xr.lockedDir);
            xr.prevRearProj = xr.lockedRearProj0;
            xr.strokeOffset = 0;
            xr.strokeMinOffset = 0;
            xr.smoothVStroke = 0;
            callbacks.setAim(Math.atan2(-xr.lockedDir[2], xr.lockedDir[0]));
            pulseHaptic(leftIn, 0.25, 16);
          } else {
            const curProj = v3Dot(rightIn.pos, xr.lockedDir);
            const instV = (curProj - xr.prevRearProj) / Math.max(0.004, dt);
            const vAlpha = Math.min(0.65, Math.max(0.22, dt * 26.0));
            xr.smoothVStroke = xr.smoothVStroke * (1 - vAlpha) + instV * vAlpha;
            xr.prevRearProj = curProj;
            xr.strokeOffset = Math.max(-0.45, Math.min(0.35, curProj - xr.lockedRearProj0));
            xr.strokeMinOffset = Math.min(xr.strokeMinOffset, xr.strokeOffset);
            if (cuePos3 && ts > xr.strokeCooldownUntil && xr.strokeMinOffset < -0.03 && xr.smoothVStroke > 0.28) {
              const dirNorm = v3Norm(xr.lockedDir);
              const restTip = xr.bridgeSnapped
                ? v3Sub(cuePos3, v3Scale(dirNorm, 0.0285 + 0.035))
                : v3Add(xr.lockedBridgePos, v3Scale(dirNorm, 0.14));
              const tipPos = v3Add(restTip, v3Scale(dirNorm, xr.strokeOffset));
              const diff = v3Sub(tipPos, cuePos3);
              const distCue = v3Len(diff);
              const along = v3Dot(diff, dirNorm);
              const perp = v3Len(v3Sub(diff, v3Scale(dirNorm, along)));
              if (distCue <= 0.0285 * 2.5 || (xr.bridgeSnapped && along >= -0.045 && along <= 0.14 && perp <= 0.09)) {
                xr.strokeCooldownUntil = ts + 900;
                const intensity = Math.min(1.0, Math.max(0.25, xr.smoothVStroke / 2.8));
                pulseHaptic(leftIn, intensity, 28);
                pulseHaptic(rightIn, intensity, 25);
                const shotSpeed = Math.min(5.5, Math.max(0.45, xr.smoothVStroke * 1.35));
                callbacks.shootVector([xr.lockedDir[0], -xr.lockedDir[2]], shotSpeed);
              }
            }
          }
        } else {
          xr.bridgeLocked = false;
          xr.bridgeSnapped = false;
          xr.lockedBridgePos = null;
          xr.lockedDir = null;
          xr.prevRearProj = null;
          xr.lockedRearProj0 = null;
          xr.strokeOffset = 0;
          xr.strokeMinOffset = 0;
          xr.smoothVStroke = 0;
        }
      } else {
        xr.bridgeLocked = false;
        xr.bridgeSnapped = false;
        xr.lockedBridgePos = null;
        xr.lockedDir = null;
        xr.prevRearProj = null;
        xr.lockedRearProj0 = null;
        xr.strokeOffset = 0;
        xr.strokeMinOffset = 0;
        xr.smoothVStroke = 0;
      }

      // Effortless 1-Hand Point-and-Shoot (Right Trigger)
      xr.pointerRay = null;
      if (rightIn && appState.canShoot && !appState.animating && !xr.bridgeLocked && !(lGrip && rGrip)) {
        const ro = rightIn.rayOrigin;
        const rd = rightIn.rayDir;
        if (Math.abs(rd[1]) > 1e-4) {
          const tHit = (0.7885 - ro[1]) / rd[1];
          if (tHit > 0.05 && tHit < 12.0) {
            const hx = ro[0] + rd[0] * tHit;
            const hz = ro[2] + rd[2] * tHit;
            if (Math.abs(hx) <= 1.55 && Math.abs(hz) <= 0.90) {
              xr.pointerRay = { origin: ro, dir: rd, hit: [hx, 0.7885, hz], t: tHit };
              if (!xr.oneHand.active && !xr.oneHand.canceled && cue) {
                const tx = hx - cue.x;
                const ty = (-hz) - cue.y;
                if (Math.hypot(tx, ty) > 0.03) {
                  callbacks.setAim(Math.atan2(ty, tx));
                }
              }
            }
          }
        }

        const rBBtn = !!(rightIn.gp && rightIn.gp.buttons[5] && rightIn.gp.buttons[5].pressed);
        if (xr.oneHand.canceled) {
          if (!rTrig) xr.oneHand.canceled = false;
        } else if (rTrigRising && !xr.oneHand.active) {
          if (ts > xr.strokeCooldownUntil) {
            let ang = appState.aimAngle || 0;
            if (xr.pointerRay && cue) {
              const tx = xr.pointerRay.hit[0] - cue.x;
              const ty = (-xr.pointerRay.hit[2]) - cue.y;
              if (Math.hypot(tx, ty) > 0.03) ang = Math.atan2(ty, tx);
            }
            callbacks.setAim(ang);
            xr.oneHand.active = true;
            xr.oneHand.lockedAngle = ang;
            xr.oneHand.lockedDir3 = [Math.cos(ang), 0, -Math.sin(ang)];
            xr.oneHand.startHandPos = rightIn.pos.slice();
            xr.oneHand.holdTime = 0;
            xr.oneHand.power = 0.20;
            callbacks.setPower(0.20);
            pulseHaptic(rightIn, 0.25, 18);
          }
        } else if (rTrig && xr.oneHand.active) {
          if (rGrip || rBBtn) {
            xr.oneHand.active = false;
            xr.oneHand.canceled = true;
            pulseHaptic(rightIn, 0.15, 35);
          } else {
            xr.oneHand.holdTime += dt;
            const pullDist = -v3Dot(v3Sub(rightIn.pos, xr.oneHand.startHandPos), xr.oneHand.lockedDir3);
            let pwr;
            if (pullDist > 0.04) {
              pwr = Math.max(0.12, Math.min(1.0, pullDist / 0.32));
            } else {
              pwr = 0.15 + 0.85 * (0.5 - 0.5 * Math.cos((xr.oneHand.holdTime / 1.4) * Math.PI));
            }
            xr.oneHand.power = pwr;
            callbacks.setPower(pwr);
          }
        } else if (!rTrig && xr.oneHand.active) {
          xr.oneHand.active = false;
          const pwr = Math.max(0.08, Math.min(1.0, xr.oneHand.power || 0.2));
          const spd = 0.6 + pwr * 4.4;
          xr.strokeCooldownUntil = ts + 700;
          pulseHaptic(rightIn, Math.min(1.0, 0.25 + pwr * 0.75), 30);
          callbacks.shootVector([Math.cos(xr.oneHand.lockedAngle), Math.sin(xr.oneHand.lockedAngle)], spd);
        }
      } else {
        if (xr.oneHand.active) {
          xr.oneHand.active = false;
          xr.oneHand.canceled = true;
        }
        if (!rTrig) xr.oneHand.canceled = false;
      }
      xr.oneHand.rTrigPrev = rTrig;

      // Render both VR views
      gl.bindFramebuffer(gl.FRAMEBUFFER, glLayer.framebuffer);
      gl.enable(gl.DEPTH_TEST);
      gl.clearColor(0.06, 0.05, 0.04, 1.0);
      gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
      gl.useProgram(prog);

      const rigMat = m4TRS([xr.rig.x, xr.rig.y, xr.rig.z], qFromAxisAngle(0, 1, 0, xr.rig.yaw), [1,1,1]);
      const invRig = m4Invert(rigMat) || m4Ident();
      const worldTfMat = m4TRS([xr.tableTf.x, xr.tableTf.y, xr.tableTf.z], qFromAxisAngle(0, 1, 0, xr.tableTf.yaw), [1,1,1]);

      for (const view of pose.views) {
        const vp = glLayer.getViewport(view);
        gl.viewport(vp.x, vp.y, vp.width, vp.height);
        gl.uniformMatrix4fv(uLoc.uProj, false, view.projectionMatrix);
        const viewMat = m4Mul(view.transform.inverse.matrix, invRig);
        gl.uniformMatrix4fv(uLoc.uView, false, viewMat);
        const wp = rigToWorld(view.transform.position, view.transform.orientation);
        gl.uniform3fv(uLoc.uCamPos, wp.pos);
        renderTableAndBalls(appState, worldTfMat, dt);
      }

      // Update XR head/hand snapshot for 15-20 Hz pose broadcast
      const hv = rigToWorld(pose.transform.position, pose.transform.orientation);
      const hRel = worldToTable(hv.pos, hv.quat);
      xr.latestPose = {
        head: [...hRel.pos, ...hRel.quat],
        leftHand: leftIn ? [...leftIn.pos, ...leftIn.quat] : [-0.2, 1.05, 0.8, 0,0,0,1],
        rightHand: rightIn ? [...rightIn.pos, ...rightIn.quat] : [0.2, 1.05, 0.8, 0,0,0,1],
        aiming: !!(appState.canShoot && (xr.bridgeLocked || xr.oneHand.active || xr.pointerRay || (leftIn && rightIn))),
        cueOrigin: xr.lastCueOrigin || (leftIn ? leftIn.pos : [0, 0.8, 0]),
        cueDir: xr.lastCueDir || ((leftIn && rightIn) ? v3Norm(v3Sub(leftIn.pos, rightIn.pos)) : [1, 0, 0])
      };
    }

    session.requestAnimationFrame((t, f) => onXRFrame(t, f, getStateFn, callbacks));
  }

  async function enterVR(getStateFn, callbacks) {
    if (!navigator.xr) {
      return { ok: false, error: 'WebXR is not available in this browser.' };
    }
    if (!glOk && !initGL()) {
      return { ok: false, error: 'WebGL2 initialization failed.' };
    }
    try {
      await gl.makeXRCompatible();
      const session = await navigator.xr.requestSession('immersive-vr', {
        optionalFeatures: ['local-floor', 'hand-tracking']
      });
      xr.session = session;
      xr.rateNegotiated = false;
      const layer = new XRWebGLLayer(session, gl);
      try { if ('fixedFoveation' in layer) layer.fixedFoveation = 1; } catch (e) {}
      session.updateRenderState({ baseLayer: layer });
      try {
        xr.refSpace = await session.requestReferenceSpace('local-floor');
      } catch (e) {
        xr.refSpace = await session.requestReferenceSpace('local');
      }
      session.addEventListener('end', () => {
        xr.session = null;
        xr.refSpace = null;
        xr.bridgeLocked = false;
        xr.bridgeSnapped = false;
        xr.lockedBridgePos = null;
        xr.lockedDir = null;
        xr.prevRearProj = null;
        xr.lockedRearProj0 = null;
        xr.strokeOffset = 0;
        xr.strokeMinOffset = 0;
        xr.smoothVStroke = 0;
        xr.oneHand.active = false;
        xr.oneHand.canceled = false;
        xr.oneHand.rTrigPrev = false;
        xr.pointerRay = null;
        xr.teleportArc = null;
        xr.placardBtnPrev = false;
        xr.gripSpinPrev = false;
        xr.dualGripUsed = false;
        xr.spinTouched = false;
      });
      session.requestAnimationFrame((t, f) => onXRFrame(t, f, getStateFn, callbacks));
      return { ok: true };
    } catch (e) {
      return { ok: false, error: e.message || String(e) };
    }
  }

  function synthesizeDesktopPose(appState) {
    if (xr.session && xr.latestPose) return xr.latestPose;
    const eye = getDesktopEye();
    const cue = (appState.balls || []).find(b => b.id === 0 && b.active);
    const dx = Math.cos(appState.aimAngle || 0);
    const dy = Math.sin(appState.aimAngle || 0);
    const dir3 = [dx, -0.05, -dy];
    const qHead = quatFromDir(v3Norm(v3Sub([0, 0.76, 0], eye)));
    const cueOrigin = cue ? [cue.x - dx*0.5, 0.80, -cue.y + dy*0.5] : [-0.635, 0.80, 0];
    const rhPos = cursorAimActive ? [cursorTablePos[0], 0.84, -cursorTablePos[1]] : [cueOrigin[0] - dx*0.3, 0.90, cueOrigin[2] + dy*0.3];
    const lhPos = cue ? [cue.x - dx*0.18, 0.80, -cue.y + dy*0.18] : [-0.45, 0.80, 0];
    return {
      head: [...eye, ...qHead],
      leftHand: [...lhPos, 0,0,0,1],
      rightHand: [...rhPos, 0,0,0,1],
      aiming: !!appState.canShoot,
      cueOrigin,
      cueDir: dir3
    };
  }

  function bind(el, callbacks) {
    canvas = el;
    if (!canvas) return;
    initGL();
    if (navigator.xr && navigator.xr.isSessionSupported) {
      navigator.xr.isSessionSupported('immersive-vr').then(s => { xr.supported = !!s; }).catch(() => {});
    }

    canvas.addEventListener('pointerdown', (ev) => {
      CaromAudio.unlock();
      orbitDrag = { x: ev.clientX, y: ev.clientY, moved: false, yaw0: cam.yaw, pitch0: cam.pitch };
      canvas.setPointerCapture(ev.pointerId);
    });

    canvas.addEventListener('pointermove', (ev) => {
      const rect = canvas.getBoundingClientRect();
      if (orbitDrag) {
        const dx = ev.clientX - orbitDrag.x;
        const dy = ev.clientY - orbitDrag.y;
        if (Math.hypot(dx, dy) > 4) orbitDrag.moved = true;
        if (orbitDrag.moved) {
          cam.yaw = orbitDrag.yaw0 + dx * 0.007;
          cam.pitch = Math.max(0.08, Math.min(1.48, orbitDrag.pitch0 + dy * 0.006));
        }
      }
      // Raycast pointer onto table plane Y = 0.7885 for desktop aim & cursor avatar pose
      const ndcX = ((ev.clientX - rect.left) / Math.max(1, rect.width)) * 2 - 1;
      const ndcY = 1 - ((ev.clientY - rect.top) / Math.max(1, rect.height)) * 2;
      const aspect = rect.width / Math.max(1, rect.height);
      const pv = m4Mul(m4Persp(0.82, aspect, 0.05, 40.0), m4LookAt(getDesktopEye(), [cam.tx, cam.ty, cam.tz], [0,1,0]));
      const inv = m4Invert(pv);
      if (inv) {
        function unproj(nz) {
          const w = inv[3]*ndcX + inv[7]*ndcY + inv[11]*nz + inv[15];
          return [
            (inv[0]*ndcX + inv[4]*ndcY + inv[8]*nz + inv[12]) / w,
            (inv[1]*ndcX + inv[5]*ndcY + inv[9]*nz + inv[13]) / w,
            (inv[2]*ndcX + inv[6]*ndcY + inv[10]*nz + inv[14]) / w
          ];
        }
        const p0 = unproj(-1), p1 = unproj(1);
        const dyRay = p1[1] - p0[1];
        if (Math.abs(dyRay) > 1e-5) {
          const t = (0.7885 - p0[1]) / dyRay;
          if (t > 0 && t < 30) {
            const wx = p0[0] + (p1[0] - p0[0]) * t;
            const wz = p0[2] + (p1[2] - p0[2]) * t;
            cursorTablePos = [wx, -wz];
            cursorAimActive = true;
            callbacks.onCursorTable(wx, -wz);
          }
        }
      }
    });

    canvas.addEventListener('pointerup', () => {
      if (orbitDrag && !orbitDrag.moved) {
        const st = callbacks.getState();
        if (st && st.canShoot && !st.animating) {
          const cue = (st.balls || []).find(b => b.id === 0 && b.active);
          if (cue) {
            if (st.ballInHand) {
              callbacks.commitCuePlace(cursorTablePos[0], cursorTablePos[1]);
            } else {
              callbacks.setAim(Math.atan2(cursorTablePos[1] - cue.y, cursorTablePos[0] - cue.x));
            }
          }
        }
      }
      orbitDrag = null;
    });

    canvas.addEventListener('wheel', (ev) => {
      ev.preventDefault();
      cam.dist = Math.max(0.8, Math.min(5.2, cam.dist + ev.deltaY * 0.002));
    }, { passive: false });
  }

  function setCameraPreset(preset) {
    if (preset === 'top') { cam.yaw = -Math.PI*0.5; cam.pitch = 1.46; cam.dist = 2.65; cam.tx=0; cam.tz=0; }
    else if (preset === 'side') { cam.yaw = Math.PI*0.5; cam.pitch = 0.42; cam.dist = 2.45; cam.tx=0; cam.tz=0; }
    else if (preset === 'corner') { cam.yaw = -0.65; cam.pitch = 0.52; cam.dist = 2.4; cam.tx=0; cam.tz=0; }
    else { cam.yaw = -Math.PI; cam.pitch = 0.34; cam.dist = 2.25; cam.tx=0; cam.tz=0; }
  }

  return {
    bind,
    renderDesktop,
    enterVR,
    setCameraPreset,
    synthesizeDesktopPose,
    setXrHzPref(v) { xr.hzPref = v; },
    diag() {
      return {
        glOk,
        lastError,
        fps: currentFps,
        xrSupported: xr.supported,
        xrActive: !!xr.session,
        xrTargetRate: xr.targetRate,
        xrActualRate: xr.actualRate,
        remoteAvatars: smoothedAvatars.size
      };
    }
  };
})();
")

(defparameter *cr-app-js* "
const CaromClient = (function() {
  const state = {
    viewMode: '2d',
    tableName: null,
    mode: '8-ball',
    phase: 'playing',
    turn: 'p1',
    mySeat: null,
    canShoot: false,
    ballInHand: null,
    computerTurn: false,
    balls: [],
    renderBalls: null,
    pockets: [],
    dimensions: { length: 2.54, width: 1.27, height: 0.76, ballRadius: 0.0285 },
    aimAngle: 0.0,
    power: 0.55,
    spin: [0.0, 0.0],
    shotSeq: -1,
    animating: false,
    animShot: null,
    animStartMs: 0,
    playedEvents: new Set(),
    remotePoses: [],
    lastCursor: [0, 0],
    aiScheduled: false
  };

  let poseTimer = null;
  let statePollInFlight = false;
  let rafId = null;

  function updateDiagnostics() {
    const d3 = Carom3DView.diag();
    window.carom3d = Object.assign({
      viewMode: state.viewMode,
      tableName: state.tableName,
      shotSeq: state.shotSeq,
      animating: state.animating,
      ballsCount: (state.balls || []).length,
      canShoot: state.canShoot,
      turn: state.turn,
      phase: state.phase
    }, d3);
  }

  function canPlayerShoot(st) {
    if (!st || st.phase !== 'playing') return false;
    if (st.mode === 'practice') return true;
    return !!(st.mySeat && st.mySeat === st.turn);
  }

  function cloneBalls(list) {
    return (list || []).map(b => ({ id: b.id, x: b.x, y: b.y, active: !!b.active, pocketId: b.pocketId }));
  }

  function applyStatePayload(st) {
    if (!st || !st.ok) return;
    const prevSeq = state.shotSeq;
    state.tableName = st.tableName;
    state.mode = st.mode;
    state.phase = st.phase;
    state.turn = st.turn;
    state.mySeat = st.mySeat;
    state.ballInHand = st.ballInHand;
    state.computerTurn = !!st.computerTurn;
    state.canShoot = canPlayerShoot(st);
    if (st.pockets) state.pockets = st.pockets;
    if (st.dimensions) state.dimensions = st.dimensions;
    state.balls = st.balls || [];

    // Update status HUD
    const stEl = document.getElementById('carom-live-status');
    if (stEl && st.statusText) stEl.textContent = st.statusText;
    const turnEl = document.getElementById('carom-turn-badge');
    if (turnEl) {
      turnEl.textContent = st.phase === 'finished'
        ? (st.winner === 'p1' ? 'Winner: Player 1' : 'Winner: Player 2')
        : (st.turn === 'p1' ? 'Turn: Player 1' : 'Turn: Player 2');
    }
    const g1 = document.getElementById('carom-p1-group');
    const g2 = document.getElementById('carom-p2-group');
    if (g1 && st.groups) g1.textContent = st.groups.p1 ? ('(' + st.groups.p1 + 's)') : '';
    if (g2 && st.groups) g2.textContent = st.groups.p2 ? ('(' + st.groups.p2 + 's)') : '';

    if (st.shotSeq !== prevSeq && st.lastShot && st.lastShot.keyframes && st.lastShot.keyframes.length > 0 && prevSeq >= 0) {
      startShotPlayback(st.lastShot, st.balls);
    } else if (!state.animating) {
      state.renderBalls = cloneBalls(st.balls);
    }
    state.shotSeq = st.shotSeq;

    // Schedule computer AI turn cleanly after playback settles
    if (state.computerTurn && !state.animating && !state.aiScheduled && state.phase === 'playing') {
      state.aiScheduled = true;
      setTimeout(async () => {
        state.aiScheduled = false;
        const res = await CaromTransport.aiStep(state.shotSeq);
        if (res && res.state) applyStatePayload(res.state);
        else refreshState();
      }, 450);
    }
    updateDiagnostics();
  }

  function startShotPlayback(shot, finalBalls) {
    const kfs = shot.keyframes || [];
    if (!kfs.length) {
      state.renderBalls = cloneBalls(finalBalls);
      return;
    }
    state.animating = true;
    state.animShot = shot;
    state.animStartMs = performance.now();
    state.playedEvents = new Set();
    if (!state.renderBalls) state.renderBalls = cloneBalls(finalBalls);
    // Apply frame 0 positions immediately
    const f0 = kfs[0][1] || [];
    f0.forEach(([id, x, y]) => {
      const b = state.renderBalls.find(bb => bb.id === id);
      if (b) { b.x = x; b.y = y; b.active = true; }
    });
    CaromAudio.playCueStrike(shot.speed || 2.0);
  }

  function stepPlayback(nowMs) {
    if (!state.animating || !state.animShot) return;
    const shot = state.animShot;
    const kfs = shot.keyframes || [];
    const elapsed = (nowMs - state.animStartMs) * 0.001;

    // Fire positional audio events at exact timestamps
    const events = shot.events || [];
    for (let i = 0; i < events.length; i++) {
      if (state.playedEvents.has(i)) continue;
      const ev = events[i];
      if (elapsed >= (ev.time || 0)) {
        state.playedEvents.add(i);
        if (ev.type === 'ball-hit') CaromAudio.playBallClack(ev.speed, ev.x);
        else if (ev.type === 'cushion-hit') CaromAudio.playCushionThud(ev.speed, ev.x);
        else if (ev.type === 'pocketed' || ev.type === 'scratch') {
          CaromAudio.playPocketDrop(ev.x);
          const rb = state.renderBalls.find(bb => bb.id === ev.ballId);
          if (rb) rb.active = false;
        }
      }
    }

    // Interpolate ball coordinates across keyframes
    let idx = 0;
    while (idx + 1 < kfs.length && kfs[idx + 1][0] <= elapsed) idx++;
    const curFrame = kfs[idx];
    const nextFrame = kfs[Math.min(idx + 1, kfs.length - 1)];
    const t0 = curFrame[0], t1 = nextFrame[0];
    const alpha = (t1 > t0) ? Math.max(0, Math.min(1, (elapsed - t0) / (t1 - t0))) : 0;

    const nextMap = new Map();
    (nextFrame[1] || []).forEach(([id, x, y]) => nextMap.set(id, [x, y]));
    (curFrame[1] || []).forEach(([id, x, y]) => {
      const b = state.renderBalls.find(bb => bb.id === id);
      if (b) {
        const np = nextMap.get(id);
        b.x = np ? (x + (np[0] - x) * alpha) : x;
        b.y = np ? (y + (np[1] - y) * alpha) : y;
      }
    });

    const dur = shot.duration || (kfs[kfs.length - 1][0] || 0);
    if (elapsed >= dur + 0.05) {
      state.animating = false;
      state.animShot = null;
      state.renderBalls = cloneBalls(state.balls);
      if (state.computerTurn && !state.aiScheduled && state.phase === 'playing') {
        state.aiScheduled = true;
        setTimeout(async () => {
          state.aiScheduled = false;
          const res = await CaromTransport.aiStep(state.shotSeq);
          if (res && res.state) applyStatePayload(res.state);
          else refreshState();
        }, 350);
      }
    }
  }

  function renderLoop(ts) {
    stepPlayback(ts);
    if (state.viewMode === '2d') {
      Carom2DView.render(state);
    } else {
      Carom3DView.renderDesktop(state, ts);
    }
    updateDiagnostics();
    rafId = requestAnimationFrame(renderLoop);
  }

  async function refreshState() {
    if (statePollInFlight) return;
    statePollInFlight = true;
    try {
      const st = await CaromTransport.getState();
      if (st && st.ok) applyStatePayload(st);
    } catch (e) {} finally {
      statePollInFlight = false;
    }
  }

  async function shootWithVector(dir2, speed) {
    if (!state.canShoot || state.animating) return { ok: false };
    const cue = (state.balls || []).find(b => b.id === 0 && b.active);
    if (!cue) return { ok: false };
    const len = Math.hypot(dir2[0], dir2[1]) || 1;
    const dx = dir2[0] / len;
    const dy = dir2[1] / len;
    const spd = Math.max(0.25, Math.min(6.0, speed));
    const res = await CaromTransport.shoot({
      action: 'shoot',
      cueOrigin: [cue.x, cue.y, 0.76],
      direction: [dx, dy, 0.0],
      speed: spd,
      spin: state.spin
    });
    if (res && res.state) {
      applyStatePayload(res.state);
    } else {
      await refreshState();
    }
    return res;
  }

  function shootFromControls() {
    const spd = 0.6 + state.power * 4.4;
    return shootWithVector([Math.cos(state.aimAngle), Math.sin(state.aimAngle)], spd);
  }

  function setViewMode(mode) {
    state.viewMode = (mode === '3d') ? '3d' : '2d';
    const w2 = document.getElementById('carom-2d-wrap');
    const w3 = document.getElementById('carom-3d-wrap');
    if (w2) w2.style.display = state.viewMode === '2d' ? '' : 'none';
    if (w3) w3.style.display = state.viewMode === '3d' ? '' : 'none';
    document.querySelectorAll('[data-carom-view]').forEach(btn => {
      const active = btn.getAttribute('data-carom-view') === state.viewMode;
      btn.classList.toggle('cr-active', active);
      btn.setAttribute('aria-pressed', active ? 'true' : 'false');
    });
    if (state.viewMode === '2d') Carom2DView.resize();
    updateDiagnostics();
  }

  function updateSpin(sx, sy) {
    const r2 = sx*sx + sy*sy;
    if (r2 > 1) { const k = 1/Math.sqrt(r2); sx *= k; sy *= k; }
    state.spin = [Number(sx.toFixed(2)), Number(sy.toFixed(2))];
    const dot = document.getElementById('carom-spin-dot');
    const label = document.getElementById('carom-spin-label');
    if (dot) {
      dot.style.left = ((state.spin[0] * 0.42 + 0.5) * 100) + '%';
      dot.style.top = ((-state.spin[1] * 0.42 + 0.5) * 100) + '%';
    }
    if (label) label.textContent = 'English: (' + state.spin[0] + ', ' + state.spin[1] + ')';
  }

  function bindEnglishPad() {
    const pad = document.getElementById('carom-spin-pad');
    if (!pad) return;
    let dragging = false;
    function pick(ev) {
      const rect = pad.getBoundingClientRect();
      const nx = ((ev.clientX - rect.left) / rect.width) * 2 - 1;
      const ny = -(((ev.clientY - rect.top) / rect.height) * 2 - 1);
      updateSpin(nx, ny);
    }
    pad.addEventListener('pointerdown', (e) => { dragging = true; pad.setPointerCapture(e.pointerId); pick(e); });
    pad.addEventListener('pointermove', (e) => { if (dragging) pick(e); });
    pad.addEventListener('pointerup', () => { dragging = false; });
    const resetBtn = document.getElementById('carom-spin-reset');
    if (resetBtn) resetBtn.addEventListener('click', () => updateSpin(0, 0));
  }

  function startPoseLoop() {
    if (poseTimer) clearTimeout(poseTimer);
    // Avatar pose and table-change relay.  It runs at about 18 Hz (55 ms)
    // only while someone can see the avatars: the 3D view is up, or another
    // player's pose is live at this table.  Otherwise it is just the poll
    // that notices a new shot, and 500 ms is plenty.  Each request waits
    // for the previous one, so a slow server never piles them up.
    const tick = async () => {
      if (state.tableName && !document.hidden) {
        const pose = Carom3DView.synthesizeDesktopPose(state);
        pose.timestamp = performance.now();
        try {
          const res = await CaromTransport.sendPose(pose);
          if (res && res.ok) {
            if (Array.isArray(res.poses)) state.remotePoses = res.poses;
            if (typeof res.shotSeq === 'number' && res.shotSeq !== state.shotSeq && !state.animating) {
              refreshState();
            }
          }
        } catch (e) {}
      }
      const live = state.viewMode === '3d' || (state.remotePoses && state.remotePoses.length > 0);
      poseTimer = setTimeout(tick, live ? 55 : 500);
    };
    poseTimer = setTimeout(tick, 55);
  }

  function init() {
    CaromTransport.init();
    const callbacks = {
      getState: () => state,
      setAim: (ang) => { state.aimAngle = ang; },
      setSpin: (sx, sy) => { updateSpin(sx, sy); },
      setPower: (p) => {
        state.power = p;
        const sl = document.getElementById('carom-power-slider');
        const out = document.getElementById('carom-power-val');
        if (sl) sl.value = String(Math.round(p * 100));
        if (out) out.textContent = Math.round(p * 100) + '%';
      },
      onCursorTable: (tx, ty) => { state.lastCursor = [tx, ty]; },
      previewCuePlace: (tx, ty) => {
        const cue = (state.renderBalls || []).find(b => b.id === 0);
        if (cue) { cue.x = tx; cue.y = ty; cue.active = true; }
      },
      commitCuePlace: async (tx, ty) => {
        const r = await CaromTransport.placeBall(tx, ty);
        if (r && r.state) applyStatePayload(r.state);
        else refreshState();
      },
      shoot: () => shootFromControls(),
      shootVector: (dir2, spd) => shootWithVector(dir2, spd)
    };

    const c2 = document.getElementById('carom-2d-canvas');
    const c3 = document.getElementById('carom-3d-canvas');
    if (c2) Carom2DView.bind(c2, callbacks);
    if (c3) Carom3DView.bind(c3, callbacks);
    bindEnglishPad();

    const pwrSl = document.getElementById('carom-power-slider');
    const pwrOut = document.getElementById('carom-power-val');
    if (pwrSl) {
      pwrSl.addEventListener('input', () => {
        state.power = Math.max(0.05, Math.min(1.0, Number(pwrSl.value) / 100));
        if (pwrOut) pwrOut.textContent = pwrSl.value + '%';
      });
    }

    const shootBtn = document.getElementById('carom-shoot-btn');
    if (shootBtn) shootBtn.addEventListener('click', () => { CaromAudio.unlock(); shootFromControls(); });

    document.addEventListener('click', async (ev) => {
      const t = ev.target;
      if (!t || !t.closest) return;
      const viewBtn = t.closest('[data-carom-view]');
      if (viewBtn) {
        setViewMode(viewBtn.getAttribute('data-carom-view'));
        return;
      }
      const camBtn = t.closest('[data-carom-cam]');
      if (camBtn) {
        Carom3DView.setCameraPreset(camBtn.getAttribute('data-carom-cam'));
        return;
      }
      if (t.closest('#carom-vr-btn')) {
        CaromAudio.unlock();
        setViewMode('3d');
        const res = await Carom3DView.enterVR(() => state, callbacks);
        const msgEl = document.getElementById('carom-vr-note');
        if (msgEl) msgEl.textContent = res.ok ? 'WebXR active (90 Hz target).' : (res.error || 'WebXR unavailable');
        return;
      }
      const sndBtn = t.closest('#carom-sound-btn');
      if (sndBtn) {
        const next = !CaromAudio.isEnabled();
        CaromAudio.setEnabled(next);
        sndBtn.textContent = next ? 'Sound: On' : 'Sound: Off';
        sndBtn.setAttribute('aria-pressed', next ? 'true' : 'false');
      }
    });

    const hzSel = document.getElementById('carom-xr-hz');
    if (hzSel) {
      hzSel.addEventListener('change', () => Carom3DView.setXrHzPref(hzSel.value));
    }

    window.caromClient = { getState: () => state, shootVector: shootWithVector };
    window.caromSetViewMode = setViewMode;
    window.caromShoot = shootFromControls;
    window.caromRefreshState = refreshState;
    window.caromOnState = applyStatePayload;
    window.caromOnTableReady = function() {
      refreshState();
      startPoseLoop();
    };

    if (!rafId) rafId = requestAnimationFrame(renderLoop);
    updateDiagnostics();
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', init);
  } else {
    init();
  }

  return {
    init,
    setViewMode,
    refreshState,
    shoot: shootFromControls,
    shootVector: shootWithVector,
    getState: () => state
  };
})();
")

(defparameter *cr-client-js*
  (concatenate 'string
               "(function(){'use strict';"
               *cr-audio-js*
               *cr-transport-js*
               *cr-2d-js*
               *cr-3d-js*
               *cr-app-js*
               "})();")
  "Complete zero-CDN 2D Canvas, 3D WebGL2, WebXR 90Hz, Positional Web Audio, and Multiplayer Avatar client.")
