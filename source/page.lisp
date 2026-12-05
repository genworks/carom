;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; page.lisp -- CSS theme, hero emblem SVG, and session/visitor bootstrap JS.
;;; Carom, WebXR Billiards in Gendl.

(in-package :carom)

(defun cr-esc (x)
  "HTML-escape X cleanly."
  (let ((s (if (stringp x) x (princ-to-string (or x "")))))
    (with-output-to-string (out)
      (loop for c across s
            do (case c
                 (#\& (write-string "&amp;" out))
                 (#\< (write-string "&lt;" out))
                 (#\> (write-string "&gt;" out))
                 (#\" (write-string "&quot;" out))
                 (#\' (write-string "&#39;" out))
                 (t (write-char c out)))))))

(defparameter *cr-hero-svg*
  "<svg viewBox='0 0 180 72' width='180' height='72' aria-hidden='true' style='display:block;margin:0 auto 10px'>
  <line x1='16' y1='60' x2='164' y2='14' stroke='#d4a373' stroke-width='5' stroke-linecap='round'/>
  <line x1='16' y1='14' x2='164' y2='60' stroke='#b07d4f' stroke-width='5' stroke-linecap='round'/>
  <circle cx='90' cy='36' r='16' fill='#18181b' stroke='#d4af37' stroke-width='2'/>
  <circle cx='90' cy='36' r='7.5' fill='#faf8f0'/>
  <text x='90' y='40' text-anchor='middle' font-size='10' font-weight='800' fill='#18181b' font-family='system-ui,sans-serif'>8</text>
  <circle cx='56' cy='40' r='12' fill='#faf8f0' stroke='#d1d5db' stroke-width='1.5'/>
  <circle cx='124' cy='40' r='12' fill='#eab308' stroke='#ca8a04' stroke-width='1.5'/>
  <circle cx='124' cy='40' r='5.5' fill='#faf8f0'/>
  <text x='124' y='43' text-anchor='middle' font-size='8' font-weight='800' fill='#111827' font-family='system-ui,sans-serif'>1</text>
</svg>"
  "Crisp inline SVG emblem for the Carom landing banner.")

(defparameter *cr-favicon-data-uri*
  "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 64 64'%3E%3Crect width='64' height='64' rx='14' fill='%230f4d2e'/%3E%3Crect x='2' y='2' width='60' height='60' rx='12' fill='none' stroke='%231b6b42' stroke-width='2'/%3E%3Ccircle cx='32' cy='32' r='24' fill='%23111317'/%3E%3Cpath d='M16 24A18 18 0 0 1 29 12' fill='none' stroke='%23ffffff' stroke-width='3' stroke-linecap='round' opacity='0.32'/%3E%3Ccircle cx='32' cy='33' r='12.5' fill='%23fbfaf7'/%3E%3Ccircle cx='32' cy='28.8' r='3.9' fill='none' stroke='%23111317' stroke-width='2.6'/%3E%3Ccircle cx='32' cy='36.8' r='4.6' fill='none' stroke='%23111317' stroke-width='2.6'/%3E%3C/svg%3E"
  "Inline SVG favicon data URI for Carom.")

(defparameter *cr-css*
  "
.cr-wrap{max-width:1180px;margin:0 auto;padding:10px 12px 28px;box-sizing:border-box;font-family:system-ui,-apple-system,Segoe UI,Roboto,sans-serif;color:#1f2937;background:#faf7f2}
.cr-wrap *{box-sizing:border-box}
.cr-hero{max-width:940px;margin:10px auto 20px;text-align:center}
.cr-banner{background:radial-gradient(circle at 50% 28%,#217346 0%,#14532d 72%,#0d381e 100%);color:#faf8f0;border-radius:18px;padding:26px 20px 24px;border:5px solid #4a2c1a;box-shadow:0 12px 28px rgba(34,20,10,.22);margin-bottom:20px}
.cr-title{font-family:Georgia,serif;font-size:clamp(32px,5vw,46px);font-weight:700;margin:0 0 6px;letter-spacing:.02em;color:#fffdf6}
.cr-subtitle{font-size:13px;text-transform:uppercase;letter-spacing:.14em;color:#fde68a;font-weight:700;margin:0 0 8px}
.cr-pitch{font-size:17px;color:#e2f5ea;margin:0 auto;max-width:600px;line-height:1.48}
.cr-live-pill{display:inline-block;margin-top:12px;padding:5px 14px;border-radius:999px;background:rgba(255,255,255,.16);color:#fef3c7;font-size:13.5px;font-weight:600}
.cr-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(270px,1fr));gap:16px;text-align:left;margin-bottom:16px}
.cr-card{background:#fff;border:1px solid #e5ddd0;border-radius:14px;padding:20px;box-shadow:0 2px 8px rgba(45,28,16,.06)}
.cr-card h2{font-size:20px;font-weight:700;margin:0 0 8px;color:#3e2723}
.cr-note{font-size:14px;color:#4b5563;line-height:1.45;margin:10px 0 0}
.cr-free{font-size:13.5px;color:#6b7280;margin:14px 0 0}
.cr-colophon{margin:24px 0 6px;text-align:center;font-size:13px;color:#6b7280}
.cr-btn{display:inline-flex;align-items:center;justify-content:center;gap:6px;min-height:44px;padding:9px 16px;border-radius:10px;border:1px solid #cbbba4;background:#fff;color:#2d1c10;font-size:15px;font-weight:600;cursor:pointer;text-decoration:none;transition:background .15s,border-color .15s}
.cr-btn:hover:not(:disabled){background:#f5efe6;border-color:#8c6d46}
.cr-btn:focus-visible{outline:3px solid #d4af37;outline-offset:2px}
.cr-btn-primary{background:#166534;border-color:#14532d;color:#fff}
.cr-btn-primary:hover:not(:disabled){background:#15803d;border-color:#166534}
.cr-btn-brass{background:#92400e;border-color:#78350f;color:#fef3c7}
.cr-btn-brass:hover:not(:disabled){background:#b45309}
.cr-btn-lg{width:100%;padding:12px 20px;font-size:16.5px}
.cr-btn-sm{min-height:38px;padding:6px 12px;font-size:13.5px;border-radius:8px}
.cr-btn-dark{background:rgba(255,255,255,.12);border-color:rgba(212,175,55,.4);color:#faf8f0}
.cr-btn-dark:hover:not(:disabled){background:rgba(255,255,255,.22)}
.cr-btn-dark.cr-active{background:#d4af37;border-color:#b8860b;color:#1f1610}
.cr-topbar{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:10px;background:#2b1b12;color:#faf8f0;padding:10px 14px;border-radius:14px 14px 0 0;border:2px solid #5d4037;border-bottom:none}
.cr-top-group{display:flex;flex-wrap:wrap;align-items:center;gap:8px}
.cr-badge{display:inline-flex;align-items:center;gap:5px;padding:5px 12px;border-radius:999px;font-size:13.5px;font-weight:700;background:rgba(255,255,255,.14);color:#fef3c7}
.cr-badge-turn{background:#d4af37;color:#1f1610}
.cr-seg{display:inline-flex;border-radius:10px;overflow:hidden;border:1px solid rgba(212,175,55,.45)}
.cr-seg button{border:none;border-radius:0;min-height:40px;padding:6px 14px}
.cr-stage{background:#1d1410;border:4px solid #4a2c1a;border-radius:0 0 14px 14px;overflow:hidden;box-shadow:0 12px 28px rgba(0,0,0,.22)}
.cr-canvas-box{position:relative;width:100%;height:min(68vh,560px);min-height:340px;background:#1d1410}
.cr-canvas-box canvas{display:block;width:100%;height:100%;touch-action:none}
.cr-controls{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:14px;padding:12px 16px;background:#f4ede1;border-top:2px solid #cbbba4}
.cr-ctrl-group{display:flex;flex-wrap:wrap;align-items:center;gap:10px}
.cr-spin-wrap{display:flex;align-items:center;gap:10px}
.cr-spin-pad{position:relative;width:54px;height:54px;border-radius:50%;background:radial-gradient(circle at 35% 35%,#fff,#e5dfd3);border:2px solid #5d4037;cursor:crosshair;touch-action:none;flex-shrink:0}
.cr-spin-dot{position:absolute;width:11px;height:11px;border-radius:50%;background:#dc2626;border:1.5px solid #fff;left:50%;top:50%;transform:translate(-50%,-50%);pointer-events:none}
.cr-status-bar{padding:10px 14px;background:#fff;border:1px solid #e5ddd0;border-radius:10px;margin-top:10px;display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:10px;font-size:15px}
.cr-games-box{background:#fff;border:1px solid #e5ddd0;border-radius:14px;padding:18px;margin-bottom:16px}
.cr-games-tbl{width:100%;border-collapse:collapse;margin-top:10px;font-size:14.5px}
.cr-games-tbl th,.cr-games-tbl td{padding:8px 10px;text-align:left;border-bottom:1px solid #eee6da}
.cr-3d-subbar{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px;padding:8px 14px;background:#2b1b12;color:#fde68a;font-size:13px}
select,input[type=text]{min-height:44px;font-size:16px;border-radius:8px;border:1px solid #cbbba4;padding:6px 10px}
"
  "The Games Room walnut/brass/green-baize senior-friendly CSS stylesheet.")

(defun cr-page-js (poll-js arrive-js arrive-link-js key-id act-key-id name-id table-id)
  "Build bootstrap JS linking browser visitor identity and URL ?table= to server controls."
  (format nil "
(function(){
  var keyId = '~a';
  var actKeyId = '~a';
  var nameId = '~a';
  var tableId = '~a';
  var lastSeenTable = '';

  function ensureVisitorKey() {
    var k = '';
    try { k = localStorage.getItem('carom-visitor') || ''; } catch (e) {}
    if (!k || k.length < 8) {
      var chars = 'abcdefghijklmnopqrstuvwxyz0123456789';
      k = 'cr-';
      for (var i = 0; i < 14; i++) k += chars[Math.floor(Math.random() * chars.length)];
      try { localStorage.setItem('carom-visitor', k); } catch (e) {}
    }
    var ke = document.getElementById(keyId);
    var ae = document.getElementById(actKeyId);
    if (ke) ke.value = k;
    if (ae) ae.value = k;
    return k;
  }

  window.caromSyncTableShell = function() {
    var meta = document.getElementById('carom-table-meta');
    var tname = meta ? (meta.getAttribute('data-table') || '') : '';
    var root = document.getElementById('carom-root');
    var hero = document.getElementById('carom-hero');
    var shell = document.getElementById('carom-table-shell');
    if (tname) {
      if (root) root.classList.add('cr-at-table');
      if (hero) hero.style.display = 'none';
      if (shell) shell.style.display = '';
      if (tname !== lastSeenTable) {
        lastSeenTable = tname;
        if (window.caromOnTableReady) window.caromOnTableReady();
      }
    } else {
      lastSeenTable = '';
      if (root) root.classList.remove('cr-at-table');
      if (hero) hero.style.display = '';
      if (shell) shell.style.display = 'none';
    }
  };

  window.caromShareUrl = function(tname, href) {
    if (!tname) return '';
    var u = new URL(href || window.location.href);
    var q = u.searchParams;
    var o = u.origin;
    var out;
    var d = q.get('d');
    var s = q.get('session');
    if (d) {
      out = new URL('/prompt-lab/d/' + encodeURIComponent(d), o);
      out.searchParams.set('d', d);
    } else if (s) {
      out = new URL('/prompt-lab/app', o);
      out.searchParams.set('session', s);
    } else {
      var p = (u.pathname && u.pathname.indexOf('/sessions/') === 0) ? '/' : (u.pathname || '/');
      out = new URL(p, o);
      var b = q.get('backend');
      if (b) out.searchParams.set('backend', b);
    }
    out.searchParams.set('table', tname);
    return out.toString();
  };

  window.caromCopyLink = function(btn) {
    var meta = document.getElementById('carom-table-meta');
    var tname = meta ? (meta.getAttribute('data-table') || '') : '';
    if (!tname) return;
    var text = window.caromShareUrl(tname, window.location.href);
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(text).then(function() {
        var orig = btn.textContent;
        btn.textContent = 'Copied!';
        setTimeout(function(){ btn.textContent = orig; }, 1600);
      }).catch(function(){ window.prompt('Copy table link:', text); });
    } else {
      window.prompt('Copy table link:', text);
    }
  };

  function boot() {
    ensureVisitorKey();
    setInterval(ensureVisitorKey, 800);
    var params = new URLSearchParams(window.location.search);
    var qTable = params.get('table') || '';
    var te = document.getElementById(tableId);
    if (qTable && te) te.value = qTable;
    var ne = document.getElementById(nameId);
    try {
      var savedName = localStorage.getItem('carom-name') || '';
      if (ne && savedName && !ne.value) ne.value = savedName;
      if (ne) ne.addEventListener('change', function(){
        try { localStorage.setItem('carom-name', ne.value); } catch (e) {}
      });
    } catch (e) {}

    var metaWrap = document.getElementById('carom-meta-wrap');
    if (metaWrap && typeof MutationObserver !== 'undefined') {
      new MutationObserver(function(){ window.caromSyncTableShell(); })
        .observe(metaWrap, { childList: true, subtree: true, attributes: true });
    }
    window.caromSyncTableShell();

    setTimeout(function() {
      ensureVisitorKey();
      if (qTable) {
        (function(){ ~a })();
      } else {
        (function(){ ~a })();
      }
    }, 80);

    setInterval(function() {
      if (!document.hidden && typeof gdlAjax === 'function') {
        (function(){ ~a })();
      }
    }, 3000);
  }

  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', boot);
  else boot();
})();
" key-id act-key-id name-id table-id arrive-link-js arrive-js poll-js))
