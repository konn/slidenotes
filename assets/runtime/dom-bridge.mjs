// Browser DOM / KaTeX / Magic Move FLIP / Anchor Measurement bridge
// invoked from Haskell (Miso 1.15) via Slidenotes.Runtime.Bridge.

const keyHandlers = new Map();
const gestureHandlers = new Map();
const resizeHandlers = new Map();
const syncHandlers = new Set();
const widgetEventHandlers = new Set();
const hotReloadHandlers = new Set();
let syncEverOpened = false;
let syncReconnectTimer = null;
let widgetEventsBound = false;
let activeWidgetDrag = null;
let activeWidgetRafId = null;
const lastHoverByWidget = new Map();
let syncChannel = null;
let syncSocket = null;
let laserEnabled = false;
let inkEnabled = false;
let inkColor = "#e11d48";
let inkWidth = 3.5;
let inkStrokesBySlide = new Map();
let activeSlideForInk = 0;
let fullscreenBound = false;
const CURSOR_IDLE_MS = 2000;
let cursorIdleHidden = false;
let cursorIdleTimer = null;

function isFullscreenActive() {
  return Boolean(
    document.fullscreenElement ||
      document.webkitFullscreenElement ||
      document.mozFullScreenElement ||
      document.msFullscreenElement
  );
}

function scheduleCursorIdleHide() {
  if (cursorIdleTimer !== null) {
    clearTimeout(cursorIdleTimer);
    cursorIdleTimer = null;
  }
  if (laserEnabled || inkEnabled) {
    cursorIdleHidden = false;
    return;
  }
  cursorIdleTimer = setTimeout(() => {
    cursorIdleTimer = null;
    if (!laserEnabled && !inkEnabled) {
      cursorIdleHidden = true;
      syncCursorAndFullscreenState();
    }
  }, CURSOR_IDLE_MS);
}

function handlePointerActivityForCursor() {
  if (laserEnabled || inkEnabled) return;
  if (cursorIdleHidden) {
    cursorIdleHidden = false;
    syncCursorAndFullscreenState();
  }
  scheduleCursorIdleHide();
}

function syncCursorAndFullscreenState() {
  const fs = isFullscreenActive();
  const hideCursor = laserEnabled || inkEnabled || cursorIdleHidden;
  if (document.documentElement) {
    document.documentElement.classList.toggle("sn-fullscreen", fs);
    document.documentElement.classList.toggle("sn-hide-cursor", hideCursor);
  }
  const frame = document.getElementById("sn-canvas-frame");
  if (frame) {
    frame.classList.toggle("sn-ink-cursor", inkEnabled);
    frame.classList.toggle("sn-laser-cursor", laserEnabled && !inkEnabled);
  }
  const laserDot = document.getElementById("sn-laser-dot");
  if (laserDot && !laserEnabled) laserDot.classList.remove("sn-laser-on");
  const penDot = document.getElementById("sn-pen-dot");
  if (penDot && !inkEnabled) penDot.classList.remove("sn-pen-on");
}

function ensureFullscreenListeners() {
  if (fullscreenBound) return;
  fullscreenBound = true;
  const onFsChange = () => {
    cursorIdleHidden = false;
    syncCursorAndFullscreenState();
    scheduleCursorIdleHide();
    requestAnimationFrame(() => repaintAllCanvas2D());
  };
  document.addEventListener("fullscreenchange", onFsChange);
  document.addEventListener("webkitfullscreenchange", onFsChange);
  window.addEventListener("pointermove", handlePointerActivityForCursor, {
    passive: true,
  });
  window.addEventListener("pointerdown", handlePointerActivityForCursor, {
    passive: true,
  });
  scheduleCursorIdleHide();
}

function broadcastSyncJson(jsonStr) {
  if (syncChannel) {
    try {
      syncChannel.postMessage(jsonStr);
    } catch (_e) {
      // ignore closed channel
    }
  }
  if (syncSocket && syncSocket.readyState === WebSocket.OPEN) {
    try {
      syncSocket.send(jsonStr);
    } catch (_e) {
      // ignore closed socket
    }
  }
}

function ensureSyncTransport() {
  if (!syncChannel && typeof BroadcastChannel !== "undefined") {
    syncChannel = new BroadcastChannel("slidenotes-sync");
    syncChannel.onmessage = (ev) => {
      const msg = typeof ev.data === "string" ? ev.data : JSON.stringify(ev.data);
      for (const cb of syncHandlers) cb(msg);
    };
  }
  if (
    !syncSocket &&
    typeof WebSocket !== "undefined" &&
    (location.protocol === "http:" || location.protocol === "https:")
  ) {
    const wsProto = location.protocol === "https:" ? "wss:" : "ws:";
    try {
      syncSocket = new WebSocket(`${wsProto}//${location.host}/ws`);
      syncSocket.onopen = () => {
        syncEverOpened = true;
      };
      syncSocket.onmessage = (ev) => {
        const msg = typeof ev.data === "string" ? ev.data : "";
        if (!msg) return;
        if (syncHandlers.size > 0) {
          for (const cb of syncHandlers) cb(msg);
        } else {
          // Handle dev overlay / reload messages even before Wasm/GHCi finishes booting
          try {
            const parsed = JSON.parse(msg);
            if (parsed.type === "dev_error" && window.__snBridge) {
              window.__snBridge.showDevErrorOverlay(parsed.message || "");
            } else if (parsed.type === "dev_clear_error" && window.__snBridge) {
              window.__snBridge.clearDevErrorOverlay();
            } else if (parsed.type === "hot_css" && window.__snBridge) {
              window.__snBridge.hotReloadCss(parsed.revision || String(Date.now()));
            } else if (parsed.type === "reload_deck") {
              window.location.reload();
            }
          } catch (_e) {
            // ignore non-JSON
          }
        }
      };
      syncSocket.onclose = () => {
        syncSocket = null;
        if (syncEverOpened && !syncReconnectTimer) {
          syncReconnectTimer = setTimeout(() => {
            syncReconnectTimer = null;
            ensureSyncTransport();
          }, 1200);
        }
      };
      syncSocket.onerror = () => {
        // Static servers without /ws simply rely on BroadcastChannel
      };
    } catch (_e) {
      syncSocket = null;
    }
  }
}

function renderInkLayer(slideIdx) {
  const host = document.getElementById("sn-ink-layer");
  if (!host) return;
  const strokes = inkStrokesBySlide.get(slideIdx) || [];
  const paths = strokes
    .map((st) => {
      const pts = (st.points || []).map((p) => `${p.x.toFixed(1)},${p.y.toFixed(1)}`).join(" ");
      const op = st.tool === "highlighter" ? 0.35 : 0.95;
      return `<polyline points="${pts}" fill="none" stroke="${st.color}" stroke-width="${st.width}" stroke-linecap="round" stroke-linejoin="round" opacity="${op}"/>`;
    })
    .join("");
  host.innerHTML = `<svg class="sn-ink-svg" viewBox="0 0 1024 576" width="1024" height="576">${paths}</svg>`;
}

function attachPointerTools() {
  ensureFullscreenListeners();
  const frame = document.getElementById("sn-canvas-frame");
  if (!frame || frame.dataset.snPointerBound === "1") return;
  frame.dataset.snPointerBound = "1";

  let drawing = false;
  let currentPoints = [];

  const getLogical = (ev) => {
    const r = frame.getBoundingClientRect();
    const lw = frame.offsetWidth || 1024;
    const lh = frame.offsetHeight || 576;
    const nx = Math.max(0, Math.min(1, (ev.clientX - r.left) / (r.width || 1)));
    const ny = Math.max(0, Math.min(1, (ev.clientY - r.top) / (r.height || 1)));
    return { nx, ny, x: nx * lw, y: ny * lh };
  };

  frame.addEventListener("pointermove", (ev) => {
    const pt = getLogical(ev);
    if (laserEnabled) {
      const dot = document.getElementById("sn-laser-dot");
      if (dot) {
        dot.style.left = `${(pt.nx * 100).toFixed(2)}%`;
        dot.style.top = `${(pt.ny * 100).toFixed(2)}%`;
        dot.classList.add("sn-laser-on");
      }
      broadcastSyncJson(
        JSON.stringify({
          type: "laser_move",
          payload: { active: true, position: { x: pt.nx, y: pt.ny } },
        })
      );
    }
    if (inkEnabled) {
      const penDot = document.getElementById("sn-pen-dot");
      if (penDot) {
        penDot.style.left = `${(pt.nx * 100).toFixed(2)}%`;
        penDot.style.top = `${(pt.ny * 100).toFixed(2)}%`;
        penDot.classList.add("sn-pen-on");
      }
    }
    if (inkEnabled && drawing) {
      currentPoints.push({ x: pt.x, y: pt.y });
      const list = inkStrokesBySlide.get(activeSlideForInk) || [];
      const preview = {
        id: "live",
        slide: activeSlideForInk,
        tool: "pen",
        color: inkColor,
        width: inkWidth,
        points: currentPoints,
      };
      inkStrokesBySlide.set(activeSlideForInk, [...list.filter((s) => s.id !== "live"), preview]);
      renderInkLayer(activeSlideForInk);
    }
  });

  frame.addEventListener("pointerleave", () => {
    const penDot = document.getElementById("sn-pen-dot");
    if (penDot) penDot.classList.remove("sn-pen-on");
  });

  frame.addEventListener("pointerdown", (ev) => {
    if (!inkEnabled) return;
    ev.preventDefault();
    drawing = true;
    const pt = getLogical(ev);
    currentPoints = [{ x: pt.x, y: pt.y }];
    try {
      frame.setPointerCapture(ev.pointerId);
    } catch (_e) {
      // ignore synthetic pointers without active capture
    }
  });

  frame.addEventListener("pointerup", () => {
    if (!drawing) return;
    drawing = false;
    const list = (inkStrokesBySlide.get(activeSlideForInk) || []).filter((s) => s.id !== "live");
    if (currentPoints.length >= 2) {
      const stroke = {
        id: `s-${Date.now()}-${Math.random().toString(36).slice(2, 6)}`,
        slide: activeSlideForInk,
        tool: "pen",
        color: inkColor,
        width: inkWidth,
        points: currentPoints,
      };
      list.push(stroke);
      inkStrokesBySlide.set(activeSlideForInk, list);
      renderInkLayer(activeSlideForInk);
      broadcastSyncJson(JSON.stringify({ type: "ink_stroke", stroke }));
    }
    currentPoints = [];
  });
}

function parseClickVisible(spec, clickIdx) {
  if (!spec) return true;
  const s = String(spec).trim();
  if (s === "0" || s === "always") return true;
  if (s.includes("..")) {
    const [loStr, hiStr] = s.split("..");
    const lo = parseInt(loStr, 10);
    const hi = parseInt(hiStr, 10);
    if (!Number.isNaN(lo) && !Number.isNaN(hi)) {
      return clickIdx >= lo && clickIdx <= hi;
    }
    return true;
  }
  const n = parseInt(s, 10);
  return Number.isNaN(n) ? true : clickIdx >= n;
}

function parseHighlightLines(spec, stepIdx) {
  const parts = String(spec).split("|");
  if (parts.length === 0) return null;
  const clamped = Math.max(0, Math.min(parts.length - 1, stepIdx));
  const tok = parts[clamped].trim().toLowerCase();
  if (!tok || tok === "all" || tok === "*") return null;
  const set = new Set();
  for (const seg of tok.split(",")) {
    const t = seg.trim();
    if (t.includes("-")) {
      const [a, b] = t.split("-").map((x) => parseInt(x.trim(), 10));
      if (!Number.isNaN(a) && !Number.isNaN(b)) {
        for (let i = a; i <= b; i++) set.add(i);
      }
    } else {
      const n = parseInt(t, 10);
      if (!Number.isNaN(n)) set.add(n);
    }
  }
  return set;
}

function renderMathIn(root, macrosObj) {
  if (!root || typeof window.katex === "undefined") return;
  const nodes = root.querySelectorAll(".sn-math");
  for (const el of nodes) {
    if (el.dataset.katexRendered === "1") continue;
    const tex = el.textContent || "";
    const displayMode = el.classList.contains("sn-math-display");
    try {
      window.katex.render(tex, el, {
        displayMode,
        throwOnError: false,
        trust: true,
        strict: false,
        macros: { ...(macrosObj || {}) },
      });
      el.dataset.katexRendered = "1";
    } catch (_err) {
      // Restore raw TeX if KaTeX throws a non-ParseError exception
      el.textContent = tex;
    }
  }
}

function toLogicalRect(el, frameRect, logicalW, logicalH) {
  const r = el.getBoundingClientRect();
  const sx = frameRect.width > 0 ? logicalW / frameRect.width : 1;
  const sy = frameRect.height > 0 ? logicalH / frameRect.height : 1;
  return {
    x: (r.left - frameRect.left) * sx,
    y: (r.top - frameRect.top) * sy,
    w: r.width * sx,
    h: r.height * sy,
  };
}

function captureMoveRects(host) {
  const map = new Map();
  if (!host) return map;
  const frame = document.getElementById("sn-canvas-frame") || host;
  const frameRect = frame.getBoundingClientRect();
  const lw = frame.offsetWidth || 1024;
  const lh = frame.offsetHeight || 576;
  for (const el of host.querySelectorAll("[data-move]")) {
    const key = el.getAttribute("data-move");
    if (key) {
      map.set(key, toLogicalRect(el, frameRect, lw, lh));
    }
  }
  return map;
}

function playMagicMove(host, prevRects) {
  if (!host || prevRects.size === 0) return;
  const frame = document.getElementById("sn-canvas-frame") || host;
  const frameRect = frame.getBoundingClientRect();
  const lw = frame.offsetWidth || 1024;
  const lh = frame.offsetHeight || 576;
  for (const el of host.querySelectorAll("[data-move]")) {
    const key = el.getAttribute("data-move");
    const first = key ? prevRects.get(key) : null;
    if (!first) continue;
    const last = toLogicalRect(el, frameRect, lw, lh);
    const dx = first.x - last.x;
    const dy = first.y - last.y;
    const sw = last.w > 0 ? first.w / last.w : 1;
    const sh = last.h > 0 ? first.h / last.h : 1;
    if (
      Math.abs(dx) < 0.5 &&
      Math.abs(dy) < 0.5 &&
      Math.abs(sw - 1) < 0.01 &&
      Math.abs(sh - 1) < 0.01
    ) {
      continue;
    }
    el.style.transformOrigin = "top left";
    el.animate(
      [
        { transform: `translate(${dx}px, ${dy}px) scale(${sw}, ${sh})` },
        { transform: "translate(0px, 0px) scale(1, 1)" },
      ],
      {
        duration: 520,
        easing: "cubic-bezier(0.22, 1, 0.36, 1)",
        fill: "none",
      }
    );
  }
}

function applyClicksToRoot(root, clickIdx, dir) {
  if (!root) return;
  const snap = dir !== "forward";
  root.classList.toggle("sn-snap-mode", snap);

  for (const el of root.querySelectorAll(".sn-click, [data-click]")) {
    const spec = el.getAttribute("data-click");
    const visible = parseClickVisible(spec, clickIdx);
    const wasVisible = el.classList.contains("sn-visible");
    const newlyRevealed = visible && !wasVisible;
    const anim = el.getAttribute("data-anim");
    if (anim) el.classList.add(`sn-anim-${anim}`);
    const delay = el.getAttribute("data-delay");
    const dur = el.getAttribute("data-dur");
    const ease = el.getAttribute("data-ease");
    if (delay) el.style.setProperty("--sn-delay", delay);
    if (dur) el.style.setProperty("--sn-dur", dur);
    if (ease) el.style.setProperty("--sn-ease", ease);
    el.classList.toggle("sn-visible", visible);
    el.classList.toggle("sn-hidden", !visible);
    if (visible) {
      el.classList.toggle("sn-snap", snap || !newlyRevealed);
    } else {
      el.classList.remove("sn-snap");
    }
  }

  for (const el of root.querySelectorAll("[data-class-at]")) {
    const raw = el.getAttribute("data-class-at") || "";
    for (const rule of raw.split(",")) {
      const idx = rule.indexOf(":");
      if (idx < 0) continue;
      const clickPart = rule.slice(0, idx).trim();
      const clsPart = rule.slice(idx + 1).trim();
      if (!clsPart) continue;
      const active = parseClickVisible(clickPart, clickIdx);
      for (const c of clsPart.split(/\s+/)) {
        if (c) el.classList.toggle(c, active);
      }
    }
  }

  for (const block of root.querySelectorAll(".sn-code-block[data-hl]")) {
    const hlSpec = block.getAttribute("data-hl") || "";
    const activeLines = parseHighlightLines(hlSpec, clickIdx);
    const lines = block.querySelectorAll("code.sourceCode > span");
    lines.forEach((lineEl, i) => {
      const lineNo = i + 1;
      if (activeLines === null) {
        lineEl.classList.remove("sn-code-dim", "sn-code-focus");
      } else {
        const hit = activeLines.has(lineNo);
        lineEl.classList.toggle("sn-code-focus", hit);
        lineEl.classList.toggle("sn-code-dim", !hit);
      }
    });
  }
}

function measureOverlayIn(root, frameEl, logicalW, logicalH) {
  const anchors = {};
  const connectors = [];
  const rings = [];
  if (!root || !frameEl) {
    return JSON.stringify({ anchors, connectors, rings });
  }
  const frameRect = frameEl.getBoundingClientRect();

  for (const el of root.querySelectorAll("[id], [data-anchor]")) {
    if (
      el.classList.contains("sn-connector") ||
      el.classList.contains("sn-ring")
    ) {
      continue;
    }
    const rect = toLogicalRect(el, frameRect, logicalW, logicalH);
    const id = el.getAttribute("id");
    const anchor = el.getAttribute("data-anchor");
    if (id) anchors[id] = rect;
    if (anchor) anchors[anchor] = rect;
  }

  const numOr = (v, fallback) => {
    if (v == null || v === "") return fallback;
    const n = parseFloat(v);
    return Number.isNaN(n) ? fallback : n;
  };
  const optNum = (v) => {
    if (v == null || v === "") return null;
    const n = parseFloat(v);
    return Number.isNaN(n) ? null : n;
  };

  for (const el of root.querySelectorAll(".sn-connector")) {
    const from = el.getAttribute("data-from");
    const to = el.getAttribute("data-to");
    if (!from || !to) continue;
    connectors.push({
      from,
      to,
      bend: numOr(el.getAttribute("data-bend"), 0),
      out: optNum(el.getAttribute("data-out")),
      in: optNum(el.getAttribute("data-in")),
      elbow: el.getAttribute("data-elbow") || "",
      arrow: el.getAttribute("data-arrow") || "end",
      lineStyle: el.getAttribute("data-line-style") || "solid",
      color: el.getAttribute("data-color") || "accent",
      stroke: numOr(el.getAttribute("data-stroke"), 2.5),
      pad: numOr(el.getAttribute("data-pad"), 6),
      click: el.getAttribute("data-click"),
      anim: el.getAttribute("data-anim"),
      labelHtml: el.innerHTML.trim(),
    });
  }

  for (const el of root.querySelectorAll(".sn-ring")) {
    const target = el.getAttribute("data-target");
    if (!target) continue;
    rings.push({
      target,
      shape: el.getAttribute("data-shape") || "ellipse",
      pad: numOr(el.getAttribute("data-pad"), 6),
      color: el.getAttribute("data-color") || "accent",
      stroke: numOr(el.getAttribute("data-stroke"), 2.5),
      click: el.getAttribute("data-click"),
      anim: el.getAttribute("data-anim"),
    });
  }

  return JSON.stringify({ anchors, connectors, rings });
}

function emitWidgetEvent(idx, payload) {
  const json = JSON.stringify(payload);
  for (const cb of widgetEventHandlers) {
    cb(idx, json);
  }
}

const C2_CAPS = ["butt", "round", "square"];
const C2_JOINS = ["miter", "round", "bevel"];
const C2_ALIGNS = ["left", "center", "right"];
const C2_BASES = ["alphabetic", "middle", "top", "bottom"];

function decodeHtmlAttr(s) {
  if (!s || s.indexOf("&") === -1) return s;
  return s
    .replace(/&quot;/g, '"')
    .replace(/&#39;/g, "'")
    .replace(/&lt;/g, "<")
    .replace(/&gt;/g, ">")
    .replace(/&amp;/g, "&");
}

function paintCanvas2DElement(canvas, rawJson) {
  if (!canvas || !rawJson) return;
  let frame = canvas.__snParsedFrame;
  if (canvas.__snRawCmds !== rawJson || !frame) {
    try {
      frame = JSON.parse(rawJson);
    } catch (_e) {
      return;
    }
    canvas.__snRawCmds = rawJson;
    canvas.__snParsedFrame = frame;
  }
  const w = Number(frame.width) || parseFloat(canvas.getAttribute("data-sn-w")) || 640;
  const h = Number(frame.height) || parseFloat(canvas.getAttribute("data-sn-h")) || 310;
  const dpr = Math.max(1, window.devicePixelRatio || 1);
  const rect = canvas.getBoundingClientRect();
  const scaleX = rect.width > 1 ? (rect.width * dpr) / w : dpr;
  const scaleY = rect.height > 1 ? (rect.height * dpr) / h : dpr;
  // Match true physical screen pixels (DPR * CSS stage transform scale),
  // with at least 2x supersampling for crisp diagonals/text and a 4096px GPU cap.
  const desiredScale = Math.max(dpr, 2, scaleX, scaleY);
  const effScale = Math.min(desiredScale, 4096 / Math.max(w, h, 1));
  const backingW = Math.max(1, Math.round(w * effScale));
  const backingH = Math.max(1, Math.round(h * effScale));
  const renderKey = `${backingW}x${backingH}:${rawJson}`;
  if (canvas.__snLastRenderKey === renderKey) return;
  canvas.__snLastRenderKey = renderKey;
  if (canvas.width !== backingW) canvas.width = backingW;
  if (canvas.height !== backingH) canvas.height = backingH;
  const ctx = canvas.getContext("2d");
  if (!ctx) return;
  ctx.setTransform(backingW / w, 0, 0, backingH / h, 0, 0);
  ctx.clearRect(0, 0, w, h);
  const cmds = frame.commands;
  if (!Array.isArray(cmds)) return;
  for (let i = 0; i < cmds.length; i++) {
    const c = cmds[i];
    switch (c[0]) {
      case "sv":
        ctx.save();
        break;
      case "rs":
        ctx.restore();
        break;
      case "tr":
        ctx.transform(c[1], c[2], c[3], c[4], c[5], c[6]);
        break;
      case "bp":
        ctx.beginPath();
        break;
      case "m":
        ctx.moveTo(c[1], c[2]);
        break;
      case "l":
        ctx.lineTo(c[1], c[2]);
        break;
      case "c":
        ctx.bezierCurveTo(c[1], c[2], c[3], c[4], c[5], c[6]);
        break;
      case "z":
        ctx.closePath();
        break;
      case "f":
        if (c[1] === 1) ctx.fill("evenodd");
        else ctx.fill();
        break;
      case "s":
        ctx.stroke();
        break;
      case "fs":
        ctx.fillStyle = `rgba(${c[1]},${c[2]},${c[3]},${c[4]})`;
        break;
      case "ss":
        ctx.strokeStyle = `rgba(${c[1]},${c[2]},${c[3]},${c[4]})`;
        break;
      case "lw":
        ctx.lineWidth = c[1];
        break;
      case "lc":
        ctx.lineCap = C2_CAPS[c[1]] || "butt";
        break;
      case "lj":
        ctx.lineJoin = C2_JOINS[c[1]] || "miter";
        break;
      case "ld":
        ctx.setLineDash(c[1] || []);
        ctx.lineDashOffset = c[2] || 0;
        break;
      case "al":
        ctx.globalAlpha = c[1];
        break;
      case "fn":
        ctx.font = c[1];
        break;
      case "ta":
        ctx.textAlign = C2_ALIGNS[c[1]] || "left";
        break;
      case "tb":
        ctx.textBaseline = C2_BASES[c[1]] || "alphabetic";
        break;
      case "ft":
        ctx.fillText(c[1], c[2], c[3]);
        break;
      default:
        break;
    }
  }
}

function repaintAllCanvas2D() {
  const host = document.getElementById("sn-slide-host");
  if (!host) return;
  host.querySelectorAll("canvas[data-sn-canvas-2d]").forEach((c) => {
    const raw = c.__snRawCmds || c.getAttribute("data-sn-cmds") || "";
    if (raw) paintCanvas2DElement(c, raw);
  });
}

function findWidgetIndex(el) {
  const host = document.getElementById("sn-slide-host");
  if (!host || !el) return -1;
  const widgetEl = el.closest(".sn-widget[data-widget]");
  if (!widgetEl) return -1;
  const list = Array.from(host.querySelectorAll(".sn-widget[data-widget]"));
  return list.indexOf(widgetEl);
}

function captureCanvasMapper(canvasEl) {
  if (typeof canvasEl.getScreenCTM === "function") {
    const ctm = canvasEl.getScreenCTM();
    if (ctm) {
      const inv = ctm.inverse();
      return (clientX, clientY) => {
        const pt = new DOMPoint(clientX, clientY).matrixTransform(inv);
        return { x: pt.x, y: pt.y };
      };
    }
  }
  const rect = canvasEl.getBoundingClientRect();
  if (rect.width <= 0 || rect.height <= 0) {
    return () => ({ x: 0, y: 0 });
  }
  const dataW = parseFloat(canvasEl.getAttribute("data-sn-w"));
  const dataH = parseFloat(canvasEl.getAttribute("data-sn-h"));
  const vb = canvasEl.viewBox && canvasEl.viewBox.baseVal;
  const vbW = dataW > 0 ? dataW : vb && vb.width > 0 ? vb.width : rect.width;
  const vbH = dataH > 0 ? dataH : vb && vb.height > 0 ? vb.height : rect.height;
  const vbX = dataW > 0 ? 0 : vb ? vb.x : 0;
  const vbY = dataH > 0 ? 0 : vb ? vb.y : 0;
  return (clientX, clientY) => ({
    x: vbX + ((clientX - rect.left) / rect.width) * vbW,
    y: vbY + ((clientY - rect.top) / rect.height) * vbH,
  });
}

function ensureWidgetEventDelegation() {
  if (widgetEventsBound) return;
  widgetEventsBound = true;

  document.addEventListener("pointerdown", (ev) => {
    const canvas = ev.target && ev.target.closest ? ev.target.closest("[data-sn-canvas]") : null;
    if (!canvas) return;
    const idx = findWidgetIndex(canvas);
    if (idx < 0) return;
    ev.preventDefault();
    ev.stopPropagation();
    const mapPoint = captureCanvasMapper(canvas);
    const pt = mapPoint(ev.clientX, ev.clientY);
    activeWidgetDrag = {
      idx,
      mapPoint,
      lastPt: pt,
      pending: [],
      rafId: null,
    };
    emitWidgetEvent(idx, [{ type: "pointerdown", x: pt.x, y: pt.y }]);
  });

  window.addEventListener(
    "pointermove",
    (ev) => {
      const drag = activeWidgetDrag;
      if (!drag) return;
      const pt = drag.mapPoint(ev.clientX, ev.clientY);
      const dx = pt.x - drag.lastPt.x;
      const dy = pt.y - drag.lastPt.y;
      if (dx * dx + dy * dy < 16) return;
      drag.lastPt = pt;
      drag.pending.push({ type: "pointermove", x: pt.x, y: pt.y });
      if (drag.rafId === null) {
        drag.rafId = requestAnimationFrame(() => {
          drag.rafId = null;
          if (drag.pending.length > 0) {
            const batch = drag.pending;
            drag.pending = [];
            emitWidgetEvent(drag.idx, batch);
          }
        });
      }
    },
    { passive: true }
  );

  const endDrag = () => {
    const drag = activeWidgetDrag;
    if (!drag) return;
    activeWidgetDrag = null;
    if (drag.rafId !== null) {
      cancelAnimationFrame(drag.rafId);
      drag.rafId = null;
    }
    const batch = drag.pending;
    drag.pending = [];
    batch.push({ type: "pointerup" });
    emitWidgetEvent(drag.idx, batch);
  };
  window.addEventListener("pointerup", endDrag);
  window.addEventListener("pointercancel", endDrag);

  document.addEventListener("click", (ev) => {
    const actEl = ev.target && ev.target.closest ? ev.target.closest("[data-sn-action]") : null;
    if (!actEl) return;
    const idx = findWidgetIndex(actEl);
    if (idx < 0) return;
    const name = actEl.getAttribute("data-sn-action");
    if (!name) return;
    ev.stopPropagation();
    emitWidgetEvent(idx, { type: "action", name });
  });

  let activeCanvasHover = null;
  let hoverRafId = null;
  let pendingCanvasHover = null;

  document.addEventListener(
    "pointermove",
    (ev) => {
      if (activeWidgetDrag) return;
      const canvas =
        ev.target && ev.target.closest ? ev.target.closest("[data-sn-canvas-hover]") : null;
      if (!canvas) {
        if (activeCanvasHover) {
          const prevIdx = activeCanvasHover.idx;
          activeCanvasHover = null;
          pendingCanvasHover = null;
          if (hoverRafId !== null) {
            cancelAnimationFrame(hoverRafId);
            hoverRafId = null;
          }
          emitWidgetEvent(prevIdx, [{ type: "pointerhover" }]);
        }
        return;
      }
      const idx = findWidgetIndex(canvas);
      if (idx < 0) return;
      if (!activeCanvasHover || activeCanvasHover.el !== canvas) {
        activeCanvasHover = { idx, el: canvas, mapPoint: captureCanvasMapper(canvas) };
      }
      const pt = activeCanvasHover.mapPoint(ev.clientX, ev.clientY);
      pendingCanvasHover = { idx, x: pt.x, y: pt.y };
      if (hoverRafId === null) {
        hoverRafId = requestAnimationFrame(() => {
          hoverRafId = null;
          if (pendingCanvasHover) {
            const evObj = pendingCanvasHover;
            pendingCanvasHover = null;
            emitWidgetEvent(evObj.idx, [{ type: "pointerhover", x: evObj.x, y: evObj.y }]);
          }
        });
      }
    },
    { passive: true }
  );

  document.addEventListener("pointerover", (ev) => {
    const host = document.getElementById("sn-slide-host");
    if (!host || !host.contains(ev.target)) return;
    const hoverEl = ev.target && ev.target.closest ? ev.target.closest("[data-sn-hover]") : null;
    const widgetEl = ev.target && ev.target.closest ? ev.target.closest(".sn-widget[data-widget]") : null;
    if (hoverEl) {
      const idx = findWidgetIndex(hoverEl);
      if (idx < 0) return;
      const hoverId = hoverEl.getAttribute("data-sn-hover");
      if (lastHoverByWidget.get(idx) !== hoverId) {
        lastHoverByWidget.set(idx, hoverId);
        emitWidgetEvent(idx, { type: "hover", id: hoverId });
      }
    } else if (widgetEl) {
      const idx = findWidgetIndex(widgetEl);
      if (idx >= 0 && lastHoverByWidget.get(idx) != null) {
        lastHoverByWidget.delete(idx);
        emitWidgetEvent(idx, { type: "hover", id: null });
      }
    } else {
      for (const idx of Array.from(lastHoverByWidget.keys())) {
        lastHoverByWidget.delete(idx);
        emitWidgetEvent(idx, { type: "hover", id: null });
      }
    }
  });
}

function measureViewportBox() {
  const inner = document.querySelector(".sn-viewport-inner");
  if (inner) {
    const r = inner.getBoundingClientRect();
    if (r.width > 1 && r.height > 1) {
      return { w: r.width, h: r.height };
    }
  }
  const vp = document.querySelector(".sn-viewport");
  if (vp) {
    const cs = window.getComputedStyle(vp);
    const padX = (parseFloat(cs.paddingLeft) || 0) + (parseFloat(cs.paddingRight) || 0);
    const padY = (parseFloat(cs.paddingTop) || 0) + (parseFloat(cs.paddingBottom) || 0);
    const r = vp.getBoundingClientRect();
    const w = Math.max(1, r.width - padX);
    const h = Math.max(1, r.height - padY);
    if (w > 1 && h > 1) {
      return { w, h };
    }
  }
  const vv = window.visualViewport;
  if (vv && (!vv.scale || Math.abs(vv.scale - 1) < 0.02)) {
    return { w: Math.max(1, vv.width), h: Math.max(1, vv.height) };
  }
  return {
    w: Math.max(1, document.documentElement.clientWidth || window.innerWidth || 1024),
    h: Math.max(1, document.documentElement.clientHeight || window.innerHeight || 576),
  };
}

export function installSnBridge() {
  let lastPrintPage = null;

  window.__snBridge = {
    readManifestText() {
      const el = document.getElementById("sn-manifest");
      return el ? el.textContent || "" : null;
    },

    readViewportWidth() {
      return measureViewportBox().w;
    },

    readViewportHeight() {
      return measureViewportBox().h;
    },

    swapSlide(slideIdx, clickIdx, dir, transitionName, macrosJson) {
      const host = document.getElementById("sn-slide-host");
      const tpl = document.getElementById(`sn-slide-${slideIdx}`);
      if (!host || !tpl) return;

      const prevMove = dir === "forward" ? captureMoveRects(host) : new Map();
      let macros = {};
      try {
        macros = JSON.parse(macrosJson || "{}");
      } catch (_e) {
        macros = {};
      }

      host.innerHTML = "";
      host.appendChild(tpl.content.cloneNode(true));
      renderMathIn(host, macros);
      applyClicksToRoot(host, clickIdx, dir);
      activeSlideForInk = slideIdx;
      activeWidgetDrag = null;
      lastHoverByWidget.clear();
      renderInkLayer(slideIdx);
      attachPointerTools();

      // Apply slide transition class on forward navigation and clear it once
      // the animation finishes so the browser drops any GPU compositor layer
      // and keeps text vector-rasterized at the scaled display resolution.
      if (!host.dataset.snTrCleanupBound) {
        host.dataset.snTrCleanupBound = "1";
        const clearTransitionClasses = (ev) => {
          if (ev.target !== host) return;
          for (const c of Array.from(host.classList)) {
            if (c.startsWith("sn-tr-")) host.classList.remove(c);
          }
        };
        host.addEventListener("animationend", clearTransitionClasses);
        host.addEventListener("animationcancel", clearTransitionClasses);
      }
      for (const c of Array.from(host.classList)) {
        if (c.startsWith("sn-tr-")) host.classList.remove(c);
      }
      if (dir === "forward" && transitionName && transitionName !== "none") {
        // Trigger reflow so CSS keyframes replay reliably
        void host.offsetWidth;
        host.classList.add(`sn-tr-${transitionName}`);
      }

      if (
        dir === "forward" &&
        prevMove.size > 0 &&
        (transitionName === "magic-move" || host.querySelector("[data-move]"))
      ) {
        playMagicMove(host, prevMove);
      }
    },

    applyClickStep(clickIdx, dir) {
      const host = document.getElementById("sn-slide-host");
      applyClicksToRoot(host, clickIdx, dir);
    },

    measureOverlayJson(logicalW, logicalH) {
      const host = document.getElementById("sn-slide-host");
      const frame = document.getElementById("sn-canvas-frame") || host;
      return measureOverlayIn(host, frame, logicalW, logicalH);
    },

    mountOverlaySvg(svgHtml) {
      const overlayHost = document.getElementById("sn-overlay-host");
      if (!overlayHost) return;
      overlayHost.innerHTML = svgHtml || "";
    },

    discoverWidgetsJson() {
      const host = document.getElementById("sn-slide-host");
      if (!host) return "[]";
      const out = [];
      const widgets = host.querySelectorAll(".sn-widget[data-widget]");
      widgets.forEach((el, idx) => {
        const name = el.getAttribute("data-widget") || "";
        let props = {};
        try {
          props = JSON.parse(el.getAttribute("data-props") || "{}");
        } catch (_e) {
          props = {};
        }
        const slots = {};
        for (const tpl of el.querySelectorAll(":scope > template[data-slot]")) {
          const sName = tpl.getAttribute("data-slot") || "default";
          slots[sName] = tpl.innerHTML;
        }
        // Resolve indirect #fragment references in props (e.g. body="#side-note")
        for (const [k, v] of Object.entries(props)) {
          if (typeof v === "string" && v.startsWith("#")) {
            const frag = document.getElementById(`sn-frag-${v.slice(1)}`);
            if (frag) slots[k] = frag.innerHTML;
          }
        }
        const rect = el.getBoundingClientRect();
        out.push({
          idx,
          name,
          props,
          slots,
          width: Math.max(240, el.offsetWidth || rect.width || 640),
          height: Math.max(140, el.offsetHeight || rect.height || 260),
        });
      });
      return JSON.stringify(out);
    },

    mountWidgetHtml(idx, html, macrosJson) {
      const host = document.getElementById("sn-slide-host");
      if (!host) return;
      const widgets = host.querySelectorAll(".sn-widget[data-widget]");
      const el = widgets[idx];
      if (!el) return;
      let target = el.querySelector(":scope > .sn-widget-render");
      if (!target) {
        target = document.createElement("div");
        target.className = "sn-widget-render";
        el.insertBefore(target, el.firstChild);
      }
      const rawHtml = html || "";
      const hasCanvas2d = rawHtml.includes("data-sn-canvas-2d");
      const oldCanvases = hasCanvas2d
        ? Array.from(target.querySelectorAll("canvas[data-sn-canvas-2d]"))
        : [];
      if (oldCanvases.length > 0) {
        const shell = rawHtml.replace(/ data-sn-cmds="[^"]*"/g, "");
        if (shell === target.__snLastShell) {
          const matches = Array.from(rawHtml.matchAll(/ data-sn-cmds="([^"]*)"/g));
          if (matches.length === oldCanvases.length) {
            for (let i = 0; i < oldCanvases.length; i++) {
              const decoded = decodeHtmlAttr(matches[i][1]);
              paintCanvas2DElement(oldCanvases[i], decoded);
            }
            return;
          }
        }
        const tpl = document.createElement("template");
        tpl.innerHTML = rawHtml;
        const newCanvases = Array.from(tpl.content.querySelectorAll("canvas[data-sn-canvas-2d]"));
        if (newCanvases.length === oldCanvases.length) {
          const pendingPaints = [];
          for (let i = 0; i < newCanvases.length; i++) {
            const live = oldCanvases[i];
            const fresh = newCanvases[i];
            for (const attr of Array.from(fresh.attributes)) {
              if (attr.name !== "data-sn-cmds") {
                live.setAttribute(attr.name, attr.value);
              }
            }
            const cmdsJson = fresh.getAttribute("data-sn-cmds") || "";
            fresh.replaceWith(live);
            pendingPaints.push([live, cmdsJson]);
          }
          target.replaceChildren(tpl.content);
          target.__snLastShell = shell;
          for (const [live, cmdsJson] of pendingPaints) {
            paintCanvas2DElement(live, cmdsJson);
          }
        } else {
          target.innerHTML = rawHtml;
          target.__snLastShell = shell;
          target.querySelectorAll("canvas[data-sn-canvas-2d]").forEach((c) => {
            paintCanvas2DElement(c, c.getAttribute("data-sn-cmds") || "");
          });
        }
      } else {
        target.innerHTML = rawHtml;
        target.__snLastShell = hasCanvas2d ? rawHtml.replace(/ data-sn-cmds="[^"]*"/g, "") : null;
        if (hasCanvas2d) {
          target.querySelectorAll("canvas[data-sn-canvas-2d]").forEach((c) => {
            paintCanvas2DElement(c, c.getAttribute("data-sn-cmds") || "");
          });
        }
      }
      if (target.querySelector(".sn-math")) {
        let macros = {};
        try {
          macros = JSON.parse(macrosJson || "{}");
        } catch (_e) {
          macros = {};
        }
        renderMathIn(target, macros);
      }
    },

    prepareWidgetCanvases(idx) {
      const host = document.getElementById("sn-slide-host");
      if (!host) return [];
      const widgets = host.querySelectorAll(".sn-widget[data-widget]");
      const el = widgets[idx];
      if (!el) return [];
      const canvases = el.querySelectorAll("canvas[data-sn-canvas-2d]");
      if (canvases.length === 0) return [];
      const dpr = Math.max(1, Math.min(3, window.devicePixelRatio || 1));
      const out = [];
      canvases.forEach((canvas) => {
        const w = parseFloat(canvas.getAttribute("data-sn-w")) || 640;
        const h = parseFloat(canvas.getAttribute("data-sn-h")) || 310;
        const backingW = Math.max(1, Math.round(w * dpr));
        const backingH = Math.max(1, Math.round(h * dpr));
        if (canvas.width !== backingW) canvas.width = backingW;
        if (canvas.height !== backingH) canvas.height = backingH;
        const ctx = canvas.getContext("2d");
        if (!ctx) return;
        ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
        ctx.clearRect(0, 0, w, h);
        out.push({ ctx, cmds: canvas.getAttribute("data-sn-cmds") || "" });
      });
      return out;
    },

    stopWidgetAnimation() {
      if (activeWidgetRafId !== null) {
        cancelAnimationFrame(activeWidgetRafId);
        activeWidgetRafId = null;
      }
    },

    startWidgetAnimation(maxMs, onFrame) {
      this.stopWidgetAnimation();
      const startTs = performance.now();
      let prevTs = startTs;
      const tick = (now) => {
        activeWidgetRafId = null;
        const dtSec = Math.min(0.05, Math.max(0.001, (now - prevTs) / 1000));
        prevTs = now;
        if (now - startTs >= maxMs) {
          onFrame(dtSec, true);
          return;
        }
        activeWidgetRafId = requestAnimationFrame(tick);
        onFrame(dtSec, false);
      };
      activeWidgetRafId = requestAnimationFrame(tick);
    },

    clearPrintRoot() {
      const root = document.getElementById("sn-print-root");
      if (root) root.innerHTML = "";
      lastPrintPage = null;
    },

    appendPrintPage(slideIdx, clickIdx, macrosJson, logicalW, logicalH) {
      const root = document.getElementById("sn-print-root");
      const tpl = document.getElementById(`sn-slide-${slideIdx}`);
      if (!root || !tpl) return "{}";
      let macros = {};
      try {
        macros = JSON.parse(macrosJson || "{}");
      } catch (_e) {
        macros = {};
      }
      const page = document.createElement("div");
      page.className = "sn-print-page";
      page.style.width = `${logicalW}px`;
      page.style.height = `${logicalH}px`;
      page.appendChild(tpl.content.cloneNode(true));
      root.appendChild(page);
      renderMathIn(page, macros);
      applyClicksToRoot(page, clickIdx, "jump");
      lastPrintPage = page;
      return measureOverlayIn(page, page, logicalW, logicalH);
    },

    mountLastPrintOverlaySvg(svgHtml) {
      if (!lastPrintPage || !svgHtml) return;
      const overlay = document.createElement("div");
      overlay.className = "sn-overlay-host";
      overlay.innerHTML = svgHtml;
      lastPrintPage.appendChild(overlay);
    },

    markReady() {
      const finish = () => {
        window.__slidenotesReady = true;
      };
      if (document.fonts && document.fonts.ready) {
        document.fonts.ready.then(finish, finish);
      } else {
        finish();
      }
    },

    syncHash(hashStr) {
      if (window.history && window.history.replaceState) {
        window.history.replaceState(null, "", hashStr);
      }
    },

    addKeyListener(repeatInitialMs, repeatIntervalMs, cb) {
      let lastFireAt = 0;
      let firstRepeatSeen = false;
      const onKeyDown = (ev) => {
        const tag = ev.target && ev.target.tagName ? ev.target.tagName.toLowerCase() : "";
        if (
          tag === "input" ||
          tag === "textarea" ||
          (ev.target && ev.target.isContentEditable)
        ) {
          return;
        }
        const now = performance.now();
        if (ev.repeat) {
          const threshold = firstRepeatSeen ? repeatIntervalMs : repeatInitialMs;
          if (now - lastFireAt < threshold) return;
          firstRepeatSeen = true;
        } else {
          firstRepeatSeen = false;
        }
        lastFireAt = now;
        cb(ev);
      };
      const onKeyUp = () => {
        firstRepeatSeen = false;
      };
      window.addEventListener("keydown", onKeyDown);
      window.addEventListener("keyup", onKeyUp);
      keyHandlers.set(cb, { onKeyDown, onKeyUp });
    },

    removeKeyListener(cb) {
      const rec = keyHandlers.get(cb);
      if (!rec) return;
      window.removeEventListener("keydown", rec.onKeyDown);
      window.removeEventListener("keyup", rec.onKeyUp);
      keyHandlers.delete(cb);
    },

    addGestureListener(waitDoubleTap, waitDoubleClick, cb) {
      const DOUBLE_MS = 280;
      const DOUBLE_DIST = 36;
      const TAP_MAX_MOVE = 14;
      const TAP_MAX_MS = 400;
      const SWIPE_MIN_DIST = 42;
      const SWIPE_MAX_MS = 900;
      const GHOST_CLICK_MS = 700;

      let activeTouch = null;
      let lastTouchAt = -1e9;
      let lastTap = null;
      let pendingTapTimer = null;

      let mouseDownPos = null;
      let lastClick = null;
      let pendingClickTimer = null;

      const shouldIgnoreTarget = (target) => {
        if (!target || typeof target.closest !== "function") return false;
        return Boolean(
          target.closest(
            "[data-sn-canvas], [data-sn-action], .sn-overview, .sn-hud, .sn-presenter-notes, .sn-presenter-controls, input, textarea, select, button, a, label, [contenteditable='true']"
          )
        );
      };

      const normX = (clientX) => {
        const inner = document.querySelector(".sn-viewport-inner");
        if (inner) {
          const r = inner.getBoundingClientRect();
          if (r.width > 1) {
            return Math.max(0, Math.min(1, (clientX - r.left) / r.width));
          }
        }
        return Math.max(0, Math.min(1, clientX / Math.max(1, window.innerWidth)));
      };

      const clearPendingTap = () => {
        if (pendingTapTimer !== null) {
          clearTimeout(pendingTapTimer);
          pendingTapTimer = null;
        }
      };

      const clearPendingClick = () => {
        if (pendingClickTimer !== null) {
          clearTimeout(pendingClickTimer);
          pendingClickTimer = null;
        }
      };

      const onTouchStart = (ev) => {
        lastTouchAt = performance.now();
        if (inkEnabled || activeWidgetDrag || !ev.touches || ev.touches.length !== 1) {
          activeTouch = null;
          return;
        }
        if (shouldIgnoreTarget(ev.target)) {
          activeTouch = null;
          return;
        }
        const t = ev.touches[0];
        activeTouch = {
          id: t.identifier,
          x0: t.clientX,
          y0: t.clientY,
          maxDist: 0,
          at: performance.now(),
          cancelled: false,
        };
      };

      const onTouchMove = (ev) => {
        if (!activeTouch) return;
        if (!ev.touches || ev.touches.length > 1 || inkEnabled || activeWidgetDrag) {
          activeTouch.cancelled = true;
          return;
        }
        for (const t of ev.touches) {
          if (t.identifier === activeTouch.id) {
            const d = Math.hypot(t.clientX - activeTouch.x0, t.clientY - activeTouch.y0);
            if (d > activeTouch.maxDist) activeTouch.maxDist = d;
            break;
          }
        }
      };

      const onTouchEnd = (ev) => {
        lastTouchAt = performance.now();
        if (!activeTouch || !ev.changedTouches) return;
        const st = activeTouch;
        let ended = null;
        for (const t of ev.changedTouches) {
          if (t.identifier === st.id) {
            ended = t;
            break;
          }
        }
        if (!ended) return;
        activeTouch = null;
        if (st.cancelled || inkEnabled || activeWidgetDrag) return;
        const now = performance.now();
        const elapsed = now - st.at;
        const dx = ended.clientX - st.x0;
        const dy = ended.clientY - st.y0;
        const axisDist = Math.max(Math.abs(dx), Math.abs(dy));

        if (elapsed <= SWIPE_MAX_MS && axisDist >= SWIPE_MIN_DIST) {
          clearPendingTap();
          lastTap = null;
          cb("swipe", `${dx},${dy}`);
          return;
        }

        if (elapsed <= TAP_MAX_MS && st.maxDist <= TAP_MAX_MOVE && axisDist <= TAP_MAX_MOVE) {
          const nx = normX(ended.clientX);
          const isDouble =
            lastTap &&
            now - lastTap.at <= DOUBLE_MS &&
            Math.hypot(ended.clientX - lastTap.x, ended.clientY - lastTap.y) <= DOUBLE_DIST;
          if (isDouble) {
            clearPendingTap();
            lastTap = null;
            cb("doubletap", `${nx}`);
            return;
          }
          if (waitDoubleTap) {
            lastTap = { x: ended.clientX, y: ended.clientY, at: now };
            clearPendingTap();
            pendingTapTimer = setTimeout(() => {
              pendingTapTimer = null;
              lastTap = null;
              cb("tap", `${nx}`);
            }, DOUBLE_MS);
          } else {
            cb("tap", `${nx}`);
          }
        }
      };

      const onTouchCancel = () => {
        activeTouch = null;
      };

      const onMouseDown = (ev) => {
        if (ev.button !== 0 || inkEnabled || activeWidgetDrag || shouldIgnoreTarget(ev.target)) {
          mouseDownPos = null;
          return;
        }
        mouseDownPos = { x: ev.clientX, y: ev.clientY };
      };

      const onClick = (ev) => {
        const now = performance.now();
        if (now - lastTouchAt < GHOST_CLICK_MS) return;
        if (ev.button !== 0 || inkEnabled || activeWidgetDrag || shouldIgnoreTarget(ev.target)) {
          return;
        }
        if (
          mouseDownPos &&
          Math.hypot(ev.clientX - mouseDownPos.x, ev.clientY - mouseDownPos.y) > 10
        ) {
          return;
        }
        const sel = window.getSelection ? window.getSelection() : null;
        if (sel && sel.toString().length > 0) return;

        const nx = normX(ev.clientX);
        const isDouble =
          lastClick &&
          now - lastClick.at <= DOUBLE_MS &&
          Math.hypot(ev.clientX - lastClick.x, ev.clientY - lastClick.y) <= DOUBLE_DIST;
        if (isDouble) {
          clearPendingClick();
          lastClick = null;
          cb("doubleclick", `${nx}`);
          return;
        }
        if (waitDoubleClick) {
          lastClick = { x: ev.clientX, y: ev.clientY, at: now };
          clearPendingClick();
          pendingClickTimer = setTimeout(() => {
            pendingClickTimer = null;
            lastClick = null;
            cb("click", `${nx}`);
          }, DOUBLE_MS);
        } else {
          cb("click", `${nx}`);
        }
      };

      window.addEventListener("touchstart", onTouchStart, { passive: true });
      window.addEventListener("touchmove", onTouchMove, { passive: true });
      window.addEventListener("touchend", onTouchEnd, { passive: true });
      window.addEventListener("touchcancel", onTouchCancel, { passive: true });
      window.addEventListener("mousedown", onMouseDown);
      window.addEventListener("click", onClick);
      gestureHandlers.set(cb, {
        onTouchStart,
        onTouchMove,
        onTouchEnd,
        onTouchCancel,
        onMouseDown,
        onClick,
        clearPendingTap,
        clearPendingClick,
      });
    },

    removeGestureListener(cb) {
      const rec = gestureHandlers.get(cb);
      if (!rec) return;
      rec.clearPendingTap();
      rec.clearPendingClick();
      window.removeEventListener("touchstart", rec.onTouchStart);
      window.removeEventListener("touchmove", rec.onTouchMove);
      window.removeEventListener("touchend", rec.onTouchEnd);
      window.removeEventListener("touchcancel", rec.onTouchCancel);
      window.removeEventListener("mousedown", rec.onMouseDown);
      window.removeEventListener("click", rec.onClick);
      gestureHandlers.delete(cb);
    },

    addResizeListener(cb) {
      let lastW = 0;
      let lastH = 0;
      let rafPending = null;
      const timers = [];

      let ro = null;
      let observedInner = null;
      const ensureInnerObserved = () => {
        if (!ro) return;
        const inner = document.querySelector(".sn-viewport-inner");
        if (inner && inner !== observedInner) {
          if (observedInner) ro.unobserve(observedInner);
          ro.observe(inner);
          observedInner = inner;
        }
      };

      const report = () => {
        rafPending = null;
        ensureInnerObserved();
        const box = measureViewportBox();
        if (Math.abs(box.w - lastW) > 0.5 || Math.abs(box.h - lastH) > 0.5) {
          lastW = box.w;
          lastH = box.h;
          cb(box.w, box.h);
          requestAnimationFrame(() => repaintAllCanvas2D());
        }
      };

      const schedule = () => {
        if (rafPending !== null) return;
        rafPending = requestAnimationFrame(report);
      };

      const onOrientation = () => {
        schedule();
        timers.push(setTimeout(schedule, 150));
        timers.push(setTimeout(schedule, 380));
      };

      const onVisualViewportResize = () => {
        const vv = window.visualViewport;
        if (vv && vv.scale && Math.abs(vv.scale - 1) > 0.02) return;
        schedule();
      };

      window.addEventListener("resize", schedule);
      window.addEventListener("orientationchange", onOrientation);
      if (window.visualViewport) {
        window.visualViewport.addEventListener("resize", onVisualViewportResize);
      }

      if (typeof ResizeObserver !== "undefined") {
        ro = new ResizeObserver(schedule);
        ro.observe(document.documentElement);
      }

      // Report initial mounted .sn-viewport-inner box once layout settles
      schedule();

      resizeHandlers.set(cb, {
        schedule,
        onOrientation,
        onVisualViewportResize,
        ro,
        cleanup() {
          if (rafPending !== null) cancelAnimationFrame(rafPending);
          for (const t of timers) clearTimeout(t);
          if (ro) ro.disconnect();
        },
      });
    },

    removeResizeListener(cb) {
      const rec = resizeHandlers.get(cb);
      if (!rec) return;
      rec.cleanup();
      window.removeEventListener("resize", rec.schedule);
      window.removeEventListener("orientationchange", rec.onOrientation);
      if (window.visualViewport) {
        window.visualViewport.removeEventListener("resize", rec.onVisualViewportResize);
      }
      resizeHandlers.delete(cb);
    },

    addSyncListener(cb) {
      ensureSyncTransport();
      syncHandlers.add(cb);
    },

    removeSyncListener(cb) {
      syncHandlers.delete(cb);
    },

    addWidgetEventListener(cb) {
      ensureWidgetEventDelegation();
      widgetEventHandlers.add(cb);
    },

    removeWidgetEventListener(cb) {
      widgetEventHandlers.delete(cb);
    },

    sendSyncJson(jsonStr) {
      ensureSyncTransport();
      broadcastSyncJson(jsonStr);
    },

    openPresenterWindow() {
      const url = new URL(window.location.href);
      url.searchParams.set("presenter", "1");
      window.open(url.toString(), "slidenotes-presenter", "width=1200,height=780");
    },

    toggleFullscreen() {
      ensureFullscreenListeners();
      if (isFullscreenActive()) {
        const exit =
          document.exitFullscreen ||
          document.webkitExitFullscreen ||
          document.mozCancelFullScreen ||
          document.msExitFullscreen;
        if (typeof exit === "function") {
          Promise.resolve(exit.call(document)).catch(() => {});
        }
      } else {
        const root = document.documentElement;
        const req =
          root.requestFullscreen ||
          root.webkitRequestFullscreen ||
          root.mozRequestFullScreen ||
          root.msRequestFullscreen;
        if (typeof req === "function") {
          Promise.resolve(req.call(root)).catch(() => {});
        }
      }
      syncCursorAndFullscreenState();
    },

    readNotesHtml(slideIdx) {
      const tpl = document.querySelector(`.sn-notes-template[data-slide="${slideIdx}"]`);
      return tpl ? tpl.innerHTML : "";
    },

    mountPresenterNotes(slideIdx, macrosJson) {
      const host = document.getElementById("sn-presenter-notes");
      if (!host) return;
      const tpl = document.querySelector(`.sn-notes-template[data-slide="${slideIdx}"]`);
      if (!tpl) {
        host.innerHTML = "<p class=\"sn-muted\">No speaker notes for this slide.</p>";
        return;
      }
      host.innerHTML = "";
      host.appendChild(tpl.content.cloneNode(true));
      let macros = {};
      try {
        macros = JSON.parse(macrosJson || "{}");
      } catch (_e) {
        macros = {};
      }
      renderMathIn(host, macros);
    },

    setToolFlags(laserOn, inkOn) {
      ensureFullscreenListeners();
      const wasHiddenByTool = laserEnabled || inkEnabled;
      laserEnabled = Boolean(laserOn);
      inkEnabled = Boolean(inkOn);
      if (wasHiddenByTool && !laserEnabled && !inkEnabled) {
        cursorIdleHidden = false;
      }
      syncCursorAndFullscreenState();
      scheduleCursorIdleHide();
    },

    applyRemoteLaser(active, nx, ny) {
      const dot = document.getElementById("sn-laser-dot");
      if (!dot) return;
      if (!active) {
        dot.classList.remove("sn-laser-on");
      } else {
        dot.style.left = `${(nx * 100).toFixed(2)}%`;
        dot.style.top = `${(ny * 100).toFixed(2)}%`;
        dot.classList.add("sn-laser-on");
      }
    },

    applyInkStrokeJson(strokeJson) {
      try {
        const st = JSON.parse(strokeJson);
        const list = inkStrokesBySlide.get(st.slide) || [];
        list.push(st);
        inkStrokesBySlide.set(st.slide, list);
        if (st.slide === activeSlideForInk) renderInkLayer(st.slide);
      } catch (_e) {
        // ignore malformed stroke
      }
    },

    clearInkForSlide(slideIdx) {
      inkStrokesBySlide.delete(slideIdx);
      if (slideIdx === activeSlideForInk) renderInkLayer(slideIdx);
    },

    reloadWindow() {
      window.location.reload();
    },

    ensureDevSync() {
      ensureSyncTransport();
    },

    addHotReloadListener(cb) {
      hotReloadHandlers.add(cb);
    },

    removeHotReloadListener(cb) {
      hotReloadHandlers.delete(cb);
    },

    triggerHotWidgets() {
      for (const cb of hotReloadHandlers) {
        cb("widgets");
      }
    },

    hotReloadCss(rev) {
      const token = encodeURIComponent(String(rev || Date.now()));
      for (const link of document.querySelectorAll('link[rel="stylesheet"]')) {
        const rawHref = link.getAttribute("href") || "";
        if (
          rawHref.startsWith("http://") ||
          rawHref.startsWith("https://") ||
          rawHref.startsWith("//")
        ) {
          continue;
        }
        const base = rawHref.split("?")[0];
        if (base) {
          link.setAttribute("href", `${base}?t=${token}`);
        }
      }
    },

    async hotReloadDeckHtml(rev) {
      try {
        const token = encodeURIComponent(String(rev || Date.now()));
        const resp = await fetch(`/?t=${token}`, { cache: "no-store" });
        if (!resp.ok) return;
        const htmlText = await resp.text();
        const doc = new DOMParser().parseFromString(htmlText, "text/html");

        if (doc.title) document.title = doc.title;

        for (const styleId of ["sn-theme-vars", "sn-highlight-css", "sn-print-css"]) {
          const nextStyle = doc.getElementById(styleId);
          const curStyle = document.getElementById(styleId);
          if (nextStyle && curStyle) {
            curStyle.textContent = nextStyle.textContent;
          }
        }

        const nextManifest = doc.getElementById("sn-manifest");
        const curManifest = document.getElementById("sn-manifest");
        if (nextManifest && curManifest) {
          curManifest.textContent = nextManifest.textContent;
        }

        const tplSelector =
          'template.sn-slide-template, template.sn-notes-template, template[id^="sn-frag-"]';
        for (const oldTpl of Array.from(document.querySelectorAll(tplSelector))) {
          oldTpl.remove();
        }
        const anchor = document.getElementById("sn-manifest");
        for (const newTpl of Array.from(doc.querySelectorAll(tplSelector))) {
          const imported = document.importNode(newTpl, true);
          if (anchor && anchor.parentNode) {
            anchor.parentNode.insertBefore(imported, anchor);
          } else {
            document.body.appendChild(imported);
          }
        }

        this.hotReloadCss(rev);
        this.clearDevErrorOverlay();
        for (const cb of hotReloadHandlers) {
          cb("manifest");
        }
      } catch (err) {
        console.error("[slidenotes] hotReloadDeckHtml failed:", err);
      }
    },

    showDevErrorOverlay(errMsg) {
      this.setDevStatusBadge("");
      let el = document.getElementById("sn-dev-error-overlay");
      if (!el) {
        el = document.createElement("div");
        el.id = "sn-dev-error-overlay";
        el.className = "sn-dev-error-overlay";
        document.body.appendChild(el);
      }
      el.innerHTML = "";
      const card = document.createElement("div");
      card.className = "sn-dev-error-card";
      const header = document.createElement("div");
      header.className = "sn-dev-error-header";
      const title = document.createElement("strong");
      title.textContent = "slidenotes dev — Build / Compile Error";
      const closeBtn = document.createElement("button");
      closeBtn.type = "button";
      closeBtn.className = "sn-dev-error-close";
      closeBtn.textContent = "×";
      closeBtn.onclick = () => this.clearDevErrorOverlay();
      header.appendChild(title);
      header.appendChild(closeBtn);
      const pre = document.createElement("pre");
      pre.className = "sn-dev-error-body";
      pre.textContent = String(errMsg || "Unknown build error");
      card.appendChild(header);
      card.appendChild(pre);
      el.appendChild(card);
    },

    clearDevErrorOverlay() {
      const el = document.getElementById("sn-dev-error-overlay");
      if (el) el.remove();
    },

    setDevStatusBadge(msg) {
      let el = document.getElementById("sn-dev-status-badge");
      if (!msg) {
        if (el) el.remove();
        return;
      }
      if (!el) {
        el = document.createElement("div");
        el.id = "sn-dev-status-badge";
        el.className = "sn-dev-status-badge";
        document.body.appendChild(el);
      }
      el.textContent = String(msg);
    },
  };
}
