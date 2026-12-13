// Browser DOM / KaTeX / Magic Move FLIP / Anchor Measurement bridge
// invoked from Haskell (Miso 1.15) via Slidenotes.Runtime.Bridge.

const keyHandlers = new Map();
const resizeHandlers = new Map();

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
      // Leave raw TeX visible if KaTeX fails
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
    el.classList.toggle("sn-snap", snap);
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

export function installSnBridge() {
  let lastPrintPage = null;

  window.__snBridge = {
    readManifestText() {
      const el = document.getElementById("sn-manifest");
      return el ? el.textContent || "" : null;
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

      // Apply slide transition class on forward navigation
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
      target.innerHTML = html || "";
      let macros = {};
      try {
        macros = JSON.parse(macrosJson || "{}");
      } catch (_e) {
        macros = {};
      }
      renderMathIn(target, macros);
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

    addResizeListener(cb) {
      const onResize = () => cb(window.innerWidth, window.innerHeight);
      window.addEventListener("resize", onResize);
      resizeHandlers.set(cb, onResize);
    },

    removeResizeListener(cb) {
      const fn = resizeHandlers.get(cb);
      if (!fn) return;
      window.removeEventListener("resize", fn);
      resizeHandlers.delete(cb);
    },
  };
}
