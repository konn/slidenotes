// Browser bootstrapper for slidenotes GHC WebAssembly (Miso 1.15) runtime.
import { installSnBridge } from "./dom-bridge.mjs";

installSnBridge();

function createMinimalWasi(getMemory) {
  const decoder = new TextDecoder("utf-8");
  const writeFds = (fd, iovsPtr, iovsLen, nwrittenPtr) => {
    const mem = new DataView(getMemory().buffer);
    const bytes = new Uint8Array(getMemory().buffer);
    let total = 0;
    let out = "";
    for (let i = 0; i < iovsLen; i++) {
      const ptr = mem.getUint32(iovsPtr + i * 8, true);
      const len = mem.getUint32(iovsPtr + i * 8 + 4, true);
      out += decoder.decode(bytes.subarray(ptr, ptr + len));
      total += len;
    }
    if (out) {
      if (fd === 2) console.error(out);
      else console.log(out);
    }
    mem.setUint32(nwrittenPtr, total, true);
    return 0;
  };
  return {
    args_sizes_get: (argcPtr, bufSizePtr) => {
      const mem = new DataView(getMemory().buffer);
      mem.setUint32(argcPtr, 0, true);
      mem.setUint32(bufSizePtr, 0, true);
      return 0;
    },
    args_get: () => 0,
    environ_sizes_get: (cntPtr, bufSizePtr) => {
      const mem = new DataView(getMemory().buffer);
      mem.setUint32(cntPtr, 0, true);
      mem.setUint32(bufSizePtr, 0, true);
      return 0;
    },
    environ_get: () => 0,
    clock_time_get: (_id, _precision, timePtr) => {
      const mem = new DataView(getMemory().buffer);
      const ns = BigInt(Math.round(performance.timeOrigin + performance.now())) * 1000000n;
      mem.setBigUint64(timePtr, ns, true);
      return 0;
    },
    fd_close: () => 0,
    fd_fdstat_get: () => 0,
    fd_fdstat_set_flags: () => 0,
    fd_filestat_get: () => 52,
    fd_filestat_set_size: () => 52,
    fd_prestat_get: () => 8,
    fd_prestat_dir_name: () => 8,
    fd_read: () => 0,
    fd_seek: () => 0,
    fd_write: writeFds,
    path_create_directory: () => 52,
    path_filestat_get: () => 52,
    path_open: () => 52,
    poll_oneoff: () => 0,
    proc_exit: (code) => {
      throw new Error(`slidenotes-runtime exited with code ${code}`);
    },
    random_get: (bufPtr, bufLen) => {
      const bytes = new Uint8Array(getMemory().buffer, bufPtr, bufLen);
      crypto.getRandomValues(bytes);
      return 0;
    },
  };
}

async function boot() {
  const wasmUrl = new URL("./slidenotes-runtime.wasm", import.meta.url);
  const jsffiUrl = new URL("./ghc_wasm_jsffi.js", import.meta.url);

  const { default: ghcWasmJsffi } = await import(jsffiUrl.href);
  const instanceExports = {};
  const wasi = createMinimalWasi(() => instanceExports.memory);

  const imports = {
    wasi_snapshot_preview1: wasi,
    ghc_wasm_jsffi: ghcWasmJsffi(instanceExports),
  };

  const resp = await fetch(wasmUrl.href);
  if (!resp.ok) {
    throw new Error(`Failed to fetch ${wasmUrl.href}: HTTP ${resp.status}`);
  }
  const bytes = await resp.arrayBuffer();
  const { instance } = await WebAssembly.instantiate(bytes, imports);
  Object.assign(instanceExports, instance.exports);

  if (typeof instance.exports._initialize === "function") {
    instance.exports._initialize();
  }
  if (typeof instance.exports.hs_start === "function") {
    instance.exports.hs_start();
  }
}

boot().catch((err) => {
  console.error("[slidenotes] Wasm runtime failed to boot:", err);
  const app = document.getElementById("sn-app");
  if (app) {
    app.innerHTML =
      `<div style="padding:24px;font-family:system-ui,sans-serif;color:#dc2626">` +
      `<h2>slidenotes Wasm runtime failed to load</h2>` +
      `<pre style="white-space:pre-wrap">${String(err)}</pre>` +
      `<p>Serve the built deck over HTTP (e.g. <code>python3 -m http.server</code>) and ensure ` +
      `<code>slidenotes-runtime.wasm</code> &amp; <code>ghc_wasm_jsffi.js</code> are bundled.</p></div>`;
  }
});
