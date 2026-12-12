# Design Document: Sandboxed Plugin System for Gremlin Web UI

- **Status:** Proposed (Hardened Security Revision)
- **Scope:** Fenced Markdown block visualizers (Mermaid, D2, Graphviz, PlantUML, Pikchr, Typst, Vega-Lite, custom DSLs) and custom syntax highlighting grammars
- **Core Constraint:** Preserve Gremlin's offline-first, single-binary, zero-trust security posture when browsing arbitrary cloned repositories

---

## 1. Motivation & Goals

Gremlin's unified Live Preview editor renders Markdown, KaTeX math, GFM tables, callouts, and Mermaid diagrams completely offline. As teams use Gremlin for architecture RFCs, state machines, infrastructure specs, and domain-specific languages, two limitations emerge:

1. **Fixed diagram catalog & binary bloat:** Bundling Mermaid alone adds ~1.6 MiB gzipped to the `gremlin` binary. Adding D2, Graphviz, Vega-Lite, Typst, or domain-specific visualizers directly into the core executable does not scale.
2. **Niche syntax highlighting:** While Gremlin ships 35+ CodeMirror 6 grammars, repositories frequently contain internal DSLs, config formats, or custom query languages that need lightweight highlighting without compiling a new Gremlin release.

### Goals
- Support **rich visual plugins** — including engines that require a browser DOM (`Mermaid`, `Vega-Lite`), engines compiled to WebAssembly (`D2`, `Graphviz`, `Pikchr`, `Typst`, `Svgbob`), and optionally local CLI tools (`PlantUML`, native `d2`).
- Support **data-only syntax highlighting plugins** with zero executable code.
- Guarantee **strong isolation**: opening a cloned untrusted repository in `gremlin serve` must never allow a repo-bundled plugin to read Gremlin cookies, CSRF tokens, `localStorage` drafts, decrypted secrets, other documents, or make outbound network requests.
- Keep **CodeMirror 6 layout accuracy intact** (zero click-offset drift on async renders/resizes) and degrade gracefully to raw highlighted code if a plugin is missing, untrusted, or times out.

### Non-Goals
- Arbitrary host-UI chrome extensions (no Obsidian-style full DOM monkey-patching or sidebar/toolbar injection).
- Network-fetched remote plugins at render time (all plugin artifacts must be local on disk).
- Automatic execution of local shell binaries declared by a Git repository.

---

## 2. Threat Model & Security Invariants

Gremlin is explicitly designed to inspect untrusted or third-party Git repositories safely (including repositories containing encrypted secrets, private issue history, and active browser sessions on `127.0.0.1`).

A malicious plugin checked into `.gremlin/plugins/` inside a cloned repo **must not** be able to:

1. **Access Gremlin's origin or session:** No access to `document.cookie`, `window.parent`, `localStorage`, `IndexedDB`, CSRF tokens, `/api/*` endpoints, or Gremlin's DOM — including inside Web Workers (no same-origin `blob:` Workers).
2. **Exfiltrate document contents:** Zero network egress (`connect-src 'none'`, `img-src data: blob:`, `font-src data: blob:`). Even though the plugin receives the fenced code block's source text to render it, it cannot transmit that text anywhere.
3. **Inject active script, CSS, or DOM ID collisions into Gremlin's DOM:** Any SVG mounted directly in the host DOM passes a **strict static-SVG allowlist** (rejecting `<script>`, `<style>`, `<foreignObject>`, SMIL `<animate*>`/`<set>`, `on*` handlers, and external `href`s, while namespacing all SVG `id`s per widget instance). Diagrams that require `<foreignObject>` or interactivity stay strictly inside an opaque-origin `sandbox="allow-scripts"` iframe or non-interactive `<img src="blob:...">`.
4. **Hang the browser or editor:** Every render executes with a hard wall-clock budget (default `2500ms`) and is aborted/terminated cleanly if exceeded; Tier 0 declarative grammars reject backtracking regexes at load time and cap per-line tokenization length.
5. **Execute native OS commands or read ambient host files silently:** Repository files can never declare Tier 3 CLI tools, and even user-configured `~/.gremlin/plugins/` CLI adapters require explicit per-repository opt-in, run with scrubbed `HOME`/`cwd` inside an OS sandbox with network disabled, and cannot follow arbitrary `!include` paths outside an empty scratch directory.
6. **Swap executable files after trust approval (TOCTOU):** Trust approval binds a canonical Merkle `bundleSha256` covering `plugin.json`, `entry`, and every declared `assets[]` file, and the server only serves admitted artifacts via immutable content-addressed `/api/plugins/blob/<sha256>` URLs.

---

## 3. Four-Tier Execution Architecture

Rather than forcing every extension into a single narrow ABI (such as pure headless WASM), Gremlin defines **four progressive execution tiers** sharing one manifest format and one CodeMirror 6 widget host:

```mermaid
flowchart TB
  Fence["Markdown Fenced Block (```lang)"] --> Resolver["Plugin Registry & Trust Gate"]

  Resolver -->|"Data-only grammar"| T0["Tier 0: Declarative JSON Grammar\n(Linear-Time Regexes -> CM6 StreamLanguage)"]
  Resolver -->|"Pure WASM (bytes -> SVG)"| T1["Tier 1: Opaque-Origin Worker WASM\n(Null Origin, No DOM, No Network, Hard Timeout)"]
  Resolver -->|"DOM / JS / Canvas / WASM+DOM"| T2["Tier 2: Opaque-Origin Sandboxed Iframe\n(sandbox=allow-scripts + MessageChannel)"]
  Resolver -->|"User-installed local binary"| T3["Tier 3: Opt-In OS-Sandboxed Local CLI\n(~/.gremlin/plugins + per-repo opt-in)"]

  T1 -->|"Allowlisted SVG / blob img"| Host["CM6 Live Preview Block Widget\n(+ Theme Sync + requestMeasure)"]
  T2 -->|"Allowlisted SVG or Auto-Sized Iframe"| Host
  T3 -->|"Allowlisted SVG via /api/plugins/render-cli"| Host
```

### Tier 0: Declarative Syntax Highlighting Plugins (No WASM, No JS)
Syntax highlighters do not need arbitrary code execution. A grammar plugin is a pure JSON document placed in `~/.gremlin/grammars/<lang>.json` or `.gremlin/grammars/<lang>.json`.

Two supported declarative formats:
1. **Simple Gremlin Rule Grammar (`gremlin-grammar-v1`):** Lightweight JSON state machine mapping states (`start`, `comment`, `string`) to ordered `{ regex, token, push?, pop? }` rules, compiled directly into a CodeMirror 6 `StreamLanguage` using Gremlin's existing `--syn-*` token tags (`keyword`, `type`, `def`, `string`, `number`, `comment`, `operator`, `property`, `meta`).
2. **TextMate Subset (`.tmLanguage.json`):** Optional compatibility layer for reusing existing VS Code / Shiki grammars (evaluated with linear-time regex guardrails and per-line character budget so pathological regexes cannot ReDoS the editor).

Because Tier 0 contains **zero executable code**, repo-local `.gremlin/grammars/*.json` files can be enabled safely only after passing **strict static linear-time validation** at load time:
- Hard bounds: at most 16 states, 128 total rules, and 256 characters per regex pattern.
- **ReDoS rejection:** Reject backreferences (`\1`), lookarounds (`(?=`, `(?!`, `(?<=`, `(?<!`), and nested quantifiers (`(a+)+`, `(a|aa)*`, etc.) via static AST inspection before compiling to `RegExp`.
- **Runtime line budget:** Tokenization caps any single line at 4 KiB (trailing bytes style as plain text) so even worst-case inputs cannot stall the editor's main thread.

### Tier 1: Opaque-Origin Web Worker WASM Renderers (Fast Path)
For self-contained layout engines compiled to WebAssembly from Rust, C, or Go that compute their own layout and emit SVG directly without browser DOM measurement:
- **Best fit:** **Graphviz** (`@hpcc-js/wasm-graphviz`), **D2** (Go->WASM), **Pikchr** (C->WASM), **Svgbob** (Rust->WASM), **Typst** (Rust->WASM).
- **True Origin Isolation (No Same-Origin `blob:` Workers):** A `new Worker(URL.createObjectURL(blob))` created directly from Gremlin's host page inherits Gremlin's `127.0.0.1` origin — which would grant the worker script `fetch('/api/...')` access with Gremlin's `SameSite=Strict` cookies and full `IndexedDB` access! Therefore, Tier 1 Workers **must** run in an **opaque (`null`) origin** via one of two mechanisms:
  1. **Uniform opaque-iframe bootstrap (Recommended):** A hidden `sandbox="allow-scripts"` iframe spawns the `Worker` from transferred bytes (`ArrayBuffer` / opaque `blob:`) and bridges a dedicated `MessageChannel` port back to the host. Because the iframe's origin is `null`, the spawned `Worker` inherits an opaque `null` origin with zero access to Gremlin cookies, `/api/*`, or storage.
  2. **CSP-sandboxed Worker endpoint:** Serve the worker bootstrap from a dedicated response carrying `Content-Security-Policy: sandbox allow-scripts; default-src 'none'; script-src 'self' 'wasm-unsafe-eval'; connect-src 'none'` (forcing an opaque origin even for top-level dedicated workers).
- **ABI:**
  - WASM exports `alloc(len) -> ptr`, `dealloc(ptr, len)`, and `render(src_ptr, src_len, theme_ptr, theme_len) -> result_ptr` (returning length-prefixed UTF-8 JSON `{ "ok": true, "svg": "..." }` or `{ "ok": false, "error": "..." }`), OR a tiny worker-side JS glue wrapper shipping alongside the `.wasm` module inside the same opaque-origin worker.
- **Lifecycle & Pool Isolation:** Workers are pooled strictly per `(repoId, pluginId, bundleSha256)` — never shared across repositories or digest upgrades. If a render exceeds `timeout_ms` (default `2500ms`), the host terminates the worker/iframe immediately and surfaces a clean retryable error card.

### Tier 2: Opaque-Origin Sandboxed `iframe` + `postMessage` (The Full-Power Unlock)
Some of the best visualization libraries — most notably **Mermaid.js**, **Vega-Lite**, **Observable Plot**, **Cytoscape**, and **Excalidraw-style canvases** — fundamentally require a live browser DOM (`SVGElement.getBBox()`, computed fonts, `<canvas>`, `<foreignObject>`, or pointer events for pan/zoom).

Instead of allowing plugins to inject JS into Gremlin's page, Tier 2 runs them inside a **strictly sandboxed opaque-origin `iframe`**:

```html
<iframe
  sandbox="allow-scripts"
  referrerpolicy="no-referrer"
  srcdoc="<!doctype html>..."
></iframe>
```

**Why this is genuinely isolated (even when running arbitrary JS + WASM):**
- **Omitting `allow-same-origin`** forces the iframe into a unique **opaque (`null`) origin**. Even if the plugin executes arbitrary JavaScript, it **cannot**:
  - access `window.parent` or `window.top` DOM (blocked by Same-Origin Policy),
  - read Gremlin's cookies, `localStorage`, `sessionStorage`, or IndexedDB,
  - call `fetch('/api/...')` with Gremlin's session cookie (opaque origin sends no `SameSite=Strict` cookies and fails Gremlin's `validOrigin` check).
- **Strict inner CSP meta tag inside `srcdoc`:**
  ```text
  default-src 'none';
  script-src 'unsafe-inline' 'wasm-unsafe-eval' blob:;
  style-src 'unsafe-inline';
  img-src data: blob:;
  font-src data: blob:;
  connect-src 'none';
  form-action 'none';
  ```
  `connect-src 'none'` + `img-src data: blob:` blocks network exfiltration (no `fetch`, `XMLHttpRequest`, `WebSocket`, `EventSource`, or external `<img>`/`<link>` beacons).

**Two rendering modes under Tier 2:**
1. **`output: "svg"` (Static SVG extraction — e.g. Mermaid, Graphviz, D2):**
   - A single hidden, pooled sandboxed iframe per `(repoId, pluginId, bundleSha256)` receives `{ id, type: "render", source, theme, width }` over a dedicated transferred `MessageChannel` port (`port1`/`port2`).
   - The plugin measures text with its own real DOM (`getBBox()`), generates SVG, and posts `{ id, ok: true, svg }` back on its private port.
   - Gremlin validates the returned SVG through the **strict static-SVG allowlist** (or renders it via `<img src="blob:...">` / opaque iframe when `<foreignObject>` HTML labels are required) and mounts it inside the CM6 Live Preview widget — giving crisp visuals, zero extra iframe memory per diagram, and instant printing/export.
   - *Bonus:* Gremlin's built-in Mermaid renderer can itself migrate to this exact Tier 2 contract, turning Mermaid into an optional/replaceable plugin!
2. **`output: "interactive"` (Live auto-sized iframe — e.g. Vega-Lite tooltips, pan/zoom graphs, interactive tables/timelines):**
   - The sandboxed iframe stays mounted directly inside the CM6 block widget with `pointer-events` enabled when active.
   - The plugin reports its content height via `{ type: "resize", height }` on its private `MessageChannel` port; the host clamps the height (e.g. `48..4000px`), updates the iframe height, and immediately calls `view.requestMeasure()` so CM6's height map stays pixel-exact.
   - When the user toggles Light ↔ Dark theme, the host sends `{ protocol: "gremlin-plugin-v1", type: "theme", theme: { ... } }` over the port so live interactive widgets re-theme smoothly without destroying user zoom/selection state.

### Tier 3: Opt-In OS-Sandboxed Local CLI Adapters (PlantUML & Native Tools)
Tools that rely on heavy runtimes like the JVM (**PlantUML**) or native system binaries (`gnuplot`, `lilypond`, native `d2`, `graphviz/dot`) cannot practically run inside a lightweight browser bundle without shipping multi-tens-of-MB shims (e.g., CheerpJ).

**Confused-Deputy Threat:** Even when the adapter binary lives in `~/.gremlin/plugins/`, the diagram source piped to `stdin` comes from an untrusted repository! Tools like PlantUML support `!include ~/.ssh/id_rsa` and `!include https://...` directives that read local files or make outbound HTTP requests if run with ambient privileges.

Gremlin therefore enforces **defense-in-depth** on every Tier 3 invocation:
- **Never declared in `.gremlin/plugins/`** — only from the user's own `~/.gremlin/plugins/` directory (outside Git), **AND** gated by explicit per-repository opt-in in `~/.gremlin/plugin-trust.json` (`(repoId, pluginId, "cli")`) so cloning an untrusted repo never invokes local CLI tools automatically.
- Executed by `gremlin serve` behind `POST /api/plugins/render-cli` (CSRF + origin checked) using an explicit argv array (never `sh -c`), passing the fenced block source over `stdin`, with:
  - **Fresh empty ephemeral working directory + scrubbed environment:** Create an empty temp directory per invocation and set `cwd`, `HOME`, `XDG_CONFIG_HOME`, `XDG_CACHE_HOME`, and `TMPDIR` to that empty directory (passing only `PATH`, `LANG`, and explicit static `env` entries from the user's `plugin.json`; never inheriting real `HOME`, SSH keys, or Gremlin tokens).
  - **OS-level filesystem & network sandbox:** Wrap execution with macOS `sandbox-exec` (deny network + deny reads under user home/secrets) or Linux `bwrap --unshare-net --ro-bind /usr /usr ... --tmpfs /tmp` when available, refusing to run unless sandboxing is active or the user explicitly sets `"allow_unsandboxed": true` in `~/.gremlin/plugins/<id>/plugin.json`.
  - **Tool-specific hardening flags:** Reference PlantUML config passes `-DPLANTUML_SECURITY_PROFILE=SANDBOX` (disabling `!include` filesystem and URL access inside PlantUML itself).
  - Hard execution timeout (default `5s`), strict `stdout` byte limit (default `4 MiB`), strict static-SVG allowlist validation, and server-side cache keyed by `sha256(pluginId + argv + binarySha256 + theme.mode + formatVersion + source)`.

---

## 4. Compatibility Matrix

| Tool / Use Case | Recommended Tier | Offline in Browser? | Needs Local Binary? | Interactive? | Notes |
| --- | --- | --- | --- | --- | --- |
| **Mermaid** | Tier 2 (`iframe`, `svg`) | Yes | No | Optional | Needs `getBBox()` DOM; hidden pooled opaque iframe makes it 100% isolated |
| **Graphviz (`dot`)** | Tier 1 (`worker-wasm`) | Yes | No | No | `@hpcc-js/wasm-graphviz` (~1.2 MiB WASM) emits pure SVG cleanly |
| **D2** | Tier 1 (`worker-wasm`) or Tier 3 (`cli`) | Yes (WASM) | Optional | No | Go->WASM works offline; native `d2` CLI is faster for huge diagrams |
| **PlantUML** | Tier 3 (`cli`) | With local `plantuml` | Yes (JVM) | No | Practical without 40 MiB CheerpJ; cached by source SHA-256 |
| **Pikchr / Svgbob** | Tier 1 (`worker-wasm`) | Yes | No | No | Tiny (< 150 KiB) C/Rust WASM modules, sub-millisecond renders |
| **Typst (snippets)** | Tier 1 (`worker-wasm`) | Yes | No | No | Ideal for complex diagrams/CeTZ/typeset blocks |
| **Vega-Lite / Plot** | Tier 2 (`iframe`, `interactive`) | Yes | No | Yes | Hover tooltips & interactive legends safely inside opaque iframe |
| **Custom DSL Syntax** | Tier 0 (`grammar-json`) | Yes | No | N/A | Pure JSON data; zero executable code |

---

## 5. Manifest & Wire Protocol Specification

### Directory Layout & Precedence
1. **User-global plugins:** `~/.gremlin/plugins/<plugin-id>/plugin.json` (and `~/.gremlin/grammars/<lang>.json`)
2. **Repository-local plugins:** `.gremlin/plugins/<plugin-id>/plugin.json` (and `.gremlin/grammars/<lang>.json`)
3. **Built-in defaults:** Bundled KaTeX / CM6 grammars / optional built-in Mermaid

User-global plugins override built-ins; repository-local plugins override only when trusted.

### Trust Policy & Canonical Merkle Digest (`bundleSha256`)
Hashing only `plugin.json` (`manifestSha256`) is unsafe because modifying `worker.js` or `mermaid.min.js` would leave the manifest hash unchanged and silently bypass approval! Instead, every Tier 1 / Tier 2 plugin is identified by a **canonical Merkle `bundleSha256`**:

1. Walk `plugin.json`, `entry`, and every declared path in `assets[]` using `Gremlin.PathSafety` (rejecting symlinks, `..`, absolute paths, and undeclared files).
2. Read the exact bytes of each file and compute its SHA-256 hex digest.
3. Construct the RFC 8785 JCS canonical JSON object:
   `{"files":{"<relpath>":"<sha256-hex>",...},"manifest":<canonical plugin.json>,"schema":1}`
4. `bundleSha256 = sha256(canonicalBytes)`.

**Admission rules by tier:**
- **Tier 0 (`grammar-json`):** Enabled automatically only after strict JSON schema + linear-time static regex validation (configurable via `plugins.allow_repo_grammars = true`).
- **Tier 1 & Tier 2 (`worker-wasm`, `iframe`):** Disabled for cloned repos by default (`plugins.allow_repo_plugins = false`). When a document references an untrusted repo plugin, the code block shows its raw syntax-highlighted source plus a quiet non-blocking banner:
  > *This document uses repo plugin `d2-wasm` (`sha256:a94f…`). [Render once in sandbox] [Trust this bundle digest]*
  Trusted digests are recorded locally in `~/.gremlin/plugin-trust.json` keyed by `(repoId, pluginId, bundleSha256)` — never committed to Git. Modifying `plugin.json`, `entry`, or *any* asset byte changes `bundleSha256` and immediately revokes approval until re-approved.
- **Tier 3 (`cli`):** Strictly forbidden in `.gremlin/plugins/` (ignored with a diagnostic). Only `~/.gremlin/plugins/` may declare `"tier": "cli"`, and each repository must still opt in explicitly via `(repoId, pluginId, "cli")` in `~/.gremlin/plugin-trust.json`.

### Example `plugin.json` Manifests

#### Tier 1: Graphviz WASM (`~/.gremlin/plugins/graphviz/plugin.json`)
```json
{
  "schema": 1,
  "id": "graphviz",
  "name": "Graphviz (DOT)",
  "tier": "worker-wasm",
  "languages": ["dot", "graphviz"],
  "entry": "worker.js",
  "assets": ["graphviz.wasm"],
  "output": "svg",
  "timeout_ms": 2500
}
```

#### Tier 2: Mermaid (`~/.gremlin/plugins/mermaid/plugin.json`)
```json
{
  "schema": 1,
  "id": "mermaid",
  "name": "Mermaid Diagrams",
  "tier": "iframe",
  "languages": ["mermaid"],
  "entry": "runner.js",
  "assets": ["mermaid.min.js"],
  "output": "svg",
  "timeout_ms": 3000
}
```

#### Tier 3: PlantUML Local CLI (`~/.gremlin/plugins/plantuml/plugin.json`)
```json
{
  "schema": 1,
  "id": "plantuml",
  "name": "PlantUML (Local CLI)",
  "tier": "cli",
  "languages": ["plantuml", "puml"],
  "command": ["plantuml", "-DPLANTUML_SECURITY_PROFILE=SANDBOX", "-tsvg", "-pipe", "-charset", "UTF-8"],
  "env": { "PLANTUML_SECURITY_PROFILE": "SANDBOX" },
  "output": "svg",
  "timeout_ms": 6000
}
```

#### Tier 0: Declarative Syntax Grammar (`.gremlin/grammars/cue.json`)
```json
{
  "schema": 1,
  "id": "cue",
  "aliases": ["cue"],
  "lineComment": "//",
  "states": {
    "start": [
      { "regex": "//.*$", "token": "comment" },
      { "regex": "\"(?:\\\\.|[^\"\\\\])*\"", "token": "string" },
      { "regex": "\\b(package|import|if|for|in|let|true|false|null)\\b", "token": "keyword" },
      { "regex": "\\b(string|bytes|int|float|bool|number)\\b", "token": "type" },
      { "regex": "#[A-Za-z_][A-Za-z0-9_]*", "token": "def" },
      { "regex": "\\b[0-9]+(\\.[0-9]+)?\\b", "token": "number" },
      { "regex": "[=:?|_&]+", "token": "operator" }
    ]
  }
}
```

### Host <-> Plugin `MessageChannel` Protocol (Tier 1 & Tier 2)

Because opaque-origin iframes all report `event.origin === "null"`, the host **never** accepts plugin messages on a shared global `window.addEventListener("message", ...)` handler. Instead, on sandbox boot the host creates a fresh `MessageChannel()`, transfers `port2` into the iframe via a one-time init handshake (`iframe.contentWindow.postMessage({ type: "init" }, "*", [channel.port2])`), and exchanges all subsequent requests and responses exclusively on `channel.port1`.

**Host -> Plugin (`render`):**
```json
{
  "protocol": "gremlin-plugin-v1",
  "id": "req-42",
  "type": "render",
  "language": "d2",
  "source": "a -> b: hello",
  "meta": { "title": "Auth flow", "rawInfo": "d2 title=\"Auth flow\"" },
  "theme": {
    "mode": "dark",
    "paper": "#151719",
    "surface": "#24282b",
    "ink": "#f1ede4",
    "muted": "#bbb7ae",
    "accent": "#d55348",
    "focus": "#dfb657",
    "rule": "#3c4246"
  },
  "width": 680
}
```

**Host -> Plugin (`theme` update for long-lived `output: "interactive"` iframes):**
```json
{
  "protocol": "gremlin-plugin-v1",
  "type": "theme",
  "theme": { "mode": "light", "paper": "#f6f1e7", "surface": "#fffdf8", "ink": "#231f20" }
}
```

**Plugin -> Host (static SVG):**
```json
{
  "protocol": "gremlin-plugin-v1",
  "id": "req-42",
  "ok": true,
  "svg": "<svg viewBox=\"0 0 320 120\">...</svg>"
}
```

**Plugin -> Host (interactive resize):**
```json
{
  "protocol": "gremlin-plugin-v1",
  "type": "resize",
  "height": 340
}
```

**Plugin -> Host (error):**
```json
{
  "protocol": "gremlin-plugin-v1",
  "id": "req-42",
  "ok": false,
  "error": "Syntax error on line 3: unexpected token '-->'"
}
```

---

## 6. Editor Integration & Performance Invariants

1. **Unified Widget Pipeline:** `live-preview.js` generalizes the existing `MermaidBlockWidget` path into a registry-backed `PluginBlockWidget` keyed by any fenced language matched by an active plugin:
   - **Unfocused:** Displays the rendered SVG (or interactive sandboxed iframe) with language/title header, click-to-edit affordance, and a `⧉ Copy` button.
   - **Focused (cursor inside fence):** Reveals raw syntax-highlighted fenced source with a debounced (`220ms`) live preview card directly beneath it.
2. **CM6 Height-Map Invariant:**
   - Never apply vertical CSS `margin` on top-level CM6 block-widget roots (`padding` + `display: flow-root` only).
   - Call `view.requestMeasure()` after every async SVG insertion, theme re-render, and interactive iframe `resize` message so cursor hit-testing below diagrams remains pixel-exact.
3. **Faithful Deterministic Rendering Cache & Pool Isolation:**
   - Pool Tier 1 / Tier 2 sandboxes strictly by `(repoId, pluginId, bundleSha256)` — never reusing a warm sandbox across repositories or plugin revisions.
   - Cache rendered SVG by `sha256(repoId + pluginId + bundleSha256 + theme.mode + formatVersion + source)` in an in-memory LRU (max 64 entries) so typing elsewhere in a long document never re-executes WASM or iframes, while plugin upgrades, theme toggles, and sanitizer upgrades invalidate cleanly.
   - Theme switches (`MutationObserver` on `data-theme` AND `matchMedia('(prefers-color-scheme: dark)')` when `data-theme` is unset) dispatch `themeChangeEffect` for `output: "svg"` blocks and post `{ type: "theme", theme }` over `MessageChannel` to mounted `output: "interactive"` iframes.
4. **Strict Static-SVG Allowlist (Host-Side) & Per-Instance ID Namespacing:**
   - Denylists miss `<style>@import`, SMIL `<animate>`, `<foreignObject>` HTML payloads, and cross-widget `id` collisions. For inline host-DOM SVG mounting, Gremlin parses returned SVG with `DOMParser('image/svg+xml')`, rejects any `<parsererror>`, and rebuilds a clean DOM tree permitting **only**:
     - **Allowlisted elements:** `svg`, `g`, `defs`, `title`, `desc`, `path`, `rect`, `circle`, `ellipse`, `line`, `polyline`, `polygon`, `text`, `tspan`, `marker`, `linearGradient`, `radialGradient`, `stop`, `clipPath`, `mask`, `pattern`. (Explicitly rejects `<script>`, `<style>`, `<foreignObject>`, `<image>`, `<a>`, `<use>` to non-local targets, and all SMIL `<animate*>`/`<set>` elements.)
     - **Allowlisted attributes:** Geometry/layout/presentation attributes (`viewBox`, `width`, `height`, `d`, `x`, `y`, `cx`, `cy`, `r`, `rx`, `ry`, `x1`..`y2`, `points`, `transform`, `fill`, `stroke`, `stroke-*`, `opacity`, `font-*`, `text-anchor`, `dominant-baseline`, `marker-*`, `clip-path`, `mask`, `offset`, `stop-*`, `id`, `class`), with every `url(#...)` / fragment `#ref` verified local-only and every `id` / `url(#...)` rewritten to a unique per-widget-instance prefix (`gremlin-plg-<n>-`).
   - Plugins whose output inherently requires CSS `<style>` or `<foreignObject>` HTML labels (such as Mermaid with `htmlLabels: true`) either render inside `<img src="blob:...">` (zero script/SMIL execution in all browsers) or stay mounted inside an opaque-origin `sandbox="allow-scripts"` iframe.
5. **Content-Addressed Backend Endpoints (`Gremlin.Web`):**
   - `GET /api/plugins?repo=...` — discovers plugins, computes canonical Merkle `bundleSha256` for each bundle, registers verified file digests in an immutable in-memory/runtime content-addressed map, and returns metadata (id, tier, languages, `bundleSha256`, trust status, and content-addressed `/api/plugins/blob/<sha256>` URLs) plus validated Tier 0 JSON grammars.
   - `GET /api/plugins/blob/<sha256>?repo=...` — serves **immutable content-addressed** plugin entry/asset blobs strictly by admitted SHA-256 digest (re-verifying the SHA-256 digest on read to eliminate repo checkout TOCTOU races), with `X-Content-Type-Options: nosniff` and `Cache-Control: private, immutable, max-age=31536000`.
   - `POST /api/plugins/render-cli?repo=...` — executes Tier 3 user-local CLI adapters only when `(repoId, pluginId, "cli")` is explicitly approved, with CSRF + origin verification, OS sandbox + empty temp `HOME`/`cwd`, timeout, byte cap, static-SVG allowlist, and SHA-256 caching.

---

## 7. Phased Rollout Plan

1. **Phase 1 — Tier 0 Declarative Syntax Grammars:**
   - Load `.gremlin/grammars/*.json` and `~/.gremlin/grammars/*.json` via `GET /api/plugins`, compile validated `gremlin-grammar-v1` specs into CM6 `StreamLanguage`, and plug into `resolveCodeLanguage()`.
   - Zero sandboxing risk, immediate value for custom DSLs.
2. **Phase 2 — Tier 2 Opaque-Origin `iframe` Host + Mermaid Reference Migration:**
   - Build the pooled `sandbox="allow-scripts"` iframe runner + `postMessage` bridge + host SVG sanitizer + generalized `PluginBlockWidget`.
   - Prove the full protocol by running Mermaid (and optionally Vega-Lite) through the exact Tier 2 contract.
3. **Phase 3 — Tier 1 Headless Web Worker WASM Host + Trust UI:**
   - Add pooled Worker WASM loader, per-digest trust approval prompt for repo-local `.gremlin/plugins/`, and publish small reference bundles for **Graphviz (`dot`)**, **Pikchr**, and **D2**.
4. **Phase 4 — Tier 3 Opt-In Local CLI Adapters:**
   - Add `~/.gremlin/plugins/` CLI adapter execution (`POST /api/plugins/render-cli`) with SHA-256 caching and reference configs for **PlantUML** and native **D2**.
