# Design Document: Sandboxed Plugin System for Gremlin Web UI

- **Status:** Proposed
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

1. **Access Gremlin's origin or session:** No access to `document.cookie`, `window.parent`, `localStorage`, CSRF tokens, `/api/*` endpoints, or Gremlin's DOM.
2. **Exfiltrate document contents:** Zero network egress (`connect-src 'none'`, `img-src data: blob:`, `font-src data: blob:`). Even though the plugin receives the fenced code block's source text to render it, it cannot transmit that text anywhere.
3. **Inject active script into Gremlin's DOM:** Any SVG returned to the host page is strictly sanitized (strip `<script>`, `<foreignObject>` event handlers, `on*` attributes, `javascript:` / external `href`s) OR kept strictly inside an opaque-origin `sandbox="allow-scripts"` iframe.
4. **Hang the browser or editor:** Every render executes with a hard wall-clock budget (default `2500ms`) and is aborted/terminated cleanly if exceeded.
5. **Execute native OS commands silently:** Repository files can never invoke local CLI tools without explicit out-of-band user configuration in `~/.gremlin/plugins/`.

---

## 3. Four-Tier Execution Architecture

Rather than forcing every extension into a single narrow ABI (such as pure headless WASM), Gremlin defines **four progressive execution tiers** sharing one manifest format and one CodeMirror 6 widget host:

```mermaid
flowchart TB
  Fence["Markdown Fenced Block (```lang)"] --> Resolver["Plugin Registry & Trust Gate"]

  Resolver -->|"Data-only grammar"| T0["Tier 0: Declarative JSON Grammar\n(No executable code -> CM6 StreamLanguage)"]
  Resolver -->|"Pure WASM (bytes -> SVG)"| T1["Tier 1: Headless Web Worker WASM\n(No DOM, No Network, Hard Timeout)"]
  Resolver -->|"DOM / JS / Canvas / WASM+DOM"| T2["Tier 2: Opaque-Origin Sandboxed Iframe\n(sandbox=allow-scripts, NO allow-same-origin)"]
  Resolver -->|"User-installed local binary"| T3["Tier 3: Opt-In Local CLI Adapter\n(~/.gremlin/plugins only -> stdin/stdout SVG)"]

  T1 -->|"Sanitized SVG"| Host["CM6 Live Preview Block Widget\n(+ Theme Sync + requestMeasure)"]
  T2 -->|"Sanitized SVG or Auto-Sized Iframe"| Host
  T3 -->|"Sanitized SVG via /api/plugins/render-cli"| Host
```

### Tier 0: Declarative Syntax Highlighting Plugins (No WASM, No JS)
Syntax highlighters do not need arbitrary code execution. A grammar plugin is a pure JSON document placed in `~/.gremlin/grammars/<lang>.json` or `.gremlin/grammars/<lang>.json`.

Two supported declarative formats:
1. **Simple Gremlin Rule Grammar (`gremlin-grammar-v1`):** Lightweight JSON state machine mapping states (`start`, `comment`, `string`) to ordered `{ regex, token, push?, pop? }` rules, compiled directly into a CodeMirror 6 `StreamLanguage` using Gremlin's existing `--syn-*` token tags (`keyword`, `type`, `def`, `string`, `number`, `comment`, `operator`, `property`, `meta`).
2. **TextMate Subset (`.tmLanguage.json`):** Optional compatibility layer for reusing existing VS Code / Shiki grammars (evaluated with linear-time regex guardrails and per-line character budget so pathological regexes cannot ReDoS the editor).

Because Tier 0 contains **zero executable code**, repo-local `.gremlin/grammars/*.json` files can be enabled safely with minimal friction (strictly validated JSON schema + pattern length/complexity caps).

### Tier 1: Headless Web Worker WASM Renderers (Fast Path)
For self-contained layout engines compiled to WebAssembly from Rust, C, or Go that compute their own layout and emit SVG directly without browser DOM measurement:
- **Best fit:** **Graphviz** (`@hpcc-js/wasm-graphviz`), **D2** (Go->WASM), **Pikchr** (C->WASM), **Svgbob** (Rust->WASM), **Typst** (Rust->WASM).
- **Isolation:** Loaded inside a dedicated browser `Worker` created from an isolated blob/endpoint served with strict CSP (`default-src 'none'; script-src 'wasm-unsafe-eval' blob:; connect-src 'none'`). Zero DOM, zero cookies, zero `fetch`.
- **ABI:**
  - WASM exports `alloc(len) -> ptr`, `dealloc(ptr, len)`, and `render(src_ptr, src_len, theme_ptr, theme_len) -> result_ptr` (returning length-prefixed UTF-8 JSON `{ "ok": true, "svg": "..." }` or `{ "ok": false, "error": "..." }`), OR a tiny worker-side JS glue wrapper shipping alongside the `.wasm` module inside the same worker.
- **Lifecycle:** Pooled worker per plugin; if a render exceeds `timeout_ms` (default `2500ms`), host calls `worker.terminate()` and surfaces a clean retryable error card.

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
   - A single hidden, pooled sandboxed iframe per plugin receives `{ id, type: "render", source, theme, width }` via `postMessage`.
   - The plugin measures text with its own real DOM (`getBBox()`), generates SVG, and posts `{ id, ok: true, svg }` back.
   - Gremlin sanitizes the returned SVG and mounts it directly inside the CM6 Live Preview widget — giving crisp text selection, zero extra iframe memory per diagram, and instant printing/export.
   - *Bonus:* Gremlin's built-in Mermaid renderer can itself migrate to this exact Tier 2 contract, turning Mermaid into an optional/replaceable plugin!
2. **`output: "interactive"` (Live auto-sized iframe — e.g. Vega-Lite tooltips, pan/zoom graphs, interactive tables/timelines):**
   - The sandboxed iframe stays mounted directly inside the CM6 block widget with `pointer-events` enabled when active.
   - The plugin reports its content height via `{ type: "resize", height }`; the host updates the iframe height and immediately calls `view.requestMeasure()` so CM6's height map stays pixel-exact.

### Tier 3: Opt-In Local CLI Adapters (PlantUML & Native Tools)
Tools that rely on heavy runtimes like the JVM (**PlantUML**) or native system binaries (`gnuplot`, `lilypond`, native `d2`, `graphviz/dot`) cannot practically run inside a lightweight browser bundle without shipping multi-tens-of-MB shims (e.g., CheerpJ).

Gremlin can support them safely via an **explicitly opt-in user-local CLI adapter tier**:
- **Never loaded from repo-local `.gremlin/plugins/`** — only from the user's own `~/.gremlin/plugins/` directory (owned by the user, outside Git).
- Executed by `gremlin serve` behind `POST /api/plugins/render-cli` (CSRF + origin checked) using an explicit argv array (never `sh -c`), passing the fenced block source over `stdin`, with:
  - Scrubbed environment (only `PATH`, `HOME`, `TMPDIR`, `LANG`; never Gremlin keys or tokens),
  - Hard execution timeout (default `5s`),
  - Strict `stdout` byte limit (default `4 MiB`),
  - Host-side SVG sanitization and server-side SHA-256 content cache (so scrolling or re-opening a doc never re-spawns the JVM).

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

### Trust Policy for Repository-Local Plugins
- **Tier 0 (`grammar-json`):** Enabled automatically after strict JSON schema & regex complexity validation (configurable via `plugins.allow_repo_grammars = true`).
- **Tier 1 & Tier 2 (`worker-wasm`, `iframe`):** Disabled for cloned repos by default (`plugins.allow_repo_plugins = false`). When a document references an untrusted repo plugin, the code block shows its raw syntax-highlighted source plus a quiet non-blocking banner:
  > *This document uses repo plugin `d2-wasm` (`sha256:a94f…`). [Render once in sandbox] [Trust this digest]*
  Trusted digests are recorded locally in `~/.gremlin/plugin-trust.json` keyed by `(repoId, pluginId, manifestSha256)` — never committed to Git. Updating a plugin file changes its SHA-256 digest and prompts for re-approval.
- **Tier 3 (`cli`):** Strictly forbidden in `.gremlin/plugins/` (ignored with a diagnostic). Only `~/.gremlin/plugins/` may declare `"tier": "cli"`.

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
  "command": ["plantuml", "-tsvg", "-pipe", "-charset", "UTF-8"],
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

### Host <-> Plugin `postMessage` Protocol (Tier 1 & Tier 2)

**Host -> Plugin:**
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
3. **Deterministic Rendering Cache:**
   - Cache rendered SVG by `sha256(pluginId + manifestDigest + theme.mode + source)` in an in-memory LRU (max 64 entries) so typing elsewhere in a long document never re-executes WASM or iframes.
   - Theme switches (`MutationObserver` on `data-theme`) dispatch `themeChangeEffect` and re-render visible plugin blocks cleanly with Gremlin's Light/Dark palette tokens.
4. **SVG Sanitizer (Host-Side):**
   - Parse returned SVG via `DOMParser('image/svg+xml')`, reject parse errors, walk every element stripping disallowed tags (`script`, `iframe`, `object`, `embed`, `audio`, `video`, `form`) and attributes (`on*`, `javascript:` URLs, non-fragment external `href`/`xlink:href`).
5. **Backend Endpoints (`Gremlin.Web`):**
   - `GET /api/plugins?repo=...` — returns discovered active plugins (id, tier, languages, digest, trust status, entry/asset URLs) and Tier 0 JSON grammars.
   - `GET /api/plugins/asset/<plugin-id>/<file>?repo=...` — serves verified static plugin files with `Content-Type`, `X-Content-Type-Options: nosniff`, and strict path traversal checks.
   - `POST /api/plugins/render-cli?repo=...` — executes Tier 3 user-local CLI adapters with CSRF + origin verification, timeout, and SHA-256 caching.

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
