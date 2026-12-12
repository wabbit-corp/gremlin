import { WidgetType } from '@codemirror/view';

let mermaidLoadPromise = null;
let mermaidCounter = 0;

function isDarkTheme() {
  const root = document.documentElement;
  if (root.dataset.theme === 'dark') return true;
  if (root.dataset.theme === 'light') return false;
  return window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches;
}

/**
 * Lazy-loads `/assets/mermaid.js` (served gzip-compressed from the Gremlin
 * binary) ONLY when a page actually contains a ```mermaid block.
 */
export function loadMermaid() {
  if (window.mermaid) return Promise.resolve(window.mermaid);
  if (mermaidLoadPromise) return mermaidLoadPromise;

  mermaidLoadPromise = new Promise((resolve, reject) => {
    const script = document.createElement('script');
    script.src = '/assets/mermaid.js';
    script.async = true;
    script.onload = () => {
      if (window.mermaid) {
        resolve(window.mermaid);
      } else {
        mermaidLoadPromise = null;
        reject(new Error('Mermaid script loaded without window.mermaid'));
      }
    };
    script.onerror = () => {
      mermaidLoadPromise = null;
      reject(new Error('Failed to load /assets/mermaid.js'));
    };
    document.head.appendChild(script);
  });
  return mermaidLoadPromise;
}

function getMermaidThemeConfig() {
  const dark = isDarkTheme();
  return {
    startOnLoad: false,
    securityLevel: 'strict',
    theme: 'base',
    fontFamily: "Inter, 'Helvetica Neue', Arial, sans-serif",
    themeVariables: dark
      ? {
          darkMode: true,
          background: '#1e1d1b',
          primaryColor: '#262421',
          primaryTextColor: '#f1eee9',
          primaryBorderColor: '#45403a',
          lineColor: '#9e978e',
          secondaryColor: '#1f2d3a',
          tertiaryColor: '#1d3228',
          noteBkgColor: '#352b18',
          noteTextColor: '#f1eee9',
          noteBorderColor: '#e0b356',
          actorBkg: '#262421',
          actorBorder: '#d96b57',
          actorTextColor: '#f1eee9',
          signalColor: '#f1eee9',
          signalTextColor: '#f1eee9',
          labelBoxBkgColor: '#181715',
        }
      : {
          darkMode: false,
          background: '#ffffff',
          primaryColor: '#f6f4ef',
          primaryTextColor: '#1a1816',
          primaryBorderColor: '#d3cdc3',
          lineColor: '#635d56',
          secondaryColor: '#e6eff8',
          tertiaryColor: '#e7f3ec',
          noteBkgColor: '#fbf0dc',
          noteTextColor: '#1a1816',
          noteBorderColor: '#94590c',
          actorBkg: '#faf9f6',
          actorBorder: '#9e2f22',
          actorTextColor: '#1a1816',
          signalColor: '#1a1816',
          signalTextColor: '#1a1816',
          labelBoxBkgColor: '#faf9f6',
        },
  };
}

// Keep a small SVG cache keyed by `${theme}|${code}` storing `{ renderId, svg }`
// so each mounted widget instance can namespace SVG element IDs uniquely without
// colliding when identical diagrams appear twice on the same page.
const svgCache = new Map();
let mermaidRenderQueue = Promise.resolve();
let instanceCounter = 0;

function namespaceMermaidSvg(entry, instanceId) {
  if (!entry || !entry.svg || !entry.renderId) return '';
  return entry.svg.split(entry.renderId).join(instanceId);
}

function enqueueMermaidRender(code, themeKey) {
  const cacheKey = `${themeKey}|${code}`;
  if (svgCache.has(cacheKey)) {
    return Promise.resolve(svgCache.get(cacheKey));
  }
  const run = async () => {
    if (svgCache.has(cacheKey)) {
      return svgCache.get(cacheKey);
    }
    const mermaid = await loadMermaid();
    mermaid.initialize(getMermaidThemeConfig());
    mermaidCounter += 1;
    const renderId = `gremlin-mmd-${mermaidCounter}`;
    const { svg } = await mermaid.render(renderId, code);
    const entry = { renderId, svg };
    if (svgCache.size > 40) {
      const oldest = svgCache.keys().next().value;
      svgCache.delete(oldest);
    }
    svgCache.set(cacheKey, entry);
    return entry;
  };
  const task = mermaidRenderQueue.then(run, run);
  mermaidRenderQueue = task.catch(() => {});
  return task;
}

export class MermaidBlockWidget extends WidgetType {
  constructor(code, sourceFrom, isPreview = false, onActivate = null) {
    super();
    this.code = code;
    this.sourceFrom = sourceFrom;
    this.isPreview = isPreview;
    this.onActivate = onActivate;
    this.themeKey = isDarkTheme() ? 'dark' : 'light';
  }

  eq(other) {
    return (
      other instanceof MermaidBlockWidget &&
      other.code === this.code &&
      other.isPreview === this.isPreview &&
      other.themeKey === this.themeKey
    );
  }

  toDOM(view) {
    const wrap = document.createElement('div');
    wrap.className = 'cm-live-mermaid-wrap';

    const card = document.createElement('div');
    card.className = `cm-live-mermaid-block${this.isPreview ? ' cm-live-mermaid-preview' : ''}`;

    const badge = document.createElement('span');
    badge.className = 'cm-live-mermaid-tag';
    badge.textContent = this.isPreview ? 'Mermaid Preview' : 'mermaid';
    card.appendChild(badge);

    const stage = document.createElement('div');
    stage.className = 'cm-live-mermaid-stage';
    card.appendChild(stage);

    const trimmed = this.code.trim();
    const cacheKey = `${this.themeKey}|${trimmed}`;
    instanceCounter += 1;
    const instanceId = `gremlin-mmd-inst-${instanceCounter}`;

    const applyEntry = (entry) => {
      stage.innerHTML = namespaceMermaidSvg(entry, instanceId);
      card.classList.remove('is-loading', 'is-error');
      if (view.dom.isConnected) view.requestMeasure();
    };

    if (!trimmed) {
      stage.innerHTML = '<span class="cm-live-mermaid-msg">Empty Mermaid diagram</span>';
    } else if (svgCache.has(cacheKey)) {
      applyEntry(svgCache.get(cacheKey));
    } else {
      card.classList.add('is-loading');
      stage.innerHTML = '<span class="cm-live-mermaid-msg">Rendering diagram…</span>';
      enqueueMermaidRender(trimmed, this.themeKey)
        .then((entry) => {
          if (!wrap.isConnected) return;
          applyEntry(entry);
        })
        .catch((err) => {
          if (!wrap.isConnected) return;
          card.classList.remove('is-loading');
          card.classList.add('is-error');
          const msg = document.createElement('pre');
          msg.className = 'cm-live-mermaid-err';
          msg.textContent = `Mermaid syntax error: ${err?.message || 'unable to render diagram'}`;
          stage.innerHTML = '';
          stage.appendChild(msg);
          if (view.dom.isConnected) view.requestMeasure();
        });
    }

    if (!this.isPreview) {
      card.title = 'Click to edit Mermaid diagram';
      card.addEventListener('mousedown', (e) => {
        e.preventDefault();
        e.stopPropagation();
        let pos = this.sourceFrom;
        try {
          const domPos = view.posAtDOM(wrap);
          if (typeof domPos === 'number' && domPos >= 0) pos = domPos;
        } catch {
          // fallback
        }
        const anchor = Math.min(pos, view.state.doc.length);
        if (this.onActivate) {
          this.onActivate(view, anchor);
        } else {
          view.focus();
          view.dispatch({ selection: { anchor } });
        }
      });
    }

    wrap.appendChild(card);
    return wrap;
  }

  ignoreEvent() {
    return !this.isPreview;
  }
}
