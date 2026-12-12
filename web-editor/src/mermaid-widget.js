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
          background: '#24282b',
          primaryColor: '#2d3338',
          primaryTextColor: '#f1ede4',
          primaryBorderColor: '#565e64',
          lineColor: '#aaa69d',
          secondaryColor: '#1e3348',
          tertiaryColor: '#1d3a30',
          noteBkgColor: '#44361d',
          noteTextColor: '#f1ede4',
          noteBorderColor: '#d6aa50',
          actorBkg: '#2d3338',
          actorBorder: '#d55348',
          actorTextColor: '#f1ede4',
          signalColor: '#f1ede4',
          signalTextColor: '#f1ede4',
          labelBoxBkgColor: '#1b1e20',
        }
      : {
          darkMode: false,
          background: '#fffdf8',
          primaryColor: '#eee6d7',
          primaryTextColor: '#231f20',
          primaryBorderColor: '#b9aa93',
          lineColor: '#6d655f',
          secondaryColor: '#dce8f2',
          tertiaryColor: '#dfece3',
          noteBkgColor: '#f3e4c9',
          noteTextColor: '#231f20',
          noteBorderColor: '#8b5b12',
          actorBkg: '#f6f1e7',
          actorBorder: '#8f2d24',
          actorTextColor: '#231f20',
          signalColor: '#231f20',
          signalTextColor: '#231f20',
          labelBoxBkgColor: '#f6f1e7',
        },
  };
}

// Keep a small SVG cache keyed by `${theme}|${code}` so re-renders during
// cursor movement are instantaneous with zero flicker or layout jump.
const svgCache = new Map();

async function renderMermaidSvg(code) {
  const themeKey = isDarkTheme() ? 'dark' : 'light';
  const cacheKey = `${themeKey}|${code}`;
  if (svgCache.has(cacheKey)) {
    return svgCache.get(cacheKey);
  }
  const mermaid = await loadMermaid();
  mermaid.initialize(getMermaidThemeConfig());
  mermaidCounter += 1;
  const renderId = `gremlin-mmd-${mermaidCounter}`;
  const { svg } = await mermaid.render(renderId, code);
  if (svgCache.size > 40) {
    const oldest = svgCache.keys().next().value;
    svgCache.delete(oldest);
  }
  svgCache.set(cacheKey, svg);
  return svg;
}

export class MermaidBlockWidget extends WidgetType {
  constructor(code, sourceFrom, isPreview = false) {
    super();
    this.code = code;
    this.sourceFrom = sourceFrom;
    this.isPreview = isPreview;
    this.themeKey = isDarkTheme() ? 'dark' : 'light';
  }

  eq(other) {
    return (
      other instanceof MermaidBlockWidget &&
      other.code === this.code &&
      other.isPreview === this.isPreview &&
      other.themeKey === this.themeKey &&
      other.sourceFrom === this.sourceFrom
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

    const applySvg = (svg) => {
      stage.innerHTML = svg;
      card.classList.remove('is-loading', 'is-error');
      if (view.dom.isConnected) view.requestMeasure();
    };

    if (!trimmed) {
      stage.innerHTML = '<span class="cm-live-mermaid-msg">Empty Mermaid diagram</span>';
    } else if (svgCache.has(cacheKey)) {
      applySvg(svgCache.get(cacheKey));
    } else {
      card.classList.add('is-loading');
      stage.innerHTML = '<span class="cm-live-mermaid-msg">Rendering diagram…</span>';
      renderMermaidSvg(trimmed)
        .then((svg) => {
          if (!wrap.isConnected) return;
          applySvg(svg);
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
        view.dispatch({ selection: { anchor: Math.min(pos, view.state.doc.length) } });
        view.focus();
      });
    }

    wrap.appendChild(card);
    return wrap;
  }

  ignoreEvent() {
    return !this.isPreview;
  }
}
