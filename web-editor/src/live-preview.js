import { StateEffect, StateField } from '@codemirror/state';
import { Decoration, EditorView, ViewPlugin, WidgetType } from '@codemirror/view';
import { conflictStateField } from './conflict-ui.js';
import { findGfmTables, TableWidget } from './table-widget.js';
import { parseYamlFrontmatter, FrontmatterWidget } from './frontmatter-widget.js';
import { MermaidBlockWidget } from './mermaid-widget.js';

export const setRawTableEffect = StateEffect.define();
export const setRawFrontmatterEffect = StateEffect.define();
export const toggleCalloutEffect = StateEffect.define();
export const themeChangeEffect = StateEffect.define();

export const rawFrontmatterField = StateField.define({
  create() {
    return null;
  },
  update(range, tr) {
    let next = range;
    if (next && tr.docChanged) {
      next = {
        from: tr.changes.mapPos(next.from, 1),
        to: tr.changes.mapPos(next.to, -1),
      };
    }
    for (const e of tr.effects) {
      if (e.is(setRawFrontmatterEffect)) next = e.value;
    }
    if (next && tr.selection) {
      const sel = tr.state.selection.main;
      if (sel.from < next.from || sel.to > next.to) next = null;
    }
    return next;
  },
});

export const themeVersionField = StateField.define({
  create() {
    return 0;
  },
  update(v, tr) {
    for (const e of tr.effects) {
      if (e.is(themeChangeEffect)) return v + 1;
    }
    return v;
  },
});

export const calloutCollapseField = StateField.define({
  create() {
    return new Map();
  },
  update(map, tr) {
    let next = map;
    if (tr.docChanged && next.size > 0) {
      // Re-index start lines lightly on line count changes.
      const remapped = new Map();
      for (const [ln, collapsed] of next.entries()) {
        if (ln >= 1 && ln <= tr.startState.doc.lines) {
          const oldFrom = tr.startState.doc.line(ln).from;
          const newPos = tr.changes.mapPos(oldFrom, 1);
          const newLn = tr.state.doc.lineAt(Math.min(newPos, tr.state.doc.length)).number;
          remapped.set(newLn, collapsed);
        }
      }
      next = remapped;
    }
    for (const e of tr.effects) {
      if (e.is(toggleCalloutEffect)) {
        const { startLine, defaultCollapsed } = e.value;
        const cur = next.has(startLine) ? next.get(startLine) : defaultCollapsed;
        const copy = new Map(next);
        copy.set(startLine, !cur);
        next = copy;
      }
    }
    return next;
  },
});

const CALLOUT_META = {
  note: { label: 'Note', icon: 'ⓘ' },
  tip: { label: 'Tip', icon: '✦' },
  warning: { label: 'Warning', icon: '▲' },
  important: { label: 'Important', icon: '◆' },
  caution: { label: 'Caution', icon: '⊘' },
};

export function scanCalloutBlocks(doc, excluded) {
  const isExcluded = (from, to) => excluded.some((r) => from < r.to && to > r.from);
  const blocks = [];
  let ln = 1;

  while (ln <= doc.lines) {
    const line = doc.line(ln);
    if (isExcluded(line.from, line.to)) {
      ln += 1;
      continue;
    }
    const hm = line.text.match(/^\s*>\s*\[!(NOTE|TIP|WARNING|IMPORTANT|CAUTION)\]([+-])?(?:\s+(.*))?$/i);
    if (!hm) {
      ln += 1;
      continue;
    }
    const kind = hm[1].toLowerCase();
    const meta = CALLOUT_META[kind] || CALLOUT_META.note;
    const foldFlag = hm[2] || '';
    const customTitle = (hm[3] || '').trim();
    const title = customTitle || meta.label;
    const startLine = ln;
    let endLine = ln;

    let j = ln + 1;
    while (j <= doc.lines) {
      const nextLine = doc.line(j);
      if (isExcluded(nextLine.from, nextLine.to)) break;
      if (!/^\s*>/.test(nextLine.text)) break;
      endLine = j;
      j += 1;
    }

    blocks.push({
      kind,
      icon: meta.icon,
      title,
      collapsible: foldFlag === '+' || foldFlag === '-',
      defaultCollapsed: foldFlag === '-',
      startLine,
      endLine,
      from: line.from,
      to: doc.line(endLine).to,
    });
    ln = endLine + 1;
  }

  return blocks;
}

function resolveRepoImageSrc(rawSrc, cfg) {
  const src = String(rawSrc || '').trim();
  if (!src) return null;
  if (/^data:image\/(png|jpeg|gif|webp|avif);base64,/i.test(src)) {
    return src;
  }
  if (/^(https?:|gremlin:|javascript:|\/\/)/i.test(src)) return null;
  const clean = src.split('#')[0].split('?')[0];
  if (!/\.(png|jpe?g|gif|webp|avif)$/i.test(clean)) return null;
  if (!cfg || !cfg.assetBaseUrl) return null;

  // Resolve relative path against cfg.docPath directory cleanly.
  const baseParts = cfg.docPath
    ? String(cfg.docPath).replace(/\\/g, '/').split('/').slice(0, -1)
    : [];
  const rawParts = clean.replace(/\\/g, '/').replace(/^\/+/, '').split('/');
  const stack = clean.startsWith('/') ? [] : [...baseParts];
  for (const part of rawParts) {
    if (!part || part === '.') continue;
    if (part === '..') {
      if (stack.length === 0) return null;
      stack.pop();
    } else {
      stack.push(part);
    }
  }
  if (stack.length === 0 || stack.includes('.git') || stack.includes('.gremlin')) return null;
  const resolved = stack.join('/');
  const sep = cfg.assetBaseUrl.includes('?') ? '&' : '?';
  return `${cfg.assetBaseUrl}${sep}path=${encodeURIComponent(resolved)}`;
}

export function scanImageBlocks(doc, excluded, cfg) {
  const isExcluded = (from, to) => excluded.some((r) => from < r.to && to > r.from);
  const images = [];
  for (let ln = 1; ln <= doc.lines; ln += 1) {
    const line = doc.line(ln);
    if (isExcluded(line.from, line.to)) continue;
    const m = line.text.match(/^\s*!\[([^\]]*)\]\(([^)\s]+)(?:\s+"[^"]*")?\)\s*$/);
    if (!m) continue;
    const url = resolveRepoImageSrc(m[2], cfg);
    if (!url) continue;
    images.push({
      lineNumber: ln,
      from: line.from,
      to: line.to,
      alt: m[1].trim(),
      rawSrc: m[2].trim(),
      url,
    });
  }
  return images;
}

export const rawTableFocusField = StateField.define({
  create() {
    return null;
  },
  update(range, tr) {
    let next = range;
    if (next && tr.docChanged) {
      next = {
        from: tr.changes.mapPos(next.from, 1),
        to: tr.changes.mapPos(next.to, -1),
      };
    }
    for (const e of tr.effects) {
      if (e.is(setRawTableEffect)) {
        next = e.value;
      }
    }
    // Automatically snap back to interactive TableWidget once cursor leaves raw table.
    if (next && tr.selection) {
      const sel = tr.state.selection.main;
      if (sel.from < next.from || sel.to > next.to) {
        next = null;
      }
    }
    return next;
  },
});

function selectionTouches(selection, from, to) {
  for (const r of selection.ranges) {
    if (r.from <= to && r.to >= from) return true;
  }
  return false;
}

function activeLineNumbers(state) {
  const lines = new Set();
  for (const r of state.selection.ranges) {
    const start = state.doc.lineAt(r.from).number;
    const end = state.doc.lineAt(r.to).number;
    for (let n = start; n <= end; n += 1) {
      lines.add(n);
    }
  }
  return lines;
}

/**
 * Parses extended fenced code info strings such as:
 *   `haskell title="Merge.hs" {2,4-6} linenums`
 *   `ts title='sync.ts' {3} showLineNumbers`
 */
export function parseCodeFenceInfo(rawInfo) {
  const info = String(rawInfo || '').trim();
  const highlightLines = new Set();
  let title = '';
  let showLineNumbers = false;

  // Extract `title="..."` / `title='...'` / `title=foo.hs`
  let rest = info.replace(/\btitle=(?:"([^"]+)"|'([^']+)'|([^\s{]+))/i, (_, dq, sq, bare) => {
    title = (dq || sq || bare || '').trim();
    return ' ';
  });

  // Extract line highlights `{2,4-6}`
  rest = rest.replace(/\{([0-9,\-\s]+)\}/g, (_, spec) => {
    for (const part of spec.split(',')) {
      const trimmed = part.trim();
      if (!trimmed) continue;
      const range = trimmed.match(/^(\d+)\s*-\s*(\d+)$/);
      if (range) {
        const a = Math.max(1, Number(range[1]));
        const b = Math.min(a + 500, Number(range[2]));
        for (let n = a; n <= b; n += 1) highlightLines.add(n);
      } else if (/^\d+$/.test(trimmed)) {
        const n = Number(trimmed);
        if (n >= 1) highlightLines.add(n);
      }
    }
    return ' ';
  });

  // Extract line-number flags (`linenums`, `showLineNumbers`, `numbers`)
  rest = rest.replace(/\b(linenums|showLineNumbers|line-numbers|numbers)\b/gi, () => {
    showLineNumbers = true;
    return ' ';
  });

  if (highlightLines.size > 0) {
    showLineNumbers = true;
  }

  const lang = (rest.trim().split(/\s+/)[0] || '').replace(/[^a-zA-Z0-9_+#.-]/g, '');
  return { lang, title, highlightLines, showLineNumbers };
}

/**
 * Scans fenced code blocks (``` or ~~~) in document text.
 */
export function scanFencedCodeBlocks(doc) {
  const blocks = [];
  let open = null;

  for (let ln = 1; ln <= doc.lines; ln += 1) {
    const line = doc.line(ln);
    const text = line.text;
    if (!open) {
      const m = text.match(/^\s{0,3}(`{3,}|~{3,})([^\n]*)$/);
      if (m) {
        const fence = m[1];
        const info = m[2].trim();
        // Backtick info strings cannot contain backticks in CommonMark.
        if (fence[0] === '`' && info.includes('`')) continue;
        const parsed = parseCodeFenceInfo(info);
        open = {
          char: fence[0],
          len: fence.length,
          lang: parsed.lang,
          title: parsed.title,
          highlightLines: parsed.highlightLines,
          showLineNumbers: parsed.showLineNumbers,
          startLine: ln,
          from: line.from,
          openLineEnd: line.to,
        };
      }
    } else {
      const closeRe = new RegExp(`^\\s{0,3}${open.char}{${open.len},}\\s*$`);
      if (closeRe.test(text)) {
        blocks.push({
          ...open,
          endLine: ln,
          to: line.to,
          closeLineFrom: line.from,
        });
        open = null;
      }
    }
  }
  if (open) {
    const last = doc.line(doc.lines);
    blocks.push({
      ...open,
      endLine: doc.lines,
      to: last.to,
      closeLineFrom: null,
    });
  }
  return blocks;
}

/**
 * Scans display math blocks (`$$...$$`, single-line or multi-line), skipping
 * excluded ranges (fenced code blocks and active conflicts).
 */
export function scanDisplayMathBlocks(doc, excluded) {
  const isExcluded = (from, to) => excluded.some((r) => from < r.to && to > r.from);
  const blocks = [];
  let open = null;

  for (let ln = 1; ln <= doc.lines; ln += 1) {
    const line = doc.line(ln);
    if (isExcluded(line.from, line.to)) {
      open = null;
      continue;
    }
    const trimmed = line.text.trim();
    if (!open) {
      // Single-line display math: `$$ E = mc^2 $$`
      const single = trimmed.match(/^\$\$(.+?)\$\$$/);
      if (single && !trimmed.startsWith('$$$')) {
        blocks.push({
          from: line.from,
          to: line.to,
          startLine: ln,
          endLine: ln,
          tex: single[1].trim(),
        });
        continue;
      }
      // Opening fence of multi-line display math: `$$` (optionally with leading formula text)
      if (/^\$\$/.test(trimmed) && !/^\$\$\$/.test(trimmed)) {
        open = {
          from: line.from,
          startLine: ln,
          lines: [trimmed.slice(2)],
        };
      }
    } else {
      if (/\$\$$/.test(trimmed)) {
        const before = trimmed.slice(0, -2);
        if (before) open.lines.push(before);
        blocks.push({
          from: open.from,
          to: line.to,
          startLine: open.startLine,
          endLine: ln,
          tex: open.lines.join('\n').trim(),
        });
        open = null;
      } else {
        open.lines.push(line.text);
      }
    }
  }

  return blocks;
}

class KatexWidget extends WidgetType {
  constructor(tex, displayMode, sourceFrom, isPreview = false, katex = null) {
    super();
    this.tex = tex;
    this.displayMode = displayMode;
    this.sourceFrom = sourceFrom;
    this.isPreview = isPreview;
    this.katex = katex;
  }

  eq(other) {
    return (
      other instanceof KatexWidget &&
      other.tex === this.tex &&
      other.displayMode === this.displayMode &&
      other.isPreview === this.isPreview &&
      other.sourceFrom === this.sourceFrom
    );
  }

  toDOM(view) {
    const el = document.createElement(this.displayMode ? 'div' : 'span');
    el.className = this.displayMode
      ? `cm-live-math-block${this.isPreview ? ' cm-live-math-preview' : ''}`
      : 'cm-live-math-inline';
    el.setAttribute('aria-label', `Math formula: ${this.tex}`);

    if (this.isPreview) {
      const label = document.createElement('span');
      label.className = 'cm-live-math-preview-tag';
      label.textContent = 'Preview';
      el.appendChild(label);
    }

    const host = document.createElement('span');
    host.className = 'cm-live-math-render';
    if (this.katex) {
      try {
        host.innerHTML = this.katex.renderToString(this.tex || '\\;', {
          displayMode: this.displayMode,
          throwOnError: false,
          strict: false,
        });
      } catch {
        host.textContent = this.tex;
      }
    } else {
      host.textContent = this.tex;
    }
    el.appendChild(host);

    if (!this.isPreview) {
      el.title = 'Click to edit LaTeX';
      el.addEventListener('mousedown', (e) => {
        e.preventDefault();
        e.stopPropagation();
        let basePos = this.sourceFrom;
        try {
          const domPos = view.posAtDOM(el);
          if (typeof domPos === 'number' && domPos >= 0) basePos = domPos;
        } catch {
          // fallback to sourceFrom
        }
        const target = Math.min(basePos + (this.displayMode ? 2 : 1), view.state.doc.length);
        view.dispatch({ selection: { anchor: target } });
        view.focus();
      });
    }
    return el;
  }

  ignoreEvent() {
    return !this.isPreview;
  }
}

class CheckboxWidget extends WidgetType {
  constructor(checked, bracketFrom) {
    super();
    this.checked = checked;
    this.bracketFrom = bracketFrom;
  }

  eq(other) {
    return (
      other instanceof CheckboxWidget &&
      other.checked === this.checked &&
      other.bracketFrom === this.bracketFrom
    );
  }

  toDOM(view) {
    const input = document.createElement('input');
    input.type = 'checkbox';
    input.className = 'cm-live-checkbox';
    input.checked = this.checked;
    input.setAttribute('aria-label', this.checked ? 'Mark task incomplete' : 'Mark task complete');
    input.addEventListener('mousedown', (e) => {
      e.preventDefault();
      e.stopPropagation();
    });
    input.addEventListener('click', (e) => {
      e.preventDefault();
      e.stopPropagation();
      let from = this.bracketFrom;
      try {
        const domPos = view.posAtDOM(input);
        if (typeof domPos === 'number' && domPos >= 0) {
          const line = view.state.doc.lineAt(Math.min(domPos, view.state.doc.length));
          const m = line.text.match(/^(\s*[-*+]\s+)(\[[ xX]\])/);
          if (m) from = line.from + m[1].length;
        }
      } catch {
        // fallback to bracketFrom
      }
      const to = from + 3;
      if (to > view.state.doc.length) return;
      const cur = view.state.doc.sliceString(from, to);
      if (cur === '[ ]' || cur === '[x]' || cur === '[X]') {
        view.dispatch({
          changes: { from, to, insert: this.checked ? '[ ]' : '[x]' },
        });
      }
    });
    return input;
  }

  ignoreEvent() {
    return true;
  }
}

class BulletWidget extends WidgetType {
  eq(other) {
    return other instanceof BulletWidget;
  }
  toDOM() {
    const span = document.createElement('span');
    span.className = 'cm-live-bullet';
    span.textContent = '•';
    span.setAttribute('aria-hidden', 'true');
    return span;
  }
}

class HrWidget extends WidgetType {
  eq(other) {
    return other instanceof HrWidget;
  }
  toDOM() {
    const hr = document.createElement('span');
    hr.className = 'cm-live-hr';
    hr.setAttribute('aria-hidden', 'true');
    return hr;
  }
}

export function scanFootnotes(doc, excluded) {
  const isExcluded = (from, to) => excluded.some((r) => from < r.to && to > r.from);
  const defs = new Map();
  for (let ln = 1; ln <= doc.lines; ln += 1) {
    const line = doc.line(ln);
    if (isExcluded(line.from, line.to)) continue;
    const m = line.text.match(/^\[\^([^\]]+)\]:\s*(.*)$/);
    if (!m) continue;
    const id = m[1].trim();
    if (!id) continue;
    defs.set(id, {
      id,
      lineNumber: ln,
      from: line.from,
      to: line.to,
      prefixLen: line.text.indexOf(']:') + 2,
      text: m[2].trim(),
    });
  }
  return defs;
}

let footnoteTipEl = null;
function showFootnoteTooltip(anchorEl, id, text) {
  if (!footnoteTipEl) {
    footnoteTipEl = document.createElement('div');
    footnoteTipEl.className = 'gfn-tooltip';
    footnoteTipEl.setAttribute('role', 'tooltip');
    document.body.appendChild(footnoteTipEl);
  }
  footnoteTipEl.innerHTML = '';
  const head = document.createElement('div');
  head.className = 'gfn-tooltip-head';
  head.textContent = `Footnote [^${id}]`;
  const body = document.createElement('div');
  body.className = 'gfn-tooltip-body';
  body.textContent = text || '(empty footnote)';
  footnoteTipEl.append(head, body);
  footnoteTipEl.hidden = false;

  const box = anchorEl.getBoundingClientRect();
  const card = footnoteTipEl.getBoundingClientRect();
  const margin = 10;
  let left = box.left;
  if (left + card.width > window.innerWidth - margin) {
    left = Math.max(margin, window.innerWidth - card.width - margin);
  }
  let top = box.bottom + 6;
  if (top + card.height > window.innerHeight - margin && box.top - card.height - 6 > margin) {
    top = box.top - card.height - 6;
  }
  footnoteTipEl.style.left = `${Math.round(left)}px`;
  footnoteTipEl.style.top = `${Math.round(top)}px`;
}

function hideFootnoteTooltip() {
  if (footnoteTipEl) footnoteTipEl.hidden = true;
}

class FootnoteRefWidget extends WidgetType {
  constructor(id, defInfo) {
    super();
    this.id = id;
    this.defText = defInfo?.text || '';
    this.defFrom = defInfo?.from ?? null;
  }

  eq(other) {
    return (
      other instanceof FootnoteRefWidget &&
      other.id === this.id &&
      other.defText === this.defText &&
      other.defFrom === this.defFrom
    );
  }

  toDOM(view) {
    const btn = document.createElement('button');
    btn.type = 'button';
    btn.className = 'cm-live-footnote-ref';
    btn.textContent = this.id;
    btn.setAttribute('aria-label', `Footnote ${this.id}: ${this.defText}`);

    btn.addEventListener('mouseenter', () => showFootnoteTooltip(btn, this.id, this.defText));
    btn.addEventListener('mouseleave', () => hideFootnoteTooltip());
    btn.addEventListener('mousedown', (e) => {
      e.preventDefault();
      e.stopPropagation();
    });
    btn.addEventListener('click', (e) => {
      e.preventDefault();
      e.stopPropagation();
      hideFootnoteTooltip();
      if (this.defFrom !== null) {
        const target = Math.min(this.defFrom, view.state.doc.length);
        view.dispatch({
          selection: { anchor: target },
          effects: EditorView.scrollIntoView(target, { y: 'center' }),
        });
        view.focus();
      }
    });
    return btn;
  }

  ignoreEvent() {
    return true;
  }
}

class FootnoteDefBadgeWidget extends WidgetType {
  constructor(id) {
    super();
    this.id = id;
  }
  eq(other) {
    return other instanceof FootnoteDefBadgeWidget && other.id === this.id;
  }
  toDOM() {
    const span = document.createElement('span');
    span.className = 'cm-live-footnote-badge';
    span.textContent = this.id;
    return span;
  }
}

class CodeLangWidget extends WidgetType {
  constructor(lang, codeText, title = '') {
    super();
    this.lang = lang;
    this.codeText = codeText;
    this.title = title;
  }
  eq(other) {
    return (
      other instanceof CodeLangWidget &&
      other.lang === this.lang &&
      other.codeText === this.codeText &&
      other.title === this.title
    );
  }
  toDOM() {
    const row = document.createElement('span');
    row.className = 'cm-live-code-header';

    const meta = document.createElement('span');
    meta.className = 'cm-live-code-meta';

    if (this.title) {
      const titleEl = document.createElement('span');
      titleEl.className = 'cm-live-code-title';
      titleEl.textContent = this.title;
      meta.appendChild(titleEl);
    }

    const pill = document.createElement('span');
    pill.className = 'cm-live-code-lang';
    pill.textContent = this.lang || 'code';
    meta.appendChild(pill);

    const copyBtn = document.createElement('button');
    copyBtn.type = 'button';
    copyBtn.className = 'cm-live-code-copy';
    copyBtn.textContent = '⧉ Copy';
    copyBtn.title = 'Copy code block';
    copyBtn.addEventListener('mousedown', (e) => {
      e.preventDefault();
      e.stopPropagation();
    });
    copyBtn.addEventListener('click', (e) => {
      e.preventDefault();
      e.stopPropagation();
      if (navigator.clipboard?.writeText) {
        navigator.clipboard
          .writeText(this.codeText)
          .then(() => {
            copyBtn.textContent = '✓ Copied';
            copyBtn.classList.add('is-copied');
            setTimeout(() => {
              copyBtn.textContent = '⧉ Copy';
              copyBtn.classList.remove('is-copied');
            }, 1500);
          })
          .catch(() => {});
      }
    });

    row.append(meta, copyBtn);
    return row;
  }
  ignoreEvent(event) {
    return event.target instanceof Element && Boolean(event.target.closest('.cm-live-code-copy'));
  }
}

class CalloutHeaderWidget extends WidgetType {
  constructor(callout, isCollapsed, isBlock) {
    super();
    this.callout = callout;
    this.isCollapsed = isCollapsed;
    this.isBlock = isBlock;
  }

  eq(other) {
    return (
      other instanceof CalloutHeaderWidget &&
      other.callout.kind === this.callout.kind &&
      other.callout.title === this.callout.title &&
      other.callout.collapsible === this.callout.collapsible &&
      other.callout.startLine === this.callout.startLine &&
      other.isCollapsed === this.isCollapsed &&
      other.isBlock === this.isBlock
    );
  }

  toDOM(view) {
    const c = this.callout;
    const wrap = document.createElement(this.isBlock ? 'div' : 'span');
    wrap.className = this.isBlock
      ? `cm-live-callout-collapsed cm-live-callout-${c.kind}`
      : `cm-live-callout-head cm-live-callout-head-${c.kind}`;

    const icon = document.createElement('span');
    icon.className = 'cm-live-callout-icon';
    icon.setAttribute('aria-hidden', 'true');
    icon.textContent = c.icon;

    const title = document.createElement('span');
    title.className = 'cm-live-callout-title';
    title.textContent = c.title;

    wrap.append(icon, title);

    if (c.collapsible) {
      const chev = document.createElement('button');
      chev.type = 'button';
      chev.className = 'cm-live-callout-toggle';
      chev.textContent = this.isCollapsed ? '› Expand' : '⌄';
      chev.setAttribute('aria-expanded', String(!this.isCollapsed));
      chev.title = this.isCollapsed ? 'Expand callout' : 'Collapse callout';
      chev.addEventListener('mousedown', (e) => {
        e.preventDefault();
        e.stopPropagation();
      });
      chev.addEventListener('click', (e) => {
        e.preventDefault();
        e.stopPropagation();
        view.dispatch({
          effects: toggleCalloutEffect.of({
            startLine: c.startLine,
            defaultCollapsed: c.defaultCollapsed,
          }),
        });
      });
      wrap.appendChild(chev);
    }

    if (this.isBlock) {
      wrap.addEventListener('mousedown', (e) => {
        if (e.target.closest('.cm-live-callout-toggle')) return;
        e.preventDefault();
        e.stopPropagation();
        view.dispatch({
          effects: toggleCalloutEffect.of({
            startLine: c.startLine,
            defaultCollapsed: c.defaultCollapsed,
          }),
        });
      });
    }
    return wrap;
  }

  ignoreEvent(event) {
    return event.target instanceof Element && Boolean(event.target.closest('.cm-live-callout-toggle'));
  }
}

class ImageBlockWidget extends WidgetType {
  constructor(alt, url, sourceFrom) {
    super();
    this.alt = alt;
    this.url = url;
    this.sourceFrom = sourceFrom;
  }

  eq(other) {
    return (
      other instanceof ImageBlockWidget &&
      other.alt === this.alt &&
      other.url === this.url &&
      other.sourceFrom === this.sourceFrom
    );
  }

  toDOM(view) {
    const wrap = document.createElement('div');
    wrap.className = 'cm-live-image-wrap';

    const fig = document.createElement('figure');
    fig.className = 'cm-live-image-block';
    fig.title = 'Click to edit image Markdown';

    const img = document.createElement('img');
    img.src = this.url;
    img.alt = this.alt || 'image';
    img.loading = 'lazy';
    img.decoding = 'async';
    img.addEventListener('load', () => {
      if (view.dom.isConnected) view.requestMeasure();
    });
    img.addEventListener('error', () => {
      fig.classList.add('is-broken');
      if (view.dom.isConnected) view.requestMeasure();
    });

    fig.appendChild(img);
    if (this.alt) {
      const cap = document.createElement('figcaption');
      cap.textContent = this.alt;
      fig.appendChild(cap);
    }

    fig.addEventListener('mousedown', (e) => {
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

    wrap.appendChild(fig);
    return wrap;
  }

  ignoreEvent() {
    return true;
  }
}

/**
 * StateField holding parsed block structure (fenced code, display math, GFM tables,
 * callouts, and inline images) so both block decorations and inline preview share
 * one fast scan per edit.
 */
function createBlockStructureField(cfg) {
  return StateField.define({
    create(state) {
      return computeBlockStructure(state, cfg);
    },
    update(value, tr) {
      const prevConf = tr.startState.field(conflictStateField, false) || [];
      const nextConf = tr.state.field(conflictStateField, false) || [];
      if (!tr.docChanged && prevConf === nextConf) return value;
      return computeBlockStructure(tr.state, cfg);
    },
  });
}

function computeBlockStructure(state, cfg) {
  const conflicts = state.field(conflictStateField, false) || [];
  const conflictRanges = conflicts.map((c) => ({ from: c.from, to: c.to }));
  const frontmatter = parseYamlFrontmatter(state.doc);
  const fmRange = frontmatter ? [{ from: frontmatter.from, to: frontmatter.to }] : [];

  const allFences = scanFencedCodeBlocks(state.doc).filter(
    (b) => !fmRange.some((r) => b.from < r.to && b.to > r.from)
  );
  const mermaidBlocks = [];
  const codeBlocks = [];
  for (const b of allFences) {
    const bodyStart = b.startLine + 1;
    const bodyEnd = b.closeLineFrom !== null ? b.endLine - 1 : b.endLine;
    const bodyLines = [];
    for (let ln = bodyStart; ln <= bodyEnd; ln += 1) {
      bodyLines.push(state.doc.line(ln).text);
    }
    const enriched = { ...b, codeText: bodyLines.join('\n') };
    if (b.lang.toLowerCase() === 'mermaid') {
      mermaidBlocks.push(enriched);
    } else {
      codeBlocks.push(enriched);
    }
  }

  const excludedForMath = [
    ...conflictRanges,
    ...fmRange,
    ...allFences.map((b) => ({ from: b.from, to: b.to })),
  ];
  const displayMath = scanDisplayMathBlocks(state.doc, excludedForMath);
  const excludedForTables = [
    ...excludedForMath,
    ...displayMath.map((m) => ({ from: m.from, to: m.to })),
  ];
  const tables = findGfmTables(state.doc.toString(), excludedForTables);
  const excludedForExtras = [
    ...excludedForTables,
    ...tables.map((t) => ({ from: t.from, to: t.to })),
  ];
  const callouts = scanCalloutBlocks(state.doc, excludedForExtras);
  const excludedForImages = [
    ...excludedForExtras,
    ...callouts.map((c) => ({ from: c.from, to: c.to })),
  ];
  const images = scanImageBlocks(state.doc, excludedForImages, cfg);
  const footnotes = scanFootnotes(state.doc, excludedForImages);
  return {
    frontmatter,
    codeBlocks,
    mermaidBlocks,
    displayMath,
    tables,
    callouts,
    images,
    footnotes,
    conflictRanges,
  };
}

function isCalloutCollapsed(state, callout) {
  if (!callout.collapsible) return false;
  const collapseMap = state.field(calloutCollapseField, false);
  if (collapseMap && collapseMap.has(callout.startLine)) {
    return collapseMap.get(callout.startLine);
  }
  return callout.defaultCollapsed;
}

/**
 * Builds block-level Live Preview decorations (interactive GFM tables,
 * display math `$$...$$`, collapsed callouts, and inline images) inside a StateField.
 */
function createBlockDecorationsField(structureField, katex) {
  const build = (state) => {
    const { frontmatter, mermaidBlocks, displayMath, tables, callouts, images } = state.field(structureField);
    const rawTable = state.field(rawTableFocusField, false);
    const rawFm = state.field(rawFrontmatterField, false);
    const decos = [];

    if (frontmatter) {
      const isRawFm = rawFm && rawFm.from <= frontmatter.to && rawFm.to >= frontmatter.from;
      if (!isRawFm) {
        decos.push(
          Decoration.replace({
            widget: new FrontmatterWidget(frontmatter, (view) => {
              view.dispatch({
                effects: setRawFrontmatterEffect.of({ from: frontmatter.from, to: frontmatter.to }),
                selection: { anchor: frontmatter.from },
              });
              view.focus();
            }),
            block: true,
          }).range(frontmatter.from, frontmatter.to)
        );
      }
    }

    for (const mb of mermaidBlocks) {
      if (selectionTouches(state.selection, mb.from, mb.to)) {
        decos.push(
          Decoration.widget({
            widget: new MermaidBlockWidget(mb.codeText, mb.from, true),
            side: 1,
            block: true,
          }).range(mb.to)
        );
      } else {
        decos.push(
          Decoration.replace({
            widget: new MermaidBlockWidget(mb.codeText, mb.from, false),
            block: true,
          }).range(mb.from, mb.to)
        );
      }
    }

    for (const m of displayMath) {
      if (selectionTouches(state.selection, m.from, m.to)) {
        // Show live rendered KaTeX preview beneath the editable LaTeX block.
        decos.push(
          Decoration.widget({
            widget: new KatexWidget(m.tex, true, m.from, true, katex),
            side: 1,
            block: true,
          }).range(m.to)
        );
      } else {
        decos.push(
          Decoration.replace({
            widget: new KatexWidget(m.tex, true, m.from, false, katex),
            block: true,
          }).range(m.from, m.to)
        );
      }
    }

    for (const t of tables) {
      const isRaw = rawTable && rawTable.from <= t.to && rawTable.to >= t.from;
      if (isRaw) continue;
      decos.push(
        Decoration.replace({
          widget: new TableWidget(
            t.table,
            t.raw,
            katex,
            (view, fromPos) => {
              const latest = view.state.field(structureField).tables.find(
                (item) => Math.abs(item.from - fromPos) <= 8
              );
              const target = latest || t;
              view.dispatch({
                effects: setRawTableEffect.of({ from: target.from, to: target.to }),
                selection: { anchor: target.from },
              });
              view.focus();
            }
          ),
          block: true,
        }).range(t.from, t.to)
      );
    }

    for (const c of callouts) {
      if (isCalloutCollapsed(state, c) && !selectionTouches(state.selection, c.from, c.to)) {
        decos.push(
          Decoration.replace({
            widget: new CalloutHeaderWidget(c, true, true),
            block: true,
          }).range(c.from, c.to)
        );
      }
    }

    for (const img of images) {
      if (!selectionTouches(state.selection, img.from, img.to)) {
        decos.push(
          Decoration.replace({
            widget: new ImageBlockWidget(img.alt, img.url, img.from),
            block: true,
          }).range(img.from, img.to)
        );
      }
    }

    return Decoration.set(decos, true);
  };

  return StateField.define({
    create(state) {
      return build(state);
    },
    update(decos, tr) {
      const prevStruct = tr.startState.field(structureField, false);
      const nextStruct = tr.state.field(structureField, false);
      if (
        !tr.docChanged &&
        !tr.selection &&
        prevStruct !== undefined &&
        prevStruct === nextStruct &&
        tr.startState.field(rawTableFocusField, false) === tr.state.field(rawTableFocusField, false) &&
        tr.startState.field(rawFrontmatterField, false) === tr.state.field(rawFrontmatterField, false) &&
        tr.startState.field(calloutCollapseField, false) === tr.state.field(calloutCollapseField, false) &&
        tr.startState.field(themeVersionField, false) === tr.state.field(themeVersionField, false)
      ) {
        return decos;
      }
      return build(tr.state);
    },
    provide: (f) => EditorView.decorations.from(f),
  });
}

function addInlineDecorationsForLine(line, state, decos, katex, refs, footnotes) {
  const text = line.text;
  const base = line.from;
  const occupied = []; // Spans with replace/opaque content (code, inline math, links)

  const overlapsOccupied = (from, to) => occupied.some((o) => from < o.to && to > o.from);
  const reserve = (from, to) => occupied.push({ from, to });

  // 1. Inline code spans `` `...` `` (also attach hover preview + ⌘-Click when matching a workspace doc/file/issue)
  const codeRe = /(`+)([^`\n]+?)\1/g;
  let m;
  while ((m = codeRe.exec(text)) !== null) {
    const from = base + m.index;
    const to = from + m[0].length;
    const tickLen = m[1].length;
    const inner = m[2].trim();
    reserve(from, to);
    const refTarget =
      refs?.docPaths?.[inner] ||
      refs?.files?.[inner] ||
      refs?.issues?.[inner.toLowerCase()] ||
      refs?.docIds?.[inner.toLowerCase()] ||
      null;
    const codeSpec = refTarget?.href
      ? {
          class: 'cm-live-code cm-live-code-ref',
          attributes: {
            'data-href': refTarget.href,
            title: `${refTarget.title || inner} (⌘/Ctrl+Click to open)`,
          },
        }
      : { class: 'cm-live-code' };
    decos.push(Decoration.mark(codeSpec).range(from, to));
    if (!selectionTouches(state.selection, from, to)) {
      decos.push(Decoration.replace({}).range(from, from + tickLen));
      decos.push(Decoration.replace({}).range(to - tickLen, to));
    } else {
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(from, from + tickLen));
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(to - tickLen, to));
    }
  }

  // 2. Inline KaTeX `$...$` (not inside code, ignoring escaped `\$` and `$100` prices)
  const mathRe = /(^|[^\\$])\$(?!\s)([^$\n]+?)(?<!\s)\$(?!\d)/g;
  while ((m = mathRe.exec(text)) !== null) {
    const dollarStart = base + m.index + m[1].length;
    const dollarEnd = dollarStart + m[2].length + 2;
    if (overlapsOccupied(dollarStart, dollarEnd)) continue;
    reserve(dollarStart, dollarEnd);
    const tex = m[2];
    if (!selectionTouches(state.selection, dollarStart, dollarEnd)) {
      decos.push(
        Decoration.replace({
          widget: new KatexWidget(tex, false, dollarStart, false, katex),
        }).range(dollarStart, dollarEnd)
      );
    } else {
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(dollarStart, dollarStart + 1));
      decos.push(Decoration.mark({ class: 'cm-live-math-src' }).range(dollarStart + 1, dollarEnd - 1));
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(dollarEnd - 1, dollarEnd));
    }
  }

  // 3. Inline Footnote References `[^id]` (outside code/math)
  if (footnotes && footnotes.size > 0) {
    const fnRe = /\[\^([^\]]+)\](?!:)/g;
    while ((m = fnRe.exec(text)) !== null) {
      const from = base + m.index;
      const to = from + m[0].length;
      if (overlapsOccupied(from, to)) continue;
      const id = m[1].trim();
      const defInfo = footnotes.get(id);
      if (!defInfo) continue;
      reserve(from, to);
      if (!selectionTouches(state.selection, from, to)) {
        decos.push(
          Decoration.replace({
            widget: new FootnoteRefWidget(id, defInfo),
          }).range(from, to)
        );
      } else {
        decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(from, to));
      }
    }
  }

  // 4. Markdown links `[label](url)`
  const linkRe = /(!?)\[([^\]]+)\]\(([^)\s]+)\)/g;
  while ((m = linkRe.exec(text)) !== null) {
    if (m[1] === '!') continue; // Keep image syntax visible for now
    const from = base + m.index;
    const to = from + m[0].length;
    if (overlapsOccupied(from, to)) continue;
    reserve(from, to);
    const labelStart = from + 1;
    const labelEnd = labelStart + m[2].length;
    const url = m[3];
    const resolvedWorkspaceHref =
      refs?.docPaths?.[url]?.href ||
      refs?.files?.[url]?.href ||
      refs?.issues?.[url.toLowerCase()]?.href ||
      refs?.docIds?.[url.toLowerCase()]?.href ||
      '';
    const safeHref =
      resolvedWorkspaceHref || (/^(https?:|\/|#|\.\.?\/|mailto:)/i.test(url) ? url : '');
    const attrs = safeHref
      ? { 'data-href': safeHref, title: `${url} (⌘/Ctrl+Click to open)` }
      : { title: url };
    decos.push(Decoration.mark({ class: 'cm-live-link', attributes: attrs }).range(labelStart, labelEnd));
    if (!selectionTouches(state.selection, from, to)) {
      decos.push(Decoration.replace({}).range(from, labelStart));
      decos.push(Decoration.replace({}).range(labelEnd, to));
    } else {
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(from, labelStart));
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(labelEnd, to));
    }
  }

  // 4. Bold `**text**` and `__text__`
  const boldRe = /(\*\*|__)(?=\S)(.+?)(?<=\S)\1/g;
  while ((m = boldRe.exec(text)) !== null) {
    const from = base + m.index;
    const to = from + m[0].length;
    const innerFrom = from + 2;
    const innerTo = to - 2;
    if (overlapsOccupied(from, innerFrom) || overlapsOccupied(innerTo, to)) continue;
    decos.push(Decoration.mark({ class: 'cm-live-bold' }).range(innerFrom, innerTo));
    if (!selectionTouches(state.selection, from, to)) {
      decos.push(Decoration.replace({}).range(from, innerFrom));
      decos.push(Decoration.replace({}).range(innerTo, to));
      reserve(from, innerFrom);
      reserve(innerTo, to);
    } else {
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(from, innerFrom));
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(innerTo, to));
    }
  }

  // 5. Strikethrough `~~text~~`
  const strikeRe = /~~(?=\S)(.+?)(?<=\S)~~/g;
  while ((m = strikeRe.exec(text)) !== null) {
    const from = base + m.index;
    const to = from + m[0].length;
    const innerFrom = from + 2;
    const innerTo = to - 2;
    if (overlapsOccupied(from, innerFrom) || overlapsOccupied(innerTo, to)) continue;
    decos.push(Decoration.mark({ class: 'cm-live-strike' }).range(innerFrom, innerTo));
    if (!selectionTouches(state.selection, from, to)) {
      decos.push(Decoration.replace({}).range(from, innerFrom));
      decos.push(Decoration.replace({}).range(innerTo, to));
      reserve(from, innerFrom);
      reserve(innerTo, to);
    } else {
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(from, innerFrom));
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(innerTo, to));
    }
  }

  // 6. Italic `*text*` (avoiding `**`)
  const italicRe = /(^|[^*\\])\*(?!\s|\*)([^*\n]+?)(?<!\s)\*(?!\*)/g;
  while ((m = italicRe.exec(text)) !== null) {
    const from = base + m.index + m[1].length;
    const to = from + m[2].length + 2;
    const innerFrom = from + 1;
    const innerTo = to - 1;
    if (overlapsOccupied(from, innerFrom) || overlapsOccupied(innerTo, to)) continue;
    decos.push(Decoration.mark({ class: 'cm-live-italic' }).range(innerFrom, innerTo));
    if (!selectionTouches(state.selection, from, to)) {
      decos.push(Decoration.replace({}).range(from, innerFrom));
      decos.push(Decoration.replace({}).range(innerTo, to));
      reserve(from, innerFrom);
      reserve(innerTo, to);
    } else {
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(from, innerFrom));
      decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(innerTo, to));
    }
  }

  // 7. Gremlin autolinks (`gremlin:/...` and known issue/doc hex IDs)
  if (refs) {
    const docPathRe = /gremlin:\/[^\s)\]`"'>.,;:!?]+/g;
    while ((m = docPathRe.exec(text)) !== null) {
      const from = base + m.index;
      const to = from + m[0].length;
      if (overlapsOccupied(from, to)) continue;
      const info = refs.docPaths?.[m[0]];
      if (info) {
        decos.push(
          Decoration.mark({
            class: 'cm-live-doc-ref',
            attributes: {
              'data-href': info.href,
              title: `${info.title || m[0]} (⌘/Ctrl+Click to open)`,
            },
          }).range(from, to)
        );
      }
    }

    const hexRe = /\b[0-9a-f]{8,32}\b/g;
    while ((m = hexRe.exec(text)) !== null) {
      const from = base + m.index;
      const to = from + m[0].length;
      if (overlapsOccupied(from, to)) continue;
      const issue = refs.issues?.[m[0]];
      if (issue) {
        decos.push(
          Decoration.mark({
            class: 'cm-live-issue-ref',
            attributes: {
              'data-href': issue.href,
              title: `Issue: ${issue.title} [${issue.status}] (⌘/Ctrl+Click to open)`,
            },
          }).range(from, to)
        );
        continue;
      }
      const doc = refs.docIds?.[m[0]];
      if (doc) {
        decos.push(
          Decoration.mark({
            class: 'cm-live-doc-ref',
            attributes: {
              'data-href': doc.href,
              title: `Document: ${doc.title} (⌘/Ctrl+Click to open)`,
            },
          }).range(from, to)
        );
      }
    }
  }
}

function createInlinePreviewPlugin(structureField, katex, refs) {
  return ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.decorations = this.build(view);
      }

      update(update) {
        const prevStruct = update.startState.field(structureField, false);
        const nextStruct = update.state.field(structureField, false);
        if (
          update.docChanged ||
          update.selectionSet ||
          update.viewportChanged ||
          prevStruct === undefined ||
          prevStruct !== nextStruct ||
          update.startState.field(calloutCollapseField, false) !==
            update.state.field(calloutCollapseField, false)
        ) {
          this.decorations = this.build(update.view);
        }
      }

      build(view) {
        const { state } = view;
        const struct = state.field(structureField, false);
        if (!struct) return Decoration.none;
        const {
          frontmatter,
          codeBlocks,
          mermaidBlocks,
          displayMath,
          tables,
          callouts,
          images,
          footnotes,
          conflictRanges,
        } = struct;
        const activeLines = activeLineNumbers(state);
        const decos = [];

        const lineInRanges = (line, ranges) =>
          ranges.some((r) => line.from <= r.to && line.to >= r.from);

        const rawTable = state.field(rawTableFocusField, false);
        const rawFm = state.field(rawFrontmatterField, false);
        const renderedFmRanges =
          frontmatter && !(rawFm && rawFm.from <= frontmatter.to && rawFm.to >= frontmatter.from)
            ? [{ from: frontmatter.from, to: frontmatter.to }]
            : [];
        const renderedTableRanges = tables.filter(
          (t) => !(rawTable && rawTable.from <= t.to && rawTable.to >= t.from)
        );
        const collapsedCalloutRanges = callouts.filter(
          (c) => isCalloutCollapsed(state, c) && !selectionTouches(state.selection, c.from, c.to)
        );
        const renderedImageRanges = images.filter(
          (img) => !selectionTouches(state.selection, img.from, img.to)
        );
        const renderedMermaidRanges = mermaidBlocks.filter(
          (mb) => !selectionTouches(state.selection, mb.from, mb.to)
        );

        const decoratedLines = new Set();

        for (const { from, to } of view.visibleRanges) {
          let pos = from;
          while (pos <= to) {
            const line = state.doc.lineAt(pos);
            pos = line.to + 1;
            if (decoratedLines.has(line.number)) continue;
            decoratedLines.add(line.number);

            // Skip lines owned by block widgets.
            if (lineInRanges(line, conflictRanges)) continue;
            if (lineInRanges(line, renderedFmRanges)) continue;
            if (lineInRanges(line, renderedTableRanges)) continue;
            if (lineInRanges(line, collapsedCalloutRanges)) continue;
            if (lineInRanges(line, renderedImageRanges)) continue;
            if (lineInRanges(line, renderedMermaidRanges)) continue;

            // Active Mermaid block being edited (styled as code block card while live preview renders below).
            const activeMb = mermaidBlocks.find(
              (b) => line.number >= b.startLine && line.number <= b.endLine
            );
            if (activeMb) {
              let cls = 'cm-live-codeblock';
              if (line.number === activeMb.startLine) cls += ' cm-live-codeblock-start';
              if (line.number === activeMb.endLine) cls += ' cm-live-codeblock-end';
              decos.push(Decoration.line({ class: cls }).range(line.from));
              if (line.number === activeMb.startLine || line.number === activeMb.endLine) {
                decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, line.to));
              }
              continue;
            }

            // Open GitHub/Obsidian callouts (`> [!NOTE]` .. `[!CAUTION]`).
            const callout = callouts.find((c) => line.number >= c.startLine && line.number <= c.endLine);
            if (callout) {
              let cls = `cm-live-callout cm-live-callout-${callout.kind}`;
              if (line.number === callout.startLine) cls += ' cm-live-callout-start';
              if (line.number === callout.endLine) cls += ' cm-live-callout-end';
              decos.push(Decoration.line({ class: cls }).range(line.from));

              const isLineActive = activeLines.has(line.number);
              if (line.number === callout.startLine) {
                if (!isLineActive) {
                  decos.push(
                    Decoration.replace({
                      widget: new CalloutHeaderWidget(callout, false, false),
                    }).range(line.from, line.to)
                  );
                } else {
                  decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, line.to));
                }
              } else {
                const qm = line.text.match(/^(\s*>\s?)/);
                if (qm) {
                  const prefixEnd = line.from + qm[1].length;
                  if (!isLineActive) {
                    decos.push(Decoration.replace({}).range(line.from, prefixEnd));
                  } else {
                    decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, prefixEnd));
                  }
                }
                addInlineDecorationsForLine(line, state, decos, katex, refs, footnotes);
              }
              continue;
            }

            const mathBlock = displayMath.find((m) => line.number >= m.startLine && line.number <= m.endLine);
            if (mathBlock) {
              if (selectionTouches(state.selection, mathBlock.from, mathBlock.to)) {
                decos.push(Decoration.line({ class: 'cm-live-math-edit-line' }).range(line.from));
              }
              continue;
            }

            // Fenced code blocks (Copy button, optional filename tab, line highlights, line numbers).
            const cb = codeBlocks.find((b) => line.number >= b.startLine && line.number <= b.endLine);
            if (cb) {
              const blockActive = selectionTouches(state.selection, cb.from, cb.to);
              const isHeader = line.number === cb.startLine;
              const isCloser = line.number === cb.endLine && cb.closeLineFrom !== null;
              const isBodyLine = !isHeader && !isCloser;
              const bodyLineNum = line.number - cb.startLine;

              let cls = 'cm-live-codeblock';
              if (isHeader) cls += ' cm-live-codeblock-start';
              if (line.number === cb.endLine) cls += ' cm-live-codeblock-end';
              if (isBodyLine && cb.highlightLines && cb.highlightLines.has(bodyLineNum)) {
                cls += ' cm-live-code-hl';
              }
              if (isBodyLine && cb.showLineNumbers) {
                cls += ' cm-live-code-numbered';
              }

              const lineSpec =
                isBodyLine && cb.showLineNumbers
                  ? { class: cls, attributes: { 'data-line': String(bodyLineNum) } }
                  : { class: cls };
              decos.push(Decoration.line(lineSpec).range(line.from));

              if (isHeader) {
                if (!blockActive) {
                  decos.push(
                    Decoration.replace({ widget: new CodeLangWidget(cb.lang, cb.codeText, cb.title) }).range(
                      line.from,
                      line.to
                    )
                  );
                } else {
                  decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, line.to));
                }
              } else if (isCloser) {
                if (!blockActive) {
                  decos.push(Decoration.replace({}).range(line.from, line.to));
                } else {
                  decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, line.to));
                }
              }
              continue;
            }

            const isLineActive = activeLines.has(line.number);
            const text = line.text;

            // Footnote definition line `[^id]: text`
            const fnDefMatch = text.match(/^(\[\^([^\]]+)\]:)(\s*)/);
            if (fnDefMatch) {
              decos.push(Decoration.line({ class: 'cm-live-footnote-def' }).range(line.from));
              const prefixEnd = line.from + fnDefMatch[1].length;
              if (!isLineActive) {
                decos.push(
                  Decoration.replace({ widget: new FootnoteDefBadgeWidget(fnDefMatch[2].trim()) }).range(
                    line.from,
                    prefixEnd
                  )
                );
              } else {
                decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, prefixEnd));
              }
              addInlineDecorationsForLine(line, state, decos, katex, refs, footnotes);
              continue;
            }

            // Horizontal rule `---` / `***` / `___`
            if (/^\s{0,3}([-*_])\s*\1\s*\1[\s\1]*$/.test(text)) {
              decos.push(Decoration.line({ class: 'cm-live-hr-line' }).range(line.from));
              if (!isLineActive) {
                decos.push(Decoration.replace({ widget: new HrWidget() }).range(line.from, line.to));
              } else {
                decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, line.to));
              }
              continue;
            }

            // ATX Headings `#`..`######`
            const headingMatch = text.match(/^(#{1,6})(\s+)(.*)$/);
            if (headingMatch) {
              const level = headingMatch[1].length;
              const prefixLen = headingMatch[1].length + headingMatch[2].length;
              decos.push(Decoration.line({ class: `cm-live-h cm-live-h${level}` }).range(line.from));
              if (!isLineActive) {
                decos.push(Decoration.replace({}).range(line.from, line.from + prefixLen));
              } else {
                decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, line.from + prefixLen));
              }
              addInlineDecorationsForLine(line, state, decos, katex, refs, footnotes);
              continue;
            }

            // Blockquote `> `
            const quoteMatch = text.match(/^(\s*>\s?)/);
            if (quoteMatch) {
              decos.push(Decoration.line({ class: 'cm-live-quote' }).range(line.from));
              const prefixEnd = line.from + quoteMatch[1].length;
              if (!isLineActive) {
                decos.push(Decoration.replace({}).range(line.from, prefixEnd));
              } else {
                decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(line.from, prefixEnd));
              }
              addInlineDecorationsForLine(line, state, decos, katex, refs, footnotes);
              continue;
            }

            // Task list item `- [ ] ` / `- [x] `
            const taskMatch = text.match(/^(\s*)([-*+]\s+)(\[[ xX]\])(\s+)/);
            if (taskMatch) {
              const indentLen = taskMatch[1].length;
              const bulletLen = taskMatch[2].length;
              const checked = taskMatch[3] !== '[ ]';
              const bulletStart = line.from + indentLen;
              const bracketStart = bulletStart + bulletLen;
              const bracketEnd = bracketStart + 3;
              const contentStart = bracketEnd + taskMatch[4].length;

              if (checked) {
                decos.push(Decoration.line({ class: 'cm-live-task-done' }).range(line.from));
              }
              // Replace `- [ ]` with interactive checkbox unless cursor is directly inside `- [ ]`.
              if (!selectionTouches(state.selection, bulletStart, bracketEnd)) {
                decos.push(
                  Decoration.replace({
                    widget: new CheckboxWidget(checked, bracketStart),
                  }).range(bulletStart, bracketEnd)
                );
              } else {
                decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(bulletStart, contentStart));
              }
              addInlineDecorationsForLine(line, state, decos, katex, refs, footnotes);
              continue;
            }

            // Standard unordered list bullet `- ` / `* ` / `+ `
            const bulletMatch = text.match(/^(\s*)([-*+])(\s+)/);
            if (bulletMatch) {
              const markStart = line.from + bulletMatch[1].length;
              const markEnd = markStart + 1;
              if (!isLineActive) {
                decos.push(Decoration.replace({ widget: new BulletWidget() }).range(markStart, markEnd));
              } else {
                decos.push(Decoration.mark({ class: 'cm-live-syntax' }).range(markStart, markEnd));
              }
            }

            // Standard inline Markdown decorations.
            addInlineDecorationsForLine(line, state, decos, katex, refs, footnotes);
          }
        }

        return Decoration.set(decos, true);
      }
    },
    {
      decorations: (v) => v.decorations,
    }
  );
}

const linkClickHandler = EditorView.domEventHandlers({
  mousedown(event) {
    if (!(event.metaKey || event.ctrlKey || event.button === 1)) return false;
    const target = event.target instanceof Element
      ? event.target.closest('[data-href]')
      : null;
    if (!target) return false;
    const href = target.getAttribute('data-href');
    if (!href) return false;
    event.preventDefault();
    event.stopPropagation();
    if (/^https?:/i.test(href)) {
      window.open(href, '_blank', 'noopener,noreferrer');
    } else {
      window.location.assign(href);
    }
    return true;
  },
});

/**
 * Returns the complete Obsidian-style Live Preview extension suite.
 * Wrap this inside a CM6 `Compartment` to toggle Live Preview <-> Source (`⌘E`).
 */
export function createLivePreviewExtension({ katex, refs, cfg }) {
  const structureField = createBlockStructureField(cfg || {});
  return [
    rawTableFocusField,
    rawFrontmatterField,
    calloutCollapseField,
    themeVersionField,
    structureField,
    createBlockDecorationsField(structureField, katex),
    createInlinePreviewPlugin(structureField, katex, refs),
    linkClickHandler,
  ];
}
