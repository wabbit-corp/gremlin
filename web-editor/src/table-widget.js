import { WidgetType } from '@codemirror/view';
import { isSafeUrl } from './markdown-structure.js';

/**
 * Splits a GFM pipe-table row into trimmed cell strings, respecting backslash-
 * escaped pipes (`\|`) and inline code spans (`` `a | b` ``).
 */
export function parseTableRow(line) {
  let trimmed = line.trim();
  if (!trimmed.includes('|')) return null;

  if (trimmed.startsWith('|')) {
    trimmed = trimmed.slice(1);
  }
  if (trimmed.endsWith('|')) {
    let slashes = 0;
    for (let i = trimmed.length - 2; i >= 0 && trimmed[i] === '\\'; i -= 1) {
      slashes += 1;
    }
    if (slashes % 2 === 0) {
      trimmed = trimmed.slice(0, -1);
    }
  }

  const cells = [];
  let cur = '';
  let inCode = false;
  let codeTicks = 0;

  for (let i = 0; i < trimmed.length; i += 1) {
    const ch = trimmed[i];
    if (ch === '\\' && !inCode && i + 1 < trimmed.length && trimmed[i + 1] === '|') {
      cur += '|';
      i += 1;
      continue;
    }
    if (ch === '`') {
      let run = 1;
      while (i + run < trimmed.length && trimmed[i + run] === '`') run += 1;
      const ticks = trimmed.slice(i, i + run);
      if (!inCode) {
        inCode = true;
        codeTicks = run;
      } else if (run === codeTicks) {
        inCode = false;
        codeTicks = 0;
      }
      cur += ticks;
      i += run - 1;
      continue;
    }
    if (ch === '|' && !inCode) {
      cells.push(cur.trim());
      cur = '';
      continue;
    }
    cur += ch;
  }
  cells.push(cur.trim());
  return cells;
}

/**
 * Parses a GFM delimiter row (e.g. `| :--- | :---: | ---: |`).
 * Returns an array of `'left' | 'center' | 'right'`, or `null` if invalid.
 */
export function parseDelimiterRow(line) {
  const raw = line.trim();
  if (!raw.includes('-') || !raw.includes('|')) return null;
  const cells = parseTableRow(raw);
  if (!cells || cells.length === 0) return null;

  const alignments = [];
  for (const cell of cells) {
    const c = cell.trim();
    if (!/^:?-{1,}:?$/.test(c)) return null;
    const left = c.startsWith(':');
    const right = c.endsWith(':');
    if (left && right) alignments.push('center');
    else if (right) alignments.push('right');
    else alignments.push('left');
  }
  return alignments;
}

function escapeCellPipes(cell) {
  let out = '';
  let inCode = false;
  let codeTicks = 0;
  const clean = String(cell ?? '').replace(/\r?\n/g, ' ').trim();

  for (let i = 0; i < clean.length; i += 1) {
    const ch = clean[i];
    if (ch === '`') {
      let run = 1;
      while (i + run < clean.length && clean[i + run] === '`') run += 1;
      const ticks = clean.slice(i, i + run);
      if (!inCode) {
        inCode = true;
        codeTicks = run;
      } else if (run === codeTicks) {
        inCode = false;
        codeTicks = 0;
      }
      out += ticks;
      i += run - 1;
      continue;
    }
    if (ch === '|' && !inCode) {
      let slashes = 0;
      for (let j = i - 1; j >= 0 && clean[j] === '\\'; j -= 1) slashes += 1;
      out += slashes % 2 === 0 ? '\\|' : '|';
    } else {
      out += ch;
    }
  }
  return out;
}

/**
 * Serializes `{ headers, alignments, rows }` into a clean, column-aligned
 * GFM pipe table suitable for readable Git diffs.
 */
export function serializeGfmTable(table) {
  const colCount = Math.max(
    1,
    table.headers.length,
    table.alignments.length,
    ...table.rows.map((r) => r.length)
  );

  const headers = Array.from({ length: colCount }, (_, i) => escapeCellPipes(table.headers[i] ?? ''));
  const alignments = Array.from({ length: colCount }, (_, i) => table.alignments[i] || 'left');
  const rows = table.rows.map((r) =>
    Array.from({ length: colCount }, (_, i) => escapeCellPipes(r[i] ?? ''))
  );

  const widths = Array.from({ length: colCount }, (_, c) => {
    const minW = alignments[c] === 'center' ? 5 : alignments[c] === 'right' ? 4 : 3;
    let maxW = Math.max(minW, headers[c].length);
    for (const r of rows) {
      if (r[c].length > maxW) maxW = r[c].length;
    }
    return maxW;
  });

  const pad = (val, width, align) => {
    const gap = Math.max(0, width - val.length);
    if (align === 'right') return `${' '.repeat(gap)}${val}`;
    if (align === 'center') {
      const l = Math.floor(gap / 2);
      return `${' '.repeat(l)}${val}${' '.repeat(gap - l)}`;
    }
    return `${val}${' '.repeat(gap)}`;
  };

  const formatRow = (cells) =>
    `| ${cells.map((c, idx) => pad(c, widths[idx], alignments[idx])).join(' | ')} |`;

  const delimRow = `| ${widths
    .map((w, idx) => {
      const align = alignments[idx];
      if (align === 'center') return `:${'-'.repeat(Math.max(3, w - 2))}:`;
      if (align === 'right') return `${'-'.repeat(Math.max(3, w - 1))}:`;
      return '-'.repeat(Math.max(3, w));
    })
    .join(' | ')} |`;

  const outLines = [formatRow(headers), delimRow, ...rows.map(formatRow)];
  return outLines.join('\n');
}

function normalizeRowLength(cells, colCount) {
  const out = cells.slice(0, colCount);
  while (out.length < colCount) out.push('');
  return out;
}

/**
 * Finds all valid GFM pipe tables in `text`, skipping excluded `[from, to]` ranges.
 */
export function findGfmTables(text, excludedRanges = []) {
  const lines = text.split('\n');
  const offsets = new Array(lines.length);
  let pos = 0;
  for (let i = 0; i < lines.length; i += 1) {
    offsets[i] = pos;
    pos += lines[i].length + 1;
  }

  const isExcluded = (from, to) =>
    excludedRanges.some((r) => from < r.to && to > r.from);

  const tables = [];
  let i = 0;
  while (i + 1 < lines.length) {
    const headerLine = lines[i];
    const delimLine = lines[i + 1];
    const headerFrom = offsets[i];
    const delimTo = offsets[i + 1] + delimLine.length;

    if (isExcluded(headerFrom, delimTo)) {
      i += 1;
      continue;
    }

    const alignments = parseDelimiterRow(delimLine);
    if (!alignments) {
      i += 1;
      continue;
    }

    const headerCells = parseTableRow(headerLine);
    if (!headerCells || headerCells.length !== alignments.length) {
      i += 1;
      continue;
    }

    const colCount = alignments.length;
    const rows = [];
    let endLine = i + 1;
    let j = i + 2;
    while (j < lines.length) {
      const candidate = lines[j];
      if (!candidate.trim() || !candidate.includes('|')) break;
      const lineFrom = offsets[j];
      const lineTo = lineFrom + candidate.length;
      if (isExcluded(lineFrom, lineTo)) break;
      if (/^\s*(#{1,6}\s|>|```|~~~)/.test(candidate)) break;
      const parsed = parseTableRow(candidate);
      if (!parsed) break;
      rows.push(normalizeRowLength(parsed, colCount));
      endLine = j;
      j += 1;
    }

    const from = offsets[i];
    const to = offsets[endLine] + lines[endLine].length;
    tables.push({
      from,
      to,
      raw: text.slice(from, to),
      table: {
        headers: normalizeRowLength(headerCells, colCount),
        alignments,
        rows,
      },
    });
    i = endLine + 1;
  }

  return tables;
}

function escapeHtml(str) {
  return String(str)
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;');
}

function formatCellInlineEmphasis(escapedStr) {
  let out = escapedStr;
  out = out.replace(/\*\*([^*]+)\*\*/g, '<strong>$1</strong>');
  out = out.replace(/__([^_]+)__/g, '<strong>$1</strong>');
  out = out.replace(/~~([^~]+)~~/g, '<del>$1</del>');
  out = out.replace(/(^|[^*])\*([^*]+)\*(?!\*)/g, '$1<em>$2</em>');
  return out;
}

/**
 * Renders lightweight safe inline Markdown (code, KaTeX inline math, bold,
 * italic, strikethrough, links) inside unfocused table cells.
 */
export function renderCellInlineHtml(rawText, katex) {
  const text = String(rawText ?? '');
  if (!text) return '<span class="gtbl-placeholder">&nbsp;</span>';

  const tokens = [];
  const stash = (html) => {
    const key = `\u0000${tokens.length}\u0000`;
    tokens.push(html);
    return key;
  };

  let s = text;
  s = s.replace(/`([^`]+)`/g, (_, code) => stash(`<code>${escapeHtml(code)}</code>`));
  s = s.replace(/<br\s*\/?>/gi, () => stash('<br>'));

  if (katex) {
    const renderKatexInline = (rawMatch, prefix, tex) => {
      const cleaned = tex.trim();
      if (!cleaned) return rawMatch;
      try {
        const rendered = katex.renderToString(cleaned, {
          displayMode: false,
          throwOnError: false,
          strict: false,
        });
        return `${prefix}${stash(`<span class="cm-live-math-inline">${rendered}</span>`)}`;
      } catch {
        return rawMatch;
      }
    };
    s = s.replace(/(^|[^\\$])\$(?!\s)([^$\n]+?)(?<!\s)\$(?!\d)/g, renderKatexInline);
    s = s.replace(/(^|[^\\])((?:\\\\)*)\\\(((?:[^\\\n]|\\[^)])+?)\\\)/g, (m, pre, bs, tex) =>
      renderKatexInline(m, `${pre}${bs}`, tex)
    );
  }

  s = escapeHtml(s);

  // Stash rendered anchor tags before emphasis passes so `__`, `*`, or `~~`
  // inside link URLs can never corrupt HTML attributes.
  s = s.replace(/\[([^\]]+)\]\(([^)\s]+)\)/g, (_, label, url) => {
    const safeUrl = isSafeUrl(url) ? url : '#';
    return stash(
      `<a class="gtbl-link" href="${safeUrl}" target="_blank" rel="noopener">${formatCellInlineEmphasis(label)}</a>`
    );
  });

  s = formatCellInlineEmphasis(s);

  s = s.replace(/\u0000(\d+)\u0000/g, (_, idx) => tokens[Number(idx)] ?? '');
  return s;
}

const flushersByView = new Map();
const widgetDomState = new WeakMap();

function registerFlusher(view, flusher) {
  let set = flushersByView.get(view);
  if (!set) {
    set = new Set();
    flushersByView.set(view, set);
  }
  set.add(flusher);
}

function unregisterFlusher(view, flusher) {
  const set = flushersByView.get(view);
  if (!set) return;
  set.delete(flusher);
  if (set.size === 0) {
    flushersByView.delete(view);
  }
}

export function flushActiveTableEdits(targetView = null) {
  const sets = targetView
    ? [flushersByView.get(targetView)].filter(Boolean)
    : Array.from(flushersByView.values());
  for (const set of sets) {
    for (const fn of Array.from(set)) {
      try {
        fn();
      } catch {
        // ignore detached widget
      }
    }
  }
}

// Single shared popover so only one Notion-style row/column menu is open at a time.
let activeMenuEl = null;
let activeMenuCleanup = null;

function closeTableMenu() {
  if (activeMenuCleanup) {
    activeMenuCleanup();
    activeMenuCleanup = null;
  }
  if (activeMenuEl) {
    activeMenuEl.remove();
    activeMenuEl = null;
  }
}

function openTableMenu(anchorEl, buildContent) {
  closeTableMenu();
  const menu = document.createElement('div');
  menu.className = 'gtbl-menu';
  menu.dataset.gremlinPortal = 'true';
  menu.dataset.gremlinOverlay = 'true';
  menu.setAttribute('role', 'menu');
  buildContent(menu, closeTableMenu);
  document.body.appendChild(menu);
  activeMenuEl = menu;

  const anchor = anchorEl.getBoundingClientRect();
  const rect = menu.getBoundingClientRect();
  const margin = 10;
  let left = anchor.left;
  if (left + rect.width > window.innerWidth - margin) {
    left = Math.max(margin, window.innerWidth - rect.width - margin);
  }
  let top = anchor.bottom + 5;
  if (top + rect.height > window.innerHeight - margin && anchor.top - rect.height - 5 > margin) {
    top = anchor.top - rect.height - 5;
  }
  menu.style.left = `${Math.round(left)}px`;
  menu.style.top = `${Math.round(top)}px`;

  const onDown = (e) => {
    if (!menu.contains(e.target) && !anchorEl.contains(e.target)) {
      closeTableMenu();
    }
  };
  const onKey = (e) => {
    if (e.key === 'Escape') {
      e.preventDefault();
      closeTableMenu();
    }
  };
  const onScroll = () => closeTableMenu();

  document.addEventListener('mousedown', onDown, true);
  document.addEventListener('keydown', onKey, true);
  window.addEventListener('scroll', onScroll, { passive: true });
  activeMenuCleanup = () => {
    document.removeEventListener('mousedown', onDown, true);
    document.removeEventListener('keydown', onKey, true);
    window.removeEventListener('scroll', onScroll);
  };
}

/**
 * Notion-inspired interactive GFM table widget:
 * - Clean editorial table at rest (no permanent 10-button top toolbar)
 * - Direct-manipulation `+` bar along the bottom edge (append row) and `+` rail
 *   along the right edge (append column)
 * - Contextual per-column `⋯` handle (insert left/right, align L/C/R, move, delete)
 *   and per-row `⋮⋮` handle (insert above/below, move up/down, duplicate, delete)
 * - Quiet top-right `</>` pill on hover to inspect/edit raw Markdown pipes
 */
export class TableWidget extends WidgetType {
  constructor(tableData, rawMarkdown, katex, onToggleRaw, onCommit) {
    super();
    this.tableData = tableData;
    this.rawMarkdown = rawMarkdown;
    this.katex = katex;
    this.onToggleRaw = onToggleRaw;
    this.onCommit = onCommit;
  }

  eq(other) {
    return other instanceof TableWidget && other.rawMarkdown === this.rawMarkdown;
  }

  updateDOM(dom) {
    // Reuse DOM in place only when the incoming table Markdown matches what
    // this widget instance just serialized; any external/SSE/undo change rebuilds.
    const st = widgetDomState.get(dom);
    return Boolean(st && st.getLastSerialized() === this.rawMarkdown);
  }

  toDOM(view) {
    const model = {
      headers: [...this.tableData.headers],
      alignments: [...this.tableData.alignments],
      rows: this.tableData.rows.map((r) => [...r]),
    };
    let lastSerialized = this.rawMarkdown;
    let modelDirty = false;
    let activeRow = -1;
    let activeCol = 0;

    const wrap = document.createElement('div');
    wrap.className = 'gtbl-widget';
    wrap.dataset.gremlinTable = 'true';

    // Quiet top-right corner `</>` raw toggle (fades in on hover/focus-within).
    const rawBtn = document.createElement('button');
    rawBtn.type = 'button';
    rawBtn.className = 'gtbl-raw-btn';
    rawBtn.textContent = '</>';
    rawBtn.title = 'Edit raw Markdown pipe table';
    rawBtn.setAttribute('aria-label', 'Edit raw Markdown pipe table');
    rawBtn.addEventListener('mousedown', (e) => e.preventDefault());
    rawBtn.addEventListener('click', (e) => {
      e.preventDefault();
      e.stopPropagation();
      closeTableMenu();
      if (activeEditorFlush) activeEditorFlush();
      commitToEditor(false);
      const range = locateSelfInDoc();
      if (range && this.onToggleRaw) {
        this.onToggleRaw(view, range.from);
      }
    });

    const locateSelfInDoc = () => {
      let pos;
      try {
        pos = view.posAtDOM(wrap);
      } catch {
        return null;
      }
      if (typeof pos !== 'number' || pos < 0) return null;
      const docText = view.state.doc.toString();
      const searchStart = Math.max(0, pos - 4);
      const idx = docText.indexOf(lastSerialized, searchStart);
      if (idx >= 0 && Math.abs(idx - pos) <= 8) {
        return { from: idx, to: idx + lastSerialized.length };
      }
      return null;
    };

    const commitToEditor = () => {
      if (!modelDirty) return;
      const nextMd = serializeGfmTable(model);
      modelDirty = false;
      if (nextMd === lastSerialized) return;
      const range = locateSelfInDoc();
      if (!range) return;
      lastSerialized = nextMd;
      if (this.onCommit) {
        this.onCommit(view, range.from, range.to, nextMd);
      } else {
        view.dispatch({
          changes: { from: range.from, to: range.to, insert: nextMd },
        });
      }
    };

    let activeEditorFlush = null;
    const flusher = () => {
      if (activeEditorFlush) activeEditorFlush();
      commitToEditor();
    };
    registerFlusher(view, flusher);
    widgetDomState.set(wrap, {
      view,
      flusher,
      getLastSerialized: () => lastSerialized,
    });

    // Notion-style spatial frame:
    //   [ table scroll area ] [ + right add-column rail ]
    //   [ + bottom add-row strip                        ]
    const frame = document.createElement('div');
    frame.className = 'gtbl-frame';

    const scrollWrap = document.createElement('div');
    scrollWrap.className = 'gtbl-scroll';
    const tableEl = document.createElement('table');
    tableEl.className = 'gtbl-table';
    scrollWrap.appendChild(tableEl);

    const addColRail = document.createElement('button');
    addColRail.type = 'button';
    addColRail.className = 'gtbl-edge-add gtbl-edge-add-col';
    addColRail.textContent = '+';
    addColRail.title = 'Add column';
    addColRail.setAttribute('aria-label', 'Add column');
    addColRail.addEventListener('mousedown', (e) => e.preventDefault());
    addColRail.addEventListener('click', (e) => {
      e.preventDefault();
      e.stopPropagation();
      insertColAt(model.headers.length);
    });

    const addRowBar = document.createElement('button');
    addRowBar.type = 'button';
    addRowBar.className = 'gtbl-edge-add gtbl-edge-add-row';
    addRowBar.textContent = '+';
    addRowBar.title = 'Add row';
    addRowBar.setAttribute('aria-label', 'Add row');
    addRowBar.addEventListener('mousedown', (e) => e.preventDefault());
    addRowBar.addEventListener('click', (e) => {
      e.preventDefault();
      e.stopPropagation();
      insertRowAt(model.rows.length);
    });

    frame.append(scrollWrap, addColRail, addRowBar);
    wrap.append(rawBtn, frame);

    const focusCell = (rIdx, cIdx) => {
      const sel = tableEl.querySelector(
        `[data-row="${rIdx}"][data-col="${cIdx}"] .gtbl-cell-surface`
      );
      if (sel) sel.focus();
    };

    const getCellValue = (r, c) => (r === -1 ? model.headers[c] ?? '' : model.rows[r]?.[c] ?? '');
    const setCellValue = (r, c, val) => {
      const prev = getCellValue(r, c);
      if (val === prev) return false;
      if (r === -1) model.headers[c] = val;
      else if (model.rows[r]) model.rows[r][c] = val;
      modelDirty = true;
      return true;
    };

    let debounceTimer = null;
    const scheduleCommit = () => {
      if (debounceTimer) clearTimeout(debounceTimer);
      debounceTimer = setTimeout(() => {
        debounceTimer = null;
        commitToEditor(true);
      }, 250);
    };

    // Row & Column structural mutations (always anchored to the exact index!).
    const insertRowAt = (insertIdx, initialCells = null) => {
      if (activeEditorFlush) activeEditorFlush();
      const idx = Math.max(0, Math.min(insertIdx, model.rows.length));
      const newRow = initialCells
        ? [...initialCells]
        : Array.from({ length: model.headers.length }, () => '');
      model.rows.splice(idx, 0, newRow);
      modelDirty = true;
      activeRow = idx;
      commitToEditor(true);
      rebuildTable({ r: idx, c: Math.min(activeCol, model.headers.length - 1) });
    };

    const deleteRowAt = (idx) => {
      if (idx < 0 || idx >= model.rows.length) return;
      if (activeEditorFlush) activeEditorFlush();
      model.rows.splice(idx, 1);
      modelDirty = true;
      activeRow = Math.min(idx, model.rows.length - 1);
      commitToEditor(true);
      rebuildTable(activeRow >= 0 ? { r: activeRow, c: Math.min(activeCol, model.headers.length - 1) } : null);
    };

    const moveRowAt = (idx, delta) => {
      const next = idx + delta;
      if (idx < 0 || next < 0 || next >= model.rows.length) return;
      if (activeEditorFlush) activeEditorFlush();
      const [moved] = model.rows.splice(idx, 1);
      model.rows.splice(next, 0, moved);
      modelDirty = true;
      activeRow = next;
      commitToEditor(true);
      rebuildTable({ r: next, c: Math.min(activeCol, model.headers.length - 1) });
    };

    const insertColAt = (insertIdx) => {
      if (activeEditorFlush) activeEditorFlush();
      const idx = Math.max(0, Math.min(insertIdx, model.headers.length));
      model.headers.splice(idx, 0, `Column ${model.headers.length + 1}`);
      model.alignments.splice(idx, 0, 'left');
      for (const r of model.rows) r.splice(idx, 0, '');
      modelDirty = true;
      activeCol = idx;
      commitToEditor(true);
      rebuildTable({ r: -1, c: idx });
    };

    const deleteColAt = (idx) => {
      if (model.headers.length <= 1 || idx < 0 || idx >= model.headers.length) return;
      if (activeEditorFlush) activeEditorFlush();
      model.headers.splice(idx, 1);
      model.alignments.splice(idx, 1);
      for (const r of model.rows) r.splice(idx, 1);
      modelDirty = true;
      activeCol = Math.max(0, idx - 1);
      commitToEditor(true);
      rebuildTable({ r: Math.min(activeRow, model.rows.length - 1), c: activeCol });
    };

    const moveColAt = (idx, delta) => {
      const next = idx + delta;
      if (idx < 0 || next < 0 || next >= model.headers.length) return;
      if (activeEditorFlush) activeEditorFlush();
      const swap = (arr) => {
        const [item] = arr.splice(idx, 1);
        arr.splice(next, 0, item);
      };
      swap(model.headers);
      swap(model.alignments);
      for (const r of model.rows) swap(r);
      modelDirty = true;
      activeCol = next;
      commitToEditor(true);
      rebuildTable({ r: activeRow, c: next });
    };

    const setAlignAt = (idx, align) => {
      if (idx < 0 || idx >= model.alignments.length) return;
      if (activeEditorFlush) activeEditorFlush();
      if (model.alignments[idx] === align) return;
      model.alignments[idx] = align;
      modelDirty = true;
      commitToEditor(true);
      rebuildTable({ r: activeRow, c: idx });
    };

    const openColumnMenu = (anchorBtn, colIdx) => {
      openTableMenu(anchorBtn, (menu, close) => {
        const mkItem = (label, fn, { disabled = false, danger = false } = {}) => {
          const b = document.createElement('button');
          b.type = 'button';
          b.className = `gtbl-menu-item${danger ? ' is-danger' : ''}`;
          b.textContent = label;
          b.disabled = disabled;
          b.addEventListener('click', (e) => {
            e.preventDefault();
            close();
            fn();
          });
          return b;
        };

        const alignRow = document.createElement('div');
        alignRow.className = 'gtbl-menu-align';
        const curAlign = model.alignments[colIdx] || 'left';
        for (const [val, lbl] of [
          ['left', 'Left'],
          ['center', 'Center'],
          ['right', 'Right'],
        ]) {
          const ab = document.createElement('button');
          ab.type = 'button';
          ab.className = `gtbl-menu-align-btn${curAlign === val ? ' is-active' : ''}`;
          ab.textContent = lbl;
          ab.addEventListener('click', (e) => {
            e.preventDefault();
            close();
            setAlignAt(colIdx, val);
          });
          alignRow.appendChild(ab);
        }

        const sep1 = document.createElement('div');
        sep1.className = 'gtbl-menu-sep';
        const sep2 = document.createElement('div');
        sep2.className = 'gtbl-menu-sep';

        menu.append(
          alignRow,
          sep1,
          mkItem('Insert column left', () => insertColAt(colIdx)),
          mkItem('Insert column right', () => insertColAt(colIdx + 1)),
          mkItem('Move left', () => moveColAt(colIdx, -1), { disabled: colIdx === 0 }),
          mkItem('Move right', () => moveColAt(colIdx, 1), { disabled: colIdx === model.headers.length - 1 }),
          sep2,
          mkItem('Delete column', () => deleteColAt(colIdx), {
            disabled: model.headers.length <= 1,
            danger: true,
          })
        );
      });
    };

    const openRowMenu = (anchorBtn, rowIdx) => {
      openTableMenu(anchorBtn, (menu, close) => {
        const mkItem = (label, fn, { disabled = false, danger = false } = {}) => {
          const b = document.createElement('button');
          b.type = 'button';
          b.className = `gtbl-menu-item${danger ? ' is-danger' : ''}`;
          b.textContent = label;
          b.disabled = disabled;
          b.addEventListener('click', (e) => {
            e.preventDefault();
            close();
            fn();
          });
          return b;
        };

        const sep = document.createElement('div');
        sep.className = 'gtbl-menu-sep';

        menu.append(
          mkItem('Insert row above', () => insertRowAt(rowIdx)),
          mkItem('Insert row below', () => insertRowAt(rowIdx + 1)),
          mkItem('Duplicate row', () => insertRowAt(rowIdx + 1, model.rows[rowIdx])),
          mkItem('Move up', () => moveRowAt(rowIdx, -1), { disabled: rowIdx === 0 }),
          mkItem('Move down', () => moveRowAt(rowIdx, 1), { disabled: rowIdx === model.rows.length - 1 }),
          sep,
          mkItem('Delete row', () => deleteRowAt(rowIdx), { danger: true })
        );
      });
    };

    const updateActiveHighlight = () => {
      for (const el of tableEl.querySelectorAll('.is-active-col, .is-active-row')) {
        el.classList.remove('is-active-col', 'is-active-row');
      }
      for (const el of tableEl.querySelectorAll(`[data-col="${activeCol}"]`)) {
        el.classList.add('is-active-col');
      }
      if (activeRow >= 0) {
        const rowEl = tableEl.querySelector(`tbody tr:nth-child(${activeRow + 1})`);
        if (rowEl) rowEl.classList.add('is-active-row');
      }
    };

    const buildCell = (isHeader, rIdx, cIdx) => {
      const cell = document.createElement(isHeader ? 'th' : 'td');
      cell.dataset.row = String(rIdx);
      cell.dataset.col = String(cIdx);
      const align = model.alignments[cIdx] || 'left';
      if (align !== 'left') cell.classList.add(`align-${align}`);

      // Contextual Notion-style column handle on header cells.
      if (isHeader) {
        const colHandle = document.createElement('button');
        colHandle.type = 'button';
        colHandle.className = 'gtbl-handle gtbl-col-handle';
        colHandle.textContent = '⋯';
        colHandle.title = `Column ${cIdx + 1} options`;
        colHandle.setAttribute('aria-label', `Column ${cIdx + 1} options`);
        colHandle.addEventListener('mousedown', (e) => {
          e.preventDefault();
          e.stopPropagation();
        });
        colHandle.addEventListener('click', (e) => {
          e.preventDefault();
          e.stopPropagation();
          activeCol = cIdx;
          updateActiveHighlight();
          openColumnMenu(colHandle, cIdx);
        });
        cell.appendChild(colHandle);
      }

      // Contextual Notion-style row handle on the first cell of each body row.
      if (!isHeader && cIdx === 0) {
        const rowHandle = document.createElement('button');
        rowHandle.type = 'button';
        rowHandle.className = 'gtbl-handle gtbl-row-handle';
        rowHandle.textContent = '⋮⋮';
        rowHandle.title = `Row ${rIdx + 1} options`;
        rowHandle.setAttribute('aria-label', `Row ${rIdx + 1} options`);
        rowHandle.addEventListener('mousedown', (e) => {
          e.preventDefault();
          e.stopPropagation();
        });
        rowHandle.addEventListener('click', (e) => {
          e.preventDefault();
          e.stopPropagation();
          activeRow = rIdx;
          updateActiveHighlight();
          openRowMenu(rowHandle, rIdx);
        });
        cell.appendChild(rowHandle);
      }

      const surface = document.createElement('div');
      surface.className = 'gtbl-cell-surface';
      surface.tabIndex = 0;
      surface.setAttribute('role', 'textbox');
      surface.setAttribute(
        'aria-label',
        isHeader ? `Header column ${cIdx + 1}` : `Row ${rIdx + 1}, column ${cIdx + 1}`
      );
      surface.innerHTML = renderCellInlineHtml(getCellValue(rIdx, cIdx), this.katex);

      let editing = false;

      const enterEdit = () => {
        if (editing) return;
        editing = true;
        activeRow = rIdx;
        activeCol = cIdx;
        updateActiveHighlight();
        surface.contentEditable = 'true';
        surface.classList.add('is-editing');
        surface.textContent = getCellValue(rIdx, cIdx);

        try {
          const range = document.createRange();
          range.selectNodeContents(surface);
          range.collapse(false);
          const sel = window.getSelection();
          if (sel) {
            sel.removeAllRanges();
            sel.addRange(range);
          }
        } catch {
          // ignore selection edge cases
        }

        activeEditorFlush = () => {
          if (!editing) return;
          setCellValue(rIdx, cIdx, surface.textContent ?? '');
        };
      };

      const exitEdit = (commitNow = true) => {
        if (!editing) return;
        editing = false;
        const val = (surface.textContent ?? '').replace(/\r?\n/g, ' ').trim();
        setCellValue(rIdx, cIdx, val);
        surface.contentEditable = 'false';
        surface.classList.remove('is-editing');
        surface.innerHTML = renderCellInlineHtml(val, this.katex);
        activeEditorFlush = null;
        if (debounceTimer) {
          clearTimeout(debounceTimer);
          debounceTimer = null;
        }
        if (commitNow && modelDirty) commitToEditor(true);
      };

      surface.addEventListener('focus', () => enterEdit());

      surface.addEventListener('mousedown', (e) => {
        if (e.target.closest('a.gtbl-link') && (e.metaKey || e.ctrlKey)) {
          return;
        }
        e.stopPropagation();
        if (!editing) enterEdit();
      });

      surface.addEventListener('input', () => {
        if (!editing) return;
        if (setCellValue(rIdx, cIdx, (surface.textContent ?? '').replace(/\r?\n/g, ' '))) {
          scheduleCommit();
        }
      });

      surface.addEventListener('paste', (e) => {
        e.preventDefault();
        const plain = (e.clipboardData?.getData('text/plain') || '').replace(/\r?\n/g, ' ');
        document.execCommand('insertText', false, plain);
      });

      surface.addEventListener('blur', () => exitEdit(true));

      surface.addEventListener('keydown', (e) => {
        if (e.key === 'Tab') {
          e.preventDefault();
          e.stopPropagation();
          exitEdit(true);
          const colCount = model.headers.length;
          if (e.shiftKey) {
            if (cIdx > 0) focusCell(rIdx, cIdx - 1);
            else if (rIdx > -1) focusCell(rIdx - 1, colCount - 1);
          } else {
            if (cIdx + 1 < colCount) {
              focusCell(rIdx, cIdx + 1);
            } else if (rIdx + 1 < model.rows.length) {
              focusCell(rIdx + 1, 0);
            } else {
              insertRowAt(model.rows.length);
            }
          }
        } else if (e.key === 'Enter' && !e.shiftKey) {
          e.preventDefault();
          e.stopPropagation();
          exitEdit(true);
          if (rIdx + 1 < model.rows.length) {
            focusCell(rIdx + 1, cIdx);
          } else {
            insertRowAt(model.rows.length);
          }
        } else if (e.key === 'Escape') {
          e.preventDefault();
          e.stopPropagation();
          exitEdit(true);
          surface.blur();
          view.focus();
        }
      });

      cell.appendChild(surface);
      return cell;
    };

    const rebuildTable = (focusTarget = null) => {
      tableEl.innerHTML = '';
      const colCount = model.headers.length;

      const thead = document.createElement('thead');
      const headTr = document.createElement('tr');
      for (let c = 0; c < colCount; c += 1) {
        headTr.appendChild(buildCell(true, -1, c));
      }
      thead.appendChild(headTr);
      tableEl.appendChild(thead);

      const tbody = document.createElement('tbody');
      for (let r = 0; r < model.rows.length; r += 1) {
        const tr = document.createElement('tr');
        for (let c = 0; c < colCount; c += 1) {
          tr.appendChild(buildCell(false, r, c));
        }
        tbody.appendChild(tr);
      }
      tableEl.appendChild(tbody);
      view.requestMeasure();

      if (focusTarget) {
        requestAnimationFrame(() => focusCell(focusTarget.r, focusTarget.c));
      }
    };

    rebuildTable();
    return wrap;
  }

  destroy(dom) {
    closeTableMenu();
    const st = dom ? widgetDomState.get(dom) : null;
    if (st) {
      unregisterFlusher(st.view, st.flusher);
      widgetDomState.delete(dom);
    }
  }

  ignoreEvent() {
    return true;
  }
}
