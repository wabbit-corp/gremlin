import { Prec } from '@codemirror/state';
import { EditorView, keymap } from '@codemirror/view';
import { foldService, foldGutter, codeFolding, foldKeymap } from '@codemirror/language';
import { serializeGfmTable } from './table-widget.js';

const WRAP_PAIRS = {
  '*': '*',
  '`': '`',
  '$': '$',
  '~': '~',
  '(': ')',
  '[': ']',
};

function isInsideFencedCode(doc, pos) {
  const targetLine = doc.lineAt(pos).number;
  let open = null;
  for (let ln = 1; ln <= targetLine; ln += 1) {
    const text = doc.line(ln).text;
    if (!open) {
      const m = text.match(/^\s{0,3}(`{3,}|~{3,})/);
      if (m) open = { char: m[1][0], len: m[1].length };
    } else {
      const closeRe = new RegExp(`^\\s{0,3}${open.char}{${open.len},}\\s*$`);
      if (closeRe.test(text)) {
        if (ln === targetLine) return true;
        open = null;
      }
    }
  }
  return Boolean(open);
}

/**
 * Parses an HTML <table> fragment (e.g. copied from Google Sheets, Excel, Notion,
 * or web pages) into `{ headers, alignments, rows }`, or returns `null`.
 */
export function parseHtmlTableToModel(html) {
  if (!html || !/<table[\s>]/i.test(html)) return null;
  try {
    const parser = new DOMParser();
    const doc = parser.parseFromString(html, 'text/html');
    const table = doc.querySelector('table');
    if (!table) return null;
    const trs = Array.from(table.querySelectorAll('tr'));
    if (trs.length < 2) return null;

    const matrix = [];
    for (const tr of trs) {
      const cells = Array.from(tr.querySelectorAll(':scope > th, :scope > td')).map((cell) =>
        (cell.textContent || '').replace(/\s+/g, ' ').trim()
      );
      if (cells.length > 0) matrix.push(cells);
    }
    if (matrix.length < 2) return null;
    const colCount = Math.max(...matrix.map((r) => r.length));
    if (colCount < 2) return null;

    const padRow = (r) => Array.from({ length: colCount }, (_, i) => r[i] ?? '');
    return {
      headers: padRow(matrix[0]),
      alignments: Array.from({ length: colCount }, () => 'left'),
      rows: matrix.slice(1).map(padRow),
    };
  } catch {
    return null;
  }
}

/**
 * Parses tab-separated (TSV) spreadsheet clipboard text into a GFM table model.
 */
export function parseTsvToModel(text) {
  if (!text || !text.includes('\t')) return null;
  const lines = text
    .replace(/\r\n/g, '\n')
    .replace(/\r/g, '\n')
    .split('\n')
    .filter((l, idx, arr) => l.length > 0 || (idx > 0 && idx < arr.length - 1));
  if (lines.length < 2) return null;

  const rows = lines.map((line) => line.split('\t').map((c) => c.trim()));
  const colCounts = rows.map((r) => r.length);
  const maxCols = Math.max(...colCounts);
  if (maxCols < 2) return null;
  // Require at least half of rows to contain tabs so accidental single-tab prose isn't converted.
  const tabbedRows = rows.filter((r) => r.length >= 2).length;
  if (tabbedRows < Math.max(2, Math.ceil(rows.length * 0.75))) return null;

  const padRow = (r) => Array.from({ length: maxCols }, (_, i) => r[i] ?? '');
  return {
    headers: padRow(rows[0]),
    alignments: Array.from({ length: maxCols }, () => 'left'),
    rows: rows.slice(1).map(padRow),
  };
}

function readBlobAsDataUrl(file) {
  return new Promise((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = () => resolve(String(reader.result || ''));
    reader.onerror = () => reject(new Error('Failed to read image file.'));
    reader.readAsDataURL(file);
  });
}

export async function uploadImageToRepo(cfg, file, onStatus) {
  if (!cfg.uploadImageUrl || !cfg.docPath) {
    if (onStatus) {
      onStatus('Image uploads are supported on writable repository Markdown files.', { tone: 'warn' });
    }
    return null;
  }
  if (file.size > 5 * 1024 * 1024) {
    if (onStatus) onStatus('Image exceeds the 5 MiB upload limit.', { tone: 'error' });
    return null;
  }
  if (onStatus) onStatus('Uploading image…', { tone: 'info' });
  try {
    const dataUrl = await readBlobAsDataUrl(file);
    const res = await fetch(cfg.uploadImageUrl, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json', Accept: 'application/json' },
      credentials: 'same-origin',
      body: JSON.stringify({
        csrf: cfg.csrf,
        doc_path: cfg.docPath,
        filename: file.name || 'pasted-image.png',
        data_base64: dataUrl,
      }),
    });
    const data = await res.json().catch(() => ({}));
    if (!res.ok || !data.relative_path) {
      if (onStatus) onStatus(`Image upload failed: ${data.error || `HTTP ${res.status}`}`, { tone: 'error' });
      return null;
    }
    if (onStatus) onStatus(`Saved image to ${data.repo_path}`, { tone: 'ok' });
    return data;
  } catch (err) {
    if (onStatus) onStatus(`Image upload failed: ${err?.message || 'network error'}`, { tone: 'error' });
    return null;
  }
}

/**
 * Markdown ATX Heading fold service: folds from the end of a heading line
 * through all lines until the next heading of equal or higher level (or EOF).
 */
export const markdownHeadingFoldService = foldService.of((state, lineStart) => {
  const startLine = state.doc.lineAt(lineStart);
  const m = startLine.text.match(/^(#{1,6})\s+/);
  if (!m) return null;
  if (isInsideFencedCode(state.doc, startLine.from)) return null;

  const level = m[1].length;
  let endLineNum = startLine.number;
  let inFence = null;

  for (let ln = startLine.number + 1; ln <= state.doc.lines; ln += 1) {
    const text = state.doc.line(ln).text;
    if (!inFence) {
      const fm = text.match(/^\s{0,3}(`{3,}|~{3,})/);
      if (fm) {
        inFence = { char: fm[1][0], len: fm[1].length };
        endLineNum = ln;
        continue;
      }
      const hm = text.match(/^(#{1,6})\s+/);
      if (hm && hm[1].length <= level) {
        break;
      }
    } else {
      const closeRe = new RegExp(`^\\s{0,3}${inFence.char}{${inFence.len},}\\s*$`);
      if (closeRe.test(text)) inFence = null;
    }
    endLineNum = ln;
  }

  // Trim trailing blank lines inside the folded region so the next heading keeps breathing room.
  while (endLineNum > startLine.number && !state.doc.line(endLineNum).text.trim()) {
    endLineNum -= 1;
  }
  if (endLineNum <= startLine.number) return null;
  return {
    from: startLine.to,
    to: state.doc.line(endLineNum).to,
  };
});

/**
 * Builds Smart Editing extensions:
 * - Wrap selected text when typing *, `, $, ~, (, [
 * - Smart paste: URL onto selection -> [selection](url); HTML table / TSV -> GFM table; Image paste -> upload & insert
 * - Drag-and-drop image upload for repository Markdown files
 * - Heading folding gutter & keyboard shortcuts
 * - Alt+ArrowUp / Alt+ArrowDown line/task reordering
 */
export function createSmartEditingExtensions({ cfg, shell, onToast }) {
  // 1. Wrap selection on delimiter keypress (*, `, $, ~, (, [).
  const wrapSelectionHandler = EditorView.inputHandler.of((view, from, to, text) => {
    if (from === to || text.length !== 1) return false;
    const close = WRAP_PAIRS[text];
    if (!close) return false;
    const selected = view.state.doc.sliceString(from, to);
    view.dispatch({
      changes: { from, to, insert: `${text}${selected}${close}` },
      selection: { anchor: from + 1, head: to + 1 },
    });
    return true;
  });

  // 2. Smart Paste & Drag-and-Drop Image Upload.
  const insertUploadedImage = async (view, file, insertPos = null) => {
    const result = await uploadImageToRepo(cfg, file, onToast);
    if (!result) return;
    const pos = insertPos !== null ? Math.max(0, Math.min(insertPos, view.state.doc.length)) : view.state.selection.main.from;
    const line = view.state.doc.lineAt(pos);
    const leading = line.text.trim() ? '\n\n' : '';
    const alt = (file.name || 'image').replace(/\.[^.]+$/, '').replace(/[\[\]]/g, '').trim() || 'image';
    const md = `${leading}![${alt}](${result.relative_path})\n\n`;
    view.dispatch({
      changes: { from: pos, to: pos, insert: md },
      selection: { anchor: pos + md.length },
    });
    view.focus();
  };

  const domHandlers = EditorView.domEventHandlers({
    paste(event, view) {
      const cd = event.clipboardData;
      if (!cd) return false;

      // Ignore pastes inside interactive table cells (handled by TableWidget).
      if (event.target instanceof Element && event.target.closest('.gtbl-widget')) {
        return false;
      }

      // A. Image paste on writable repository Markdown files.
      if (cfg.uploadImageUrl && cd.items) {
        for (const item of Array.from(cd.items)) {
          if (item.kind === 'file' && /^image\/(png|jpeg|gif|webp)$/i.test(item.type)) {
            const file = item.getAsFile();
            if (file) {
              event.preventDefault();
              void insertUploadedImage(view, file);
              return true;
            }
          }
        }
      }

      const sel = view.state.selection.main;
      const inCode = isInsideFencedCode(view.state.doc, sel.from);
      if (inCode) return false;

      const plain = cd.getData('text/plain') || '';
      const trimmedPlain = plain.trim();

      // B. Pasting a URL (or gremlin:/ link) onto selected text wraps it as [selected](url).
      if (sel.from !== sel.to && /^(https?:\/\/\S+|gremlin:\/\S+)$/i.test(trimmedPlain)) {
        const selected = view.state.doc.sliceString(sel.from, sel.to);
        if (!selected.includes('\n') && !/^https?:\/\//i.test(selected.trim())) {
          event.preventDefault();
          const insert = `[${selected}](${trimmedPlain})`;
          view.dispatch({
            changes: { from: sel.from, to: sel.to, insert },
            selection: { anchor: sel.from + insert.length },
          });
          return true;
        }
      }

      // C. Pasting HTML table (Sheets/Excel/web) or TSV -> formatted interactive GFM table!
      const html = cd.getData('text/html') || '';
      const tableModel = parseHtmlTableToModel(html) || parseTsvToModel(plain);
      if (tableModel) {
        event.preventDefault();
        const line = view.state.doc.lineAt(sel.from);
        const leading = line.text.trim() ? '\n\n' : '';
        const md = `${leading}${serializeGfmTable(tableModel)}\n\n`;
        view.dispatch({
          changes: { from: sel.from, to: sel.to, insert: md },
          selection: { anchor: sel.from + md.length },
        });
        if (onToast) onToast('Converted pasted table into interactive Markdown table.', { tone: 'ok' });
        return true;
      }

      return false;
    },

    dragover(event) {
      if (!cfg.uploadImageUrl) return false;
      const hasFiles = Array.from(event.dataTransfer?.types || []).includes('Files');
      if (!hasFiles) return false;
      event.preventDefault();
      if (shell) shell.classList.add('is-drag-image');
      return true;
    },

    dragleave(event) {
      if (shell && !shell.contains(event.relatedTarget)) {
        shell.classList.remove('is-drag-image');
      }
      return false;
    },

    drop(event, view) {
      if (shell) shell.classList.remove('is-drag-image');
      if (!cfg.uploadImageUrl) return false;
      const files = Array.from(event.dataTransfer?.files || []).filter((f) =>
        /^image\/(png|jpeg|gif|webp)$/i.test(f.type)
      );
      if (files.length === 0) return false;
      event.preventDefault();
      const dropPos = view.posAtCoords({ x: event.clientX, y: event.clientY });
      void insertUploadedImage(view, files[0], dropPos);
      return true;
    },
  });

  // 3. Heading folding gutter + clean pill placeholder.
  const foldingExtensions = [
    markdownHeadingFoldService,
    codeFolding({
      placeholderDOM(view, onclick) {
        const span = document.createElement('button');
        span.type = 'button';
        span.className = 'cm-live-fold-pill';
        span.textContent = '···';
        span.title = 'Click to expand section';
        span.addEventListener('click', onclick);
        return span;
      },
    }),
    foldGutter({
      markerDOM(open) {
        const span = document.createElement('span');
        span.className = `cm-live-fold-chevron${open ? ' is-open' : ''}`;
        span.textContent = open ? '⌄' : '›';
        span.title = open ? 'Fold section' : 'Unfold section';
        return span;
      },
    }),
  ];

  // 4. Fold keymap (Alt+Up/Down & Outliner list keys live in outliner.js).
  const editingKeymap = Prec.high(keymap.of([...foldKeymap]));

  return [wrapSelectionHandler, domHandlers, ...foldingExtensions, editingKeymap];
}
