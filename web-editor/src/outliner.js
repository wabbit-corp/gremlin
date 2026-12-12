import { Prec } from '@codemirror/state';
import { keymap } from '@codemirror/view';
import { moveLineUp, moveLineDown, indentWithTab } from '@codemirror/commands';

const LIST_RE = /^(\s*)([-*+]|\d+[.)])(\s+\[[ xX]\])?(\s+|$)/;
const ORDERED_RE = /^(\s*)(\d+)([.)])(\s+)(.*)$/;

function getLineIndent(text) {
  let n = 0;
  while (n < text.length && text[n] === ' ') n += 1;
  return n;
}

function isInsideFencedCode(doc, lineNum) {
  let open = null;
  for (let ln = 1; ln <= lineNum; ln += 1) {
    const text = doc.line(ln).text;
    if (!open) {
      const m = text.match(/^\s{0,3}(`{3,}|~{3,})/);
      if (m) open = { char: m[1][0], len: m[1].length };
    } else {
      const closeRe = new RegExp(`^\\s{0,3}${open.char}{${open.len},}\\s*$`);
      if (closeRe.test(text)) {
        if (ln === lineNum) return true;
        open = null;
      }
    }
  }
  return Boolean(open);
}

/**
 * Finds the end line of a list item including all contiguous deeper-indented
 * nested sub-items / continuation lines.
 */
function findListItemBlockEnd(doc, startLineNum, baseIndent) {
  let end = startLineNum;
  for (let ln = startLineNum + 1; ln <= doc.lines; ln += 1) {
    const text = doc.line(ln).text;
    if (!text.trim()) break;
    const indent = getLineIndent(text);
    if (indent > baseIndent) {
      end = ln;
    } else {
      break;
    }
  }
  return end;
}

/**
 * Computes renumbering changes for ordered list siblings at the same indent
 * level around `anchorLineNum` so `1., 2., 3.` stay sequential after edits/moves.
 */
export function computeOrderedListRenumberChanges(doc, anchorLineNum) {
  if (anchorLineNum < 1 || anchorLineNum > doc.lines) return [];
  const changes = [];
  const seenBlocks = new Set();

  const renumberAt = (seedLn) => {
    if (seedLn < 1 || seedLn > doc.lines) return;
    const m = doc.line(seedLn).text.match(ORDERED_RE);
    if (!m) return;
    const baseIndent = m[1].length;
    const delim = m[3];

    // Walk upwards to start of this contiguous ordered list at `baseIndent`.
    let start = seedLn;
    for (let ln = seedLn - 1; ln >= 1; ln -= 1) {
      const text = doc.line(ln).text;
      if (!text.trim()) break;
      const ind = getLineIndent(text);
      if (ind < baseIndent) break;
      if (ind === baseIndent) {
        const pm = text.match(ORDERED_RE);
        if (!pm || pm[3] !== delim) break;
        start = ln;
      }
    }

    const blockKey = `${start}:${baseIndent}`;
    if (seenBlocks.has(blockKey)) return;
    seenBlocks.add(blockKey);

    // Walk downwards numbering every sibling at `baseIndent`.
    let counter = 1;
    for (let ln = start; ln <= doc.lines; ln += 1) {
      const line = doc.line(ln);
      const text = line.text;
      if (!text.trim()) break;
      const ind = getLineIndent(text);
      if (ind < baseIndent) break;
      if (ind === baseIndent) {
        const pm = text.match(ORDERED_RE);
        if (!pm || pm[3] !== delim) break;
        const expected = String(counter);
        if (pm[2] !== expected) {
          const numFrom = line.from + baseIndent;
          const numTo = numFrom + pm[2].length;
          changes.push({ from: numFrom, to: numTo, insert: expected });
        }
        counter += 1;
      }
    }
  };

  renumberAt(anchorLineNum);
  renumberAt(anchorLineNum - 1);
  renumberAt(anchorLineNum + 1);

  changes.sort((a, b) => a.from - b.from);
  return changes;
}

function applyOrderedRenumber(view, anchorLineNum) {
  const changes = computeOrderedListRenumberChanges(view.state.doc, anchorLineNum);
  if (changes.length > 0) {
    view.dispatch({ changes });
  }
}

/**
 * Obsidian Outliner: `Tab` / `Shift+Tab` anywhere on a list/task line indents
 * or outdents that item and all of its nested sub-items cleanly.
 */
export function indentListItem(view, delta) {
  const { state } = view;
  const sel = state.selection.main;
  const startLine = state.doc.lineAt(sel.from);
  const endLine = state.doc.lineAt(sel.to);
  if (isInsideFencedCode(state.doc, startLine.number)) return false;

  const startMatch = startLine.text.match(LIST_RE);
  if (!startMatch) return false;

  const baseIndent = startMatch[1].length;
  let lastLineNum = endLine.number;
  if (sel.empty) {
    lastLineNum = findListItemBlockEnd(state.doc, startLine.number, baseIndent);
  }

  const changes = [];
  for (let ln = startLine.number; ln <= lastLineNum; ln += 1) {
    const line = state.doc.line(ln);
    if (delta > 0) {
      changes.push({ from: line.from, to: line.from, insert: '  ' });
    } else {
      const leading = Math.min(2, getLineIndent(line.text));
      if (leading > 0) {
        changes.push({ from: line.from, to: line.from + leading, insert: '' });
      }
    }
  }

  if (changes.length === 0) return true;
  view.dispatch({ changes });
  applyOrderedRenumber(view, startLine.number);
  return true;
}

/**
 * Smart `Enter` on list/task lines:
 * - Continues `- [ ]`, `- `, `* `, or `N. ` cleanly
 * - Exits the list when pressing `Enter` on an empty bullet/task/numbered item
 */
export function smartListEnter(view) {
  const { state } = view;
  const sel = state.selection.main;
  if (!sel.empty) return false;
  const line = state.doc.lineAt(sel.head);
  if (isInsideFencedCode(state.doc, line.number)) return false;

  const m = line.text.match(/^(\s*)([-*+]|\d+[.)])(\s+\[[ xX]\])?(\s+)(.*)$/);
  if (!m) return false;

  const indent = m[1];
  const marker = m[2];
  const taskPart = m[3] || '';
  const spaceAfter = m[4];
  const body = m[5];
  const prefixLen = indent.length + marker.length + taskPart.length + spaceAfter.length;

  // If cursor is inside the prefix itself, fall back to normal Enter.
  if (sel.head < line.from + prefixLen) return false;

  // Empty list item -> exit the list cleanly!
  if (!body.trim()) {
    view.dispatch({
      changes: { from: line.from, to: line.to, insert: '' },
      selection: { anchor: line.from },
    });
    applyOrderedRenumber(view, line.number);
    return true;
  }

  let nextMarker = marker;
  const ord = marker.match(/^(\d+)([.)])$/);
  if (ord) {
    nextMarker = `${Number(ord[1]) + 1}${ord[2]}`;
  }
  const nextTask = taskPart ? ' [ ]' : '';
  const insert = `\n${indent}${nextMarker}${nextTask} `;

  view.dispatch({
    changes: { from: sel.head, to: sel.head, insert },
    selection: { anchor: sel.head + insert.length },
  });
  if (ord) {
    applyOrderedRenumber(view, line.number + 1);
  }
  return true;
}

/**
 * `⌘Enter` / `Ctrl+Enter`: toggles `- [ ]` <-> `- [x]` on the current line
 * (or converts a plain bullet/prose line into a task item).
 */
export function toggleTaskCheckboxShortcut(view) {
  const { state } = view;
  const line = state.doc.lineAt(state.selection.main.from);
  if (isInsideFencedCode(state.doc, line.number)) return false;

  const taskMatch = line.text.match(/^(\s*[-*+]\s+)\[([ xX])\](\s*)/);
  if (taskMatch) {
    const pos = line.from + taskMatch[1].length + 1;
    const nextChar = taskMatch[2] === ' ' ? 'x' : ' ';
    view.dispatch({
      changes: { from: pos, to: pos + 1, insert: nextChar },
    });
    return true;
  }

  const bulletMatch = line.text.match(/^(\s*[-*+]\s+)/);
  if (bulletMatch) {
    const insertAt = line.from + bulletMatch[1].length;
    view.dispatch({
      changes: { from: insertAt, to: insertAt, insert: '[ ] ' },
    });
    return true;
  }

  const indentMatch = line.text.match(/^(\s*)/);
  const indentLen = indentMatch ? indentMatch[1].length : 0;
  view.dispatch({
    changes: { from: line.from + indentLen, to: line.from + indentLen, insert: '- [ ] ' },
  });
  return true;
}

function moveLineAndRenumber(dir) {
  return (view) => {
    const moved = dir < 0 ? moveLineUp(view) : moveLineDown(view);
    if (!moved) return false;
    const lineNum = view.state.doc.lineAt(view.state.selection.main.head).number;
    applyOrderedRenumber(view, lineNum);
    return true;
  };
}

/**
 * Counts `- [ ]` and `- [x]` tasks across the document (skipping fenced code blocks).
 */
export function countDocumentTasks(doc) {
  let done = 0;
  let total = 0;
  let inFence = null;
  for (let ln = 1; ln <= doc.lines; ln += 1) {
    const text = doc.line(ln).text;
    if (!inFence) {
      const fm = text.match(/^\s{0,3}(`{3,}|~{3,})/);
      if (fm) {
        inFence = { char: fm[1][0], len: fm[1].length };
        continue;
      }
      const tm = text.match(/^\s*[-*+]\s+\[([ xX])\]\s+/);
      if (tm) {
        total += 1;
        if (tm[1] !== ' ') done += 1;
      }
    } else {
      const closeRe = new RegExp(`^\\s{0,3}${inFence.char}{${inFence.len},}\\s*$`);
      if (closeRe.test(text)) inFence = null;
    }
  }
  return { done, total };
}

/**
 * Sorts each contiguous top-level checklist group so unchecked `- [ ]` tasks
 * appear first and completed `- [x]` tasks settle cleanly at the bottom.
 */
export function sortCompletedTasksToBottom(view) {
  const { doc } = view.state;
  const changes = [];
  let inFence = null;
  let ln = 1;

  while (ln <= doc.lines) {
    const line = doc.line(ln);
    const text = line.text;
    if (!inFence) {
      const fm = text.match(/^\s{0,3}(`{3,}|~{3,})/);
      if (fm) {
        inFence = { char: fm[1][0], len: fm[1].length };
        ln += 1;
        continue;
      }
      const tm = text.match(/^(\s*)[-*+]\s+\[([ xX])\]\s+/);
      if (tm) {
        const baseIndent = tm[1].length;
        const groupStart = ln;
        const items = [];

        while (ln <= doc.lines) {
          const curText = doc.line(ln).text;
          const m = curText.match(/^(\s*)[-*+]\s+\[([ xX])\]\s+/);
          if (!m || m[1].length !== baseIndent) break;
          const itemEnd = findListItemBlockEnd(doc, ln, baseIndent);
          const itemLines = [];
          for (let k = ln; k <= itemEnd; k += 1) {
            itemLines.push(doc.line(k).text);
          }
          items.push({ checked: m[2] !== ' ', lines: itemLines });
          ln = itemEnd + 1;
        }

        const groupEnd = ln - 1;
        if (items.length > 1) {
          const unchecked = items.filter((i) => !i.checked);
          const checked = items.filter((i) => i.checked);
          const sortedText = [...unchecked, ...checked].flatMap((i) => i.lines).join('\n');
          const from = doc.line(groupStart).from;
          const to = doc.line(groupEnd).to;
          if (sortedText !== doc.sliceString(from, to)) {
            changes.push({ from, to, insert: sortedText });
          }
        }
        continue;
      }
    } else {
      const closeRe = new RegExp(`^\\s{0,3}${inFence.char}{${inFence.len},}\\s*$`);
      if (closeRe.test(text)) inFence = null;
    }
    ln += 1;
  }

  if (changes.length === 0) return false;
  view.dispatch({ changes });
  return true;
}

export function createOutlinerExtension() {
  return Prec.high(
    keymap.of([
      { key: 'Tab', run: (v) => indentListItem(v, 1) || indentWithTab.run(v) },
      { key: 'Shift-Tab', run: (v) => indentListItem(v, -1) || indentWithTab.shift(v) },
      { key: 'Enter', run: smartListEnter },
      { key: 'Mod-Enter', run: toggleTaskCheckboxShortcut },
      { key: 'Alt-ArrowUp', run: moveLineAndRenumber(-1) },
      { key: 'Alt-ArrowDown', run: moveLineAndRenumber(1) },
    ])
  );
}
