import { StateEffect, StateField } from '@codemirror/state';
import { Decoration, EditorView, WidgetType } from '@codemirror/view';
import { invertedEffects } from '@codemirror/commands';

export const setConflictsEffect = StateEffect.define();
export const removeConflictEffect = StateEffect.define();
export const setMergedFlashEffect = StateEffect.define();

function joinBoth(localText, incomingText) {
  if (!localText) return incomingText || '';
  if (!incomingText) return localText;
  if (localText.endsWith('\n')) return `${localText}${incomingText}`;
  return `${localText}\n${incomingText}`;
}

export function resolveConflict(view, id, mode) {
  const conflicts = view.state.field(conflictStateField, false) || [];
  const target = conflicts.find((c) => c.id === id);
  if (!target) return false;

  let insert = '';
  if (mode === 'mine') insert = target.localText;
  else if (mode === 'incoming') insert = target.incomingText;
  else insert = joinBoth(target.localText, target.incomingText);

  const tx = {
    changes: { from: target.from, to: target.to, insert },
    effects: removeConflictEffect.of(id),
  };
  if (mode === 'manual') {
    tx.selection = { anchor: target.from };
  }
  view.dispatch(tx);
  if (mode === 'manual') {
    view.focus();
  }
  return true;
}

export function resolveAllConflicts(view, mode) {
  const conflicts = view.state.field(conflictStateField, false) || [];
  if (conflicts.length === 0) return false;

  const sorted = [...conflicts].sort((a, b) => a.from - b.from);
  const changes = sorted.map((c) => ({
    from: c.from,
    to: c.to,
    insert:
      mode === 'mine'
        ? c.localText
        : mode === 'incoming'
          ? c.incomingText
          : joinBoth(c.localText, c.incomingText),
  }));

  view.dispatch({
    changes,
    effects: setConflictsEffect.of([]),
  });
  return true;
}

function previewLines(text) {
  if (!text) return '(deleted)';
  return text.endsWith('\n') ? text.slice(0, -1) : text;
}

class ConflictWidget extends WidgetType {
  constructor(conflict, index, total) {
    super();
    this.conflict = conflict;
    this.index = index;
    this.total = total;
  }

  eq(other) {
    return (
      other instanceof ConflictWidget &&
      other.conflict.id === this.conflict.id &&
      other.index === this.index &&
      other.total === this.total &&
      other.conflict.baseText === this.conflict.baseText &&
      other.conflict.localText === this.conflict.localText &&
      other.conflict.incomingText === this.conflict.incomingText
    );
  }

  toDOM(view) {
    const c = this.conflict;
    const card = document.createElement('div');
    card.className = 'gconf-card';
    card.dataset.conflictId = String(c.id);
    card.setAttribute('role', 'region');
    card.setAttribute('aria-label', `Merge conflict ${this.index + 1} of ${this.total}`);

    const header = document.createElement('div');
    header.className = 'gconf-head';

    const title = document.createElement('strong');
    title.className = 'gconf-title';
    title.textContent = `Conflict ${this.index + 1} of ${this.total}`;

    const actions = document.createElement('div');
    actions.className = 'gconf-actions';

    const mkBtn = (label, mode, cls) => {
      const btn = document.createElement('button');
      btn.type = 'button';
      btn.className = `gconf-btn ${cls}`;
      btn.textContent = label;
      btn.addEventListener('mousedown', (e) => e.preventDefault());
      btn.addEventListener('click', (e) => {
        e.preventDefault();
        e.stopPropagation();
        resolveConflict(view, c.id, mode);
      });
      return btn;
    };

    actions.append(
      mkBtn('Keep mine', 'mine', 'gconf-btn-mine'),
      mkBtn('Take incoming', 'incoming', 'gconf-btn-incoming'),
      mkBtn('Keep both', 'both', 'gconf-btn-neutral'),
      mkBtn('Edit manually', 'manual', 'gconf-btn-ghost')
    );

    header.append(title, actions);

    const grid = document.createElement('div');
    grid.className = 'gconf-grid';

    const minePane = document.createElement('div');
    minePane.className = 'gconf-pane gconf-pane-mine';
    const mineLabel = document.createElement('div');
    mineLabel.className = 'gconf-pane-label';
    mineLabel.textContent = 'Yours (unsaved draft)';
    const minePre = document.createElement('pre');
    minePre.className = `gconf-code${c.localText ? '' : ' is-empty'}`;
    minePre.textContent = previewLines(c.localText);
    minePane.append(mineLabel, minePre);

    const incPane = document.createElement('div');
    incPane.className = 'gconf-pane gconf-pane-incoming';
    const incLabel = document.createElement('div');
    incLabel.className = 'gconf-pane-label';
    incLabel.textContent = 'Incoming update';
    const incPre = document.createElement('pre');
    incPre.className = `gconf-code${c.incomingText ? '' : ' is-empty'}`;
    incPre.textContent = previewLines(c.incomingText);
    incPane.append(incLabel, incPre);

    grid.append(minePane, incPane);
    card.append(header, grid);

    if (c.baseText) {
      const baseDetails = document.createElement('details');
      baseDetails.className = 'gconf-base';
      const sum = document.createElement('summary');
      sum.textContent = 'Original (common base)';
      const pre = document.createElement('pre');
      pre.className = 'gconf-code';
      pre.textContent = previewLines(c.baseText);
      baseDetails.append(sum, pre);
      card.append(baseDetails);
    }

    const wrap = document.createElement('div');
    wrap.className = 'gconf-wrap';
    wrap.appendChild(card);
    return wrap;
  }

  ignoreEvent() {
    return true;
  }
}

function buildConflictDecorations(state, conflicts) {
  if (!conflicts || conflicts.length === 0) return Decoration.none;
  const decos = [];
  const docLen = state.doc.length;
  const total = conflicts.length;

  conflicts.forEach((c, index) => {
    const from = Math.max(0, Math.min(c.from, docLen));
    let to = Math.max(from, Math.min(c.to, docLen));
    // Never let a block replace decoration eat the trailing newline before the next line.
    if (to > from && state.doc.sliceString(to - 1, to) === '\n') {
      to -= 1;
    }
    decos.push(
      Decoration.replace({
        widget: new ConflictWidget(c, index, total),
        block: true,
      }).range(from, to)
    );
  });

  return Decoration.set(decos, true);
}

export const conflictStateField = StateField.define({
  create() {
    return [];
  },
  update(conflicts, tr) {
    let next = conflicts;

    if (tr.docChanged && next.length > 0) {
      next = next
        .map((c) => ({
          ...c,
          from: tr.changes.mapPos(c.from, 1),
          to: tr.changes.mapPos(c.to, -1),
        }))
        .filter((c) => c.to >= c.from);
    }

    for (const effect of tr.effects) {
      if (effect.is(setConflictsEffect)) {
        next = effect.value || [];
      } else if (effect.is(removeConflictEffect)) {
        next = next.filter((c) => c.id !== effect.value);
      }
    }

    return next;
  },
});

// Separate StateField that computes the DecorationSet with full access to `state.doc`.
export const conflictDecorationsField = StateField.define({
  create(state) {
    return buildConflictDecorations(state, state.field(conflictStateField, false) || []);
  },
  update(value, tr) {
    const prev = tr.startState.field(conflictStateField, false) || [];
    const next = tr.state.field(conflictStateField, false) || [];
    if (prev === next && !tr.docChanged) return value;
    return buildConflictDecorations(tr.state, next);
  },
  provide: (f) => EditorView.decorations.from(f),
});

// Flash highlight for freshly auto-merged incoming lines.
export const mergedFlashField = StateField.define({
  create() {
    return Decoration.none;
  },
  update(decos, tr) {
    let next = tr.docChanged ? decos.map(tr.changes) : decos;
    for (const effect of tr.effects) {
      if (effect.is(setMergedFlashEffect)) {
        const ranges = effect.value || [];
        if (ranges.length === 0) {
          next = Decoration.none;
        } else {
          const lineDecos = [];
          const seenLines = new Set();
          for (const r of ranges) {
            const from = Math.max(0, Math.min(r.from, tr.state.doc.length));
            const to = Math.max(from, Math.min(r.to, tr.state.doc.length));
            const startLine = tr.state.doc.lineAt(from).number;
            const endPos = to > from && tr.state.doc.sliceString(to - 1, to) === '\n' ? to - 1 : to;
            const endLine = tr.state.doc.lineAt(Math.max(from, endPos)).number;
            for (let ln = startLine; ln <= endLine; ln += 1) {
              if (seenLines.has(ln)) continue;
              seenLines.add(ln);
              const line = tr.state.doc.line(ln);
              lineDecos.push(Decoration.line({ class: 'cm-live-merged' }).range(line.from));
            }
          }
          next = Decoration.set(lineDecos, true);
        }
      }
    }
    return next;
  },
  provide: (f) => EditorView.decorations.from(f),
});

// Ensure CM6 undo/redo restores conflict records in lockstep with sentinel text.
const conflictUndoExtension = invertedEffects.of((tr) => {
  const prev = tr.startState.field(conflictStateField, false) || [];
  const next = tr.state.field(conflictStateField, false) || [];
  if (prev === next) return [];
  return [setConflictsEffect.of(prev)];
});

export const conflictExtensions = [
  conflictStateField,
  conflictUndoExtension,
  conflictDecorationsField,
  mergedFlashField,
];
