import { Prec } from '@codemirror/state';
import { EditorView, ViewPlugin, keymap } from '@codemirror/view';

function nextUnusedFootnoteId(docText) {
  let n = 1;
  while (new RegExp(`\\[\\^${n}\\]`).test(docText)) {
    n += 1;
  }
  return String(n);
}

export const SLASH_COMMANDS = [
  {
    id: 'callout-note',
    label: 'Note callout',
    desc: 'Blue informational callout box',
    icon: 'ℹ',
    keywords: ['callout', 'note', 'info', 'box', 'admonition'],
    apply(view, from, to) {
      const insert = '> [!NOTE] Note title\n> ';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 10, head: from + 20 },
      });
    },
  },
  {
    id: 'callout-tip',
    label: 'Collapsible tip',
    desc: 'Foldable green tip callout',
    icon: '✦',
    keywords: ['tip', 'hint', 'callout', 'collapsible', 'fold'],
    apply(view, from, to) {
      const insert = '> [!TIP]+ Tip title\n> ';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 10, head: from + 19 },
      });
    },
  },
  {
    id: 'callout-warning',
    label: 'Warning callout',
    desc: 'Amber caution or trade-off callout',
    icon: '⚠',
    keywords: ['warning', 'warn', 'alert', 'callout'],
    apply(view, from, to) {
      const insert = '> [!WARNING] Warning\n> ';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 13, head: from + 20 },
      });
    },
  },
  {
    id: 'callout-caution',
    label: 'Caution callout',
    desc: 'Red high-risk warning callout',
    icon: '⊘',
    keywords: ['caution', 'danger', 'error', 'callout'],
    apply(view, from, to) {
      const insert = '> [!CAUTION] Caution\n> ';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 13, head: from + 20 },
      });
    },
  },
  {
    id: 'table',
    label: 'Interactive table',
    desc: 'Editable GFM table with 3 columns',
    icon: '⊞',
    keywords: ['table', 'grid', 'matrix', 'columns'],
    apply(view, from, to) {
      const insert = '| Column 1 | Column 2 | Column 3 |\n| --- | --- | --- |\n|  |  |  |';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 2, head: from + 10 },
      });
    },
  },
  {
    id: 'mermaid',
    label: 'Mermaid diagram',
    desc: 'Flowchart / sequence / state SVG block',
    icon: '◇',
    keywords: ['mermaid', 'diagram', 'flowchart', 'chart', 'graph', 'sequence'],
    apply(view, from, to) {
      const insert = '```mermaid\nflowchart LR\n  A["Start"] --> B["End"]\n```';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 26, head: from + 31 },
      });
    },
  },
  {
    id: 'code',
    label: 'Code block',
    desc: 'Syntax-highlighted fence with optional title',
    icon: '</>',
    keywords: ['code', 'fence', 'snippet', 'haskell', 'ts', 'python', 'rust'],
    apply(view, from, to) {
      const insert = '```haskell title="Example.hs" {2}\n\n```';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 3, head: from + 10 },
      });
    },
  },
  {
    id: 'math',
    label: 'Display math',
    desc: 'Block KaTeX equation ($$ ... $$)',
    icon: '∑',
    keywords: ['math', 'katex', 'latex', 'equation', 'formula'],
    apply(view, from, to) {
      const insert = '$$\n\n$$';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 3 },
      });
    },
  },
  {
    id: 'todo',
    label: 'Task checklist',
    desc: 'Interactive checkbox item (- [ ])',
    icon: '☑',
    keywords: ['todo', 'task', 'checkbox', 'check', 'list'],
    apply(view, from, to) {
      const insert = '- [ ] ';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + insert.length },
      });
    },
  },
  {
    id: 'h2',
    label: 'Heading 2',
    desc: 'Major section heading',
    icon: 'H2',
    keywords: ['h2', 'heading', 'section', 'title'],
    apply(view, from, to) {
      const insert = '## ';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + insert.length },
      });
    },
  },
  {
    id: 'h3',
    label: 'Heading 3',
    desc: 'Subsection heading',
    icon: 'H3',
    keywords: ['h3', 'subheading', 'heading'],
    apply(view, from, to) {
      const insert = '### ';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + insert.length },
      });
    },
  },
  {
    id: 'footnote',
    label: 'Footnote',
    desc: 'Add superscript [^n] and bottom definition',
    icon: '¹',
    keywords: ['footnote', 'fn', 'citation', 'reference'],
    apply(view, from, to) {
      const docText = view.state.doc.toString();
      const id = nextUnusedFootnoteId(docText);
      const ref = `[^${id}]`;
      const suffix = docText.endsWith('\n') ? `\n[^${id}]: ` : `\n\n[^${id}]: `;
      const docEnd = view.state.doc.length;
      const changes = [
        { from, to, insert: ref },
        { from: docEnd, to: docEnd, insert: suffix },
      ];
      const delta = ref.length - (to - from);
      const defCursor = docEnd + delta + suffix.length;
      view.dispatch({
        changes,
        selection: { anchor: defCursor },
        effects: EditorView.scrollIntoView(defCursor, { y: 'center' }),
      });
    },
  },
  {
    id: 'divider',
    label: 'Divider',
    desc: 'Horizontal section rule (---)',
    icon: '—',
    keywords: ['divider', 'hr', 'rule', 'line', 'separator'],
    apply(view, from, to) {
      const insert = '---\n\n';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + insert.length },
      });
    },
  },
  {
    id: 'link',
    label: 'Link workspace item',
    desc: 'Open [[ autocomplete for issues, docs, files',
    icon: '[[',
    keywords: ['link', 'wikilink', 'issue', 'doc', 'file', 'ref'],
    apply(view, from, to) {
      const insert = '[[';
      view.dispatch({
        changes: { from, to, insert },
        selection: { anchor: from + 2 },
      });
    },
  },
];

export function filterSlashCommands(query) {
  const q = String(query || '').trim().toLowerCase();
  if (!q) return SLASH_COMMANDS;
  return SLASH_COMMANDS.filter((cmd) => {
    if (cmd.id.includes(q)) return true;
    if (cmd.label.toLowerCase().includes(q)) return true;
    if (cmd.desc.toLowerCase().includes(q)) return true;
    return cmd.keywords.some((k) => k.includes(q));
  });
}

function isInsideFenceOrFrontmatter(doc, lineNumber) {
  let inFm = doc.lines >= 1 && doc.line(1).text.trim() === '---';
  let fence = null;
  for (let ln = 1; ln <= lineNumber; ln += 1) {
    const text = doc.line(ln).text;
    if (inFm) {
      if (ln > 1 && (text.trim() === '---' || text.trim() === '...')) {
        inFm = false;
      }
      if (ln === lineNumber) return true;
      continue;
    }
    if (!fence) {
      const m = text.match(/^\s{0,3}(`{3,}|~{3,})/);
      if (m) {
        fence = { char: m[1][0], len: m[1].length };
        if (ln === lineNumber) return true;
      }
    } else {
      if (ln === lineNumber) return true;
      const closeRe = new RegExp(`^\\s{0,3}${fence.char}{${fence.len},}\\s*$`);
      if (closeRe.test(text)) fence = null;
    }
  }
  return false;
}

/**
 * Detects an active `/query` trigger at the caret (at line start or after
 * whitespace, outside code fences and YAML frontmatter).
 */
export function findSlashTrigger(state) {
  const sel = state.selection.main;
  if (!sel.empty) return null;
  const line = state.doc.lineAt(sel.head);
  if (isInsideFenceOrFrontmatter(state.doc, line.number)) return null;

  const before = line.text.slice(0, sel.head - line.from);
  const m = before.match(/(^|\s)\/([a-zA-Z0-9_-]*)$/);
  if (!m) return null;
  // Never trigger inside inline code spans (`...`)
  const prefixBeforeSlash = before.slice(0, before.length - m[2].length - 1);
  const tickCount = (prefixBeforeSlash.match(/`/g) || []).length;
  if (tickCount % 2 === 1) return null;

  const slashOffset = before.length - m[2].length - 1;
  return {
    from: line.from + slashOffset,
    to: sel.head,
    query: m[2],
  };
}

export function createSlashMenuExtension() {
  const state = {
    open: false,
    trigger: null,
    items: [],
    activeIndex: 0,
    dismissedAt: null,
    menuEl: null,
  };

  function closeMenu() {
    state.open = false;
    state.trigger = null;
    state.items = [];
    state.activeIndex = 0;
    if (state.menuEl) state.menuEl.hidden = true;
  }

  function ensureMenu() {
    if (state.menuEl && state.menuEl.isConnected) return state.menuEl;
    const el = document.createElement('div');
    el.className = 'gslash-menu';
    el.setAttribute('role', 'listbox');
    el.setAttribute('aria-label', 'Insert Markdown block');
    el.hidden = true;
    document.body.appendChild(el);
    state.menuEl = el;
    return el;
  }

  function accept(view, index = state.activeIndex) {
    const cmd = state.items[index];
    const trig = state.trigger;
    if (!cmd || !trig) return false;
    closeMenu();
    state.dismissedAt = null;
    cmd.apply(view, trig.from, trig.to);
    view.focus();
    return true;
  }

  function positionMenu(view, fromPos) {
    const menu = ensureMenu();
    view.requestMeasure({
      key: 'gslash-position',
      read() {
        try {
          return view.coordsAtPos(Math.min(fromPos, view.state.doc.length));
        } catch {
          return null;
        }
      },
      write(coords) {
        if (!state.open || !coords || !menu.isConnected) return;
        const margin = 12;
        const menuW = Math.min(310, window.innerWidth - margin * 2);
        const menuH = Math.min(340, menu.scrollHeight || 280);
        let left = coords.left;
        if (left + menuW > window.innerWidth - margin) {
          left = window.innerWidth - menuW - margin;
        }
        left = Math.max(margin, left);
        let top = coords.bottom + 6;
        if (top + menuH > window.innerHeight - margin && coords.top - menuH - 6 > margin) {
          top = coords.top - menuH - 6;
        }
        menu.style.left = `${Math.round(left)}px`;
        menu.style.top = `${Math.round(top)}px`;
      },
    });
  }

  function renderMenu(view) {
    const menu = ensureMenu();
    menu.innerHTML = '';

    const head = document.createElement('div');
    head.className = 'gslash-head';
    head.textContent = state.trigger?.query ? `Insert “/${state.trigger.query}”` : 'Insert block';
    menu.appendChild(head);

    if (state.items.length === 0) {
      const empty = document.createElement('div');
      empty.className = 'gslash-empty';
      empty.textContent = 'No matching blocks';
      menu.appendChild(empty);
      menu.hidden = false;
      return;
    }

    const list = document.createElement('div');
    list.className = 'gslash-list';
    state.items.forEach((cmd, idx) => {
      const btn = document.createElement('button');
      btn.type = 'button';
      btn.className = `gslash-item${idx === state.activeIndex ? ' is-active' : ''}`;
      btn.setAttribute('role', 'option');
      btn.setAttribute('aria-selected', String(idx === state.activeIndex));

      const icon = document.createElement('span');
      icon.className = 'gslash-icon';
      icon.textContent = cmd.icon;

      const copy = document.createElement('span');
      copy.className = 'gslash-copy';
      const label = document.createElement('span');
      label.className = 'gslash-label';
      label.textContent = cmd.label;
      const desc = document.createElement('span');
      desc.className = 'gslash-desc';
      desc.textContent = cmd.desc;
      copy.append(label, desc);

      btn.append(icon, copy);
      btn.addEventListener('mouseenter', () => {
        if (state.activeIndex !== idx) {
          state.activeIndex = idx;
          updateActiveClass(list);
        }
      });
      btn.addEventListener('mousedown', (e) => {
        e.preventDefault();
        e.stopPropagation();
        accept(view, idx);
      });
      list.appendChild(btn);
    });

    menu.appendChild(list);
    menu.hidden = false;
    const activeEl = list.children[state.activeIndex];
    if (activeEl) activeEl.scrollIntoView({ block: 'nearest' });
  }

  function updateActiveClass(list) {
    Array.from(list.children).forEach((el, idx) => {
      el.classList.toggle('is-active', idx === state.activeIndex);
      el.setAttribute('aria-selected', String(idx === state.activeIndex));
    });
  }

  const slashKeymap = Prec.highest(
    keymap.of([
      {
        key: 'ArrowDown',
        run(view) {
          if (!state.open || state.items.length === 0) return false;
          state.activeIndex = (state.activeIndex + 1) % state.items.length;
          renderMenu(view);
          return true;
        },
      },
      {
        key: 'ArrowUp',
        run(view) {
          if (!state.open || state.items.length === 0) return false;
          state.activeIndex = (state.activeIndex - 1 + state.items.length) % state.items.length;
          renderMenu(view);
          return true;
        },
      },
      {
        key: 'Enter',
        run(view) {
          if (!state.open || state.items.length === 0) return false;
          return accept(view);
        },
      },
      {
        key: 'Tab',
        run(view) {
          if (!state.open || state.items.length === 0) return false;
          return accept(view);
        },
      },
      {
        key: 'Escape',
        run() {
          if (!state.open) return false;
          state.dismissedAt = state.trigger ? state.trigger.from : null;
          closeMenu();
          return true;
        },
      },
    ])
  );

  const plugin = ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.view = view;
        this.onDocMouseDown = (e) => {
          if (state.open && state.menuEl && !state.menuEl.contains(e.target) && !view.dom.contains(e.target)) {
            closeMenu();
          }
        };
        document.addEventListener('mousedown', this.onDocMouseDown);
      }

      update(update) {
        if (!update.docChanged && !update.selectionSet && !update.focusChanged) return;
        if (!update.view.hasFocus) {
          closeMenu();
          return;
        }
        const trig = findSlashTrigger(update.state);
        if (!trig) {
          state.dismissedAt = null;
          closeMenu();
          return;
        }
        if (state.dismissedAt !== null && state.dismissedAt === trig.from) {
          return;
        }
        const items = filterSlashCommands(trig.query);
        state.open = true;
        state.trigger = trig;
        state.items = items;
        if (state.activeIndex >= items.length) state.activeIndex = 0;
        renderMenu(update.view);
        positionMenu(update.view, trig.from);
      }

      destroy() {
        document.removeEventListener('mousedown', this.onDocMouseDown);
        if (state.menuEl) {
          state.menuEl.remove();
          state.menuEl = null;
        }
      }
    }
  );

  return [slashKeymap, plugin];
}
