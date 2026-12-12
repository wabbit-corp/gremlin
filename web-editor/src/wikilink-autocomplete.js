import { Prec } from '@codemirror/state';
import { EditorView, ViewPlugin, keymap } from '@codemirror/view';

function formatWikilinkInsert(item) {
  if (!item) return '';
  if (item.kind === 'issue') {
    const shortId = item.short_id || String(item.id || '').slice(0, 8);
    return `[${item.title} (${shortId})](/issue/${item.id})`;
  }
  if (item.kind === 'doc') {
    const target = item.subtitle || `/doc/${item.id}`;
    return `[${item.title}](${target})`;
  }
  if (item.kind === 'file') {
    const target = item.id || item.subtitle || item.title;
    return `[${item.title}](${target})`;
  }
  if (item.kind === 'commit') {
    return `[${item.short_id || item.id}](/commit/${item.id})`;
  }
  return item.title || '';
}

/**
 * Obsidian-style `[[` reference autocomplete backed by Gremlin's `/api/search`.
 * Typing `[[query` opens a caret-anchored fuzzy popup across issues, docs, and
 * repository Markdown files.
 */
export function createWikilinkExtension({ cfg }) {
  if (!cfg.searchUrl) return [];

  const state = {
    open: false,
    triggerFrom: 0,
    query: '',
    items: [],
    errorMsg: null,
    activeIndex: 0,
    fetchTimer: null,
    fetchCtrl: null,
    popupEl: null,
    view: null,
  };

  const ensurePopup = () => {
    if (state.popupEl) return state.popupEl;
    const el = document.createElement('div');
    el.className = 'gwiki-popup';
    el.dataset.gremlinPortal = 'true';
    el.dataset.gremlinOverlay = 'true';
    el.setAttribute('role', 'listbox');
    el.setAttribute('aria-label', 'Link reference suggestions');
    el.hidden = true;
    document.body.appendChild(el);
    state.popupEl = el;
    return el;
  };

  const close = () => {
    if (state.fetchTimer) {
      clearTimeout(state.fetchTimer);
      state.fetchTimer = null;
    }
    if (state.fetchCtrl) {
      state.fetchCtrl.abort();
      state.fetchCtrl = null;
    }
    state.open = false;
    state.items = [];
    state.errorMsg = null;
    state.activeIndex = 0;
    if (state.popupEl) {
      state.popupEl.hidden = true;
      state.popupEl.innerHTML = '';
    }
  };

  const acceptItem = (view, item) => {
    if (!view || !item) return false;
    const sel = view.state.selection.main;
    let to = sel.head;
    // Consume trailing `]]` if auto-paired after caret.
    if (view.state.doc.sliceString(to, to + 2) === ']]') {
      to += 2;
    }
    const insert = formatWikilinkInsert(item);
    view.dispatch({
      changes: { from: state.triggerFrom, to, insert },
      selection: { anchor: state.triggerFrom + insert.length },
    });
    close();
    view.focus();
    return true;
  };

  const positionPopup = (view) => {
    const popup = ensurePopup();
    view.requestMeasure({
      key: 'gwiki-position',
      read() {
        if (!state.open || !view.dom.isConnected) return null;
        return view.coordsAtPos(Math.min(state.triggerFrom, view.state.doc.length));
      },
      write(coords) {
        if (!state.open || !coords) return;
        popup.hidden = false;
        const margin = 12;
        const width = Math.min(380, window.innerWidth - margin * 2);
        let left = coords.left;
        if (left + width > window.innerWidth - margin) {
          left = Math.max(margin, window.innerWidth - width - margin);
        }
        let top = coords.bottom + 6;
        const estHeight = Math.min(280, Math.max(88, state.items.length * 46 + 34));
        if (top + estHeight > window.innerHeight - margin && coords.top - estHeight - 6 > margin) {
          top = coords.top - estHeight - 6;
        }
        popup.style.left = `${Math.round(left)}px`;
        popup.style.top = `${Math.round(top)}px`;
        popup.style.width = `${Math.round(width)}px`;
      },
    });
  };

  const renderPopup = (view, loading = false) => {
    const popup = ensurePopup();
    popup.innerHTML = '';

    const header = document.createElement('div');
    header.className = 'gwiki-head';
    header.textContent = state.query
      ? `Link reference matching “${state.query}”`
      : 'Link an issue, document, or file…';
    popup.appendChild(header);

    if (state.errorMsg) {
      const errEl = document.createElement('div');
      errEl.className = 'gwiki-empty';
      errEl.textContent = state.errorMsg;
      popup.appendChild(errEl);
      positionPopup(view);
      return;
    }

    if (loading && state.items.length === 0) {
      const empty = document.createElement('div');
      empty.className = 'gwiki-empty';
      empty.textContent = 'Searching workspace…';
      popup.appendChild(empty);
      positionPopup(view);
      return;
    }

    if (state.items.length === 0) {
      const empty = document.createElement('div');
      empty.className = 'gwiki-empty';
      empty.textContent = 'No matching issues, docs, or Markdown files.';
      popup.appendChild(empty);
      positionPopup(view);
      return;
    }

    const list = document.createElement('ul');
    list.className = 'gwiki-list';

    state.items.forEach((item, idx) => {
      const li = document.createElement('li');
      li.className = `gwiki-item${idx === state.activeIndex ? ' is-active' : ''}`;
      li.setAttribute('role', 'option');
      li.setAttribute('aria-selected', String(idx === state.activeIndex));

      const kind = document.createElement('span');
      kind.className = `gwiki-kind kind-${item.kind || 'doc'}`;
      kind.textContent = item.kind || 'ref';

      const main = document.createElement('span');
      main.className = 'gwiki-main';
      const title = document.createElement('strong');
      title.textContent = item.title || item.id || '';
      const sub = document.createElement('small');
      sub.textContent = item.kind === 'issue' ? (item.short_id || item.subtitle || '') : (item.subtitle || '');
      main.append(title, sub);

      li.append(kind, main);
      li.addEventListener('mousedown', (e) => {
        e.preventDefault();
        e.stopPropagation();
        acceptItem(view, item);
      });
      li.addEventListener('mouseenter', () => {
        if (state.activeIndex !== idx) {
          state.activeIndex = idx;
          renderPopup(view, false);
        }
      });
      list.appendChild(li);
    });

    popup.appendChild(list);
    positionPopup(view);
  };

  const fetchSuggestions = async (view, query) => {
    if (state.fetchCtrl) state.fetchCtrl.abort();
    state.fetchCtrl = new AbortController();
    const sep = cfg.searchUrl.includes('?') ? '&' : '?';
    try {
      const res = await fetch(`${cfg.searchUrl}${sep}q=${encodeURIComponent(query)}`, {
        headers: { Accept: 'application/json' },
        credentials: 'same-origin',
        signal: state.fetchCtrl.signal,
      });
      if (!res.ok) {
        if (!state.open || state.query !== query) return;
        state.items = [];
        state.errorMsg = `Could not search workspace (HTTP ${res.status}).`;
        renderPopup(view, false);
        return;
      }
      const data = await res.json();
      if (!state.open || state.query !== query) return;
      state.errorMsg = null;
      const raw = Array.isArray(data.results) ? data.results : [];
      state.items = raw.filter((r) => ['issue', 'doc', 'file', 'commit'].includes(r.kind)).slice(0, 10);
      state.activeIndex = Math.min(state.activeIndex, Math.max(0, state.items.length - 1));
      renderPopup(view, false);
    } catch (err) {
      if (err?.name === 'AbortError' || !state.open || state.query !== query) return;
      state.items = [];
      state.errorMsg = 'Workspace search is currently unavailable.';
      renderPopup(view, false);
    }
  };

  const checkTrigger = (view) => {
    const sel = view.state.selection.main;
    if (!sel.empty || !view.hasFocus) {
      if (state.open) close();
      return;
    }
    const line = view.state.doc.lineAt(sel.head);
    const before = line.text.slice(0, sel.head - line.from);
    const m = before.match(/\[\[([^\[\]`\n]{0,80})$/);
    if (!m || ((before.slice(0, m.index).match(/`/g) || []).length % 2 === 1)) {
      if (state.open) close();
      return;
    }

    const triggerFrom = line.from + m.index;
    const query = m[1];
    const queryChanged = !state.open || query !== state.query || triggerFrom !== state.triggerFrom;
    state.open = true;
    state.triggerFrom = triggerFrom;
    state.query = query;
    state.view = view;

    if (queryChanged) {
      state.errorMsg = null;
      renderPopup(view, true);
      if (state.fetchTimer) clearTimeout(state.fetchTimer);
      state.fetchTimer = setTimeout(() => {
        state.fetchTimer = null;
        void fetchSuggestions(view, query);
      }, query ? 90 : 0);
    } else {
      positionPopup(view);
    }
  };

  const wikiKeymap = Prec.highest(
    keymap.of([
      {
        key: 'ArrowDown',
        run: (view) => {
          if (!state.open || state.items.length === 0) return false;
          state.activeIndex = (state.activeIndex + 1) % state.items.length;
          renderPopup(view, false);
          return true;
        },
      },
      {
        key: 'ArrowUp',
        run: (view) => {
          if (!state.open || state.items.length === 0) return false;
          state.activeIndex = (state.activeIndex - 1 + state.items.length) % state.items.length;
          renderPopup(view, false);
          return true;
        },
      },
      {
        key: 'Enter',
        run: (view) => {
          if (!state.open || state.items.length === 0) return false;
          return acceptItem(view, state.items[state.activeIndex]);
        },
      },
      {
        key: 'Tab',
        run: (view) => {
          if (!state.open || state.items.length === 0) return false;
          return acceptItem(view, state.items[state.activeIndex]);
        },
      },
      {
        key: 'Escape',
        run: () => {
          if (!state.open) return false;
          close();
          return true;
        },
      },
    ])
  );

  const plugin = ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.view = view;
        this.onDocClick = (e) => {
          if (state.open && state.popupEl && !state.popupEl.contains(e.target) && !view.dom.contains(e.target)) {
            close();
          }
        };
        document.addEventListener('mousedown', this.onDocClick);
      }

      update(update) {
        if (update.docChanged || update.selectionSet || update.focusChanged) {
          checkTrigger(update.view);
        } else if (state.open && update.geometryChanged) {
          positionPopup(update.view);
        }
      }

      destroy() {
        document.removeEventListener('mousedown', this.onDocClick);
        close();
        if (state.popupEl) {
          state.popupEl.remove();
          state.popupEl = null;
        }
      }
    }
  );

  return [wikiKeymap, plugin];
}
