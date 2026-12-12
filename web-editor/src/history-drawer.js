import { splitLines, diffLines, computeTextChanges } from './merge3.js';

function formatTimestamp(iso) {
  if (!iso) return '';
  try {
    const d = new Date(iso);
    if (Number.isNaN(d.getTime())) return iso;
    return d.toLocaleString(undefined, {
      year: 'numeric',
      month: 'short',
      day: 'numeric',
      hour: '2-digit',
      minute: '2-digit',
    });
  } catch {
    return iso;
  }
}

function renderUnifiedDiff(oldText, newText) {
  const a = splitLines(oldText).map((l) => (l.endsWith('\n') ? l.slice(0, -1) : l));
  const b = splitLines(newText).map((l) => (l.endsWith('\n') ? l.slice(0, -1) : l));
  const hunks = diffLines(a, b);
  if (hunks.length === 0) {
    const p = document.createElement('p');
    p.className = 'ghist-empty';
    p.textContent = 'Identical to your current editor content.';
    return p;
  }

  const pre = document.createElement('pre');
  pre.className = 'ghist-diff';

  const contextRadius = 3;
  let pos = 0;

  for (let idx = 0; idx < hunks.length; idx += 1) {
    const h = hunks[idx];
    const ctxStart = Math.max(pos, h.aStart - contextRadius);
    if (ctxStart > pos) {
      const sep = document.createElement('div');
      sep.className = 'ghist-diff-sep';
      sep.textContent = `@@ line ${ctxStart + 1} @@`;
      pre.appendChild(sep);
    }
    for (let i = ctxStart; i < h.aStart; i += 1) {
      const row = document.createElement('div');
      row.className = 'ghist-diff-ctx';
      row.textContent = `  ${a[i]}`;
      pre.appendChild(row);
    }
    for (let i = h.aStart; i < h.aEnd; i += 1) {
      const row = document.createElement('div');
      row.className = 'ghist-diff-del';
      row.textContent = `- ${a[i]}`;
      pre.appendChild(row);
    }
    for (const line of h.lines) {
      const row = document.createElement('div');
      row.className = 'ghist-diff-add';
      row.textContent = `+ ${line}`;
      pre.appendChild(row);
    }
    const nextStart = idx + 1 < hunks.length ? hunks[idx + 1].aStart : a.length;
    const ctxEnd = Math.min(nextStart, h.aEnd + contextRadius);
    for (let i = h.aEnd; i < ctxEnd; i += 1) {
      const row = document.createElement('div');
      row.className = 'ghist-diff-ctx';
      row.textContent = `  ${a[i]}`;
      pre.appendChild(row);
    }
    pos = ctxEnd;
  }

  return pre;
}

/**
 * Revision History & Diff Drawer backed by Gremlin's signed event refs
 * (for docs and issues) or Git commit log (for repository Markdown files).
 */
export function openHistoryDrawer({ cfg, view, onToast }) {
  if (!cfg.historyUrl) return;

  const existing = document.querySelector('.ghist-modal');
  if (existing) existing.remove();

  const backdrop = document.createElement('div');
  backdrop.className = 'ghist-modal';
  backdrop.dataset.gremlinPortal = 'true';
  backdrop.dataset.gremlinOverlay = 'true';
  backdrop.setAttribute('role', 'dialog');
  backdrop.setAttribute('aria-modal', 'true');
  backdrop.setAttribute('aria-label', 'Revision history');

  const card = document.createElement('div');
  card.className = 'ghist-card';

  const header = document.createElement('header');
  header.className = 'ghist-head';
  const titleWrap = document.createElement('div');
  const h2 = document.createElement('h2');
  h2.textContent = 'Revision history';
  const sub = document.createElement('p');
  sub.className = 'ghist-sub';
  sub.textContent = cfg.sourceLabel || cfg.title || '';
  titleWrap.append(h2, sub);

  const closeBtn = document.createElement('button');
  closeBtn.type = 'button';
  closeBtn.className = 'gdraft-close';
  closeBtn.textContent = '×';
  closeBtn.setAttribute('aria-label', 'Close revision history');
  header.append(titleWrap, closeBtn);

  const body = document.createElement('div');
  body.className = 'ghist-body';

  const sidebar = document.createElement('div');
  sidebar.className = 'ghist-list-pane';
  const listLoading = document.createElement('p');
  listLoading.className = 'ghist-empty';
  listLoading.textContent = 'Loading revision history…';
  sidebar.appendChild(listLoading);

  const detail = document.createElement('div');
  detail.className = 'ghist-detail-pane';

  body.append(sidebar, detail);
  card.append(header, body);
  backdrop.appendChild(card);
  document.body.appendChild(backdrop);

  const blobCache = new Map();
  const fetchCtrl = new AbortController();
  let revisions = [];
  let selectedIdx = 0;
  let viewMode = 'diff'; // 'diff' | 'snapshot'

  const closeModal = () => {
    fetchCtrl.abort();
    backdrop.remove();
    view.focus();
  };
  closeBtn.addEventListener('click', closeModal);
  backdrop.addEventListener('mousedown', (e) => {
    if (e.target === backdrop) closeModal();
  });
  backdrop.addEventListener('keydown', (e) => {
    if (e.key === 'Escape') {
      e.preventDefault();
      closeModal();
    }
  });

  const loadRevisionContent = async (rev) => {
    if (typeof rev.content === 'string') return rev.content;
    if (blobCache.has(rev.revision)) return blobCache.get(rev.revision);
    if (!cfg.fileRevisionUrl) return '';
    const sep = cfg.fileRevisionUrl.includes('?') ? '&' : '?';
    const res = await fetch(`${cfg.fileRevisionUrl}${sep}sha=${encodeURIComponent(rev.revision)}`, {
      headers: { Accept: 'application/json' },
      credentials: 'same-origin',
      signal: fetchCtrl.signal,
    });
    if (!res.ok) throw new Error(`HTTP ${res.status}`);
    const data = await res.json();
    const content = typeof data.content === 'string' ? data.content : '';
    blobCache.set(rev.revision, content);
    return content;
  };

  const renderDetail = async () => {
    detail.innerHTML = '';
    const rev = revisions[selectedIdx];
    if (!rev) {
      const p = document.createElement('p');
      p.className = 'ghist-empty';
      p.textContent = 'No revisions recorded yet.';
      detail.appendChild(p);
      return;
    }

    const bar = document.createElement('div');
    bar.className = 'ghist-detail-bar';

    const tabs = document.createElement('div');
    tabs.className = 'ghist-tabs';
    const mkTab = (mode, label) => {
      const b = document.createElement('button');
      b.type = 'button';
      b.className = `ghist-tab${viewMode === mode ? ' is-active' : ''}`;
      b.textContent = label;
      b.addEventListener('click', () => {
        viewMode = mode;
        void renderDetail();
      });
      return b;
    };
    tabs.append(mkTab('diff', 'Diff vs current'), mkTab('snapshot', 'Full snapshot'));

    const restoreBtn = document.createElement('button');
    restoreBtn.type = 'button';
    restoreBtn.className = 'ged-btn ged-btn-save';
    restoreBtn.textContent = 'Restore to draft';
    restoreBtn.disabled = true;

    bar.append(tabs, restoreBtn);
    detail.appendChild(bar);

    const contentHost = document.createElement('div');
    contentHost.className = 'ghist-content-host';
    contentHost.innerHTML = '<p class="ghist-empty">Loading snapshot…</p>';
    detail.appendChild(contentHost);

    try {
      const snap = await loadRevisionContent(rev);
      if (!backdrop.isConnected || revisions[selectedIdx] !== rev) return;
      const currentDoc = view.state.doc.toString();
      restoreBtn.disabled = snap === currentDoc;
      restoreBtn.title =
        snap === currentDoc
          ? 'Editor already matches this revision'
          : 'Load this snapshot into your editor as an unsaved draft';

      restoreBtn.addEventListener('click', () => {
        const cur = view.state.doc.toString();
        const changes = computeTextChanges(cur, snap);
        if (changes.length > 0) {
          view.dispatch({ changes });
        }
        if (onToast) {
          onToast(
            `Restored revision ${rev.short_id || rev.revision.slice(0, 8)} into draft — review & press Save (⌘S).`,
            { tone: 'ok' }
          );
        }
        closeModal();
      });

      contentHost.innerHTML = '';
      if (viewMode === 'diff') {
        contentHost.appendChild(renderUnifiedDiff(snap, currentDoc));
      } else {
        const pre = document.createElement('pre');
        pre.className = 'ghist-snapshot';
        pre.textContent = snap;
        contentHost.appendChild(pre);
      }
    } catch (err) {
      if (err?.name === 'AbortError' || !backdrop.isConnected) return;
      contentHost.replaceChildren();
      const errEl = document.createElement('p');
      errEl.className = 'ghist-empty';
      errEl.textContent = `Could not load revision: ${err?.message || 'error'}`;
      contentHost.appendChild(errEl);
    }
  };

  const renderList = () => {
    sidebar.innerHTML = '';
    if (revisions.length === 0) {
      const p = document.createElement('p');
      p.className = 'ghist-empty';
      p.textContent =
        cfg.kind === 'file'
          ? 'No Git commits recorded for this file yet.'
          : 'No revisions found.';
      sidebar.appendChild(p);
      void renderDetail();
      return;
    }

    const ul = document.createElement('ul');
    ul.className = 'ghist-list';

    revisions.forEach((rev, idx) => {
      const li = document.createElement('li');
      const btn = document.createElement('button');
      btn.type = 'button';
      btn.className = `ghist-item${idx === selectedIdx ? ' is-active' : ''}`;

      const top = document.createElement('div');
      top.className = 'ghist-item-top';
      const code = document.createElement('code');
      code.textContent = rev.short_id || String(rev.revision || '').slice(0, 8);
      const op = document.createElement('span');
      op.className = 'ghist-op';
      op.textContent = idx === 0 ? `${rev.operation || 'rev'} · latest` : rev.operation || 'rev';
      top.append(code, op);

      const meta = document.createElement('div');
      meta.className = 'ghist-item-meta';
      const actor = document.createElement('strong');
      actor.textContent = rev.actor || 'unknown';
      const time = document.createElement('span');
      time.textContent = formatTimestamp(rev.timestamp);
      meta.append(actor, time);

      btn.append(top, meta);
      if (rev.summary) {
        const sum = document.createElement('div');
        sum.className = 'ghist-item-summary';
        sum.textContent = rev.summary;
        btn.appendChild(sum);
      }

      btn.addEventListener('click', () => {
        selectedIdx = idx;
        renderList();
        void renderDetail();
      });

      li.appendChild(btn);
      ul.appendChild(li);
    });

    sidebar.appendChild(ul);
  };

  fetch(cfg.historyUrl, {
    headers: { Accept: 'application/json', 'Cache-Control': 'no-store' },
    credentials: 'same-origin',
    signal: fetchCtrl.signal,
  })
    .then((res) => (res.ok ? res.json() : Promise.reject(new Error(`HTTP ${res.status}`))))
    .then((data) => {
      if (!backdrop.isConnected) return;
      revisions = Array.isArray(data.revisions) ? data.revisions : [];
      selectedIdx = 0;
      renderList();
      void renderDetail();
    })
    .catch((err) => {
      if (err?.name === 'AbortError' || !backdrop.isConnected) return;
      sidebar.replaceChildren();
      const errEl = document.createElement('p');
      errEl.className = 'ghist-empty';
      errEl.textContent = `Failed to load history: ${err?.message || 'error'}`;
      sidebar.appendChild(errEl);
    });
}
