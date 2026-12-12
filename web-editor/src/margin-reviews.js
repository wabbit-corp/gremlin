import { StateEffect, StateField } from '@codemirror/state';
import { Decoration, EditorView } from '@codemirror/view';

export const setMarginReviewsEffect = StateEffect.define();
export const setActiveMarginReviewEffect = StateEffect.define();

/**
 * Resilient W3C-style quote anchoring (`prefix` + `quote` + `suffix`).
 * Returns `{ from, to, outdated: false }` or `{ from: null, to: null, outdated: true }`.
 */
export function anchorReviewInDoc(docText, review) {
  const quote = String(review?.quote || '');
  if (!quote || !docText) return { from: null, to: null, outdated: true };

  const prefix = String(review?.prefix || '');
  const suffix = String(review?.suffix || '');

  // Pass 1: exact prefix + quote + suffix
  if (prefix || suffix) {
    const full = `${prefix}${quote}${suffix}`;
    const idx = docText.indexOf(full);
    if (idx >= 0) {
      const from = idx + prefix.length;
      return { from, to: from + quote.length, outdated: false };
    }
  }

  // Pass 2: prefix + quote or quote + suffix
  if (prefix) {
    const pq = `${prefix}${quote}`;
    const idx = docText.indexOf(pq);
    if (idx >= 0) {
      const from = idx + prefix.length;
      return { from, to: from + quote.length, outdated: false };
    }
  }
  if (suffix) {
    const qs = `${quote}${suffix}`;
    const idx = docText.indexOf(qs);
    if (idx >= 0) {
      return { from: idx, to: idx + quote.length, outdated: false };
    }
  }

  // Pass 3: exact quote match
  const exactIdx = docText.indexOf(quote);
  if (exactIdx >= 0) {
    return { from: exactIdx, to: exactIdx + quote.length, outdated: false };
  }

  // Pass 4: whitespace-normalized match (survives line re-wrapping)
  const normQuote = quote.replace(/\s+/g, ' ').trim();
  if (normQuote.length >= 4) {
    const tokens = normQuote.split(' ').map((s) => s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'));
    try {
      const re = new RegExp(tokens.join('\\s+'));
      const m = re.exec(docText);
      if (m) {
        return { from: m.index, to: m.index + m[0].length, outdated: false };
      }
    } catch {
      // ignore overly complex regex
    }
  }

  return { from: null, to: null, outdated: true };
}

function shortActor(actor, agentId) {
  if (agentId) return agentId;
  const s = String(actor || '');
  if (s.startsWith('SHA256:')) return s.slice(7, 15);
  return s.slice(0, 12) || 'reviewer';
}

function shortTime(iso) {
  if (!iso) return '';
  const d = new Date(iso);
  if (Number.isNaN(d.getTime())) return String(iso).slice(0, 16);
  return d.toLocaleDateString(undefined, { month: 'short', day: 'numeric' });
}

function truncateQuote(q, max = 96) {
  const s = String(q || '').replace(/\s+/g, ' ').trim();
  if (s.length <= max) return s;
  return `${s.slice(0, max - 1).trimEnd()}…`;
}

function appendQuery(baseUrl, extraParams) {
  const sep = baseUrl.includes('?') ? '&' : '?';
  return `${baseUrl}${sep}${new URLSearchParams(extraParams).toString()}`;
}

function reviewActionUrl(reviewsUrl, reviewId, action) {
  const qIdx = reviewsUrl.indexOf('?');
  const base = qIdx >= 0 ? reviewsUrl.slice(0, qIdx) : reviewsUrl;
  const qs = qIdx >= 0 ? reviewsUrl.slice(qIdx) : '';
  return `${base}/${encodeURIComponent(reviewId)}/${action}${qs}`;
}

export function createMarginReviewsController({ cfg, onToast, onEscalateToIssue, onReviewsChange }) {
  const enabled = Boolean(cfg.reviewsEnabled && cfg.reviewsUrl && cfg.reviewTargetKind && cfg.reviewTargetId);
  const initialReviews = enabled && Array.isArray(cfg.reviews) ? [...cfg.reviews] : [];
  let pendingReviews = initialReviews;
  let pendingActiveId = null;
  let filterMode = 'open'; // 'open' | 'resolved'
  let composerEl = null;
  let viewRef = null;

  // Pure StateField: stores `{ reviews, activeId, decorations }` exclusively inside
  // EditorState with zero outer-closure mutation inside `update()`.
  const reviewStateField = StateField.define({
    create(state) {
      return {
        reviews: initialReviews,
        activeId: null,
        decorations: buildReviewDecorations(state.doc.toString(), initialReviews, null, enabled),
      };
    },
    update(value, tr) {
      let nextReviews = value.reviews;
      let nextActiveId = value.activeId;
      let changed = tr.docChanged;
      for (const e of tr.effects) {
        if (e.is(setMarginReviewsEffect)) {
          nextReviews = Array.isArray(e.value) ? e.value : [];
          changed = true;
        }
        if (e.is(setActiveMarginReviewEffect)) {
          nextActiveId = e.value ?? null;
          changed = true;
        }
      }
      if (!changed) return value;
      return {
        reviews: nextReviews,
        activeId: nextActiveId,
        decorations: buildReviewDecorations(tr.state.doc.toString(), nextReviews, nextActiveId, enabled),
      };
    },
    provide: (f) => EditorView.decorations.from(f, (v) => v.decorations),
  });

  const getReviews = () => {
    if (viewRef) {
      const st = viewRef.state.field(reviewStateField, false);
      if (st) return st.reviews;
    }
    return pendingReviews;
  };

  const getActiveId = () => {
    if (viewRef) {
      const st = viewRef.state.field(reviewStateField, false);
      if (st) return st.activeId;
    }
    return pendingActiveId;
  };

  const clickHandler = EditorView.domEventHandlers({
    click(event) {
      if (!enabled) return false;
      const target = event.target instanceof Element ? event.target.closest('.cm-margin-review[data-review-id]') : null;
      if (!target) return false;
      const rid = target.getAttribute('data-review-id');
      if (!rid) return false;
      setActive(rid, { scrollCard: true });
      return false;
    },
  });

  const notifyChanged = () => {
    onReviewsChange?.();
  };

  const applyReviews = (nextList, focusId = undefined) => {
    const normalized = Array.isArray(nextList) ? nextList : [];
    const nextActive = focusId !== undefined ? focusId : getActiveId();
    pendingReviews = normalized;
    pendingActiveId = nextActive;
    if (viewRef && viewRef.dom.isConnected) {
      viewRef.dispatch({
        effects: [
          setMarginReviewsEffect.of(normalized),
          setActiveMarginReviewEffect.of(nextActive),
        ],
      });
    }
    notifyChanged();
  };

  const setActive = (rid, { scrollCard = false, scrollEditor = false } = {}) => {
    pendingActiveId = rid ?? null;
    if (viewRef && viewRef.dom.isConnected) {
      viewRef.dispatch({ effects: setActiveMarginReviewEffect.of(pendingActiveId) });
      if (scrollEditor && rid) {
        const rev = getReviews().find((r) => r.id === rid);
        if (rev) {
          const anchor = anchorReviewInDoc(viewRef.state.doc.toString(), rev);
          if (!anchor.outdated && anchor.from !== null) {
            const pos = Math.min(anchor.from, viewRef.state.doc.length);
            viewRef.dispatch({
              selection: { anchor: pos, head: Math.min(anchor.to, viewRef.state.doc.length) },
              effects: EditorView.scrollIntoView(pos, { y: 'center' }),
            });
            viewRef.focus();
          }
        }
      }
    }
    notifyChanged();
    if (scrollCard && rid) {
      requestAnimationFrame(() => {
        const card = document.querySelector(`.gmrev-card[data-review-id="${CSS.escape(rid)}"]`);
        if (card) card.scrollIntoView({ behavior: 'smooth', block: 'nearest' });
      });
    }
  };

  const syncFromServer = async () => {
    if (!enabled) return;
    try {
      const url = appendQuery(cfg.reviewsUrl, {
        target_kind: cfg.reviewTargetKind,
        target_id: cfg.reviewTargetId,
      });
      const res = await fetch(url, {
        headers: { Accept: 'application/json', 'Cache-Control': 'no-store' },
        cache: 'no-store',
        credentials: 'same-origin',
      });
      if (!res.ok) return;
      const data = await res.json();
      if (Array.isArray(data.reviews)) {
        applyReviews(data.reviews);
      }
    } catch {
      // Ignore transient SSE refresh errors.
    }
  };

  const openComposer = (view, selFrom, selTo) => {
    if (!enabled) return;
    viewRef = view;
    const docText = view.state.doc.toString();
    const rawSlice = docText.slice(selFrom, selTo);
    const leadWs = rawSlice.length - rawSlice.trimStart().length;
    const trailWs = rawSlice.length - rawSlice.trimEnd().length;
    const qFrom = selFrom + leadWs;
    const qTo = Math.max(qFrom, selTo - trailWs);
    const quote = docText.slice(qFrom, qTo);
    if (!quote) return;
    const prefix = docText.slice(Math.max(0, qFrom - 60), qFrom);
    const suffix = docText.slice(qTo, Math.min(docText.length, qTo + 60));

    if (composerEl) composerEl.remove();

    const modal = document.createElement('div');
    modal.className = 'gmrev-modal';
    modal.dataset.gremlinPortal = 'true';
    modal.dataset.gremlinOverlay = 'true';
    modal.setAttribute('role', 'dialog');
    modal.setAttribute('aria-modal', 'true');
    modal.setAttribute('aria-label', 'Add margin review');

    const card = document.createElement('div');
    card.className = 'gmrev-composer';

    const head = document.createElement('header');
    head.className = 'gmrev-composer-head';
    const h3 = document.createElement('h3');
    h3.textContent = 'Add margin review';
    const closeBtn = document.createElement('button');
    closeBtn.type = 'button';
    closeBtn.className = 'ghist-close';
    closeBtn.textContent = '×';
    closeBtn.setAttribute('aria-label', 'Cancel margin review');
    head.append(h3, closeBtn);

    const quoteBox = document.createElement('blockquote');
    quoteBox.className = 'gmrev-composer-quote';
    quoteBox.textContent = truncateQuote(quote, 220);

    const form = document.createElement('form');
    form.className = 'gmrev-composer-form';

    const textarea = document.createElement('textarea');
    textarea.className = 'gmrev-textarea';
    textarea.rows = 4;
    textarea.placeholder = 'Leave specific feedback on this passage (agents can read & resolve via `gremlin review`)…';
    textarea.required = true;

    const actions = document.createElement('div');
    actions.className = 'gmrev-composer-actions';

    const cancelBtn = document.createElement('button');
    cancelBtn.type = 'button';
    cancelBtn.className = 'ged-btn ged-btn-ghost';
    cancelBtn.textContent = 'Cancel';

    const submitBtn = document.createElement('button');
    submitBtn.type = 'submit';
    submitBtn.className = 'ged-btn ged-btn-save';
    submitBtn.textContent = 'Post review';

    const close = () => {
      modal.remove();
      composerEl = null;
      view.focus();
    };

    closeBtn.addEventListener('click', close);
    cancelBtn.addEventListener('click', close);
    modal.addEventListener('mousedown', (e) => {
      if (e.target === modal) close();
    });

    textarea.addEventListener('keydown', (e) => {
      if (e.key === 'Escape') {
        e.preventDefault();
        close();
      } else if ((e.metaKey || e.ctrlKey) && e.key === 'Enter') {
        e.preventDefault();
        form.requestSubmit();
      }
    });

    form.addEventListener('submit', async (e) => {
      e.preventDefault();
      const body = textarea.value.trim();
      if (!body || submitBtn.disabled) return;
      submitBtn.disabled = true;
      submitBtn.textContent = 'Posting…';
      try {
        const res = await fetch(cfg.reviewsUrl, {
          method: 'POST',
          headers: { 'Content-Type': 'application/json', Accept: 'application/json' },
          credentials: 'same-origin',
          body: JSON.stringify({
            csrf: cfg.csrf,
            target_kind: cfg.reviewTargetKind,
            target_id: cfg.reviewTargetId,
            quote,
            prefix,
            suffix,
            body,
          }),
        });
        const data = await res.json().catch(() => ({}));
        if (!res.ok) {
          submitBtn.disabled = false;
          submitBtn.textContent = 'Post review';
          onToast?.(data.error || `Could not post margin review (HTTP ${res.status})`, { tone: 'error' });
          return;
        }
        filterMode = 'open';
        applyReviews(data.reviews || getReviews(), data.id || null);
        close();
        onToast?.('Added margin review.', { tone: 'ok' });
      } catch {
        submitBtn.disabled = false;
        submitBtn.textContent = 'Post review';
        onToast?.('Network error while posting margin review.', { tone: 'error' });
      }
    });

    actions.append(cancelBtn, submitBtn);
    form.append(textarea, actions);
    card.append(head, quoteBox, form);
    modal.appendChild(card);
    document.body.appendChild(modal);
    composerEl = modal;
    requestAnimationFrame(() => textarea.focus());
  };

  const renderPanel = (docText) => {
    if (!enabled) return null;
    const reviews = getReviews();
    const activeId = getActiveId();
    const openReviews = reviews.filter((r) => r.status === 'open');
    const resolvedReviews = reviews.filter((r) => r.status === 'resolved');
    const shown = filterMode === 'open' ? openReviews : resolvedReviews;

    const box = document.createElement('section');
    box.className = 'gmrev-box';
    box.setAttribute('aria-label', 'Margin reviews');

    const head = document.createElement('div');
    head.className = 'ggraph-head';
    const title = document.createElement('p');
    title.className = 'gout-title';
    title.textContent = 'Margin reviews';
    const count = document.createElement('span');
    count.className = 'ggraph-count';
    count.textContent = String(openReviews.length);
    head.append(title, count);

    const tabs = document.createElement('div');
    tabs.className = 'gmrev-tabs';
    const mkTab = (mode, label) => {
      const b = document.createElement('button');
      b.type = 'button';
      b.className = `gmrev-tab${filterMode === mode ? ' is-active' : ''}`;
      b.textContent = label;
      b.addEventListener('click', () => {
        filterMode = mode;
        notifyChanged();
      });
      return b;
    };
    tabs.append(
      mkTab('open', `Open (${openReviews.length})`),
      mkTab('resolved', `Resolved (${resolvedReviews.length})`)
    );

    box.append(head, tabs);

    if (shown.length === 0) {
      const empty = document.createElement('p');
      empty.className = 'gmrev-empty';
      empty.textContent =
        filterMode === 'open'
          ? 'Highlight any passage and click Review to start an anchored thread.'
          : 'No resolved margin reviews yet.';
      box.appendChild(empty);
      return box;
    }

    const list = document.createElement('div');
    list.className = 'gmrev-list';

    for (const r of shown) {
      const anchor = anchorReviewInDoc(docText, r);
      const card = document.createElement('article');
      card.className = `gmrev-card${activeId === r.id ? ' is-active' : ''}${r.status === 'resolved' ? ' is-resolved' : ''}`;
      card.dataset.reviewId = r.id;

      const qRow = document.createElement('div');
      qRow.className = 'gmrev-quote-row';
      const qBtn = document.createElement('button');
      qBtn.type = 'button';
      qBtn.className = 'gmrev-quote';
      qBtn.textContent = `“${truncateQuote(r.quote, 88)}”`;
      qBtn.title = anchor.outdated
        ? 'Quoted passage was edited or removed'
        : 'Jump to passage in document';
      qBtn.addEventListener('click', () => {
        setActive(r.id, { scrollEditor: !anchor.outdated });
      });
      qRow.appendChild(qBtn);

      if (anchor.outdated) {
        const badge = document.createElement('span');
        badge.className = 'gmrev-outdated';
        badge.textContent = 'Outdated';
        qRow.appendChild(badge);
      }

      const meta = document.createElement('div');
      meta.className = 'gmrev-meta';
      meta.textContent = `${shortActor(r.actor, r.agent_id)} · ${r.short_id || r.id.slice(0, 8)} · ${shortTime(r.created_at)}`;

      const body = document.createElement('p');
      body.className = 'gmrev-body';
      body.textContent = r.body;

      card.append(qRow, meta, body);

      if (Array.isArray(r.replies) && r.replies.length > 0) {
        const repliesEl = document.createElement('div');
        repliesEl.className = 'gmrev-replies';
        for (const rep of r.replies) {
          const item = document.createElement('div');
          item.className = 'gmrev-reply';
          const rm = document.createElement('div');
          rm.className = 'gmrev-meta';
          rm.textContent = `${shortActor(rep.actor, rep.agent_id)} · ${shortTime(rep.created_at)}`;
          const rb = document.createElement('p');
          rb.className = 'gmrev-body';
          rb.textContent = rep.body;
          item.append(rm, rb);
          repliesEl.appendChild(item);
        }
        card.appendChild(repliesEl);
      }

      if (r.status === 'resolved' && r.resolution_note) {
        const note = document.createElement('p');
        note.className = 'gmrev-res-note';
        note.textContent = `Resolved: ${r.resolution_note}`;
        card.appendChild(note);
      }

      // Reply input (revealed on click)
      const replyForm = document.createElement('form');
      replyForm.className = 'gmrev-reply-form';
      replyForm.hidden = true;
      const replyInput = document.createElement('input');
      replyInput.type = 'text';
      replyInput.className = 'gmrev-reply-input';
      replyInput.placeholder = 'Write a reply…';
      const replySend = document.createElement('button');
      replySend.type = 'submit';
      replySend.className = 'gmrev-action-btn gmrev-action-primary';
      replySend.textContent = 'Send';
      replyForm.append(replyInput, replySend);

      replyForm.addEventListener('submit', async (e) => {
        e.preventDefault();
        const text = replyInput.value.trim();
        if (!text || replySend.disabled) return;
        replySend.disabled = true;
        try {
          const res = await fetch(reviewActionUrl(cfg.reviewsUrl, r.id, 'reply'), {
            method: 'POST',
            headers: { 'Content-Type': 'application/json', Accept: 'application/json' },
            credentials: 'same-origin',
            body: JSON.stringify({ csrf: cfg.csrf, body: text }),
          });
          const data = await res.json().catch(() => ({}));
          if (!res.ok) {
            replySend.disabled = false;
            onToast?.(data.error || 'Reply failed.', { tone: 'error' });
            return;
          }
          applyReviews(data.reviews || getReviews(), r.id);
        } catch {
          replySend.disabled = false;
          onToast?.('Network error replying to review.', { tone: 'error' });
        }
      });

      const actions = document.createElement('div');
      actions.className = 'gmrev-actions';

      const replyBtn = document.createElement('button');
      replyBtn.type = 'button';
      replyBtn.className = 'gmrev-action-btn';
      replyBtn.textContent = 'Reply';
      replyBtn.addEventListener('click', () => {
        replyForm.hidden = !replyForm.hidden;
        if (!replyForm.hidden) replyInput.focus();
      });

      const stateBtn = document.createElement('button');
      stateBtn.type = 'button';
      stateBtn.className = `gmrev-action-btn${r.status === 'open' ? ' gmrev-action-resolve' : ''}`;
      stateBtn.textContent = r.status === 'open' ? 'Resolve' : 'Reopen';
      stateBtn.addEventListener('click', async () => {
        stateBtn.disabled = true;
        const action = r.status === 'open' ? 'resolve' : 'reopen';
        try {
          const res = await fetch(reviewActionUrl(cfg.reviewsUrl, r.id, action), {
            method: 'POST',
            headers: { 'Content-Type': 'application/json', Accept: 'application/json' },
            credentials: 'same-origin',
            body: JSON.stringify({ csrf: cfg.csrf }),
          });
          const data = await res.json().catch(() => ({}));
          if (!res.ok) {
            stateBtn.disabled = false;
            onToast?.(data.error || `Failed to ${action} review.`, { tone: 'error' });
            return;
          }
          applyReviews(data.reviews || getReviews(), null);
          onToast?.(action === 'resolve' ? 'Margin review resolved.' : 'Margin review reopened.', { tone: 'ok' });
        } catch {
          stateBtn.disabled = false;
          onToast?.('Network error updating review.', { tone: 'error' });
        }
      });

      actions.append(replyBtn, stateBtn);

      if (cfg.createIssueUrl && onEscalateToIssue) {
        const issueBtn = document.createElement('button');
        issueBtn.type = 'button';
        issueBtn.className = 'gmrev-action-btn';
        issueBtn.textContent = '→ Issue';
        issueBtn.title = 'Draft a Gremlin issue from this margin review';
        issueBtn.addEventListener('click', () => {
          const seed = `${r.body}\n\n> ${r.quote}`;
          onEscalateToIssue(seed);
        });
        actions.appendChild(issueBtn);
      }

      card.append(actions, replyForm);
      list.appendChild(card);
    }

    box.appendChild(list);
    return box;
  };

  return {
    enabled,
    extensions: enabled ? [reviewStateField, clickHandler] : [],
    attachView(v) {
      viewRef = v;
    },
    applyExternalReviews(nextList) {
      if (enabled && Array.isArray(nextList)) {
        applyReviews(nextList);
      }
    },
    openComposer,
    renderPanel,
    syncFromServer,
    openCount: () => getReviews().filter((r) => r.status === 'open').length,
    totalCount: () => getReviews().length,
    destroy() {
      if (composerEl) {
        composerEl.remove();
        composerEl = null;
      }
    },
  };
}

function buildReviewDecorations(docText, list, activeId, enabled) {
  if (!enabled || !Array.isArray(list) || list.length === 0) return Decoration.none;
  const decos = [];
  for (const r of list) {
    if (r.status !== 'open') continue;
    const anchor = anchorReviewInDoc(docText, r);
    if (anchor.outdated || anchor.from === null || anchor.to === null || anchor.to <= anchor.from) {
      continue;
    }
    const cls = `cm-margin-review${activeId === r.id ? ' is-active' : ''}`;
    decos.push(
      Decoration.mark({
        class: cls,
        attributes: {
          'data-review-id': r.id,
          title: `Margin review: ${truncateQuote(r.body, 80)}`,
        },
      }).range(anchor.from, Math.min(anchor.to, docText.length))
    );
  }
  return Decoration.set(decos, true);
}
