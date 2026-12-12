import { ViewPlugin } from '@codemirror/view';
import { isSafeUrl } from './markdown-structure.js';

function draftIssueKey(cfg) {
  return `gremlin:draft-issue:v2:${JSON.stringify([cfg.repoId || 'default'])}`;
}

function legacyDraftIssueKey(cfg) {
  return `gremlin:draft-issue:v1:${cfg.repoId || 'default'}`;
}

function loadIssueDraft(cfg) {
  try {
    const raw =
      window.localStorage.getItem(draftIssueKey(cfg)) ||
      window.localStorage.getItem(legacyDraftIssueKey(cfg));
    if (!raw) return null;
    const parsed = JSON.parse(raw);
    return parsed && typeof parsed.title === 'string' ? parsed : null;
  } catch {
    return null;
  }
}

function saveIssueDraft(cfg, draft) {
  try {
    window.localStorage.setItem(draftIssueKey(cfg), JSON.stringify(draft));
    window.localStorage.removeItem(legacyDraftIssueKey(cfg));
    return true;
  } catch {
    return false;
  }
}

function clearIssueDraft(cfg) {
  try {
    window.localStorage.removeItem(draftIssueKey(cfg));
    window.localStorage.removeItem(legacyDraftIssueKey(cfg));
  } catch {
    // ignore
  }
}

function suggestTitleFromSelection(selected) {
  const firstLine = selected
    .replace(/^[\s>#*-]+/, '')
    .split(/\r?\n/)[0]
    .replace(/[`*_~]/g, '')
    .trim();
  if (!firstLine) return '';
  if (firstLine.length <= 96) return firstLine;
  return `${firstLine.slice(0, 93).trimEnd()}…`;
}

/**
 * Floating Notion-style Selection Formatting Bubble + Draft Issue Drawer.
 *
 * Clicking `→ Issue` creates a local `localStorage` issue draft and opens a
 * draft drawer — NEVER mutating Gremlin until the user explicitly clicks
 * `Save issue & insert link`.
 */
export function createSelectionBubbleController({
  cfg,
  toggleWrap,
  onToast,
  onDraftBadgeChange,
  onReviewSelection,
}) {
  let activeView = null;
  let pointerDown = false;
  let linkMode = false;
  let bubbleEl = null;
  let drawerEl = null;
  let pendingInsertPos = null;

  const notifyBadge = () => {
    if (onDraftBadgeChange) {
      onDraftBadgeChange(Boolean(loadIssueDraft(cfg)));
    }
  };

  const hideBubble = () => {
    linkMode = false;
    if (bubbleEl) bubbleEl.hidden = true;
  };

  const ensureBubble = () => {
    if (bubbleEl) return bubbleEl;
    const el = document.createElement('div');
    el.className = 'gsel-bubble';
    el.dataset.gremlinPortal = 'true';
    el.setAttribute('role', 'toolbar');
    el.setAttribute('aria-label', 'Selection formatting');
    el.hidden = true;
    document.body.appendChild(el);
    bubbleEl = el;
    return el;
  };

  const openDraftDrawer = (seedSelection = null, insertPos = null) => {
    hideBubble();
    if (!cfg.createIssueUrl) return;
    pendingInsertPos = insertPos;

    let draft = loadIssueDraft(cfg);
    if (seedSelection !== null) {
      const sourceNote = cfg.sourceLabel ? `\n\n> Quoted from \`${cfg.sourceLabel}\`` : '';
      draft = {
        title: suggestTitleFromSelection(seedSelection),
        status: 'backlog',
        tags: '',
        body: `${seedSelection.trim()}${sourceNote}`,
        updatedAt: new Date().toISOString(),
      };
      saveIssueDraft(cfg, draft);
      notifyBadge();
    } else if (!draft) {
      draft = { title: '', status: 'backlog', tags: '', body: '', updatedAt: new Date().toISOString() };
    }

    if (drawerEl) drawerEl.remove();

    const backdrop = document.createElement('div');
    backdrop.className = 'gdraft-modal';
    backdrop.dataset.gremlinPortal = 'true';
    backdrop.dataset.gremlinOverlay = 'true';
    backdrop.setAttribute('role', 'dialog');
    backdrop.setAttribute('aria-modal', 'true');
    backdrop.setAttribute('aria-label', 'Draft new issue');

    const card = document.createElement('div');
    card.className = 'gdraft-card';

    const header = document.createElement('header');
    header.className = 'gdraft-head';
    const headLeft = document.createElement('div');
    headLeft.className = 'gdraft-head-left';
    const h2 = document.createElement('h2');
    h2.textContent = 'New issue';
    const badge = document.createElement('span');
    badge.className = 'gdraft-pill';
    badge.textContent = 'Draft · Not saved yet';
    headLeft.append(h2, badge);

    const closeBtn = document.createElement('button');
    closeBtn.type = 'button';
    closeBtn.className = 'gdraft-close';
    closeBtn.textContent = '×';
    closeBtn.title = 'Close and keep draft locally';
    closeBtn.setAttribute('aria-label', 'Close draft drawer');
    header.append(headLeft, closeBtn);

    const form = document.createElement('form');
    form.className = 'gdraft-form';

    const mkField = (labelText, control) => {
      const wrap = document.createElement('label');
      wrap.className = 'gdraft-field';
      const lbl = document.createElement('span');
      lbl.textContent = labelText;
      wrap.append(lbl, control);
      return wrap;
    };

    const titleInput = document.createElement('input');
    titleInput.type = 'text';
    titleInput.required = true;
    titleInput.maxLength = 300;
    titleInput.placeholder = 'Short, specific issue title…';
    titleInput.value = draft.title || '';

    const row = document.createElement('div');
    row.className = 'gdraft-row';

    const statusSelect = document.createElement('select');
    for (const [val, text] of [
      ['backlog', 'Backlog (draft)'],
      ['ready', 'Ready'],
      ['blocked', 'Blocked'],
      ['in_progress', 'In progress'],
    ]) {
      const opt = document.createElement('option');
      opt.value = val;
      opt.textContent = text;
      if ((draft.status || 'backlog') === val) opt.selected = true;
      statusSelect.appendChild(opt);
    }

    const tagsInput = document.createElement('input');
    tagsInput.type = 'text';
    tagsInput.placeholder = 'e.g. ui, follow-up';
    tagsInput.value = draft.tags || '';

    row.append(mkField('Initial status', statusSelect), mkField('Tags', tagsInput));

    const bodyArea = document.createElement('textarea');
    bodyArea.rows = 6;
    bodyArea.placeholder = 'Issue description (Markdown)…';
    bodyArea.value = draft.body || '';

    const errBox = document.createElement('p');
    errBox.className = 'gdraft-error';
    errBox.hidden = true;

    const persistDraft = () => {
      const ok = saveIssueDraft(cfg, {
        title: titleInput.value,
        status: statusSelect.value,
        tags: tagsInput.value,
        body: bodyArea.value,
        updatedAt: new Date().toISOString(),
      });
      notifyBadge();
      return ok;
    };
    titleInput.addEventListener('input', persistDraft);
    statusSelect.addEventListener('change', persistDraft);
    tagsInput.addEventListener('input', persistDraft);
    bodyArea.addEventListener('input', persistDraft);

    const footer = document.createElement('div');
    footer.className = 'gdraft-actions';

    const saveIssueBtn = document.createElement('button');
    saveIssueBtn.type = 'submit';
    saveIssueBtn.className = 'ged-btn ged-btn-save';
    saveIssueBtn.textContent = 'Save issue & insert link';

    const keepDraftBtn = document.createElement('button');
    keepDraftBtn.type = 'button';
    keepDraftBtn.className = 'ged-btn ged-btn-ghost';
    keepDraftBtn.textContent = 'Keep draft';

    const discardDraftBtn = document.createElement('button');
    discardDraftBtn.type = 'button';
    discardDraftBtn.className = 'ged-btn ged-btn-ghost gdraft-discard';
    discardDraftBtn.textContent = 'Discard draft';

    footer.append(saveIssueBtn, keepDraftBtn, discardDraftBtn);
    form.append(mkField('Title', titleInput), row, mkField('Description (Markdown)', bodyArea), errBox, footer);
    card.append(header, form);
    backdrop.appendChild(card);
    document.body.appendChild(backdrop);
    drawerEl = backdrop;

    const closeModal = () => {
      backdrop.remove();
      drawerEl = null;
      notifyBadge();
      if (activeView) activeView.focus();
    };

    closeBtn.addEventListener('click', closeModal);
    keepDraftBtn.addEventListener('click', () => {
      const saved = persistDraft();
      if (onToast) {
        onToast(
          saved
            ? 'Issue kept in local draft — not written to Gremlin yet.'
            : 'Browser storage is full — draft could not be cached locally.',
          { tone: saved ? 'info' : 'warn' }
        );
      }
      closeModal();
    });
    discardDraftBtn.addEventListener('click', () => {
      clearIssueDraft(cfg);
      if (onToast) onToast('Discarded issue draft.', { tone: 'info' });
      closeModal();
    });
    backdrop.addEventListener('mousedown', (e) => {
      if (e.target === backdrop) closeModal();
    });
    backdrop.addEventListener('keydown', (e) => {
      if (e.key === 'Escape') {
        e.preventDefault();
        closeModal();
      }
    });

    form.addEventListener('submit', async (e) => {
      e.preventDefault();
      errBox.hidden = true;
      const title = titleInput.value.trim();
      if (!title) {
        errBox.textContent = 'Enter a title before saving the issue.';
        errBox.hidden = false;
        return;
      }
      saveIssueBtn.disabled = true;
      saveIssueBtn.textContent = 'Saving issue…';
      try {
        const res = await fetch(cfg.createIssueUrl, {
          method: 'POST',
          headers: { 'Content-Type': 'application/json', Accept: 'application/json' },
          credentials: 'same-origin',
          body: JSON.stringify({
            csrf: cfg.csrf,
            title,
            body: bodyArea.value,
            status: statusSelect.value,
            tags: tagsInput.value,
          }),
        });
        const data = await res.json().catch(() => ({}));
        if (!res.ok || !data.id) {
          errBox.textContent = data.error || `Could not save issue (HTTP ${res.status}).`;
          errBox.hidden = false;
          saveIssueBtn.disabled = false;
          saveIssueBtn.textContent = 'Save issue & insert link';
          return;
        }
        clearIssueDraft(cfg);
        notifyBadge();
        if (activeView) {
          const docLen = activeView.state.doc.length;
          const pos =
            pendingInsertPos !== null
              ? Math.max(0, Math.min(pendingInsertPos, docLen))
              : activeView.state.selection.main.to;
          const linkMd = ` [${data.title} (${data.short_id})](/issue/${data.id})`;
          activeView.dispatch({
            changes: { from: pos, to: pos, insert: linkMd },
            selection: { anchor: pos + linkMd.length },
          });
        }
        if (onToast) {
          onToast(`Saved issue ${data.short_id} and inserted link into your document draft.`, {
            tone: 'ok',
          });
        }
        closeModal();
      } catch (err) {
        errBox.textContent = err?.message || 'Network error while saving issue.';
        errBox.hidden = false;
        saveIssueBtn.disabled = false;
        saveIssueBtn.textContent = 'Save issue & insert link';
      }
    });

    titleInput.focus();
    titleInput.select();
  };

  const renderBubble = (view) => {
    const bubble = ensureBubble();
    bubble.innerHTML = '';

    if (linkMode) {
      const form = document.createElement('form');
      form.className = 'gsel-link-form';
      const input = document.createElement('input');
      input.type = 'text';
      input.className = 'gsel-link-input';
      input.placeholder = 'https://… or gremlin:/…';
      const okBtn = document.createElement('button');
      okBtn.type = 'submit';
      okBtn.className = 'gsel-btn gsel-btn-accent';
      okBtn.textContent = 'Apply';
      const cancelBtn = document.createElement('button');
      cancelBtn.type = 'button';
      cancelBtn.className = 'gsel-btn';
      cancelBtn.textContent = '×';
      cancelBtn.addEventListener('click', () => {
        linkMode = false;
        renderBubble(view);
        view.focus();
      });
      form.addEventListener('submit', (e) => {
        e.preventDefault();
        const url = input.value.trim();
        if (url) {
          if (!isSafeUrl(url)) {
            onToast?.('Rejected unsafe link URL scheme. Use https://, http://, mailto:, gremlin:/, or a relative path.', {
              tone: 'warn',
            });
            return;
          }
          const { from, to } = view.state.selection.main;
          const selected = view.state.doc.sliceString(from, to);
          const insert = `[${selected}](${url})`;
          view.dispatch({
            changes: { from, to, insert },
            selection: { anchor: from + insert.length },
          });
        }
        hideBubble();
        view.focus();
      });
      form.append(input, okBtn, cancelBtn);
      bubble.appendChild(form);
      requestAnimationFrame(() => input.focus());
      return;
    }

    const mk = (label, title, fn, cls = '') => {
      const btn = document.createElement('button');
      btn.type = 'button';
      btn.className = `gsel-btn${cls ? ` ${cls}` : ''}`;
      btn.textContent = label;
      btn.title = title;
      btn.addEventListener('mousedown', (e) => {
        e.preventDefault();
        e.stopPropagation();
      });
      btn.addEventListener('click', (e) => {
        e.preventDefault();
        e.stopPropagation();
        fn();
      });
      return btn;
    };

    bubble.append(
      mk('B', 'Bold (⌘B)', () => toggleWrap(view, '**', '**', 'bold'), 'is-bold'),
      mk('I', 'Italic (⌘I)', () => toggleWrap(view, '*', '*', 'italic'), 'is-italic'),
      mk('S', 'Strikethrough', () => toggleWrap(view, '~~', '~~', 'text'), 'is-strike'),
      mk('</>', 'Inline code', () => toggleWrap(view, '`', '`', 'code')),
      mk('∑', 'Inline math ($...$)', () => toggleWrap(view, '$', '$', 'x')),
      mk('Link', 'Wrap selection in link', () => {
        linkMode = true;
        renderBubble(view);
      })
    );

    const showReview = Boolean(cfg.reviewsEnabled && onReviewSelection);
    if (showReview || cfg.createIssueUrl) {
      const sep = document.createElement('span');
      sep.className = 'gsel-sep';
      bubble.appendChild(sep);
    }

    if (showReview) {
      bubble.appendChild(
        mk(
          'Review',
          'Add an anchored margin review comment on this passage',
          () => {
            const { from, to } = view.state.selection.main;
            hideBubble();
            onReviewSelection(view, from, to);
          },
          'gsel-btn-review'
        )
      );
    }

    if (cfg.createIssueUrl) {
      bubble.appendChild(
        mk(
          '→ Issue',
          'Draft a new Gremlin issue from this selection (kept as draft until saved)',
          () => {
            const { from, to } = view.state.selection.main;
            const selected = view.state.doc.sliceString(from, to);
            openDraftDrawer(selected, to);
          },
          'gsel-btn-accent'
        )
      );
    }
  };

  const positionBubble = (view) => {
    const sel = view.state.selection.main;
    if (sel.empty || pointerDown || !view.hasFocus) {
      if (!linkMode) hideBubble();
      return;
    }
    const text = view.state.doc.sliceString(sel.from, sel.to);
    if (!text.trim()) {
      hideBubble();
      return;
    }

    const from = sel.from;
    const to = sel.to;
    view.requestMeasure({
      key: 'gsel-bubble-position',
      read() {
        if (pointerDown || !view.dom.isConnected) return null;
        const curSel = view.state.selection.main;
        if (curSel.empty) return null;
        const startCoords = view.coordsAtPos(Math.min(from, view.state.doc.length));
        const endCoords = view.coordsAtPos(Math.min(to, view.state.doc.length));
        if (!startCoords || !endCoords) return null;
        return { startCoords, endCoords };
      },
      write(measured) {
        if (!measured) {
          if (!linkMode) hideBubble();
          return;
        }
        const { startCoords, endCoords } = measured;
        const bubble = ensureBubble();
        if (!linkMode) renderBubble(view);
        bubble.hidden = false;

        const rect = bubble.getBoundingClientRect();
        const midX = (startCoords.left + endCoords.right) / 2;
        const margin = 12;
        let left = midX - rect.width / 2;
        if (left < margin) left = margin;
        if (left + rect.width > window.innerWidth - margin) {
          left = Math.max(margin, window.innerWidth - rect.width - margin);
        }
        let top = Math.min(startCoords.top, endCoords.top) - rect.height - 10;
        if (top < 74) {
          top = Math.max(startCoords.bottom, endCoords.bottom) + 10;
        }
        bubble.style.left = `${Math.round(left)}px`;
        bubble.style.top = `${Math.round(top)}px`;
      },
    });
  };

  const plugin = ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.view = view;
        activeView = view;
        this.onPointerDown = (e) => {
          if (bubbleEl && bubbleEl.contains(e.target)) return;
          pointerDown = true;
          hideBubble();
        };
        this.onPointerUp = () => {
          if (!pointerDown) return;
          pointerDown = false;
          requestAnimationFrame(() => {
            if (activeView && activeView.dom.isConnected) {
              positionBubble(activeView);
            }
          });
        };
        this.onScroll = () => {
          if (bubbleEl && !bubbleEl.hidden && !linkMode) {
            positionBubble(view);
          }
        };
        view.dom.addEventListener('mousedown', this.onPointerDown);
        window.addEventListener('mouseup', this.onPointerUp);
        window.addEventListener('scroll', this.onScroll, { passive: true });
        notifyBadge();
      }

      update(update) {
        activeView = update.view;
        if (update.selectionSet || update.docChanged || update.focusChanged) {
          if (!pointerDown && !linkMode) {
            positionBubble(update.view);
          }
        }
      }

      destroy() {
        this.view?.dom?.removeEventListener('mousedown', this.onPointerDown);
        window.removeEventListener('mouseup', this.onPointerUp);
        window.removeEventListener('scroll', this.onScroll);
        if (bubbleEl) {
          bubbleEl.remove();
          bubbleEl = null;
        }
        if (drawerEl) {
          drawerEl.remove();
          drawerEl = null;
        }
      }
    }
  );

  return {
    extension: plugin,
    openExistingDraft: () => openDraftDrawer(null, null),
    openDraftWithSeed: (seed) => openDraftDrawer(seed, null),
    hasDraft: () => Boolean(loadIssueDraft(cfg)),
  };
}
