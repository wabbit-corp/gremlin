import { Compartment, EditorState, Transaction } from '@codemirror/state';
import {
  EditorView,
  keymap,
  placeholder as cmPlaceholder,
  drawSelection,
  highlightActiveLine,
} from '@codemirror/view';
import {
  defaultKeymap,
  history,
  historyKeymap,
} from '@codemirror/commands';
import {
  syntaxHighlighting,
  bracketMatching,
} from '@codemirror/language';
import { markdown, markdownLanguage } from '@codemirror/lang-markdown';
import { GFM } from '@lezer/markdown';
import { searchKeymap, highlightSelectionMatches } from '@codemirror/search';
import katex from 'katex';

import { merge3, computeTextChanges, hasConflictSentinels } from './merge3.js';
import { fullInfoCodeParserExtension, editorHighlightStyle } from './code-highlight.js';
import { createLivePreviewExtension, themeChangeEffect } from './live-preview.js';
import { flushActiveTableEdits } from './table-widget.js';
import {
  conflictExtensions,
  conflictStateField,
  setConflictsEffect,
  setMergedFlashEffect,
  resolveAllConflicts,
} from './conflict-ui.js';
import { createSmartEditingExtensions } from './smart-editing.js';
import {
  createOutlinerExtension,
  countDocumentTasks,
  sortCompletedTasksToBottom,
  toggleTaskCheckboxShortcut,
} from './outliner.js';
import { createWikilinkExtension } from './wikilink-autocomplete.js';
import { createSlashMenuExtension } from './slash-menu.js';
import { createSelectionBubbleController } from './selection-bubble.js';
import { createMarginReviewsController } from './margin-reviews.js';
import { openHistoryDrawer } from './history-drawer.js';
import { createOutlineRailController } from './outline-rail.js';

const mountedControllers = new Set();

export function computeDocStats(text) {
  const s = String(text || '');
  const lines = s.length === 0 ? 1 : s.split('\n').length;
  // Strip YAML frontmatter and fenced markers from word count for realistic prose stats.
  let cleaned = s.replace(/^---\r?\n[\s\S]*?\r?\n(?:---|\.\.\.)\s*(?:\r?\n|$)/, '');
  cleaned = cleaned.replace(/```[^\n]*\n|~~~[^\n]*\n/g, ' ');
  const matches = cleaned.match(/[A-Za-z0-9\u00C0-\u024F']+/g);
  const words = matches ? matches.length : 0;
  const minutes = words === 0 ? 0 : Math.max(1, Math.ceil(words / 220));
  return { words, minutes, lines };
}

function toggleWrap(view, prefix, suffix = prefix, fallbackText = 'text') {
  const { from, to } = view.state.selection.main;
  const selected = view.state.doc.sliceString(from, to);

  // Unwrap if already surrounded by prefix/suffix.
  const beforeFrom = Math.max(0, from - prefix.length);
  const afterTo = Math.min(view.state.doc.length, to + suffix.length);
  if (
    view.state.doc.sliceString(beforeFrom, from) === prefix &&
    view.state.doc.sliceString(to, afterTo) === suffix
  ) {
    view.dispatch({
      changes: [
        { from: beforeFrom, to: from, insert: '' },
        { from: to, to: afterTo, insert: '' },
      ],
      selection: { anchor: beforeFrom, head: beforeFrom + selected.length },
    });
    view.focus();
    return true;
  }

  const inner = selected || fallbackText;
  view.dispatch({
    changes: { from, to, insert: `${prefix}${inner}${suffix}` },
    selection: { anchor: from + prefix.length, head: from + prefix.length + inner.length },
  });
  view.focus();
  return true;
}

function cycleHeading(view) {
  const line = view.state.doc.lineAt(view.state.selection.main.from);
  const m = line.text.match(/^(#{1,6})\s+/);
  let nextPrefix = '## ';
  let removeLen = 0;
  if (m) {
    removeLen = m[0].length;
    const lvl = m[1].length;
    if (lvl === 2) nextPrefix = '### ';
    else if (lvl === 3) nextPrefix = '# ';
    else nextPrefix = '';
  }
  view.dispatch({
    changes: { from: line.from, to: line.from + removeLen, insert: nextPrefix },
  });
  view.focus();
  return true;
}

function insertDisplayMath(view) {
  const { from, to } = view.state.selection.main;
  const selected = view.state.doc.sliceString(from, to).trim() || 'E = mc^2';
  const line = view.state.doc.lineAt(from);
  const leading = line.from < from ? '\n\n' : '';
  const snippet = `${leading}$$\n${selected}\n$$\n`;
  const innerStart = from + leading.length + 3;
  view.dispatch({
    changes: { from, to, insert: snippet },
    selection: { anchor: innerStart, head: innerStart + selected.length },
  });
  view.focus();
  return true;
}

function insertTable(view) {
  const { from, to } = view.state.selection.main;
  const line = view.state.doc.lineAt(from);
  const leading = line.text.trim() ? '\n\n' : '';
  const tableMd = [
    '| Column 1 | Column 2 | Column 3 |',
    '| -------- | -------- | -------- |',
    '| Cell 1   | Cell 2   | Cell 3   |',
    '|          |          |          |',
  ].join('\n');
  const insert = `${leading}${tableMd}\n\n`;
  view.dispatch({
    changes: { from, to, insert },
    selection: { anchor: from + insert.length },
  });
  view.focus();
  return true;
}

function insertCodeBlock(view) {
  const { from, to } = view.state.selection.main;
  const selected = view.state.doc.sliceString(from, to);
  const line = view.state.doc.lineAt(from);
  const leading = line.from < from ? '\n' : '';
  const insert = `${leading}\`\`\`\n${selected}\n\`\`\`\n`;
  const cursor = from + leading.length + 4 + selected.length;
  view.dispatch({
    changes: { from, to, insert },
    selection: { anchor: cursor },
  });
  view.focus();
  return true;
}

function insertCallout(view) {
  const { from, to } = view.state.selection.main;
  const selected = view.state.doc.sliceString(from, to).trim() || 'Add important context here.';
  const line = view.state.doc.lineAt(from);
  const leading = line.text.trim() ? '\n\n' : '';
  const bodyLines = selected.split('\n').map((l) => `> ${l}`).join('\n');
  const snippet = `${leading}> [!NOTE]\n${bodyLines}\n\n`;
  const innerStart = from + leading.length + '> [!NOTE]\n> '.length;
  view.dispatch({
    changes: { from, to, insert: snippet },
    selection: { anchor: innerStart, head: innerStart + selected.length },
  });
  view.focus();
  return true;
}

function toggleTaskItem(view) {
  toggleTaskCheckboxShortcut(view);
  view.focus();
  return true;
}

function draftStorageKey(cfg) {
  return `gremlin:draft:v2:${JSON.stringify([cfg.repoId || 'default', cfg.key || cfg.kind || ''])}`;
}

function legacyDraftStorageKey(cfg) {
  return `gremlin:draft:v1:${cfg.repoId || 'default'}:${cfg.key || cfg.kind}`;
}

function readDraft(cfg) {
  try {
    const raw =
      window.localStorage.getItem(draftStorageKey(cfg)) ||
      window.localStorage.getItem(legacyDraftStorageKey(cfg));
    if (!raw) return null;
    const parsed = JSON.parse(raw);
    if (!parsed || typeof parsed.draftContent !== 'string') return null;
    return parsed;
  } catch {
    return null;
  }
}

function writeDraft(cfg, payload) {
  try {
    window.localStorage.setItem(draftStorageKey(cfg), JSON.stringify(payload));
    window.localStorage.removeItem(legacyDraftStorageKey(cfg));
    return true;
  } catch {
    return false;
  }
}

function clearDraft(cfg) {
  try {
    window.localStorage.removeItem(draftStorageKey(cfg));
    window.localStorage.removeItem(legacyDraftStorageKey(cfg));
  } catch {
    // ignore
  }
}

function createEditorController(host, cfg) {
  const isFormBacked = Boolean(cfg.formFieldSelector);
  const formTextarea = isFormBacked ? document.querySelector(cfg.formFieldSelector) : null;
  const formEl = formTextarea ? formTextarea.closest('form') : null;
  const ssrFallback = host.querySelector('[data-gremlin-ssr]');

  let baseContent = typeof cfg.content === 'string' ? cfg.content : (formTextarea?.value ?? '');
  let baseRevision = cfg.baseRevision ?? null;
  let baseSha256 = cfg.baseSha256 ?? null;
  let currentTitle = cfg.title ?? '';
  let isSourceMode = false;
  let isSaving = false;
  let isSubmittingForm = false;
  let draftTimer = null;
  let flashTimer = null;
  let toastTimer = null;
  let lastMergeUndo = null;
  let pendingSseNotice = false;
  let prevConflictCount = 0;
  let draftStorageFailed = false;

  // Build editor chrome DOM inside host.
  const shell = document.createElement('div');
  shell.className = `ged-shell${isFormBacked ? ' ged-shell-form' : ''}`;

  const toolbar = document.createElement('div');
  toolbar.className = 'ged-toolbar';
  toolbar.setAttribute('role', 'toolbar');
  toolbar.setAttribute('aria-label', 'Markdown editor toolbar');

  const formatGroup = document.createElement('div');
  formatGroup.className = 'ged-group';

  const statusGroup = document.createElement('div');
  statusGroup.className = 'ged-group ged-group-right';

  const conflictBar = document.createElement('div');
  conflictBar.className = 'ged-conflict-bar';
  conflictBar.hidden = true;

  const toastBar = document.createElement('div');
  toastBar.className = 'ged-toast';
  toastBar.setAttribute('role', 'status');
  toastBar.setAttribute('aria-live', 'polite');
  toastBar.hidden = true;

  const editorMount = document.createElement('div');
  editorMount.className = 'ged-surface';

  const footerBar = document.createElement('div');
  footerBar.className = 'ged-footer';
  const statsEl = document.createElement('span');
  statsEl.className = 'ged-stats';
  const footerRight = document.createElement('div');
  footerRight.className = 'ged-footer-right';
  const slashHint = document.createElement('span');
  slashHint.className = 'ged-footer-hint';
  slashHint.textContent = 'Type / to insert blocks · [[ to link';
  const dimBtn = document.createElement('button');
  dimBtn.type = 'button';
  dimBtn.className = 'ged-footer-btn';
  dimBtn.textContent = 'Dim inactive';
  dimBtn.title = 'Softly dim non-active lines while writing (typewriter focus)';
  dimBtn.setAttribute('aria-pressed', 'false');
  footerRight.append(slashHint, dimBtn);
  footerBar.append(statsEl, footerRight);

  shell.append(toolbar, conflictBar, toastBar, editorMount, footerBar);

  const previewCompartment = new Compartment();
  const liveExtension = createLivePreviewExtension({ katex, refs: cfg.refs || null, cfg });

  const isDirty = () => {
    if (!view) return false;
    return view.state.doc.toString() !== baseContent;
  };

  const conflictCount = () => {
    if (!view) return 0;
    return (view.state.field(conflictStateField, false) || []).length;
  };

  // Status + action controls.
  const taskPillBtn = document.createElement('button');
  taskPillBtn.type = 'button';
  taskPillBtn.className = 'ged-task-pill';
  taskPillBtn.title = 'Click to sort completed tasks to the bottom';
  taskPillBtn.hidden = true;

  const statusEl = document.createElement('span');
  statusEl.className = 'ged-status';

  const draftIssueBtn = document.createElement('button');
  draftIssueBtn.type = 'button';
  draftIssueBtn.className = 'ged-btn ged-btn-draft-issue';
  draftIssueBtn.textContent = 'Draft issue';
  draftIssueBtn.title = 'Resume unsaved issue draft (kept locally until saved)';
  draftIssueBtn.hidden = true;

  const historyBtn = document.createElement('button');
  historyBtn.type = 'button';
  historyBtn.className = 'ged-btn ged-btn-ghost';
  historyBtn.textContent = 'History';
  historyBtn.title = 'Inspect revision history & diff';
  if (!cfg.historyUrl || isFormBacked) {
    historyBtn.hidden = true;
  }

  const discardBtn = document.createElement('button');
  discardBtn.type = 'button';
  discardBtn.className = 'ged-btn ged-btn-ghost';
  discardBtn.textContent = 'Discard';
  discardBtn.title = 'Discard unsaved local draft';
  discardBtn.hidden = true;

  const saveBtn = document.createElement('button');
  saveBtn.type = 'button';
  saveBtn.className = 'ged-btn ged-btn-save';
  saveBtn.textContent = 'Save';
  saveBtn.title = 'Save changes (⌘S / Ctrl+S)';
  if (isFormBacked) {
    saveBtn.hidden = true;
  }

  const modeBtn = document.createElement('button');
  modeBtn.type = 'button';
  modeBtn.className = 'ged-mode-btn';
  modeBtn.title = 'Toggle Live Preview / Raw Source (⌘E)';
  const updateModeButton = () => {
    modeBtn.textContent = isSourceMode ? 'Source' : 'Live';
    modeBtn.setAttribute('aria-pressed', String(isSourceMode));
    shell.classList.toggle('is-source-mode', isSourceMode);
  };
  updateModeButton();

  let isZenMode = false;
  let isFocusDim = false;
  let zenBar = null;

  const zenBtn = document.createElement('button');
  zenBtn.type = 'button';
  zenBtn.className = 'ged-tool ged-zen-btn';
  zenBtn.textContent = '⛶';
  zenBtn.title = 'Focus / Zen mode (⌘⇧F)';
  zenBtn.setAttribute('aria-label', 'Toggle Focus / Zen mode');
  zenBtn.setAttribute('aria-pressed', 'false');

  const setFocusDim = (next) => {
    isFocusDim = Boolean(next);
    editorMount.classList.toggle('is-focus-dim', isFocusDim);
    dimBtn.classList.toggle('is-active', isFocusDim);
    dimBtn.setAttribute('aria-pressed', String(isFocusDim));
    if (zenBar) {
      const zDim = zenBar.querySelector('[data-zen-dim]');
      if (zDim) {
        zDim.classList.toggle('is-active', isFocusDim);
        zDim.setAttribute('aria-pressed', String(isFocusDim));
      }
    }
  };

  dimBtn.addEventListener('mousedown', (e) => e.preventDefault());
  dimBtn.addEventListener('click', () => setFocusDim(!isFocusDim));

  const setZenMode = (next) => {
    const target = Boolean(next);
    if (target === isZenMode) return;
    isZenMode = target;
    document.body.classList.toggle('is-zen-mode', isZenMode);
    shell.classList.toggle('is-zen-active', isZenMode);
    zenBtn.classList.toggle('is-active', isZenMode);
    zenBtn.setAttribute('aria-pressed', String(isZenMode));

    if (isZenMode) {
      if (!zenBar || !zenBar.isConnected) {
        zenBar = document.createElement('div');
        zenBar.className = 'ged-zen-bar';
        zenBar.dataset.gremlinPortal = 'true';
        const dimToggle = document.createElement('button');
        dimToggle.type = 'button';
        dimToggle.className = `ged-zen-pill${isFocusDim ? ' is-active' : ''}`;
        dimToggle.dataset.zenDim = 'true';
        dimToggle.textContent = 'Dim inactive';
        dimToggle.setAttribute('aria-pressed', String(isFocusDim));
        dimToggle.addEventListener('click', () => setFocusDim(!isFocusDim));

        const exitBtn = document.createElement('button');
        exitBtn.type = 'button';
        exitBtn.className = 'ged-zen-pill ged-zen-exit';
        exitBtn.textContent = 'Exit Focus · Esc';
        exitBtn.addEventListener('click', () => setZenMode(false));

        zenBar.append(dimToggle, exitBtn);
        document.body.appendChild(zenBar);
      }
      if (view) {
        view.focus();
        requestAnimationFrame(() => view.requestMeasure());
      }
    } else if (zenBar) {
      zenBar.remove();
      zenBar = null;
      if (view) requestAnimationFrame(() => view.requestMeasure());
    }
  };

  const toggleZenMode = () => {
    setZenMode(!isZenMode);
    return true;
  };

  zenBtn.addEventListener('mousedown', (e) => e.preventDefault());
  zenBtn.addEventListener('click', () => toggleZenMode());

  const showToast = (message, { tone = 'info', actionLabel = null, onAction = null, sticky = false, duration = 6000 } = {}) => {
    if (toastTimer) {
      clearTimeout(toastTimer);
      toastTimer = null;
    }
    toastBar.innerHTML = '';
    toastBar.className = `ged-toast ged-toast-${tone}`;
    const span = document.createElement('span');
    span.textContent = message;
    toastBar.appendChild(span);

    if (actionLabel && onAction) {
      const btn = document.createElement('button');
      btn.type = 'button';
      btn.className = 'ged-toast-action';
      btn.textContent = actionLabel;
      btn.addEventListener('click', () => {
        onAction();
      });
      toastBar.appendChild(btn);
    }

    const closeBtn = document.createElement('button');
    closeBtn.type = 'button';
    closeBtn.className = 'ged-toast-close';
    closeBtn.setAttribute('aria-label', 'Dismiss notification');
    closeBtn.textContent = '×';
    closeBtn.addEventListener('click', () => {
      toastBar.hidden = true;
    });
    toastBar.appendChild(closeBtn);
    toastBar.hidden = false;

    if (!sticky) {
      toastTimer = setTimeout(() => {
        toastBar.hidden = true;
        toastTimer = null;
      }, duration);
    }
  };

  const renderConflictBar = () => {
    const count = conflictCount();
    const justCleared = prevConflictCount > 0 && count === 0;
    prevConflictCount = count;
    if (count === 0) {
      conflictBar.hidden = true;
      conflictBar.innerHTML = '';
      if (justCleared && !pendingSseNotice) {
        showToast('All conflicts resolved — review & press Save (⌘S).', { tone: 'ok' });
      }
      if (pendingSseNotice) {
        pendingSseNotice = false;
        void syncFromServer();
      }
      return;
    }
    conflictBar.hidden = false;
    conflictBar.innerHTML = '';

    const msg = document.createElement('span');
    msg.className = 'ged-conflict-msg';
    msg.textContent = `${count} conflict${count === 1 ? '' : 's'} with incoming changes — resolve before saving.`;

    const btns = document.createElement('div');
    btns.className = 'ged-conflict-btns';

    const mk = (label, cls, fn) => {
      const b = document.createElement('button');
      b.type = 'button';
      b.className = `gconf-btn ${cls}`;
      b.textContent = label;
      b.addEventListener('click', fn);
      return b;
    };

    btns.append(
      mk('Jump to next', 'gconf-btn-ghost', () => {
        const card = editorMount.querySelector('.gconf-card');
        if (card) card.scrollIntoView({ behavior: 'smooth', block: 'center' });
      }),
      mk('Keep all mine', 'gconf-btn-mine', () => {
        resolveAllConflicts(view, 'mine');
        showToast('Resolved all conflicts keeping your edits.', { tone: 'ok' });
      }),
      mk('Take all incoming', 'gconf-btn-incoming', () => {
        resolveAllConflicts(view, 'incoming');
        showToast('Resolved all conflicts taking incoming changes.', { tone: 'ok' });
      })
    );

    conflictBar.append(msg, btns);
  };

  const updateTaskPill = () => {
    if (!view) return;
    const { done, total } = countDocumentTasks(view.state.doc);
    if (total === 0) {
      taskPillBtn.hidden = true;
      return;
    }
    taskPillBtn.hidden = false;
    taskPillBtn.classList.toggle('is-complete', done === total);
    const pct = Math.round((done / total) * 100);
    taskPillBtn.innerHTML =
      `<span class="ged-task-bar" aria-hidden="true"><span style="width:${pct}%"></span></span>` +
      `<span>${done}/${total} tasks</span>`;
  };

  const updateDocStats = () => {
    if (!view) return;
    const { words, minutes, lines } = computeDocStats(view.state.doc.toString());
    const wLabel = `${words.toLocaleString()} ${words === 1 ? 'word' : 'words'}`;
    const mLabel = minutes > 0 ? `${minutes} min read` : '< 1 min read';
    const lLabel = `${lines} ${lines === 1 ? 'line' : 'lines'}`;
    statsEl.textContent = `${wLabel} · ${mLabel} · ${lLabel}`;
  };

  const updateStatus = () => {
    updateTaskPill();
    updateDocStats();
    const dirty = isDirty();
    const conflicts = conflictCount();
    renderConflictBar();

    if (isFormBacked) {
      statusEl.className = 'ged-status';
      statusEl.textContent = dirty
        ? (draftStorageFailed ? 'Unsaved draft (storage full)' : 'Draft cached locally')
        : 'Live Markdown';
      discardBtn.hidden = !dirty;
      return;
    }

    if (isSaving) {
      statusEl.className = 'ged-status is-saving';
      statusEl.textContent = 'Saving…';
      saveBtn.disabled = true;
      discardBtn.hidden = true;
      return;
    }

    if (conflicts > 0) {
      statusEl.className = 'ged-status is-conflict';
      statusEl.textContent = `${conflicts} conflict${conflicts === 1 ? '' : 's'}`;
      saveBtn.disabled = true;
      saveBtn.textContent = `Resolve (${conflicts})`;
      discardBtn.hidden = false;
      return;
    }

    saveBtn.textContent = 'Save';
    if (dirty) {
      statusEl.className = 'ged-status is-dirty';
      statusEl.textContent = 'Unsaved draft · ⌘S';
      saveBtn.disabled = false;
      discardBtn.hidden = false;
    } else {
      statusEl.className = 'ged-status is-clean';
      statusEl.textContent = 'Saved';
      saveBtn.disabled = true;
      discardBtn.hidden = true;
    }
  };

  const scheduleDraftPersist = () => {
    if (draftTimer) clearTimeout(draftTimer);
    draftTimer = setTimeout(() => {
      draftTimer = null;
      if (!view) return;
      const docStr = view.state.doc.toString();
      if (docStr === baseContent && conflictCount() === 0) {
        draftStorageFailed = false;
        clearDraft(cfg);
      } else if (conflictCount() === 0) {
        const ok = writeDraft(cfg, {
          baseRevision,
          baseSha256,
          baseContent,
          draftContent: docStr,
          updatedAt: new Date().toISOString(),
        });
        if (!ok && !draftStorageFailed) {
          draftStorageFailed = true;
          updateStatus();
          showToast('Could not cache local draft in browser storage — press Save (⌘S) soon.', {
            tone: 'warn',
          });
        } else if (ok && draftStorageFailed) {
          draftStorageFailed = false;
          updateStatus();
        }
      }
    }, 450);
  };

  const flashMergedLines = (ranges) => {
    if (!ranges || ranges.length === 0) return;
    if (flashTimer) clearTimeout(flashTimer);
    view.dispatch({ effects: setMergedFlashEffect.of(ranges) });
    flashTimer = setTimeout(() => {
      flashTimer = null;
      if (view) {
        view.dispatch({ effects: setMergedFlashEffect.of([]) });
      }
    }, 2600);
  };

  const applyIncomingContent = (remoteContent, remoteRevision, remoteSha256, remoteTitle, sourceLabel = 'incoming update') => {
    flushActiveTableEdits(view);
    if (remoteTitle !== undefined && remoteTitle !== null) {
      currentTitle = remoteTitle;
    }

    const currentDoc = view.state.doc.toString();
    const activeConflicts = conflictCount();

    if (activeConflicts > 0) {
      pendingSseNotice = true;
      showToast('Newer server changes arrived — finish resolving current conflicts to merge them.', {
        tone: 'warn',
        sticky: true,
      });
      return;
    }

    // Case 1: User has no unsaved edits — silently sync in place (non-undoable so ⌘Z
    // cannot revert server content against the advanced baseRevision).
    if (currentDoc === baseContent) {
      if (remoteContent !== currentDoc) {
        const changes = computeTextChanges(currentDoc, remoteContent);
        if (changes.length > 0) {
          view.dispatch({
            changes,
            annotations: Transaction.addToHistory.of(false),
          });
        }
        showToast(`Updated from ${sourceLabel}.`, { tone: 'info' });
      }
      baseContent = remoteContent;
      baseRevision = remoteRevision ?? baseRevision;
      baseSha256 = remoteSha256 ?? baseSha256;
      clearDraft(cfg);
      updateStatus();
      return;
    }

    // Case 2: User has unsaved edits — perform 3-way merge!
    const result = merge3(baseContent, currentDoc, remoteContent);
    const undoSnapshot = {
      prevDoc: currentDoc,
      prevBaseContent: baseContent,
      prevBaseRevision: baseRevision,
      prevBaseSha256: baseSha256,
    };

    baseContent = remoteContent;
    baseRevision = remoteRevision ?? baseRevision;
    baseSha256 = remoteSha256 ?? baseSha256;

    if (!result.hasConflicts) {
      lastMergeUndo = undoSnapshot;
      const changes = computeTextChanges(currentDoc, result.mergedText);
      if (changes.length > 0) {
        view.dispatch({
          changes,
          annotations: Transaction.addToHistory.of(false),
        });
      }
      flashMergedLines(result.incomingRanges);
      scheduleDraftPersist();
      updateStatus();

      const msg =
        sourceLabel === 'save-conflict'
          ? 'Merged incoming changes cleanly — review & press Save (⌘S).'
          : 'Merged incoming update cleanly.';

      showToast(msg, {
        tone: 'ok',
        duration: 10000,
        actionLabel: 'Undo merge',
        onAction: () => {
          if (!lastMergeUndo) return;
          const snap = lastMergeUndo;
          lastMergeUndo = null;
          const cur = view.state.doc.toString();
          view.dispatch({
            changes: computeTextChanges(cur, snap.prevDoc),
            effects: setMergedFlashEffect.of([]),
            annotations: Transaction.addToHistory.of(false),
          });
          baseContent = snap.prevBaseContent;
          baseRevision = snap.prevBaseRevision;
          baseSha256 = snap.prevBaseSha256;
          scheduleDraftPersist();
          updateStatus();
          showToast('Reverted auto-merge.', { tone: 'info' });
        },
      });
      return;
    }

    // Case 3: Overlapping edits — present interactive inline conflict cards!
    view.dispatch({
      changes: { from: 0, to: currentDoc.length, insert: result.mergedText },
      effects: setConflictsEffect.of(result.conflicts),
    });
    updateStatus();
    showToast(
      `Incoming changes conflict with your draft in ${result.conflictCount} place${result.conflictCount === 1 ? '' : 's'}.`,
      { tone: 'warn', sticky: true }
    );
    requestAnimationFrame(() => {
      const card = editorMount.querySelector('.gconf-card');
      if (card) card.scrollIntoView({ behavior: 'smooth', block: 'center' });
    });
  };

  const syncFromServer = async () => {
    if (!cfg.readUrl || isSaving || isFormBacked) return;
    try {
      const res = await fetch(cfg.readUrl, {
        headers: { Accept: 'application/json', 'Cache-Control': 'no-store' },
        cache: 'no-store',
        credentials: 'same-origin',
      });
      if (!res.ok) return;
      const data = await res.json();
      const remoteContent =
        cfg.kind === 'issue' ? data.body : data.content;
      if (typeof remoteContent !== 'string') return;
      const remoteRev = data.revision ?? null;
      const remoteSha = data.sha256 ?? null;
      const remoteTitle = data.title;

      const sameVersion =
        remoteContent === baseContent &&
        (remoteRev === null || remoteRev === baseRevision) &&
        (remoteSha === null || remoteSha === baseSha256);
      if (sameVersion) return;

      applyIncomingContent(remoteContent, remoteRev, remoteSha, remoteTitle, 'incoming update');
    } catch {
      // Ignore transient network hiccups during SSE refresh.
    }
  };

  const saveDocument = async () => {
    if (isFormBacked || !cfg.saveUrl || isSaving) return false;
    flushActiveTableEdits(view);

    const content = view.state.doc.toString();
    if (conflictCount() > 0 || hasConflictSentinels(content)) {
      const card = editorMount.querySelector('.gconf-card');
      if (card) card.scrollIntoView({ behavior: 'smooth', block: 'center' });
      showToast('Resolve or remove all conflict markers before saving.', { tone: 'warn' });
      return false;
    }

    if (content === baseContent) {
      showToast('No unsaved changes.', { tone: 'info' });
      return true;
    }

    isSaving = true;
    updateStatus();

    let payload;
    if (cfg.kind === 'doc') {
      payload = {
        csrf: cfg.csrf,
        content,
        base_revision: baseRevision,
      };
    } else if (cfg.kind === 'file') {
      payload = {
        csrf: cfg.csrf,
        path: cfg.filePath,
        content,
        base_sha256: baseSha256,
      };
    } else if (cfg.kind === 'issue') {
      payload = {
        csrf: cfg.csrf,
        title: currentTitle,
        body: content,
        base_revision: baseRevision,
      };
    } else {
      isSaving = false;
      updateStatus();
      return false;
    }

    try {
      const res = await fetch(cfg.saveUrl, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          Accept: 'application/json',
        },
        credentials: 'same-origin',
        body: JSON.stringify(payload),
      });

      const data = await res.json().catch(() => ({}));

      if (res.status === 409 && data && data.conflict) {
        isSaving = false;
        const remoteContent =
          cfg.kind === 'issue' ? data.current_body : data.current_content;
        applyIncomingContent(
          typeof remoteContent === 'string' ? remoteContent : baseContent,
          data.current_revision ?? baseRevision,
          data.current_sha256 ?? baseSha256,
          data.current_title ?? currentTitle,
          'save-conflict'
        );
        return false;
      }

      if (!res.ok) {
        isSaving = false;
        updateStatus();
        showToast(`Save failed: ${data.error || `HTTP ${res.status}`}`, {
          tone: 'error',
          sticky: true,
        });
        return false;
      }

      baseContent = content;
      if (data.revision !== undefined && data.revision !== null) {
        baseRevision = data.revision;
      }
      if (data.sha256 !== undefined && data.sha256 !== null) {
        baseSha256 = data.sha256;
      }
      if (data.title !== undefined && data.title !== null) {
        currentTitle = data.title;
      }
      clearDraft(cfg);
      lastMergeUndo = null;
      isSaving = false;
      updateStatus();
      showToast(
        cfg.kind === 'file' ? 'Saved file to repository.' : 'Saved new revision.',
        { tone: 'ok' }
      );
      return true;
    } catch (err) {
      isSaving = false;
      updateStatus();
      showToast(`Save failed: ${err?.message || 'network error'}`, {
        tone: 'error',
        sticky: true,
      });
      return false;
    }
  };

  const toggleSourceMode = () => {
    flushActiveTableEdits(view);
    isSourceMode = !isSourceMode;
    view.dispatch({
      effects: previewCompartment.reconfigure(isSourceMode ? [] : liveExtension),
    });
    updateModeButton();
    view.focus();
    return true;
  };

  // Build toolbar buttons.
  const mkToolBtn = (label, title, action, extraCls = '') => {
    const btn = document.createElement('button');
    btn.type = 'button';
    btn.className = `ged-tool-btn${extraCls ? ` ${extraCls}` : ''}`;
    btn.textContent = label;
    btn.title = title;
    btn.addEventListener('mousedown', (e) => e.preventDefault());
    btn.addEventListener('click', () => action());
    return btn;
  };

  formatGroup.append(
    mkToolBtn('H', 'Cycle heading level', () => cycleHeading(view)),
    mkToolBtn('B', 'Bold (⌘B)', () => toggleWrap(view, '**', '**', 'bold'), 'is-bold'),
    mkToolBtn('I', 'Italic (⌘I)', () => toggleWrap(view, '*', '*', 'italic'), 'is-italic'),
    mkToolBtn('</>', 'Inline code or fenced block', () => {
      const sel = view.state.selection.main;
      if (sel.from === sel.to) insertCodeBlock(view);
      else toggleWrap(view, '`', '`', 'code');
    }),
    mkToolBtn('∑', 'Insert math equation ($$...$$)', () => insertDisplayMath(view)),
    mkToolBtn('⊞', 'Insert table', () => insertTable(view)),
    mkToolBtn('☑', 'Toggle task checkbox', () => toggleTaskItem(view)),
    mkToolBtn('ⓘ', 'Insert callout (> [!NOTE])', () => insertCallout(view)),
    modeBtn
  );

  modeBtn.addEventListener('mousedown', (e) => e.preventDefault());
  modeBtn.addEventListener('click', () => toggleSourceMode());

  historyBtn.addEventListener('click', () => {
    flushActiveTableEdits(view);
    openHistoryDrawer({ cfg, view, onToast: showToast });
  });

  let outlineCtrl = { update: () => {}, refreshImmediate: () => {}, updateExternalMetadata: () => {}, destroy: () => {} };
  let reviewsCtrl = null;
  const bubbleCtrl = createSelectionBubbleController({
    cfg,
    toggleWrap,
    onToast: showToast,
    onDraftBadgeChange: (hasDraft) => {
      draftIssueBtn.hidden = !hasDraft || !cfg.createIssueUrl;
    },
    onReviewSelection: (v, from, to) => {
      reviewsCtrl?.openComposer(v, from, to);
    },
  });

  reviewsCtrl = createMarginReviewsController({
    cfg,
    onToast: showToast,
    onEscalateToIssue: (seed) => {
      bubbleCtrl.openDraftWithSeed(seed);
    },
    onReviewsChange: () => {
      outlineCtrl.refreshImmediate?.();
    },
  });

  draftIssueBtn.addEventListener('click', () => {
    bubbleCtrl.openExistingDraft();
  });

  discardBtn.addEventListener('click', () => {
    flushActiveTableEdits(view);
    const cur = view.state.doc.toString();
    view.dispatch({
      changes: { from: 0, to: cur.length, insert: baseContent },
      effects: [setConflictsEffect.of([]), setMergedFlashEffect.of([])],
    });
    clearDraft(cfg);
    lastMergeUndo = null;
    updateStatus();
    showToast('Discarded unsaved draft.', { tone: 'info' });
  });

  saveBtn.addEventListener('click', () => {
    void saveDocument();
  });

  taskPillBtn.addEventListener('mousedown', (e) => e.preventDefault());
  taskPillBtn.addEventListener('click', () => {
    if (sortCompletedTasksToBottom(view)) {
      showToast('Sorted completed tasks to the bottom.', { tone: 'ok' });
    } else {
      showToast('Tasks are already sorted.', { tone: 'info' });
    }
  });

  statusGroup.append(taskPillBtn, statusEl, draftIssueBtn, historyBtn, discardBtn, saveBtn, zenBtn);
  toolbar.append(formatGroup, statusGroup);

  // Restore any local draft before creating initial EditorState.
  let initialDoc = baseContent;
  let restoredNotice = null;
  let restoredConflicts = null;
  let restoredMergedRanges = null;

  const savedDraft = readDraft(cfg);
  if (savedDraft) {
    if (savedDraft.draftContent === baseContent) {
      clearDraft(cfg);
    } else if (
      (savedDraft.baseRevision ?? null) === (baseRevision ?? null) &&
      (savedDraft.baseSha256 ?? null) === (baseSha256 ?? null) &&
      savedDraft.baseContent === baseContent
    ) {
      initialDoc = savedDraft.draftContent;
      restoredNotice = {
        msg: 'Restored unsaved local draft from this browser.',
        tone: 'info',
      };
    } else {
      // Server changed while tab was closed — 3-way merge against draft's original base!
      const merged = merge3(savedDraft.baseContent ?? baseContent, savedDraft.draftContent, baseContent);
      initialDoc = merged.mergedText;
      if (merged.hasConflicts) {
        restoredConflicts = merged.conflicts;
        restoredNotice = {
          msg: `Restored draft with ${merged.conflictCount} conflict${merged.conflictCount === 1 ? '' : 's'} against newer changes.`,
          tone: 'warn',
          sticky: true,
        };
      } else {
        restoredMergedRanges = merged.incomingRanges;
        restoredNotice = {
          msg: 'Restored draft and merged newer server changes.',
          tone: 'ok',
        };
      }
    }
  }

  const editorKeymap = keymap.of([
    {
      key: 'Mod-s',
      run: () => {
        if (!isFormBacked) {
          void saveDocument();
          return true;
        }
        return false;
      },
    },
    {
      key: 'Mod-e',
      run: () => toggleSourceMode(),
    },
    {
      key: 'Mod-Shift-f',
      run: () => toggleZenMode(),
    },
    {
      key: 'Escape',
      run: () => {
        if (isZenMode) {
          setZenMode(false);
          return true;
        }
        return false;
      },
    },
    {
      key: 'Mod-b',
      run: (v) => toggleWrap(v, '**', '**', 'bold'),
    },
    {
      key: 'Mod-i',
      run: (v) => toggleWrap(v, '*', '*', 'italic'),
    },
  ]);

  const state = EditorState.create({
    doc: initialDoc,
    extensions: [
      editorKeymap,
      history(),
      drawSelection(),
      highlightActiveLine(),
      bracketMatching(),
      highlightSelectionMatches(),
      markdown({
        base: markdownLanguage,
        extensions: [GFM, fullInfoCodeParserExtension()],
      }),
      syntaxHighlighting(editorHighlightStyle),
      EditorView.lineWrapping,
      cmPlaceholder(cfg.placeholder || 'Write Markdown, math ($E=mc^2$), or tables…'),
      keymap.of([...defaultKeymap, ...historyKeymap, ...searchKeymap]),
      createOutlinerExtension(),
      ...createSmartEditingExtensions({ cfg, shell, onToast: showToast }),
      ...createWikilinkExtension({ cfg }),
      ...createSlashMenuExtension(),
      bubbleCtrl.extension,
      ...reviewsCtrl.extensions,
      ...conflictExtensions,
      previewCompartment.of(liveExtension),
      EditorView.updateListener.of((update) => {
        if (update.docChanged) {
          if (formTextarea) {
            formTextarea.value = update.state.doc.toString();
          }
          scheduleDraftPersist();
          outlineCtrl.update();
        }
        if (
          update.docChanged ||
          update.startState.field(conflictStateField, false) !==
            update.state.field(conflictStateField, false)
        ) {
          updateStatus();
        }
      }),
    ],
  });

  const view = new EditorView({
    state,
    parent: editorMount,
  });

  reviewsCtrl.attachView(view);

  if (!isFormBacked) {
    outlineCtrl = createOutlineRailController(host, view, cfg, { onToast: showToast, reviewsCtrl });
  }

  // Re-render theme-sensitive diagrams (Mermaid) when user toggles Light <-> Dark theme
  // OR when OS prefers-color-scheme changes while data-theme is unset.
  const dispatchThemeChange = () => {
    if (view.dom.isConnected) {
      view.dispatch({ effects: themeChangeEffect.of(null) });
    }
  };
  const themeObserver = new MutationObserver(dispatchThemeChange);
  themeObserver.observe(document.documentElement, {
    attributes: true,
    attributeFilter: ['data-theme'],
  });
  const colorSchemeQuery =
    typeof window.matchMedia === 'function'
      ? window.matchMedia('(prefers-color-scheme: dark)')
      : null;
  const onColorSchemeChange = () => {
    if (!document.documentElement.dataset.theme) {
      dispatchThemeChange();
    }
  };
  colorSchemeQuery?.addEventListener?.('change', onColorSchemeChange);

  // Keep CodeMirror's height map pixel-exact after web fonts (Pagella, KaTeX)
  // finish loading or container width changes.
  if (document.fonts && typeof document.fonts.ready?.then === 'function') {
    document.fonts.ready.then(() => {
      if (view.dom.isConnected) view.requestMeasure();
    });
  }
  let resizeRaf = null;
  let resizeObserver = null;
  if (typeof ResizeObserver === 'function') {
    resizeObserver = new ResizeObserver(() => {
      if (resizeRaf) return;
      resizeRaf = requestAnimationFrame(() => {
        resizeRaf = null;
        if (view.dom.isConnected) view.requestMeasure();
      });
    });
    resizeObserver.observe(editorMount);
  }

  if (formTextarea) {
    formTextarea.value = initialDoc;
    formTextarea.classList.add('ged-hidden-textarea');
    formTextarea.setAttribute('tabindex', '-1');
    formTextarea.setAttribute('aria-hidden', 'true');
  }

  if (formEl) {
    formEl.addEventListener('submit', () => {
      flushActiveTableEdits(view);
      if (formTextarea) {
        formTextarea.value = view.state.doc.toString();
      }
      isSubmittingForm = true;
      clearDraft(cfg);
    });
  }

  // Mount shell cleanly and hide SSR fallback once interactive editor is ready.
  host.appendChild(shell);
  if (ssrFallback) {
    ssrFallback.hidden = true;
  }

  if (restoredConflicts) {
    view.dispatch({ effects: setConflictsEffect.of(restoredConflicts) });
  } else if (restoredMergedRanges && restoredMergedRanges.length > 0) {
    flashMergedLines(restoredMergedRanges);
  }
  if (restoredNotice) {
    showToast(restoredNotice.msg, {
      tone: restoredNotice.tone,
      sticky: Boolean(restoredNotice.sticky),
    });
  }
  updateStatus();

  // Listen to SSE updates dispatched by assets/live.js.
  // Primary fast path: live.js delivers the parsed next bootstrap payload directly
  // from the patched HTML response without needing an extra network request.
  const onEditorIncoming = (event) => {
    const detail = event?.detail;
    if (!detail || detail.host !== host || !detail.payload) return;
    const nextCfg = detail.payload;
    if (isSaving || isFormBacked) return;
    if (nextCfg.csrf) cfg.csrf = nextCfg.csrf;
    if (Array.isArray(nextCfg.reviews)) {
      reviewsCtrl.applyExternalReviews(nextCfg.reviews);
    }
    outlineCtrl.updateExternalMetadata?.(nextCfg);
    const remoteContent = typeof nextCfg.content === 'string' ? nextCfg.content : null;
    if (remoteContent === null) return;
    const remoteRev = nextCfg.baseRevision ?? null;
    const remoteSha = nextCfg.baseSha256 ?? null;
    const remoteTitle = nextCfg.title;
    const sameVersion =
      remoteContent === baseContent &&
      (remoteRev === null || remoteRev === baseRevision) &&
      (remoteSha === null || remoteSha === baseSha256);
    if (sameVersion) {
      if (remoteTitle !== undefined && remoteTitle !== null) currentTitle = remoteTitle;
      return;
    }
    applyIncomingContent(remoteContent, remoteRev, remoteSha, remoteTitle, 'incoming update');
  };
  const onSseChange = () => {
    void syncFromServer();
    void reviewsCtrl.syncFromServer();
  };
  window.addEventListener('gremlin:editor-incoming', onEditorIncoming);
  window.addEventListener('gremlin:sse-change', onSseChange);

  const controller = {
    host,
    view,
    canSave: !isFormBacked && Boolean(cfg.saveUrl),
    isDirty: () => !isFormBacked && !isSubmittingForm && (isDirty() || conflictCount() > 0),
    save: saveDocument,
    syncFromServer,
    toggleSourceMode,
    toggleZenMode,
    exitZenMode: () => setZenMode(false),
    isZenMode: () => isZenMode,
    hasTasks: () => countDocumentTasks(view.state.doc).total > 0,
    flush: () => {
      flushActiveTableEdits(view);
      if (formTextarea) {
        formTextarea.value = view.state.doc.toString();
      }
    },
    sortTasks: () => {
      if (sortCompletedTasksToBottom(view)) {
        showToast('Sorted completed tasks to the bottom.', { tone: 'ok' });
        return true;
      }
      showToast('Tasks are already sorted.', { tone: 'info' });
      return false;
    },
    destroy: () => {
      if (isZenMode) setZenMode(false);
      window.removeEventListener('gremlin:editor-incoming', onEditorIncoming);
      window.removeEventListener('gremlin:sse-change', onSseChange);
      themeObserver.disconnect();
      colorSchemeQuery?.removeEventListener?.('change', onColorSchemeChange);
      outlineCtrl.destroy();
      reviewsCtrl.destroy();
      if (resizeObserver) resizeObserver.disconnect();
      if (resizeRaf) cancelAnimationFrame(resizeRaf);
      if (draftTimer) clearTimeout(draftTimer);
      if (flashTimer) clearTimeout(flashTimer);
      if (toastTimer) clearTimeout(toastTimer);
      view.destroy();
      mountedControllers.delete(controller);
    },
  };

  mountedControllers.add(controller);
  return controller;
}

function mountAll() {
  for (const ctrl of Array.from(mountedControllers)) {
    if (!ctrl.host.isConnected) {
      ctrl.destroy();
    }
  }
  const hosts = document.querySelectorAll('[data-gremlin-editor]');
  for (const host of hosts) {
    if (host.dataset.editorMounted === 'true') continue;
    const bootstrap = host.querySelector('script.editor-bootstrap[type="application/json"]');
    if (!bootstrap) continue;
    let cfg;
    try {
      cfg = JSON.parse(bootstrap.textContent || '{}');
    } catch {
      continue;
    }
    if (!cfg || cfg.editable === false) continue;
    host.dataset.editorMounted = 'true';
    createEditorController(host, cfg);
  }
}

window.addEventListener('keydown', (event) => {
  if (event.key === 'Escape' && !event.metaKey && !event.ctrlKey && !event.altKey) {
    const zenCtrl = Array.from(mountedControllers).find((c) => c.isZenMode?.());
    if (zenCtrl && !document.querySelector('[data-gremlin-overlay]:not([hidden]), #cmd-palette:not([hidden])')) {
      event.preventDefault();
      zenCtrl.exitZenMode();
      return;
    }
  }
  if (!(event.metaKey || event.ctrlKey) || event.altKey) return;
  const key = event.key.toLowerCase();
  if (key === 's') {
    const standalone = Array.from(mountedControllers).find((c) => c.canSave);
    if (standalone) {
      event.preventDefault();
      void standalone.save();
    }
  } else if (key === 'f' && event.shiftKey) {
    const standalone = Array.from(mountedControllers).find((c) => c.canSave) || Array.from(mountedControllers)[0];
    if (standalone && standalone.toggleZenMode) {
      event.preventDefault();
      standalone.toggleZenMode();
    }
  } else if (key === 'e') {
    const target = event.target instanceof Element ? event.target : null;
    if (target && target.closest('.ged-shell') && !target.closest('.cm-content')) {
      const ctrl = Array.from(mountedControllers).find((c) => c.host.contains(target));
      if (ctrl) {
        event.preventDefault();
        ctrl.toggleSourceMode();
      }
    }
  }
});

window.addEventListener('beforeunload', (event) => {
  for (const ctrl of mountedControllers) {
    if (ctrl.isDirty()) {
      event.preventDefault();
      event.returnValue = '';
      return;
    }
  }
});

window.GremlinEditor = {
  mountAll,
  hasActiveEditor: () => mountedControllers.size > 0,
  hasSaveableEditor: () => Array.from(mountedControllers).some((c) => c.canSave),
  hasDirtyEditors: () => Array.from(mountedControllers).some((c) => c.isDirty()),
  hasTaskList: () => Array.from(mountedControllers).some((c) => c.hasTasks?.()),
  saveActive: () => {
    const standalone = Array.from(mountedControllers).find((c) => c.canSave);
    return standalone ? standalone.save() : false;
  },
  toggleMode: () => {
    const target = Array.from(mountedControllers).find((c) => c.canSave) || Array.from(mountedControllers)[0];
    return target ? target.toggleSourceMode() : false;
  },
  sortTasks: () => {
    for (const c of mountedControllers) {
      if (c.sortTasks) return c.sortTasks();
    }
    return false;
  },
  toggleZen: () => {
    const standalone = Array.from(mountedControllers).find((c) => c.canSave) || Array.from(mountedControllers)[0];
    if (standalone && standalone.toggleZenMode) return standalone.toggleZenMode();
    return false;
  },
  flushAll: () => {
    flushActiveTableEdits();
    for (const c of mountedControllers) c.flush();
  },
};

if (document.readyState === 'loading') {
  document.addEventListener('DOMContentLoaded', mountAll, { once: true });
} else {
  mountAll();
}
