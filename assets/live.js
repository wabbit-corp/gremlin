(() => {
  const root = document.documentElement;
  const metadata = document.querySelector('script[data-revision]');
  if (!metadata) return;
  // We anchor the reading position explicitly during patches. Native scroll
  // anchoring must not apply a second adjustment after layout/paint.
  root.style.overflowAnchor = 'none';
  // theme.js has already applied any saved theme before the first paint.
  const dark = () => root.dataset.theme
    ? root.dataset.theme === 'dark' : matchMedia('(prefers-color-scheme:dark)').matches;
  function syncTheme() {
    const button = document.querySelector('.theme-toggle');
    if (!button) return;
    button.textContent = dark() ? '☀' : '☾';
    button.title = dark() ? 'Use light theme' : 'Use dark theme';
    button.setAttribute('aria-label', button.title);
  }
  document.addEventListener('click', event => {
    if (!event.target.closest('.theme-toggle')) return;
    root.dataset.theme = dark() ? 'light' : 'dark';
    try { localStorage.setItem('gremlin-theme', root.dataset.theme); } catch {}
    syncTheme();
  });

  // The repository switcher is a <details>; dismiss it like a menu.
  function closeSwitcher(focusSummary) {
    const switcher = document.querySelector('.repo-switcher[open]');
    if (!switcher) return;
    switcher.open = false;
    if (focusSummary) switcher.querySelector('summary').focus();
  }
  function setNavOpen(open) {
    document.body.classList.toggle('nav-open', open);
    const btn = document.querySelector('.nav-toggle-btn');
    if (btn) btn.setAttribute('aria-expanded', open ? 'true' : 'false');
    const toggle = document.getElementById('nav-toggle');
    if (toggle) toggle.checked = open;
  }
  function setKbdModal(open) {
    const modal = document.getElementById('kbd-modal');
    if (!modal) return;
    modal.hidden = !open;
    if (open) modal.querySelector('.kbd-close')?.focus();
  }
  let kbdIndex = -1;
  function moveCardFocus(delta) {
    const cards = [...document.querySelectorAll('#main .issue-card')];
    if (!cards.length) return;
    for (const c of cards) c.classList.remove('kbd-focus');
    kbdIndex = kbdIndex < 0 ? (delta > 0 ? 0 : cards.length - 1)
      : (kbdIndex + delta + cards.length) % cards.length;
    const card = cards[kbdIndex];
    card.classList.add('kbd-focus');
    card.scrollIntoView({block: 'nearest'});
  }
  const isTypingTarget = target =>
    target && (target.matches('input, textarea, select') || target.isContentEditable);

  document.addEventListener('click', event => {
    const copyBtn = event.target.closest('.copy-btn');
    if (copyBtn) {
      event.preventDefault();
      event.stopPropagation();
      const text = copyBtn.dataset.copy || '';
      if (text && navigator.clipboard?.writeText) {
        navigator.clipboard.writeText(text).then(() => {
          const prev = copyBtn.textContent;
          copyBtn.textContent = '✓';
          copyBtn.classList.add('copied');
          setTimeout(() => { copyBtn.textContent = prev; copyBtn.classList.remove('copied'); }, 1400);
        }).catch(() => {});
      }
      return;
    }
    const secretRevealBtn = event.target.closest('.secret-reveal-btn');
    if (secretRevealBtn) {
      event.preventDefault();
      void revealSecretCard(secretRevealBtn, false);
      return;
    }
    const secretCopyBtn = event.target.closest('.secret-copy-btn');
    if (secretCopyBtn) {
      event.preventDefault();
      void revealSecretCard(secretCopyBtn, true);
      return;
    }
    const secretHideBtn = event.target.closest('.secret-hide-btn');
    if (secretHideBtn) {
      event.preventDefault();
      const slot = secretHideBtn.closest('.secret-reveal-slot');
      if (slot) hideSecretSlot(slot);
      return;
    }
    const treeBtn = event.target.closest('.tree-toggle-btn');
    if (treeBtn) {
      const section = treeBtn.closest('.document-section');
      const expand = treeBtn.dataset.treeAction === 'expand';
      if (section) {
        for (const details of section.querySelectorAll('.document-tree details')) details.open = expand;
      }
      return;
    }
    if (event.target.closest('.nav-toggle-btn')) {
      setNavOpen(!document.body.classList.contains('nav-open'));
      return;
    }
    if (event.target.closest('.cmd-palette-btn')) {
      openPalette('jump');
      return;
    }
    if (event.target.id === 'cmd-palette') {
      closePalette();
      return;
    }
    if (event.target.closest('.kbd-help-btn')) {
      const modal = document.getElementById('kbd-modal');
      setKbdModal(modal ? modal.hidden : false);
      return;
    }
    if (event.target.closest('.kbd-close') || event.target.id === 'kbd-modal') {
      setKbdModal(false);
      return;
    }
    if (!event.target.closest('.repo-switcher')) closeSwitcher(false);
  });
  document.addEventListener('keydown', event => {
    const keyLower = event.key.toLowerCase();
    const palette = document.getElementById('cmd-palette');
    const paletteOpen = palette && !palette.hidden;
    if ((event.metaKey || event.ctrlKey) && !event.altKey) {
      if (keyLower === 'k') {
        event.preventDefault();
        if (paletteOpen && paletteMode === 'commands') closePalette();
        else openPalette('commands');
        return;
      }
      if (keyLower === 'p' && !(paletteOpen && event.ctrlKey && !event.metaKey)) {
        event.preventDefault();
        if (paletteOpen && paletteMode === 'jump') closePalette();
        else openPalette('jump');
        return;
      }
    }
    if (event.key === 'Escape') {
      hidePreview();
      if (paletteOpen) { closePalette(); return; }
      const modal = document.getElementById('kbd-modal');
      if (modal && !modal.hidden) { setKbdModal(false); return; }
      if (document.body.classList.contains('nav-open')) { setNavOpen(false); return; }
      closeSwitcher(true);
      if (document.activeElement?.matches('#list-filter-q')) document.activeElement.blur();
      return;
    }
    if (event.metaKey || event.ctrlKey || event.altKey || isTypingTarget(event.target)) return;
    if (event.key === '?') {
      event.preventDefault();
      const modal = document.getElementById('kbd-modal');
      setKbdModal(modal ? modal.hidden : false);
    } else if (event.key === '/') {
      const search = document.getElementById('list-filter-q');
      if (search) { event.preventDefault(); search.focus(); search.select(); }
    } else if (event.key === 'j') {
      if (document.querySelector('#main .issue-card')) { event.preventDefault(); moveCardFocus(1); }
    } else if (event.key === 'k') {
      if (document.querySelector('#main .issue-card')) { event.preventDefault(); moveCardFocus(-1); }
    } else if (event.key === 'Enter') {
      const focusedCard = document.querySelector('#main .issue-card.kbd-focus h3 a');
      if (focusedCard) { event.preventDefault(); focusedCard.click(); }
    } else if (event.key === 'c') {
      const comment = document.getElementById('comment-body');
      if (comment) { event.preventDefault(); comment.focus(); }
    } else if (event.key === 'n') {
      const newBtn = document.querySelector('.new-issue-btn');
      if (newBtn) { event.preventDefault(); newBtn.click(); }
      else {
        const repo = metadata.dataset.repository;
        location.href = repo ? '/new?repo=' + encodeURIComponent(repo) : '/new';
      }
    }
  });

  const secretTimers = new WeakMap();
  function hideSecretSlot(slot) {
    const prevTimer = secretTimers.get(slot);
    if (prevTimer) clearTimeout(prevTimer);
    secretTimers.delete(slot);
    slot.removeAttribute('data-revealed');
    slot.replaceChildren();
    slot.hidden = true;
    const card = slot.closest('.secret-card');
    const btn = card?.querySelector('.secret-reveal-btn');
    if (btn) btn.textContent = 'Reveal';
  }
  async function revealSecretCard(button, copyOnly) {
    const card = button.closest('.secret-card');
    const slot = card?.querySelector('.secret-reveal-slot');
    const name = button.dataset.secretName || '';
    const csrf = button.dataset.csrf || '';
    if (!card || !slot || !name) return;
    if (!copyOnly && slot.dataset.revealed === 'true') {
      hideSecretSlot(slot);
      return;
    }
    const prevLabel = button.textContent;
    button.disabled = true;
    button.textContent = copyOnly ? 'Copying…' : 'Decrypting…';
    try {
      const repo = metadata.dataset.repository;
      const endpoint = repo ? '/api/secret/reveal?repo=' + encodeURIComponent(repo) : '/api/secret/reveal';
      const res = await fetch(endpoint, {
        method: 'POST',
        credentials: 'same-origin',
        headers: {'Content-Type': 'application/json'},
        body: JSON.stringify({csrf, name})
      });
      const data = await res.json().catch(() => ({}));
      if (!res.ok) throw new Error(data.error || 'Could not decrypt secret.');
      if (copyOnly) {
        if (navigator.clipboard?.writeText) {
          await navigator.clipboard.writeText(data.value || '');
        }
        button.textContent = 'Copied ✓';
        setTimeout(() => { button.textContent = prevLabel; }, 1600);
        return;
      }
      slot.replaceChildren();
      const head = document.createElement('div');
      head.className = 'secret-reveal-head';
      const note = document.createElement('span');
      note.textContent = data.encoding === 'base64url'
        ? 'Base64url · hides in 20s'
        : 'Hides in 20s';
      const hideBtn = document.createElement('button');
      hideBtn.type = 'button';
      hideBtn.className = 'btn-secondary secret-hide-btn';
      hideBtn.textContent = 'Hide';
      head.append(note, hideBtn);
      const pre = document.createElement('pre');
      pre.className = 'secret-reveal-value';
      pre.textContent = data.value || '';
      slot.append(head, pre);
      slot.dataset.revealed = 'true';
      slot.hidden = false;
      button.textContent = 'Hide';
      const prevTimer = secretTimers.get(slot);
      if (prevTimer) clearTimeout(prevTimer);
      secretTimers.set(slot, setTimeout(() => hideSecretSlot(slot), 20000));
    } catch (err) {
      slot.replaceChildren();
      const errP = document.createElement('p');
      errP.className = 'form-error';
      errP.textContent = err?.message || 'Decryption failed.';
      slot.append(errP);
      slot.dataset.revealed = 'true';
      slot.hidden = false;
      button.textContent = prevLabel;
    } finally {
      button.disabled = false;
    }
  }

  // Selection cookies are shared by tabs. Pin each page, link and form to
  // its own repository so another tab cannot redirect its reads or writes.
  function pinRepository(doc, repository, base) {
    if (!repository) return;
    for (const link of doc.querySelectorAll('a[href]')) {
      const href = link.getAttribute('href');
      if (href.startsWith('#')) continue;
      const url = new URL(href, base);
      if (url.origin === location.origin && (url.pathname === '/' || url.pathname === '/file' ||
          url.pathname === '/docs' || url.pathname === '/docs/new' || url.pathname === '/decisions' || url.pathname === '/health' ||
          url.pathname === '/secrets' || url.pathname === '/commits' || url.pathname === '/conversations' ||
          url.pathname === '/repo' || url.pathname === '/settings' || url.pathname === '/new' ||
          /^\/(issue|doc|commit|conversation)\//.test(url.pathname))) {
        url.searchParams.set('repo', repository);
        link.setAttribute('href', url.pathname + url.search + url.hash);
      }
    }
    for (const form of doc.querySelectorAll('form')) {
      const url = new URL(form.getAttribute('action') || base, base);
      if (url.origin !== location.origin) continue;
      url.searchParams.set('repo', repository);
      form.setAttribute('action', url.pathname + url.search);
    }
    for (const img of doc.querySelectorAll("img[src^='/api/file/asset']")) {
      const url = new URL(img.getAttribute('src'), base);
      if (url.origin !== location.origin) continue;
      url.searchParams.set('repo', repository);
      img.setAttribute('src', url.pathname + url.search);
    }
  }
  function pinLocation(repository) {
    const url = new URL(location.href);
    if (repository) url.searchParams.set('repo', repository);
    else url.searchParams.delete('repo');
    history.replaceState(history.state, '', url);
    pinRepository(document, repository, url.href);
  }
  function key(node) {
    if (node.nodeType !== Node.ELEMENT_NODE) return null;
    if (node.dataset.liveKey) return 'key:' + node.dataset.liveKey;
    if (node.id) return 'id:' + node.id;
    if (node.matches('a[href]')) return 'link:' + node.getAttribute('href');
    if (node.matches('input[name]')) return 'input:' + node.type + ':' + node.name;
    return null;
  }
  const compatible = (left, right) => left.nodeType === right.nodeType &&
    (left.nodeType !== Node.ELEMENT_NODE ||
      (left.localName === right.localName && left.namespaceURI === right.namespaceURI));
  const editable = node => node.matches('textarea, input:not([type=hidden]), select') && node.closest('form');
  // Cards and comments touched by a refresh are briefly highlighted.
  const changed = new Set();
  const highlighted = node => node.nodeType === Node.ELEMENT_NODE && node.matches('.issue-card, .comment');
  function patch(current, incoming) {
    if (current.isEqualNode(incoming)) return;
    if (highlighted(current)) changed.add(current);
    if (current.nodeType !== Node.ELEMENT_NODE) {
      current.nodeValue = incoming.nodeValue;
      return;
    }
    // Preserve mounted unified CodeMirror 6 editors across live SSE patches;
    // deliver the incoming bootstrap payload so the editor can 3-way merge cleanly.
    if (current.matches('[data-gremlin-outline]')) {
      return;
    }
    if (current.matches('.secret-reveal-slot[data-revealed="true"]')) {
      return;
    }
    if (current.matches('[data-gremlin-editor]')) {
      const nextBoot = incoming.querySelector('script.editor-bootstrap[type="application/json"]');
      if (nextBoot) {
        try {
          const payload = JSON.parse(nextBoot.textContent || '{}');
          window.dispatchEvent(new CustomEvent('gremlin:editor-incoming', {
            detail: {host: current, payload}
          }));
        } catch {}
      }
      return;
    }
    const keepAttribute = name =>
      (current.matches('details') && name === 'open') ||
      (current.matches('#kbd-modal') && name === 'hidden') ||
      (current.matches('#cmd-palette') && name === 'hidden') ||
      (current.matches('#hover-preview') && (name === 'hidden' || name === 'style')) ||
      (current.matches('textarea') && name === 'style') ||
      (current.matches('input[type=hidden][name=action_id]') && name === 'value');
    const value = editable(current) ? current.value : undefined;
    for (const attribute of [...current.attributes]) {
      if (!keepAttribute(attribute.name) && !incoming.hasAttribute(attribute.name)) current.removeAttribute(attribute.name);
    }
    for (const attribute of incoming.attributes) {
      if (!keepAttribute(attribute.name) && current.getAttribute(attribute.name) !== attribute.value) {
        current.setAttribute(attribute.name, attribute.value);
      }
    }
    // Browser-owned textarea state includes the draft, caret, IME composition,
    // undo stack and manual size; never rewrite it from the empty template.
    // Also preserve an open quick-jump palette across SSE refreshes.
    if ((!current.matches('textarea') || !editable(current)) &&
        !(current.matches('#cmd-palette') && !current.hidden)) patchChildren(current, incoming);
    if (value !== undefined && current.value !== value) current.value = value;
    if (current.matches('input[type=checkbox]:disabled')) current.checked = incoming.checked;
  }
  function retainDraft(node) {
    if (node.nodeType === Node.ELEMENT_NODE && node.matches('[data-gremlin-portal]')) {
      return true;
    }
    if (node.nodeType !== Node.ELEMENT_NODE || !node.matches('form, .issue-actions, .reject-disclosure') ||
        ![...node.querySelectorAll('textarea')].some(input => input.value.trim())) return false;
    for (const button of node.querySelectorAll('button')) button.disabled = true;
    if (!node.querySelector('.retained-draft')) {
      const notice = document.createElement('p');
      notice.className = 'retained-draft';
      notice.textContent = 'This issue changed. Your draft is kept here, but this response can no longer be submitted.';
      node.append(notice);
    }
    return true;
  }
  function patchChildren(current, incoming) {
    const keyed = new Map();
    for (const child of current.childNodes) {
      const id = key(child);
      if (id && !keyed.has(id)) keyed.set(id, child);
    }
    const used = new Set();
    let cursor = current.firstChild;
    for (const next of incoming.childNodes) {
      const id = key(next);
      let child = id ? keyed.get(id) : cursor;
      if (!child || used.has(child) || !compatible(child, next) || (!id && key(child))) child = null;
      if (child) {
        if (child !== cursor) current.insertBefore(child, cursor);
        patch(child, next);
      } else {
        child = document.importNode(next, true);
        current.insertBefore(child, cursor);
        if (highlighted(child)) changed.add(child);
      }
      used.add(child);
      cursor = child.nextSibling;
    }
    while (cursor) {
      const next = cursor.nextSibling;
      if (!retainDraft(cursor)) current.removeChild(cursor);
      cursor = next;
    }
  }
  function highlight(nodes) {
    for (const node of nodes) {
      if (!node.isConnected) continue;
      node.classList.remove('live-changed');
      void node.offsetWidth; // Restart the animation for a repeated change.
      node.classList.add('live-changed');
      setTimeout(() => node.classList.remove('live-changed'), 2500);
    }
  }
  // Global Cmd+P (Quick Jump) and Cmd+K (Commands & Shortcuts) palette.
  let paletteTimer, paletteCtrl, paletteItems = [], paletteIndex = 0, palettePrevFocus = null, paletteMode = 'jump';

  function buildCommandItems() {
    const items = [];
    items.push({kind: 'action', id: 'new', title: 'Create new issue', subtitle: 'Issues', shortcut: 'n', href: '/new'});
    items.push({kind: 'action', id: 'new-doc', title: 'Create new document', subtitle: 'Documents', href: '/docs/new'});
    if (window.GremlinEditor?.hasSaveableEditor?.()) {
      items.push({kind: 'action', id: 'editor-save', title: 'Save current document', subtitle: 'Editor', shortcut: '⌘S', run: () => void window.GremlinEditor?.saveActive?.()});
    }
    if (window.GremlinEditor?.hasActiveEditor?.()) {
      items.push({kind: 'action', id: 'editor-mode', title: 'Toggle Live Preview / Source mode', subtitle: 'Editor', shortcut: '⌘E', run: () => window.GremlinEditor?.toggleMode?.()});
      items.push({kind: 'action', id: 'editor-zen', title: 'Toggle Focus / Zen mode', subtitle: 'Editor', shortcut: '⌘⇧F', run: () => window.GremlinEditor?.toggleZen?.()});
    }
    if (window.GremlinEditor?.hasTaskList?.()) {
      items.push({kind: 'action', id: 'editor-sort-tasks', title: 'Sort completed tasks to bottom', subtitle: 'Editor', run: () => window.GremlinEditor?.sortTasks?.()});
    }
    if (document.getElementById('list-filter-q')) {
      items.push({kind: 'action', id: 'filter', title: 'Focus filter input', subtitle: 'List', shortcut: '/', run: () => { const s = document.getElementById('list-filter-q'); if (s) { s.focus(); s.select(); } }});
    }
    if (document.getElementById('comment-body')) {
      items.push({kind: 'action', id: 'comment', title: 'Focus comment box', subtitle: 'Issue', shortcut: 'c', run: () => document.getElementById('comment-body')?.focus()});
    }
    const headerCopy = document.querySelector('.record-header .copy-btn');
    if (headerCopy) {
      items.push({kind: 'action', id: 'copy', title: headerCopy.title || 'Copy ID / path', subtitle: headerCopy.dataset.copy || '', run: () => headerCopy.click()});
    }
    items.push({kind: 'action', id: 'theme', title: dark() ? 'Switch to light theme' : 'Switch to dark theme', subtitle: 'Appearance', run: () => document.querySelector('.theme-toggle')?.click()});
    items.push({kind: 'action', id: 'repo-switch', title: 'Switch watched repository', subtitle: 'Workspace', run: () => { const sw = document.querySelector('.repo-switcher'); if (sw) { sw.open = true; sw.querySelector('summary')?.focus(); } }});
    items.push({kind: 'nav', id: 'nav-open', title: 'Open work', subtitle: 'Issues', href: '/'});
    items.push({kind: 'nav', id: 'nav-decisions', title: 'Decisions', subtitle: 'Issues', href: '/decisions'});
    items.push({kind: 'nav', id: 'nav-backlog', title: 'Backlog', subtitle: 'Issues', href: '/?view=backlog'});
    items.push({kind: 'nav', id: 'nav-all', title: 'All issues', subtitle: 'Issues', href: '/?view=all'});
    items.push({kind: 'nav', id: 'nav-archived', title: 'Archived', subtitle: 'Issues', href: '/?view=archived'});
    items.push({kind: 'nav', id: 'nav-health', title: 'Dependency health', subtitle: 'Issues', href: '/health'});
    items.push({kind: 'nav', id: 'nav-docs', title: 'Documents', subtitle: 'Knowledge', href: '/docs'});
    items.push({kind: 'nav', id: 'nav-secrets', title: 'Secrets', subtitle: 'Credentials', href: '/secrets'});
    items.push({kind: 'nav', id: 'nav-commits', title: 'Commits', subtitle: 'Git history', href: '/commits'});
    items.push({kind: 'nav', id: 'nav-conversations', title: 'Agent conversations', subtitle: 'Transcripts', href: '/conversations'});
    items.push({kind: 'nav', id: 'nav-repo', title: 'Settings & trust', subtitle: 'Configuration', href: '/repo'});
    if (document.querySelector('#main .issue-card')) {
      items.push({kind: 'shortcut', id: 'kbd-jk', title: 'Move selection down / up in issue list', subtitle: 'Keyboard shortcut', shortcut: 'j / k', run: () => moveCardFocus(1)});
      items.push({kind: 'shortcut', id: 'kbd-enter', title: 'Open selected issue', subtitle: 'Keyboard shortcut', shortcut: 'Enter', run: () => document.querySelector('#main .issue-card.kbd-focus h3 a')?.click()});
    }
    items.push({kind: 'shortcut', id: 'kbd-help', title: 'Show keyboard shortcuts cheatsheet', subtitle: 'All shortcuts', shortcut: '?', run: () => setKbdModal(true)});
    return items;
  }

  function filterCommands(query) {
    const terms = query.trim().toLowerCase().split(/\s+/).filter(Boolean);
    const all = buildCommandItems();
    if (!terms.length) return all;
    return all.filter(item => {
      const hay = ((item.title || '') + ' ' + (item.subtitle || '') + ' ' + (item.shortcut || '')).toLowerCase();
      return terms.every(t => hay.includes(t));
    });
  }

  function openPalette(mode) {
    const palette = document.getElementById('cmd-palette');
    const input = document.getElementById('cmd-palette-input');
    if (!palette || !input) return;
    hidePreview();
    paletteMode = mode === 'commands' ? 'commands' : 'jump';
    if (palette.hidden) palettePrevFocus = document.activeElement;
    palette.hidden = false;
    input.value = '';
    input.placeholder = paletteMode === 'commands'
      ? 'Type a command or shortcut… (or press ⌘P to quick-jump)'
      : 'Jump to issue, doc, file, tag, or commit… (type > for commands)';
    paletteIndex = 0;
    input.focus();
    if (paletteMode === 'commands') renderPaletteResults(filterCommands(''), '');
    else void fetchPaletteResults('');
  }

  function closePalette() {
    const palette = document.getElementById('cmd-palette');
    if (!palette || palette.hidden) return;
    clearTimeout(paletteTimer);
    paletteCtrl?.abort();
    paletteCtrl = undefined;
    palette.hidden = true;
    if (palettePrevFocus?.isConnected) palettePrevFocus.focus({preventScroll: true});
    palettePrevFocus = null;
  }

  function paletteHref(rawHref) {
    const repo = metadata.dataset.repository;
    if (!repo) return rawHref;
    const url = new URL(rawHref, location.href);
    url.searchParams.set('repo', repo);
    return url.pathname + url.search + url.hash;
  }

  function runPaletteItem(item, newTab) {
    if (!item) return;
    if (typeof item.run === 'function') {
      const runFn = item.run;
      closePalette();
      runFn();
      return;
    }
    if (!item.href) return;
    const dest = paletteHref(item.href);
    if (newTab) {
      window.open(dest, '_blank', 'noopener');
      closePalette();
    } else {
      closePalette();
      location.href = dest;
    }
  }

  function renderPaletteResults(items, query) {
    const list = document.getElementById('cmd-palette-results');
    if (!list) return;
    paletteItems = items;
    paletteIndex = items.length ? Math.min(paletteIndex, items.length - 1) : 0;
    list.replaceChildren();
    if (!items.length) {
      const li = document.createElement('li');
      li.className = 'cmd-palette-empty';
      li.textContent = paletteMode === 'commands'
        ? 'No matching commands or shortcuts.'
        : (query ? 'No matching issues, documents, files, tags, or commits.' : 'Type to search issues, documents, files, tags, or commits.');
      list.append(li);
      return;
    }
    const kindLabels = {doc: 'Doc', file: 'File', commit: 'Commit', tag: 'Tag', issue: 'Issue', action: 'Action', nav: 'View', shortcut: 'Key'};
    items.forEach((item, idx) => {
      const li = document.createElement('li');
      li.className = 'cmd-palette-item' + (idx === paletteIndex ? ' active' : '');
      li.setAttribute('role', 'option');
      li.setAttribute('aria-selected', idx === paletteIndex ? 'true' : 'false');
      const a = document.createElement('a');
      a.href = item.href ? paletteHref(item.href) : '#';
      a.addEventListener('mouseenter', () => setPaletteIndex(idx, false));
      a.addEventListener('click', event => {
        if (typeof item.run === 'function') {
          event.preventDefault();
          runPaletteItem(item, false);
        }
      });
      const badge = document.createElement('span');
      if (item.kind === 'issue' && item.status_label) {
        badge.className = 'status status-' + (item.status_class || 'backlog');
        badge.textContent = item.status_label;
      } else {
        badge.className = 'cmd-palette-kind kind-' + (item.kind || 'doc');
        badge.textContent = kindLabels[item.kind] || 'Item';
      }
      const main = document.createElement('span');
      main.className = 'cmd-palette-main';
      const title = document.createElement('span');
      title.className = 'cmd-palette-title';
      title.textContent = item.title || item.id;
      main.append(title);
      if (item.subtitle && !(item.kind === 'issue' && item.status_label && item.subtitle === item.status_label)) {
        const sub = document.createElement('span');
        sub.className = 'cmd-palette-sub';
        sub.textContent = item.subtitle;
        main.append(sub);
      }
      if (item.shortcut) {
        const kbd = document.createElement('kbd');
        kbd.className = 'cmd-palette-code';
        kbd.textContent = item.shortcut;
        a.append(badge, main, kbd);
      } else {
        const code = document.createElement('code');
        code.className = 'cmd-palette-code';
        code.textContent = item.short_id || '';
        a.append(badge, main, code);
      }
      li.append(a);
      list.append(li);
    });
  }

  function setPaletteIndex(nextIdx, scroll) {
    const list = document.getElementById('cmd-palette-results');
    if (!list || !paletteItems.length) return;
    paletteIndex = (nextIdx + paletteItems.length) % paletteItems.length;
    const rows = [...list.querySelectorAll('.cmd-palette-item')];
    rows.forEach((row, i) => {
      row.classList.toggle('active', i === paletteIndex);
      row.setAttribute('aria-selected', i === paletteIndex ? 'true' : 'false');
    });
    if (scroll && rows[paletteIndex]) rows[paletteIndex].scrollIntoView({block: 'nearest'});
  }

  async function fetchPaletteResults(query) {
    paletteCtrl?.abort();
    paletteCtrl = new AbortController();
    const params = new URLSearchParams({q: query});
    if (metadata.dataset.repository) params.set('repo', metadata.dataset.repository);
    try {
      const res = await fetch('/api/search?' + params, {credentials: 'same-origin', signal: paletteCtrl.signal});
      if (!res.ok) return;
      const data = await res.json();
      const input = document.getElementById('cmd-palette-input');
      if (!input || paletteMode !== 'jump' || input.value.trim() !== query.trim()) return;
      paletteIndex = 0;
      renderPaletteResults(data.results || [], query);
    } catch {
      // Aborted or offline
    }
  }

  document.addEventListener('input', event => {
    if (event.target.id !== 'cmd-palette-input') return;
    const q = event.target.value;
    clearTimeout(paletteTimer);
    if (paletteMode === 'commands' || q.startsWith('>')) {
      const cmdQ = q.startsWith('>') ? q.slice(1) : q;
      paletteIndex = 0;
      renderPaletteResults(filterCommands(cmdQ), cmdQ);
      return;
    }
    paletteTimer = setTimeout(() => void fetchPaletteResults(q), 80);
  });

  document.addEventListener('keydown', event => {
    if (event.target.id !== 'cmd-palette-input') return;
    if (event.key === 'ArrowDown' || (event.ctrlKey && event.key.toLowerCase() === 'n')) {
      event.preventDefault();
      setPaletteIndex(paletteIndex + 1, true);
    } else if (event.key === 'ArrowUp' || (event.ctrlKey && event.key.toLowerCase() === 'p')) {
      event.preventDefault();
      setPaletteIndex(paletteIndex - 1, true);
    } else if (event.key === 'Enter') {
      const active = paletteItems[paletteIndex];
      if (!active) return;
      event.preventDefault();
      runPaletteItem(active, event.metaKey || event.ctrlKey);
    }
  });

  // Hover preview cards for Gremlin issue/doc/commit/file links and tags.
  const previewCache = new Map();
  let previewShowTimer, previewHideTimer, previewAnchor, previewFetchCtrl;
  const previewEl = () => document.getElementById('hover-preview');

  const PREVIEW_ANCHOR_SELECTOR = 'a[href], [data-href]';

  function previewTargetFor(link) {
    if (!link || !link.matches(PREVIEW_ANCHOR_SELECTOR)) return null;
    if (link.closest('.nav-link, .nav-rail, .sidebar-doc-tree, .breadcrumb, .repo-switcher, .issue-card h3, .jump-bar, .hover-preview, .cmd-palette')) return null;
    const rawHref = link.getAttribute('href') || link.getAttribute('data-href');
    if (!rawHref) return null;
    let url;
    try { url = new URL(rawHref, location.href); } catch { return null; }
    if (url.origin !== location.origin) return null;
    // Tag pills & sidebar tag filters
    if (link.matches('.tag-pill, .tag-filter')) {
      const tag = url.searchParams.get('tag');
      if (tag) return {kind: 'tag', id: tag, repo: url.searchParams.get('repo') || metadata.dataset.repository || ''};
      return null;
    }
    const repo = url.searchParams.get('repo') || metadata.dataset.repository || '';
    const samePage = url.pathname === location.pathname && (url.pathname !== '/file' || url.searchParams.get('path') === new URL(location.href).searchParams.get('path'));
    if (samePage) return null;
    const issueMatch = url.pathname.match(/^\/issue\/([^/]+)$/);
    if (issueMatch) return {kind: 'issue', id: decodeURIComponent(issueMatch[1]), repo};
    const docMatch = url.pathname.match(/^\/doc\/([^/]+)$/);
    if (docMatch) return {kind: 'doc', id: decodeURIComponent(docMatch[1]), repo};
    const commitMatch = url.pathname.match(/^\/commit\/([^/]+)$/);
    if (commitMatch) return {kind: 'commit', id: decodeURIComponent(commitMatch[1]), repo};
    if (url.pathname === '/file' && url.searchParams.get('path') && !url.searchParams.get('ref') && !url.searchParams.get('worktree')) {
      return {kind: 'file', id: url.searchParams.get('path'), repo};
    }
    return null;
  }

  function restoreAnchorTitle(anchor) {
    if (anchor && anchor.dataset.savedTitle !== undefined) {
      anchor.setAttribute('title', anchor.dataset.savedTitle);
      delete anchor.dataset.savedTitle;
    }
  }

  function hidePreview() {
    clearTimeout(previewShowTimer);
    clearTimeout(previewHideTimer);
    previewFetchCtrl?.abort();
    previewFetchCtrl = undefined;
    restoreAnchorTitle(previewAnchor);
    previewAnchor = null;
    const el = previewEl();
    if (el) el.hidden = true;
  }

  function elText(tag, className, text) {
    const node = document.createElement(tag);
    if (className) node.className = className;
    if (text !== undefined && text !== null) node.textContent = text;
    return node;
  }

  function renderPreviewContent(el, data) {
    el.replaceChildren();
    const head = elText('div', 'hover-preview-head');
    if (data.kind === 'issue') {
      if (data.status_label) head.append(elText('span', 'status status-' + (data.status_class || 'backlog'), data.status_label));
      if (data.archived) head.append(elText('span', 'status status-archived', 'Archived'));
      if (data.short_id) head.append(elText('code', '', data.short_id));
      if (data.updated_at) head.append(elText('span', '', data.updated_at));
      el.append(head);
      el.append(elText('p', 'hover-preview-title', data.title || data.id));
      if (data.excerpt) el.append(elText('p', 'hover-preview-excerpt', data.excerpt));
      const meta = elText('div', 'hover-preview-meta');
      for (const claim of (data.claims || [])) {
        const chip = elText('span', 'card-chip chip-claim');
        chip.append(elText('span', 'claim-dot'), document.createTextNode(claim));
        meta.append(chip);
      }
      for (const tag of (data.tags || []).slice(0, 5)) meta.append(elText('span', 'tag-pill', tag));
      if (meta.childNodes.length) el.append(meta);
    } else if (data.kind === 'doc') {
      head.append(elText('span', 'hover-preview-eyebrow', 'Project memory'));
      if (data.short_id) head.append(elText('code', '', data.short_id));
      if (data.updated_at) head.append(elText('span', '', data.updated_at));
      el.append(head);
      el.append(elText('p', 'hover-preview-title', data.title || data.path));
      if (data.path) el.append(elText('p', 'hover-preview-path', data.path));
      if (data.excerpt) el.append(elText('p', 'hover-preview-excerpt', data.excerpt));
    } else if (data.kind === 'commit') {
      head.append(elText('span', 'hover-preview-eyebrow', 'Commit'));
      if (data.short_id) head.append(elText('code', '', data.short_id));
      if (data.date) head.append(elText('span', '', data.date));
      el.append(head);
      el.append(elText('p', 'hover-preview-title', data.title || data.short_id));
      if (data.author) el.append(elText('p', 'hover-preview-path', 'by ' + data.author));
      if (data.excerpt) el.append(elText('p', 'hover-preview-excerpt', data.excerpt));
    } else if (data.kind === 'file') {
      const label = data.missing ? 'Not in checkout' : (data.gitignored ? 'Local file (gitignored)' : 'Repository file');
      head.append(elText('span', 'hover-preview-eyebrow', label));
      el.append(head);
      el.append(elText('p', 'hover-preview-title', data.title || data.path));
      if (data.path) el.append(elText('p', 'hover-preview-path', data.path));
      if (data.excerpt) el.append(elText('p', 'hover-preview-excerpt', data.excerpt));
    } else if (data.kind === 'tag') {
      head.append(elText('span', 'hover-preview-eyebrow', 'Tag'));
      const counts = (data.open_count ?? 0) + ' open' + (data.total_count > data.open_count ? ' · ' + data.total_count + ' total' : '');
      head.append(elText('span', '', counts));
      el.append(head);
      el.append(elText('p', 'hover-preview-title', '#' + (data.title || data.id)));
      if (data.issues && data.issues.length) {
        const list = elText('ul', 'hover-preview-list');
        for (const item of data.issues) {
          const li = document.createElement('li');
          li.append(elText('span', 'status status-' + (item.status_class || 'backlog'), item.status_label || item.status));
          li.append(elText('span', '', item.title || item.short_id));
          list.append(li);
        }
        el.append(list);
      } else {
        el.append(elText('p', 'hover-preview-excerpt', 'No active issues with this tag.'));
      }
    }
  }

  function positionPreview(el, anchor) {
    el.style.left = '-9999px';
    el.style.top = '-9999px';
    el.hidden = false;
    const box = anchor.getBoundingClientRect();
    const card = el.getBoundingClientRect();
    const margin = 12;
    let left = box.left;
    if (left + card.width > window.innerWidth - margin) left = window.innerWidth - card.width - margin;
    if (left < margin) left = margin;
    let top = box.bottom + 8;
    if (top + card.height > window.innerHeight - margin && box.top - card.height - 8 >= margin) {
      top = box.top - card.height - 8;
    }
    el.style.left = Math.round(left) + 'px';
    el.style.top = Math.round(top) + 'px';
  }

  async function showPreview(anchor, target) {
    const el = previewEl();
    if (!el || !anchor.isConnected) return;
    const cacheKey = target.repo + '|' + target.kind + '|' + target.id;
    let data = previewCache.get(cacheKey);
    if (!data) {
      previewFetchCtrl?.abort();
      previewFetchCtrl = new AbortController();
      const params = new URLSearchParams({kind: target.kind, id: target.id});
      if (target.repo) params.set('repo', target.repo);
      try {
        const res = await fetch('/api/preview?' + params, {credentials: 'same-origin', signal: previewFetchCtrl.signal});
        if (!res.ok) return;
        data = await res.json();
        previewCache.set(cacheKey, data);
      } catch {
        return;
      }
    }
    if (previewAnchor !== anchor || !anchor.isConnected) return;
    if (anchor.hasAttribute('title')) {
      anchor.dataset.savedTitle = anchor.getAttribute('title');
      anchor.removeAttribute('title');
    }
    renderPreviewContent(el, data);
    positionPreview(el, anchor);
  }

  document.addEventListener('mouseover', event => {
    const el = previewEl();
    if (el && event.target.closest('#hover-preview')) {
      clearTimeout(previewHideTimer);
      return;
    }
    const link = event.target.closest(PREVIEW_ANCHOR_SELECTOR);
    const target = previewTargetFor(link);
    if (!target) return;
    clearTimeout(previewHideTimer);
    if (previewAnchor === link && el && !el.hidden) return;
    restoreAnchorTitle(previewAnchor);
    previewAnchor = link;
    clearTimeout(previewShowTimer);
    previewShowTimer = setTimeout(() => void showPreview(link, target), 200);
  });

  document.addEventListener('mouseout', event => {
    const fromLink = event.target.closest(PREVIEW_ANCHOR_SELECTOR);
    const fromCard = event.target.closest('#hover-preview');
    if (!fromLink && !fromCard) return;
    const to = event.relatedTarget;
    if (to && (to.closest?.('#hover-preview') || (previewAnchor && to.closest?.(PREVIEW_ANCHOR_SELECTOR) === previewAnchor))) return;
    clearTimeout(previewShowTimer);
    clearTimeout(previewHideTimer);
    previewHideTimer = setTimeout(hidePreview, 180);
  });

  window.addEventListener('scroll', hidePreview, {passive: true});
  document.addEventListener('click', hidePreview, true);

  function refreshPage(incoming, quiet) {
    hidePreview();
    previewCache.clear();
    changed.clear();
    const focused = document.activeElement;
    const caret = focused && typeof focused.selectionStart === 'number'
      ? [focused.selectionStart, focused.selectionEnd, focused.selectionDirection] : null;
    const scroll = [...document.querySelectorAll('.sidebar, textarea, pre, .table-scroll')]
      .map(node => [node, node.scrollLeft, node.scrollTop]);
    const x = window.scrollX, y = window.scrollY;
    const anchor = [...document.querySelectorAll('#main .issue-card, #main .ged-host, #main .markdown > *, #main .record-header, #main .detail-section')]
      .find(node => { const box = node.getBoundingClientRect(); return box.bottom > 80 && box.top < innerHeight; });
    const top = anchor?.getBoundingClientRect().top;
    patchChildren(document.body, incoming.body);
    window.GremlinEditor?.mountAll();
    document.title = incoming.title;
    syncTheme();
    if (focused?.isConnected && document.activeElement !== focused) focused.focus({preventScroll: true});
    if (caret && focused.isConnected &&
        (focused.selectionStart !== caret[0] || focused.selectionEnd !== caret[1] || focused.selectionDirection !== caret[2])) {
      focused.setSelectionRange(...caret);
    }
    for (const [node, left, top] of scroll) {
      if (node.isConnected) { node.scrollLeft = left; node.scrollTop = top; }
    }
    const offset = anchor?.isConnected ? anchor.getBoundingClientRect().top - top : 0;
    window.scrollTo({left: x, top: y + offset, behavior: 'instant'});
    if (!quiet) highlight(changed);
    changed.clear();
  }

  let source, timer, controller, quietAddress, filterTimer;
  let pending = false, updating = false, paused = false, retryDelay = 1000;
  // Filter while typing. The address carries the query, so live refreshes,
  // reloads and the no-JavaScript form submission all show the same listing.
  function applyFilter(field) {
    clearTimeout(filterTimer);
    const url = new URL(location.href);
    const value = field.value.trim();
    if (value) url.searchParams.set('q', value);
    else url.searchParams.delete('q');
    if (url.href === location.href) return;
    history.replaceState(history.state, '', url);
    quietAddress = url.href;
    scheduleUpdate();
  }
  document.addEventListener('input', event => {
    const field = event.target.closest('.list-filter input[name=q]');
    if (!field) return;
    clearTimeout(filterTimer);
    filterTimer = setTimeout(() => applyFilter(field), 180);
  });
  document.addEventListener('submit', event => {
    const field = event.target.closest('.list-filter')?.querySelector('input[name=q]');
    if (!field) return;
    event.preventDefault();
    applyFilter(field);
  });
  function liveStatus(connected) {
    const indicator = document.querySelector('.live-indicator');
    if (!indicator) return;
    indicator.dataset.state = connected ? 'connected' : 'reconnecting';
    indicator.title = connected ? 'Local changes update in place.' : 'Connection interrupted; retrying without discarding this page.';
    const label = indicator.querySelector('.live-label');
    if (label) label.textContent = connected ? 'Local live view' : 'Reconnecting…';
  }
  function connect() {
    source?.close();
    if (paused) return;
    const params = new URLSearchParams({since: metadata.dataset.revision});
    if (metadata.dataset.repository) params.set('repo', metadata.dataset.repository);
    source = new EventSource('/events?' + params);
    source.addEventListener('open', () => liveStatus(!pending));
    source.addEventListener('error', () => liveStatus(false));
    source.addEventListener('change', scheduleUpdate);
  }
  function scheduleUpdate() {
    pending = true;
    if (!paused && !updating && !timer) void update();
  }
  async function update() {
    updating = true;
    try {
      while (pending && !paused) {
        pending = false;
        const address = location.href;
        controller = new AbortController();
        const response = await fetch(address, {cache: 'no-store', credentials: 'same-origin', signal: controller.signal});
        if (!response.ok && response.status !== 404) throw new Error('Page refresh failed');
        const incoming = new DOMParser().parseFromString(await response.text(), 'text/html');
        const next = incoming.querySelector('script[data-revision]');
        if (!next) throw new Error('Not a Gremlin page');
        if (paused) return;
        // The filter changed the address mid-request; fetch the new one.
        if (address !== location.href) { pending = true; continue; }
        const repository = next.dataset.repository;
        pinRepository(incoming, repository, address);
        refreshPage(incoming, address === quietAddress);
        if (address === quietAddress) quietAddress = undefined;
        const changedRepository = repository !== metadata.dataset.repository;
        metadata.dataset.revision = next.dataset.revision;
        metadata.dataset.repository = repository;
        pinLocation(repository);
        window.dispatchEvent(new CustomEvent('gremlin:sse-change', {
          detail: {revision: next.dataset.revision, repository}
        }));
        if (changedRepository) connect();
        retryDelay = 1000;
        liveStatus(true);
      }
    } catch (error) {
      if (paused) return;
      pending = true;
      liveStatus(false);
      timer = setTimeout(() => { timer = undefined; void update(); }, retryDelay);
      retryDelay = Math.min(retryDelay * 2, 30000);
    } finally {
      updating = false;
    }
  }
  window.addEventListener('pagehide', () => {
    paused = true;
    source?.close();
    controller?.abort();
    clearTimeout(timer);
    timer = undefined;
  });
  window.addEventListener('pageshow', event => {
    if (!event.persisted) return;
    paused = false;
    connect();
    scheduleUpdate();
  });
  function scrollActiveSidebarItemIntoView() {
    const sidebar = document.querySelector('.sidebar');
    if (!sidebar || sidebar.scrollHeight <= sidebar.clientHeight + 2) return;
    const active = sidebar.querySelector('.sidebar-doc-tree [aria-current="page"]') || sidebar.querySelector('[aria-current="page"]');
    if (!active) return;
    const sbRect = sidebar.getBoundingClientRect();
    const elRect = active.getBoundingClientRect();
    const relTop = elRect.top - sbRect.top + sidebar.scrollTop;
    const relBottom = relTop + elRect.height;
    const margin = Math.min(48, sidebar.clientHeight * 0.2);
    if (relTop < sidebar.scrollTop + margin || relBottom > sidebar.scrollTop + sidebar.clientHeight - margin) {
      sidebar.scrollTop = Math.max(0, Math.min(sidebar.scrollHeight - sidebar.clientHeight, relTop - sidebar.clientHeight * 0.35 + elRect.height / 2));
    }
  }
  pinLocation(metadata.dataset.repository);
  syncTheme();
  scrollActiveSidebarItemIntoView();
  connect();
})();
