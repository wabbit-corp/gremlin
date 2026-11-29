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
    if (event.key === 'Escape') {
      hidePreview();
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

  // Selection cookies are shared by tabs. Pin each page, link and form to
  // its own repository so another tab cannot redirect its reads or writes.
  function pinRepository(doc, repository, base) {
    if (!repository) return;
    for (const link of doc.querySelectorAll('a[href]')) {
      const href = link.getAttribute('href');
      if (href.startsWith('#')) continue;
      const url = new URL(href, base);
      if (url.origin === location.origin && (url.pathname === '/' || url.pathname === '/file' ||
          url.pathname === '/docs' || url.pathname === '/decisions' || url.pathname === '/health' ||
          url.pathname === '/repo' || url.pathname === '/new' || /^\/(issue|doc|commit)\//.test(url.pathname))) {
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
    const keepAttribute = name =>
      (current.matches('details') && name === 'open') ||
      (current.matches('#kbd-modal') && name === 'hidden') ||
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
    if (!current.matches('textarea') || !editable(current)) patchChildren(current, incoming);
    if (value !== undefined && current.value !== value) current.value = value;
    if (current.matches('input[type=checkbox]:disabled')) current.checked = incoming.checked;
  }
  function retainDraft(node) {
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
  // Hover preview cards for Gremlin issue/doc/commit/file links and tags.
  const previewCache = new Map();
  let previewShowTimer, previewHideTimer, previewAnchor, previewFetchCtrl;
  const previewEl = () => document.getElementById('hover-preview');

  function previewTargetFor(link) {
    if (!link || !link.matches('a[href]')) return null;
    if (link.closest('.nav-link, .breadcrumb, .repo-switcher, .issue-card h3, .jump-bar, .hover-preview')) return null;
    let url;
    try { url = new URL(link.getAttribute('href'), location.href); } catch { return null; }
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
    const link = event.target.closest('a[href]');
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
    const fromLink = event.target.closest('a[href]');
    const fromCard = event.target.closest('#hover-preview');
    if (!fromLink && !fromCard) return;
    const to = event.relatedTarget;
    if (to && (to.closest?.('#hover-preview') || (previewAnchor && to.closest?.('a[href]') === previewAnchor))) return;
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
    const anchor = [...document.querySelectorAll('#main .issue-card, #main .markdown > *, #main .record-header, #main .detail-section')]
      .find(node => { const box = node.getBoundingClientRect(); return box.bottom > 80 && box.top < innerHeight; });
    const top = anchor?.getBoundingClientRect().top;
    patchChildren(document.body, incoming.body);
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
        if (!response.ok) throw new Error('Page refresh failed');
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
  pinLocation(metadata.dataset.repository);
  syncTheme();
  connect();
})();
