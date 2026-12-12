import { EditorView } from '@codemirror/view';
import { renderLocalGraphCard, renderUnlinkedMentionsCard } from './local-graph.js';
import { findYamlFrontmatterRange, scanFencedCodeBlocks } from './markdown-structure.js';

/**
 * Extracts ATX headings (`#`..`####`) from a CodeMirror `Text` document,
 * skipping leading YAML frontmatter and fenced code blocks cleanly.
 */
export function extractHeadingsFromDoc(doc) {
  const headings = [];
  const fm = findYamlFrontmatterRange(doc);
  const fences = scanFencedCodeBlocks(doc, fm);
  const startLn = fm ? fm.endLine + 1 : 1;

  for (let ln = startLn; ln <= doc.lines; ln += 1) {
    if (fences.some((b) => ln >= b.startLine && ln <= b.endLine)) continue;
    const line = doc.line(ln);
    const hm = line.text.match(/^(#{1,4})\s+(.+?)\s*#*\s*$/);
    if (hm) {
      const cleanTitle = hm[2]
        .replace(/\[([^\]]+)\]\([^)]+\)/g, '$1')
        .replace(/[*_`~]/g, '')
        .trim();
      if (cleanTitle) {
        headings.push({
          level: hm[1].length,
          text: cleanTitle,
          lineNumber: ln,
          from: line.from,
        });
      }
    }
  }
  return headings;
}

/**
 * Attaches a sticky live-updating right-hand outline rail (`ON THIS PAGE`)
 * synced directly with CodeMirror 6 headings and scroll position.
 */
export function createOutlineRailController(host, view, cfg = {}, callbacks = {}) {
  const layout = host.closest('.doc-layout');
  const rail = layout ? layout.querySelector('[data-gremlin-outline]') : null;
  if (!rail) return { update: () => {}, destroy: () => {} };

  let headings = [];
  let buttons = [];
  let lastActiveIdx = -1;
  let railHovered = false;
  let updateTimer = null;
  let scrollRaf = null;
  let mobileGraphEl = null;

  const onRailEnter = () => {
    railHovered = true;
  };
  const onRailLeave = () => {
    railHovered = false;
  };
  rail.addEventListener('mouseenter', onRailEnter);
  rail.addEventListener('mouseleave', onRailLeave);
  let localGraph = cfg.localGraph || null;
  let unlinkedList = Array.isArray(cfg.unlinkedMentions) ? [...cfg.unlinkedMentions] : [];
  const reviewsCtrl = callbacks.reviewsCtrl || null;

  const hasGraph = () =>
    Boolean(localGraph && Array.isArray(localGraph.neighbors) && localGraph.neighbors.length > 0);

  const renderMobilePanels = () => {
    if (mobileGraphEl) {
      mobileGraphEl.remove();
      mobileGraphEl = null;
    }
    const hasUnlinked = unlinkedList.length > 0;
    const hasReviews = Boolean(reviewsCtrl && reviewsCtrl.enabled);
    if (!hasGraph() && !hasUnlinked && !hasReviews) return;

    const details = document.createElement('details');
    details.className = 'detail-section ggraph-mobile-details';
    if (hasReviews && reviewsCtrl.openCount() > 0) details.open = true;
    const parts = [];
    if (hasReviews) parts.push(`Margin reviews (${reviewsCtrl.openCount()})`);
    if (hasGraph()) parts.push(`Local graph (${localGraph.neighbors.length})`);
    if (hasUnlinked) parts.push(`Unlinked (${unlinkedList.length})`);
    const sum = document.createElement('summary');
    sum.className = 'ggraph-mobile-summary';
    sum.textContent = parts.join(' · ');
    details.appendChild(sum);

    if (hasReviews) {
      const mobileReviews = reviewsCtrl.renderPanel(view.state.doc.toString());
      if (mobileReviews) details.appendChild(mobileReviews);
    }
    if (hasGraph()) {
      const mobileCard = renderLocalGraphCard(localGraph);
      if (mobileCard) details.appendChild(mobileCard);
    }
    if (hasUnlinked) {
      const mobileUnlinked = renderUnlinkedMentionsCard(unlinkedList, cfg, unlinkedCallbacks);
      if (mobileUnlinked) details.appendChild(mobileUnlinked);
    }
    host.insertAdjacentElement('afterend', details);
    mobileGraphEl = details;
  };

  const unlinkedCallbacks = {
    onLinked(item) {
      unlinkedList = unlinkedList.filter(
        (m) => !(m.sourceKind === item.sourceKind && m.sourceId === item.sourceId)
      );
      callbacks.onToast?.(`Linked mention in “${item.title || item.label}”.`, { tone: 'ok' });
      setTimeout(() => {
        if (view.dom.isConnected) {
          render();
          renderMobilePanels();
        }
      }, 650);
    },
    onError(msg) {
      callbacks.onToast?.(msg, { tone: 'error' });
    },
  };

  renderMobilePanels();

  const keepActiveInView = (btn) => {
    if (!btn || railHovered || rail.scrollHeight <= rail.clientHeight + 2) return;
    const railRect = rail.getBoundingClientRect();
    const btnRect = btn.getBoundingClientRect();
    const relTop = btnRect.top - railRect.top + rail.scrollTop;
    const relBottom = relTop + btnRect.height;
    const margin = Math.min(56, rail.clientHeight * 0.25);
    const visibleTop = rail.scrollTop + margin;
    const visibleBottom = rail.scrollTop + rail.clientHeight - margin;
    if (relTop < visibleTop || relBottom > visibleBottom) {
      const desired = Math.max(
        0,
        Math.min(
          rail.scrollHeight - rail.clientHeight,
          relTop - rail.clientHeight * 0.35 + btnRect.height / 2
        )
      );
      rail.scrollTo({ top: desired, behavior: 'auto' });
    }
  };

  const updateActive = () => {
    if (headings.length === 0 || rail.hidden || !view.dom.isConnected) return;
    view.requestMeasure({
      key: 'gout-scrollspy',
      read() {
        if (window.scrollY < 40) return 0;
        const threshold = 152;
        const docTop = view.documentTop;
        let activeIdx = 0;
        for (let i = 0; i < headings.length; i += 1) {
          try {
            const pos = Math.min(headings[i].from, view.state.doc.length);
            const block = view.lineBlockAt(pos);
            const top = docTop + block.top;
            if (top <= threshold) {
              activeIdx = i;
            }
          } catch {
            // ignore out-of-range pos
          }
        }
        return activeIdx;
      },
      write(activeIdx) {
        const changed = activeIdx !== lastActiveIdx;
        lastActiveIdx = activeIdx;
        buttons.forEach((btn, idx) => {
          btn.classList.toggle('is-active', idx === activeIdx);
          btn.setAttribute('aria-current', idx === activeIdx ? 'location' : 'false');
        });
        if (changed && buttons[activeIdx]) {
          keepActiveInView(buttons[activeIdx]);
        }
      },
    });
  };

  const render = () => {
    headings = extractHeadingsFromDoc(view.state.doc);
    lastActiveIdx = -1;
    const showHeadings = headings.length >= 2;
    const hasUnlinked = unlinkedList.length > 0;
    const hasReviews = Boolean(reviewsCtrl && reviewsCtrl.enabled);
    if (!showHeadings && !hasGraph() && !hasUnlinked && !hasReviews) {
      rail.hidden = true;
      rail.innerHTML = '';
      buttons = [];
      if (layout) layout.classList.remove('has-outline');
      return;
    }

    rail.hidden = false;
    if (layout) layout.classList.add('has-outline');
    rail.innerHTML = '';
    buttons = [];

    if (showHeadings) {
      const nav = document.createElement('nav');
      nav.className = 'gout-nav';
      nav.setAttribute('aria-label', 'On this page');

      const title = document.createElement('p');
      title.className = 'gout-title';
      title.textContent = 'On this page';

      const ul = document.createElement('ul');
      ul.className = 'gout-list';

      const minLevel = Math.min(...headings.map((h) => h.level));
      buttons = headings.map((h, idx) => {
        const li = document.createElement('li');
        const depth = Math.min(3, Math.max(0, h.level - minLevel));
        li.className = `gout-item gout-depth-${depth}`;

        const btn = document.createElement('button');
        btn.type = 'button';
        btn.className = `gout-link${idx === 0 && window.scrollY < 40 ? ' is-active' : ''}`;
        btn.textContent = h.text;
        btn.title = h.text;
        btn.addEventListener('click', () => {
          const pos = Math.min(h.from, view.state.doc.length);
          view.dispatch({
            effects: EditorView.scrollIntoView(pos, { y: 'start', yMargin: 120 }),
          });
          requestAnimationFrame(() => {
            const coords = view.coordsAtPos(pos);
            if (coords) {
              const targetTop = window.scrollY + coords.top - 120;
              window.scrollTo({ top: Math.max(0, targetTop), behavior: 'smooth' });
            }
            updateActive();
          });
        });

        li.appendChild(btn);
        ul.appendChild(li);
        return btn;
      });

      nav.append(title, ul);
      rail.appendChild(nav);
    }

    if (hasReviews) {
      const reviewsEl = reviewsCtrl.renderPanel(view.state.doc.toString());
      if (reviewsEl) rail.appendChild(reviewsEl);
    }
    if (hasGraph()) {
      const graphEl = renderLocalGraphCard(localGraph);
      if (graphEl) rail.appendChild(graphEl);
    }
    if (hasUnlinked) {
      const unlinkedEl = renderUnlinkedMentionsCard(unlinkedList, cfg, unlinkedCallbacks);
      if (unlinkedEl) rail.appendChild(unlinkedEl);
    }
    updateActive();
  };

  const onScroll = () => {
    if (scrollRaf) return;
    scrollRaf = requestAnimationFrame(() => {
      scrollRaf = null;
      updateActive();
    });
  };
  window.addEventListener('scroll', onScroll, { passive: true });
  render();

  return {
    update: () => {
      if (updateTimer) clearTimeout(updateTimer);
      updateTimer = setTimeout(() => {
        updateTimer = null;
        if (view.dom.isConnected) {
          render();
          renderMobilePanels();
        }
      }, 120);
    },
    refreshImmediate: () => {
      if (view.dom.isConnected) {
        render();
        renderMobilePanels();
      }
    },
    updateExternalMetadata: (nextCfg) => {
      if (!nextCfg) return;
      let changed = false;
      if (nextCfg.localGraph !== undefined) {
        localGraph = nextCfg.localGraph;
        changed = true;
      }
      if (Array.isArray(nextCfg.unlinkedMentions)) {
        unlinkedList = [...nextCfg.unlinkedMentions];
        changed = true;
      }
      if (changed && view.dom.isConnected) {
        render();
        renderMobilePanels();
      }
    },
    destroy: () => {
      window.removeEventListener('scroll', onScroll);
      rail.removeEventListener('mouseenter', onRailEnter);
      rail.removeEventListener('mouseleave', onRailLeave);
      if (mobileGraphEl) mobileGraphEl.remove();
      if (updateTimer) clearTimeout(updateTimer);
      if (scrollRaf) cancelAnimationFrame(scrollRaf);
    },
  };
}
