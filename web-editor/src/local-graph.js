/**
 * Compact interactive radial SVG Local Graph widget (Obsidian Local Graph).
 * Displays the current doc/issue/file at the center with clickable 1-hop
 * neighbors (dependencies, backlinks, and linked workspace records).
 */

import { isSafeUrl } from './markdown-structure.js';

function svgEl(tag, attrs = {}) {
  const el = document.createElementNS('http://www.w3.org/2000/svg', tag);
  for (const [k, v] of Object.entries(attrs)) {
    el.setAttribute(k, String(v));
  }
  return el;
}

function truncateLabel(text, maxLen = 18) {
  const s = String(text || '').trim();
  if (s.length <= maxLen) return s;
  return `${s.slice(0, maxLen - 1).trimEnd()}…`;
}

export function renderLocalGraphCard(graphData) {
  if (!graphData || !graphData.center || !Array.isArray(graphData.neighbors) || graphData.neighbors.length === 0) {
    return null;
  }

  const neighbors = graphData.neighbors.slice(0, 14);
  const w = 276;
  const h = 236;
  const cx = w / 2;
  const cy = h / 2;
  const rx = 68;
  const ry = 60;

  const box = document.createElement('section');
  box.className = 'ggraph-box';
  box.setAttribute('aria-label', 'Local link graph');

  const head = document.createElement('div');
  head.className = 'ggraph-head';
  const title = document.createElement('p');
  title.className = 'gout-title';
  title.textContent = 'Local graph';
  const count = document.createElement('span');
  count.className = 'ggraph-count';
  count.textContent = String(neighbors.length);
  head.append(title, count);

  const svg = svgEl('svg', {
    class: 'ggraph-svg',
    viewBox: `0 0 ${w} ${h}`,
    role: 'img',
    'aria-label': `${neighbors.length} connected workspace items`,
  });

  const tooltip = document.createElement('div');
  tooltip.className = 'ggraph-caption';
  tooltip.textContent = 'Hover a node or click to open';

  const edgeGroup = svgEl('g', { class: 'ggraph-edges' });
  const nodeGroup = svgEl('g', { class: 'ggraph-nodes' });

  neighbors.forEach((n, idx) => {
    const angle = (idx / neighbors.length) * Math.PI * 2 - Math.PI / 2;
    const nx = cx + Math.cos(angle) * rx;
    const ny = cy + Math.sin(angle) * ry;

    const line = svgEl('line', {
      x1: cx.toFixed(1),
      y1: cy.toFixed(1),
      x2: nx.toFixed(1),
      y2: ny.toFixed(1),
      class: `ggraph-edge ggraph-edge-${n.relation || 'mention'}`,
    });
    edgeGroup.appendChild(line);

    const link = svgEl('a', { href: isSafeUrl(n.href) ? n.href : '#' });
    link.classList.add('ggraph-node-link');

    const circle = svgEl('circle', {
      cx: nx.toFixed(1),
      cy: ny.toFixed(1),
      r: '6.5',
      class: `ggraph-node ggraph-kind-${n.kind || 'doc'}`,
    });

    const cosA = Math.cos(angle);
    const sinA = Math.sin(angle);
    const anchor = Math.abs(cosA) < 0.3 ? 'middle' : cosA > 0 ? 'start' : 'end';
    const labelX = nx + (anchor === 'start' ? 10 : anchor === 'end' ? -10 : 0);
    const labelY = ny + (Math.abs(cosA) < 0.3 ? (sinA > 0 ? 18 : -12) : 3.5);
    const label = svgEl('text', {
      x: Math.max(8, Math.min(w - 8, labelX)).toFixed(1),
      y: Math.max(14, Math.min(h - 8, labelY)).toFixed(1),
      'text-anchor': anchor,
      class: 'ggraph-label',
    });
    label.textContent = truncateLabel(n.label || n.title || n.id, 13);

    link.append(circle, label);
    link.addEventListener('mouseenter', () => {
      line.classList.add('is-hot');
      circle.classList.add('is-hot');
      tooltip.textContent = `${n.kind || 'link'} · ${n.relationLabel || n.relation || 'linked'}: ${n.title || n.label}`;
    });
    link.addEventListener('mouseleave', () => {
      line.classList.remove('is-hot');
      circle.classList.remove('is-hot');
      tooltip.textContent = 'Hover a node or click to open';
    });

    nodeGroup.appendChild(link);
  });

  // Center node representing current doc/issue/file.
  const centerCircle = svgEl('circle', {
    cx: String(cx),
    cy: String(cy),
    r: '9',
    class: 'ggraph-node ggraph-node-center',
  });
  const centerTitle = svgEl('title');
  centerTitle.textContent = graphData.center.title || 'Current item';
  centerCircle.appendChild(centerTitle);
  nodeGroup.appendChild(centerCircle);

  svg.append(edgeGroup, nodeGroup);
  box.append(head, svg, tooltip);
  return box;
}

/**
 * Renders the "Unlinked Mentions" discovery card right beneath Local Graph
 * (Obsidian / Roam style), with a 1-click `Link` button backed by
 * `POST /api/unlinked/link`.
 */
export function renderUnlinkedMentionsCard(mentions, cfg = {}, callbacks = {}) {
  if (!Array.isArray(mentions) || mentions.length === 0) return null;

  const box = document.createElement('section');
  box.className = 'gunlink-box';
  box.setAttribute('aria-label', 'Unlinked mentions');

  const head = document.createElement('div');
  head.className = 'ggraph-head';
  const title = document.createElement('p');
  title.className = 'gout-title';
  title.textContent = 'Unlinked mentions';
  const count = document.createElement('span');
  count.className = 'ggraph-count';
  count.textContent = String(mentions.length);
  head.append(title, count);

  const list = document.createElement('ul');
  list.className = 'gunlink-list';

  for (const item of mentions) {
    const li = document.createElement('li');
    li.className = 'gunlink-item';

    const top = document.createElement('div');
    top.className = 'gunlink-row';

    const link = document.createElement('a');
    link.className = 'gunlink-src';
    link.href = isSafeUrl(item.href) ? item.href : '#';
    link.textContent = item.title || item.label || item.sourceId;
    link.title = `${item.sourceKind === 'issue' ? 'Issue' : 'Document'}: ${item.title || item.label}`;

    const badge = document.createElement('span');
    badge.className = `gunlink-kind gunlink-kind-${item.sourceKind || 'doc'}`;
    badge.textContent = item.sourceKind === 'issue' ? 'issue' : 'doc';

    const btn = document.createElement('button');
    btn.type = 'button';
    btn.className = 'gunlink-btn';
    btn.textContent = 'Link';
    btn.title = `Convert plain mention of “${item.matchTerm}” into an explicit link`;

    btn.addEventListener('click', async () => {
      if (!cfg.linkUnlinkedUrl || !cfg.csrf || btn.disabled) return;
      btn.disabled = true;
      btn.textContent = 'Linking…';
      try {
        const res = await fetch(cfg.linkUnlinkedUrl, {
          method: 'POST',
          headers: { 'Content-Type': 'application/json', Accept: 'application/json' },
          credentials: 'same-origin',
          body: JSON.stringify({
            csrf: cfg.csrf,
            source_kind: item.sourceKind,
            source_id: item.sourceId,
            match_term: item.matchTerm,
            target_ref: item.targetLinkRef,
          }),
        });
        const data = await res.json().catch(() => ({}));
        if (!res.ok) {
          btn.disabled = false;
          btn.textContent = 'Link';
          callbacks.onError?.(data.error || `Failed to link (HTTP ${res.status})`);
          return;
        }
        btn.textContent = '✓ Linked';
        btn.classList.add('is-linked');
        li.classList.add('is-linked');
        callbacks.onLinked?.(item);
      } catch {
        btn.disabled = false;
        btn.textContent = 'Link';
        callbacks.onError?.('Network error while linking mention.');
      }
    });

    top.append(link, badge, btn);

    const snip = document.createElement('p');
    snip.className = 'gunlink-snippet';
    if (item.snippetBefore) snip.append(document.createTextNode(item.snippetBefore));
    const mark = document.createElement('mark');
    mark.textContent = item.snippetMatch || item.matchTerm || '';
    snip.append(mark);
    if (item.snippetAfter) snip.append(document.createTextNode(item.snippetAfter));

    li.append(top, snip);
    list.appendChild(li);
  }

  box.append(head, list);
  return box;
}
