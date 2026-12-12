import { WidgetType } from '@codemirror/view';

function stripQuotes(val) {
  const s = val.trim();
  if (
    (s.startsWith('"') && s.endsWith('"') && s.length >= 2) ||
    (s.startsWith("'") && s.endsWith("'") && s.length >= 2)
  ) {
    return s.slice(1, -1);
  }
  return s;
}

function formatYamlScalar(val) {
  const s = String(val ?? '').trim();
  if (!s) return '""';
  if (/[:#[\]{},&*?|>!'"%@`]|^\s|\s$/.test(s)) {
    return JSON.stringify(s);
  }
  return s;
}

/**
 * Detects and parses leading YAML frontmatter at the very top of a Markdown
 * document (`---\nkey: value\n---`). Returns `null` if no valid frontmatter
 * exists (safely distinguishing from `---` horizontal rules!).
 */
export function parseYamlFrontmatter(doc) {
  if (doc.lines < 3) return null;
  if (doc.line(1).text.trim() !== '---') return null;

  let endLine = -1;
  for (let ln = 2; ln <= Math.min(doc.lines, 120); ln += 1) {
    const t = doc.line(ln).text.trim();
    if (t === '---' || t === '...') {
      endLine = ln;
      break;
    }
  }
  if (endLine <= 2) return null;

  const entries = [];
  let ln = 2;
  let valid = true;

  while (ln < endLine) {
    const text = doc.line(ln).text;
    if (!text.trim() || text.trim().startsWith('#')) {
      ln += 1;
      continue;
    }
    const km = text.match(/^([A-Za-z0-9_.-]+)\s*:\s*(.*)$/);
    if (!km) {
      valid = false;
      break;
    }
    const key = km[1];
    const rest = km[2].trim();

    if (rest.startsWith('[') && rest.endsWith(']')) {
      const inner = rest.slice(1, -1).trim();
      const items = inner
        ? inner
            .split(',')
            .map((p) => stripQuotes(p))
            .filter(Boolean)
        : [];
      entries.push({ key, kind: 'list', value: items });
      ln += 1;
    } else if (!rest) {
      // Check for indented block list (`  - item`)
      const listItems = [];
      let j = ln + 1;
      while (j < endLine) {
        const sub = doc.line(j).text;
        const lm = sub.match(/^\s+-\s+(.*)$/);
        if (!lm) break;
        const item = stripQuotes(lm[1]);
        if (item) listItems.push(item);
        j += 1;
      }
      if (j > ln + 1) {
        entries.push({ key, kind: 'list', value: listItems });
        ln = j;
      } else {
        entries.push({ key, kind: 'scalar', value: '' });
        ln += 1;
      }
    } else {
      entries.push({ key, kind: 'scalar', value: stripQuotes(rest) });
      ln += 1;
    }
  }

  if (!valid || entries.length === 0) return null;
  const from = doc.line(1).from;
  const to = doc.line(endLine).to;
  return {
    from,
    to,
    startLine: 1,
    endLine,
    raw: doc.sliceString(from, to),
    entries,
  };
}

export function serializeYamlFrontmatter(entries) {
  const lines = ['---'];
  for (const entry of entries) {
    const key = String(entry.key || '').trim();
    if (!key) continue;
    if (entry.kind === 'list') {
      const items = (entry.value || []).map((v) => String(v).trim()).filter(Boolean);
      lines.push(`${key}: [${items.map(formatYamlScalar).join(', ')}]`);
    } else {
      const v = String(entry.value ?? '').trim();
      lines.push(`${key}: ${v ? formatYamlScalar(v) : ''}`);
    }
  }
  lines.push('---');
  return lines.join('\n');
}

const frontmatterDomState = new WeakMap();

export class FrontmatterWidget extends WidgetType {
  constructor(frontmatter, onToggleRaw) {
    super();
    this.frontmatter = frontmatter;
    this.onToggleRaw = onToggleRaw;
  }

  eq(other) {
    return (
      other instanceof FrontmatterWidget &&
      other.frontmatter.raw === this.frontmatter.raw
    );
  }

  updateDOM(dom) {
    const st = frontmatterDomState.get(dom);
    return Boolean(st && st.getLastRaw() === this.frontmatter.raw);
  }

  toDOM(view) {
    const model = this.frontmatter.entries.map((e) => ({
      key: e.key,
      kind: e.kind,
      value: e.kind === 'list' ? [...e.value] : e.value,
    }));
    let lastRaw = this.frontmatter.raw;
    let collapsed = false;

    const wrap = document.createElement('div');
    wrap.className = 'gprop-wrap';

    const card = document.createElement('div');
    card.className = 'gprop-card';

    const header = document.createElement('div');
    header.className = 'gprop-head';

    const toggleBtn = document.createElement('button');
    toggleBtn.type = 'button';
    toggleBtn.className = 'gprop-toggle';

    const headActions = document.createElement('div');
    headActions.className = 'gprop-actions';

    const addBtn = document.createElement('button');
    addBtn.type = 'button';
    addBtn.className = 'gprop-btn';
    addBtn.textContent = '+ Property';
    addBtn.title = 'Add YAML property';

    const rawBtn = document.createElement('button');
    rawBtn.type = 'button';
    rawBtn.className = 'gprop-btn';
    rawBtn.textContent = '</>';
    rawBtn.title = 'Edit raw YAML frontmatter';

    headActions.append(addBtn, rawBtn);
    header.append(toggleBtn, headActions);

    const body = document.createElement('div');
    body.className = 'gprop-body';

    card.append(header, body);
    wrap.appendChild(card);

    const commit = () => {
      const next = serializeYamlFrontmatter(model);
      if (next === lastRaw) return;
      const docText = view.state.doc.toString();
      if (!docText.startsWith(lastRaw)) return;
      const oldLen = lastRaw.length;
      lastRaw = next;
      view.dispatch({
        changes: { from: 0, to: oldLen, insert: next },
      });
    };

    frontmatterDomState.set(wrap, {
      getLastRaw: () => lastRaw,
    });

    const renderBody = () => {
      toggleBtn.textContent = `${collapsed ? '›' : '⌄'} Properties (${model.length})`;
      toggleBtn.setAttribute('aria-expanded', String(!collapsed));
      body.hidden = collapsed;
      body.innerHTML = '';
      if (collapsed) {
        view.requestMeasure();
        return;
      }

      model.forEach((entry, idx) => {
        const row = document.createElement('div');
        row.className = 'gprop-row';

        const keyInput = document.createElement('input');
        keyInput.type = 'text';
        keyInput.className = 'gprop-key';
        keyInput.value = entry.key;
        keyInput.setAttribute('aria-label', `Property key ${entry.key}`);
        keyInput.addEventListener('blur', () => {
          const clean = keyInput.value.replace(/[^A-Za-z0-9_.-]/g, '').trim();
          if (clean && clean !== entry.key) {
            entry.key = clean;
            commit();
          } else {
            keyInput.value = entry.key;
          }
        });

        const valCell = document.createElement('div');
        valCell.className = 'gprop-val';

        if (entry.kind === 'list') {
          const pills = document.createElement('div');
          pills.className = 'gprop-pills';
          entry.value.forEach((item, itemIdx) => {
            const pill = document.createElement('span');
            pill.className = 'gprop-pill';
            const txt = document.createElement('span');
            txt.textContent = item;
            const rm = document.createElement('button');
            rm.type = 'button';
            rm.className = 'gprop-pill-rm';
            rm.textContent = '×';
            rm.setAttribute('aria-label', `Remove ${item}`);
            rm.addEventListener('click', () => {
              entry.value.splice(itemIdx, 1);
              commit();
              renderBody();
            });
            pill.append(txt, rm);
            pills.appendChild(pill);
          });

          const addTag = document.createElement('input');
          addTag.type = 'text';
          addTag.className = 'gprop-pill-input';
          addTag.placeholder = '+ add…';
          addTag.addEventListener('keydown', (e) => {
            if (e.key === 'Enter' || e.key === ',') {
              e.preventDefault();
              const v = addTag.value.trim();
              if (v && !entry.value.includes(v)) {
                entry.value.push(v);
                commit();
                renderBody();
              } else {
                addTag.value = '';
              }
            }
          });
          addTag.addEventListener('blur', () => {
            const v = addTag.value.trim();
            if (v && !entry.value.includes(v)) {
              entry.value.push(v);
              commit();
              renderBody();
            }
          });
          pills.appendChild(addTag);
          valCell.appendChild(pills);
        } else {
          const valInput = document.createElement('input');
          valInput.type = 'text';
          valInput.className = 'gprop-input';
          valInput.value = entry.value;
          valInput.placeholder = 'Empty';
          valInput.addEventListener('blur', () => {
            const v = valInput.value.trim();
            if (v !== entry.value) {
              entry.value = v;
              commit();
            }
          });
          valInput.addEventListener('keydown', (e) => {
            if (e.key === 'Enter') valInput.blur();
          });
          valCell.appendChild(valInput);
        }

        const delBtn = document.createElement('button');
        delBtn.type = 'button';
        delBtn.className = 'gprop-del';
        delBtn.textContent = '×';
        delBtn.title = `Remove ${entry.key}`;
        delBtn.disabled = model.length <= 1;
        delBtn.addEventListener('click', () => {
          if (model.length <= 1) return;
          model.splice(idx, 1);
          commit();
          renderBody();
        });

        row.append(keyInput, valCell, delBtn);
        body.appendChild(row);
      });

      view.requestMeasure();
    };

    toggleBtn.addEventListener('mousedown', (e) => e.preventDefault());
    toggleBtn.addEventListener('click', () => {
      collapsed = !collapsed;
      renderBody();
    });

    addBtn.addEventListener('mousedown', (e) => e.preventDefault());
    addBtn.addEventListener('click', () => {
      collapsed = false;
      model.push({ key: `prop_${model.length + 1}`, kind: 'scalar', value: '' });
      commit();
      renderBody();
    });

    rawBtn.addEventListener('mousedown', (e) => e.preventDefault());
    rawBtn.addEventListener('click', () => {
      if (this.onToggleRaw) this.onToggleRaw(view);
    });

    renderBody();
    return wrap;
  }

  destroy(dom) {
    if (dom) frontmatterDomState.delete(dom);
  }

  ignoreEvent() {
    return true;
  }
}
