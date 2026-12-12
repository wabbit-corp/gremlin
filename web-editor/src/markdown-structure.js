/**
 * Single-authority Markdown structural scanner & URL/HR utilities shared by
 * live-preview, code-highlight, outline-rail, smart-editing, slash-menu,
 * outliner, selection-bubble, and local-graph.
 */

/**
 * Validates that a link URL uses an explicitly safe scheme or relative path
 * (rejecting `javascript:`, `vbscript:`, `data:`, and protocol-relative URLs).
 */
export function isSafeUrl(rawUrl) {
  const url = String(rawUrl || '').trim();
  if (!url) return false;
  if (url.startsWith('//')) return false;
  if (/^(https?:|mailto:|gremlin:\/)/i.test(url)) return true;
  if (url.startsWith('/') || url.startsWith('#') || url.startsWith('./') || url.startsWith('../')) {
    return true;
  }
  // Allow plain relative file paths (no scheme colon before the first `/` or `?` or `#`).
  const schemePart = url.split(/[/?#]/)[0];
  return !schemePart.includes(':');
}

/**
 * CommonMark horizontal rule matcher (`---`, `----`, `- - -`, `***`, `___`).
 */
export function isHorizontalRule(lineText) {
  return /^\s{0,3}(?:(?:-\s*){3,}|(?:\*\s*){3,}|(?:_\s*){3,})$/.test(String(lineText || ''));
}

/**
 * Detects valid leading YAML frontmatter (`---\nkey: val\n---` or `...`) at the
 * top of a CodeMirror `Text` document, distinguishing it cleanly from a leading
 * horizontal rule `---`. Returns `{ startLine, endLine, from, to }` or `null`.
 */
export function findYamlFrontmatterRange(doc) {
  if (!doc || doc.lines < 3) return null;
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

  let hasEntry = false;
  let ln = 2;
  while (ln < endLine) {
    const text = doc.line(ln).text;
    const trimmed = text.trim();
    if (!trimmed || trimmed.startsWith('#')) {
      ln += 1;
      continue;
    }
    const km = text.match(/^([A-Za-z0-9_.-]+)\s*:\s*(.*)$/);
    if (!km) return null;
    hasEntry = true;
    const rest = km[2].trim();
    if (!rest) {
      let j = ln + 1;
      while (j < endLine && /^\s+-\s+/.test(doc.line(j).text)) {
        j += 1;
      }
      ln = j;
    } else {
      ln += 1;
    }
  }

  if (!hasEntry) return null;
  return {
    startLine: 1,
    endLine,
    from: doc.line(1).from,
    to: doc.line(endLine).to,
  };
}

/**
 * Parses extended fenced code info strings such as:
 *   `haskell title="Merge.hs" {2,4-6} linenums`
 *   `title="Merge.hs" haskell {3}`
 *   `ts title='sync.ts' showLineNumbers`
 */
export function parseCodeFenceInfo(rawInfo) {
  const info = String(rawInfo || '').trim();
  const highlightLines = new Set();
  let title = '';
  let showLineNumbers = false;

  // Extract `title="..."` / `title='...'` / `title=foo.hs`
  let rest = info.replace(/\btitle=(?:"([^"]+)"|'([^']+)'|([^\s{]+))/i, (_, dq, sq, bare) => {
    title = (dq || sq || bare || '').trim();
    return ' ';
  });

  // Extract line highlights `{2,4-6}`
  rest = rest.replace(/\{([0-9,\-\s]+)\}/g, (_, spec) => {
    for (const part of spec.split(',')) {
      const trimmed = part.trim();
      if (!trimmed) continue;
      const range = trimmed.match(/^(\d+)\s*-\s*(\d+)$/);
      if (range) {
        const a = Math.max(1, Number(range[1]));
        const b = Math.min(a + 500, Number(range[2]));
        for (let n = a; n <= b; n += 1) highlightLines.add(n);
      } else if (/^\d+$/.test(trimmed)) {
        const n = Number(trimmed);
        if (n >= 1) highlightLines.add(n);
      }
    }
    return ' ';
  });

  // Extract line-number flags (`linenums`, `showLineNumbers`, `numbers`)
  rest = rest.replace(/\b(linenums|showLineNumbers|line-numbers|numbers)\b/gi, () => {
    showLineNumbers = true;
    return ' ';
  });

  if (highlightLines.size > 0) {
    showLineNumbers = true;
  }

  const lang = (rest.trim().split(/[\s,{]+/)[0] || '').replace(/[^a-zA-Z0-9_+#.-]/g, '');
  return { lang, title, highlightLines, showLineNumbers };
}

/**
 * Single-authority CommonMark fenced code block scanner (` ``` ` or `~~~`),
 * automatically skipping leading YAML frontmatter.
 */
export function scanFencedCodeBlocks(doc, frontmatterRange = undefined) {
  const fm = frontmatterRange === undefined ? findYamlFrontmatterRange(doc) : frontmatterRange;
  const startLn = fm ? fm.endLine + 1 : 1;
  const blocks = [];
  let open = null;

  for (let ln = startLn; ln <= doc.lines; ln += 1) {
    const line = doc.line(ln);
    const text = line.text;
    if (!open) {
      const m = text.match(/^\s{0,3}(`{3,}|~{3,})([^\n]*)$/);
      if (m) {
        const fence = m[1];
        const info = m[2].trim();
        // Backtick info strings cannot contain backticks in CommonMark.
        if (fence[0] === '`' && info.includes('`')) continue;
        const parsed = parseCodeFenceInfo(info);
        open = {
          char: fence[0],
          len: fence.length,
          lang: parsed.lang,
          title: parsed.title,
          highlightLines: parsed.highlightLines,
          showLineNumbers: parsed.showLineNumbers,
          startLine: ln,
          from: line.from,
          openLineEnd: line.to,
        };
      }
    } else {
      const closeRe = new RegExp(`^\\s{0,3}${open.char}{${open.len},}\\s*$`);
      if (closeRe.test(text)) {
        blocks.push({
          ...open,
          endLine: ln,
          to: line.to,
          closeLineFrom: line.from,
        });
        open = null;
      }
    }
  }
  if (open) {
    const last = doc.line(doc.lines);
    blocks.push({
      ...open,
      endLine: doc.lines,
      to: last.to,
      closeLineFrom: null,
    });
  }
  return blocks;
}

/**
 * Returns true if 1-based `lineNumber` lies inside valid YAML frontmatter or
 * any fenced code block (including opening/closing fence lines).
 */
export function isLineInExcludedBlock(doc, lineNumber) {
  const fm = findYamlFrontmatterRange(doc);
  if (fm && lineNumber >= fm.startLine && lineNumber <= fm.endLine) return true;
  const fences = scanFencedCodeBlocks(doc, fm);
  return fences.some((b) => lineNumber >= b.startLine && lineNumber <= b.endLine);
}
