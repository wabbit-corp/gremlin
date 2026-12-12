/**
 * Lossless 3-way line merge engine (Myers O(ND) diff + diff3 alignment).
 *
 * Every line retains its own line ending (`\n` or `\r\n`), so
 * `splitLines(text).join('') === text` for every input string including
 * empty strings and files without a trailing newline.
 */

export function splitLines(text) {
  if (!text) return [];
  const lines = [];
  let start = 0;
  for (let i = 0; i < text.length; i += 1) {
    if (text.charCodeAt(i) === 10) {
      lines.push(text.slice(start, i + 1));
      start = i + 1;
    }
  }
  if (start < text.length) {
    lines.push(text.slice(start));
  }
  return lines;
}

function linesEqual(a, b) {
  if (a.length !== b.length) return false;
  for (let i = 0; i < a.length; i += 1) {
    if (a[i] !== b[i]) return false;
  }
  return true;
}

/**
 * Myers O(ND) shortest edit script returning edit hunks relative to `a`:
 *   Array<{ aStart: number, aEnd: number, bStart: number, bEnd: number, lines: string[] }>
 * Each hunk replaces `a[aStart .. aEnd)` with `b[bStart .. bEnd)`.
 */
export function diffLines(a, b) {
  const n = a.length;
  const m = b.length;

  // Trim shared prefix and suffix for speed on large documents.
  let prefix = 0;
  while (prefix < n && prefix < m && a[prefix] === b[prefix]) {
    prefix += 1;
  }
  let suffix = 0;
  while (
    suffix < n - prefix &&
    suffix < m - prefix &&
    a[n - 1 - suffix] === b[m - 1 - suffix]
  ) {
    suffix += 1;
  }

  const aMid = a.slice(prefix, n - suffix);
  const bMid = b.slice(prefix, m - suffix);
  if (aMid.length === 0 && bMid.length === 0) {
    return [];
  }
  if (aMid.length === 0 || bMid.length === 0) {
    return [
      {
        aStart: prefix,
        aEnd: n - suffix,
        bStart: prefix,
        bEnd: m - suffix,
        lines: bMid,
      },
    ];
  }

  const ops = myersOps(aMid, bMid);
  const hunks = [];
  let ai = prefix;
  let bi = prefix;
  let cur = null;

  for (const op of ops) {
    if (op === 0) {
      if (cur) {
        hunks.push(cur);
        cur = null;
      }
      ai += 1;
      bi += 1;
    } else if (op === -1) {
      if (!cur) {
        cur = { aStart: ai, aEnd: ai, bStart: bi, bEnd: bi, lines: [] };
      }
      ai += 1;
      cur.aEnd = ai;
    } else {
      if (!cur) {
        cur = { aStart: ai, aEnd: ai, bStart: bi, bEnd: bi, lines: [] };
      }
      cur.lines.push(b[bi]);
      bi += 1;
      cur.bEnd = bi;
    }
  }
  if (cur) {
    hunks.push(cur);
  }
  return hunks;
}

const MAX_MYERS_EDIT_DISTANCE = 2000;

/**
 * Computes edit operations (0 = equal, -1 = delete from a, +1 = insert from b)
 * using Myers O(ND) algorithm. Falls back to whole-slice replacement if edit
 * distance exceeds MAX_MYERS_EDIT_DISTANCE so large rewrites stay O(n + m).
 */
function myersOps(a, b) {
  const n = a.length;
  const m = b.length;
  const max = n + m;
  const cap = Math.min(max, MAX_MYERS_EDIT_DISTANCE);
  const offset = cap;
  const v = new Int32Array(2 * cap + 1);
  const trace = [];

  let foundD = -1;
  for (let d = 0; d <= cap; d += 1) {
    trace.push(v.slice());
    for (let k = -d; k <= d; k += 2) {
      let x;
      if (k === -d || (k !== d && v[offset + k - 1] < v[offset + k + 1])) {
        x = v[offset + k + 1];
      } else {
        x = v[offset + k - 1] + 1;
      }
      let y = x - k;
      while (x < n && y < m && a[x] === b[y]) {
        x += 1;
        y += 1;
      }
      v[offset + k] = x;
      if (x >= n && y >= m) {
        foundD = d;
        break;
      }
    }
    if (foundD >= 0) break;
  }

  if (foundD < 0) {
    // Safeguard fallback: treat the differing middle slice as a single replace hunk.
    const fallback = new Array(n + m);
    for (let i = 0; i < n; i += 1) fallback[i] = -1;
    for (let j = 0; j < m; j += 1) fallback[n + j] = 1;
    return fallback;
  }

  // Backtrack to construct edit operations.
  const ops = [];
  let x = n;
  let y = m;
  for (let d = foundD; d > 0; d -= 1) {
    const prevV = trace[d];
    const k = x - y;
    let prevK;
    if (k === -d || (k !== d && prevV[offset + k - 1] < prevV[offset + k + 1])) {
      prevK = k + 1;
    } else {
      prevK = k - 1;
    }
    const prevX = prevV[offset + prevK];
    const prevY = prevX - prevK;

    while (x > prevX && y > prevY) {
      ops.push(0);
      x -= 1;
      y -= 1;
    }
    if (x === prevX) {
      ops.push(1);
      y -= 1;
    } else {
      ops.push(-1);
      x -= 1;
    }
  }
  while (x > 0 && y > 0) {
    ops.push(0);
    x -= 1;
    y -= 1;
  }
  ops.reverse();
  return ops;
}

function hunksOverlap(h1, h2) {
  // Two insertions at the exact same point overlap.
  if (h1.aStart === h1.aEnd && h2.aStart === h2.aEnd) {
    return h1.aStart === h2.aStart;
  }
  // An insertion strictly inside or at the boundary of a modification overlaps.
  if (h1.aStart === h1.aEnd) {
    return h1.aStart >= h2.aStart && h1.aStart <= h2.aEnd;
  }
  if (h2.aStart === h2.aEnd) {
    return h2.aStart >= h1.aStart && h2.aStart <= h1.aEnd;
  }
  // Two non-empty spans overlap if their half-open intervals intersect.
  return h1.aStart < h2.aEnd && h2.aStart < h1.aEnd;
}

function applyHunksToSlice(base, start, end, hunks) {
  const out = [];
  let pos = start;
  for (const h of hunks) {
    while (pos < h.aStart) {
      out.push(base[pos]);
      pos += 1;
    }
    for (const line of h.lines) {
      out.push(line);
    }
    pos = h.aEnd;
  }
  while (pos < end) {
    out.push(base[pos]);
    pos += 1;
  }
  return out;
}

/**
 * Performs a 3-way merge of `localText` and `incomingText` against `baseText`.
 *
 * Returns:
 * {
 *   hasConflicts: boolean,
 *   mergedText: string,          // Present when !hasConflicts (or with placeholder blocks when conflicts exist)
 *   segments: Array<
 *     | { kind: 'unchanged' | 'local' | 'incoming' | 'both-equal', lines: string[], text: string }
 *     | { kind: 'conflict', id: number, baseLines: string[], localLines: string[], incomingLines: string[],
 *         baseText: string, localText: string, incomingText: string }
 *   >,
 *   incomingRanges: Array<{ from: number, to: number }>, // Char offsets in mergedText for incoming lines
 *   conflictCount: number,
 * }
 */
export function merge3(baseText, localText, incomingText) {
  if (localText === incomingText) {
    const lines = splitLines(localText);
    return {
      hasConflicts: false,
      mergedText: localText,
      segments: lines.length ? [{ kind: 'both-equal', lines, text: localText }] : [],
      incomingRanges: [],
      conflictCount: 0,
    };
  }
  if (localText === baseText) {
    const lines = splitLines(incomingText);
    const incomingHunks = diffLines(splitLines(baseText), lines);
    const segments = [];
    const baseLines = splitLines(baseText);
    let pos = 0;
    for (const h of incomingHunks) {
      if (h.aStart > pos) {
        const u = baseLines.slice(pos, h.aStart);
        segments.push({ kind: 'unchanged', lines: u, text: u.join('') });
      }
      if (h.lines.length > 0) {
        segments.push({ kind: 'incoming', lines: h.lines, text: h.lines.join('') });
      }
      pos = h.aEnd;
    }
    if (pos < baseLines.length) {
      const u = baseLines.slice(pos);
      segments.push({ kind: 'unchanged', lines: u, text: u.join('') });
    }
    return finalizeSegments(segments);
  }
  if (incomingText === baseText) {
    const lines = splitLines(localText);
    return {
      hasConflicts: false,
      mergedText: localText,
      segments: lines.length ? [{ kind: 'local', lines, text: localText }] : [],
      incomingRanges: [],
      conflictCount: 0,
    };
  }

  const base = splitLines(baseText);
  const local = splitLines(localText);
  const incoming = splitLines(incomingText);

  const localHunks = diffLines(base, local);
  const incomingHunks = diffLines(base, incoming);

  const segments = [];
  let li = 0;
  let ri = 0;
  let basePos = 0;
  let nextConflictId = 1;

  const pushUnchanged = (end) => {
    if (end > basePos) {
      const slice = base.slice(basePos, end);
      segments.push({ kind: 'unchanged', lines: slice, text: slice.join('') });
      basePos = end;
    }
  };

  while (li < localHunks.length || ri < incomingHunks.length) {
    const lh = li < localHunks.length ? localHunks[li] : null;
    const rh = ri < incomingHunks.length ? incomingHunks[ri] : null;

    if (lh && (!rh || (lh.aEnd < rh.aStart && !hunksOverlap(lh, rh)))) {
      pushUnchanged(lh.aStart);
      if (lh.lines.length > 0) {
        segments.push({ kind: 'local', lines: lh.lines, text: lh.lines.join('') });
      }
      basePos = lh.aEnd;
      li += 1;
      continue;
    }

    if (rh && (!lh || (rh.aEnd < lh.aStart && !hunksOverlap(lh, rh)))) {
      pushUnchanged(rh.aStart);
      if (rh.lines.length > 0) {
        segments.push({ kind: 'incoming', lines: rh.lines, text: rh.lines.join('') });
      }
      basePos = rh.aEnd;
      ri += 1;
      continue;
    }

    // Check strict non-overlap when one finishes at the exact boundary of another non-insertion.
    if (lh && rh && !hunksOverlap(lh, rh)) {
      if (lh.aStart < rh.aStart || (lh.aStart === rh.aStart && lh.aEnd < rh.aEnd)) {
        pushUnchanged(lh.aStart);
        if (lh.lines.length > 0) {
          segments.push({ kind: 'local', lines: lh.lines, text: lh.lines.join('') });
        }
        basePos = lh.aEnd;
        li += 1;
      } else {
        pushUnchanged(rh.aStart);
        if (rh.lines.length > 0) {
          segments.push({ kind: 'incoming', lines: rh.lines, text: rh.lines.join('') });
        }
        basePos = rh.aEnd;
        ri += 1;
      }
      continue;
    }

    // Collect the full overlapping cluster across both sides.
    let clusterStart = Math.min(lh.aStart, rh.aStart);
    let clusterEnd = Math.max(lh.aEnd, rh.aEnd);
    const lCluster = [lh];
    const rCluster = [rh];
    li += 1;
    ri += 1;

    let expanded = true;
    while (expanded) {
      expanded = false;
      while (li < localHunks.length) {
        const nextL = localHunks[li];
        const overlapsAny =
          nextL.aStart < clusterEnd ||
          (nextL.aStart === clusterEnd && nextL.aStart === nextL.aEnd) ||
          rCluster.some((r) => hunksOverlap(nextL, r));
        if (!overlapsAny) break;
        lCluster.push(nextL);
        clusterEnd = Math.max(clusterEnd, nextL.aEnd);
        li += 1;
        expanded = true;
      }
      while (ri < incomingHunks.length) {
        const nextR = incomingHunks[ri];
        const overlapsAny =
          nextR.aStart < clusterEnd ||
          (nextR.aStart === clusterEnd && nextR.aStart === nextR.aEnd) ||
          lCluster.some((l) => hunksOverlap(l, nextR));
        if (!overlapsAny) break;
        rCluster.push(nextR);
        clusterEnd = Math.max(clusterEnd, nextR.aEnd);
        ri += 1;
        expanded = true;
      }
    }

    pushUnchanged(clusterStart);

    const baseSlice = base.slice(clusterStart, clusterEnd);
    const localSlice = applyHunksToSlice(base, clusterStart, clusterEnd, lCluster);
    const incomingSlice = applyHunksToSlice(base, clusterStart, clusterEnd, rCluster);

    if (linesEqual(localSlice, incomingSlice)) {
      if (localSlice.length > 0) {
        segments.push({ kind: 'both-equal', lines: localSlice, text: localSlice.join('') });
      }
    } else {
      // Trim any shared leading/trailing lines inside the conflict cluster so
      // conflict cards stay tightly focused on the minimal conflicting lines.
      let lead = 0;
      while (
        lead < localSlice.length &&
        lead < incomingSlice.length &&
        localSlice[lead] === incomingSlice[lead]
      ) {
        lead += 1;
      }
      let trail = 0;
      while (
        trail < localSlice.length - lead &&
        trail < incomingSlice.length - lead &&
        localSlice[localSlice.length - 1 - trail] ===
          incomingSlice[incomingSlice.length - 1 - trail]
      ) {
        trail += 1;
      }

      if (lead > 0) {
        const prefixLines = localSlice.slice(0, lead);
        segments.push({ kind: 'both-equal', lines: prefixLines, text: prefixLines.join('') });
      }

      const lCore = localSlice.slice(lead, localSlice.length - trail);
      const rCore = incomingSlice.slice(lead, incomingSlice.length - trail);
      const bCore = baseSlice;

      segments.push({
        kind: 'conflict',
        id: nextConflictId,
        baseLines: bCore,
        localLines: lCore,
        incomingLines: rCore,
        baseText: bCore.join(''),
        localText: lCore.join(''),
        incomingText: rCore.join(''),
      });
      nextConflictId += 1;

      if (trail > 0) {
        const suffixLines = localSlice.slice(localSlice.length - trail);
        segments.push({ kind: 'both-equal', lines: suffixLines, text: suffixLines.join('') });
      }
    }

    basePos = clusterEnd;
  }

  pushUnchanged(base.length);
  return finalizeSegments(segments);
}

function finalizeSegments(segments) {
  const parts = [];
  const incomingRanges = [];
  const conflicts = [];
  let offset = 0;

  for (const seg of segments) {
    if (seg.kind === 'conflict') {
      // Build a clean sentinel block whose exact char span [from, to] is tracked
      // by CM6 and visually replaced by ConflictWidget. Save is blocked until
      // every conflict is resolved, so these markers can never be written out.
      const marker = formatConflictSentinel(seg.id, seg.localText, seg.incomingText);
      const from = offset;
      const to = offset + marker.length;
      parts.push(marker);
      offset = to;
      conflicts.push({
        id: seg.id,
        from,
        to,
        baseText: seg.baseText,
        localText: seg.localText,
        incomingText: seg.incomingText,
      });
    } else {
      const start = offset;
      parts.push(seg.text);
      offset += seg.text.length;
      if (seg.kind === 'incoming' && offset > start) {
        incomingRanges.push({ from: start, to: offset });
      }
    }
  }

  return {
    hasConflicts: conflicts.length > 0,
    mergedText: parts.join(''),
    segments,
    incomingRanges,
    conflicts,
    conflictCount: conflicts.length,
  };
}

function ensureTrailingNewline(text) {
  if (!text) return '';
  return text.endsWith('\n') ? text : `${text}\n`;
}

export function formatConflictSentinel(id, localText, incomingText) {
  return (
    `<<<<<<< YOURS (#${id})\n` +
    ensureTrailingNewline(localText) +
    `=======\n` +
    ensureTrailingNewline(incomingText) +
    `>>>>>>> INCOMING (#${id})\n`
  );
}

/**
 * On-spine check detecting unresolved Gremlin conflict sentinel blocks in text.
 */
export function hasConflictSentinels(text) {
  const s = String(text || '');
  return /^<<<<<<< YOURS \(#\d+\)$/m.test(s) || /^>>>>>>> INCOMING \(#\d+\)$/m.test(s);
}

/**
 * Computes a minimal CodeMirror-compatible `{from, to, insert}` change list
 * transforming `oldText` into `newText`, preserving cursor & selection outside
 * changed regions.
 */
export function computeTextChanges(oldText, newText) {
  if (oldText === newText) return [];
  const oldLines = splitLines(oldText);
  const newLines = splitLines(newText);
  const hunks = diffLines(oldLines, newLines);

  // Precompute character offsets of each line in oldLines.
  const offsets = new Array(oldLines.length + 1);
  offsets[0] = 0;
  for (let i = 0; i < oldLines.length; i += 1) {
    offsets[i + 1] = offsets[i] + oldLines[i].length;
  }

  return hunks.map((h) => ({
    from: offsets[h.aStart],
    to: offsets[h.aEnd],
    insert: h.lines.join(''),
  }));
}
