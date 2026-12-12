import test from 'node:test';
import assert from 'node:assert/strict';
import { merge3, splitLines, computeTextChanges } from '../src/merge3.js';

test('splitLines round-trips every edge case losslessly', () => {
  for (const sample of ['', 'single', 'single\n', 'a\nb\nc', 'a\nb\nc\n', '\n\n']) {
    assert.equal(splitLines(sample).join(''), sample);
  }
});

test('clean non-overlapping merge of top and bottom edits', () => {
  const base = '# Title\n\nIntro paragraph.\n\nMiddle line.\n\nFooter.\n';
  const local = '# Title\n\nIntro paragraph.\n\nMiddle line.\n\nFooter updated by user.\n';
  const incoming = '# Updated Title\n\nIntro paragraph.\n\nMiddle line.\n\nFooter.\n';

  const result = merge3(base, local, incoming);
  assert.equal(result.hasConflicts, false);
  assert.equal(result.conflictCount, 0);
  assert.equal(
    result.mergedText,
    '# Updated Title\n\nIntro paragraph.\n\nMiddle line.\n\nFooter updated by user.\n'
  );
  assert.equal(result.incomingRanges.length, 1);
  assert.equal(
    result.mergedText.slice(result.incomingRanges[0].from, result.incomingRanges[0].to),
    '# Updated Title\n'
  );
});

test('identical concurrent edits converge cleanly without conflict', () => {
  const base = 'line 1\nline 2\nline 3\n';
  const edited = 'line 1\nLINE TWO\nline 3\n';

  const result = merge3(base, edited, edited);
  assert.equal(result.hasConflicts, false);
  assert.equal(result.mergedText, edited);
});

test('no local edits silently adopts incoming update and tracks incoming ranges', () => {
  const base = 'alpha\nbeta\ngamma\n';
  const incoming = 'alpha\nbeta\ninserted\ngamma\n';

  const result = merge3(base, base, incoming);
  assert.equal(result.hasConflicts, false);
  assert.equal(result.mergedText, incoming);
  assert.equal(result.incomingRanges.length, 1);
  assert.equal(
    result.mergedText.slice(result.incomingRanges[0].from, result.incomingRanges[0].to),
    'inserted\n'
  );
});

test('overlapping edits on the same line produce a conflict hunk', () => {
  const base = 'keep top\noriginal line\nkeep bottom\n';
  const local = 'keep top\nmy version\nkeep bottom\n';
  const incoming = 'keep top\ntheir version\nkeep bottom\n';

  const result = merge3(base, local, incoming);
  assert.equal(result.hasConflicts, true);
  assert.equal(result.conflictCount, 1);
  assert.equal(result.conflicts[0].baseText, 'original line\n');
  assert.equal(result.conflicts[0].localText, 'my version\n');
  assert.equal(result.conflicts[0].incomingText, 'their version\n');
  const slice = result.mergedText.slice(result.conflicts[0].from, result.conflicts[0].to);
  assert.match(slice, /<<<<<<< YOURS/);
  assert.match(slice, /my version/);
  assert.match(slice, /their version/);
});

test('concurrent edits with both clean and conflicting regions', () => {
  const base = 'h1\np1\np2\np3\np4\n';
  const local = 'h1\np1 local\np2\np3 conflict mine\np4\n';
  const incoming = 'h1 incoming\np1\np2\np3 conflict theirs\np4\n';

  const result = merge3(base, local, incoming);
  assert.equal(result.hasConflicts, true);
  assert.equal(result.conflictCount, 1);
  assert.equal(result.conflicts[0].localText, 'p3 conflict mine\n');
  assert.equal(result.conflicts[0].incomingText, 'p3 conflict theirs\n');
  assert.ok(result.mergedText.startsWith('h1 incoming\np1 local\np2\n'));
  assert.ok(result.mergedText.endsWith('p4\n'));
});

test('concurrent insertions at the exact same point conflict cleanly', () => {
  const base = 'a\nb\n';
  const local = 'a\nlocal insert\nb\n';
  const incoming = 'a\nincoming insert\nb\n';

  const result = merge3(base, local, incoming);
  assert.equal(result.hasConflicts, true);
  assert.equal(result.conflictCount, 1);
  assert.equal(result.conflicts[0].baseText, '');
  assert.equal(result.conflicts[0].localText, 'local insert\n');
  assert.equal(result.conflicts[0].incomingText, 'incoming insert\n');
});

test('delete vs edit on the same line reports conflict with empty localText', () => {
  const base = 'a\nremove me\nb\n';
  const local = 'a\nb\n';
  const incoming = 'a\nkeep and refine me\nb\n';

  const result = merge3(base, local, incoming);
  assert.equal(result.hasConflicts, true);
  assert.equal(result.conflictCount, 1);
  assert.equal(result.conflicts[0].localText, '');
  assert.equal(result.conflicts[0].incomingText, 'keep and refine me\n');
});

test('computeTextChanges transforms oldText into newText accurately', () => {
  const oldText = 'one\ntwo\nthree\nfour\n';
  const newText = 'ONE\ntwo\nthree\nthree-point-five\nfour\n';
  const changes = computeTextChanges(oldText, newText);
  let out = '';
  let pos = 0;
  for (const ch of changes) {
    out += oldText.slice(pos, ch.from) + ch.insert;
    pos = ch.to;
  }
  out += oldText.slice(pos);
  assert.equal(out, newText);
});
