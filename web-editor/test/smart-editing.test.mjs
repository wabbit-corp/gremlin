import test from 'node:test';
import assert from 'node:assert/strict';
import { Text } from '@codemirror/state';
import { parseTsvToModel } from '../src/smart-editing.js';
import { scanCalloutBlocks } from '../src/live-preview.js';
import { extractHeadingsFromDoc } from '../src/outline-rail.js';

test('parseTsvToModel converts spreadsheet TSV into GFM table model', () => {
  const tsv = 'Metric\tBefore\tAfter\nLatency\t42ms\t8ms\nErrors\t3\t0\n';
  const model = parseTsvToModel(tsv);
  assert.ok(model);
  assert.deepEqual(model.headers, ['Metric', 'Before', 'After']);
  assert.deepEqual(model.rows, [
    ['Latency', '42ms', '8ms'],
    ['Errors', '3', '0'],
  ]);
  assert.equal(parseTsvToModel('single line without tabs'), null);
});

test('scanCalloutBlocks parses GitHub/Obsidian callouts and +/- fold flags', () => {
  const doc = Text.of([
    '> [!WARNING] Watch out',
    '> Line one',
    '> Line two',
    '',
    '> [!TIP]- Secret details',
    '> Collapsed by default',
    '',
    '> Normal blockquote',
  ]);
  const callouts = scanCalloutBlocks(doc, []);
  assert.equal(callouts.length, 2);
  assert.equal(callouts[0].kind, 'warning');
  assert.equal(callouts[0].title, 'Watch out');
  assert.equal(callouts[0].collapsible, false);
  assert.equal(callouts[0].startLine, 1);
  assert.equal(callouts[0].endLine, 3);

  assert.equal(callouts[1].kind, 'tip');
  assert.equal(callouts[1].title, 'Secret details');
  assert.equal(callouts[1].collapsible, true);
  assert.equal(callouts[1].defaultCollapsed, true);
});

test('extractHeadingsFromDoc extracts headings and skips fenced code blocks', () => {
  const doc = Text.of([
    '# Top Title',
    '',
    '```bash',
    '# Not a heading',
    '```',
    '',
    '## Section **One**',
    '### Sub [Link](https://example.com)',
  ]);
  const headings = extractHeadingsFromDoc(doc);
  assert.equal(headings.length, 3);
  assert.deepEqual(
    headings.map((h) => [h.level, h.text]),
    [
      [1, 'Top Title'],
      [2, 'Section One'],
      [3, 'Sub Link'],
    ]
  );
});
