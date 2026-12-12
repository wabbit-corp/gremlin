import test from 'node:test';
import assert from 'node:assert/strict';
import {
  parseTableRow,
  parseDelimiterRow,
  serializeGfmTable,
  findGfmTables,
} from '../src/table-widget.js';

test('parseTableRow handles escaped pipes and inline code spans', () => {
  const row = '| `a | b` | escaped \\| pipe | plain |';
  assert.deepEqual(parseTableRow(row), ['`a | b`', 'escaped | pipe', 'plain']);
});

test('parseDelimiterRow parses alignments cleanly', () => {
  assert.deepEqual(parseDelimiterRow('| --- | :---: | ---: | :--- |'), [
    'left',
    'center',
    'right',
    'left',
  ]);
  assert.equal(parseDelimiterRow('| not | a | delim |'), null);
});

test('serializeGfmTable produces aligned GFM Markdown and escapes pipes', () => {
  const md = serializeGfmTable({
    headers: ['Feature', 'Complexity', 'Status'],
    alignments: ['left', 'center', 'right'],
    rows: [
      ['Merge', '$O(ND)$', 'Done'],
      ['Pipe | test', '`a | b`', 'OK'],
    ],
  });
  const reparsed = findGfmTables(md);
  assert.equal(reparsed.length, 1);
  assert.deepEqual(reparsed[0].table.alignments, ['left', 'center', 'right']);
  assert.deepEqual(reparsed[0].table.headers, ['Feature', 'Complexity', 'Status']);
  assert.deepEqual(reparsed[0].table.rows, [
    ['Merge', '$O(ND)$', 'Done'],
    ['Pipe | test', '`a | b`', 'OK'],
  ]);
});

test('findGfmTables skips excluded fenced code blocks', () => {
  const doc = [
    '# Doc',
    '',
    '```md',
    '| fake | table |',
    '| --- | --- |',
    '| 1 | 2 |',
    '```',
    '',
    '| real | table |',
    '| --- | ---: |',
    '| a | 42 |',
  ].join('\n');

  const fenceStart = doc.indexOf('```md');
  const fenceEnd = doc.indexOf('```', fenceStart + 3) + 3;
  const tables = findGfmTables(doc, [{ from: fenceStart, to: fenceEnd }]);
  assert.equal(tables.length, 1);
  assert.deepEqual(tables[0].table.headers, ['real', 'table']);
  assert.deepEqual(tables[0].table.rows, [['a', '42']]);
});
