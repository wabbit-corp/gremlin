import test from 'node:test';
import assert from 'node:assert/strict';
import { EditorState, Text } from '@codemirror/state';
import { syntaxTree } from '@codemirror/language';
import { markdown, markdownLanguage } from '@codemirror/lang-markdown';
import { GFM } from '@lezer/markdown';
import { highlightTree, classHighlighter } from '@lezer/highlight';
import { countDocumentTasks, computeOrderedListRenumberChanges } from '../src/outliner.js';
import { resolveCodeLanguage, editorHighlightStyle } from '../src/code-highlight.js';
import { parseYamlFrontmatter, serializeYamlFrontmatter } from '../src/frontmatter-widget.js';
import { scanFootnotes, parseCodeFenceInfo } from '../src/live-preview.js';
import { findSlashTrigger, filterSlashCommands } from '../src/slash-menu.js';
import { anchorReviewInDoc } from '../src/margin-reviews.js';

test('countDocumentTasks counts tasks accurately and skips fenced code', () => {
  const doc = Text.of([
    '- [x] Done task',
    '- [ ] Open task',
    '```md',
    '- [ ] Fake task inside code',
    '```',
    '- [X] Uppercase checked',
  ]);
  assert.deepEqual(countDocumentTasks(doc), { done: 2, total: 3 });
});

test('computeOrderedListRenumberChanges restores sequential numbering', () => {
  const doc = Text.of(['3. First', '1. Second', '7. Third']);
  const changes = computeOrderedListRenumberChanges(doc, 2);
  assert.equal(changes.length, 3);
  assert.deepEqual(
    changes.map((c) => c.insert),
    ['1', '2', '3']
  );
});

test('resolveCodeLanguage + editorHighlightStyle highlight nested Haskell & TypeScript blocks with distinct semantic tokens', () => {
  const doc = [
    '```haskell',
    '-- Pure 3-way merge helper',
    'mergeNote :: Text -> Text -> MergeResult',
    'mergeNote base incoming =',
    '  case diff3 base incoming of',
    '    Clean msg -> Saved "ok"',
    '```',
    '',
    '```ts',
    'export async function sync(n: number): Promise<boolean> {',
    '  return n > 0;',
    '}',
    '```',
  ].join('\n');

  const state = EditorState.create({
    doc,
    extensions: [
      markdown({ base: markdownLanguage, extensions: [GFM], codeLanguages: resolveCodeLanguage }),
    ],
  });

  const tree = syntaxTree(state);
  const tokens = new Map();
  highlightTree(tree, classHighlighter, (from, to, cls) => {
    const slice = doc.slice(from, to);
    if (slice.trim()) tokens.set(slice, cls);
  });

  assert.match(tokens.get('-- Pure 3-way merge helper') || '', /tok-comment/);
  assert.match(tokens.get('mergeNote') || '', /tok-definition/);
  assert.match(tokens.get('::') || '', /tok-operator/);
  assert.match(tokens.get('->') || '', /tok-operator/);
  assert.match(tokens.get('Text') || '', /tok-typeName/);
  assert.match(tokens.get('MergeResult') || '', /tok-typeName/);
  assert.match(tokens.get('case') || '', /tok-keyword/);
  assert.match(tokens.get('"ok"') || '', /tok-string/);
  assert.match(tokens.get('export') || '', /tok-keyword/);
  assert.match(tokens.get('sync') || '', /tok-definition/);
  assert.match(tokens.get('number') || '', /tok-typeName/);
  assert.match(tokens.get('0') || '', /tok-number/);

  // Verify editorHighlightStyle assigns distinct classes (and t.monospace never steals token color)
  const styledClasses = new Set();
  highlightTree(tree, editorHighlightStyle, (from, to, cls) => {
    const slice = doc.slice(from, to);
    if (['case', 'Text', 'mergeNote', '::', '"ok"', '-- Pure 3-way merge helper'].includes(slice)) {
      styledClasses.add(cls);
    }
  });
  assert.ok(styledClasses.size >= 5, `expected >= 5 distinct highlight styles, got ${styledClasses.size}`);
});

test('parseYamlFrontmatter parses scalars and lists cleanly and ignores horizontal rules', () => {
  const hrDoc = Text.of(['---', '', '# Heading']);
  assert.equal(parseYamlFrontmatter(hrDoc), null);

  const fmDoc = Text.of([
    '---',
    'title: Architecture Spec',
    'tags: [design, storage]',
    'reviewers:',
    '  - alice',
    '  - bob',
    '---',
    '# Body',
  ]);
  const parsed = parseYamlFrontmatter(fmDoc);
  assert.ok(parsed);
  assert.equal(parsed.entries.length, 3);
  assert.deepEqual(parsed.entries[1], { key: 'tags', kind: 'list', value: ['design', 'storage'] });
  assert.deepEqual(parsed.entries[2], { key: 'reviewers', kind: 'list', value: ['alice', 'bob'] });
  const serialized = serializeYamlFrontmatter(parsed.entries);
  assert.match(serialized, /title: Architecture Spec/);
  assert.match(serialized, /tags: \[design, storage\]/);
});

test('scanFootnotes discovers footnote definitions cleanly', () => {
  const doc = Text.of([
    'Here is a claim[^1].',
    '',
    '[^1]: Backed by cryptographic signatures.',
  ]);
  const defs = scanFootnotes(doc, []);
  assert.equal(defs.size, 1);
  assert.equal(defs.get('1').text, 'Backed by cryptographic signatures.');
});

test('parseCodeFenceInfo extracts language, filename title, highlighted lines, and line numbers', () => {
  const parsed = parseCodeFenceInfo('haskell title="Merge.hs" {2,4-6}');
  assert.equal(parsed.lang, 'haskell');
  assert.equal(parsed.title, 'Merge.hs');
  assert.deepEqual([...parsed.highlightLines].sort((a, b) => a - b), [2, 4, 5, 6]);
  assert.equal(parsed.showLineNumbers, true);

  const plain = parseCodeFenceInfo('ts');
  assert.equal(plain.lang, 'ts');
  assert.equal(plain.title, '');
  assert.equal(plain.highlightLines.size, 0);
  assert.equal(plain.showLineNumbers, false);
});

test('findSlashTrigger & filterSlashCommands detect /queries outside code fences and inline code', () => {
  const s1 = EditorState.create({ doc: 'Hello\n/mer', selection: { anchor: 10 } });
  const t1 = findSlashTrigger(s1);
  assert.ok(t1);
  assert.equal(t1.query, 'mer');
  const hits = filterSlashCommands(t1.query);
  assert.equal(hits[0].id, 'mermaid');

  // Inside fenced code block -> must NOT trigger
  const s2 = EditorState.create({ doc: '```sh\n/usr\n```', selection: { anchor: 10 } });
  assert.equal(findSlashTrigger(s2), null);

  // Inside inline code -> must NOT trigger
  const s3 = EditorState.create({ doc: 'Run `/bin', selection: { anchor: 9 } });
  assert.equal(findSlashTrigger(s3), null);
});

test('anchorReviewInDoc disambiguates duplicate quotes via prefix/suffix and detects outdated passages', () => {
  const doc = 'Alpha foo bar.\nBeta foo baz.\nGamma wrapped\nline here.';
  const second = anchorReviewInDoc(doc, { quote: 'foo', prefix: 'Beta ', suffix: ' baz.' });
  assert.equal(second.outdated, false);
  assert.equal(doc.slice(second.from, second.to), 'foo');
  assert.equal(second.from, doc.indexOf('Beta foo') + 5);

  const wrapped = anchorReviewInDoc(doc, { quote: 'wrapped line here' });
  assert.equal(wrapped.outdated, false);
  assert.equal(doc.slice(wrapped.from, wrapped.to), 'wrapped\nline here');

  const gone = anchorReviewInDoc(doc, { quote: 'completely deleted sentence' });
  assert.equal(gone.outdated, true);
  assert.equal(gone.from, null);
});
