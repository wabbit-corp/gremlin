import test from 'node:test';
import assert from 'node:assert/strict';
import { EditorState, Text } from '@codemirror/state';
import { EditorView } from '@codemirror/view';
import { syntaxTree } from '@codemirror/language';
import { markdown, markdownLanguage } from '@codemirror/lang-markdown';
import { GFM } from '@lezer/markdown';
import { highlightTree, classHighlighter } from '@lezer/highlight';
import { history, undo, redo } from '@codemirror/commands';
import {
  isHorizontalRule,
  isSafeUrl,
  findYamlFrontmatterRange,
  parseCodeFenceInfo,
} from '../src/markdown-structure.js';
import { normalizeCodeLang, fullInfoCodeParserExtension } from '../src/code-highlight.js';
import { renderCellInlineHtml } from '../src/table-widget.js';
import {
  scanDisplayMathBlocks,
  scanInlineMathSpans,
  createLivePreviewExtension,
  editorFocusedField,
  setEditorFocusedEffect,
} from '../src/live-preview.js';
import { extractHeadingsFromDoc } from '../src/outline-rail.js';
import { findSlashTrigger } from '../src/slash-menu.js';
import { merge3, diffLines, hasConflictSentinels } from '../src/merge3.js';
import {
  conflictExtensions,
  conflictStateField,
  setConflictsEffect,
  resolveConflict,
} from '../src/conflict-ui.js';

test('isHorizontalRule matches 3+ hyphens, asterisks, and underscores (fixing \\1 char-class bug)', () => {
  for (const hr of ['---', '----', '-----', '- - -', '***', '****', '___', '  ____']) {
    assert.equal(isHorizontalRule(hr), true, `expected HR: ${hr}`);
  }
  for (const nonHr of ['--', '-*-', '--- text', 'hello', '']) {
    assert.equal(isHorizontalRule(nonHr), false, `expected non-HR: ${nonHr}`);
  }
});

test('renderCellInlineHtml preserves underscores in link hrefs and strips javascript: URLs', () => {
  const html = renderCellInlineHtml('[**docs**](https://example.com/foo__bar__baz) and __bold__', null);
  assert.match(html, /href="https:\/\/example\.com\/foo__bar__baz"/);
  assert.match(html, /<strong>docs<\/strong>/);
  assert.match(html, /<strong>bold<\/strong>/);
  assert.doesNotMatch(html, /foo<strong>bar<\/strong>baz/);

  const xss = renderCellInlineHtml('[click](javascript:alert(1))', null);
  assert.match(xss, /href="#"/);
  assert.doesNotMatch(xss, /javascript:/i);
});

test('math scanners and table cells support both $...$/$$...$$ and LaTeX \\(...\\)/\\[...\\]', () => {
  const doc = Text.of([
    'More precisely, let \\(D\\) be a domain with $f(x) = x^2$.',
    '',
    '\\[',
    'r_S : D \\longrightarrow \\text{Text}',
    '\\]',
    '',
    '\\[ a + b \\]',
    '',
    '$$',
    'E = mc^2',
    '$$',
    '',
    '```latex',
    '\\[',
    'ignored_in_code',
    '\\]',
    '```',
  ]);
  const codeFenceStart = doc.line(13).from;
  const codeFenceEnd = doc.line(17).to;
  const displayBlocks = scanDisplayMathBlocks(doc, [{ from: codeFenceStart, to: codeFenceEnd }]);
  assert.equal(displayBlocks.length, 3);
  assert.equal(displayBlocks[0].tex, 'r_S : D \\longrightarrow \\text{Text}');
  assert.equal(displayBlocks[0].startLine, 3);
  assert.equal(displayBlocks[0].endLine, 5);
  assert.equal(displayBlocks[1].tex, 'a + b');
  assert.equal(displayBlocks[2].tex, 'E = mc^2');

  const spans = scanInlineMathSpans('Let \\(D\\) be a domain, $f(x)$ a map, \\\\(not math\\\\), and \\$100 price.');
  assert.deepEqual(
    spans.map((s) => ({ tex: s.tex, openLen: s.openLen })),
    [
      { tex: 'D', openLen: 2 },
      { tex: 'f(x)', openLen: 1 },
    ]
  );

  const fakeKatex = { renderToString: (tex) => `<k>${tex}</k>` };
  const cellHtml = renderCellInlineHtml('Domain \\(D\\) and $x < y$ with `\\(code\\)`<br>next line', fakeKatex);
  assert.match(cellHtml, /<span class="cm-live-math-inline"><k>D<\/k><\/span>/);
  assert.match(cellHtml, /<span class="cm-live-math-inline"><k>x < y<\/k><\/span>/);
  assert.match(cellHtml, /<code>\\\(code\\\)<\/code>/);
  assert.match(cellHtml, /<br>next line/);
});

test('normalizeCodeLang, parseCodeFenceInfo, and fullInfoCodeParserExtension highlight fences even when title precedes language', () => {
  assert.equal(normalizeCodeLang('title="Merge.hs" haskell {2,4-6}'), 'haskell');
  assert.equal(normalizeCodeLang('title="Merge.hs"'), 'hs');
  assert.equal(normalizeCodeLang('ts title="sync.ts"'), 'ts');
  assert.equal(parseCodeFenceInfo('title="Merge.hs" haskell {2}').lang, 'haskell');
  assert.equal(parseCodeFenceInfo('title="Merge.hs" haskell {2}').title, 'Merge.hs');

  const doc = '```title="Merge.hs" haskell {2-3}\n-- comment\nmergeNote :: Text -> Text\n```\n';
  const st = EditorState.create({
    doc,
    extensions: [markdown({ base: markdownLanguage, extensions: [GFM, fullInfoCodeParserExtension()] })],
  });
  const tokens = new Map();
  highlightTree(syntaxTree(st), classHighlighter, (from, to, cls) => {
    const s = doc.slice(from, to);
    if (s.trim()) tokens.set(s, cls);
  });
  assert.match(tokens.get('-- comment') || '', /tok-comment/);
  assert.match(tokens.get('mergeNote') || '', /tok-definition/);
  assert.match(tokens.get('Text') || '', /tok-typeName/);
});

test('YAML frontmatter comments are excluded from headings while leading HR still allows / slash menu', () => {
  const fmDoc = Text.of([
    '---',
    '# yaml comment not an h1',
    'title: Real Doc',
    '---',
    '# Real Heading',
  ]);
  assert.ok(findYamlFrontmatterRange(fmDoc));
  const headings = extractHeadingsFromDoc(fmDoc);
  assert.equal(headings.length, 1);
  assert.equal(headings[0].text, 'Real Heading');

  const hrSlashState = EditorState.create({
    doc: '---\n\n/table',
    selection: { anchor: 11 },
  });
  const trig = findSlashTrigger(hrSlashState);
  assert.ok(trig, 'slash menu must still trigger after a leading horizontal rule ---');
  assert.equal(trig.query, 'table');
});

test('isSafeUrl allows safe schemes and rejects javascript:, data:, and protocol-relative URLs', () => {
  for (const good of [
    'https://example.com',
    'http://127.0.0.1:8080/doc/1',
    'mailto:hi@example.com',
    'gremlin:/spec.md',
    '/issue/abc123',
    '#heading',
    './notes.md',
    '../README.md',
    'docs/arch.md',
  ]) {
    assert.equal(isSafeUrl(good), true, `expected safe: ${good}`);
  }
  for (const bad of [
    'javascript:alert(1)',
    'JAVASCRIPT:void(0)',
    'vbscript:msgbox(1)',
    'data:text/html,<script>alert(1)</script>',
    '//evil.example/x',
    '',
  ]) {
    assert.equal(isSafeUrl(bad), false, `expected unsafe: ${bad}`);
  }
});

test('merge3 edit-distance safeguard handles massive rewrites fast and hasConflictSentinels detects markers', () => {
  const a = Array.from({ length: 2400 }, (_, i) => `old line ${i}\n`);
  const b = Array.from({ length: 2400 }, (_, i) => `new line ${i}\n`);
  const t0 = Date.now();
  const hunks = diffLines(a, b);
  const elapsed = Date.now() - t0;
  assert.equal(hunks.length, 1);
  assert.equal(hunks[0].aStart, 0);
  assert.equal(hunks[0].aEnd, 2400);
  assert.equal(hunks[0].lines.length, 2400);
  assert.ok(elapsed < 1000, `expected bounded diff fallback, took ${elapsed}ms`);

  const merged = merge3('base\n', 'mine\n', 'theirs\n');
  assert.equal(hasConflictSentinels(merged.mergedText), true);
  assert.equal(hasConflictSentinels('clean markdown\n'), false);
});

test('conflictStateField stays synchronized across resolveConflict, undo, and redo', () => {
  const merged = merge3('top\nbase\nbottom\n', 'top\nmine\nbottom\n', 'top\ntheirs\nbottom\n');
  assert.equal(merged.hasConflicts, true);

  let state = EditorState.create({
    doc: merged.mergedText,
    extensions: [history(), ...conflictExtensions],
  });
  state = state.update({ effects: setConflictsEffect.of(merged.conflicts) }).state;
  assert.equal(state.field(conflictStateField).length, 1);

  const mockView = {
    get state() {
      return state;
    },
    dispatch(spec) {
      state = state.update(spec).state;
    },
    focus() {},
  };

  assert.equal(resolveConflict(mockView, merged.conflicts[0].id, 'mine'), true);
  assert.equal(state.field(conflictStateField).length, 0);
  assert.equal(state.doc.toString(), 'top\nmine\nbottom\n');

  // Undo must restore BOTH the sentinel text AND the conflict record!
  assert.equal(undo(mockView), true);
  assert.equal(state.field(conflictStateField).length, 1);
  assert.equal(hasConflictSentinels(state.doc.toString()), true);

  // Redo must re-apply the resolution and clear the conflict record again!
  assert.equal(redo(mockView), true);
  assert.equal(state.field(conflictStateField).length, 0);
  assert.equal(state.doc.toString(), 'top\nmine\nbottom\n');
});

test('Live Preview keeps line 1 cleanly rendered while unfocused and reveals source only when focused', () => {
  const doc = '$$\nE = mc^2\n$$\n\n# Heading\n';
  const mockKatex = { renderToString: (tex) => `<span class="katex">${tex}</span>` };
  let state = EditorState.create({
    doc,
    extensions: [createLivePreviewExtension({ katex: mockKatex, refs: null, cfg: {} })],
  });

  const collectBlockDecos = (st) => {
    const out = [];
    for (const provider of st.facet(EditorView.decorations)) {
      if (typeof provider === 'function') continue;
      provider.between(0, st.doc.length, (from, to, value) => {
        out.push({ from, to, isPreview: Boolean(value.spec?.widget?.isPreview) });
      });
    }
    return out;
  };

  // Initial load: selection sits at pos 0, but editor is unfocused -> rendered replace widget covers the block.
  assert.equal(state.field(editorFocusedField), false);
  const initialDecos = collectBlockDecos(state);
  assert.equal(initialDecos.length, 1);
  assert.equal(initialDecos[0].from, 0);
  assert.ok(initialDecos[0].to > 0, 'unfocused display math at pos 0 should be replaced, not exposed');
  assert.equal(initialDecos[0].isPreview, false);

  // Focusing the editor with cursor at pos 0 exposes the source with a preview widget at block end.
  state = state.update({ effects: setEditorFocusedEffect.of(true) }).state;
  assert.equal(state.field(editorFocusedField), true);
  const focusedDecos = collectBlockDecos(state);
  assert.equal(focusedDecos.length, 1);
  assert.equal(focusedDecos[0].from, focusedDecos[0].to);
  assert.equal(focusedDecos[0].isPreview, true);

  // Blurring snaps line 1 cleanly back to rendered replace widget.
  state = state.update({ effects: setEditorFocusedEffect.of(false) }).state;
  assert.equal(state.field(editorFocusedField), false);
  const blurredDecos = collectBlockDecos(state);
  assert.equal(blurredDecos.length, 1);
  assert.equal(blurredDecos[0].from, 0);
  assert.ok(blurredDecos[0].to > 0);
  assert.equal(blurredDecos[0].isPreview, false);
});
