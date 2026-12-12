/**
 * Full CodeMirror 6 language support & editorial syntax highlighting theme
 * for fenced code blocks (in both Live Preview and Source modes).
 *
 * Uses native Lezer grammars for core languages and stateful CM6 StreamLanguage
 * parsers for Haskell, Shell, Diff, TOML, Dockerfile, Ruby, Swift, Lua, etc.
 */

import { HighlightStyle, StreamLanguage } from '@codemirror/language';
import { tags as t } from '@lezer/highlight';
import { parseCode } from '@lezer/markdown';
import { parseCodeFenceInfo } from './markdown-structure.js';
import { javascript } from '@codemirror/lang-javascript';
import { python } from '@codemirror/lang-python';
import { rust } from '@codemirror/lang-rust';
import { go } from '@codemirror/lang-go';
import { sql } from '@codemirror/lang-sql';
import { json } from '@codemirror/lang-json';
import { yaml } from '@codemirror/lang-yaml';
import { css } from '@codemirror/lang-css';
import { html } from '@codemirror/lang-html';
import { cpp } from '@codemirror/lang-cpp';
import { java } from '@codemirror/lang-java';
import { haskell as legacyHaskell } from '@codemirror/legacy-modes/mode/haskell';
import { shell } from '@codemirror/legacy-modes/mode/shell';
import { diff } from '@codemirror/legacy-modes/mode/diff';
import { toml } from '@codemirror/legacy-modes/mode/toml';
import { dockerFile } from '@codemirror/legacy-modes/mode/dockerfile';
import { ruby } from '@codemirror/legacy-modes/mode/ruby';
import { swift } from '@codemirror/legacy-modes/mode/swift';
import { lua } from '@codemirror/legacy-modes/mode/lua';
import { protobuf } from '@codemirror/legacy-modes/mode/protobuf';
import { clojure } from '@codemirror/legacy-modes/mode/clojure';
import { oCaml, fSharp } from '@codemirror/legacy-modes/mode/mllike';
import { erlang } from '@codemirror/legacy-modes/mode/erlang';
import { kotlin, csharp, scala, dart } from '@codemirror/legacy-modes/mode/clike';
import { nginx } from '@codemirror/legacy-modes/mode/nginx';
import { powerShell } from '@codemirror/legacy-modes/mode/powershell';
import { stex } from '@codemirror/legacy-modes/mode/stex';
import { properties } from '@codemirror/legacy-modes/mode/properties';
import { cmake } from '@codemirror/legacy-modes/mode/cmake';
import { wast } from '@codemirror/legacy-modes/mode/wast';

const HASKELL_OPERATORS = new Set([
  '..', ':', '::', '=', '\\', '<-', '->', '@', '~', '=>', '|',
]);

const HASKELL_BOOLEANS = new Set(['True', 'False']);

/**
 * Refined Haskell StreamParser wrapper:
 * - Distinguishes operators (`::`, `->`, `=>`, `<-`, `=`, `|`, `<$>`, `>>=`, etc.)
 *   from control keywords (`case`, `of`, `where`, `let`, `data`, ...).
 * - Distinguishes top-level function definitions / type signatures (`mergeNote`)
 *   as `def` so function names stand out clearly from parameter variables.
 * - Keeps Prelude type constructors (`Maybe`, `Either`, `IO`, `Bool`, ...) styled
 *   as types, `True`/`False` as booleans, and Prelude functions (`fmap`, `pure`)
 *   as builtins.
 */
const haskellEnhanced = {
  ...legacyHaskell,
  token(stream, state) {
    const atSol = stream.sol();
    const base = legacyHaskell.token(stream, state);
    if (!base) return base;

    const word = stream.current();
    if (HASKELL_OPERATORS.has(word)) {
      return 'operator';
    }
    if (base === 'meta') {
      return 'annotation';
    }
    if (base === 'builtin') {
      if (HASKELL_BOOLEANS.has(word)) return 'bool';
      if (/^[A-Z]/.test(word)) return 'type';
      if (/^[^A-Za-z_]/.test(word)) return 'operator';
      return 'builtin';
    }
    if (base === 'variable') {
      if (/^[^A-Za-z_]/.test(word)) return 'operator';
      if (atSol && /^[a-z_]/.test(word)) {
        const rest = stream.string.slice(stream.pos);
        if (/^\s*(::|[^=\n]*=(?![=>]))/.test(rest)) {
          return 'def';
        }
      }
    }
    return base;
  },
};

const langCache = new Map();

function cached(key, factory) {
  if (!langCache.has(key)) {
    langCache.set(key, factory());
  }
  return langCache.get(key);
}

const LANGUAGE_FACTORIES = {
  // Haskell
  hs: () => StreamLanguage.define(haskellEnhanced),
  haskell: () => StreamLanguage.define(haskellEnhanced),
  lhs: () => StreamLanguage.define(haskellEnhanced),

  // JavaScript / TypeScript
  js: () => javascript().language,
  javascript: () => javascript().language,
  mjs: () => javascript().language,
  cjs: () => javascript().language,
  jsx: () => javascript({ jsx: true }).language,
  ts: () => javascript({ typescript: true }).language,
  typescript: () => javascript({ typescript: true }).language,
  mts: () => javascript({ typescript: true }).language,
  cts: () => javascript({ typescript: true }).language,
  tsx: () => javascript({ typescript: true, jsx: true }).language,

  // Systems & backend
  py: () => python().language,
  python: () => python().language,
  rs: () => rust().language,
  rust: () => rust().language,
  go: () => go().language,
  golang: () => go().language,
  c: () => cpp().language,
  h: () => cpp().language,
  cpp: () => cpp().language,
  cc: () => cpp().language,
  cxx: () => cpp().language,
  hpp: () => cpp().language,
  'c++': () => cpp().language,
  java: () => java().language,
  kt: () => StreamLanguage.define(kotlin),
  kotlin: () => StreamLanguage.define(kotlin),
  cs: () => StreamLanguage.define(csharp),
  csharp: () => StreamLanguage.define(csharp),
  scala: () => StreamLanguage.define(scala),
  dart: () => StreamLanguage.define(dart),
  swift: () => StreamLanguage.define(swift),
  rb: () => StreamLanguage.define(ruby),
  ruby: () => StreamLanguage.define(ruby),
  lua: () => StreamLanguage.define(lua),
  clj: () => StreamLanguage.define(clojure),
  cljs: () => StreamLanguage.define(clojure),
  clojure: () => StreamLanguage.define(clojure),
  ml: () => StreamLanguage.define(oCaml),
  ocaml: () => StreamLanguage.define(oCaml),
  fs: () => StreamLanguage.define(fSharp),
  fsharp: () => StreamLanguage.define(fSharp),
  erl: () => StreamLanguage.define(erlang),
  erlang: () => StreamLanguage.define(erlang),
  wat: () => StreamLanguage.define(wast),
  wast: () => StreamLanguage.define(wast),
  wasm: () => StreamLanguage.define(wast),

  // Data, config, markup, query
  sql: () => sql().language,
  sqlite: () => sql().language,
  postgres: () => sql().language,
  postgresql: () => sql().language,
  mysql: () => sql().language,
  json: () => json().language,
  jsonc: () => json().language,
  yml: () => yaml().language,
  yaml: () => yaml().language,
  toml: () => StreamLanguage.define(toml),
  css: () => css().language,
  scss: () => css().language,
  html: () => html().language,
  htm: () => html().language,
  xml: () => html().language,
  svg: () => html().language,
  proto: () => StreamLanguage.define(protobuf),
  protobuf: () => StreamLanguage.define(protobuf),
  ini: () => StreamLanguage.define(properties),
  properties: () => StreamLanguage.define(properties),
  conf: () => StreamLanguage.define(properties),
  cfg: () => StreamLanguage.define(properties),
  env: () => StreamLanguage.define(properties),
  dotenv: () => StreamLanguage.define(properties),
  cabal: () => StreamLanguage.define(properties),

  // Shell, DevOps, Diff, TeX
  sh: () => StreamLanguage.define(shell),
  bash: () => StreamLanguage.define(shell),
  zsh: () => StreamLanguage.define(shell),
  shell: () => StreamLanguage.define(shell),
  console: () => StreamLanguage.define(shell),
  ps1: () => StreamLanguage.define(powerShell),
  powershell: () => StreamLanguage.define(powerShell),
  diff: () => StreamLanguage.define(diff),
  patch: () => StreamLanguage.define(diff),
  dockerfile: () => StreamLanguage.define(dockerFile),
  docker: () => StreamLanguage.define(dockerFile),
  nginx: () => StreamLanguage.define(nginx),
  cmake: () => StreamLanguage.define(cmake),
  tex: () => StreamLanguage.define(stex),
  latex: () => StreamLanguage.define(stex),
};

export function normalizeCodeLang(raw) {
  if (!raw) return '';
  const parsed = parseCodeFenceInfo(raw);
  const lang = parsed.lang.toLowerCase();
  if (lang && Object.prototype.hasOwnProperty.call(LANGUAGE_FACTORIES, lang)) {
    return lang;
  }
  // Fallback: infer language from `title="Foo.hs"` extension when no explicit lang token is given.
  if (parsed.title) {
    const extMatch = parsed.title.toLowerCase().match(/\.([a-z0-9+]+)$/);
    if (extMatch && Object.prototype.hasOwnProperty.call(LANGUAGE_FACTORIES, extMatch[1])) {
      return extMatch[1];
    }
  }
  return '';
}

/**
 * Synchronous resolver for fenced code languages.
 */
export function resolveCodeLanguage(info) {
  const key = normalizeCodeLang(info);
  if (!key) return null;
  return cached(key, LANGUAGE_FACTORIES[key]);
}

/**
 * `@lezer/markdown` `parseCode` extension that receives the FULL `CodeInfo`
 * string (unlike `@codemirror/lang-markdown`'s built-in `codeLanguages` option,
 * which strips everything after the first whitespace and broke
 * ```` ```title="Merge.hs" haskell {2-3} ````).
 */
export function fullInfoCodeParserExtension() {
  return parseCode({
    codeParser: (info) => resolveCodeLanguage(info)?.parser ?? null,
  });
}

/**
 * Unified HighlightStyle for Markdown + all nested fenced code languages.
 *
 * CRITICAL: `t.monospace` intentionally sets ONLY `fontFamily` (never `color`),
 * because `@lezer/markdown` wraps entire `FencedCode` trees in `t.monospace` —
 * putting a color on `t.monospace` would override every nested syntax token!
 */
export const editorHighlightStyle = HighlightStyle.define([
  // Markdown document structure
  { tag: t.heading, fontWeight: '700', color: 'var(--ink)' },
  { tag: t.strong, fontWeight: '700' },
  { tag: t.emphasis, fontStyle: 'italic' },
  { tag: t.strikethrough, textDecoration: 'line-through', color: 'var(--muted)' },
  { tag: t.link, color: 'var(--accent)', textDecoration: 'underline' },
  { tag: t.url, color: 'var(--syn-type)' },
  { tag: t.monospace, fontFamily: 'var(--mono)' },
  { tag: t.quote, color: 'var(--muted)', fontStyle: 'italic' },
  { tag: [t.meta, t.processingInstruction], color: 'var(--faint)' },

  // Code syntax tokens (harmonized archival Light & charcoal Dark via --syn-* vars)
  {
    tag: [
      t.keyword,
      t.controlKeyword,
      t.definitionKeyword,
      t.moduleKeyword,
      t.operatorKeyword,
      t.modifier,
    ],
    color: 'var(--syn-kw)',
    fontWeight: '600',
  },
  {
    tag: [
      t.typeName,
      t.className,
      t.standard(t.typeName),
      t.definition(t.typeName),
      t.definition(t.className),
    ],
    color: 'var(--syn-type)',
  },
  {
    tag: [
      t.function(t.variableName),
      t.function(t.propertyName),
      t.definition(t.variableName),
      t.standard(t.variableName),
      t.labelName,
    ],
    color: 'var(--syn-fn)',
    fontWeight: '550',
  },
  {
    tag: [t.string, t.character, t.special(t.string), t.docString],
    color: 'var(--syn-str)',
  },
  {
    tag: [t.regexp, t.escape],
    color: 'var(--syn-op)',
  },
  {
    tag: [t.number, t.integer, t.float, t.bool, t.null, t.atom, t.unit],
    color: 'var(--syn-num)',
  },
  {
    tag: [t.comment, t.lineComment, t.blockComment, t.docComment],
    color: 'var(--syn-cmt)',
    fontStyle: 'italic',
  },
  {
    tag: [
      t.operator,
      t.arithmeticOperator,
      t.logicOperator,
      t.bitwiseOperator,
      t.compareOperator,
      t.updateOperator,
      t.definitionOperator,
      t.typeOperator,
      t.controlOperator,
      t.derefOperator,
    ],
    color: 'var(--syn-op)',
  },
  {
    tag: [
      t.propertyName,
      t.definition(t.propertyName),
      t.attributeName,
      t.namespace,
      t.self,
      t.special(t.variableName),
    ],
    color: 'var(--syn-prop)',
  },
  {
    tag: [t.tagName, t.angleBracket],
    color: 'var(--syn-tag)',
  },
  {
    tag: [t.macroName, t.annotation],
    color: 'var(--syn-meta)',
  },
  {
    tag: [t.variableName, t.local(t.variableName)],
    color: 'var(--syn-var)',
  },
  {
    tag: [t.punctuation, t.separator, t.bracket, t.paren, t.squareBracket, t.brace],
    color: 'var(--syn-punct)',
  },
  {
    tag: t.inserted,
    color: 'var(--syn-add)',
  },
  {
    tag: t.deleted,
    color: 'var(--syn-del)',
  },
  {
    tag: t.invalid,
    color: 'var(--syn-del)',
    textDecoration: 'underline wavy var(--syn-del)',
  },
]);
