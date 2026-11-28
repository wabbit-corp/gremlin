# Porting and conformance inventory

Oracle revision: `88988937065e8576c6e7d01749ac41790641f0aa`.

The Haskell suite groups closely-related upstream cases into table-driven
assertions. `scripts/run-conformance.sh` runs both projects and prints the
upstream test-name inventory for a manual audit. It is an oracle runner, not a
claim that Kotlin tests can execute Haskell code directly.

| Upstream family | Cases | Status and Haskell coverage |
|---|---:|---|
| `ArgumentSpec` | 25 | `argumentTests`: stable issues; string/blank; fixed-width and big numerics; Kotlin float forms; boolean; URI/UUID; path metadata and lexical boundaries; choice/enum; explicit fake filesystem short-circuiting. |
| `CompletionSpec` | 79 | **Partial.** `completionTests` covers the programmatic model/resolver, scoped and attached option values, optional values, `--`, globals/exclusivity, static/dynamic candidates and metadata matching, protocol escaping, artifact confinement/writer errors, and renderer safety. Generated Bash is exercised by an actual Bash process for root/nested scopes, static and attached values, and inherited exclusivity. Generated Zsh is executed for root/static-value cases, but currently delegates its plan to Bash and therefore requires Bash at runtime. Fish has generation-level scope/value assertions only; it does not yet have the upstream executed-shell/state-machine coverage. |
| `DocsSpec` | 9 | `docsTests`: Markdown and roff structure, escaping/injection, aliases, subcommands, defaults, deterministic man metadata, suggestions, and expanding code/fence delimiters. |
| `FailureRenderingSpec` | 9 | `failureTests`: grouped output, usage/help hints, accepted/nearest values, parse aliases, ANSI, and nested command scoping. |
| `HelpSpec` | 19 | `helpTests`: exact section/usage structure, visibility, alignment/defaults, nested paths/aliases/globals, help outcomes, repetition, exclusive groups, and deprecation. |
| `OptsSpec` | 43 | **Partial.** `validationTests`, `parserTests`, and `usageTests` cover construction validation, Applicative composition, alternatives, exclusivity, repetition/cardinality, flag helpers, globals, aliases/collisions, positional/subcommand restrictions, and hidden/help-only fallback rules. Construction-time exception parity is adapted to checked `Either`/parse boundaries. |
| `ParserSpec` | 56 | **Partial.** `parserTests` covers catalog tokenization, order-independent clusters, attached/separate values, optional lookahead, unknown suggestions, terminator, duplicate/deprecation issues, help priority, globals, nested command scope, commitment, defaults, repetition, environments, and failure/warning preservation. The suite is behavior-oriented but is not yet a machine-checked one-to-one mapping of all 56 upstream test identities. |
| `RunnerSpec` | 5 | `runnerTests`: completion-first dispatch, malformed protocol fallback, stdout help, stderr failure, and parsed value/success-issue delivery. |
| `SchemaSpec` | 6 | **Partial.** Explicit stable JSON encoders exist and cross-surface tests cover defaults/help; the six exact upstream compact/pretty JSON goldens still need direct Haskell assertions. |
| `UsageSpec` | 18 | `usageTests`: all 18 upstream usage shapes, plus a three-level inherited-global ordering regression. |
| `ValidatedSpec` | 2 | `validationTests`: both-failure accumulation and issue-preserving sequencing, plus mixed-side warning and Applicative-law regressions. |

## Intentional Haskell adaptations

- Applicative syntax replaces Kotlin `mapN`/`zip` overloads and works at any
  arity; the tests include observation through composed parsers rather than AST
  constructor equality.
- Java `Path` values are represented as `FilePath`. Empty paths are accepted to
  match `Paths.get("")`; embedded NUL is rejected.
- `renderHelpAt` and documentation path resolution return `Either ParseIssue`
  rather than throwing on an unknown path.
- Java URI values are preserved as validated `Text`. The validator enforces an
  absolute RFC-style scheme, nonempty scheme-specific part, escapes, brackets,
  and forbidden characters, but does not expose Java's URI object model.
- Raw algebra constructors are public for expert tooling and upstream robustness
  cases. `command` and `parseCommand` validate command schemas; standalone
  `parseOpts` deliberately accepts raw algebra so malformed repetition reaches
  its bounded runtime diagnostic, matching the upstream robustness contract.

## Known completion gap

This snapshot does not claim direct execution of all 79 upstream completion
cases against Haskell output. Bash has a useful executed integration subset;
Zsh currently depends on Bash; Fish remains generation-tested. The oracle
script runs Kotlin's 271 tests and the Haskell suite independently and checks
the upstream inventory count. It does not establish case-by-case differential
equivalence.

The behavior-derived test suite is licensed under the same MIT License as the
library.
