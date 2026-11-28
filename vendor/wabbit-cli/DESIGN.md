# Design

This package follows `stdlib/DESIGN.md`: data and plans compose; authority does
not. `Opts m a` is the immutable typed command algebra. Functor, Applicative,
Alternative, validation, repetition, exclusivity, global scope, and subcommands
remain algebra nodes until an interpreter is selected.

Parsing, usage, help, schema, docs, failure, and completion are independent
interpretations of that algebra. The parser performs a bounded, catalog-driven
tokenization pass before interpretation so option clustering and lookahead do
not depend on Applicative traversal order. `Validation` accumulates independent
issues; the operational `flatMapValidation` is named explicitly because a Monad
instance would conflict with that Applicative.

Effects are capability records:

- `FileSystem` grants only path predicates used by argument validation.
- `CompletionRuntime` grants environment data and candidate enumeration.
- `CompletionWriter` grants directory creation and one textual artifact write.
- `RunChannels` grants stdout/stderr writes.

The real IO interpreters catch expected filesystem failures at their boundary.
Pure/fake interpreters support deterministic authority-negative tests.

`Command` construction and `parseCommand` validate the public command algebra.
Raw constructors remain available for advanced algebra inspection and upstream
robustness tests; standalone `parseOpts` intentionally interprets that raw
algebra and reports bounded runtime diagnostics such as a non-consuming
repetition. Raw data is not permission to perform IO. `command` is the legal
public command-schema boundary.

Canonical writing is separate from preservation: completion artifacts are pure
values, and `writeCompletion` separately validates the filename is one confined
path segment before invoking a writer capability.
