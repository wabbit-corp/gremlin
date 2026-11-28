# wabbit-cli

`wabbit-cli` is an idiomatic Haskell port of Wabbit Consulting Corporation's
`one.wabbit:wabbit-cli`. One immutable, typed command algebra drives parsing,
help, usage, failure rendering, completion, Markdown/man pages, JSON schemas,
and command dispatch.

The library keeps effectful boundaries explicit. Argument filesystem checks use
a caller-supplied `FileSystem`; completion uses `CompletionRuntime`; installing
completion artifacts uses the narrower `CompletionWriter`; and runners write
through `RunChannels`. Pure `Identity` interpreters are enough for deterministic
tests.

```haskell
{-# LANGUAGE OverloadedStrings #-}

import qualified Data.Map.Strict as Map
import qualified Data.Text.IO as Text
import Wabbit.CLI

main :: IO ()
main = do
  let path = argument nonEmptyStringArgument (Just "path")
        (Just "Path to process") Normal
      tool = either (error . show) id (command "tool" "Example tool" path [] True)
      channels = RunChannels Text.putStrLn Text.putStrLn
  code <- runCommand (realCompletionRuntime Map.empty)
    (defaultParseConfig Map.empty) channels tool [] (\value _ -> Text.putStrLn value >> pure 0)
  print code
```

Build and verify with:

```sh
cabal test all --ghc-options=-Werror
cabal check
cabal sdist
```

See `DESIGN.md` for the legality/effect boundaries and `PORTING.md` for the
upstream feature and conformance inventory.
