# Tests

`stack test` runs everything; `stack test --test-arguments "Test.JsOutput"` runs one scope.
A test whose tools are missing fails and names what is missing. None are skipped.

On PATH:

| What | For |
|---|---|
| `lamdera` | The compiler under test: put the one you just built first on PATH, several tests run it as a program |
| `node`, `npm` | Running generated code, and the elm-pages test |
| `elm-format` 0.8.7 | The migration generator: `npm install -g elm-format@0.8.7` |
| `git` | The elm-pages test and the CLI tests |

elm-pages needs no install of its own: its test clones and installs the version it is about.

Tests that build with an ELM_HOME of their own copy the package sources from
`~/.cache/lamdera-tests` (`test/Test/ElmHome.hs`), which fills itself, trying again when a
download fails. It is safe to delete.

Also:

- `~/elm-home-elmx-test` and `~/lamdera/overrides/packages` must exist (`mkdir -p`).
- `Test.WireSchema` needs `runtime/js/wireSchema.js` from the platform repo, which is private.
  It looks in `~/dev/projects/lamdera/runtime/js/wireSchema.js`, or where
  `LAMDERA_WIRE_SCHEMA_JS` says. Without access to that repo, its three decoding cases fail.
