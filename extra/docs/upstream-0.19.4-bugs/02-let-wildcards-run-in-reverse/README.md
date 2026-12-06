# `_ =` let bindings run in reverse order

Still in the 0.19.4 release, as in 0.19.4-beta (where we wrote it up as beta bug 11). The
`_ = ...` bindings of a `let` (and other destructures: tuples, records) run last first. Up to
0.19.3 they ran in source order, so `Debug.log` lines in a `let` printed top to bottom; in
0.19.4 they print bottom to top. Elm does not promise an order, but people rely on this one
when debugging: a beta tester reported that a `Debug.log "before"` ahead of a crashing
binding no longer prints.

The community test suite (github.com/eco-lang/elm-test-suite) catches it with
`elm/DebugLogOrderingTest` and `elm/ListMapTemplateCtorTest`.

## Reproducing Elm code

`src/Main.elm`:

```elm
module Main exposing (main)


main : Program () () ()
main =
    let
        _ =
            Debug.log "a" "start"

        _ =
            Debug.log "b" "second"

        _ =
            Debug.log "c" "end"

        x =
            Debug.log "x" "named"
    in
    Platform.worker
        { init = \_ -> ( (), Cmd.none )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
```

```
elm make src/Main.elm --output=main.js
node -e "require('./main.js').Elm.Main.init()"
```

| Compiler | Prints |
|----------|--------|
| official 0.19.4 | `c: "end"`, `b: "second"`, `a: "start"`, `x: "named"` |
| official 0.19.3 | `a: "start"`, `b: "second"`, `c: "end"`, `x: "named"` |
| Lamdera 1.6 (with the fix) | `a: "start"`, `b: "second"`, `c: "end"`, `x: "named"` |

The beta tester's case shows it too:

```elm
main =
    let
        _ = Debug.log "before" ()
        _ = Debug.log "app strict" ((\_ -> 1) (Debug.todo "x"))
    in
    Html.text "done"
```

Official 0.19.4 crashes with the TODO and never prints `before: ()`. Lamdera 1.6 prints it,
then crashes.

## Cause & fix

`sort` in `compiler/src/Canonicalize/Expression.hs` (line 633 at the tag) orders a `let`
with `Graph.toSCC (toNodes defs)`. `toNodes` (line 687) names each destructure `$0`, `$1`, ...
in source order (`tempName`, line 722). `Graph.toSCC` sorts the nodes by name and emits
nodes with no edges between them in reverse index order, so `$2` comes before `$1` before
`$0`. In 0.19.3 every `_` destructure got the same name from `fromManyNames []`, and the
stable sort kept them in order.

Fix (Lamdera 7a307abf): number the destructures last to first, starting `toNodes`'s counter
at the number of destructures minus one and counting down. All destructures, `_`, tuples and
records alike, then run in source order among themselves. Where they fall among named
definitions still depends on the names, as it does in every version.

Test: Test.Upstream0194 "let destructures run in source order", and the two elm-test-suite
tests above.

## Upstream since the release

`main` has eb43ab64 "preserve order of unnamed bindings" (2026-12-03), which changes
`chompLetDefs` in `compiler/src/Parse/Expression.hs` to return the definitions without
`reverse` (line 498 at the tag). That looks like Evan's own fix for this, made where the
definitions are parsed instead. Lamdera has not merged it. Before merging it: check the SSCCE
above with both changes in, since together they could reverse the order twice; if upstream's
alone gives source order, drop ours (7a307abf) as the other upstream-fixed entries were.
