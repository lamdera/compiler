# `_ =` let bindings run in reverse order (fixed upstream in eb43ab64)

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
| Lamdera 1.6 | `a: "start"`, `b: "second"`, `c: "end"`, `x: "named"` |

The beta tester's case shows it too:

```elm
main =
    let
        _ = Debug.log "before" ()
        _ = Debug.log "app strict" ((\_ -> 1) (Debug.todo "x"))
    in
    Html.text "done"
```

Official 0.19.4 crashes with the TODO and never prints `before: ()`. Lamdera 1.6 (and
upstream `main` since eb43ab64) prints it, then crashes.

## Cause & fix

`sort` in `compiler/src/Canonicalize/Expression.hs` (line 633 at the tag) orders a `let`
with `Graph.toSCC (toNodes defs)`. `toNodes` (line 687) names each destructure `$0`, `$1`, ...
in source order (`tempName`, line 722). `Graph.toSCC` sorts the nodes by name and emits
nodes with no edges between them in reverse index order, so `$2` comes before `$1` before
`$0`. In 0.19.3 every `_` destructure got the same name from `fromManyNames []`, and the
stable sort kept them in order.

Lamdera's first fix (7a307abf, dropped in 9ec9f87b for upstream's, see below): number the
destructures last to first, starting `toNodes`'s counter
at the number of destructures minus one and counting down. All destructures, `_`, tuples and
records alike, then run in source order among themselves. Where they fall among named
definitions still depends on the names, as it does in every version.

Test: Test.Upstream0194 "let destructures run in source order", and the two elm-test-suite
tests above.

## Fixed upstream: no report needed

Upstream `main` fixed it on 2026-12-03 with eb43ab64 "preserve order of unnamed bindings",
after the 0.19.4 tag: `chompLetDefs` in `compiler/src/Parse/Expression.hs` returns the
definitions without `reverse` (line 498 at the tag), so `toNodes` gets them last first and
the first destructure gets the highest name. Lamdera merged upstream `main` at 3cf03584
(9d2b48d3), which includes it, and dropped its own fix in 9ec9f87b, since the two together
reverse the order twice.

`src/Matrix.elm` (`elm make src/Matrix.elm`, then run it as above; each line is labelled)
has the SSCCE above plus `_` mixed with named, tuple and record
bindings, twelve `_` bindings, destructures only, nested lets in a binding and in the body,
and a let in a lambda. It was built five ways. The `_` cases:

| Compiler | Prints |
|----------|--------|
| official 0.19.3 | a, b, c, x |
| official 0.19.4 | c, b, a, x |
| our fix alone (7a307abf) | a, b, c, x |
| upstream's fix alone (eb43ab64) | a, b, c, x |
| both fixes | c, b, a, x |

Upstream's alone and ours alone gave the same order in every case, so upstream's fix
covers ours; both together give official 0.19.4's order again.
