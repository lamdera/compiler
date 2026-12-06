# More than 256 unnamed type variables of one kind: type checking never finishes

A definition whose inferred type has more than 256 unnamed type variables of the same kind
(plain `a`-like ones here; the same goes for `comparable`, `appendable`, `compappend` and
`number`) makes `elm make` spin forever. 256 is fine. 0.19.3 and 0.19.4-beta compile it; the
namer that 0.19.4 introduced does not.

Plain Elm needs an unusual program to get there, but generated code does: Lamdera's
generated (unannotated) Wire3 decoders reach 510 type variables in a large app.

## Reproducing Elm code

`src/Main.elm` is one unannotated function of 257 arguments, `x1` to `x257`:

```elm
module Main exposing (many)


many x1 x2 x3 {- ... -} x257 =
    ()
```

```
elm make src/Main.elm --output=/dev/null
```

| Compiler | Result |
|----------|--------|
| official 0.19.4 | still running after 60s (2.1GB resident), never finishes |
| official 0.19.3 | `Success! Compiled 1 module.` (1.1s) |
| Lamdera 1.6 (with the fix) | `Success! Compiled 1 module.` (0.1s) |
| any of them, 256 arguments | `Success!` |

## Cause & fix

`toRegistry` in `compiler/src/Type/Type.hs` (line 289 at the tag) names the unnamed
variables of a type with one counter per kind, kept in a byte array by `initState 5#` and
bumped by `incrState` (line 331) with `plusWord8#`. The 257th name of one kind wraps the
counter back to 0, so `go` (line 305) gets `a` again, which `Map.member var named` (line
307) finds taken, and asks for the next one. Every name the counter can now give (`a` .. `z`,
`a1` ..) is taken, so it never stops.

Fix (Lamdera f352f616): keep the counters in machine words. `initState` allocates `len *# 8#`
bytes and `incrState` uses `readWordArray#` / `writeWordArray#` / `plusWord#`. The
generators already take any `Int`.

```haskell
initState len =
  IO $ \s0 ->
    case newByteArray# bytes           s0 of { (# s1, mba #) ->
    case setByteArray# mba 0# bytes 0# s1 of {    s2         ->
      (# s2, NameState mba #)
    }}
  where
    bytes = len *# 8#

incrState offset (NameState mba) mk =
  IO $ \s0 ->
    case readWordArray#  mba offset                   s0 of { (# s1, w #) ->
    case writeWordArray# mba offset (plusWord# w 1##) s1 of {    s2       ->
      (# s2, mk (I# (word2Int# w)) #)
    }}
```

Test: Test.Upstream0194 "more than 256 unnamed type variables of one kind" (300 arguments,
with a time limit).
