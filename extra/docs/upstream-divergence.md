# Where we differ from upstream Elm

Places where Lamdera changes how upstream's own code behaves: bugs we fix ahead of
upstream, and behaviour we keep on purpose. Lamdera's additions (`extra/`, Wire3,
Evergreen, `lamdera live`) are not listed.

Each change is in its own commit, and the code carries an `@LAMDERA` comment saying why.

Upstream as of 2026-11-06: the `0.19.4` branch of elm/compiler is still at the
`0.19.4-beta` tag (0b0d3f8d), and `main` is at 0.19.3. None of the bugs below is fixed
upstream yet.

Upstream as of 2026-12-04: the `0.19.4` tag (f5406f6e, "better record type inference",
the revised 0.19.4 binaries) is merged. Most of the 0.19.4-beta bugs below are fixed there,
and for those we dropped our fix and took upstream's code: see "Fixed upstream in 0.19.4".
`main` has one more commit, 58d72255 (TOO MANY ARGS said "got 3" for four arguments),
which is not in the tag or in the released binaries, and not merged.

Upstream as of 2026-12-06: `main` up to 58d72255 is merged too (9a9d9084), to match the
binaries Evan re-cuts with it. Then `main` at 3cf03584 (9d2b48d3): eb43ab64 ("preserve
order of unnamed bindings") fixes the let destructure order, so our fix for it is dropped
(9ec9f87b, see "Fixed upstream in 0.19.4"); f03c6515 (`elm diff` on {}) and 3cf03584 (a
typo) touch nothing we patch.

The 0.19.4 bugs below that we fix and upstream doesn't know about (now only the >256 type
variables hang) are written up ready to report, each with an SSCCE, official vs our behaviour, cause and fix, in
[upstream-0.19.4-bugs/](upstream-0.19.4-bugs/README.md).


## At each upstream release

For each entry below:

1. Merge the release.
2. Check whether upstream changed the code our fix touches. If it did, read their fix.
3. Take our fix out, build, and run `stack test --test-arguments Test.Upstream0194`.
   If the entry's case still passes, upstream's fix covers it: drop ours and update this
   file. If it fails, keep ours and tell upstream if they don't know.

Entries marked "no test" need checking by hand, as described in the entry.

Then run the community Elm test suite with `test/elm-test-suite.sh` (add `--compare
elm-0.19.x` for the release, once it is on npm, to see where we differ from it), and update
`test/elm-test-suite.expected`.


## Elm 0.19.4-beta bugs we fix

| Bug | Our commit | Upstream knows | Test case |
|-----|------------|----------------|-----------|
| Docs for an extensible alias given an extensible record (`type alias B a = A { a \| x : Int }`, `A` itself `{ a \| ... }`) never finish and use memory until the machine runs out. Docs are built for every dependency, so any app depending on such a package does too (canceraiddev/elm-form-builder: 73GB). `extend` in `I.dealias` looked an already substituted record's variable up again. We do what `Type.Type`'s `goExtRec` does. 0.19.4 final fixes the `TExtRec` case the same way (7043af45), but still maps over the already substituted arguments of a `TAlias`, so we keep that part | see `Elm/Interface.hs` | Reported by someone else (as a `--docs` hang) | docs for an extensible alias given an extensible record |
| Type variable indexes past 254 wrap in `.elmi` files: `E.array8` escapes the count but the indexes are written as a bare byte. Plain Elm needs over 255 type variables in one annotation to reach it, Lamdera's generated Wire3 codecs reach 510 | 727dcb9a | Not reported | No test. The commit message describes the case |
| More than 256 unnamed type variables of one kind (`a`-like, `comparable`-like, ...) in one type: the type check never finishes and memory grows. `toRegistry` counts the names it made per kind in a byte, which wraps at 256, and then asks for the next name forever, as every name it can make is taken. An unannotated function of 257 arguments shows it, and Lamdera's generated Wire3 decoders reach 510. In the official 0.19.4 binary too (not in 0.19.4-beta, whose namer was different). We count in machine words | f352f616, see `Type/Type.hs` (`initState`) | Not reported: written up in [upstream-0.19.4-bugs/01](upstream-0.19.4-bugs/01-more-than-256-type-variables-hangs/README.md) | more than 256 unnamed type variables of one kind |
| A type variable unified with an alias becomes the type the alias stands for (`unifyFlex`), so inferred types lose their aliases: errors show whole records where 0.19.1 to 0.19.3 name the alias, and records are compared field by field. We keep the alias, except one that stands for a bare type variable (`type alias Id a = a`), which would make `x` and `toId x` in one list an INFINITE TYPE, as in 0.19.1 to 0.19.3 | see `Type/Unify.hs` | Not reported | Test.CompilePerf, unannotated uses get the types 1.4.0 infers; Test.Upstream0194, a value used as itself and as an alias of its own type variable |


## Fixed upstream in 0.19.4

0.19.4-beta bugs we fixed first, that 0.19.4 final (or `main` after it, where the entry
says so) fixes too. At the merge we took
upstream's code and dropped ours (keeping the `@LAMDERA` comments, which now say so), and
the cases in Test.Upstream0194 still pass.

| Bug | Our commit | Upstream knows | Test case | Upstream's fix |
|-----|------------|----------------|-----------|----------------|
| Recursive top-level functions are missing from the JS output, `List.foldl` included (`optRecDefs` folds over `defs`, not `def : defs`) | 5906932a | Reported by someone else, with this fix | recursive top-level functions are in the JS output | cb53f058 |
| A port module can't expose its ports (`toInterface` leaves the ports out) | 6662f240 | Reported by someone else, no cause given | a port module can expose its ports | 411df7ec (with an effect module's command and subscription) |
| AMBIGUOUS NAME for a type exposed by two imports, so elm-geometry 3.11.0 and 4.0.0 don't build. We bring back 0.19.1's rule for types exposed by name: the later import wins. Possibly intended upstream | a2761c82 | Reported by someone else (the `Json.Decode.Value` / `Json.Encode.Value` case) | a type exposed by two imports...; Json.Decode.Value and Json.Encode.Value both exposed | c7f7b670 (a later import's type always wins, exposed by name or by (..)) |
| A `.elmi` with an unannotated record function reads back corrupt, or the read hangs (`eOrder` writes no order for unordered fields) | aaba6a09 | Reported by someone else, cause given, no fix | an unannotated record function's .elmi reads back... | eb8ac039 (a tag before the order: 0 unordered, 1 ordered; the `.elmi` format is upstream's again) |
| `ident x = x` is exported as `a -> b` (`getFlex` stores the unnamed variable back) | 18f564dd | Being reported by us (Elm Slack) | an unannotated identity function is exported as a -> a | 1dea33e7 |
| `Map.!` crash on unannotated mutually recursive functions (`toUniques` never clears its marks) | 18f564dd | Being reported by us (Elm Slack) | unannotated mutually recursive functions | a2d381ea |
| `initState` writes 16 bytes into a 5 byte array. It can crash the GC when the array ends a nursery block | 18f564dd | Being reported by us (Elm Slack) | No test: an Elm build can't show it. Build `Type/Type.hs` with `-fcheck-prim-bounds` and `initState` NOINLINE: compiling `ident x = x` must not stop with "out of bounds array access" | 21da0642 |
| Two extensible records that each have a field the other lacks: INFINITE TYPE, or an Int/String mismatch let through (`unifyExtExt` unifies each row with its own record's extra fields) | ad2e9e83 | Reported by someone else, cause suspected, no fix | two extensible records...; the same field used as an Int and a String... | 1560565a |
| An alias of a function type in an annotation gives the arguments the alias's own variables: wrong TYPE MISMATCH, or a bus error (`canTypedArgs` doesn't fill in the alias's arguments) | a35403ea | Reported by someone else (both symptoms), cause suspected | an alias of a function type in an annotation | 338f53a4 |
| Crash in the hint for 2 or 3 unexpected record fields (`problemToHint` lists `expected`, which is empty) | 9ccf2406 | Reported by someone else, unsure of the fix | the hint for two unexpected record fields | a55f4e5d (D.commaSep takes a non-empty list) |
| Segfault or bus error type checking deeply nested lets (20 is enough) (`nearestSquare` returns the bit length, not the next power of two) | see `Type/Pools.hs` | Reported by someone else, with this fix | deeply nested lets | 763af4e8 |
| `()` is comparable (`unifyFlexWithStructure` merges `Unit1` with a comparable flex). We reject it, as 0.19.3 did | see `Type/Unify.hs` | Reported by someone else | () is not comparable | 367b3a8e |
| `_ = ...` let bindings run in reverse source order, so `Debug.log` lines in a let print bottom to top (`toNodes` numbers destructures first to last, and `Graph.toSCC` emits unconnected nodes highest name first). We numbered them last to first (until upstream fixed it), so destructures (`_`, tuples, records) run in source order among themselves, as `_` ones did up to 0.19.3 | 7a307abf (dropped in 9ec9f87b) | Reported by beta testers against the 0.19.4 binaries (a `Debug.log` before a crash in a let no longer prints). Written up in [upstream-0.19.4-bugs/fixed-upstream/02](upstream-0.19.4-bugs/fixed-upstream/02-let-wildcards-run-in-reverse/README.md) | let destructures run in source order; and elm-test-suite's elm/DebugLogOrderingTest | eb43ab64 on `main`, after the tag (in the parser: `chompLetDefs` hands the definitions over last first). Ours and upstream's together reverse the order twice, so ours had to go |
| An alias of the empty record (`type alias Empty = {}`) has no constructor, so `Empty` is not a value. 0.19.1 had one: the value `{}`. eriktim/elm-protocol-buffers 1.2.0 uses it, so it and every package depending on it (elm-grpc) fail to build. 0.19.4 handles `{}` apart from records with fields, and only those get a constructor | see `Canonicalize/TypeDecl.hs` | Reported by someone else | an alias of the empty record has a constructor, in its module and imported | d89100b9 (a CRecord with no fields) |


## Older upstream bugs we fix

| Bug | Our commit | Upstream knows | Check |
|-----|------------|----------------|-------|
| Unifying two records with the same flexible row tail and fields of their own on both sides never finishes (0.19.1 too). We report a TYPE MISMATCH, as a rigid row tail already did. Wire3's codecs for such types ran `lamdera make` out of memory | c4e3909d | Not reported | The repro in the commit message must be a TYPE MISMATCH within a second |


## Behaviour we keep on purpose

| What | Our commit | Why |
|------|------------|-----|
| Applications at any Elm 0.19.x up to the compiler's own version build. Upstream 0.19.4 accepts only 0.19.4 | c7ecddec | Existing apps and packages keep building without editing elm.json. Test.MultiVersion |
| The type checker and builder performance work (deferred alias bodies, closed types outside the pools, the interface type table, the build scheduler, and so on) | from 1e5b0301 on | Large Lamdera apps compile much faster. It changes upstream's `Type/`, `Build`, and the `.elmi` format, so every upstream merge in those files needs care. Test.CompilePerf and Test.ElmiTypeTable cover it, and `.elmi`/`.elmo` should match the previous release byte for byte on real apps |
| Types without type variables are built when something looks at them (`Type/Closed.hs`). 0.19.4 builds an alias's whole body for every mention of it: with a record of 16,000 fields passed to thousands of functions, a build of 14s took over 3 minutes | see `Type/Closed.hs` | As above. Test.CompilePerf |
| The record of an alias with type variables keeps its fields as types over the alias's arguments (`TypeRec1`), and only the fields something reads are built, with the rank of the record. 0.19.4 builds all of them for every mention of the alias | see `Type/Closed.hs` | As above, for `type alias Translations msg = { ... }`. Test.CompilePerf, and Test.Upstream0194 (records of aliases with type variables) |
| A module compiles again when something it uses has changed, not whenever the interface of an import has (`Elm/Uses.hs`, STILL CURRENT in `Build.hs`). `.elmi` files have the project's aliases by name, and each module has an `.elmu` file with what it uses | see `Elm/Uses.hs` | Adding a value to a module that hundreds import compiles one module, not hundreds. Test.Recompile |


## Not yet fixed by us

Still present in 1.6.0. We leave these to upstream, unless an app turns out to need one
before then. Reported upstream by someone else, unless the entry says otherwise:

- (none left from 0.19.4-beta, see below)

Fixed by the 0.19.4 merge, checked against the official 0.19.4 binary:

- A module's name isn't checked against its file path. (4cf0fcc4: MODULE NAME MISMATCH)
- Two ports with the same name, or a port and a value with the same name, compile.
  (6eccccae: NAME CLASH)
- Errors print `List.List Int` instead of `List Int`. (e513f4fe)
- BAD TYPE ANNOTATION counts one too many arguments ("3 arguments" for `f x y`).
  (17448892)

Present in the official 0.19.4 binary (reported by beta testers; Evan is on them):

- TOO MANY ARGS says "got 3" for `Html.div [] [] [] []`, which has four. Fixed on upstream
  `main` (58d72255, after the tag), merged in 9a9d9084: 1.6 says "got 4".
- `same : List (WithId record) -> List (WithId record)` applied to a `List (WithId Item)`
  (`type alias WithId r = { r | id : String }`, `Item = { id : String }`) gives TYPE
  MISMATCH "List (WithId {})" vs "List (WithId Item)". 0.19.1 compiles it.
