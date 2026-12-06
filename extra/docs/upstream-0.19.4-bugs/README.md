# Elm 0.19.4 bugs, ready to report

Bugs in the Elm 0.19.4 release (tag `0.19.4`, f5406f6e, the revised binaries) that Lamdera
1.6 fixes, written up so they can go to elm/compiler as they are. Not reported yet: Mario
decides when. Same format as the 0.19.4-beta round (kept outside the repo in
`~/dev/projects/elm-0.19.4-beta-bugs`): each folder has a write-up and a small project (an
SSCCE) that shows the bug with the official binary (`elm-0.19.4-mac-arm.gz` from the
release page, `elm --version` 0.19.4) and a fresh `ELM_HOME`. In the commands, `elm` is that
binary.

The full list of where Lamdera differs from upstream is
[../upstream-divergence.md](../upstream-divergence.md).

## Still to report

| # | Bug | How serious | Official 0.19.4 | 0.19.3 | Lamdera 1.6 | Our fix |
|---|-----|-------------|-----------------|--------|-------------|---------|
| [01](01-more-than-256-type-variables-hangs/) | A type with more than 256 unnamed type variables of one kind never finishes type checking | Medium: the compiler hangs on valid code | Hangs | Compiles | Compiles | f352f616 |

## Fixed upstream since the release, no report needed

| # | Bug | Upstream's fix | What we did |
|---|-----|----------------|-------------|
| [02](fixed-upstream/02-let-wildcards-run-in-reverse/) | `_ =` let bindings run in reverse order, so `Debug.log` lines in a `let` print backwards | eb43ab64 on `main` (2026-12-03), in the parser | Merged it (9d2b48d3) and dropped ours, 7a307abf's part in `toNodes` (9ec9f87b): the two together reverse the order twice |

Upstream status, 2026-12-06: Lamdera has merged upstream `main` at 3cf03584 (9d2b48d3).
Nothing upstream touches 01: `main`'s `Type/Type.hs` still counts names in a byte
(`plusWord8#` in `incrState`).
