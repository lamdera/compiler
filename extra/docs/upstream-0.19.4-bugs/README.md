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

| # | Bug | How serious | Official 0.19.4 | 0.19.3 | Lamdera 1.6 | Our fix |
|---|-----|-------------|-----------------|--------|-------------|---------|
| [01](01-more-than-256-type-variables-hangs/) | A type with more than 256 unnamed type variables of one kind never finishes type checking | Medium: the compiler hangs on valid code | Hangs | Compiles | Compiles | f352f616 |
| [02](02-let-wildcards-run-in-reverse/) | `_ =` let bindings run in reverse order, so `Debug.log` lines in a `let` print backwards | Low: the order is unspecified, but 0.19.1 to 0.19.3 used source order | Reverse | Source order | Source order | 7a307abf |

Upstream status, 2026-12-06: `main` has eb43ab64 "preserve order of unnamed bindings"
(after 58d72255, the last commit Lamdera has merged), which looks like Evan's own fix for
02, made in the parser instead. See 02 before merging it: with our fix as well, the order
could be reversed twice. Nothing upstream touches 01.
