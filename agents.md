CRITICAL: always source .envrc before running any commands

Build binary with `stack install`

Wire codec roundtrip fuzz tests (local, not CI): see `test/scenario-alltypes/README.md`


## Branches and remotes

- `lamdera-next` is the one dev branch, the tip of unreleased work. `master` tracks Elm upstream.
- `distribute` follows `lamdera-next`, and CI builds the lamdera-next binaries from it.
- Release branches like `v1.5.1`, and tags, are cut only at release.
- Push to public `origin` as normal, and scan the commits first (secrets, customer and app names).
  `internal` (lamdera/compiler-internal) mirrors it, and is used alone only for
  security-sensitive fixes.
- No per-version next branches (`lamdera-next-1.6.0` is retired).
