# tooling

status: active · decided 2026-12-10 · trimmed 2026-12-10

- build: cabal 3.12, `cabal.project` pins `index-state`. no compiler pin — builds on ghc 9.6+ (ci uses 9.10.3)
- deps: base + text + containers (boot package; Map/Set/Seq keep untrusted input n log n). hand-rolled lexer + token pattern matching, no parser library
- format: fourmolu 0.21.1.0, config in `fourmolu.yaml` (4-space, leading commas, 100 cols)
- lint: hlint, ci fails on suggestion
- tests: tasty + tasty-golden, `test/golden/X.sql` → `X.mmd`, auto-discovered. expectations are hand-written; `make accept` regenerates, review the diff. tasty-hunit for `test/Injection.hs` (inline cases) and `test/Scaling.hs` (pathological shapes at 64k/256k, 2s bound; output bytes per input byte; allocation per input byte on a wide untyped table, a stand-in for cpu)
- ghc warnings: -Wall + -Wunused-packages + -Wmissing-export-lists et al, in a common stanza

distribution (ci, never run yet — no remote):
- one build matrix: linux static musl in `quay.io/benz0li/ghc-musl:9.10.3`, macos arm64 + x86_64, windows x86_64
- `v*` tag → github release with binaries + SHA256SUMS
- third-party actions pinned to commit sha, musl image by digest

dropped as over-engineering: megaparsec plan, hspec/tasty-hspec, `with-compiler` pin + its ci workaround, cache restore/save steps, dependabot.
