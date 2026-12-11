# ddl-to-erd

## what this is

a very small, portable tool that parses sql ddl statements and generates portable mermaid erd diagrams from them.

## architecture

single module `src/DdlToErd.hs` (`ddlToMermaid :: Text -> Text`, pure, total): lexer → split statements on top-level `;` → `create table` / `alter table ... add` → tables → emit. `app/Main.hs` is file-or-stdin in, stdout out.

## active decisions

- [tooling](decisions/tooling.md) — cabal, base + text only, fourmolu, hlint, tasty golden, static musl + mac + win ci
- [mermaid output](decisions/mermaid-output.md) — sanitization + cardinality rules, render-verified

## patterns

[none yet — patterns emerge from practice]

## research

[none yet — research findings are promoted from .thinking/research/]

---

*context established: 2026-12-10*
*last updated: 2026-12-10*
