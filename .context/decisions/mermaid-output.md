# mermaid output rules

status: active · decided 2026-12-10

checked against mermaid docs + rendered with mermaid-cli 12.2.0 (every golden .mmd renders).

- entity name: bare if `[A-Za-z_][A-Za-z0-9_]*`, else double-quoted. schema qualifier dropped
- attribute type: words joined by `_`, parens/brackets kept, anything else (commas included) → `_`; `numeric(10,2)` → `numeric(10_2)`. commas do render on 12.2 but docs disallow them and github lags, so stay conservative. empty type → `any`
- attribute name: non `[A-Za-z0-9_]` → `_`; leading digit gets a `c` prefix (mermaid rejects it), leading `_` is fine
- keys: `PK`, `FK`, `UK`, combined as `PK, FK`
- relationship: `parent <l>--<r> child : "fk cols"`. parent end `||` if all fk cols not null else `|o`; child end `o|` if a pk/unique set ⊆ fk cols else `o{`
- `[x]` is an identifier only when non-empty and non-numeric — `text[]` / `int[3]` are postgres arrays
