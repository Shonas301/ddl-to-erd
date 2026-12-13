# mermaid output rules

status: active · decided 2026-12-10

checked against mermaid docs + rendered with mermaid-cli 12.2.0 (every golden .mmd renders).

- entity name: bare if `[A-Za-z_][A-Za-z0-9_]*`, not a mermaid keyword (`class`, `end`, `one`, `many`, `to`, `style`, …) and not ending in `direction` (a column-less line would join the next one into a direction statement); else double-quoted. schema qualifier dropped. cut to 128 utf-8 bytes on a char boundary, since the child name repeats per fk (128 chars of 4-byte `𝕏` blew a 64k input past 1 MiB out). blank (only spaces) → `_`, mermaid throws on `" "`. distinct tables (fk targets never created included) that render alike after scrub/cut get `_2`, `_3`, … in first-seen order, skipping any name a table already has; mermaid merges same-named blocks otherwise (2026-12-12)
- quoted names + fk labels (untrusted, 2026-12-12): drop control / format / line-separator chars and `` " % \ { } < > ; ` $ ~ ﬂ ¶ `` — newlines, `%%{init}%%` directives, html tags, `#x;` entities, markdown strings, `$$…$$` katex (`"$$#$$"` fails the whole render), `~x~` generics and mermaid's own `ﬂ°x¶ß` entity encoding (decodes to visible `<img …>` text). `*` / `_` stay: markdown bold/italic is cosmetic and `_` is ordinary in identifiers. `fa:fa-x` still renders an icon `<i class>`, cosmetic too. `direction tb` (any case, bt/lr/rl too) inside one becomes `direction_tb`, mermaid lexes that anywhere on a line. empty after that → `_`
- attribute name or type starting with a bare `pk` / `fk` / `uk` word gets `_` after it (`pk` → `pk_`), mermaid lexes it as a key marker otherwise
- attribute type: words joined by `_`, parens/brackets kept, anything else (commas included) → `_`; `numeric(10,2)` → `numeric(10_2)`. commas do render on 12.2 but docs disallow them and github lags, so stay conservative. empty type → `any`
- attribute name: non `[A-Za-z0-9_]` → `_`; leading digit gets a `c` prefix (mermaid rejects it), leading `_` is fine
- keys: `PK`, `FK`, `UK`, combined as `PK, FK`
- relationship: `parent <l>--<r> child : "fk cols"`. parent end `||` if all fk cols not null else `|o`; child end `o|` if a pk/unique set ⊆ fk cols else `o{`
- `[x]` is an identifier only when non-empty and non-numeric — `text[]` / `int[3]` are postgres arrays
