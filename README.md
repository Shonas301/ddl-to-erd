# ddl-to-erd

parse sql ddl (postgres, mysql, sqlite), emit a mermaid `erDiagram`. one static binary, no runtime.

```sh
ddl-to-erd schema.sql > schema.mmd
pg_dump --schema-only mydb | ddl-to-erd
```

```sql
create table orgs (id int primary key, name text);
create table users (id int primary key, org_id int not null references orgs(id));
```

```
erDiagram
    orgs {
        int id PK
        text name
    }
    users {
        int id PK
        int org_id FK
    }
    orgs ||--o{ users : "org_id"
```

## what it understands

- `create table` with columns, inline `primary key` / `not null` / `unique` / `references`
- table-level `primary key`, `unique`, `foreign key`, with or without `constraint name`
- `alter table ... add` of the same (pg_dump style, mysql multi-add)
- quoting with `"x"`, `` `x` ``, `[x]`; comments, strings and `$$` bodies are skipped over
- cardinality from not null (parent end) and pk/unique on the fk columns (child end)

## limits

- schema qualifiers are dropped, so `a.users` and `b.users` are the same table
- the child end is never "one or more", only zero-or-one or zero-or-more
- a bare column named `key` or `index` followed by a parenthesised type (`key varchar(10)`) is read as an index
- unknown statements are skipped silently
- table names are cut to 128 utf-8 bytes; quoted names and fk labels lose control chars and `` " % \ { } < > ; ` $ ~ ﬂ ¶ `` so untrusted ddl can't break out of its line
- a blank name renders as `_`; tables that render alike (`"a%b"` and `ab`) get `_2`, `_3`, … so mermaid doesn't merge them

## dev

needs ghc ≥ 9.6 + cabal 3.12 (`ghcup install ghc 9.10.3`), fourmolu 0.21.1.0, hlint 3.10.

```sh
make build       # cabal build all
make test        # golden tests
make accept      # regen test/golden/*.mmd from current output, then review the diff
make fmt         # fourmolu inplace
make check       # fmt-check + hlint + test, same as ci
```

golden tests: drop `foo.sql` + expected `foo.mmd` into `test/golden/`, they're picked up automatically.

## releases

push a `v*` tag. ci builds static linux (musl), macos arm64 + x86_64, windows x86_64, and attaches them plus `SHA256SUMS` to the github release.
