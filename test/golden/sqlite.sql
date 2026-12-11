CREATE TABLE IF NOT EXISTS kv (
    key TEXT PRIMARY KEY,
    value
) WITHOUT ROWID;

CREATE TABLE [order items] (
    [item id] INTEGER PRIMARY KEY AUTOINCREMENT,
    [order id] INTEGER NOT NULL REFERENCES orders(id),
    sku TEXT REFERENCES kv
);

CREATE TABLE orders (
    id INTEGER PRIMARY KEY,
    note
);

CREATE VIRTUAL TABLE docs USING fts5(title, body);
