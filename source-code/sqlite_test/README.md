# Persistent Agent Memory with SQLite (`sqlite_test`)

A self-contained Racket example using Racket's built-in `db` library and SQLite to implement a persistent memory store for AI agents. No external Racket packages, network access, or API keys are required.

## Files

- `memory_store.rkt` — Library module implementing the SQLite-backed memory store, plus a runnable in-memory `main` demo.
- `disk_example.rkt` — Runnable on-disk storage example (`agent_memory.db`, WAL mode) that persists and accumulates sessions across runs.
- `tests.rkt` — Offline `rackunit` test suite covering CRUD, FTS5 search, triggers, constraints, transaction rollback, cascades, JSON queries, aggregations, and disk persistence.
- `Makefile` — Targets to run demos, run tests, compile, and clean generated database/build files.

## SQLite features demonstrated

- **Relational schema & integrity:** `PRAGMA foreign_keys = ON`, `ON DELETE CASCADE`, `CHECK` constraints, composite primary keys, and indexes.
- **Full-text search (FTS5):** External-content `memories_fts` virtual table with the `porter unicode61` tokenizer (stemming), `bm25()` relevance ranking, and `snippet()` highlighting.
- **Triggers:** `AFTER INSERT`, `AFTER UPDATE`, and `AFTER DELETE` triggers that keep `memories_fts` automatically synchronized with `memories`.
- **JSON metadata:** Storing Racket hashes as JSON and querying nested fields with SQLite's built-in `json_extract()`.
- **Transactions & prepared statements:** `call-with-transaction` and `prepare` for fast atomic batch inserts (`bulk-add-memories!`) with automatic rollback on failure.
- **Streaming & aggregations:** `in-query` iteration with `LEFT JOIN`, `COUNT`, and `AVG`.
- **Persistence:** `PRAGMA journal_mode = WAL` for file-backed databases and `'memory` for fast isolated tests.

## Running

Run the in-memory demo:

    make run

Run the on-disk persistence demo (run it twice to see sessions accumulate in `agent_memory.db`):

    make run-disk
    make run-disk

Run the test suite:

    make test

Remove generated database files (`*.db`, `*.db-wal`, `*.db-shm`) and compiled bytecode:

    make clean
