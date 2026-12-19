# Persistent Memory for AI Agents Using SQLite

## Why agents need memory

A large language model keeps no state between calls. Each request starts from nothing, and the model knows only what is in its training data and what you put in the prompt. Chat programs hide this by sending the whole conversation back with every request, but that trick stops working when a conversation grows past the context window, when the program restarts, or when a second agent needs to know what the first one learned.

An agent that works on a task for days, or that serves the same user many times, needs long-term memory: a place outside the model where it can write down what it learned and later find the parts that matter for the current request. Research systems and agent frameworks often sort these records into a few kinds:

- **Facts** about the world or the task ("the customer database uses PostgreSQL 16").
- **Preferences** stated by a user ("I prefer window seats").
- **Decisions** the agent or its user made, so the agent does not reopen them ("use WAL mode for the on-disk store").
- **Observations** the agent made while it worked ("the build failed twice on the CI server").

Writing memories is easy. The hard part is recall. Before each model call the agent must pick a small number of memories that fit in the prompt and that bear on the request. Good recall uses several signals at once:

- **Text match**: memories that share words with the request.
- **Importance**: a score, set when the memory is written, that lets a vital decision outrank a passing remark.
- **Structure**: tags, the session or agent that wrote the memory, and other metadata such as the source of a fact.

The embeddings chapter later in this book shows a different signal, semantic similarity computed from vector embeddings. Keyword search and vector search work well together. Keyword search finds exact names, error codes, and rare terms that embeddings tend to blur, while embeddings find memories that use different words for the same idea. This chapter covers the keyword and structured side.

### Why SQLite?

SQLite is a full relational database in a library. There is no server to install or run, and the whole database, including its search indexes, lives in one file that you can copy, back up, or check into a test fixture. Racket's standard **db** library supports SQLite, so the example in this chapter needs no packages beyond a stock Racket install. Modern SQLite also has the features that a memory store needs:

- **FTS5**, a full-text search engine with stemming and relevance ranking.
- **JSON functions** such as **json_extract**, so you can store loose metadata in a column and still query it.
- **Triggers**, **foreign keys**, **CHECK constraints**, and **transactions**, so the database itself keeps the data consistent.
- **Write-ahead logging (WAL)**, which lets readers keep reading while a writer commits.

The short SQLite example in the datastores chapter showed the basics of the **db** library. This chapter builds a larger program on that base.

## How full-text search ranks documents

A plain SQL **LIKE '%embedding%'** query scans every row and compares strings. It is slow on large tables, it misses "embeddings" when you search for "embedding", and it gives no way to sort the hits by how well they match. A full-text search engine fixes all three problems.

When FTS5 indexes a row it **tokenizes** the text: it splits the text into words, folds case, and (with the **unicode61** tokenizer) removes accents. With the **porter** tokenizer it also **stems** each word, reducing it to a root form with Martin Porter's suffix stripping rules, so "embedding", "embeddings", and "embedded" all become "embed". The engine then stores an **inverted index**: for each stem, the list of rows that contain it. A query looks up its own stems in the inverted index instead of scanning rows.

To sort matches, FTS5 uses **BM25**, the standard ranking function from information retrieval. For a query `Q`$ with terms `q_1, \ldots, q_n`$ and a document `D`$:

```$
\mathrm{score}(D,Q) = \sum_{i=1}^{n} \mathrm{IDF}(q_i) \cdot \frac{f(q_i,D)\,(k_1+1)}{f(q_i,D) + k_1 \left(1 - b + b\,\frac{|D|}{\mathrm{avgdl}}\right)}
```

Here `f(q_i,D)`$ counts how often the term occurs in the document, `|D|`$ is the document length in tokens, and `\mathrm{avgdl}`$ is the average document length. FTS5 uses `k_1 = 1.2`$ and `b = 0.75`$. Three ideas hide in the formula:

- **Rare terms count more.** The inverse document frequency `\mathrm{IDF}(q_i)`$ is large for a term that appears in few documents and small for a term that appears in most of them.
- **Repeats help, with diminishing returns.** The fraction grows with `f(q_i,D)`$ but levels off, so a term that appears ten times does not score ten times higher than a term that appears once.
- **Short documents win ties.** The `|D|/\mathrm{avgdl}`$ part shrinks the score of long documents, since a match in a short memory is more likely to be what that memory is about.

One detail trips up almost everyone: the FTS5 **bm25()** function returns the score multiplied by -1. A better match has a *more negative* value, so you sort with **ORDER BY rank ASC** to get the best match first.

## Design of the memory store

The schema has four ordinary tables and one FTS5 virtual table:

```
sessions 1 ---- n memories n ---- n tags
                    |         (via memory_tags)
                    |
                    +-- memories_fts  (FTS5 index of content and kind,
                                       kept in sync by triggers)
```

- **sessions** records one run of one agent: the agent's name, the topic, and a timestamp.
- **memories** holds the records themselves. Each memory belongs to one session and has a kind, the text content, an importance between 0.0 and 1.0, a JSON metadata object, and a timestamp.
- **tags** and **memory_tags** give a many-to-many link between memories and tag names.
- **memories_fts** is an *external content* FTS5 table. It stores only the inverted index and reads the text from **memories** when it needs it, so the text is not stored twice.

Here is the data that a caller hands to the store. The bulk insert function takes a list of Racket hash tables, one per memory:

```racket
(hasheq 'kind "decision"
        'content "Store vector embeddings and full-text indexes together in SQLite for zero-dependency RAG."
        'importance 0.95
        'metadata (hasheq 'source "architecture-review" 'verified #t)
        'tags '("rag" "sqlite" "embeddings"))
```

That hash becomes one row in **memories** (with the metadata hash converted to the JSON text `{"source":"architecture-review","verified":true}`), three rows in **memory_tags**, any missing rows in **tags**, and one entry in the FTS5 index. When the store reads a memory back it reverses the process and returns a Racket struct:

```racket
(memory-record 2 1 "decision"
               "Store vector embeddings and full-text indexes together in SQLite for zero-dependency RAG."
               0.95
               '#hasheq((source . "architecture-review") (verified . #t))
               '("embeddings" "rag" "sqlite")
               "2026-12-19 22:49:36")
```

## The library: memory_store.rkt

The example lives in the directory **Racket-AI-book/source-code/sqlite_test**. The file **memory_store.rkt** is a library module that the other two files require, and it also has a **main** submodule with a short demo. I will go through it from top to bottom.

### Exports and data structures

The module needs only two standard libraries: **db** for SQLite and **json** for converting metadata between Racket hash tables and JSON text. The two structs are the values that callers get back. A **memory-record** mirrors one row of the **memories** table plus its tag names. A **search-hit** wraps a memory record with its BM25 rank and a snippet of matching text. The **#:transparent** option makes the structs print their fields and compare with **equal?**, which helps in the REPL and in tests.

```racket
#lang racket

;;; Copyright (C) 2026 Mark Watson <markw@markwatson.com>
;;; Apache 2 License
;;;
;;; memory_store.rkt — Persistent AI agent memory backed by SQLite.
;;;
;;; Demonstrates practical SQLite patterns with Racket's built-in `db` library:
;;;   - Foreign keys with ON DELETE CASCADE and CHECK constraints
;;;   - FTS5 full-text search with Porter stemming, BM25 ranking, and snippets
;;;   - Triggers keeping the FTS5 virtual table synchronized with the main table
;;;   - JSON metadata storage and querying via json_extract()
;;;   - Prepared statements and atomic transactions (with rollback on error)
;;;   - Joins, aggregations, and streaming iteration with `in-query`

(require db
         json)

(provide (struct-out memory-record)
         (struct-out search-hit)
         open-memory-db
         call-with-memory-db
         create-session!
         delete-session!
         add-memory!
         bulk-add-memories!
         get-memory
         update-memory!
         delete-memory!
         search-memories
         find-memories-by-tag
         find-memories-by-metadata
         tag-counts
         session-summary)

;;; -----------------------------------------------------------------------------
;;; Data structures

(struct memory-record
  (id session-id kind content importance metadata tags created-at)
  #:transparent)

(struct search-hit
  (memory rank snippet)
  #:transparent)
```

### The schema

All the DDL lives in one list of strings. Every statement uses **IF NOT EXISTS**, so running the whole list against an existing database does nothing harmful. That makes the schema setup *idempotent*: the same code creates a new database and opens an old one.

```racket
;;; -----------------------------------------------------------------------------
;;; Connection and schema setup

(define schema-statements
  (list
   "CREATE TABLE IF NOT EXISTS sessions (
      id         INTEGER PRIMARY KEY AUTOINCREMENT,
      agent_name TEXT NOT NULL,
      topic      TEXT NOT NULL,
      created_at TEXT NOT NULL DEFAULT (datetime('now'))
    )"

   "CREATE TABLE IF NOT EXISTS memories (
      id         INTEGER PRIMARY KEY AUTOINCREMENT,
      session_id INTEGER NOT NULL REFERENCES sessions(id) ON DELETE CASCADE,
      kind       TEXT NOT NULL
                 CHECK (kind IN ('fact', 'preference', 'decision', 'observation')),
      content    TEXT NOT NULL,
      importance REAL NOT NULL DEFAULT 0.5
                 CHECK (importance >= 0.0 AND importance <= 1.0),
      metadata   TEXT NOT NULL DEFAULT '{}',
      created_at TEXT NOT NULL DEFAULT (datetime('now'))
    )"

   "CREATE INDEX IF NOT EXISTS idx_memories_session
      ON memories(session_id)"

   "CREATE INDEX IF NOT EXISTS idx_memories_kind_importance
      ON memories(kind, importance DESC)"

   "CREATE TABLE IF NOT EXISTS tags (
      id   INTEGER PRIMARY KEY AUTOINCREMENT,
      name TEXT NOT NULL UNIQUE
    )"

   "CREATE TABLE IF NOT EXISTS memory_tags (
      memory_id INTEGER NOT NULL REFERENCES memories(id) ON DELETE CASCADE,
      tag_id    INTEGER NOT NULL REFERENCES tags(id) ON DELETE CASCADE,
      PRIMARY KEY (memory_id, tag_id)
    )"

   ;; External-content FTS5 table indexed with Porter stemming so searching
   ;; for "embedding" matches "embeddings" and "index" matches "indexes".
   "CREATE VIRTUAL TABLE IF NOT EXISTS memories_fts USING fts5(
      content,
      kind,
      content='memories',
      content_rowid='id',
      tokenize='porter unicode61'
    )"

   ;; Triggers keep memories_fts automatically in sync on insert/delete/update.
   "CREATE TRIGGER IF NOT EXISTS memories_ai AFTER INSERT ON memories BEGIN
      INSERT INTO memories_fts(rowid, content, kind)
      VALUES (new.id, new.content, new.kind);
    END"

   "CREATE TRIGGER IF NOT EXISTS memories_ad AFTER DELETE ON memories BEGIN
      INSERT INTO memories_fts(memories_fts, rowid, content, kind)
      VALUES ('delete', old.id, old.content, old.kind);
    END"

   "CREATE TRIGGER IF NOT EXISTS memories_au AFTER UPDATE ON memories BEGIN
      INSERT INTO memories_fts(memories_fts, rowid, content, kind)
      VALUES ('delete', old.id, old.content, old.kind);
      INSERT INTO memories_fts(rowid, content, kind)
      VALUES (new.id, new.content, new.kind);
    END"))

;; Open a SQLite database (pass 'memory for an in-memory database, or a file
```

A few lines in the schema do a lot of work:

- **REFERENCES sessions(id) ON DELETE CASCADE** tells SQLite to delete a session's memories when you delete the session. The same clause on **memory_tags** removes the tag links when a memory goes away.
- The two **CHECK** constraints reject a memory with an unknown kind or an importance outside 0.0 to 1.0. The database enforces these rules no matter which program writes to it.
- **metadata TEXT NOT NULL DEFAULT '{}'** stores JSON as text. SQLite has no separate JSON column type; the JSON functions parse the text when a query needs it.
- The composite **PRIMARY KEY (memory_id, tag_id)** makes it impossible to tag the same memory twice with the same tag.
- The index **idx_memories_kind_importance** supports queries such as "the most important decisions", and **idx_memories_session** speeds up the joins and cascading deletes that go through **session_id**.

The FTS5 table names **memories** as its content table and **id** as the row id. Because an external content table does not watch its content table, the three triggers do that job. After each insert into **memories** the **memories_ai** trigger adds the new text to the index. Deleting from an external content index has an odd syntax: you insert a row whose first column is the table's own name with the value **'delete'**, along with the *old* values, so FTS5 can find and remove the old tokens. The update trigger does a delete followed by an insert.

### Opening a connection

```racket
;; path for persistence) and ensure tables, indexes, and triggers exist.
(define (open-memory-db [db-path 'memory])
  (define conn (sqlite3-connect #:database db-path #:mode 'create))
  ;; Foreign key enforcement is off by default in SQLite and must be enabled
  ;; per connection.
  (query-exec conn "PRAGMA foreign_keys = ON")
  ;; WAL mode allows concurrent readers while writing on disk-backed databases.
  (unless (eq? db-path 'memory)
    (query-exec conn "PRAGMA journal_mode = WAL"))
  (call-with-transaction
   conn
   (lambda ()
     (for ([stmt (in-list schema-statements)])
       (query-exec conn stmt))))
  conn)

;; Run `proc` with an opened connection and guarantee disconnect on exit.
(define (call-with-memory-db db-path proc)
  (define conn (open-memory-db db-path))
  (dynamic-wind
   void
   (lambda () (proc conn))
   (lambda () (disconnect conn))))
```

The function **open-memory-db** takes either the symbol **'memory**, for a database that lives in RAM and vanishes when the connection closes, or a file path. Two pragmas follow the connect call:

- **PRAGMA foreign_keys = ON** is needed because SQLite, for backwards compatibility, ignores foreign key clauses unless each connection turns them on. Without this line, none of the cascades in the schema would happen.
- **PRAGMA journal_mode = WAL** switches a file database to write-ahead logging. Writers append to a separate **-wal** file and readers keep using the old pages until the writer commits, so readers and a writer do not block each other. An in-memory database cannot use WAL, so the code skips it there.

The schema runs inside **call-with-transaction**, so a new database ends up with either the whole schema or none of it.

The function **call-with-memory-db** follows the Racket **call-with-...** pattern. It opens a connection, passes it to a procedure, and uses **dynamic-wind** to close the connection however the procedure exits, whether by returning or by raising an exception.

### Internal helpers

```racket
;;; -----------------------------------------------------------------------------
;;; Internal helpers

(define (memory-tags-for conn memory-id)
  (query-list conn
              "SELECT t.name
                 FROM tags t
                 JOIN memory_tags mt ON mt.tag_id = t.id
                WHERE mt.memory_id = ?
                ORDER BY t.name"
              memory-id))

(define (row->memory-record conn row)
  (match-define (vector id session-id kind content importance meta-str created-at)
    row)
  (memory-record id
                 session-id
                 kind
                 content
                 importance
                 (string->jsexpr meta-str)
                 (memory-tags-for conn id)
                 created-at))

(define (attach-tags! conn memory-id tags)
  (unless (null? tags)
    (define insert-tag-stmt
      (prepare conn "INSERT OR IGNORE INTO tags(name) VALUES (?)"))
    (define find-tag-stmt
      (prepare conn "SELECT id FROM tags WHERE name = ?"))
    (define link-stmt
      (prepare conn "INSERT OR IGNORE INTO memory_tags(memory_id, tag_id) VALUES (?, ?)"))
    (for ([raw-tag (in-list tags)])
      (define tag (string-downcase (string-trim raw-tag)))
      (unless (string=? tag "")
        (query-exec conn insert-tag-stmt tag)
        (define tag-id (query-value conn find-tag-stmt tag))
        (query-exec conn link-stmt memory-id tag-id)))))
```

Every query in this file passes values with **?** placeholders and extra arguments instead of building SQL strings with **format**. The **db** library sends the values separately from the SQL text, so a memory whose content contains a quote or a fragment of SQL is stored as plain text and cannot change the meaning of the query. The test suite checks this with the content `Don't drop tables: '; DROP TABLE memories; --`.

The function **row->memory-record** uses **match-define** to pull the seven columns out of the vector that **query-row** and **query-rows** return, parses the metadata JSON back into a hash with **string->jsexpr**, and runs one more query to fetch the tags.

The function **attach-tags!** shows **prepared statements**. The call **(prepare conn sql)** parses the SQL once and returns a statement object that you can pass to **query-exec** or **query-value** in place of a SQL string. Inside the loop each tag is trimmed and lowercased, so "Travel", "travel", and "  travel  " all map to one tag. **INSERT OR IGNORE** adds the tag name only if it is new (the **UNIQUE** constraint on **tags.name** makes the insert fail, and **OR IGNORE** turns that failure into a no-op), and the next query fetches the tag's id whether it is new or old.

### Sessions

```racket
;;; -----------------------------------------------------------------------------
;;; Sessions

(define (create-session! conn agent-name topic)
  (query-value conn
               "INSERT INTO sessions(agent_name, topic)
                VALUES (?, ?)
                RETURNING id"
               agent-name topic))

(define (delete-session! conn session-id)
  ;; Deleting a session cascades to its memories, memory_tags, and (via the
  ;; AFTER DELETE trigger) its rows in memories_fts.
  (query-exec conn "DELETE FROM sessions WHERE id = ?" session-id))
```

The **RETURNING id** clause, supported since SQLite 3.35, makes an **INSERT** return a result row. That lets **query-value** create the session and return its new id in one call. Deleting a session needs only one **DELETE** because the foreign keys and triggers do the rest: the session's memories go, their tag links go, and the delete trigger removes their text from the FTS5 index.

### Adding, reading, updating, and deleting memories

```racket
;;; -----------------------------------------------------------------------------
;;; Memories: CRUD & atomic batch insert

(define (add-memory! conn session-id kind content
                     #:importance [importance 0.5]
                     #:metadata [metadata (hasheq)]
                     #:tags [tags '()])
  (call-with-transaction
   conn
   (lambda ()
     (define memory-id
       (query-value conn
                    "INSERT INTO memories(session_id, kind, content, importance, metadata)
                     VALUES (?, ?, ?, ?, ?)
                     RETURNING id"
                    session-id
                    kind
                    content
                    importance
                    (jsexpr->string metadata)))
     (attach-tags! conn memory-id tags)
     memory-id)))

;; Insert a list of memory specs inside a single transaction using a prepared
;; statement. Each item is a hash with required keys 'kind and 'content, and
;; optional keys 'importance, 'metadata, and 'tags.
;; If any item fails validation (e.g., an invalid kind or out-of-range
;; importance), the entire batch is rolled back atomically.
(define (bulk-add-memories! conn session-id items)
  (call-with-transaction
   conn
   (lambda ()
     (define insert-mem-stmt
       (prepare conn
                "INSERT INTO memories(session_id, kind, content, importance, metadata)
                 VALUES (?, ?, ?, ?, ?)
                 RETURNING id"))
     (for/list ([item (in-list items)])
       (define kind (hash-ref item 'kind))
       (define content (hash-ref item 'content))
       (define importance (hash-ref item 'importance 0.5))
       (define metadata (hash-ref item 'metadata (hasheq)))
       (define tags (hash-ref item 'tags '()))
       (define mem-id
         (query-value conn
                      insert-mem-stmt
                      session-id
                      kind
                      content
                      importance
                      (jsexpr->string metadata)))
       (attach-tags! conn mem-id tags)
       mem-id))))

(define (get-memory conn memory-id)
  (define row
    (query-maybe-row
     conn
     "SELECT id, session_id, kind, content, importance, metadata, created_at
        FROM memories
       WHERE id = ?"
     memory-id))
  (and row (row->memory-record conn row)))

(define (update-memory! conn memory-id
                        #:content [content #f]
                        #:importance [importance #f]
                        #:metadata [metadata #f])
  (define existing (get-memory conn memory-id))
  (unless existing
    (error 'update-memory! "memory ~a does not exist" memory-id))
  (query-exec conn
              "UPDATE memories
                  SET content    = ?,
                      importance = ?,
                      metadata   = ?
                WHERE id = ?"
              (or content (memory-record-content existing))
              (or importance (memory-record-importance existing))
              (jsexpr->string (or metadata (memory-record-metadata existing)))
              memory-id))

(define (delete-memory! conn memory-id)
  (query-exec conn "DELETE FROM memories WHERE id = ?" memory-id))
```

The function **add-memory!** takes the required values as positional arguments and the optional ones as keyword arguments with defaults, a common Racket style for functions with many settings. It wraps the memory insert and the tag inserts in one transaction, so a memory never ends up in the table without its tags.

The function **bulk-add-memories!** takes a list of hash tables like the sample shown earlier and inserts them in a single transaction with one prepared statement. This matters for two reasons. First, speed: SQLite commits each statement that runs outside an explicit transaction on its own, and on disk each commit waits for the file system. One transaction for a hundred memories is much faster than a hundred transactions. Second, atomicity: if any item breaks a **CHECK** constraint, **call-with-transaction** rolls back the whole batch and re-raises the exception, so the caller never sees half a batch.

The function **get-memory** uses **query-maybe-row**, which returns **#f** when no row matches instead of raising an error. The expression **(and row (row->memory-record conn row))** passes that **#f** through.

The function **update-memory!** reads the existing record first and keeps any field that the caller did not supply. It raises an error for a missing id instead of silently updating nothing. You do not need to touch the FTS5 index here; the update trigger handles it.

### Search and structured queries

```racket
;;; -----------------------------------------------------------------------------
;;; Search and queries

;; Full-text search via FTS5 with BM25 relevance ranking and match snippets.
;; Note: in SQLite FTS5, more negative bm25() values mean a stronger match,
;; so ORDER BY rank ASC puts the best match first.
(define (search-memories conn query-text
                         #:limit [limit 10]
                         #:kind [kind #f]
                         #:min-importance [min-importance 0.0])
  (define rows
    (if kind
        (query-rows
         conn
         "SELECT m.id, m.session_id, m.kind, m.content, m.importance,
                 m.metadata, m.created_at,
                 bm25(memories_fts) AS rank,
                 snippet(memories_fts, 0, '[', ']', '...', 12) AS snip
            FROM memories_fts
            JOIN memories m ON m.id = memories_fts.rowid
           WHERE memories_fts MATCH ?
             AND m.kind = ?
             AND m.importance >= ?
           ORDER BY rank ASC, m.importance DESC
           LIMIT ?"
         query-text kind min-importance limit)
        (query-rows
         conn
         "SELECT m.id, m.session_id, m.kind, m.content, m.importance,
                 m.metadata, m.created_at,
                 bm25(memories_fts) AS rank,
                 snippet(memories_fts, 0, '[', ']', '...', 12) AS snip
            FROM memories_fts
            JOIN memories m ON m.id = memories_fts.rowid
           WHERE memories_fts MATCH ?
             AND m.importance >= ?
           ORDER BY rank ASC, m.importance DESC
           LIMIT ?"
         query-text min-importance limit)))
  (for/list ([r (in-list rows)])
    (define mem-row (vector-take r 7))
    (search-hit (row->memory-record conn mem-row)
                (vector-ref r 7)
                (vector-ref r 8))))

(define (find-memories-by-tag conn tag-name)
  (define rows
    (query-rows
     conn
     "SELECT m.id, m.session_id, m.kind, m.content, m.importance,
             m.metadata, m.created_at
        FROM memories m
        JOIN memory_tags mt ON mt.memory_id = m.id
        JOIN tags t ON t.id = mt.tag_id
       WHERE t.name = ?
       ORDER BY m.importance DESC, m.id ASC"
     (string-downcase (string-trim tag-name))))
  (for/list ([r (in-list rows)])
    (row->memory-record conn r)))

;; Query memories by a JSON path inside the `metadata` column (e.g. "$.source").
(define (find-memories-by-metadata conn json-path value)
  (define rows
    (query-rows
     conn
     "SELECT id, session_id, kind, content, importance, metadata, created_at
        FROM memories
       WHERE json_extract(metadata, ?) = ?
       ORDER BY importance DESC, id ASC"
     json-path value))
  (for/list ([r (in-list rows)])
    (row->memory-record conn r)))

;; Return an association list of (tag-name . memory-count), most frequent first.
(define (tag-counts conn)
  (for/list ([(name cnt)
              (in-query conn
                        "SELECT t.name, COUNT(mt.memory_id) AS cnt
                           FROM tags t
                           JOIN memory_tags mt ON mt.tag_id = t.id
                          GROUP BY t.id
                          ORDER BY cnt DESC, t.name ASC")])
    (cons name cnt)))

;; Summarize every session with its memory count and average importance.
(define (session-summary conn)
  (for/list ([(id agent topic cnt avg-imp)
              (in-query conn
                        "SELECT s.id, s.agent_name, s.topic,
                                COUNT(m.id) AS cnt,
                                AVG(m.importance) AS avg_imp
                           FROM sessions s
                           LEFT JOIN memories m ON m.session_id = s.id
                          GROUP BY s.id
                          ORDER BY s.id ASC")])
    (hasheq 'id id
            'agent agent
            'topic topic
            'memory-count cnt
            'avg-importance (if (sql-null? avg-imp) 0.0 avg-imp))))
```

The function **search-memories** is the core of recall. The **MATCH** operator runs the full-text query against **memories_fts**, the join brings in the rest of each memory's columns, and the **WHERE** clause adds the optional filters on kind and minimum importance. Results sort first by BM25 rank (ascending, because of the sign convention) and then by importance, so importance breaks ties between equally good text matches. Two FTS5 functions appear in the select list:

- **bm25(memories_fts)** returns the rank of each row.
- **snippet(memories_fts, 0, '[', ']', '...', 12)** returns a fragment of column 0 (the content) of at most 12 tokens around the matches, with each matched term wrapped in square brackets and **...** marking cut text.

Two queries differ only in the kind filter. Building one SQL string with optional clauses is possible, but two fixed strings are easier to read and keep every value in a placeholder. The query text goes to FTS5 as is, so callers can use FTS5 query syntax such as **"sqlite AND wal"**, **"vector NOT embedding"**, or a prefix query such as **"embed*"**.

The function **find-memories-by-metadata** passes a JSON path such as **"$.source"** to **json_extract**, which parses the metadata column and returns the value at that path. The path is a placeholder value too, so callers can look up any field without a schema change. On a large table you would add an index on the expression **json_extract(metadata, '$.source')** to avoid a full scan.

The last two functions use **in-query**, which returns a sequence of rows instead of a list. When a query returns several columns, a **for** clause can bind each column to its own variable, as in **[(name cnt) (in-query ...)]**. The function **session-summary** uses a **LEFT JOIN** so that a session with no memories still appears, and since **AVG** over zero rows returns SQL NULL, the code checks for it with **sql-null?** and uses 0.0 instead.

### The demo

```racket
;;; -----------------------------------------------------------------------------
;;; Runnable demo

(module+ main
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define s1 (create-session! conn "research-agent" "Racket AI Architecture"))
     (define s2 (create-session! conn "coding-agent" "Database Design"))

     (bulk-add-memories!
      conn s1
      (list
       (hasheq 'kind "fact"
               'content "Racket ships with a built-in db library supporting SQLite, PostgreSQL, and MySQL."
               'importance 0.9
               'metadata (hasheq 'source "docs" 'verified #t)
               'tags '("racket" "sqlite" "db"))
       (hasheq 'kind "decision"
               'content "Store vector embeddings and full-text indexes together in SQLite for zero-dependency RAG."
               'importance 0.95
               'metadata (hasheq 'source "architecture-review" 'verified #t)
               'tags '("rag" "sqlite" "embeddings"))
       (hasheq 'kind "preference"
               'content "Prefer parameterized SQL queries over string interpolation to prevent SQL injection."
               'importance 0.85
               'metadata (hasheq 'source "style-guide")
               'tags '("security" "sqlite"))))

     (add-memory!
      conn s2 "observation"
      "Enabling WAL journal mode improves concurrent read performance on disk-backed SQLite files."
      #:importance 0.8
      #:metadata (hasheq 'source "benchmark" 'verified #t)
      #:tags '("sqlite" "performance"))

     (displayln "=== Full-text search for 'embedding' (Porter stemmer matches 'embeddings') ===")
     (for ([hit (in-list (search-memories conn "embedding"))])
       (define m (search-hit-memory hit))
       (printf "  [id=~a kind=~a imp=~a] ~a\n"
               (memory-record-id m)
               (memory-record-kind m)
               (memory-record-importance m)
               (search-hit-snippet hit)))

     (displayln "\n=== Memories with metadata $.source = 'docs' ===")
     (for ([m (in-list (find-memories-by-metadata conn "$.source" "docs"))])
       (printf "  [id=~a tags=~a] ~a\n"
               (memory-record-id m)
               (memory-record-tags m)
               (memory-record-content m)))

     (displayln "\n=== Tag counts ===")
     (for ([pair (in-list (tag-counts conn))])
       (printf "  ~a: ~a\n" (car pair) (cdr pair)))

     (displayln "\n=== Session summary ===")
     (for ([s (in-list (session-summary conn))])
       (printf "  Session #~a (~a — ~a): ~a memories, avg importance ~a\n"
               (hash-ref s 'id)
               (hash-ref s 'agent)
               (hash-ref s 'topic)
               (hash-ref s 'memory-count)
               (~r (hash-ref s 'avg-importance) #:precision 2))))))
```

The **main** submodule runs only when you execute the file with **racket memory_store.rkt**, not when another module requires it. The demo uses an in-memory database, creates two sessions, adds three memories in a batch and one on its own, and prints the results of a full-text search, a metadata query, the tag counts, and the session summary.

## Persisting memory on disk: disk_example.rkt

An in-memory database is fine for tests, but real agent memory has to survive a restart. The file **disk_example.rkt** opens a database file (by default **agent_memory.db**, or a path given on the command line). If the database has no sessions it seeds some starting data. If it already has sessions, it records a new session for this run. Either way it then prints a report. Running the program several times shows memory piling up across separate processes.

```racket
#lang racket

;;; Copyright (C) 2026 Mark Watson <markw@markwatson.com>
;;; Apache 2 License
;;;
;;; disk_example.rkt — Demonstrates persistent on-disk SQLite storage.
;;;
;;; Run it once to create `agent_memory.db` (in WAL mode) and populate initial
;;; sessions. Run it again to see that previous sessions and memories persist
;;; across process restarts and new observations accumulate.
;;; Use `make clean` to remove the database files and start fresh.

(require db
         "memory_store.rkt")

(define default-db-file "agent_memory.db")

(define (seed-initial-data! conn)
  (displayln "Database is new — seeding initial sessions and memories...")
  (define s1 (create-session! conn "research-agent" "Racket AI Architecture"))
  (define s2 (create-session! conn "coding-agent" "SQLite Persistence"))

  (bulk-add-memories!
   conn s1
   (list
    (hasheq 'kind "fact"
            'content "SQLite stores an entire relational database and FTS5 index in a single portable file."
            'importance 0.9
            'metadata (hasheq 'source "docs" 'run 1)
            'tags '("sqlite" "storage" "fts5"))
    (hasheq 'kind "decision"
            'content "Use WAL journal mode for disk-backed agent memory to allow concurrent reads."
            'importance 0.95
            'metadata (hasheq 'source "architecture-review" 'run 1)
            'tags '("sqlite" "performance" "wal"))))

  (add-memory!
   conn s2 "preference"
   "Keep database schema migrations idempotent with CREATE TABLE IF NOT EXISTS."
   #:importance 0.8
   #:metadata (hasheq 'source "style-guide" 'run 1)
   #:tags '("sqlite" "schema")))

(define (record-new-run! conn existing-sessions)
  (define run-number (+ 1 (length existing-sessions)))
  (printf "Reopened existing database (~a prior sessions) — recording run #~a...\n"
          (length existing-sessions) run-number)
  (define sid
    (create-session! conn
                     "persistent-agent"
                     (format "Follow-up Run #~a" run-number)))
  (add-memory!
   conn sid "observation"
   (format "Process restarted on run #~a and reloaded persistent SQLite memory from disk."
           run-number)
   #:importance 0.75
   #:metadata (hasheq 'source "runtime" 'run run-number)
   #:tags '("persistence" "sqlite")))

(define (show-report conn db-file)
  (define journal-mode (query-value conn "PRAGMA journal_mode"))
  (printf "\nDatabase file: ~a (~a bytes, journal_mode=~a)\n"
          db-file
          (file-size db-file)
          journal-mode)

  (displayln "\n=== Sessions stored on disk ===")
  (for ([s (in-list (session-summary conn))])
    (printf "  Session #~a (~a — ~a): ~a memories, avg importance ~a\n"
            (hash-ref s 'id)
            (hash-ref s 'agent)
            (hash-ref s 'topic)
            (hash-ref s 'memory-count)
            (~r (hash-ref s 'avg-importance) #:precision 2)))

  (displayln "\n=== Full-text search for 'sqlite' ===")
  (for ([hit (in-list (search-memories conn "sqlite" #:limit 5))])
    (define m (search-hit-memory hit))
    (printf "  [id=~a kind=~a imp=~a] ~a\n"
            (memory-record-id m)
            (memory-record-kind m)
            (memory-record-importance m)
            (search-hit-snippet hit)))

  (displayln "\n=== Tag counts ===")
  (for ([pair (in-list (tag-counts conn))])
    (printf "  ~a: ~a\n" (car pair) (cdr pair))))

(module+ main
  (define args (current-command-line-arguments))
  (define db-file
    (if (> (vector-length args) 0)
        (vector-ref args 0)
        default-db-file))

  (call-with-memory-db
   db-file
   (lambda (conn)
     (define existing (session-summary conn))
     (if (null? existing)
         (seed-initial-data! conn)
         (record-new-run! conn existing))
     (show-report conn db-file))))
```

The only code that knows about the file is the call **(call-with-memory-db db-file ...)**. Everything else uses the same API as the in-memory demo, which is the point of hiding the connection details inside **open-memory-db**. The report reads **PRAGMA journal_mode** back from the database to confirm that WAL mode is on, and uses **file-size** to show the size of the main database file.

## The test suite: tests.rkt

The tests use **rackunit** and need no network or API keys. Almost every test opens a fresh in-memory database with **(call-with-memory-db 'memory ...)**, so the tests do not share state and run fast. The last test uses a temporary file to check that data and the FTS5 index survive closing and reopening the database, and it deletes the main file and the **-wal** and **-shm** side files when it finishes.

```racket
#lang racket

;;; Copyright (C) 2026 Mark Watson <markw@markwatson.com>
;;; Apache 2 License
;;;
;;; Offline test suite for memory_store.rkt.

(require db
         rackunit
         "memory_store.rkt")

;;; -----------------------------------------------------------------------------
;;; CRUD, tags, and JSON metadata

(test-case "create session, add memory with tags & metadata, and fetch it"
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define sid (create-session! conn "planner" "Trip planning"))
     (define mid
       (add-memory! conn sid "preference"
                    "User prefers window seats on morning flights."
                    #:importance 0.85
                    #:metadata (hasheq 'source "chat" 'confidence 0.92)
                    #:tags '("Travel" "flights" "  travel  ")))
     (define rec (get-memory conn mid))
     (check-not-false rec)
     (check-equal? (memory-record-session-id rec) sid)
     (check-equal? (memory-record-kind rec) "preference")
     (check-= (memory-record-importance rec) 0.85 1e-9)
     (check-equal? (hash-ref (memory-record-metadata rec) 'source) "chat")
     ;; tags are normalized to lowercase and deduplicated
     (check-equal? (memory-record-tags rec) '("flights" "travel"))
     (check-false (get-memory conn 99999)))))

(test-case "parameterized queries safely handle quotes and SQL metacharacters"
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define sid (create-session! conn "agent" "O'Brien's notes"))
     (define tricky "Don't drop tables: '; DROP TABLE memories; --")
     (define mid (add-memory! conn sid "fact" tricky #:tags '("security")))
     (check-equal? (memory-record-content (get-memory conn mid)) tricky))))

;;; -----------------------------------------------------------------------------
;;; FTS5 full-text search, Porter stemming, and trigger synchronization

(test-case "FTS5 search supports Porter stemming, BM25 ranking, filters, and snippets"
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define sid (create-session! conn "researcher" "RAG"))
     (add-memory! conn sid "fact"
                  "Vector embeddings capture semantic similarity between documents."
                  #:importance 0.9)
     (add-memory! conn sid "decision"
                  "Use SQLite FTS5 for keyword search alongside embeddings."
                  #:importance 0.7)
     (add-memory! conn sid "observation"
                  "Unrelated note about weather and coffee."
                  #:importance 0.3)

     ;; Porter stemmer matches "embeddings" when searching for "embedding"
     (define hits (search-memories conn "embedding"))
     (check-equal? (length hits) 2)
     (check-true (string-contains? (search-hit-snippet (first hits)) "[embeddings]"))

     ;; Filter by kind and min-importance
     (define only-decisions (search-memories conn "embedding" #:kind "decision"))
     (check-equal? (length only-decisions) 1)
     (check-equal? (memory-record-kind (search-hit-memory (first only-decisions)))
                   "decision")

     (define high-imp (search-memories conn "embedding" #:min-importance 0.85))
     (check-equal? (length high-imp) 1)
     (check-equal? (memory-record-kind (search-hit-memory (first high-imp)))
                   "fact"))))

(test-case "update-memory! and delete-memory! keep FTS5 index synchronized via triggers"
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define sid (create-session! conn "agent" "Updates"))
     (define mid (add-memory! conn sid "fact" "Original content about alchemy."))
     (check-equal? (length (search-memories conn "alchemy")) 1)

     ;; Update replaces indexed text
     (update-memory! conn mid
                     #:content "Updated content about quantum computing."
                     #:importance 0.95)
     (check-equal? (search-memories conn "alchemy") '())
     (define updated-hits (search-memories conn "quantum"))
     (check-equal? (length updated-hits) 1)
     (check-= (memory-record-importance (search-hit-memory (first updated-hits)))
              0.95 1e-9)

     ;; Delete removes from FTS5 index too
     (delete-memory! conn mid)
     (check-false (get-memory conn mid))
     (check-equal? (search-memories conn "quantum") '()))))

;;; -----------------------------------------------------------------------------
;;; Constraints, foreign keys, cascades, and transaction rollback

(test-case "CHECK constraints reject invalid kind or out-of-range importance"
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define sid (create-session! conn "agent" "Validation"))
     (check-exn exn:fail:sql?
                (lambda ()
                  (add-memory! conn sid "not-a-valid-kind" "bad kind")))
     (check-exn exn:fail:sql?
                (lambda ()
                  (add-memory! conn sid "fact" "too important" #:importance 1.5))))))

(test-case "bulk-add-memories! rolls back the entire batch on error"
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define sid (create-session! conn "agent" "Atomicity"))
     (check-exn
      exn:fail:sql?
      (lambda ()
        (bulk-add-memories!
         conn sid
         (list (hasheq 'kind "fact" 'content "First valid memory" 'tags '("ok"))
               (hasheq 'kind "invalid" 'content "Triggers rollback")))))
     ;; Nothing from the failed batch should remain
     (check-equal? (query-value conn "SELECT COUNT(*) FROM memories") 0)
     (check-equal? (tag-counts conn) '()))))

(test-case "deleting a session cascades to memories, memory_tags, and FTS5"
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define s1 (create-session! conn "agent-1" "Session 1"))
     (define s2 (create-session! conn "agent-2" "Session 2"))
     (add-memory! conn s1 "fact" "Cascade target alpha" #:tags '("temp"))
     (add-memory! conn s2 "fact" "Surviving memory beta" #:tags '("keep"))

     (delete-session! conn s1)
     (check-equal? (search-memories conn "alpha") '())
     (check-equal? (length (search-memories conn "beta")) 1)
     (check-equal? (find-memories-by-tag conn "temp") '())
     (check-equal? (length (find-memories-by-tag conn "keep")) 1))))

;;; -----------------------------------------------------------------------------
;;; JSON metadata queries, tags, and aggregations

(test-case "JSON metadata queries, tag lookups, and aggregations"
  (call-with-memory-db
   'memory
   (lambda (conn)
     (define s1 (create-session! conn "agent-a" "Topic A"))
     (define s2 (create-session! conn "agent-b" "Empty Session"))
     (add-memory! conn s1 "fact" "Fact one"
                  #:importance 0.4
                  #:metadata (hasheq 'source "paper" 'year 2025)
                  #:tags '("ai" "sqlite"))
     (add-memory! conn s1 "decision" "Decision two"
                  #:importance 0.8
                  #:metadata (hasheq 'source "paper" 'year 2026)
                  #:tags '("sqlite"))

     (define from-paper (find-memories-by-metadata conn "$.source" "paper"))
     (check-equal? (length from-paper) 2)
     ;; Ordered by importance DESC
     (check-equal? (memory-record-content (first from-paper)) "Decision two")

     (define year-2025 (find-memories-by-metadata conn "$.year" 2025))
     (check-equal? (length year-2025) 1)

     (check-equal? (length (find-memories-by-tag conn "sqlite")) 2)
     (check-equal? (tag-counts conn) '(("sqlite" . 2) ("ai" . 1)))

     (define summary (session-summary conn))
     (check-equal? (length summary) 2)
     (check-equal? (hash-ref (first summary) 'memory-count) 2)
     (check-= (hash-ref (first summary) 'avg-importance) 0.6 1e-9)
     (check-equal? (hash-ref (second summary) 'memory-count) 0)
     (check-= (hash-ref (second summary) 'avg-importance) 0.0 1e-9))))

;;; -----------------------------------------------------------------------------
;;; On-disk persistence (WAL mode + reopen)

(test-case "disk-backed database persists across connections"
  (define db-file (make-temporary-file "sqlite-test-memory-~a.db"))
  (define db-path (path->string db-file))
  (dynamic-wind
   void
   (lambda ()
     (call-with-memory-db
      db-path
      (lambda (conn)
        (define sid (create-session! conn "persistent-agent" "Disk test"))
        (add-memory! conn sid "fact" "Persisted across process restarts."
                     #:importance 1.0
                     #:tags '("durable"))))
     ;; Reopen in a fresh connection and verify data + FTS5 index are intact
     (call-with-memory-db
      db-path
      (lambda (conn)
        (define hits (search-memories conn "persisted"))
        (check-equal? (length hits) 1)
        (check-equal? (memory-record-tags (search-hit-memory (first hits)))
                      '("durable")))))
   (lambda ()
     (for ([suffix '("" "-wal" "-shm")])
       (define p (string-append db-path suffix))
       (when (file-exists? p)
         (delete-file p))))))

(displayln "All sqlite_test tests passed.")
```

Several tests check behavior that lives in the schema rather than in Racket code: that **CHECK** constraints raise **exn:fail:sql?**, that a failed batch leaves zero rows behind, that deleting a session cascades all the way into the FTS5 index, and that updates and deletes keep the index in sync through the triggers. These are worth testing because a small schema change, such as forgetting **PRAGMA foreign_keys = ON**, breaks them without any change to the Racket code.

## Running the examples

The directory has a Makefile with targets for each program:

```
$ cd Racket-AI-book/source-code/sqlite_test
$ make run       # racket memory_store.rkt
$ make run-disk  # racket disk_example.rkt
$ make test      # raco test tests.rkt
$ make clean     # remove *.db files and compiled code
```

The code needs SQLite 3.35 or newer, built with FTS5. Recent versions of macOS, Linux distributions, and the Racket Windows installer all qualify. You can check the version Racket uses:

```
$ racket -l racket/base -l db -e '(displayln (query-value (sqlite3-connect #:database (quote memory)) "select sqlite_version()"))'
3.54.0
```

### The in-memory demo

```
$ racket memory_store.rkt
=== Full-text search for 'embedding' (Porter stemmer matches 'embeddings') ===
  [id=2 kind=decision imp=0.95] Store vector [embeddings] and full-text indexes together in SQLite for zero...

=== Memories with metadata $.source = 'docs' ===
  [id=1 tags=(db racket sqlite)] Racket ships with a built-in db library supporting SQLite, PostgreSQL, and MySQL.

=== Tag counts ===
  sqlite: 4
  db: 1
  embeddings: 1
  performance: 1
  racket: 1
  rag: 1
  security: 1

=== Session summary ===
  Session #1 (research-agent — Racket AI Architecture): 3 memories, avg importance 0.9
  Session #2 (coding-agent — Database Design): 1 memories, avg importance 0.8
```

### The on-disk demo, run twice

The first run finds an empty database and seeds it:

```
$ racket disk_example.rkt
Database is new — seeding initial sessions and memories...

Database file: agent_memory.db (4096 bytes, journal_mode=wal)

=== Sessions stored on disk ===
  Session #1 (research-agent — Racket AI Architecture): 2 memories, avg importance 0.93
  Session #2 (coding-agent — SQLite Persistence): 1 memories, avg importance 0.8

=== Full-text search for 'sqlite' ===
  [id=1 kind=fact imp=0.9] [SQLite] stores an entire relational database and FTS5 index in a single...

=== Tag counts ===
  sqlite: 3
  fts5: 1
  performance: 1
  schema: 1
  storage: 1
  wal: 1
```

The second run, in a new process, finds the two sessions from the first run and adds a third:

```
$ racket disk_example.rkt
Reopened existing database (2 prior sessions) — recording run #3...

Database file: agent_memory.db (57344 bytes, journal_mode=wal)

=== Sessions stored on disk ===
  Session #1 (research-agent — Racket AI Architecture): 2 memories, avg importance 0.93
  Session #2 (coding-agent — SQLite Persistence): 1 memories, avg importance 0.8
  Session #3 (persistent-agent — Follow-up Run #3): 1 memories, avg importance 0.75

=== Full-text search for 'sqlite' ===
  [id=4 kind=observation imp=0.75] Process restarted on run #3 and reloaded persistent [SQLite] memory from disk.
  [id=1 kind=fact imp=0.9] [SQLite] stores an entire relational database and FTS5 index in a single...

=== Tag counts ===
  sqlite: 4
  fts5: 1
  performance: 1
  persistence: 1
  schema: 1
  storage: 1
  wal: 1
```

### The tests

```
$ raco test tests.rkt
raco test: (file "tests.rkt")
All sqlite_test tests passed.
9 tests passed
```

## Interpreting the results

**Stemming at work.** The demo searched for "embedding" and found memory 2, whose text says "embeddings". The snippet brackets the word that matched. A **LIKE '%embedding%'** query would also have found this row, since "embedding" is a substring of "embeddings", but it would miss the reverse case and would also match unrelated words such as "embeddingsdb". The Porter stemmer compares roots, not substrings.

**Only matching rows come back.** The full-text search returned one memory out of four. The other three memories mention SQLite, Racket, and security, but none has a word with the root "embed". Full-text search filters first and ranks second, so the agent never pays prompt space for memories that share no terms with its request.

**BM25 can outrank importance.** In the second disk run, memory 4 (importance 0.75) came back above memory 1 (importance 0.9). Both contain "SQLite" once, so the term frequency and IDF parts of the BM25 formula are equal, and the length part decides: memory 4 is a little shorter, so its single match counts for more. The query sorts by rank first and uses importance only to break exact ties. Whether that is the right policy depends on the agent. If importance should carry more weight, you can sort on a blend of the two, which is one of the practice problems below.

**Structured queries need no text match.** The metadata query found memory 1 through its JSON field **source**, and the tag counts came from joins over **memory_tags**. These are the signals that let an agent ask for "everything the architecture review decided" or "all memories tagged security" without guessing which words they contain.

**Aggregations summarize state cheaply.** The session summary shows that session 1 holds three memories with an average importance of 0.9, computed in one SQL statement with **COUNT** and **AVG**. An agent could put a summary like this at the top of its prompt to tell the model what it remembers before it fetches details.

**Persistence and WAL.** The second disk run found the sessions written by a process that had already exited, which is the whole point of the exercise. The file sizes show WAL mode at work. After the first run the main file was only 4096 bytes because the new pages were still in **agent_memory.db-wal**. SQLite copies WAL pages into the main file during a *checkpoint*, which happens when the WAL grows large or when the last connection closes, so by the second run the main file held all the data and had grown to 57344 bytes.

**The tests show the database enforcing its own rules.** The tests pass with no validation code in Racket for kinds or importance ranges, and no cleanup code for cascades. The schema handles both, which means another program that writes to the same file, perhaps in another language, gets the same guarantees.

## Wrap up

This chapter built a persistent memory store for AI agents with nothing but Racket's built-in **db** library and SQLite. The schema uses foreign keys, cascades, and **CHECK** constraints so the database keeps itself consistent. An FTS5 index with Porter stemming and BM25 ranking, kept current by triggers, gives keyword recall, while tags, JSON metadata, and importance scores give structured recall. Transactions make batch writes fast and atomic, and WAL mode lets the same code run against a file that survives restarts and serves several readers.

The same file can hold more than text. The embeddings chapter stores vector embeddings in SQLite; combining that idea with the FTS5 search here gives *hybrid search*, which merges keyword and semantic results and often recalls better than either one alone. Because everything lives in one file with no server, an agent's whole memory is easy to copy, inspect with the **sqlite3** command line tool, and reset for a test.

## Optional practice problems

1. **Blend relevance and importance.** Add a keyword argument **#:importance-weight** to **search-memories** and sort by **bm25(memories_fts) - (weight * m.importance)** instead of by rank alone. Remember that more negative is better. Write a test with two memories that match a query equally well in text but differ in importance, and another where a strong text match should still beat a high importance score when the weight is small.

2. **Recency decay.** Agents often care more about recent memories. Add a function **recall** that combines BM25 rank, importance, and age (computed in SQL with **julianday('now') - julianday(created_at)**) into one score with an exponential decay such as **exp(-age / 30.0)**. SQLite has **exp** when it is built with math functions; if yours is not, apply the decay in Racket after fetching the top 50 matches.

3. **Forgetting.** Write **prune-memories!** that deletes all memories older than N days whose importance is below a threshold, inside one transaction, and returns the number of rows removed. Then delete any rows in **tags** that no longer link to any memory. Add tests that check the FTS5 index no longer finds the pruned text.

4. **Hybrid search.** Add a **memory_embeddings** table with a **memory_id** foreign key and a **BLOB** column that holds a vector of floats (pack it with **real->floating-point-bytes**). Using the embedding code from the embeddings chapter, or a fake embedding function for offline tests, write **hybrid-search** that runs both an FTS5 query and a vector similarity scan, then merges the two ranked lists with reciprocal rank fusion: each memory scores the sum of **1 / (60 + rank)** over the lists it appears in.

5. **A memory tool for an LLM.** Using the tool calling code from the Ollama tools chapter, expose **add-memory!** and **search-memories** as two tools named **remember** and **recall**. Run a short conversation where you tell the model a preference, restart the program, and ask a question that the model can only answer by calling **recall** against the on-disk database.
