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
