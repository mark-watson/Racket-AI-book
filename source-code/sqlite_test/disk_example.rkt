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
