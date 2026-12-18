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
