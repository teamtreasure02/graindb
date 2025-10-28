;; ╔══════════════════════════════════════════════════════════════════════════╗
;; ║                              GRAINDB                                     ║
;; ║         immutable database inspired by datomic/datascript                ║
;; ║                   pure steel, grainorder entity ids                      ║
;; ║                                                                          ║
;; ║  "does a database need to forget? or can it remember everything?"       ║
;; ║                                                                          ║
;; ║  phase 1: in-memory prototype with eavt indexing                        ║
;; ║  team: teamtreasure02 (II. the high priestess - hidden knowledge)       ║
;; ║                                                                          ║
;; ╚══════════════════════════════════════════════════════════════════════════╝

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ DESIGN PHILOSOPHY                                                       │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; graindb treats facts as immutable. when you assert a fact, it stays forever.
;; when you "update" something, you're really adding a NEW fact with a newer
;; grainorder (timestamp).
;;
;; why? because the past is real. if you said "alice's age is 30" at grainorder
;; xzvbdg, that's TRUE for that moment. if alice turns 31, we don't erase history -
;; we add "alice's age is 31" at grainorder xzvbdh.
;;
;; this lets us ask: "what did we know at xzvbdg?" (time travel queries!)
;;
;; does this make sense? let's build it step by step.

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ CORE DATA STRUCTURE: THE DATOM                                         │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; a datom is a fact. it has 5 parts (E-A-V-T-Op):
;;
;; E  = entity id (grainorder: "xzvbdg")
;; A  = attribute (keyword: :user/name)
;; V  = value (any type: "alice", 42, true)
;; T  = transaction (grainorder when fact was added: "xzvbdh")
;; Op = operation (:assert or :retract)
;;
;; example datom:
;; ["xzvbdg" :user/name "alice" "xzvbdh" :assert]
;;
;; this says: "at transaction xzvbdh, we asserted that entity xzvbdg has
;; attribute :user/name with value 'alice'"

(require-builtin steel/hash)

;; constructor: make a datom
(define (datom entity attribute value tx op)
  (list entity attribute value tx op))

;; accessors: get parts of a datom
(define (datom-e d) (list-ref d 0))
(define (datom-a d) (list-ref d 1))
(define (datom-v d) (list-ref d 2))
(define (datom-t d) (list-ref d 3))
(define (datom-op d) (list-ref d 4))

;; pretty print a datom for debugging
(define (datom->string d)
  (format "[~a ~a ~a tx:~a ~a]"
          (datom-e d)
          (datom-a d)
          (datom-v d)
          (datom-t d)
          (datom-op d)))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ GRAINORDER INTEGRATION                                                  │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; graindb uses grainorder for TWO things:
;; 1. entity ids (every entity gets a unique grainorder)
;; 2. transaction ids (every transaction gets a unique grainorder)
;;
;; this means entities and transactions are TEMPORALLY ORDERED.
;; smaller grainorder = newer entity/transaction!
;;
;; question: why is this powerful? because you can ask:
;; "show me all entities created between xzvbdg and xzvbdk"
;; and the answer is just a range query on grainorder!

;; the grainorder alphabet (from grainorder.scm)
(define alphabet '(#\x #\b #\d #\g #\h #\j #\k #\l #\m #\n #\s #\v #\z))

;; find index of character in alphabet
(define (char-index c)
  (let loop ([lst alphabet] [i 0])
    (cond
      [(null? lst) #f]
      [(char=? (car lst) c) i]
      [else (loop (cdr lst) (+ i 1))])))

;; validate: is this a proper grainorder?
(define (is-valid-grainorder? code)
  (and (string? code)
       (= (string-length code) 6)
       ;; all chars must be in alphabet
       (let ([chars (string->list code)])
         (andmap (lambda (c) (char-index c)) chars))
       ;; no repeating characters
       (let ([chars (string->list code)])
         (= (length chars) (length (remove-duplicates chars))))))

;; get next grainorder (head-insert: smaller alphabet = newer)
(define (next-grainorder code)
  (if (not (is-valid-grainorder? code))
      (error "invalid grainorder:" code)
      (let ([chars (string->list code)])
        (let loop ([pos 5])  ;; start at rightmost (6th char, 0-indexed)
          (if (< pos 0)
              (error "grainorder exhausted - no more space!")
              (let* ([c (list-ref chars pos)]
                     [idx (char-index c)])
                (if (and idx (> idx 0))
                    ;; decrement this position
                    (let ([new-char (list-ref alphabet (- idx 1))])
                      ;; check if new char already exists in code
                      (if (member new-char (take chars pos))
                          ;; conflict! try next position left
                          (loop (- pos 1))
                          ;; no conflict, use it
                          (list->string
                            (append (take chars pos)
                                    (list new-char)
                                    (drop chars (+ pos 1))))))
                    ;; this position is at min, try next left
                    (loop (- pos 1)))))))))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ DATABASE STRUCTURE: THE 4 INDEXES                                      │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; graindb maintains 4 indexes for fast queries (inspired by datomic):
;;
;; EAVT = entity → attribute → value → transaction
;;        "what are all facts about entity xzvbdg?"
;;
;; AEVT = attribute → entity → value → transaction
;;        "which entities have attribute :user/name?"
;;
;; AVET = attribute → value → entity → transaction
;;        "which entities have :user/name = 'alice'?"
;;
;; VAET = value → attribute → entity → transaction
;;        "what refers to entity xzvbdg?" (reverse references)
;;
;; each index is a sorted list of datoms, sorted by the index's key order.
;;
;; why 4 indexes? because different queries need different access patterns!
;; the "right" index makes your query fast (O(log n) instead of O(n)).

;; database: a struct holding all 4 indexes + metadata
(define (make-db)
  (hash
    :eavt '()      ;; list of datoms sorted by [e a v t]
    :aevt '()      ;; list of datoms sorted by [a e v t]
    :avet '()      ;; list of datoms sorted by [a v e t]
    :vaet '()      ;; list of datoms sorted by [v a e t]
    :schema {}     ;; attribute definitions (coming soon!)
    :tx-log '()    ;; list of all transactions (for time travel)
    :next-tx "xzvbdg"  ;; next available transaction grainorder
    ))

;; get an index from the db
(define (db-index db index-name)
  (hash-ref db index-name))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ INDEXING: SORTING DATOMS                                               │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; to insert a datom into an index, we need to know:
;; 1. what's the sort order for this index?
;; 2. where does the new datom go in the sorted list?
;;
;; let's define comparison functions for each index.

;; compare two datoms by EAVT order
(define (datom-eavt<? d1 d2)
  (or (string<? (datom-e d1) (datom-e d2))
      (and (string=? (datom-e d1) (datom-e d2))
           (or (symbol<? (datom-a d1) (datom-a d2))
               (and (equal? (datom-a d1) (datom-a d2))
                    (or (value<? (datom-v d1) (datom-v d2))
                        (and (equal? (datom-v d1) (datom-v d2))
                             (string<? (datom-t d1) (datom-t d2)))))))))

;; compare two datoms by AEVT order
(define (datom-aevt<? d1 d2)
  (or (symbol<? (datom-a d1) (datom-a d2))
      (and (equal? (datom-a d1) (datom-a d2))
           (or (string<? (datom-e d1) (datom-e d2))
               (and (string=? (datom-e d1) (datom-e d2))
                    (or (value<? (datom-v d1) (datom-v d2))
                        (and (equal? (datom-v d1) (datom-v d2))
                             (string<? (datom-t d1) (datom-t d2)))))))))

;; compare two datoms by AVET order
(define (datom-avet<? d1 d2)
  (or (symbol<? (datom-a d1) (datom-a d2))
      (and (equal? (datom-a d1) (datom-a d2))
           (or (value<? (datom-v d1) (datom-v d2))
               (and (equal? (datom-v d1) (datom-v d2))
                    (or (string<? (datom-e d1) (datom-e d2))
                        (and (string=? (datom-e d1) (datom-e d2))
                             (string<? (datom-t d1) (datom-t d2)))))))))

;; compare two datoms by VAET order
(define (datom-vaet<? d1 d2)
  (or (value<? (datom-v d1) (datom-v d2))
      (and (equal? (datom-v d1) (datom-v d2))
           (or (symbol<? (datom-a d1) (datom-a d2))
               (and (equal? (datom-a d1) (datom-a d2))
                    (or (string<? (datom-e d1) (datom-e d2))
                        (and (string=? (datom-e d1) (datom-e d2))
                             (string<? (datom-t d1) (datom-t d2)))))))))

;; helper: compare values (works for strings, numbers, booleans, symbols)
(define (value<? v1 v2)
  (cond
    [(and (string? v1) (string? v2)) (string<? v1 v2)]
    [(and (number? v1) (number? v2)) (< v1 v2)]
    [(and (boolean? v1) (boolean? v2)) (and (not v1) v2)]  ;; false < true
    [(and (symbol? v1) (symbol? v2)) (symbol<? v1 v2)]
    [else false]))  ;; different types, arbitrary order

;; helper: compare symbols (convert to strings)
(define (symbol<? s1 s2)
  (string<? (symbol->string s1) (symbol->string s2)))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ INSERTION: ADDING DATOMS TO INDEXES                                    │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; when we transact a datom, we need to insert it into all 4 indexes.
;; each index maintains sorted order for fast binary search later.

;; insert a datom into a sorted index
(define (insert-datom index datom compare-fn)
  (let loop ([before '()] [after index])
    (cond
      [(null? after)
       ;; reached end, append here
       (append before (list datom))]
      [(compare-fn datom (car after))
       ;; datom goes before current position
       (append before (list datom) after)]
      [else
       ;; keep searching
       (loop (append before (list (car after))) (cdr after))])))

;; add a datom to all 4 indexes
(define (index-datom db datom)
  (hash-insert
    (hash-insert
      (hash-insert
        (hash-insert db
          :eavt (insert-datom (db-index db :eavt) datom datom-eavt<?))
        :aevt (insert-datom (db-index db :aevt) datom datom-aevt<?))
      :avet (insert-datom (db-index db :avet) datom datom-avet<?))
    :vaet (insert-datom (db-index db :vaet) datom datom-vaet<?)))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ TRANSACTIONS: THE HEART OF GRAINDB                                     │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; a transaction is a list of operations that happen atomically:
;;
;; (transact! db
;;   [[:db/add "xzvbdg" :user/name "alice"]
;;    [:db/add "xzvbdg" :user/age 30]
;;    [:db/add "xzvbdh" :user/name "bob"]])
;;
;; this creates 3 datoms, all with the same transaction grainorder.
;; either ALL succeed or NONE do (atomicity).

;; transaction operation types
(define (is-add-op? op) (equal? (car op) :db/add))
(define (is-retract-op? op) (equal? (car op) :db/retract))

;; process a single transaction operation
(define (process-op db op tx-id)
  (cond
    [(is-add-op? op)
     (let ([e (list-ref op 1)]
           [a (list-ref op 2)]
           [v (list-ref op 3)])
       ;; validate entity id is a grainorder
       (if (not (is-valid-grainorder? e))
           (error "invalid entity grainorder:" e)
           ;; create and index the datom
           (let ([d (datom e a v tx-id :assert)])
             (index-datom db d))))]
    
    [(is-retract-op? op)
     (let ([e (list-ref op 1)]
           [a (list-ref op 2)]
           [v (list-ref op 3)])
       ;; create a retraction datom
       (let ([d (datom e a v tx-id :retract)])
         (index-datom db d)))]
    
    [else
     (error "unknown transaction operation:" (car op))]))

;; execute a transaction
(define (transact! db operations)
  (let* ([tx-id (hash-ref db :next-tx)]
         [next-tx-id (next-grainorder tx-id)])
    
    ;; process all operations with this tx-id
    (let ([db-after (foldl (lambda (db op) (process-op db op tx-id))
                           db
                           operations)])
      
      ;; record transaction in log
      (let ([tx-entry (hash :tx tx-id :ops operations :datoms-count (length operations))])
        (hash-insert
          (hash-insert db-after :next-tx next-tx-id)
          :tx-log (append (hash-ref db-after :tx-log) (list tx-entry)))))))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ QUERIES: FINDING DATOMS                                                │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; now that we can store datoms, how do we find them?
;; let's start simple: query a single attribute for an entity.

;; get all datoms for an entity (uses EAVT index)
(define (entity db e)
  (filter (lambda (d) (string=? (datom-e d) e))
          (db-index db :eavt)))

;; get value of attribute for entity (latest value)
(define (get db e a)
  (let ([datoms (filter (lambda (d)
                          (and (string=? (datom-e d) e)
                               (equal? (datom-a d) a)
                               (equal? (datom-op d) :assert)))
                        (db-index db :eavt))])
    (if (null? datoms)
        #f  ;; no value found
        ;; return value from latest datom (largest grainorder = oldest,
        ;; but we want most recent = smallest grainorder)
        (datom-v (car (reverse datoms))))))

;; get all entities with a specific attribute (uses AEVT index)
(define (entities-with-attr db a)
  (map datom-e
       (filter (lambda (d)
                 (and (equal? (datom-a d) a)
                      (equal? (datom-op d) :assert)))
               (db-index db :aevt))))

;; get all entities where attribute has specific value (uses AVET index)
(define (entities-where db a v)
  (map datom-e
       (filter (lambda (d)
                 (and (equal? (datom-a d) a)
                      (equal? (datom-v d) v)
                      (equal? (datom-op d) :assert)))
               (db-index db :avet))))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ TIME TRAVEL: QUERIES AS OF A GRAINORDER                                │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; this is where graindb gets magical! because every datom has a transaction
;; grainorder, we can ask: "what did the database look like at grainorder xzvbdk?"
;;
;; implementation: filter datoms to only those with tx <= target grainorder.

;; get database state as of a specific grainorder
(define (db-as-of db target-tx)
  ;; filter all indexes to only include datoms with tx <= target-tx
  ;; (remember: smaller grainorder = newer, so we want >= in string comparison)
  (let ([filter-fn (lambda (d) (string>=? (datom-t d) target-tx))])
    (hash
      :eavt (filter filter-fn (db-index db :eavt))
      :aevt (filter filter-fn (db-index db :aevt))
      :avet (filter filter-fn (db-index db :avet))
      :vaet (filter filter-fn (db-index db :vaet))
      :schema (hash-ref db :schema)
      :tx-log (filter (lambda (tx) (string>=? (hash-ref tx :tx) target-tx))
                      (hash-ref db :tx-log))
      :next-tx (hash-ref db :next-tx))))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ PRETTY PRINTING: DEBUGGING & INTROSPECTION                             │
;; └────────────────────────────────────────────────────────────────────────┘

;; print database statistics
(define (db-stats db)
  (displayln "╔════════════════════════════════════════════════╗")
  (displayln "║           GRAINDB STATISTICS                   ║")
  (displayln "╚════════════════════════════════════════════════╝")
  (displayln (format "Total datoms:    ~a" (length (db-index db :eavt))))
  (displayln (format "Transactions:    ~a" (length (hash-ref db :tx-log))))
  (displayln (format "Next tx:         ~a" (hash-ref db :next-tx)))
  (displayln (format "EAVT index size: ~a" (length (db-index db :eavt))))
  (displayln (format "AEVT index size: ~a" (length (db-index db :aevt))))
  (displayln (format "AVET index size: ~a" (length (db-index db :avet))))
  (displayln (format "VAET index size: ~a" (length (db-index db :vaet))))
  (displayln ""))

;; print all datoms in an entity
(define (print-entity db e)
  (displayln (format "Entity ~a:" e))
  (for-each (lambda (d) (displayln (format "  ~a" (datom->string d))))
            (entity db e))
  (displayln ""))

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ EXAMPLES: LET'S USE GRAINDB!                                           │
;; └────────────────────────────────────────────────────────────────────────┘

;; create a new database
(define my-db (make-db))

;; add some users
(define my-db
  (transact! my-db
    [[:db/add "xzvbdg" :user/name "alice"]
     [:db/add "xzvbdg" :user/age 30]
     [:db/add "xzvbdg" :user/email "alice@grain.network"]]))

(define my-db
  (transact! my-db
    [[:db/add "xzvbdh" :user/name "bob"]
     [:db/add "xzvbdh" :user/age 25]]))

;; query: what's alice's name?
(displayln (format "Alice's name: ~a" (get my-db "xzvbdg" :user/name)))

;; query: who has :user/name attribute?
(displayln (format "Users with names: ~a" (entities-with-attr my-db :user/name)))

;; query: find user named "bob"
(displayln (format "Users named bob: ~a" (entities-where my-db :user/name "bob")))

;; show database stats
(db-stats my-db)

;; update alice's age (really: add new fact)
(define my-db
  (transact! my-db
    [[:db/add "xzvbdg" :user/age 31]]))

;; query: what's alice's age NOW?
(displayln (format "Alice's age (latest): ~a" (get my-db "xzvbdg" :user/age)))

;; time travel: what was alice's age at the first transaction?
(define past-db (db-as-of my-db "xzvbdg"))  ;; first tx grainorder
(displayln (format "Alice's age (at xzvbdg): ~a" (get past-db "xzvbdg" :user/age)))

;; print alice's complete history
(print-entity my-db "xzvbdg")

;; ┌────────────────────────────────────────────────────────────────────────┐
;; │ PHASE 1 COMPLETE!                                                      │
;; └────────────────────────────────────────────────────────────────────────┘
;;
;; what we built:
;; ✅ datom structure (E-A-V-T-Op)
;; ✅ grainorder integration (entity ids + transaction ids)
;; ✅ 4 indexes (EAVT, AEVT, AVET, VAET)
;; ✅ transact! function (atomic operations)
;; ✅ basic queries (entity, get, entities-with-attr, entities-where)
;; ✅ time travel (db-as-of)
;;
;; what's next (phase 2):
;; - datalog queries ([:find ?e :where [?e :user/name "alice"]])
;; - schema validation (required attrs, types, cardinality)
;; - pull api (get nested entities in one call)
;; - persistence (save/load from disk)
;; - graintime integration (query by nakshatra, ascendant, etc)
;; - rust bindings (call from rust via steel ffi)
;;
;; does this foundation make sense? are you ready to build on it?
;;
;; now == next + 1 🌾

(displayln "")
(displayln "╔════════════════════════════════════════════════════════════════════╗")
(displayln "║  GRAINDB PHASE 1: LOADED! 🌾⚡                                      ║")
(displayln "║  immutable database with time travel queries                       ║")
(displayln "║  try: (db-stats my-db) or (print-entity my-db \"xzvbdg\")          ║")
(displayln "╚════════════════════════════════════════════════════════════════════╝")

