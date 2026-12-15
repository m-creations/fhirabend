;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *term-index* nil)

(defun %current-term-index ()
  (let ((tenant (%effective-tenant)))
    (if tenant (tenant-term-index tenant) *term-index*)))

(defvar *vs-cache-bytes* (* 256 1024 1024))

(defvar *vs-compute* nil)

(defun %vs-provider (key)
  (declare (ignore key))
  (let ((data (funcall *vs-compute*)))
    (values data
            (etypecase data
              (simple-bit-vector (ceiling (length data) 8))
              (string (length data))))))

(defun %vs-fetch (index key compute)
  (let ((*vs-compute* compute))
    (cacle:cache-fetch (term-index-vs-cache index) key)))

(defstruct (term-index (:constructor %make-term-index))
  (uris nil :type simple-vector :read-only t)       ; system-id -> uri
  (uri-names nil :type simple-vector :read-only t)  ; system-id -> name
  ;; a system-id identifies one (uri, version) pair
  (uri-versions nil :type simple-vector :read-only t) ; system-id -> version ("" = none)
  (uri-statuses nil :type simple-vector :read-only t) ; system-id -> status or NIL
  (uri-ids nil :type hash-table :read-only t)       ; (uri . version) -> system-id
  (uri-index nil :type hash-table :read-only t)     ; uri -> (system-id ...)
  ;; one perfect hash per system over its codes, plus the base of its
  ;; contiguous slot range. LIMITS is the allocated range length.
  (phashes nil :type simple-vector :read-only t)    ; system-id -> phash | NIL
  (bases nil :type simple-vector :read-only t)      ; system-id -> base | NIL
  (limits nil :type simple-vector :read-only t)     ; system-id -> range length
  ;; 32 bits, matching term.uri.id. The slack slots at the end of a
  ;; range carry system 0, which no term_uri row has.
  (systems nil :type (simple-array (unsigned-byte 32) (*)) :read-only t)
  (codes nil :type simple-vector :read-only t)      ; dense-id -> code
  (displays nil :type simple-vector :read-only t)
  (entries nil :type (simple-array (unsigned-byte 32) (*)) :read-only t)
  (exits nil :type (simple-array (unsigned-byte 32) (*)) :read-only t)
  ;; DAG systems (any concept with more than one parent) get a sorted
  ;; ancestor-closure array per dense id; tree systems keep NIL here
  (ancestors nil :type simple-vector :read-only t)
  ;; attribute relationships in CSR layout: slot s's rows are at
  ;; rel-offsets[s] ..< rel-offsets[s+1] of the three parallel arrays
  (rel-offsets nil :type (simple-array (unsigned-byte 32) (*))
               :read-only t)
  (rel-types nil :type (simple-array (unsigned-byte 32) (*))
             :read-only t)
  (rel-targets nil :type (simple-array (unsigned-byte 32) (*))
               :read-only t)
  (rel-groups nil :type (simple-array (unsigned-byte 32) (*))
              :read-only t)
  ;; refset-slot -> sorted member-slot array
  (refsets nil :type hash-table :read-only t)
  ;; ValueSet cache: bitsets and rendered $expand bodies, byte-bounded
  ;; LRU; it dies with the index. Callers never mutate a bitset.
  (vs-cache (cacle:make-cache *vs-cache-bytes* #'%vs-provider
                              :policy :lru :test #'equal)
            :type cacle:cache :read-only t)
  ;; allocated slots (concepts, slack and holes): the length of the
  ;; parallel arrays and of every expansion bitset
  (capacity 0 :type fixnum :read-only t)
  ;; concepts actually present, the figure $load-terminology reports
  (live 0 :type fixnum :read-only t))

(defun %cs-designations (concept)
  (let ((designations (jaysimd:json-get concept "designation"))
        (rows '()))
    (when (and designations
               (eq :array (jaysimd:json-type designations)))
      (jaysimd:map-json-array
       (lambda (designation)
         (let ((language (%string-member designation "language"))
               (value (%string-member designation "value")))
           (when (and language value)
             (push (cons language value) rows))))
       designations))
    (nreverse rows)))

(defun %cs-property-value (property)
  (and (eq :object (jaysimd:json-type property))
       (loop for key in '("valueCode" "valueString" "valueBoolean"
                          "valueInteger" "valueDecimal" "valueDateTime")
             for node = (jaysimd:json-get property key)
             when node
               return (case (jaysimd:json-type node)
                        (:string (jaysimd:json-value node))
                        (:boolean (if (jaysimd:json-value node)
                                      "true" "false"))
                        ((:integer :double)
                         (princ-to-string (jaysimd:json-value node)))))))

(defun %cs-properties (concept)
  (let ((properties (jaysimd:json-get concept "property"))
        (rows '()))
    (when (and properties
               (eq :array (jaysimd:json-type properties)))
      (jaysimd:map-json-array
       (lambda (property)
         (let ((code (%string-member property "code"))
               (value (%cs-property-value property)))
           (when (and code value)
             (push (cons code value) rows))))
       properties))
    (nreverse rows)))

(defun %walk-cs-concepts (array parent collect)
  (jaysimd:map-json-array
   (lambda (concept)
     (when (eq :object (jaysimd:json-type concept))
       (let ((code (%string-member concept "code"))
             (display (%string-member concept "display")))
         (when code
           (funcall collect code display parent
                    (%cs-designations concept)
                    (%cs-properties concept))
           (let ((children (jaysimd:json-get concept "concept")))
             (when (and children
                        (eq :array (jaysimd:json-type children)))
               (%walk-cs-concepts children code collect)))))))
   array))

(defun %term-property-ddl (schema)
  (postmodern:query
   (format nil "CREATE TABLE IF NOT EXISTS ~a.term_property (~
                  system_id integer NOT NULL ~
                    REFERENCES ~a.term_uri(id), ~
                  code text NOT NULL, ~
                  property text NOT NULL, ~
                  value text NOT NULL, ~
                  PRIMARY KEY (system_id, code, property, value))"
           schema schema))
  ;; the value is part of the key: a code may carry one property more
  ;; than once (a LOINC term with two answer lists)
  (unless (postmodern:query
           "SELECT 1 FROM pg_constraint
             WHERE conname = 'term_property_pkey'
               AND connamespace = $1::regnamespace
               AND cardinality(conkey) = 4"
           schema :single)
    (postmodern:query
     (format nil "ALTER TABLE ~a.term_property ~
                  DROP CONSTRAINT IF EXISTS term_property_pkey" schema))
    (postmodern:query
     (format nil "ALTER TABLE ~a.term_property ADD PRIMARY KEY ~
                  (system_id, code, property, value)" schema)))
  ;; the filter query is (system, property, value) -> codes
  (postmodern:query
   (format nil "CREATE INDEX IF NOT EXISTS term_property_value_idx ~
                ON ~a.term_property (system_id, property, lower(value))"
           schema)))

(defun %term-designation-ddl (schema)
  (postmodern:query
   (format nil "CREATE TABLE IF NOT EXISTS ~a.term_designation (~
                  system_id integer NOT NULL ~
                    REFERENCES ~a.term_uri(id), ~
                  code text NOT NULL, ~
                  lang text NOT NULL, ~
                  value text NOT NULL)"
           schema schema))
  (postmodern:query
   (format nil "CREATE INDEX IF NOT EXISTS term_designation_code_idx ~
                ON ~a.term_designation (system_id, code)"
           schema)))

(defun %ensure-uri (uri version name status)
  (caar (%dynamic-query
         (format nil "INSERT INTO ~a.term_uri (uri, version, name, status) ~
                      VALUES ($1, $2, $3, $4) ~
                      ON CONFLICT (uri, version) DO UPDATE ~
                        SET name = EXCLUDED.name, ~
                            status = EXCLUDED.status ~
                      RETURNING id" *schema*)
         (list uri (or version "") (or name :null) (or status :null)))))

(defun compile-terminology ()
  (with-tenant ((%require-effective-tenant))
    (postmodern:with-connection *db-spec*
      (%compile-terminology))))

(defun load-terminology ()
  (with-tenant ((%require-effective-tenant))
    (postmodern:with-connection *db-spec*
    ;; received ASC: of duplicate url|version rows the latest wins;
    ;; distinct versions get their own system id. One transaction.
    (postmodern:with-transaction ()
      (dolist (row (%dynamic-query
                    (format nil "SELECT j::text FROM ~a r ~
                                 ORDER BY received"
                            (%qtable (gethash "CodeSystem"
                                              *resource-types*)))
                    '()))
        (%extract-codesystem
         (jaysimd:document-root (jaysimd:parse-document (first row))))))
    ;; a versionless row shadowed by a versioned one is a leftover
    (prune-superseded-term-systems)
    (%compile-terminology))))

(defparameter +term-tables+
  '("term_property" "term_designation" "term_refset" "term_rel"
    "term_edge" "term_concept"))

(defun %reset-term-system (system-id)
  (dolist (table +term-tables+)
    (%dynamic-query
     (format nil "DELETE FROM ~a.~a WHERE system_id = $1"
             *schema* table)
     (list system-id))))

(defun %copy-term-properties (rows)
  (let ((writer (cl-postgres:open-db-writer
                 postmodern:*database*
                 (format nil "~a.term_property" *schema*)
                 '("system_id" "code" "property" "value"))))
    (map nil (lambda (row) (cl-postgres:db-write-row writer row)) rows)
    (cl-postgres:close-db-writer writer)
    (length rows)))

(defun %extract-codesystem (root)
  (let ((url (%string-member root "url"))
        (version (%string-member root "version"))
        (status (%string-member root "status"))
        (name (or (%string-member root "name")
                  (%string-member root "title")))
        (concepts (jaysimd:json-get root "concept")))
    (when (and url concepts
               (eq :array (jaysimd:json-type concepts)))
      (let ((system-id (%ensure-uri url version name status)))
        (%reset-term-system system-id)
        (%walk-cs-concepts
         concepts nil
         (lambda (code display parent designations properties)
           (%dynamic-query
            (format nil "INSERT INTO ~a.term_concept ~
                           (system_id, code, display) ~
                         VALUES ($1, $2, $3) ~
                         ON CONFLICT (system_id, code) DO UPDATE ~
                           SET display = EXCLUDED.display"
                    *schema*)
            (list system-id code (or display :null)))
           (loop for (language . value) in designations
                 do (%dynamic-query
                     (format nil "INSERT INTO ~a.term_designation ~
                                    (system_id, code, lang, value) ~
                                  VALUES ($1, $2, $3, $4)" *schema*)
                     (list system-id code language value)))
           (loop for (property . value) in properties
                 do (%dynamic-query
                     (format nil "INSERT INTO ~a.term_property ~
                                    (system_id, code, property, value) ~
                                  VALUES ($1, $2, $3, $4) ~
                                  ON CONFLICT DO NOTHING" *schema*)
                     (list system-id code property value)))
           (when parent
             (%dynamic-query
              (format nil "INSERT INTO ~a.term_edge ~
                             (system_id, child_code, parent_code) ~
                           VALUES ($1, $2, $3) ~
                           ON CONFLICT DO NOTHING" *schema*)
              (list system-id code parent)))))
        system-id))))

(defun %term-uri-id (url version)
  (caar (%dynamic-query
         (format nil "SELECT id FROM ~a.term_uri ~
                      WHERE uri = $1 AND version = $2" *schema*)
         (list url (or version "")))))

(defun %remove-term-system (url version)
  (dolist (table +term-tables+)
    (%dynamic-query
     (format nil "DELETE FROM ~a.~a t USING ~a.term_uri u ~
                  WHERE t.system_id = u.id ~
                    AND u.uri = $1 AND u.version = $2"
             *schema* table *schema*)
     (list url (or version ""))))
  (%dynamic-query
   (format nil "DELETE FROM ~a.term_uri ~
                WHERE uri = $1 AND version = $2" *schema*)
   (list url (or version ""))))

(defun prune-superseded-term-systems (&key dry-run)
  (postmodern:with-connection *db-spec*
    (let* ((codesystems (%qtable (gethash "CodeSystem" *resource-types*)))
           (uris (mapcar #'first
                         (%dynamic-query
                          (format nil
                                  "SELECT u.uri FROM ~a.term_uri u ~
                                   WHERE u.version = '' ~
                                     AND EXISTS (SELECT 1 ~
                                                   FROM ~a.term_uri v ~
                                                  WHERE v.uri = u.uri ~
                                                    AND v.version <> '') ~
                                     AND NOT EXISTS (SELECT 1 FROM ~a c ~
                                                      WHERE c.j->>'url' = ~
                                                            u.uri ~
                                                        AND c.j->>'version' ~
                                                            IS NULL)"
                                  *schema* *schema* codesystems)
                          '()))))
      (unless dry-run
        (dolist (uri uris) (%remove-term-system uri "")))
      (when uris
        (format t "~&[terminology] ~:[pruned~;would prune~] ~d ~
                   superseded versionless system~:p~%"
                dry-run (length uris)))
      (values (length uris) uris))))

(defvar *full-compiles* 0)

(defvar *system-compiles* 0)

(defvar *term-compile-lock*
  (sb-thread:make-mutex :name "fhirabend-term-compile"))

(defun %system-slack (n)
  (+ n (max 8 (ceiling n 4))))

(defun %load-term-uris ()
  (let* ((uri-rows (%dynamic-query
                    (format nil "SELECT id, uri, COALESCE(name,''), ~
                                        COALESCE(version,''), status ~
                                 FROM ~a.term_uri" *schema*)
                    '()))
         (max-id (reduce #'max uri-rows :key #'first
                                        :initial-value 0))
         (uris (make-array (1+ max-id) :initial-element nil))
         (uri-names (make-array (1+ max-id) :initial-element nil))
         (uri-versions (make-array (1+ max-id) :initial-element nil))
         (uri-statuses (make-array (1+ max-id) :initial-element nil))
         (uri-ids (make-hash-table :test #'equal))
         (uri-index (make-hash-table :test #'equal)))
    (loop for (id uri name version status) in uri-rows
          do (setf (aref uris id) uri
                   (aref uri-names id) name
                   (aref uri-versions id) version
                   (aref uri-statuses id) (if (eq status :null) nil status)
                   (gethash (cons uri version) uri-ids) id)
             (push id (gethash uri uri-index)))
    (values uris uri-names uri-versions uri-statuses uri-ids
            uri-index)))

(define-condition term-compile-drift (error)
  ((reason :initarg :reason :reader term-compile-drift-reason))
  (:report (lambda (c s)
             (format s "terminology compile drift: ~a"
                     (term-compile-drift-reason c)))))

(defun %compile-system-slice (id base limit rows edge-rows systems
                              codes displays entries exits ancestors)
  (when (> (length rows) limit)
    (error 'term-compile-drift
           :reason (format nil "system ~d holds ~d rows but its range ~
                                was counted for ~d"
                           id (length rows) limit)))
  (let ((phash (perfect-hash:build (mapcar #'first rows))))
    (loop for (code display) in rows
          for slot = (+ base (perfect-hash:lookup phash code))
          do (setf (aref systems slot) id
                   (aref codes slot) code
                   (aref displays slot) display))
    (flet ((slot-of (code)
             (let ((i (perfect-hash:lookup phash code)))
               (when i
                 (let ((slot (+ base i)))
                   (when (equal code (aref codes slot)) slot))))))
      (let ((parents (make-array limit :initial-element '()))
            (kids (make-array limit :initial-element '()))
            (dag nil))
        ;; adjacency from term_edge; edges naming unknown codes are ignored
        (loop for (child parent) in edge-rows
              for cslot = (slot-of child)
              for pslot = (slot-of parent)
              when (and cslot pslot)
                do (push pslot (aref parents (- cslot base)))
                   (push cslot (aref kids (- pslot base))))
        ;; a concept with more than one parent makes its system a DAG
        (dotimes (i limit)
          (when (rest (aref parents i)) (setf dag t)))
        (if dag
            ;; per-concept sorted ancestor closure, memoised iterative
            ;; post-order over the parent relation
            (let ((done (make-array limit :element-type 'bit
                                          :initial-element 0)))
              (flet ((closure (start)
                       (let ((stack (list start)))
                         (loop while stack
                               do (let* ((s (first stack))
                                         (pending
                                           (remove-if
                                            (lambda (p)
                                              (or (plusp (sbit done (- p base)))
                                                  ;; cycle guard: a parent already on the stack
                                                  (member p stack)))
                                            (aref parents (- s base)))))
                                    (cond
                                      ((plusp (sbit done (- s base)))
                                       (pop stack))
                                      (pending
                                       (dolist (p pending) (push p stack)))
                                      (t
                                       (let ((set '()))
                                         (dolist (p (aref parents (- s base)))
                                           (push p set)
                                           (loop for a across
                                                     (or (aref ancestors p) #())
                                                 do (push a set)))
                                         (let ((v (sort (delete-duplicates set)
                                                        #'<)))
                                           (setf (aref ancestors s)
                                                 (make-array
                                                  (length v)
                                                  :element-type '(unsigned-byte 32)
                                                  :initial-contents v))))
                                       (setf (sbit done (- s base)) 1)
                                       (pop stack))))))))
                (dotimes (i limit)
                  (when (and (aref codes (+ base i))
                             (zerop (sbit done i)))
                    (closure (+ base i))))))
            ;; tree systems: preorder interval labels, numbered within the range
            (let ((counter 0))
              (labels ((visit (slot)
                         ;; iterative DFS to survive deep hierarchies
                         (let ((stack (list (cons slot :enter))))
                           (loop while stack
                                 do (destructuring-bind (s . phase)
                                        (pop stack)
                                      (ecase phase
                                        (:enter
                                         (setf (aref entries s) counter)
                                         (incf counter)
                                         (push (cons s :exit) stack)
                                         (dolist (child (aref kids (- s base)))
                                           (push (cons child :enter) stack)))
                                        (:exit
                                         (setf (aref exits s) counter))))))))
                (dotimes (i limit)
                  (when (and (aref codes (+ base i))
                             (null (aref parents i)))
                    (visit (+ base i)))))))))
    phash))

(defun %clear-range (base limit systems codes displays entries exits
                     ancestors)
  (loop for slot from base below (+ base limit)
        do (setf (aref systems slot) 0
                 (aref codes slot) nil
                 (aref displays slot) nil
                 (aref entries slot) 0
                 (aref exits slot) 0
                 (aref ancestors slot) nil)))

(defun %compile-terminology ()
  (sb-thread:with-recursive-lock (*term-compile-lock*)
    (let ((start (get-internal-real-time)))
      (multiple-value-prog1
          (loop for attempt from 1
                do (handler-case (return (%compile-terminology-pass))
                     (term-compile-drift (c)
                       (format t "~&[terminology] ~a - retrying on a fresh ~
                                  snapshot (attempt ~d)~%" c attempt)
                       (finish-output)
                       (when (= attempt 3) (error c)))))
        ;; the compile's duration, retries included
        (let ((tenant (%effective-tenant)))
          (%note-terminology-compile
           (if tenant (tenant-name tenant) "-")
           (/ (- (get-internal-real-time) start)
              (float internal-time-units-per-second 1.0d0))))))))

(defun %compile-terminology-pass ()
  (postmodern:with-transaction (term-compile-snapshot :repeatable-read-ro)
    (incf *full-compiles*)
    (multiple-value-bind (uris uri-names uri-versions uri-statuses
                          uri-ids uri-index)
        (%load-term-uris)
      (let* ((n-systems (length uris))
             (edges-by-system (make-array n-systems :initial-element '()))
             (phashes (make-array n-systems :initial-element nil))
             (bases (make-array n-systems :initial-element nil))
             (limits (make-array n-systems :initial-element 0))
             (live 0)
             (capacity 0))
        ;; the ranges are laid out from the counts alone
        (%dynamic-query-rows
         (format nil "SELECT system_id, count(*) FROM ~a.term_concept ~
                      GROUP BY system_id" *schema*)
         '()
         (lambda (id n)
           (when (and (< id n-systems) (aref uris id) (plusp n))
             (incf live n)
             (setf (aref bases id) capacity
                   (aref limits id) (%system-slack n))
             (incf capacity (aref limits id)))))
        (%dynamic-query-rows
         (format nil "SELECT system_id, child_code, parent_code ~
                      FROM ~a.term_edge" *schema*)
         '()
         (lambda (id child parent)
           (when (and (< id n-systems) (aref bases id))
             (push (list child parent)
                   (aref edges-by-system id)))))
        (let ((systems (make-array capacity :element-type '(unsigned-byte 32)
                                            :initial-element 0))
              (codes (make-array capacity :initial-element nil))
              (displays (make-array capacity :initial-element nil))
              (entries (make-array capacity :element-type '(unsigned-byte 32)
                                            :initial-element 0))
              (exits (make-array capacity :element-type '(unsigned-byte 32)
                                          :initial-element 0))
              (ancestors (make-array capacity :initial-element nil)))
          ;; one system at a time: the ORDER BY groups the rows; a system
          ;; that arrives twice is drift, not data
          (let ((current nil)
                (buffer '()))
            (flet ((flush ()
                     (when (and current (< current n-systems)
                                (aref bases current))
                       (setf (aref phashes current)
                             (%compile-system-slice
                              current (aref bases current)
                              (aref limits current)
                              buffer (aref edges-by-system current)
                              systems codes displays entries exits
                              ancestors)
                             (aref edges-by-system current) nil))
                     (setf buffer '())))
              (%dynamic-query-rows
               (format nil "SELECT system_id, code, COALESCE(display,'') ~
                            FROM ~a.term_concept ~
                            ORDER BY system_id, code" *schema*)
               '()
               (lambda (id code display)
                 (unless (eql id current)
                   (flush)
                   (when (and (< id n-systems) (aref phashes id))
                     (error 'term-compile-drift
                            :reason (format nil "system ~d arrived ~
                                                 twice in the scan"
                                            id)))
                   (setf current id))
                 (when (and (< id n-systems) (aref bases id))
                   (push (list code display) buffer))))
              (flush)))
          (flet ((slot-of (system-id code)
                   (let ((phash (and (< system-id n-systems)
                                     (aref phashes system-id))))
                     (when phash
                       (let ((i (perfect-hash:lookup phash code)))
                         (when i
                           (let ((slot (+ i (aref bases system-id))))
                             (when (equal code (aref codes slot))
                               slot))))))))
            (multiple-value-bind (rel-offsets rel-types rel-targets
                                  rel-groups refsets)
                (%compile-rels-and-refsets #'slot-of capacity)
              (%swap-term-index
               (%make-term-index :uris uris :uri-names uri-names
                                 :uri-versions uri-versions
                                 :uri-statuses uri-statuses
                                 :uri-ids uri-ids
                                 :uri-index uri-index
                                 :phashes phashes :bases bases
                                 :limits limits
                                 :systems systems :codes codes
                                 :displays displays
                                 :entries entries :exits exits
                                 :ancestors ancestors
                                 :rel-offsets rel-offsets
                                 :rel-types rel-types
                                 :rel-targets rel-targets
                                 :rel-groups rel-groups
                                 :refsets refsets
                                 :capacity capacity :live live))
              live)))))))

(defun %report-term-leniency (index tenant)
  (let ((pins (tenant-term-version-pins tenant))
        (versions (term-index-uri-versions index)))
    (when pins
      (loop for uri being the hash-keys of pins using (hash-value pin)
            do (if (gethash (cons uri pin) (term-index-uri-ids index))
                   (format t "~&[terminology] ~a: versionless queries ~
                              pinned to version ~a~%" uri pin)
                   (format t "~&[terminology] ~a: pinned version ~a is ~
                              not loaded; versionless queries treat ~
                              the system as unknown~%" uri pin))))
    (when (eq :prefer-latest-loaded
              (tenant-term-version-preference tenant))
      (loop for uri being the hash-keys
              of (term-index-uri-index index) using (hash-value ids)
            when (and (rest ids)
                      (not (and pins (gethash uri pins))))
              do (handler-case
                     (%pick-latest uri (%uri-candidates index ids))
                   (fhir-error ()
                     (format t "~&[terminology] ~a: incomparable ~
                                versions; versionless queries answer ~
                                version ~a (prefer-latest-loaded)~%"
                             uri
                             (aref versions (reduce #'max ids)))))))))

(defun %swap-term-index (index)
  (let ((tenant (%effective-tenant)))
    (if tenant
        (progn
          (setf (tenant-term-index tenant) index)
          (when (or (tenant-term-version-pins tenant)
                    (eq :prefer-latest-loaded
                        (tenant-term-version-preference tenant)))
            (%report-term-leniency index tenant)))
        (setf *term-index* index)))
  index)

(defun %compile-rels-and-refsets (slot-of capacity)
  (let ((per-slot (make-array capacity :initial-element '()))
        (total 0))
    (%dynamic-query-rows
     (format nil "SELECT system_id, source_code, type_code, ~
                         target_code, rel_group ~
                  FROM ~a.term_rel" *schema*)
     '()
     (lambda (system-id source type target group)
       (let ((sslot (funcall slot-of system-id source))
             (tslot (funcall slot-of system-id type))
             (vslot (funcall slot-of system-id target)))
         (when (and sslot tslot vslot)
           (push (list tslot vslot group) (aref per-slot sslot))
           (incf total)))))
    (let ((offsets (make-array (1+ capacity)
                               :element-type '(unsigned-byte 32)))
          (types (make-array total :element-type '(unsigned-byte 32)))
          (targets (make-array total
                               :element-type '(unsigned-byte 32)))
          (groups (make-array total
                              :element-type '(unsigned-byte 32)))
          (i 0))
      (dotimes (slot capacity)
        (setf (aref offsets slot) i)
        (dolist (rel (aref per-slot slot))
          (setf (aref types i) (first rel)
                (aref targets i) (second rel)
                (aref groups i) (third rel))
          (incf i)))
      (setf (aref offsets capacity) i)
      (let ((refsets (make-hash-table))
            (members (make-hash-table)))
        (%dynamic-query-rows
         (format nil "SELECT system_id, refset_code, member_code ~
                      FROM ~a.term_refset" *schema*)
         '()
         (lambda (system-id refset member)
           (let ((rslot (funcall slot-of system-id refset))
                 (mslot (funcall slot-of system-id member)))
             (when (and rslot mslot)
               (push mslot (gethash rslot members))))))
        (loop for rslot being the hash-keys of members
                using (hash-value slots)
              do (let ((v (sort slots #'<)))
                   (setf (gethash rslot refsets)
                         (make-array (length v)
                                     :element-type '(unsigned-byte 32)
                                     :initial-contents v))))
        (values offsets types targets groups refsets)))))

(defun %system-rels (id base limit slot-of)
  (let ((per-slot (make-array limit :initial-element '()))
        (total 0))
    (%dynamic-query-rows
     (format nil "SELECT source_code, type_code, target_code, ~
                         rel_group ~
                  FROM ~a.term_rel WHERE system_id = $1" *schema*)
     (list id)
     (lambda (source type target group)
       (let ((sslot (funcall slot-of source))
             (tslot (funcall slot-of type))
             (vslot (funcall slot-of target)))
         (when (and sslot tslot vslot)
           (push (list tslot vslot group)
                 (aref per-slot (- sslot base)))
           (incf total)))))
    (let ((members (make-hash-table)))
      (%dynamic-query-rows
       (format nil "SELECT refset_code, member_code ~
                    FROM ~a.term_refset WHERE system_id = $1" *schema*)
       (list id)
       (lambda (refset member)
         (let ((rslot (funcall slot-of refset))
               (mslot (funcall slot-of member)))
           (when (and rslot mslot)
             (push mslot (gethash rslot members))))))
      (values per-slot total
              (loop for rslot being the hash-keys of members
                      using (hash-value slots)
                    collect (let ((v (sort slots #'<)))
                              (cons rslot
                                    (make-array
                                     (length v)
                                     :element-type '(unsigned-byte 32)
                                     :initial-contents v))))))))

(defun %splice-rels (index capacity old-base old-limit new-base
                     per-slot new-total)
  (let* ((old-offsets (term-index-rel-offsets index))
         (old-types (term-index-rel-types index))
         (old-targets (term-index-rel-targets index))
         (old-groups (term-index-rel-groups index))
         (old-capacity (term-index-capacity index))
         (dropped (if old-base
                      (- (aref old-offsets (+ old-base old-limit))
                         (aref old-offsets old-base))
                      0))
         (total (+ (- (aref old-offsets old-capacity) dropped)
                   new-total))
         (offsets (make-array (1+ capacity)
                              :element-type '(unsigned-byte 32)))
         (types (make-array total :element-type '(unsigned-byte 32)))
         (targets (make-array total :element-type '(unsigned-byte 32)))
         (groups (make-array total :element-type '(unsigned-byte 32)))
         (i 0))
    (flet ((in-old (slot)
             (and old-base (<= old-base slot)
                  (< slot (+ old-base old-limit))))
           (in-new (slot)
             (and new-base (<= new-base slot)
                  (< slot (+ new-base (length per-slot))))))
      (dotimes (slot capacity)
        (setf (aref offsets slot) i)
        (cond
          ((in-new slot)
           (dolist (rel (aref per-slot (- slot new-base)))
             (setf (aref types i) (first rel)
                   (aref targets i) (second rel)
                   (aref groups i) (third rel))
             (incf i)))
          ((or (in-old slot) (>= slot old-capacity)))
          (t
           (loop for k from (aref old-offsets slot)
                   below (aref old-offsets (1+ slot))
                 do (setf (aref types i) (aref old-types k)
                          (aref targets i) (aref old-targets k)
                          (aref groups i) (aref old-groups k))
                    (incf i)))))
      (setf (aref offsets capacity) i))
    (values offsets types targets groups)))

(defun %splice-refsets (index old-base old-limit new-members)
  (let ((refsets (make-hash-table)))
    (maphash (lambda (rslot members)
               (unless (and old-base (<= old-base rslot)
                            (< rslot (+ old-base old-limit)))
                 (setf (gethash rslot refsets) members)))
             (term-index-refsets index))
    (loop for (rslot . members) in new-members
          do (setf (gethash rslot refsets) members))
    refsets))

(defun %compile-system (id)
  (let* ((index (%current-term-index))
         (rows (%dynamic-query
                (format nil "SELECT code, COALESCE(display,'') ~
                             FROM ~a.term_concept ~
                             WHERE system_id = $1 ORDER BY code"
                        *schema*)
                (list id)))
         (n (length rows))
         (old-bases (term-index-bases index))
         (old-base (and (< id (length old-bases)) (aref old-bases id)))
         (old-limit (if old-base (aref (term-index-limits index) id) 0))
         (old-n (let ((phash (and (< id (length (term-index-phashes index)))
                                  (aref (term-index-phashes index) id))))
                  (if phash (perfect-hash:phash-count phash) 0)))
         (old-capacity (term-index-capacity index))
         (fits (and old-base (<= n old-limit)))
         ;; range overflow: renumber this system into a fresh range at the
         ;; end; its old range becomes a hole
         (base (cond ((zerop n) nil) (fits old-base) (t old-capacity)))
         (limit (cond ((zerop n) 0) (fits old-limit) (t (%system-slack n))))
         (capacity (if (and base (not fits))
                       (+ old-capacity limit)
                       old-capacity))
         (live (+ (- (term-index-live index) old-n) n)))
    ;; past 3x the live concepts in allocated slots: compile in full
    (when (> capacity (* 3 (+ 1024 live)))
      (return-from %compile-system
        (format nil "capacity ~d for ~d concepts" capacity live)))
    (multiple-value-bind (uris uri-names uri-versions uri-statuses
                          uri-ids uri-index)
        (%load-term-uris)
      (when (and (plusp n) (>= id (length uris)))
        ;; concepts without a term_uri row are not addressable
        (return-from %compile-system
          (format nil "system ~d has ~d concepts but no term_uri row"
                  id n)))
      (let* ((n-systems (length uris))
             (phashes (make-array n-systems :initial-element nil))
             (bases (make-array n-systems :initial-element nil))
             (limits (make-array n-systems :initial-element 0))
             (grew (/= capacity old-capacity))
             (systems (if grew
                          (let ((a (make-array capacity
                                               :element-type '(unsigned-byte 32)
                                               :initial-element 0)))
                            (replace a (term-index-systems index)))
                          (copy-seq (term-index-systems index))))
             (codes (if grew
                        (replace (make-array capacity :initial-element nil)
                                 (term-index-codes index))
                        (copy-seq (term-index-codes index))))
             (displays (if grew
                           (replace (make-array capacity :initial-element nil)
                                    (term-index-displays index))
                           (copy-seq (term-index-displays index))))
             (entries (if grew
                          (replace (make-array capacity
                                               :element-type '(unsigned-byte 32)
                                               :initial-element 0)
                                   (term-index-entries index))
                          (copy-seq (term-index-entries index))))
             (exits (if grew
                        (replace (make-array capacity
                                             :element-type '(unsigned-byte 32)
                                             :initial-element 0)
                                 (term-index-exits index))
                        (copy-seq (term-index-exits index))))
             (ancestors (if grew
                            (replace (make-array capacity :initial-element nil)
                                     (term-index-ancestors index))
                            (copy-seq (term-index-ancestors index)))))
        ;; carry every other system's range and phash forward
        (dotimes (other (min n-systems (length old-bases)))
          (setf (aref phashes other) (aref (term-index-phashes index) other)
                (aref bases other) (aref old-bases other)
                (aref limits other) (aref (term-index-limits index) other)))
        (when (< id n-systems)
          (setf (aref phashes id) nil
                (aref bases id) base
                (aref limits id) limit))
        ;; both the old and the new range are cleared
        (when old-base
          (%clear-range old-base old-limit systems codes displays
                        entries exits ancestors))
        (when base
          (%clear-range base limit systems codes displays entries
                        exits ancestors)
          (setf (aref phashes id)
                (%compile-system-slice
                 id base limit rows
                 (%dynamic-query
                  (format nil "SELECT child_code, parent_code ~
                               FROM ~a.term_edge WHERE system_id = $1"
                          *schema*)
                  (list id))
                 systems codes displays entries exits ancestors)))
        (flet ((slot-of (code)
                 (let ((phash (and (< id n-systems) (aref phashes id))))
                   (when phash
                     (let ((i (perfect-hash:lookup phash code)))
                       (when i
                         (let ((slot (+ i base)))
                           (when (equal code (aref codes slot))
                             slot))))))))
          (multiple-value-bind (per-slot rel-total members)
              (if base
                  (%system-rels id base limit #'slot-of)
                  (values (make-array 0) 0 '()))
            (multiple-value-bind (rel-offsets rel-types rel-targets
                                  rel-groups)
                (%splice-rels index capacity old-base old-limit base
                              per-slot rel-total)
              ;; carry over cached binding resolutions that do not depend on this
              ;; system; both the old and the new spelling of its uri are named
              (multiple-value-bind (kept dropped)
                  (%swap-term-index/carry
                   index
                   (%make-term-index
                    :uris uris :uri-names uri-names
                    :uri-versions uri-versions
                    :uri-statuses uri-statuses
                    :uri-ids uri-ids :uri-index uri-index
                    :phashes phashes :bases bases :limits limits
                    :systems systems :codes codes :displays displays
                    :entries entries :exits exits :ancestors ancestors
                    :rel-offsets rel-offsets :rel-types rel-types
                    :rel-targets rel-targets :rel-groups rel-groups
                    :refsets (%splice-refsets index old-base old-limit
                                              members)
                    :capacity capacity :live live)
                   (remove nil
                           (list (let ((old-uris (term-index-uris index)))
                                   (and (< id (length old-uris))
                                        (aref old-uris id)))
                                 (and (< id n-systems) (aref uris id)))))
                (when (plusp (+ kept dropped))
                  (format t "~&[terminology] cache carry: ~d kept, ~
                             ~d dropped~%" kept dropped)
                  (finish-output)))
              (incf *system-compiles*)
              t)))))))

(defun %compile-terminology-systems (ids)
  (sb-thread:with-recursive-lock (*term-compile-lock*)
    (let ((reason
            (cond ((null ids) "no system named by the write")
                  ((null (%current-term-index)) "no index loaded")
                  (t (handler-case
                         (loop for id in ids
                               for verdict = (%compile-system id)
                               unless (eq verdict t)
                                 return verdict)
                       (error (e)
                         (format nil "~a: ~a" (type-of e) e)))))))
      (cond (reason
             (format t "~&[terminology] full recompile: ~a~%" reason)
             (finish-output)
             (%compile-terminology))
            (t (term-index-live (%current-term-index)))))))

(defun %terminology-capabilities ()
  (let ((index (%current-term-index)))
    (list
     :status 200 :reason "OK"
     :headers *fhir-content-type*
     :body
     (with-output-to-string (s)
       (format s "{\"resourceType\":\"TerminologyCapabilities\",~
                  \"status\":\"active\",\"date\":\"~a\",~
                  \"kind\":\"instance\",\"codeSystem\":[" (%iso-now))
       (when index
         (let ((first-system t))
           (loop for uri being the hash-keys
                   of (term-index-uri-index index)
                     using (hash-value ids)
                 do (let ((default-id
                            (handler-case (%term-system-id index uri)
                              (fhir-error () nil))))
                      (unless first-system (write-char #\, s))
                      (setf first-system nil)
                      (format s "{\"uri\":\"~a\",\"version\":[~{~a~^,~}]}"
                              (%json-escape uri)
                              (loop for id in ids
                                    collect (format nil "{\"code\":\"~a\"~@[,\"isDefault\":~a~]}"
                                                    (%json-escape
                                                     (aref (term-index-uri-versions index) id))
                                                    (when (eql id default-id)
                                                      "true"))))))))
       (write-string "]}" s)))))

(defun %uri-candidates (index ids)
  (loop for id in ids
        collect (make-canonical-candidate
                 :version (let ((v (aref (term-index-uri-versions index) id)))
                            (if (zerop (length v)) nil v))
                 :status (aref (term-index-uri-statuses index) id)
                 :payload id)))

(defun %term-system-id (index system-uri &optional version)
  (multiple-value-bind (uri piped) (%parse-canonical system-uri)
    (let* ((version (or version piped))
           (tenant (unless version (%effective-tenant)))
           (pin (and tenant
                     (let ((pins (tenant-term-version-pins tenant)))
                       (and pins (gethash uri pins))))))
      (cond
        (pin (gethash (cons uri pin) (term-index-uri-ids index)))
        ((and version (not (%version-pattern-p version)))
         (gethash (cons uri version) (term-index-uri-ids index)))
        (t
         (let ((ids (gethash uri (term-index-uri-index index))))
           ;; a version pattern ("*", "1.0.x") narrows the loaded
           ;; versions first; versionless keeps them all
           (when version
             (setf ids (remove-if-not
                        (lambda (id)
                          (%version-matches-p
                           (aref (term-index-uri-versions index) id)
                           version))
                        ids)))
           (cond ((null ids) nil)
                 ((null (rest ids)) (first ids))
                 (t (handler-case
                        (canonical-candidate-payload
                         (%pick-latest uri (%uri-candidates index ids)))
                      (fhir-error (e)
                        (if (and tenant
                                 (eq :prefer-latest-loaded
                                     (tenant-term-version-preference
                                      tenant)))
                            (reduce #'max ids)
                            (error e))))))))))))

(defun %slot-of (index system-id code)
  (let ((phashes (term-index-phashes index)))
    (when (< system-id (length phashes))
      (let ((phash (aref phashes system-id)))
        (when phash
          (let ((i (perfect-hash:lookup phash code)))
            (when i
              (let ((slot (+ i (aref (term-index-bases index)
                                     system-id))))
                (when (equal code (aref (term-index-codes index) slot))
                  slot)))))))))

(defun %term-slot (index system-uri code &optional version)
  (let ((system-id (%term-system-id index system-uri version)))
    (when system-id
      (%slot-of index system-id code))))

(defun %sorted-member-p (x array)
  (declare (type (simple-array (unsigned-byte 32) (*)) array)
           (type fixnum x))
  (let ((lo 0) (hi (length array)))
    (loop while (< lo hi)
          do (let* ((mid (ash (+ lo hi) -1))
                    (v (aref array mid)))
               (cond ((= v x) (return t))
                     ((< v x) (setf lo (1+ mid)))
                     (t (setf hi mid)))))))

(defun %term-subsumes-p (index ancestor descendant)
  (or (= ancestor descendant)
      (let ((closure (aref (term-index-ancestors index) descendant)))
        (if closure
            (%sorted-member-p ancestor closure)
            (let ((entries (term-index-entries index)))
              (and (<= (aref entries ancestor)
                       (aref entries descendant))
                   (< (aref entries descendant)
                      (aref (term-index-exits index) ancestor))))))))

(defun %term-property-codes (system-id property value)
  (postmodern:with-connection *db-spec*
    (let ((codes (mapcar #'first
                         (%dynamic-query
                          (format nil "SELECT code FROM ~a.term_property ~
                                       WHERE system_id = $1 ~
                                         AND property = $2 ~
                                         AND lower(value) = lower($3)"
                                  *schema*)
                          (list system-id property value)))))
      (or codes
          (progn
            (unless (%dynamic-query
                     (format nil "SELECT 1 FROM ~a.term_property ~
                                  WHERE system_id = $1 AND property = $2 ~
                                  LIMIT 1" *schema*)
                     (list system-id property))
              (fhir-error 400 "unsupported ValueSet filter ~a =: the ~
                               system stores no such property"
                          property))
            '())))))

(defun %compose-filter-fault (root)
  (let ((compose (jaysimd:json-get root "compose"))
        (fault nil))
    (when compose
      (dolist (key '("include" "exclude"))
        (let ((includes (jaysimd:json-get compose key)))
          (when (and includes (eq :array (jaysimd:json-type includes)))
            (jaysimd:map-json-array
             (lambda (include)
               (let ((filters (jaysimd:json-get include "filter")))
                 (when (and filters (eq :array (jaysimd:json-type filters)))
                   (jaysimd:map-json-array
                    (lambda (filter)
                      (let ((property (%string-member filter "property"))
                            (op (%string-member filter "op")))
                        (unless (or fault (and property op))
                          (setf fault
                                (format nil "compose.~a filter names ~
                                             no ~a: op says how to ~
                                             compare, property says ~
                                             what is compared, and ~
                                             FHIR requires both"
                                        key (if op "property" "op"))))))
                    filters))))
             includes)))))
    fault))

(defun %filter-value-list (value)
  (remove ""
          (mapcar (lambda (member)
                    (string-trim '(#\Space #\Tab) member))
                  (%split-on #\, value))
          :test #'equal))

(defun %term-inactive-p (system-id code)
  (postmodern:with-connection *db-spec*
    (and (%dynamic-query
          (format nil "SELECT 1 FROM ~a.term_property ~
                       WHERE system_id = $1 AND code = $2 ~
                         AND property = 'inactive' LIMIT 1" *schema*)
          (list system-id code))
         t)))

(defun %term-properties (system-id code)
  (postmodern:with-connection *db-spec*
    ;; `inactive` is left out: $lookup answers it as its own parameter
    (%dynamic-query
     (format nil "SELECT property, value FROM ~a.term_property ~
                  WHERE system_id = $1 AND code = $2 ~
                    AND property <> 'inactive' ~
                  ORDER BY property, value" *schema*)
     (list system-id code))))

(defun %term-required (query-alist name)
  (or (cdr (assoc name query-alist :test #'equal))
      (fhir-error 400 "missing parameter ~a" name)))

(defun %require-index ()
  (or (%current-term-index)
      (fhir-error 404 "no terminology loaded")))

(defun %parameter-parts (s pairs)
  (write-char #\[ s)
  (loop for (name value) on pairs by #'cddr
        for i from 0
        do (when (plusp i) (write-char #\, s))
           (destructuring-bind (type . v) value
             (ecase type
               (:string (format s "{\"name\":\"~a\",\"valueString\":\"~a\"}"
                                name (%json-escape v)))
               (:code (format s "{\"name\":\"~a\",\"valueCode\":\"~a\"}"
                              name (%json-escape v)))
               (:boolean (format s "{\"name\":\"~a\",\"valueBoolean\":~a}"
                                 name (if v "true" "false")))
               ;; a resource-valued parameter, V already JSON text
               (:resource (format s "{\"name\":\"~a\",\"resource\":~a}"
                                  name v))
               ;; a parameter with sub-parts, V the same plist one level down
               (:part (format s "{\"name\":\"~a\",\"part\":" name)
                      (%parameter-parts s v)
                      (write-char #\} s)))))
  (write-char #\] s))

(defun %parameters-json (&rest pairs)
  (with-output-to-string (s)
    (write-string "{\"resourceType\":\"Parameters\",\"parameter\":" s)
    (%parameter-parts s pairs)
    (write-char #\} s)))

(defun %issues-outcome (severity text &optional expression tx-issue-type)
  (format nil "{\"resourceType\":\"OperationOutcome\",\"issue\":~
               [{\"severity\":\"~a\",\"code\":\"~a\",~
                 \"details\":{~
                   ~@[\"coding\":[{\"system\":\"http://hl7.org/fhir/tools/CodeSystem/tx-issue-type\",\"code\":\"~a\"}],~]~
                 \"text\":\"~a\"}~
                 ~@[,\"expression\":[\"~a\"]~]}]}"
          severity
          (cond ((equal tx-issue-type "not-found") "not-found")
                (tx-issue-type "code-invalid")
                (t "invalid"))
          tx-issue-type (%json-escape text) expression))

(defparameter +ucum-uri+ "http://unitsofmeasure.org")

(defun %ucum-uri-p (system)
  (equal +ucum-uri+ (%parse-canonical system)))

(defun %term-lookup (params)
  (let* ((index (%current-term-index))
         (system (%term-required params "system"))
         (version (cdr (assoc "version" params :test #'equal)))
         (code (%term-required params "code"))
         (slot (and index (%term-slot index system code version))))
    (when (and (null slot) (%ucum-uri-p system))
      ;; the canonical form is the only display a unit term has
      (multiple-value-bind (valid message) (ucum:validate-unit code)
        (unless valid
          (fhir-error 404 "~a is not a valid UCUM unit: ~a" code message))
        (return-from %term-lookup
          (list :status 200 :reason "OK"
                :headers *fhir-content-type*
                :body (%parameters-json
                       "name" '(:string . "UCUM")
                       "display" (cons :string
                                       (ucum:canonical-form code)))))))
    ;; past the UCUM branch, an answer needs loaded content
    (unless index (%require-index))
    (unless slot
      (fhir-error 404 "code ~a not found in system ~a" code system))
    (let ((system-id (aref (term-index-systems index) slot)))
      (list :status 200 :reason "OK"
            :headers *fhir-content-type*
            :body (apply #'%parameters-json
                         "name" (cons :string
                                      (let ((name (aref (term-index-uri-names
                                                         index)
                                                        system-id)))
                                        (if (plusp (length name))
                                            name system)))
                         "display" (cons :string
                                         (aref (term-index-displays index)
                                               slot))
                         (append
                          (when (%term-inactive-p system-id code)
                            (list "inactive" '(:boolean . t)))
                          (loop for (property value)
                                  in (%term-properties system-id code)
                                append
                                (list "property"
                                      (cons :part
                                            (list "code"
                                                  (cons :code property)
                                                  "value"
                                                  (cons :string
                                                        value)))))))))))

(defun %term-subsumes (params)
  (let* ((index (%require-index))
         (system (%term-required params "system"))
         (version (cdr (assoc "version" params :test #'equal)))
         (code-a (%term-required params "codeA"))
         (code-b (%term-required params "codeB"))
         (system-id (or (%term-system-id index system version)
                        (fhir-error 404 "system ~a not loaded"
                                    system)))
         (slot-a (or (%slot-of index system-id code-a)
                     (fhir-error 404 "code ~a not found in system ~a"
                                 code-a system)))
         (slot-b (or (%slot-of index system-id code-b)
                     (fhir-error 404 "code ~a not found in system ~a"
                                 code-b system))))
    (list :status 200 :reason "OK"
          :headers *fhir-content-type*
          :body (%parameters-json
                 "outcome"
                 (cons :code
                       (cond ((= slot-a slot-b) "equivalent")
                             ((%term-subsumes-p index slot-a slot-b)
                              "subsumes")
                             ((%term-subsumes-p index slot-b slot-a)
                              "subsumed-by")
                             (t "not-subsumed")))))))

(defun %expansion-systems (ev literals unresolved)
  (let ((uris '()))
    (flet ((note (uri)
             ;; an include without a system names no uri at all
             (when uri (pushnew uri uris :test #'equal))))
      (loop for (uri . nil) in (expand-versions-used ev) do (note uri))
      (loop for literal across literals do (note (first literal)))
      (loop for entry across unresolved do (note (cdr entry))))
    uris))

(defun %unresolved-blame (index unresolved system)
  (loop for entry across unresolved
        when (or (eq :valueset (car entry))
                 (null system)
                 (null (gethash system (term-index-uri-index index))))
          return entry))

(defun %vs-verdict (index bits literals unresolved system code
                    &key pin candidate-systems)
  (multiple-value-bind (system pin)
      (if system
          (multiple-value-bind (uri piped) (%parse-canonical system)
            (values uri (or piped pin)))
          (values nil pin))
    (let* ((slot
             (cond ((null system) nil)
                   (pin (%term-slot index system code pin))
                   (t (loop for id in (gethash
                                       system
                                       (term-index-uri-index index))
                            for s = (%slot-of index id code)
                            when (and s (plusp (sbit bits s)))
                              return s
                            finally (return (%term-slot index system
                                                        code))))))
           (member-p
             (cond
               (system (or (and slot (plusp (sbit bits slot)))
                           (and (find (list system code) literals
                                      :test #'equal)
                                t)))
               ;; a candidate whose versionless resolution is ambiguous is skipped
               (t (loop for candidate in candidate-systems
                        for s = (ignore-errors
                                 (%term-slot index candidate code))
                        when (and s (plusp (sbit bits s)))
                          do (setf slot s) (return t)
                        finally (return
                                  (and (find code literals :key #'second
                                                           :test #'equal)
                                       t)))))))
      (if member-p
          (values :in slot nil)
          (let ((blame (%unresolved-blame index unresolved system)))
            (if blame
                (values :undecidable slot blame)
                (values :out slot nil)))))))

(defun %undecidable-message (blame url code)
  (ecase (car blame)
    (:system (format nil "~a is not loaded: the expansion of ~a is ~
                          unclosed over it and membership of ~a was ~
                          not decided"
                     (cdr blame) url code))
    (:valueset (format nil "~a imports ~a, which is not available ~
                            here: the expansion is unclosed over it ~
                            and membership of ~a was not decided"
                       url (cdr blame) code))))

(defun %term-validate-code (rtype params &optional inline)
  (let* ((index (%current-term-index))
         (url (if inline
                  (or (cdr (assoc "url" params :test #'equal))
                      (%string-member inline "url"))
                  (%term-required params "url")))
         (version (cdr (assoc "version" params :test #'equal)))
         (code (%term-required params "code"))
         ;; activeOnly=true turns the inactive warning into a rejection
         (active-only (equal "true" (cdr (assoc "activeOnly" params
                                                :test #'equal)))))
    (multiple-value-bind (result display message undecided inactive
                          unknown-system)
        (if (equal rtype "CodeSystem")
            (let ((slot (and index (%term-slot index url code version))))
              (cond (slot
                     ;; a retired code is valid and reported as inactive
                     (values t (aref (term-index-displays index) slot)
                             nil nil
                             (when (%term-inactive-p
                                    (aref (term-index-systems index) slot)
                                    code)
                               (format nil "~a is inactive in ~a"
                                       code url))))
                    ;; miss path: UCUM is decided by the engine, not by loaded content
                    ((%ucum-uri-p url)
                     (multiple-value-bind (valid message)
                         (ucum:validate-unit code)
                       (values valid
                               (and valid (ucum:canonical-form code))
                               message)))
                    ;; not UCUM: a system with no loaded content is unknown, not a
                    ;; system the code is missing from
                    (t (%require-index)
                       (values nil nil nil nil nil
                               (null (%term-system-id index url
                                                      version))))))
            ;; ValueSet: membership in the computed expansion. A versionless
            ;; coding matches any loaded version; unclosed is undecidable.
            (let* ((index (%require-index))
                   ;; the system is optional; the expansion then decides which system
                   ;; the code belongs to
                   (system (cdr (assoc "system" params :test #'equal)))
                   (sys-version (cdr (assoc "systemVersion" params
                                            :test #'equal)))
                   ;; the value-set pin also decides which release of an imported
                   ;; value set membership is asked of
                   (ev (%valueset-versions-from-params params)))
              (multiple-value-bind (bits literals unresolved)
                  (if inline
                      (%compose-bitset index inline
                                       (or url "the supplied ValueSet")
                                       ev)
                      (%valueset-bitset index url :version version :ev ev))
                (multiple-value-bind (verdict slot blame)
                    (%vs-verdict index bits literals unresolved system code
                                 :pin sys-version
                                 :candidate-systems
                                 (%expansion-systems ev literals
                                                     unresolved))
                  (let ((undecided
                          (when (eq verdict :undecidable)
                            (%undecidable-message blame url code))))
                    (values (or (eq verdict :in) (and undecided t))
                            (and slot
                                 (aref (term-index-displays index) slot))
                            nil
                            undecided
                            ;; the flag is looked up only where a member was found and the
                            ;; caller asked for active codes
                            (when (and active-only (eq verdict :in) slot
                                       (%term-inactive-p
                                        (aref (term-index-systems index)
                                              slot)
                                        code))
                              (format nil "~a is inactive in ~a"
                                      code url))))))))
      ;; a rejection always names its reason
      (let ((supplied (cdr (assoc "display" params :test #'equal))))
        (list
         :status 200 :reason "OK"
         :headers *fhir-content-type*
         :body
         (cond
           (undecided
            (%parameters-json
             "result" '(:boolean . t)
             "message" (cons :string undecided)
             "issues" (cons :resource
                            (%issues-outcome "warning" undecided))))
           ((and inactive active-only)
            (%parameters-json
             "result" '(:boolean . nil)
             "inactive" '(:boolean . t)
             "message" (cons :string inactive)
             "issues" (cons :resource
                            (%issues-outcome "error" inactive))))
           (inactive
            (%parameters-json
             "result" '(:boolean . t)
             "display" (cons :string (or display ""))
             "inactive" '(:boolean . t)
             "message" (cons :string inactive)
             "issues" (cons :resource
                            (%issues-outcome "warning" inactive))))
           ((and result supplied display
                 (not (equal supplied display)))
            ;; wrong display, right code: a warning, not a rejection
            (%parameters-json
             "result" '(:boolean . t)
             "display" (cons :string display)
             "message" (cons :string
                             (format nil "the display for ~a is ~s, ~
                                          not ~s"
                                     code display supplied))
             "issues" (cons :resource
                            (%issues-outcome
                             "warning"
                             (format nil "the display for ~a is ~s, ~
                                          not ~s"
                                     code display supplied)
                             "Coding.display"))))
           (result
            (%parameters-json "result" '(:boolean . t)
                              "display" (cons :string (or display ""))))
           ;; x-caused-by-unknown-system makes the HL7 validator report a
           ;; warning; a plain false would be an unknown code, an error
           (unknown-system
            (let ((text (format nil "A definition for CodeSystem '~a'~
                                     ~@[ version '~a'~] could not be ~
                                     found, so the code cannot be ~
                                     validated"
                                url version)))
              (%parameters-json
               "result" '(:boolean . nil)
               "message" (cons :string text)
               "x-caused-by-unknown-system"
               (cons :string (if version
                                 (format nil "~a|~a" url version)
                                 url))
               "issues" (cons :resource
                              (%issues-outcome "error" text "system"
                                               "not-found")))))
           (t
            (let ((text
                    (or message
                        (if (equal rtype "CodeSystem")
                            (format nil "unknown code ~a in ~
                                         code system ~a"
                                    code url)
                            (let ((system
                                    (cdr (assoc "system" params
                                                :test #'equal))))
                              (if system
                                  (format nil "code ~a from ~
                                               system ~a is ~
                                               not in value ~
                                               set ~a"
                                          code system url)
                                  (format nil "code ~a is not ~
                                               in value set ~a"
                                          code url)))))))
              ;; a ValueSet rejection is coded not-in-vs, so the asking validator
              ;; decides severity; a CodeSystem rejection stays uncoded
              (if (equal rtype "CodeSystem")
                  (%parameters-json
                   "result" '(:boolean . nil)
                   "message" (cons :string text))
                  (%parameters-json
                   "result" '(:boolean . nil)
                   "message" (cons :string text)
                   "issues" (cons :resource
                                  (%issues-outcome "error" text nil
                                                   "not-in-vs"))))))))))))

(defun %coding-params (rtype coding params)
  (let ((system (cdr (assoc "system" coding :test #'equal)))
        (version (cdr (assoc "version" coding :test #'equal))))
    (append (remove "version" coding :key #'car :test #'equal)
            (when version
              (list (cons (if (equal rtype "CodeSystem")
                              "version"
                              "systemVersion")
                          version)))
            (when (and system (equal rtype "CodeSystem"))
              (list (cons "url" system)))
            params)))

(defun %term-validate-codings (rtype params inline parts)
  (let ((codings (loop for (name . coding) in parts
                       when (member name '("coding" "codeableConcept")
                                    :test #'equal)
                         collect coding)))
    (if (null codings)
        (%term-validate-code rtype params inline)
        (loop with first = nil
              for coding in codings
              for answer = (%term-validate-code
                            rtype (%coding-params rtype coding params) inline)
              when (search "\"parameter\":[{\"name\":\"result\",\"valueBoolean\":true}"
                           (getf answer :body))
                return answer
              do (unless first (setf first answer))
              finally (return first)))))

(defun %valueset-compose (url &key version)
  (multiple-value-bind (url piped) (%parse-canonical url)
    (let ((json (postmodern:with-connection *db-spec*
                  (%resolve-canonical "ValueSet" url
                                      :version (or version piped)))))
      (jaysimd:document-root (jaysimd:parse-document json)))))

(defstruct expand-versions
  (force (make-hash-table :test #'equal))
  (system (make-hash-table :test #'equal))
  (check (make-hash-table :test #'equal))
  (valueset (make-hash-table :test #'equal))
  (used '())
  ;; (uri . pinned version) for every include whose pin was not loaded
  ;; and was answered from another version
  (substituted '()))

(defun %expand-versions-from-params (params)
  (let ((ev (make-expand-versions)))
    (loop for (key . value) in params
          do (multiple-value-bind (uri version) (%parse-canonical value)
               (cond ((equal key "force-system-version")
                      (setf (gethash uri (expand-versions-force ev))
                            version))
                     ((equal key "system-version")
                      (setf (gethash uri (expand-versions-system ev))
                            version))
                     ((equal key "check-system-version")
                      (setf (gethash uri (expand-versions-check ev))
                            version))
                     ((equal key "default-valueset-version")
                      (setf (gethash uri (expand-versions-valueset ev))
                            version)))))
    ev))

(defun %valueset-versions-from-params (params)
  (let ((ev (make-expand-versions)))
    (loop for (key . value) in params
          when (equal key "default-valueset-version")
            do (multiple-value-bind (uri version) (%parse-canonical value)
                 (setf (gethash uri (expand-versions-valueset ev))
                       version)))
    ev))

(defun %valueset-version-pin (url ev)
  (multiple-value-bind (base piped) (%parse-canonical url)
    (unless piped
      (and ev (gethash base (expand-versions-valueset ev))))))

(defvar *compose-url* nil)

(defvar *logged-version-substitutions*
  (make-hash-table :test #'equal :synchronized t))

(defun %log-version-substitution (uri pinned actual)
  (let ((key (list *compose-url* uri pinned)))
    (unless (gethash key *logged-version-substitutions*)
      (setf (gethash key *logged-version-substitutions*) t)
      (format t "~&[terminology] ~a pins ~a|~a, which is not loaded; ~
                 the expansion uses version ~a~%"
              (or *compose-url* "an inline ValueSet") uri pinned
              (if (zerop (length actual)) "<none>" actual)))))

(defun %resolved-system-id (index uri explicit ev)
  (let* ((version (or (and ev (gethash uri (expand-versions-force ev)))
                      explicit
                      (and ev (gethash uri (expand-versions-system ev)))))
         (system-id (%term-system-id index uri version))
         ;; the pin names a version nothing loaded but the system is loaded:
         ;; answer from the version a versionless reference gets
         (substituted (when (and version (null system-id))
                        (setf system-id
                              (ignore-errors
                               (%term-system-id index uri nil)))
                        (and system-id version))))
    (when (and system-id ev)
      (let ((actual (aref (term-index-uri-versions index) system-id))
            (checked (gethash uri (expand-versions-check ev))))
        (when (and checked
                   (not (%version-matches-p actual checked)))
          (fhir-error 400 "check-system-version ~a|~a failed: ~
                           the expansion uses version ~a"
                      uri checked
                      (if (zerop (length actual)) "<none>" actual)))
        (pushnew (cons uri actual) (expand-versions-used ev)
                 :test #'equal)
        (when substituted
          (pushnew (cons uri substituted)
                   (expand-versions-substituted ev) :test #'equal)
          (%log-version-substitution uri substituted actual))))
    system-id))

(defun %include-system-id (index include ev)
  (let ((uri (%string-member include "system")))
    (unless uri
      (return-from %include-system-id (values nil nil)))
    (multiple-value-bind (uri piped) (%parse-canonical uri)
      (let ((explicit (or piped (%string-member include "version"))))
        (values (%resolved-system-id index uri explicit ev) uri)))))

(defparameter +valueset-import-depth+ 8)

(defun %include-imports (include)
  (let ((imports (jaysimd:json-get include "valueSet")))
    (case (and imports (jaysimd:json-type imports))
      (:array (let ((urls '()))
                (jaysimd:map-json-array
                 (lambda (url)
                   (when (eq :string (jaysimd:json-type url))
                     (push (jaysimd:json-value url) urls)))
                 imports)
                (nreverse urls)))
      (:string (list (jaysimd:json-value imports)))
      (t nil))))

(defun %imported-bitset (index url unloaded ev depth)
  (if (>= depth +valueset-import-depth+)
      (progn (vector-push-extend (cons :valueset url) unloaded)
             (values nil nil nil))
      (handler-case
          (multiple-value-bind (bits lits sub-unloaded)
              (%valueset-bitset index url :ev ev :depth (1+ depth))
            ;; what the import could not close over, the importer cannot either
            (loop for entry across sub-unloaded
                  do (vector-push-extend entry unloaded))
            (values bits (coerce lits 'list) t))
        (fhir-error ()
          (let ((pin (%valueset-version-pin url ev)))
            (vector-push-extend
             (if pin
                 (cons :valueset-missing
                       (format nil "~a|~a" (%parse-canonical url) pin))
                 (cons :valueset url))
             unloaded))
          (values nil nil nil)))))

(defun %apply-import-include (index include imports bits set literals
                              unloaded ev depth)
  (let* ((capacity (term-index-capacity index))
         (own (make-array capacity :element-type 'bit :initial-element 0))
         ;; :ALL until the first arm constrains them; the literals of an
         ;; import intersect like the bits do
         (own-literals :all))
    (if (%string-member include "system")
        (let ((v (make-array 0 :adjustable t :fill-pointer t)))
          (%apply-plain-include index include own 1 v unloaded ev)
          (setf own-literals (coerce v 'list)))
        (fill own 1))
    (dolist (url imports)
      (multiple-value-bind (import-bits import-literals resolved)
          (%imported-bitset index url unloaded ev depth)
        (cond (resolved
               (bit-and own import-bits own)
               (setf own-literals
                     (if (eq own-literals :all)
                         import-literals
                         (intersection own-literals import-literals
                                       :test #'equal))))
              (t
               ;; the import contributes nothing; UNLOADED carries the reason
               (fill own 0)
               (setf own-literals '())))))
    (if (plusp set)
        (bit-ior bits own bits)
        (bit-andc2 bits own bits))
    (when (plusp set)
      (dolist (literal (if (eq own-literals :all) '() own-literals))
        (vector-push-extend literal literals)))))

(defun %apply-include (index include bits set literals unloaded
                       &optional ev (depth 0))
  (let ((imports (%include-imports include)))
    (if imports
        (%apply-import-include index include imports bits set literals
                               unloaded ev depth)
        (%apply-plain-include index include bits set literals unloaded
                              ev))))

(defun %apply-plain-include (index include bits set literals unloaded
                             &optional ev)
  (multiple-value-bind (system-id system)
      (%include-system-id index include ev)
    (let* ((concepts (jaysimd:json-get include "concept"))
           (filters (jaysimd:json-get include "filter")))
      (unless system-id
        (cond
          ;; an include naming no system selects nothing and blames nothing
          ((null system))
          ((and concepts (eq :array (jaysimd:json-type concepts)))
           (when (plusp set)
             (jaysimd:map-json-array
              (lambda (concept)
                (let ((code (%string-member concept "code")))
                  (when code
                    (vector-push-extend (list system code) literals))))
              concepts)))
          ;; a UCUM include that is not an enumeration is refused by name
          ((%ucum-uri-p system)
           (fhir-error 400 "~a cannot be enumerated: UCUM is a ~
                            grammar, only enumerated codes compose ~
                            over it" system))
          (t (vector-push-extend (cons :system system) unloaded)))
        (return-from %apply-plain-include))
      (cond
        ((and concepts (eq :array (jaysimd:json-type concepts)))
         (jaysimd:map-json-array
          (lambda (concept)
            (let* ((code (%string-member concept "code"))
                   ;; by resolved system-id: a uri could re-resolve to another version
                   (slot (and code (%slot-of index system-id code))))
              (when slot (setf (sbit bits slot) set))))
          concepts))
        ((and filters (eq :array (jaysimd:json-type filters)))
         (jaysimd:map-json-array
          (lambda (filter)
            (let ((property (%string-member filter "property"))
                  (op (%string-member filter "op"))
                  (value (%string-member filter "value")))
              (cond
                ((and (equal property "concept")
                      (member op '("is-a" "descendent-of")
                              :test #'equal))
                 (let ((ancestor (%slot-of index system-id value)))
                   (when ancestor
                     (dotimes (slot (term-index-capacity index))
                       (when (and (= system-id
                                     (aref (term-index-systems index) slot))
                                  (%term-subsumes-p index ancestor slot)
                                  (or (equal op "is-a")
                                      (/= slot ancestor)))
                         (setf (sbit bits slot) set))))))
                ;; ECL constraint filter
                ((and (equal property "constraint") (equal op "="))
                 (let ((ecl-bits (%eval-ecl index system-id
                                            (%parse-ecl value))))
                   (dotimes (slot (term-index-capacity index))
                     (when (plusp (sbit ecl-bits slot))
                       (setf (sbit bits slot) set)))))
                ;; `concept = code` and `concept in a,b,c` enumerate the concepts
                ((and (equal property "concept")
                      (member op '("=" "in") :test #'equal)
                      value)
                 (dolist (code (if (equal op "=")
                                   (list value)
                                   (%filter-value-list value)))
                   (let ((slot (%slot-of index system-id code)))
                     (when slot (setf (sbit bits slot) set)))))
                ;; a concept property the loader stored (LOINC SCALE_TYP, CLASS,
                ;; CLASSTYPE), equal to one value or any of a comma-separated list
                ((and (member op '("=" "in") :test #'equal)
                      property value)
                 (dolist (wanted (if (equal op "=")
                                     (list value)
                                     (%filter-value-list value)))
                   (dolist (code (%term-property-codes system-id property
                                                       wanted))
                     (let ((slot (%slot-of index system-id code)))
                       (when slot (setf (sbit bits slot) set))))))
                ;; a filter with no property names no comparison
                ((null property)
                 (fhir-error 400 "ValueSet filter ~s needs a property: ~
                                  \"concept\" enumerates the codes ~
                                  themselves, any other property ~
                                  filters on that property's value"
                             op))
                (t (fhir-error 400 "unsupported ValueSet filter ~a ~a"
                               property op)))))
          filters))
        (t                              ; whole system
         (dotimes (slot (term-index-capacity index))
           (when (= system-id (aref (term-index-systems index) slot))
             (setf (sbit bits slot) set))))))))

(defun %concept-order-key (concept)
  (let ((extensions (jaysimd:json-get concept "extension"))
        (order nil))
    (when (and extensions (eq :array (jaysimd:json-type extensions)))
      (jaysimd:map-json-array
       (lambda (extension)
         (when (and (null order)
                    (equal "http://hl7.org/fhir/StructureDefinition/valueset-conceptOrder"
                           (%string-member extension "url")))
           (let ((value (jaysimd:json-get extension "valueInteger")))
             (when (and value (eq :integer (jaysimd:json-type value)))
               (setf order (jaysimd:json-value value))))))
       extensions))
    order))

(defun %compose-order (index root ev)
  (let* ((compose (jaysimd:json-get root "compose"))
         (includes (and compose (jaysimd:json-get compose "include")))
         (entries '()))
    (unless (and includes (eq :array (jaysimd:json-type includes)))
      (return-from %compose-order nil))
    (jaysimd:map-json-array
     (lambda (include)
       (let ((concepts (jaysimd:json-get include "concept")))
         (unless (and concepts
                      (eq :array (jaysimd:json-type concepts))
                      (null (jaysimd:json-get include "valueSet")))
           (return-from %compose-order nil))
         (let ((system-id (%include-system-id index include ev)))
           (when system-id
             (jaysimd:map-json-array
              (lambda (concept)
                (let* ((code (%string-member concept "code"))
                       (slot (and code (%slot-of index system-id code))))
                  (when slot
                    (push (cons slot (%concept-order-key concept))
                          entries))))
              concepts)))))
     includes)
    (mapcar #'car
            (stable-sort (nreverse entries) #'<
                         :key (lambda (entry)
                                (or (cdr entry) most-positive-fixnum))))))

(defun %compose-bitset (index root url &optional ev (depth 0))
  (let ((bits (make-array (term-index-capacity index)
                          :element-type 'bit :initial-element 0))
        (literals (make-array 0 :adjustable t :fill-pointer t))
        (unloaded (make-array 0 :adjustable t :fill-pointer t))
        ;; an import resolves its own includes, so its pins are logged
        ;; against that value set
        (*compose-url* url))
    (let ((compose (jaysimd:json-get root "compose")))
      (unless (and compose (eq :object (jaysimd:json-type compose)))
        (fhir-error 400 "ValueSet ~a has no compose" url))
      (let ((includes (jaysimd:json-get compose "include")))
        (when (and includes (eq :array (jaysimd:json-type includes)))
          (jaysimd:map-json-array
           (lambda (include)
             (%apply-include index include bits 1 literals unloaded ev
                             depth))
           includes)))
      (let ((excludes (jaysimd:json-get compose "exclude")))
        (when (and excludes (eq :array (jaysimd:json-type excludes)))
          (jaysimd:map-json-array
           (lambda (exclude)
             (%apply-include index exclude bits 0 literals unloaded ev
                             depth))
           excludes))))
    (values bits literals unloaded nil (%compose-order index root ev))))

(defun %valueset-bitset (index url &key version ev (depth 0))
  (if (%parse-implicit-valueset url)
      (%implicit-valueset-bitset index url :version version :ev ev)
      (%compose-bitset index
                       (%valueset-compose
                        url :version (or version
                                         (%valueset-version-pin url ev)))
                       url ev depth)))

(defun %expand-integer (params name default)
  (let ((value (cdr (assoc name params :test #'equal))))
    (if value
        (max 0 (or (parse-integer value :junk-allowed t)
                   (fhir-error 400 "invalid ~a ~a" name value)))
        default)))

(defun %operation-params (method query body)
  (if (equal method "POST")
      (%operation-body-params body)
      (%parse-query-string query)))

(defun %operation-body-params (body)
  (let ((root (jaysimd:document-root (%request-document body)))
        (params '())
        (parts '())
        (inline nil))
    (unless (equal "Parameters" (%resource-type root))
      (fhir-error 400 "expected a Parameters resource"))
    (let ((parameter (jaysimd:json-get root "parameter")))
      (when (and parameter (eq :array (jaysimd:json-type parameter)))
        (jaysimd:map-json-array
         (lambda (param)
           (let ((name (%string-member param "name")))
             (cond ((null name))
                   ((equal name "valueSet")
                    (setf inline (jaysimd:json-get param "resource")))
                   ((equal name "coding")
                    (let ((coding (jaysimd:json-get param "valueCoding")))
                      (when coding
                        (push (cons name (%coding-parts coding)) parts))))
                   ((equal name "codeableConcept")
                    (let* ((concept (jaysimd:json-get
                                     param "valueCodeableConcept"))
                           (codings (and concept
                                         (jaysimd:json-get concept "coding"))))
                      (when (and codings
                                 (eq :array (jaysimd:json-type codings)))
                        (jaysimd:map-json-array
                         (lambda (coding)
                           (push (cons name (%coding-parts coding)) parts))
                         codings))))
                   ((jaysimd:json-get param "part")
                    (push (cons name (%param-parts param)) parts))
                   (t (let ((value (%param-value-string param)))
                        (when value
                          (push (cons name value) params)))))))
         parameter)))
    (values (nreverse params) inline (nreverse parts))))

(defun %param-parts (param)
  (let ((parts '())
        (array (jaysimd:json-get param "part")))
    (when (eq :array (jaysimd:json-type array))
      (jaysimd:map-json-array
       (lambda (part)
         (let ((name (%string-member part "name"))
               (value (%param-value-string part)))
           (when (and name value)
             (push (cons name value) parts))))
       array))
    (nreverse parts)))

(defun %coding-parts (coding)
  (loop for key in '("system" "version" "code" "display")
        for value = (%string-member coding key)
        when value collect (cons key value)))

(defun %param-value-string (param)
  (let ((result nil))
    (jaysimd:map-json-object
     (lambda (key value)
       (when (and (null result) (> (length key) 5)
                  (string= "value" key :end2 5))
         (setf result
               (case (jaysimd:json-type value)
                 (:string (jaysimd:json-value value))
                 ((:integer :double)
                  (princ-to-string (jaysimd:json-value value)))
                 (:boolean (if (jaysimd:json-value value)
                               "true" "false"))
                 (t nil)))))
     param)
    result))

(defun %term-expand (params &optional inline)
  (let* ((index (%require-index))
         (url (if inline
                  (%string-member inline "url")
                  (%term-required params "url")))
         (vs-version (cdr (assoc "valueSetVersion" params
                                 :test #'equal)))
         (ev (%expand-versions-from-params params))
         (limit (%expand-integer params "count" 1000))
         (offset (%expand-integer params "offset" 0))
         (language (cdr (assoc "displayLanguage" params
                               :test #'equal)))
         (designations (equal "true"
                              (cdr (assoc "includeDesignations" params
                                          :test #'equal)))))
    (multiple-value-bind (bits literals unloaded cache-key order)
        (if inline
            (%compose-bitset index inline
                             (or url "the supplied ValueSet") ev)
            (%valueset-bitset index url :version vs-version :ev ev))
      ;; a version-pinned import that is not stored here is an error
      (loop for (kind . missing) across unloaded
            when (eq kind :valueset-missing)
              do (fhir-error 404 "A definition for the value set ~a ~
                                  could not be found" missing))
      (list
       :status 200 :reason "OK"
       :headers *fhir-content-type*
       :body
       ;; implicit ValueSets: the rendered body is cached on the index
       ;; under the bitset's key plus the window
       (if cache-key
           (%vs-fetch index (list* :rendered limit offset language
                                   designations cache-key)
                      (lambda ()
                        (%render-expansion index url bits literals
                                           unloaded ev limit offset
                                           language designations order)))
           (%render-expansion index url bits literals unloaded ev
                              limit offset language designations
                              order))))))

(defun %page-designations (index slots)
  (let ((rows (make-hash-table :test #'equal)))
    (when slots
      ;; a connection of its own: the operation handler holds none
      (postmodern:with-connection *db-spec*
        (%dynamic-query-rows
         (format nil "SELECT system_id, code, lang, value ~
                      FROM ~a.term_designation ~
                      WHERE system_id = ANY($1::int[]) ~
                        AND code = ANY($2::text[]) ~
                      ORDER BY lang, value" *schema*)
         (list (map 'vector
                    (lambda (slot) (aref (term-index-systems index) slot))
                    slots)
               (map 'vector
                    (lambda (slot) (aref (term-index-codes index) slot))
                    slots))
         (lambda (system-id code lang value)
           (push (cons lang value)
                 (gethash (cons system-id code) rows)))))
      (maphash (lambda (key value)
                 (setf (gethash key rows) (nreverse value)))
               rows))
    rows))

(defun %primary-subtag (tag)
  (subseq tag 0 (or (position #\- tag) (length tag))))

(defun %designation-value (rows tag)
  (or (cdr (assoc tag rows :test #'string-equal))
      (let ((primary (%primary-subtag tag)))
        (loop for (lang . value) in rows
              when (string-equal primary (%primary-subtag lang))
                return value))))

(defun %ordered-slots (bits order)
  (let ((remaining (copy-seq bits))
        (slots '()))
    (dolist (slot order)
      (when (plusp (sbit remaining slot))
        (setf (sbit remaining slot) 0)
        (push slot slots)))
    (loop with slot = (position 1 remaining)
          while slot
          do (push slot slots)
             (setf slot (position 1 remaining :start (1+ slot))))
    (nreverse slots)))

(defun %render-expansion (index url bits literals unloaded ev limit
                          &optional (offset 0) language designations
                                    order)
  (let* ((total (+ (count 1 bits) (length literals)))
         (page '())
         (seen 0)
         (emitted 0))
    (if order
        (loop for slot in (%ordered-slots bits order)
              while (< emitted limit)
              do (when (>= seen offset)
                   (push slot page)
                   (incf emitted))
                 (incf seen))
        (loop with slot = (position 1 bits)
              while (and slot (< emitted limit))
              do (when (>= seen offset)
                   (push slot page)
                   (incf emitted))
                 (incf seen)
                 (setf slot (position 1 bits :start (1+ slot)))))
    (setf page (nreverse page))
    (let ((known (and (or language designations)
                      (%page-designations index page)))
          (written 0))
      (with-output-to-string (s)
        ;; an inline (POST-supplied) ValueSet need not carry a url
        (format s "{\"resourceType\":\"ValueSet\",~@[\"url\":\"~a\",~]~
                   \"expansion\":{\"identifier\":\"urn:uuid:~a\",~
                   \"timestamp\":\"~a\",\"total\":~d,~@[\"offset\":~d,~]"
                (and url (%json-escape url)) (%v4-uuid) (%iso-now)
                total (and (plusp offset) offset))
        (when (plusp (length unloaded))
          ;; partial expansion: includes over systems with no loaded
          ;; concepts were skipped; mark it unclosed and name the systems
          (format s "\"extension\":[{\"url\":\"http://hl7.org/fhir/StructureDefinition/valueset-unclosed\",\"valueBoolean\":true}],"))
        (let ((entries
                (append
                 ;; what the expansion could not close over, by kind: an unloaded
                 ;; code system or an imported value set this server does not hold
                 (loop for (kind . uri) in (remove-duplicates
                                            (coerce unloaded 'list)
                                            :test #'equal)
                       collect (format nil "{\"name\":\"~a\",\"valueUri\":\"~a\"}"
                                       (ecase kind
                                         (:system "excluded-system")
                                         (:valueset "excluded-valueset"))
                                       (%json-escape uri)))
                 ;; report the system versions the expansion drew from
                 (loop for (uri . version) in (expand-versions-used ev)
                       collect (format nil "{\"name\":\"used-codesystem\",\"valueUri\":\"~a\"}"
                                       (%json-escape
                                        (if (plusp (length version))
                                            (format nil "~a|~a" uri version)
                                            uri))))
                 ;; and, beside them, the pins that could not be used
                 (loop for (uri . pinned)
                         in (expand-versions-substituted ev)
                       collect (format nil "{\"name\":\"warning-version-pin-substituted\",\"valueUri\":\"~a\"}"
                                       (%json-escape
                                        (format nil "~a|~a" uri pinned)))))))
          (when entries
            (format s "\"parameter\":[~{~a~^,~}]," entries)))
        (write-string "\"contains\":[" s)
        (dolist (slot page)
          (when (plusp written) (write-char #\, s))
          (let* ((system-id (aref (term-index-systems index) slot))
                 (code (aref (term-index-codes index) slot))
                 (rows (and known (gethash (cons system-id code) known)))
                 (display (or (and language rows
                                   (%designation-value rows language))
                              (aref (term-index-displays index) slot))))
            (format s "{\"system\":\"~a\",\"code\":\"~a\"~@[,\"display\":\"~a\"~]"
                    (%json-escape (aref (term-index-uris index) system-id))
                    (%json-escape code)
                    (when (plusp (length display))
                      (%json-escape display)))
            (when (and designations rows)
              (format s ",\"designation\":[~{~a~^,~}]"
                      (loop for (lang . value) in rows
                            collect (format nil "{\"language\":\"~a\",\"value\":\"~a\"}"
                                            (%json-escape lang)
                                            (%json-escape value)))))
            (write-char #\} s))
          (incf written))
        ;; the literals continue the same page: SEEN counted the bits
        (loop for (system code) across literals
              while (< written limit)
              do (when (>= seen offset)
                   (when (plusp written) (write-char #\, s))
                   (format s "{\"system\":\"~a\",\"code\":\"~a\"}"
                           (%json-escape system) (%json-escape code))
                   (incf written))
                 (incf seen))
        (write-string "]}}" s)))))

(defun %owned-system-p (url)
  (let ((tenant (%effective-tenant)))
    (and tenant
         (member url (tenant-owned-systems tenant) :test #'equal)
         t)))

(defun %find-concept (root code)
  (let ((found nil))
    (labels ((walk (array)
               (when (and array (eq :array (jaysimd:json-type array)))
                 (jaysimd:map-json-array
                  (lambda (concept)
                    (unless found
                      (if (equal code (%string-member concept "code"))
                          (setf found concept)
                          (walk (jaysimd:json-get concept "concept")))))
                  array))))
      (walk (jaysimd:json-get root "concept")))
    found))

(defun %concept-designations (concept)
  (let ((rows '())
        (array (jaysimd:json-get concept "designation")))
    (when (and array (eq :array (jaysimd:json-type array)))
      (jaysimd:map-json-array
       (lambda (designation)
         (push (cons (%string-member designation "language")
                     (%string-member designation "value"))
               rows))
       array))
    (nreverse rows)))

(defun %add-concept (url version code display designations)
  (%rbac-require (%rbac-plan "CodeSystem") :update "CodeSystem")
  (unless (%owned-system-p url)
    (fhir-error 422 "~a is not a CodeSystem this tenant owns" url))
  (loop for attempt from 1
        for result = (%add-concept-attempt url version code display
                                           designations)
        do (unless (eq result :conflict) (return result))
           (when (= attempt 5)
             (fhir-error 409 "~a is being modified concurrently; ~
                              retry the append" url))))

(defun %add-concept-body (id)
  (format nil "{\"id\":\"~a\",\"resourceType\":\"CodeSystem\"}"
          (%json-escape id)))

(defun %add-concept-attempt (url version code display designations)
  (multiple-value-bind (id row-version stored)
      (postmodern:with-connection *db-spec*
        ;; canonical resolution only locates the id; the row is re-read by
        ;; id so version and body come from one row state
        (let* ((located (handler-case
                            (%resolve-canonical "CodeSystem" url
                                                :version version)
                          (fhir-error (c)
                            (if (= 404 (fhir-error-status c))
                                (fhir-error 422 "no CodeSystem ~a is ~
                                                 stored in this tenant"
                                            url)
                                (error c)))))
               (id (%string-member
                    (jaysimd:document-root
                     (jaysimd:parse-document located))
                    "id"))
               (row (first (%dynamic-query
                            (format nil "SELECT version, j::text ~
                                         FROM ~a WHERE id = $1"
                                    (%qtable (gethash "CodeSystem"
                                                      *resource-types*)))
                            (list id)))))
          (values id (first row) (second row))))
    (let* ((doc (jaysimd:parse-document stored))
           (root (jaysimd:document-root doc))
           (existing (%find-concept root code)))
      (when existing
        ;; the idempotent repeat: same code, display and designations in
        ;; the same order answers as the first request did
        (unless (and (equal display (%string-member existing "display"))
                     (equal designations
                            (%concept-designations existing)))
          (fhir-error 422 "~a already defines ~a with a different ~
                           display or designations" url code))
        (return-from %add-concept-attempt
          (list :status 200 :reason "OK"
                :headers *fhir-content-type*
                :body (%add-concept-body id))))
      (let ((concept (%obj "code" code "display" display)))
        (when designations
          (setf (gethash "designation" concept)
                (map 'vector
                     (lambda (pair)
                       (%obj "language" (car pair) "value" (cdr pair)))
                     designations)))
        (let ((concepts (jaysimd:json-get root "concept")))
          (if (and concepts (eq :array (jaysimd:json-type concepts)))
              (jaysimd:json-append concepts concept)
              ;; a CodeSystem with no concepts yet: the append creates the array
              (jaysimd:json-set root "concept" (vector concept)))))
      (handler-case
          (prog1 (let ((*request-if-match* (format nil "~d" row-version))
                       ;; the append answers the identifier, not the whole CodeSystem
                       (*request-prefer* "return=minimal"))
                   (let ((answer (%gated-update "CodeSystem" id
                                                (jaysimd:serialize doc))))
                     (setf (getf answer :body) (%add-concept-body id))
                     answer))
            (%record-append (format nil "CodeSystem/~a" id)
                            url code display))
        (fhir-error (c)
          (if (= 409 (fhir-error-status c))
              :conflict
              (error c)))))))

(defun %request-agent-display ()
  (let* ((known (and *request-token* *tenant*))
         (sub (and known (gethash *request-token*
                                  (tenant-jwt-subs *tenant*))))
         (roles (and known (gethash *request-token*
                                    (tenant-rbac-tokens *tenant*)))))
    (cond (sub sub)
          (roles (format nil "~{~a~^,~}" roles))
          (t "unidentified client"))))

(defun %record-append (reference url code display)
  (let ((agent (%request-agent-display))
        (what (%obj "identifier" (%obj "system" url "value" code)
                    "display" display)))
    (postmodern:with-connection *db-spec*
      (%write-recorded "Provenance"
                       (%provenance-json
                        reference agent
                        (vector (%obj "role" "source" "what" what))))
      (%write-recorded "AuditEvent"
                       (%audit-json
                        "update" "U" agent
                        (vector (%obj "what" (%obj "reference" reference))
                                (%obj "what" what)))))))

(defun %term-add-concept (body)
  (multiple-value-bind (params inline parts) (%operation-body-params body)
    (declare (ignore inline))
    (%add-concept
     (%term-required params "url")
     (cdr (assoc "version" params :test #'equal))
     (%term-required params "code")
     (%term-required params "display")
     (loop for (name . part) in parts
           when (equal name "designation")
             collect (cons (or (cdr (assoc "language" part :test #'equal))
                               (fhir-error 400 "designation without ~
                                                a language"))
                           (or (cdr (assoc "value" part :test #'equal))
                               (fhir-error 400 "designation without ~
                                                a value")))))))
