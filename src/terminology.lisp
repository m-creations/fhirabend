;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *term-index* nil)

(defun %current-term-index ()
  (let ((tenant (%effective-tenant)))
    (if tenant (tenant-term-index tenant) *term-index*)))

(defstruct (term-index (:constructor %make-term-index))
  (uris nil :type simple-vector :read-only t)       ; system-id -> uri
  (uri-names nil :type simple-vector :read-only t)  ; system-id -> name
  (uri-ids nil :type hash-table :read-only t)       ; uri -> system-id
  (phash nil :read-only t)
  ;; 32 bits, matching term.uri.id
  (systems nil :type (simple-array (unsigned-byte 32) (*)) :read-only t)
  (codes nil :type simple-vector :read-only t)      ; dense-id -> code
  (displays nil :type simple-vector :read-only t)
  (entries nil :type (simple-array (unsigned-byte 32) (*)) :read-only t)
  (exits nil :type (simple-array (unsigned-byte 32) (*)) :read-only t)
  (count 0 :type fixnum :read-only t))

(defun %term-key (system-id code)
  (format nil "~d|~a" system-id code))

(defun %walk-cs-concepts (array parent collect)
  (jaysimd:map-json-array
   (lambda (concept)
     (when (eq :object (jaysimd:json-type concept))
       (let ((code (%string-member concept "code"))
             (display (%string-member concept "display")))
         (when code
           (funcall collect code display parent)
           (let ((children (jaysimd:json-get concept "concept")))
             (when (and children
                        (eq :array (jaysimd:json-type children)))
               (%walk-cs-concepts children code collect)))))))
   array))

(defun %ensure-uri (uri name)
  (caar (%dynamic-query
         (format nil "INSERT INTO ~a.term_uri (uri, name) ~
                      VALUES ($1, $2) ~
                      ON CONFLICT (uri) DO UPDATE ~
                        SET name = EXCLUDED.name ~
                      RETURNING id" *schema*)
         (list uri (or name :null)))))

(defun compile-terminology ()
  (postmodern:with-connection *db-spec*
    (%compile-terminology)))

(defun load-terminology ()
  (postmodern:with-connection *db-spec*
    ;; received ASC: of duplicate CodeSystem urls the latest row wins
    (dolist (row (%dynamic-query
                  (format nil "SELECT j::text FROM ~a r ~
                               ORDER BY received"
                          (%qtable (gethash "CodeSystem"
                                            *resource-types*)))
                  '()))
      (let* ((doc (jaysimd:parse-document (first row)))
             (root (jaysimd:document-root doc))
             (url (%string-member root "url"))
             (name (or (%string-member root "name")
                       (%string-member root "title")))
             (concepts (jaysimd:json-get root "concept")))
        (when (and url concepts
                   (eq :array (jaysimd:json-type concepts)))
          (let ((system-id (%ensure-uri url name)))
            (%dynamic-query
             (format nil "DELETE FROM ~a.term_concept ~
                          WHERE system_id = $1" *schema*)
             (list system-id))
            (%walk-cs-concepts
             concepts nil
             (lambda (code display parent)
               (%dynamic-query
                (format nil "INSERT INTO ~a.term_concept ~
                               (system_id, code, display, parent_code) ~
                             VALUES ($1, $2, $3, $4) ~
                             ON CONFLICT (system_id, code) DO UPDATE ~
                               SET display = EXCLUDED.display, ~
                                   parent_code = EXCLUDED.parent_code"
                        *schema*)
                (list system-id code (or display :null)
                      (or parent :null)))))))))
    (%compile-terminology)))

(defun %compile-terminology ()
  (let* ((uri-rows (%dynamic-query
                    (format nil "SELECT id, uri, COALESCE(name,'') ~
                                 FROM ~a.term_uri" *schema*)
                    '()))
         (max-id (reduce #'max uri-rows :key #'first
                                        :initial-value 0))
         (uris (make-array (1+ max-id) :initial-element nil))
         (uri-names (make-array (1+ max-id) :initial-element nil))
         (uri-ids (make-hash-table :test #'equal)))
    (loop for (id uri name) in uri-rows
          do (setf (aref uris id) uri
                   (aref uri-names id) name
                   (gethash uri uri-ids) id))
    (let* ((rows (%dynamic-query
                  (format nil "SELECT system_id, code, ~
                                      COALESCE(display,''), ~
                                      COALESCE(parent_code,'') ~
                               FROM ~a.term_concept ~
                               ORDER BY system_id, code" *schema*)
                  '()))
           (n (length rows))
           (keys (mapcar (lambda (row)
                           (%term-key (first row) (second row)))
                         rows))
           (phash (perfect-hash:build keys))
           (systems (make-array n :element-type '(unsigned-byte 32)))
           (codes (make-array n :initial-element nil))
           (displays (make-array n :initial-element nil))
           (parents (make-array n :initial-element nil))
           (entries (make-array n :element-type '(unsigned-byte 32)))
           (exits (make-array n :element-type '(unsigned-byte 32)))
           (children (make-array n :initial-element '()))
           (roots '()))
      (loop for (system-id code display parent) in rows
            for slot = (perfect-hash:lookup
                        phash (%term-key system-id code))
            do (setf (aref systems slot) system-id
                     (aref codes slot) code
                     (aref displays slot) display
                     (aref parents slot)
                     (unless (zerop (length parent)) parent)))
      ;; adjacency + roots, then preorder interval labels
      (dotimes (slot n)
        (let ((parent (aref parents slot)))
          (if parent
              (let ((pslot (perfect-hash:lookup
                            phash (%term-key (aref systems slot)
                                             parent))))
                (if pslot
                    (push slot (aref children pslot))
                    (push slot roots)))
              (push slot roots))))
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
                                   (dolist (child (aref children s))
                                     (push (cons child :enter) stack)))
                                  (:exit
                                   (setf (aref exits s) counter))))))))
          (dolist (root roots)
            (visit root))))
      (let ((index (%make-term-index :uris uris :uri-names uri-names
                                     :uri-ids uri-ids :phash phash
                                     :systems systems :codes codes
                                     :displays displays
                                     :entries entries :exits exits
                                     :count n))
            (tenant (%effective-tenant)))
        (if tenant
            (setf (tenant-term-index tenant) index)
            (setf *term-index* index)))
      n)))

(defun %term-slot (index system-uri code)
  (let ((system-id (gethash system-uri (term-index-uri-ids index))))
    (when system-id
      (let ((slot (perfect-hash:lookup (term-index-phash index)
                                       (%term-key system-id code))))
        (when (and slot
                   (= system-id (aref (term-index-systems index) slot))
                   (equal code (aref (term-index-codes index) slot)))
          slot)))))

(defun %term-subsumes-p (index ancestor descendant)
  (let ((entries (term-index-entries index)))
    (and (<= (aref entries ancestor) (aref entries descendant))
         (< (aref entries descendant)
            (aref (term-index-exits index) ancestor)))))

(defun %term-required (query-alist name)
  (or (cdr (assoc name query-alist :test #'equal))
      (fhir-error 400 "missing parameter ~a" name)))

(defun %require-index ()
  (or (%current-term-index)
      (fhir-error 404 "no terminology loaded")))

(defun %parameters-json (&rest pairs)
  (with-output-to-string (s)
    (write-string "{\"resourceType\":\"Parameters\",\"parameter\":[" s)
    (loop for (name value) on pairs by #'cddr
          for i from 0
          do (when (plusp i) (write-char #\, s))
             (destructuring-bind (type . v) value
               (ecase type
                 (:string (format s "{\"name\":\"~a\",\"valueString\":\"~a\"}"
                                  name (%json-escape v)))
                 (:boolean (format s "{\"name\":\"~a\",\"valueBoolean\":~a}"
                                   name (if v "true" "false"))))))
    (write-string "]}" s)))

(defun %term-lookup (query)
  (let* ((index (%require-index))
         (params (%parse-query-string query))
         (system (%term-required params "system"))
         (code (%term-required params "code"))
         (slot (%term-slot index system code)))
    (unless slot
      (fhir-error 404 "code ~a not found in system ~a" code system))
    (list :status 200 :reason "OK"
          :headers *fhir-content-type*
          :body (%parameters-json
                 "name" (cons :string
                              (let ((name (aref (term-index-uri-names index)
                                                (aref (term-index-systems index)
                                                      slot))))
                                (if (plusp (length name)) name system)))
                 "display" (cons :string
                                 (aref (term-index-displays index) slot))))))

(defun %term-validate-code (rtype query)
  (let* ((index (%require-index))
         (params (%parse-query-string query))
         (url (%term-required params "url"))
         (code (%term-required params "code")))
    (multiple-value-bind (result display)
        (if (equal rtype "CodeSystem")
            (let ((slot (%term-slot index url code)))
              (values (and slot t)
                      (and slot (aref (term-index-displays index) slot))))
            ;; ValueSet: membership in the computed expansion, dense bits
            ;; plus the literal pass-through concepts
            (let ((system (%term-required params "system")))
              (multiple-value-bind (bits literals)
                  (%valueset-bitset index url)
                (let ((slot (%term-slot index system code)))
                  (values (or (and slot (plusp (sbit bits slot)))
                              (and (find (list system code) literals
                                         :test #'equal)
                                   t))
                          (and slot
                               (aref (term-index-displays index)
                                     slot)))))))
      (list :status 200 :reason "OK"
            :headers *fhir-content-type*
            :body (if result
                      (%parameters-json "result" '(:boolean . t)
                                        "display" (cons :string
                                                        (or display "")))
                      (%parameters-json "result" '(:boolean . nil)))))))

(defun %valueset-compose (url)
  (let ((row (postmodern:with-connection *db-spec*
               (%dynamic-query
                (format nil "SELECT j::text FROM ~a r ~
                             WHERE r.j->>'url' = $1 LIMIT 1"
                        (%qtable (gethash "ValueSet"
                                          *resource-types*)))
                (list url)))))
    (unless row
      (fhir-error 404 "unknown ValueSet ~a" url))
    (jaysimd:document-root (jaysimd:parse-document (caar row)))))

(defun %apply-include (index include bits set literals unloaded)
  (let* ((system (%string-member include "system"))
         (system-id (and system
                         (gethash system (term-index-uri-ids index))))
         (concepts (jaysimd:json-get include "concept"))
         (filters (jaysimd:json-get include "filter")))
    (unless system-id
      (if (and concepts (eq :array (jaysimd:json-type concepts)))
          (when (plusp set)
            (jaysimd:map-json-array
             (lambda (concept)
               (let ((code (%string-member concept "code")))
                 (when code
                   (vector-push-extend (list system code) literals))))
             concepts))
          (vector-push-extend system unloaded))
      (return-from %apply-include))
    (cond
      ((and concepts (eq :array (jaysimd:json-type concepts)))
       (jaysimd:map-json-array
        (lambda (concept)
          (let* ((code (%string-member concept "code"))
                 (slot (and code (%term-slot index system code))))
            (when slot (setf (sbit bits slot) set))))
        concepts))
      ((and filters (eq :array (jaysimd:json-type filters)))
       (jaysimd:map-json-array
        (lambda (filter)
          (let ((property (%string-member filter "property"))
                (op (%string-member filter "op"))
                (value (%string-member filter "value")))
            (unless (and (equal property "concept")
                         (member op '("is-a" "descendent-of")
                                 :test #'equal))
              (fhir-error 400 "unsupported ValueSet filter ~a ~a"
                          property op))
            (let ((ancestor (%term-slot index system value)))
              (when ancestor
                (dotimes (slot (term-index-count index))
                  (when (and (= system-id
                                (aref (term-index-systems index) slot))
                             (%term-subsumes-p index ancestor slot)
                             (or (equal op "is-a")
                                 (/= slot ancestor)))
                    (setf (sbit bits slot) set)))))))
        filters))
      (t                                ; whole system
       (dotimes (slot (term-index-count index))
         (when (= system-id (aref (term-index-systems index) slot))
           (setf (sbit bits slot) set)))))))

(defun %valueset-bitset (index url)
  (let ((root (%valueset-compose url))
        (bits (make-array (term-index-count index)
                          :element-type 'bit :initial-element 0))
        (literals (make-array 0 :adjustable t :fill-pointer t))
        (unloaded (make-array 0 :adjustable t :fill-pointer t)))
    (let ((compose (jaysimd:json-get root "compose")))
      (unless (and compose (eq :object (jaysimd:json-type compose)))
        (fhir-error 400 "ValueSet ~a has no compose" url))
      (let ((includes (jaysimd:json-get compose "include")))
        (when (and includes (eq :array (jaysimd:json-type includes)))
          (jaysimd:map-json-array
           (lambda (include)
             (%apply-include index include bits 1 literals unloaded))
           includes)))
      (let ((excludes (jaysimd:json-get compose "exclude")))
        (when (and excludes (eq :array (jaysimd:json-type excludes)))
          (jaysimd:map-json-array
           (lambda (exclude)
             (%apply-include index exclude bits 0 literals unloaded))
           excludes))))
    (values bits literals unloaded)))

(defun %term-expand (query)
  (let* ((index (%require-index))
         (params (%parse-query-string query))
         (url (%term-required params "url"))
         (count-param (cdr (assoc "count" params :test #'equal)))
         (limit (if count-param
                    (or (parse-integer count-param :junk-allowed t)
                        (fhir-error 400 "invalid count ~a" count-param))
                    1000))
         (limit limit))
    (multiple-value-bind (bits literals unloaded)
        (%valueset-bitset index url)
      (let ((total (+ (count 1 bits) (length literals))))
        (list
         :status 200 :reason "OK"
         :headers *fhir-content-type*
         :body
         (with-output-to-string (s)
           (format s "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",~
                      \"expansion\":{\"identifier\":\"urn:uuid:~a\",~
                      \"timestamp\":\"~a\",\"total\":~d,"
                   (%json-escape url) (%v4-uuid) (%iso-now) total)
           (when (plusp (length unloaded))
             ;; partial expansion: includes over systems with no loaded
             ;; concepts were skipped; mark it unclosed and name the systems
             (format s "\"extension\":[{\"url\":\"http://hl7.org/fhir/StructureDefinition/valueset-unclosed\",\"valueBoolean\":true}],~
                        \"parameter\":[~{{\"name\":\"excluded-system\",\"valueUri\":\"~a\"}~^,~}],"
                     (map 'list #'%json-escape
                          (remove-duplicates (coerce unloaded 'list)
                                             :test #'equal))))
           (write-string "\"contains\":[" s)
           (let ((emitted 0))
             (dotimes (slot (term-index-count index))
               (when (and (plusp (sbit bits slot)) (< emitted limit))
                 (when (plusp emitted) (write-char #\, s))
                 (format s "{\"system\":\"~a\",\"code\":\"~a\"~@[,\"display\":\"~a\"~]}"
                         (%json-escape (aref (term-index-uris index)
                                             (aref (term-index-systems index)
                                                   slot)))
                         (%json-escape (aref (term-index-codes index) slot))
                         (let ((display (aref (term-index-displays index)
                                              slot)))
                           (when (plusp (length display))
                             (%json-escape display))))
                 (incf emitted)))
             (loop for (system code) across literals
                   while (< emitted limit)
                   do (when (plusp emitted) (write-char #\, s))
                      (format s "{\"system\":\"~a\",\"code\":\"~a\"}"
                              (%json-escape system) (%json-escape code))
                      (incf emitted)))
           (write-string "]}}" s)))))))
