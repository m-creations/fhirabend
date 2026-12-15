;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter *http-port* 8888)

(defparameter *http-address* "127.0.0.1")

(defun %db-spec-from-environment ()
  (list (or (uiop:getenv "PGDATABASE") "fhirabend")
        (or (uiop:getenv "PGUSER")
            (uiop:getenv "USER"))         ; dev: trust auth, same name
        (uiop:getenv "PGPASSWORD")
        (or (uiop:getenv "PGHOST")
            (string-right-trim
             "/" (namestring (asdf:system-relative-pathname
                              "fhirabend" "dev/run/"))))
        :port (or (and (uiop:getenv "PGPORT")
                       (parse-integer (uiop:getenv "PGPORT")))
                  5444)
        ;; pooled; the pool is unbounded and settles at the hclo worker count
        :pooled-p t))

(defparameter *db-spec* (%db-spec-from-environment))

(defparameter *migrations-dir*
  (asdf:system-relative-pathname "fhirabend" "db/migrations/"))

(defun migrate ()
  (destructuring-bind (database user password host
                       &key (port 5432) &allow-other-keys)
      *db-spec*
    (let* ((provider (migratum.provider.local-path:make-provider
                      (list *migrations-dir*)))
           (driver (migratum.driver.postmodern-postgresql:make-driver
                    provider
                    (list :database database :user-name user
                          :password password :host host :port port))))
      ;; migratum's ledger table has no schema name; pin search_path so it
      ;; stays in public once a schema named like the role exists
      (postmodern:query "SET search_path TO public")
      (migratum:driver-init driver)
      (unwind-protect
           (migratum:apply-pending driver)
        (migratum:driver-shutdown driver)))))

(defun %v4-uuid ()
  (let ((octets (make-array 16 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (octets)
      (unless (eql 16 (sb-alien:alien-funcall
                       (sb-alien:extern-alien
                        "getrandom"
                        (function sb-alien:long sb-alien:system-area-pointer
                                  sb-alien:unsigned-long sb-alien:unsigned-int))
                       (sb-sys:vector-sap octets) 16 0))
        (error "getrandom failed: ~a" (sb-int:strerror))))
    (setf (aref octets 6) (logior #x40 (logand (aref octets 6) #x0f))
          (aref octets 8) (logior #x80 (logand (aref octets 8) #x3f)))
    (with-output-to-string (out)
      (dotimes (i 16)
        (when (member i '(4 6 8 10))
          (write-char #\- out))
        (format out "~(~2,'0x~)" (aref octets i))))))

(defun %string-member (node key)
  (let ((v (and node (eq :object (jaysimd:json-type node))
                (jaysimd:json-get node key))))
    (and v (eq :string (jaysimd:json-type v)) (jaysimd:json-value v))))

(defun %resource-type (node)
  (%string-member node "resourceType"))

(defun %dotted-path (reversed)
  (let* ((length (loop for segment in reversed
                       sum (1+ (length segment))))
         (path (make-string (1- length)))
         (position (1- length)))
    (loop for (segment . more) on reversed
          do (decf position (length segment))
             (replace path segment :start1 position)
             (when more (setf (char path (decf position)) #\.)))
    path))

(defvar *bundle-scope* nil)

(defun %rewrite-references (node idmap unresolved &optional entry claims)
  (multiple-value-bind (table profile-urls)
      (and claims (%reference-constraint-table node))
    (labels
        ((note (reference reversed target-type kind key)
           (let* ((path (%dotted-path reversed))
                  (constraint (%element-constraint table path profile-urls)))
             (when constraint
               (dolist (required (%check-reference-target
                                  constraint path reference target-type))
                 (push (list kind key path required) (car claims))))))
         (note-contained (reference reversed)
           (let* ((path (%dotted-path reversed))
                  (constraint (%element-constraint table path profile-urls)))
             (when constraint
               (%check-contained-target node reference path constraint))))
         (walk (node path reject)
           (case (jaysimd:json-type node)
             (:object
              (let ((members '()))
                (jaysimd:map-json-object
                 (lambda (key value) (push (cons key value) members))
                 node)
                (setf members (nreverse members))
                ;; a nested Bundle carries its own fullUrl scope: its urn: references
                ;; are not this transaction's
                (when (and reject (%bundle-object-p members))
                  (setf reject nil))
                (dolist (member members)
                  (destructuring-bind (key . value) member
                    (cond
                      ((and (equal key "reference")
                            (eq :string (jaysimd:json-type value)))
                       (let* ((ref (jaysimd:json-value value))
                              (new (gethash ref idmap)))
                         (cond
                           (new
                            (jaysimd:json-set node "reference" new)
                            (when table
                              (note ref path (%local-reference-parts new)
                                    :bundle new)))
                           ((and table (plusp (length ref))
                                 (char= (char ref 0) #\#))
                            (note-contained ref path))
                           (t
                            (let ((ltype (%local-reference-parts ref)))
                              (cond
                                (ltype
                                 (setf (gethash ref unresolved) t)
                                 (when table
                                   (note ref path ltype :stored ref)))
                                ((and reject
                                      (>= (length ref) 4)
                                      (string-equal "urn:" ref :end2 4))
                                 (fhir-error
                                  422 "unresolvable reference ~a~@[ in ~
                                       Bundle.entry[~d]~]: no fullUrl in ~
                                       this document matches it"
                                  ref entry))))))))
                      ;; only objects and arrays can carry a reference
                      ((member (jaysimd:json-type value) '(:object :array))
                       (walk value (and table (cons key path))
                             reject)))))))
             (:array
              (jaysimd:map-json-array
               (lambda (element) (walk element path reject))
               node)))))
      (walk node (and table (list (%resource-type node)))
            (and entry t)))))

(defun %bundle-object-p (members)
  (let ((rtype (cdr (assoc "resourceType" members :test #'equal))))
    (and rtype
         (eq :string (jaysimd:json-type rtype))
         (equal "Bundle" (jaysimd:json-value rtype)))))

(defun %local-reference-parts (ref)
  (let ((slash (position #\/ ref)))
    (when (and slash
               (not (find #\? ref))
               (not (find #\# ref))
               (not (find #\: ref))
               (= slash (position #\/ ref :from-end t)))
      (let ((rtype (subseq ref 0 slash)))
        (when (gethash rtype *resource-types*)
          (values rtype (subseq ref (1+ slash))))))))

(defun %uuid-string-p (string)
  (and (= 36 (length string))
       (loop for ch across string
             for i from 0
             always (if (member i '(8 13 18 23))
                        (char= ch #\-)
                        (digit-char-p ch 16)))))

(defun %check-external-references (unresolved &optional claims)
  (let ((by-type (make-hash-table :test #'equal))
        (claimed (make-hash-table :test #'equal)))
    (dolist (claim claims)
      (when (eq :stored (first claim))
        (setf (gethash (%local-reference-parts (second claim)) claimed) t)))
    (loop for ref being the hash-keys of unresolved
          do (multiple-value-bind (rtype id) (%local-reference-parts ref)
               ;; non-uuid ids cannot exist in our tables: dangling
               (unless (%uuid-string-p id)
                 (fhir-error 400 "dangling reference ~a ~
                                  (no such resource)" ref))
               (push id (gethash rtype by-type))))
    (loop for rtype being the hash-keys of by-type
            using (hash-value ids)
          do (let* ((wanted-ids (remove-duplicates ids :test #'equal))
                    (wanted (length wanted-ids))
                    (table (%qtable (gethash rtype *resource-types*)))
                    (parameter (coerce wanted-ids 'vector))
                    (rows (when (gethash rtype claimed)
                            (postmodern:query
                             (format nil "SELECT id::text, ~
                                                 j->'meta'->'profile' ~
                                          FROM ~a ~
                                          WHERE id = ANY($1::uuid[])"
                                     table)
                             parameter)))
                    (found (if (gethash rtype claimed)
                               (length rows)
                               (postmodern:query
                                (format nil "SELECT count(*) FROM ~a ~
                                             WHERE id = ANY($1::uuid[])"
                                        table)
                                parameter :single))))
               ;; existence first: a dangling target has no claims to compare
               (unless (= found wanted)
                 (fhir-error 400 "dangling reference(s) to ~a: ~d of ~d ~
                                  targets not stored"
                             rtype (- wanted found) wanted))
               (when (gethash rtype claimed)
                 ;; a table whose claims are read proposes the expression index that
                 ;; _profile search needs
                 (%note-index-candidate (%profile-index-candidate rtype))
                 (%check-stored-claims rtype rows claims))))))

(defun %entry-already-gated (rtype)
  (declare (ignore rtype))
  (lambda (tape pos &optional root)
    (declare (ignore tape pos root))
    t))

(defun %if-match-version (if-match)
  (when if-match
    (let ((start (position-if #'digit-char-p if-match)))
      (and start (parse-integer if-match :start start
                                         :junk-allowed t)))))

(defun %plan-entry (entry idmap)
  (let* ((resource (and (eq :object (jaysimd:json-type entry))
                        (jaysimd:json-get entry "resource")))
         (rtype (%resource-type resource))
         (request (and (eq :object (jaysimd:json-type entry))
                       (jaysimd:json-get entry "request")))
         (method (or (%string-member request "method") "POST"))
         (full-url (%string-member entry "fullUrl")))
    (unless rtype
      (error "bundle entry without resource.resourceType"))
    (let ((table (%resource-table rtype)))
      (cond
        ((equal "POST" method)
         ;; create: the server assigns the id; a client id only serves as a
         ;; bundle-local reference key
         (let* ((id (%v4-uuid))
                (location (concatenate 'string rtype "/" id))
                (old-id (%string-member resource "id")))
           (when full-url
             (setf (gethash full-url idmap) location))
           (when old-id
             (setf (gethash (concatenate 'string rtype "/" old-id)
                            idmap)
                   location))
           (jaysimd:json-set resource "id" id)
           (list :create table id resource location nil rtype)))
        ((equal "PUT" method)
         ;; update: the id must name a stored row, checked inside the
         ;; transaction; update-as-create is disabled
         (let* ((url (%string-member request "url"))
                (rt/id (or url (error "PUT entry without request.url"))))
           (multiple-value-bind (url-type id)
               (%local-reference-parts rt/id)
             (unless (and url-type (equal url-type rtype))
               (error "PUT url ~a does not name a ~a" rt/id rtype))
             (unless (%uuid-string-p id)
               (error "update target ~a not stored here ~
                       (update-as-create is disabled)" rt/id))
             (let ((location (concatenate 'string rtype "/" id)))
               (when full-url
                 (setf (gethash full-url idmap) location))
               (jaysimd:json-set resource "id" id)
               (list :update table id resource location
                     (%if-match-version
                      (%string-member request "ifMatch"))
                     rtype)))))
        (t
         (error "bundle entry method ~a not supported" method))))))

(defun %store-plan (plan)
  (destructuring-bind (op table id resource location if-match rtype) plan
    (declare (ignore location))
    (let ((datum (jaysimd:serialize-jsonb-node resource))
          (rbac (%rbac-plan rtype)))
      (ecase op
        (:create
         (postmodern:query
          (format nil "INSERT INTO ~a (id, j) ~
                       VALUES ($1, binary_jsonb($2))" (%qtable table))
          id datum)
         (%rbac-check-scope rbac :create rtype table id)
         (%workflow-dispatch rtype id 1 resource nil :create)
         (%note-writes (%qtable table) 1)
         "201 Created")
        (:update
         (let* ((previous (when (%workflow-previous-needed-p rtype)
                            (%workflow-previous table id)))
                (qb (make-%query-builder))
                (id-ph (%qp qb id "uuid"))
                (datum-ph (%qp qb datum "bytea"))
                (scope (%rbac-scope-clause rbac :update rtype qb "r.j"))
                (rows (%dynamic-query
                       (format nil
                               "UPDATE ~a r ~
                                SET j = binary_jsonb(~a), ~
                                    version = version + 1 ~
                                WHERE r.id = ~a ~
                                ~@[AND r.version = ~d ~]~@[AND ~a ~]~
                                RETURNING r.version"
                               (%qtable table) datum-ph id-ph if-match
                               scope)
                       (nreverse (%qb-params qb)))))
           (unless rows
             (if (and if-match
                      (postmodern:query
                       (format nil "SELECT 1 FROM ~a WHERE id = $1"
                               (%qtable table))
                       id :single))
                 (fhir-error 409 "version conflict updating ~a/~a ~
                                  (If-Match ~d)" table id if-match)
                 (error "update target ~a/~a not found ~
                         (update-as-create is disabled)" table id)))
           (%rbac-check-scope rbac :update rtype table id)
           (%workflow-dispatch rtype id (first (first rows)) resource
                               previous :update)
           (%note-writes (%qtable table) 1)
           "200 OK"))))))

(defun %ingest-bundle (root)
  (let ((entries (jaysimd:json-get root "entry"))
        (idmap (make-hash-table :test #'equal))
        (unresolved (make-hash-table :test #'equal))
        (claims (list '()))
        (planned '())
        ;; the cascade-cycle overrides this bundle's definitions rely on are
        ;; audited after the commit
        (overrides '()))
    (unless (and entries (eq :array (jaysimd:json-type entries)))
      (error "Bundle without entry array"))
    ;; entries are gated first, so a finding names its entry; then the
    ;; Bundle itself over the pristine tape (%ENTRY-ALREADY-GATED skips the
    ;; entries); one resolution scope lets resolve() see sibling entries
    (let ((*bundle-scope* (cons entries nil)))
      ;; the gate runs before planning, on the document as the client sent
      ;; it; on refusal the entry index names the entry in the FHIRPath
      (let ((index -1))
        (jaysimd:map-json-array
         (lambda (entry)
           (incf index)
           (when (eq :object (jaysimd:json-type entry))
             (let* ((resource (jaysimd:json-get entry "resource"))
                    (rtype (%resource-type resource)))
               ;; entries without resourceType fail in %plan-entry
               (when rtype
                 (%guard-workflow-shape rtype resource)
                 (%maybe-validate-parsed rtype resource index)))))
         entries))
      (let ((fhirprofile:*contained-validator* #'%entry-already-gated))
        (%maybe-validate-parsed "Bundle" root))
      (jaysimd:map-json-array
       (lambda (entry) (push (%plan-entry entry idmap) planned))
       entries)
      (setf planned (nreverse planned))
      ;; the bundle's definitions are analysed as one set, so a cascade
      ;; cycle across entries is refused; a PUT entry's old row is left out
      (let ((definitions
              (loop for (op nil id resource nil nil rtype) in planned
                    when (member rtype +workflow-definition-types+
                                 :test #'equal)
                      collect (list rtype resource
                                    (when (eq op :update) id)))))
        (when definitions
          (let ((override (%guard-workflow-cascade definitions)))
            (when override (push override overrides)))))
      ;; gate every entry before any touches the DB; update entries are
      ;; compared with the stored rows, hence the connection
      (when (some (lambda (p) (%rbac-plan (seventh p))) planned)
        (postmodern:with-connection *db-spec*
          (dolist (p planned)
            (destructuring-bind (op table id resource location if-match
                                 rtype) p
              (declare (ignore location if-match))
              (let ((rbac (%rbac-plan rtype)))
                (%rbac-require rbac op rtype)
                (%rbac-validate-write rbac rtype resource
                                      (when (eq op :update)
                                        (%rbac-stored-equal table
                                                            id))))))))
      (loop for p in planned
            for i from 0
            do (%rewrite-references (fourth p) idmap unresolved i claims))
      ;; sibling targets are decided in memory, before the transaction opens
      (%check-bundle-claims (car claims) planned))
    (prog1
        (postmodern:with-connection *db-spec*
          (postmodern:with-transaction ()
            (%check-external-references unresolved (car claims))
            (loop for p in planned
                  collect (cons (%store-plan p) (fifth p)))))
      ;; a bundle may carry definitions too
      (when (some (lambda (p)
                    (member (seventh p) +workflow-definition-types+
                            :test #'equal))
                  planned)
        (dolist (override (nreverse overrides))
          (%wf-write-cascade-audit (car override) (cdr override)))
        (%build-workflow-registry)))))

(defun %declared-tags (root)
  ;; copy only the members of a Coding; an extension on a tag is dropped
  (loop for tag in (%elements (%get root "meta" "tag"))
        for coding = (make-hash-table :test #'equal)
        do (dolist (key '("system" "version" "code" "display"))
             (let ((value (%get tag key)))
               (when (stringp value)
                 (setf (gethash key coding) value))))
           (when (eq t (%get tag "userSelected"))
             (setf (gethash "userSelected" coding) t))
        when (plusp (hash-table-count coding))
          collect coding))

(defun %ingest-resource (doc root rtype &key committed)
  (let* ((table (%resource-table rtype))
         (plan (%rbac-plan rtype))
         (id (%v4-uuid))
         (idmap (make-hash-table :test #'equal))
         (unresolved (make-hash-table :test #'equal))
         (claims (list '()))
         ;; the response body comes from the INSERT itself when the caller
         ;; wants the representation; an internal ingest asks for none
         (returning (and (not committed)
                         (eq :representation (%return-preference))
                         "j::text"))
         (stored nil))
    (%rbac-require plan :create rtype)
    (%rbac-validate-write plan rtype root)
    (jaysimd:json-set root "id" id)
    ;; before the stamp overwrites meta: the walk reads the declared
    ;; profiles to find the narrowed reference elements
    (%rewrite-references root idmap unresolved nil claims)
    ;; stamp ingestion metadata through the overlay, without
    ;; materialising the document; meta.profile and meta.tag are kept
    (let ((profiles (%declared-profiles root))
          (tags (%declared-tags root)))
      (jaysimd:json-set root "meta"
                        (let ((meta (make-hash-table :test #'equal)))
                          (setf (gethash "source" meta) "fhirabend")
                          (when profiles
                            (setf (gethash "profile" meta)
                                  (coerce profiles 'vector)))
                          (when tags
                            (setf (gethash "tag" meta)
                                  (coerce tags 'vector)))
                          meta)))
    (flet ((store ()
             (%check-external-references unresolved (car claims))
             (let ((sql (format nil "INSERT INTO ~a (id, j) ~
                                     VALUES ($1, binary_jsonb($2))~
                                     ~@[ RETURNING ~a~]"
                                (%qtable table) returning))
                   (datum (jaysimd:serialize-jsonb doc)))
               (if returning
                   (setf stored (postmodern:query sql id datum :single))
                   (postmodern:query sql id datum)))
             ;; a scoped create grant only covers rows inside its scope
             (%rbac-check-scope plan :create rtype table id)
             ;; trigger matching runs inside the write transaction, so an event
             ;; exists exactly when the write committed
             (%workflow-dispatch rtype id 1 root nil :create)))
      (if committed
          (store)
          (postmodern:with-connection *db-spec*
            (postmodern:with-transaction () (store)))))
    (%note-writes (%qtable table) 1)
    (values id stored)))

(defun ingest (body)
  (let* ((doc (%request-document body))
         (root (jaysimd:document-root doc))
         (rtype (%resource-type root)))
    (unless rtype
      (error "not a FHIR resource: no resourceType member"))
    (if (equal "Bundle" rtype)
        (values :bundle (%ingest-bundle root))
        ;; a resource posted to the base URL meets the same gates and
        ;; after-hooks as the typed POST in %DISPATCH-REST
        (progn
          (%guard-terminology-write rtype body)
          (let ((override (%guard-workflow-parsed rtype root)))
            (%maybe-validate-parsed rtype root)
            (multiple-value-prog1
                (multiple-value-bind (id representation)
                    (%ingest-resource doc root rtype)
                  (values :resource rtype id representation))
              (%after-terminology-write rtype body nil)
              (%after-workflow-write rtype override)))))))

(define-condition fhir-error (simple-error)
  ((status :initarg :status :reader fhir-error-status)
   (issues :initarg :issues :initform nil :reader fhir-error-issues)))

(defvar *request-if-match* nil)
(defvar *request-prefer* nil)
(defvar *request-token* nil)

(defvar *request-authorization* nil)

(defvar *request-upload* nil)

(defun %lenient-p ()
  (and *request-prefer*
       (search "handling=lenient" *request-prefer*)
       t))

(defun fhir-error (status format &rest arguments)
  (error 'fhir-error :status status
                     :format-control format
                     :format-arguments arguments))

(defparameter *fhir-content-type*
  '(("Content-Type" . "application/fhir+json; charset=utf-8")))

(defun %etag (version)
  (cons "ETag" (format nil "W/\"~d\"" version)))

(defun %return-preference ()
  (let ((prefer (and *request-prefer* (string-downcase *request-prefer*))))
    (cond ((null prefer) :representation)
          ((search "return=minimal" prefer) :minimal)
          ((search "return=operationoutcome" prefer) :outcome)
          (t :representation))))

(defun %write-body (representation)
  (ecase (%return-preference)
    (:representation (or representation ""))
    (:minimal "")
    (:outcome (%json-string (%operation-outcome nil)))))

(defun %created-response (rtype id &optional representation)
  (list :status 201 :reason "Created"
        :headers (list* (cons "Location"
                              (format nil "~a/~a/~a" *public-url*
                                      rtype id))
                        (%etag 1)
                        *fhir-content-type*)
        :body (%write-body representation)))

(defun %transaction-plist (results)
  ;; FHIR transaction: 200 OK with a transaction-response bundle;
  ;; all entries are stored in one transaction
  (list :status 200 :reason "OK"
        :headers *fhir-content-type*
        :body (%transaction-response results)))

(defun %rest-post-base (body)
  (multiple-value-bind (kind a b c) (ingest body)
    (ecase kind
      (:bundle (%transaction-plist a))
      (:resource (%created-response a b c)))))

(defun %rest-create (rtype body)
  (%resource-table rtype)
  (let* ((doc (%request-document body))
         (root (jaysimd:document-root doc))
         (body-type (%resource-type root)))
    (unless (equal body-type rtype)
      (fhir-error 400 "resourceType ~a does not match URL type ~a"
                  body-type rtype))
    (multiple-value-bind (id representation)
        (%ingest-resource doc root rtype)
      (%created-response rtype id representation))))

(defun %checked-target (rtype id)
  (let ((table (gethash rtype *resource-types*)))
    (unless table
      (fhir-error 404 "unknown resource type ~a" rtype))
    (unless (%uuid-string-p id)
      (fhir-error 404 "~a/~a not found" rtype id))
    table))

(defun %rest-read (rtype id)
  (let* ((table (%checked-target rtype id))
         (plan (%rbac-plan rtype))
         (mask (progn (%rbac-require plan :read rtype)
                      (%plan-masked-p plan))))
    (postmodern:with-connection *db-spec*
      (let* ((qb (make-%query-builder))
             (id-ph (%qp qb id "uuid"))
             (scope (%rbac-scope-clause plan :read rtype qb "r.j"))
             (row (first (%dynamic-query
                          (format nil "SELECT ~a, r.version ~
                                       FROM ~a r ~
                                       WHERE r.id = ~a~@[ AND ~a~]"
                                  (if mask
                                      "binary_jsonb_out(r.j)"
                                      "r.j::text")
                                  (%qtable table) id-ph scope)
                          (nreverse (%qb-params qb))))))
        (cond (row
               (list :status 200 :reason "OK"
                     :headers (list* (%etag (second row))
                                     *fhir-content-type*)
                     :body (if mask
                               (project-jsonb (first row) mask)
                               (first row))))
              (scope (%rbac-scope-miss plan rtype table id))
              (t (fhir-error 404 "~a/~a not found" rtype id)))))))

(defun %rest-update (rtype id body)
  (let* ((table (%checked-target rtype id))
         (plan (%rbac-plan rtype))
         (doc (%request-document body))
         (root (jaysimd:document-root doc))
         (body-type (%resource-type root))
         (expected (%if-match-version *request-if-match*))
         (idmap (make-hash-table :test #'equal))
         (unresolved (make-hash-table :test #'equal))
         (claims (list '())))
    (unless (equal body-type rtype)
      (fhir-error 400 "resourceType ~a does not match URL type ~a"
                  body-type rtype))
    (%rbac-require plan :update rtype)
    (jaysimd:json-set root "id" id)
    (%rewrite-references root idmap unresolved nil claims)
    (postmodern:with-connection *db-spec*
      ;; runs on the connection: a violating element is tolerated when it
      ;; round-trips the stored value
      (when plan
        (%rbac-validate-write plan rtype root
                              (%rbac-stored-equal table id)))
      (postmodern:with-transaction ()
        (%check-external-references unresolved (car claims))
        (let* (;; %previous is read before the UPDATE
               ;; overwrites it, and only for a type some trigger
               ;; compares old against new
               (previous (when (%workflow-previous-needed-p rtype)
                           (%workflow-previous table id)))
               (qb (make-%query-builder))
               (id-ph (%qp qb id "uuid"))
               (datum-ph (%qp qb (jaysimd:serialize-jsonb doc) "bytea"))
               ;; the scope gates the row as stored (pre-update state)
               (scope (%rbac-scope-clause plan :update rtype qb "r.j"))
               ;; the representation comes out of the UPDATE itself, version stamped
               (returning (and (eq :representation (%return-preference))
                               "r.j::text"))
               (rows (%dynamic-query
                      (format nil "UPDATE ~a r ~
                                   SET j = binary_jsonb(~a), ~
                                       version = version + 1 ~
                                   WHERE r.id = ~a ~
                                   ~@[AND r.version = ~d ~]~@[AND ~a ~]~
                                   RETURNING r.version~@[, ~a~]"
                              (%qtable table) datum-ph id-ph expected
                              scope returning)
                      (nreverse (%qb-params qb)))))
          (unless rows
            (if (and expected
                     (postmodern:query
                      (format nil "SELECT 1 FROM ~a WHERE id = $1"
                              (%qtable table))
                      id :single))
                (fhir-error 409 "version conflict updating ~a/~a ~
                                 (If-Match ~d)" rtype id expected)
                (if scope
                    (%rbac-scope-miss plan rtype table id)
                    (fhir-error 404 "update target ~a/~a not found ~
                                     (update-as-create is disabled)"
                                rtype id))))
          ;; the new content must still satisfy the scope
          (%rbac-check-scope plan :update rtype table id)
          (%workflow-dispatch rtype id (first (first rows)) root
                              previous :update)
          (list :status 200 :reason "OK"
                :headers (list* (%etag (first (first rows)))
                                *fhir-content-type*)
                :body (%write-body (second (first rows)))))))))

(defun %rest-delete (rtype id)
  (let ((table (%checked-target rtype id))
        (plan (%rbac-plan rtype)))
    (%rbac-require plan :delete rtype)
    (postmodern:with-connection *db-spec*
      (postmodern:with-transaction ()
        (let* ((qb (make-%query-builder))
               (id-ph (%qp qb id "uuid"))
               (scope (%rbac-scope-clause plan :delete rtype qb "r.j"))
               (rows (%dynamic-query
                      (format nil "DELETE FROM ~a r ~
                                   WHERE r.id = ~a~@[ AND ~a~] ~
                                   RETURNING r.id, r.version"
                              (%qtable table) id-ph scope)
                      (nreverse (%qb-params qb)))))
          (unless rows
            (if scope
                (%rbac-scope-miss plan rtype table id)
                (fhir-error 404 "~a/~a not found" rtype id)))
          ;; no reverse-reference check: a delete may leave dangling references
          (%wf-note-change rtype id (second (first rows)) :delete)
          (list :status 204 :reason "No Content" :headers '() :body ""))))))

(defun %guard-terminology-write (rtype body)
  (when (and (equal rtype "ValueSet") (%current-term-index))
    (let ((root (jaysimd:document-root (%request-document body))))
      (when (jaysimd:json-get root "compose")
        (%compose-bitset (%current-term-index) root
                         (or (%string-member root "url") "<new>"))))))

(defun %stored-canonical (rtype id)
  (when (and (member rtype '("CodeSystem" "ValueSet") :test #'equal)
             (%uuid-string-p id))
    (let ((row (postmodern:with-connection *db-spec*
                 (first (%dynamic-query
                         (format nil "SELECT j->>'url', ~
                                             COALESCE(j->>'version',''), ~
                                             j->>'content' ~
                                      FROM ~a WHERE id = $1"
                                 (%qtable (gethash rtype *resource-types*)))
                         (list id))))))
      (when (and row (stringp (first row)))
        (cons (first row) (second row))))))

(defun %not-present-p (root)
  (equal "not-present" (%string-member root "content")))

(defun %after-terminology-write (rtype body old-canonical)
  (cond
    ((equal rtype "CodeSystem")
     (let ((root (jaysimd:document-root (%request-document body))))
       (postmodern:with-connection *db-spec*
         (if (%not-present-p root)
             (%compile-terminology)
             (let ((new (cons (%string-member root "url")
                              (or (%string-member root "version") "")))
                   (removed nil))
               (when (and old-canonical (car old-canonical)
                          (not (equal old-canonical new)))
                 ;; read the id before the row goes, to clear the range it owned
                 (setf removed (%term-uri-id (car old-canonical)
                                             (cdr old-canonical)))
                 (%remove-term-system (car old-canonical)
                                      (cdr old-canonical)))
               ;; only the written system's slice is rebuilt (both slices for a PUT
               ;; that renamed it)
               (%compile-terminology-systems
                (remove nil
                        (list removed
                              (%extract-codesystem root)))))))))
    ((equal rtype "ValueSet")
     (let* ((root (jaysimd:document-root (%request-document body)))
            (url (%string-member root "url")))
       (when url (%invalidate-binding-cache url))
       (when (and old-canonical (car old-canonical)
                  (not (equal (car old-canonical) url)))
         (%invalidate-binding-cache (car old-canonical)))))))

(defun %after-terminology-delete (rtype old-canonical)
  (when old-canonical
    (cond
      ((equal rtype "CodeSystem")
       (postmodern:with-connection *db-spec*
         (let ((removed (%term-uri-id (car old-canonical)
                                      (cdr old-canonical))))
           (%remove-term-system (car old-canonical) (cdr old-canonical))
           (%compile-terminology-systems (remove nil (list removed))))))
      ((equal rtype "ValueSet")
       (%invalidate-binding-cache (car old-canonical))))))

(defparameter *fhir-xml-content-type*
  '(("Content-Type" . "application/fhir+xml; charset=utf-8")))

(defparameter *xml-media-types*
  '("application/fhir+xml" "application/xml" "text/xml" "xml"))

(defparameter *json-media-types*
  '("application/fhir+json" "application/json" "text/json" "json"))

(defun %q-value (string)
  (let ((dot (position #\. string)))
    (if (null dot)
        (or (parse-integer string :junk-allowed t) 0)
        (+ (or (parse-integer string :end dot :junk-allowed t) 0)
           (multiple-value-bind (digits consumed)
               (parse-integer string :start (1+ dot) :junk-allowed t)
             (if digits
                 (/ digits (expt 10 (- consumed (1+ dot))))
                 0))))))

(defun %media-type-and-q (spec)
  (let ((parts (%split-string spec #\;))
        (q 1))
    (dolist (parameter (rest parts))
      (let ((parameter (string-trim " " parameter)))
        (when (and (> (length parameter) 2)
                   (string-equal "q=" parameter :end2 2))
          (setf q (%q-value (subseq parameter 2))))))
    (values (string-downcase (string-trim " " (first parts))) q)))

(defun %accept-wants-xml-p (accept)
  (let ((xml 0) (json 0))
    (dolist (spec (%split-string (or accept "") #\,))
      (multiple-value-bind (type q) (%media-type-and-q spec)
        (cond ((member type *xml-media-types* :test #'equal)
               (setf xml (max xml q)))
              ((member type *json-media-types* :test #'equal)
               (setf json (max json q))))))
    (> xml json)))

(defun %format-parameter (query)
  (let ((value (cdr (assoc "_format" (%parse-query-string query)
                           :test #'equal))))
    (when value
      (let ((type (substitute #\+ #\Space (%media-type-and-q value))))
        (cond ((member type *xml-media-types* :test #'equal) :xml)
              ((member type *json-media-types* :test #'equal) :json))))))

(defun %xml-requested-p (accept query)
  (case (%format-parameter query)
    (:xml t)
    (:json nil)
    (t (%accept-wants-xml-p accept))))

(defun %xml-headers (headers)
  (append *fhir-xml-content-type*
          (remove "Content-Type" headers
                  :key #'car :test #'string-equal)))

(defun %as-fhir-xml (plist)
  (let ((body (getf plist :body)))
    (if (and (stringp body) (plusp (length body))
             (equal (cdr (first *fhir-content-type*))
                    (cdr (assoc "Content-Type" (getf plist :headers)
                                :test #'string-equal))))
        (handler-case
            (list* :headers (%xml-headers (getf plist :headers))
                   :body (exsimd:write-xml (jaysimd:parse-document body))
                   (loop for (key value) on plist by #'cddr
                         unless (member key '(:headers :body))
                           append (list key value)))
          (error (c)
            (%error-plist 500 (format nil "this response cannot be ~
                                          rendered as XML: ~a" c))))
        plist)))

(defun %negotiate-format (accept query plist)
  (if (%xml-requested-p accept query)
      (%as-fhir-xml plist)
      plist))

(defvar *request-content-type* nil)

(defun %xml-body-p ()
  (and (member (%media-type-and-q (or *request-content-type* ""))
               *xml-media-types* :test #'equal)
       t))

(defun %request-document (body)
  (if (%xml-body-p)
      (handler-case (exsimd:parse-xml body)
        (exsimd:xml-error (c) (fhir-error 400 "~a" c)))
      (jaysimd:parse-document body)))

(defun %request-value (body)
  (jaysimd:tape-root-value
   (jaysimd:document-tape (%request-document body))))

(defun %json-escape (string)
  (with-output-to-string (s)
    (loop for ch across string
          do (case ch
               (#\" (write-string "\\\"" s))
               (#\\ (write-string "\\\\" s))
               (t (if (< (char-code ch) #x20)
                      (format s "\\u~4,'0x" (char-code ch))
                      (write-char ch s)))))))

(defun %transaction-response (results)
  (with-output-to-string (s)
    (format s "{\"resourceType\":\"Bundle\",\"id\":\"~a\",~
               \"type\":\"transaction-response\",\"entry\":["
            (%v4-uuid))
    (loop for (status . location) in results
          for i from 0
          do (when (plusp i) (write-char #\, s))
             (format s "{\"response\":{\"status\":\"~a\",~
                        \"location\":\"~a\"}}" status location))
    (write-string "]}" s)))

(defun %parse-fhir-path (path prefix)
  (let* ((rest (string-trim "/" (subseq path (min (length prefix)
                                                  (length path)))))
         (segments (if (zerop (length rest))
                       '()
                       (remove "" (%split-string rest #\/)
                               :test #'equal))))
    (values (first segments) (second segments) (third segments))))

(defun %resolve-tenant-prefix (path)
  (flet ((under-p (prefix)
           (or (string= path prefix)
               (and (> (length path) (length prefix))
                    (string= prefix path :end2 (length prefix))
                    (char= #\/ (char path (length prefix)))))))
    (if (under-p "/fhir")
        (values (gethash *default-tenant-name* *tenants*) "/fhir")
        (let* ((end (position #\/ path :start 1))
               (name (subseq path 1 end))
               (tenant (gethash name *tenants*)))
          (when tenant
            (let ((prefix (tenant-prefix tenant)))
              (when (under-p prefix)
                (values tenant prefix))))))))

(defun %gated-create (rtype body)
  (%guard-terminology-write rtype body)
  ;; the gate returns the cascade-cycle override this definition set
  ;; relies on; it is audited after the store
  (let ((override (%guard-workflow-write rtype body)))
    (%maybe-validate-write rtype body)
    (prog1 (%rest-create rtype body)
      (%after-terminology-write rtype body nil)
      (%after-workflow-write rtype override))))

(defun %gated-update (rtype id body)
  (%guard-terminology-write rtype body)
  ;; the row this PUT replaces is left out of the definition set the
  ;; cascade analysis judges
  (let ((override (%guard-workflow-write rtype body id)))
    (%maybe-validate-write rtype body)
    (let ((old (%stored-canonical rtype id)))
      (prog1 (%rest-update rtype id body)
        (%after-terminology-write rtype body old)
        (%after-workflow-write rtype override)))))

(defun %dispatch-rest (method rtype id sub body query)
  (cond
    ;; bulk export: protocol paths first; they need the system operation
    ((and (equal method "GET") (equal rtype "$export") (null id))
     (%rbac-require-system)
     (%rest-export-kickoff :system query))
    ((and (equal method "GET") (equal rtype "Patient")
          (equal id "$export") (null sub))
     (%rbac-require-system)
     (%rest-export-kickoff :patient query))
    ((and (equal rtype "$export-status") id (null sub))
     (%rbac-require-system)
     (cond ((equal method "GET") (%rest-export-status id))
           ((equal method "DELETE") (%rest-export-cancel id))
           (t (fhir-error 405 "method ~a not supported here" method))))
    ((and (equal method "GET") (equal rtype "$export-files") id sub)
     (%rbac-require-system)
     (%rest-export-file id sub))
    ;; per-tenant capability statement
    ((and (equal method "GET") (equal rtype "metadata") (null id))
     (if (equal "terminology"
                (cdr (assoc "mode" (%parse-query-string query)
                            :test #'equal)))
         ;; declare the loaded code systems and their default versions
         (%terminology-capabilities)
         (list :status 200 :reason "OK"
               :headers *fhir-content-type*
               :body (tenant-capability *tenant*))))
    ;; the model's completion candidates, for an editor that completes
    ;; from the tenant's own types
    ((and (equal method "GET") (equal rtype "$complete")
          (null id) (null sub))
     (let ((params (%parse-query-string query)))
       (%model-complete (or (cdr (assoc "type" params :test #'equal))
                            (fhir-error 400 "missing type parameter"))
                        (or (cdr (assoc "path" params :test #'equal))
                            ""))))
    ;; tenant administration (hot add)
    ((and (equal method "POST") (equal rtype "$reload-tenants")
          (null id))
     (%rbac-require-system)
     (list :status 200 :reason "OK"
           :headers '(("Content-Type" . "application/json"))
           :body (format nil "{\"tenants\":~d}" (tenant-reload))))
    ((and (equal method "POST") (equal rtype "$install-tenant")
          (null id))
     (%rbac-require-system)
     (let* ((params (%parse-query-string query))
            (name (or (cdr (assoc "name" params :test #'equal))
                      (fhir-error 400 "missing name parameter")))
            (core (cdr (assoc "core" params :test #'equal))))
       (unless *request-upload*
         (fhir-error 400 "empty body (expected a gzipped tarball ~
                          of FHIR packages)"))
       (let ((tenant (install-tenant name *request-upload*
                                     :core core)))
         (list :status 201 :reason "Created"
               :headers '(("Content-Type" . "application/json"))
               :body (format nil "{\"tenant\":\"~a\",~
                                  \"fhirVersion\":\"~a\",~
                                  \"baseUrl\":\"~a\"}"
                             (%json-escape (tenant-name tenant))
                             (%json-escape
                              (tenant-fhir-version tenant))
                             (%json-escape
                              (tenant-base-url tenant)))))))
    ((and (equal method "GET") (equal rtype "$auto-index-status")
          (null id))
     (%rbac-require-system)
     (let ((r (auto-index-report)))
       (list :status 200 :reason "OK"
             :headers '(("Content-Type" . "application/json"))
             :body (format nil "{\"enabled\":~a,\"threshold\":~d,\"minRows\":~d,\"analyze\":~a,\"analyzeRows\":~d,\"created\":[~{~s~^,~}]}"
                           (if (getf r :enabled) "true" "false")
                           (getf r :threshold) (getf r :min-rows)
                           (if (getf r :analyze) "true" "false")
                           (getf r :analyze-rows)
                           (getf r :created)))))
    ((and (equal method "POST") (equal rtype "$load-terminology")
          (null id))
     (%rbac-require-system)
     ;; recompile the in-image index from stored CodeSystems
     (list :status 200 :reason "OK"
           :headers '(("Content-Type" . "application/json"))
           :body (format nil "{\"concepts\":~d}" (load-terminology))))
    ((and (equal method "POST") (equal rtype "$compile-terminology")
          (null id))
     (%rbac-require-system)
     ;; compile only: picks up term rows a loader wrote directly, without
     ;; re-extracting every stored CodeSystem
     (list :status 200 :reason "OK"
           :headers '(("Content-Type" . "application/json"))
           :body (format nil "{\"concepts\":~d}"
                         (compile-terminology))))
    ;; every terminology operation answers both forms: the GET query and
    ;; the POST Parameters body reduce to one (name . string) alist
    ((and (member method '("GET" "POST") :test #'equal)
          (equal rtype "CodeSystem")
          (equal id "$lookup") (null sub))
     (%rbac-require (%rbac-plan "CodeSystem") :read "CodeSystem")
     (%term-lookup (%operation-params method query body)))
    ((and (member method '("GET" "POST") :test #'equal)
          (equal rtype "CodeSystem")
          (equal id "$subsumes") (null sub))
     (%rbac-require (%rbac-plan "CodeSystem") :read "CodeSystem")
     (%term-subsumes (%operation-params method query body)))
    ;; the POST form may also carry an inline valueSet resource
    ((and (member method '("GET" "POST") :test #'equal)
          (equal rtype "ValueSet")
          (equal id "$expand") (null sub))
     (%rbac-require (%rbac-plan "ValueSet") :read "ValueSet")
     (multiple-value-bind (params inline)
         (%operation-params method query body)
       (%term-expand params inline)))
    ((and (member method '("GET" "POST") :test #'equal)
          (member rtype '("CodeSystem" "ValueSet") :test #'equal)
          (equal id "$validate-code") (null sub))
     (%rbac-require (%rbac-plan rtype) :read rtype)
     (multiple-value-bind (params inline parts)
         (%operation-params method query body)
       (%term-validate-codings rtype params inline parts)))
    ;; the one terminology operation that writes: POST only, with its own
    ;; gate (ownership, then CodeSystem update permission) inside
    ((and (equal method "POST") (equal rtype "CodeSystem")
          (equal id "$add-concept") (null sub))
     (%term-add-concept body))
    ;; SMART discovery, served per tenant
    ((and (equal method "GET") (equal rtype ".well-known")
          (equal id "smart-configuration") (null sub))
     (%smart-configuration))
    ;; the embedded authorisation server: outside the RBAC gate, since
    ;; this is where a caller obtains its token
    ((and (equal method "GET") (equal rtype ".well-known")
          (equal id "openid-configuration") (null sub))
     (%as-discovery))
    ((and (equal method "GET") (equal rtype ".well-known")
          (equal id "jwks.json") (null sub))
     (%as-jwks))
    ((and (equal method "GET") (equal rtype "authorize") (null id) (null sub))
     (%as-authorize query))
    ((and (equal method "POST") (equal rtype "authorize") (null id) (null sub))
     (%as-authorize-post body))
    ((and (equal method "POST") (equal rtype "token") (null id) (null sub))
     (%as-token body))
    ;; userinfo: outside the RBAC gate; it authenticates its caller by
    ;; the access token
    ((and (member method '("GET" "POST") :test #'equal)
          (equal rtype "userinfo") (null id) (null sub))
     (%as-userinfo body))
    ;; SDC operations (POST-only)
    ((and (equal method "POST") (equal rtype "Questionnaire")
          (equal id "$populate") (null sub))
     (%sdc-populate body))
    ((and (equal method "POST") (equal rtype "Questionnaire")
          id (equal sub "$populate"))
     (%sdc-populate body :id id))
    ((and (equal method "POST")
          (equal rtype "QuestionnaireResponse")
          (equal id "$extract") (null sub))
     (%sdc-extract body))
    ((and (equal method "POST")
          (equal rtype "QuestionnaireResponse")
          id (equal sub "$extract"))
     (%sdc-extract body :id id))
    ;; invariant validation
    ((and (equal method "POST") rtype (equal id "$validate")
          (null sub))
     (%rest-validate rtype nil body))
    ((and rtype id (equal sub "$validate")
          (member method '("GET" "POST") :test #'equal))
     (%rest-validate rtype id nil))
    ((and (equal method "POST") (null rtype))
     (%rest-post-base body))                       ; transaction/create
    ((and (equal method "POST") rtype (equal id "_search") (null sub))
     ;; form-encoded body, same semantics as the GET query; decoded here
     (%rest-search rtype (and body (sb-ext:octets-to-string
                                    body :external-format :utf-8))))
    ((and (equal method "GET") rtype (equal id "_history") (null sub))
     (%rest-history rtype nil query))
    ((and (equal method "GET") rtype id (equal sub "_history"))
     (%rest-history rtype id query))
    (sub
     (fhir-error 404 "no such path"))
    ((and (equal method "POST") rtype (null id))
     (%gated-create rtype body))
    ((and (equal method "GET") rtype id)
     (%rest-read rtype id))
    ((and (equal method "GET") rtype)
     (%rest-search rtype query))
    ((and (equal method "PUT") rtype id)
     (%gated-update rtype id body))
    ((and (equal method "DELETE") rtype id)
     (let ((old (%stored-canonical rtype id)))
       (prog1 (%rest-delete rtype id)
         (%after-terminology-delete rtype old)
         (%after-workflow-write rtype))))
    (t
     (fhir-error 405 "method ~a not supported on this path" method))))

(defun %issue-code (status)
  (case status
    (400 "invalid")
    (401 "login")
    (403 "forbidden")
    (404 "not-found")
    (405 "not-supported")
    (409 "conflict")
    (410 "deleted")
    (422 "processing")
    (429 "throttled")
    (501 "not-supported")
    ((500 502 503 504) "exception")
    (t "processing")))

(defun %error-plist (status message &optional issues)
  (list :status status
        :reason (case status
                  (400 "Bad Request") (401 "Unauthorized")
                  (403 "Forbidden") (404 "Not Found")
                  (405 "Method Not Allowed") (409 "Conflict")
                  (422 "Unprocessable Entity")
                  (500 "Internal Server Error")
                  (501 "Not Implemented") (t "Error"))
        :headers *fhir-content-type*
        :body (%json-string
               (%operation-outcome
                (or issues (list (list nil "error" message nil)))
                :code (%issue-code status)))))

(defun %refusal-plist (condition)
  (typecase condition
    (fhir-error (%error-plist (fhir-error-status condition)
                              (princ-to-string condition)
                              (fhir-error-issues condition)))
    (cl-postgres-error:unique-violation
     (let ((message (princ-to-string condition)))
       (if (search "_canonical_uniq" message)
           (%error-plist 409 "a resource with this canonical url and version already exists")
           (%error-plist 400 message))))
    (t (%error-plist 400 (princ-to-string condition)))))

(defun %with-headers (extra plist)
  (if extra
      (list* :headers (append (getf plist :headers) extra)
             (loop for (key value) on plist by #'cddr
                   unless (eq key :headers)
                     append (list key value)))
      plist))

(defun %complete-plist (pending result)
  (destructuring-bind (status . value) result
    (let ((plist (if (eq status :ok)
                     value
                     (%error-plist 500 (princ-to-string value)))))
      (hclo:complete-response
       pending (getf plist :status) (getf plist :reason)
       :headers (getf plist :headers)
       :body (getf plist :body)))))

(defun fhir-handler (pool)
  (lambda (req)
    (let* ((method (hclo:request-method req))
           (path (hclo:request-path req))
           (query (hclo:request-query req))
           ;; raw octets, never a string: jaysimd parses and UTF-8-validates
           ;; octets directly
           (body (hclo:request-body-octets req))
          ;; headers must be copied out on the event-loop thread
          (if-match (hclo:request-header req "If-Match"))
          (prefer (hclo:request-header req "Prefer"))
          (accept (hclo:request-header req "Accept"))
          (content-type (hclo:request-header req "Content-Type"))
          (authorization (hclo:request-header req "Authorization"))
          (origin (hclo:request-header req "Origin")))
      (unless (or (%maybe-serve-metrics req method path authorization)
                  (%maybe-serve-changes pool req method path query
                                        authorization origin
                                        (hclo:request-header
                                         req "Last-Event-ID")))
        (hclo:defer-async
         pool req
         (lambda ()
           ;; worker thread: resolve tenant, parse path, run the interaction.
           ;; Tenant and CORS resolve first so error responses carry CORS headers.
           (multiple-value-bind (tenant prefix)
               (%resolve-tenant-prefix path)
             (let ((cors (when (and tenant
                                    ;; OPTIONS responses carry the full preflight header set already;
                                    ;; a second Allow-Origin would be rejected by browsers
                                    (not (equal method "OPTIONS")))
                           (let ((*tenant* tenant))
                             (%cors-headers origin))))
                   ;; the request is timed from here, where the tenant is known; the
                   ;; route is set once the path is parsed
                   (tenant-label (if tenant (tenant-name tenant) "-"))
                   (start (get-internal-real-time))
                   (*metrics-route* "other"))
               (%http-in-flight tenant-label 1)
               (unwind-protect
                    (let ((plist
                            (%negotiate-format
                             accept query
                             (%with-headers
                              cors
                              (handler-case
                                  (cond
                                    ((null tenant)
                                     (fhir-error 404 "no such endpoint"))
                                    ;; CORS preflight, answered before dispatch: no auth, no body
                                    ((equal method "OPTIONS")
                                     (list :status 204 :reason "No Content"
                                           :headers (let ((*tenant* tenant))
                                                      (%cors-headers
                                                       origin :preflight t))
                                           :body ""))
                                    (t
                                     (multiple-value-bind (rtype id sub)
                                         (%parse-fhir-path path prefix)
                                       (let ((*request-if-match* if-match)
                                             (*request-prefer* prefer)
                                             (*request-content-type* content-type)
                                             (*request-upload* body)
                                             (*request-authorization* authorization)
                                             (*request-token*
                                               (%bearer-token authorization)))
                                         (with-tenant (tenant)
                                           ;; every URL in this response is built on the base the request came
                                           ;; in on, tenant segment included
                                           (let ((*public-url*
                                                   (%request-base-url prefix)))
                                             ;; the route label, classified inside the tenant whose registry says
                                             ;; what a resource type is
                                             (setf *metrics-route*
                                                   (%interaction-route
                                                    method rtype id sub))
                                             (%dispatch-rest method rtype id sub
                                                             body query)))))))
                                (error (c) (%refusal-plist c)))))))
                      ;; error responses and 404s are requests too
                      (%http-observed tenant-label method *metrics-route*
                                      (getf plist :status)
                                      (%elapsed-microseconds start)
                                      (length body)
                                      (length (getf plist :body)))
                      plist)
                 (%http-in-flight tenant-label -1)))))
         #'%complete-plist)))))

(defstruct (%change-sub (:constructor %make-change-sub)
                        (:conc-name %sub-))
  stream tenant types cursor
  (sent (make-hash-table))
  (last-send 0)
  (open t))

(defvar *change-subs* '())
(defvar *change-outbox* '())
(defvar *change-lock*
  (sb-thread:make-mutex :name "fhirabend-changes"))
(defvar *change-wakeup-fd* nil)
(defvar *change-reader* nil)

(defparameter *change-poll-seconds* 1)

(defparameter *change-overlap-seconds* 2)

(defparameter *change-heartbeat-seconds* 15)

(defparameter *change-batch* 1000)

(defun %change-signal ()
  (let ((fd *change-wakeup-fd*))
    (when fd
      (let ((buf (make-array 8 :element-type '(unsigned-byte 8)
                               :initial-element 0)))
        (setf (aref buf 0) 1)
        (sb-unix:unix-write fd buf 0 8)))))

(defun %change-flush ()
  (let ((batch (sb-thread:with-mutex (*change-lock*)
                 (shiftf *change-outbox* '()))))
    (dolist (item (nreverse batch))
      (destructuring-bind (sub . text) item
        (when (%sub-open sub)
          (unless (hclo:stream-send (%sub-stream sub) text)
            (setf (%sub-open sub) nil)))))))

(defun %change-poll-one (sub)
  (unless (%sub-cursor sub)
    (setf (%sub-cursor sub)
          (or (postmodern:query
               (format nil "SELECT COALESCE(max(id), 0) FROM ~a ~
                            WHERE trigger_kind = 'change'"
                       (%wf-table))
               :single)
              0)))
  (let* ((types (%sub-types sub))
         (rows (%dynamic-query
                (format nil "SELECT id, rtype, ~
                                    extract(epoch ~
                                            from (now() - occurred)) ~
                             FROM ~a ~
                             WHERE trigger_kind = 'change' ~
                               AND id > $1 ~
                               AND rtype IN (~{$~d~^, ~}) ~
                             ORDER BY id LIMIT ~d"
                        (%wf-table)
                        (loop for i from 2 to (1+ (length types))
                              collect i)
                        *change-batch*)
                (cons (%sub-cursor sub) types)))
         (sent (%sub-sent sub))
         (queued '()))
    (dolist (row rows)
      (destructuring-bind (id rtype age) row
        (declare (ignore age))
        (unless (gethash id sent)
          (setf (gethash id sent) t)
          (push (cons sub (format nil "id: ~d~%event: change~%~
                                       data: ~a~%~%"
                                  id rtype))
                queued))))
    ;; the leading run of settled rows: everything the overlap window
    ;; has let go of, in id order
    (loop for row in rows
          while (>= (third row) *change-overlap-seconds*)
          do (setf (%sub-cursor sub) (first row)))
    (loop for id being the hash-keys of sent
          when (<= id (%sub-cursor sub))
            do (remhash id sent))
    (when (and (null queued)
               (>= (- (get-universal-time) (%sub-last-send sub))
                   *change-heartbeat-seconds*))
      (push (cons sub (format nil ": keep-alive~%~%")) queued))
    (when queued
      (setf (%sub-last-send sub) (get-universal-time))
      (sb-thread:with-mutex (*change-lock*)
        (setf *change-outbox* (append queued *change-outbox*))))))

(defun %change-poll ()
  (let ((subs (sb-thread:with-mutex (*change-lock*)
                (setf *change-subs*
                      (remove-if-not #'%sub-open *change-subs*))
                (copy-list *change-subs*))))
    (when subs
      (dolist (tenant (remove-duplicates (mapcar #'%sub-tenant subs)))
        (with-tenant (tenant)
          (postmodern:with-connection *db-spec*
            (dolist (sub subs)
              (when (and (eq tenant (%sub-tenant sub)) (%sub-open sub))
                (%change-poll-one sub))))))
      (%change-signal))))

(defun %change-reader-loop ()
  ;; one poll every *CHANGE-POLL-SECONDS* per tenant with subscribers,
  ;; no fan-out from the write
  (loop
    (handler-case (%change-poll)
      (error (e)
        (format *error-output* "~&[changes] reader: ~a~%" e)))
    (sleep *change-poll-seconds*)))

(defun %ensure-change-reader ()
  (sb-thread:with-mutex (*change-lock*)
    (unless (and *change-reader*
                 (sb-thread:thread-alive-p *change-reader*))
      (setf *change-reader*
            (sb-thread:make-thread #'%change-reader-loop
                                   :name "fhirabend-changes-reader")))))

(defun %change-cursor (text)
  (when text
    (let ((n (ignore-errors (parse-integer (string-trim " " text)))))
      (when (and n (>= n 0)) n))))

(defun %change-open (req tenant types cursor cors)
  (let* ((sub (%make-change-sub :tenant tenant :types types
                                :cursor cursor
                                :last-send (get-universal-time)))
         (stream (hclo:start-stream
                  req
                  :headers (append
                            (list (cons "Content-Type"
                                        "text/event-stream")
                                  (cons "Cache-Control" "no-cache"))
                            cors)
                  :on-close (lambda () (setf (%sub-open sub) nil)))))
    (setf (%sub-stream sub) stream)
    ;; the head reaches the client only once something is written after it
    (hclo:stream-send stream (format nil ": subscribed~%~%"))
    (sb-thread:with-mutex (*change-lock*) (push sub *change-subs*))
    (%ensure-change-reader)))

(defun %warm-changes-auth (pool req tenant types cors)
  (let ((authorization *request-authorization*))
    (hclo:defer-async
     pool req
     (lambda ()
       (with-tenant (tenant)
         (let ((*request-authorization* authorization)
               (*request-token* (%bearer-token authorization)))
           (%with-headers
            cors
            (handler-case
                (progn
                  (dolist (type types)
                    (%rbac-require (%rbac-plan type) :read type))
                  (%with-headers
                   (list (cons "Retry-After" "1"))
                   (%error-plist
                    503 "subscription token resolved; reconnect")))
              (fhir-error (c)
                (%error-plist (fhir-error-status c)
                              (princ-to-string c))))))))
     #'%complete-plist)))

(defun %serve-changes (pool req method tenant query authorization
                       origin last-event-id)
  (let* ((params (%parse-query-string query))
         ;; an empty type is dropped: a stream matching nothing looks broken
         (types (remove "" (loop for (key . value) in params
                                 when (equal key "type")
                                   append (%split-string value #\,))
                        :test #'equal))
         (cursor (or (%change-cursor last-event-id)
                     (%change-cursor
                      (cdr (assoc "from" params :test #'equal))))))
    (with-tenant (tenant)
      (let ((*request-authorization* authorization)
            (*request-token* (%bearer-token authorization))
            (cors (%cors-headers origin)))
        (handler-case
            (cond
              ((not (equal method "GET"))
               (fhir-error 405 "method ~a not supported here" method))
              ((null types)
               (fhir-error 400 "$changes needs at least one type ~
                                parameter"))
              ((or (null *rbac*)
                   (null *request-token*)
                   (gethash *request-token*
                            (tenant-rbac-tokens tenant)))
               (dolist (type types)
                 (%rbac-require (%rbac-plan type) :read type))
               (%change-open req tenant types cursor cors))
              (t
               (%warm-changes-auth pool req tenant types cors)))
          (fhir-error (c)
            (let ((plist (%with-headers
                          cors
                          (%error-plist (fhir-error-status c)
                                        (princ-to-string c)))))
              (hclo:respond req (getf plist :status)
                            (getf plist :reason)
                            :headers (getf plist :headers)
                            :body (getf plist :body)))))))))

(defun %maybe-serve-changes (pool req method path query authorization
                             origin last-event-id)
  (multiple-value-bind (tenant prefix) (%resolve-tenant-prefix path)
    (multiple-value-bind (rtype id sub) (%parse-fhir-path path prefix)
      (when (and tenant (equal rtype "$changes") (null id) (null sub))
        (%serve-changes pool req method tenant query authorization
                        origin last-event-id)
        t))))

(defun %facade-call (tenant-name identity thunk)
  (let ((tenant (or (gethash (or tenant-name *default-tenant-name*)
                             *tenants*)
                    (error "no such tenant: ~a"
                           (or tenant-name *default-tenant-name*)))))
    (handler-case
        (let ((*request-token* identity))
          (with-tenant (tenant)
            (let ((plist (funcall thunk)))
              (values (getf plist :status) (getf plist :body)
                      (cdr (assoc "ETag" (getf plist :headers)
                                  :test #'string-equal))))))
      (fhir-error (c)
        ;; the refusal body is the OperationOutcome the HTTP handler renders,
        ;; not its printed message
        (values (fhir-error-status c)
                (getf (%refusal-plist c) :body))))))

(defun fhir-read (type id &key tenant identity)
  (%facade-call tenant identity (lambda () (%rest-read type id))))

(defun fhir-search (type query &key tenant identity)
  (%facade-call tenant identity
                (lambda () (%rest-search type (or query "")))))

(defun fhir-expand (url &key tenant identity display-language
                             include-designations)
  (%facade-call tenant identity
                (lambda ()
                  (%term-expand
                   (append (list (cons "url" url))
                           (when display-language
                             (list (cons "displayLanguage"
                                         display-language)))
                           (when include-designations
                             (list (cons "includeDesignations"
                                         "true"))))))))

(defun fhir-complete (type path &key tenant identity)
  (%facade-call tenant identity
                (lambda () (%model-complete type (or path "")))))

(defun fhir-create (type body &key tenant identity)
  (%facade-call tenant identity (lambda () (%gated-create type body))))

(defun fhir-update (type id body &key tenant identity if-match)
  (%facade-call tenant identity
                (lambda ()
                  (let ((*request-if-match* if-match))
                    (%gated-update type id body)))))

(defun fhir-add-concept (url code display
                         &key version designations tenant identity)
  (%facade-call tenant identity
                (lambda ()
                  (%add-concept url version code display designations))))

(defun fhir-transaction (body &key tenant identity)
  (%facade-call tenant identity
                (lambda ()
                  (handler-case
                      (let* ((doc (jaysimd:parse-document body))
                             (root (jaysimd:document-root doc))
                             (rtype (%resource-type root)))
                        (unless (equal "Bundle" rtype)
                          (fhir-error 400 "not a transaction Bundle~
                                           ~@[: resourceType ~a~]"
                                      rtype))
                        (%transaction-plist (%ingest-bundle root)))
                    (error (c) (%refusal-plist c))))))

(defun start (&key (port *http-port*) (address *http-address*)
                   ;; the pool applies the writes, so this is the server's write
                   ;; concurrency; FHIRABEND_WORKERS overrides it
                   (workers 4))
  (migrate)
  (%bootstrap-tenants-dir)
  (%wire-tenants port)
  (unless *export-spool-dir*
    (setf *export-spool-dir*
          (asdf:system-relative-pathname "fhirabend" "var/export/")))
  (ensure-directories-exist *export-spool-dir*)
  (%sweep-export-spool)
  ;; compile the already-extracted terminology; full extraction only
  ;; on $load-terminology
  (loop for tenant being the hash-values of *tenants*
        do (with-tenant (tenant) (compile-terminology)))
  ;; pick up roles and tokens when access control is on
  (when *rbac* (rbac-reload))
  ;; the number asked for: hclo has no accessor for the pool it builds
  (setf *workers* workers)
  (let* ((server (hclo:make-server))
         (host (hclo:add-host server "default" port))
         (pool (hclo:start-async-worker-pool server workers)))
    ;; the wakeup by which the change reader reaches the event-loop
    ;; thread, the only thread allowed to write into an open stream
    (setf *change-wakeup-fd* (hclo:create-wakeup server #'%change-flush))
    ;; one catch-all route: the tenant is resolved per request, so
    ;; hot-added tenants are served without a restart
    (hclo:register-handler host "/" (fhir-handler pool))
    (unless (zerop (hclo:listen-on server address port))
      (error "could not listen on ~a:~d" address port))
    (format t "~&FHIRAbend listening on http://~a:~d (~{~a~^, ~})~%"
            address port
            (loop for tenant being the hash-values of *tenants*
                  collect (tenant-prefix tenant)))
    (sb-thread:make-thread (lambda () (hclo:run server))
                           :name "fhirabend-evloop")))

(defun main ()
  (setf *db-spec* (%db-spec-from-environment))
  (when (uiop:getenv "FHIRABEND_VALIDATE_WRITES")
    (setf *validate-writes* t))
  (when (uiop:getenv "FHIRABEND_NO_PROFILE_VALIDATION")
    (setf *validate-profiles* nil))
  ;; without invariants the compiled validators skip the FHIRPath
  ;; constraint checks
  (when (uiop:getenv "FHIRABEND_NO_INVARIANTS")
    (setf *validator-invariants* nil))
  ;; FHIRABEND_RBAC makes access tokens required
  (when (uiop:getenv "FHIRABEND_RBAC")
    (setf *rbac* t))
  ;; GET /metrics is open unless FHIRABEND_METRICS_TOKEN is set
  (let ((token (uiop:getenv "FHIRABEND_METRICS_TOKEN")))
    (when (and token (plusp (length token)))
      (setf *metrics-token* token)))
  ;; the total mode of a search that names no _total
  (let ((total (uiop:getenv "FHIRABEND_SEARCH_DEFAULT_TOTAL")))
    (when total
      (unless (member total '("none" "estimate" "accurate")
                      :test #'equal)
        (error "FHIRABEND_SEARCH_DEFAULT_TOTAL is ~a, not none, ~
                estimate or accurate" total))
      (setf *search-default-total* total)))
  ;; compile every served tenant's validators in the background at
  ;; wiring, unless FHIRABEND_NO_COMPILE_TENANTS is set
  (setf *compile-tenants*
        (not (uiop:getenv "FHIRABEND_NO_COMPILE_TENANTS")))
  ;; the one argument: write every tenant's validator code cache and
  ;; exit; after the settings above, which decide the code
  (when (member "compile-tenants" (rest sb-ext:*posix-argv*) :test #'equal)
    (compile-tenants)
    (uiop:quit 0))
  (let ((gate-stats (uiop:getenv "FHIRABEND_GATE_STATS")))
    (when gate-stats
      (let ((interval (or (ignore-errors
                           (let ((n (parse-integer gate-stats)))
                             (and (plusp n) n)))
                          30)))
        (sb-thread:make-thread
         (lambda ()
           (loop (sleep interval)
                 (report-gate-stats *standard-output*)
                 (report-workflow-stats *standard-output*)))
         :name "fhirabend-gate-stats"))))
  (sb-thread:join-thread
   (start :port (or (and (uiop:getenv "FHIRABEND_PORT")
                         (parse-integer (uiop:getenv "FHIRABEND_PORT")))
                    *http-port*)
          :address (or (uiop:getenv "FHIRABEND_ADDRESS")
                       *http-address*)
          :workers (or (and (uiop:getenv "FHIRABEND_WORKERS")
                            (max 1 (parse-integer
                                    (uiop:getenv "FHIRABEND_WORKERS"))))
                       4))))
