(in-package #:goofai)

;; The English index is a bridge, not the ontology. Retain the RDF identifiers
;; at both ends of each edge, even when two resources have the same label.
(defun build-foundation (db)
  (dolist (s
           '("DROP TABLE IF EXISTS cyc_ref" "DROP TABLE IF EXISTS cyc_node"
             "DROP TABLE IF EXISTS cyc_relation"
             "CREATE TABLE cyc_node(id TEXT PRIMARY KEY, key TEXT, label TEXT, class INTEGER) WITHOUT ROWID"
             "INSERT INTO cyc_node SELECT id,NULL,label,kind='owl:Class' FROM cyc_term
               WHERE external IS NOT NULL AND kind NOT IN ('owl:ObjectProperty','owl:DatatypeProperty')
                 AND kind NOT LIKE '%Predicate' AND kind NOT LIKE '%Function' AND kind NOT LIKE '%Synset'"
             "CREATE TABLE cyc_ref(key TEXT PRIMARY KEY,id TEXT) WITHOUT ROWID"
             ;; Prefer a documented class label over a nickname. An explicit
             ;; Wikipedia mapping or Cyc identifier can distinguish homonyms.
             ;; Ties at the strongest available level remain unbound.
             "INSERT INTO cyc_ref
                WITH names AS (
                  SELECT n.key,n.id,c.class,max(origin='label') AS label,max(origin='wiki') AS wiki,
                         max(origin='id') AS ident,max(origin='pretty') AS pretty
                  FROM cyc_name n JOIN cyc_node c USING(id) GROUP BY n.key,n.id),
                tiers AS (
                  SELECT key,id,dense_rank() OVER (PARTITION BY key ORDER BY
                    CASE WHEN label AND wiki THEN 1 WHEN label AND ident AND class THEN 2
                         WHEN label AND class THEN 3 WHEN label AND ident THEN 4
                         WHEN label THEN 5 WHEN wiki THEN 6 WHEN pretty AND class THEN 7
                         WHEN pretty THEN 8 ELSE 9 END) AS tier FROM names)
                SELECT key,min(id) FROM tiers WHERE tier=1 GROUP BY key HAVING count(*)=1"
             ;; When names collide, a Wikipedia classification can identify
             ;; the intended entity. For example, Oslo is the city, while
             ;; another resource named Oslo describes a province.
             "CREATE TEMP TABLE ambiguous AS SELECT key FROM cyc_name
                 GROUP BY key HAVING count(DISTINCT id)>1"
             "INSERT OR REPLACE INTO cyc_ref
                WITH supported AS (
                  SELECT DISTINCT n.key,n.id
                  FROM ambiguous a JOIN cyc_name n ON n.key=a.key
                  JOIN cyc_node c ON c.id=n.id
                  JOIN edge w INDEXED BY outgoing ON w.x=a.key AND w.p='is'
                  JOIN cyc_ref t ON t.key=w.y
                  JOIN cyc_edge e ON e.x=n.id AND e.p=CASE c.class WHEN 1 THEN 'rdfs:subClassOf' ELSE 'rdf:type' END
                  WHERE e.y=t.id OR EXISTS
                    (SELECT 1 FROM cyc_edge s WHERE s.x=e.y AND s.p='rdfs:subClassOf' AND s.y=t.id))
                SELECT key,min(id) FROM supported GROUP BY key HAVING count(*)=1"
             "DROP TABLE temp.ambiguous"
             ;; Give every node a key that resolves back to exactly that node.
             "UPDATE cyc_node AS c SET key=coalesce((
                SELECT n.key FROM cyc_name n JOIN cyc_ref r ON n.key=r.key AND n.id=r.id
                 WHERE n.id=c.id ORDER BY CASE origin WHEN 'label' THEN 1 WHEN 'wiki' THEN 2
                     WHEN 'pretty' THEN 3 WHEN 'id' THEN 4 ELSE 5 END,length(n.key),n.key LIMIT 1),
                  'cyc:'||c.id)"
             "INSERT INTO cyc_ref SELECT key,id FROM cyc_node WHERE key LIKE 'cyc:%'"
             "CREATE TABLE cyc_relation(x TEXT,p TEXT,y TEXT,rel TEXT,PRIMARY KEY(x,p,y)) WITHOUT ROWID"
             ;; A class's rdf:type describes the class itself. Its members
             ;; inherit only superclass edges, never these metaclasses.
             "INSERT OR IGNORE INTO cyc_relation
                SELECT e.x,CASE e.p WHEN 'owl:disjointWith' THEN '!is' ELSE 'is' END,e.y,e.p
                FROM cyc_edge e JOIN cyc_node a ON a.id=e.x JOIN cyc_node b ON b.id=e.y
                WHERE b.class AND e.x<>e.y AND
                  ((a.class AND e.p IN ('rdfs:subClassOf','owl:disjointWith','owl:equivalentClass'))
                   OR (NOT a.class AND e.p='rdf:type'))"
             "INSERT OR IGNORE INTO cyc_relation SELECT y,p,x,rel FROM cyc_relation
                 WHERE rel IN ('owl:disjointWith','owl:equivalentClass')"
             "CREATE INDEX cyc_reverse ON cyc_relation(y,p,x)"))
    (sql db s)))

(defun prepare-foundation (db file)
  (let ((stamp (file-write-date file)) (name (file-namestring file))
        (bytes (with-open-file (in file :element-type '(unsigned-byte 8)) (file-length in))))
    (sql db "BEGIN IMMEDIATE")
    (sql db "CREATE TABLE IF NOT EXISTS cyc_source(file TEXT,stamp INTEGER,bytes INTEGER,concepts INTEGER)")
    (sql db "CREATE TABLE IF NOT EXISTS cyc_link_state(pages INTEGER)")
    (unless (scalar db "SELECT 1 FROM cyc_source WHERE file=? AND stamp=? AND bytes=?" name stamp bytes)
      (format *error-output* "~&Reading ~A~%" file)
      (let ((count (index-opencyc db file)))
        (sql db "DELETE FROM cyc_link_state")
        (sql db "DELETE FROM cyc_source")
        (sql db "INSERT INTO cyc_source VALUES(?,?,?,?)" name stamp bytes count)))
    ;; A resumed Wikipedia import can supply new evidence for homonyms.
    (unless (scalar db "SELECT 1 FROM cyc_link_state WHERE pages=(SELECT sum(pages) FROM source)")
      (format *error-output* "~&Linking ~:D OpenCyc concepts.~%"
              (parse-integer (scalar db "SELECT concepts FROM cyc_source")))
      (build-foundation db)
      (sql db "DELETE FROM cyc_link_state")
      (sql db "INSERT INTO cyc_link_state SELECT sum(pages) FROM source"))
    (sql db "COMMIT")))

(defmethod ontology-term ((cat archive) key)
  ;; Cache lookup by spelling, including failed lookups during parsing.
  (when (and (archive-ontology cat) (stringp key))
    (let ((cache (archive-terms cat)))
      (multiple-value-bind (row found) (gethash key cache)
        (if found row
            (setf (gethash key cache)
                  (first (sql (archive-db cat)
                         "SELECT n.id,n.key,n.label,n.class,
                                 EXISTS(SELECT 1 FROM cyc_edge WHERE x=n.id AND p='rdf:type'
                                         AND y='SecondOrderCollection')
                            FROM cyc_ref r JOIN cyc_node n USING(id)
                            WHERE r.key=?" key))))))))

;; Follow the range of object properties through subtyping. Match the
;; predicate's label to the name of its range, then index senses by RDF id.
(defparameter *feature-ranges*
  "WITH RECURSIVE axis(id,k,pred) AS (
     SELECT DISTINCT r.y,n.key,r.x FROM cyc_edge d
       JOIN cyc_edge r ON r.x=d.x AND r.p='rdfs:range'
       JOIN cyc_term t ON t.id=r.x AND t.kind='owl:ObjectProperty'
       JOIN cyc_name n ON n.id=r.y AND n.origin IN ('label','pretty')
       WHERE d.p='rdfs:domain' AND d.y IN ('PartiallyTangible','SpatialThing','SpatialThing_Localized','Individual','Thing')
         AND n.key NOT LIKE '% feature' AND n.key NOT LIKE '%s of %'
         AND trim(lower(substr(t.label,1,instr(t.label||' (',' (')-1))) IN
           (n.key, n.key||' of object','object has '||n.key,'object emits '||n.key,n.key||' of thing')),
   family(root,id) AS (SELECT id,id FROM axis UNION SELECT root,s.x FROM family
                         JOIN cyc_edge s ON s.y=id AND s.p='rdfs:subClassOf') ")

(defmethod seed-ranges ((cat archive) lex)
  (when (archive-ontology cat)
    (flet ((ranges (query) (sql (archive-db cat) (concatenate 'string *feature-ranges* query))))
      (loop for (p id pred alias) in
        (ranges "SELECT k,a.id,pred,n.key FROM axis a JOIN cyc_name n ON n.id=a.id
                   WHERE n.origin IN ('label','pretty')")
        when (and (equal p (singular p)) (feature-noun-p alias))
          do (add-axis lex p (list :range pred id) (list alias)))
      (loop for (p id word) in
        (ranges "SELECT a.k,v.x,n.key FROM axis a JOIN family f ON f.root=a.id
                  CROSS JOIN cyc_edge v ON v.y=f.id AND v.p='rdf:type'
                  CROSS JOIN cyc_name n ON n.id=v.x AND n.origin IN ('label','pretty')
                  ORDER BY a.k,v.x,lower(v.x) LIKE n.key||'%' DESC,length(n.key),n.key")
        when (and (axis-name lex p) (feature-noun-p word)
                  (not (ppcre:scan "(?:ly|ness|nesses| thing|sized thing)$|^(?:even|more|most)\\b" word)))
          do (let ((form (second (assoc p (gethash id (lexicon-ids lex)) :test #'equal))))
               ;; Keep descriptive phrases intact. Some named points have
               ;; several quite different conventional descriptions.
               (add-word lex p word id (if (or (null form) (find #\Space word)) word form)))))))

(defmethod seed-frames ((cat archive) lex)
  ;; Use the partial index on English dumps. Bound the work on older
  ;; unindexed English archives even if very few phrases match.
  (let* ((db (archive-db cat))
         (indexed (scalar db "SELECT 1 FROM sqlite_master WHERE type='index' AND name='has_frames'"))
         (legacy (and (not indexed) (equal (catalog-label cat) "English Wikipedia"))))
    (loop for (x v field title) in
      (sql db (format nil
               "SELECT e.x,substr(y,1,instr(y,' ')-1),substr(y,instr(y,' ')+1),title
                  FROM edge e ~:[~;INDEXED BY has_frames~] JOIN page USING(id)
                 WHERE ~:[~;e.rowid<=500000 AND ~]p='has' AND y LIKE '% %' AND y NOT LIKE '% % %'
                   AND y NOT LIKE '%s' LIMIT 24000" indexed legacy))
      when (and (feature-noun-p v) (feature-noun-p field))
        do (seed-frame cat lex title x v field))))

;; A cold read of the English definitions takes thousands of disk seeks.
;; Save only the shared vocabulary, never the user's dialogue or guesses.
(defun vocabulary-tables (lex)
  (list (lexicon-names lex) (lexicon-words lex) (lexicon-ids lex)
        (lexicon-evidence lex) (lexicon-frames lex) (lexicon-references lex)))

(defun vocabulary-version (cat)
  (list (mapcar #'file-write-date (directory (asdf:system-relative-pathname :goofai "*.lisp")))
        (loop for leaf in (editions cat) for file = (truename (catalog-file leaf))
              collect (list (namestring file) (file-write-date file)
                            (multiple-value-list (catalog-count leaf)) (ontology-count leaf)))))

(defmethod learn-lexicon :around ((cat overlay))
  (unless (every #'archive-p (editions cat)) (return-from learn-lexicon (call-next-method)))
  (let ((path (asdf:system-relative-pathname :goofai ".goofai/vocabulary.sexp"))
        (version (vocabulary-version cat)))
    (or (ignore-errors
          (with-open-file (in path :external-format :utf-8)
            (with-standard-io-syntax
              (let ((*read-eval* nil) (lex (make-lexicon)))
                (when (equal version (read in))
                  (dolist (table (vocabulary-tables lex) lex)
                    (loop repeat (read in) for (key . values) = (read in)
                          do (setf (gethash key table) values))))))))
        (let ((lex (call-next-method)))
          ;; A read-only checkout can always use the in-memory result.
          (ignore-errors
            (ensure-directories-exist path)
            (uiop:with-temporary-file (:stream out :pathname temp :external-format :utf-8
                                       :directory (uiop:pathname-directory-pathname path))
              (with-standard-io-syntax
                (print version out)
                (dolist (table (vocabulary-tables lex))
                  (print (hash-table-count table) out)
                  (maphash (lambda (k v) (print (cons k v) out)) table)))
              (finish-output out)
              (uiop:rename-file-overwriting-target temp path)))
          lex))))

(defmethod ontology-rows ((cat archive) pattern limit &optional predicate)
  (destructuring-bind (p x y) pattern
    (when (and (archive-ontology cat) (or (keywordp p) (member p '("is" "!is") :test #'equal))
               (or (stringp x) (stringp y)))
      (let ((a (first (ontology-term cat x))) (b (first (ontology-term cat y)))
            (relation (if (keywordp p) "is" p)) (db (archive-db cat)))
        (unless (or (and (stringp x) (null a)) (and (stringp y) (null b)))
          (loop for (left pred right name) in
            (cond ((and a b)
                   (sql db "SELECT x,rel,y,NULL FROM cyc_relation WHERE x=? AND p=? AND y=?" a relation b))
                  (a (sql db "SELECT x,rel,y,n.key FROM cyc_relation r JOIN cyc_node n ON n.id=r.y
                               WHERE x=? AND p=? AND y NOT GLOB 'The_union_of_*'
                               ORDER BY length(n.label),n.label LIMIT ?" a relation limit))
                  (b (sql db "SELECT x,rel,y,n.key FROM cyc_relation r JOIN cyc_node n ON n.id=r.x
                               WHERE y=? AND p=? AND (? IS NULL OR rel=?) LIMIT ?"
                          b relation predicate predicate limit)))
            collect (cons (list relation (if a x name) (if b y name))
                          (list :cyc left pred right))))))))

(defmethod ontology-description ((cat archive) key)
  ;; A predicate or a function can have a definition even though it is
  ;; excluded from the class hierarchy.
  (when (archive-ontology cat)
    (let* ((db (archive-db cat))
           (id (or (first (ontology-term cat key))
                   (scalar db "SELECT min(id) FROM cyc_name WHERE key=? AND origin IN ('id','label','cyc')
                              GROUP BY key HAVING count(DISTINCT id)=1" key))))
      (when id
        (values-list (first (sql db "SELECT comment,id,label,kind FROM cyc_term WHERE id=?" id)))))))
