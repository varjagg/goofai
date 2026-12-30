(in-package #:goofai)

;; The SQLite catalog has the same query interface as the small in-memory
;; catalog. Text occupies separate pages so edge joins never read a long article.
(defstruct (archive (:include catalog)) db current ontology (terms (table)))

(defun archive-info (db)
  ;; The project rename left the on-disk schema unchanged.
  (destructuring-bind (version label) (first (sql db "SELECT version,label FROM info"))
    (values label (cond ((member version '("goofai-2" "tmpai-2") :test #'equal) t)
                        ((equal version "tmpai-1") nil)
                        (t (error "Unsupported goofai archive format ~S." version))))))

(defun open-archive (file &key english)
  "Open FILE for reading. Optionally overlay an English Wikipedia archive
on the Simple Wikipedia database. CLOSE-CATALOG closes both connections."
  (when english
    (let (base en result)
      (unwind-protect
           (progn
             (setf base (open-archive file) en (open-archive english))
             (unless (and (equal (catalog-label base) "Simple Wikipedia")
                          (equal (catalog-label en) "English Wikipedia"))
               (error "Expected Simple Wikipedia followed by English Wikipedia."))
             (setf result (make-overlay :layers (list base en)
                                        :label "Simple Wikipedia and English Wikipedia")))
        (unless result (close-catalog base) (close-catalog en)))
      (return-from open-archive result)))
  (let ((db (open-db file :read-only t)) cat)
    (unwind-protect
         (multiple-value-bind (label current) (archive-info db)
           (setf cat (make-archive :db db :file file :label label :current current
                                  :ontology (when (scalar db "SELECT 1 FROM sqlite_master WHERE name='cyc_source'")
                                              (parse-integer (scalar db "SELECT concepts FROM cyc_source"))))))
      (unless cat (close-db db)))))

(defmethod close-catalog ((cat archive)) (close-db (archive-db cat)))
(defmethod ontology-count ((cat archive)) (archive-ontology cat))
(defmethod catalog-count ((cat archive))
  (values-list (mapcar #'parse-integer
                       (first (sql (archive-db cat)
                                   "SELECT coalesce(sum(articles),0),coalesce(sum(pages),0) FROM source")))))
(defmethod catalog-title ((cat archive) key)
  (scalar (archive-db cat) "SELECT title FROM page WHERE key=? ORDER BY title=? DESC,id DESC LIMIT 1" key (initial key)))
(defmethod catalog-link ((cat archive) key)
  (let ((target (scalar (archive-db cat) "SELECT target FROM redirect WHERE key=?" key)))
    (when target (string-trim " " (substitute #\Space #\_ target)))))
(defmethod meanings ((cat archive) key)
  (when (archive-current cat)
    (mapcar #'first (sql (archive-db cat) "SELECT target FROM sense WHERE term=? ORDER BY rowid" key))))

(defmethod page-xml ((cat archive) title)
  "Return the complete source XML of a Simple Wikipedia page by exact title."
  (when (archive-current cat)
    (scalar (archive-db cat) "SELECT xml FROM wiki_page WHERE title=?" title)))

(defun page-lines (xml lists-only)
  ;; Render list entries on demand. They lack a grammatical subject and
  ;; should never be fed to the definition reader as assertions.
  (let* ((tag (search "<text" xml))
         (start (and tag (position #\> xml :start tag)))
         (end (and start (search "</text>" xml :start2 start))))
    (when end
      (with-input-from-string (in (wiki-prose (wiki-unescape (subseq xml (1+ start) end))))
        (let ((lines
                (loop for line = (read-line in nil) while line
                      for s = (when (or (ppcre:scan "^\\s*[*#]" line)
                                        (and (not lists-only) (ppcre:scan "^[^ =|:;!]" line)))
                                (wiki-paragraph (string-left-trim " *#" line)))
                      when (plusp (length s)) collect s)))
          (when lines (format nil "~{~A~^~%~}" lines)))))))

(defmethod article ((cat archive) topic &optional full)
  (destructuring-bind (&optional title lead body)
      (first (sql (archive-db cat)
                  (if full
                      "SELECT title,lead,body FROM page JOIN prose USING(id) WHERE key=? ORDER BY title=? DESC,id DESC LIMIT 1"
                      "SELECT title,lead FROM page JOIN prose USING(id) WHERE key=? ORDER BY title=? DESC,id DESC LIMIT 1")
                  topic (initial topic)))
    (when (and (archive-current cat) (not (eq full :prose)) (or full (not title)))
      (cond (title
             (let* ((xml (page-xml cat title)) (items (and xml (page-lines xml t))))
               (when items (setf body (format nil "~A~%~A" body items)))))
            ((or full (not (meanings cat topic)))
             (destructuring-bind (&optional name xml)
                 (first (sql (archive-db cat)
                             "SELECT title,xml FROM wiki_page WHERE title=? COLLATE NOCASE
                              AND redirected=0 ORDER BY page_id DESC LIMIT 1" topic))
               (when xml (setf title name lead (page-lines xml nil)))))))
    (values (if (plusp (length body)) (format nil "~A~%~A" lead body) lead) title)))

(defmethod catalog-quote ((cat archive) title fact)
  ;; A title can recur across dump parts. Use the lead of the actual witness.
  (destructuring-bind (&optional quote lead)
      (first (apply #'sql (archive-db cat)
                    "SELECT quote,CASE WHEN quote IS NULL THEN lead END
                       FROM edge INDEXED BY outgoing JOIN page USING(id) JOIN prose USING(id)
                      WHERE title=? AND p=? AND x=? AND y=? ORDER BY page.id DESC LIMIT 1"
                    title fact))
    (or quote (and lead (lead-quote cat title fact lead)))))

(defmethod catalog-rows ((cat archive) pattern &key (limit 64) kind)
  ;; Construct only the shape of the query here. Every value is bound.
  (let (filters args)
    (loop for v in pattern for column in '("p" "x" "y")
          when (stringp v) do (push (concatenate 'string "e." column "=?") filters) (push v args))
    (when kind
      (push "EXISTS (SELECT 1 FROM edge k INDEXED BY outgoing WHERE k.x=e.x AND k.p='is' AND k.y=?)" filters)
      (push kind args))
    (when filters
      ;; In a ground query the subject usually has a handful of edges,
      ;; whereas a common object (such as "city") can have millions.
      (let* ((index (if (stringp (second pattern)) "outgoing" "incoming"))
             (query (format nil "SELECT e.p,e.x,e.y,title FROM edge e INDEXED BY ~A
                                 JOIN page USING(id) WHERE ~{~A~^ AND ~} LIMIT ?" index filters)))
        (loop for (p x y title) in (apply #'sql (archive-db cat) query (append args (list limit)))
              collect (cons (list p x y) title))))))

(defmethod title-prefix-p ((cat archive) prefix)
  (let ((key (scalar (archive-db cat) "SELECT key FROM page WHERE key>=? ORDER BY key LIMIT 1" prefix)))
    (and key (uiop:string-prefix-p prefix key))))

(defmethod catalog-alternatives ((cat archive) topic)
  (mapcar #'car (sql (archive-db cat) "SELECT title FROM page WHERE key>=? AND key<? LIMIT 5"
                     (concatenate 'string topic " (") (concatenate 'string topic " )"))))

(defmethod known-types ((cat archive))
  (mapcar #'car (sql (archive-db cat)
    "SELECT key FROM page WHERE EXISTS
       (SELECT 1 FROM edge WHERE y=page.key AND p='is' LIMIT 1 OFFSET 1) LIMIT 12")))

(defun prepare-archive (db label)
  (when (equal "0" (scalar db "SELECT count(*) FROM sqlite_master WHERE type='table'"))
    (sql db "BEGIN IMMEDIATE")
    (dolist (ddl '("CREATE TABLE info(version TEXT,label TEXT)"
                   "CREATE TABLE source(file TEXT PRIMARY KEY,bytes INTEGER,stamp INTEGER,
                                        pages INTEGER,articles INTEGER,done INTEGER)"
                   "CREATE TABLE page(id INTEGER PRIMARY KEY,key TEXT,title TEXT)"
                   "CREATE INDEX page_title ON page(title)"
                   "CREATE INDEX by_title ON page(key)"
                   "CREATE TABLE prose(id INTEGER PRIMARY KEY,lead TEXT,body TEXT)"
                   "CREATE TABLE redirect(key TEXT PRIMARY KEY,target TEXT) WITHOUT ROWID"
                   "CREATE TABLE sense(term TEXT,target TEXT)"
                   "CREATE INDEX by_term ON sense(term)"
                   "CREATE TABLE wiki_page(page_id INTEGER PRIMARY KEY,ns INTEGER,title TEXT,
                                           redirected INTEGER,xml TEXT)"
                   "CREATE INDEX raw_title ON wiki_page(title)"
                   "CREATE INDEX raw_lookup ON wiki_page(title COLLATE NOCASE)"
                   "CREATE TABLE edge(id INTEGER,p TEXT,x TEXT,y TEXT,quote TEXT)"
                   "CREATE INDEX outgoing ON edge(x,p)"
                   "CREATE INDEX has_frames ON edge(id) WHERE p='has'"
                   "CREATE INDEX incoming ON edge(y,p)"))
      (sql db ddl))
    (sql db "INSERT INTO info VALUES('goofai-2',?)" label)
    (sql db "COMMIT"))
  (multiple-value-bind (stored-label current) (archive-info db)
    (unless (equal stored-label label) (error "Use a separate database for ~A." label))
    (unless current
      (error "This archive predates sense indexing. Read it with ./chat or index into a new file.")))
  (sql db "PRAGMA journal_mode=WAL")
  (sql db "PRAGMA cache_size=-65536"))

(defun archive-page (db title lead body names)
  (let* ((key (string-downcase title)) (topic (phrase title)) (plural (plural-noun topic))
         (seen (table))
         ;; The importer owns this connection. Read its rowid before the
         ;; next insert so SQLite versions before 3.35 work too.
         (id (progn (sql db "INSERT INTO page(key,title) VALUES(?,?)" key title)
                    (sqlite "last_insert_rowid" (db-handle db) :int64))))
    (sql db "INSERT INTO prose VALUES(?,?,?)" id lead body)
    (flet ((emit (fact &optional quote)
             (unless (gethash fact seen)
               (setf (gethash fact seen) t)
               (destructuring-bind (p x y) fact
                 (sql db "INSERT INTO edge VALUES(?,?,?,?,?)" id p x y quote)))))
      (dolist (word names) (emit (list "demonym of" (phrase word) key)))
      (mapc #'emit (lead-facts title lead))
      ;; The lead reader assumes the first sentence describes the page.
      ;; Require an explicit subject match before reusing it in the body.
      (dolist (s (ppcre:split "(?<=[.!?])\\s+|\\n+" body))
        (when (and (< 3 (length s) 1200)
                   (or (search topic s :test #'char-equal :end2 (min (length s) (+ 4 (length topic))))
                       (search plural s :test #'char-equal :end2 (min (length s) (+ 4 (length plural))))))
          (ppcre:register-groups-bind (name)
              ("^(.{1,160}?) (?:are|is|was|were|have|has|can|cannot|lives?|eats?|lays?|orbits?) " s)
            (when (or (equal topic (phrase name)) (equal plural (phrase name)))
              (dolist (fact (lead-facts title s)) (emit fact s)))))))))

(defun store-page (db xml)
  ;; Keep the original XML of every Simple Wikipedia page, even when there
  ;; is no prose to extract. Numeric IDs belong to MediaWiki, not the graph.
  (let ((start (search "<page>" xml)))
    (ppcre:register-groups-bind (title ns id)
        ("<title>([^<]+)</title>\\s*<ns>(-?\\d+)</ns>\\s*<id>(\\d+)</id>" xml)
      (sql db "INSERT INTO wiki_page VALUES(?,?,?,?,?)" id ns (wiki-unescape title)
           (if (search "<redirect " xml) 1 0)
           (concatenate 'string (subseq xml start) "</page>"))
      (return-from store-page))
    (error "Missing page title, namespace or ID near ~S." (subseq xml 0 (min 120 (length xml))))))

(defun index-part (db file batch limit)
  (let* ((name (file-namestring file)) (stamp (file-write-date file))
         (bytes (with-open-file (s file :element-type '(unsigned-byte 8)) (file-length s)))
         (row (first (sql db "SELECT bytes,stamp,pages,articles,done FROM source WHERE file=?" name)))
         (pages 0) (articles 0) names)
    (when row
      (unless (and (= bytes (parse-integer (first row))) (= stamp (parse-integer (second row))))
        (error "~A has changed. Start a new database for this snapshot." name))
      (setf pages (parse-integer (third row)) articles (parse-integer (fourth row)))
      (when (or (equal "1" (fifth row)) (and limit (>= articles limit))) (return-from index-part articles)))
    (format *error-output* "~&Reading ~A, skipping ~:D committed pages.~%" name pages)
    (labels ((checkpoint (done)
               (sql db "INSERT OR REPLACE INTO source VALUES(?,?,?,?,?,?)"
                    name bytes stamp pages articles (if done 1 0))
               (sql db "COMMIT")
               (format *error-output* "~&~A  ~:D page~:P, ~:D article~:P~:[~; (complete)~]~%"
                       name pages articles done))
             (metadata (field from to)
               (cond ((equal field "redirect")
                      (sql db "INSERT OR REPLACE INTO redirect VALUES(?,?)"
                           (string-downcase from) (string-downcase to)))
                     ((equal field "sense")
                      (sql db "INSERT INTO sense VALUES(?,?)" (string-downcase from) to))
                     ((equal field "demonym") (push to names))))
             (accept (title lead body)
               (archive-page db title lead body names)
               (incf articles))
             (progress (n)
               (setf names nil pages n)
               (when (zerop (mod n batch)) (checkpoint nil) (sql db "BEGIN IMMEDIATE"))))
      (sql db "BEGIN IMMEDIATE")
      (map-wiki #'accept file :full-text t :skip-pages pages :limit (and limit (- limit articles))
                :raw-page (when (equal (wiki-label file) "Simple Wikipedia")
                            (lambda (xml) (store-page db xml)))
                :metadata #'metadata :progress #'progress)
      (when (zerop pages) (error "No complete XML pages found in ~A." name))
      (checkpoint (or (null limit) (< articles limit)))
      articles)))

(declaim (ftype function prepare-foundation))

(defun index-archive (database inputs &key (batch 5000) limit (ontology :auto))
  "Index one file or a list of current-revision Wikipedia XML shards.
LIMIT is an optional article ceiling per file. Rerunning without it continues.
ONTOLOGY selects a readable OpenCyc export. :AUTO looks for it for Simple Wikipedia."
  (check-type batch (integer 1 *))
  (check-type limit (or null (integer 1 *)))
  (let* ((files (mapcar #'truename (uiop:ensure-list inputs)))
         (label (and files (wiki-label (car files)))))
    (unless (and files (every (lambda (f) (equal label (wiki-label f))) files))
      (error "Supply at least one XML file, all from the same Wikipedia edition."))
    (when (eq ontology :auto)
      (setf ontology (and (equal label "Simple Wikipedia") (opencyc-dump))))
    (ensure-directories-exist database)
    (let ((db (open-db database)))
      (unwind-protect
           (progn (prepare-archive db label)
                  (prog1 (loop for f in files sum (index-part db f batch limit))
                    (when ontology (prepare-foundation db (truename ontology)))))
        ;; Closing an interrupted writer rolls back only its open batch.
        (close-db db)))))

(defun merge-part (db file)
  ;; One completed XML shard per worker database. Publish all its tables
  ;; and the matching source checkpoint in one transaction.
  (sql db "ATTACH DATABASE ? AS part" (namestring (truename file)))
  (unless (and (scalar db "SELECT 1 FROM part.info WHERE version='goofai-2' AND label='English Wikipedia'")
               (equal "1" (scalar db "SELECT count(*) FROM part.source"))
               (scalar db "SELECT 1 FROM part.source WHERE done=1"))
    (error "~A must contain one complete English Wikipedia part." file))
  (sql db "BEGIN IMMEDIATE")
  (cond ((scalar db "SELECT 1 FROM main.source JOIN part.source USING(file,bytes,stamp,pages,articles,done)"))
        ((scalar db "SELECT 1 FROM main.source JOIN part.source USING(file)")
         (error "A different or partial copy of ~A is already present." file))
        (t
         (let ((offset (parse-integer (scalar db "SELECT coalesce(max(id),0) FROM main.page"))))
           (sql db "INSERT INTO main.page SELECT id+?,key,title FROM part.page" offset)
           (sql db "INSERT INTO main.prose SELECT id+?,lead,body FROM part.prose" offset)
           (sql db "INSERT INTO main.edge SELECT id+?,p,x,y,quote FROM part.edge" offset))
         (sql db "INSERT OR REPLACE INTO main.redirect SELECT * FROM part.redirect")
         (sql db "INSERT INTO main.sense SELECT * FROM part.sense")
         (sql db "INSERT INTO main.source SELECT * FROM part.source")))
  (sql db "COMMIT")
  (sql db "DETACH DATABASE part"))

(defun merge-archives (database parts)
  (ensure-directories-exist database)
  (let ((db (open-db database)))
    (unwind-protect
         (progn
           (prepare-archive db "English Wikipedia")
           (sql db "PRAGMA cache_size=-1048576")
           (dolist (file parts)
             (merge-part db file)
             (format t "~&Merged ~A.~%" file)))
      (close-db db))))
