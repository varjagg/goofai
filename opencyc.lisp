(in-package #:goofai)

;; OpenCyc's readable OWL export has one top-level node per indented block.
;; Keep each block intact, including restrictions and external mappings. Only
;; immediate resource properties are edges of the enclosing subject.
(defun map-opencyc (function file)
  (let ((proc (uiop:launch-program '("gzip" "-dcf") :input file
                                   :output :stream :external-format :utf-8))
        complete)
    (unwind-protect
         (loop with in = (uiop:process-info-output proc)
               for line = (read-line in nil) while line do
                 (when (equal line "</rdf:RDF>") (setf complete t))
                 (ppcre:register-groups-bind (kind id)
                     ("^    <([^ >]+) rdf:about=\"([^\"]*)\">$" line)
                   (let ((end (format nil "    </~A>" kind)))
                     (funcall function kind (wiki-unescape id)
                              (with-output-to-string (out)
                                (write-line line out)
                                (loop for s = (read-line in) do (write-line s out)
                                      until (equal s end))))))
               finally (unless complete (error "Incomplete OpenCyc export ~A" file)))
      (uiop:close-streams proc)
      (let ((status (uiop:wait-process proc)))
        (when (and complete (not (zerop status)))
          (error "gzip failed on ~A (exit ~A)" file status))))))

(defun cyc-text (s)
  (when (uiop:string-prefix-p "<![CDATA[" s)
    (setf s (ppcre:regex-replace-all "</?[a-zA-Z][^<>]*>" (subseq s 9 (- (length s) 3)) "")))
  (string-trim " " (ppcre:regex-replace-all "\\s+" (wiki-unescape s) " ")))

(defun store-cyc-node (db kind id xml)
  (let (label comment external names)
    (flet ((name (text origin)
             (when (plusp (length text))
               (pushnew (cons (string-downcase text) origin) names :test #'equal)))
           (edge (p y) (sql db "INSERT INTO cyc_edge VALUES(?,?,?)" id p y)))
      (ppcre:do-register-groups (tag raw)
          ("(?ms)^        <(rdfs:label|prettyString|cycAnnot:label|cycAnnot:externalID|wikipediaArticleName_Canonical|rdfs:comment)(?: xml:lang=\"en\")?>(.*?)</\\1>" xml)
        (let ((s (cyc-text raw)))
          (cond ((equal tag "rdfs:label") (name (setf label s) "label"))
                ((equal tag "rdfs:comment") (setf comment s))
                ((equal tag "cycAnnot:externalID") (setf external s))
                ((equal tag "cycAnnot:label") (name s "cyc"))
                ((equal tag "prettyString") (name s "pretty"))
                (t (name (substitute #\Space #\_ s) "wiki")))))
      (sql db "INSERT INTO cyc_term VALUES(?,?,?,?,?,?)" id kind
           (if (equal label "") id label) comment external xml)
      (ppcre:do-register-groups (p y)
          ("(?m)^        <([^ >]+) rdf:resource=\"([^\"]+)\"/>" xml)
        (unless (and (equal p "owl:sameAs") (find #\: y))
          (edge p (wiki-unescape y))))
      (unless (member kind '("owl:Ontology" "owl:AnnotationProperty") :test #'equal)
        (unless (and label external) (error "Missing label or external ID for ~A" id))
        (name id "id")
        (dolist (entry names)
          (sql db "INSERT INTO cyc_name VALUES(?,?,?)" (car entry) id (cdr entry)))
        ;; <City rdf:about="..."> itself encodes an rdf:type assertion.
        (unless (find #\: kind) (edge "rdf:type" kind))
        t))))

(defun index-opencyc (db file)
  "Build the OpenCyc tables in the caller's transaction. Return the concept count."
  (dolist (stmt '("DROP TABLE IF EXISTS cyc_term" "DROP TABLE IF EXISTS cyc_name"
                  "DROP TABLE IF EXISTS cyc_edge"
                  "CREATE TABLE cyc_term(id TEXT PRIMARY KEY,kind TEXT,label TEXT,comment TEXT,external TEXT,xml TEXT)"
                  "CREATE TABLE cyc_name(key TEXT,id TEXT,origin TEXT)"
                  "CREATE TABLE cyc_edge(x TEXT,p TEXT,y TEXT)"))
    (sql db stmt))
  (let ((count 0))
    (map-opencyc (lambda (kind id xml)
                   (when (store-cyc-node db kind id xml) (incf count))) file)
    (when (zerop count) (error "No OpenCyc concepts in ~A" file))
    (dolist (stmt '("CREATE INDEX cyc_by_name ON cyc_name(key,id,origin)"
                    "CREATE INDEX cyc_by_id ON cyc_name(id,origin,key)"
                    "CREATE INDEX cyc_out ON cyc_edge(x,p,y)"
                    "CREATE INDEX cyc_in ON cyc_edge(y,p,x)"))
      (sql db stmt))
    count))
