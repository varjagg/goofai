(in-package #:goofai)

;; Two passes. Keep the prose on disk and a compact directory of triples in
;; memory. Only the neighborhood used for a conversation enters the reasoner.
(defstruct catalog file (label "Simple Wikipedia") (titles (table)) (out (table)) (in (table))
  (redirects (table)) (senses (table)) lexicon)

;; Keep the editions independent. Page IDs, redirects and quotations are local
;; to one edition. Only ground facts share an identity in the dialogue graph.
(defstruct (overlay (:include catalog)) layers)

(defun editions (cat)
  (cond ((overlay-p cat) (overlay-layers cat)) (cat (list cat))))

(defun source-edition (cat source)
  (let ((layers (editions cat)))
    (if (fourth source)
        (find (fourth source) layers :key #'catalog-label :test #'equal)
        (first layers))))

(defun wiki-source (leaf title &optional original-fact)
  (list :wiki title original-fact (catalog-label leaf)))

(defun description-source (leaf title line &rest flags)
  (list* :description title line (catalog-label leaf) flags))

(defun interleave (groups)
  (loop while (some #'identity groups)
        append (loop for group in groups when group collect (car group))
        do (setf groups (mapcar #'cdr groups))))

(defun wiki-label (path)
  (if (uiop:string-prefix-p "simplewiki" (string-downcase (file-namestring path)))
      "Simple Wikipedia" "English Wikipedia"))

(defun cache-name (input limit type)
  (with-open-file (s input :element-type '(unsigned-byte 8))
    (merge-pathnames
     (format nil ".goofai/~D-~D-~A.~A" (file-write-date s) (file-length s) (or limit "all") type)
     (asdf:system-source-directory :goofai))))

(defun cached-file (target writer &rest dependencies)
  (or (and (probe-file target)
           (every (lambda (f) (<= (file-write-date f) (file-write-date target))) dependencies)
           target)
      (let ((part (pathname (concatenate 'string (namestring target) ".part"))))
        (ensure-directories-exist part)
        (with-open-file (out part :direction :output :if-exists :supersede :external-format :utf-8)
          (funcall writer out))
        (uiop:rename-file-overwriting-target part target)
        target)))

(defun lead-file (input limit)
  (cached-file (cache-name input limit "leads")
    (lambda (out)
      (let ((n 0))
        (format *error-output* "~&Extracting article leads from ~A~%" input)
        (map-wiki (lambda (title lead)
                    (format out "~A~C~A~%" title #\Tab lead)
                    (when (zerop (mod (incf n) 25000))
                      (format *error-output* "~&~:D leads~%" n)))
                  input :limit limit
                  :metadata (lambda (field title value)
                              (unless (or (find #\Tab value) (find #\Newline value))
                                (format out "~C~A~C~A~C~A~%" #\Tab field #\Tab title #\Tab value))))
        (format *error-output* "~&~:D leads extracted.~%" n)))
    (asdf:system-relative-pathname :goofai "wiki.lisp")))

(defun index-file (input limit leads)
  (cached-file (cache-name input limit "facts")
    (lambda (out)
      (format *error-output* "~&Indexing definitions and relations...~%")
      (with-open-file (in leads :external-format :utf-8)
        (loop for pos = (file-position in) for line = (read-line in nil)
              while line for tab = (position #\Tab line) for title = (subseq line 0 tab)
              if (zerop tab) do (write-line line out)
              else do (format out "~D~C~A" pos #\Tab title)
                 (dolist (fact (lead-facts title (subseq line (1+ tab))))
                   (dolist (term fact) (write-char #\Tab out) (write-string term out)))
                 (terpri out))))
    leads (asdf:system-relative-pathname :goofai "text.lisp")))

(defun simplewiki-dump ()
  (merge-pathnames "datasets/simplewiki.xml.bz2" (user-homedir-pathname)))

(defun opencyc-dump ()
  (probe-file (merge-pathnames "datasets/opencyc-2012-05-10-readable.owl.gz"
                               (user-homedir-pathname))))

(defun simplewiki-archive ()
  (asdf:system-relative-pathname :goofai ".goofai/simplewiki.sqlite"))

(defun english-archive ()
  (probe-file (merge-pathnames "datasets/enwiki/enwiki.sqlite" (user-homedir-pathname))))

(defun default-database (input limit)
  (when (and (null limit) (member (pathname-type input) '("xml" "bz2") :test #'string-equal))
    (cond ((equal (pathname input) (simplewiki-dump)) (simplewiki-archive))
          ((uiop:string-prefix-p "simplewiki" (file-namestring input)) (cache-name input nil "sqlite"))
          ((uiop:string-prefix-p "enwiki" (file-namestring input)) (make-pathname :type "sqlite" :defaults input)))))

(defun open-catalog (&key (input (simplewiki-dump)) limit (database (default-database input limit))
                          (ontology :auto) (english (and (equal database (simplewiki-archive))
                                                         (english-archive))))
  "Use SQLite for full Wikipedia dumps. :ONTOLOGY selects a readable OpenCyc file
for indexing. The default catalog also reads ~/datasets/enwiki/enwiki.sqlite
when present. :ENGLISH NIL disables that overlay. :DATABASE NIL reads only leads."
  (when database
    (unless (fboundp 'index-archive) (asdf:load-system "goofai/archive"))
    (unless (and (equal database (simplewiki-archive)) (probe-file database) (not (probe-file input)))
      (uiop:symbol-call :goofai :index-archive database input :limit limit :ontology ontology))
    (return-from open-catalog (uiop:symbol-call :goofai :open-archive database :english english)))
  (let* ((leads (lead-file input limit))
         (cat (make-catalog :file leads :label (wiki-label input))))
    (with-open-file (in (index-file input limit leads) :external-format :utf-8)
      (loop for line = (read-line in nil) while line do
        (destructuring-bind (pos title &rest fields) (uiop:split-string line :separator '(#\Tab))
          (cond ((and (equal pos "") (equal title "redirect"))
                 (destructuring-bind (from to) fields
                   (setf (gethash (string-downcase from) (catalog-redirects cat)) (string-downcase to)
                         fields nil)))
                ((and (equal pos "") (equal title "sense"))
                 (destructuring-bind (from to) fields
                   (push to (gethash (string-downcase from) (catalog-senses cat)))
                   (setf fields nil)))
                ((and (equal pos "") (equal title "demonym"))
                 (destructuring-bind (place word) fields
                   (setf title place fields (list "demonym of" (phrase word) (string-downcase place)))))
                (t (setf (gethash (string-downcase title) (catalog-titles cat))
                         (cons (parse-integer pos) title))))
          (loop for (p x y) on fields by #'cdddr
                for row = (cons (list p x y) title) do
                  (push row (gethash x (catalog-out cat)))
                  (push row (gethash y (catalog-in cat)))))))
    ;; Preserve dump order when an answer needs only a handful of examples.
    (dolist (index (list (catalog-out cat) (catalog-in cat)))
      (maphash (lambda (key rows) (setf (gethash key index) (nreverse rows))) index))
    cat))

(defmethod catalog-title (cat topic)
  (and cat (cdr (gethash topic (catalog-titles cat)))))
(defmethod catalog-link (cat topic)
  (and cat (gethash topic (catalog-redirects cat))))
(defmethod meanings (cat topic)
  (when cat (reverse (gethash topic (catalog-senses cat)))))
(defmethod catalog-count ((cat catalog)) (hash-table-count (catalog-titles cat)))
;; Text notebooks and older archives work without an ontology.
(defmethod ontology-count (cat) (declare (ignore cat)) nil)
(defmethod ontology-term (cat name) (declare (ignore cat name)) nil)
(defmethod ontology-rows (cat pattern limit &optional relation) (declare (ignore cat pattern limit relation)) nil)
(defmethod ontology-description (cat name) (declare (ignore cat name)) nil)
(defmethod page-xml ((cat catalog) title) (declare (ignore title)) nil)
(defmethod catalog-quote (cat title fact) (declare (ignore cat title fact)) nil)
(defmethod close-catalog (cat) (declare (ignore cat)) nil)
(defmethod known-types ((cat null)) nil)
(defmethod catalog-alternatives ((cat null) topic) (declare (ignore topic)) nil)

(defmethod article (cat topic &optional full)
  (declare (ignore full))
  (let ((entry (and cat (gethash topic (catalog-titles cat)))))
    (when entry
      (with-open-file (in (catalog-file cat) :external-format :utf-8)
        (file-position in (car entry))
        (let ((line (read-line in)))
          (values (subseq line (1+ (position #\Tab line))) (cdr entry)))))))

(defmethod catalog-rows (cat pattern &key limit kind)
  (declare (ignore limit kind))
  (destructuring-bind (p x y) pattern
    (declare (ignore p))
    (when cat
      (cond ((stringp x) (gethash x (catalog-out cat)))
            ((stringp y) (gethash y (catalog-in cat)))))))

(defmethod close-catalog ((cat overlay))
  (mapc #'close-catalog (editions cat)))

(defmethod catalog-count ((cat overlay))
  (let ((articles 0) (pages 0))
    (dolist (leaf (editions cat) (values articles pages))
      (multiple-value-bind (n m) (catalog-count leaf)
        (incf articles n) (incf pages m)))))

;; OpenCyc belongs to the base archive, with its mappings and term cache.
(defmethod ontology-count ((cat overlay)) (ontology-count (first (editions cat))))
(defmethod ontology-term ((cat overlay) name) (ontology-term (first (editions cat)) name))
(defmethod ontology-rows ((cat overlay) pattern limit &optional relation)
  (ontology-rows (first (editions cat)) pattern limit relation))
(defmethod ontology-description ((cat overlay) name)
  (ontology-description (first (editions cat)) name))

(defmethod catalog-title ((cat overlay) key)
  (loop for leaf in (editions cat) thereis (catalog-title leaf key)))
(defmethod catalog-link ((cat overlay) key)
  (loop for leaf in (editions cat) thereis (catalog-link leaf key)))
(defmethod page-xml ((cat overlay) title)
  (loop for leaf in (editions cat) thereis (page-xml leaf title)))
(defmethod article ((cat overlay) topic &optional full)
  (dolist (leaf (editions cat))
    (multiple-value-bind (text title) (article leaf topic full)
      (when text (return (values text title leaf))))))

(defun edition-items (cat reader &rest args)
  (remove-duplicates (interleave (loop for leaf in (editions cat) collect (apply reader leaf args)))
                     :test #'equal :from-end t))

(defmethod meanings ((cat overlay) key) (edition-items cat #'meanings key))
(defmethod known-types ((cat overlay)) (edition-items cat #'known-types))
(defmethod catalog-alternatives ((cat overlay) key)
  (edition-items cat #'catalog-alternatives key))

(defmethod catalog-rows ((cat overlay) pattern &key (limit 64) kind)
  (loop for row in (edition-items cat #'catalog-rows pattern :limit limit :kind kind)
        repeat limit collect row))

(defun wiki-rows (cat pattern &key (limit 64) kind)
  (interleave
   (loop for leaf in (editions cat)
         collect (loop for (fact . title) in (catalog-rows leaf pattern :limit limit :kind kind)
                       collect (cons fact (wiki-source leaf title))))))
