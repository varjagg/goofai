(in-package #:goofai)

(defstruct (dialogue (:conc-name dialog-))
  (world (make-world)) catalog topic support explanation (offset 0) (generics (table))
  (plurals (table)) (observations (table)))

(defun first-n (items n) (loop for x in items repeat n collect x))
(defun join (items)
  (if (cdr items) (format nil "~{~A~^, ~} and ~A" (butlast items) (car (last items))) (car items)))
(defun initial (s) (string-upcase s :end (min 1 (length s))))
(defun named (d x)
  (or (catalog-title (dialog-catalog d) x) (initial x)))

(defun display-term (d key)
  ;; Use the concept's label for internal keys, preserving the user's aliases.
  (destructuring-bind (&optional id canonical label &rest flags) (ontology-term (dialog-catalog d) key)
    (declare (ignore id flags))
    (if (and label (equal key canonical)
             (or (string-equal key label) (find #\_ key) (not (search label key :test #'char-equal))))
        label key)))

(defparameter *number-forms*
  '(("person" . "people") ("man" . "men") ("woman" . "women") ("child" . "children")
    ("mouse" . "mice") ("goose" . "geese") ("foot" . "feet") ("tooth" . "teeth")))

(defun plural-noun (s)
  (or (cdr (assoc s *number-forms* :test #'equal))
      (ppcre:register-groups-bind (head tail) ("^(.+?) that is not an? (.+)$" s)
        (format nil "~A that are not ~A" (plural-noun head) (plural-noun tail)))
      (cond ((ppcre:scan "(?:fish|sheep|deer|species|people)$" s) s)
            ((ppcre:scan "[^aeiou]y$" s) (ppcre:regex-replace "y$" s "ies"))
            ((ppcre:scan "(?:[lr]f|[ai]fe)$" s) (ppcre:regex-replace "fe?$" s "ves"))
            (t (concatenate 'string s (if (ppcre:scan "(?:ch|sh|s|x|z)$" s) "es" "s"))))))

(defun noun-root (d key)
  (let ((to (catalog-link (dialog-catalog d) key)))
    (cond ((and to (or (equal key (plural-noun to))
                       (and (uiop:string-suffix-p to "o") (equal key (concatenate 'string to "es"))))) to)
          (t (singular key)))))

(defun other-number (word)
  (or (car (rassoc word *number-forms* :test #'equal))
      (if (equal word (singular word)) (plural-noun word) (singular word))))

(defun definition-alias-p (cat word target)
  ;; Check that the definition itself calls the subject by both names.
  (let ((lead (and (catalog-title cat target) (article cat target))))
    (when lead
      (ppcre:register-groups-bind (a b)
          ("(?i)^(.{1,80}?),? or (.{1,80}?),? (?:is|was|are|were) " lead)
        (or (and (equal word (phrase a)) (equal target (phrase b)))
            (and (equal word (phrase b)) (equal target (phrase a))))))))

(defun redirect (d word)
  ;; A topical redirect alone is insufficient evidence of synonymy.
  (let* ((cat (dialog-catalog d))
         (to (catalog-link cat word))
         (other (other-number word)))
    (when (and to (not (equal word to))
               (not (catalog-title cat word))
               (not (catalog-rows cat (list :p word :v) :limit 1)))
      (cond ((and (not (equal word other)) (equal to (catalog-link cat other)))
             (list "redirect" word to))
            ((definition-alias-p cat word to) (list "alias" word to))))))

(defun demonym-p (d word)
  (find "demonym of" (catalog-rows (dialog-catalog d) (list "demonym of" word :v) :limit 1)
        :key #'caar :test #'equal))

(defun people-name (d key)
  ;; Resolve “X people” only for a name attested as a demonym.
  (when (and (dialog-catalog d) (uiop:string-suffix-p key " people"))
    (let ((name (subseq key 0 (- (length key) 7))))
      (find-if (lambda (word) (demonym-p d word))
               (list (plural-noun name) name)))))

(defun known-p (d key)
  (let ((cat (dialog-catalog d)))
    (or (matches (dialog-world d) (list :p key :y))
        (matches (dialog-world d) (list "is" :x key))
        (catalog-title cat key)
        (catalog-rows cat (list :p key :y) :limit 1)
        (redirect d key)
        (meanings cat key)
        (ontology-term cat key))))

(defun subject-name (d s)
  ;; Prefer a literal title. A missing article is optional only when the
  ;; dump redirects the shorter name to that same title.
  (let* ((cat (dialog-catalog d)) (full (string-downcase s)) (key (phrase s))
         (to (catalog-link cat key)))
    (cond ((catalog-title cat full) full)
          ((and to (equal key (phrase to)) (catalog-title cat to)
                (not (catalog-title cat key))) to)
          (t key))))

(defun refer (d s)
  (let* ((key (subject-name d s)) (root (noun-root d key)))
    (when (ppcre:scan "(?i)^an? " s) (setf (gethash key (dialog-generics d)) t))
    (cond ((and (dialog-topic d) (member key '("it" "he" "she" "they" "that" "them") :test #'equal))
           (dialog-topic d))
          ((and (not (equal key root))
                (or (and (redirect d key) (redirect d root))
                    (let* ((cat (dialog-catalog d)) (term (ontology-term cat key)))
                      (and term (equal term (ontology-term cat root))
                           (not (catalog-title cat key)) (not (demonym-p d key))))))
           (setf (gethash root (dialog-generics d)) t)
           root)
          ((known-p d key) key)
          ((people-name d key))
          ((and (plusp (length root)) (known-p d root))
           (setf (gethash root (dialog-generics d)) t)
           root)
          (t key))))

(declaim (ftype function feature-rows feature-p feature-id-p property-value))

(defun recall (d pattern &optional (limit 12))
  ;; Copy only the relevant evidence into the dialogue's working graph.
  (let ((w (dialog-world d)) (cat (dialog-catalog d)))
    (loop for (fact . source) in (if (and (stringp (second pattern)) (feature-p d (first pattern)))
                                      (feature-rows d (first pattern) (second pattern))
                                      (append (catalog-rows cat pattern :limit limit)
                                              (ontology-rows cat pattern limit)))
          when (nth-value 1 (bind pattern fact nil))
            do (tell w fact (if (consp source) source (list :wiki source)))
               (when (zerop (decf limit)) (return)))
    (reverse (facts w pattern))))

(defun indefinite (s)
  (if (ppcre:scan "(?:^| )(?:people|children|men|women)$" s) s
      (format nil "~A ~A" (if (ppcre:scan "(?i)^(?:[aeio]|u(?!ni|se)|hour|honest)" s) "an" "a") s)))

(defun listed-modifier-p (cat sources word)
  ;; Coordinated modifiers take no article.
  (and (ppcre:scan "^[a-z-]+$" word)
       (not (equal "1" (fourth (ontology-term cat word))))
       (loop for (origin title) in sources
             thereis (and (eq origin :wiki)
                          (ppcre:scan (format nil "(?i)\\ban? (?:[a-z-]+, )*~A, [a-z-]+[ ,]" word)
                                      (or (article cat (string-downcase title)) ""))))))

(defun describe-relation (d fact &optional (plural (gethash (second fact) (dialog-plurals d))))
  (destructuring-bind (relation x y) fact
    (let* ((neg (negativep relation)) (p (if neg (subseq relation 1) relation))
           (refs (remove-if-not #'consp (gethash fact (sources (dialog-world d)))))
           (cyc (assoc :cyc refs))
           (name (cond ((keywordp x) (symbol-name x))
                       ((member p '("demonym of" "redirect" "alias" "sense") :test #'equal)
                        (format nil "“~A”" (named d x)))
                       ((and plural (or (equal p "is") (feature-p d p))) (initial plural))
                       ((and (equal x (dialog-topic d)) (not (gethash x (dialog-generics d)))) (named d x))
                       ((feature-p d p) (named d x))
                       ((and cyc (member (third cyc) '("rdfs:subClassOf" "owl:disjointWith") :test #'equal))
                        (initial (indefinite (display-term d (second (ontology-term (dialog-catalog d) x))))))
                       ((gethash x (dialog-generics d))
                        (initial (indefinite (if (demonym-p d x) (initial x) x))))
                       (t (named d x))))
           (obj (cond ((keywordp y) (symbol-name y)) (cyc (display-term d y)) (t y)))
           (proper (cond ((keywordp y) obj)
                         ((ppcre:scan "^(?:north|south|east|west) of " y)
                          (format nil "the ~A of ~A" (subseq y 0 (position #\Space y))
                                  (named d (subseq y (+ (search " of " y) 4)))))
                         ((ppcre:scan "^(?:united |netherlands$|philippines$|solar system$)| (?:hemisphere|peninsula)$" y)
                          (format nil "the ~A" (string-capitalize (named d y))))
                         (t (named d y)))))
      (when (and (feature-p d p) (not (and (stringp y) (property-value d y p))))
        (return-from describe-relation
          (format nil "The ~A of ~A is ~:[~;not ~]~A" p name neg obj)))
      (format nil "~A ~A" name
        (cond ((feature-p d p) (format nil "~A ~:[~;not ~]~A" (if plural "are" "is") neg y))
              ((equal p "is")
               (format nil "~A ~:[~;not ~]~A" (if plural "are" "is") neg
                       (cond ((keywordp y) obj)
                             ((or (scale-words y) (and cyc (feature-id-p d (fourth cyc)))
                                  (and (vocabulary (dialog-world d))
                                       (assoc fact (gethash y (lexicon-bare (vocabulary (dialog-world d))))
                                              :test #'equal))
                                  (listed-modifier-p (dialog-catalog d) refs y)) obj)
                             ((and plural (equal x (phrase x))
                                   (not (ppcre:scan "(?:group|nation|family)$" obj)))
                              (plural-noun obj))
                             (t (indefinite obj)))))
              ((equal p "demonym of") (format nil "is a demonym for ~A" proper))
              ((equal p "redirect") (format nil "redirects to “~A”" proper))
              ((equal p "alias") (format nil "is another name for “~A”" proper))
              ((equal p "sense") (format nil "can mean “~A”" obj))
              ((equal p "members are") (format nil "has ~A as members" (plural-noun obj)))
              ((equal p "denotes") (format nil "denotes ~A" (plural-noun obj)))
              ((equal p "can") (format nil "can~:[~;not~] ~A" neg obj))
              ((equal p "has") (format nil "~A ~A" (if neg "does not have" "has")
                        (if (or (find #\Space obj) (ppcre:scan "(?:s$|^(?:fur|hair|water|milk|blood|food|air|meat|teeth|feet|children|fish)$)" obj))
                            obj (indefinite obj))))
              ((equal p "former capital of") (format nil "was ~:[~;not ~]the capital of ~A" neg proper))
              ((equal p "born in") (format nil "was ~:[~;not ~]born in ~A" neg proper))
              ((equal p "live in") (format nil "~A ~A" (if neg "does not live in" "lives in") proper))
              ((or (equal p "in") (ppcre:scan " (?:of|than|in|by)$" p))
               (format nil "is ~:[~;not ~]~A~A ~A" neg
                       (cond ((equal p "capital of") "the ") ((equal p "member of") "a ") (t ""))
                       p proper))
              (neg (format nil "does not ~A ~A" p obj))
              (t (let ((end (or (position #\Space p) (length p))))
                   (format nil "~A~A~A ~A" (subseq p 0 end)
                           (if (ppcre:scan "(?:ch|sh|s|x|z)$" (subseq p 0 end)) "es" "s")
                           (subseq p end) obj))))))))

(defun sentences (d facts)
  (format nil "~{~A.~^ ~}" (mapcar (lambda (f) (describe-relation d f)) facts)))

(defun proof-sentences (d facts)
  ;; Earlier plural questions must not change the wording of later proofs.
  (format nil "~{~A.~^ ~}"
          (loop for f in facts
                collect (if (and (member (first f) '("is" "!is") :test #'equal)
                                 (equal "1" (fourth (ontology-term (dialog-catalog d) (second f)))))
                            (describe-relation d f nil)
                            (describe-relation d f)))))

(defun article-sentences (text)
  (ppcre:split "\\n+|(?<=[.!?]) +(?=[A-Z0-9\"“‘])" text))

(defun excerpt (text &optional d)
  ;; A short lead can end after a single sentence. Resume at the next one.
  (let* ((sentences (nthcdr (if d (dialog-offset d) 0) (article-sentences text)))
         (lines (loop for s in sentences
                      do (when d (incf (dialog-offset d)))
                      unless (ppcre:scan "(?:population|area|total) of(?: people| in |[.,])|(?:is|was) [,.]" s)
                        collect s into found
                      until (cdr found) finally (return found)))
         (piece (format nil "~{~A~^ ~}" lines)))
    (cond ((zerop (length piece)) nil)
          ((> (length piece) 540) (concatenate 'string (subseq piece 0 537) "..."))
          (t piece))))

(defun source-label (d)
  (if (dialog-catalog d) (catalog-label (dialog-catalog d)) "Wikipedia"))

(defun article-source (d title)
  (format nil "~A, “~A”" (source-label d) title))

(defun other-usage (d word)
  ;; Look for an explicit usage note in the other entries for the same word.
  (let ((cat (dialog-catalog d)) (prefix (concatenate 'string word " (")))
    (loop for title in (meanings cat word) for key = (string-downcase title)
          when (and (uiop:string-prefix-p prefix key) (catalog-title cat key)) do
            (loop for line in (article-sentences (article cat key)) repeat 3 do
              (ppcre:register-groups-bind (name meaning)
                  ("(?i)^(.+?) (?:may|can) (?:also )?(?:be used to )?(?:refer to|mean) (.+)$" line)
                (when (equal word (phrase name))
                  (return-from other-usage
                    (values meaning (format nil "~A — ~A" (article-source d title) line)))))))))

(defun lead-quote (cat title fact)
  (let ((lead (article cat (string-downcase title))))
    (when lead
      (multiple-value-bind (fs quotes) (lead-facts title lead)
        (let ((line (cdr (assoc fact (pairlis fs quotes) :test #'equal))))
          (if line (ppcre:regex-replace-all " +," line ",") (excerpt lead)))))))

(defun citation (d source fact)
  (cond ((atom source) "This was supplied directly.")
        ((eq (car source) :cyc)
         (destructuring-bind (tag left rel right) source
           (declare (ignore tag))
           (format nil "OpenCyc — ~A ~A ~A." left
                   (cond ((equal rel "rdf:type") "is an instance of")
                         ((equal rel "owl:disjointWith") "is disjoint with")
                         ((equal rel "owl:equivalentClass") "is equivalent to")
                         (t "is a subclass of")) right)))
        ((eq (car source) :description)
         (format nil "~A — ~A" (article-source d (second source)) (third source)))
        ((eq (car source) :wiki)
         (let* ((cat (dialog-catalog d)) (title (second source)) (fact (or (third source) fact))
                (ref (article-source d title)) (quote (catalog-quote cat title fact)))
           (cond (quote (format nil "~A — ~A" ref quote))
                 ((equal (first fact) "demonym of")
                  (format nil "~A lists “~A” as a demonym." ref (named d (second fact))))
                 (t (format nil "~A~@[ — ~A~]" ref (lead-quote cat title fact))))))
        ((eq (car source) :you) (format nil "You told me “~A”." (second source)))
        ((stringp (car source)) (format nil "From “~A” — ~A" (car source) (second source)))
        (t (format nil "I read “~A”." (second source)))))

(defun explain-answer (d)
  (let ((lines (loop for fact in (dialog-support d)
                     for sources = (gethash fact (sources (dialog-world d)))
                     if (equal (first fact) "sense")
                       collect (format nil "~A lists “~A” as one meaning."
                                       (article-source d (named d (second fact))) (named d (third fact)))
                     else if (equal (first fact) "alias")
                       collect (format nil "~A — ~A" (article-source d (named d (third fact)))
                                       (first (article-sentences (article (dialog-catalog d) (third fact)))))
                     else if (equal (first fact) "redirect")
                       collect (format nil "~A redirects “~A” and “~A” to “~A”." (source-label d)
                                       (named d (second fact)) (named d (other-number (second fact)))
                                       (named d (third fact)))
                     else append (loop for source in sources repeat 3 collect (citation d source fact)))))
    (if (or lines (dialog-explanation d))
        (format nil "~{~A~^~%~}" (remove-duplicates (remove nil (cons (dialog-explanation d) lines))
                                                   :key (lambda (s) (string-right-trim "." s))
                                                   :test #'equal :from-end t))
        "I don't have evidence for that answer.")))

(defun answer-facts (d facts &optional (limit 5))
  (let ((shown (first-n facts limit)))
    (setf (dialog-support d) shown)
    (if shown (sentences d shown) "I don't know.")))

(defmethod catalog-alternatives ((cat catalog) topic)
  (let ((prefix (concatenate 'string topic " (")))
    (loop for key being the hash-keys of (catalog-titles cat) using (hash-value entry)
          when (uiop:string-prefix-p prefix key) collect (cdr entry) into names
          until (= 5 (length names)) finally (return names))))

(defun lookup-article (d topic &optional full)
  ;; A redirect is enough to locate a page. It is not a class assertion.
  (setf (dialog-topic d) topic)
  (let ((cat (dialog-catalog d)) (key topic) seen)
    (loop for link = (catalog-link cat key) until (member key seen :test #'equal) do
      (when (or (not link) (catalog-title cat key) (demonym-p d key))
        (setf (dialog-topic d) key)
        (return (article cat key full)))
      (push key seen)
      (setf key (string-trim " " (substitute #\Space #\_ link))))))

(defun ontology-evidence (d rows)
  (loop for (fact . source) in rows do (tell (dialog-world d) fact source))
  (setf (dialog-support d) (mapcar #'car rows)))

(defun ontology-examples (d topic instances)
  (let* ((rows (ontology-rows (dialog-catalog d) (list "is" :x topic) 8
                              (if instances "rdf:type" "rdfs:subClassOf"))))
    (setf (dialog-topic d) topic)
    (ontology-evidence d rows)
    (if rows
        (format nil "OpenCyc lists ~A as ~A of “~A”."
                (join (loop for (f) in rows collect (display-term d (second f))))
                (if instances "instances" "subclasses") topic)
        "I found no direct matches in OpenCyc.")))

(defun ontology-answer (d topic)
  (multiple-value-bind (comment id label kind) (ontology-description (dialog-catalog d) topic)
    (when id
      (setf (dialog-topic d) topic
            (dialog-explanation d) (format nil "OpenCyc, ~A “~A” (~A)"
                                          (cond ((equal kind "owl:Class") "class")
                                                ((ontology-term (dialog-catalog d) topic) "individual")
                                                (t kind)) label id))
      (let ((parents (ontology-rows (dialog-catalog d) (list "is" topic :y) 5)))
        (ontology-evidence d parents)
        (format nil "~A~@[~%~A~]~@[~%~A~]" (dialog-explanation d)
                (when comment (excerpt comment))
                (when parents (format nil "~A ~A." (if (equal kind "owl:Class") "Broader classes include" "Types include")
                                      (join (loop for (f) in parents collect (display-term d (third f)))))))))))

(defun about (d topic &optional more)
  (unless more (setf (dialog-offset d) 0))
  (multiple-value-bind (lead title) (lookup-article d topic more)
    (let* ((fs (recall d (list :p topic :y)))
           (text (and lead (excerpt lead d)))
           (user (loop for f in fs when (assoc :you (remove-if-not #'consp (gethash f (sources (dialog-world d)))))
                       collect f)))
      (cond (text
             (setf (dialog-explanation d) (article-source d title))
             (format nil "~A~%— ~A~@[~%You added this. ~A~]" text (dialog-explanation d)
                     (when (and user (not more)) (answer-facts d user))))
            (more "That's all I have from the article.")
            (user (answer-facts d user))
            ((meanings (dialog-catalog d) topic)
             (setf (dialog-explanation d) (article-source d (named d topic)))
             (format nil "“~A” can mean ~A." (named d topic)
                     (join (first-n (meanings (dialog-catalog d) topic) 5))))
            ((ontology-answer d topic))
            (fs (answer-facts d fs))
            (t (let ((titles (catalog-alternatives (dialog-catalog d) topic)))
                 (if titles (format nil "Try a more specific title such as ~A." (join titles))
                     (format nil "I don't know about ~A yet." topic))))))))

(defun passage (d topic term &optional fallback)
  ;; Return an attributed passage for details the structured reader skipped.
  (multiple-value-bind (text title) (lookup-article d topic t)
    (when text
      (loop for line in (article-sentences text) for n from 1
            for pos = (search term line :test #'char-equal)
            when pos do
              (setf (dialog-explanation d) (article-source d title) (dialog-offset d) n)
              (let* ((start (max 0 (- pos 240))) (end (min (length line) (+ start 540))))
                (return-from passage
                  (format nil "~A — ~:[~;…~]~A~:[~;…~]" (dialog-explanation d)
                          (plusp start) (subseq line start end) (< end (length line)))))))
    (if fallback (about d topic) "I couldn't find that detail in the article.")))

(defun reverse-query (d p object &optional kind)
  ;; Intersect two indexed relations before bringing examples into the graph.
  (let* ((q (list p :x object)) (cat (dialog-catalog d)) (w (dialog-world d))
         (seen (table)) (names (loop for f in (facts w q) collect (second f))))
    ;; A locally supplied type can also satisfy the catalog join.
    (when kind
      (loop for (nil x) in (facts w (list "is" :x kind))
            when (recall d (list p x object) 1) do (push x names)))
    (loop for (f) in (append (catalog-rows cat q :limit 64 :kind kind)
                             (ontology-rows cat q 64))
          when (equal p (car f)) do (push (second f) names))
    (let ((hits (loop for x in (nreverse names)
                      when (and (not (gethash x seen)) (or (null kind) (recall d (list "is" x kind))))
                        collect (progn (setf (gethash x seen) t)
                                       (first (recall d (list p x object)))) into found
                      until (>= (length found) 8) finally (return found))))
      (setf (dialog-topic d) (if (and hits (null (cdr hits))) (second (car hits)) object))
      (cond ((null hits) "I don't know any matching examples.")
            ((and (not kind) (not (equal p "is"))) (answer-facts d hits))
            (t (setf (dialog-support d)
                     (loop for f in hits collect f when kind collect (list "is" (second f) kind)))
               (format nil "Examples include ~A." (join (mapcar (lambda (f) (named d (second f))) hits))))))))

(defun common-traits (d x y)
  (let ((left (recall d (list :p x :y))) (right (recall d (list :p y :y))) common)
    (loop for (p nil obj) in left for other = (list p y obj)
          when (member other right :test #'equal)
            do (push (list p x obj) common) (push other common))
    (if common (answer-facts d (nreverse common) 6) "I haven't found any shared properties.")))

(defmethod known-types ((cat catalog))
  (loop for key being the hash-keys of (catalog-in cat) using (hash-value rows)
        when (and (catalog-title cat key) (cdr rows)
                  (equal "is" (caar (first rows)))) collect key into types
        until (>= (length types) 12) finally (return types)))

(defun learn-neighborhood (d topic)
  ;; Add peers from the same category so discovery can form descriptions
  ;; even when the user has only named a single entity.
  (let ((w (dialog-world d)))
    (when (and (not topic) (zerop (hash-table-count (sources w))))
      (dolist (label (first-n (known-types (dialog-catalog d)) 4))
        (dolist (f (recall d (list "is" :x label) 8))
          (recall d (list :p (second f) :y) 6))))
    (when topic
      (setf (dialog-topic d) topic)
      (let* ((rows (recall d (list :p topic :y)))
             (labels (loop for (p nil y) in rows when (equal p "is") collect y)))
        (dolist (label (cons topic (first-n labels 3)))
          (dolist (f (first-n (recall d (list "is" :x label) 10) 10))
            (recall d (list :p (second f) :y) 6)))))
    (unless (laws w) (discover w))
    w))

(defun show-concepts (d topic)
  (let* ((w (learn-neighborhood d topic)) (cat (dialog-catalog d))
         (types (loop for (nil nil y) in (facts w '("is" :x :y)) collect y))
         (groups (loop for c in (concepts w)
                       when (and (or topic (every (lambda (f) (equal (car f) "is")) c))
                                 (or (null topic) (member topic (members w c) :test #'equal)
                                (find topic c :key #'third :test #'equal)))
                         collect c)))
    (when (and cat (not topic)) (setf types (append (known-types cat) types)))
    (let ((labels (if topic (mapcar #'third (facts w (list "is" topic :y)))
                      (first-n (remove-duplicates types :test #'equal :from-end t) 12))))
      (if (or labels groups)
          (with-output-to-string (out)
            (when labels
              (if topic
                  (progn
                    (setf (dialog-support d) (facts w (list "is" topic :y)))
                    (format out "I classify ~A as ~A." (named d topic) (join (mapcar #'indefinite labels))))
                  (format out "Some categories I know are ~A." (join labels))))
            (dolist (c (first-n groups 4))
              (let ((xs (first-n (members w c) 4)))
                (let ((names (join (mapcar (lambda (x) (named d x)) xs))))
                  (if (every (lambda (p) (and (equal (car p) "is") (eq (second p) :x))) c)
                      (format out "~&I grouped ~A together. Each is ~A." names
                              (join (mapcar (lambda (p) (indefinite (third p))) c)))
                      (format out "~&A group I found includes ~A. For example, ~A" names
                              (sentences d (subst (first xs) :x c)))))
                (dolist (x xs) (setf (dialog-support d) (append (dialog-support d) (subst x :x c)))))))
          "I haven't learned a shared description for that yet."))))

(defun show-rules (d topic)
  (let* ((w (learn-neighborhood d topic))
         (rules (loop for law in (laws w)
                      when (or (not topic) (some (lambda (p) (member topic p :test #'equal)) (clause law))
                               (some (lambda (e) (equal topic (cdr (assoc :x e)))) (law-examples law)))
                        collect law)))
    (if rules
        (with-output-to-string (out)
          (format out "These are conjectures.")
          (dolist (law (first-n rules 4))
            (format out "~%If ~{~A~^ and ~}, then ~A."
                    (mapcar (lambda (p) (describe-relation d p)) (law-body law))
                    (describe-relation d (law-head law)))
            (let ((env (car (law-examples law))))
              (setf (dialog-support d) (append (dialog-support d) (ground (clause law) env))))))
        "I need more related examples to suggest a rule.")))
