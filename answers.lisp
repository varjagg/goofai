(in-package #:goofai)

(defstruct (dialogue (:conc-name dialog-))
  (world (make-world)) catalog topic support explanation context evidence pending-role edition (offset 0) (generics (table))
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
  (dolist (cat (editions (dialog-catalog d)))
    (let ((to (catalog-link cat word)) (other (other-number word)))
      (when (and to (not (equal word to))
                 (not (catalog-title cat word))
                 (not (catalog-rows cat (list :p word :v) :limit 1)))
        (cond ((and (not (equal word other)) (equal to (catalog-link cat other)))
               (return (values (list "redirect" word to) cat)))
              ((definition-alias-p cat word to)
               (return (values (list "alias" word to) cat))))))))

(defun demonym-p (d word &optional (cat (dialog-catalog d)))
  (find "demonym of" (catalog-rows cat (list "demonym of" word :v) :limit 1)
        :key #'caar :test #'equal))

(defun people-name (d key)
  ;; Resolve “X people” only for a name attested as a demonym.
  (when (and (dialog-catalog d) (uiop:string-suffix-p key " people"))
    (let ((name (subseq key 0 (- (length key) 7))))
      (find-if (lambda (word) (demonym-p d word))
               (list (plural-noun name) name)))))

(defun known-p (d key)
  (let ((cat (dialog-catalog d)))
    (or (candidates (dialog-world d) (list :p key :y))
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

(defun description-scope (source)
  ;; Re-read qualifiers on the actual passage. The compact index does
  ;; not retain them in its triples.
  (when (and (consp source) (eq (first source) :description) (stringp (third source)))
    (let ((text (string-right-trim " ." (third source))))
      (when (< (length text) 480)
        (nth-value 1 (split-qualifiers text))))))

(defun recall (d pattern &optional (limit 12))
  ;; Budget facts, not sources. A second witness for an admitted fact is
  ;; still useful even when the rest of the neighborhood is already full.
  (let* ((w (dialog-world d)) (cat (dialog-catalog d)) (admitted (table))
         (rows (if (and (stringp (second pattern)) (feature-p d (first pattern)))
                   (feature-rows d (first pattern) (second pattern))
                   (interleave (list (wiki-rows cat pattern :limit limit)
                                     (ontology-rows cat pattern limit))))))
    (loop for (fact . source) in rows
          when (and (or (< (hash-table-count admitted) limit) (gethash fact admitted))
                    (nth-value 1 (bind pattern fact nil)))
            do (setf (gethash fact admitted) t)
               (tell w fact source (description-scope source)))
    (reverse (facts w pattern))))

(defun indefinite (s)
  (if (ppcre:scan "(?:^| )(?:people|children|men|women)$" s) s
      (format nil "~A ~A" (if (ppcre:scan "(?i)^(?:[aeio]|u(?!ni|se)|hour|honest)" s) "an" "a") s)))

(defun listed-modifier-p (cat sources word)
  ;; Coordinated modifiers take no article.
  (and (ppcre:scan "^[a-z-]+$" word)
       (not (equal "1" (fourth (ontology-term cat word))))
       (loop for ref in sources
             thereis (and (eq (car ref) :wiki)
                          (ppcre:scan (format nil "(?i)\\ban? (?:[a-z-]+, )*~A, [a-z-]+[ ,]" word)
                                      (or (article (source-edition cat ref) (string-downcase (second ref))) ""))))))

(defun describe-relation (d fact &optional (plural (gethash (second fact) (dialog-plurals d))))
  (destructuring-bind (relation x y) fact
    (let* ((neg (negativep relation)) (p (if neg (subseq relation 1) relation))
           (refs (remove-if-not #'consp (fact-sources (dialog-world d) fact)))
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
                             ((or (member y '("alive" "dead" "deceased" "living") :test #'equal)
                                  (scale-words y) (and cyc (feature-id-p d (fourth cyc)))
                                  (and (vocabulary (dialog-world d))
                                       (gethash y (lexicon-bare (vocabulary (dialog-world d)))))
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
              ((equal p "birth year") (format nil "was born in ~A" y))
              ((equal p "death year") (format nil "died in ~A" y))
              ((equal p "alive in") (format nil "was listed as living in ~A" y))
              ((equal p "event") (format nil "experienced ~A" (indefinite y)))
              ((equal p "does") (format nil "does ~:[~;not ~]~A" neg y))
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

(defun scoped-sentence (d fact scope)
  (let* ((*context* scope)
         (past (or (eq (getf scope :time) :unknown)
                   (and (getf scope :to) (< (getf scope :to) (nth-value 5 (get-decoded-time))))))
         (s (describe-relation d fact)))
    (format nil "~A~@[ ~A~]."
            (if past (ppcre:regex-replace " is " s " was ") s)
            (when scope (context-phrase scope)))))

(defun sentences (d facts)
  (format nil "~{~A~^ ~}"
          (loop for f in facts collect
            (scoped-sentence d f (unless (member (car f) '("birth year" "death year" "alive in") :test #'equal)
                                   *context*)))))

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

(defun article-source (leaf title)
  (format nil "~A, “~A”" (catalog-label leaf) title))

(defun other-usage (d word)
  ;; Look for an explicit usage note in the other entries for the same word.
  (dolist (cat (editions (dialog-catalog d)))
    (loop for title in (meanings cat word) for key = (string-downcase title)
          when (and (uiop:string-prefix-p (concatenate 'string word " (") key) (catalog-title cat key)) do
            (loop for line in (article-sentences (article cat key)) repeat 3 do
              (ppcre:register-groups-bind (name meaning)
                  ("(?i)^(.+?) (?:may|can) (?:also )?(?:be used to )?(?:refer to|mean) (.+)$" line)
                (when (equal word (phrase name))
                  (return-from other-usage
                    (values meaning (format nil "~A — ~A" (article-source cat title) line)))))))))

(defun lead-quote (cat title fact &optional (lead (article cat (string-downcase title))))
  (when lead
    (multiple-value-bind (fs quotes) (lead-facts title lead)
      (let ((line (cdr (assoc fact (pairlis fs quotes) :test #'equal))))
        (if line (ppcre:regex-replace-all " +," line ",") (excerpt lead))))))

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
         (format nil "~A — ~A" (article-source (source-edition (dialog-catalog d) source)
                                             (second source)) (third source)))
        ((eq (car source) :wiki)
         (let* ((cat (source-edition (dialog-catalog d) source))
                (title (second source)) (fact (or (third source) fact))
                (ref (article-source cat title)))
           (cond ((equal (first fact) "sense")
                  (format nil "~A lists “~A” as one meaning." ref (named d (third fact))))
                 ((equal (first fact) "alias")
                  (format nil "~A — ~A" ref (first (article-sentences (article cat (third fact))))))
                 ((equal (first fact) "redirect")
                  (format nil "~A redirects “~A” and “~A” to “~A”." (catalog-label cat)
                          title (initial (other-number (second fact))) (named d (third fact))))
                 ((equal (first fact) "demonym of")
                  (format nil "~A lists “~A” as a demonym." ref (named d (second fact))))
                 (t (format nil "~A~@[ — ~A~]" ref (or (catalog-quote cat title fact)
                                                         (lead-quote cat title fact)))))))
        ((eq (car source) :you) (format nil "You told me “~A”." (second source)))
        ((stringp (car source)) (format nil "From “~A” — ~A" (car source) (second source)))
        (t (format nil "I read “~A”." (second source)))))

(defun explain-answer (d)
  (let* ((*context* (dialog-context d))
         (*source-filter* (when (or (getf *context* :from) (getf *context* :to)) 'historical-source-p))
         (lines (append (loop for (fact nil source) in (dialog-evidence d) collect (citation d source fact))
                        (loop for fact in (dialog-support d)
                              append (loop for source in (fact-sources (dialog-world d) fact)
                                           repeat 3 collect (citation d source fact))))))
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

(defun edition-article (d cat topic &optional full)
  ;; Follow redirects within one edition without changing the conversation.
  (loop with seen for key = topic then (string-trim " " (substitute #\Space #\_ link))
        for link = (catalog-link cat key) until (member key seen :test #'equal) do
    (when (or (not link) (catalog-title cat key) (demonym-p d key cat))
      (multiple-value-bind (text title) (article cat key full)
        (return (values text title key))))
    (push key seen)))

(defun lookup-article (d topic &optional full (layers (editions (dialog-catalog d))))
  (setf (dialog-topic d) topic)
  (dolist (cat layers)
    (multiple-value-bind (text title key) (edition-article d cat topic full)
      (when text
        (setf (dialog-topic d) key (dialog-edition d) cat)
        (return (values text title cat))))))

(defun role-kinds (d role)
  ;; Use the class hierarchy to look for broader wording in biographies.
  (let* ((cat (dialog-catalog d)) (pattern (list "is" role :kind)))
    (remove-duplicates
     (loop for ((p x y)) in (append (ontology-rows cat pattern 12 "rdfs:subClassOf")
                                   (catalog-rows cat pattern :limit 12))
           when (and (equal p "is") (equal x role) (ppcre:scan "^[a-z-]+$" y))
             collect y)
     :test #'equal)))

(defun biography-subject-p (subject name title)
  ;; A heading may omit middle names or be a redirect from an alternate name.
  (or (member subject '("He" "She" "They") :test #'equal)
      (equal subject title) (search name subject)
      (let ((space (position #\Space name)))
        (and space (uiop:string-prefix-p (subseq name 0 (1+ space)) subject)
             (uiop:string-suffix-p subject (subseq name (position #\Space name :from-end t)))))))

(defun role-witness (d name role owner)
  ;; Check the candidate's introduction. A specific role can corroborate
  ;; membership of a named group, never the reverse.
  (let* ((who (ppcre:quote-meta-chars owner))
         (relation (format nil "(?i)^(?:the )?(?:([a-z-]+) (?:of|to) (?:[a-z-]+ ){0,4}~A|~A['’]s ([a-z-]+))(?:\\W|$)"
                           who who)))
    (dolist (cat (editions (dialog-catalog d)))
      (multiple-value-bind (lead title key) (edition-article d cat (string-downcase name))
        (when lead
          (loop for line in (article-sentences lead) repeat 4 do
            (ppcre:register-groups-bind (subject pred)
                ("^([^,;()]+?)(?: \\([^)]*\\))?(?:, (?:commonly |also |better )?known as [^,]+,)? (?:is|was) (.+)$" line)
              (when (biography-subject-p subject name title)
                (ppcre:register-groups-bind (direct possessive)
                    (relation (ppcre:regex-replace "^.*\\bknown (?:as|for being) " pred ""))
                  (let ((kind (string-downcase (or direct possessive))))
                    (when (or (equal kind role) (member role (role-kinds d kind) :test #'equal))
                      (return-from role-witness (values (description-source cat title line) key)))))))))))))

(defun map-role-clues (d cat title text role emit)
  ;; A broader class suggests candidates. Only a label or a separate
  ;; witness can identify a more specific role in an unordered list.
  (let* ((plural (plural-noun role))
         (groups (mapcar #'plural-noun (role-kinds d role))))
    (map-infobox-fields (page-xml cat title)
      (lambda (field value)
        (let ((direct (or (equal field role) (equal field plural))))
          (when (or direct (member field groups :test #'equal)
                    (search (format nil "(~A)" role) value :test #'char-equal))
            (map-field-links value
              (lambda (target name label)
                (funcall emit target name (or direct (equal role label))
                         (format nil "~A = ~A~@[ (~A)~]" field name label) nil)))))))
    (let ((pattern (ppcre:create-scanner
                    (format nil "\\b(?i:(?:(~A)['’]s|his|her|their) (~{~A~^|~}))(?:, | (?:is|was|are|were) | )(.+)"
                            (ppcre:quote-meta-chars title) (list* role plural groups)))))
      (loop for line in (article-sentences text) for n from 1 do
        (ppcre:register-groups-bind (explicit field tail) (pattern line)
          (let* ((group (not (string-equal field role)))
                 (direct (and explicit (or (not group) (string-equal field plural)))))
            (loop for item in (if group (ppcre:split ", (?:and )?| and " (subseq tail 0 (position #\; tail))) (list tail))
                  repeat 12 do
              (ppcre:register-groups-bind (name)
                  ("^([A-Z][\\w'’-]+(?: [A-Z][\\w'’-]+){1,5})(?=[ ,.;(]|$)" item)
                (funcall emit name name direct line n)))))))))

(defun learn-roles (d topic role predicate)
  (let ((world (dialog-world d)) found)
    (dolist (cat (editions (dialog-catalog d)) (nreverse found))
      (multiple-value-bind (text title key) (edition-article d cat topic :prose)
        (when text
          (map-role-clues d cat title text role
            (lambda (target name direct line n)
              (multiple-value-bind (ref person) (role-witness d target role title)
                (let* ((key-name (string-downcase target))
                       (fact (list predicate (or person key-name) key)))
                  ;; A pronoun might refer to another person. Require a direct
                  ;; field, a named owner, or confirmation in the other biography.
                  (when (or direct ref (member fact found :test #'equal))
                    (tell world fact (description-source cat title line :name name))
                    (when ref (tell world fact ref))
                    (when n (setf (dialog-edition d) cat (dialog-offset d) n))
                    (pushnew fact found :test #'equal)))))))))))

(defun role-display-name (d fact)
  (or (loop for ref in (fact-sources (dialog-world d) fact)
            when (and (consp ref) (eq (first ref) :description) (eq (fifth ref) :name))
              return (sixth ref))
      (named d (second fact))))

(defun personal-role (d verb word owner)
  (let* ((topic (refer d owner))
         (role (or (car (rassoc word *number-forms* :test #'equal)) (singular word)))
         (p (concatenate 'string role " of"))
         (hits (or (recall d (list p :x topic)) (learn-roles d topic role p))))
    (when hits
      (setf (dialog-topic d) (third (first hits)) (dialog-support d) hits)
      (let ((names (loop for f in hits collect (role-display-name d f)))
            (past (member verb '("was" "were") :test #'equal)))
        (format nil "~A ~A the ~A of ~A." (join names)
                (if (cdr names) (if past "were" "are") (if past "was" "is"))
                (if (cdr names) (plural-noun role) role) (named d (dialog-topic d)))))))

(defun wiki-answer (d name subject)
  (let* ((layers (editions (dialog-catalog d)))
         (chosen (if name (find (format nil "~A Wikipedia" name) layers
                                :key #'catalog-label :test #'string-equal)))
         (key (if (and chosen (or (catalog-title chosen subject) (catalog-link chosen subject)))
                  subject (refer d subject))))
    (multiple-value-bind (text title leaf)
        (lookup-article d key nil (if name (and chosen (list chosen)) layers))
      (if text
          (format nil "~A~%— ~A" (excerpt text d)
                  (setf (dialog-explanation d) (article-source leaf title)))
          "I couldn't find a Wikipedia article for that name."))))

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
  (multiple-value-bind (lead title leaf)
      (lookup-article d topic more (if (and more (dialog-edition d))
                                       (list (dialog-edition d)) (editions (dialog-catalog d))))
    (let* ((fs (recall d (list :p topic :y)))
           (text (and lead (excerpt lead d)))
           (user (loop for f in fs when (assoc :you (remove-if-not #'consp (fact-sources (dialog-world d) f)))
                       collect f)))
      (cond (text
             (setf (dialog-explanation d) (article-source leaf title))
             (format nil "~A~%— ~A~@[~%You added this. ~A~]" text (dialog-explanation d)
                     (when (and user (not more)) (answer-facts d user))))
            (more "That's all I have from the article.")
            (user (answer-facts d user))
            ((meanings (dialog-catalog d) topic)
             (setf (dialog-explanation d)
                   (join (loop for cat in (editions (dialog-catalog d)) when (meanings cat topic)
                               collect (article-source cat (named d topic)))))
             (format nil "“~A” can mean ~A." (named d topic)
                     (join (first-n (meanings (dialog-catalog d) topic) 5))))
            ((ontology-answer d topic))
            (fs (answer-facts d fs))
            (t (let ((titles (catalog-alternatives (dialog-catalog d) topic)))
                 (if titles (format nil "Try a more specific title such as ~A." (join titles))
                     (format nil "I don't know about ~A yet." topic))))))))

(defun passage (d topic term &optional fallback)
  ;; Return an attributed passage for details the structured reader skipped.
  (dolist (leaf (editions (dialog-catalog d)))
    (multiple-value-bind (text title) (lookup-article d topic t (list leaf))
      (when text
        (loop for line in (article-sentences text) for n from 1
              for pos = (search term line :test #'char-equal)
              when pos do
                (setf (dialog-explanation d) (article-source leaf title) (dialog-offset d) n)
                (let* ((start (max 0 (- pos 240))) (end (min (length line) (+ start 540))))
                  (return-from passage
                    (format nil "~A — ~:[~;…~]~A~:[~;…~]" (dialog-explanation d)
                            (plusp start) (subseq line start end) (< end (length line)))))))))
  (if fallback (about d topic) "I couldn't find that detail in the article."))

(defun reverse-query (d p object &optional kind)
  ;; Intersect two indexed relations before bringing examples into the graph.
  (let* ((q (list p :x object)) (cat (dialog-catalog d)) (w (dialog-world d))
         (seen (table)) (names (loop for f in (facts w q) collect (second f))))
    ;; A locally supplied type can also satisfy the catalog join.
    (when kind
      (loop for (nil x) in (facts w (list "is" :x kind))
            when (recall d (list p x object) 1) do (push x names)))
    ;; A type and the relation it restricts can come from different sources.
    (loop for (f) in (append (catalog-rows cat q :limit 64 :kind kind)
                             (when (and kind (or (overlay-p cat) (ontology-count cat)))
                               (catalog-rows cat q :limit 64))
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
    (when (and (not topic) (zerop (hash-table-count (sources w))) (zerop (hash-table-count (scopes w))))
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
