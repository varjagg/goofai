(in-package #:goofai)

;; Shared, read-only lexical evidence from the catalog. User statements
;; always extend the notebook's own vocabulary, never another dialogue's.
(defmethod seed-ranges ((cat catalog) lex) (declare (ignore lex)) nil)

(defun seed-frame (cat lex title x v field)
  (let ((fact (list "has" x (format nil "~A ~A" v field))))
    (push (list x v (wiki-source cat title fact))
          (gethash (or (axis-name lex field) field) (lexicon-frames lex)))))

(defmethod seed-frames ((cat catalog) lex)
  (loop for rows being the hash-values of (catalog-out cat) do
    (loop for ((p x y) . title) in rows when (equal p "has") do
      (ppcre:register-groups-bind (v field) ("^([a-z-]+) ([a-z-]+)$" y)
        (seed-frame cat lex title x v field)))))

(defun related-adjective (field text)
  ;; A productive suffix proposes spellings. Require an independent use
  ;; of the proposed adjective in the property's own definition.
  (loop for (suffix . ending) in '(("ness" . "") ("iness" . "y") ("ity" . "e")
                                  ("ility" . "le") ("osity" . "ous") ("ncy" . "nt"))
        when (uiop:string-suffix-p field suffix) do
          (let ((word (ppcre:regex-replace (format nil "~A$" suffix) field ending)))
            (when (and (feature-noun-p word)
                       (ppcre:scan (format nil "(?i)\\b~A\\b" word) text))
              (return word)))))

(defun definition-values (cat lex field title text)
  (let* ((p (or (axis-name lex field) field)) (frames (gethash p (lexicon-frames lex))))
    ;; Confirm grammatical slots against the definition itself.
    (unless (axis-name lex p)
      (let ((proof (frame-proof frames (ppcre:all-matches-as-strings "[a-z-]+" (string-downcase text)))))
        (when proof (add-axis lex p proof))))
    (let ((word (and (axis-name lex p) (related-adjective field text))))
      (when (and word (not (value-senses lex word))) (add-word lex p word)))
    (ppcre:register-groups-bind (name alias) ("^([a-z-]+) \\(or ([a-z-]+)\\b" (string-downcase text))
      (when (and (equal name field) (axis-name lex p))
        (setf (gethash alias (lexicon-names lex)) p)))
    (loop for line in (article-sentences text) repeat 6
          for s = (string-downcase line) do
      (dolist (word (scale-words s))
        (add-axis lex p (description-source cat title line))
        (add-word lex p word))
      (ppcre:register-groups-bind (name items)
          ("\\b([a-z-]+),? (?:can be described as|such as|include|including) (.+)" s)
        (let ((words (loop for item in (ppcre:split ", (?:and )?| and " items)
                           for word = (string-trim " “”,.\"" (ppcre:regex-replace " *\\(.*" item ""))
                           while (and (feature-noun-p word) (not (find #\Space word))) collect word)))
          (when (and (cdr words)
                     (or (equal (or (axis-name lex (singular name)) (singular name)) p)
                         (cdr (intersection words (mapcar #'second frames) :test #'equal))))
            (add-axis lex p (description-source cat title line))
            (dolist (word words) (unless (value-senses lex word) (add-word lex p word)))))))))

(defun value-definitions (cat lex p)
  ;; Both “V is a P” and the stronger “V is the P of X” are useful.
  (loop for ((rel key kind) . title) in (catalog-rows cat (list "is" :x p) :limit 192)
        for word = (ppcre:regex-replace " \\(.*\\)$" key "")
        when (and (equal rel "is") (equal p kind) (equal key (string-downcase title))
                  (feature-noun-p word) (not (equal p word))) do
    (let ((lines (article-sentences (or (article cat key :prose) ""))))
      (when (and (not (value-senses lex word))
                 (or (and (not (equal key word)) (search (format nil "(~A)" p) key))
                     (loop with re = (ppcre:create-scanner (format nil "(?i)^~A is an? (?:[a-z-]+ ){0,2}~A\\b" word p))
                           for line in lines repeat 12 thereis (ppcre:scan re line))))
        (add-word lex p word))
      (when (assoc p (value-senses lex word) :test #'equal)
        (loop for line in lines for s = (string-downcase line) do
          (ppcre:register-groups-bind (name field things)
              ("(?:^|\\b)([a-z-]+) is the ([a-z-]+) of ([^.;]+)" s)
            (when (and (equal (axis-name lex field) p)
                       (or (equal name word) (and (equal name "it") (search word s))))
              (dolist (item (ppcre:split ", (?:and )?| and " things))
                (let ((x (phrase item)))
                  (when (and (not (equal x word)) (feature-noun-p x))
                    (push (cons (list p x word) (description-source cat title line))
                          (gethash x (lexicon-references lex))))))))
          (ppcre:register-groups-bind (x v) ("^([a-z-]+) (?:looks|appears) ([a-z-]+)\\b" s)
            (when (equal v word)
              (push (cons (list p x word) (description-source cat title line :appearance))
                    (gethash x (lexicon-references lex))))))))))

(defun several-subjects-p (rows &optional (key #'first))
  ;; The two editions may describe the very same example.
  (loop with subject = (funcall key (first rows))
        for row in (rest rows) thereis (not (equal subject (funcall key row)))))

(defmethod learn-lexicon ((cat catalog))
  (let ((lex (make-lexicon)) (leaves (editions cat)))
    ;; Install ontology names before resolving fields from either edition.
    (dolist (leaf leaves) (seed-ranges leaf lex))
    (dolist (leaf leaves) (seed-frames leaf lex))
    (dolist (kind *property-kinds*)
      (loop for (fact . ref) in (wiki-rows cat (list "is" :x kind) :limit 128)
            for (r x y) = fact
            when (and (equal r "is") (equal y kind) (feature-noun-p x)
                      (equal (string-downcase (second ref)) x)
                      (or (null (axis-name lex x)) (equal x (axis-name lex x)))
                      (or (several-subjects-p (gethash x (lexicon-frames lex)))
                          (and (not (equal kind "feature"))
                               (several-subjects-p (wiki-rows cat (list "is" :v x) :limit 2) #'cadar))))
              do (add-axis lex x (wiki-source (source-edition cat ref) (second ref) fact))))
    (loop for name in (union (keys (lexicon-names lex))
                             (loop for field being the hash-keys of (lexicon-frames lex)
                                   using (hash-value frames) when (several-subjects-p frames) collect field)
                             :test #'equal) do
      (dolist (leaf leaves)
        (multiple-value-bind (text title) (article leaf name :prose)
          (when text (definition-values leaf lex name title (subseq text 0 (min 1600 (length text))))))))
    (loop for p in (keys (lexicon-evidence lex))
          unless (eq :frames (caar (gethash p (lexicon-evidence lex)))) do
            (dolist (leaf leaves) (value-definitions leaf lex p)))
    lex))

(defun dictionary (d)
  (let ((cat (dialog-catalog d)))
    (when cat (or (catalog-lexicon cat)
                  (setf (catalog-lexicon cat) (learn-lexicon cat))))))

(defun vocabularies (context)
  (etypecase context
    (world (list (local-lexicon context)))
    (dialogue (remove nil (list (local-lexicon (dialog-world context)) (dictionary context))))))

(defun feature-key (d name)
  (loop for lex in (vocabularies d)
        thereis (or (axis-name lex name) (axis-name lex (singular name)))))

(defun feature-p (d p)
  (and (stringp p) (loop for lex in (vocabularies d) thereis (equal p (axis-name lex p)))))

(defun feature-id-p (d id)
  (let ((lex (dictionary d))) (when lex (gethash id (lexicon-ids lex)))))

(defun feature-names (context)
  "Canonical property names learned in a world or dialogue."
  (sort (remove-duplicates (loop for lex in (vocabularies context)
                               append (keys (lexicon-evidence lex))) :test #'equal) #'string<))

(defun feature-values (context name)
  "Known value words for NAME, including values in qualified descriptions."
  (let ((p (feature-key context (string-downcase name))))
    (when p
      (sort (remove-duplicates
             (loop for lex in (vocabularies context) append
               (append (mapcar #'second (gethash p (lexicon-frames lex)))
                       (loop for word being the hash-keys of (lexicon-words lex)
                             using (hash-value senses)
                             when (assoc p senses :test #'equal) collect word)))
             :test #'equal) #'string<))))

(defun word-senses (lex word)
  ;; Productive English morphology applies equally to newly discovered axes.
  (or (value-senses lex word)
      (ppcre:register-groups-bind (stem) ("^([a-z]+)less$" word)
        (let ((p (axis-name lex stem))) (when p (list (list p (concatenate 'string p "less"))))))
      (ppcre:register-groups-bind (stem) ("^([a-z]+?)(?:ish|y|en)$" word)
        (let ((senses (or (value-senses lex stem)
                          (value-senses lex (concatenate 'string stem "e"))
                          (when (char= (char stem (1- (length stem))) (char stem (max 0 (- (length stem) 2))))
                            (value-senses lex (subseq stem 0 (1- (length stem))))))))
          (loop for (p nil id) in senses collect (list p word id))))
      (ppcre:register-groups-bind (a b) ("^([a-z]+)-([a-z]+)$" word)
        (let ((left (word-senses lex a)) (right (word-senses lex b)))
          (loop for (p v id) in left
                if (assoc p right :test #'equal) collect (list p word id)
                else when (equal p (axis-name lex (ppcre:regex-replace "ed$" b "")))
                  collect (list p v id))))))

(defun property-value (d word &optional field noun)
  (let* ((cat (dialog-catalog d)) (id (and noun (first (ontology-term cat word))))
         (senses (loop for lex in (vocabularies d) append (word-senses lex word))))
    (unless (and noun (or (catalog-title cat noun)
                          (and id (not (find id senses :key #'third :test #'equal)))))
      (select-sense senses field))))

(defun description-values (cat lex text &optional field)
  ;; Parse the predicate up to a change of clause. In a noun phrase,
  ;; distinguish descriptive senses from homonymous material nouns.
  (when (ppcre:scan "^(?:no|not|never) " text) (return-from description-values))
  (let* ((end (ppcre:scan "[.;:]| (?:that|which|when|made|because|but|with|like|in|of|under|for|from|to|as|by|not|called|can|has|have|is|are|than) " text))
         (noun (ppcre:scan "^an? " text))
         (tokens (ppcre:all-matches-as-strings "[a-z]+(?:-[a-z]+)*" (subseq text 0 end)))
         previous pairs)
    (loop for tail on tokens repeat 10 for word = (car tail)
          for compound = (and previous (format nil "~A ~A" previous word))
          for senses = (word-senses lex word)
          for p = (or field (and senses (every (lambda (s) (equal (car s) (caar senses))) senses)
                                 (caar senses)))
          for sense = (assoc p senses :test #'equal)
          for longer = (and compound (assoc p (value-senses lex compound) :test #'equal))
          do (when (and sense
                        (or field (not noun) longer (find #\- word)
                            (and (not (third sense)) (ppcre:scan "less$" word))
                            (let ((id (first (ontology-term cat word))))
                              (or (null id) (find id senses :key #'third :test #'equal)))))
               (when longer (pushnew (list p (second longer)) pairs :test #'equal))
               (pushnew (list p (second sense)) pairs :test #'equal))
             (setf previous word))
    (nreverse pairs)))

(defun feature-article (cat x)
  (article cat (or (and (catalog-title cat x) x) (catalog-link cat x)
                   (catalog-link cat (plural-noun x)) x) :prose))

(defun variety-values (cat lex verb pred)
  ;; An explicit feature verb licenses a comparison in a quotation only.
  (let ((p (axis-name lex (singular verb))))
    (cond (p (description-values cat lex (ppcre:regex-replace "([a-z]+)er than " pred "\\1 than ") p))
          ((member verb '("is" "are") :test #'equal) (description-values cat lex pred))
          ((member verb '("has" "have") :test #'equal)
           (ppcre:register-groups-bind (value field) ("([a-z-]+) ([a-z-]+)[.,]?$" pred)
             (let ((key (axis-name lex field)))
               (when key (description-values cat lex value key))))))))

(defun describe-features (cat lex base text types report)
  ;; Resolve pronouns only while the topic is active. Lists, qualifications
  ;; and properties of a part can be quoted, but cannot support a proof.
  (let* ((key (ppcre:quote-meta-chars base))
         (variety (ppcre:create-scanner
                   (format nil "^(?:the |an? )?([a-z-]+ ~A) ([a-z-]+) (.+)" key)))
         (subject (ppcre:create-scanner
                   (format nil "^(?:(?:on|at|in) [^,]{1,32}?,? )?(?:(?:most|all|some|the|an?) )?(?:~A|~A|~Aes)(?:, [^,]+,)?$"
                           key (ppcre:quote-meta-chars (plural-noun base)) key)))
         (prefix (concatenate 'string base " ")) active)
    (loop for line in (article-sentences text) for i from 0
          for s = (string-downcase (ppcre:regex-replace-all " *\\([^()]*\\)" line ""))
          for pronoun = (and active (ppcre:scan "^(?:when |because [^,]+, )?(?:it|they|some) " s))
          do (setf active pronoun)
          when (< 4 (length s) 420) do
      (ppcre:register-groups-bind (name verb pred) (variety s)
        (when (feature-noun-p name)
          (funcall report (variety-values cat lex verb pred) line t name)))
      (let* ((slot (possessor (string-right-trim " ." s) base))
             (field (and slot (axis-name lex (first slot)))))
        (when (and field (ppcre:scan subject (second slot)) (feature-noun-p (third slot)))
          (funcall report (list (list field (or (nth-value 1 (select-sense (value-senses lex (third slot)) field))
                                               (third slot)))) line nil)))
      (ppcre:register-groups-bind (head verb pred)
          ("^(.{1,90}?) (?:usually |normally )?(is|are|looks?|appears?|has|have|come in) (.+)" s)
        (let* ((name (phrase head))
               (part (or (ppcre:scan "^(?:its|their) [a-z-]+$" head)
                         (and (< i 6) (uiop:string-prefix-p "the " head) (member name types :test #'equal))))
               (has (member verb '("has" "have") :test #'equal)))
          (setf active (or pronoun (ppcre:scan subject head)
                           (and (uiop:string-prefix-p prefix name)
                                (member (subseq name (length prefix)) types :test #'equal))))
          (when (and (or active part)
                     (not (ppcre:scan "^(?:not |never |no |called |used |a type of |a kind of )" pred)))
            (let ((limited (or part (not (member verb '("is" "are") :test #'equal))
                               (ppcre:scan "^(?:most|some|on|at|in|because)\\b" head)
                               (ppcre:scan "\\b(?:usually|normally|often|sometimes|mostly|almost|when|if|but|though|known|least|less|than)\\b| (?:or|as) " (first (ppcre:split " (?:that|which) " s)))
                               (ppcre:scan " (?:with|on) an? " pred))))
              (when has
                (ppcre:register-groups-bind (v field)
                    ("^(?:an? )?([a-z-]+) ([a-z-]+)(?:[.,]|$| and )" pred)
                  (let ((p (axis-name lex field)))
                    (when (and p (feature-noun-p v) (not part))
                      (funcall report (list (list p v)) line (ppcre:scan "^(?:most|some) " head))))))
              (funcall report (description-values cat lex pred) line limited)
              (ppcre:register-groups-bind (tail) ("\\b(?:and |(?:they|others|it) )(?:is|are) (.+)" pred)
                (funcall report (description-values cat lex tail) line t))
              (ppcre:register-groups-bind (word tail) ("^([a-z-]+d) like (.+)" pred)
                (let ((p (or (axis-name lex (ppcre:regex-replace "d$" word ""))
                             (axis-name lex (ppcre:regex-replace "ed$" word "")))))
                  (when p (funcall report (description-values cat lex tail p) line t))))))))
      ;; Dynamic verbs and enumerations use the same vocabulary as names.
      (ppcre:register-groups-bind (head verb tail) ("^((?:the |an? )?[^ ]+) ([a-z-]+) (.+)" s)
        (let ((p (axis-name lex (singular verb))))
          (when (and p (or pronoun (ppcre:scan subject head)))
            (funcall report (description-values cat lex tail p) line nil))))
      (when (or (search base s) pronoun)
        (ppcre:register-groups-bind (verb tail) ("\\b(?:some|many|all) of which ([a-z-]+) (.+)" s)
          (let ((p (axis-name lex (singular verb))))
            (when p (funcall report (description-values cat lex tail p) line t))))
        (ppcre:register-groups-bind (field tail) ("\\b([a-z-]+)[,;:] (.+)" s)
          (let ((p (axis-name lex (singular field))))
            (when p (funcall report (description-values cat lex tail p) line t))))
        (ppcre:register-groups-bind (tail) ("\\b(?:it|they|the [a-z-]+) appears? (?:of )?(.+)" s)
          (funcall report (description-values cat lex tail) line t))
        (ppcre:register-groups-bind (owner) ("^the (?:[a-z-]+ ){1,3}of (?:the )?([a-z-]+) " s)
          (when (or (equal owner base) (equal owner (plural-noun base)))
            (let ((tail (subseq s (+ (search owner s) (length owner)))))
              (funcall report (description-values cat lex tail) line t)
              (ppcre:do-register-groups (word) ("\\b([a-z-]+)(?= [\"']?[a-z-]+\\b)" tail)
                (funcall report (description-values cat lex word) line t)))))))))

(defun infobox-values (cat lex title report)
  ;; Inspect fields in a template explicitly transcluded by this page.
  (when (and title (uiop:string-prefix-p "Simple" (catalog-label cat)))
    (ppcre:register-groups-bind (box)
        ("(?i)\\{\\{(?:template:)?(infobox [a-z -]+)\\s*(?:\\||\\}\\})" (or (page-xml cat title) ""))
      (let ((name (concatenate 'string "Template:" (initial (string-downcase (string-trim " " box))))))
        (ppcre:do-register-groups (field v)
            ("(?i)\\|\\s*([a-z_ ]+?)\\s*=\\s*([^|{}\\n&;]{2,100})" (or (page-xml cat name) ""))
          (let* ((key (string-downcase (substitute #\Space #\_ field))) (p (axis-name lex key))
                 (value (string-downcase (string-trim " " v))))
            (when (and (or p (member key '("appearance" "description") :test #'equal))
                       (not (ppcre:scan "unknown|predicted|probably" value)))
              (funcall report (or (description-values cat lex value p)
                                  (when (and p (feature-noun-p value)) (list (list p value))))
                       name (format nil "~A = ~A" key value)))))))))

(defun value-label (lex p v)
  ;; If both a class phrase and its modifier belong to the same range,
  ;; the modifier can serve as the descriptive value.
  (let ((space (position #\Space v :from-end t)))
    (or (and space (not (assoc p (value-senses lex (subseq v (1+ space))) :test #'equal))
             (nth-value 1 (select-sense (value-senses lex (subseq v 0 space)) p))) v)))

(defun read-features (d x)
  (let* ((cat (dialog-catalog d)) (lex (dictionary d)) (base (ppcre:regex-replace " \\(.*\\)$" x ""))
         (q (list "is" x :kind))
         (types (loop for ((p key y)) in (catalog-rows cat q :limit 32)
                      when (and (equal p "is") (equal key x)) collect y))
         rows notes varieties boxes)
    (dolist (leaf (editions cat))
      (multiple-value-bind (text title) (feature-article leaf x)
        (when text
          (describe-features cat lex base text types
            (lambda (pairs line limited &optional (subject x))
              (loop for (p v) in pairs
                    for row = (cons (list p subject v) (description-source leaf title line))
                    do (cond ((not (equal x subject)) (push row varieties))
                             (limited (push row notes))
                             (t (push row rows)))))))
        (infobox-values leaf lex title
          (lambda (pairs source line)
            (loop for (p v) in pairs
                  do (push (cons (list p x v) (description-source leaf source line)) boxes))))))
    ;; Prefer direct prose from either edition over template defaults.
    (dolist (row (nreverse boxes))
      (unless (find (caar row) (append rows notes) :key #'caar :test #'equal)
        (push row rows)))
    (loop for (nil . source) in (ontology-rows cat q 64) do
      (loop for (p v) in (feature-id-p d (fourth source))
            do (push (cons (list p x (value-label lex p v)) source) rows)))
    (dolist (row (gethash x (lexicon-references lex)))
      (unless (find (caar row) (append rows notes) :key #'caar :test #'equal)
        (if (member :appearance row) (push row notes) (push row rows))))
    (cons (nreverse rows) (nreconc notes (nreverse varieties)))))

(defun observations (d x)
  (when (dialog-catalog d)
    (or (gethash x (dialog-observations d))
        (setf (gethash x (dialog-observations d)) (read-features d x)))))

(defun feature-rows (d p x)
  (loop for row in (car (observations d x)) when (equal p (caar row)) collect row))

(defun feature-note (d p x &optional value (topic x))
  (let ((evidence (observations d topic)) examples)
    (loop for (f . source) in (append (cdr evidence) (when value (car evidence)))
          when (and (equal p (first f)) (eq (first source) :description)
                    (or (null value) (equal value (third f))
                        (member value (ppcre:split "-" (third f)) :test #'equal))) do
            (when (equal x (second f))
              (setf (dialog-explanation d) (citation d source f))
              (return-from feature-note (third source)))
            ;; Keep one quotation per named variety. No value is asserted
            ;; for the parent, even if all of these descriptions agree.
            (when (and (equal x topic) (not (assoc (second f) examples :test #'equal)))
              (push (cons (second f) source) examples)))
    (when examples
      (setf examples (first-n (nreverse examples) 3)
            (dialog-explanation d) (format nil "~{~A~^~%~}"
              (loop for (nil . ref) in examples collect (citation d ref nil))))
      (format nil "~{~A~^ ~}" (mapcar #'fourth examples)))))

(defun distinct-values (facts)
  ;; Prefer an attested longer phrase to its components.
  (remove-if (lambda (f)
               (let ((word (third f)))
                 (some (lambda (g)
                         (and (equal (first g) (first f)) (equal (second g) (second f))
                              (or (uiop:string-suffix-p (third g) (concatenate 'string " " word))
                                  (uiop:string-prefix-p (concatenate 'string word " ") (third g)))))
                       facts)))
             facts))

(defun class-report-p (cat title link)
  ;; The coarse index also returns comparison objects (“less dense than
  ;; water”). Check the actual complement before borrowing an example.
  (let ((text (or (catalog-quote cat title link) (lead-quote cat title link))))
    (and text
         (ppcre:scan (format nil "(?i)\\b(?:is|was|are|were) (?:(?:an?|the) )?(?:(?:kind|type|form|species) of )?(?:(?!(?:of|than|from|in|and|with|to|not|for) )[a-z-]+ ){0,5}~As?\\b"
                             (ppcre:quote-meta-chars (third link))) text))))

(defun feature-examples (d field x &optional value)
  ;; Examples witness a possibility. Keep each variety’s values together.
  (let ((cat (dialog-catalog d)) examples evidence)
    (loop for (link . ref) in (wiki-rows cat (list "is" :x x) :limit 16)
          for title = (second ref)
          for (p item kind) = link
          when (and (equal p "is") (equal kind x) (equal item (string-downcase title))
                    (class-report-p (source-edition cat ref) title link)) do
      (let* ((facts (recall d (list field item :y)))
             (words (mapcar #'third (distinct-values facts))))
        (when (and words (or (null value) (find value facts :key #'third :test #'equal)))
          (tell (dialog-world d) link ref)
          (unless (assoc words examples :test #'equal)
            (push (cons words title) examples)
            (setf evidence (append evidence (cons link facts))))))
      until (>= (length examples) 2))
    (when examples
      (setf (dialog-support d) evidence)
      (format nil "~@[I don't know whether that holds for ~A in general. ~]For example, ~{~A~^, and ~A~}."
              (and value x)
              (loop for (words . title) in (nreverse examples)
                    collect (format nil "~A is ~A" title (join words)))))))
