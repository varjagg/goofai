(in-package #:goofai)

;; Keep lexical material as strings. The corpus never goes through READ.
(defun phrase (s)
  (ppcre:regex-replace "^(?:the|an?) " (string-downcase (string-trim " ,\"'" s)) ""))

(defun singular (s)
  ;; Shallow morphology for plural nouns and third-person verbs.
  (cond ((ppcre:scan "(?:ss|us|is|ous|ics|news|species|series)$" s) s)
        ((ppcre:scan "[^aeiou]ies$" s) (ppcre:regex-replace "ies$" s "y"))
        ((ppcre:scan "(?:ch|sh|ss|x|z)es$" s) (subseq s 0 (- (length s) 2)))
        (t (string-right-trim "s" s))))

(defun role-name (s)
  (if (ppcre:scan "(?i)^capital(?: city)?$" s) "capital" (phrase s)))

(defun parse-clause (w sentence topic &optional (name #'phrase) attribute)
  "Return the subject for anaphora and the extracted triples, if any."
  (let (subject facts)
    (labels ((emit (relation object &optional negative)
               (let ((p (phrase relation)) (y (phrase object)))
                 (when (and (plusp (length subject)) (plusp (length p)) (plusp (length y))
                            (or (not (equal p "is")) (not (equal subject y))))
                   (push (list (if negative (concatenate 'string "!" p) p) subject y) facts))))
             (start (s &optional plural)
               (setf subject (funcall name s))
               (cond ((member subject '("it" "they" "she" "he" "this" "these") :test #'equal)
                      (setf subject topic))
                     ((and plural (not (find #\Space subject))
                           (not (equal subject topic))
                           (not (and w (matches w (list :p subject :y)))))
                      (setf subject (singular subject))))
               (unless (and subject (plusp (length subject))) (return-from parse-clause nil)))
             (copula (s verb neg pred)
               (let ((plural (member verb '("are" "were") :test #'string-equal)))
                 (start s plural)
                 (macrolet ((match (vars regex &body forms)
                              `(ppcre:register-groups-bind ,vars (,regex pred)
                                 ,@forms (return-from copula))))
                   (match (former country) "(?i)^(?:the )?(former )?capital(?: city)?(?: and (?:the )?(?:largest|biggest) city)? of (.+)$"
                     (emit (if (or former (and (string-equal verb "was") (not *context*)))
                               "former capital of" "capital of")
                           country neg))
                   (match (a b) "(?i)^(.+?) and ((?:the|an?) .+)$"
                     (unless neg (copula s verb nil a) (copula s verb nil b)))
                   (when (and attribute (not neg))
                     (ppcre:register-groups-bind (a b) ("(?i)^([a-z-]+) and ([a-z-]+)$" pred)
                       (when (and (funcall attribute (string-downcase a))
                                  (funcall attribute (string-downcase b)))
                         (copula s verb nil a) (copula s verb nil b) (return-from copula))))
                   (match (kind) "(?i)^(?:a |an )?(?:kind|type|species|form|class|group) of (.+)$"
                     (emit "is" kind neg))
                   (match (place) "(?i)^(?:(?:located|found|situated) )?in (.+)$"
                     (emit "in" place neg))
                   (match (role y) "(?i)^((?:[\\w'-]+ ){1,5}?(?:of|than|to|from|by|with|for|on|in)) (.+)$"
                     (cond ((and (ppcre:scan "(?i)^an? " role) (ppcre:scan " in$" role))
                            (unless neg
                              (emit "is" (subseq role 0 (- (length role) 3)))
                              (emit "in" y)))
                           (t (emit role y neg))))
                   (multiple-value-bind (field value)
                       (when (and attribute (not (ppcre:scan "(?i)^(?:the|an?) " pred)))
                         (funcall attribute (string-downcase pred)))
                     (if field (emit field value neg)
                         (emit "is" (if plural (singular (phrase pred)) pred) neg)))))))
      (macrolet ((match (vars regex &body forms)
                   `(ppcre:register-groups-bind ,vars (,regex sentence)
                      ,@forms (return-from parse-clause (values subject (nreverse facts))))))
        (multiple-value-bind (x event) (event-clause sentence)
          (when event
            (start x) (emit "event" event)
            (return-from parse-clause (values subject facts))))
        (match (role x) "(?i)^its (capital city|[a-z-]+) is (.+)$"
          (when topic (start x) (emit (concatenate 'string (role-name role) " of") topic)))
        (match (role y x) "(?i)^the (capital city|[a-z-]+) of (.+?) is (.+)$"
          (start x) (emit (concatenate 'string (role-name role) " of") y))
        (match (x event year) "(?i)^(.+?) (was born|died) in ([0-9]{1,4})$"
          (start x) (emit (if (string-equal event "died") "death year" "birth year") year))
        (match (x verb neg y) "(?i)^(.+?) (is|are|was|were) (not )?(.+)$"
          (copula x verb neg y))
        (match (x neg y) "(?i)^(.+?) can(not| not|'t)? (.+)$"
          (start x t) (emit "can" y neg))
        (match (x verb) "(?i)^(.+?) (?:does|do|did) not ([a-z-]+)$"
          (start x) (emit "does" verb t))
        (when *context*
          (match (x verb) "^([^ ]+(?: [A-Z][^ ]*)*) ([a-z-]+s)$"
            (start x) (emit "does" (singular verb))))
        (match (x verb p y) "(?i)^(.+?) (does|do|did) not ([a-z-]+(?: (?:on|in|at|from|with|to|around))?) (.+)$"
          (start x (string-equal verb "do")) (emit (if (string-equal p "have") "has" p) y t))
        ;; Unsupported modalities are not positive evidence.
        (when (ppcre:scan "(?i) (?:not|never|might|could|would|should|may|must|will|\\w+n.t) " sentence)
          (return-from parse-clause nil))
        (match (x verb neg y) "(?i)^(.+?) (has|have|had) (no )?(.+)$"
          (start x (string-equal verb "have")) (emit "has" y neg))
        ;; Capture an open-class verb with a particle or phrase ending in one.
        (match (x verb particle y)
            "^((?:[Tt]he |[Aa]n? )?[^ ]+(?: [A-Z][^ ]*)*) ([a-z]{2,})( (?:[a-z-]+ ){0,3}?(?:in|on|at|to|by|with|from|around|through|over|into|for))? (.+)$"
          (unless (member verb '("of" "and" "or" "the" "in" "to" "if" "also" "often" "usually")
                          :test #'equal)
            (let ((base (singular verb)))
              (start x (and (equal base verb) (not (ppcre:scan "ed$" verb))))
              (emit (concatenate 'string base particle) y))))))))

(defun split-description (facts sentence attribute)
  ;; Expand a single positive attributive adjective only when its sense
  ;; is known. Preserve opaque compound names and negative conjunctions.
  (when (and (null (cdr facts)) (equal (caar facts) "is")
             (ppcre:scan "(?i) (?:is|was) an? " sentence))
    (destructuring-bind ((r x phrase)) facts
      (ppcre:register-groups-bind (modifier noun) ("^([a-z-]+) ([a-z-]+)$" phrase)
        (multiple-value-bind (p v) (funcall attribute modifier nil phrase)
          (when p (return-from split-description (list (list r x noun) (list p x v))))))))
  facts)

(defun read-text (w text &key title (source title) (name #'phrase) attribute
                              (field-name (lambda (word) (axis-name (local-lexicon w) word))))
  "Learn from a paragraph. Return triples, skipped sentences and the evidence rows."
  (unless attribute
    (setf attribute (lambda (word &optional field noun)
                      (declare (ignore noun))
                      (select-sense (value-senses (local-lexicon w) word) field))))
  (let ((topic (and title (funcall name title))) learned skipped evidence)
    (dolist (sentence (ppcre:split "(?:[.!]+(?:\\s+|$)|(?<=\\?)\\s+|[;\\n]+)" text))
      (multiple-value-bind (clause scope) (split-qualifiers sentence)
       (let* ((*context* scope)
             (s (ppcre:regex-replace-all "\\([^()]*\\)" clause ""))
             (s (ppcre:regex-replace-all "\\s+" (string-trim '(#\Space #\Tab #\Return) s) " "))
             (s (ppcre:regex-replace "(?i),.*$| (?:which|that|who|but) .*$" s "")))
        (when (plusp (length s))
          (multiple-value-bind (subject facts explicit)
              (when (and (< (length s) 240) (not (find #\? sentence))
                         (nth-value 1 (meet-contexts nil scope))
                         (not (ppcre:scan "(?i)^(?:there |if |when |what |where |why |how |do |does |is |are |can )" s)))
                (let ((slot (possessor s topic field-name)))
                  (if slot
                      (let ((v (nth-value 1 (funcall attribute (third slot) (positive-name (car slot))))))
                        (setf (second slot) (funcall name (second slot))
                              (third slot) (or v (third slot)))
                        (values (second slot) (list slot) t))
                      (parse-clause w s topic name attribute))))
            (if facts
                (progn
                  (setf topic subject)
                  (dolist (fact (split-description facts s attribute))
                    (let ((ref (list source sentence))
                          (valid (or scope
                                     (when (and (ppcre:scan "(?i) (?:was|were) " s)
                                                (not (member (first fact) '("birth year" "born in" "former capital of")
                                                             :test #'equal)))
                                       '(:time :unknown)))))
                      (push (tell w fact ref valid) learned)
                      (push (list fact valid ref) evidence)
                      ;; Never turn a qualified frame into an unqualified fact.
                      (cond ((or explicit (not valid))
                             (observe-wording w s fact ref explicit field-name))
                            ((and (equal (positive-name (first fact)) "is")
                                  (ppcre:scan "(?i) (?:is|was) (?:not )?[a-z-]+$" s))
                             (pushnew (list fact ref)
                                      (gethash (third fact) (lexicon-bare (local-lexicon w)))
                                      :test #'equal))))))
                (push sentence skipped)))))))
    ;; Learning a value can have reclassified an earlier clause.
    (values (loop for f in (nreverse learned)
                  for (r x y) = f
                  for p = (and (not (recorded-p w f)) (funcall attribute y))
                  collect (if p (list (if (negativep r) (concatenate 'string "!" p) p) x y) f))
            (nreverse skipped) (nreverse evidence))))

(defun read-corpus (w path)
  "Read a UTF-8 file, one paragraph per line. Blank lines are fine."
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil) for i from 1 while line
          sum (length (read-text w line :source (list path i))))))

(defun place-name (s)
  (setf s (ppcre:regex-replace "^the (?:city|part|[a-z]+ (?:region|part)) of " s ""))
  (ppcre:register-groups-bind (name) ("^([A-Z][a-z]+, [A-Z]\\.[A-Z])" s)
    (return-from place-name (phrase (concatenate 'string name "."))))
  ;; Stop before a new clause. Keep multi-word proper names and regional qualifiers.
  (ppcre:register-groups-bind (place)
      ("^(?:both |the )?((?:(?:north|east|west|south|central|northwest|northeast|southwest|southeast)(?:ern)? (?:of )?)?[A-Z][^ ,;:.!?()]*(?: (?:of (?:the )?)?[A-Z][^ ,;:.!?()]*)*)" s)
    (when (< 1 (length place) 60) (phrase place))))

(defun lead-actions (topic line add)
  ;; Keep the subject tied to the article, including short pronoun continuations.
  (ppcre:register-groups-bind (subject negative verb tail)
      ("^(.{1,110}?) (?:usually |also |only )?((?:do|does) not )?(eats?|lives? in|lays?|has|have|orbits?|can(?:not| not)?) (.+)" line)
    (let* ((name (phrase (ppcre:regex-replace "(?i)^(?:modern |wild )| in the wild$" subject "")))
           (p (cond ((equal verb "lives in") "live in")
                    ((member verb '("have" "has") :test #'equal) "has")
                    ((ppcre:scan "^can" verb) "can")
                    (t (singular verb))))
           (no (or negative (search "not" verb) (ppcre:scan "^no " tail)))
           (sign (if no (concatenate 'string "!" p) p)))
      (when (or (equal topic name) (equal topic (singular name))
                (ppcre:scan "^(?:it|they)(?: .+ (?:but|and) (?:it|they))?$" name))
        (cond ((equal p "can")
               (ppcre:register-groups-bind (act)
                   ("^(?!be |have )([a-z-]+)(?: in | on | at |$)" tail)
                 (funcall add sign topic act)))
              ((and (equal p "lay") (ppcre:scan "\\beggs?\\b" tail))
               (funcall add sign topic "eggs"))
              ((not (ppcre:scan "^(?:been|had|become|already|never|more|less|to|a lot|the [a-z]+est|a population|an area)\\b" tail))
               (let ((end (ppcre:scan "[,;:]| (?:but|that|which|called|because|with|under|near|on|in|of|for|from|and (?:are|is|eat|have|can)) " tail)))
                 (loop for part in (ppcre:split " (?:and|or) " (subseq tail 0 end)) repeat 3
                       for y = (phrase (ppcre:regex-replace "^(?:no|their|its|other|both) " part ""))
                       when (and (ppcre:scan "^[a-z-]+(?: [a-z-]+){0,2}$" y)
                                 (not (ppcre:scan "^(?:strong|large|small|many|some|several|few)$" y)))
                         do (funcall add sign topic y)))))))))

(defun lead-facts (title lead)
  "Read definitions and roles anchored to the article topic. Return triples
and a parallel list of source sentences. No world allocation per article."
  (let* ((page (string-downcase title))
         (topic (phrase title))
         (key (first (ppcre:split "[ (,]" topic)))
         (prefix (subseq lead 0 (min 1200 (length lead))))
         (plain (ppcre:regex-replace-all "\\([^()]*\\)" prefix ""))
         (plain (ppcre:regex-replace-all "\\s+" plain " "))
         triples evidence sentence)
    (when (and key (plusp (length key)) (not (ppcre:scan "^(?:list of |outline of )" topic)))
      (labels ((add (p x y)
                 ;; Match prose without articles, but keep the complete page
                 ;; name in the graph. A title can start with a determiner.
                 (when (equal x topic) (setf x page))
                 (when (equal y topic) (setf y page))
                 (when (and x y (plusp (length x)) (plusp (length y)) (not (equal x y))
                            (not (member (list p x y) triples :test #'equal)))
                   (push (list p x y) triples) (push sentence evidence)))
               (capital (x y &optional past)
                 (when (and x y (not (equal x y)))
                   (add (if past "former capital of" "capital of") x y)
                   (add "is" x (if past "former capital" "capital")) (add "is" x "city")))
               (location (s)
                 (let ((place (place-name s)))
                   (when place
                     (add "in" topic place)
                     (ppcre:register-groups-bind (region)
                         ("^(?:(?:north|south|west|east|northwest|northeast|southwest|southeast)(?:ern| of)|central) (.+)$" place)
                       (add "in" topic region)))))
               (classify (s plural)
                 (let* ((label (phrase (ppcre:regex-replace "^and " s "")))
                        (label (if (and plural (not (ppcre:scan "less$" label))) (singular label) label))
                        (head (subseq label (1+ (or (position #\Space label :from-end t) -1)))))
                   (when (and (ppcre:scan "^[a-z][a-z -]{1,59}$" label)
                              (not (ppcre:scan "\\b(?:of|and|by|one|as|or|for|from|to|in|on|not|only|also|a|an|the|is|was|their|its|first|often|given|such|believe)\\b" label))
                              (not (ppcre:scan "^(?:member|most|small|large|part|piece|way|name|range|kind|type|economic|rocky|political)$|(?:ed|ing|ous|ish|ful|ly|est|less)$" head)))
                     ;; A modifying word can exclude membership in the head class.
                     (unless (ppcre:scan "\\b(?:former|fake|fictional|false|artificial|(?:minor|dwarf) planet)\\b" label)
                       (add "is" topic head))
                     (when (and (<= (count #\Space label) 2)
                                (not (ppcre:scan "^(?:many|few|some|very|[a-z]+est|first|second|third|fourth|fifth|sixth|seventh|eighth|ninth|tenth) " label)))
                       (add "is" topic label)))))
               (definition (s verb)
                 ;; The predicate of "are sometimes known as ..." or
                 ;; "are thought to ..." does not name a class.
                 (when (ppcre:scan "^(?:(?:sometimes|generally|usually|also|often|commonly|widely|now) )*(?:known|thought|said|believed|considered|referred|supposed|called) " s)
                   (return-from definition))
                 (ppcre:register-groups-bind (kind)
                     ("^(?:an? )?(?:word|term|name) (?:used )?for (?:the )?([a-z-]+)(?: or | who | that |$)" s)
                   (add "denotes" topic (singular kind)))
                 (ppcre:register-groups-bind (kind)
                     ("^a group of ([a-z-]+)(?: who | that | which |$)" s)
                   (when (member verb '("is" "was") :test #'equal)
                     (add "members are" topic (singular kind))
                     (return-from definition)))
                 (ppcre:register-groups-bind (place)
                     ("^(?:(?:an?|the) (?:[\\w-]+ ){1,5})?(?:located |situated )?in (.+)" s)
                   (location place))
                 (ppcre:register-groups-bind (place)
                     ("^born in (.+)" s) (add "born in" topic (place-name place)))
                 (ppcre:register-groups-bind (former country)
                     ("^(?:the )?(former )?capital(?: city)?(?: and (?:the )?(?:largest|biggest) city)? of (.+)" s)
                   (capital topic (place-name country) (or former (member verb '("was" "were") :test #'equal)))
                   (return-from definition))
                 (ppcre:register-groups-bind (role object)
                     ("^(?:(?:an?|the) )?(?:[a-z]+ ){0,3}(part|branch|study|member|mixture) of (.{1,50}?)(?:,|$| (?:with|that|which|where|who|in|by) )" s)
                   (add (concatenate 'string role " of") topic (phrase object)))
                 (multiple-value-bind (s kind)
                     (ppcre:regex-replace "^(?:(?:an? )?(?:kind|type|species|form|group|taxonomic group) of |one of the )" s "")
                   (when (or kind (member verb '("are" "were") :test #'equal) (ppcre:scan "^(?:an?|the) " s))
                     (let ((end (ppcre:scan ", (?:and|but) | (?:located|situated|close|native to|identified with|from|in|on|of|with|made|who|that|which|where|for|to|such as|used|known|found|by|at|and (?:is|has|was|can)) " s)))
                       ;; A comparison may introduce a list of objects.
                       ;; None of them are classes of the subject.
                       (loop for part in (ppcre:split ", | and " (subseq s 0 end)) repeat 3
                             until (search " than " part)
                             do (classify part (or kind (member verb '("are" "were") :test #'equal)))))))))
        (loop for line in (ppcre:split "(?<![A-Z]\\.[A-Z])[.!?](?: +|$)" plain) for i from 0 below 14
              do (setf sentence line)
                 (ppcre:register-groups-bind (owner verb city)
                     ("^(?:Its|The(?: national)?|(.{1,60})['’]s) capital(?: city)?(?: and (?:the )?(?:largest|biggest) city)? (is|was) (.+)" line)
                   (when (or (not owner) (equal (phrase owner) topic)
                             (equal (phrase owner) (coerce (mapcar #'char-downcase
                                                      (remove-if-not #'upper-case-p (coerce title 'list))) 'string)))
                     (capital (place-name city) topic (equal verb "was"))))
                 (ppcre:register-groups-bind (country verb city)
                     ("^The capital(?: city)? of (.+?) (is|was) (.+)" line)
                   (capital (place-name city) (place-name country) (equal verb "was")))
                 (lead-actions topic line #'add)
                 (ppcre:register-groups-bind (subject verb rest)
                     ("^(.{1,180}?) (is|was|are|were) (.+)$" line)
                   (when (or (and (zerop i) (search key subject :test #'char-equal))
                             (string-equal (phrase subject) topic)
                             (and (equal verb "are") (equal (singular (phrase subject)) topic))
                             (and (= i 1) (member subject '("It" "He" "She" "They") :test #'equal)))
                     (definition rest verb))))))
    (values (nreverse triples) (nreverse evidence))))

(defun read-wiki (w input &key limit)
  (map-wiki (lambda (title lead)
              (multiple-value-bind (facts sentences) (lead-facts title lead)
                (loop for f in facts for s in sentences do (tell w f (list title s)))))
            input :limit limit))
