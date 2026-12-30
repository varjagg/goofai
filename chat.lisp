(in-package #:goofai)

(defparameter *help*
  "Try “Tell me about Norway”, “What is its capital?”, “How do you know?” or “Tell me more”.
Try “Was Bonn the capital of West Germany in 1980?”, “What contexts have you learned?” or “What transitions have you learned?”
Search an article with “What does Norway say about fishing?”
Compare “What does Simple Wikipedia say about Norway?” with “What does English Wikipedia say about Norway?”
Try “What does OpenCyc say about surgeons?”, “What kinds of doctors are there?”
or “Is Terence Tao a researcher?” and “Why?”. Ask “What features does gold have?” or “What taste does honey have?”
Ask “Are Norwegians humans?”, “Name some planets”, “What do cats and dogs have in common?”,
“What concepts have you learned?” or “What rules have you learned about cities?”.
Teach me with a statement such as “Fido is a dog.” Type quit to leave.")

(defun split-subject (d text)
  ;; Prefer a known multiword name, with an article or single word as fallback.
  (let ((text (string-downcase text)))
    (loop for i downfrom (1- (length text)) above 0
          when (and (char= (char text i) #\Space)
                    (let ((name (subject-name d (subseq text 0 i))))
                      (or (known-p d name) (known-p d (noun-root d name))
                          (people-name d name) (not (find #\Space name)))))
            return (values (refer d (subseq text 0 i)) (subseq text (1+ i))))))

(defun contextual-value (d x word)
  ;; An overloaded adjective needs support for one particular reading.
  (when (or (recorded-p (dialog-world d) (list "is" x word))
            (recorded-p (dialog-world d) (list "!is" x word)))
    (return-from contextual-value (values "is" word)))
  (let* ((senses (loop for lex in (vocabularies d) append (word-senses lex word)))
         (fields (remove-duplicates (mapcar #'first senses) :test #'equal)))
    (if (cdr fields)
        (let ((supported (loop for (p v) in senses for f = (list p x v)
                               when (or (recall d f) (recall d (opposite f)))
                                 collect (list p v))))
          (multiple-value-bind (p v) (select-sense supported nil)
            (if p (values p v) (values nil nil fields))))
        (select-sense senses nil))))

(defun polar-question (d aux rest)
  ;; Preserve tense and the predicate reading of "alive" before resolving
  ;; homonymous titles or treating "in YEAR" as a place.
  (when (member aux '("is" "was") :test #'equal)
    (ppcre:register-groups-bind (subject neg word year)
        ("^(.+?) (not |no longer )?(?:still )?(?:a )?([a-z-]+(?: thing| organism| person)?)(?: now| today| in ([0-9]{1,4}(?: bc)?))?$" rest)
      (when (life-state (list "is" subject word))
        (return-from polar-question
          (values (list (if neg "!is" "is") (refer d subject) word)
                  (cond (year (calendar-year year)) ((equal aux "was") :ever) (t :now)))))))
  (multiple-value-bind (x pred) (split-subject d rest)
    (when x
      (let* ((do-p (member aux '("do" "does" "did") :test #'equal))
             (neg (ppcre:scan "^not " pred))
             (office (and (dated-p) (member aux '("is" "was") :test #'equal)
                          (role-terms d (if neg (subseq pred 4) pred))))
             ;; X is already resolved. Parsing it a second time would strip
             ;; articles from proper names.
             (s (cond (do-p (format nil "it does not ~A" (if neg (subseq pred 4) pred)))
                      ((equal aux "can") (format nil "it can ~A" pred))
                      (t (format nil "it is ~A" (if (member aux '("are" "were") :test #'equal)
                                                    (singular pred) pred)))))
             (fs (if office
                     (list (list (if neg (concatenate 'string "!" (first office)) (first office))
                                 x (second office)))
                     (nth-value 1
                       (parse-clause (dialog-world d) s x #'phrase
                         (lambda (word)
                           (multiple-value-bind (p v alternatives) (contextual-value d x word)
                             (when alternatives
                               (return-from polar-question
                                 (format nil "“~A” can describe ~A. I can't tell which applies here."
                                         word (join alternatives))))
                             (values p v))))))))
        (when (and fs (null (cdr fs)))
          (let ((noun (phrase (subseq rest 0 (- (length rest) (length pred) 1)))))
            (unless (equal noun "they")
              (if (and (equal aux "are") (or (equal (positive-name (caar fs)) "is")
                                               (feature-p d (positive-name (caar fs)))))
                  (setf (gethash x (dialog-plurals d)) (if (equal x (phrase x)) noun (named d x)))
                  (remhash x (dialog-plurals d)))))
          (cond ((and do-p (not neg)) (opposite (car fs)))
                ((and (equal aux "was") (not (dated-p)) (equal (caar fs) "capital of"))
                 (cons "former capital of" (cdar fs)))
                (t (car fs))))))))

(defun teach (d input)
  ;; Preserve titles that are already plural when the text reader inflects a subject.
  (ppcre:register-groups-bind (subject) ("(?i)^(.+?) (?:are|were|have|can)\\b" input)
    (let ((name (subject-name d subject)))
      (when (known-p d name)
        (recall d (list :p name :v))
        (setf (gethash name (dialog-plurals d)) (named d name)))))
  (multiple-value-bind (fs skipped rows)
      (read-text (dialog-world d) input :title (dialog-topic d) :source :you
                       :field-name (lambda (word) (feature-key d word))
                       :attribute (lambda (&rest args) (apply #'property-value d args))
                       :name (lambda (s) (subject-name d s)))
    (declare (ignore skipped))
    (cond (fs (setf (dialog-topic d) (second (car (last fs))))
              (if (some #'second rows)
                  (progn (setf (dialog-evidence d) rows)
                         (format nil "I recorded ~{“~A”~^ and ~}."
                                 (remove-duplicates (mapcar (lambda (r) (second (third r))) rows) :test #'equal)))
                  (format nil "I recorded your statement. ~A" (answer-facts d fs))))
          (t "I couldn't read that statement. Try a shorter sentence."))))

(defun feature-answer (d p noun)
  (let* ((x (refer d noun)) (all (recall d (list p x :value)))
         (conflict (find :both all :key (lambda (f) (reading d f))))
         (fs (distinct-values all)))
    (setf (dialog-topic d) x)
    (unless (member noun '("it" "they" "them") :test #'equal)
      (if (and (not (equal x (phrase noun))) (equal x (noun-root d (phrase noun))))
          (setf (gethash x (dialog-plurals d)) (phrase noun))
          (remhash x (dialog-plurals d))))
    (cond ((null fs) (missing-feature d p x))
          (conflict (format nil "My sources disagree. ~A" (answer-facts d (list conflict (opposite conflict)))))
          ((some (lambda (f) (not (property-value d (third f) p))) fs)
           (answer-facts d fs))
          (t (setf (dialog-support d) fs)
             (let ((plural (gethash x (dialog-plurals d))))
               (format nil "~A ~A ~A."
                       (cond (plural (initial plural))
                             ((uiop:string-prefix-p "the " noun) (format nil "The ~A" (named d x)))
                             ((ppcre:scan "^an? " noun) (initial (indefinite x)))
                             (t (named d x)))
                       (if plural "are" "is") (join (mapcar #'third fs))))))))

(defun known-features (d noun)
  (let* ((x (refer d noun))
         (names (remove-duplicates
                 (append (mapcar #'caar (car (observations d x)))
                         (loop for (p) in (facts (dialog-world d) (list :p x :v))
                               when (feature-p d p) collect p)) :test #'equal)))
    (setf (dialog-topic d) x)
    (or (join (loop for p in (sort names #'string<)
                    for fs = (distinct-values (recall d (list p x :v)))
                    when fs collect
                      (progn (setf (dialog-support d) (append fs (dialog-support d)))
                             (format nil "~A — ~A" (initial p) (join (mapcar #'third fs))))))
        "I don't know.")))

(defun feature-origin (d p)
  (labels ((explain (ref)
             (case (car ref)
               (:range (format nil "OpenCyc gives ~A the range ~A." (second ref) (third ref)))
               (:alignment (format nil "I matched two definitions with descriptions.~%~{~A~^~%~}"
                                   (mapcar #'explain (apply #'append (cdr ref)))))
               (:frames (format nil "I found the same wording with different subjects and values.~%~{~A~^~%~}"
                                (mapcar #'explain (cdr ref))))
               (t (citation d ref nil)))))
    (let ((refs (loop for lex in (vocabularies d) append (gethash p (lexicon-evidence lex)))))
      (when refs
        (format nil "~{~A~^~%~}"
                (mapcar #'explain
                        (remove-duplicates refs :test #'equal :from-end t
                          :key (lambda (ref)
                                 (if (member (car ref) '(:wiki :description))
                                     (cons (car ref) (fourth ref)) (car ref))))))))))

(defun feature-question (d q)
  (flet ((answer (name x)
           (let ((p (feature-key d name)))
             (when p
               (return-from feature-question
                 (if (and (equal x "it") (not (dialog-topic d))) "Which thing do you mean?"
                     (feature-answer d p x)))))))
    (ppcre:register-groups-bind (owner field of-field object neg word)
        ("^is (?:(.+?)['’]s (.+?)|the (.+) of (.+?)) (not )?([a-z-]+)$" q)
      (let ((p (feature-key d (or field of-field))))
        (when p
          (let ((f (list p (refer d (or owner object)) (or (nth-value 1 (property-value d word p)) word))))
            (return-from feature-question (check-fact d (if neg (opposite f) f)))))))
    (ppcre:register-groups-bind (name x)
        ("^(?:what|which) (.+?) (?:(?:is|are) |(?:does|do|can) )(.+?)(?: have| be)?$" q)
      (answer name x))
    (ppcre:register-groups-bind (name x)
        ("^(?:(?:what|which)(?: is| are|['’]s) (?:the )?)?([a-z -]+) of (.+)$" q)
      (answer name x))
    (ppcre:register-groups-bind (x name) ("^what(?: is|'s) (.+?)['’]s (.+)$" q)
      (answer name x))
    (ppcre:register-groups-bind (name) ("^what(?: is|'s) (?:its|their) (.+)$" q)
      (answer name "it"))
    (ppcre:register-groups-bind (x name) ("^(?:what|how) (?:does|do) (.+?) ([a-z-]+)(?: like)?$" q)
      (answer name x))))

(defun respond (d input)
  (let* ((text (ppcre:regex-replace-all "\\s+" (string-trim '(#\Space #\Tab #\Return #\Newline) input) " "))
         (q (ppcre:regex-replace "^(?:(?:can|could|would) you |do you know )?(?:please )?(?:tell me )?(?=what |who |where |why |which |how |when |give |show |list |name |describe |explain |tell )"
                                 (string-downcase (string-right-trim " .!?" text)) ""))
         (previous (dialog-topic d)) (prior (dialog-support d))
         (pending (dialog-pending-role d))
         (parsed (multiple-value-list (split-qualifiers q (lambda (s) (known-p d (subject-name d s))))))
         (question (ppcre:scan "^(?:why|how|when|where|what|who|which|is|are|was|were|can|do|does|did) " (car parsed)))
         (reply (and pending (not question) (not (member q '("more" "help" "quit") :test #'equal))
                     (phrase (ppcre:regex-replace "^(?:in|of) " q ""))))
         (owner (and reply (or (catalog-link (dialog-catalog d) reply) (known-p d reply))
                     (role-owner d reply)))
         (joint (multiple-value-list (meet-contexts *context* (if owner (dialog-context d)
                                                                 (and question (second parsed))))))
         (*context* (first joint))
         (*source-filter* (when (dated-p) #'historical-source-p))
         (q (if question (first parsed) q)))
    (when (ppcre:scan "^(?:why|why is that|how do you know(?: that)?|where did you (?:read|learn|get) that|source[s]?|explain)$" q)
      (return-from respond (explain-answer d)))
    (setf (dialog-support d) nil (dialog-explanation d) nil (dialog-evidence d) nil (dialog-pending-role d) nil
          (dialog-context d) *context*)
    (unless (second joint)
      (return-from respond "Those conditions are incompatible."))
    (when owner (return-from respond (dated-role d pending owner)))
    (when (and (not question) (second parsed) (not (find #\? text)))
      (return-from respond (teach d text)))
    (when (and previous (member q '("more" "tell me more" "go on" "what else") :test #'equal))
      (return-from respond (about d previous t)))
    (setf (dialog-offset d) 0 (dialog-edition d) nil)
    (flet ((term (s) (refer d s))
           (forward (p s)
             (let ((x (refer d s)))
               (setf (dialog-topic d) x)
               (answer-facts d (recall d (list p x :y))))))
      (macrolet ((match (vars pattern &body forms)
                   `(ppcre:register-groups-bind ,vars (,pattern q)
                      (return-from respond (progn ,@forms)))))
        (match () "^(?:help|what can you do|hello|hi)$" *help*)
        (match () "^(?:show(?: me)?|what|list) (?:context[s]?|contextual distinctions|contradictions|conflicts|repairs)(?: (?:have you|did you) (?:found|discovered|learned|learn|find))?$"
          (show-contexts d nil))
        (match () "^(?:show(?: me)?|what|list) (?:state )?(?:transitions|changes|transition rules)(?: (?:have you|did you) (?:found|discovered|learned|learn|find))?$"
          (show-contexts d t))
        (match (name x) "^what does (?:(simple|english) )?wikipedia say about (.+)$"
          (wiki-answer d name x))
        (match (kind x) "^(?:what|which|what are|show|list|name)(?: some)? (kinds|types|subclasses|instances) of (.+?)(?: are there| do you know)?$"
          (ontology-examples d (term x) (equal kind "instances")))
        (match () "^(?:what (?:have you learned|do you know|did you learn))(?: from (?:simple )?wiki(?:pedia)?)?$"
          (show-concepts d nil))
        (match () "^(?:(?:give me|show me|name|list|what are) )?(?:some |a few )?examples$"
          (if previous (reverse-query d "is" previous) "Examples of what?"))
        (match (what x) "^(?:(?:what|which|show|list|tell me|show me) )?(?:are )?(?:some |your |the )?(concepts|categories|rules|patterns|discoveries)(?: (?:(?:have you|did you|you) (?:learn|learned|learnt|discover|discovered)|do you know))?(?: (?:from|in) (?:simple )?wiki(?:pedia)?)?(?: (?:for|about|apply to|related to) (.+))?$"
          (cond ((member what '("concepts" "categories") :test #'equal)
                 (show-concepts d (and x (term x))))
                (x (show-rules d (term x)))
                (t (let ((patterns (remove nil (list (show-contexts d nil t) (show-contexts d t t)))))
                     (if patterns (format nil "~{~A~^~%~}" patterns) (show-rules d nil))))))
        (match () "^(?:(?:what|which|list|show) )?(?:features|properties)(?: do you know| have you (?:learned|discovered))?$"
          (or (join (feature-names d)) "I haven't learned any named features yet."))
        (match (x) "^(?:what|which) (?:features|properties) (?:does|do) (.+) have$"
          (known-features d x))
        (match (field) "^(?:what|which) values (?:of|for) (.+?)(?: do you know| have you learned)?$"
          (let* ((p (feature-key d field)) (vs (feature-values d field)))
            (when p (setf (dialog-explanation d) (feature-origin d p)))
            (or (join (first-n vs 24)) "I don't know any values for that property.")))
        (match (p) "^how did you (?:learn|discover) (?:the (?:property|feature) )?(.+)$"
          (or (feature-origin d (feature-key d p)) "I don't know that feature."))
        (let ((answer (feature-question d q))) (when answer (return-from respond answer)))
        (match (x) "^(?:which|what) (.+?) (?:do you know|have you learned about)$"
          (reverse-query d "is" (singular (phrase x))))
        (match (a b) "^(?:what do|how are) (.+?) and (.+?) (?:have in common|share|related|similar|alike)$"
          (common-traits d (term a) (term b)))
        (match (x) "^(?:what does (?:opencyc|the ontology) say about|what is opencyc's definition of) (.+)$"
          (or (ontology-answer d (term x)) "I couldn't resolve that name in OpenCyc."))
        (match (x y) "^what does (?:the article (?:on|about) )?(.+?) say about (.+)$"
          (passage d (term x) y))
        (match (past x) "^(?:what|which) (?:(?:city )?is |(was) )?(?:the )?capital(?: city)? of (.+)$"
          (if (dated-p) (dated-role d "capital of" (term x))
              (reverse-query d (if past "former capital of" "capital of") (term x))))
        (match (x) "^what's (?:the )?capital(?: city)? of (.+)$" (reverse-query d "capital of" (term x)))
        (match (x) "^what (?:is|was) (?:the )?(.+?)(?:'s|’s) capital(?: city)?$"
          (reverse-query d "capital of" (term x)))
        (match () "^what is (?:its|their) capital(?: city)?$"
          (if previous (reverse-query d "capital of" previous) "Which place do you mean?"))
        (match (x) "^what is (.+) the capital of$" (forward "capital of" x))
        (match (x) "^where (?:is|was) (.+?) born$"
          (if (recall d (list "born in" (term x) :y)) (forward "born in" x) (passage d (term x) "born")))
        (match (x) "^when was (.+?) born$"
          (or (life-answer d (term x) :birth-year nil) (passage d (term x) "born" t)))
        (match (x) "^when did (.+?) die$" (life-answer d (term x) :death-year nil))
        (match (x) "^is (.+?) (?:alive or dead|dead or alive)$"
          (or (life-answer d (term x) :status :now) "Which individual do you mean?"))
        (when (dated-p)
          (ppcre:register-groups-bind (wording place) ("^who (?:is|was) (?:the )?(.+?)(?: in (.+))?$" q)
            (let* ((terms (role-terms d wording)) (role (concatenate 'string wording " of"))
                   (location (or place (getf (second parsed) :location)))
                   (last-owner (third (assoc role prior :test #'equal))))
              (when terms (return-from respond (apply #'dated-role d terms)))
              (when (or last-owner (loop for leaf in (editions (dialog-catalog d))
                                         thereis (title-prefix-p leaf (role-list-prefix role))))
                (when location
                  ;; The place fills the role's object, so don't print it twice.
                  (remf *context* :location)
                  (setf (dialog-context d) *context*)
                  (return-from respond (dated-role d role (role-owner d location))))
                (when last-owner (return-from respond (dated-role d role last-owner)))
                (setf (dialog-pending-role d) role)
                (return-from respond "Which country or organization do you mean?")))))
        (ppcre:register-groups-bind (verb naming role owner person relation)
            ("^(?:who (is|was|are|were)|what (is|was|are|were) (?:the )?names? of) (?:(?:the )?([a-z-]+) (?:of|to) (.+)|(?:(.+?)['’]s|his|her|their) ([a-z-]+))$" q)
          (let* ((subject (or owner person previous))
                 (answer (and subject (personal-role d (or verb naming) (or role relation) subject))))
            (when answer (return-from respond answer))))
        (match (x) "^(?:what|which) country is (.+?) in$"
          (let* ((name (term x)) (fs (append (recall d (list "in" name :y))
                                              (recall d (list "capital of" name :y)))))
            (setf (dialog-topic d) name)
            (answer-facts d (remove-if-not (lambda (f) (recall d (list "is" (third f) "country"))) fs))))
        (match (x) "^where (?:is|are|was|were) (.+?)(?: located| situated)?$"
          (let ((name (term x)))
            (setf (dialog-topic d) name)
            (answer-facts d (or (recall d (list "in" name :y))
                                (recall d (list "capital of" name :y))))))
        (match (x) "^where (?:does|do|did) (.+?) live$" (forward "live in" x))
        (match (x) "^what can (.+?) do$" (forward "can" x))
        (match (x) "^(?:what (?:facts )?(?:do you know|have you learned|did you learn|can you tell me) about|show (?:me )?facts about|what did you learn from (?:simple )?wiki(?:pedia)? about) (.+)$"
          (let* ((name (term x)) (fs (recall d (list :p name :y))))
            (setf (dialog-topic d) name)
            (if fs (answer-facts d fs) (about d name))))
        (match (x) "^what (?:kind|type) of .+? is (.+)$" (forward "is" x))
        (match (p y) "^(?:what|who|which) is ([^ ]+ than|part of|a member of) (.+)$"
          (reverse-query d (phrase p) (term y)))
        (match (role x) "^what is the (.+?) of (.+)$"
          (let ((fs (recall d (list (concatenate 'string role " of") :x (term x)))))
            (cond (fs (answer-facts d fs))
                  ((known-p d (concatenate 'string role " of " x)) (about d (concatenate 'string role " of " x)))
                  (t (passage d (term x) role)))))
        (match (x) "^what does (.+) mean$" (about d (term x)))
        (match (x) "^what (.+) is$" (about d (term x)))
        (match (x p) "^what (?:do|does|did) (.+?) ([^ ]+(?: (?:in|on|at|with|from|around|to))?)$"
          (forward (if (equal p "have") "has" p) x))
        (match (x) "^(?:what|who) (?:is|are) in (.+)$" (reverse-query d "in" (term x)))
        (match (kind live place) "^(?:which|what|name|list|show me) (?:are )?(?:some )?(.+?) (?:are |is )?(?:located |(live) )?in (.+)$"
          (reverse-query d (if live "live in" "in") (term place) (singular kind)))
        (match (kind p y) "^(?:which|what) (.+?) (can|have|eat) (.+)$"
          (reverse-query d (if (equal p "have") "has" p) (phrase y) (singular kind)))
        (match (p y) "^(?:what|who|which things) (can|has) (.+)$"
          (reverse-query d p (phrase y)))
        (match (x) "^(?:(?:(?:give me|show me|name|list|what|what are) )?(?:some |a few )?examples of|which things are|list|name|show me|what are some) (?:some |a few |all )?(.+?)(?: do you know)?$"
          (reverse-query d "is" (singular (phrase x))))
        (match (x) "^(?:(?:what|who) (?:is|are|was|were)|what's|who's|tell me (?:more )?about|what about|define|describe|explain) (.+)$"
          (about d (term x)))
        (match (why aux rest) "^(why )?(is|are|was|were|can|do|does|did) (.+)$"
          (multiple-value-bind (fact time) (polar-question d aux rest)
            (cond ((stringp fact) fact)
                  (fact (let ((answer (check-fact d fact (or (query-year) time))))
                          (if why (format nil "~A~%~A" answer (explain-answer d)) answer)))
                  (t "I couldn't identify the subject and relation. Try “Is Paris a city?”."))))
        (cond ((or (find #\? text)
                   (ppcre:scan "^(?:why|how|when|where|what|who|which|tell|show|please|could|would|list|give|explain|find|help|learn|are|do|is|can)\\b" q))
               "I couldn't parse that question. Type help for examples.")
              (t (teach d text)))))))

(defun ask (context input)
  "Return an English reply. Use a dialogue for follow-ups, or a world for a single turn."
  (respond (etypecase context
             (dialogue context)
             (world (make-dialogue :world context)))
           input))

(defun chat (&optional (context (make-dialogue)))
  "Read lines of English until quit or EOF. Return the conversation."
  (let ((d (if (world-p context) (make-dialogue :world context) context)))
    (format t "~&Ask a question or teach me a fact. Type help for examples or quit to leave.~%")
    (loop (write-string "> ") (finish-output)
          (let ((line (read-line *standard-input* nil)))
            (when (or (null line) (member (string-trim " " line) '("quit" "exit" "bye") :test #'string-equal))
              (return d))
            (unless (zerop (length line))
              (handler-case (format t "~A~%" (ask d line))
                (error (e) (format *error-output* "~&I couldn't answer that. ~A~%" e))))))))
