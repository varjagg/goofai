(in-package #:goofai)

(defun reading (d f)
  (recall d f)
  (recall d (opposite f))
  (status (dialog-world d) f))

(defun inherited-p (predicate)
  (member predicate '("is" "can" "has" "eat" "lay" "live in") :test #'equal))

(defun ontology-fact-p (d f)
  (some (lambda (s) (and (consp s) (eq (car s) :cyc)))
        (fact-sources (dialog-world d) f)))

(defun type-link-p (d fact)
  ;; English “is” can name an individual value (soft) or classify a
  ;; kind (element). Neither licenses subclass inheritance. Keep direct
  ;; reports and the ontology's own explicitly typed edges intact.
  (let* ((cat (dialog-catalog d)) (key (third fact)) (term (ontology-term cat key)))
    (or (null term) (ontology-fact-p d fact)
        (and (equal "1" (fourth term)) (equal "0" (fifth term))
             ;; A disambiguation page alone cannot tell us whether
             ;; “conductor” means a musician or an electrical conductor.
             (or (not (meanings cat key)) (catalog-title cat key))))))

(defun grounded-type-path (d path)
  ;; A reported instance or class can anchor an exclusion. Later steps
  ;; must be formal subclass links, not a chain of English paraphrases.
  (or (null path)
      (let* ((key (third (first path))) (cat (dialog-catalog d)) (term (ontology-term cat key)))
        (and (equal (caar path) "is") (equal "1" (fourth term))
             (or (ontology-fact-p d (first path)) (string-equal key (third term))
                 (catalog-title cat key))
             (every (lambda (f) (ontology-fact-p d f)) (cdr path))))))

(defun class-sense (d word)
  ;; Resolve independently of the requested conclusion. Require one listed
  ;; meaning for which two subjects have both the short and the longer label.
  (let ((cat (dialog-catalog d)) choices)
    (unless (catalog-title cat word)
      (dolist (title (meanings cat word))
        (let ((term (string-downcase title)))
          (when (and (uiop:string-suffix-p term (concatenate 'string " " word))
                     (or (catalog-title cat term) (redirect d term))
                     (loop for f in (recall d (list "is" :example term) 8)
                           count (and (eq :yes (reading d f))
                                      (eq :yes (reading d (list "is" (second f) word)))) into uses
                           thereis (>= uses 2)))
            (pushnew term choices :test #'equal))))
      (when (and choices (null (cdr choices))) (list "sense" word (first choices))))))

(defun class-endings (d x y)
  ;; A proven, more specific name can satisfy the requested class. Work
  ;; backwards through names only, never through ordinary superclass edges.
  (let* ((link (or (redirect d y) (class-sense d y))) (term (third link)))
    (when (and term (not (member (reading d (list "is" x term)) '(:no :both))))
      (let ((alias (and (equal "sense" (first link)) (redirect d term))))
        (cons (list term link) (when alias (list (list (third alias) alias link))))))))

(defun support-path (d path)
  ;; Name links are derived on demand. Attribute only those used in the
  ;; answer, keeping speculative matches out of the conversation.
  (let ((cat (dialog-catalog d)) (w (dialog-world d)))
    (loop for f in path for (p word term) = f do
      (cond ((equal p "sense")
             (dolist (leaf (editions cat))
               (when (member term (meanings leaf word) :test #'string-equal)
                 (tell w f (wiki-source leaf (initial word))))))
            ((member p '("alias" "redirect") :test #'equal)
             (multiple-value-bind (link leaf) (redirect d word)
               (when (equal link f)
                 (tell w f (wiki-source leaf (if (equal p "alias")
                                                (catalog-title leaf term)
                                                (initial word))))))))))
  (setf (dialog-support d) path))

(defun follow-links (d z place members follow)
  ;; Prefer explicit types over interpreting a name through its role.
  (let ((rows (recall d (list :p z :v) 24)))
    (loop for f in (stable-sort rows #'< :key (lambda (f) (if (equal (car f) "is") 0 1)))
          for (r nil to) = f when (eq :yes (reading d f)) do
      (cond (place (when (member r '("capital of" "in") :test #'equal)
                     (funcall follow to f)))
            ((and (equal r "is") (type-link-p d f))
             (setf (gethash to (dialog-generics d)) t)
             (funcall follow to f))
            ((and members (equal r "members are")) (funcall follow to f))
            ((uiop:string-suffix-p r " of")
             (let ((role (subseq r 0 (- (length r) 3))))
               (dolist (g (recall d (list "denotes" role :kind)))
                 (when (eq :yes (reading d g))
                   (setf (gethash role (dialog-generics d)) t)
                   (funcall follow (third g) f g)))))))
    (unless place
      (let ((link (or (redirect d z) (and (gethash z (dialog-generics d)) (class-sense d z)))))
        (when link
          (setf (gethash (third link) (dialog-generics d)) t)
          (funcall follow (third link) link))))))

(defun disjoint-proof (d nodes y)
  ;; If X is under A and Y is under B, disjoint(A,B) rules out X being
  ;; a Y. Keep both branches for Why. No closed-world negative inference.
  (let ((cat (dialog-catalog d)) (left (table)) (seen (table)))
    (when (equal "1" (fourth (ontology-term cat y)))
      (dolist (node nodes)
        (let ((id (first (ontology-term cat (car node)))))
          (when (and id (grounded-type-path d (cdr node))) (setf (gethash id left) node))))
      (loop with front = (list (list y)) repeat 12 while front for next = nil do
        (loop for (term . path) in front
              for id = (first (ontology-term cat term))
              unless (gethash id seen) do
                (setf (gethash id seen) t)
                (loop for (nil . source) in (ontology-rows cat (list "!is" :x term) 512)
                      for node = (gethash (second source) left) when node do
                        (let ((proof (append (cdr node) (reverse path) (list (list "!is" (car node) term)))))
                          (when (every (lambda (f) (eq :yes (reading d f))) proof)
                            (return-from disjoint-proof proof))))
                (when (< (hash-table-count seen) 256)
                  (loop for (f) in (ontology-rows cat (list "is" term :y) 32) do
                    (push (list* (third f) f path) next))))
        (setf front (nreverse next))))))

(defun infer-path (d target &optional (depth 12))
  "Breadth-first search from the subject. Keep the route to each open subgoal."
  (destructuring-bind (p x y) target
    (let* ((seen (table)) (front (list (list x))) nodes
           (place (equal p "in")) (class (equal p "is"))
           (endings (and class (class-endings d x y))))
      (setf (gethash x seen) t)
      (flet ((finish (f path)
               (return-from infer-path (values f path (nreverse nodes)))))
        (loop repeat depth while front for next = nil for yes = nil for no = nil do
          ;; At a given distance collect both signs before choosing an answer.
          (loop for (z . path) in front do
            (unless (assoc "sense" path :test #'equal) (push (cons z path) nodes))
            (let ((ending (cdr (assoc z endings :test #'equal))))
              (when ending (setf yes (append path ending))))
            (when path
              (let ((end (list p z y)))
                (case (reading d end)
                  (:yes (when (or (not class) (type-link-p d end))
                          (setf yes (append path (list end)))))
                  (:no (when (or (not (ontology-fact-p d (opposite end))) (grounded-type-path d path))
                         (setf no (append path (list (opposite end))))))
                  (:both (setf yes (append path (list end))
                               no (append path (list (opposite end)))))))))
          (cond ((and yes no) (finish :conflict (union yes no :test #'equal)))
                (yes (finish target yes))
                (no (finish (opposite target) no)))
          (loop for (z . path) in front
                for in-ontology = (and class
                                       (some (lambda (f) (ontology-fact-p d f)) path)) do
            (labels ((follow (to &rest evidence)
                       (when (and (< (hash-table-count seen) 256) (not (gethash to seen))
                                  (not (member (reading d (list (if place "in" "is") x to))
                                               '(:no :both))))
                         (let ((route (append path evidence)))
                           (when (and (or place class) (equal to y)) (setf yes route))
                           (setf (gethash to seen) t)
                           (push (cons to route) next)))))
              (cond (in-ontology
                     (dolist (row (ontology-rows (dialog-catalog d) (list "is" z :v) 32))
                       (let ((f (car row)))
                         (when (eq :yes (reading d f)) (follow (third f) f)))))
                    ((or place (inherited-p p))
                     (follow-links d z place (and path (gethash x (dialog-plurals d))) #'follow)))))
          (when yes (finish target yes))
          (setf front (nreverse next))))
      (let ((proof (and class (disjoint-proof d nodes y))))
        (values (when proof (opposite target)) proof (nreverse nodes))))))

(defun fetch-cases (d body &optional (budget 192))
  ;; Run an anchored path backwards into the catalog, without selecting on
  ;; the desired answer. Abandon an overbroad premise instead of sampling it.
  (labels ((join-rows (rest env)
             (if rest
                 (let* ((q (ground (car rest) env)) (rows (recall d q (1+ budget))))
                   (when (minusp (decf budget (length rows))) (return-from fetch-cases nil))
                   (dolist (f rows)
                     (recall d (opposite f))
                     (join-rows (cdr rest) (bind q f env))))
                 (let ((peer (cdr (assoc :x env))))
                   (recall d (list :p peer :v) most-positive-fixnum)))))
    (join-rows (reverse body) nil)
    t))

(defun class-goals (d target)
  ;; Work backwards from P(x,y). If P(kind,y) is known, would evidence
  ;; for x being a kind finish the proof? Never assume the missing type.
  (destructuring-bind (p x y) target
    (when (inherited-p p)
      (let ((w (dialog-world d)))
        (loop for end in (append (recall d (list p :kind y) 48)
                                 (recall d (opposite (list p :kind y)) 48))
              for kind = (second end) for need = (list "is" x kind)
              when (and (not (equal x kind)) (not (equal y kind))
                        (cdr (matches w (list "is" :peer kind)))
                        (eq :unknown (reading d need)) (eq :yes (reading d end)))
                collect (cons need end) into goals
              until (>= (length goals) 12) finally (return goals))))))

(defun goal-theory (d target)
  "Induce rules whose conclusions could unify with TARGET or its opposite."
  (destructuring-bind (p x y) target
    (let* ((w (copy-evidence (dialog-world d)))
           (probe (make-dialogue :world w :catalog (dialog-catalog d)))
           (candidates (table)) (anchors (table)) bodies)
      ;; Isolate exploratory retrieval from conversation and from earlier guesses.
      (when (dialog-catalog d)
        (dolist (edge (recall probe (list :p x :v) 24))
          (recall probe (list :p (third edge) :v) 20)))
      (labels ((offer (head route)
                 (unless (or (ambiguous-p head route) (member head route :test #'equal)
                             ;; The reverse of a type assertion is not a rule
                             ;; for classifying its superclass or its peers.
                             (and (equal (car head) "is")
                                  (some (lambda (f) (and (equal (car f) "is")
                                                         (or (eq (third f) :x) (eq (second f) :y))))
                                        route))
                             (member (opposite head) route :test #'equal))
                   (dolist (h (list head (opposite head)))
                     (setf (gethash (cons h route) candidates) :several)))))
        ;; Only generalize paths the question's subject actually exhibits.
        (paths w x (if (dialog-catalog d) '(:z) '(:z :u)) (table)
               (lambda (end route anchor)
                 (when (equal end y) (offer (list p :x :y) route))
                 (when anchor (setf (gethash anchor anchors) t)))
               :all-anchors t)
        (loop for route in (sort (keys anchors) #'< :key #'length) repeat 96
              when (or (null (dialog-catalog d)) (fetch-cases probe route))
                do (push route bodies) (offer (list p :x y) route))
        (let ((goals (and bodies (class-goals probe target))))
          (dolist (entry goals)
            (dolist (body bodies) (offer (list "is" :x (third (car entry))) body)))
          (induce w candidates 2)
          (speculate w 1 x)
          (values (predictions w) goals))))))

(defun proposed-answer (d goal)
  (multiple-value-bind (local goals) (goal-theory d goal)
    (flet ((proof (f) (first (gethash f local))))
      (let ((yes (proof goal)) (no (proof (opposite goal))) yes-end no-end)
        (unless (or yes no)
          (loop for (need . end) in goals for candidate = (proof need)
                when (and candidate (not (proof (opposite need)))) do
                  (if (negativep (car end))
                      (setf no candidate no-end end)
                      (setf yes candidate yes-end end))))
        ;; Fall back to cross-predicate analogies already available in a
        ;; notebook. The catalog never needs whole-corpus discovery.
        (unless (or yes no (dialog-catalog d))
          (let ((w (dialog-world d)))
            (unless (laws w) (discover w))
            (setf yes (first (gethash goal (predictions w)))
                  no (first (gethash (opposite goal) (predictions w))))))
        (cond ((and yes no) :conflict)
              (yes (values :yes yes yes-end))
              (no (values :no no no-end)))))))

(defun conjecture (d target nodes)
  (loop for (x . path) in nodes repeat 12
        for goal = (list (first target) x (third target)) do
    (multiple-value-bind (sign proof end) (proposed-answer d goal)
      (when (eq sign :conflict) (return :conflict))
      (when proof
        (let* ((law (car proof)) (examples (law-examples law))
               (pair (or (witnesses examples) (list (first examples))))
               (cases (loop for e in pair append (ground (clause law) e)))
               (premises (append path (ground (law-body law) (cdr proof)) (when end (list end)))))
          (dolist (f (append cases premises)) (recall d f))
          (return (values (if (eq sign :yes) target (opposite target)) premises cases
                          (when end (ground (law-head law) (cdr proof))))))))))

(defun embedded (d f)
  (let ((s (describe-relation d f)) (x (second f)))
    (if (or (ppcre:scan "^An? " s)
            (and (gethash x (dialog-plurals d)) (not (demonym-p d x))
                 (or (gethash x (dialog-generics d)) (redirect d x))))
        (string-downcase s :end 1) s)))

(defun shared-name-reply (d fact)
  ;; Synonymy is local to this ontology. It does not imply that every
  ;; everyday use of the two words has the same extension.
  (destructuring-bind (p x y) fact
    (when (member p '("is" "!is") :test #'equal)
      (let* ((cat (dialog-catalog d)) (term (ontology-term cat x)))
        (when (and (equal "1" (fourth term)) (equal term (ontology-term cat y)))
          (multiple-value-bind (other ref) (other-usage d x)
            (setf (dialog-explanation d)
                  (format nil "OpenCyc lists “~A” and “~A” as names for ~A.~@[~%~A~]"
                          x y (first term) ref))
            (format nil "~A, in OpenCyc’s terminology. ~A.~@[ “~A” can also refer to ~A~]"
                    (if (negativep p) "No" "Yes") (describe-relation d (list "is" x y))
                    (when other (initial x)) other)))))))

(defun source-specific-alias (d path answer)
  ;; A Wikipedia definition can use two names interchangeably where
  ;; the ontology distinguishes different concepts.
  (let* ((alias (assoc "alias" path :test #'equal)) (cat (dialog-catalog d))
         (a (and alias (ontology-term cat (second alias))))
         (b (and a (ontology-term cat (third alias)))))
    (when (and b (not (equal a b)))
      (let ((label (loop for ref in (fact-sources (dialog-world d) alias)
                         when (and (consp ref) (eq :wiki (car ref))) return (fourth ref))))
        (format nil "~A, in ~A’s terminology. OpenCyc distinguishes “~A” (~A) from “~A” (~A)."
                answer (or label "Wikipedia") (second alias) (first a) (third alias) (first b))))))

(defun inferred-reply (d fact result path)
  (let* ((answer (if (equal result fact) "Yes" "No"))
         (scope (proof-context (dialog-world d) path))
         (usage (source-specific-alias d path answer))
         (sense (assoc "sense" path :test #'equal))
         (word (second sense)) (term (third sense)))
    (destructuring-bind (p x y) result
      (cond (scope
             (setf (dialog-explanation d)
                   (format nil "These premises hold together ~A. ~A" (context-phrase scope)
                           (proof-sentences d path)))
             (format nil "~A. ~A" answer (scoped-sentence d result *context*)))
            (usage)
            ((and (null sense) (every (lambda (f) (ontology-fact-p d f)) path))
             (format nil "~A. OpenCyc implies that ~A." answer (embedded d result)))
            ((null sense) (format nil "~A. I infer that ~A." answer (embedded d result)))
            ;; The proof supplies a specific name for the requested class.
            ((and (equal p "is") (equal word y))
             (format nil "~A. ~A." answer
                     (describe-relation d (if (equal x term) result (list p x term)))))
            ;; Only one reading of the subject is synonymous with the object.
            ((and (equal x word) (equal p "is") (equal result fact)
                  (member (car (second path)) '("alias" "redirect") :test #'equal)
                  (null (cddr path)))
             (multiple-value-bind (other source) (other-usage d word)
               (when source
                 (setf (dialog-explanation d) (format nil "~A~%~A" (dialog-explanation d) source)))
               (format nil "~A.~@[ “~A” can also refer to ~A~]"
                       (describe-relation d (list p term y)
                                          (and (gethash x (dialog-plurals d)) (plural-noun term)))
                       (when other (initial word)) other)))
            (t (format nil "~A, if by “~A” you mean “~A”." answer word term))))))

(defun feature-premise-p (d f)
  (and (eq :yes (reading d f))
       (or (not (equal (car f) "is"))
           (and (type-link-p d f)
                (loop for ref in (fact-sources (dialog-world d) f)
                      thereis (or (atom ref) (not (eq (car ref) :wiki))
                                  (class-report-p (source-edition (dialog-catalog d) ref)
                                                  (second ref) f)))))))

(defun feature-law (d p premise budget)
  ;; Ask which observed value survives *all* the known comparable cases.
  ;; Never select peers by the value in the question or truncate a class.
  (destructuring-bind (r x y) premise
    (let* ((w (dialog-world d)) (body (list r :x y))
           (peers (recall d body (1+ budget))))
      (when (and (<= 3 (length peers) budget)
                 (every (lambda (link) (feature-premise-p d link)) peers))
        ;; Keep each peer's answer separate. An unobserved peer leaves a
        ;; gap in the proposed rule, even if two other peers agree.
        (let ((value nil))
          (loop for (nil z) in peers unless (equal z x) do
            (let ((fs (distinct-values (recall d (list p z :v)))))
              (unless (and fs (null (cdr fs)) (or (null value) (equal value (third (car fs)))))
                (return-from feature-law (values nil (length peers))))
              (setf value (third (car fs)))))
          (let ((law (examine w (list (list p :x value) body))))
            (values (and law (null (law-exceptions law)) law) (length peers))))))))

(defun conjecture-feature (d p x wanted)
  (let ((budget 48) proposals)
    (loop for premise in (recall d (list :p x :y) 16) repeat 16
          for (r nil y) = premise
          when (and (> budget 2) (not (equal r p)) (not (equal x y))
                    (or (equal r "is") (equal r "has") (feature-p d r))
                    (feature-premise-p d premise)) do
      (multiple-value-bind (law cost) (feature-law d p premise (min budget 24))
        (decf budget (or cost 0))
        (when law (push (cons premise law) proposals))))
    (when proposals
      (let* ((law (cdar proposals)) (head (law-head law)) (v (third head))
             (f (list p x v)))
        (when (and (or (null wanted) (equal wanted v))
                   (eq :unknown (reading d f))
                   (every (lambda (row) (equal head (law-head (cdr row)))) proposals))
          (let ((cases (loop for e in (witnesses (law-examples law)) append (ground (clause law) e))))
            (setf (dialog-support d) (cons (caar proposals) cases)
                  (dialog-explanation d) (format nil "I generalized from these cases. ~A ~A"
                                                 (sentences d cases) (sentences d (list (caar proposals)))))
            (format nil "My conjecture is that ~A." (embedded d f))))))))

(defun missing-feature (d p x &optional wanted)
  (or (feature-note d p x wanted)
      (unless (recall d (list p x :v))
        (or (loop for link in (recall d (list "is" x :type)) for kind = (third link)
                  when (feature-premise-p d link) do
                    ;; A parent article may describe this exact variety.
                    (when (uiop:string-suffix-p x (concatenate 'string " " kind))
                      (let ((note (feature-note d p x wanted kind)))
                        (when note (return note))))
                    (let ((fs (distinct-values (recall d (list p kind (or wanted :v))))))
                      (when (and fs (every (lambda (f) (and (eq :yes (reading d f))
                                                         (eq :unknown (reading d (list p x (third f)))))) fs))
                        (setf (dialog-support d) (cons link fs))
                        (return (proof-sentences d (dialog-support d))))))
            (feature-examples d p x wanted)
            (conjecture-feature d p x wanted)))
      "I don't know."))

(defun life-state (fact)
  ;; Only an explicit assertion or a dated witness establishes a state.
  ;; Inheriting the class "living thing" would silently discard the time.
  (destructuring-bind (p x y) fact
    (declare (ignore x))
    (when (member p '("is" "!is") :test #'equal)
      (cond ((member y '("alive" "living" "living thing" "living organism" "living person") :test #'equal)
             (if (negativep p) :dead :alive))
            ((member y '("dead" "deceased" "dead organism" "dead person" "deceased person") :test #'equal)
             (if (negativep p) :alive :dead))))))

(defun life-events (d subject)
  ;; Cache observations under the article's own name. Keep evidence taught
  ;; in this session under either spelling.
  (let ((w (dialog-world d)) key)
    (dolist (cat (editions (dialog-catalog d)))
      (multiple-value-bind (lead title id) (edition-article d cat (or key subject))
        (when (and lead (or (not key) (equal key id)))
          (setf key id)
          (map-life-years lead (page-xml cat title)
            (lambda (p year line)
              (tell w (list p key year) (description-source cat title line)))))))
    (setf (dialog-topic d) (or key subject))
    (recall d (list "is" (dialog-topic d) "deceased"))
    (loop for name in (remove-duplicates (list subject (dialog-topic d)) :test #'equal)
          append (facts w (list :p name :y)))))

(defun life-answer (d x state time)
  ;; The date comparison is shared with any bounded state. The language
  ;; here supplies the event roles and the meaning of before and after.
  (let* ((rows (life-events d x))
         (name (named d (dialog-topic d)))
         (dated (and (dated-p) (not (eq (getf *context* :time) :now))))
         (query (if dated *context* (at-year (nth-value 5 (get-decoded-time)))))
         (events (loop for f in rows
                       when (and (member (car f) '("birth year" "death year" "alive in") :test #'equal)
                                 (calendar-year (third f))) collect f))
         (report (assoc "alive in" events :test #'equal))
         (claims (loop for f in rows
                       when (and (life-state f)
                                 (member (third f) '("alive" "dead" "deceased" "living") :test #'equal)
                                 (or (not dated)
                                     (some (lambda (row) (covers-context-p (first row) query))
                                           (gethash f (scopes (dialog-world d))))))
                         collect f))
         (alive (find :alive claims :key #'life-state))
         (dead (find :dead claims :key #'life-state)))
    (labels ((decision (result evidence)
               (let ((answer (answer-facts d evidence)))
                 (if (eq state :status) answer
                     (format nil "~A. ~A" (if (eq state result) "Yes" "No") answer)))))
      (multiple-value-bind (phase proof)
          (bounded-state events query "birth year" "death year" (when dated "alive in"))
        (cond
          ((or (eq phase :conflict) (and alive (or dead (eq phase :after)))
               (and dead (eq phase :during))
               (and report (assoc "death year" events :test #'equal)
                    (>= (calendar-year (third report))
                        (calendar-year (third (assoc "death year" events :test #'equal))))))
           (setf (dialog-support d) (append events claims))
           "I found conflicting evidence. I can't establish a lifespan.")
          ((eq state :birth-year)
           (let ((f (assoc "birth year" events :test #'equal))) (when f (answer-facts d (list f)))))
          ((eq state :death-year)
           (let ((f (assoc "death year" events :test #'equal)))
             (if f (answer-facts d (list f)) (format nil "I don't know when ~A died." name))))
          ((and (not dated) (eq time :ever) (eq state :alive) (or events claims))
           (decision :alive (append events claims)))
          ((eq phase :before) (format nil "No. ~A" (answer-facts d proof)))
          ((eq phase :after) (decision :dead proof))
          ((eq phase :boundary) (format nil "The answer depends on the date. ~A" (answer-facts d proof)))
          ((eq phase :during) (decision :alive proof))
          (dead (decision :dead (list dead)))
          (alive (decision :alive (list alive)))
          ((and report (not dated))
           (format nil "I can't confirm the current status. ~A" (answer-facts d (list report))))
          ((and (not events) (not dated)
                (or (gethash x (dialog-generics d))
                    (equal "1" (fourth (ontology-term (dialog-catalog d) x)))))
           nil)
          (t (setf (dialog-support d) events)
             (format nil "I don't have enough dated evidence about ~A." name)))))))

(defun check-fact (d fact &optional time)
  (let* ((state (life-state fact))
         (reply (when state (life-answer d (second fact) state (or time :now))))
         (fact (if (and state (member (third fact) '("alive" "living") :test #'equal))
                   (list (first fact) (second fact) "living thing") fact))
         (opp (opposite fact))
         (target (if (negativep (first fact)) opp fact)))
    (when reply (return-from check-fact reply))
    (setf (dialog-topic d) (second fact))
    (when (and (dated-p) (uiop:string-suffix-p (first target) " of"))
      (read-episodes d (second fact)))
    (case (reading d fact)
      ((:yes :no)
       (let* ((w (dialog-world d)) (yes (witness-for w fact)) (f (or yes (witness-for w opp))))
         (or (exception-answer d f)
             (let ((individual (some (lambda (ref) (and (consp ref) (eq (car ref) :cyc)
                                                         (equal (third ref) "rdf:type")))
                                     (fact-sources w f))))
               (format nil "~A~:[~;, according to OpenCyc~]. ~A~:[~; This classification is undated.~]"
                       (if yes "Yes" "No") (ontology-fact-p d f) (answer-facts d (list f)) individual)))))
      (:both (let ((w (dialog-world d)))
               (format nil "My sources disagree. ~A"
                       (answer-facts d (list (witness-for w fact) (witness-for w opp))))))
      (:unknown
       (let ((reply (if (feature-p d (first target))
                        (or (change-answer d fact) (qualified-answer d fact)
                            (unless (dated-p) (apply #'missing-feature d target)))
                        (shared-name-reply d fact))))
         (when reply (return-from check-fact reply)))
       (multiple-value-bind (result path nodes) (infer-path d target)
         (when result
           (support-path d path)
           (when (eq result :conflict)
             (return-from check-fact "I found conflicting evidence in the related classes."))
           (setf (dialog-explanation d) (format nil "I followed this chain. ~A" (proof-sentences d path)))
           (return-from check-fact (inferred-reply d fact result path)))
         (let ((contextual (or (change-answer d fact) (qualified-answer d fact))))
           (when contextual (return-from check-fact contextual)))
         (when (dated-p)
           (return-from check-fact "I don't have evidence covering that time."))
         (multiple-value-bind (guess premises cases missing) (conjecture d target nodes)
           (cond ((eq guess :conflict) "I have conflicting conjectures and no direct answer.")
                 (guess
                  (when missing (setf (gethash (third missing) (dialog-generics d)) t))
                  (support-path d (append premises cases))
                  (setf (dialog-explanation d)
                        (format nil "I found this pattern in other cases. ~A~%~@[I conjectured that ~A. ~]~A"
                                (sentences d cases) (when missing (embedded d missing)) (sentences d premises)))
                  (format nil "My conjecture is that ~A. ~A" (embedded d guess)
                          (if missing (format nil "This depends on my guess that ~A." (embedded d missing))
                              (sentences d premises))))
                 (t "I don't know. I have no evidence either way."))))))))
