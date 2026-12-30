(in-package #:goofai)

(defun dated-p (&optional (scope *context*))
  (or (getf scope :from) (getf scope :to)))

(defun query-year ()
  (when (eql (getf *context* :from) (getf *context* :to)) (getf *context* :from)))

(defun historical-source-p (fact ref)
  ;; Archived descriptions and instance memberships carry no implicit
  ;; historical date. Taxonomic rules and dated event records still apply.
  (or (atom ref) (member (first fact) '("birth year" "death year" "alive in") :test #'equal)
      (case (car ref)
        (:cyc (not (equal (third ref) "rdf:type")))
        ((:wiki :description) nil)
        (:you (or (eq (getf *context* :time) :now)
                  (ppcre:scan "(?i)^(?:an? |.+? are )" (second ref))))
        (t t))))

(defun scoped-rows (w fact)
  (loop for f in (list fact (opposite fact))
        append (loop for entry in (gethash f (scopes w)) collect (cons f entry))))

(defun bounded-state (facts query start finish &optional witness)
  "Locate QUERY in a single episode. FACTS are dated triples for one subject.
Return a phase, its evidence and the interval warranted by that evidence."
  (flet ((year (fact) (calendar-year (third fact))))
    (let* ((events (loop for f in facts when (and (member (first f) (list start finish witness) :test #'equal)
                                                  (year f)) collect f))
           (begin (assoc start events :test #'equal)) (end (assoc finish events :test #'equal))
           (last (first (sort (loop for f in events when (equal (first f) witness) collect f)
                              #'> :key #'year)))
           (a (year begin)) (b (year end)) (c (year last))
           (span (and a (or b c) (list :from a :to (if b (1- b) c)))))
      (cond
        ((or (and a b (> a b)) (and b c (>= c b)) (and a c (> a c))
             (loop for f in events thereis
               (and (not (equal (first f) witness))
                    (/= (year f) (year (assoc (first f) events :test #'equal))))))
         (values :conflict events))
        ((and a (covers-context-p (list :to (1- a)) query))
         (values :before (list begin) (list :to (1- a))))
        ((and b (covers-context-p (list :from (1+ b)) query))
         (values :after (list end) (list :from (1+ b))))
        ((and b (covers-context-p (at-year b) query)) (values :boundary (list end)))
        ((and span (covers-context-p span query))
         (values :during (list begin (or end last)) span))
        (t (values :unknown events))))))

(defun dated-role (d role object)
  ;; Reverse lookups use the existing article index to propose subjects.
  ;; Only dated passages can establish their terms in office.
  (let ((w (dialog-world d)) (cat (dialog-catalog d)))
    (when (and (query-year) (uiop:string-suffix-p role " of"))
      (dolist (leaf (editions cat))
        (dolist (name (list-candidates leaf role object (query-year))) (read-episodes d name t))))
    (dolist (p (list role (concatenate 'string "former " role)))
      (loop for ((r who y)) in (catalog-rows cat (list p :x object) :limit 12)
            repeat 12 when (and (equal r p) (equal y object)) do (read-episodes d who)))
    (let* ((hits (facts w (list role :person object)))
           (disputed (find-if (lambda (f) (eq :both (status w f))) hits)))
      (setf (dialog-topic d) (if (= 1 (length hits)) (second (first hits)) object))
      (cond ((null hits) "I don't have a matching dated record.")
            (disputed (format nil "My sources disagree. ~A"
                              (answer-facts d (list disputed (witness-for w (opposite disputed))))))
            ((and (cdr hits) (query-year))
             (format nil "Several records include that year. ~A" (answer-facts d hits)))
            (t (answer-facts d hits))))))

(defun repair-summary (r)
  (let* ((keys (getf r :keys)) (axes (join (mapcar #'string-downcase keys)))
         (name (format nil "“~A~@[ ~A~]”" (getf r :predicate) (getf r :value))))
    (case (getf r :status)
      (:refuted
       (if (equal keys '(:time))
           (format nil "For ~A, some reports overlap in the same year. Year alone is insufficient." name)
           (format nil "For ~A, ~A leaves some conflicts unresolved." name axes)))
      (:unresolved (format nil "For ~A, I need more detail to separate the reports." name))
      (t (format nil "~A~A — ~A (~A)." name (if (getf r :candidate) " (possible alternatives)" "")
                 axes (string-downcase (getf r :status)))))))

(defun change-summary (r)
  (destructuring-bind (p x y) (getf r :state)
    (declare (ignore x))
    (format nil "“~A” ~A “~A ~A” (~A)." (getf r :event)
            (if (eq :initiates (getf r :effect)) "initiates" "terminates")
            p y (string-downcase (getf r :status)))))

(defun rule-rows (r)
  (remove nil (loop for example in (append (first-n (getf r :examples) 4)
                                            (first-n (getf r :exceptions) 2))
                    append (copy-list example))))

(defun find-repairs (w)
  ;; A change of value suggests a comparison. It does not establish that
  ;; a role is unique (some countries have several capitals).
  (let (roles properties)
    (loop for (p) being the hash-keys in (scopes w)
          unless (or (negativep p) (member p '("is" "event") :test #'equal)) do
            (if (uiop:string-suffix-p p " of") (pushnew p roles :test #'equal)
                (pushnew p properties :test #'equal)))
    (context-repairs w :candidate roles :forward properties)))

(defun show-contexts (d changes &optional quiet)
  (let* ((w (dialog-world d))
         (rules (first-n (if changes (transition-rules w) (find-repairs w)) 8)))
    (setf (dialog-evidence d) (append (dialog-evidence d) (loop for r in rules append (rule-rows r))))
    (if rules (format nil "~{~A~^~%~}" (mapcar (if changes #'change-summary #'repair-summary) rules))
        (unless quiet
          (if changes "I haven't observed a state change around a dated event."
              "I haven't found contrasting observations yet.")))))

(defun change-answer (d fact)
  (let ((year (query-year)))
    (when (and year (= (length *context*) 4))
      (multiple-value-bind (result proofs) (transition-prediction (dialog-world d) fact year)
        (when proofs
          (setf (dialog-evidence d) (loop for (rule event) in proofs collect event append (rule-rows rule))
                (dialog-explanation d) (format nil "~{~A~^ ~}" (loop for (r) in proofs collect (change-summary r))))
          (if (eq result :both) "The proposed changes disagree."
              (format nil "My conjecture is that ~A"
                      (scoped-sentence d (if (eq result :yes) fact (opposite fact)) *context*))))))))

(defun related-repair-p (r fact)
  (and (equal (getf r :predicate) (positive-name (first fact)))
       (some (lambda (pair) (member fact pair :key #'first :test #'equal))
             (append (getf r :examples) (getf r :exceptions)))))

(defun exception-answer (d fact)
  ;; A general claim may have narrower counterevidence. Never erase it
  ;; merely because the question omitted a relevant condition.
  (let* ((w (dialog-world d)) (opp (opposite fact))
         (rows (loop for (c ref) in (gethash opp (scopes w))
                     when (and (not (getf c :time)) (nth-value 1 (meet-contexts c *context*)))
                       collect (list opp c ref))))
    (when rows
      (setf (dialog-evidence d) rows (dialog-support d) (list fact))
      (format nil "I found an exception. ~A ~A" (scoped-sentence d fact *context*)
              (scoped-sentence d opp (second (first rows)))))))

(defun qualified-answer (d fact)
  ;; A less specific question can expose a missing variable. Do not
  ;; silently elect one of the restrictions as the intended context.
  (let* ((w (dialog-world d)) (rows (scoped-rows w fact)))
    (when rows
      (let* ((options (remove-if-not (lambda (row) (nth-value 1 (meet-contexts (second row) *context*))) rows))
             (shown (first-n (remove-duplicates (or options rows) :test #'equal :key #'butlast) 5))
             (repair (find-if (lambda (r) (or (related-repair-p r fact) (related-repair-p r (opposite fact))))
                              (find-repairs w))))
        (setf (dialog-evidence d) shown)
        (when repair
          (setf (dialog-explanation d) (repair-summary repair))
          (setf (dialog-evidence d) (append shown (rule-rows repair))))
        (format nil "~A ~{~A~^ ~}"
                (cond ((not options) "I don't have evidence for those conditions.")
                      ((and (cdr shown) (getf repair :keys)
                            (member (getf repair :status) '(:tentative :corroborated)))
                       (format nil "The reports differ by ~A."
                               (join (mapcar #'string-downcase (getf repair :keys)))))
                      (t "I only have qualified evidence."))
                (loop for (f scope) in shown collect (scoped-sentence d f scope)))))))
