(in-package #:goofai)

(defun descriptions (w)
  ;; Close a set of example subjects under all shared, directly observable
  ;; properties. The resulting anonymous class is itself an executable query.
  (let ((seen (table)))
    (dolist (law (laws w))
      (unless (consp (law-origin law))
        (let* ((rows (loop for env in (law-examples law) collect (list (assoc :x env))))
               (intent (common-properties w rows)))
          (when (cdr intent)
            (setf (gethash (sort intent #'string< :key #'prin1-to-string) seen) t)))))
    (keys seen)))

(defun speculate (w rounds subject)
  ;; Synchronous rounds make the justifications a DAG. Derivations never
  ;; enter the observation store and cannot be mined on the next pass.
  (let ((sandbox (if (= rounds 1) w (make-world :functions (functions w)))))
    (unless (eq w sandbox)
      (maphash (lambda (f source) (declare (ignore source)) (tell sandbox f)) (sources w)))
    (loop for i from 1 to rounds do
      (let ((fresh (table)))
        (dolist (law (laws w))
          (instances sandbox (law-head law) (law-body law)
            (lambda (fact env)
              (when (and (eq :unknown (status w fact)) (not (gethash fact (predictions w))))
                (push (cons law env) (gethash fact fresh))))
            :subject subject))
        (when (zerop (hash-table-count fresh)) (return))
        (maphash (lambda (fact proofs)
                   (setf (gethash fact (predictions w)) proofs)
                   (when (< i rounds) (tell sandbox fact)))
                 fresh)))))

(defun discover (w &key (depth 2) (width 32) (guards 2) (rounds 1) (constants t) subject)
  "Rebuild a theory from current observations. Return W."
  (check-type depth (integer 1 5))
  (check-type guards (integer 0 *))
  (check-type rounds (integer 1 *))
  (invalidate w)
  (induce w (proposals w depth width constants) guards)
  (setf (concepts w) (descriptions w))
  (speculate w rounds subject)
  w)

(defun rationale (w proof)
  (destructuring-bind (law . env) proof
    (let* ((origin (law-origin law)) (examples (law-examples law))
           (pair (or (witnesses examples) (list (car examples)))))
      (list :rule (clause law)
            :because (loop for f in (ground (law-body law) env)
                           collect (or (and (gethash f (sources w)) (cons f (gethash f (sources w))))
                                       (list f (rationale w (car (gethash f (predictions w)))))))
            :precedents (loop for e in pair collect (ground (clause law) e))
            :origin (typecase origin
                      (law (list :specialized (clause origin)
                                 :counterexamples (loop for e in (law-exceptions origin)
                                                       collect (opposite (ground (law-head law) e)))))
                      (cons (list :analogy origin))
                      (t :induced))))))

(defun why (w fact)
  "Explain a signed observation or hypothesis. Show both sides of a dispute."
  (flet ((side (f)
           (or (gethash f (sources w))
               (let ((other (alternative w (opposite f)))) (when other (list :function-value other)))
               (loop for proof in (gethash f (predictions w)) collect (rationale w proof)))))
    (list :fact fact :observed (status w fact) :for (side fact) :against (side (opposite fact)))))

(defun gaps (w target)
  "Find single missing observations that would let a rule predict TARGET.
Return an alist from open premises to the rules that would use them."
  (let ((open (table)))
    (when (eq (status w target) :unknown)
      (dolist (law (laws w))
        (dolist (p (law-body law))
          (instances w (law-head law) (law-body law)
            (lambda (fact env)
              (declare (ignore fact))
              (let ((missing (ground p env)))
                (when (and (every #'stringp missing) (eq :unknown (status w missing)))
                  (pushnew law (gethash missing open)))))
            :target target :omit p))))
    (loop for f being the hash-keys of open using (hash-value rules) collect (cons f rules))))

(defun question-kind (w fact)
  ;; Select an explanation matching the reason for asking this question.
  (let ((proofs (gethash fact (predictions w))))
    (flet ((choose (kind test)
             (let ((p (find-if test proofs :key #'car)))
               (when p (return-from question-kind (values kind p))))))
      (when (gethash (opposite fact) (predictions w))
        (return-from question-kind (values :conflict (car proofs))))
      (choose :distinction
              (lambda (law)
                (let ((parent (law-origin law)))
                  (and (law-p parent)
                       (some (lambda (other)
                               (and (eq parent (law-origin other)) (not (assoc other proofs))))
                             (laws w))))))
      (choose :analogy (lambda (law) (consp (law-origin law))))
      (choose :relation (lambda (law) (keywordp (third (law-head law)))))
      (values :property (car proofs)))))

(defun questions (w &optional (pattern '(:p :x :y)))
  "Return (kind triple) pairs. Prefer sign conflicts and rival specializations."
  (let ((order '(:conflict :distinction :analogy :relation :property)))
    (stable-sort
     (loop for f being the hash-keys of (predictions w)
           when (nth-value 1 (bind pattern f nil)) collect (list (question-kind w f) f))
     #'< :key (lambda (q) (position (car q) order)))))

(defun investigate (w observer &key (budget 10) options)
  "Ask OBSERVER about open signed facts. Only :YES and :NO add evidence.
Its optional second value identifies the source. Return the inquiry log."
  (let ((tried (table)) history)
    (apply #'discover w options)
    (loop repeat budget
          for question = (find-if-not (lambda (q) (gethash (second q) tried)) (questions w))
          while question do
            (let* ((fact (second question))
                   (rule (clause (car (nth-value 1 (question-kind w fact))))))
              (setf (gethash fact tried) t (gethash (opposite fact) tried) t)
              (multiple-value-bind (answer source) (funcall observer fact)
                (push (list question answer source rule) history)
                (case answer
                  ((:yes :no)
                   (let ((observed (if (eq answer :yes) fact (opposite fact))))
                     (unless (eq :yes (status w observed))
                       (tell w observed (or source :observer))))
                   (apply #'discover w options))))))
    (nreverse history)))

(defun report (w &key (limit 10) (pattern '(:p :x :y)) (stream *standard-output*))
  (let ((qs (questions w pattern)))
    (format stream "~&~D observation~:P, ~D concept~:P, ~D rule~:P, ~D deferred, ~D refutation~:P, ~D rule famil~:@P~%"
            (hash-table-count (sources w)) (length (concepts w)) (length (laws w))
            (length (deferred w)) (length (refutations w)) (length (schemata w)))
    (unless qs
      (loop repeat limit for law in (laws w) do (format stream "~A~%" law)))
    (loop repeat limit for (kind fact) in qs
          for proof = (nth-value 1 (question-kind w fact))
          do (format stream "~&~A  ~S ?~%  given ~S~%" kind fact
                     (ground (law-body (car proof)) (cdr proof))))
    (length qs)))
