(in-package #:goofai)

;; The head is the edge we try to reconstruct. Walk away from its subject,
;; looking both for descriptions of that subject and routes to the object.
;; Inverse steps simply swap arguments. No relation vocabulary is built in.
(defstruct law head body examples exceptions origin)
(defun clause (law) (cons (law-head law) (law-body law)))
(defmethod print-object ((r law) stream)
  (print-unreadable-object (r stream :type t)
    (format stream "~S => ~S~@[ refuted by ~D~]" (law-body r) (law-head r)
            (and (law-exceptions r) (length (law-exceptions r))))))

(defun edges (w x function)
  (dolist (f (matches w (list :p x :y)))
    (funcall function (first f) (third f) nil))
  (dolist (f (matches w (list :p :y x)))
    (funcall function (first f) (second f) t)))

(defun link (p x y backwards) (if backwards (list p y x) (list p x y)))

(defun properties (w x var)
  (let (result)
    (edges w x (lambda (p y back)
                 (unless (equal x y) (push (link p var y back) result))))
    result))

(defun witnesses (examples)
  ;; Renaming a single example (e.g. swapping a symmetric pair) doesn't count.
  (loop for (a . rest) on examples for xs = (mapcar #'cdr a)
        for b = (find-if (lambda (e) (not (intersection xs (mapcar #'cdr e) :test #'equal))) rest)
        when b return (list a b)))

(defun paths (w x variables hubs visit &key all-anchors)
  "Walk simple paths from X, presenting the last edge in both abstract and anchored form."
  (labels ((step-from (path var holes steps)
             (unless (gethash (car path) hubs)
               (edges w (car path)
                 (lambda (p y back)
                   (unless (member y path :test #'equal)
                     (flet ((extend (to) (cons (link p var to back) steps)))
                       (funcall visit y (reverse (extend :y))
                                (when (or all-anchors (cdr (matches w (link p :v y back))))
                                  (reverse (extend y))))
                       (when holes
                         (step-from (cons y path) (car holes) (cdr holes)
                                    (extend (car holes)))))))))))
    (step-from (list x) :x variables nil)))

(defun proposals (w depth width constants)
  (let ((candidates (table)) (hubs (table)) (vars (subseq '(:z :u :v :w) 0 (1- depth))))
    (when width
      (loop for (p x y) being the hash-keys of (index w) using (hash-value bucket)
            when (and (null p) (not (and x y)) (> (length bucket) width))
              do (setf (gethash (or x y) hubs) t)))
    (flet ((offer (head body)
             (unless (member head body :test #'equal)
               (let ((key (cons head body)))
                 (setf (gethash key candidates) (if (gethash key candidates) :several :once))))))
      (loop for (p x y) being the hash-keys of (index w)
            when (and (null p) x (null y) (not (gethash x hubs))) do
              (let ((heads (loop for (r nil z) in (matches w (list :p x :z))
                                 if (equal x z) collect (list r :x :x)
                                 else when (and constants (cdr (matches w (list r :x z))))
                                   collect (list r :x z))))
                (paths w x vars hubs
                  (lambda (end route description)
                    (dolist (h heads)
                      (when (and constants description) (offer h description))
                      ;; A fixed point can be characterized by the operation producing it.
                      (when (and (eq :x (third h)) (null (cdr route))
                                 (eq :x (third (car route))))
                        (offer h route)))
                    (dolist (edge (matches w (list :p x end)))
                      (offer (list (first edge) :x :y) route)))))))
    candidates))

(defun instances (w head body function &key observed subject target omit)
  ;; During abduction, bind the answer and leave one premise open. The same
  ;; distinctness and consistency constraints apply in both directions.
  (let ((constants (loop for (nil a b) in (cons head body)
                         append (remove-if #'keywordp (list a b))))
        (known (if omit (remove omit body :count 1) body)))
    (flet ((check (env)
             (let ((args (mapcar #'cdr env)) (fact (ground head env))
                   (premises (ground body env)))
               (when (and (= (length args) (length (remove-duplicates args :test #'equal)))
                          (not (intersection args constants :test #'equal))
                          (not (member fact premises :test #'equal))
                          (not (member (opposite fact) premises :test #'equal))
                          (every (lambda (p) (eq :yes (status w p)))
                                 (if omit (ground known env) premises)))
                 (funcall function fact env)))))
      (cond (observed
             (walk-query w (cons head body) #'check)
             (walk-query w (cons (opposite head) body) #'check))
            (target
             (multiple-value-bind (env ok) (bind head target nil)
               (when ok (walk-query w known #'check env))))
            (subject (walk-query w body #'check (list (cons :x subject))))
            ;; An anchored path is usually cheapest starting at the constant.
            (t (walk-query w (if (stringp (third head)) (reverse body) body) #'check))))))

(defun evidence (w head body)
  (let (yes no)
    (instances w head body
      (lambda (fact env)
        (case (status w fact)
          (:yes (push env yes))
          ((:no :both) (pushnew env no :test #'equal))))
      :observed (not (member (first head) (functions w) :test #'equal)))
    (values yes no)))

(defun common-properties (w envs)
  ;; Intersection over positive bindings, including properties of intermediates.
  (loop for (var . x) in (car envs) append
    (loop for prop in (properties w x var)
          when (every (lambda (env) (eq :yes (status w (ground prop env)))) envs)
            collect prop)))

(defun guards (w head body yes no limit)
  ;; A minimal hitting set: every refutation must lack at least one conjunct.
  (let ((pool (set-difference (common-properties w yes) (cons head body) :test #'equal))
        solutions)
    (labels ((present (p env) (gethash (ground p env) (sources w)))
             (cover (remaining chosen fuel)
               (unless (some (lambda (s) (subsetp s chosen :test #'equal)) solutions)
                 (cond ((null remaining)
                        (setf solutions (delete-if (lambda (s) (subsetp chosen s :test #'equal))
                                                   solutions))
                        (push chosen solutions))
                       ((plusp fuel)
                        (dolist (p pool)
                          (unless (present p (car remaining))
                            (cover (remove-if-not (lambda (env) (present p env)) remaining)
                                   (cons p chosen) (1- fuel)))))))))
      (cover no nil limit))
    solutions))

(defun schema (clause)
  ;; Abstract a predicate shared across conclusion and premises. A regularity
  ;; of rules can license an analogy in a relation with just one precedent.
  (let ((p (caar clause)))
    (when (and (not (negativep p)) (assoc p (cdr clause) :test #'equal))
      (loop for (r x y) in clause collect (list (if (equal r p) :predicate r) x y)))))

(defun ambiguous-p (head body)
  ;; A path unchanged by reversal cannot assign distinct roles to its ends.
  ;; For example, being in the same continent cannot orient "capital of".
  (when (eq (third head) :y)
    (let* ((vars (subseq '(:z :u :v :w) 0 (1- (length body))))
           (swap (pairlis vars (reverse vars) '((:x . :y) (:y . :x)))))
      (equal body (ground (reverse body) swap)))))

(defun rival (w law)
  ;; Withhold a constant prediction when another observed value in that role
  ;; was never seen alongside it in a successful case. This is not negation.
  (let* ((head (law-head law)) (p (first head)) (companions (table)))
    (when (and (stringp (third head)) (not (negativep p)))
      (dolist (e (law-examples law))
        (dolist (f (matches w (list p (cdr (assoc :x e)) :y)))
          (setf (gethash (third f) companions) t)))
      (instances w head (law-body law)
        (lambda (fact env)
          (declare (ignore env))
          (dolist (other (matches w (list p (second fact) :y)))
            (when (and (not (gethash (third other) companions)) (eq :yes (status w other)))
              (return-from rival (list law fact other)))))))))

(defun examine (w clause &optional origin)
  (destructuring-bind (head . body) clause
    (multiple-value-bind (yes no) (evidence w head body)
      (when (and yes (or (consp origin) (witnesses yes))
                 (or (not (law-p origin)) (= (length yes) (length (law-examples origin)))))
        (make-law :head head :body body :examples yes :exceptions no :origin origin)))))

(defun induce (w candidates limit)
  (let ((families (table)) (accepted (table)))
    (labels ((consider (law)
               (when law
                 (let ((head (law-head law)) (body (law-body law)) (form (clause law)) conflict)
                   (cond ((law-exceptions law)
                          (push law (refutations w))
                          (unless (or (zerop limit) (law-origin law))
                            (dolist (g (guards w head body (law-examples law)
                                               (law-exceptions law) limit))
                              (consider (examine w (cons head (append body g)) law)))))
                         ((setf conflict (rival w law)) (push conflict (deferred w)))
                         ((not (gethash form accepted))
                          (setf (gethash form accepted) t)
                          (push law (laws w))
                          (when (and (null (law-origin law)) (schema form))
                            (push form (gethash (schema form) families)))))))))
      (maphash (lambda (form seen)
                 (when (and (eq seen :several) (not (ambiguous-p (car form) (cdr form))))
                   (let ((law (examine w form)))
                     (when law (consider law) (setf (gethash form candidates) :examined)))))
               candidates)
      (maphash (lambda (form cases)
                 (when (cdr cases) (push (cons form cases) (schemata w))))
               families)
      (when (schemata w)
        (maphash (lambda (form seen)
                   (unless (eq seen :examined)
                     (let ((analogy (assoc (schema form) (schemata w) :test #'equal)))
                       (when analogy (consider (examine w form analogy))))))
                 candidates)))))
