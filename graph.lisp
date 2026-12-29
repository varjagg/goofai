(defpackage #:goofai
  (:use #:cl)
  (:export #:ask #:chat #:make-dialogue #:open-catalog #:dialog-world
           #:index-archive #:open-archive #:close-catalog #:catalog-count #:ontology-count #:page-xml
           #:make-world #:tell #:forget #:facts #:solve #:status #:why #:gaps
           #:feature-names #:feature-values #:read-text #:read-corpus #:map-wiki #:read-wiki
           #:discover #:laws #:deferred #:refutations #:schemata #:concepts #:members
           #:clause #:law-body #:law-head #:law-examples #:law-exceptions #:law-origin
           #:questions #:investigate #:report #:explore #:word-lab
           #:synthesize #:word-operations #:rewrite))
(in-package #:goofai)

;; A literal is (predicate subject object). Keywords are logic variables.
;; "!p" is explicit negation. Neither sign is privileged in the fact store.
(defun table () (make-hash-table :test 'equal))
(defun keys (table) (loop for key being the hash-keys of table collect key))
(defun negativep (p) (char= #\! (char p 0)))
(defun opposite (fact)
  (destructuring-bind (p x y) fact
    (list (if (negativep p) (subseq p 1) (concatenate 'string "!" p)) x y)))

(defstruct (world (:conc-name nil))
  (sources (table)) (index (table)) vocabulary
  functions laws deferred refutations schemata concepts (predictions (table)))

(defmethod print-object ((w world) stream)
  (print-unreadable-object (w stream :type t)
    (format stream "~D observation~:P, ~D law~:P, ~D open"
            (hash-table-count (sources w)) (length (laws w)) (hash-table-count (predictions w)))))

(defun invalidate (w)
  (setf (laws w) nil (deferred w) nil (refutations w) nil (schemata w) nil (concepts w) nil)
  (clrhash (predictions w)))

(defun projections (fact)
  (destructuring-bind (p x y) fact
    (list (list p nil nil) (list nil x nil) (list nil nil y)
          (list p x nil) (list p nil y) (list nil x y))))

(defun tell (w fact &optional (source :given))
  "Assert a ground triple, keeping each distinct source. New facts expire the theory."
  (unless (and (= 3 (length fact))
               (every #'stringp fact)
               (not (member (car fact) '("!" "") :test #'equal))
               (not (eql 0 (search "!!" (car fact)))))
    (error "Expected three strings with at most one leading ! on the predicate: ~S" fact))
  (unless (gethash fact (sources w))
    (invalidate w)
    (dolist (key (projections fact)) (push fact (gethash key (index w)))))
  (pushnew source (gethash fact (sources w)) :test #'equal)
  fact)

(defun forget (w fact)
  "Withdraw a triple and all its attributions."
  (when (remhash fact (sources w))
    (invalidate w)
    (dolist (key (projections fact))
      (let ((rest (delete fact (gethash key (index w)) :test #'equal)))
        (if rest (setf (gethash key (index w)) rest) (remhash key (index w)))))
    fact))

(defun alternative (w fact)
  ;; For a declared function, a different observed result refutes this one.
  (destructuring-bind (p x y) fact
    (when (member p (functions w) :test #'equal)
      (find-if-not (lambda (f) (equal y (third f))) (gethash (list p x nil) (index w))))))

(defun status (w fact)
  (let* ((opp (opposite fact))
         (yes (or (gethash fact (sources w)) (alternative w opp)))
         (no (or (gethash opp (sources w)) (alternative w fact))))
    (cond ((and yes no) :both) (yes :yes) (no :no) (t :unknown))))

(defun bind (pattern fact env)
  (loop for term in pattern for value in fact
        for bound = (and (keywordp term) (assoc term env))
        do (cond ((and (keywordp term) (not bound)) (push (cons term value) env))
                 ((not (equal (if bound (cdr bound) term) value))
                  (return-from bind (values nil nil)))))
  (values env t))

(defun ground (form env) (sublis env form))

(defun matches (w pattern)
  (case (count-if #'keywordp pattern)
    (0 (when (gethash pattern (sources w)) (list pattern)))
    (3 (keys (sources w)))
    (t (gethash (substitute-if nil #'keywordp pattern) (index w)))))

(defun facts (w &optional (pattern '(:p :x :y)))
  "Return observations matching a pattern, respecting repeated variables."
  (loop for fact in (matches w pattern)
        when (nth-value 1 (bind pattern fact nil)) collect fact))

(defun walk-query (w body function &optional env)
  (if (endp body)
      (funcall function env)
      (dolist (fact (matches w (ground (car body) env)))
        (multiple-value-bind (next ok) (bind (car body) fact env)
          (when ok (walk-query w (cdr body) function next))))))

(defun solve (w &rest body)
  "Conjunctive query on observations. Return binding alists."
  (let (answers)
    (walk-query w body (lambda (env) (push env answers)))
    answers))

(defun members (w body &optional (variable :x))
  "Project a discovered description or any conjunctive query onto VARIABLE."
  (remove-duplicates (loop for env in (apply #'solve w body)
                           for pair = (assoc variable env) when pair collect (cdr pair))
                     :test #'equal))
