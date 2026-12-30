(defpackage #:goofai
  (:use #:cl)
  (:export #:ask #:chat #:make-dialogue #:open-catalog #:dialog-world
           #:index-archive #:open-archive #:close-catalog #:catalog-count #:ontology-count #:page-xml
           #:make-world #:tell #:forget #:facts #:solve #:status #:why #:gaps
           #:assertions #:with-context #:meet-contexts #:solve-contexts #:bounded-state
           #:context-repairs #:transition-rules #:transition-prediction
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
  (sources (table)) (scopes (table)) (index (table)) vocabulary
  functions inverse-functions (theories (table)))

;; A scope is a conjunction of key/value pairs and inclusive year bounds.
;; NIL is unrestricted. An unknown date is evidence of no particular year.
(defvar *context* nil)
(defvar *source-filter* nil)

;; Keep induced theories separate across queries. Changing any supporting
;; evidence clears all views. Merely changing the question does not.
(defstruct theory laws deferred refutations schemata concepts (predictions (table)))

(defun current-theory (w)
  (or (gethash *context* (theories w))
      (setf (gethash (copy-list *context*) (theories w)) (make-theory))))

(defmacro theory-accessor (name reader)
  `(progn
     (defun ,name (w) (,reader (current-theory w)))
     (defun (setf ,name) (v w) (setf (,reader (current-theory w)) v))))

(theory-accessor laws theory-laws)
(theory-accessor deferred theory-deferred)
(theory-accessor refutations theory-refutations)
(theory-accessor schemata theory-schemata)
(theory-accessor concepts theory-concepts)
(theory-accessor predictions theory-predictions)

(defun at-year (year) (list :from year :to year))

(defun meet-contexts (a b)
  "Return the intersection and a success flag. A failed join has no proof."
  (let ((out (copy-list a)))
    (loop for (key value) on b by #'cddr for old = (getf out key) do
      (cond ((or (null old) (equal old value)) (setf (getf out key) value))
            ((eq key :from) (setf (getf out key) (max old value)))
            ((eq key :to) (setf (getf out key) (min old value)))
            (t (return-from meet-contexts (values nil nil)))))
    (let ((lo (getf out :from)) (hi (getf out :to)))
      (unless (or (and lo hi (> lo hi))
                  (and (or lo hi) (eq :unknown (getf out :time))))
        (values out t)))))

(defmacro with-context (context &body forms)
  (let ((valid (gensym)))
    `(multiple-value-bind (*context* ,valid) (meet-contexts *context* ,context)
       (when ,valid ,@forms))))

(defun covers-context-p (scope query)
  ;; All the premises must cover the entire question, not merely overlap it.
  (loop for (k v) on scope by #'cddr for q = (getf query k)
        always (and q (case k (:from (<= v q)) (:to (>= v q)) (t (equal v q))))))

(defun fact-sources (w f)
  (let ((refs (gethash f (sources w))))
    (when *source-filter*
      (setf refs (remove-if-not (lambda (ref) (funcall *source-filter* f ref)) refs)))
    (loop for (scope ref) in (gethash f (scopes w))
          when (covers-context-p scope *context*) do (push ref refs))
    refs))

(defun recorded-p (w f)
  (or (gethash f (sources w)) (gethash f (scopes w))))

(defmethod print-object ((w world) stream)
  (print-unreadable-object (w stream :type t)
    (format stream "~D observation~:P, ~D law~:P, ~D open"
            (length (assertions w)) (length (laws w)) (hash-table-count (predictions w)))))

(defun invalidate (w) (clrhash (theories w)))

(defun projections (fact)
  (destructuring-bind (p x y) fact
    (list (list p nil nil) (list nil x nil) (list nil nil y)
          (list p x nil) (list p nil y) (list nil x y))))

(defun tell (w fact &optional (source :given) scope)
  "Assert FACT with independent provenance and validity. A query never scopes a new assertion implicitly."
  (unless (and (= 3 (length fact))
               (every #'stringp fact)
               (not (member (car fact) '("!" "") :test #'equal))
               (not (eql 0 (search "!!" (car fact)))))
    (error "Expected three strings with at most one leading ! on the predicate: ~S" fact))
  (when scope
    (unless (and (evenp (length scope))
                 (loop for (k v) on scope by #'cddr always
                   (and (symbolp k) v (or (not (member k '(:from :to))) (integerp v))))
                 (nth-value 1 (meet-contexts nil scope)))
      (error "Invalid assertion scope ~S" scope)))
  (unless (recorded-p w fact)
    (dolist (key (projections fact)) (push fact (gethash key (index w)))))
  (let ((bucket (if scope (scopes w) (sources w)))
        (entry (if scope (list (copy-list scope) source) source)))
    (unless (member entry (gethash fact bucket) :test #'equal)
      (invalidate w)
      (push entry (gethash fact bucket))))
  fact)

(defun forget (w fact &optional (source nil one) scope)
  "Withdraw a triple, or only the indicated evidence when SOURCE is supplied."
  (when (recorded-p w fact)
    (if one
        (let* ((bucket (if scope (scopes w) (sources w)))
               (entry (if scope (list scope source) source))
               (rest (remove entry (gethash fact bucket) :test #'equal)))
          (if rest (setf (gethash fact bucket) rest) (remhash fact bucket)))
        (progn (remhash fact (sources w)) (remhash fact (scopes w))))
    (invalidate w)
    (unless (recorded-p w fact)
      (dolist (key (projections fact))
        (let ((rest (delete fact (gethash key (index w)) :test #'equal)))
          (if rest (setf (gethash key (index w)) rest) (remhash key (index w))))))
    fact))

(defun alternative (w fact)
  ;; For a declared function, a different observed result refutes this one.
  (destructuring-bind (p x y) fact
    (flet ((other (key)
             (find-if (lambda (f) (and (not (equal fact f)) (fact-sources w f)))
                      (gethash key (index w)))))
      (or (and (member p (functions w) :test #'equal) (other (list p x nil)))
          (and (member p (inverse-functions w) :test #'equal) (other (list p nil y)))))))

(defun witness-for (w fact)
  (if (fact-sources w fact) fact (alternative w (opposite fact))))

(defun status (w fact)
  (let ((yes (witness-for w fact)) (no (witness-for w (opposite fact))))
    (cond ((and yes no) :both) (yes :yes) (no :no) (t :unknown))))

(defun bind (pattern fact env)
  (loop for term in pattern for value in fact
        for bound = (and (keywordp term) (assoc term env))
        do (cond ((and (keywordp term) (not bound)) (push (cons term value) env))
                 ((not (equal (if bound (cdr bound) term) value))
                  (return-from bind (values nil nil)))))
  (values env t))

(defun ground (form env) (sublis env form))

(defun candidates (w pattern)
  (case (count-if #'keywordp pattern)
    (0 (when (recorded-p w pattern) (list pattern)))
    (3 (append (keys (sources w)) (loop for f being the hash-keys of (scopes w)
                                        unless (gethash f (sources w)) collect f)))
    (t (gethash (substitute-if nil #'keywordp pattern) (index w)))))

(defun matches (w pattern)
  (let ((fs (candidates w pattern)))
    (if (or *source-filter* (plusp (hash-table-count (scopes w))))
        (remove-if-not (lambda (f) (fact-sources w f)) fs) fs)))

(defun assertions (w &optional (pattern '(:p :x :y)))
  "All evidence as (fact scope source) rows, including currently inapplicable observations."
  (loop for f in (candidates w pattern) when (nth-value 1 (bind pattern f nil))
        append (loop for ref in (gethash f (sources w)) collect (list f nil ref))
        and append (loop for pair in (gethash f (scopes w)) collect (cons f pair))))

(defun copy-evidence (w)
  (let ((copy (make-world :functions (functions w) :inverse-functions (inverse-functions w))))
    (loop for (f scope ref) in (reverse (assertions w)) do (tell copy f ref scope))
    copy))

(defun solve-contexts (w &rest body)
  "Return (bindings joint-scope evidence-rows) for each compatible proof."
  (let (results)
    (labels ((visit (rest env scope rows)
               (if (null rest)
                   (push (list env scope (reverse rows)) results)
                   (loop for row in (assertions w (ground (car rest) env))
                         for (f context ref) = row
                         unless (or (eq (getf context :time) :unknown)
                                    (and (null context) *source-filter* (not (funcall *source-filter* f ref))))
                           do (multiple-value-bind (joined valid) (meet-contexts scope context)
                                (when valid
                                  (multiple-value-bind (next ok) (bind (car rest) f env)
                                    (when ok (visit (cdr rest) next joined (cons row rows))))))))))
      (visit body nil *context* nil))
    (nreverse results)))

(defun proof-context (w path)
  "Intersect one valid set of supports. Prefer unconditional evidence."
  (let (scope)
    (dolist (fact path scope)
      (let ((rows (assertions w fact)))
        (unless (loop for (nil c ref) in rows
                      thereis (and (null c) (or (not *source-filter*) (funcall *source-filter* fact ref))))
          (let ((row (find-if (lambda (r) (and (second r) (covers-context-p (second r) *context*))) rows)))
            (unless row (return nil))
            (setf scope (meet-contexts scope (second row)))))))))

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
