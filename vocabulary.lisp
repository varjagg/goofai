(in-package #:goofai)

;; A dimension is a predicate. Its value names are lexical evidence, never
;; a license to transfer the value's own taxonomy to its bearer.
(defstruct lexicon
  (names (table)) (words (table)) (ids (table)) (evidence (table))
  (frames (table)) (bare (table)) (types (table)) (references (table)))

(defun local-lexicon (w)
  (or (vocabulary w) (setf (vocabulary w) (make-lexicon))))

(defun add-axis (lex p source &optional aliases)
  (setf (gethash p (lexicon-names lex)) p)
  (dolist (alias aliases)
    (unless (gethash alias (lexicon-names lex)) (setf (gethash alias (lexicon-names lex)) p)))
  (pushnew source (gethash p (lexicon-evidence lex)) :test #'equal)
  p)

(defun add-word (lex p word &optional id (form word))
  (when (and (stringp word) (plusp (length word)))
    (pushnew (list p form id) (gethash word (lexicon-words lex)) :test #'equal)
    (when (and id (not (assoc p (gethash id (lexicon-ids lex)) :test #'equal)))
      (push (list p form) (gethash id (lexicon-ids lex))))))

(defun axis-name (lex word) (and lex (gethash word (lexicon-names lex))))
(defun value-senses (lex word) (and lex (gethash word (lexicon-words lex))))

(defun select-sense (senses field)
  ;; Preserve ambiguity until a named dimension selects one sense.
  (let ((one (if field (assoc field senses :test #'equal) (first senses))))
    (when (and one (or field (every (lambda (s) (equal (car s) (car one))) senses)))
      (values (first one) (second one)))))

(defparameter *property-kinds* '("property" "measurement" "measure" "quality" "attribute" "feature"))

(defun scale-words (s)
  (ppcre:register-groups-bind (a b)
      ("\\bhow ([a-z-]+) or ([a-z-]+) (?:something|a thing|it) is\\b" s)
    (list a b)))

(defun feature-noun-p (s)
  (and (ppcre:scan "^[a-z][a-z-]+(?: [a-z-]+){0,2}$" s)
       (not (ppcre:scan "\\b(?:is|has|are|can|in|of$|the|its|their|and|or|an?|not|it|to|as|been)\\b" s))))

(defun possessor (sentence topic &optional field-name)
  ;; The named position supplies a dimension even in an empty notebook.
  (ppcre:register-groups-bind (owner field of-field object its sign value)
      ("(?i)^(?:(.+?)['’]s ([a-z-]+(?: [a-z-]+){0,2})|the ([a-z-]+(?: [a-z-]+){0,2}) of (.+?)|its ([a-z-]+(?: [a-z-]+){0,2})) is (not )?(.+)$" sentence)
    (let* ((raw (string-downcase (or field of-field its)))
           (axis (or (and field-name (funcall field-name raw)) raw)))
      (when (and (or object owner topic) (feature-noun-p axis)
                 (not (member axis '("capital" "capital city") :test #'equal)))
        (list (if sign (concatenate 'string "!" axis) axis)
              (string-downcase (or owner object topic)) (string-downcase value))))))

(defun positive-name (p)
  (if (negativep p) (subseq p 1) p))

(defun frame-proof (frames &optional vocabulary)
  ;; Two disjoint substitutions for “X has a V P” license a slot P.
  ;; They do not make V a property of the whole object (e.g. a white tail).
  (let ((cases (loop for (x v ref) in frames
                     when (or (not vocabulary) (member v vocabulary :test #'equal))
                       collect (cons (list (cons :x x) (cons :v v)) ref))))
    (let ((pair (witnesses (mapcar #'car cases))))
      (when pair (cons :frames (mapcar (lambda (env) (cdr (assoc env cases))) pair))))))

(defun promote-value (w p v)
  ;; Revisit bare descriptions that arrived before their meaning was known.
  (let ((lex (local-lexicon w)))
    (add-word lex p v)
    (dolist (entry (gethash v (lexicon-bare lex)))
      (destructuring-bind ((r x y) source) entry
        (let* ((raw (first entry)) (refs (gethash raw (sources w))))
          (when (member source refs :test #'equal)
            (if (cdr refs) (setf (gethash raw (sources w)) (remove source refs :test #'equal))
                (forget w raw))
            (tell w (list (if (negativep r) (concatenate 'string "!" p) p) x y) source)))))
    (remhash v (lexicon-bare lex))))

(defun name-feature (w p source)
  (let ((lex (local-lexicon w)))
    (unless (axis-name lex p)
      (add-axis lex p source)
      (dolist (row (gethash p (lexicon-types lex))) (promote-value w p (first row)))
      (loop for (x v ref) in (gethash p (lexicon-frames lex)) do (tell w (list p x v) ref)))))

(defun align-descriptions (w p)
  ;; “V is a P” plus “X is V” is evidence for a value, as opposed to an
  ;; ordinary noun hierarchy. Require distinct witnesses for a novel axis.
  (let* ((lex (local-lexicon w)) (kind (gethash p (lexicon-types lex)))
         (cases (loop for (v source) in kind append
                  (loop for ((r x) ref) in (gethash v (lexicon-bare lex))
                        when (and (equal r "is") (not (equal x v)))
                          collect (list (list (cons :x x) (cons :v v)) source ref))))
         (pair (witnesses (mapcar #'first cases))))
    (when pair
      (name-feature w p (cons :alignment (mapcar (lambda (e) (cdr (assoc e cases))) pair))))))

(defun observe-wording (w sentence f source explicit field-name)
  (let* ((lex (local-lexicon w)) (p (first f)) (x (second f)) (v (third f)))
    (cond (explicit
           (name-feature w (positive-name p) source)
           (promote-value w (positive-name p) v))
          ((equal p "has")
           (ppcre:register-groups-bind (value field) ("^([a-z-]+) ([a-z-]+)$" v)
             (when (and (feature-noun-p field) (feature-noun-p value))
               (let* ((known (funcall field-name field)) (key (or known field))
                      (frames (pushnew (list x value source) (gethash key (lexicon-frames lex))
                                       :test #'equal)))
                 (if known (progn (name-feature w key source) (tell w (list key x value) source))
                     (let ((proof (frame-proof frames)))
                       (when proof (name-feature w key proof))))))))
          ((member p '("is" "!is") :test #'equal)
           (cond ((and (equal p "is") (feature-noun-p x)
                       (or (member v *property-kinds* :test #'equal) (scale-words v)))
                  (name-feature w x source)
                  (dolist (word (scale-words v)) (promote-value w x word)))
                 ((ppcre:scan "(?i) (?:is|are|was|were) (?:the|an?) " sentence)
                  (when (and (equal p "is") (feature-noun-p v))
                    (pushnew (list x source) (gethash v (lexicon-types lex)) :test #'equal)
                    (let ((field (funcall field-name v)))
                      (if field (promote-value w field x) (align-descriptions w v)))))
                 ((ppcre:scan "(?i) (?:is|are|was|were) (?:not )?[a-z-]+$" sentence)
                  (pushnew (list f source) (gethash v (lexicon-bare lex)) :test #'equal)
                  (loop for (nil nil field) in (facts w (list "is" v :p))
                        do (align-descriptions w field))))))))
