(in-package #:goofai)

(defun explore (operations inputs &key (budget 20) (depth 2))
  "Explore named, pure string transformations. Observe one step from each
input, a second step from the first two, then let discoveries choose probes.
Return the world and a chronological account of experiments."
  (let ((w (make-world :functions (mapcar #'car operations))))
    (labels ((observe (x)
               (loop for (name . fn) in operations for y = (funcall fn x)
                     when y
                     collect (third (tell w (list name x y) :evaluation))))
             (probe (fact)
               (destructuring-bind (p x y) fact
                 (let* ((neg (negativep p)) (name (if neg (subseq p 1) p))
                        (actual (funcall (cdr (assoc name operations :test #'equal)) x)))
                   (unless actual (return-from probe :unknown))
                   (tell w (list name x actual) :evaluation)
                   (values (if (eq neg (equal actual y)) :no :yes) (list name x actual))))))
      (loop for x in inputs for i from 0 for results = (observe x)
            when (< i 2) do (mapc #'observe results))
      (values w (investigate w #'probe :budget budget :options (list :depth depth :constants nil :guards 0))))))

(defun word-operations ()
  (list (cons "reverse" #'reverse)
        (cons "first" (lambda (s) (subseq s 0 (min 1 (length s)))))
        (cons "last" (lambda (s) (subseq s (max 0 (1- (length s))))))
        (cons "tail" (lambda (s) (subseq s (min 1 (length s)))))
        (cons "init" (lambda (s) (subseq s 0 (max 0 (1- (length s))))))
        (cons "sort" (lambda (s) (sort (copy-seq s) #'char<)))))

(defun word-lab (&key (budget 20))
  "An example laboratory. No identities or goals are supplied."
  (explore (word-operations)
           '("boat" "wind" "moon" "tree" "star" "lake" "bird" "oak" "fog" "and" "cab")
           :budget budget))

(defun closure-world (operations seeds limit)
  ;; Failure to close the carrier must never yield an alleged identity.
  (let ((w (make-world :functions (mapcar #'car operations)))
        (seen (table)) (pending (copy-list seeds)))
    (loop while pending for x = (pop pending) unless (gethash x seen) do
      (when (>= (hash-table-count seen) limit)
        (error "Domain exceeded ~D elements before closure." limit))
      (setf (gethash x seen) t)
      (loop for (name . fn) in operations for y = (funcall fn x) do
        (tell w (list name x y) :evaluation)
        (push y pending)))
    (values w (keys seen))))

(defun synthesize (operations seeds &key (depth 4) (limit 10000))
  "Enumerate programs modulo equality on the entire generated finite domain.
Return oriented equations, the closed observation world and canonical programs.
Programs are lists in execution order. NIL is the identity."
  (unless (and seeds (= (length operations)
                        (length (remove-duplicates operations :key #'car :test #'equal)))
               (every (lambda (op) (not (negativep (car op)))) operations))
    (error "Supply seeds and distinct positive operation names."))
  (multiple-value-bind (w domain) (closure-world operations seeds limit)
    (let ((normal (table)) (programs (table)) (front (list nil)) equations)
      ;; A program's exact meaning is its image on every element, in domain order.
      (setf (gethash domain normal) nil (gethash nil programs) domain)
      (loop repeat depth while front do
        (let (next)
          (dolist (prefix front)
            (dolist (p (functions w))
              (let ((word (append prefix (list p))))
                ;; If the suffix already reduces, this equation would be redundant.
                (when (gethash (cdr word) programs)
                  (let ((image (loop for x in (gethash prefix programs)
                                     collect (third (car (matches w (list p x :y)))))))
                    (multiple-value-bind (best found) (gethash image normal)
                      (if found (push (list word best) equations)
                          (progn (setf (gethash image normal) word (gethash word programs) image)
                                 (push word next)))))))))
          (setf front (nreverse next))))
      (values (nreverse equations) w (keys programs)))))

(defun rewrite (program equations)
  "Reduce subprograms with equations from SYNTHESIZE."
  (loop for shorter =
    (loop for (lhs rhs) in equations for i = (search lhs program :test #'equal)
          when i return (list (append (subseq program 0 i) rhs (nthcdr (+ i (length lhs)) program))))
    while shorter do (setf program (first shorter))
    finally (return program)))
