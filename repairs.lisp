(in-package #:goofai)

;; Rows are (fact context source). Keep the witnesses for every proposed
;; distinction. A missing qualifier is never evidence of a difference.
(defun separating-axes (a b)
  (flet ((earlier (u v)
           (let ((end (getf u :to)) (start (getf v :from)))
             (and end start (< end start)))))
    (loop for (k x) on a by #'cddr for y = (getf b k)
          unless (or (member k '(:from :to :time)) (member x '(nil :unknown))
                     (member y '(nil :unknown)) (equal x y)) collect k into axes
          finally (return (if (or (earlier a b) (earlier b a)) (cons :time axes) axes)))))

(defun minimal-axes (differences limit)
  ;; Every contrast must be explained by at least one key in the solution.
  (let (answers)
    (labels ((cover (remaining selected fuel)
               (unless (some (lambda (a) (subsetp a selected :test #'equal)) answers)
                 (cond ((not remaining)
                        (setf answers (delete-if (lambda (a) (subsetp selected a :test #'equal)) answers))
                        (push selected answers))
                       ((plusp fuel)
                        (dolist (k (first remaining))
                          (cover (remove-if (lambda (d) (member k d :test #'equal)) remaining)
                                 (cons k selected) (1- fuel))))))))
      (cover (sort (remove nil (copy-list differences)) #'< :key #'length) nil limit))
    (sort answers #'< :key #'length)))

(defun independent-actors-p (examples inverse)
  ;; Multiple editions, events or dates for one subject are one precedent.
  (flet ((actor (e) (if inverse (third (caar e)) (second (caar e)))))
    (some (lambda (e) (not (equal (actor e) (actor (first examples))))) (rest examples))))

(defun repair-status (keys examples exceptions inverse)
  (flet ((known (row)
           (let ((c (second row)))
             (every (lambda (k)
                      (if (eq k :time) (or (getf c :from) (getf c :to))
                          (not (member (getf c k) '(nil :unknown))))) keys))))
    (cond ((null keys) :unresolved)
          ((some (lambda (pair) (every #'known pair)) exceptions) :refuted)
          (exceptions :unresolved)
          ;; Each proposed axis must still be needed if any one actor is removed.
          ((loop for key in keys always
             (independent-actors-p
              (loop for pair in examples for ((nil a) (nil b)) = pair
                    when (equal (list key) (intersection keys (separating-axes a b))) collect pair)
              inverse)) :corroborated)
          (t :tentative))))

(defun context-repairs (w &key candidate forward (limit 3))
  "Find minimal separating contexts. CANDIDATE and FORWARD allow testing
proposed inverse and direct functional roles without asserting uniqueness."
  (check-type limit (integer 1 *))
  (let ((buckets (table)) (contrasts (table)) answers
        (direct (uiop:ensure-list forward)) (inverse (uiop:ensure-list candidate)))
    (flet ((offer (row p kind anchor value speculative)
             (let* ((group (list p kind value speculative))
                    (slot (cons anchor group)))
               (unless (member (butlast row) (gethash slot buckets) :key #'butlast :test #'equal)
                 (dolist (other (gethash slot buckets))
                   (unless (equal (first row) (first other))
                     (push (list row other) (gethash group contrasts))))
                 (push row (gethash slot buckets))))))
      (loop for row in (assertions w) for (p x y) = (car row) do
        (offer row (positive-name p) :polarity x y nil)
        (unless (negativep p)
          (cond ((member p (functions w) :test #'equal) (offer row p :function x nil nil))
                ((member p direct :test #'equal) (offer row p :function x nil t)))
          (cond ((member p (inverse-functions w) :test #'equal) (offer row p :inverse y nil nil))
                ((member p inverse :test #'equal) (offer row p :inverse y nil t))))))
    (loop for (p kind value speculative) being the hash-keys in contrasts using (hash-value pairs)
          for differences = (loop for (a b) in pairs collect (separating-axes (second a) (second b)))
          do (dolist (keys (or (minimal-axes differences limit) '(nil)))
               (loop for pair in pairs for axes in differences
                     if (intersection keys axes :test #'equal) collect pair into yes
                     else collect pair into no
                     finally
                        (push (list :predicate p :kind kind :value value :candidate speculative
                                    :keys keys :examples yes :exceptions no
                                    :status (repair-status keys yes no (eq kind :inverse)))
                              answers))))
    (nreverse answers)))

;; Only plain, dated observations can teach an unqualified transition.
(defun timed-rows (w &optional (subject :x))
  (loop for row in (assertions w (list :p subject :y)) for (fact c) = row
        when (and (or (getf c :from) (getf c :to))
                  (loop for (k) on c by #'cddr always (member k '(:from :to)))
                  (not (equal (first fact) "!event"))
                  (or (not (equal (first fact) "event"))
                      (let ((*context* c)) (eq (status w fact) :yes))))
          collect row))

(defun occurrence-year (row)
  (let ((c (second row)))
    (when (and (equal (caar row) "event") (eql (getf c :from) (getf c :to)))
      (getf c :from))))

(defun nearest-reports (w rows lo hi latest)
  ;; Preserve tied opposite reports rather than resolving by input order.
  (let (best hits)
    (loop for row in rows for c = (second row)
          for a = (getf c :from) for b = (getf c :to)
          for year = (if latest (min hi (or b hi)) (max lo (or a lo)))
          when (and (or (not lo) (<= lo year)) (or (not hi) (<= year hi))
                    (or (not a) (<= a year)) (or (not b) (<= year b))) do
            (when (or (not best) (if latest (> year best) (< year best)))
              (setf best year hits nil))
            (when (= year best) (pushnew row hits :key #'caar :test #'equal)))
    ;; A contrary assertion may have no date and so be absent from ROWS.
    ;; A disputed nearest report cannot be a witness to a change.
    (when (and best (or (cdr hits)
                        (let ((*context* (at-year best)))
                          (eq :yes (status w (caar hits)))))) hits)))

(defun transition-rules (w)
  "Induce changes from independent observations on either side of an event.
Any incompatible postcondition refutes a rule, even without a prior report."
  (let ((actors (table)) (cases (table)) (*source-filter* nil) rules)
    (dolist (row (timed-rows w)) (push row (gethash (second (first row)) actors)))
    (loop for rows being the hash-values in actors
          for events = (sort (remove-duplicates (remove-if-not #'occurrence-year rows)
                                                 :key #'butlast :test #'equal) #'< :key #'occurrence-year)
          when events do
            (let ((states (table)))
              (loop for row in rows for (p nil y) = (car row)
                    unless (equal p "event") do (push row (gethash (list (positive-name p) :x y) states)))
              ;; A second intervening event makes the attribution ambiguous.
              (loop for (event next) on events for previous = nil then year
                    for year = (occurrence-year event) for end = (and next (occurrence-year next))
                    unless (or (eql previous year) (eql end year)) do
                      (loop for state being the hash-keys in states using (hash-value reports)
                            for pre = (nearest-reports w reports (and previous (1+ previous)) (1- year) t)
                            for post = (nearest-reports w reports (1+ year) (and end (1- end)) nil)
                            do (dolist (after post)
                                 (push (list (unless (or (cdr pre) (cdr post)) (car pre)) event after)
                                       (gethash (list (third (car event)) state) cases)))))))
    (loop for (kind state) being the hash-keys in cases using (hash-value samples) do
      (dolist (effect '(:initiates :terminates))
        (loop for sample in samples for (before nil after) = sample
              if (not (eq (negativep (caar after)) (eq effect :terminates))) collect sample into no
              else when (and before (not (equal (caar before) (caar after)))) collect sample into yes
              finally (when yes
                        (push (list :event kind :state state :effect effect :examples yes
                                    :exceptions no :status (cond (no :refuted)
                                                             ((independent-actors-p yes nil) :corroborated)
                                                             (t :tentative))) rules)))))
    rules))

(defun transition-prediction (w fact year)
  "Conjecture a state after the most recent event. Never assert a prediction."
  (destructuring-bind (p x y) fact
    (let* ((rows (timed-rows w x))
           (events (loop for row in rows for date = (occurrence-year row)
                         when (and date (<= date year)) collect row))
           (last (when events (reduce #'max events :key #'occurrence-year)))
           (state (list (positive-name p) :x y)) yes no)
      (when (and last (< last year)
                 (let ((*context* (at-year year))) (eq (status w fact) :unknown)))
        (loop with rules = (transition-rules w)
              with span = (list :from (1+ last) :to year)
              for event in events when (= last (occurrence-year event)) do
          (loop for rule in rules
                when (and (eq (getf rule :status) :corroborated)
                          (equal (getf rule :event) (third (car event)))
                          (equal (getf rule :state) state))
                  do (let* ((agree (eq (negativep p) (eq :terminates (getf rule :effect))))
                            (contrary (if agree (opposite fact) fact)) (proof (list rule event)))
                       ;; A later opposing report stops persistence.
                       (unless (loop for (f c) in rows
                                     thereis (and (equal f contrary) (nth-value 1 (meet-contexts c span))))
                         (if agree (push proof yes) (push proof no)))))))
      (values (cond ((and yes no) :both) (yes :yes) (no :no) (t :unknown))
              (append yes no)))))
