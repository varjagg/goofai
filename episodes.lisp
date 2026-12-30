(in-package #:goofai)

(defun episode-intro-p (line title)
  ;; Introductions can expand a personal name or give it an honorific.
  (let* ((name (subseq line 0 (ppcre:scan ",| \\(| (?:is|was|served as) " line)))
         (base (ppcre:regex-replace " (?:[IVX]+|[JS]r\\.)$" name ""))
         (space (position #\Space title :from-end t)))
    (or (equal name title)
        (and space (uiop:string-suffix-p base (subseq title space))))))

(defun episode-clause (line title opening resume)
  ;; A pronoun can resume the subject of the introduction, never an
  ;; arbitrary name from elsewhere in the article.
  (ppcre:register-groups-bind (actor clause)
      ("(?x)^(?:An?[ ][^,;]{1,80},[ ](?=he[ ]|she[ ]))?
        ([^,();]{1,90}?)(?:,[ ][A-Za-z ]{1,40},?)?(?:[ ]\\([^()]*\\))?
        (?:,?[ ](?:commonly[ ]|better[ ])?known[ ]as[ ][^,]+,)?[ ]
        (?:(?:is|was)[ ][^;]{1,120}?[ ]who[ ])?
        (?:is|was|(?:has[ ]|had[ ]|also[ ])?served[ ]as)[ ](.+)$" line)
    (when (or (equal actor title)
              (and opening (episode-intro-p actor title))
              (and resume (member actor '("he" "she" "it" "this city") :test #'string-equal)))
      clause)))

(defun episode-office (clause previous)
  ;; Only the same role can omit its jurisdiction. In particular, "vice
  ;; president" must never inherit the office of "president" or vice versa.
  (ppcre:register-groups-bind (role owner rest)
      ("(?x)^(?:(?:also|currently|previously|formerly)[ ])?(?:the[ ])?
        (?:(?:[0-9]+(?:st|nd|rd|th)|first|second|third)(?:[ ]and[ ][0-9]+(?:st|nd|rd|th))?[ ])?
        (?!not[ ]|never[ ]|former[ ])([A-Za-z-]+(?:[ ][A-Za-z-]+){0,2}?)
        (?:[ ]of[ ](?:the[ ])?([A-Z][\\w’'-]*(?:[ ](?:of|the|[A-Z][\\w’'-]*)){0,7}))?
        (?=[,.]|[ ](?:from|between|since|before|and|\\()|$)(.*)$" clause)
    (let* ((p (concatenate 'string (role-name role) " of"))
           (office (cond (owner (cons p (phrase owner)))
                         ((equal p (car previous)) previous))))
      (values office rest (null owner)))))

(defun map-terms (office rest evidence emit)
  ;; Bind each interval separately, including "and [as the ...] from ...".
  (ppcre:register-groups-bind (span tail)
      ("(?x)^(?:,[ ]serving|[ ]before)?[ ]
        (from[ ]\\d{3,4}[ ](?:to|until)[ ]\\d{3,4}|between[ ]\\d{3,4}[ ]and[ ]\\d{3,4}|
         \\(\\d{3,4}[-–—]\\d{3,4}\\))(?=[., ]|$)(.*)$" rest)
    (destructuring-bind (a b) (mapcar #'parse-integer (ppcre:all-matches-as-strings "\\d+" span))
      (when (<= a b)
        (funcall emit (car office) (cdr office) (list :from a :to b) evidence)))
    (ppcre:register-groups-bind (more) ("^ and (?:again |as )?(.+)$" tail)
      (if (uiop:string-prefix-p "from " more)
          (map-terms office (concatenate 'string " " more) evidence emit)
          (multiple-value-bind (next dates) (episode-office more office)
            (when next (map-terms next dates evidence emit)))))))

(defun map-episodes (title text emit)
  (let* ((lines (article-sentences text))
         (intro (and lines (episode-intro-p (first lines) title)))
         previous prior-line)
    (loop for line in lines for n from 1
          for clause = (when (and (or (<= n 3) (uiop:string-prefix-p title line))
                                  (not (ppcre:scan "\\b(?:except|intermittently|sporadically)\\b" line)))
                         (episode-clause line title (= 1 n) (and intro (or (= n 2) (and (= n 3) previous)))))
          do (multiple-value-bind (office rest inherited)
                 (when clause (episode-office clause previous))
               (when office
                 (map-terms office rest (if inherited (format nil "~A ~A" prior-line line) line) emit))
               ;; Do not carry an omitted or ambiguous owner any further.
               (setf previous (and office (not inherited) (not (search " and " rest)) office)
                     prior-line line)))))

(defun read-episodes (d subject &optional brief)
  (let (rows)
    (dolist (cat (editions (dialog-catalog d)) (nreverse rows))
      (multiple-value-bind (text title) (edition-article d cat subject (unless brief :prose))
        (when text
          (map-episodes title text
            (lambda (p object scope line)
              (let ((fact (list p subject object)) (source (description-source cat title line)))
                (tell (dialog-world d) fact source scope)
                (pushnew (list fact scope source) rows :test #'equal)))))))))

(defmethod title-prefix-p ((cat catalog) prefix)
  (loop for key being the hash-keys of (catalog-titles cat)
        thereis (uiop:string-prefix-p prefix key)))

(defun role-list-prefix (role)
  (format nil "list of ~A of " (plural-noun (subseq role 0 (- (length role) 3)))))

(defun role-owner (d owner)
  ;; Resolve the jurisdiction locally to this lookup. A name redirect is
  ;; useful for finding a list, but is never evidence of holding office.
  (let* ((key (refer d owner)) (cat (dialog-catalog d)))
    (or (and (not (catalog-title cat key))
             (loop for leaf in (editions cat) for link = (catalog-link leaf key)
                   when (and link (catalog-title leaf link)
                             (not (search "(disambiguation)" link))) return link))
        key)))

(defun role-terms (d wording)
  ;; A short title can redirect to a full “office of jurisdiction” title.
  (let ((key (phrase wording)) (layers (editions (dialog-catalog d))))
    (flet ((parse (title)
             (when (and title (not (uiop:string-prefix-p "list of " title)))
               (ppcre:register-groups-bind (role owner)
                   ("^([a-z-]+(?: [a-z-]+){0,2}) of (.+)$" title)
                 (list (concatenate 'string role " of") (role-owner d owner))))))
      (or (parse key)
          (loop for alias in (if (ppcre:scan "^(?:[a-z]\\.)+[a-z]\\.? " key)
                                 (list key (remove #\. key)) (list key))
                thereis (loop for leaf in layers thereis (parse (catalog-link leaf alias))))
          (ppcre:register-groups-bind (owner role) ("^(.+?)['’]s? ([a-z-]+(?: [a-z-]+){0,2})$" key)
            (list (concatenate 'string role " of") (role-owner d owner)))))))

(defun list-candidates (cat role object year)
  ;; Dates in a list row can refer to an election, birth, or another
  ;; person. Use them only to prioritize biographies worth opening.
  (let ((prefix (role-list-prefix role)) names)
    (dolist (article '("" "the "))
      (let* ((key (concatenate 'string prefix article object))
             (title (or (catalog-title cat key)
                        (let ((to (catalog-link cat key))) (and to (catalog-title cat to)))))
             (xml (and title (page-xml cat title))))
        (when xml
          (dolist (raw (cdr (ppcre:split "(?m)^\\|-+" xml)))
            (let* ((row (ppcre:regex-replace-all "(?is)\\{\\{(?:sfn|cite)[^{}]*\\}\\}|<ref\\b.*?</ref>"
                                                  (wiki-unescape raw) ""))
                   (years (mapcar #'parse-integer (ppcre:all-matches-as-strings "\\b[12][0-9]{3}\\b" row))))
              (when (and years (<= (reduce #'min years) year (reduce #'max years)))
                (ppcre:do-register-groups (first last link)
                    ("(?i)\\{\\{sortname\\|([^|{}]+)\\|([^|{}]+)|\\[\\[([^]|#:\\n]+)(?:\\||\\]\\])" row)
                  (let ((name (or link (format nil "~A ~A" first last))))
                    (when (ppcre:scan "^[A-Z][^0-9]{1,65}$" name)
                      (pushnew (string-downcase name) names :test #'equal))))))))))
    (first-n (nreverse names) 48)))
