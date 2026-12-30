(in-package #:goofai)

(defun wiki-unescape (text)
  (if (not (find #\& text)) text
      (with-output-to-string (out)
        (loop with start = 0
              for pos = (position #\& text :start start) while pos
              for end = (position #\; text :start pos :end (min (length text) (+ pos 12)))
              for name = (and end (subseq text (1+ pos) end))
              for value = (or (second (assoc name '(("lt" "<") ("gt" ">") ("amp" "&") ("quot" "\"")
                                                   ("apos" "'") ("nbsp" " ") ("ndash" "–") ("mdash" "—"))
                                            :test #'equal))
                              (when (and name (ppcre:scan "^#(?:[0-9]{1,7}|x[0-9a-fA-F]{1,6})$" name))
                                (let* ((hex (char= #\x (char name 1)))
                                       (code (parse-integer name :start (if hex 2 1) :radix (if hex 16 10))))
                                  (when (and (< 0 code char-code-limit) (not (<= #xd800 code #xdfff)))
                                    (string (code-char code))))))
              do (write-string text out :start start :end pos)
                 (write-string (or value "&") out)
                 (setf start (1+ (if value end pos)))
              finally (write-string text out :start start)))))

(defun wiki-link (link)
  (cond ((ppcre:scan "(?i)^\\[\\[\\s*(file|image|category|help|media):" link) "")
        ((position #\| link)
         (subseq link (1+ (position #\| link :from-end t)) (- (length link) 2)))
        (t (subseq link 2 (or (position #\# link) (- (length link) 2))))))

(defun wiki-prose (text)
  ;; Mask block tags, tables and balanced templates in one left-to-right pass.
  ;; Blocks can contain newlines and arbitrarily nested templates.
  (with-output-to-string (out)
    (let ((start 0) (depth 0) (tables 0) hidden)
      (ppcre:do-matches (a b "(?i)<!--|-->|</?[a-z][^<>]*>|\\{\\{|\\}\\}|\\{\\||\\|\\}(?!\\})" text)
        (let ((visible (not (or hidden (plusp depth) (plusp tables)))))
          (when visible (write-string text out :start start :end a))
          (cond (hidden
                 (when (string-equal hidden text :start2 a :end2 b) (setf hidden nil)))
                ((char= (char text a) #\<)
                 (let ((tag (subseq text a b)))
                   (cond ((equal tag "<!--") (setf hidden "-->"))
                         ((ppcre:scan "(?i)^<br\\b" tag) (when visible (write-char #\Space out)))
                         ((char/= (char text (- b 2)) #\/)
                          (ppcre:register-groups-bind (type)
                              ("(?i)^<(ref|references|gallery|imagemap|timeline|syntaxhighlight|score|mapframe)\\b" tag)
                            (setf hidden (format nil "</~A>" type)))))))
                ((char= (char text a) #\{)
                 (if (char= (char text (1+ a)) #\{) (incf depth) (incf tables)))
                ((char= (char text a) #\}) (when (plusp depth) (decf depth)))
                ((char= (char text a) #\|) (when (plusp tables) (decf tables))))
          (setf start b)))
      (unless (or hidden (plusp depth) (plusp tables)) (write-string text out :start start)))))

(defun wiki-paragraph (text)
  ;; Only run the inline replacements on individual paragraphs.
  (macrolet ((strip (pattern &optional (by ""))
               `(multiple-value-bind (result changed)
                    (ppcre:regex-replace-all ,pattern text ,by :simple-calls t)
                  (setf text result)
                  changed)))
    (when (find #\[ text)
      (when (search "[http" text) (strip "\\[https?://[^\\s\\]]+\\s*([^\\]]*)\\]" "\\1"))
      (when (search "IPA" text) (strip "(?i)\\[\\[Help:IPA[^\\]]+\\]\\]\\]?"))
      (loop repeat 12 while (strip "\\[\\[[^\\[\\]]*\\]\\]" #'wiki-link)))
    (when (search "''" text) (strip "'{2,}"))
    (when (find #\( text)
      (strip "(?i)^\\s*\\((?:for|see) [^()]*\\)")
      (strip "(?i)\\s{0,4}\\((?:[\\s,;:/]|or\\b|US chiefly){0,80}\\)"))
    (setf text (wiki-unescape text))
    (strip "[ \\t]{1,4}(?=[,;.])")
    (strip "\\s{2,}|[^\\S ]" " ")
    (string-trim " " text)))

(defun wiki-clean (raw start end separator)
  (let ((text (wiki-unescape (subseq raw start end))))
    (when (find #\{ text)
      (setf text (ppcre:regex-replace-all
                  "(?i)\\{\\{(?:convert|cvt)\\|([0-9., -]+)\\|([a-z0-9²³]+)(?:\\|[^{}]*)?\\}\\}"
                  text "\\1 \\2")))
    (with-input-from-string (in (wiki-prose text))
      (with-output-to-string (out)
        (loop with prior for line = (read-line in nil) while line
              unless (ppcre:scan "^[ \\t]*(?:$|[*#:;|=!])" line) do
                (let ((s (wiki-paragraph line)))
                  (when (plusp (length s))
                    (when prior (write-char separator out))
                    (write-string s out)
                    (setf prior t))))))))

(defun wiki-content (raw full-text)
  (let* ((first-section (ppcre:scan "(?m)^==+" raw))
         (lead (wiki-clean raw 0 first-section #\Space)))
    (values lead
            (if (and full-text first-section)
                (wiki-clean raw first-section
                            (ppcre:scan "(?im)^==+[ \\t]*(?:references?|notes(?: and references)?|citations?|sources|bibliography|works cited|footnotes|further reading|(?:external|other) (?:links|websites)|see also|related pages|gallery)[ \\t]*==+" raw :start first-section)
                            #\Newline)
                ""))))

;; Some English leads lose the dash between two dates when a template
;; is stripped. Require two full dates in the subject's introduction.
(defparameter *life-dates*
  (let* ((month "(?:January|February|March|April|May|June|July|August|September|October|November|December)")
         (day "[0-9]{1,2}")
         (date (format nil "(?:~A *~A|~A *~A,?) *([0-9]{4})" day month month day)))
    (ppcre:create-scanner
     (format nil "^((?:(?! (?:is|was|are|were) ).){1,140}?\\((?:[^()]{0,100}?; *)?~A) *[–—-]? *(~A\\))" date date))))

(defun map-life-years (lead xml emit)
  (when xml
    ;; Revision comments can contain deleted category links.
    (let* ((start (search "<text" xml)) (end (and start (search "</text>" xml :start2 start))))
      (when end
        (ppcre:do-register-groups (line year kind)
            ("(?im)^[ \\t]*\\[\\[(Category: *(?:([0-9]{1,4}(?: BC)?) (births|deaths)|Living people)) *(?:\\||\\]\\])"
             xml nil :start start :end end)
          (if year
              (funcall emit (if (string-equal kind "births") "birth year" "death year")
                       (string-upcase year) line)
              (ppcre:register-groups-bind (stamp) ("<timestamp>([0-9-]+)T" xml)
                (funcall emit "alive in" (subseq stamp 0 4)
                         (format nil "~A (revision of ~A)" line stamp))))))))
  ;; Events also have parenthesized date ranges. Require biographical
  ;; context before reading one as a lifespan.
  (ppcre:register-groups-bind (start birth end death) (*life-dates* lead)
    (when (ppcre:scan "^[^.]{1,600}?(?:\\b(?:he|she|his|her|born)\\b|\\. (?:He|She|His|Her|Born)\\b)" lead)
      (let ((line (format nil "~A – ~A" start end)))
        (funcall emit "birth year" birth line)
        (funcall emit "death year" death line)))))

(defun map-infobox-fields (xml emit)
  ;; Only separators at the outer template depth start fields. A link's
  ;; display text and nested list items can both contain vertical bars.
  (let ((start (and xml (ppcre:scan "(?i)\\{\\{\\s*infobox\\b" xml)))
        (depth 0) from)
    (when start
      (ppcre:do-matches (a b "\\{\\{|\\}\\}|\\[\\[|\\]\\]|\\|" xml nil :start start)
        (let ((ch (char xml a)))
          (when (and from (= depth 1) (find ch "|}"))
            (ppcre:register-groups-bind (key value)
                ("(?is)^\\s*([a-z-]+)\\s*=\\s*(.+)$" (subseq xml from a))
              (funcall emit (string-downcase key) (wiki-unescape value))))
          (cond ((find ch "{[") (incf depth))
                ((find ch "}]") (when (zerop (decf depth)) (return)))
                ((= depth 1) (setf from b))))))))

(defun map-field-links (value emit)
  ;; A second template below the list may describe a different group.
  (let ((items (or (ppcre:register-groups-bind (list)
                       ("(?i)^\\{\\{(?:ubl(?:ist)?|unbulleted list|hlist|flatlist|plainlist)\\s*\\|([^{}]+)\\}\\}" value)
                     list)
                   (subseq value 0 (ppcre:scan "(?i)\\{\\{|<ref\\b" value)))))
    (ppcre:do-register-groups (target alias label)
        ("(?i)(?:^|[|*]|<br\\s*/?>|,| and )\\s*\\[\\[([^]|#:\\n]+)(?:\\|([^]\\n]+))?\\]\\](?:\\s*\\(([a-z-]+)\\))?" items)
      (funcall emit (substitute #\Space #\_ target) (or alias target)
               (and label (string-downcase label))))))

(defun wiki-fields (emit title raw)
  ;; Preserve the link target and the printed form before removing templates.
  (ppcre:register-groups-bind (field)
      ("(?im)^\\s*\\|[ \\t]*demonyms?[ \\t]*=[ \\t]*(.+)$" raw)
    (let* ((field (subseq field 0 (search "&lt;ref" field)))
           (value (ppcre:regex-replace "^\\{\\{(?:hlist|unbulleted list)\\s*\\|\\s*" field "")))
      (ppcre:do-register-groups (target label plain)
          ("(?:\\[\\[([^]|#]+)(?:\\|([^]]+))?\\]\\]|(?:^|\\|)\\s*([\\w' -]+))" value)
        (dolist (word (remove-duplicates (list target label plain) :test #'equal))
          (when (and word (ppcre:scan "^[A-Z][\\w' -]{1,40}$" word)
                     (not (ppcre:scan " of | citizenship$" word)))
            (funcall emit "demonym" title (string-trim " " word))))))))

(defun wiki-senses (emit title raw)
  ;; Only the leading link of a list item names a possible meaning.
  ;; Later links often describe the subject or point to related topics.
  (let ((name (ppcre:regex-replace "(?i) \\(disambiguation\\)$" title ""))
        (end (ppcre:scan "(?im)^==+\\s*see also\\s*==" raw)))
    (ppcre:do-register-groups (target)
        ("(?m)^\\*+[ \\t]*'{0,3}\\[\\[([^]|#:\\n]+)(?:\\||\\]\\])" (if end (subseq raw 0 end) raw))
      (let ((target (substitute #\Space #\_ (wiki-unescape (string-trim " " target)))))
        (unless (or (string-equal name target) (zerop (length target)))
          (funcall emit "sense" name target))))))

(defun wiki-article (function page metadata full-text)
  (unless (and (search "<ns>" page) (not (search "<ns>0</ns>" page)))
    (let* ((title (search "<title>" page))
           (end (and title (search "</title>" page :start2 title)))
           (tag (and end (search "<text" page :start2 end)))
           (start (and tag (position #\> page :start tag)))
           (stop (and start (position #\< page :start start))))
      (when (and stop (> stop (1+ start)))
        (let ((raw (subseq page (1+ start) stop))
              (name (wiki-unescape (subseq page (+ title 7) end))))
          ;; Some redirects have an actual definition after the directive.
          (ppcre:register-groups-bind (target)
              ("(?i)^\\s*#redirect\\s*:?\\s*\\[\\[([^]|]+)" raw)
            (when (and metadata (not (find #\# target)) (not (find #\: target)))
              (funcall metadata "redirect" name (wiki-unescape target)))
            (let ((line (position #\Newline raw)))
              (unless line (return-from wiki-article))
              (setf raw (subseq raw (1+ line)))
              (unless (ppcre:scan "(?im)^[\\w' ].{0,90} (?:is|are|was|were) " raw)
                (return-from wiki-article))))
          (when (or (ppcre:scan "(?i)\\(disambiguation\\)$" name)
                    (ppcre:scan "(?i)\\{\\{\\s*(?:disambig(?:uation)?|dab|hndis|geodis)\\s*[|}]" raw))
            (when metadata (wiki-senses metadata name raw))
            (return-from wiki-article))
          (unless (ppcre:scan "(?i)^\\s*#redirect\\b" raw)
            (multiple-value-bind (lead body) (wiki-content raw full-text)
              ;; Some pages start at a heading. Use their first paragraph once.
              (when (and (zerop (length lead)) (plusp (length body)))
                (let ((break (position #\Newline body)))
                  (setf lead (subseq body 0 break)
                        body (if break (subseq body (1+ break)) ""))))
              (unless (or (zerop (length lead))
                          (ppcre:scan "(?i)^[^.!?]{1,80} (?:can|may) (?:also )?(?:mean|refer to)[: ]*$" lead))
                (when (and metadata (or (search "demonym" raw) (search "Demonym" raw)))
                  (wiki-fields metadata name raw))
                (if full-text (funcall function name lead body) (funcall function name lead))
                t))))))))

(defun map-wiki-stream (function stream limit metadata full-text skip-pages progress raw-page)
  ;; Retain the last six characters of each chunk in case </page> straddles
  ;; a read. Wikitext is XML-escaped, so only real page boundaries can match.
  (let ((page (make-string-output-stream)) (count 0) (pages 0)
        (buffer (make-string 65536)) (carry 0) unfinished)
    (loop for n = (read-sequence buffer stream :start carry) while (> n carry) do
      (loop for start = 0 then (+ end 7)
            for end = (search "</page>" buffer :start2 start :end2 n)
            for stop = (or end (max start (- n 6)))
            when (>= pages skip-pages) do (write-string buffer page :start start :end stop)
            unless end do
              (setf carry (- n stop)
                    unfinished (or unfinished (and full-text (search "<page" buffer :start2 start :end2 n))))
              (replace buffer buffer :start2 stop :end2 n)
              (return)
            do (incf pages) (setf unfinished nil)
            when (> pages skip-pages) do
              (let ((xml (get-output-stream-string page)))
                (when raw-page (funcall raw-page xml))
                (when (wiki-article function xml metadata full-text) (incf count)))
              (when progress (funcall progress pages))
              (when (eql count limit) (return-from map-wiki-stream count))))
    (when unfinished (error "Incomplete XML at raw page ~D." (1+ pages)))
    count))

(defun map-wiki (function input &key limit metadata full-text (skip-pages 0) progress raw-page)
  "Call FUNCTION with title and lead for each article. FULL-TEXT adds a third
argument, the following prose with paragraphs separated by newlines. INPUT is
a character stream, UTF-8 XML path or bzip2 dump (including multistream shards).
METADATA receives (field title value) for redirects, possible senses and demonyms.
RAW-PAGE receives each XML block up to but excluding </page>, before filtering.
Skip SKIP-PAGES raw pages. Call PROGRESS with the absolute one-based raw page
number after each subsequent page, including filtered pages. Return the number
of delivered articles, up to LIMIT."
  (check-type limit (or null (integer 0 *)))
  (check-type skip-pages (integer 0 *))
  (flet ((consume (in)
           (map-wiki-stream function in limit metadata full-text skip-pages progress raw-page)))
    (cond ((eql limit 0) 0)
          ((streamp input) (consume input))
          ((string-equal "bz2" (pathname-type input))
           (let ((proc (uiop:launch-program '("bzip2" "-dc") :input (pathname input)
                                            :output :stream :external-format :utf-8))
                 count)
             (unwind-protect
                  (setf count (consume (uiop:process-info-output proc)))
               (uiop:close-streams proc)
               (let ((status (uiop:wait-process proc)))
                 (when (and count (not (eql count limit)) (not (zerop status)))
                   (error "bzip2 failed on ~A (exit ~A)" input status))))))
          (t (with-open-file (in input :external-format :utf-8) (consume in))))))
