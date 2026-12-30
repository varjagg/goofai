;; ./chat [archive.sqlite [english.sqlite] | paragraphs.txt | dump.xml[.bz2] [pages]]
;; ./chat --index archive.sqlite dump.xml.bz2 [shard.xml-pNNpNN.bz2 ...] [opencyc.owl.gz]
;; ./chat --merge enwiki.sqlite part1.sqlite [part2.sqlite ...]
;; sbcl --script run.lisp [paragraphs.txt | dump.xml[.bz2] [pages [subject]] | --lab]
(require :asdf)
(unless (find-package :ql) (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
(asdf:load-asd (merge-pathnames "goofai.asd" *load-pathname*))
(ql:quickload :goofai :silent t)
(in-package #:goofai)

(defun load-archive ()
  (ql:quickload "goofai/archive" :silent t))

(defun update-archive (database files)
  (load-archive)
  (let ((owl (find-if (lambda (s) (ppcre:scan "(?i)[.]owl(?:[.]gz)?$" s)) files)))
    (format t "~&~:D article~:P indexed for this input. Open ~A with ./chat~%"
            (if owl (index-archive database (remove owl files) :ontology owl)
                (index-archive database files)) database)))

(let ((args (uiop:command-line-arguments)))
  (when (equal (first args) "--chat") (pop args))
  (when (member (first args) '("--index" "--merge") :test #'equal)
    (handler-case
        (progn
          (unless (cddr args) (error "Usage: ./chat ~A DATABASE.sqlite INPUT [more inputs...]" (first args)))
          (if (equal (first args) "--merge")
              (progn (load-archive) (merge-archives (second args) (cddr args)))
              (update-archive (second args) (cddr args))))
      #+sbcl (sb-sys:interactive-interrupt ()
               (format *error-output* "~&Stopped. Run the same command to resume.~%")
               (uiop:quit 130))
      (error (e)
        (format *error-output* "~&Import stopped. ~A~%" e)
        (uiop:quit 1)))
    (uiop:quit)))

(destructuring-bind (&optional file pages subject) (uiop:command-line-arguments)
  (cond ((equal file "--chat")
         (let* ((path (or pages
                          (unless (or (probe-file (simplewiki-dump)) (probe-file (simplewiki-archive)))
                            (english-archive))
                          (simplewiki-dump)))
                (w (make-world))
                (cat (cond ((and (not pages) (not (probe-file path)) (not (probe-file (simplewiki-archive))))
                            (format t "~&No default dump found. Starting with an empty notebook.~%") nil)
                           ((member (pathname-type path) '("sqlite" "sqlite3" "db") :test #'string-equal)
                            (load-archive)
                            (open-archive path :english subject))
                           ((member (pathname-type path) '("xml" "bz2") :test #'string-equal)
                            (open-catalog :input path :limit (and subject (parse-integer subject))))
                           (t (read-corpus w path) nil))))
           (unwind-protect
                (progn
                  (dolist (leaf (editions cat))
                    (multiple-value-bind (articles pages) (catalog-count leaf)
                      (format t "~&~A is ready. ~:D articles with prose~@[ from ~:D pages~].~@[ OpenCyc adds ~:D concepts.~]~%"
                              (catalog-label leaf) articles pages (ontology-count leaf))))
                  (chat (make-dialogue :world w :catalog cat)))
             (close-catalog cat))))
        ((equal file "--lab")
         (multiple-value-bind (w history) (word-lab)
           (format t "~&After ~D probes, ~A~%" (length history) w)
           (dolist (law (laws w)) (format t "~A~%" law)))
         (multiple-value-bind (eqs w programs)
             (synthesize (word-operations) '("cedar" "apple" "peach" "sand") :depth 5)
           (format t "~&~D programs and ~D reductions on ~D strings~%"
                   (length programs) (length eqs) (length (facts w '("reverse" :x :y))))
           (loop for (lhs rhs) in eqs repeat 10 do (format t "~S => ~S~%" lhs rhs))))
        (t
         (let ((w (make-world)))
           (if (member (pathname-type (or file "notes.txt")) '("xml" "bz2") :test #'string-equal)
               (read-wiki w (pathname file) :limit (if pages (parse-integer pages) 1000))
               (read-corpus w (or file (merge-pathnames "notes.txt" *load-pathname*))))
           (report (discover w :subject (and subject (phrase subject))))
           (unless file
             (let ((example (find :analogy (questions w) :key #'first)))
               (when example (pprint (why w (second example))) (terpri))))))))
