(asdf:defsystem "goofai"
  :description "Symbolic discovery from attributed observations"
  :depends-on ("cl-ppcre")
  :serial t
  :components ((:file "graph") (:file "discovery") (:file "inquiry")
               (:file "lab") (:file "wiki") (:file "vocabulary") (:file "text")
               (:file "catalog") (:file "answers") (:file "features") (:file "reason") (:file "chat")))

(asdf:defsystem "goofai/archive"
  :description "Incremental Wikipedia archive on disk"
  :depends-on ("goofai" "cffi")
  :serial t
  :components ((:file "sqlite") (:file "opencyc") (:file "archive") (:file "foundation")))
