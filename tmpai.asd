(asdf:defsystem "tmpai"
  :description "Symbolic discovery from attributed observations"
  :depends-on ("cl-ppcre")
  :serial t
  :components ((:file "graph") (:file "discovery") (:file "inquiry")
               (:file "lab") (:file "wiki") (:file "vocabulary") (:file "text")
               (:file "catalog") (:file "answers") (:file "features") (:file "reason") (:file "chat")))

(asdf:defsystem "tmpai/archive"
  :description "Incremental Wikipedia archive on disk"
  :depends-on ("tmpai" "cffi")
  :serial t
  :components ((:file "sqlite") (:file "opencyc") (:file "archive") (:file "foundation")))
