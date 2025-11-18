(asdf:defsystem "data2paper"
  :version "1.0.0"
  :serial t
  :depends-on ("cl-csv" 
               "jonathan" 
               "uiop" 
               "parse-number"
               "cl-ppcre") 
  :components ((:file "src/data-loader")
               (:file "src/analysis")
               (:file "src/report-gen")
               (:file "src/main")))