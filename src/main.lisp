(in-package :cl-user)

(defpackage #:data2paper.main
  (:use #:cl 
        #:uiop
        #:data2paper.data-loader 
        #:data2paper.analysis 
        #:data2paper.report-gen)
  (:export #:run-analysis))

(in-package #:data2paper.main)

(defun find-input-csv-file ()
  "finding first csv file at data/."
  (let ((data-dir (uiop:pathname-directory-pathname "data/")))
    (let ((files (uiop:directory-files data-dir "*.csv")))
      (when files
        (first files)))))

(defun run-analysis ()
  "Mainframe function data2paper system"
  (format t "--------------------------------------------------~%")
  (format t "          DATA2PAPER: LISP ASSETS ANALYTICS          ~%")
  (format t "--------------------------------------------------~%")
  
  (let* ((config (load-json-config "data/config.json"))
         (input-file-path (find-input-csv-file))
         (raw-data (if input-file-path (load-csv-data input-file-path) nil)))
    
    (format t "~% DEBUGGING RAW DATA STATUS ~%")
    (if raw-data
        (format t "STATUS: DATA FOUND. Load from: ~A. Jumlah Baris: ~D~%" 
                (file-namestring input-file-path)
                (length raw-data))
        (format t "STATUS: DATA FAIL TO LOAD (NIL). Pastikan ada file CSV di folder 'data/'.~%"))
    
    (when (and raw-data (listp raw-data))
        (format t "DATA SAMPLE (3 baris pertama):~%")
        (loop for row in (subseq raw-data 0 (min 3 (length raw-data)))
              do (format t "  ~A~%" row)))
    (format t "DEBUGGING FINISH ~%")
    
    (if raw-data
        (progn
          (format t "~&Starting market analytics...~%")
          (let ((analysis-results (perform-analysis raw-data config)))
            (format t "~&Analytics finished. ~D result found.~%" (length analysis-results))

            (generate-latex-files analysis-results "templates/report-template.tex" config input-file-path)
            
            (compile-latex "report.tex")
            
            (format t "~&Process finished. View last report at build/report.pdf~%")))

        (format *error-output* "~&Fail to run analytics because theres no data available. Process stopped.~%"))))