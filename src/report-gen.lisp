(in-package :cl-user)

(defpackage #:data2paper.report-gen
  (:use #:cl #:uiop #:cl-ppcre) 
  (:export #:generate-latex-files
           #:compile-latex
           #:substitute-placeholders
           #:string-getf)) 

(in-package #:data2paper.report-gen)

(defun string-getf (plist key-string)
  "Looking value in (plist), key is string/symbol"
  (loop for (k v) on plist by #'cddr
        when (and (stringp k) (string= k key-string))
          return v
        when (and (symbolp k) (string-equal (symbol-name k) key-string))
          return v))

(defun get-analysis-period-string (results)
  "Analytics period from results (raw-data)"
  (data2paper.analysis:get-analysis-period (getf results :raw-data)))

(defun get-base-input-filename (input-file-path)
  "Inputting data files (csv)"
  (let* ((filename-with-ext (file-namestring input-file-path)))
    (pathname-name filename-with-ext)))

(defun write-volatility-table (results config) 
  "Snippet LaTeX (volatility table > file volatility_table.tex)"
  (declare (ignore config)) 
  (let ((output-file "volatility_table.tex")
        (analysis-period-string (get-analysis-period-string results))
        (volatility-data (getf results :volatility-table))) 
    
    (format t "~&Menghasilkan tabel LaTeX ke ~A...~%" output-file)
    (with-open-file (stream output-file :direction :output :if-exists :supersede)
      
      (format stream "\\begin{table}[h]~%")
      (format stream "\\centering~%")
      (format stream "\\caption{Volatilitas Tahunan Aset Kunci (Periode: ~A)}~%" analysis-period-string)
      (format stream "\\label{tab:volatility}~%")
      (format stream "\\begin{tabular}{l c}~%") 
      
      (format stream "\\toprule~%")
      (format stream "Aset & Volatilitas (\\(\\sigma\\)) \\\\~%") 
      (format stream "\\midrule~%")
      
      (dolist (item volatility-data) 
        (format stream "~A & ~A \\\\~%" 
                (getf item :asset)     
                (getf item :volatility))) 
      
      (format stream "\\bottomrule~%")
      (format stream "\\end{tabular}~%")
      (format stream "\\end{table}~%")
      )
    (format t "~&File ~A berhasil dibuat.~%" output-file)))

(defun write-correlation-matrix (results)
  "Snippet LaTeX (correlation matriks > file correlation_matrix.tex)"
  (let ((output-file "correlation_matrix.tex")
        (analysis-period-string (get-analysis-period-string results))
        (assets (getf results :assets)))

    (format t "~&Menghasilkan matriks korelasi LaTeX ke ~A...~%" output-file)
    (with-open-file (stream output-file :direction :output :if-exists :supersede)
      (format stream "\\begin{table}[h]~%")
      (format stream "\\centering~%")
      (format stream "\\caption{Matriks Korelasi Pengembalian Harian (Periode: ~A)}~%" analysis-period-string)
      (format stream "\\label{tab:correlation}~%")
      
      (format stream "\\begin{tabular}{l~A}~%" 
              (make-string (length assets) :initial-element #\c))
      (format stream "~A~%" (data2paper.analysis:get-correlation-matrix-latex results))
      (format stream "\\end{tabular}~%")
      (format stream "\\end{table}~%"))
    (format t "~&File ~A berhasil dibuat.~%" output-file)))

(defun generate-latex-files (results template-file config input-file-path) 
  "Copying main template & make snippet LaTeX."
  (let* ((report-file "report.tex")
         (template-content (uiop:read-file-string template-file))
         (processed-content (substitute-placeholders template-content config results input-file-path)))
    
    (format t "~&Menyalin template utama dan mengganti placeholder...~%")
    (with-open-file (stream report-file :direction :output :if-exists :supersede)
      (format stream "~A" processed-content))
    
    (write-volatility-table results config)
    (write-correlation-matrix results)
    
    (format t "~&Semua file LaTeX yang diperlukan telah disiapkan.~%")))


(defun compile-latex (filename)
  "Running pdflatex dan biber, temp files at folder docs/ and final output at build/."
  (let ((base-name (pathname-name filename))
        (docs-dir "docs")
        (build-dir "build")) 
    
    (format t "~% Start Compiling LaTeX.. ~%")
    
    (uiop:run-program (list "mkdir" "-p" docs-dir) :ignore-error-status t)
    (uiop:run-program (list "mkdir" "-p" build-dir) :ignore-error-status t)
    
    (format t "~&1. pdflatex Pass 1 (Output > docs/)...~%")
    (uiop:run-program (list "pdflatex" "-output-directory" docs-dir filename) 
                      :output *standard-output* :error-output *error-output* :ignore-error-status t)
    
    (format t "~&2. Biber (Searching file in docs/)...~%")
    (uiop:run-program (list "biber" (concatenate 'string docs-dir "/" base-name)) 
                      :output *standard-output* :error-output *error-output* :ignore-error-status t)
    
    (format t "~&3. pdflatex Pass 2...~%")
    (uiop:run-program (list "pdflatex" "-output-directory" docs-dir filename) 
                      :output *standard-output* :error-output *error-output* :ignore-error-status t)
    
    (format t "~&4. Move report.pdf > build/...~%")
    (let* ((source-path (concatenate 'string docs-dir "/" base-name ".pdf"))
           (target-path (concatenate 'string build-dir "/" base-name ".pdf")))
      
      (when (uiop:file-exists-p target-path)
        (delete-file target-path))
        
      (uiop:copy-file source-path target-path)
      
      (when (uiop:file-exists-p source-path) 
        (delete-file source-path)))

    (let ((root-pdf-path (concatenate 'string base-name ".pdf")))
        (when (uiop:file-exists-p root-pdf-path)
            (delete-file root-pdf-path)
            (format t "  Duplicate ~A at root folder removed.~%" root-pdf-path)))
    
    (format t "~%SUCCESS: PDF file created at build/~A.pdf~%" base-name)))

(defun substitute-placeholders (template-string config results input-file-path)
  "Replace placeholder at LaTeX template with config dan analysis results."
  (let* (
           (title (string-getf config "report_title")) 
           (author (string-getf config "report_author"))
           (analysis-year-config (string-getf config "analysis_period"))

           (full-period-string (get-analysis-period-string results))

           (input-file-name-raw (string-trim '(#\Space #\Tab #\Newline #\Return) 
                                             (get-base-input-filename input-file-path)))
           (input-file-name (cl-ppcre:regex-replace-all "_" input-file-name-raw "\\_")) 
           
           (assets-list (getf results :assets))
           
           (assets-string (format nil "~{~A~^, ~}" assets-list))
           (s template-string))
    
    (format t "~&Substitution placeholder...~%")
    
    (setf s (cl-ppcre:regex-replace-all "REPORT_TITLE_PLACEHOLDER" s (or title "") :SIMPLE-CALLS T))
    (setf s (cl-ppcre:regex-replace-all "REPORT_AUTHOR_PLACEHOLDER" s (or author "") :SIMPLE-CALLS T))
    (setf s (cl-ppcre:regex-replace-all "ANALYSIS_PERIOD_PLACEHOLDER" s full-period-string :SIMPLE-CALLS T))
    
    (setf s (cl-ppcre:regex-replace-all "ANALYSIS_PERIODE_2024" s (or analysis-year-config "") :SIMPLE-CALLS T))
    
    (setf s (cl-ppcre:regex-replace-all "INPUT_FILE_NAME_PLACEHOLDER" 
                                       s 
                                       (format nil "~A.csv" input-file-name)
                                       :SIMPLE-CALLS T)) 
    
    (setf s (cl-ppcre:regex-replace-all "<TARGET_ASSETS_PLACEHOLDER>" s assets-string :SIMPLE-CALLS T))
    
    s))