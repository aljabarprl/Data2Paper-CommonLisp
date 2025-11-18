(defpackage #:data2paper.analysis
  (:use #:cl)
  (:export #:perform-analysis
           #:get-analysis-period
           #:get-asset-volatility-table
           #:get-correlation-matrix-latex
           #:mean
           #:stdev))

(in-package #:data2paper.analysis)

(defparameter *annual-trading-days* 252) 
(defparameter *annual-risk-free-rate* 0.02) 

(defparameter *asset-column-map* (list :BTC 1 
                                       :GOLD 2 
                                       :SP500 3)) 

(defun ensure-numeric-float (item)
  "double-float & string-trim"
  (if (numberp item)
      (coerce item 'double-float) 
      (handler-case
          (let* ((item-string (princ-to-string item))

                 (trimmed-string (string-trim '(#\Space #\Tab #\Newline #\Return) item-string))) 
            (when (string-equal trimmed-string "")
                (return-from ensure-numeric-float 0.0d0))
            (coerce (read-from-string trimmed-string) 'double-float))
        (error (e)
          (declare (ignore e))
         
          0.0d0))))

(defun mean (data)
  "average (Double-float)"
  (when data
    (coerce (/ (reduce #'+ data) (length data)) 'double-float)))

(defun stdev (data)
  "standard deviation sampel (N-1)"
  (when data
    (let ((m (mean data))
          (n (length data)))
      (when (> n 1)
        (let ((variance (/ (reduce #'+ (mapcar (lambda (x) (expt (- x m) 2)) data))
                           (- n 1))))
          (sqrt variance))))))

(defun covariance (data1 data2)
  "kovariansi sampel (N-1)"
  (when (and data1 data2 (= (length data1) (length data2)) (> (length data1) 1))
    (let* ((m1 (mean data1))
           (m2 (mean data2))
           (n (length data1)))
      (/ (reduce #'+ 
                 (mapcar (lambda (x y) 
                           (* (- x m1) (- y m2)))
                         data1 data2))
         (- n 1)))))

(defun correlation (data1 data2)
  "koefisien korelasi Pearson"
  (let ((cov (covariance data1 data2))
        (sd1 (stdev data1))
        (sd2 (stdev data2)))
    (when (and cov sd1 sd2 (> sd1 0) (> sd2 0))
      (/ cov (* sd1 sd2)))))

(defun calculate-log-returns (prices)
  "ignore data 0/negatif."
  (let ((returns-with-nils
          (loop for p2 in (cdr prices)
                for p1 in prices
                collect (if (or (<= p1 0.0d0) (<= p2 0.0d0)) 
                            nil
                            (log (/ p2 p1))))))
    (remove nil returns-with-nils)))

(defun calculate-annualized-volatility (returns)
  "volatilitas (252 days trading)"
  (let ((daily-stdev (stdev returns)))
    (when daily-stdev
      (* daily-stdev (sqrt 252.0d0))))) 

(defun calculate-correlation-matrix (asset-returns)
  "matriks korelasi"
  (let* ((num-assets (length asset-returns))
         (matrix (make-array (list num-assets num-assets))))

    (loop for i from 0 below num-assets do
      (loop for j from i below num-assets do
        (let* ((returns-i (nth i asset-returns))
               (returns-j (nth j asset-returns))
               (correlation-value (when (and returns-i returns-j (>= (length returns-i) 2))
                                    (correlation returns-i returns-j))))
          (setf (aref matrix i j) correlation-value)
          (setf (aref matrix j i) correlation-value))))
    
    (loop for i from 0 below num-assets
          collect (loop for j from 0 below num-assets
                        collect (aref matrix i j)))))

(defun perform-analysis (parsed-data config)
  "analysis returns, volatilitas, dan korelasi"
  
  (let* ((assets (or (getf config :target_assets)
                     (getf config :TARGET_ASSETS)
                     (list "BTC" "Gold" "SP500")))
         
         (data-rows (cdr parsed-data)) 
         
         (asset-data-list (loop for asset-string in assets 
                              
                                for asset-key = (intern (string-upcase asset-string) "KEYWORD") 
                                for col-index = (getf *asset-column-map* asset-key) 
                                
                                when col-index 
                                collect (let* ((prices (loop for row in data-rows
                                                            collect (ensure-numeric-float (nth col-index row)))) 
                                               (returns (when (> (length prices) 1) 
                                                          (calculate-log-returns prices))))
                                          (list :asset asset-string :prices prices :returns returns))))
         
         (all-returns (loop for data in asset-data-list
                            for returns = (getf data :returns)
                            when (and returns (>= (length returns) 2)) 
                            collect returns))
         
         (volatility-table (loop for data in asset-data-list
                                 for returns = (getf data :returns)
                                 when (and returns (>= (length returns) 2)) 
                                 collect (list :ASSET (string-upcase (getf data :asset))
                                               :VOLATILITY (calculate-annualized-volatility returns)))) 
         
         (correlation-matrix (calculate-correlation-matrix all-returns)))

    (let* ((btc-data (car asset-data-list))
           (btc-prices (when btc-data (getf btc-data :prices)))
           (btc-returns (when btc-data (getf btc-data :returns))))
      (format t "DEBUGGING EXTRACTED PRICES (BTC) ~%")
      (if btc-prices
          (format t "Price: ~A. Sampel 5 Pertama: ~A~%" 
                  (length btc-prices)
                  (subseq btc-prices 0 (min 5 (length btc-prices))))
          (format t "PRICES BTC adalah NIL.~%"))
      (format t "DEBUGGING RETURNS (BTC) ~%")
      (if btc-returns
          (format t "Returns: ~A. Sampel 3 Pertama: ~A~%" 
                  (length btc-returns)
                  (subseq btc-returns 0 (min 3 (length btc-returns))))
          (format t "RETURNS BTC adalah NIL.~%")))

    (format t "Analisis Selesai. ~A hasil (Volatilitas).~%" (length volatility-table))
    (format t "Analisis Selesai. ~A hasil (Korelasi).~%" (if (and correlation-matrix (first correlation-matrix)) (length (first correlation-matrix)) 0))

    (list :assets assets
          :raw-data parsed-data 
          :asset-prices (mapcar (lambda (x) (list (getf x :asset) (getf x :prices))) asset-data-list) 
          :all-returns all-returns
          :volatility-table volatility-table
          :correlation-matrix correlation-matrix)))

(defun get-analysis-period (raw-data)
  "analysis period"
  (let* ((data-rows (cdr raw-data)) 
         (first-data (car data-rows))
         (last-data (car (last data-rows)))
         (first-date (car first-data))
         (last-date (car last-data)))
    (if (and first-date last-date)
        (format nil "~A - ~A" first-date last-date)
        "Unknown")))

(defun get-asset-volatility-table (results)
  "tabel volatilitas aset LaTeX"
  (let ((table-lines nil))
    (push "\\end{tabular}" table-lines)
    (push "\\end{table}" table-lines)
    (push "\\label{tab:volatility}" table-lines)
    (push "\\caption{Volatilitas Tahunan Aset}" table-lines)
    (push "\\centering" table-lines)
    (push "\\begin{table}[h]" table-lines)
    (push "\\bottomrule" table-lines)
    
    (dolist (item (getf results :volatility-table))
      (push (format nil "~A & ~,2f\\%% \\\\~%" 
                    (getf item :asset) 
                    (* (or (getf item :volatility) 0.0d0) 100.0d0))
            table-lines)) 
    
    (push "\\midrule" table-lines)
    (push "Aset & Volatilitas Tahunan \\\\" table-lines)
    (push "\\toprule" table-lines)
    (push "\\begin{tabular}{lc}" table-lines)
    (format nil "~{~A~^~%~}" (reverse table-lines))))

(defun get-correlation-matrix-latex (results)
  "*tabular content* matriks korelasi LaTeX: toprule, header, data, bottomrule."
  (let* ((assets (getf results :assets))
         (matrix (getf results :correlation-matrix))
         (latex-lines nil))
  
    (when (and assets matrix)
      (push "\\bottomrule" latex-lines) 
      
      (loop for asset-row in assets
            for row in matrix
            do (let ((row-string (format nil "~A & ~{~A~^ & ~} \\\\" 
                                         (string-upcase asset-row)
                                         (mapcar (lambda (val)
                                                   (if (numberp val) 
                                                       (format nil "~,2f" val) 
                                                       "N/A")) 
                                                 row))))
                 (push row-string latex-lines)))
      
      (push "\\midrule" latex-lines) 
      (push (format nil "Aset & ~{~A~^ & ~} \\\\" (mapcar #'string-upcase assets)) latex-lines) 
      (push "\\toprule" latex-lines) 
      
      (format nil "~{~A~^~%~}" (reverse latex-lines)))) 
)