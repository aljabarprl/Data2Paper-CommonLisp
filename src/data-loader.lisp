(in-package :cl-user)

(defpackage #:data2paper.data-loader
  (:use #:cl)
  (:export #:load-csv-data #:load-json-config))

(in-package #:data2paper.data-loader)

(defun load-csv-data (filepath)
  "read data files..., converting number to float."
  (format t "~&source data from ~A...~%" filepath)
  (handler-case
      (with-open-file (stream filepath :direction :input :if-does-not-exist :error)
        (let* ((all-rows (cl-csv:read-csv stream :separator #\,))
               (data-rows (cdr all-rows))
               (data nil))
          
          (dolist (row data-rows)
            (let ((date-str (first row))
                  (price-values (cdr row)))
              (let ((elements (cons date-str
                                    (mapcar (lambda (x) (ignore-errors (parse-number:parse-number x))) 
                                            price-values))))
                (push elements data))))
          
          (setf data (reverse data))
          
          (format t "DEBUGGING RAW DATA STATUS ~%")
          (format t "STATUS: DATA FOUND. Jumlah Baris: ~D~%" (length data))
          (format t "DATA SAMPLE (3 baris pertama):~%")
          (dolist (row (subseq data 0 (min 3 (length data))))
            (format t "  ~A~%" row))
          (format t "DEBUGGING FINISH ~%")
          
          data))
    (error (e)
      (format *error-output* "ERROR: Gagal membaca CSV: ~A~%" e)
      (list))))

(defun load-json-config (filepath)
  "read config.json file then return plist"
  (format t "~&config from ~A...~%" filepath)
  (handler-case
      (let ((json-string (uiop:read-file-string filepath :external-format :utf-8)))
        (jonathan:parse json-string :as :plist))
    (error (e)
      (format *error-output* "ERROR: Gagal membaca JSON: ~A~%" e)
      (list :report-title "Default Title" 
            :report-author "Default Author" 
            :target-assets '("BTC" "Default")))))