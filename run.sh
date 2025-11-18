echo "Memulai analisis data2paper Lisp..."

mkdir -p docs build

sbcl --load data2paper.asd \
     --eval '(asdf:load-system :data2paper)' \
     --eval '(data2paper.main:run-analysis)' \
     --quit

echo "Proses Selesai. Cek laporan akhir di build/report.pdf"