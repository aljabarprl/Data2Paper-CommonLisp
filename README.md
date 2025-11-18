# Data2Paper Generator Lisp Version
## Support
* ``Linux/WSL``
* `.csv`

## Config
* `config.json`

## Ouput
* ``.pdf``

## Setup

install SCBL:
```bash
sudo apt update
```
```bash
sudo apt install sbcl
```
install `quicklisp.lisp` and run:
```lisp
(load "quicklisp.lisp")
(quicklisp-quickstart:install)
```
install TeX Live:
```bash
sudo apt install texlive-full biber
```

## Dependencies Lisp (Packages)

* `cl-json`
* `cl-ppcre`
* `cl-csv`
* `lisp-stat`
* `uiop`

## Compiling
```bash
cd to this repo
```
```bash
./run.sh
```

## Output located at
```bash
build/report.pdf
```