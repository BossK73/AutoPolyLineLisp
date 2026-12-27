;;; -*- coding: ascii -*-
;;; BatchPolyLine v1.0.1
;;;    Copyright 2025-2026 Li Jingkang. All rights reserved.
;;; 
;;;    Licensed under the Apache License, Version 2.0 (the "License");
;;;    you may not use this file except in compliance with the License.
;;;    You may obtain a copy of the License at
;;; 
;;;        http://www.apache.org/licenses/LICENSE-2.0
;;; 
;;;    Unless required by applicable law or agreed to in writing, software
;;;    distributed under the License is distributed on an "AS IS" BASIS,
;;;    WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;;;    See the License for the specific language governing permissions and
;;;    limitations under the License.

(princ "\n[BatchPolyLine] v1.0.1 loaded.\n")
(princ "Copyright 2025-2026 Li Jingkang. All rights reserved.\n")
(princ "Run \"BATPL\" to draw a closed polyline.\n\n")

(vl-load-com)

(setq *batpl-maxerr* 20)     ; max invalid lines printed
(setq *batpl-maxlen* 60)     ; max raw-line characters printed

(setq *batpl-seps* (strcat "," ";" (chr 9) (chr 13) " " (chr 160)
                            (chr 65292) (chr 65307) (chr 12288) (chr 65279)))

(setq *batpl-sys*  nil
      *batpl-port* nil
      *batpl-undo* nil)

(defun batpl-blanks (n / s)
  (setq s "")
  (repeat (if (< n 1) 0 n) (setq s (strcat s " ")))
  s)

(setq *batpl-gap* (batpl-blanks (strlen *batpl-seps*)))

(defun batpl-normalize (s)
  (vl-string-trim " " (vl-string-translate *batpl-seps* *batpl-gap* s)))

(defun batpl-tokens (s / i n ch cur out)
  (setq n (strlen s) i 0 cur "" out nil)
  (while (< i n)
    (setq ch (substr s (1+ i) 1))
    (if (= ch " ")
      (if (/= cur "") (setq out (cons cur out) cur ""))
      (setq cur (strcat cur ch)))
    (setq i (1+ i)))
  (if (/= cur "") (setq out (cons cur out)))
  (reverse out))

(defun batpl-decimal (tok / i n ch ok dots digits)
  (setq n (strlen tok) i 0 ok T dots 0 digits 0)
  (if (< n 1)
    nil
    (progn
      (while (and ok (< i n))
        (setq ch (substr tok (1+ i) 1))
        (cond
          ((= ch ".") (setq dots (1+ dots)) (if (> dots 1) (setq ok nil)))
          ((member ch '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9"))
           (setq digits (1+ digits)))
          ((and (= i 0) (or (= ch "+") (= ch "-"))) nil)
          (T (setq ok nil)))
        (setq i (1+ i)))
      (if (and ok (> digits 0)) (distof tok 1) nil))))

(defun batpl-parse-line (raw / s toks a b)
  (setq s (batpl-normalize raw))
  (setq toks (batpl-tokens s))
  (cond
    ((= (length toks) 0) (list 'SKIP))
    ((= (length toks) 1) (list 'BAD "expected 2 values, got 1"))
    ((> (length toks) 2)
     (list 'BAD (strcat "expected 2 values, got " (itoa (length toks)))))
    (T
     (setq a (batpl-decimal (car toks))
           b (batpl-decimal (cadr toks)))
     (cond
       ((null a) (list 'BAD (strcat "\"" (car toks) "\" is not a decimal number")))
       ((null b) (list 'BAD (strcat "\"" (cadr toks) "\" is not a decimal number")))
       (T (list 'OK b a))))))

(defun batpl-parse-lines (lines / n r pts ok bad errs)
  (setq n 0 pts nil ok 0 bad 0 errs nil)
  (foreach ln lines
    (setq n (1+ n))
    (setq r (batpl-parse-line ln))
    (cond
      ((= (car r) 'SKIP) nil)
      ((= (car r) 'OK)
       (setq ok (1+ ok)
             pts (cons (list (cadr r) (caddr r)) pts)))
      (T
       (setq bad (1+ bad))
       (if (<= bad *batpl-maxerr*)
         (setq errs (cons (list n ln (cadr r)) errs))))))
  (list (reverse pts) ok bad n (reverse errs)))

(defun batpl-parse-file (f / ln lines)
  (setq lines nil)
  (while (setq ln (read-line f))
    (setq lines (cons ln lines)))
  (batpl-parse-lines (reverse lines)))

(defun batpl-same-pt (a b)
  (and (= (car a) (car b)) (= (cadr a) (cadr b))))

(defun batpl-dedupe (pts / out n)
  (setq out nil n 0)
  (foreach p pts
    (if (or (null out) (not (batpl-same-pt p (car out))))
      (setq out (cons p out))
      (setq n (1+ n))))
  (setq out (reverse out))
  (if (and (> (length out) 1) (batpl-same-pt (car out) (last out)))
    (progn
      (setq out (reverse (cdr (reverse out))))
      (setq n (1+ n))))
  (list out n))

(defun batpl-sys-freeze (names / lst)
  (setq lst nil)
  (foreach nm names
    (setq lst (cons (cons nm (getvar nm)) lst)))
  (setq *batpl-sys* lst)
  (foreach nm names
    (setvar nm 0))
  (princ))

(defun batpl-sys-thaw ()
  (foreach itm *batpl-sys*
    (setvar (car itm) (cdr itm)))
  (setq *batpl-sys* nil)
  (princ))

(defun batpl-restore ()
  (batpl-sys-thaw)
  (if *batpl-port*
    (progn (close *batpl-port*) (setq *batpl-port* nil)))
  (if *batpl-undo*
    (progn (setq *batpl-undo* nil)
           (command "_.undo" "_end")))
  (princ))

(defun batpl-abort (msg)
  (batpl-restore)
  (if (and msg (/= msg ""))
    (princ (strcat "\n[ABORTED] " msg))
    (princ "\n[CANCELLED]"))
  (princ))

(defun batpl-print-errors (errs / itm txt)
  (foreach itm errs
    (setq txt (cadr itm))
    (if (> (strlen txt) *batpl-maxlen*)
      (setq txt (strcat (substr txt 1 *batpl-maxlen*) "...")))
    (princ (strcat "\n[ERROR] Invalid line " (itoa (car itm)) ": \"" txt "\""
                   " (" (caddr itm) ")"))))

; Load ACAD_ISO05W100 on demand.
(defun batpl-linetype ()
  (if (not (tblsearch "LTYPE" "ACAD_ISO05W100"))
    (command "_.-LINETYPE" "_Load" "ACAD_ISO05W100" "acadiso.lin" ""))
  (tblsearch "LTYPE" "ACAD_ISO05W100"))

(defun batpl-draw (pts / newent)
  (if (not (batpl-linetype))
    (progn
      (princ "\n[FAIL] Cannot load linetype ACAD_ISO05W100.")
      nil)
    (progn
      (batpl-sys-freeze '("OSMODE" "ORTHOMODE" "SNAPMODE" "CMDECHO"))
      (command "_.undo" "_begin")
      (setq *batpl-undo* T)
      (if (entmake (append (list '(0 . "LWPOLYLINE")
                                 '(100 . "AcDbEntity")
                                 '(6 . "ACAD_ISO05W100")
                                 '(100 . "AcDbPolyline")
                                 (cons 90 (length pts))
                                 '(70 . 1)
                                 '(210 0.0 0.0 1.0)
                                 '(38 . 0.0))
                           (mapcar '(lambda (q) (cons 10 q)) pts)))
        (progn
          (setq newent (entlast))
          (command "_.zoom" "_o" newent "")
          (if *batpl-undo*
            (progn (command "_.undo" "_end")
                   (setq *batpl-undo* nil)))
          T)
        (progn
          (if *batpl-undo*
            (progn (command "_.undo" "_end")
                   (setq *batpl-undo* nil)))
          nil)))))

(defun batpl-run (file / f res pts ok bad n npts ded ndup result)
  (setq f (open file "r"))
  (if (null f)
    (progn
      (princ (strcat "\n[FAIL] Cannot open file: " file))
      nil)
    (progn
      (setq *batpl-port* f)
      (setq res (batpl-parse-file f))
      (close f)
      (setq *batpl-port* nil
            f nil)
      (setq pts (car res) ok (cadr res) bad (caddr res) n (cadddr res))
      (batpl-print-errors (nth 4 res))
      (if (> bad *batpl-maxerr*)
        (princ (strcat "\n[INFO] " (itoa (- bad *batpl-maxerr*))
                       " more invalid lines not shown.")))
      (setq ded (batpl-dedupe pts)
            pts (car ded)
            ndup (cadr ded))
      (if (> ndup 0)
        (princ (strcat "\n[INFO] Merged " (itoa ndup) " duplicate vertices; valid coordinates: "
                       (itoa ok) " -> " (itoa (length pts)) ".")))
      (setq npts (length pts))
      (setq result
        (cond
          ((< npts 3)
           (princ (strcat "\n[INFO] Only " (itoa npts)
                          " valid points; at least 3 are required for a closed polyline. Not drawn."
                          "\n       Valid lines: " (itoa ok) "; invalid lines: " (itoa bad)
                          "; total lines: " (itoa n) "."))
           (if (and (= ok 0) (> bad 0))
             (princ "\n[INFO] No lines could be parsed. Check the file encoding and delimiters: comma, space, Tab, semicolon."))
           nil)
          ((batpl-draw pts)
           (princ (strcat "\n[OK] Closed polyline drawn: " (itoa npts)
                          " vertices. Valid lines: " (itoa ok) "; invalid lines: " (itoa bad)
                          "; total lines: " (itoa n) "."))
           T)
          (T
           (princ (strcat "\n[FAIL] Polyline creation failed (layer = " (getvar "CLAYER")
                          "); drawing not modified."))
           nil)))
      (batpl-restore)
      result)))

(defun batpl-getfiled (title default ext flags / saved res)
  (setq saved (getvar "FILEDIA"))
  (setq res (getfiled title default ext flags))
  (setvar "FILEDIA" saved)
  res)

(defun c:BATPL (/ *error* file)
  (setq *error* batpl-abort)
  (princ "\n[BatchPolyLine] Coordinate file: one point per line, two decimal values")
  (princ "\n                Column 1 = north (CAD Y); column 2 = east (CAD X)")
  (princ "\n                Delimiters: comma, semicolon, space, or Tab (full-width forms accepted). Blank lines are skipped.\n")
  (setq file (batpl-getfiled "Select coordinate file (north east)" "" "txt" 0))
  (if (null file)
    (princ "\n[CANCELLED] No file selected; command not executed.")
    (batpl-run file))
  (batpl-restore)
  (princ))
(princ)
