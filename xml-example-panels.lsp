(load "xml-core.lsp")

(defun get-data (/ blks panel-data suma-ilosc suma-powierzchnia suma-obwod szer wys pow obw)
  (setq blks (get-blocks '("GBD PANEL") T))
  (setq panel-data '() suma-ilosc 0 suma-powierzchnia 0 suma-obwod 0)
  (foreach blk-data blks
    (setq szer-raw (LM:getdynpropvalue (car blk-data) "SZEROKOSC"))
    (setq wys-raw (LM:vl-getattributevalue (car blk-data) "WYSOKOSC"))
    (setq ozn-raw (LM:vl-getattributevalue (car blk-data) "OZNACZENIE"))
    (setq szer (if (numberp szer-raw) (fix szer-raw) 0))
    (setq wys (if (= (type wys-raw) 'STR) (atoi wys-raw) 0))
    (setq ozn (if (= (type ozn-raw) 'STR) ozn-raw ""))
    (setq pow (* szer wys 0.000001))
    (setq obw (* 2 (+ szer wys) 0.001))
    (setq panel-data 
      (cons (list
        ozn
        szer
        wys
        pow
        1
        pow
        obw
        0.0
        0.0
      ) panel-data))
  )
  
  (foreach panel panel-data
    (setq suma-ilosc (+ suma-ilosc (nth 4 panel)))
    (setq suma-powierzchnia (+ suma-powierzchnia (nth 5 panel)))
    (setq suma-obwod (+ suma-obwod (nth 6 panel)))
  )
  
  (append
    (mapcar '(lambda (p)
      (list
        (list (nth 0 p) "Contents" 0 "String")
        (list (rtos (nth 1 p) 2 0) "Contents" 0 "String")
        (list (rtos (nth 2 p) 2 0) "Contents" 0 "String")
        (list (rtos (nth 3 p) 2 4) "Contents" 0 "String")
        (list (itoa (nth 4 p)) "Contents" 0 "String")
        (list (rtos (nth 5 p) 2 4) "Contents" 0 "String")
        (list (rtos (nth 6 p) 2 2) "Contents" 0 "String")
        (list "&#0151;" "Contents" 0 "String")
        (list "&#0151;" "Contents" 0 "String")
      )) panel-data)
    
    (list
      (list
        (list "SUMA" "Contents" 0 "String")
        (list "" "Contents" 0 "String")
        (list "" "Contents" 0 "String")
        (list "" "Contents" 0 "String")
        (list (itoa suma-ilosc) "Contents" 0 "String")
        (list (rtos suma-powierzchnia 2 4) "Contents" 0 "String")
        (list (rtos suma-obwod 2 2) "Contents" 0 "String")
        (list "&#0151;" "Contents" 0 "String")
        (list "&#0151;" "Contents" 0 "String")
      ))
  )
)

(defun c:gxml (/ filepath data headers)
  (setq filepath (strcat (get-target-folder) 
                         (vl-string-subst "_panele.xml" "_elementy.xml" (get-filename))))
  (setq headers '("Oznaczenie" "Szerokość\n[mm]" "Wysokość\n[mm]" "Powierzchnia\n[m2]" 
                  "Ilość\n[szt.]" "Łączna powierzchnia\n[m2]" "Obwód\n[m]" "Piony\n[m]" "Poziomy\n1x [m]"))
  (setq data (get-data))
  (princ (strcat "\nArgumenty dla create-xml-file:"))
  (princ (strcat "\n1. filepath: " filepath))
  (princ (strcat "\n2. title: GALENA..."))
  (princ (strcat "\n3. headers count: " (itoa (length headers))))
  (princ (strcat "\n4. data-rows count: " (itoa (length data))))
  (princ (strcat "\n5. col-widths count: " (itoa (length '(90 70 70 80 50 80 50 50 50)))))
  (if data
    ; POPRAWKA: zmieniono z 10 kolumn na 9 (zgodnie z liczbą nagłówków)
    (create-xml-file filepath "GALENA Wrocław – DODATKOWE\n\nPanele systemowe GBD-panel 50\n\nRAL 9010 MAT" 
                     headers data '(90 70 70 80 50 80 50 50 50))
    (princ "\nBrak danych do eksportu")
  )
)