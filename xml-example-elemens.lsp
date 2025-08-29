(load "xml-core.lsp")

(defun gbd-project (/ blk result)
  (vlax-for obj (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
    (if (and (= (vla-get-ObjectName obj) "AcDbBlockReference")
             (wcmatch (get-block-name obj) "WZOR projekt")
             (not result))
      (setq result (mapcar '(lambda (tag) (LM:vl-getattributevalue obj tag))
                           '("PODWALINA" "CHWYT" "RAL" "WYSOKOSC" "SUFIT")))))
  result
)
(defun calculations ()
  (setq sum-szer 0 panel-count 0)
  (setq blks (get-blocks **NAMES** T))
  (foreach blk-data blks
    (setq szer (fix (LM:getdynpropvalue (car blk-data) "SZEROKOSC")))
    (setq sum-szer (+ sum-szer szer))
    (setq panel-count (1+ panel-count)))
  (list sum-szer panel-count)
)
(defun podwaliny ()
  (setq sum-wyoblenie-pojedyncze 0
        sum-wyoblenie-podwojne-50 0
        sum-wyoblenie-podwojne-60 0
        sum-slup-50 0
        sum-slup-60 0
        sum-slup-ns 0
  )
  (setq blks (get-blocks '("GBD wyoblenie" "GBD slup narozny") T))
  (foreach blk-data blks
    (setq obj (car blk-data)  ; Extract the VLA-OBJECT from the list
          stan (LM:getdynpropvalue obj "STAN")
          srodek (vlax-get obj 'InsertionPoint))  ; Use obj instead of blk-data
    
    (cond
      ((equal stan "1 częściowe") (setq sum-wyoblenie-pojedyncze (1+ sum-wyoblenie-pojedyncze)))
      
      ((equal stan "50 2 częściowe") (setq sum-wyoblenie-podwojne-50 (1+ sum-wyoblenie-podwojne-50)))
      
      ((equal stan "60 2 częściowe") (setq sum-wyoblenie-podwojne-60 (1+ sum-wyoblenie-podwojne-60)))
      
      ((equal stan "panel 50") (setq sum-slup-50 (1+ sum-slup-50)))
      
      ((equal stan "panel 60") (setq sum-slup-60 (1+ sum-slup-60)))
      
      (T (setq sum-slup-ns (1+ sum-slup-ns)))
    )
  )
  (list sum-wyoblenie-pojedyncze 
        sum-wyoblenie-podwojne-50 
        sum-wyoblenie-podwojne-60 
        sum-slup-50 
        sum-slup-60 
        sum-slup-ns)
)
(defun get-gbd-data (/ project-data calc-panel calc-podwaliny is-podwalina sum-szer-panele sum-panele)
  (setq project-data (gbd-project)
        calc-podwaliny (podwaliny)
        sum-wyoblenie-pojedyncze (nth 0 calc-podwaliny)
        sum-wyoblenie-podwojne-50 (nth 1 calc-podwaliny)
        sum-wyoblenie-podwojne-60 (nth 2 calc-podwaliny)
        sum-slup-50 (nth 3 calc-podwaliny)
        sum-slup-60 (nth 4 calc-podwaliny)
        sum-slup-ns (nth 5 calc-podwaliny)
        calc-panel (calculations)
        sum-szer-panele (nth 0 calc-panel)
        sum-panele (nth 1 calc-panel))
        is-podwalina (if (nth 0 project-data) "Podwalina" "Ceownik")
  (list 
    '(("Asortyment" "Headers" 0 "String") ("Ilość" "Headers" 0 "String") ("Opis" "Headers" 0 "String"))
    (mapcar 
      '(lambda (content / val rounded-up)
         (list
           (list content "Contents" 0 "String")
           (cond 
             ((= content is-podwalina) 
               (setq val (/ sum-szer-panele 1000.0))
               (setq rounded-up (* (ceil (* val 20)) 0.05))
               (list (strcat (rtos rounded-up 2 2) "m.b.") "Contents" 0 "String")
             )
             ((= content "Wyoblenie podwójne(całe)")
               (list )
             )
             ((= content "Panele") 
               (list (itoa sum-panele) "Contents" 0 "String")
             )
             (T (list "&#0151;" "Contents" 0 "String"))
           )
           (list "" "Contents" 0 "String")
         ))
      '("Podwalina" "Wyoblenie podwójne(całe)" "Wyoblenie pojedyncze poziome" "Wyoblenie pojedyncze pionowe" 
        "Wyoblenie wieszakowe(WW)" "Panele" "Łącznik do paneli" "Słup narożny" "Serca" "Korony" 
        "Zaślepka do wyobleń" "Zaślepka pod wyoblenia pionowe" "Zaślepka pod słup narożny" 
        "Szyby do ścian" "Drzwi" "Ościeżnica" "Akcesoria do drzwi" "Zaślepka montażowa do drzwi" 
        "Okno podawcze" "Ceówka aluminowa" "Kątownik aluminiowy" "Płaskownik aluminiowy" 
        "Płaskownik z ceówką aluminiowy" "Ceownik stalowy" "'T' stalowa" "Kątownik stalowy" 
        "Płaskownik stalowy" "Rozeta" "Podkładka dystansowa" "Kołki" "Wkręty" "Silikon" 
        "Aceton" "Dokumentacja" "Inne")
    )
  )
)

(defun c:wxml (/ filepath gbd-data headers data-rows)
  (setq filepath (strcat (get-target-folder) (get-filename)))
  (setq gbd-data (get-gbd-data))
  (setq headers '("Asortyment" "Ilość" "Opis"))
  (setq data-rows (nth 1 gbd-data))
  (if (create-xml-file filepath "GBD-project" headers data-rows '(120 110 60))
    (princ)
    (princ "\nBłąd podczas tworzenia pliku")
  )
)
