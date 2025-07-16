(defun gbd-project (/ found)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (if ss
    (progn
      (setq i 0 found nil)
      (while (and (< i (sslength ss)) (not found))
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (setq blkName (get-block-name ent))
        (if (wcmatch blkName "GBD projekt") 
          (setq found (list 
                        (get-attribute-value ent "PODWALINA")
                        (get-attribute-value ent "CHWYT")
                        (get-attribute-value ent "RAL")
                        (get-attribute-value ent "WYSOKOSC")
                        (get-attribute-value ent "SUFIT")
                      )))
        (setq i (1+ i))
      )
    )
  )
  found
)

(defun calculations ()
  (setq sum-width 0)
  (setq panel-count 0)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (if ss (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (setq blkName (get-block-name ent))
        (setq state (get-parameter-value ent "widoczność peszli"))
        (if (and (or (= blkName "GBD panele 50")(= blkName "GBD panele szyba 50")(= blkName "Drzwi alu GBD-50 1-skrzydłowe L")(= blkName "Drzwi alu GBD-50 1-skrzydłowe P")(= blkName "Drzwi alu GBD-50 2-skrzydłowe L")(= blkName "Drzwi alu GBD-50 2-skrzydłowe P")
                (= blkName "GBD panele 60") (= blkName "GBD panele szyba 60")(= blkName "Drzwi alu GBD-60 1-skrzydłowe L")(= blkName "Drzwi alu GBD-60 1-skrzydłowe P")(= blkName "Drzwi alu GBD-60 2-skrzydłowe L")(= blkName "Drzwi alu GBD-60 2-skrzydłowe P")  
                (= blkName "GBD panele GK")(= blkName "GBD panele okno 50"))
                 (not(or(= state "t")(= state "p")(= state "n")(= state "pn")(= state "t kontynuacja"))))
          (progn
            (setq width-value (get-attribute-value-multi ent '("PSZER" "PNDSZER" "PNSSZER" "PNOSZER")))
            (if (= blkName "GBD panele okno 50") (setq width-value (rtos (* 2 (atof width-value)))))
            (if width-value (progn
                (setq width-num (atof width-value))
                (setq sum-width (+ sum-width width-num))
                (setq panel-count (1+ panel-count))
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (list sum-width panel-count)
)

(defun c:wxml (/ filepath file style-content project-name headers filename target-folder project-path)
  (setq project-path (getvar "DWGPREFIX"))
  (if (null project-path)
    (setq target-folder (strcat (getenv "USERPROFILE") "\\Documents\\"))
    (setq target-folder 
      (vl-string-subst 
        "7) ZESTAWIENIA PRODUKCYJNE\\" 
        "2) CAD\\" 
        project-path
      )
    )
  )
  (setq dwg-name (vl-filename-base (getvar "DWGNAME")))
  (if (null dwg-name)
    (setq dwg-name "nowy-rysunek")
  )
  (setq filename (strcat dwg-name "_elementy.xml"))
  (setq filepath (strcat target-folder filename))
  
  (setq project-name "GBD-project")
  (setq headers '("Asortyment" "Ilość" "Opis"))
  (setq PODWALINA (nth 0 (gbd-project)))
  (setq CHWYT (nth 1 (gbd-project)))
  (setq RAL (nth 2 (gbd-project)))
  (setq WYSOKOSC (nth 3 (gbd-project)))
  (setq SUFIT (nth 4 (gbd-project)))
  (if (null podwalina)
    (setq podwalina "Brak danych")
  )
  (setq contents (List podwalina "Wyoblenie podwójne(całe)" "Wyoblenie pojedyncze poziome" "Wyoblenie pojedyncze pionowe" "Wyoblenie wieszakowe(WW)" "Panele" "Łącznik do paneli" "Słup narożny" "Serca" "Korony" 
                          "Zaślepka do wyobleń" "Zaślepka pod wyoblenia pionowe" "Zaślepka pod słup narożny" "Szyby do ścian" "Drzwi" "Ościeżnica" "Akcesoria do drzwi" 
                          "Zaślepka montażowa do drzwi" "Okno podawcze" "Ceówka aluminowa" "Kątownik aluminiowy" "Płaskownik aluminiowy" "Płaskownik z ceówką aluminiowy" 
                          "Ceownik stalowy" "'T' stalowa" "Kątownik stalowy" "Płaskownik stalowy" "Rozeta" "Podkładka dystansowa" "Kołki" "Wkręty" "Silikon" "Aceton" "Dokumentacja" "Inne"))
  (setq total-width (nth 0 (calculations)))
  (setq total-count (nth 1 (calculations)))
  
  (if (findfile filepath) 
    (progn 
      (while (null (vl-file-delete filepath)) 
        (prompt 
          (strcat "\nPlik " 
                  filepath
                  " jest otwarty. Zamknij Excel i naciśnij Enter aby kontynuować..."
          )
        )(getstring)
      )
    )
  )
  
  (defun border-content (pos w) (strcat "<Border ss:Position=\""pos"\" ss:LineStyle=\"Continuous\" ss:Weight=\""(itoa w)"\"/>"))
  (setq style-content (strcat 
          "<Style ss:ID=\"Default\" ss:Name=\"Normal\">
            <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\"/>
          </Style>
          <Style ss:ID=\"Title\">
            <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\" ss:WrapText=\"1\"/>
            <Font ss:Bold=\"1\" ss:Size=\"22\"/>
            <Interior ss:Color=\"#D3D3D3\" ss:Pattern=\"Solid\"/>
          </Style>      
          <Style ss:ID=\"Headers\">
            <Alignment ss:Horizontal=\"Center\" ss:Vertical=\"Center\" ss:WrapText=\"1\"/>
            <Font ss:Bold=\"1\" ss:Size=\"14\"/>
            <Interior ss:Color=\"#D9D9D9\" ss:Pattern=\"Solid\"/>
            <Borders>
              "(border-content "Bottom" 1)"
              "(border-content "Left" 1)"
              "(border-content "Top" 1)"
              "(border-content "Right" 1)"
            </Borders>
          </Style>
          <Style ss:ID=\"Contents\">
            <Alignment ss:Horizontal=\"Center\" ss:Vertical=\"Center\" ss:WrapText=\"1\"/>
            <Font ss:Bold=\"1\" ss:Size=\"12\"/>
            <Interior ss:Color=\"#E9E9E9\" ss:Pattern=\"Solid\"/>
          </Style>")
  )
  
  (setq file (open filepath "w"))
  (setq wl (lambda (text) (write-line text file)))
  (defun cell (text style ma typo)
      (wl (strcat "<Cell ss:StyleID=\"" style "\" ss:MergeAcross=\"" (itoa ma) "\">"))
      (wl (strcat "<Data ss:Type=\"" typo "\">"))
      (wl (encode-polish-chars (vl-string-translate "\n" "&#10;" text)))
      (wl "</Data>")
      (wl "</Cell>")
  )
  (if file (progn 
      (wl "<?xml version=\"1.0\" encoding=\"UTF-8\"?>")
      (wl "<?mso-application progid=\"Excel.Sheet\"?>")
      (wl "<Workbook xmlns=\"urn:schemas-microsoft-com:office:spreadsheet\"")
      (wl " xmlns:o=\"urn:schemas-microsoft-com:office:office\"")
      (wl " xmlns:x=\"urn:schemas-microsoft-com:office:excel\"")
      (wl " xmlns:ss=\"urn:schemas-microsoft-com:office:spreadsheet\">")
      (wl "<Styles>")
      (wl style-content)
      (wl "</Styles>")
      (wl "<Worksheet ss:Name=\"Arkusz1\">")
      (wl "<Table ss:ExpandedColumnCount=\"100\" ss:ExpandedRowCount=\"100\">")
             
      (setq col-widths '(120 110 60))
      (foreach width col-widths
        (wl (strcat "<Column ss:Width=\"" (itoa width) "\"/>"))
      )
      
      (wl "<Row ss:Height=\"50\">")
        (cell project-name "Title" 2 "String")
      (wl "</Row>")
      (wl "<Row ss:Height=\"50\">")
        (cell (nth 0 headers) "Headers" 0 "String")
        (cell (nth 1 headers) "Headers" 0 "String")
        (cell (nth 2 headers) "Headers" 0 "String")
      (wl "</Row>")
      (foreach content contents 
        (wl "<Row ss:Height=\"50\">")
          (cell content "Contents" 0 "String")
          (cond 
            ((= content podwalina) 
              (setq val (/ total-width 1000.0))
              (setq rounded-up (* (ceil (* val 20)) 0.05))
              (cell (strcat (rtos rounded-up 2 2) "m.b.") "Contents" 0 "String")
            )
            ((= content "Wyoblenie podwójne(całe)") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Wyoblenie pojedyncze") 
              
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Wyoblenie wieszakowe(WW)") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Panele") 
              (cell (itoa total-count) "Contents" 0 "String")
            )
            ((= content "Łącznik do paneli") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Słup narożny") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Serca") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Korony") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Zaślepka do wyobleń") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Zaślepka pod wyoblenia pionowe") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Zaślepka pod słup narożny") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Szyby do ścian") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Drzwi") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Ościeżnica") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Akcesoria do drzwi") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Zaślepka montażowa do drzwi") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Okno podawcze") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Ceówka aluminowa") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Kątownik aluminiowy") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Płaskownik aluminiowy") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Płaskownik z ceówką aluminiowy") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Ceownik stalowy") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "'T' stalowa") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Kątownik stalowy") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Płaskownik stalowy") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Rozeta") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Podkładka dystansowa") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Kołki") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Wkręty") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Silikon") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Aceton") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Dokumentacja") 
              (cell "&#0151;" "Contents" 0 "String")
            )
            ((= content "Inne") 
              (cell "&#0151;" "Contents" 0 "String")
            )
          )
        (wl "</Row>")
      )
      
      (wl "</Table>")
      (wl "</Worksheet>")
      (wl "</Workbook>")
      
      (close file)
      (princ (strcat "\nUtworzono Excel w: " filepath))
    )
    (if (findfile filepath)
      (princ "\nZamknij włączony Excel")
      (princ "\nNie można utworzyć Excel")
    )
  )
  (princ)
)