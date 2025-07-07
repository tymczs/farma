(defun load-xml-template (/ template-file template-content)
  (setq template-file (base-path "xml-template.txt"))

  (setq file (open template-file "r"))
  (setq template-content "")
  (while (setq line (read-line file))
    (setq template-content (strcat template-content line "\n"))
  )
  (close file)
  template-content
)

(defun create-table-xml (panel-type model-type data row-number partname / table-content row-num
                          project-name color-code panel-type-desc first-data-row last-data-row height-values sheet-type-desc frame-type-desc row-style-id)
  (setq project-name (strcat (extract-project-name-from-filename) partname))
  (setq color-code "RAL 9010 MAT")
  
  (setq panel-type-desc (strcat "Panele systemowe GBD-" panel-type " " model-type ))
  (setq sheet-type-desc (strcat "Blachy do paneli systemowych GBD-" panel-type " " model-type ))
  (setq frame-type-desc (strcat "Ramki do paneli systemowych GBD-" panel-type " " model-type ))
  
  (setq table-content "")
  (setq empty-cell "   <Cell ss:StyleID=\"Default\"><Data ss:Type=\"String\"></Data></Cell>\n")
  
  (defun add-content (s)
    (setq table-content (strcat table-content s))
  )

  (add-content (strcat "   <Row ss:Index=\"" (itoa row-number) "\" ss:Height=\"40\">\n"))
  (add-content "   <Cell ss:StyleID=\"ProjectTitle\" ss:MergeAcross=\"3\">\n")
  (add-content (strcat "   <Data ss:Type=\"String\">" project-name "</Data>\n"))
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"ColorStyle\" ss:MergeAcross=\"10\" ss:MergeDown=\"2\">\n")
  (add-content (strcat "   <Data ss:Type=\"String\">" color-code "</Data>\n"))
  (add-content "   </Cell>\n")
  (add-content empty-cell)
  (add-content empty-cell)
  (add-content "   <Cell ss:StyleID=\"ProjectTitle\" ss:MergeAcross=\"3\">\n")
  (add-content (strcat "   <Data ss:Type=\"String\">" project-name "</Data>\n"))
  (add-content "   </Cell>\n")
  (add-content empty-cell)
  (add-content "   <Cell ss:StyleID=\"ProjectTitle\" ss:MergeAcross=\"3\">\n")
  (add-content (strcat "   <Data ss:Type=\"String\">" project-name "</Data>\n"))
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:Index=\"27\" ss:StyleID=\"ColorStyle\" ss:MergeAcross=\"6\" ss:MergeDown=\"2\">\n")
  (add-content (strcat "   <Data ss:Type=\"String\">" color-code "</Data>\n"))
  (add-content "   </Cell>\n")
  (add-content "   </Row>\n")

  (add-content (strcat "   <Row ss:Index=\"" (itoa (+ 1 row-number)) "\" ss:Height=\"20\">\n"))
  (add-content "   <Cell ss:StyleID=\"PanelType\" ss:MergeAcross=\"3\" ss:MergeDown=\"1\">\n")
  (add-content (strcat "   <Data ss:Type=\"String\">" panel-type-desc "</Data>\n"))
  (add-content "    </Cell>\n")
  (add-content "   <Cell ss:Index=\"18\" ss:StyleID=\"PanelType\" ss:MergeAcross=\"3\" ss:MergeDown=\"1\">\n")
  (add-content (strcat "   <Data ss:Type=\"String\">" sheet-type-desc "</Data>\n"))
  (add-content "    </Cell>\n")
  (add-content "   <Cell ss:Index=\"23\" ss:StyleID=\"PanelType\" ss:MergeAcross=\"3\" ss:MergeDown=\"1\">\n")
  (add-content (strcat "   <Data ss:Type=\"String\">" frame-type-desc "</Data>\n"))
  (add-content "    </Cell>\n")
  (add-content "   </Row>\n")

  (setq headers-panel '("Oznaczenie" "Szerokość [mm]" "Wysokość [mm]" 
                  "Powierzchnia [m2]" "Ilość [szt.]" "Spr." 
                  "Łączna powierzchnia [m2]" "UWAGI" "" "" "" "" "Obwód [m]" "Piony [m]" 
                  "Poziomy1x [m]"
                )
  )
  (setq headers-sheet '("Oznaczenie" "Szerokość [mm]" "Wysokość [mm]" "Ilość [szt.]"))
  (setq headers-frame '("Oznaczenie" "Szerokość [mm]" "Ilość [szt.]" "Wysokość [mm]" "Ilość [szt.]" "Ilość ramek [szt.]" "UWAGI" "" "" "" "" ))
  
  (add-content (strcat "   <Row ss:Index=\"" (itoa (+ 3 row-number)) "\" ss:Height=\"30\">\n"))

  (defun add-header-cell (header-text)
    (cond
      ((equal header-text "UWAGI")
      (strcat "    <Cell ss:StyleID=\"Header\" ss:MergeAcross=\"4\">\n"
              "     <Data ss:Type=\"String\">"
              (encode-polish-chars (vl-string-translate "\n" "&#10;" header-text))
              "</Data>\n"
              "    </Cell>\n"))
      ((equal header-text "")
      "")
      (t
      (strcat "    <Cell ss:StyleID=\"Header\" ss:MergeDown=\"1\">\n"
              "     <Data ss:Type=\"String\">"
              (encode-polish-chars (vl-string-translate "\n" "&#10;" header-text))
              "</Data>\n"
              "    </Cell>\n"))
    )
  )

  (defun add-index-header-cell (index header-text)
    (cond
      ((equal header-text "UWAGI")
      (strcat "    <Cell ss:Index=\"" (itoa index) "\" ss:StyleID=\"Header\" ss:MergeAcross=\"4\">\n" 
              "     <Data ss:Type=\"String\">"
              (encode-polish-chars (vl-string-translate "\n" "&#10;" header-text))
              "</Data>\n"
              "    </Cell>\n"))
      ((equal header-text "")
      "")
      (t
      (strcat "    <Cell ss:Index=\"" (itoa index) "\" ss:StyleID=\"Header\" ss:MergeDown=\"1\">\n"
              "     <Data ss:Type=\"String\">"
              (encode-polish-chars (vl-string-translate "\n" "&#10;" header-text))
              "</Data>\n"
              "    </Cell>\n"))
    )
  )

  (foreach header headers-panel 
    (add-content (strcat (add-header-cell header)))
  )

  (add-content (strcat (add-index-header-cell 18 (nth 0 headers-sheet))))

  (foreach header (cdr headers-sheet)
    (add-content (strcat (add-header-cell header)))
  )

  (add-content (strcat (add-index-header-cell 23 (nth 0 headers-frame))))

  (foreach header (cdr headers-frame)
    (add-content (strcat (add-header-cell header)))
  )

  (add-content (strcat "   </Row>\n"))
  (add-content (strcat "   <Row ss:Index=\"" (itoa (+ 4 row-number)) "\" ss:Height=\"50\">\n"))
  (add-content "   <Cell ss:Index=\"8\" ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">WG RYS</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">PESZLE</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">WZMOC</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">OTWOR</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">WODNY</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:Index=\"29\" ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">WG RYS</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">PESZLE</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">WZMOC</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">OTWOR</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   <Cell ss:StyleID=\"Header\">\n")
  (add-content "     <Data ss:Type=\"String\">WODNY</Data>\n")
  (add-content "   </Cell>\n")
  (add-content "   </Row>\n")
  (setq data-rows (cdr data))
  (setq first-data-row (+ 5 row-number))
  (setq last-data-row (+ first-data-row (- (length data-rows) 2)))
  (setq row-index 5)
  (setq row-style-id 0)
  
  (foreach row data-rows 
    (setq is-sum-row (equal (car row) "SUMA"))
    (add-content (strcat "   <Row ss:Index=\"" (itoa (+ row-index row-number)) "\" ss:Height=\"50\">\n"))
    (setq col-index 0)
    (setq width-value nil)
    (setq height-value nil)
    
    (defun get-cell-style ()
      (if is-sum-row
          "Default"
          (if (= (rem row-style-id 2) 0) "DefaultCellF" "DefaultCellS")
      )
    )
    
    (defun add-cell-default (style data-type value)
      (strcat "    <Cell ss:StyleID=\"" (if (equal style "Default") (get-cell-style) style) "\">\n"
              "     <Data ss:Type=\"" data-type "\">" value "</Data>\n"
              "    </Cell>\n")
    )

    (defun add-cell-formula (style data-type value formula)
      (strcat "    <Cell ss:StyleID=\"" (if (equal style "Default") (get-cell-style) style) "\" ss:Formula=\"" formula "\">\n"
              "     <Data ss:Type=\"" data-type "\">" value "</Data>\n"
              "    </Cell>\n")
    )

    (defun add-sum-formula (first-row last-row column)
      (strcat "=SUM(R" (itoa first-row) "C" column ":R" (itoa last-row) "C" column ")")
    )

    (defun add-merged-cell (style value merge-across)
      (strcat "    <Cell ss:StyleID=\"" (if (equal style "Default") (get-cell-style) style) "\" ss:MergeAcross=\"" merge-across "\">\n"
              "     <Data ss:Type=\"String\">" value "</Data>\n"
              "    </Cell>\n")
    )

    (defun add-indexed-cell (index style data-type value)
      (strcat "    <Cell ss:Index=\"" (itoa index) "\" ss:StyleID=\"" (if (equal style "Default") (get-cell-style) style) "\">\n"
              "     <Data ss:Type=\"" data-type "\">" value "</Data>\n"
              "    </Cell>\n")
    )

    (defun add-indexed-cell-no-style (index data-type value)
      (strcat "    <Cell ss:Index=\"" (itoa index) "\" ss:StyleID=\"" (get-cell-style) "\">\n"
              "     <Data ss:Type=\"" data-type "\">" value "</Data>\n"
              "    </Cell>\n")
    )
    
    (defun add-indexed-cell-with-merge (index style data-type value merge-across)
      (strcat "    <Cell ss:Index=\"" (itoa index) "\" ss:StyleID=\"" (if (equal style "Default") (get-cell-style) style) "\" ss:MergeAcross=\"" merge-across "\">\n"
        "     <Data ss:Type=\"" data-type "\">" value "</Data>\n"
        "    </Cell>\n")
    )
    
    (defun get-formula (col-index)
      (cond
        ((= col-index 6) "=RC[-3]*RC[-2]")
        ((= col-index 12) "=(RC[-11]+RC[-10])*2*RC[-8]/1000")
        ((= col-index 13) "=RC[-11]*RC[-9]/1000*2")
        ((= col-index 14) "=RC[-13]*RC[-10]/1000*2")
      )
    )
    
    (foreach cell row
      (cond
        
        ((and is-sum-row (= col-index 0))
        (add-content (strcat (add-merged-cell "Sum" "SUMA" "2")))
        (setq col-index (+ col-index 2)))
        
        ((and is-sum-row (= col-index 3))
        (add-content (strcat (add-cell-formula "Default" "String" "" ""))))
              
        ((and is-sum-row (member col-index '(4 6 12 13 14 20 23)))
        (add-content (strcat 
          (add-cell-formula "SumCell" "Number" cell 
            (add-sum-formula first-data-row last-data-row 
              (if (= col-index 23) "28" (itoa (1+ col-index))))))))
        
        ((and is-sum-row (= col-index 17))
        (add-content (strcat 
          (add-indexed-cell-with-merge (+ col-index 1) "Sum" "String" "SUMA" "2")))
        (setq col-index (+ col-index 2)))
        
        ((and is-sum-row (= col-index 22))
        (add-content (strcat 
          (add-indexed-cell-with-merge (+ col-index 1) "Sum" "String" "SUMA" "4"))))
        
        ((member col-index '(1 2))
        (set (if (= col-index 1) 'width-value 'height-value) cell)
        (add-content (strcat 
          (add-cell-default "Default" "Number" cell))))
        
        ((and (not is-sum-row) (= col-index 3))
          (add-content (strcat 
            (add-cell-formula "Default" "Number" cell "=(RC[-2]*RC[-1])/1000000")))
        )
        ((member col-index '(6 12 13 14))
          (add-content (strcat 
            (add-cell-formula "Default" "Number" cell (get-formula col-index)))))
        ((or (= cell "0") 
            (and (numberp (read cell)) (= (type (read cell)) 'INT)))
          (add-content (strcat (add-cell-default "Default" "Number" cell)))
        )
        (t
          (add-content (strcat 
            (add-cell-default "Default" "String" (encode-polish-chars (vl-string-translate "\n" "&#10;" cell)))))
        )
      )
      (setq col-index (1+ col-index))
    )
    
    (defun add-detail-entries (id width height count)
      (strcat 
        (add-indexed-cell-no-style 18 "String" id)
        (add-cell-formula "Default" "Number" "" "=RC[-17]")        
        (add-cell-formula "Default" "Number" "" "=RC[-17]")
        (add-cell-formula "Default" "Number" "" "=RC[-16]*2")
      )
    )
    
    (defun add-frame-entries (id width height count frame-count)
      (setq width-offset (if (vl-string-search "EI30" (strcase id)) -2 -44))
      (setq height-offset (if (vl-string-search "EI30" (strcase id)) -2 -44))
      
      (strcat
        (add-indexed-cell-no-style 23 "String" id)
        (add-cell-formula "Default" "Number" "" (strcat "=RC[-22]" (itoa width-offset)))
        (add-cell-formula "Default" "Number" "" "=RC[-20]*2")
        (add-cell-formula "Default" "Number" "" (strcat "=RC[-23]" (itoa height-offset)))
        (add-cell-formula "Default" "Number" "" "=RC[-22]*2")
        (add-cell-formula "Default" "Number" "" "=RC[-23]") 
        (add-cell-default "Default" "String" (nth 7 row))
        (add-cell-default "Default" "String" (nth 8 row))
        (add-cell-default "Default" "String" (nth 9 row))
        (add-cell-default "Default" "String" (nth 10 row))
        (add-cell-default "Default" "String" (nth 11 row))
      )
    )

    (if (and (not is-sum-row) width-value height-value)
      (progn
        (setq sheet-count (* 2 (atoi (nth 4 row))))
        (add-content (strcat (add-detail-entries (car row) width-value height-value sheet-count)))
        (setq frame-count (* 2 (atoi (nth 4 row))))
        (add-content (strcat (add-frame-entries (car row) width-value height-value frame-count (nth 4 row))))
      )
    )
    
    (add-content (strcat "   </Row>\n"))
    (setq row-index (1+ row-index))
    (if (not is-sum-row) (setq row-style-id (1+ row-style-id)))
  )

  table-content
)

(defun create-worksheet-xml (panel-type tables-data partname / worksheet-xml tables-content row-number suma-rows-count)
  (setq column-widths '(100 75 75 90 40 30 90 62 62 62 62 62 60 60 60 12 12 100 75 75 50 12 100 75 50 75 50 50 62 62 62 62 62))
  
  (setq tables-content "")
  (setq row-number 1)
  (setq suma-rows-count '())
  
  (foreach table-data tables-data
    (progn
      (setq panel-subtype (car table-data))
      (setq data (cdr table-data))
      
      (setq real-data-count 0)
      (foreach row (cdr data)
        (if (and (not (equal (car row) "SUMA")) 
                 (> (length row) 4) 
                 (nth 4 row)
                 (> (atoi (nth 4 row)) 0))
          (setq real-data-count (1+ real-data-count))
        )
      )
      
      (if (> real-data-count 0)
        (progn
          (setq table-xml (create-table-xml panel-subtype panel-type data row-number partname))
          (setq tables-content (strcat tables-content table-xml))
          
          (foreach row data
            (if (equal (car row) "SUMA")
              (setq suma-rows-count (cons row-number suma-rows-count))
            )
            (setq row-number (1+ row-number))
          )
          
          (setq row-number (+ row-number 10))
        )
      )
    )
  )
  
  (if (> (strlen tables-content) 0)
    (progn
      (setq tables-content (add-total-sum-row tables-content row-number suma-rows-count))
      (setq worksheet-xml 
        (strcat 
          " <Worksheet ss:Name=\"Panele " panel-type "\">\n"
          "  <Table ss:ExpandedColumnCount=\"100\" ss:ExpandedRowCount=\"" (itoa (+ row-number 10)) "\">\n"
          (apply 'strcat (mapcar '(lambda (width) (strcat "   <Column ss:Width=\"" (itoa width) "\"/>\n")) column-widths))
          tables-content
          "  </Table>\n"
          " </Worksheet>\n"
        )
      )
    )
    (setq worksheet-xml "")
  )

  worksheet-xml
)

(defun add-total-sum-row (tables-content row-number suma-rows-count / total-sum-row)
  (setq sum-columns '(5 7 13 14 15 21 28))
  
  (defun create-sum-formula (column-num)
    (strcat "=SUM(" 
      (apply 'strcat 
        (mapcar '(lambda (row) (strcat "R" (itoa (+ row 3)) "C" (itoa column-num) ",")) suma-rows-count)
      ) "0)")
  )
  
  (setq sum-formulas (mapcar 'create-sum-formula sum-columns))
  
  (setq string-cell (strcat
    "<Cell ss:StyleID=\"Default\">\n"
    "     <Data ss:Type=\"String\"></Data>\n"
    "    </Cell>\n"))

  (setq total-sum-row
    (strcat
      "   <Row ss:Index=\"" (itoa row-number) "\" ss:Height=\"60\">\n"
      "    <Cell ss:StyleID=\"Sum\" ss:MergeAcross=\"2\">\n"
      "     <Data ss:Type=\"String\">TOTALNA SUMA</Data>\n"
      "    </Cell>\n"
      string-cell
      "    <Cell ss:StyleID=\"SumCell\" ss:Formula=\"" (nth 0 sum-formulas) "\">\n"
      "     <Data ss:Type=\"Number\">0</Data>\n"
      "    </Cell>\n"
      string-cell
      "    <Cell ss:StyleID=\"SumCell\" ss:Formula=\"" (nth 1 sum-formulas) "\">\n"
      "     <Data ss:Type=\"Number\">0</Data>\n"
      "    </Cell>\n"
      string-cell
      string-cell
      string-cell
      string-cell
      string-cell
      "    <Cell ss:StyleID=\"SumCell\" ss:Formula=\"" (nth 2 sum-formulas) "\">\n"
      "     <Data ss:Type=\"Number\">0</Data>\n"
      "    </Cell>\n"
      "    <Cell ss:StyleID=\"SumCell\" ss:Formula=\"" (nth 3 sum-formulas) "\">\n"
      "     <Data ss:Type=\"Number\">0</Data>\n"
      "    </Cell>\n"
      "    <Cell ss:StyleID=\"SumCell\" ss:Formula=\"" (nth 4 sum-formulas) "\">\n"
      "     <Data ss:Type=\"Number\">0</Data>\n"
      "    </Cell>\n"
      "    <Cell ss:Index=\"18\" ss:StyleID=\"Sum\" ss:MergeAcross=\"2\">\n"
      "     <Data ss:Type=\"String\">TOTALNA SUMA</Data>\n"
      "    </Cell>\n"
      "    <Cell ss:StyleID=\"SumCell\" ss:Formula=\"" (nth 5 sum-formulas) "\">\n"
      "     <Data ss:Type=\"Number\">0</Data>\n"
      "    </Cell>\n"
      "    <Cell ss:Index=\"23\" ss:StyleID=\"Sum\" ss:MergeAcross=\"4\">\n"
      "     <Data ss:Type=\"String\">TOTALNA SUMA</Data>\n"
      "    </Cell>\n"
      "    <Cell ss:StyleID=\"SumCell\" ss:Formula=\"" (nth 6 sum-formulas) "\">\n"
      "     <Data ss:Type=\"Number\">0</Data>\n"
      "    </Cell>\n"
      "   </Row>\n")
  )  
  (strcat tables-content total-sum-row)
)

(defun create-multi-worksheet-xml (all-data partname / template xml-content worksheet-content)
  (setq template (load-xml-template))
  (setq worksheet-content "")
  
  (foreach worksheet-data all-data
    (setq panel-type (car worksheet-data))
    (setq tables-data (cdr worksheet-data))
    
    (setq valid-tables-data '())
    
    (foreach table-data tables-data
      (if (and table-data (> (length (cdr table-data)) 1))
        (progn
          (setq has-panels nil)
          (foreach row (cddr table-data)
            (if (and row 
                     (not (equal (car row) "SUMA"))
                     (> (length row) 4)
                     (nth 4 row)
                     (> (atoi (nth 4 row)) 0))
              (setq has-panels T)
            )
          )
          
          (if has-panels
            (setq valid-tables-data (cons table-data valid-tables-data))
          )
        )
      )
    )
    
    (if (> (length valid-tables-data) 0)
      (progn
        (setq worksheet-xml (create-worksheet-xml panel-type (reverse valid-tables-data) partname))
        (setq worksheet-content (strcat worksheet-content worksheet-xml))
      )
    )
  )
  
  (setq template-parts (vl-string-search "<Worksheet ss:Name=\"Tabela Paneli\">" template))
  (if template-parts
    (setq modified-template 
          (strcat 
            (substr template 1 template-parts) 
            "%WORKSHEETS_CONTENT%"
            "</Workbook>"
          ))
    (setq modified-template template)
  )
  
  (setq xml-content (vl-string-subst worksheet-content "%WORKSHEETS_CONTENT%" modified-template))
  
  xml-content
)
