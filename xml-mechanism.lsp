;; XML CORE FUNCTIONS

(defun wl (text file) (write-line text file))

(defun write-xml-header (file)
  (wl "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" file)
  (wl "<?mso-application progid=\"Excel.Sheet\"?>" file)
  (wl "<Workbook xmlns=\"urn:schemas-microsoft-com:office:spreadsheet\"" file)
  (wl " xmlns:o=\"urn:schemas-microsoft-com:office:office\"" file)
  (wl " xmlns:x=\"urn:schemas-microsoft-com:office:excel\"" file)
  (wl " xmlns:ss=\"urn:schemas-microsoft-com:office:spreadsheet\">" file)
)

(defun write-xml-styles (file)
  (wl "<Styles>" file)
  (wl "<Style ss:ID=\"Default\" ss:Name=\"Normal\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\"/>" file)
  (wl "</Style>" file)
  (wl "<Style ss:ID=\"ProjectTitle\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\" ss:WrapText=\"1\"/>" file)
  (wl "  <Font ss:Bold=\"1\" ss:Size=\"14\"/>" file)
  (wl "  <Interior ss:Color=\"#E0E0E0\" ss:Pattern=\"Solid\"/>" file)
  (wl "</Style>" file)
  (wl "<Style ss:ID=\"ColorStyle\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\" ss:WrapText=\"1\"/>" file)
  (wl "  <Font ss:Bold=\"1\" ss:Size=\"12\"/>" file)
  (wl "  <Interior ss:Color=\"#F0F0F0\" ss:Pattern=\"Solid\"/>" file)
  (wl "</Style>" file)
  (wl "<Style ss:ID=\"PanelType\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\" ss:WrapText=\"1\"/>" file)
  (wl "  <Font ss:Bold=\"1\" ss:Size=\"12\"/>" file)
  (wl "  <Interior ss:Color=\"#D0D0D0\" ss:Pattern=\"Solid\"/>" file)
  (wl "</Style>" file)
  (wl "<Style ss:ID=\"Header\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\" ss:WrapText=\"1\"/>" file)
  (wl "  <Font ss:Bold=\"1\" ss:Size=\"10\"/>" file)
  (wl "  <Interior ss:Color=\"#C0C0C0\" ss:Pattern=\"Solid\"/>" file)
  (wl "</Style>" file)
  (wl "<Style ss:ID=\"DefaultCellF\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\"/>" file)
  (wl "  <Interior ss:Color=\"#F8F8F8\" ss:Pattern=\"Solid\"/>" file)
  (wl "</Style>" file)
  (wl "<Style ss:ID=\"DefaultCellS\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\"/>" file)
  (wl "  <Interior ss:Color=\"#FFFFFF\" ss:Pattern=\"Solid\"/>" file)
  (wl "</Style>" file)
  (wl "<Style ss:ID=\"Sum\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\"/>" file)
  (wl "  <Font ss:Bold=\"1\" ss:Size=\"12\"/>" file)
  (wl "  <Interior ss:Color=\"#FFE0E0\" ss:Pattern=\"Solid\"/>" file)
  (wl "</Style>" file)
  (wl "<Style ss:ID=\"SumCell\">" file)
  (wl "  <Alignment ss:Vertical=\"Center\" ss:Horizontal=\"Center\"/>" file)
  (wl "  <Font ss:Bold=\"1\" ss:Size=\"12\"/>" file)
  (wl "  <Interior ss:Color=\"#FFE0E0\" ss:Pattern=\"Solid\"/>" file)
  (wl "</Style>" file)
  (wl "</Styles>" file)
)

(defun write-worksheet-start (file name expanded-rows)
  (wl (strcat " <Worksheet ss:Name=\"" name "\">") file)
  (wl (strcat "  <Table ss:ExpandedColumnCount=\"100\" ss:ExpandedRowCount=\"" (itoa expanded-rows) "\">") file)
)

(defun write-column-widths (file widths)
  (foreach width widths
    (wl (strcat "   <Column ss:Width=\"" (itoa width) "\"/>") file)
  )
)

(defun write-row-start (file index height)
  (if index
    (wl (strcat "   <Row ss:Index=\"" (itoa index) "\" ss:Height=\"" (itoa height) "\">") file)
    (wl (strcat "   <Row ss:Height=\"" (itoa height) "\">") file)
  )
)

(defun write-row-end (file)
  (wl "   </Row>" file)
)

(defun write-cell (file style data-type value index merge-across merge-down formula)
  (setq cell-str "    <Cell")
  (if index (setq cell-str (strcat cell-str " ss:Index=\"" (itoa index) "\"")))
  (if style (setq cell-str (strcat cell-str " ss:StyleID=\"" style "\"")))
  (if merge-across (setq cell-str (strcat cell-str " ss:MergeAcross=\"" (itoa merge-across) "\"")))
  (if merge-down (setq cell-str (strcat cell-str " ss:MergeDown=\"" (itoa merge-down) "\"")))
  (if formula (setq cell-str (strcat cell-str " ss:Formula=\"" formula "\"")))
  (setq cell-str (strcat cell-str ">"))
  (wl cell-str file)
  (wl (strcat "     <Data ss:Type=\"" data-type "\">" (encode-polish-chars (vl-string-translate "\n" "&#10;" value)) "</Data>") file)
  (wl "    </Cell>" file)
)

(defun write-empty-cell (file style)
  (wl (strcat "   <Cell ss:StyleID=\"" style "\"><Data ss:Type=\"String\"></Data></Cell>") file)
)

(defun write-table-end (file)
  (wl "  </Table>" file)
)

(defun write-worksheet-end (file)
  (wl " </Worksheet>" file)
)

(defun write-xml-footer (file)
  (wl "</Workbook>" file)
)


;; BUSINESS LOGIC LAYER

(defun get-cell-style (is-sum-row row-style-id)
  (cond
    (is-sum-row "Default")
    ((= (rem row-style-id 2) 0) "DefaultCellF")
    (t "DefaultCellS")
  )
)

(defun get-formula (col-index)
  (cond
    ((= col-index 6) "=RC[-3]*RC[-2]")
    ((= col-index 12) "=(RC[-11]+RC[-10])*2*RC[-8]/1000")
    ((= col-index 13) "=RC[-11]*RC[-9]/1000*2")
    ((= col-index 14) "=RC[-13]*RC[-10]/1000*2")
    (t nil)
  )
)

(defun create-sum-formula (first-row last-row column)
  (strcat "=SUM(R" (itoa first-row) "C" column ":R" (itoa last-row) "C" column ")")
)

(defun write-table-headers (file panel-type model-type)
  (setq headers-panel '("Oznaczenie" "Szerokość [mm]" "Wysokość [mm]" 
                        "Powierzchnia [m2]" "Ilość [szt.]" "Spr." 
                        "Łączna powierzchnia [m2]" "UWAGI" "" "" "" "" "Obwód [m]" "Piony [m]" 
                        "Poziomy1x [m]"))
  (setq headers-sheet '("Oznaczenie" "Szerokość [mm]" "Wysokość [mm]" "Ilość [szt.]"))
  (setq headers-frame '("Oznaczenie" "Szerokość [mm]" "Ilość [szt.]" "Wysokość [mm]" "Ilość [szt.]" "Ilość ramek [szt.]" "UWAGI" "" "" "" ""))
  
  (foreach header headers-panel
    (cond
      ((equal header "UWAGI")
       (write-cell file "Header" "String" header nil 4 nil nil))
      ((equal header "")
       nil)
      (t
       (write-cell file "Header" "String" header nil nil 1 nil))
    )
  )
  
  (write-cell file "Header" "String" (nth 0 headers-sheet) 18 nil 1 nil)
  (foreach header (cdr headers-sheet)
    (cond
      ((equal header "")
       nil)
      (t
       (write-cell file "Header" "String" header nil nil 1 nil))
    )
  )
  
  (write-cell file "Header" "String" (nth 0 headers-frame) 23 nil 1 nil)
  (foreach header (cdr headers-frame)
    (cond
      ((equal header "")
       nil)
      (t
       (write-cell file "Header" "String" header nil nil 1 nil))
    )
  )
)

(defun write-project-row (file project-name color-code row-number)
  (write-row-start file row-number 40)
  (write-cell file "ProjectTitle" "String" project-name nil 3 nil nil)
  (write-cell file "ColorStyle" "String" color-code nil 10 2 nil)
  (write-empty-cell file "Default")
  (write-empty-cell file "Default")
  (write-cell file "ProjectTitle" "String" project-name nil 3 nil nil)
  (write-empty-cell file "Default")
  (write-cell file "ProjectTitle" "String" project-name nil 3 nil nil)
  (write-cell file "ColorStyle" "String" color-code 27 6 2 nil)
  (write-row-end file)
)

(defun write-panel-type-row (file panel-type-desc sheet-type-desc frame-type-desc row-number)
  (write-row-start file row-number 20)
  (write-cell file "PanelType" "String" panel-type-desc nil 3 1 nil)
  (write-cell file "PanelType" "String" sheet-type-desc 18 3 1 nil)
  (write-cell file "PanelType" "String" frame-type-desc 23 3 1 nil)
  (write-row-end file)
)

(defun write-main-headers-row (file panel-type model-type row-number)
  (write-row-start file row-number 30)
  (write-table-headers file panel-type model-type)
  (write-row-end file)
)

(defun write-sub-headers-row (file row-number)
  (write-row-start file row-number 50)
  (write-cell file "Header" "String" "WG RYS" 8 nil nil nil)
  (write-cell file "Header" "String" "PESZLE" nil nil nil nil)
  (write-cell file "Header" "String" "WZMOC" nil nil nil nil)
  (write-cell file "Header" "String" "OTWOR" nil nil nil nil)
  (write-cell file "Header" "String" "WODNY" nil nil nil nil)
  (write-cell file "Header" "String" "WG RYS" 29 nil nil nil)
  (write-cell file "Header" "String" "PESZLE" nil nil nil nil)
  (write-cell file "Header" "String" "WZMOC" nil nil nil nil)
  (write-cell file "Header" "String" "OTWOR" nil nil nil nil)
  (write-cell file "Header" "String" "WODNY" nil nil nil nil)
  (write-row-end file)
)

(defun write-data-row (file row is-sum-row row-style-id first-data-row last-data-row)
  (write-row-start file nil 50)
  (setq col-index 0)
  
  (foreach cell row
    (setq style (get-cell-style is-sum-row row-style-id))
    (setq formula (get-formula col-index))
    
    (cond
      ((and is-sum-row (= col-index 0))
       (write-cell file "Sum" "String" "SUMA" nil 2 nil nil)
       (setq col-index (+ col-index 2)))
      
      ((and is-sum-row (= col-index 3))
       (write-cell file style "String" "" nil nil nil nil))
      
      ((and is-sum-row (member col-index '(4 6 12 13 14 20 23)))
       (setq sum-formula (create-sum-formula first-data-row last-data-row 
                           (if (= col-index 23) "28" (itoa (1+ col-index)))))
       (write-cell file "SumCell" "Number" cell nil nil nil sum-formula))
      
      ((and is-sum-row (= col-index 17))
       (write-cell file "Sum" "String" "SUMA" (+ col-index 1) 2 nil nil)
       (setq col-index (+ col-index 2)))
      
      ((and is-sum-row (= col-index 22))
       (write-cell file "Sum" "String" "SUMA" (+ col-index 1) 4 nil nil))
      
      ((and (not is-sum-row) (= col-index 3))
       (write-cell file style "Number" cell nil nil nil "=(RC[-2]*RC[-1])/1000000"))
      
      ((and formula (not is-sum-row))
       (write-cell file style "Number" cell nil nil nil formula))
      
      ((or (equal cell "0") (and (numberp (read cell)) (= (type (read cell)) 'INT)))
       (write-cell file style "Number" cell nil nil nil nil))
      
      (t
       (write-cell file style "String" cell nil nil nil nil))
    )
    (setq col-index (1+ col-index))
  )
  
  (if (and (not is-sum-row) (> (length row) 4))
    (progn
      (setq width-value (nth 1 row))
      (setq height-value (nth 2 row))
      (setq count-value (nth 4 row))
      
      (write-cell file style "String" (car row) 18 nil nil nil)
      (write-cell file style "Number" "" nil nil nil "=RC[-17]")
      (write-cell file style "Number" "" nil nil nil "=RC[-17]")
      (write-cell file style "Number" "" nil nil nil "=RC[-16]*2")
      
      (setq width-offset (if (vl-string-search "EI30" (strcase (car row))) -2 -44))
      (setq height-offset (if (vl-string-search "EI30" (strcase (car row))) -2 -44))
      
      (write-cell file style "String" (car row) 23 nil nil nil)
      (write-cell file style "Number" "" nil nil nil (strcat "=RC[-22]" (itoa width-offset)))
      (write-cell file style "Number" "" nil nil nil "=RC[-20]*2")
      (write-cell file style "Number" "" nil nil nil (strcat "=RC[-23]" (itoa height-offset)))
      (write-cell file style "Number" "" nil nil nil "=RC[-22]*2")
      (write-cell file style "Number" "" nil nil nil "=RC[-23]")
      
      (if (> (length row) 7)
        (progn
          (write-cell file style "String" (nth 7 row) nil nil nil nil)
          (write-cell file style "String" (nth 8 row) nil nil nil nil)
          (write-cell file style "String" (nth 9 row) nil nil nil nil)
          (write-cell file style "String" (nth 10 row) nil nil nil nil)
          (write-cell file style "String" (nth 11 row) nil nil nil nil)
        )
      )
    )
  )
  
  (write-row-end file)
)

(defun write-total-sum-row (file row-number suma-rows-count)
  (setq sum-columns '(5 7 13 14 15 21 28))
  
  (defun create-total-sum-formula (column-num)
    (strcat "=SUM(" 
      (apply 'strcat 
        (mapcar '(lambda (row) (strcat "R" (itoa (+ row 4)) "C" (itoa column-num) ",")) suma-rows-count)
      ) "0)")
  )
  
  (setq sum-formulas (mapcar 'create-total-sum-formula sum-columns))
  
  (write-row-start file row-number 60)
  (write-cell file "Sum" "String" "TOTALNA SUMA" nil 2 nil nil)
  (write-empty-cell file "Default")
  (write-cell file "SumCell" "Number" "0" nil nil nil (nth 0 sum-formulas))
  (write-empty-cell file "Default")
  (write-cell file "SumCell" "Number" "0" nil nil nil (nth 1 sum-formulas))
  (write-empty-cell file "Default")
  (write-empty-cell file "Default")
  (write-empty-cell file "Default")
  (write-empty-cell file "Default")
  (write-empty-cell file "Default")
  (write-cell file "SumCell" "Number" "0" nil nil nil (nth 2 sum-formulas))
  (write-cell file "SumCell" "Number" "0" nil nil nil (nth 3 sum-formulas))
  (write-cell file "SumCell" "Number" "0" nil nil nil (nth 4 sum-formulas))
  (write-cell file "Sum" "String" "TOTALNA SUMA" 18 2 nil nil)
  (write-cell file "SumCell" "Number" "0" nil nil nil (nth 5 sum-formulas))
  (write-cell file "Sum" "String" "TOTALNA SUMA" 23 4 nil nil)
  (write-cell file "SumCell" "Number" "0" nil nil nil (nth 6 sum-formulas))
  (write-row-end file)
)

(defun create-table-xml-new (file panel-type model-type data row-number partname)
  (setq project-name (strcat (extract-project-name-from-filename) partname))
  (setq color-code "RAL 9010 MAT")
  (setq panel-type-desc (strcat "Panele systemowe GBD-" panel-type " " model-type))
  (setq sheet-type-desc (strcat "Blachy do paneli systemowych GBD-" panel-type " " model-type))
  (setq frame-type-desc (strcat "Ramki do paneli systemowych GBD-" panel-type " " model-type))
  
  (write-project-row file project-name color-code row-number)
  (write-panel-type-row file panel-type-desc sheet-type-desc frame-type-desc (+ 1 row-number))
  (write-main-headers-row file panel-type model-type (+ 3 row-number))
  (write-sub-headers-row file (+ 4 row-number))
  
  (setq data-rows (cdr data))
  (setq first-data-row (+ 5 row-number))
  (setq last-data-row (+ first-data-row (- (length data-rows) 2)))
  (setq row-style-id 0)
  (setq suma-rows-count '())
  (setq current-row (+ 5 row-number))
  
  (foreach row data-rows
    (setq is-sum-row (equal (car row) "SUMA"))
    (write-data-row file row is-sum-row row-style-id first-data-row last-data-row)
    
    (if is-sum-row
      (setq suma-rows-count (cons current-row suma-rows-count))
      (setq row-style-id (1+ row-style-id))
    )
    (setq current-row (1+ current-row))
  )
  
  current-row
)
(defun create-multi-worksheet-xml (all-data partname / template xml-content worksheet-content)
  (setq valid-tables-data '())
  (setq template (load-xml-template))
  (setq worksheet-content "")
  
  (foreach worksheet-data all-data
    (setq tables-data (cdr worksheet-data))
    
    (foreach table-data tables-data
      (if (and table-data (> (length (cdr table-data)) 1)) ; MOZE 0 A NIE 1?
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
        (setq worksheet-xml (create-worksheet-xml (car worksheet-data) (reverse valid-tables-data) partname))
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