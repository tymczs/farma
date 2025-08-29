(defun wl (text file) (write-line text file))

(defun get-target-folder (/ project-path)
  (setq project-path (getvar "DWGPREFIX"))
  (if (null project-path)
    (strcat (getenv "USERPROFILE") "\\Documents\\")
    (vl-string-subst "7) ZESTAWIENIA PRODUKCYJNE\\" "2) CAD\\" project-path)
  )
)

(defun get-filename ()
  (setq dwg-name (vl-filename-base (getvar "DWGNAME")))
  (if (null dwg-name) (setq dwg-name "nowy-rysunek"))
  (strcat dwg-name "_elementy.xml")
)

(defun ensure-file-writable (filepath)
  (if (findfile filepath) 
    (while (null (vl-file-delete filepath)) 
      (prompt (strcat "\nPlik " filepath " jest otwarty. Zamknij Excel i naciśnij Enter..."))
      (getstring)
    )
  )
)

(defun border-content (pos w) 
  (strcat "<Border ss:Position=\"" pos "\" ss:LineStyle=\"Continuous\" ss:Weight=\"" (itoa w) "\"/>")
)

(defun get-default-styles ()
  (strcat 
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
        " (border-content "Bottom" 1) "
        " (border-content "Left" 1) "
        " (border-content "Top" 1) "
        " (border-content "Right" 1) "
      </Borders>
    </Style>
    <Style ss:ID=\"Contents\">
      <Alignment ss:Horizontal=\"Center\" ss:Vertical=\"Center\" ss:WrapText=\"1\"/>
      <Font ss:Bold=\"1\" ss:Size=\"12\"/>
      <Interior ss:Color=\"#E9E9E9\" ss:Pattern=\"Solid\"/>
      <Borders>
        " (border-content "Bottom" 1) "
        " (border-content "Left" 1) "
        " (border-content "Top" 1) "
        " (border-content "Right" 1) "
      </Borders>
    </Style>"
  )
)

(defun write-xml-header (file)
  (wl "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" file)
  (wl "<?mso-application progid=\"Excel.Sheet\"?>" file)
  (wl "<Workbook xmlns=\"urn:schemas-microsoft-com:office:spreadsheet\" xmlns:o=\"urn:schemas-microsoft-com:office:office\" xmlns:x=\"urn:schemas-microsoft-com:office:excel\" xmlns:ss=\"urn:schemas-microsoft-com:office:spreadsheet\">" file)
)

(defun write-xml-styles (file styles)
  (wl "<Styles>" file)
  (wl styles file)
  (wl "</Styles>" file)
)

(defun write-xml-table-start (file col-widths)
  (wl "<Worksheet ss:Name=\"Arkusz1\">" file)
  (wl "<Table ss:ExpandedColumnCount=\"100\" ss:ExpandedRowCount=\"100\">" file)
  (foreach width col-widths
    (wl (strcat "<Column ss:Width=\"" (itoa width) "\"/>") file)
  )
)

(defun write-xml-cell (file text style merge-across data-type)
  (wl (strcat "<Cell ss:StyleID=\"" style "\" ss:MergeAcross=\"" (itoa merge-across) "\">") file)
  (wl (strcat "<Data ss:Type=\"" data-type "\">") file)
  (wl (encode-polish-chars (vl-string-translate "\n" "&#10;" text)) file)
  (wl "</Data>" file)
  (wl "</Cell>" file)
)

(defun write-xml-row (file height cells)
  (wl (strcat "<Row ss:Height=\"" (itoa height) "\">") file)
  (foreach cell cells
    (write-xml-cell file (nth 0 cell) (nth 1 cell) (nth 2 cell) (nth 3 cell))
  )
  (wl "</Row>" file)
)

(defun write-xml-footer (file)
  (wl "</Table>" file)
  (wl "</Worksheet>" file)
  (wl "</Workbook>" file)
)

(defun create-xml-file (filepath title headers data-rows col-widths / file)
  (ensure-file-writable filepath)
  (setq file (open filepath "w"))
  (if file
    (progn
      (write-xml-header file)
      (write-xml-styles file (get-default-styles))
      (write-xml-table-start file col-widths)
      
      (write-xml-row file 50 (list (list title "Title" (1- (length headers)) "String")))
      (write-xml-row file 50 
        (mapcar '(lambda (h) (list h "Headers" 0 "String")) headers)
      )
      
      (foreach row data-rows
        (write-xml-row file 50 row)
      )
      
      (write-xml-footer file)
      (close file)
      (princ (strcat "\nUtworzono Excel w: " filepath))
      T
    )
    (progn
      (princ "\nNie można utworzyć pliku")
      nil
    )
  )
)