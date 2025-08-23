(vl-load-com)

(defun clean-filename (name)
  (vl-string-translate "/\\:*?\"<>|" "_________" name)
)
      ; ;;    WYCIAGNIECIE SRODKA SPOMIEDZY AA BB
(defun getpart (border ss / i ent vla-ent min-point max-point panel-center ssborder blk-data blk-pos)
  (setq ssborder (ssadd))
  (setq i 0)
  
  (while (and ss (< i (sslength ss)))
    (setq ent (ssname ss i))
    (setq vla-ent (vlax-ename->vla-object ent))
    
    (setq blk-data (entget ent))
    (setq blk-pos (cdr (assoc 10 blk-data)))
    
    (setq point-aa-x (get-parameter-value vla-ent "AA X"))
    (setq point-aa-y (get-parameter-value vla-ent "AA Y"))
    (setq point-bb-x (get-parameter-value vla-ent "BB X"))
    (setq point-bb-y (get-parameter-value vla-ent "BB Y"))

    (if (and point-aa-x point-aa-y point-bb-x point-bb-y)
      (setq panel-center (list
                          (+ (car blk-pos) (/ (+ point-aa-x point-bb-x) 2.0))
                          (+ (cadr blk-pos) (/ (+ point-aa-y point-bb-y) 2.0))
                          0.0))
      (setq panel-center nil)
    )
          ; ;;   CZY PUNKT NALEZY DO OBSZARU
    (if (point-in-polygon panel-center border)
      (progn
        (ssadd ent ssborder)
        (setq i (1+ i)))
      (setq i (1+ i))
    )
  )
  ssborder 
)

(defun c:gbdtable ()
  (setq initial-selection (ssget "_I"))
  (setq has-selected-gbdroom nil)
  (setq selected-borders (ssadd))
  ; ZAZNACZONE COS 
  (if initial-selection
    (progn
      (setq i 0)
      (while (< i (sslength initial-selection))
        (setq ent (ssname initial-selection i))
        (setq ent-data (entget ent))
        (if (= (cdr (assoc 8 ent-data)) "GBD-ZAKRES")
          (progn
            (ssadd ent selected-borders)
            (setq has-selected-gbdroom T)))
        (setq i (1+ i)))))
  
  (command "_.UNDO" "_BEGIN")
  (setq ss (ssget "X" (list (cons 0 "INSERT"))))
  (setq mtexts (ssget "X" (list (cons 0 "MTEXT") (cons 8 "GBD-ZAKRES"))))
  
  (if (and has-selected-gbdroom (> (sslength selected-borders) 0))
    (setq borders-layer selected-borders)
    (setq borders-layer (ssget "_X" (list (cons 8 "GBD-ZAKRES"))))
  )
  
  (if (not borders-layer)
    (progn
      (ptable ss "")
    )
    (progn
      (setq borders '())
      (setq grouped-areas '())
      (setq unnamed-areas '())
      
      (setq i 0)
      (while (< i (sslength borders-layer))
        (setq border (getborder borders-layer i))
        (setq borders (cons border borders))
        (setq i (1+ i))
      )
      
      (foreach b borders
        (setq ssborder (getpart b ss))
        (if (and ssborder (> (sslength ssborder) 0))
          (progn
            (setq partname (get-area-name b mtexts))
            
            (if (= partname "")
              (setq unnamed-areas (cons (list b ssborder) unnamed-areas))
              (progn
                (setq existing-group (assoc partname grouped-areas))
                (if existing-group
                  (progn
                    (setq combined-borders (append (cadr existing-group) (list b)))
                    (setq combined-blocks (combine-selection-sets (caddr existing-group) ssborder))
                    (setq grouped-areas (subst (list partname combined-borders combined-blocks) existing-group grouped-areas))
                  )
                  (setq grouped-areas (cons (list partname (list b) ssborder) grouped-areas))
                )
              )
            )
          )
        )
      )
      
      (foreach group grouped-areas
        (setq group-name (car group))
        (setq group-blocks (caddr group))
        (ptable group-blocks (strcat " " group-name))
      )
      
      (setq index 1)
      (setq total-unnamed (length unnamed-areas))
      (foreach unnamed-area unnamed-areas
        (setq area-blocks (cadr unnamed-area))
        (setq default-name (strcat "_fragment_" (itoa index) "_z_" (itoa total-unnamed)))
        (ptable area-blocks default-name)
        (setq index (1+ index))
      )
    )
  )
  (command "_.UNDO" "_END")
  (princ)
)

(defun get-area-name (border mtexts)
  (setq partname "")
  (if mtexts
    (progn
      (setq found-mtext nil)
      (setq j 0)
      (while (and (not found-mtext) (< j (sslength mtexts)))
        (setq mtext-ent (ssname mtexts j))
        (setq mtext-data (entget mtext-ent))
        (setq mtext-pos (cdr (assoc 10 mtext-data)))
        
        (if (point-in-polygon mtext-pos border)
          (progn
            (setq mtext-obj (vlax-ename->vla-object mtext-ent))
            (setq partname (vla-get-TextString mtext-obj))
            (setq found-mtext T)
          )
        )
        (setq j (1+ j))
      )
    )
  )
  partname
)

(defun combine-selection-sets (ss1 ss2)
  (setq combined-ss (ssadd))
  
  ;; Jedna pętla dla obu selection sets
  (foreach ss (list ss1 ss2)
    (if ss
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (ssadd (ssname ss i) combined-ss)
          (setq i (1+ i))))))
  
  combined-ss)

(defun ptable (ss partname / all-data config-cache) 
  (setq all-data '())
  (setq config-cache '()) ; Cache dla konfiguracji

  (foreach model-type model-types 
    (setq model-tables '())
    
    ;; Wybieramy odpowiednie panel-types w zależności od model-type
    (if (equal model-type "sufit")
      (setq current-panel-types sufit-panel-types)
      (setq current-panel-types panel-types))

    (foreach panel-type current-panel-types 
      (if (< 0 (sslength ss))
        (progn
          ;; Cache konfiguracji żeby nie wywoływać configures wielokrotnie
          (setq cache-key (cons model-type panel-type))
          (setq cached-config (assoc cache-key config-cache))
          
          (if cached-config
            (setq panel-config (cdr cached-config))
            (progn
              (setq panel-config (configures model-type panel-type))
              (setq config-cache (cons (cons cache-key panel-config) config-cache))))
          
          (if panel-config
            (progn
              (setq table-data (establish-table panel-config ss model-type panel-type))
              ;; Sprawdzamy czy establish-table zwróciło dane (nie nil)
              (if table-data
                (progn
                  (setq has-real-data nil)
                  (foreach row (cdr table-data) 
                    (if 
                      (and (not (equal (car row) "SUMA")) 
                           (> (length row) 4)
                           (nth 4 row)
                           (> (atoi (nth 4 row)) 0)
                      )
                      (setq has-real-data T)
                    )
                  )
                  (if has-real-data 
                    (setq model-tables (cons 
                                          (cons panel-type table-data) 
                                          model-tables)
                    )
                    (if (not (and (eq model-type "GK")
                                  (member panel-type '("drzwi" "okno" "szyba" "hydrant"))))
                        (princ 
                          (strcat "\nBrak danych paneli dla typu " model-type " " 
                                  panel-type "."
                          )
                        )
                    )
                  )
                )
                (princ 
                  (strcat "\nNie znaleziono danych dla typu " model-type " " 
                          panel-type "."
                  )
                )
              )
            )))))

    (if (> (length model-tables) 0) 
      (setq all-data (cons (cons model-type model-tables) all-data))
    )
  )

  (if (> (length all-data) 0) 
    (progn 
      (setq project-path (getvar "DWGPREFIX"))
      (setq target-folder 
        (vl-string-subst 
          "7) ZESTAWIENIA PRODUKCYJNE" 
          "2) CAD" 
          project-path
        )
      )
      (setq filename (strcat (vl-filename-base (getvar "DWGNAME")) (clean-filename partname) ".xml"))
      (setq filePath (strcat target-folder filename))

      (if (not (wcmatch (strcase filePath) "*.XML")) 
        (setq filePath (strcat filePath ".xml"))
      )
      (if filePath 
        (if (safe-write-multi-worksheet-file filePath all-data partname) 
          (princ 
            (strcat "\nPlik Excel z wieloma arkuszami został utworzony: " filePath)
          )
          (princ "\nWystąpił błąd lub brak danych do zapisania.")
        )
      )
    )
    (princ "\nBrak danych do eksportu.")
  )

  (princ)
)

(defun safe-write-multi-worksheet-file (filepath all-data partname / file xml-content result success) 
  (setq success nil)
  (setq result (vl-catch-all-apply 
                 '(lambda () 
                    (if (findfile filepath) (progn 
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
                    (setq xml-content (create-multi-worksheet-xml all-data partname))
                    (if xml-content (progn 
                        (setq file (open filepath "w"))
                        (if file (progn 
                            (write-line xml-content file)
                            (close file)
                            (setq success T)
                          )
                          (prompt (strcat "\nNie można otworzyć pliku: " filepath))
                        )
                      )
                      (prompt "\nNie udało się utworzyć zawartości XML.")
                    )
                    success
                  )
               )
  )

  (if (vl-catch-all-error-p result) 
    (progn 
      (princ "\nWystąpił błąd: ")
      (princ (vl-catch-all-error-message result))
      nil
    )
    result
  )
)