
;ZAPISANIE BLOKÓW
(defun c:updateblock (/ blockPath blocklist blkname cmdecho filedia response)
 (if (ssget "_I") (progn (print "odznacz wszystko")(princ))(progn
     (initget "Tak Nie")
     (setq response (getkword "\nCzy napewno chcesz nadpisać bloki na serwerze? [Tak/Nie]: "))
     (if (= response "Tak")
       (progn
         (setq blockPath (base-path-blocks))
         (setq cmdecho (getvar "cmdecho"))
         (setq filedia (getvar "filedia"))
         (setvar "cmdecho" 0)
         (setvar "filedia" 0)
         (setq blocklist (vl-directory-files blockPath "*.dwg" 0))
         (foreach filename blocklist
           (setq blkname (substr filename 1 (- (strlen filename) 4)))
           (if (tblsearch "BLOCK" blkname)
             (command "_.-wblock" 
                     (strcat blockPath "\\" filename) 
                     "_y"
                     "=" 
                     blkname
             )
           )
         )
         (setvar "cmdecho" cmdecho)
         (setvar "filedia" filedia)
       )
     ))
 )
)

(defun c:changeblock (/ *acad* *doc* ss i ent obj blkDef count processNestedBlocks)
  (vl-load-com)
  (setq *acad* (vlax-get-acad-object))
  (setq *doc* (vla-get-activedocument *acad*))
  (setq count 0)
  
  (defun getBlockName (blkObj)
    (if (vlax-property-available-p blkObj 'EffectiveName)
      (vla-get-EffectiveName blkObj)
      (vla-get-Name blkObj)
    )
  )
  
  (defun processNestedBlocks (blkObj / subObj subBlkName props currentValue newValue lastChar)
    (vlax-for subObj (vla-item (vla-get-blocks *doc*) (vla-get-Name blkObj))
      (if (= (vla-get-objectname subObj) "AcDbBlockReference")
        (progn
          (setq subBlkName (getBlockName subObj))
          
          (if (wcmatch subBlkName "*Chwyt*")
            (progn
              (princ (strcat "\nZnaleziono blok Chwyt: " subBlkName))
              
              (if (and (vlax-property-available-p subObj 'IsDynamicBlock)
                       (vlax-get-property subObj 'IsDynamicBlock))
                (progn
                  (setq props (vlax-invoke subObj 'GetDynamicBlockProperties))
                  (foreach prop props
                    (if (and (vlax-property-available-p prop 'PropertyName)
                             (eq (strcase (vla-get-propertyname prop)) "STAN_CHWYT"))
                      (progn
                        (if (vlax-property-available-p prop 'Value)
                          (progn
                            (setq currentValue (vlax-get prop 'Value))
                            
                            (setq lastChar (substr currentValue (strlen currentValue) 1))
                            
                            (if (= lastChar "P")
                              (setq newValue "Pochwyt P")
                              (if (= lastChar "W")
                                (setq newValue "Pochwyt W")
                                (setq newValue currentValue)
                              )
                            )
                            
                            (vla-put-value prop newValue)
                            (princ (strcat "\nNowa wartość: " newValue))
                            (setq count (1+ count))
                          )
                        )
                      )
                    )
                  )
                )
                (princ "\nBlok nie jest dynamiczny lub nie ma właściwości")
              )
            )
          )
          (processNestedBlocks subObj)
        )
      )
    )
  )
  
  (if (setq ss (ssget "_I" '((0 . "INSERT"))))
    (progn
      (repeat (setq i (sslength ss))
        (setq ent (ssname ss (setq i (1- i))))
        (setq obj (vlax-ename->vla-object ent))
        
        (princ (strcat "\n\nPrzetwarzanie głównego bloku: " (getBlockName obj)))
        (processNestedBlocks obj)
      )
      (princ (strcat "\n\nPodsumowanie: Zmodyfikowano " (itoa count) " właściwości 'stan_chwyt' w blokach Chwyt."))
    )
    (princ "\nNie zaznaczono żadnych bloków.")
  )
  (command "_REGEN")
  (princ)
)

