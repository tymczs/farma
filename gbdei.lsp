(defun c:gbdei (/ ops ss i ent attr-ent attr-data pnr space-pos new-pnr count attribs)
  (setq ops (strcase (getstring "\nPodaj klase przeciwpożarową (0, 15, 30, 60)")))
  (setq count 0)
  (setq ss (ssget "_I"))
  
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        
        (if (= (cdr (assoc 0 (entget ent))) "INSERT")
          (progn
            (setq attribs (get-attributes ent))
            (foreach att attribs
              (if (or 
                    (= (cdr (assoc 2 att)) "PNR") 
                    (= (cdr (assoc 2 att)) "PNDNR") 
                    (= (cdr (assoc 2 att)) "PPSNR") 
                    (= (cdr (assoc 2 att)) "PNSNR")
                    (= (cdr (assoc 2 att)) "PPONR")
                    (= (cdr (assoc 2 att)) "PNONR")    
                    (= (cdr (assoc 2 att)) "PPHNR")    
                    (= (cdr (assoc 2 att)) "PNHNR")    
                  )
                (progn
                  (setq attr-ent (cdr (assoc -1 att)))
                  (setq pnr (cdr (assoc 1 att)))
                  
                  (princ (strcat "\nZnaleziono atrybut PNR: " pnr))
                  
                  (setq space-pos (vl-string-search " " pnr))
                  
                  (cond
                    (space-pos
                      (if (= ops "0")
                        (setq new-pnr (substr pnr 1 space-pos))
                        (setq new-pnr (strcat (substr pnr 1 (1+ space-pos)) "EI" ops))
                      )
                    )
                    ((and (/= ops "0") (not space-pos))
                      (setq new-pnr (strcat pnr " EI" ops))
                    )
                    (t (setq new-pnr pnr))
                  )
                  (if (/= pnr new-pnr)
                    (progn
                      (princ (strcat "\nZmiana PNR: " pnr " -> " new-pnr))
                      (setq attr-data (entget attr-ent))
                      (setq attr-data (subst (cons 1 new-pnr) (assoc 1 attr-data) attr-data))
                      (entmod attr-data)
                      (entupd attr-ent)
                      (setq count (1+ count))
                    )
                    (princ "\nBrak zmian w atrybucie PNR")
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
      (princ (strcat "\nZmodyfikowano atrybuty w " (itoa count) " blokach."))
    )
  )
  (princ (strcat "\nOperacja zakończona. Zmodyfikowano " (itoa count) " atrybutów."))
  (princ)
)

