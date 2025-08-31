(defun process-pnr (pnr ops / space-pos space-pos2 after-second-slash)
  (setq space-pos (vl-string-search "/" pnr))
  (cond
    (space-pos
      (setq after-second-slash (substr pnr (+ space-pos 2)))
      (if (and (>= (strlen after-second-slash) 2)
               (= (substr after-second-slash 1 2) "EI"))
        (if (= ops "0")
          (substr pnr 1 space-pos)
          (strcat (substr pnr 1 (1+ space-pos)) "   EI" ops)  ;; <--- tu zmiana
        )
        (progn
          (setq space-pos2 (vl-string-search "/" after-second-slash))
          (if space-pos2
            (if (= ops "0")
              (substr pnr 1 (+ space-pos 1 space-pos2))
              (strcat (substr pnr 1 (+ space-pos 1 space-pos2 1)) "   EI" ops) ;; <--- tu zmiana
            )
            (if (= ops "0")
              pnr
              (strcat pnr "   EI" ops)  ;; <--- tu zmiana
            )
          )
        )
      )
    )
    ((and (/= ops "0") (not space-pos))
      (strcat pnr "   EI" ops) ;; <--- tu zmiana
    )
    (t pnr)
  )
)


(defun process-ns (pnr ops / space-pos space-pos2 after-first-slash)
  (setq space-pos (vl-string-search "/" pnr))
  (cond
    (space-pos
      (setq after-first-slash (substr pnr 1 spacepos))
      (if (and (>= (strlen after-first-slash) 1)
              (member (substr after-first-slash 1 1) '("N" "W" "O" "P" "K" "B" "R")))
                (if (= ops "0")
          (substr pnr 1 space-pos))(progn (print "ss")))))
)

(defun c:gbdei (/ ops ss i ent attr-ent attr-data pnr new-pnr count attribs ss-all)
  (setq ops (strcase (getstring "\nPodaj klase przeciwpożarową (0, 15, 30, 60)")))
  (setq count 0)
  (setq ss (ssget "_I"))
  
  ;; Jeśli żadne bloki nie są zaznaczone, znajdź wszystkie "GBD panele 60"
  (if (not ss)
    (progn
      (princ "\nŻadne bloki nie zaznaczone. Szukam bloków 'GBD panele 60'...")
      (setq ss-all (ssget "_X" '((0 . "INSERT"))))
      (if ss-all
        (progn
          (setq ss (ssadd))
          (setq i 0)
          (repeat (sslength ss-all)
            (setq ent (ssname ss-all i))
            (if (and (= (cdr (assoc 0 (entget ent))) "INSERT")
                     (= (cdr (assoc 2 (entget ent))) "GBD panel 60"))
              (ssadd ent ss)
            )
            (setq i (1+ i))
          )
          (if (> (sslength ss) 0)
            (princ (strcat "\nZnaleziono " (itoa (sslength ss)) " bloków 'GBD panel 60'"))
            (progn
              (princ "\nNie znaleziono bloków 'GBD panel 60'")
              (setq ss nil)
            )
          )
        )
      )
    )
  )
  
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
                  
                  (setq new-pnr (process-pnr pnr ops))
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
      (princ (strcat "\nZmodyfikowano " (itoa count) " atrybutów"))
    )
    (princ "\nBrak bloków do przetworzenia")
  )
  (princ)
)