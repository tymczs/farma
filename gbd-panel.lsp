(defun c:gbdpanel (/ ss ops obj val current_angle new_angle current_state new_state ent i)
  (setq ops (strcase (getstring "\nPodaj operacje (T, P, N, K, F, G, A, B, C, D, E - np. 'FG' dla FLIP STATE3 i FLIP STATE2):
                                \n T:tabela,P:Panel,N:BezPeszli,K:obrót,F:FlipTabeli,G:FlipWokółPanela,
                                \n A:TRUEwyoblenie,B:FALSEwyoblenie,C:DługośćPanela,D:TabelaPoDługości,E:TabelaPoWysokości ")))
  (if (vl-string-search "5" ops)
    (progn
      (setq state_choice (getstring "\nWybierz profil (1:nosny, 2:nosny zlicz.1str, 3:nosny zlicz.2str, 4:poprzeczka, 5:poprz.zlicz.1str, 6:poprz.zlicz.2str): "))
      (setq state_names '("1" "nosny" "2" "nosny zlicowany 1 strona" "3" "nosny zlicowany 2 strony" 
                        "4" "poprzeczka" "5" "poprzeczka zlicowana 1 strona" "6" "poprzeczka zlicowana 2 strony"))
      (setq new_state_name (cadr (member state_choice state_names)))
    )
  )
  (setq ss (ssget "_I"))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (if (= (cdr (assoc 0 (entget ent))) "INSERT")
          (progn
            (if (and 
                  (not (vl-catch-all-error-p 
                    (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                  ))
                  (eq (vla-get-ObjectName obj) "AcDbBlockReference")
                  (vlax-method-applicable-p obj 'GetDynamicBlockProperties)
                )
              (foreach prop (vlax-invoke obj 'GetDynamicBlockProperties)
                (if (vl-string-search "T" ops)
                  (if (eq (strcase (vla-get-PropertyName prop)) "WIDOCZNOŚĆ PESZLI")
                    (progn
                      (setq val (vlax-variant-value (vla-get-Value prop)))
                      (vla-put-Value prop (if (equal (strcase val) "T") "brak peszli" "t"))
                    )
                  )
                )
                (if (vl-string-search "P" ops)
                  (if (eq (strcase (vla-get-PropertyName prop)) "WIDOCZNOŚĆ PESZLI")
                    (progn
                      (setq val (vlax-variant-value (vla-get-Value prop)))
                      (vla-put-Value prop (if (equal (strcase val) "P") "brak peszli" "p"))
                    )
                  )
                )
                (if (vl-string-search "N" ops)
                  (if (eq (strcase (vla-get-PropertyName prop)) "WIDOCZNOŚĆ PESZLI")
                    (progn
                      (setq val (vlax-variant-value (vla-get-Value prop)))
                      (vla-put-Value prop (if (equal (strcase val) "N") "brak peszli" "n"))
                    )
                  )
                )                
                (if (vl-string-search "K" ops)
                  (progn
                    (setq propName (strcase (vla-get-PropertyName prop)))
                    (if (or (and (eq propName "ANGTAB") (not (vlax-property-available-p obj "ANGTAB2")))
                            (eq propName "ANGTAB2")
                            (and (eq propName "ANGTAB") (vlax-property-available-p obj "ANGTAB2")))
                      (progn
                        (setq current_angle (vlax-variant-value (vla-get-Value prop)))
                        (setq new_angle (+ current_angle pi))
                        (vla-put-Value prop (vlax-make-variant new_angle))
                      )
                    )
                  )
                )
                (if (vl-string-search "F" ops)
                  (if (eq (strcase (vla-get-PropertyName prop)) "FLIPTAB")
                    (progn
                      (setq current_state (vlax-variant-value (vla-get-Value prop)))
                      (setq new_state (if (= current_state 0) 1 0))
                      (vla-put-Value prop (vlax-make-variant new_state (vlax-variant-type (vla-get-Value prop))))
                      (vla-update obj)
                    )
                  )
                )
                (if (vl-string-search "G" ops)
                  (if (eq (strcase (vla-get-PropertyName prop)) "FLIPPION")
                    (progn
                      (setq current_state (vlax-variant-value (vla-get-Value prop)))
                      (setq new_state (if (= current_state 0) 1 0))
                      (vla-put-Value prop (vlax-make-variant new_state (vlax-variant-type (vla-get-Value prop))))
                      (vla-update obj)
                    )
                  )
                )
                (if (vl-string-search "4" ops)
                  (if (eq (strcase (vla-get-PropertyName prop)) "FLIP")
                    (progn
                      (setq current_state (vlax-variant-value (vla-get-Value prop)))
                      (setq new_state (if (= current_state 0) 1 0))
                      (vla-put-Value prop (vlax-make-variant new_state (vlax-variant-type (vla-get-Value prop))))
                      (vla-update obj)
                    )
                  )
                )
                (if (vl-string-search "1" ops)
                  (if (eq (strcase (vla-get-PropertyName prop)) "ANGDNR")
                    (progn
                      (setq current_angle (vlax-variant-value (vla-get-Value prop)))
                      (setq new_angle (+ current_angle pi))
                      (vla-put-Value prop (vlax-make-variant new_angle))
                    )
                  )
                )
                (if (vl-string-search "2" ops)
                  (if (eq (strcase (vla-get-PropertyName prop)) "ANGD")
                    (progn
                      (setq current_angle (vlax-variant-value (vla-get-Value prop)))
                      (setq new_angle (+ current_angle pi))
                      (vla-put-Value prop (vlax-make-variant new_angle))
                    )
                  )
                )
              )
            )
            ;; OBECNY BUG - PRZEŁĄCZA DLA WSZYSTKICH PANELI O DANYM PNR
            ;; Obsługa atrybutów - dla opcji A i B
            (if (or (vl-string-search "A" ops) (vl-string-search "B" ops))
              (progn
                ;; Znajdź i zmodyfikuj atrybuty używając tradycyjnego podejścia DXF
                (setq e (entnext ent))
                (while e
                  (setq ent-data (entget e))
                  (if (= (cdr (assoc 0 ent-data)) "ATTRIB")
                    (if (= (strcase (cdr (assoc 2 ent-data))) "WYOBLENIE")
                      (progn
                        ;; Znaleziono atrybut WYOBLENIE
                        (if (vl-string-search "A" ops)
                          (entmod (subst (cons 1 "TRUE") (assoc 1 ent-data) ent-data))
                        )
                        (if (vl-string-search "B" ops)
                          (entmod (subst (cons 1 "FALSE") (assoc 1 ent-data) ent-data))
                        )
                      )
                    )
                  )
                  (setq e (entnext e))
                )
              )
            )
            (if (and (vl-string-search "5" ops) new_state_name)
              (set-parameter-value obj "profil" new_state_name)
            )
            
            (if (or (vl-string-search "C" ops) (vl-string-search "D" ops) (vl-string-search "E" ops) (vl-string-search "X" ops))
              (progn
                ;; Pobierz wartość liczbową od użytkownika
                (setq input_value (getreal "\nPodaj wartość dla parametrów Distance: "))
                
                ;; Dla każdego zaznaczonego obiektu
                (setq i 0)
                (repeat (sslength ss)
                  (setq ent (ssname ss i))
                  (if (= (cdr (assoc 0 (entget ent))) "INSERT")
                    (progn
                      ;; Konwersja entname na obiekt VLA
                      (if (and 
                            (not (vl-catch-all-error-p 
                              (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                            ))
                            (eq (vla-get-ObjectName obj) "AcDbBlockReference")
                            (vlax-method-applicable-p obj 'GetDynamicBlockProperties)
                          )
                        (foreach prop (vlax-invoke obj 'GetDynamicBlockProperties)
                          ;; Obsługa parametru Len (opcja C)
                          (if (vl-string-search "C" ops)
                            (if (eq (strcase (vla-get-PropertyName prop)) "LEN")
                              (progn
                                (vla-put-Value prop (vlax-make-variant input_value))
                              )
                            )
                          )
                          
                          ;; Obsługa parametru TabL (opcja D)
                          (if (vl-string-search "D" ops)
                            (if (eq (strcase (vla-get-PropertyName prop)) "TABL")
                              (progn
                                (vla-put-Value prop (vlax-make-variant input_value))
                              )
                            )
                          )
                          
                          ;; Obsługa parametru TabH (opcja E)
                          (if (vl-string-search "E" ops)
                            (if (eq (strcase (vla-get-PropertyName prop)) "TABH")
                              (progn
                                (vla-put-Value prop (vlax-make-variant input_value))
                              )
                            )
                          )
                          
                          ;; Obsługa parametru ScTab (opcja X)
                          (if (vl-string-search "X" ops)
                            (if (eq (strcase (vla-get-PropertyName prop)) "SCTAB")
                              (progn
                                (vla-put-Value prop (vlax-make-variant input_value vlax-vbDouble))
                              )
                            )
                          )
                        )
                        ;; Aktualizuj blok po zmianach
                        (vla-update obj)
                      )
                    )
                  )
                  (setq i (1+ i))
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
      
      ;; Regeneruj rysunek
      (command "_REGEN")
    )
  )
  (princ)
)