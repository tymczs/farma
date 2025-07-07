(defun get-visibility-state (len ent val lenrev stretchrev / pnr warunekP warunekL) 
  (setq pnr (vl-princ-to-string (get-attribute-value ent "PNR"))) 
  (setq elementType (cond 
                    ((wcmatch (strcase val) "*KRATKA*") "kratka")
                    ((wcmatch (strcase val) "*DRZWICZKI REWIZYJNE*") "drzwiczki rewizyjne")
                    (t nil)))

  (if (and (eq (type val) 'STR) elementType)
      (progn
        (setq warunekP (> (- (+ (/ len 2.0) (- lenrev 1230)) stretchrev) 280))
        (setq warunekL (< (+ (+ (/ len 2.0) (- lenrev 1230)) stretchrev) (- len 280)))
        
        (cond 
          ((and warunekP warunekL)
          (cond 
            ((and (>= len 700) (<= len 1230)) (strcat elementType " 2 peszle")) 
            ((and (>= len 200) (<= len 690)) (strcat elementType " 1 peszel L")) 
            ((and (>= len 50) (<= len 190)) (or elementType (strcat elementType " brak peszli")))))
          
          ((or warunekP warunekL)
          (cond 
            ((not warunekP) 
              (if (and (>= len 200) (<= len 1230)) 
                (strcat elementType " 1 peszel L") 
                (if (and (>= len 50) (<= len 190)) (or elementType (strcat elementType " brak peszli")))))
            ((not warunekL) 
              (if (and (>= len 200) (<= len 1230)) 
                (strcat elementType " 1 peszel P") 
                (if (and (>= len 50) (<= len 190)) (or elementType (strcat elementType " brak peszli")))))))
          
          (t 
          (if (and (>= len 50) (<= len 190)) 
            (or elementType (strcat elementType " brak peszli"))))))
  (cond 
    ((and (>= len 700) (<= len 1230) (not (wcmatch pnr "*EI30*"))) "2 peszle") 
    ((and (>= len 700) (<= len 1230) (wcmatch pnr "*EI30*")) "2 peszle ei") 
    ((and (>= len 400) (<= len 690) (not (wcmatch pnr "*EI30*"))) "1 peszel rozciągnięty") 
    ((and (>= len 400) (<= len 690) (wcmatch pnr "*EI30*")) "1 peszel rozciągnięty ei") 
    ((and (>= len 200) (<= len 390)) "1 peszel wyśrodkowany") 
    ((and (>= len 50) (<= len 190)) "brak peszli") 
    (t nil)))) 
 
 
(defun update-visibility (ss) 
  (setq i 0) 
  (repeat (sslength ss) 
    (setq ent (vlax-ename->vla-object (ssname ss i))) 
    (setq dynProps (vlax-invoke ent 'GetDynamicBlockProperties)) 
    (setq lenrev (get-parameter-value ent "LenRev") 
          stretchrev (get-parameter-value ent "StretchRev") 
          len (get-parameter-value ent "Len")) 
    (if dynProps 
      (foreach prop dynProps 
        (if (= (vlax-get prop 'PropertyName) "widoczność peszli") 
          (progn 
            (setq currentState (vlax-get prop 'Value)) 
            (if (not (member currentState '("t" "p" "n" "t kontynuacja" "pn"))) 
                (progn 
                  (setq val (vlax-get prop 'Value)) 
                  (setq visibilityState (get-visibility-state len ent val lenrev stretchrev)) 
                      (if visibilityState 
                        (vlax-put prop 'Value visibilityState)))) 
 
)))) 
    (setq i (1+ i)))) 
 
(defun c:peszle () 
  (setq ss (ssget "X" (list (cons 0 "INSERT")))) 
  (update-visibility ss) 
  (princ "\nZmieniono variants dla odpowiednich bloków.") 
  (princ) 
)

(defun block-callback (calling-reactor command-list)
  (setq cmdname (car command-list))
  (if (or (= cmdname "INSERT") (= cmdname "-INSERT"))
    (progn
      (setq ss (ssget "L"))
      (if ss
        (progn
          (setq ent (ssname ss 0))
          (setq entdata (entget ent))
          (if (and entdata
                   (eq (cdr (assoc 0 entdata)) "INSERT")
                   (wcmatch (cdr (assoc 2 entdata)) "*GBD panel*"))
            (progn
              (setq newdata (subst (cons 8 "GBD panele") (assoc 8 entdata) entdata))
              (entmod newdata)
            )
          )
        )
      )
    )
  )
)

(defun c:gbdreactor ()
  (if (boundp 'blkreactor) (vlr-remove blkreactor))
  (setq blkreactor (vlr-command-reactor nil '((:vlr-commandEnded . block-callback))))
  (princ "\nReactor zaladowany.")
  (princ)
)