(defun get-visibility-state (len ent val lenrev stretchrev / pnr warunekP warunekL) 
  (setq pnr (vl-princ-to-string (get-attribute-value ent "PNR"))) 
  (if (and (eq (type val) 'STR) (wcmatch (strcase val) "*KRATKA*")) 
    (progn
      (setq warunekP (> (- (+ (/ len 2.0) (- lenrev 1230)) stretchrev) 280))(print warunekP)(print warunekL)
      (setq warunekL (< (+ (+ (/ len 2.0) (- lenrev 1230)) stretchrev) (- len 280)))
      
      (cond 
        ((and warunekP warunekL)
         (cond 
           ((and (>= len 700) (<= len 1230)) "kratka 2 peszle") 
           ((and (>= len 200) (<= len 690)) "kratka 1 peszel L") 
           ((and (>= len 50) (<= len 190)) "kratka brak peszli")))
        
        ((or warunekP warunekL)
         (cond 
           ((not warunekP) 
            (if (and (>= len 200) (<= len 1230)) 
              "kratka 1 peszel L" 
              (if (and (>= len 50) (<= len 190)) "kratka brak peszli")))
           ((not warunekL) 
            (if (and (>= len 200) (<= len 1230)) 
              "kratka 1 peszel P" 
              (if (and (>= len 50) (<= len 190)) "kratka brak peszli")))))
        
        (t 
         (if (and (>= len 50) (<= len 190)) 
           "kratka brak peszli")))) 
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
  (princ "\nZmieniono widoczność peszli dla odpowiednich bloków.") 
  (princ) 
)