;; 

;; ========================================
;; KONFIGURACJA REGUŁ - EDYTUJ TYLKO TUTAJ
;; ========================================

(setq *gbd-reguly* '(
  ("czy-podwalina" "PODWALINA" "CEOWNIK")
  ("jaka-wysokosc" 2000.0)
  ; Dodaj nowe reguły tutaj:
  ; ("nazwa-reguly" "opcja1" "opcja2" "opcja3")  ; dla wyboru
  ; ("nazwa-reguly" 100.0)                       ; dla liczby
))

;; ========================================
;; MECHANIZM - NIE EDYTUJ
;; ========================================

(defun gbd-get-rules (/ obj xdata)
  (setq obj (tblobjname "LAYER" "0"))
  (if obj
    (progn
      (setq xdata (assoc -3 (entget obj '("GBD_RULES"))))
      (if (and xdata (assoc "GBD_RULES" (cdr xdata)))
        (read (cdr (assoc 1000 (cdr (assoc "GBD_RULES" (cdr xdata))))))
        '()
      )
    )
    '()
  )
)

(defun gbd-set-rules (rules / obj)
  (setq obj (tblobjname "LAYER" "0"))
  (if obj
    (progn
      (if (not (tblsearch "APPID" "GBD_RULES"))
        (regapp "GBD_RULES")
      )
      (entmod (append (entget obj) 
                     (list (list -3 (list "GBD_RULES" (cons 1000 (vl-prin1-to-string rules)))))))
    )
  )
  rules
)

(defun REG-get (rule-key / rules def)
  (setq rules (gbd-get-rules))
  (setq def (assoc rule-key *gbd-reguly*))
  (if (assoc rule-key rules)
    (cdr (assoc rule-key rules))
    (cadr def)  ; wartość domyślna
  )
)

;; ========================================
;; KOMENDY UŻYTKOWNIKA
;; ========================================

(defun c:REG-edytuj (/ rules key val def)
  (setq rules (gbd-get-rules))
  
  ; Zbuduj opcje z *gbd-reguly*
  (initget (apply 'strcat (mapcar '(lambda (x) (strcat (car x) " ")) *gbd-reguly*)))
  (setq key (getkword (strcat "\nKtórą regułę edytować? [" 
                             (apply 'strcat (mapcar '(lambda (x) (strcat (car x) "/")) *gbd-reguly*))
                             "]: ")))
  
  (if key
    (progn
      (setq def (assoc key *gbd-reguly*))
      (cond
        ; Jeśli ma więcej niż 2 elementy = wybór
        ((> (length def) 2)
         (initget (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) (cddr def))))
         (setq val (getkword (strcat "\nWybierz [" 
                                   (apply 'strcat (mapcar '(lambda (x) (strcat x "/")) (cddr def)))
                                   "]: ")))
        )
        ; Inaczej = liczba
        (t
         (setq val (getreal "\nPodaj wartość: "))
        )
      )
      
      (if val
        (progn
          (if (assoc key rules)
            (setq rules (subst (cons key val) (assoc key rules) rules))
            (setq rules (cons (cons key val) rules))
          )
          (gbd-set-rules rules)
          (princ (strcat "\nZmieniono " key " na " (vl-prin1-to-string val)))
        )
      )
    )
  )
  (princ)
)

(defun c:REG-pokaz (/ rules)
  (setq rules (gbd-get-rules))
  (princ "\n=== REGUŁY GBD ===")
  (foreach def *gbd-reguly*
    (princ (strcat "\n" (car def) ": " (vl-prin1-to-string (REG-get (car def)))))
  )
  (princ)
)

;; ========================================
;; JAK UŻYWAĆ W INNYCH KODACH:
;; ========================================

; (gbd-get-rule "czy-podwalina")  ; zwróci "PODWALINA" lub "CEOWNIK"
; (gbd-get-rule "jaka-wysokosc")  ; zwróci liczbę np. 2000.0

; PRZYKŁAD:
; (if (= (gbd-get-rule "czy-podwalina") "PODWALINA")
;   (princ "Używamy podwaliny")
;   (princ "Używamy ceownika")
; )

;; ========================================
;; KOMENDY:
;; REG-edytuj    - umozliwia edycje wskazanej reguly
;; REG-pokaz    - pokazuje wszystkie reguly
;; ========================================