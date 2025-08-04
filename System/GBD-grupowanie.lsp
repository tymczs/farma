;; ========================================
;; GBD GRUPY ZAZNACZEŃ - SYSTEM
;; ========================================

;; MECHANIZM - zapisywanie/odczytywanie grup
(defun gbd-get-grupy (/ obj xdata)
  "Odczytuje grupy zaznaczeń z pliku DWG"
  (setq obj (tblobjname "LAYER" "0"))
  (if obj
    (progn
      (setq xdata (assoc -3 (entget obj '("GBD_GRUPY"))))
      (if (and xdata (assoc "GBD_GRUPY" (cdr xdata)))
        (read (cdr (assoc 1000 (cdr (assoc "GBD_GRUPY" (cdr xdata))))))
        '()
      )
    )
    '()
  )
)

(defun gbd-set-grupy (grupy / obj)
  "Zapisuje grupy zaznaczeń do pliku DWG"
  (setq obj (tblobjname "LAYER" "0"))
  (if obj
    (progn
      (if (not (tblsearch "APPID" "GBD_GRUPY"))
        (regapp "GBD_GRUPY")
      )
      (entmod (append (entget obj) 
                     (list (list -3 (list "GBD_GRUPY" (cons 1000 (vl-prin1-to-string grupy)))))))
    )
  )
  grupy
)

(defun gbd-get-grupa (nazwa-grupy / grupy lista-handles ent)
  "Pobiera listę entity names dla danej grupy"
  (setq grupy (gbd-get-grupy))
  (setq lista-handles (cdr (assoc nazwa-grupy grupy)))
  ; Konwertuj handles na entity names
  (if lista-handles
    (mapcar '(lambda (h) 
               (setq ent (handent (if (= (type h) 'STR) h (vl-prin1-to-string h))))
               ent
             ) 
             lista-handles)
    nil
  )
)

;; ========================================
;; FUNKCJE UŻYTKOWNIKA
;; ========================================

(defun c:GZ-utworz (/ grupy nazwa ss i ent lista-handles handle)
  "Tworzy nową grupę zaznaczenia"
  (setq grupy (gbd-get-grupy))
  
  ; Pobierz nazwę grupy
  (setq nazwa (getstring t "\nNazwa nowej grupy: "))
  
  (if (and nazwa (> (strlen nazwa) 0))
    (progn
      ; Sprawdź czy grupa już istnieje
      (if (assoc nazwa grupy)
        (princ "\nGrupa o tej nazwie już istnieje!")
        (progn
          ; Pobierz zaznaczenie
          (princ "\nZaznacz obiekty do grupy:")
          (setq ss (ssget))
          
          (if ss
            (progn
              ; Konwertuj selection set na listę handles
              (setq lista-handles '())
              (setq i 0)
              (while (< i (sslength ss))
                (setq ent (ssname ss i))
                (setq handle (cdr (assoc 5 (entget ent))))
                (setq lista-handles (cons handle lista-handles))
                (setq i (1+ i))
              )
              (setq lista-handles (reverse lista-handles))
              
              ; Dodaj do grup
              (setq grupy (cons (cons nazwa lista-handles) grupy))
              (gbd-set-grupy grupy)
              
              (princ (strcat "\nUtworzono grupę '" nazwa "' z " (itoa (length lista-handles)) " obiektami"))
            )
            (princ "\nAnulowano - nie zaznaczono obiektów")
          )
        )
      )
    )
    (princ "\nAnulowano - nie podano nazwy")
  )
  (princ)
)

(defun c:GZ-usun (/ grupy nazwy-grup nazwa nowe-grupy)
  "Usuwa grupę zaznaczenia z listy wyboru"
  (setq grupy (gbd-get-grupy))
  
  (if grupy
    (progn
      ; Zbuduj listę nazw dla wyboru
      (setq nazwy-grup (mapcar 'car grupy))
      (initget (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) nazwy-grup)))
      
      (setq nazwa (getkword (strcat "\nKtórą grupę usunąć? [" 
                                   (apply 'strcat (mapcar '(lambda (x) (strcat x "/")) nazwy-grup))
                                   "]: ")))
      
      (if nazwa
        (progn
          ; Usuń grupę z listy
          (setq nowe-grupy (vl-remove (assoc nazwa grupy) grupy))
          (gbd-set-grupy nowe-grupy)
          (princ (strcat "\nUsunięto grupę '" nazwa "'"))
        )
        (princ "\nAnulowano")
      )
    )
    (princ "\nBrak zapisanych grup")
  )
  (princ)
)

(defun c:GZ-pokaz (/ grupy)
  "Pokazuje wszystkie grupy zaznaczeń"
  (setq grupy (gbd-get-grupy))
  
  (if grupy
    (progn
      (princ "\n=== GRUPY ZAZNACZEŃ ===")
      (foreach grupa grupy
        (princ (strcat "\n'" (car grupa) "' - " (itoa (length (cdr grupa))) " obiektów"))
      )
    )
    (princ "\nBrak zapisanych grup")
  )
  (princ)
)

(defun c:GZ-wybierz (/ grupy nazwy-grup nazwa lista-ent ss i)
  "Wybiera grupę i ustawia ją jako aktualne zaznaczenie"
  (setq grupy (gbd-get-grupy))
  
  (if grupy
    (progn
      ; Zbuduj listę nazw dla wyboru
      (setq nazwy-grup (mapcar 'car grupy))
      (initget (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) nazwy-grup)))
      
      (setq nazwa (getkword (strcat "\nKtórą grupę wybrać? [" 
                                   (apply 'strcat (mapcar '(lambda (x) (strcat x "/")) nazwy-grup))
                                   "]: ")))
      
      (if nazwa
        (progn
          (setq lista-ent (gbd-get-grupa nazwa))
          
          ; Sprawdź które encje nadal istnieją i usuń nieprawidłowe
          (setq lista-ent (vl-remove-if '(lambda (x) (or (null x) (null (entget x)))) lista-ent))
          
          (if lista-ent
            (progn
              ; Utwórz nowy selection set
              (setq ss (ssadd))
              (setq i 0)
              (foreach ent lista-ent
                (if (and ent (entget ent))
                  (progn
                    (ssadd ent ss)
                    (setq i (1+ i))
                  )
                )
              )
              
              (if (> i 0)
                (progn
                  (princ (strcat "\nWybrano grupę '" nazwa "' (" (itoa i) " obiektów)"))
                  
                  ; Ustaw zmienną globalną ss dla użycia
                  (set 'ss ss)
                  
                  ; Podświetl obiekty wizualnie
                  (sssetfirst nil ss)
                  
                  (princ "\nObiekty są teraz zaznaczone i podświetlone")
                  
                  ; Zwróć selection set
                  ss
                )
                (princ (strcat "\nGrupa '" nazwa "' nie zawiera żadnych prawidłowych obiektów"))
              )
            )
            (princ (strcat "\nGrupa '" nazwa "' nie zawiera już żadnych istniejących obiektów"))
          )
        )
        (princ "\nAnulowano")
      )
    )
    (princ "\nBrak zapisanych grup")
  )
  (princ)
)

(defun GZ-get-ss (nazwa-grupy / lista-handles lista-ent ss)
  "Zwraca selection set dla danej grupy (do użycia w kodzie)"
  (setq grupy (gbd-get-grupy))
  (setq lista-handles (cdr (assoc nazwa-grupy grupy)))
  
  (if lista-handles
    (progn
      (setq lista-ent '())
      (foreach handle lista-handles
        (setq ent (handent handle))
        (if (and ent (entget ent))
          (setq lista-ent (cons ent lista-ent))
        )
      )
      
      (if lista-ent
        (progn
          ; Utwórz selection set
          (setq ss (ssadd))
          (foreach ent lista-ent
            (ssadd ent ss)
          )
          ss
        )
        nil
      )
    )
    nil
  )
)

;; ========================================
;; PRZYKŁADY UŻYCIA W KODZIE:
;; ========================================

; PRZYKŁAD 1: Użycie w kodzie
; (setq moje-ss (GZ-get-ss "nazwa-grupy"))
; (if moje-ss
;   (command "MOVE" moje-ss "" "0,0,0" "100,100,0")
;   (princ "Grupa nie istnieje lub jest pusta")
; )

; PRZYKŁAD 2: Sprawdzenie czy grupa istnieje
; (if (gbd-get-grupa "nazwa-grupy")
;   (princ "Grupa istnieje")
;   (princ "Grupa nie istnieje")
; )

;; ========================================
;; KOMENDY:
;; GZ-utworz    - tworzy nową grupę
;; GZ-usun    - usuwa grupę 
;; GZ-pokaz   - pokazuje wszystkie grupy
;; GZ-wybierz - wybiera grupę jako aktualne zaznaczenie
;; ========================================