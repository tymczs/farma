(defun strzalki-mechanizm (reactor args)
  (setq blockNames '("GBD panel 50" "GBD panel 60"))
  (setq doc (vla-get-ActiveDocument (vlax-get-Acad-Object)))
  (setq ms (vla-get-ModelSpace doc))
  
  (defun within-tolerance (point options tolerance)
    (vl-some 
      '(lambda (opt)
         (and 
           (<= (abs (- (car point) (car opt))) tolerance)
           (<= (abs (- (cadr point) (cadr opt))) tolerance)
         )
       )
      options
    )
  )

  (vlax-for obj ms
    (if (and (= (vla-get-ObjectName obj) "AcDbBlockReference")
             (member (vla-get-EffectiveName obj) blockNames))
      (progn
        (setq ent (vlax-vla-object->ename obj))
        (setq aax (fix (get-parameter-value obj "AA X")))
        (setq aay (fix (get-parameter-value obj "AA Y")))
        (setq tabL (- (fix (get-parameter-value obj "TABELA_POZYCJA_POZIOM")) 1230))
        (setq tabH (- (fix (get-parameter-value obj "TABELA_POZYCJA_PION")) 400))
        (setq posx (fix (+ (get-parameter-value obj "TABELA_POZYCJA X") aax)))
        (setq posy (fix (+ (get-parameter-value obj "TABELA_POZYCJA Y") aay)))
        (setq pszer (fix (atof (get-attribute-value obj "PSZER"))))
        (setq wartoscx (fix (+ (/ pszer 2.0) aax tabL)))
        (setq wartoscy (+ 80 aay tabH))
        (setq wartoscyy (- (- 30) aay tabH))
        (setq opcje (list
                      (list wartoscx wartoscy)
                      (list (- wartoscx) wartoscyy)
                      (list wartoscx wartoscyy)
                      (list (- wartoscx) wartoscy)))
        
        (if (within-tolerance (list posx posy) opcje 10)
          (princ "\nzgadza sie")
          (progn połóż '(posx posy) )
        )
      )
    )
  )
  (princ)
)

(defun c:strzalki ()
  (vlr-editor-reactor nil '((:vlr-commandEnded . strzalki-mechanizm)))
  (princ "\n[Reaktor] Nasłuchiwanie zakończonych komend rozpoczęte.")
)

(defun połóż (chwyt wskaz / acadDoc ms miejsce sa mleader)
  (setq acadDoc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq ms (vla-get-ModelSpace acadDoc))
  (setq miejsce (list (car chwyt) (cadr chwyt) 0.0 (+ (car wskaz) 0.0) (cadr wskaz) 0.0))
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 5)))
  (vlax-safearray-fill sa miejsce)
  (setq mleader (vla-AddMLeader ms sa 0))
)

(defun c:połóż-test () (połóż '(100.0 200.0)))