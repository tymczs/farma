(defun strzalki-mechanizm (reactor args)
  (setq blockNames '("GBD panele 50" "GBD panele 60"))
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
        (setq tabL (- (fix (get-parameter-value obj "TabL")) 1230))
        (setq tabH (- (fix (get-parameter-value obj "TabH")) 400))
        (setq posx (fix (+ (get-parameter-value obj "PosTab X") aax)))
        (setq posy (fix (+ (get-parameter-value obj "PosTab Y") aay)))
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

(defun c:niestandardowe () 
  ()
)




(defun c:peszel-reactor ()
  (if *peszel-reactor*
    (progn
      (vlr-remove *peszel-reactor*)
      (setq *peszel-reactor* nil)
    )
  )
  (setq *peszel-blocks* '("peszel dodatkowy" "przyłącze wodne"))
  (setq *peszel-reactor*
     (vlr-command-reactor
       nil
       '((:vlr-commandEnded . peszel-check-command))
    )
  )
  (princ "\nReactor peszel uruchomiony")
)

(defun c:peszel-reactor-off ()
  (if *peszel-reactor*
    (progn
      (vlr-remove *peszel-reactor*)
      (setq *peszel-reactor* nil)
      (princ "\nReactor peszel wylaczony")
    )
  )
)

(defun peszel-check-command (calling-reactor command-info)
  (setq cmd-name (car command-info))
  
  (if (or (= (strcase cmd-name) "INSERT") 
          (= (strcase cmd-name) "-INSERT"))
    (progn
      (vl-cmdf "_.SHELL" "timeout /t 2 /nobreak")
      (setq last-ent (entlast))
      (if last-ent
        (progn
          (setq entdata (entget last-ent))
          
          (if (member (cdr (assoc 2 entdata)) *peszel-blocks*)
            (progn
              (setq peszel-obj (vlax-ename->vla-object last-ent))
              (setq base-pos (vlax-get peszel-obj 'InsertionPoint))
              (setq base-x (car base-pos))
              (setq base-y (cadr base-pos))

              (setq pos-x (get-parameter-value peszel-obj "Pos X"))
              (setq pos-y (get-parameter-value peszel-obj "Pos Y"))
              (setq peszel-point 
                (if (and pos-x pos-y)
                  (list (+ base-x pos-x) (+ base-y pos-y))
                  (cdr (assoc 10 entdata))
                )
              )
              (setq found nil)
                     
              (setq ss (ssget "_X" '((0 . "INSERT"))))
              (setq i 0)
              (while (and (< i (sslength ss)) (not found))
                (setq current-ent (ssname ss i))
                (if (/= current-ent last-ent)
                  (progn
                    (setq blk-ent (vlax-ename->vla-object current-ent))
                    (setq blk-name (get-block-name blk-ent))
                             
                    (if (or (= blk-name "GBD panele 50") (= blk-name "GBD panele 60"))
                      (progn
                        (setq blk-pos (vlax-get blk-ent 'InsertionPoint))
                        (setq blk-x (car blk-pos))
                        (setq blk-y (cadr blk-pos))
                                     
                        (setq aa-x (get-parameter-value blk-ent "AA X"))
                        (setq aa-y (get-parameter-value blk-ent "AA Y"))
                        (setq bb-x (get-parameter-value blk-ent "BB X"))
                        (setq bb-y (get-parameter-value blk-ent "BB Y"))
                                     
                        (setq PNR (get-attribute-value blk-ent "PNR"))
                        (setq PNREI "")
                        (setq P-dod "")
                        (setq space-pos (vl-string-position (ascii " ") PNR))
                         
                        (if (and space-pos (> (strlen PNR) space-pos))
                            (progn
                                (setq PNREI (substr PNR (+ space-pos 2)))
                                (setq PNR (substr PNR 1 space-pos))
                            ))
                        
                        (setq p-pos (vl-string-search "/P" PNR))
                        (if p-pos
                            (progn
                                (setq after-p (substr PNR (+ p-pos 3)))
                                (setq next-space (vl-string-position (ascii " ") after-p))
                                (if next-space
                                    (setq p-num (substr after-p 1 next-space))
                                    (setq p-num after-p)
                                )
                                (setq P-dod (itoa (+ (atoi p-num) 1)))
                                (setq PNR (substr PNR 1 p-pos))
                            )
                            (setq P-dod "1")
                        )
                                       
                        (setq border (list
                           (list (+ blk-x aa-x) (+ blk-y aa-y))
                          (list (+ blk-x bb-x) (+ blk-y aa-y))
                          (list (+ blk-x bb-x) (+ blk-y bb-y))
                          (list (+ blk-x aa-x) (+ blk-y bb-y))
                        ))
                                     
                        (if (point-in-polygon peszel-point border)
                          (progn
                            (set-attribute-value blk-ent "PNR" (strcat PNR "/P" P-dod " " PNREI))
                            (setq found t)
                          )
                        )
                      )
                    )
                  )
                )
                (setq i (1+ i))
              )
                     
              (if (not found)
                (princ "nie udalo sie niestety")
              )
            )
          )
        )
      )
    )
  )
)