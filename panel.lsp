(defun c:peszel-reactor ()
  (c:init-NS-cache)
  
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

(defun snap-to-grid (point aa-point bb-point panel-width / width-val height-val grid-positions closest-pos min-distance i)
  (setq width-val (abs (- (car bb-point) (car aa-point))))
  (setq height-val (abs (- (cadr bb-point) (cadr aa-point))))
  
  (if (> width-val height-val)
    (progn
      (setq grid-positions '())
      (setq i 8)
      (while (<= (* i 10) (- width-val 80))
        (setq grid-positions (cons (+ (car aa-point) (* i 10)) grid-positions))
        (setq i (1+ i))
      )
      (setq grid-positions (reverse grid-positions))
      
      (setq closest-pos (car grid-positions))
      (setq min-distance (abs (- (car point) (car grid-positions))))
      
      (foreach pos grid-positions
        (setq current-distance (abs (- (car point) pos)))
        (if (< current-distance min-distance)
          (progn
            (setq min-distance current-distance)
            (setq closest-pos pos)
          )
        )
      )
      
      (list closest-pos (+ (cadr aa-point) (/ panel-width 2.0)))
    )
    (list (+ (car aa-point) (/ panel-width 2.0)) (+ (cadr aa-point) (/ height-val 2.0)))
  )
)

(defun get-base-pnr (pnr-text / slash-pos)
  (setq slash-pos (vl-string-search "/" pnr-text))
  (if slash-pos
    (substr pnr-text 1 slash-pos)
    pnr-text
  )
)

(defun get-highest-p-number (base-pnr / ss i current-ent blk-ent current-pnr current-base slash-pos p-part highest-num current-num space-pos)
  (setq highest-num 0)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq current-ent (ssname ss i))
        (setq blk-ent (vlax-ename->vla-object current-ent))
        
        (if (or (= (get-block-name blk-ent) "GBD panele 50") (= (get-block-name blk-ent) "GBD panele 60"))
          (progn
            (setq current-pnr (get-attribute-value blk-ent "PNR"))
            (setq current-base (get-base-pnr current-pnr))
            
            (if (= current-base base-pnr)
              (progn
                (setq slash-pos (vl-string-search "/" current-pnr))
                (if slash-pos
                  (progn
                    (setq p-part (substr current-pnr (+ slash-pos 2)))
                    (setq space-pos (vl-string-position (ascii " ") p-part))
                    (if space-pos
                      (setq p-part (substr p-part 1 space-pos))
                    )
                    (if (= (substr p-part 1 1) "P")
                      (progn
                        (setq current-num (atoi (substr p-part 2)))
                        (if (> current-num highest-num)
                          (setq highest-num current-num)
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  
  (1+ highest-num)
)

(defun split-pnr-with-space (pnr / space-pos)
  (setq space-pos (vl-string-position (ascii " ") pnr))
  (if (and space-pos (> (strlen pnr) space-pos))
    (list (substr pnr 1 space-pos) (substr pnr (+ space-pos 2)))
    (list pnr "")
  )
)

(defun is-panel-block (blk-name)
  (or (= blk-name "GBD panele 50") (= blk-name "GBD panele 60"))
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
              (setq pos-x (get-parameter-value peszel-obj "Pos X"))
              (setq pos-y (get-parameter-value peszel-obj "Pos Y"))
              (setq peszel-point 
                (if (and pos-x pos-y)
                  (list (+ (car base-pos) pos-x) (+ (cadr base-pos) pos-y))
                  (cdr (assoc 10 entdata))
                )
              )
              (setq peszel-block-name (cdr (assoc 2 entdata)))
              (setq found nil)
              (setq snap-position nil)
                     
              (setq ss (ssget "_X" '((0 . "INSERT"))))
              (setq i 0)
              (while (and (< i (sslength ss)) (not found))
                (setq current-ent (ssname ss i))
                (if (/= current-ent last-ent)
                  (progn
                    (setq blk-ent (vlax-ename->vla-object current-ent))
                    (setq blk-name (get-block-name blk-ent))
                             
                    (if (is-panel-block blk-name)
                      (progn
                        (setq blk-pos (vlax-get blk-ent 'InsertionPoint))
                        (setq aa-x (get-parameter-value blk-ent "AA X"))
                        (setq aa-y (get-parameter-value blk-ent "AA Y"))
                        (setq bb-x (get-parameter-value blk-ent "BB X"))
                        (setq bb-y (get-parameter-value blk-ent "BB Y"))
                                     
                        (setq current-pnr (get-attribute-value blk-ent "PNR"))
                        (setq pnr-parts (split-pnr-with-space current-pnr))
                        (setq PNR (car pnr-parts))
                        (setq PNREI (cadr pnr-parts))
                        
                        (setq next-p-num (if (vl-string-search "/" current-pnr) nil (get-highest-p-number (get-base-pnr PNR))))
                                       
                        (setq border (list
                           (list (+ (car blk-pos) aa-x) (+ (cadr blk-pos) aa-y))
                          (list (+ (car blk-pos) bb-x) (+ (cadr blk-pos) aa-y))
                          (list (+ (car blk-pos) bb-x) (+ (cadr blk-pos) bb-y))
                          (list (+ (car blk-pos) aa-x) (+ (cadr blk-pos) bb-y))
                        ))
                        
                        (setq panel-width (if (= blk-name "GBD panele 50") 50 60))
                                     
                        (if (point-in-polygon peszel-point border)
                          (progn
                            (setq aa-point (list (+ (car blk-pos) aa-x) (+ (cadr blk-pos) aa-y)))
                            (setq bb-point (list (+ (car blk-pos) bb-x) (+ (cadr blk-pos) bb-y)))
                            (setq snap-point (snap-to-grid peszel-point aa-point bb-point panel-width))
                            (setq snap-position (- (car snap-point) (car aa-point)))
                            
                            (setq new-entdata (subst (cons 10 (list (car snap-point) (cadr snap-point) 0)) (assoc 10 entdata) entdata))
                            (entmod new-entdata)
                            
                            
                            (if next-p-num
                              (set-attribute-value blk-ent "PNR" (strcat (get-base-pnr PNR) "/P" (itoa next-p-num) " " PNREI))
                            )
                            (update-panel-in-cache current-ent blk-name last-ent peszel-block-name snap-position)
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