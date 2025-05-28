(defun snap-to-grid (point aa-point bb-point panel-width / width-val height-val grid-positions closest-pos min-distance i current-distance)
  (setq width-val (abs (- (car bb-point) (car aa-point)))
        height-val (abs (- (cadr bb-point) (cadr aa-point))))
  
  (if (> width-val height-val)
    (progn
      (setq grid-positions '() i 8)
      (while (<= (* i 10) (- width-val 80))
        (setq grid-positions (cons (+ (car aa-point) (* i 10)) grid-positions)
              i (1+ i)))
      (setq grid-positions (reverse grid-positions)
            closest-pos (car grid-positions)
            min-distance (abs (- (car point) (car grid-positions))))
      
      (foreach pos grid-positions
        (setq current-distance (abs (- (car point) pos)))
        (if (< current-distance min-distance)
          (setq min-distance current-distance
                closest-pos pos)))
      
      (list closest-pos (+ (cadr aa-point) (/ panel-width 2.0))))
    (list (+ (car aa-point) (/ panel-width 2.0))
          (+ (cadr aa-point) (/ height-val 2.0))))
)
(defun get-highest-p-number (base-pnr / ss highest-num i current-ent blk-ent current-pnr current-base slash-pos p-part space-pos current-num)
  (setq highest-num 0
        ss (ssget "_X" '((0 . "INSERT"))))
  
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq current-ent (ssname ss i)
              blk-ent (vlax-ename->vla-object current-ent))
        (if (member (get-block-name blk-ent) '("GBD panele 50" "GBD panele 60"))
          (progn
            (setq current-pnr (get-attribute-value blk-ent "PNR")
                  current-base (get-base-pnr current-pnr))
            (if (= current-base base-pnr)
              (progn
                (setq slash-pos (vl-string-search "/" current-pnr))
                (if slash-pos
                  (progn
                    (setq p-part (substr current-pnr (+ slash-pos 2))
                          space-pos (vl-string-position (ascii " ") p-part))
                    (if space-pos (setq p-part (substr p-part 1 space-pos)))
                    (if (= (substr p-part 1 1) "P")
                      (progn
                        (setq current-num (atoi (substr p-part 2)))
                        (if (> current-num highest-num)
                          (setq highest-num current-num))))))))))
        (setq i (1+ i)))))
  (1+ highest-num)
)

(defun get-base-pnr (pnr-text / slash-pos)
  (if (setq slash-pos (vl-string-search "/" pnr-text))
    (substr pnr-text 1 slash-pos)
    pnr-text))

(defun split-pnr-with-space (pnr / space-pos)
  (if (and (setq space-pos (vl-string-position (ascii " ") pnr)) (> (strlen pnr) space-pos))
    (list (substr pnr 1 space-pos) (substr pnr (+ space-pos 2)))
    (list pnr "")))

(defun is-panel-block (blk-name)
  (member blk-name '("GBD panele 50" "GBD panele 60")))

(defun get-panel-data (blk-ent / blk-pos aa-x aa-y bb-x bb-y)
  (setq blk-pos (vlax-get blk-ent 'InsertionPoint)
        aa-x (get-parameter-value blk-ent "AA X")
        aa-y (get-parameter-value blk-ent "AA Y")
        bb-x (get-parameter-value blk-ent "BB X")
        bb-y (get-parameter-value blk-ent "BB Y"))
  (list blk-pos aa-x aa-y bb-x bb-y)
)

(defun peszel-check-command (calling-reactor command-info)
  (setq cmd-name (car command-info))
  
  (if (member (strcase cmd-name) '("INSERT" "-INSERT"))
    (progn
      (vl-cmdf "_.SHELL" "timeout /t 2 /nobreak")
      (setq last-ent (entlast))
      (if last-ent
        (progn
          (setq entdata (entget last-ent))
          
          (if (member (cdr (assoc 2 entdata)) *peszel-blocks*)
            (progn
              (setq peszel-obj (vlax-ename->vla-object last-ent)
                    base-pos (vlax-get peszel-obj 'InsertionPoint)
                    pos-x (get-parameter-value peszel-obj "Pos X")
                    pos-y (get-parameter-value peszel-obj "Pos Y")
                    peszel-point (if (and pos-x pos-y)
                                   (list (+ (car base-pos) pos-x) (+ (cadr base-pos) pos-y))
                                   (cdr (assoc 10 entdata)))
                    peszel-block-name (cdr (assoc 2 entdata))
                    found nil
                    ss (ssget "_X" '((0 . "INSERT")))
                    i 0)
              
              (while (and (< i (sslength ss)) (not found))
                (setq current-ent (ssname ss i))
                (if (/= current-ent last-ent)
                  (progn
                    (setq blk-ent (vlax-ename->vla-object current-ent)
                          blk-name (get-block-name blk-ent))
                    
                    (if (is-panel-block blk-name)
                      (progn
                        (setq panel-data (get-panel-data blk-ent)
                              blk-pos (car panel-data)
                              aa-x (cadr panel-data)
                              aa-y (caddr panel-data)
                              bb-x (cadddr panel-data)
                              bb-y (car (cddddr panel-data))
                              current-pnr (get-attribute-value blk-ent "PNR")
                              pnr-parts (split-pnr-with-space current-pnr)
                              PNR (car pnr-parts)
                              PNREI (cadr pnr-parts)
                              border (mapcar '(lambda (p) (mapcar '+ blk-pos p))
                                           (list (list aa-x aa-y) (list bb-x aa-y) 
                                                (list bb-x bb-y) (list aa-x bb-y)))
                              panel-width (if (= blk-name "GBD panele 50") 50 60)
                              next-p-num (if (vl-string-search "/" current-pnr) nil 
                                           (get-highest-p-number (get-base-pnr PNR))))
                        
                        (if (point-in-polygon peszel-point border)
                          (progn
                            (setq aa-point (list (+ (car blk-pos) aa-x) (+ (cadr blk-pos) aa-y))
                                  bb-point (list (+ (car blk-pos) bb-x) (+ (cadr blk-pos) bb-y))
                                  snap-point (snap-to-grid peszel-point aa-point bb-point panel-width)
                                  snap-position (- (car snap-point) (car aa-point))
                                  new-entdata (subst (cons 10 (list (car snap-point) (cadr snap-point) 0)) 
                                                   (assoc 10 entdata) entdata))
                            (entmod new-entdata)
                            
                            (if next-p-num
                              (set-attribute-value blk-ent "PNR" 
                                                 (strcat (get-base-pnr PNR) "/P" (itoa next-p-num) " " PNREI)))
                            (update-panel-in-cache current-ent blk-name last-ent peszel-block-name snap-position)
                            (setq found t)))))))
                (setq i (1+ i)))
              
              (if (not found) (princ "nie udalo sie niestety")))))))))

(defun c:peszel-reactor ()
  (c:init-NS-cache)
  
  (if *peszel-reactor*
    (progn
      (vlr-remove *peszel-reactor*)
      (setq *peszel-reactor* nil)))
  
  (setq *peszel-blocks* '("peszel dodatkowy" "przylacze wodne")
        *peszel-reactor* (vlr-command-reactor nil '((:vlr-commandEnded . peszel-check-command))))
  (princ "\nReactor peszel uruchomiony"))