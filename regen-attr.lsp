

(defun c:regenattribute (/ ss i ent blkName block-type)
  (vl-load-com)
  (load (base-path "defines.lsp"))
  (defun get-attribute-value (blk tag)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq attribs (vlax-invoke blk 'GetAttributes))
          (setq result nil)
          (foreach att attribs
            (if (= (vla-get-TagString att) tag)
              (setq result (vla-get-TextString att))
            )
          )
          result
        )
      )
    )
  )
  
  (defun set-attribute-value (blk tag value)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq attribs (vlax-invoke blk 'GetAttributes))
          (foreach att attribs
            (if (= (vla-get-TagString att) tag)
              (vla-put-TextString att (rtos value 2 2))
            )
          )
        )
      )
    )
  )
  
  (defun process-attributes (ent block-type / pwys dwys dhwys)
    (setq pwys-val (get-attribute-value ent "PWYS"))
    (setq dwys-val (get-attribute-value ent "DWYS"))
    
    (if (and pwys-val dwys-val)
      (progn
        (setq pwys (atof pwys-val))
        (setq dwys (* (atof dwys-val) 10))
        
        (cond
          ((eq block-type "drzwi")
            (setq pndwys (- (- pwys dwys) 70))
            (set-attribute-value ent "PNDWYS" pndwys)
          )
          
          ((or (eq block-type "szyba") (eq block-type "okno") (eq block-type "hydrant"))
            (setq dhwys-val (get-attribute-value ent "DHWYS"))
            (if dhwys-val
              (progn
                (setq dhwys (atof dhwys-val))
                
                (if (eq block-type "szyba")
                  (progn
                    (setq ppswys dhwys)
                    (setq pnswys (- pwys (+ dhwys dwys)))
                    (set-attribute-value ent "PPSWYS" ppswys)
                    (set-attribute-value ent "PNSWYS" pnswys)
                  )
                  (if (eq block-type "okno")
                    (progn
                      (setq ppowys dhwys)
                      (setq pnowys (- pwys (+ dhwys dwys)))
                      (set-attribute-value ent "PPOWYS" ppowys)
                      (set-attribute-value ent "PNOWYS" pnowys)
                    )
                    (progn
                      (setq pphwys dhwys)
                      (setq pnhwys (- pwys (+ dhwys dwys)))
                      (set-attribute-value ent "PPHWYS" pphwys)
                      (set-attribute-value ent "PNHWYS" pnhwys)
                    )
                  )
                )
                T
              )
              nil
            )
          )
        )
        T
      )
      nil
    )
  )
  
  (defun determine-block-type (blkName)
    (cond
      ((or (wcmatch blkName "*Drzwi*") (wcmatch blkName "*drzwi*") (wcmatch blkName "*PND*")) "drzwi")
      ((or (wcmatch blkName "*szyba*") (wcmatch blkName "*PNS*") (wcmatch blkName "*PPS*")) "szyba")
      ((or (wcmatch blkName "*okno*") (wcmatch blkName "*PNO*") (wcmatch blkName "*PPO*")) "okno")
      ((or (wcmatch blkName "*hydrant*") (wcmatch blkName "*PNH*") (wcmatch blkName "*PPH*")) "hydrant")
      (T nil)
    )
  )
  
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  
  (if ss
    (progn
      (setq count-doors 0)
      (setq count-glass 0)
      (setq count-windows 0)
      (setq count-hydrant 0)
      
      (repeat (sslength ss)
        (setq i (1- (sslength ss)))
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (setq blkName (get-block-name ent))
        
        (if (wcmatch blkName "U*")
          (setq blkName (cdr (assoc "block-name" panel-config))))
        
        (setq block-type (determine-block-type blkName))
        
        (cond
          ((eq block-type "drzwi")
            (if (process-attributes ent block-type)
              (setq count-doors (1+ count-doors))
            )
          )
          ((eq block-type "szyba")
            (if (process-attributes ent block-type)
              (setq count-glass (1+ count-glass))
            )
          )
          ((eq block-type "okno")
            (if (process-attributes ent block-type)
              (setq count-windows (1+ count-windows))
            )
          )
          ((eq block-type "hydrant")
            (if (process-attributes ent block-type)
              (setq count-hydrant (1+ count-hydrant))
            )
          )
        )
        
        (ssdel (ssname ss i) ss)
      )
      
      (princ (strcat "\nProcessed: " 
                     (itoa count-doors) " door(s), " 
                     (itoa count-glass) " glass panel(s), " 
                     (itoa count-windows) " window(s), "
                     (itoa count-hydrant) " hydrant(s), "))
    )
  )
  
  (princ)
)