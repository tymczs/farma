(defun extract-extra-info (pnr-text)
  (if (and pnr-text (wcmatch pnr-text "* *"))
      (substr pnr-text (1+ (vl-string-position 32 pnr-text)))
      nil
  )
)

(defun get-door-type (block-name)
  (cond
    ((wcmatch block-name "*L") "DL")
    ((wcmatch block-name "*P") "DP")
    ((wcmatch block-name "*S") "DS")
  )
)

(defun model-code (model)
  (cond ((= model "GK") "GK")
        ((= model "60") "6")
        (t "5")))

(defun extract-number-from-pnr (pnr model block-prefix)
  (if (and pnr (wcmatch pnr (strcat block-prefix 
                               (model-code model)
                               "*")))
      (progn
        (setq offset (+ (strlen block-prefix) 
                        (if (= model "GK") 2 1)))
        (setq num-part (substr pnr (1+ offset)))
        (if (wcmatch num-part "[0-9][0-9]*")
            (substr num-part 1 2)
            nil)
      )
      nil
  )
)

(defun get-block-prefix (attr-name block-types)
  (defun match-prefix (lst)
    (cond
      ((null lst) (car block-types))
      ((wcmatch attr-name (strcat "*" (car lst) "*")) (car lst))
      (t (match-prefix (cdr lst)))
    )
  )
  (match-prefix '("PNS" "PPS" "PNO" "PPO" "PNH" "PPH" "PND"))
)

(defun c:nractualizer (/ panel panel-list model-idx model block-types sel i ent block-name
                         attr-col attr-item attr-name height pnr width blocks sorted-blocks
                         height-attrs pnr-attrs width-attrs dnr-attrs conf prefix block-prefix current-panel-type
                         extra-info last-height last-width index-prefix block-index door-type
                         reserved-numbers ra-value num-part full-index-model)
  (vl-load-com)
  
  (setq current-panel-type nil)
  
  (foreach panel panel-types
    (foreach model-idx (range (length model-types))
      (setq model (nth model-idx model-types))
      
      (if (or (not (equal model "GK")) 
              (and (equal model "GK") (equal panel "panel")))
          (progn
            (setq blocks nil)
            (setq reserved-numbers nil)
            (setq block-types (get-block-types panel))
            (setq block-index (get-index-types panel))
            (setq conf (configures model panel))
            
            (setq height-attrs (cdr (assoc "height-attr" conf)))
            (setq pnr-attrs (cdr (assoc "pnr-attr" conf)))
            (setq width-attrs (cdr (assoc "width-attr" conf)))
            (setq dnr-attrs (cdr (assoc "dnr-attr" conf)))
            (setq prefix (cdr (assoc "index-prefix" conf)))
            
            (if (not (listp height-attrs))
                (setq height-attrs (list height-attrs)
                      pnr-attrs (list pnr-attrs)
                      width-attrs (list width-attrs)))
                      
            (if (and dnr-attrs (not (listp dnr-attrs)))
                (setq dnr-attrs (list dnr-attrs)))
            
            (setq panel-list (get-panel-types panel model))
            
            (setq current-panel-type panel)
            
            (setq sel (ssget "_X" '((0 . "INSERT"))))
            
            (if sel
                (progn
                  (setq i 0)
                  
                  (repeat (sslength sel)
                    (setq ent (vlax-ename->vla-object (ssname sel i)))
                    (setq block-name (get-block-name ent))
                    
                    (if (or (member block-name panel-list)
                            (and (equal panel "hydrant") (wcmatch block-name "*hydrant*")))
                        (progn
                          (setq attr-col (vlax-invoke ent 'GetAttributes))
                          
                          (setq height nil
                                pnr nil
                                width nil
                                extra-info nil)
                          
                          (foreach attr-item attr-col
                            (setq attr-name (vla-get-TagString attr-item))
                            
                            (cond
                              ((member attr-name height-attrs)
                               (setq height (atof (vla-get-TextString attr-item))))
                              ((member attr-name pnr-attrs)
                               (setq pnr (vla-get-TextString attr-item))
                               (setq extra-info (extract-extra-info pnr)))
                              ((member attr-name width-attrs)
                               (setq width (atof (vla-get-TextString attr-item))))
                            )
                          )
                          
                          (setq ra-value (get-attribute-value ent "RA"))
                          
                          (if (and height pnr width)
                              (progn
                                (if (equal ra-value "F")
                                    (progn
                                      (foreach block-type block-types
                                        (setq num-part (extract-number-from-pnr pnr model block-type))
                                        (if num-part
                                            (setq reserved-numbers (cons num-part reserved-numbers))
                                        )
                                      )
                                    )
                                    (if (equal ra-value "T")
                                        (setq blocks (cons (list ent block-name height pnr width extra-info) blocks))
                                    )
                                )
                              )
                          )
                        )
                    )
                    
                    (setq i (1+ i))
                  )
                  
                  (if blocks
                      (progn
                        (setq sorted-blocks (vl-sort blocks
                                                    '(lambda (a b)
                                                      (or (> (nth 2 a) (nth 2 b))
                                                          (and (= (nth 2 a) (nth 2 b))
                                                               (> (nth 4 a) (nth 4 b))))
                                                    )))
                        
                        (setq i 0)
                        (setq last-height nil)
                        (setq last-width nil)
                        
                        (foreach blk sorted-blocks
                          (setq ent (car blk))
                          (setq block-name (nth 1 blk))
                          (setq attr-col (vlax-invoke ent 'GetAttributes))
                          (setq extra-info (nth 5 blk))
                          (setq height (nth 2 blk))
                          (setq width (nth 4 blk))
                          
                          (if (and last-height last-width
                                  (= height last-height)
                                  (= width last-width))
                              nil
                              (setq i (1+ i)))
                          
                          (setq index-num (if (< i 10) 
                                          (strcat "0" (itoa i))
                                          (itoa i)))
                          
                          (while (member index-num reserved-numbers)
                            (setq i (1+ i))
                            (setq index-num (if (< i 10) 
                                             (strcat "0" (itoa i))
                                             (itoa i)))
                          )
                          
                          (setq last-height height)
                          (setq last-width width)
                          
                          (setq door-type nil)
                          (if (equal panel "drzwi")
                              (setq door-type (get-door-type block-name))
                          )
                          
                          (foreach attr-item attr-col
                            (setq attr-name (vla-get-TagString attr-item))
                            
                            (cond
                              ((member attr-name pnr-attrs)
                               (progn
                                 (setq block-prefix (get-block-prefix attr-name block-types))
                                 
                                 (setq full-index-model (model-code model))
                                 
                                 (vla-put-TextString attr-item 
                                   (strcat block-prefix 
                                     full-index-model
                                     index-num
                                     (if extra-info (strcat "" extra-info) "")
                                   )
                                 )
                               ))
                              
                              ((and dnr-attrs (member attr-name dnr-attrs))
                               (progn
                                 (if block-index
                                     (progn
                                       (cond
                                         ((equal panel "drzwi")
                                          (setq index-prefix door-type))
                                         ((equal panel "hydrant")
                                          (if (wcmatch block-name "*P")
                                              (setq index-prefix "IHP")
                                              (setq index-prefix "IHL")))
                                         (t
                                          (setq index-prefix (car block-index)))
                                       )
                                       
                                       (if index-prefix
                                           (vla-put-TextString attr-item 
                                             (strcat index-prefix
                                               (model-code model)
                                               index-num
                                             )
                                           )
                                       )
                                     )
                                 )
                               )
                              )
                            )
                          )
                        )
                        
                        (princ (strcat "\nUporządkowano " (itoa (length sorted-blocks)) 
                                      " bloków typu " panel " model " model))
                      )
                      (princ (strcat "\nNie znaleziono " panel " " model))
                  )
                )(print "pusty projekt")
            )
          )
      )
    )
  )
  
  (princ)
)

(defun range (n / i lst)
  (setq i 0
        lst nil)
  (while (< i n)
    (setq lst (cons i lst)
          i (1+ i))
  )
  (reverse lst)
)



(defun c:ustawindex (/ sel i ent block-name attr-col current-panel-type model
                          pnr-attrs dnr-attrs index-input attr-item attr-name 
                          block-prefix door-type conf full-index-model panel ra-value)
  (setq sel (ssget "_I"))
  (if sel
      (progn
        (setq index-input (getstring "\nWprowadź numer"))
        (setq i 0)
        (repeat (sslength sel)
          (setq ent (vlax-ename->vla-object (ssname sel i)))
          (setq block-name (get-block-name ent))
          (setq attr-col (vlax-invoke ent 'GetAttributes))
          
          (cond
            ((= (strcase index-input) "X")
              (foreach attr-item attr-col
                (if (= (vla-get-TagString attr-item) "RA")
                    (vla-put-TextString attr-item "T")
                )
              ))
              
            ((= (strcase index-input) "U")
              (foreach attr-item attr-col
                (if (= (vla-get-TagString attr-item) "RA")
                    (vla-put-TextString attr-item "F")
                )
              ))
              
            (t
              (progn
                (setq panel nil)
                (foreach p panel-types
                  (foreach m model-types
                    (if (member block-name (get-panel-types p m))
                        (setq panel p
                              model m)
                    )
                  )
                )
                
                (if panel
                    (progn
                      (setq conf (configures model panel))
                      (setq pnr-attrs (cdr (assoc "pnr-attr" conf)))
                      (setq dnr-attrs (cdr (assoc "dnr-attr" conf)))
                      
                      (if (not (listp pnr-attrs))
                          (setq pnr-attrs (list pnr-attrs)))
                      
                      (if (and dnr-attrs (not (listp dnr-attrs)))
                          (setq dnr-attrs (list dnr-attrs)))
                      
                      (setq door-type nil)
                      (if (equal panel "drzwi")
                          (setq door-type (get-door-type block-name))
                      )
                      
                      (foreach attr-item attr-col
                        (setq attr-name (vla-get-TagString attr-item))
                        
                        (cond
                          ((member attr-name pnr-attrs)
                           (setq block-prefix (get-block-prefix attr-name block-types))
                           
                           (setq full-index-model (model-code model))
                           
                           (vla-put-TextString attr-item 
                             (strcat block-prefix 
                               full-index-model
                               index-input
                             ))
                          )
                          
                          ((and dnr-attrs (member attr-name dnr-attrs))
                           (progn
                             (cond
                               ((equal panel "drzwi")
                                (setq index-prefix door-type))
                               ((equal panel "hydrant")
                                (if (wcmatch block-name "*P")
                                    (setq index-prefix "IHP")
                                    (setq index-prefix "IHL")))
                               (t
                                (setq index-prefix (car (get-index-types panel))))
                             )
                             
                             (if index-prefix
                                 (vla-put-TextString attr-item 
                                   (strcat index-prefix
                                     (model-code model)
                                     index-input
                                   )
                                 )
                             )
                           ))
                          
                          ((equal attr-name "RA")
                           (vla-put-TextString attr-item "F"))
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
      (princ "\nNie wybrano bloków")
  )
  (princ)
)
