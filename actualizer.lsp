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

(defun sort-blocks-for-dnr (blocks)
  (vl-sort blocks
    '(lambda (a b)
      (progn
        (setq pos-a (vlax-get (car a) 'InsertionPoint))
        (setq pos-b (vlax-get (car b) 'InsertionPoint))
        (setq y-a (cadr pos-a))
        (setq y-b (cadr pos-b))
        (setq x-a (car pos-a))
        (setq x-b (car pos-b))
        (or (> y-a y-b)
            (and (equal y-a y-b) (< x-a x-b)))
      )
    )
  )
)

(defun c:nractualizer (/ panel panel-list model-idx model block-types sel i ent block-name
                         attr-col attr-item attr-name height pnr width blocks sorted-blocks
                         height-attrs pnr-attrs width-attrs dnr-attrs conf prefix block-prefix current-panel-type
                         extra-info last-height last-width index-prefix block-index door-type
                         reserved-numbers ra-value num-part full-index-model pnr-index dnr-index
                         sorted-blocks-for-dnr pnr-index-map pnr-index-num dnr-index-num)
  (foreach panel panel-types
    (foreach model-idx (range (length model-types))
      (setq model (nth model-idx model-types))
      
      (if (or (not (equal model "GK")) 
              (and (equal model "GK") (equal panel "panel")))
          (progn
            (setq blocks nil)
            (setq reserved-numbers nil)
            (setq pnr-index-map nil)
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
            
            (setq current-panel-type nil)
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
                               (setq height (atoi (vla-get-TextString attr-item))))
                              ((member attr-name pnr-attrs)
                               (setq pnr (vla-get-TextString attr-item))
                               (setq extra-info (extract-extra-info pnr)))
                              ((member attr-name width-attrs)
                               (setq width (atoi (vla-get-TextString attr-item))))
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
                        
                        (setq sorted-blocks-for-dnr (sort-blocks-for-dnr blocks))
                        
                        (setq pnr-index 0)
                        (setq dnr-index 0)
                        (setq last-height nil)
                        (setq last-width nil)
                        
                        (foreach blk sorted-blocks
                          (setq ent (car blk))
                          (setq height (nth 2 blk))
                          (setq width (nth 4 blk))
                          
                          (if (and last-height last-width
                                  (= height last-height)
                                  (= width last-width))
                              nil
                              (setq pnr-index (1+ pnr-index)))
                          
                          (setq pnr-index-num (if (< pnr-index 10) 
                                              (strcat "0" (itoa pnr-index))
                                              (itoa pnr-index)))
                          
                          (while (member pnr-index-num reserved-numbers)
                            (setq pnr-index (1+ pnr-index))
                            (setq pnr-index-num (if (< pnr-index 10) 
                                                 (strcat "0" (itoa pnr-index))
                                                 (itoa pnr-index)))
                          )
                          
                          (setq last-height height)
                          (setq last-width width)
                          
                          (setq pnr-index-map (cons (cons ent pnr-index-num) pnr-index-map))
                        )
                        
                        (setq dnr-index 0)
                        (foreach blk sorted-blocks-for-dnr
                          (setq dnr-index (1+ dnr-index))
                          
                          (setq dnr-index-num (if (< dnr-index 10) 
                                              (strcat "0" (itoa dnr-index))
                                              (itoa dnr-index)))
                          
                          (setq ent (car blk))
                          (setq block-name (nth 1 blk))
                          (setq extra-info (nth 5 blk))
                          
                          (setq pnr-index-num (cdr (assoc ent pnr-index-map)))
                          
                          (setq attr-col (vlax-invoke ent 'GetAttributes))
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
                                     pnr-index-num
                                     (if extra-info (strcat " " extra-info) "")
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
                                               dnr-index-num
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
