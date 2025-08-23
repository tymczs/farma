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
    ((wcmatch block-name "*B") "DB")
  )
)

(defun model-code (model)
  (cond ((= model "GK") "GK")
        ((= model "60") "6")
        (t "5")))

(defun extract-number-from-pnr (pnr model block-types)
  "Extract number from PNR for any of the block types"
  (if pnr
      (progn
        (setq found-num nil)
        (foreach block-type block-types
          (if (and (not found-num) 
                   (wcmatch pnr (strcat block-type 
                                       (model-code model)
                                       "*")))
              (progn
                (setq offset (+ (strlen block-type) 
                                (if (= model "GK") 2 1)))
                (setq num-part (substr pnr (1+ offset)))
                (if (wcmatch num-part "[0-9][0-9]*")
                    (setq found-num (substr num-part 1 2))
                )
              )
          )
        )
        found-num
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
  (match-prefix '("PNS" "PPS" "PNO" "PPO" "PNH" "PPH" "PND" "B"))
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

(defun determine-block-info (ent block-name / panel model)
  "Determines panel type and model for a given block"
  (setq panel nil model nil)
  
  (foreach test-model model-types
    (if (and (null model) (not (= test-model "sufit")))
        (foreach test-panel panel-types
          (if (and (null panel) (member block-name (get-panel-types test-panel test-model)))
              (progn
                (setq panel test-panel)
                (setq model test-model)
              )
          )
        )
    )
  )
  
  (if (and panel model)
      (list panel model)
      nil
  )
)

(defun c:nractualizer (/ sel i ent block-name blocks-by-type reserved-numbers-by-type
                         attr-col attr-item attr-name height pnr width block-info panel model
                         ra-value extra-info conf height-attrs pnr-attrs width-attrs dnr-attrs
                         block-types block-index blocks sorted-blocks sorted-blocks-for-dnr
                         pnr-index dnr-index last-height last-width pnr-index-num dnr-index-num
                         pnr-index-map door-type block-prefix full-index-model index-prefix)
  
  (command "_REGEN")
  
  (setq blocks-by-type (list))
  (setq reserved-numbers-by-type (list))
  
  (setq sel (ssget "_X" '((0 . "INSERT"))))
  
  (if sel
      (progn
        (setq i 0)
        
        (repeat (sslength sel)
          (setq ent (vlax-ename->vla-object (ssname sel i)))
          (setq block-name (get-block-name ent))
          (setq block-info (determine-block-info ent block-name))
          
          (if block-info
              (progn
                (setq panel (car block-info))
                (setq model (cadr block-info))
                (setq type-key (strcat panel "-" model))
                
                (setq attr-col (vlax-invoke ent 'GetAttributes))
                (setq height nil pnr nil width nil extra-info nil)
                
                (setq conf (configures model panel))
                (setq height-attrs (cdr (assoc "height-attr" conf)))
                (setq pnr-attrs (cdr (assoc "pnr-attr" conf)))
                (setq width-attrs (cdr (assoc "width-attr" conf)))
                
                (if (not (listp height-attrs))
                    (setq height-attrs (list height-attrs)
                          pnr-attrs (list pnr-attrs)
                          width-attrs (list width-attrs)))
                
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
                
                (setq ra-value (get-attribute-value ent "*WSPOLCZYNNIK*REAKCJI*"))
                
                (if (and height pnr width)
                    (progn
                      (if (equal ra-value "F")
                          (progn
                            (setq block-types (get-block-types panel))
                            (setq num-part (extract-number-from-pnr pnr model block-types))
                            (if num-part
                                (progn
                                  (setq existing-reserved (cdr (assoc type-key reserved-numbers-by-type)))
                                  (if (not existing-reserved)
                                      (setq existing-reserved nil))
                                  (setq existing-reserved (cons num-part existing-reserved))
                                  (setq reserved-numbers-by-type 
                                        (cons (cons type-key existing-reserved)
                                              (vl-remove-if '(lambda (x) (= (car x) type-key)) reserved-numbers-by-type)))
                                )
                            )
                          )
                          (if (equal ra-value "T")
                              (progn
                                (setq existing-blocks (cdr (assoc type-key blocks-by-type)))
                                (if (not existing-blocks)
                                    (setq existing-blocks nil))
                                (setq existing-blocks (cons (list ent block-name height pnr width extra-info panel model) existing-blocks))
                                (setq blocks-by-type 
                                      (cons (cons type-key existing-blocks)
                                            (vl-remove-if '(lambda (x) (= (car x) type-key)) blocks-by-type)))
                              )
                          )
                      )
                    )
                )
              )
          )
          (setq i (1+ i))
        )
        
        (foreach type-entry blocks-by-type
          (setq type-key (car type-entry))
          (setq blocks (cdr type-entry))
          (setq reserved-numbers (cdr (assoc type-key reserved-numbers-by-type)))
          
          (if (not reserved-numbers) (setq reserved-numbers nil))
          
          (if blocks
              (progn
                (setq panel (nth 6 (car blocks)))
                (setq model (nth 7 (car blocks)))
                
                (setq sorted-blocks (vl-sort blocks
                                            '(lambda (a b)
                                              (or (> (nth 2 a) (nth 2 b))
                                                  (and (= (nth 2 a) (nth 2 b))
                                                       (> (nth 4 a) (nth 4 b))))
                                            )))
                
                (setq sorted-blocks-for-dnr (sort-blocks-for-dnr blocks))
                
                (setq pnr-index 0)
                (setq last-height nil)
                (setq last-width nil)
                (setq pnr-index-map nil)
                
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
                
                (setq conf (configures model panel))
                (setq pnr-attrs (cdr (assoc "pnr-attr" conf)))
                (setq dnr-attrs (cdr (assoc "dnr-attr" conf)))
                (setq block-types (get-block-types panel))
                (setq block-index (get-index-types panel))
                
                (if (not (listp pnr-attrs))
                    (setq pnr-attrs (list pnr-attrs)))
                (if (and dnr-attrs (not (listp dnr-attrs)))
                    (setq dnr-attrs (list dnr-attrs)))
                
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
              )
          )
        )
      )
      (print "pusty projekt")
  )
  
  (princ)
)