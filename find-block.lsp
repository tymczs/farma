(defun c:sfblock (/ ss blk search-name)
  (setq ss (ssget "_I" '((0 . "INSERT"))))
  (if ss
    (search-block-by-selected (ssname ss 0))
    (progn
      (setq search-name (getstring "\nPodaj nazwę bloku do wyszukania: "))
      (if (and search-name (/= search-name ""))
        (search-block-by-pnr search-name)
        (princ "\nAnulowano operację")
      )
    )
  )
  (princ)
)

(defun search-block-by-pnr (pnr-value / found-blocks blk i attr-val result all-attrs pnr-list pos temp)
  (setq pnr-list '()
        temp pnr-value)
  
  (while (setq pos (vl-string-search "," temp))
    (setq pnr-list (cons (substr temp 1 pos) pnr-list)
          temp (substr temp (+ pos 2)))
  )
  (setq pnr-list (cons temp pnr-list)
        pnr-list (reverse pnr-list))
  
  (setq found-blocks (ssget "_X" '((0 . "INSERT")))
        result nil
        i 0)
  
  (if found-blocks
    (while (< i (sslength found-blocks))
      (setq blk (vlax-ename->vla-object (ssname found-blocks i)))
      
      (if (= (vlax-get-property blk 'Visible) :vlax-true)
        (progn
          (setq all-attrs (vlax-invoke blk 'GetAttributes))
          
          (foreach attr all-attrs
            (setq attr-val (vlax-get-property attr 'TextString))
            (if (and attr-val (> (strlen attr-val) 0))
              (foreach pnr-item pnr-list
                (if (and (wcmatch (strcase attr-val) (strcat "*" (strcase pnr-item) "*"))
                         (not (member (vlax-vla-object->ename blk) result)))
                  (setq result (cons (vlax-vla-object->ename blk) result))
                )
              )
            )
          )
        )
      )
      
      (setq i (1+ i))
    )
  )
  
  (if result
    (progn
      (sssetfirst nil (list->ss result))
      (princ (strcat "\nZnaleziono " (itoa (length result)) " bloków zawierających PNR=" pnr-value))
    )
    (princ (strcat "\nNie znaleziono bloków zawierających PNR=" pnr-value))
  )
)

(defun search-block-by-selected (blk / blk-obj blk-name found-config conf block-names pnr-attr dnr-attr attr-list attr-values attr-value single-attr result found-blocks i blk2 match-count total-check-count av attr-name attr-val check-val msg-txt)
  (setq blk-obj (vlax-ename->vla-object blk)
        blk-name (get-block-name blk-obj)
        found-config nil)
  
  (foreach model-type model-types
    (foreach panel-type panel-types
      (setq conf (configures model-type panel-type)
            block-names (cdr (assoc "block-name" conf)))
      
      (if (and (not found-config) (member blk-name block-names))
        (progn
          (setq pnr-attr (cdr (assoc "pnr-attr" conf))
                dnr-attr (cdr (assoc "dnr-attr" conf))
                found-config T)
        )
      )
    )
  )
  
  (if found-config
    (progn
      (setq attr-list (list pnr-attr dnr-attr)
            attr-values nil)
      
      (foreach attr attr-list
        (if (and attr (not (null attr)))
          (if (listp attr)
            (foreach single-attr attr
              (setq attr-value (get-attribute-value blk-obj single-attr))
              (if attr-value
                (setq attr-values (cons (list single-attr attr-value) attr-values))
              )
            )
            (progn
              (setq attr-value (get-attribute-value blk-obj attr))
              (if attr-value
                (setq attr-values (cons (list attr attr-value) attr-values))
              )
            )
          )
        )
      )
      
      (if attr-values
        (progn
          (setq found-blocks (ssget "_X" '((0 . "INSERT")))
                result nil
                i 0)
          
          (if found-blocks
            (while (< i (sslength found-blocks))
              (setq blk2 (vlax-ename->vla-object (ssname found-blocks i)))
              
              (if (= (vlax-get-property blk2 'Visible) :vlax-true)
                (progn
                  (setq match-count 0
                        total-check-count 0)
                  
                  (foreach av attr-values
                    (setq attr-name (car av)
                          attr-val (cadr av)
                          check-val (get-attribute-value blk2 attr-name))
                    
                    (if (and check-val attr-val)
                      (progn
                        (setq total-check-count (1+ total-check-count))
                        (if (equal check-val attr-val)
                          (setq match-count (1+ match-count))
                        )
                      )
                    )
                  )
                  
                  (if (and (> total-check-count 0) (= match-count total-check-count))
                    (setq result (cons (vlax-vla-object->ename blk2) result))
                  )
                )
              )
              
              (setq i (1+ i))
            )
          )
          
          (if result
            (progn
              (sssetfirst nil (list->ss result))
              (setq msg-txt (strcat "\nZnaleziono " (itoa (length result)) " bloków z "))
              
              (foreach av attr-values
                (setq msg-txt (strcat msg-txt (car av) "=" (cadr av) " "))
              )
              
              (princ msg-txt)
            )
            (princ "\nNie znaleziono pasujących bloków")
          )
        )
        (princ "\nNie znaleziono odpowiednich atrybutów w zaznaczonym bloku")
      )
    )
    (princ (strcat "\nNie znaleziono konfiguracji dla bloku " blk-name))
  )
)

(defun list->ss (lst / ss)
  (setq ss (ssadd))
  (foreach e lst (ssadd e ss))
  ss
)