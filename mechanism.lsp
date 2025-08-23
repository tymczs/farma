(vl-load-com)

(defun sort-dimension-groups (groups)
  (vl-sort groups 
           '(lambda (a b) 
              (or (> (car (car a)) (car (car b)))
                  (and (= (car (car a)) (car (car b)))
                       (> (cadr (car a)) (cadr (car b)))))))
)

(defun extract-dynamic-properties (ent panel-config panel-type second-blk / dynProps status-state width-value height-value index)
  
  (setq width-attrs (cdr (assoc "width-attr" panel-config)))
  (setq height-attrs (cdr (assoc "height-attr" panel-config)))
  (setq pnr-attrs (cdr (assoc "pnr-attr" panel-config)))
  
  (setq dynProps (vlax-invoke ent 'GetDynamicBlockProperties))
  (setq status-state (get-attribute-value ent "status"))
  
  (if (> (length width-attrs) 1)
    (progn (if (not second-blk) 
      (setq attr-index 0 second-blk t)
      (setq attr-index 1 second-blk nil)
    ))
    (setq attr-index 0)
  )
  
  (setq width-attr (if (< attr-index (length width-attrs)) 
                      (nth attr-index width-attrs) 
                      nil))
  (setq height-attr (if (< attr-index (length height-attrs)) 
                       (nth attr-index height-attrs) 
                       nil))
  (setq pnr-attr (if (< attr-index (length pnr-attrs)) 
                    (nth attr-index pnr-attrs) 
                    nil))
                    
  (setq width-value-str (if width-attr (get-attribute-value ent width-attr) "0"))
  (setq height-value-str (if height-attr (get-attribute-value ent height-attr) "0"))
  (setq index (if pnr-attr (get-attribute-value ent pnr-attr) ""))
  
  (setq width-value (if (and width-value-str (> (strlen width-value-str) 0)) 
                        (atof width-value-str) 
                        0.0))
  (setq height-value (if (and height-value-str (> (strlen height-value-str) 0)) 
                         (atof height-value-str) 
                         0.0))
  
  (list (if status-state status-state "") width-value height-value (if index index "") second-blk)
)

(defun process-dimension-group (dimension-group / dimension-key height-value width-value countValue row panel-prefix DOT-WG-RYS DOT-PESZLE DOT-WZMOC DOT-OTWOR DOT-WODNY)
  (setq dimension-key (car dimension-group))
  (setq height-value (car dimension-key))
  (setq width-value (cadr dimension-key))
  (setq countValue (cdr dimension-group))
  (setq panel-prefix (caddr dimension-key))

  (setq DOT-PESZLE (if (and panel-prefix (vl-string-search "/P" panel-prefix)) "&#9679;" "&#0151"))
  (setq DOT-WZMOC (if (and panel-prefix (vl-string-search "/W" panel-prefix)) "&#9679;" "&#0151"))
  (setq DOT-OTWOR (if (and panel-prefix (vl-string-search "/O" panel-prefix)) "&#9679;" "&#0151"))
  (setq DOT-WODNY (if (and panel-prefix (vl-string-search "/K" panel-prefix)) "&#9679;" "&#0151"))

  (setq DOT-WG-RYS (if (or (equal DOT-PESZLE "&#9679;")
                           (equal DOT-WZMOC "&#9679;")
                           (equal DOT-OTWOR "&#9679;")
                           (equal DOT-WODNY "&#9679;"))
                      "&#9679;"
                      "&#0151"
                   ))

  (setq row (list 
                  panel-prefix
                  (itoa (fix width-value)) 
                  (itoa (fix height-value)) 
                  "0" 
                  (itoa countValue) 
                  ""
                  "0" 
                  DOT-WG-RYS
                  DOT-PESZLE
                  DOT-WZMOC
                  DOT-OTWOR
                  DOT-WODNY
                  "0" 
                  "0"
                  "0"))
  row
)


(defun establish-dim-group (dimension-groups)
  (foreach dimension-group dimension-groups
    (setq row (process-dimension-group dimension-group))
    (setq tableData (cons row tableData))
  )
)

(defun establish-table (panel-config ss model-type panel-type / i ent blkName tableData headers dimension-groups n-dimension-groups block-names-cache)
  (load (base-path "defines.lsp"))
  
  (setq second-blk nil)
  (setq dimension-groups '())
  (setq n-dimension-groups '())
  (setq block-names-cache '()) ; Cache dla nazw bloków
  (setq target-blocks (cdr (assoc "block-name" panel-config))) ; Cache target blocks
  
  (setq i 0)
  (while (< i (sslength ss))
    (setq ent-name (ssname ss i))
    (setq ent (vlax-ename->vla-object ent-name))
    
    ;; Cache block name żeby nie wywoływać get-block-name wielokrotnie
    (setq cached-name (assoc ent-name block-names-cache))
    (if cached-name
      (setq blkName (cdr cached-name))
      (progn
        (setq blkName (get-block-name ent))
        (setq block-names-cache (cons (cons ent-name blkName) block-names-cache))))
    
    (if (wcmatch blkName "U*")
      (setq blkName (car target-blocks)))
    
    (if (member blkName target-blocks)
      (progn
        (setq peszla-visibility (get-parameter-value ent "STAN"))
        (setq wspolczynnik-reakcji (get-attribute-value ent "*WSPOLCZYNNIK*REAKCJI*"))
        
        (if (or (null peszla-visibility) (eq wspolczynnik-reakcji "F")
                (not (member (strcase peszla-visibility) '("ramka bez panela" "panel bez ramki"))))
          (progn
            ;; Pobieramy wszystkie potrzebne właściwości za jednym razem
            (setq panel-props (extract-dynamic-properties ent panel-config panel-type second-blk))
            (setq status-state (car panel-props))
            (setq width-value (cadr panel-props))
            (setq height-value (caddr panel-props))
            (setq index-value (cadddr panel-props))
            (setq second-blk (nth 4 panel-props))
            (setq dimension-key (list height-value width-value index-value))
            
            ;; Inline funkcja assoc-dim-group zamiast defun
            (if (eq (strcase wspolczynnik-reakcji) "F")
              (progn
                (setq dimension-group (assoc dimension-key n-dimension-groups))
                (if dimension-group
                  (setq n-dimension-groups (subst (cons dimension-key (1+ (cdr dimension-group))) dimension-group n-dimension-groups))
                  (setq n-dimension-groups (cons (cons dimension-key 1) n-dimension-groups))))
              (if (not (member (strcase status-state) '("ramka bez panela" "panel bez ramki")))
                (progn
                  (setq dimension-group (assoc dimension-key dimension-groups))
                  (if dimension-group
                    (setq dimension-groups (subst (cons dimension-key (1+ (cdr dimension-group))) dimension-group dimension-groups))
                    (setq dimension-groups (cons (cons dimension-key 1) dimension-groups))))))))))
    
    (if (not second-blk) (setq i (1+ i))))
  
  (setq dimension-groups (sort-dimension-groups dimension-groups))
  (setq n-dimension-groups (sort-dimension-groups n-dimension-groups))
  (setq tableData '())
  (setq headers '("oznaczenie" "szerokość\n[mm]" "wysokość\n[mm]" "powierzchnia\n[m²]" "ilość\n[szt.]" 
                  "łączna powierzchnia\n[m²]" "uwagi" "obwód [m]" "piony\n[m]" "poziomy\n1x [m]"))
  (setq tableData (cons headers tableData))      

  (establish-dim-group dimension-groups)
  (if (> (length n-dimension-groups) 0)
    (establish-dim-group n-dimension-groups)
  )
  
  (setq sum_row (list "SUMA" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" "" ""))
  (setq tableData (cons sum_row tableData))
  (reverse tableData)
)