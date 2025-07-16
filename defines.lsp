(vl-load-com)
(vl-load-reactors)

;———————————————————————VARIABLES——————————————————————;
(setvar 'SECURELOAD 0)

;————————————————————————DEFINES———————————————————————;
(setq model-types '("GK" "60" "50"))
(setq panel-types '("hydrant" "okno" "szyba" "drzwi" "panel"))
(setq panel-base "GBD panele ")
(setq door-base "Drzwi alu GBD-")
(setq skrzydła '("1-skrzydłowe" "2-skrzydłowe" "P" "L" "S"))
(setq block-types '("P" "PND" "PNS" "PPS" "PNO" "PPO" "PNH" "PPH"))
(setq headers '("oznaczenie" "szerokość\n[mm]" "wysokość\n[mm]" "powierzchnia\n[m²]" "ilość\n[szt.]" 
"łączna powierzchnia\n[m²]" "uwagi" "obwód [m]" "piony\n[m]" "poziomy\n1x [m]"))

(defun get-panel-types (panel-type model-type)
  (cond
    ((eq panel-type "panel") (list (strcat panel-base model-type)))
    ((eq panel-type "okno") (list (strcat panel-base "okno " model-type)))
    ((eq panel-type "szyba") (list (strcat panel-base "szyba " model-type)))
    ((eq panel-type "drzwi")
     (list
       (strcat door-base model-type " " (nth 0 skrzydła) " " (nth 2 skrzydła))
       (strcat door-base model-type " " (nth 0 skrzydła) " " (nth 3 skrzydła))
       (strcat door-base model-type " " (nth 0 skrzydła) " " (nth 4 skrzydła))
       (strcat door-base model-type " " (nth 1 skrzydła) " " (nth 2 skrzydła))
       (strcat door-base model-type " " (nth 1 skrzydła) " " (nth 3 skrzydła))
       (strcat door-base model-type " " (nth 1 skrzydła) " " (nth 4 skrzydła))
       
     )
    )
    ((eq panel-type "hydrant") (list (strcat panel-base "hydrant " model-type)))
    (t nil)
  )
)
(defun get-block-types (panel-type)
  (cond
    ((eq panel-type "panel") (list "P"))
    ((eq panel-type "okno") (list "PNO" "PPO"))
    ((eq panel-type "szyba") (list "PNS" "PPS"))
    ((eq panel-type "drzwi") (list "PND"))
    ((eq panel-type "hydrant") (list "PNH" "PPH"))
    (t nil)
  )
)
(defun get-index-types (panel-type)
  (cond 
    ((eq panel-type "okno") (list "O"))
    ((eq panel-type "szyba") (list "S"))
    ((eq panel-type "drzwi") (list "IDP" "IDL" "IDS"))
    ((eq panel-type "hydrant") (list "IHP" "IHL"))
  )
)
(defun configures (model-type panel-type / blk-types blk-index conf)
  
  (defun attr-make (blk attr) 
    (if (= (length blk) 1)
      (list (strcat (car blk) attr))
      (mapcar '(lambda (x) (strcat x attr)) blk)
    )
  )
  
  (setq blk-types (get-block-types panel-type))
  (setq blk-index (get-index-types panel-type))
  
  (setq conf (list
      (cons "block-name" (get-panel-types panel-type model-type))
      (cons "height-attr" (attr-make blk-types "WYS"))
      (cons "pnr-attr" (attr-make blk-types "NR"))
      (cons "index-prefix" model-type)
      (cons "headers" headers)
      (cons "width-attr" (attr-make blk-types "SZER"))
      (cons "dnr-attr" (attr-make blk-index "NR"))
  ))
  conf
)

(defun entity (ss i)(vlax-ename->vla-object (ssname ss i)))

; (defun canvas () )

;————————————————————GETSET DYNAMIC————————————————————;
(defun get-attributes (blk / attribs result)
  (setq attribs (entget (entnext blk)))
  (setq result nil)
  
  (while (and attribs (= (cdr (assoc 0 attribs)) "ATTRIB"))
    (setq result (cons attribs result))
    (setq attribs (entget (entnext (cdr (assoc -1 attribs)))))
  )
  
  (reverse result)
)
(defun get-attribute-value (blk tag)
  (setq attributes (vlax-invoke blk 'GetAttributes))
  (setq value nil)
  (foreach attr attributes
    (if (= (strcase (vla-get-TagString attr)) (strcase tag))
      (setq value (vla-get-TextString attr))
    )
  )
  value
)
(defun get-attribute-value-multi (blk tags)
  (setq attributes (vlax-invoke blk 'GetAttributes))
  (setq value nil)
  (foreach attr attributes
    (if (and (null value) (member (strcase (vla-get-TagString attr)) (mapcar 'strcase tags)))
      (setq value (vla-get-TextString attr))
    )
  )
  value
)
(defun get-parameter-value (blk tag)
  (vl-catch-all-apply
    (function
      (lambda ()
        (if blk
          (progn
            (setq dyn-props (vlax-invoke blk 'GetDynamicBlockProperties))
            (setq value nil)
            (foreach prop dyn-props
              (if (= (vla-get-PropertyName prop) tag)
                (setq value (vlax-get prop 'Value))
              )
            )
            value
          )
        )
      )
    )
  )
)
(defun set-attribute-value (blk tag newval)
  (setq attributes (vlax-invoke blk 'GetAttributes))
  (foreach attr attributes
    (if (= (strcase (vla-get-TagString attr)) (strcase tag))
      (vlax-put attr 'TextString newval)
    )
  )
)
(defun set-parameter-value (blk tag newval)
  (vl-catch-all-apply
    (function
      (lambda ()
        (if blk
          (progn
            (setq dyn-props (vlax-invoke blk 'GetDynamicBlockProperties))
            (foreach prop dyn-props
              (if (= (vla-get-PropertyName prop) tag)
                (vlax-put prop 'Value newval)
              )
            )
          )
        )
      )
    )
  )
)


;————————————————————————SYSTEM————————————————————————;
(defun base-path (rel-path / username result)
  (setq username (getenv "USERNAME"))
  (setq result (strcat "C:\\Users\\" username "\\Resilio Sync\\GBD company\\Office\\AutoLisp\\GBDTech11\\"))
  (if rel-path
    (strcat result rel-path)
    result
  )
)
(defun base-path-blocks()
  (setq username (getenv "USERNAME"))
  (setq result (strcat "C:\\Users\\" username "\\Resilio Sync\\GBD company\\Office\\AutoLisp\\bloki"))
)
(defun encode-polish-chars (text)
  (foreach pair '( ("ą" . "&#261;") ("ć" . "&#263;") ("ę" . "&#281;") ("ł" . "&#322;")
                     ("ń" . "&#324;") ("ó" . "&#243;") ("ś" . "&#347;") ("ź" . "&#378;")
                     ("ż" . "&#380;") ("Ą" . "&#260;") ("Ć" . "&#262;") ("Ę" . "&#280;")
                     ("Ł" . "&#321;") ("Ń" . "&#323;") ("Ó" . "&#211;") ("Ś" . "&#346;")
                     ("Ź" . "&#377;") ("Ż" . "&#379;") )
    (setq text (vl-string-subst (cdr pair) (car pair) text)))
  text
)


;——————————————————————BLOCK DATA——————————————————————;
(defun get-block-name (ent)
  (if (vlax-property-available-p ent 'EffectiveName)
    (vla-get-EffectiveName ent)
    (vla-get-Name ent)
  )
)
(defun extract-project-name-from-filename (/ dwg-name third-word fourth-word word-count current-word)
  (setq dwg-name (vl-filename-base (getvar "DWGNAME")))
  (setq third-word "")
  (setq fourth-word "")
  (setq word-count 0)
  (setq current-word "")
  (setq in-word nil)
  
  (foreach char (vl-string->list dwg-name)
    (cond
      ((= char 32)
       (if in-word
         (progn
           (setq word-count (1+ word-count))
           (cond
             ((= word-count 3) (setq third-word current-word))
             ((= word-count 4) (setq fourth-word current-word))
           )
           (setq current-word "")
           (setq in-word nil)
         )
       )
      )
      (t
       (setq current-word (strcat current-word (chr char)))
       (setq in-word t)
      )
    )
  )
  
  (if in-word
    (progn
      (setq word-count (1+ word-count))
      (cond
        ((= word-count 3) (setq third-word current-word))
        ((= word-count 4) (setq fourth-word current-word))
      )
    )
  )
  
  (if (and (= third-word "") (= fourth-word ""))
    "Nieznany projekt"
    (strcat third-word " " fourth-word)
  )
)


;————————————————————AREA POLYGONAL————————————————————;
(defun getborder (pline idx / ent data vlist result r)
  (setq ent (ssname pline idx))
  (setq data (entget ent))
  (setq vlist (vl-remove-if-not '(lambda (x) (or (= (car x) 10) (= (car x) 42))) data))
  (setq result '())
  (foreach v vlist
    (if (= (car v) 10)
      (progn
        (setq r (cdr v))
        (setq result (cons r result))
      )
    )
  )
  result
)
(defun point-in-polygon (point border / i j c pj pi n)
  (setq c nil)
  (setq i 0)
  (setq n (length border))
  
  (while (< i n)
    (setq j (rem (1+ i) n))
    (setq pii (nth i border))
    (setq pj (nth j border))
    
    (if (and 
         (or (<= (cadr pii) (cadr point) (cadr pj))
             (<= (cadr pj) (cadr point) (cadr pii)))
         (< (car point) (+ (car pii) 
                         (* (- (car pj) (car pii)) 
                            (/ (- (cadr point) (cadr pii)) 
                               (- (cadr pj) (cadr pii)))))))
      (setq c (not c))
    )
    (setq i (1+ i))
  )
  c
)


;—————————————————————————MATH—————————————————————————;
(defun round-to-tens (num)
  (* (fix (+ (/ num 10.0) 0.5)) 10)
)



(defun C:SUFIT (/ ssr ssl rooms lines ang blk p1 p2 pts line-start line-end line-vec cross1)
  (setq ssr (ssget "_X" '((0 . "LWPOLYLINE")(8 . "GBDROOM"))))
  (setq ssl (ssget "_X" '((0 . "LWPOLYLINE")(8 . "GBDSUFIT"))))
  (setq rooms (vl-remove-if 'null (mapcar 'vlax-ename->vla-object (vl-remove-if 'null (mapcar 'cadr (ssnamex ssr))))))
  (setq lines (vl-remove-if 'null (mapcar 'vlax-ename->vla-object (vl-remove-if 'null (mapcar 'cadr (ssnamex ssl))))))
  (foreach l lines
    (setq intersects nil cnt 0)
    (foreach rm rooms
      (setq pts (vlax-invoke l 'IntersectWith rm acExtendNone))
      (if (>= (length pts) 6)
        (progn
          (setq p1 (list (nth 0 pts) (nth 1 pts)))
          (setq p2 (list (nth 3 pts) (nth 4 pts)))
          (setq line-start (vlax-curve-getStartPoint l))
          (setq line-end (vlax-curve-getEndPoint l))
          (setq line-vec (mapcar '- line-end line-start))
          (setq cross1 (- (* (car line-vec) (- (cadr p1) (cadr line-start))) 
                         (* (cadr line-vec) (- (car p1) (car line-start)))))
          (if (> cross1 0)
            (progn
              (setq ang (+ (angle p1 p2) (* pi 1.5)))
              (setq blk (vla-insertblock (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object))) 
                                          (vlax-3d-point p1) 
                                          "GBD profil sufitowy nośny" 
                                          1.0 1.0 1.0 ang))
              (set-parameter-value blk "len ww" (distance p1 p2))
              (set-parameter-value blk "ang" (/ (* ang 180.0) pi))
            )
          )
        )
      )
    )
  )
  (princ)
)

(defun ceil (x)
  (if (= x (fix x))
    (fix x)
    (if (> x 0)
      (+ 1 (fix x))
      (fix x)
    )
  )
)