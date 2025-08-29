(vl-load-com)
(defun c:change-dynamic-property ()
  (defun get-blk ()
    (if (> (sslength (ssget "_I")) 0)
      (vlax-ename->vla-object (ssname (ssget "_I") 0))
    )
  )
  (setq blk (get-blk))
  (LM:SetDynamicPropValue blk "LUSTRO_POZIOM" 0)
  (LM:SetDynamicPropValue blk "LUSTRO_POZIOM" 0)
)


(setq **NAMES** '("GBD PANEL" "GBD PRZESZKLENIE" "GBD OKNO" "GBD DRZWI" "GBD RAMKA" "GBD BRAMA"))


(defun LM:getdynpropvalue ( blk prp )
    (setq prp (strcase prp))
    (vl-some '(lambda ( x ) (if (= prp (strcase (vla-get-propertyname x))) (vlax-get x 'value)))
        (vlax-invoke blk 'getdynamicblockproperties)
    ))
(defun LM:vl-getattributevalue ( blk tag )
    (setq tag (strcase tag))
    (vl-some '(lambda ( att ) (if (= tag (strcase (vla-get-tagstring att))) (vla-get-textstring att))) (vlax-invoke blk 'getattributes)))
(defun LM:setdynpropvalue ( blk prp val )
    (setq prp (strcase prp))
    (vl-some
       '(lambda ( x )
            (if (= prp (strcase (vla-get-propertyname x)))
                (progn
                    (vla-put-value x (vlax-make-variant val (vlax-variant-type (vla-get-value x))))
                    (cond (val) (t))
                )
            )
        )
        (vlax-invoke blk 'getdynamicblockproperties)
    ))
(defun LM:vl-setattributevalue ( blk tag val )
    (setq tag (strcase tag))
    (vl-some
       '(lambda ( att )
            (if (= tag (strcase (vla-get-tagstring att)))
                (progn (vla-put-textstring att val) val)
            )
        )
        (vlax-invoke blk 'getattributes)
    ))
(defun LM:vl-getattributevalues ( blk )
    (mapcar '(lambda ( att ) (cons (vla-get-tagstring att) (vla-get-textstring att))) (vlax-invoke blk 'getattributes))
)
;; FROM SELECTION GET BLK OBJECT
(defun selection-to-blk ()
  (if (> (sslength (ssget "_I")) 0)
    (vlax-ename->vla-object (ssname (ssget "_I") 0))
  ))
(defun blk-to-selection (selection)
  (setq ss (ssadd))
  (foreach ns-blk selection
    (ssadd (vlax-vla-object->ename ns-blk) ss)
  )
  (sssetfirst nil ss)
  ss)
(defun name-to-blk (name / result)
 (vlax-for blk (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
   (if (and (eq "AcDbBlockReference" (vla-get-ObjectName blk))
            (eq name (vla-get-Name blk)))
     (setq result (cons blk result))
   )
 )
 result)
(defun blk-to-name (e) (vla-get-Name (vlax-ename->vla-object e)))


; PESZLE>OTWOROWANIE>WZMOCNIENIE>NADSTAWKA>KANALIZACJA>NIERDZEWKA>MODYFIKOWANY>DOMIAR>EI
(defun choose-letter-for-tags (blk / name)
  (setq name (vla-get-EffectiveName blk))
  (if (= (substr name 1 1) "*")
    (setq name (vla-get-Name blk))
  )
  (cond
    ((vl-string-search "peszel" name) "P")
    ((otwor-command blk) "O")
    ((vl-string-search "wzmocnienie" name) "W")
    ((vl-string-search "ramka" name) "N")
    ((vl-string-search "przylacze wodne" name) "K")
    ((vl-string-search "nierdzewka" name) "R")
    ((zmiany-command) "M")
    ((domiar-command) "D")
    ((ei-command) "E")
  ))
(defun otwor-command (blk) 
  (if (setq stan (LM:getdynpropvalue blk "STAN"))
    (vl-string-search "KRATKA" (strcase stan))))
(defun zmiany-command () nil)
(defun domiar-command () nil)
(defun ei-command () nil)

(defun get-unique-tags (ns-list)
  (setq result "")
  (foreach item ns-list
    (setq tag (caddr item))
    (if (and (not (equal tag "N"))
             (not (vl-string-search tag result)))
        (setq result (strcat result tag))))
  result)
(defun get-panel-dim (blk)
  (list (atoi (LM:vl-getattributevalue blk "WYSOKOSC"))
        (fix (LM:getdynpropvalue blk "SZEROKOSC"))
        (fix (LM:getdynpropvalue blk "GRUBOSC")))
)
(defun update-tags ()
  (setq prev-dims nil tag-counters nil result-list nil)
  (foreach panel-dict ***PANELE-NS***
    (setq blk (car panel-dict)
          tags (get-unique-tags (cdr panel-dict))
          dims (get-panel-dim blk))
    (if (equal dims prev-dims)
        (increment-tags tags)
        (setq tag-counters (init-tags tags)))
    (set-panel-index blk tags)
    (setq handle-result (handle-n-tags blk (cdr panel-dict)))
    (if (cadr handle-result)
        (setq result-list (append result-list (cadr handle-result))))
    (setq prev-dims dims)
  )
  result-list
)

(defun handle-n-tags (panel-blk ns-list)
  (setq panel-oznaczenie (LM:vl-getattributevalue panel-blk "OZNACZENIE")
        n-items (vl-remove-if-not '(lambda (ns) (equal (caddr ns) "N")) ns-list)
        n-item-list nil
        assoc-list nil)
  (if n-items
    (progn
      (setq n-items (vl-sort n-items 
        '(lambda (a b) (< (LM:getdynpropvalue (car a) "count_nad") 
                          (LM:getdynpropvalue (car b) "count_nad")))))
      (setq n-counter (if (assoc "N" tag-counters) (cdr (assoc "N" tag-counters)) 1)
            prev-pszer nil 
            prev-pwys nil
      )
      (foreach n-item n-items
        (setq current-pszer (LM:getdynpropvalue panel-blk "SZEROKOSC")
              current-pwys (LM:vl-getattributevalue (car n-item) "WYSOKOSC"))
        
        (LM:vl-setattributevalue (car n-item) "OZNACZENIE" 
            (strcat panel-oznaczenie "/N" (itoa n-counter)))
        (LM:vl-setattributevalue (car n-item) "PSZER" current-pszer)
        (LM:vl-setattributevalue (car n-item) "PWYS"  current-pwys)
        (setq n-item-list (cons (car n-item) n-item-list))
        (if (wcmatch (LM:getdynpropvalue (car n-item) "STAN") "*przeszklenie*")
            (setq assoc-list (cons (cons panel-blk (car n-item)) assoc-list))
            (progn 
                       (if  (not (and (equal current-pszer prev-pszer) (equal current-pwys prev-pwys)))
                            (progn  
                                  (setq n-counter (1+ n-counter))
                                  (setq prev-pszer current-pszer prev-pwys current-pwys)
                            ))
            )
        )
      )
      (setq tag-counters (if (assoc "N" tag-counters)
                            (subst (cons "N" n-counter) (assoc "N" tag-counters) tag-counters)
                            (cons (cons "N" n-counter) tag-counters)))
    )
  )
  (list n-item-list assoc-list)
)


(defun increment-tags (tags)
  (foreach char (vl-string->list tags)
    (setq key (chr char)
          pair (assoc key tag-counters))
    (if pair
        (setq tag-counters (subst (cons key (1+ (cdr pair))) pair tag-counters)))))

(defun init-tags (tags)
  (mapcar '(lambda (char) (cons (chr char) 1)) (vl-string->list tags)))

(defun set-panel-index (blk tags)
  (setq index (LM:vl-getattributevalue blk "OZNACZENIE"))
  (foreach char (vl-string->list tags)
    (setq key (chr char)
          val (cdr (assoc key tag-counters)))
    (if val
      (setq index (strcat index "/" key (itoa val)))
    )
  )
  (LM:vl-setattributevalue blk "OZNACZENIE" index)
)

(defun is-multiple-wings (blk) (wcmatch (LM:getdynpropvalue blk "STAN") "*podwójne*"))
(defun is-50 (blk)(fix (LM:getdynpropvalue blk "GRUBOSC")))
(defun is-podwalina (blk)
 (setq val1 (LM:vl-getattributevalue blk "PODWALINA"))
 (cond
   ((equal val1 "T") T)
   ((equal val1 "F") nil)
   ((equal (cdr (assoc "PODWALINA" (wzor-projekt))) "T") T))
)

(defun wzor-projekt ()(LM:vl-getattributevalues (car (name-to-blk "WZOR projekt"))))

; POBIERA BLOKI POD WSKAZANĄ NAZWĄ
(defun get-blocks (names width-factor / blks thickness)
  (setq blks '())
  (vlax-for blk (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
    (if (and (eq "AcDbBlockReference" (vla-get-ObjectName blk))
             (setq match (vl-some '(lambda (n) (if (wcmatch (strcase (vla-get-EffectiveName blk)) (strcase (strcat "*" n "*"))) n)) names))
             (or (eq width-factor T) (and (or (= width-factor 50) (= width-factor 60) (= width-factor 12)) 
                                          (progn (setq thickness (is-50 blk)) (= thickness width-factor))))
        )
      (setq blks (cons (list blk match) blks)))
  )
  blks
)
; LISTA NIESTANDARDOWYCH + POZYCJA
(defun add-gbd-kratka (ns-data / gbd-blks blk stan)
  (setq gbd-blks '())
  (vlax-for blk (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
    (if (and (eq "AcDbBlockReference" (vla-get-ObjectName blk))
             (wcmatch (strcase (vla-get-EffectiveName blk)) "*GBD PANEL*")
             (setq stan (LM:getdynpropvalue blk "STAN"))
             (wcmatch (strcase stan) "*KRATKA*"))
      (setq gbd-blks (cons (list blk nil) gbd-blks))))
  (append ns-data gbd-blks)
)

(defun get-ns-position ()
  (add-gbd-kratka
    (mapcar
      (function (lambda (d)
        (setq b (car d))
        (list b (offset-coords-by-block b
                (list (LM:getdynpropvalue b "POZYCJA X") (LM:getdynpropvalue b "POZYCJA Y"))))))
      (get-blocks '("NIESTANDARDOWE" "ramka") T)))
)
; LISTA PANELE + POZYCJA
(defun get-panel-position (blk)
  (offset-coords-by-block blk
    (list
      (list (LM:getdynpropvalue blk "AA X") (LM:getdynpropvalue blk "AA Y"))
      (list (LM:getdynpropvalue blk "BB X") (LM:getdynpropvalue blk "BB Y"))))
)
; DO POZYCJI UWZGLĘDNIJ WSPÓŁRZĘDNE
(defun offset-coords-by-block (blk coords)
  (setq p (vlax-get blk 'InsertionPoint)
        x (car p) y (cadr p))
  (if (and (listp coords) (listp (car coords)))
    (mapcar (function (lambda (pt) (list (+ (car pt) x) (+ (cadr pt) y)))) coords)
    (list (+ (car coords) x) (+ (cadr coords) y))
  )
)
(defun tolerate-to-2 (min-val max-val val)
 (and (>= val (- min-val 2)) (<= val (+ max-val 2)))
)

(defun is-ns-in-panel (panel-pos ns-pos)
 (setq aa (car panel-pos) bb (cadr panel-pos)
       ns-x (car ns-pos) ns-y (cadr ns-pos)
       min-x (min (car aa) (car bb)) max-x (max (car aa) (car bb))
       min-y (min (cadr aa) (cadr bb)) max-y (max (cadr aa) (cadr bb)))
 (and (tolerate-to-2 min-x max-x ns-x) (tolerate-to-2 min-y max-y ns-y))
)
;; JAK GŁĘBOKO W BOK OSADZONY JEST DANY NS
(defun where-ns-place (panel-pos ns-pos)
 (if (> (abs (- (car (cadr panel-pos)) (car (car panel-pos)))) 50)
     (abs (- (car ns-pos) (car (car panel-pos))))
     (abs (- (cadr ns-pos) (cadr (car panel-pos))))
 )
)

(defun print-panele-ns (data)
  (foreach panel data
    (princ (strcat "\nPanel blok: " (vl-prin1-to-string (car panel))))
    (foreach ns (cdr panel)
      (princ (strcat
        "\n  NS: " (vl-prin1-to-string (nth 0 ns))
        "  POS: " (vl-prin1-to-string (nth 1 ns))
        "  TAG: " (vl-prin1-to-string (nth 2 ns))
      ))
    )
  )
)
(defun tag-sort-order (tag)
  (cdr (assoc tag '(("P" . 10) ("O" . 20) ("W" . 30) ("N" . 40) 
                     ("K" . 50) ("R" . 60) ("M" . 70) ("D" . 80) ("E" . 90))))
)
(defun tag-sort (lista-obiektow)
  (vl-sort lista-obiektow
    '(lambda (a b)
       (if (= (tag-sort-order (caddr a)) (tag-sort-order (caddr b)))
         (< (cadr a) (cadr b))
         (< (tag-sort-order (caddr a)) (tag-sort-order (caddr b)))
       )
     )
  )
)
; ———————————— MAIN ———————————————
; KTÓRE PANELE SĄ NIESTANDARDOWE?
(defun collect-panel-ns ()
  (setq ns-data (get-ns-position) ***PANELE-NS*** '())
  (foreach panel-data (sort-panels (get-blocks '("GBD PANEL" "GBD PRZESZKLENIE") T) T)
    (setq panel-blk (car panel-data)
          panel-pos (get-panel-position panel-blk)
          ns-list '())
    (foreach ns ns-data
      (setq ns-tag (choose-letter-for-tags (car ns)))
      (if (or (and (eq ns-tag "O") (eq "O" (choose-letter-for-tags panel-blk)))
              (is-ns-in-panel panel-pos (cadr ns)))
        (setq ns-list (cons (list (car ns) 
                                 (if (eq ns-tag "O") 0 (where-ns-place panel-pos (cadr ns))) 
                                 ns-tag) ns-list))
      )
    )
    (if ns-list
      (progn
        (setq ns-list (tag-sort ns-list))
        (setq ***PANELE-NS*** (cons (cons panel-blk ns-list) ***PANELE-NS***))
      )
    )
  )
  ; (print-panele-ns ***PANELE-NS***)
  (princ)
)

(defun update-tags-hole (ramki-przeszklenia)
 (setq drzwi-counter 0)
 (foreach filter '(50 60)
   (foreach data (sort-panels (get-blocks '("GBD DRZWI") filter) T)
     (setq drzwi-counter (1+ drzwi-counter))
     (LM:vl-setattributevalue (car data) "OZNACZENIE_OTWORU" 
       (strcat "D" (itoa (/ filter 10)) (if (< drzwi-counter 10) "0") (itoa drzwi-counter)))))
 
 (foreach filter '(50 60)
   (setq sorted-przeszklenia (sort-panels (get-blocks '("GBD PRZESZKLENIE") filter) T)
         ramki-filter (vl-remove-if-not '(lambda (x) (= (is-50 (car x)) filter)) ramki-przeszklenia)
         all-przeszklenia (append sorted-przeszklenia ramki-filter)
         all-sorted (sort-panels all-przeszklenia T)
         ii 0 prev-dszer nil prev-dwys nil)
   (foreach data all-sorted
     (setq target-obj (if (assoc (car data) ramki-przeszklenia) 
                         (cdr (assoc (car data) ramki-przeszklenia))
                         (car data))
           dszer (LM:vl-getattributevalue target-obj "DSZER")
           dwys (LM:vl-getattributevalue target-obj "DWYS"))
     (if (not (and (equal dszer prev-dszer) (equal dwys prev-dwys)))
       (setq ii (1+ ii)))
     (LM:vl-setattributevalue target-obj "OZNACZENIE_OTWORU"
       (strcat "S" (itoa (/ filter 10)) (if (< ii 10) "0") (itoa ii)))
     (setq prev-dszer dszer prev-dwys dwys)))
 (princ)
)


; SORTUJE GRUBOSC>WYSOKOSC>SZEROKOSC>ID

(defun sort-panels (panel-list f-pps)
  (vl-sort panel-list
    '(lambda (a b / grub-a grub-b wys-a wys-b szer-a szer-b)
      (setq grub     (lambda (blk)(fix (LM:getdynpropvalue blk "GRUBOSC")))
            wys (lambda (blk)(oblicz-wys blk f-pps))
            szer     (lambda (blk)(cond 
                            ((setq temp (LM:getdynpropvalue blk "SZEROKOSC")) 
                              (fix temp))
                            ((and (setq temp1 (LM:getdynpropvalue blk "SZEROKOSC_PRAWY"))
                                  (setq temp2 (LM:getdynpropvalue blk "SZEROKOSC_LEWY")))
                              (+ (fix temp1) (fix temp2)))
                            (t 0)
                    )))
      (or (> (grub (car a)) (grub (car b))) 
          (and (= (grub (car a)) (grub (car b))) (> (wys (car a)) (wys (car b)))) 
          (and (= (grub (car a)) (grub (car b))) (= (wys (car a)) (wys (car b))) (> (szer (car a)) (szer (car b)))))
    )
  )
)
; ———————————— MAIN ———————————————
; WYZNACZA PODSTAWOWE INDEKSY PANELI
(defun is-index-again (data prev-wys prev-szer prev-grub f-pps)
 (setq blk (car data)
       wys (oblicz-wys blk f-pps)
       szer (cond 
              ((setq temp (LM:getdynpropvalue blk "SZEROKOSC")) (fix temp))
              ((and (setq temp1 (LM:getdynpropvalue blk "SZEROKOSC_PRAWY"))
                    (setq temp2 (LM:getdynpropvalue blk "SZEROKOSC_LEWY")))
                (+ (fix temp1) (fix temp2)))
              (t 0))
       grub (fix (LM:getdynpropvalue blk "GRUBOSC")))
 (and (equal wys prev-wys) (equal szer prev-szer) (equal grub prev-grub))
)

(defun oblicz-wys (blk f-pps)
  (setq wys-tmp (atoi (LM:vl-getattributevalue blk "WYSOKOSC"))
        podwalina (if (equal (LM:vl-getattributevalue blk "PODWALINA") "T") 80 0))
  (cond
    ((and (setq temp1 (LM:vl-getattributevalue blk "WYSOKOSC_PRZEJSCIA"))
          (setq temp2 (LM:vl-getattributevalue blk "WYSOKOSC_POSADOWIENIA_PRZEJSCIA")))
            (if f-pps
                (- wys-tmp (atoi temp1) podwalina)
                (- (- wys-tmp (atoi temp1)) (atoi temp2))))
    ((setq temp1 (LM:vl-getattributevalue blk "WYSOKOSC_PRZEJSCIA"))
            (- wys-tmp (atoi temp1)))
    (t (- wys-tmp podwalina)))
)

(defun c:indeksowanie ()
  (collect-panel-ns)
  (defun index-value (prefix ii filter)(strcat prefix (if (< ii 10)(strcat (itoa (/ filter 10))"0"(itoa ii))
                                                                   (strcat (itoa (/ filter 10))(itoa ii)))))
  
  (foreach name **NAMES**
    (if (not (equal name "GBD RAMKA")) 
      (progn    
        (foreach filter '(50 60)
            (setq sorted-blocks (sort-panels (get-blocks (list name) filter) T)
                  ii 0
                  ij 0
                  prev-wys-pps nil 
                  prev-wys-pns nil
                  prev-szer nil 
                  prev-grub nil)

            (cond 
              ((or (equal name "GBD PRZESZKLENIE") (equal name "GBD OKNO"))
              (setq sorted-blocks-pns (sort-panels (get-blocks (list name) filter) nil))
              
              (foreach data sorted-blocks-pns
                (if (not (is-index-again data prev-wys-pns prev-szer prev-grub nil))
                    (setq ij (1+ ij)))
                (LM:vl-setattributevalue (car data) "OZNACZENIE2" (index-value "PNS" ij filter))
                (setq prev-wys-pns (oblicz-wys (car data) nil)
                      prev-szer (cond 
                                  ((setq temp (LM:getdynpropvalue (car data) "SZEROKOSC")) (fix temp))
                                  ((and (setq temp1 (LM:getdynpropvalue (car data) "SZEROKOSC_PRAWY"))
                                        (setq temp2 (LM:getdynpropvalue (car data) "SZEROKOSC_LEWY")))
                                    (+ (fix temp1) (fix temp2))))
                      prev-grub (if (setq temp (LM:getdynpropvalue (car data) "GRUBOSC")) (fix temp) 0)))
              
              (setq prev-wys-pps nil prev-szer nil prev-grub nil)
              
              (foreach data sorted-blocks
                (if (not (is-index-again data prev-wys-pps prev-szer prev-grub T))
                    (setq ii (1+ ii)))
                (LM:vl-setattributevalue (car data) "OZNACZENIE" (index-value "PPS" ii filter))
                (setq prev-wys-pps (oblicz-wys (car data) T)
                      prev-szer (cond 
                                  ((setq temp (LM:getdynpropvalue (car data) "SZEROKOSC")) (fix temp))
                                  ((and (setq temp1 (LM:getdynpropvalue (car data) "SZEROKOSC_PRAWY"))
                                        (setq temp2 (LM:getdynpropvalue (car data) "SZEROKOSC_LEWY")))
                                    (+ (fix temp1) (fix temp2))))
                      prev-grub (if (setq temp (LM:getdynpropvalue (car data) "GRUBOSC")) (fix temp) 0))))
              
              (t (foreach data sorted-blocks
                  (if (not (is-index-again data prev-wys-pps prev-szer prev-grub T))
                      (setq ii (1+ ii)))
                  (cond 
                    ((equal name "GBD PANEL")
                      (LM:vl-setattributevalue (car data) "OZNACZENIE" (index-value "P" ii filter)))
                    ((equal name "GBD DRZWI")
                      (LM:vl-setattributevalue (car data) "OZNACZENIE" (index-value "PND" ii filter)))
                    ((equal name "GBD BRAMA")
                      (LM:vl-setattributevalue (car data) "OZNACZENIE" (index-value "PNB" ii filter))))
                  (setq prev-wys-pps (oblicz-wys (car data) T)
                        prev-szer (cond 
                                    ((setq temp (LM:getdynpropvalue (car data) "SZEROKOSC")) (fix temp))
                                    ((and (setq temp1 (LM:getdynpropvalue (car data) "SZEROKOSC_PRAWY"))
                                          (setq temp2 (LM:getdynpropvalue (car data) "SZEROKOSC_LEWY")))
                                      (+ (fix temp1) (fix temp2))))
                        prev-grub (if (setq temp (LM:getdynpropvalue (car data) "GRUBOSC")) (fix temp) 0)
                  )
                )
              )
            )
        )
      )
    )
  )
  
 
  ; (foreach filter '(50 60)
  ;     (setq sorted-blocks (sort-panels (get-blocks (list name) filter) T)
  ;           ii 0
  ;           prev-wys-pps nil 
  ;           prev-szer nil 
  ;           prev-grub nil)

  ;     (cond 
  ;       ((or (equal name "GBD PRZESZKLENIE") (equal name "GBD OKNO"))
  ;       (setq sorted-blocks-pns (sort-panels (get-blocks (list name) filter) nil))
        
  ;       (foreach data sorted-blocks-pns
  ;         (if (not (is-index-again data prev-wys-pns prev-szer prev-grub nil))
  ;             (setq ij (1+ ij)))
  ;         (LM:vl-setattributevalue (car data) "OZNACZENIE2" (index-value "PNS" ij filter))
  ;         (setq prev-wys-pns (oblicz-wys (car data) nil)
  ;               prev-szer (cond 
  ;                           ((setq temp (LM:getdynpropvalue (car data) "SZEROKOSC")) (fix temp))
  ;                           ((and (setq temp1 (LM:getdynpropvalue (car data) "SZEROKOSC_PRAWY"))
  ;                                 (setq temp2 (LM:getdynpropvalue (car data) "SZEROKOSC_LEWY")))
  ;                             (+ (fix temp1) (fix temp2))))
  ;               prev-grub (if (setq temp (LM:getdynpropvalue (car data) "GRUBOSC")) (fix temp) 0)))
        
  ;       (setq prev-wys-pps nil prev-szer nil prev-grub nil)
        
  ;       (foreach data sorted-blocks
  ;         (if (not (is-index-again data prev-wys-pps prev-szer prev-grub T))
  ;             (setq ii (1+ ii)))
  ;         (LM:vl-setattributevalue (car data) "OZNACZENIE" (index-value "PPS" ii filter))
  ;         (setq prev-wys-pps (oblicz-wys (car data) T)
  ;               prev-szer (cond 
  ;                           ((setq temp (LM:getdynpropvalue (car data) "SZEROKOSC")) (fix temp))
  ;                           ((and (setq temp1 (LM:getdynpropvalue (car data) "SZEROKOSC_PRAWY"))
  ;                                 (setq temp2 (LM:getdynpropvalue (car data) "SZEROKOSC_LEWY")))
  ;                             (+ (fix temp1) (fix temp2))))
  ;               prev-grub (if (setq temp (LM:getdynpropvalue (car data) "GRUBOSC")) (fix temp) 0))))
        
  ;       (t (foreach data sorted-blocks
  ;           (if (not (is-index-again data prev-wys-pps prev-szer prev-grub T))
  ;               (setq ii (1+ ii)))
  ;           (cond 
  ;             ((equal name "GBD PANEL")
  ;               (LM:vl-setattributevalue (car data) "OZNACZENIE" (index-value "P" ii filter)))
  ;             ((equal name "GBD DRZWI")
  ;               (LM:vl-setattributevalue (car data) "OZNACZENIE" (index-value "PND" ii filter)))
  ;             ((equal name "GBD BRAMA")
  ;               (LM:vl-setattributevalue (car data) "OZNACZENIE" (index-value "PNB" ii filter))))
  ;           (setq prev-wys-pps (oblicz-wys (car data) T)
  ;                 prev-szer (cond 
  ;                             ((setq temp (LM:getdynpropvalue (car data) "SZEROKOSC")) (fix temp))
  ;                             ((and (setq temp1 (LM:getdynpropvalue (car data) "SZEROKOSC_PRAWY"))
  ;                                   (setq temp2 (LM:getdynpropvalue (car data) "SZEROKOSC_LEWY")))
  ;                               (+ (fix temp1) (fix temp2))))
  ;                 prev-grub (if (setq temp (LM:getdynpropvalue (car data) "GRUBOSC")) (fix temp) 0)
  ;           )
  ;         )
  ;       )
  ;     )
  ; )
  
  (setq ramki-przeszklenia (update-tags))
  (update-tags-hole ramki-przeszklenia)
)
; ———————————— MAIN ———————————————
; AKTUALIZUJE DANE ATRYBUTOWE W SCENIE
(defun c:aktualizacja ()
  (foreach data (get-blocks **NAMES** T)
    (setq blk (car data) name (cadr data) wys (LM:vl-getattributevalue blk "WYSOKOSC") szer (LM:getdynpropvalue blk "SZEROKOSC"))
    (if wys
      (cond
        ((equal name "GBD PRZESZKLENIE")
              (setq wys-pod (LM:vl-getattributevalue blk "WYSOKOSC_NASADY_PRZEJSCIA") wys-otw (LM:vl-getattributevalue blk "WYSOKOSC_PRZEJSCIA"))
              (if wys-otw
                (progn
                  (LM:vl-setattributevalue blk "PPSSZER" (fix szer))
                  (LM:vl-setattributevalue blk "PNSSZER" (fix szer))
                  (if (equal (LM:vl-getattributevalue blk "PODWALINA") "T")
                      (LM:vl-setattributevalue blk "PPSWYS" (- (atoi wys-pod) 80))
                      (LM:vl-setattributevalue blk "PPSWYS" (atoi wys-pod)))
                  (LM:vl-setattributevalue blk "PNSWYS" (- (atoi wys)(atoi wys-pod)(atoi wys-otw) 5))
                  (LM:vl-setattributevalue blk "DWYS" (/ (atoi wys-otw) 10))
                  (LM:vl-setattributevalue blk "DSZER" (/ (fix szer) 10)))))
        
        
        ((equal name "GBD PANEL")
              (LM:vl-setattributevalue blk "PSZER" (fix szer))
              (if (equal (LM:vl-getattributevalue blk "PODWALINA") "T")
                  (LM:vl-setattributevalue blk "PWYS" (- (atoi wys) 80))
                  (LM:vl-setattributevalue blk "PWYS" wys))
              (if (wcmatch (LM:getdynpropvalue blk "STAN") "*kratka*") (progn(setq 
                                                                                  otwor-szer (LM:vl-getattributevalue blk "OTWOR_SZEROKOSC")
                                                                              )
                                                                              (if otwor-szer (LM:setdynpropvalue blk "stretchrev" (/ (atoi otwor-szer) 2)))
                                                                        )
              )
        )
        
        
        ((wcmatch (strcase name) "*GBD DRZWI*")
              (setq wys-otw (LM:vl-getattributevalue blk "WYSOKOSC_PRZEJSCIA")
                    szer-p (LM:getdynpropvalue blk "SZEROKOSC_PRAWY")
                    szer-l (LM:getdynpropvalue blk "SZEROKOSC_LEWY"))
              (if (or szer-p szer-l)
                (progn
                  (LM:vl-setattributevalue blk "DWYS" (/ (atoi wys-otw) 10))
                  (LM:vl-setattributevalue blk "PNDWYS" (- (atoi wys) (atoi wys-otw) 75))
                  (if (is-multiple-wings blk)
                    (progn
                      (LM:vl-setattributevalue blk "DSZER" (/ (+ (fix szer-p)(fix szer-l)) 10))
                      (LM:vl-setattributevalue blk "PNDSZER" (+ (+ (fix szer-p)(fix szer-l)) 260)))
                    (progn
                      (setq szer (if szer-p szer-p szer-l))
                      (LM:vl-setattributevalue blk "DSZER" (/ (fix szer) 10))
                      (LM:vl-setattributevalue blk "PNDSZER" (+ (fix szer) 200)))))
                    )
        )
        
        
        ((equal name "GBD RAMKA")
              (setq nr-nad (LM:vl-getattributevalue blk "NUMER_NADSTAWKI"))
              (if nr-nad (LM:setdynpropvalue blk "count_nad" (+ -170 (* (atoi nr-nad) 200)))
              )
              (if (equal  (LM:getdynpropvalue blk "STAN") "przeszklenie")
                  (progn 
                          (setq 
                                wys (LM:vl-getattributevalue blk "WYSOKOSC")
                                szer (LM:vl-getattributevalue blk "SZEROKOSC")
                          )
                          (LM:vl-setattributevalue blk "DWYS" (/ (atoi wys) 10))
                          (LM:vl-setattributevalue blk "DSZER" (/ (atoi szer) 10))
                  )
              )
              (LM:vl-setattributevalue blk "PWYS" (atoi wys))
        )
        
        
        ((equal name "GBD BRAMA")
              (if (setq wys-otw (LM:vl-getattributevalue blk "WYSOKOSC_PRZEJSCIA")
                    szer-otw (LM:getdynpropvalue blk "SZEROKOSC_BRAMA")
                    szer-panel (LM:getdynpropvalue blk "SZEROKOSC_PANEL"))
                
                  (progn
                    (LM:vl-setattributevalue blk "DWYS" (/ (atoi wys-otw) 10))
                    (LM:vl-setattributevalue blk "PNDWYS" (- (atoi wys)(atoi wys-otw) 75))
                    (LM:vl-setattributevalue blk "DSZER" (/ (fix szer-otw) 10))
                    (LM:vl-setattributevalue blk "PNDSZER" (+ (+ (fix szer-otw)(* (fix szer-panel) 2)) 260))
                  )
              )
        )
      )
    )
  )
  (princ)
)
















(defun c:get-kratka ()
  (setq panels (get-blocks '("GBD panel 50" "GBD panel 60") T))
  (setq kratka-panels 
    (vl-remove-if-not 
      '(lambda (panel-pair)
         (setq blk (car panel-pair))
         (wcmatch (LM:getdynpropvalue blk "STAN") "*kratka*")
       ) 
       panels
    )
  )
  (setq blk-list (mapcar 'car kratka-panels))
  (blk-to-selection blk-list)
)

(defun c:get-slup-frez ()
  (setq panels (get-blocks '("GBD slup narozny") T))
  (setq kratka-panels 
    (vl-remove-if-not 
      '(lambda (panel-pair)
         (setq blk (car panel-pair))
         (wcmatch (LM:getdynpropvalue blk "rodzaje paneli") "*60*")
       ) 
       panels
    )
  )
  (setq blk-list (mapcar 'car kratka-panels))
  (blk-to-selection blk-list)
)











; ———————————— MAIN ———————————————
;; —————————WIDOK—————————
(defun hosi (pt1 pt2 pt3 pt4)
  (defun polacz-linie (pt-dol pt-gora)
    (setvar "cmdecho" 0)
    (setq old_osmode (getvar "osmode"))
    (setvar "osmode" 0)
    (setq curr_layer (getvar "clayer"))
    (setq curr_color (getvar "cecolor"))
    
    (if (= (tblsearch "layer" "GBD peszle") nil)
      (command "layer" "n" "GBD peszle" "c" "7" "GBD peszle" ""))
    
    (command "layer" "s" "GBD peszle" "")
    (setvar "cecolor" "bylayer")
    
    (setq x-pos (car pt-dol))
    (setq y-dol (cadr pt-dol))
    (setq y-gora (cadr pt-gora))
    
    (setq pt-dol-prawo (list (+ x-pos 13) y-dol))
    (setq pt-gora-prawo (list (+ x-pos 13) y-gora))
    (setq pt-dol-lewo (list (- x-pos 13) y-dol))
    (setq pt-gora-lewo (list (- x-pos 13) y-gora))
    
    (command "line" pt-dol-prawo pt-gora-prawo "")
    (command "line" pt-dol-lewo pt-gora-lewo "")
    
    (command "layer" "s" curr_layer "")
    (setvar "cecolor" curr_color)
    (setvar "osmode" old_osmode)
    (setvar "cmdecho" 1)
    (princ)
  )
  (setvar "cmdecho" 0)
  (setq old_osmode (getvar "osmode"))
  (setvar "osmode" 0)
  
  (setq base_rect_width (abs (- (car pt1) (car pt2))))
  (setq base_rect_height (abs (- (cadr pt1) (cadr pt2))))
  (setq hosi_val (/ (+ (abs (- (cadr pt2) (cadr pt4))) (/ (- (cadr pt1) (cadr pt2)) 2))1000.0))
  
  (setq new_rect_width 450)
  (setq new_rect_height 200)
  
  (setq base_rect_top_y (max (cadr pt1) (cadr pt2)))
  (setq base_rect_bottom_y (min (cadr pt1) (cadr pt2)))
  (setq base_rect_center_x (/ (+ (car pt1) (car pt2)) 2))
  (setq base_rect_left_x (min (car pt1) (car pt2)))
  (setq base_rect_right_x (max (car pt1) (car pt2)))
  
  (setq panel_left_x (min (car pt3) (car pt4)))
  (setq panel_right_x (max (car pt3) (car pt4)))
  (setq panel_top_y (max (cadr pt3) (cadr pt4)))
  (setq panel_bottom_y (min (cadr pt3) (cadr pt4)))
  
  (setq left_dist (abs (- base_rect_left_x panel_left_x)))
  (setq right_dist (abs (- base_rect_right_x panel_right_x)))
  
  (cond 
    ((and (< left_dist 200) (< right_dist 200))
     (setq new_rect_center_x base_rect_center_x))
    ((> left_dist right_dist)
     (setq new_rect_center_x (- base_rect_center_x 130)))
    ((> right_dist left_dist)
     (setq new_rect_center_x (+ base_rect_center_x 130)))
    (t
     (setq new_rect_center_x base_rect_center_x))
  )
  
  (setq new_rect_center_y (+ base_rect_top_y 130 (/ new_rect_height 2)))
  (setq new_rect_ll (list (- new_rect_center_x (/ new_rect_width 2)) (- new_rect_center_y (/ new_rect_height 2))))
  (setq new_rect_ur (list (+ new_rect_center_x (/ new_rect_width 2)) (+ new_rect_center_y (/ new_rect_height 2))))
  
  (setq curr_layer (getvar "clayer"))
  (setq curr_color (getvar "cecolor"))
  
  (if (= (tblsearch "layer" "GBDDESCR") nil)
    (command "layer" "n" "GBDDESCR" "c" "7" "GBDDESCR" ""))
  (command "layer" "s" "GBDDESCR" "")
    (setvar "cecolor" "bylayer")
  (command "rectangle" new_rect_ll new_rect_ur)
  
  (setq text_line1 "otwór pod kratkę")
  (setq text_line2 (strcat "Hosi=" (rtos hosi_val 2 4) "m"))
  (setq text_line3 (strcat (rtos base_rect_width 2 0) "x" (rtos base_rect_height 2 0)))
  (setq text_height 40)
  (setq text_spacing (/ new_rect_height 4))
  (setq text_left_margin (+ (car new_rect_ll) 20))
  (setq text_top_y (- (cadr new_rect_ur) 30))
  
  (setvar "cecolor" "0")
  (setvar "textsize" text_height)
  
  (command "text" "j" "tl" (list text_left_margin text_top_y) text_height "0" text_line1)
  (command "text" "j" "tl" (list text_left_margin (- text_top_y text_spacing)) text_height "0" text_line2)
  (command "text" "j" "tl" (list text_left_margin (- text_top_y (* text_spacing 2))) text_height "0" text_line3)
  
  (setq base_rect_center_y (/ (+ (cadr pt1) (cadr pt2)) 2))
  (setq mleader_start_pt (list new_rect_center_x (- new_rect_center_y (/ new_rect_height 2))))
  (setq mleader_end_pt (list base_rect_center_x base_rect_center_y))
  
  (command "mleader" mleader_end_pt mleader_start_pt "")
  
  (setq ent (entlast))
  (if ent
    (progn
      (setq edata (entget ent))
      (setq edata (subst (cons 40 40.0) (assoc 40 edata) edata))
      (setq edata (subst (cons 62 256) (assoc 62 edata) edata))
      (entmod edata)
      (entupd ent)
    )
  )
  
  (if (= (tblsearch "layer" "GBDDIM") nil)
    (command "layer" "n" "GBDDIM" "c" "7" "GBDDIM" ""))
  (command "layer" "s" "GBDDIM" "")
  
  (setq curr_dimstyle (getvar "dimstyle"))
  (if (= (tblsearch "dimstyle" "Katalog_architekt") nil)
    (progn
      (command "_-dimstyle" "_save" "Katalog_architekt" "")
    )
  )
  (command "_-dimstyle" "_restore" "Katalog_architekt")
  
  (setq y_left_dist (abs (- base_rect_left_x panel_left_x)))
  (setq y_right_dist (abs (- base_rect_right_x panel_right_x)))
  
  (setq dim_y_x_pos (if (> y_right_dist y_left_dist) base_rect_right_x base_rect_left_x))
  
  (command "dimlinear" 
           (list dim_y_x_pos panel_bottom_y) 
           (list dim_y_x_pos base_rect_bottom_y) 
           (list (- dim_y_x_pos 0) (/ (+ panel_bottom_y base_rect_bottom_y) 2))
  )
  
  (command "dimlinear" 
           (list dim_y_x_pos base_rect_bottom_y) 
           (list dim_y_x_pos base_rect_top_y) 
           (list (- dim_y_x_pos 0) (/ (+ base_rect_bottom_y base_rect_top_y) 2))
  )
  
  (setq x_dim_y_pos base_rect_top_y)
  
  (command "dimlinear" 
           (list base_rect_left_x x_dim_y_pos) 
           (list base_rect_right_x x_dim_y_pos) 
           (list (/ (+ base_rect_left_x base_rect_right_x) 2) (+ x_dim_y_pos 0))
  )
  
  (setq x_panel_pos (if (> y_right_dist y_left_dist) panel_left_x panel_right_x))
  (setq x_base_pos (if (> y_right_dist y_left_dist) base_rect_left_x base_rect_right_x))
  
  (command "dimlinear" 
           (list x_base_pos x_dim_y_pos) 
           (list x_panel_pos x_dim_y_pos) 
           (list (/ (+ x_base_pos x_panel_pos) 2) (+ x_dim_y_pos 0))
  )
  
  (command "_-dimstyle" "_restore" "Standard")
  (command "layer" "s" curr_layer "")
  (setvar "cecolor" curr_color)
  (setvar "osmode" old_osmode)
  (setvar "cmdecho" 1)
  (princ)
)
(defun c:nowe-rysujPanele ()
  (defun rysuj-pole (ent basePoint offsetX ms)
    (setq state (LM:getdynpropvalue ent "STAN"))
    (setq name (vla-get-EffectiveName ent))
    (setq szer (LM:getdynpropvalue ent "SZEROKOSC"))
    (setq grub (LM:getdynpropvalue ent "GRUBOSC"))
    (setq wys (atof (LM:vl-getattributevalue ent "WYSOKOSC")))
    (setq pnr (LM:vl-getattributevalue ent "OZNACZENIE"))
    (setq wysokoscKratki (atof (LM:vl-getattributevalue ent "WYSOKOSC_KRATKI")))
    (setq wysokoscOsi (atof (LM:vl-getattributevalue ent "WYSOKOSC_OSI")))
    (setq StretchRev (atof (LM:vl-getattributevalue ent "OTWOR_SZEROKOSC")))
    (setq LenRev (LM:getdynpropvalue ent "OTWOR_POZYCJA_POZIOM"))
    (setq FlipPoziom (LM:getdynpropvalue ent "LUSTRO_POZIOM"))
    (setq FlipRev (LM:getdynpropvalue ent "OTWOR_LUSTRO"))
    (setq p1_temp (list (+ (car basePoint) offsetX) (cadr basePoint)))
    (setq p2_temp (list (+ (car p1_temp) szer) (cadr p1_temp)))
    (setq p1 p1_temp)
    (setq p2 p2_temp)
    (setq layer (if (= grub 50) "GBD panele" "GBD panele ppoż"))
    (if (is-podwalina ent)
    (progn
      (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 8 "GBD blacha") (cons 100 "AcDbPolyline")
                      (cons 90 4) (cons 70 1) (cons 10 p1_temp) (cons 10 p2_temp)
                      (cons 10 (list (car p2_temp) (+ (cadr p2_temp) 80))) (cons 10 (list (car p1_temp) (+ (cadr p1_temp) 80)))))
      (setq p1_temp (list (car p1_temp) (+ (cadr p1_temp) 80)))
      (setq p2_temp (list (car p2_temp) (+ (cadr p2_temp) 80)))
      (setq p3_temp (list (car p2_temp) (+ (cadr p2_temp) wys)))
      (setq p4_temp (list (car p1_temp) (+ (cadr p1_temp) wys)))
      (setq p3 p3_temp)
      (setq p4 p4_temp)
      (setq p3_temp (list (car p3_temp) (- (cadr p3_temp) 80)))
      (setq p4_temp (list (car p4_temp) (- (cadr p4_temp) 80)))
    )
    (progn
      (setq p3_temp (list (car p2_temp) (+ (cadr p2_temp) wys)))
      (setq p4_temp (list (car p1_temp) (+ (cadr p1_temp) wys)))
      (setq p3 p3_temp)
      (setq p4 p4_temp)
    )
    )
    (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 8 layer) (cons 100 "AcDbPolyline")
                  (cons 90 4) (cons 70 1) (cons 10 p1_temp) (cons 10 p2_temp) (cons 10 p3_temp) (cons 10 p4_temp)))
    
    (setq szer2 (* StretchRev 2))
    (setq przesun (- LenRev 1230))
    (if (or 
          (and (eq FlipPoziom 1) (eq FlipRev 0))
          (and (eq FlipPoziom 0) (eq FlipRev 1))
        ) (setq przesun (- przesun)))
    (setq xCenter (+ (car p1) (/ szer 2)))
    (setq x1_2 (+ xCenter przesun (- (/ szer2 2))))
    (setq x2_2 (+ x1_2 szer2))
    (setq y1_2 (+ (cadr p1) (- wysokoscOsi (/ wysokoscKratki 2))))
    (setq y2_2 (+ y1_2 wysokoscKratki))
    (setq p1_2 (list x1_2 y1_2))
    (setq p2_2 (list x2_2 y1_2))
    (setq p3_2 (list x2_2 y2_2))
    (setq p4_2 (list x1_2 y2_2))
    (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 8 layer) (cons 100 "AcDbPolyline")
                  (cons 90 4) (cons 70 1) (cons 10 p1_2) (cons 10 p2_2) (cons 10 p3_2) (cons 10 p4_2)))
    (setq blkInsertPt (list (+ (car basePoint) offsetX) (- (cadr basePoint) 300) 0))
    (setq blkRef (vla-InsertBlock ms (vlax-3D-point blkInsertPt) name 1.0 1.0 1.0 0.0))
    (vla-put-Layer blkRef layer)
    (LM:setdynpropvalue blkRef "SZEROKOSC" (fix szer))
    (LM:vl-setattributevalue blkRef "WYSOKOSC" (rtos wys))
    (LM:vl-setattributevalue blkRef "OZNACZENIE" pnr)
    (LM:vl-setattributevalue blkRef "WYSOKOSC_KRATKI" (rtos wysokoscKratki))
    (LM:vl-setattributevalue blkRef "WYSOKOSC_OSI" (rtos wysokoscOsi))
    (LM:setdynpropvalue blkRef "STAN" state)
    (LM:setdynpropvalue blkRef "OTWOR_SZEROKOSC" (rtos StretchRev))
    (LM:setdynpropvalue blkRef "OTWOR_POZYCJA_POZIOM" (fix LenRev))
    (LM:setdynpropvalue blkRef "OTWOR_LUSTRO" (fix FlipRev))
    (LM:setdynpropvalue blkRef "LUSTRO_POZIOM" (fix FlipPoziom))
    (setq dyn-props (vlax-invoke blkRef 'GetDynamicBlockProperties))
    (if (= FlipRev 1)
      (LM:setdynpropvalue blkRef "OTWOR_ROTACJA" pi)
      (LM:setdynpropvalue blkRef "OTWOR_ROTACJA" 0))
    (setq offsetX (+ offsetX szer 200))
    offsetX
  )

  (defun sortuj-panele (lista-paneli)
    (setq posortowane '()  panele-60 '()  panele-50 '())
    (foreach panel lista-paneli
      (setq ent (car panel))
      (if (= (is-50 ent) 50)
        (setq panele-50 (cons panel panele-50))
        (setq panele-60 (cons panel panele-60))
      )
    )
    (setq panele-60 (vl-sort panele-60 
      (function (lambda (a b)
        (setq ent-a (car a))
        (setq ent-b (car b))
        (setq wys-a (atof (LM:vl-getattributevalue ent-a "PWYS")))
        (setq wys-b (atof (LM:vl-getattributevalue ent-b "PWYS")))
        (setq szer-a (atof (LM:vl-getattributevalue ent-a "PSZER")))
        (setq szer-b (atof (LM:vl-getattributevalue ent-b "PSZER")))
        
        (cond
          ((> wys-a wys-b) T)
          ((< wys-a wys-b) nil)
          ((> szer-a szer-b) T)
          (T nil)
        )
      ))
    ))
    (setq panele-50 (vl-sort panele-50 
      (function (lambda (a b)
        (setq ent-a (car a))
        (setq ent-b (car b))
        (setq wys-a (atof (LM:vl-getattributevalue ent-a "PWYS")))
        (setq wys-b (atof (LM:vl-getattributevalue ent-b "PWYS")))
        (setq szer-a (atof (LM:vl-getattributevalue ent-a "PSZER")))
        (setq szer-b (atof (LM:vl-getattributevalue ent-b "PSZER")))
        
        (cond
          ((> wys-a wys-b) T)
          ((< wys-a wys-b) nil)
          ((> szer-a szer-b) T)
          (T nil)
        )
      ))
    ))
    (append panele-60 panele-50)
  )

  (if ***PANELE-NS***
    (progn
      (setq basePoint (getpoint "\nWskaż punkt bazowy: "))
      (setq offsetX 0  i 0)
      (setq ms (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-Acad-Object))))
      
      (setq panele-o '())
      (foreach panel-ns-pair ***PANELE-NS***
        (setq panel-ent (car panel-ns-pair))
        (setq ns-list (cdr panel-ns-pair))
        (setq ma-tag-o nil)
        (foreach ns-item ns-list
          (setq ns-tag (caddr ns-item))
          (if (= ns-tag "O")
            (setq ma-tag-o T)
          )
        )
        (if ma-tag-o
          (setq panele-o (cons (list panel-ent) panele-o))
        )
      )
      (setq posortowane-panele (sortuj-panele panele-o))
      
      (while (< i (length posortowane-panele))
        (setq ent (car (nth i posortowane-panele))) 
        (if ent (progn
          (setq offsetX (rysuj-pole ent basePoint offsetX ms))
          (hosi p4_2 p2_2 p4 p2)
        ))
        (setq i (1+ i))
      )
    )
  )
  (princ)
)



;; —————————TECH1->TECH2—————————
(defun c:konwercja-paneli ()
  (setq ms (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-Acad-Object))))
  (setq stare-bloki '())
  
  (foreach blk-data (get-blocks '("GBD PANEL" "DRZWI ALU") T)
    (setq blk (car blk-data)
          wys (LM:vl-getattributevalue blk "PWYS")
          szer (LM:vl-getattributevalue blk "PSZER")
          nazwa (vla-get-EffectiveName blk)
          grub (if (vl-string-search "6" nazwa) 60 50)
          ang (LM:getdynpropvalue blk "Ang")
          aa-x (LM:getdynpropvalue blk "AA X")
          aa-y (LM:getdynpropvalue blk "AA Y")
          bb-x (LM:getdynpropvalue blk "BB X")
          bb-y (LM:getdynpropvalue blk "BB Y")
          srodek (vlax-get blk 'InsertionPoint)
          flip-poziom (LM:getdynpropvalue blk "FlipPoziom")
          flip-pion (LM:getdynpropvalue blk "FlipPion")
          stan (LM:getdynpropvalue blk "STAN")
          stan (vl-some '(lambda (tag) (LM:getdynpropvalue blk tag)) 
                   '("STAN" "Visibility1"))
          szer-1 (vl-some '(lambda (tag) (LM:getdynpropvalue blk tag)) 
                   '("Distance1" "rozpiętość skrzydła"))
          szer-3 (LM:getdynpropvalue blk "Distance3")
    )
    (setq nowy-blk (vla-InsertBlock ms (vlax-3D-point srodek) 
                                (if (LM:vl-getattributevalue blk "Distance1") "GBD drzwi" "GBD panel") 
                                1.0 1.0 1.0 0.0))
    
    (LM:setdynpropvalue nowy-blk "SZEROKOSC" (atof szer))
    (LM:setdynpropvalue nowy-blk "GRUBOSC" grub)
    (LM:vl-setattributevalue nowy-blk "WYSOKOSC" wys)
    (LM:setdynpropvalue nowy-blk "LUSTRO_POZIOM" flip-poziom)
    (LM:setdynpropvalue nowy-blk "LUSTRO_PION" flip-pion)
    (LM:setdynpropvalue nowy-blk "ROTACJA" ang)
    (vla-Update nowy-blk)
    (LM:setdynpropvalue nowy-blk "AA X" aa-x)
    (LM:setdynpropvalue nowy-blk "AA Y" aa-y)
    (LM:setdynpropvalue nowy-blk "BB X" bb-x)
    (LM:setdynpropvalue nowy-blk "BB Y" bb-y)
    (LM:setdynpropvalue nowy-blk "widoczność peszli" stan)
    
    ; Sprawdzenie i korekcja współrzędnych
    (setq nowe-aa-x (LM:getdynpropvalue nowy-blk "AA X")
          nowe-aa-y (LM:getdynpropvalue nowy-blk "AA Y")
          nowe-bb-x (LM:getdynpropvalue nowy-blk "BB X")
          nowe-bb-y (LM:getdynpropvalue nowy-blk "BB Y"))
    
    (if (and (equal bb-x nowe-bb-x 0.001) (equal bb-y nowe-bb-y 0.001)
             (not (and (equal aa-x nowe-aa-x 0.001) (equal aa-y nowe-aa-y 0.001))))
      (progn
        (LM:setdynpropvalue nowy-blk "AA X" bb-x)
        (LM:setdynpropvalue nowy-blk "AA Y" bb-y)
        (LM:setdynpropvalue nowy-blk "BB X" aa-x)
        (LM:setdynpropvalue nowy-blk "BB Y" aa-y)
      )
    )
    
    (setq stare-bloki (cons blk stare-bloki))
  )
  
  ; (foreach stary stare-bloki (vla-delete stary))
  (princ "\nKonwersja zakończona.")
)


;; —————————CZY PUNKT W OBSZARZE—————————
(defun point-in-room (boundary points / polygon-pts)
  (setq polygon-pts 
    (if (= (type (car boundary)) 'ENAME)
      (mapcar '(lambda (line) 
        (list (vlax-curve-getStartPoint line) (vlax-curve-getEndPoint line))) boundary)
      boundary))
  (mapcar '(lambda (pt)
    (apply '+ (mapcar '(lambda (seg / x1 y1 x2 y2 px py)
      (setq x1 (car (car seg)) y1 (cadr (car seg))
            x2 (car (cadr seg)) y2 (cadr (cadr seg))
            px (car pt) py (cadr pt))
      (if (and (< y1 py y2) (< px (+ x1 (* (/ (- py y1) (- y2 y1)) (- x2 x1))))) 1 0)
    ) polygon-pts))) (if (listp (car points)) points (list points)))
)



;; —————————PESZLE—————————
(defun c:peszlenowe (/ panele blk len lenrev stretchrev stan pnr stan-type warunekP warunekL result)
 (setq panele (get-blocks '("GBD PANEL") T))
 (foreach panel-item panele
   (setq blk (car panel-item)
         len (LM:getdynpropvalue blk "SZEROKOSC")
         lenrev (LM:getdynpropvalue blk "OTWOR_POZYCJA_POZIOM")
         stretchrev (LM:vl-getattributevalue blk "OTWOR_SZEROKOSC")
         stan (LM:getdynpropvalue blk "STAN")
         pnr (LM:vl-getattributevalue blk "OZNACZENIE")
         lustro-poziom (LM:getdynpropvalue blk "LUSTRO_POZIOM")
         stan-type (wcmatch (strcase stan) "*KRATKA*"))
   
   (setq result
     (if stan-type
       (progn
         (setq warunekP (> (- (+ (/ len 2.0) (- lenrev 1230)) stretchrev) 280)
               warunekL (< (+ (+ (/ len 2.0) (- lenrev 1230)) stretchrev) (- len 280)))
        (cond ((and warunekP warunekL)
              (cond ((and (>= len 700) (<= len 1230) (not (wcmatch pnr "*EI30*"))) "kratka 2 peszle")
                    ((and (>= len 700) (<= len 1230) (wcmatch pnr "*EI30*")) "kratka 2 peszle ei")
                    ((and (>= len 200) (<= len 690) (not (wcmatch pnr "*EI30*"))) "kratka 1 peszel L")
                    ((and (>= len 200) (<= len 690) (wcmatch pnr "*EI30*")) "kratka 1 peszel L ei")
                    ((and (>= len 50) (<= len 190)) "kratka")))
              
              ((and (not warunekP) warunekL)
              (cond ((and (>= len 200) (<= len 1230) (not (wcmatch pnr "*EI30*"))) "kratka 1 peszel L")
                    ((and (>= len 200) (<= len 1230) (wcmatch pnr "*EI30*")) "kratka 1 peszel L ei")
                    ((and (>= len 50) (<= len 190)) "kratka")))
              
              ((and warunekP (not warunekL))
              (cond ((and (>= len 200) (<= len 1230) (not (wcmatch pnr "*EI30*"))) "kratka 1 peszel P")
                    ((and (>= len 200) (<= len 1230) (wcmatch pnr "*EI30*")) "kratka 1 peszel P ei")
                    ((and (>= len 50) (<= len 190)) "kratka")))
              
              ((and (not warunekP) (not warunekL))
              "kratka")))
       
       (cond ((and (>= len 700) (<= len 1230) (not (wcmatch pnr "*EI30*"))) "2 peszle")
             ((and (>= len 700) (<= len 1230) (wcmatch pnr "*EI30*")) "2 peszle ei")
             ((and (>= len 400) (<= len 690) (not (wcmatch pnr "*EI30*"))) "1 peszel rozciągnięty")
             ((and (>= len 400) (<= len 690) (wcmatch pnr "*EI30*")) "1 peszel rozciągnięty ei")
             ((and (>= len 200) (<= len 390)) "1 peszel wyśrodkowany")
             ((and (>= len 50) (<= len 190)) "brak peszli"))))
   
   (LM:setdynpropvalue blk "STAN" result))
 
 (princ)
)



(defun c:sum-len-profil-sufit ()
  (setq ss (ssget)
        total 0)
  (if ss(progn
        (repeat (sslength ss)
        (setq blk (vlax-ename->vla-object (ssname ss 0))
              len (LM:getdynpropvalue blk "len ww"))
          (if len (setq total (+ total len)))
          (ssdel (ssname ss 0) ss))
        (princ (strcat "\nSuma len ww: " (rtos total)))))(princ)
)
