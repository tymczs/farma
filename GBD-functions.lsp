(defun hosi (pt1 pt2 pt3 pt4)
  (defun polacz-linie (pt-dol pt-gora)
    (setvar "cmdecho" 0)
    
    ;; Zapisz obecne ustawienia
    (setq old_osmode (getvar "osmode"))
    (setvar "osmode" 0)
    (setq curr_layer (getvar "clayer"))
    (setq curr_color (getvar "cecolor"))
    
    ;; Utwórz warstwę "GBD peszle" jeśli nie istnieje
    (if (= (tblsearch "layer" "GBD peszle") nil)
      (command "layer" "n" "GBD peszle" "c" "7" "GBD peszle" ""))
    
    ;; Przełącz na warstwę "GBD peszle"
    (command "layer" "s" "GBD peszle" "")
    (setvar "cecolor" "bylayer")
    
    ;; Pobierz współrzędne x z punktów
    (setq x-pos (car pt-dol))
    (setq y-dol (cadr pt-dol))
    (setq y-gora (cadr pt-gora))
    
    ;; Oblicz punkty dla linii przesuniętych o 13 w prawo i w lewo
    (setq pt-dol-prawo (list (+ x-pos 13) y-dol))
    (setq pt-gora-prawo (list (+ x-pos 13) y-gora))
    (setq pt-dol-lewo (list (- x-pos 13) y-dol))
    (setq pt-gora-lewo (list (- x-pos 13) y-gora))
    
    ;; Narysuj linię prawą
    (command "line" pt-dol-prawo pt-gora-prawo "")
    
    ;; Narysuj linię lewą
    (command "line" pt-dol-lewo pt-gora-lewo "")
    
    ;; Przywróć pierwotne ustawienia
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
(defun c:rysujPanelestare ()
  (defun rysuj-pole (ent basePoint offsetX ms)
    (setq state (get-parameter-value ent "STAN"))
    (setq name (vla-get-EffectiveName ent))
    (if (and (or (= name "GBD panel 50") (= name "GBD panel 60")))
      (progn
        (setq **is-block-correct** "T")
        (setq szer (get-parameter-value ent "SZEROKOSC_PANELA"))
        (setq wys (atof (get-attribute-value ent "WYSOKOSC_PANELA")))
        (setq pnr (get-attribute-value ent "PNR"))
        (setq wysokoscKratki (atof (get-attribute-value ent "WYSOKOSC_KRATKI")))
        (setq wysokoscOsi (atof (get-attribute-value ent "WYSOKOSC_OSI")))
        (setq StretchRev (get-parameter-value ent "OTWOR_SZEROKOSC__POLOWA"))
        (setq LenRev (get-parameter-value ent "OTWOR_POZYCJA_POZIOM"))
        (setq FlipPoziom (get-parameter-value ent "LUSTRO_POZIOM"))
        (setq FlipRev (get-parameter-value ent "OTWOR_LUSTRO"))
        (setq p1 (list (+ (car basePoint) offsetX) (cadr basePoint)))
        (setq p2 (list (+ (car p1) szer) (cadr p1)))
        (setq p3 (list (car p2) (+ (cadr p2) wys)))
        (setq p4 (list (car p1) (+ (cadr p1) wys)))
        (setq layer (if (= name "GBD panel 50") "GBD panele" "GBD panele ppoż"))
        (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 8 layer) (cons 100 "AcDbPolyline")
                      (cons 90 4) (cons 70 1) (cons 10 p1) (cons 10 p2) (cons 10 p3) (cons 10 p4)))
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
        (set-parameter-value blkRef "SZEROKOSC_PANELA" szer)
        (set-attribute-value blkRef "WYSOKOSC_PANELA" wys)
        (set-attribute-value blkRef "PNR" pnr)
        (set-attribute-value blkRef "WYSOKOSC_KRATKI" (rtos wysokoscKratki))
        (set-attribute-value blkRef "WYSOKOSC_OSI" (rtos wysokoscOsi))
        (set-parameter-value blkRef "STAN" state)
        (set-parameter-value blkRef "OTWOR_SZEROKOSC__POLOWA" StretchRev)
        (set-parameter-value blkRef "OTWOR_POZYCJA_POZIOM" LenRev)
        (LM:setdynpropvalue blkRef "OTWOR_LUSTRO" FlipRev)
        (LM:setdynpropvalue blkRef "LUSTRO_POZIOM" FlipPoziom)
        (setq dyn-props (vlax-invoke blkRef 'GetDynamicBlockProperties))
        (if (= FlipRev 1)
          (set-parameter-value blkRef "OTWOR_ROTACJA" pi)
          (set-parameter-value blkRef "OTWOR_ROTACJA" 0))
        (setq offsetX(+ offsetX szer 200))(setq offsetX-copy offsetX)
      )(setq **is-block-correct** "F")
    )
  )

  ;; Funkcja sortowania paneli
  (defun sortuj-panele (lista-paneli)
    (setq posortowane '())
    (setq panele-60 '())
    (setq panele-50 '())
    
    ;; Rozdziel panele na typy 60 i 50
    (foreach panel lista-paneli
      (setq ent (car panel))
      (setq name (vla-get-EffectiveName ent))
      (if (= name "GBD panel 60")
        (setq panele-60 (cons panel panele-60))
        (if (= name "GBD panel 50")
          (setq panele-50 (cons panel panele-50))
        )
      )
    )
    (setq panele-60 (vl-sort panele-60 
      (function (lambda (a b)
        (setq ent-a (car a))
        (setq ent-b (car b))
        (setq wys-a (atof (get-attribute-value ent-a "PWYS")))
        (setq wys-b (atof (get-attribute-value ent-b "PWYS")))
        (setq szer-a (atof (get-attribute-value ent-a "PSZER")))
        (setq szer-b (atof (get-attribute-value ent-b "PSZER")))
        
        (cond
          ((> wys-a wys-b) T)  ; wyższy panel ma pierwszeństwo
          ((< wys-a wys-b) nil)
          ((> szer-a szer-b) T) ; przy tej samej wysokości, szerszy ma pierwszeństwo
          (T nil)
        )
      ))
    ))
    (setq panele-50 (vl-sort panele-50 
      (function (lambda (a b)
        (setq ent-a (car a))
        (setq ent-b (car b))
        (setq wys-a (atof (get-attribute-value ent-a "PWYS")))
        (setq wys-b (atof (get-attribute-value ent-b "PWYS")))
        (setq szer-a (atof (get-attribute-value ent-a "PSZER")))
        (setq szer-b (atof (get-attribute-value ent-b "PSZER")))
        
        (cond
          ((> wys-a wys-b) T)  ; wyższy panel ma pierwszeństwo
          ((< wys-a wys-b) nil)
          ((> szer-a szer-b) T) ; przy tej samej wysokości, szerszy ma pierwszeństwo
          (T nil)
        )
      ))
    ))
    (append panele-60 panele-50)
  )

  (if sspaneleotwor
    (progn
      (setq basePoint (getpoint "\nWskaż punkt bazowy: "))
      (setq offsetX 0)(setq offsetX-copy 0)
      (setq i 0)
      (setq doc (vla-get-ActiveDocument (vlax-get-Acad-Object)))
      (setq ms (vla-get-ModelSpace doc))
      
      ;; Sortuj panele przed rysowaniem
      (setq posortowane-panele (sortuj-panele sspaneleotwor))
      
      (while (< i (length posortowane-panele))
        (setq ent (car (nth i posortowane-panele))) 
        (if ent (progn
          (setq offsetX (rysuj-pole ent basePoint offsetX ms))
          (if (eq **is-block-correct** "T")
            (hosi p4_2 p2_2 p4 p2)
            (progn(setq offsetX offsetX-copy))
          )
        ))
        (setq i (1+ i))
      )
    )
  )
  (princ)
)


















(defun panel-rozszerzenie (text)
  (cond
    ((or (= text "kratka") (= text "drzwiczki rewizyjne")) "O")
    ((= text "peszel dodatkowy") "P")
    ((= text "przylacze wodne") "K")
    ((= text "wzmocnienie") "W")
    (t nil)
  )
)
(defun get-panele-otwor (/ ss i result panele ent name center center-list aa-bb)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (setq i 0 sspaneleotwor '())
  (setq panele (list "GBD panel 50" "GBD panel 60"))
  (setq states (list "kratka" "drzwiczki rewizyjne"))
  (if ss 
    (progn
      (while (< i (sslength ss))
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (setq name (vla-get-EffectiveName ent))
        (setq state (get-parameter-value ent "STAN"))
        (defun contains-any (str lst)
          (vl-some '(lambda (x) (vl-string-search x str)) lst))

        (if (and (member name panele) (contains-any state states))
          (progn
            (setq center (vla-get-InsertionPoint ent))
            (setq center-list (vlax-safearray->list (vlax-variant-value center)))
            (setq aa-bb (list 
                          (get-parameter-value ent "AA X")
                          (get-parameter-value ent "AA Y")
                          (get-parameter-value ent "BB X")
                          (get-parameter-value ent "BB Y")))
            (defun find-matching-string (str lst)
              (vl-some '(lambda (x) (if (vl-string-search x str) x nil)) lst))
            (setq found-string (find-matching-string state states))
            (setq result (cons (list ent center-list aa-bb name (panel-rozszerzenie found-string)) result))
          )
        )
        (setq i (1+ i))
      )
      (setq sspaneleotwor (reverse result))
    )
    (setq sspaneleotwor nil)
  )
  sspaneleotwor(princ)
)
(defun get-NS (/ ss i result ns-name ent name center center-list pos)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (setq i 0 result '())
  (setq ns-name (list "peszel dodatkowy" "przylacze wodne" "wzmocnienie"))
  (if ss
    (progn
      (while (< i (sslength ss))
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (setq name (vla-get-EffectiveName ent))
        (if (member name ns-name)
            (progn
              (setq center (vla-get-InsertionPoint ent))
              (setq center-list (vlax-safearray->list (vlax-variant-value center)))
              (setq pos (list
                          (get-parameter-value ent "Pos X")                          
                          (get-parameter-value ent "Pos Y")))
              (setq result (cons (list ent center-list (panel-rozszerzenie name) pos) result))
            )
        )
        (setq i (1+ i))
      )
      (setq ssns (reverse result))
    )
    (setq ssns nil)
  )
  (princ)
)
(defun get-panele (/ ss i result panele ent name center center-list aa-bb)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (setq i 0 sspanele '())
  (setq panele (list "GBD panel 50" "GBD panel 60"))
  (if ss 
    (progn
      (while (< i (sslength ss))
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (setq name (vla-get-EffectiveName ent))
        (if (member name panele)
          (progn
            (setq center (vla-get-InsertionPoint ent))
            (setq center-list (vlax-safearray->list (vlax-variant-value center)))
            (setq aa-bb (list 
                          (get-parameter-value ent "AA X")
                          (get-parameter-value ent "AA Y")
                          (get-parameter-value ent "BB X")
                          (get-parameter-value ent "BB Y")))
            (setq result (cons (list ent center-list aa-bb name) result))
          )
        )
        (setq i (1+ i))
      )
      (setq sspanele (reverse result))
    )
    (setq sspanele nil)
  )
  sspanele(princ)
)

(defun check-ns-in-panels (/ panel-item panel-ent panel-coords aa-bb border ns-item ns-point found)
  (setq sspanelens '())
  (foreach panel-item sspanele
    (setq panel-ent (car panel-item))
    (setq panel-coords (cadr panel-item))
    (setq aa-bb (caddr panel-item))
    (setq border (list 
                   (list (+ (car panel-coords) (car aa-bb)) (+ (cadr panel-coords) (cadr aa-bb)))
                   (list (+ (car panel-coords) (caddr aa-bb)) (+ (cadr panel-coords) (cadr aa-bb)))
                   (list (+ (car panel-coords) (caddr aa-bb)) (+ (cadr panel-coords) (cadddr aa-bb)))
                   (list (+ (car panel-coords) (car aa-bb)) (+ (cadr panel-coords) (cadddr aa-bb)))))
    
    (foreach ns-item ssns
      
      (setq ns-point (list (+ (car (cadr ns-item)) (car (cadddr ns-item))) 
                      (+ (cadr (cadr ns-item)) (cadr (cadddr ns-item)))))
      
      (if (point-in-polygon ns-point border) (progn
          (setq sspanelens (cons (list panel-ent (caddr ns-item)) sspanelens))
        )
      )
    )
  )
  (foreach item sspaneleotwor
    (setq sspanelens (cons (list (car item)(nth 4 item)) sspanelens))
  )
  (princ)
)

(defun get-ramki ()
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (setq i 0 ssramki '())
  (if ss
    (while (< i (sslength ss))
      (setq ent (vlax-ename->vla-object (ssname ss i)))
      (setq name (vla-get-EffectiveName ent))
      (setq state (get-parameter-value ent "STAN"))
      (if (= name "GBD panel RAMKA")
          (setq ssramki (cons ent ssramki))
      )
      (setq i (1+ i))
    )
  )
  ssramki(princ)
)

(defun set-pnr (/ ent pnr letter index letter-counts base-pnr used-indices panel-item)
 (setq letter-counts '())
 (foreach panel-item sspanelens
   (setq ent (car panel-item))
   (setq letter (cadr panel-item))
   (setq pnr (get-attribute-value ent "PNR"))
   (if (assoc letter letter-counts)
     (progn
       (setq used-indices (cdr (assoc letter letter-counts)))
       (setq index 1)
       (while (member index used-indices)
         (setq index (1+ index))
       )
       (setq letter-counts (subst (cons letter (append used-indices (list index))) 
                                  (assoc letter letter-counts) letter-counts))
     )
     (progn
       (setq index 1)
       (setq letter-counts (cons (cons letter (list index)) letter-counts))
     )
   )
   (set-attribute-value ent "PNR" (strcat pnr "/" letter (itoa index)))
 )
)

; PRZECHWYTYWANIE NADSTAWEK
(defun c:zz ( / entI entIpos entP posP dx dy pnr )
  (foreach entI ssramki
    (setq entIpos (vlax-get entI 'InsertionPoint))

    (foreach entP sspanele
      (setq posP (vlax-get entP 'InsertionPoint))
      (setq dx (- (car entIpos) (car posP)))
      (setq dy (- (cadr entIpos) (cadr posP)))

      (if (and (or (<= (abs dx) 10) (<= (abs (- dx 200)) 10) (<= (abs (+ dx 200)) 10))
               (or (<= (abs dy) 10) (<= (abs (- dy 200)) 10) (<= (abs (+ dy 200)) 10)))
        (progn
          (setq pnr (get-attribute-value entP "PNR")
                pszer (get-attribute-value entP "PSZER"))
          (set-attribute-value entI "PNR" pnr)
          (set-attribute-value entI "PSZER" pszer)
        )
      )
    )
  )
  (princ)
)



























;suma długości paneli do obliczenia potrzebnej podwaliny
(defun c:SumLen ( / sel i ent val total)
  (setq sel (ssget "_I")) ; pobierz aktualnie zaznaczone obiekty
  (setq total 0.0)

  (if sel
    (progn
      (setq i 0)
      (while (< i (sslength sel))
        (setq ent (vlax-ename->vla-object (ssname sel i)))
        (setq val (get-parameter-value ent "SZEROKOSC_PANELA"))
        (if val
          (setq total (+ total val))
        )
        (setq i (1+ i))
      )
      (princ (strcat "\nSuma wartości parametru \"SZEROKOSC_PANELA\": " (rtos total 2 2)))
    )
    (princ "\nBrak zaznaczonych obiektów.")
  )
  (princ)
)
(defun c:sumpl ()
  (setq ss (ssget "_I"))
  (if ss
    (progn
      (setq total-length 0.0
            count 0)
      (repeat (sslength ss)
        (setq ent (ssname ss count)
              obj (vlax-ename->vla-object ent))
        (if (or (eq "AcDbPolyline" (vla-get-objectname obj))
                (eq "AcDb2dPolyline" (vla-get-objectname obj))
                (eq "AcDb3dPolyline" (vla-get-objectname obj)))
          (setq total-length (+ total-length (vla-get-length obj)))
        )
        (setq count (1+ count))
      )
      (princ (strcat "\nCałkowita długość polylines: " (rtos total-length 2 2) " mm"))
    )
    (princ "\nBrak zaznaczenia")
  )
  (princ)
)
(defun c:sumlensufit ()
  (setq ss (ssget "_I"))
  (if ss
    (progn
      (setq total-len-ww 0.0
            count 0)
      (repeat (sslength ss)
        (setq ent (ssname ss count)
              obj (vlax-ename->vla-object ent)
              len-ww (LM:getdynpropvalue obj "len ww"))
        (if len-ww
          (setq total-len-ww (+ total-len-ww len-ww))
        )
        (setq count (1+ count))
      )
      (setq total-meters (/ total-len-ww 1000.0))
      (princ (strcat "\nCałkowita długość 'len ww': " (rtos total-meters 2 2) " m"))
    )
    (princ "\nBrak zaznaczenia")
  )
  (princ)
)















;zamien na pożądaną warstwe
(defun c:ll (/ name layers layer found)
  (setq name (getstring T "\nEnter layer name: "))
  (setq layers (vla-get-layers (vla-get-activedocument (vlax-get-acad-object))))
  (setq layer (vl-catch-all-apply 'vla-item (list layers name)))
  (if (vl-catch-all-error-p layer)
    (progn
      (vlax-for w layers
        (if (and (not found) (vl-string-search (strcase name) (strcase (vla-get-name w))))
          (setq found w)
        )
      )
      (if found
        (vla-put-activelayer (vla-get-activedocument (vlax-get-acad-object)) found)
      )
    )
    (vla-put-activelayer (vla-get-activedocument (vlax-get-acad-object)) layer)
  )
  (princ)
)

;SPRAWDZIĆ CZY NIE MA GDZIEŚ PRZYPADKOWO NAŁOŻONEJ WARSTWY GBDROOM 
(defun c:gbdroom ()
  (setq layer (ssget "X" '((8 . "GBD-ZAKRES"))))
  (if layer (progn
    (sssetfirst nil layer)
    (command "_ISOLATEOBJECTS"))
    (princ "nie ma GBDROOM")
  )(princ)
)

;OBLICZYĆ ŁĄCZNĄ POWIERZCHNIE OPRACOWYWANYCH POKOI
(defun c:room-powierzchnia ()
  (setq layer (ssget "X" '((8 . "GBD Obrys pomieszczeń"))))
  (if layer
    (progn
      (setq totalArea 0.0
            count 0
            i 0)
      (while (< i (sslength layer))
        (setq ent (ssname layer i))
        (setq obj (vlax-ename->vla-object ent))
        (if (= (vla-get-ObjectName obj) "AcDbPolyline")
          (progn
            (if (/= (vla-get-Closed obj) :vlax-true)
              (vla-put-Closed obj :vlax-true)
            )
            (setq area_mm2 (vla-get-Area obj))
            (setq totalArea (+ totalArea (/ area_mm2 1000000.0)))
            (setq count (1+ count))
          )
        )
        (setq i (1+ i))
      )
      (princ (strcat "\nZnaleziono " (itoa count) " polilinii (zamkniętych)."))
      (princ (strcat "\nŁączna powierzchnia: " (rtos totalArea 2 2) " m²"))
    )
    (princ "\nNie znaleziono obiektów na warstwie \"GBD Obrys pomieszczeń\".")
  )
  (princ)
)

;numeruje rastery sufitowe
(defun c:sortceiling (/ doc space ent all-items global-counter main-number-map item width height area insert-pt new-block block-obj type-counts)
  
  (defun is-rectangle (ent / obj vertices p1 p2 p3 p4 d1 d2 d3 d4)
    (setq obj (vlax-ename->vla-object ent)
          vertices (vlax-safearray->list (vlax-variant-value (vla-get-coordinates obj))))
    (if (= (/ (length vertices) 2) 4)
      (progn
        (setq p1 (list (nth 0 vertices) (nth 1 vertices))
              p2 (list (nth 2 vertices) (nth 3 vertices))
              p3 (list (nth 4 vertices) (nth 5 vertices))
              p4 (list (nth 6 vertices) (nth 7 vertices))
              d1 (distance p1 p2)
              d2 (distance p2 p3)
              d3 (distance p3 p4)
              d4 (distance p4 p1))
        (and (equal d1 d3 0.001) (equal d2 d4 0.001))
      )
    )
  )

  (defun get-rect-dims (ent / obj vertices p1 p2 p3 dim1 dim2)
    (setq obj (vlax-ename->vla-object ent)
          vertices (vlax-safearray->list (vlax-variant-value (vla-get-coordinates obj)))
          p1 (list (nth 0 vertices) (nth 1 vertices))
          p2 (list (nth 2 vertices) (nth 3 vertices))
          p3 (list (nth 4 vertices) (nth 5 vertices))
          dim1 (distance p1 p2)
          dim2 (distance p2 p3))
    
    (if (> (abs (- (car p2) (car p1))) (abs (- (cadr p2) (cadr p1))))
      (list dim1 dim2)
      (list dim2 dim1)
    )
  )

  (defun get-shape-dims (ent / obj minpt maxpt width height)
    (setq obj (vlax-ename->vla-object ent))
    (vla-getboundingbox obj 'minpt 'maxpt)
    (setq minpt (vlax-safearray->list minpt)
          maxpt (vlax-safearray->list maxpt)
          width (- (car maxpt) (car minpt))
          height (- (cadr maxpt) (cadr minpt)))
    (list width height)
  )
  
  (defun compare-items (item1 item2 / area1 area2 max1 max2)
    (setq area1 (nth 3 item1)
          area2 (nth 3 item2)
          max1 (max (nth 1 item1) (nth 2 item1))
          max2 (max (nth 1 item2) (nth 2 item2)))
    (cond
      ((> area1 area2) T)
      ((< area1 area2) nil)
      ((= area1 area2) (> max1 max2))
      (T nil)
    )
  )

  ;; Poprawiona funkcja same-dimensions z większą tolerancją
  (defun same-dimensions (item1 item2 / w1 h1 w2 h2)
    (setq w1 (nth 1 item1) h1 (nth 2 item1) 
          w2 (nth 1 item2) h2 (nth 2 item2))
    ;; Sprawdź czy wymiary są identyczne (z tolerancją 1.0) lub obrócone
    (or (and (equal w1 w2 1.0) (equal h1 h2 1.0))
        (and (equal w1 h2 1.0) (equal h1 w2 1.0)))
  )

  ;; Nowa funkcja do tworzenia unikalnego klucza wymiarów
  (defun get-dimension-key (item / w h)
    (setq w (nth 1 item)
          h (nth 2 item))
    ;; Zawsze umieść mniejszą wartość jako pierwszą dla spójności
    (if (< w h)
      (strcat (rtos w 2 1) "x" (rtos h 2 1))
      (strcat (rtos h 2 1) "x" (rtos w 2 1))
    )
  )

  (defun set-attribute-value (blk tag newval / attributes)
    (setq attributes (vlax-invoke blk 'GetAttributes))
    (foreach attr attributes
      (if (= (strcase (vla-get-TagString attr)) (strcase tag))
        (vlax-put attr 'TextString newval)
      )
    )
  )

  (defun get-insert-point (ent / obj minpt maxpt)
    (setq obj (vlax-ename->vla-object ent))
    (vla-getboundingbox obj 'minpt 'maxpt)
    (setq minpt (vlax-safearray->list minpt)
          maxpt (vlax-safearray->list maxpt))
    (list (/ (+ (car minpt) (car maxpt)) 2.0)
          (/ (+ (cadr minpt) (cadr maxpt)) 2.0)
          (caddr minpt))
  )

  (defun get-material-type (layer-name)
    (cond
      ((vl-string-search "blacha" (strcase layer-name)) "blacha")
      ((vl-string-search "sufit" (strcase layer-name)) "sufit")
      (T "nieznany")
    )
  )

  ;; Funkcja do zbierania elementów z warstwy
  (defun collect-layer-items (layer-name layer-type is-domiar is-inspekcyjny / obj ent dims width height area shape-dims items)
    (setq items '())
    (vlax-for obj space
      (if (and (= (vla-get-objectname obj) "AcDbPolyline")
               (= (strcase (vla-get-layer obj)) (strcase layer-name)))
        (progn
          (setq ent (vlax-vla-object->ename obj))
          (if (is-rectangle ent)
            (progn
              (setq dims (get-rect-dims ent)
                    width (car dims)
                    height (cadr dims)
                    area (* width height))
              (setq items (cons (list ent width height area layer-type is-domiar is-inspekcyjny T) items))
            )
            (progn
              (setq area (vla-get-area obj)
                    shape-dims (get-shape-dims ent)
                    width (car shape-dims)
                    height (cadr shape-dims))
              (setq items (cons (list ent width height area layer-type is-domiar is-inspekcyjny nil) items))
            )
          )
        )
      )
    )
    items
  )

  ;; Poprawiona funkcja do tworzenia mapy numerów głównych
  (defun create-main-number-map (sorted-items / counter dimension-map current-main-num map dim-key found-existing)
    (setq counter 1
          dimension-map '()
          map '())
    
    (foreach item sorted-items
      (setq dim-key (get-dimension-key item)
            found-existing nil)
      
      ;; Sprawdź czy już mamy numer dla tych wymiarów
      (foreach dim-entry dimension-map
        (if (and (not found-existing) (equal dim-key (car dim-entry)))
          (progn
            (setq current-main-num (cdr dim-entry))
            (setq found-existing T)
          )
        )
      )
      
      ;; Jeśli nie znaleziono, sprawdź czy istnieje element o podobnych wymiarach
      (if (not found-existing)
        (foreach existing-item sorted-items
          (if (and (not found-existing) 
                   (not (equal item existing-item))
                   (same-dimensions item existing-item))
            (progn
              ;; Znajdź numer dla podobnego elementu
              (setq existing-dim-key (get-dimension-key existing-item))
              (foreach dim-entry dimension-map
                (if (and (not found-existing) (equal existing-dim-key (car dim-entry)))
                  (progn
                    (setq current-main-num (cdr dim-entry))
                    (setq found-existing T)
                    ;; Dodaj nowy klucz wymiarów do mapy z tym samym numerem
                    (setq dimension-map (cons (cons dim-key current-main-num) dimension-map))
                  )
                )
              )
            )
          )
        )
      )
      
      ;; Jeśli nadal nie znaleziono, przypisz nowy numer
      (if (not found-existing)
        (progn
          (setq current-main-num (if (< counter 10) 
                                   (strcat "0" (itoa counter))
                                   (itoa counter)))
          (setq dimension-map (cons (cons dim-key current-main-num) dimension-map))
          (setq counter (1+ counter))
        )
      )
      
      (setq map (cons (cons item current-main-num) map))
    )
    (reverse map)
  )

  ;; Funkcja do znajdowania numeru głównego dla elementu
  (defun find-main-number (item main-number-map / dim-key result)
    (setq dim-key (get-dimension-key item)
          result nil)
    
    ;; Najpierw szukaj po dokładnym kluczu wymiarów
    (foreach map-entry main-number-map
      (if (and (not result) (equal dim-key (get-dimension-key (car map-entry))))
        (setq result (cdr map-entry))
      )
    )
    
    ;; Jeśli nie znaleziono, szukaj po podobnych wymiarach
    (if (not result)
      (foreach map-entry main-number-map
        (if (and (not result) (same-dimensions item (car map-entry)))
          (setq result (cdr map-entry))
        )
      )
    )
    
    ;; Zwróć wynik lub fallback
    (if result result "99")
  )

  ;; Funkcja do przetwarzania warstwy z użyciem mapy numerów
  (defun process-layer-with-map (layer-name layer-type is-domiar is-inspekcyjny / items item ent width height area is-rect main-num final-id insert-pt block-obj material-type count-key counter)
    (setq items (collect-layer-items layer-name layer-type is-domiar is-inspekcyjny))
    
    (foreach item items
      (setq ent (nth 0 item)
            width (nth 1 item)
            height (nth 2 item)
            area (nth 3 item)
            is-rect (nth 7 item)
            material-type (get-material-type layer-name))
      
      ;; Znajdź główny numer dla tego elementu
      (setq main-num (find-main-number item main-number-map))
      
      ;; Tworzenie ID w zależności od typu panelu
      (cond
        ;; Panele domiar
        (is-domiar
          (progn
            (setq count-key (strcat main-num "-" layer-type "-D"))
            (if (assoc count-key type-counts)
              (progn
                (setq counter (1+ (cdr (assoc count-key type-counts))))
                (setq type-counts (subst (cons count-key counter)
                                         (assoc count-key type-counts)
                                         type-counts))
                (setq final-id (strcat layer-type main-num "/d" (itoa counter)))
              )
              (progn
                (setq type-counts (cons (cons count-key 1) type-counts))
                (setq final-id (strcat layer-type main-num "/d"))
              )
            )
          )
        )
        
        ;; Panele inspekcyjne
        (is-inspekcyjny
          (progn
            (setq count-key (strcat main-num "-" layer-type "-I"))
            (if (assoc count-key type-counts)
              (progn
                (setq counter (1+ (cdr (assoc count-key type-counts))))
                (setq type-counts (subst (cons count-key counter)
                                         (assoc count-key type-counts)
                                         type-counts))
                (setq final-id (strcat layer-type main-num "/i" (itoa counter)))
              )
              (progn
                (setq type-counts (cons (cons count-key 1) type-counts))
                (setq final-id (strcat layer-type main-num "/i"))
              )
            )
          )
        )
        
        ;; Zwykłe panele - bez licznika, wszystkie mają ten sam ID
        (T
          (setq final-id (strcat layer-type main-num))
        )
      )
      
      ;; Tworzenie bloku
      (setq insert-pt (get-insert-point ent))
      (vla-insertblock space (vlax-3d-point insert-pt) "GBD ramka" 1.0 1.0 1.0 0.0)
      (setq block-obj (vlax-ename->vla-object (entlast)))
      (set-attribute-value block-obj "ID" final-id)
      
      (if is-domiar
        (progn
          (set-attribute-value block-obj "STAN" (if is-rect "RASTER NA DOMIAR" "DO DOMIARU"))
          (set-attribute-value block-obj "SZEROKOŚĆ" (rtos width 2 0))
          (set-attribute-value block-obj "WYSOKOŚĆ" (rtos height 2 0))
          (if (= material-type "blacha")
            (progn
              (set-attribute-value block-obj "BSZER" (rtos width 2 0))
              (set-attribute-value block-obj "BWYS" (rtos height 2 0))
              (set-attribute-value block-obj "BNR" (strcat "B/" final-id))
            )
            (progn
              (set-attribute-value block-obj "PSSZER" (rtos width 2 0))
              (set-attribute-value block-obj "PSWYS" (rtos height 2 0))
              (set-attribute-value block-obj "PSNR" (strcat "PS/" final-id))
            )
          )
        )
        (progn
          (if is-inspekcyjny
            (set-attribute-value block-obj "STAN" "RASTER INSPEKCYJNY")
          )
          (set-attribute-value block-obj "SZEROKOŚĆ" (rtos width 2 0))
          (set-attribute-value block-obj "WYSOKOŚĆ" (rtos height 2 0))
          (if (= material-type "blacha")
            (progn
              (set-attribute-value block-obj "BSZER" (rtos width 2 0))
              (set-attribute-value block-obj "BWYS" (rtos height 2 0))
              (set-attribute-value block-obj "BNR" final-id)
            )
            (progn
              (set-attribute-value block-obj "PSSZER" (rtos width 2 0))
              (set-attribute-value block-obj "PSWYS" (rtos height 2 0))
              (set-attribute-value block-obj "PSNR" final-id)
            )
          )
        )
      )
    )
  )
  
  (vl-load-com)
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        space (vla-get-modelspace doc)
        all-items '()
        type-counts '())
  
  ;; Zbieranie wszystkich elementów z wszystkich warstw
  (setq all-items (append all-items (collect-layer-items "GBD panel sufit" "PS" nil nil)))
  (setq all-items (append all-items (collect-layer-items "GBD blacha" "B" nil nil)))
  (setq all-items (append all-items (collect-layer-items "GBD panel sufit domiar" "PS" T nil)))
  (setq all-items (append all-items (collect-layer-items "GBD blacha domiar" "B" T nil)))
  (setq all-items (append all-items (collect-layer-items "GBD blacha inspekcyjna" "B" nil T)))
  
  ;; Sortowanie wszystkich elementów według rozmiaru
  (setq all-items (vl-sort all-items 'compare-items))
  
  ;; Tworzenie mapy numerów głównych
  (setq main-number-map (create-main-number-map all-items))
  
  ;; Przetwarzanie każdej warstwy z użyciem wspólnej mapy numerów
  (process-layer-with-map "GBD panel sufit" "PS" nil nil)
  (process-layer-with-map "GBD blacha" "B" nil nil)
  (process-layer-with-map "GBD panel sufit domiar" "PS" T nil)
  (process-layer-with-map "GBD blacha domiar" "B" T nil)
  (process-layer-with-map "GBD blacha inspekcyjna" "B" nil T)
  
  (princ)
)







(get-ramki)(get-panele)(get-panele-otwor)(get-NS)
(check-ns-in-panels)




(defun c:select-ns (/ blks-kratka blks-ns blks-panels kratka-blks ns-blks stan panel-pos ns-pos has-ns)
  (setq blks-kratka (get-blocks '("GBD PANEL") T))
  (setq blks-ns (get-blocks '("peszel") T))
  (setq blks-panels blks-kratka)
  (setq kratka-blks '() ns-blks '())
  
  (foreach blk-data blks-panels
    (setq panel-pos (vlax-get (car blk-data) 'InsertionPoint))
    (setq has-ns nil)
    (foreach ns-data blks-ns
      (setq ns-pos (vlax-get (car ns-data) 'InsertionPoint))
      (if (is-ns-in-panel (list panel-pos panel-pos) ns-pos)
        (setq has-ns T)
      )
    )
    (if has-ns (setq ns-blks (cons (car blk-data) ns-blks)))
  )
  
  (foreach blk-data blks-kratka
    (setq stan (LM:getdynpropvalue (car blk-data) "STAN"))
    (if (and stan (wcmatch (strcase stan) "*KRATKA*"))
      (setq kratka-blks (cons (car blk-data) kratka-blks))
    )
  )
  
  (if (setq all-selected (append kratka-blks ns-blks))
    (blk-to-selection all-selected)
  )
)