(defun hosi (pt1 pt2 pt3 pt4)
; (defun c:hosi ()
  (setvar "cmdecho" 0)
  ; (setq pt1 (getpoint "\nPodaj pierwszy punkt (gorny punkt base rect): "))
  ; (setq pt2 (getpoint "\nPodaj drugi punkt (dolny punkt base rect): "))
  ; (setq pt3 (getpoint "\nPodaj trzeci punkt PANEL (najwyższy punkt): "))
  ; (setq pt4 (getpoint "\nPodaj czwarty punkt PANEL (najnizszy punkt): "))
  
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
(defun rysuj-pole (ent basePoint offsetX ms)
  (setq state (get-parameter-value ent "widoczność peszli"))
  (setq name (vla-get-EffectiveName ent))
  (if (and (or (= name "GBD panele 50") (= name "GBD panele 60")) (eq state "kratka"))
    (progn
      (setq **is-block-correct** "T")
      (setq szer (atof (get-attribute-value ent "PSZER")))
      (setq wys (atof (get-attribute-value ent "PWYS")))
      (setq pnr (get-attribute-value ent "PNR"))
      (setq wysokoscKratki (atof (get-attribute-value ent "WYSOKOŚĆ_KRATKI")))
      (setq wysokoscOsi (atof (get-attribute-value ent "WYSOKOŚĆ_OSI")))
      (setq p1 (list (+ (car basePoint) offsetX) (cadr basePoint)))
      (setq p2 (list (+ (car p1) szer) (cadr p1)))
      (setq p3 (list (car p2) (+ (cadr p2) wys)))
      (setq p4 (list (car p1) (+ (cadr p1) wys)))
      (setq layer (if (= name "GBD panele 50") "GBD panel" "GBD panel ppoz"))
      (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 8 layer) (cons 100 "AcDbPolyline")
                     (cons 90 4) (cons 70 1) (cons 10 p1) (cons 10 p2) (cons 10 p3) (cons 10 p4)))
      (setq StretchRev (get-parameter-value ent "StretchRev"))
      (setq LenRev (get-parameter-value ent "LenRev"))
      (setq FlipPoziom (get-parameter-value ent "FlipPoziom"))
      (setq FlipRev (get-parameter-value ent "FlipRev"))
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
      (set-parameter-value blkRef "Len" szer)
      (set-attribute-value blkRef "PWYS" wys)
      (set-attribute-value blkRef "PNR" pnr)
      (set-attribute-value blkRef "WYSOKOŚĆ_KRATKI" (rtos wysokoscKratki))
      (set-attribute-value blkRef "WYSOKOŚĆ_OSI" (rtos wysokoscOsi))
      (set-parameter-value blkRef "widoczność peszli" state)
      (set-parameter-value blkRef "StretchRev" StretchRev)
      (set-parameter-value blkRef "LenRev" LenRev)
      (setq dyn-props (vlax-invoke blkRef 'GetDynamicBlockProperties))
      (foreach prop dyn-props
        (if (= (strcase (vla-get-PropertyName prop)) "FLIPREV")
          (vla-put-Value prop (vlax-make-variant FlipRev (vlax-variant-type (vla-get-Value prop)))))
        (if (= (strcase (vla-get-PropertyName prop)) "FLIPPOZIOM")
          (vla-put-Value prop (vlax-make-variant FlipPoziom (vlax-variant-type (vla-get-Value prop)))))
      )
      (if (= FlipRev 1)
        (set-parameter-value blkRef "AngRev" pi)
        (set-parameter-value blkRef "AngRev" 0))
      (setq offsetX(+ offsetX szer 200))(setq offsetX-copy offsetX)
    )(setq **is-block-correct** "F")
  )
)
(defun c:rysujPanele ()
  (if sskratka
    (progn
      (setq basePoint (getpoint "\nWskaż punkt bazowy: "))
      (setq offsetX 0)(setq offsetX-copy 0)
      (setq i 0)
      (setq doc (vla-get-ActiveDocument (vlax-get-Acad-Object)))
      (setq ms (vla-get-ModelSpace doc))
      (while (< i (length sskratka))
        (setq ent (nth i sskratka))
        (if ent (progn
          (setq offsetX (rysuj-pole ent basePoint offsetX ms))(if (eq **is-block-correct** "T")
          (hosi p4_2 p2_2 p4 p2)(progn(setq offsetX offsetX-copy))))
        )(setq i (1+ i)))
    ))
  (princ)
)
(defun get-panele-kratka ( / i ent name state)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (setq i 0 sskratka '())
  (if ss
    (while (< i (sslength ss))
      (setq ent (vlax-ename->vla-object (ssname ss i)))
      (setq name (vla-get-EffectiveName ent))
      (setq state (get-parameter-value ent "widoczność peszli"))
      (if (and
            (or (= name "GBD panele 50") (= name "GBD panele 60"))
            (or (wcmatch state "*kratka*") (wcmatch state "*drzwiczki rewizyjne*"))
          )
        (setq sskratka (cons ent sskratka))
      )
      (setq i (1+ i))
    )
  )
  sskratka(princ)
)
(defun get-ramki ()
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (setq i 0 ssramki '())
  (if ss
    (while (< i (sslength ss))
      (setq ent (vlax-ename->vla-object (ssname ss i)))
      (setq name (vla-get-EffectiveName ent))
      (setq state (get-parameter-value ent "widoczność peszli"))
      (if (= name "GBD panele RAMKA")
          (setq ssramki (cons ent ssramki))
      )
      (setq i (1+ i))
    )
  )
  ssramki(princ)
)
(defun get-panele ()
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (setq i 0 sspanele '())
  (if ss
    (while (< i (sslength ss))
      (setq ent (vlax-ename->vla-object (ssname ss i)))
      (setq name (vla-get-EffectiveName ent))
      (setq state (get-parameter-value ent "widoczność peszli"))
      (if (or (= name "GBD panele 50") (= name "GBD panele 60"))
          (setq sspanele (cons ent sspanele))
      )
      (setq i (1+ i))
    )
  )
  sspanele(princ)
)
(defun set-pnr (/ ent pnr index pnr-counts space-pos after-first-slash base-pnr existing-index used-indices e-suffix temp-list second-slash-pos)
 (setq pnr-counts '())
 
 (foreach ent sskratka
   (setq pnr (get-attribute-value ent "PNR"))
   (setq space-pos (vl-string-search "/" pnr))
   
   (if (and space-pos
            (setq after-first-slash (substr pnr (+ space-pos 2)))
            (>= (strlen after-first-slash) 1)
            (equal (substr after-first-slash 1 1) "O"))
     (progn
       (setq base-pnr (substr pnr 1 space-pos))
       (setq second-slash-pos (vl-string-search "/" after-first-slash))
       (if second-slash-pos
         (setq existing-index (atoi (substr after-first-slash 2 second-slash-pos)))
         (setq existing-index (atoi (substr after-first-slash 2)))
       )
       (if (assoc base-pnr pnr-counts)
         (setq pnr-counts (subst (cons base-pnr (append (cdr (assoc base-pnr pnr-counts)) (list existing-index))) 
                                 (assoc base-pnr pnr-counts) pnr-counts))
         (setq pnr-counts (cons (cons base-pnr (list existing-index)) pnr-counts))
       )
     )
   )
 )
 
 (setq temp-list '())
 (foreach ent sskratka
   (setq pnr (get-attribute-value ent "PNR"))
   (setq space-pos (vl-string-search "/" pnr))
   (cond
     ((and space-pos
           (setq after-first-slash (substr pnr (+ space-pos 2)))
           (>= (strlen after-first-slash) 1)
           (member (substr after-first-slash 1 1) '("N" "W" "O" "P" "K" "B" "R")))
      (progn
        (if (equal (substr after-first-slash 1 1) "O")
          (progn
            (setq base-pnr (substr pnr 1 space-pos))
            (setq second-slash-pos (vl-string-search "/" after-first-slash))
            (if second-slash-pos
              (progn
                (setq existing-index (atoi (substr after-first-slash 2 second-slash-pos)))
                (setq e-suffix (substr after-first-slash (+ second-slash-pos 1)))
                (if (assoc (strcat base-pnr "/O" (itoa existing-index)) temp-list)
                  (progn
                    (setq used-indices (cdr (assoc base-pnr pnr-counts)))
                    (setq index 1)
                    (while (member index used-indices)
                      (setq index (1+ index))
                    )
                    (setq pnr-counts (subst (cons base-pnr (append used-indices (list index))) 
                                            (assoc base-pnr pnr-counts) pnr-counts))
                    (set-attribute-value ent "PNR" (strcat base-pnr "/O" (itoa index) e-suffix))
                    (setq temp-list (cons (cons (strcat base-pnr "/O" (itoa index)) t) temp-list))
                  )
                  (setq temp-list (cons (cons (strcat base-pnr "/O" (itoa existing-index)) t) temp-list))
                )
              )
              (progn
                (setq existing-index (atoi (substr after-first-slash 2)))
                (if (assoc (strcat base-pnr "/O" (itoa existing-index)) temp-list)
                  (progn
                    (setq used-indices (cdr (assoc base-pnr pnr-counts)))
                    (setq index 1)
                    (while (member index used-indices)
                      (setq index (1+ index))
                    )
                    (setq pnr-counts (subst (cons base-pnr (append used-indices (list index))) 
                                            (assoc base-pnr pnr-counts) pnr-counts))
                    (set-attribute-value ent "PNR" (strcat base-pnr "/O" (itoa index)))
                    (setq temp-list (cons (cons (strcat base-pnr "/O" (itoa index)) t) temp-list))
                  )
                  (setq temp-list (cons (cons (strcat base-pnr "/O" (itoa existing-index)) t) temp-list))
                )
              )
            )
          )
        )
      ))
     ((and space-pos
           (setq after-first-slash (substr pnr (+ space-pos 2)))
           (>= (strlen after-first-slash) 1)
           (equal (substr after-first-slash 1 1) "E"))
      (progn
        (setq base-pnr (substr pnr 1 space-pos))
        (setq e-suffix (substr pnr (+ space-pos 1)))
        (if (assoc base-pnr pnr-counts)
          (progn
            (setq used-indices (cdr (assoc base-pnr pnr-counts)))
            (setq index 1)
            (while (member index used-indices)
              (setq index (1+ index))
            )
            (setq pnr-counts (subst (cons base-pnr (append used-indices (list index))) 
                                    (assoc base-pnr pnr-counts) pnr-counts))
          )
          (progn
            (setq index 1)
            (setq pnr-counts (cons (cons base-pnr (list index)) pnr-counts))
          )
        )
        (set-attribute-value ent "PNR" (strcat base-pnr "/O" (itoa index) e-suffix))
      ))
     (t
      (if (assoc pnr temp-list)
        (progn
          (if (assoc pnr pnr-counts)
            (progn
              (setq used-indices (cdr (assoc pnr pnr-counts)))
              (setq index 1)
              (while (member index used-indices)
                (setq index (1+ index))
              )
              (setq pnr-counts (subst (cons pnr (append used-indices (list index))) 
                                      (assoc pnr pnr-counts) pnr-counts))
            )
            (progn
              (setq index 1)
              (setq pnr-counts (cons (cons pnr (list index)) pnr-counts))
            )
          )
          (set-attribute-value ent "PNR" (strcat pnr "/O" (itoa index)))
        )
        (progn
          (if (assoc pnr pnr-counts)
            (progn
              (setq used-indices (cdr (assoc pnr pnr-counts)))
              (setq index 1)
              (while (member index used-indices)
                (setq index (1+ index))
              )
              (setq pnr-counts (subst (cons pnr (append used-indices (list index))) 
                                      (assoc pnr pnr-counts) pnr-counts))
            )
            (progn
              (setq index 1)
              (setq pnr-counts (cons (cons pnr (list index)) pnr-counts))
            )
          )
          (set-attribute-value ent "PNR" (strcat pnr "/O" (itoa index)))
          (setq temp-list (cons (cons (strcat pnr "/O" (itoa index)) t) temp-list))
        )
      )
     )
   )
 )
)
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
(get-ramki)(get-panele)(get-panele-kratka)










;suma długości paneli do obliczenia potrzebnej podwaliny
(defun c:SumLen ( / sel i ent val total)
  (setq sel (ssget "_I")) ; pobierz aktualnie zaznaczone obiekty
  (setq total 0.0)

  (if sel
    (progn
      (setq i 0)
      (while (< i (sslength sel))
        (setq ent (vlax-ename->vla-object (ssname sel i)))
        (setq val (get-parameter-value ent "Len"))
        (if val
          (setq total (+ total val))
        )
        (setq i (1+ i))
      )
      (princ (strcat "\nSuma wartości parametru \"Len\": " (rtos total 2 2)))
    )
    (princ "\nBrak zaznaczonych obiektów.")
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
  (setq layer (ssget "X" '((8 . "^GBD^OBSZAR^"))))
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