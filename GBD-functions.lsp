;SPRAWDZIĆ CZY NIE MA GDZIEŚ PRZYPADKOWO NAŁOŻONEJ WARSTWY GBDROOM 
(defun c:gbdroom ()
  (setq layer (ssget "X" '((8 . "GBDROOM"))))
  (if layer (progn
    (sssetfirst nil layer)
    (command "_ISOLATEOBJECTS"))
    (princ "nie ma GBDROOM")
  )(princ)
)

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


(defun c:rr ()
  (command "REGEN")
  (c:REGENATTRIBUTE)
  (c:NRACTUALIZER)
  (c:GBDTABLE)
  (princ)
)

(defun c:hosi ()
  (setvar "cmdecho" 0)
  (setq pt1 (getpoint "\nPodaj pierwszy punkt (gorny punkt base rect): "))
  (setq pt2 (getpoint "\nPodaj drugi punkt (dolny punkt base rect): "))
  (setq pt3 (getpoint "\nPodaj trzeci punkt PANEL (najwyższy punkt): "))
  (setq pt4 (getpoint "\nPodaj czwarty punkt PANEL (najnizszy punkt): "))
  
  (setq old_osmode (getvar "osmode"))
  (setvar "osmode" 0)
  
  (setq base_rect_width (abs (- (car pt1) (car pt2))))
  (setq base_rect_height (abs (- (cadr pt1) (cadr pt2))))
  (setq hosi_val (/ (abs (- (cadr pt2) (cadr pt4))) 1000.0))
  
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

(defun c:getusername ()
  (getenv "USERNAME")
)

(defun blok-przemieszczony-po-komendzie (reactor cmd-data / ss i ent objname)
  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq objname (vla-get-objectname (vlax-ename->vla-object ent)))
        (princ "\n[Reaktor] Możliwe, że blok został zmodyfikowany.")
        (setq i (1+ i))))))
      
(defun c:uruchom-blok-reaktor ()
  (vlr-editor-reactor
    nil
    '((:vlr-commandEnded . blok-przemieszczony-po-komendzie)))
  (princ "\n[Reaktor] Nasłuchiwanie zakończonych komend rozpoczęte."))



