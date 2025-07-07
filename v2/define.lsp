(setq *PANELE* '())

(defun set-panel-data (ent name p-type handle)(list
  (cons handle (list
    (cons "panel-name" name)
    (cons "panel-type" "panel-type")
    (cons "ent" ent)
    (cons "POS" (vlax-get ent 'InsertionPoint))
    (cons "PNR" (list (cons "PNR" (get-attribute-value ent (strcat p-type "NR")))
                      (cons "PWYS" (get-attribute-value ent (strcat p-type "WYS")))
                      (cons "PDLU" (get-parameter-value ent "*DŁUGOŚĆ*"))
                      (cons "PSZER" (get-parameter-value ent "*SZEROKOŚĆ*"))
                      (cons "PHANDLE" '())))
    (cons "SNR" (list (cons "SNR" (get-attribute-value ent "SNR"))
                      (cons "SWYS" (get-attribute-value ent "SWYS"))
                      (cons "SSZER" (get-attribute-value ent "SSZER"))
                      (cons "SHANDLE" '())))
    (cons "aa-bb" (list (list (get-parameter-value ent "AA X")(get-parameter-value ent "AA Y"))
                        (list (get-parameter-value ent "BB X")(get-parameter-value ent "BB Y"))))
    (cons "ns" '()))))
)

(defun extract-panel-data (panel-handle panel-data / pnr-data snr-data aa-bb)
  (setq pnr-data (cdr (assoc "PNR" panel-data))
        snr-data (cdr (assoc "SNR" panel-data))
        aa-bb (cdr (assoc "aa-bb" panel-data)))
  
  (list
    (cons 'panel-handle panel-handle)
    (cons 'panel-name (cdr (assoc "panel-name" panel-data)))
    (cons 'panel-type (cdr (assoc "panel-type" panel-data)))
    (cons 'ent (cdr (assoc "ent" panel-data)))
    (cons 'POS (cdr (assoc "POS" panel-data)))
    (cons 'pnr (cdr (assoc "PNR" pnr-data)))
    (cons 'pwys (cdr (assoc "PWYS" pnr-data)))
    (cons 'pszer (cdr (assoc "PSZER" pnr-data)))
    (cons 'phandle (cdr (assoc "PHANDLE" pnr-data)))
    (cons 'snr (cdr (assoc "SNR" snr-data)))
    (cons 'swys (cdr (assoc "SWYS" snr-data)))
    (cons 'sszer (cdr (assoc "SSZER" snr-data)))
    (cons 'shandle (cdr (assoc "SHANDLE" snr-data)))
    (cons 'aa (car aa-bb))
    (cons 'bb (cadr aa-bb))
    (cons 'ns (cdr (assoc "ns" panel-data)))
  )
)
(defun panel-type-prefix ()
  (append
    (list
      (cons "*PANEL*" "P")
      (cons "*DRZWI*" "PND")
      (cons "*SPECJAL*" "PNS")))
)
(defun panel-type (name)
  (cdr
    (vl-some
      '(lambda (pair)
        (if (wcmatch (strcase name) (car pair)) pair))
      (panel-type-prefix)))
)

(defun set-*PANELE* (/ i ss ent name handle p-type result)
  (setq ss (ssget "_X" '((0 . "INSERT"))) result '())
  (setq i 0)
  (while (< i (sslength ss))
    (setq ent (vlax-ename->vla-object (ssname ss i)))
    (setq name (vla-get-EffectiveName ent))
    (setq handle (vla-get-Handle ent))

    (if (setq p-type (panel-type name))(progn
        (setq result (cons (set-panel-data ent name p-type handle) result))
        (if (eq p-type "PNS") (setq result (cons (set-panel-data ent name "PPS" handle) result)))
      ))
    (setq i (1+ i))

  )
  result
)

(defun get-panels (/ ss)
  (setq ss (ssadd))
  (foreach panel *PANELE*
    (ssadd (vlax-vla-object->ename (cdr (assoc "ent" (cdr panel)))) ss))
  ss
)

(defun get-panel (handle)
  (cdr (assoc handle *PANELE*)))

(defun set-panel (handle / ent name p-type panel)
  (setq ent (vlax-ename->vla-object (handent handle)))
  (setq name (vla-get-EffectiveName ent))
  (setq p-type (panel-type name))
  (setq panel (set-panel-data ent name p-type handle))
  (setq *PANELE* (cons panel *PANELE*))
  panel
)

(defun c:init ()
  (update-cache)
  (save-cache)
  (princ)
)

(defun update-cache ()
  (setq *PANELE* (set-*PANELE*))
  (princ)
)
(defun save-cache ()
  (vlax-ldata-put "GBD" "panele" *PANELE*)
  (princ)
)
(defun load-cache ()
  (setq *PANELE* (vlax-ldata-get "GBD" "panele"))
  (princ)
)
(defun read-cache ()
  (foreach item (vlax-ldata-get "GBD" "panele")
    (princ "________")(princ "\n")(princ item)(princ "\n"))
  (princ)
)

(defun get-panel-attr (handle attr-name)
  (setq panel (get-panel handle))
  (if panel (cdr (assoc attr-name panel))))

(defun set-panel-attr (handle key value / panel current existing updated new-entry)
  (setq panel (cdr (assoc handle *PANELE*)))
  (if panel
    (progn
      (setq existing (assoc key panel))
      (setq current (cdr existing))
      (setq new-entry (cons value (if (listp current) current (list current))))
      (setq updated (subst (cons key new-entry) existing panel))
      (setq *PANELE* (subst (cons handle updated) (assoc handle *PANELE*) *PANELE*))
      updated
    )
    nil
  )
)

(defun get-panel-middle (panel / pos aa bb)
  (print panel)
  (setq pos (cdr (assoc "POS" panel))
        aa (car (cdr (assoc "aa-bb" panel)))
        bb (cadr (cdr (assoc "aa-bb" panel))))
  (list (+ (car pos) (/ (+ (car aa) (car bb)) 2))
        (+ (cadr pos) (/ (+ (cadr aa) (cadr bb)) 2))))

(defun place-panel-blocks (panel / cc pnr snr block-ent )
  (setq cc (get-panel-middle panel))
  
  (setq pnr (cdr (assoc "PNR" (cdr (assoc "PNR" panel)))))
  (if pnr
    (progn
      (setq block-ent (vla-InsertBlock 
                        (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
                        (vlax-3d-point cc)
                        "GBD ramka scianka"
                        1.0 1.0 1.0 0.0))
      (vla-SetAttribute block-ent "PSZER" (cdr (assoc "PSZER" (cdr (assoc "PNR" panel)))))
      (vla-SetAttribute block-ent "PWYS" (cdr (assoc "PWYS" (cdr (assoc "PNR" panel)))))
      (vla-SetAttribute block-ent "PNR" (cdr (assoc "PNR" (cdr (assoc "PNR" panel)))))
      (setq panel (subst (cons "PNR" (subst (cons "PHANDLE" (vla-get-Handle block-ent)) 
                                           (assoc "PHANDLE" (cdr (assoc "PNR" panel)))
                                           (cdr (assoc "PNR" panel))))
                        (assoc "PNR" panel) panel))))
  
  (setq snr (cdr (assoc "SNR" (cdr (assoc "SNR" panel)))))
  (if snr
    (progn
      (setq block-ent (vla-InsertBlock 
                        (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
                        (vlax-3d-point cc)
                        "GBD ramka swiatloprzejscie"
                        1.0 1.0 1.0 0.0))
      (vla-SetAttribute block-ent "SSZER" (cdr (assoc "SSZER" (cdr (assoc "SNR" panel)))))
      (vla-SetAttribute block-ent "SWYS" (cdr (assoc "SWYS" (cdr (assoc "SNR" panel)))))
      (setq panel (subst (cons "SNR" (subst (cons "SHANDLE" (vla-get-Handle block-ent)) 
                                           (assoc "SHANDLE" (cdr (assoc "SNR" panel)))
                                           (cdr (assoc "SNR" panel))))
                        (assoc "SNR" panel) panel))))
  panel
)

(defun get-selected-handle (/ ent)
 (if (setq ent (car (entsel)))
   (vla-get-Handle (vlax-ename->vla-object ent)))(princ)
)


(defun ns-sync ()(save-cache))


(defun getborder (pline idx / ent data vlist result r) 
  (setq ent (ssname pline idx))
  (setq data (entget ent))
  (setq vlist (vl-remove-if-not '(lambda (x) (or (= (car x) 10) (= (car x) 42))) 
                                data
              )
  )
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
(defun point-in-polygon (p poly / i n c a b)
  (setq i 0 n (length poly) c nil)
  (while (< i n)
    (setq a (nth i poly)
          b (nth (rem (1+ i) n) poly))
    (if (and (<= (cadr a) (cadr p) (cadr b))
             (< (car p)
                (+ (car a)
                   (* (- (car b) (car a))
                      (/ (- (cadr p) (cadr a))
                         (- (cadr b) (cadr a)))))))
      (setq c (not c)))
    (setq i (1+ i)))
  c
)
(defun find-panel-by-point (point / result aa bb pos)
  (setq result nil)
  (foreach panel *PANELE*
    (setq pos (cdr (assoc "POS" (cdr panel)))
          aa (car (cdr (assoc "aa-bb" (cdr panel))))
          bb (cadr (cdr (assoc "aa-bb" (cdr panel)))))
    
    (setq aa (list (+ (car pos) (car aa)) (+ (cadr pos) (cadr aa))))
    (setq bb (list (+ (car pos) (car bb)) (+ (cadr pos) (cadr bb))))
    (if (and aa bb) (progn
        (setq border (list aa 
                          (list (car bb) (cadr aa))
                          bb 
                          (list (car aa-point) (cadr bb))))
        (if (point-in-polygon point border)
          (setq result panel)))))
  result
)
(defun round-to-tens (num) 
  (* (fix (+ (/ num 10.0) 0.5)) 10)
)










(defun c:generate-raster-sufitowy ()
  (if (setq sel (ssget "_X" '((0 . "INSERT"))))
    (progn 
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (setq pos (vlax-get ent 'InsertionPoint))
        ; (setq )
      )
    ) 
  )
)









; SUFIT WYKRYWA GDY ZA DLUGI JEST PONAD 6M I WTEDY GO SKROCI DO MAKSA
(defun block-command-reactor (calling-reactor commandInfo / ss i ent value name)
  (if (setq ss (ssget "_I"))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (if (and ent 
                 (= (vla-get-objectname ent) "AcDbBlockReference")
                 (= (vla-get-effectivename ent) "GBD profil sufitowy nośny")
                 (> (get-parameter-value ent "len ww") 6050))
          (progn
            (setq value (get-parameter-value ent "variants"))
            (setq name (substr value 1 (vl-string-search "-" value)))
            (set-parameter-value ent "variants" (strcat name "-płaskie"))
            (if (eq name "wyoblenie")(set-parameter-value ent "len ww" 6025.0)(set-parameter-value ent "len ww" 6018.0))
            (princ "\nZmodyfikowano blok GBD profil sufitowy nośny")
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (princ)
)

(defun c:vlr-profil-sufitowy ()
  (if *vlr-profil-sufitowy*
    (vlr-remove *vlr-profil-sufitowy*)
  )
  (setq *vlr-profil-sufitowy* 
    (vlr-command-reactor nil 
      '((:vlr-commandEnded . block-command-reactor))
    )
  )
  (princ "\nReactor uruchomiony")
  (princ)
)

(defun c:stop-reactor ()
  (if *vlr-profil-sufitowy*
    (progn
      (vlr-remove *vlr-profil-sufitowy*)
      (setq *vlr-profil-sufitowy* nil)
      (princ "\nReactor zatrzymany")
    )
    (princ "\nReactor nie był uruchomiony")
  )
  (princ)
)





; AUTOMATYCZNIE STAWIA BLOK PANELA NA WARSTWIE GBD PANEL
(defun block-callback (calling-reactor command-list)
  (setq cmdname (car command-list))
  (if (or (= cmdname "INSERT") (= cmdname "-INSERT"))
    (progn
      (setq ss (ssget "L"))
      (if ss
        (progn
          (setq ent (ssname ss 0))
          (setq entdata (entget ent))
          (if (and entdata
                   (eq (cdr (assoc 0 entdata)) "INSERT")
                   (wcmatch (cdr (assoc 2 entdata)) "*GBD panel*"))
            (progn
              (setq newdata (subst (cons 8 "GBD panele") (assoc 8 entdata) entdata))
              (entmod newdata)
            )
          )
        )
      )
    )
  )
)

(defun c:gbdreactor ()
  (if (boundp 'blkreactor) (vlr-remove blkreactor))
  (setq blkreactor (vlr-command-reactor nil '((:vlr-commandEnded . block-callback))))
  (princ "\nReactor zaladowany.")
  (princ)
)