(defun c:getline (/ pline ent data vlist)
  (setq pline (ssget "_I"))
  (if pline
    (progn
      (setq ent (ssname pline 0))
      (setq data (entget ent))
      (setq vlist (vl-remove-if-not '(lambda (x) (or (= (car x) 10) (= (car x) 42))) data))
      (foreach v vlist
        (if (= (car v) 10)
          (print (cdr v))
        )
      )
    )
  )
  (princ)
)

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

(defun getbbox (/ acadapp activedoc ent obj explodedObjs boundingboxObjs tempLayer tempLayerCreated ss layerObj i result)
  (vl-load-com)
  (setq acadapp (vlax-get-acad-object))
  (setq activedoc (vla-get-activedocument acadapp))
  
  (defun get-block-name (blkObj / name)
    (setq name (vla-get-name blkObj))
    (if (wcmatch name "`**")
      (if (vlax-property-available-p blkObj 'effectivename)
        (setq name (vla-get-effectivename blkObj)))
    )
    name
  )

  (setq tempLayer "GBD_BOUNDINGBOX_TEMP")
  (if (not (tblsearch "layer" tempLayer))
    (progn
      (vla-add (vla-get-layers activedoc) tempLayer)
      (setq tempLayerCreated T)
    )
  )
  
  (setq ss (cadr (ssgetfirst)))
  (setq result '())
  
  (if (and ss (> (sslength ss) 0))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq one-result nil)
        (setq ent (ssname ss i))
        
        (if ent
          (progn
            (setq obj (vlax-ename->vla-object ent))
            (setq width (get-block-attribute obj "SZER" "P"))
            (setq dnr (get-block-attribute obj "NR" "ID"))
            (setq blkName (get-block-name obj))
            (if (wcmatch blkName "`**")
              (setq blkName (strcat "*U" (substr blkName 2)))
            )
            
            (command "._copy" ent "" "0,0" "0,0")
            (setq ent (entlast))
            (setq obj (vlax-ename->vla-object ent))
            (vla-put-layer obj tempLayer)
            
            (setq explodedObjs (vla-explode obj))
            (vla-delete obj)
            
            (setq explodedObjs (vlax-variant-value explodedObjs))
            (setq explodedObjs (vlax-safearray->list explodedObjs))
            
            (setq boundingboxObjs (vl-remove-if-not
                                  '(lambda (x)
                                    (and
                                      (not (vlax-erased-p x))
                                      (eq (strcase (vla-get-layer x)) "GBD BOUNDINGBOX")
                                    )
                                  )
                                  explodedObjs
                                ))
            
            (if boundingboxObjs
              (foreach obj boundingboxObjs
                (if (vlax-method-applicable-p obj 'getboundingbox)
                  (progn
                    (vla-getboundingbox obj 'minpt 'maxpt)
                    (setq minpt (vlax-safearray->list minpt))
                    (setq maxpt (vlax-safearray->list maxpt))
                    
                    (setq one-result (list 
                      (list 
                        (list (car minpt) (cadr minpt))
                        (list (car minpt) (cadr maxpt))
                        (list (car maxpt) (cadr maxpt))
                        (list (car maxpt) (cadr minpt))
                      )
                      width dnr
                    ))
                    (setq result (cons one-result result))
                  )
                )
              )
            )
            
            (foreach obj explodedObjs
              (if (and
                    (not (vlax-erased-p obj))
                    (not (member obj boundingboxObjs))
                  )
                (vla-delete obj)
              )
            )
            
            (setq temp-ss (ssget "_X" '((8 . "GBD BOUNDINGBOX"))))
            (if temp-ss
              (command "._erase" temp-ss "")
            )
          )
        )
        (setq i (1+ i))
      )
    )
    (princ "\nBrak zaznaczonych obiektów. Użyj polecenia po zaznaczeniu bloku.")
  )
  
  (if tempLayerCreated
    (progn
      (setq layerObj (vla-item (vla-get-layers activedoc) tempLayer))
      (vla-delete layerObj)
    )
  )
  
  result
)

(defun c:addhandle (/ filepath bbox-list blockRef1 blockRef2 acadapp activedoc leftTop leftBottom)
  (vl-load-com)
  (setq acadapp (vlax-get-acad-object))
  (setq activedoc (vla-get-activedocument acadapp))
  
  (setq filepath "C:\\Users\\gbd_w\\AppData\\Roaming\\Autodesk\\AutoCAD LT 2025\\R31\\enu\\FavoriteBlocks\\Chwyt.dwg")
  
  (setq bbox-list (getbbox))
  
  (if (and bbox-list (> (length bbox-list) 0))
    (progn
      (if (not (tblsearch "block" "Chwyt"))
        (command "._insert" filepath "_block" "Chwyt" "_non")
      )
      
      (foreach bbox bbox-list
        (setq coords (nth 0 bbox))
        (setq width (nth 1 bbox))
        (setq dnr (nth 2 bbox))
        
        (setq leftTop (nth 1 coords))
        (setq leftBottom (nth 0 coords))
        
        (setq blockRef1 (vla-insertblock
                        (vla-get-modelspace activedoc)
                        (vlax-3d-point (+ (car leftTop) 74) (cadr leftTop) 0)
                        "Chwyt"
                        1.0
                        1.0
                        1.0
                        0.0
                      ))
        
        (setq blockRef2 (vla-insertblock
                        (vla-get-modelspace activedoc)
                        (vlax-3d-point (+ (car leftBottom) 74) (cadr leftBottom) 0)
                        "Chwyt"
                        1.0
                        1.0
                        1.0
                        0.0
                      ))
        (setq blockRef3 (vla-insertblock
                        (vla-get-modelspace activedoc)
                        (vlax-3d-point (+ (car leftTop) 930) (+ (cadr leftTop) 890) 0)
                        "Chwyt"
                        1.0
                        1.0
                        1.0
                        0.0
                      ))
        (setq blockRef4 (vla-insertblock
                        (vla-get-modelspace activedoc)
                        (vlax-3d-point (+ (car leftBottom) 847) (+ (cadr leftBottom) 940) 0)
                        "Chwyt"
                        1.0
                        1.0
                        1.0
                        0.0
                      ))
        (set-dynprop blockRef2 "LUSTRO_PION" 1)
        (set-dynprop blockRef3 "ROTACJA" (* pi 2))
        (set-dynprop blockRef4 "LUSTRO_POZIOM" 1)
        (set-dynprop blockRef4 "ROTACJA" (* pi 2))
        
        (set-dynprop blockRef3 "stan_chwyt" "Klamka P")
        (set-dynprop blockRef4 "stan_chwyt" "Klamka P")
      )
    )
    (princ "\nNie znaleziono żadnych bloków do przetworzenia.")
  )
  (princ)
)

(defun set-dynprop (blockRef propName newVal / props)
  (setq props (vlax-invoke blockRef 'GetDynamicBlockProperties))
  (foreach p props
    (if (= (strcase (vla-get-PropertyName p)) (strcase propName))
      (progn
        (vla-put-Value p (vlax-make-variant newVal (vlax-variant-type (vla-get-Value p))))
        (vla-update blockRef)
      )
    )
  )
)

(defun get-block-attribute (blk tag1 tag2 / attrs attr attrName val)
  (setq tag1 (strcase tag1))
  (setq tag2 (strcase tag2))
  (setq val nil)
  
  (if (and blk (vlax-method-applicable-p blk 'GetAttributes))
    (progn
      (setq attrs (vlax-invoke blk 'GetAttributes))
      (foreach attr attrs
        (setq attrName (strcase (vla-get-TagString attr)))
        (if (and (wcmatch attrName (strcat "*" tag1 "*"))
                 (wcmatch attrName (strcat "*" tag2 "*")))
          (setq val (vla-get-TextString attr))
        )
      )
    )
  )
  val
)