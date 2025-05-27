(defun get-visibility-state (distance)
  (cond
    ((and (>= distance 700) (<= distance 1230)) "2 peszle")
    ((and (>= distance 400) (<= distance 690)) "1 peszel rozciągnięty")
    ((and (>= distance 200) (<= distance 390)) "1 peszel wyśrodkowany")
    ((and (>= distance 50) (<= distance 190)) "brak peszli")
    (t nil)))

(defun update-visibility (distanceTable)
  (foreach pair distanceTable
    (setq distanceValue (car pair))
    (setq ent (cdr pair))
    (setq dynProps (vlax-invoke ent 'GetDynamicBlockProperties))
    (if dynProps
      (foreach prop dynProps
        (if (= (vlax-get prop 'PropertyName) "widoczność peszli")
          (progn
            (setq currentState (vlax-get prop 'Value))
            (if (and (not (eq currentState "t")) (not (eq currentState "p")) (not (eq currentState "n")) (not (eq currentState "t kontynuacja")) (not (eq currentState "pn")) (not (eq currentState "kratka")))
              (progn
                (setq visibilityState (get-visibility-state distanceValue))
                (if visibilityState
                  (vlax-put prop 'Value visibilityState))))))))))

(defun c:peszle ()
  (setq ss (ssget "X" (list (cons 0 "INSERT"))))
  (setq groupedBlocks (group-by-distance ss))
  (update-visibility groupedBlocks)
  (princ "\nZmieniono widoczność peszli dla odpowiednich bloków.")
  (princ)
)

(defun group-by-distance (ss)
  (setq distanceTable '())
  (setq totalCount 0)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (vlax-ename->vla-object (ssname ss i)))
        (setq blkName (if (vlax-property-available-p ent 'EffectiveName)
                          (vla-get-EffectiveName ent)
                          (vla-get-Name ent)))
        (if (wcmatch blkName "U*")
          (setq blkName "GBD panele 50"))
        (if (or (equal blkName "GBD panele 50") (equal blkName "GBD panele 60"))
          (progn
            (setq dynProps (vlax-invoke ent 'GetDynamicBlockProperties))
            (setq distanceValue nil)
            (if dynProps
              (foreach prop dynProps
                (if (= (vlax-get prop 'PropertyName) "Len")
                  (setq distanceValue (fix (vlax-get prop 'Value))))))
            (if distanceValue
              (progn
                (setq distanceTable (cons (cons distanceValue ent) distanceTable))
                (setq totalCount (1+ totalCount))))))
        (setq i (1+ i))))
    (princ "\nNie znaleziono bloków 'GBD panele 50' lub 'GBD panele 60'."))
  (setq distanceTable (vl-sort distanceTable '(lambda (a b) (> (car a) (car b)))))  
  distanceTable)


; (defun c:niestandardowe ()

; )