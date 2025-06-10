(defun get-visibility-state (dist ent / pnr)
  (setq pnr (get-attribute-value ent "PNR"))
  (cond
    ((and (>= dist 700) (<= dist 1230) (not(wcmatch pnr "*EI30*"))) "2 peszle")
    ((and (>= dist 700) (<= dist 1230) (wcmatch pnr "*EI30*")) "2 peszle ei")
    ((and (>= dist 400) (<= dist 690) (not(wcmatch pnr "*EI30*"))) "1 peszel rozciągnięty")
    ((and (>= dist 400) (<= dist 690) (wcmatch pnr "*EI30*")) "1 peszel rozciągnięty ei")
    ((and (>= dist 200) (<= dist 390)) "1 peszel wyśrodkowany")
    ((and (>= dist 50) (<= dist 190)) "brak peszli")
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
                (setq visibilityState (get-visibility-state distanceValue ent))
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