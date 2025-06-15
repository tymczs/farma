(defun c:check-gbd-layers (/ layer-names layer-name existing-layers new-layers all-layers filter-string)
 (command "_.UNDO" "_BEGIN")
 (setq layer-names '("GBD-CONSTRUCTION" "GBD-DEMOLITION" "GBD-EXISTING" "GBD-PROPOSED" "GBD-TEMP")
       existing-layers 0
       new-layers 0
       all-layers '())
 
 (foreach layer-name layer-names
   (if (tblsearch "LAYER" layer-name)
     (progn
       (princ (strcat layer-name " istnieje.\n"))
       (setq existing-layers (1+ existing-layers))
       (setq all-layers (cons layer-name all-layers))
     )
     (progn
       (princ (strcat "Tworzenie warstwy: " layer-name "\n"))
       (command "._LAYER" "_M" layer-name "")
       (setq new-layers (1+ new-layers))
       (setq all-layers (cons layer-name all-layers))
     )
   )
 )
 
 (if (> (length all-layers) 0)
   (progn
     (setq filter-string "")
     (foreach layer-name (reverse all-layers)
       (if (= filter-string "")
         (setq filter-string layer-name)
         (setq filter-string (strcat filter-string "," layer-name))
       )
     )
     (command "._LAYER" "_FILTER" "_NEW" "_GROUP" "" filter-string "" "GBD" "_X")
     (princ "Utworzono grupe filtrow GBD\n")
   )
 )
 
 (command "_.UNDO" "_END")
 (princ)
)