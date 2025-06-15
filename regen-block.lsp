(defun IsBlockFile (filename)
  (or (wcmatch (strcase filename) "*.DWG") (wcmatch (strcase filename) "*.DXF"))
)

;WCZYTANIE BLOKÓW
(defun c:regenblock (/ blockPath blockFiles filteredFiles loadedCount syncCount file fullPath blockName oldCmdEcho oldAttDia oldAttReq)
  (setq oldCmdEcho (getvar 'CMDECHO))
  (setq oldAttDia (getvar 'ATTDIA))
  (setq oldAttReq (getvar 'ATTREQ))
  (setvar 'CMDECHO 0)
  (setvar 'ATTDIA 0)
  (setvar 'ATTREQ 0)

  (command "_.UNDO" "_BEGIN")
  
  (setq blockPath (base-path-blocks))
  (setq blockFiles (vl-directory-files blockPath "*.*" 1))
  (setq filteredFiles (vl-remove-if-not 'IsBlockFile blockFiles))
  (setq loadedCount 0)
  
  (princ "\n--- FAZA 1: Ładowanie bloków ---")
  (foreach file filteredFiles
    (setq fullPath (strcat blockPath "\\" file))
    (setq blockName (vl-filename-base file))

    (if (tblsearch "BLOCK" blockName)
      (progn
        (command "_.-INSERT" (strcat blockName "=" fullPath) "0,0" "1" "1" "0")
        (while (> (getvar 'CMDACTIVE) 0)
          (command "")
        )
        (command "_.ERASE" "_L" "")
        (setq loadedCount (1+ loadedCount))
        (princ (strcat "\nZaktualizowano blok: " blockName))
      )
    )
  )
  
  (princ "\n\n--- FAZA 2: Synchronizacja atrybutów ---")
  (setq syncCount 0)
  (foreach file filteredFiles
    (setq blockName (vl-filename-base file))
    (if (tblsearch "BLOCK" blockName)
      (progn
        (command "_.ATTSYNC" "_N" blockName)
        (while (> (getvar 'CMDACTIVE) 0) (command ""))
        (setq syncCount (1+ syncCount))
        (princ (strcat "\nZsynchronizowano blok: " blockName))
      )
    )
  )

  (command "_.UNDO" "_END")
  (setvar 'CMDECHO oldCmdEcho)
  (setvar 'ATTDIA oldAttDia)
  (setvar 'ATTREQ oldAttReq)
  (command "_REGEN")
  
  (princ (strcat "\n\n=== PODSUMOWANIE ==="))
  (princ (strcat "\nzaktualizowano: " (itoa loadedCount) " z " (itoa (length filteredFiles)) " bloków."))
  (princ (strcat "\nzsynchronizowano: " (itoa syncCount) " z " (itoa (length filteredFiles)) " bloków."))
  (princ)
)
