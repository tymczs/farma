(defun c:regenlisp ()
  (vl-load-com)
  (setq base-dir (base-path ""))
  (setq ignored-folders '(".git" "archiwum" "test" "dcl" "v2" ".venv"))
  (princ "\nRozpoczęcie RegenLISP...")
  
  (load-lsp-files-in-dir base-dir)
  (scan-and-load-recursive base-dir 1)
  
  (princ "\nRegenLISP zakończony.")
  (princ)
)

(defun load-lsp-files-in-dir (dir)
  (princ (strcat "\nŁadowanie plików .lsp z: " dir))
  (setq lsp-files (vl-directory-files dir "*.lsp" 1))
  (princ (strcat " (znaleziono " (itoa (length lsp-files)) " plików)"))
  
  (foreach file lsp-files
    (setq full-path (strcat dir file))
    (princ (strcat "\nWczytaj: " file))
    (if (not (vl-catch-all-error-p (vl-catch-all-apply 'load (list full-path))))
      (princ " - OK")
      (princ " - BŁĄD podczas ładowania")
    )
  )
)

(defun scan-and-load-recursive (dir level)
  (setq indent "")
  (repeat level (setq indent (strcat indent "  ")))
  
  (setq dir-items (vl-directory-files dir nil nil))
  
  (foreach item dir-items
    (if (and (/= item ".") (/= item "..") (not (member item ignored-folders)))
      (progn
        (setq item-path (strcat dir item "\\"))
        
        (if (vl-file-directory-p item-path)
          (progn
            (princ (strcat "\n" indent "> Znaleziony podfolder: " item-path))
            (load-lsp-files-in-dir item-path)
            (scan-and-load-recursive item-path (1+ level))
          )
        )
      )
    )
  )
)