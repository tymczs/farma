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