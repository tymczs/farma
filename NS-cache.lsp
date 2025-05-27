(defun c:init-NS-cache ()
  (setq *NS*-cache '())
)

(defun c:delete-NS-cache () (vl-file-delete (get-cache-path)) (princ))

(defun get-cache-path ()
  (strcat (getvar "DWGPREFIX") "NS-cache.txt")
)

(defun load-NS-cache ()
  (setq cache-file (get-cache-path))
  (setq *NS*-cache '())
  (if (findfile cache-file)
    (progn
      (setq file (open cache-file "r"))
      (if file
        (progn
          (while (setq line (read-line file))
            (setq pipe-pos (vl-string-search "|" line))
            (if pipe-pos
              (progn
                (setq panel-pnr (substr line 1 pipe-pos))
                (setq blocks-str (substr line (+ pipe-pos 2)))
                (setq blocks-data (read blocks-str))
                (setq *NS*-cache (cons (list panel-pnr blocks-data) *NS*-cache))
              )
            )
          )
          (close file)
        )
      )
    )
  )
)

(defun save-NS-cache ()
  (setq cache-file (get-cache-path))
  (setq file (open cache-file "w"))
  (if file
    (progn
      (foreach panel-entry *NS*-cache
        (write-line
          (strcat (encode-polish-chars (car panel-entry)) "|"
            (vl-princ-to-string
              (mapcar
                '(lambda (blk)
                  (list
                    (strcat "\"" (encode-polish-chars (car blk)) "\"")
                    (strcat "\"" (encode-polish-chars (cadr blk)) "\"")))
                (cadr panel-entry))))
          file))
      (close file)
    )
  )
)

(defun find-panel-in-cache (panel-ent)
  (setq panel-pnr (get-attribute-value (vlax-ename->vla-object panel-ent) "PNR"))
  (assoc panel-pnr *NS*-cache)
)

(defun sort-list-by-snap-pos (lst)
  (vl-sort lst
    (function
      (lambda (a b)
        (< (atof (cadr a)) (atof (cadr b)))
      )))
)

(defun update-panel-in-cache (panel-ent panel-name assoc-ent assoc-name snap-pos)
  (load-NS-cache)
  (setq panel-obj (vlax-ename->vla-object panel-ent))
  (setq panel-pnr (get-attribute-value panel-obj "PNR"))
  (setq panel-entry (assoc panel-pnr *NS*-cache))

  (setq new-block (list assoc-name (rtos snap-pos 2 2)))

  (if panel-entry
    (setq *NS*-cache
      (subst
        (list panel-pnr
              (sort-list-by-snap-pos
                (cons new-block (cadr panel-entry))))
        panel-entry
        *NS*-cache))
    (setq *NS*-cache (cons (list panel-pnr (list new-block)) *NS*-cache))
  )

  (save-NS-cache)
)
