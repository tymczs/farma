(defun clean-ename (ename)
  (vl-string-trim "<> " (substr (vl-princ-to-string ename) 15))
)

(defun c:init-NS-cache ()
  (setq *NS*-cache '())
)

(defun c:delete-NS-cache ()
  (vl-file-delete (get-cache-path))
  (princ)
)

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
                (setq panel-id (read (substr line 1 pipe-pos)))
                (setq blocks-str (substr line (+ pipe-pos 2)))
                (setq blocks-data (read blocks-str))
                (setq *NS*-cache (cons (list panel-id blocks-data) *NS*-cache))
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
          (strcat
            "\"" (car panel-entry) "\"|"
            (vl-princ-to-string
              (mapcar
'(lambda (blk)
   (list
     (strcat "\"" (car blk) "\"")
     (strcat "\"" (cadr blk) "\"")
     (strcat "\"" (caddr blk) "\"")))

                (cadr panel-entry))))
          file))
      (close file)
    )
  )
)

(defun find-panel-in-cache (panel-ent)
  (setq panel-id (clean-ename panel-ent))
  (assoc panel-id *NS*-cache)
)

(defun sort-list-by-snap-pos (lst)
  (vl-sort lst
    (function
      (lambda (a b)
        (< (atof (cadr a)) (atof (cadr b)))
      ))))

(defun update-panel-in-cache (panel-ent panel-name assoc-ent assoc-name snap-pos)
  (load-NS-cache)
  (setq panel-id (clean-ename panel-ent))
  (setq new-block (list assoc-name (rtos snap-pos 2 2) (clean-ename assoc-ent)))
  (setq panel-entry (assoc panel-id *NS*-cache))

  (if panel-entry
    (setq *NS*-cache
      (subst
        (list panel-id
              (sort-list-by-snap-pos
                (cons new-block (cadr panel-entry))))
        panel-entry
        *NS*-cache))
    (setq *NS*-cache (cons (list panel-id (list new-block)) *NS*-cache))
  )

  (save-NS-cache)
)

(defun block-exists-p (ename-str)
  (if (and ename-str (not (equal ename-str "")))
    (not (vl-catch-all-error-p 
      (vl-catch-all-apply 'vlax-ename->vla-object 
        (list (read (strcat "<Entity name: " ename-str ">"))))))
    nil)
)

(defun c:clean-NS-cache ()
  (setq scene-enames '())
  (setq scene-dists '())
  (setq ss (ssget "X"))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq blk (vlax-ename->vla-object ent))
        (setq ename-str (clean-ename ent))
        (setq scene-enames (cons ename-str scene-enames))
        (setq i (1+ i))
      )
      
      (setq cache-file (get-cache-path))
      (setq updated-cache '())
      
      (if (findfile cache-file)
        (progn
          (setq file (open cache-file "r"))
          (if file
            (progn
              (while (setq line (read-line file))
                (setq pipe-pos (vl-string-search "|" line))
                (if pipe-pos
                  (progn
                    (setq panel-id (read (substr line 1 pipe-pos)))
                    (setq blocks-data (read (substr line (+ pipe-pos 2))))
                    (setq cleaned-blocks '())
                    (foreach block-entry blocks-data 
                      (if (member (caddr block-entry) scene-enames) ;TU 3 ELEMENT BLOCKS-ENTRY ename
                        (setq cleaned-blocks (cons block-entry cleaned-blocks))))
                    (if cleaned-blocks
                      (setq updated-cache (cons (list panel-id (reverse cleaned-blocks)) updated-cache))))))
              (close file)))))
      
      (setq *NS*-cache (reverse updated-cache))
      (setq file (open cache-file "w"))
      (if file
        (progn
          (foreach panel-entry *NS*-cache
            (write-line
              (strcat
                "\"" (car panel-entry) "\"|"
                (vl-princ-to-string
                  (mapcar
                    '(lambda (blk)
                       (list
                         (strcat "\"" (car blk) "\"")
                         (strcat "\"" (cadr blk) "\"")
                         (strcat "\"" (caddr blk) "\"")))
                    (cadr panel-entry))))
              file))
          (close file)))
      (princ)))
)