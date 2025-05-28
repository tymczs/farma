(defun clean-ename (ename)
  (strcase (vl-string-trim "<> " (substr (vl-princ-to-string ename) 15)))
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

(defun get-panel-position (panel-ent)
  (setq panel-obj (vlax-ename->vla-object panel-ent))
  (setq insert-pt (vlax-get panel-obj 'InsertionPoint))
  (list (rtos (car insert-pt) 2 2) (rtos (cadr insert-pt) 2 2))
)

(defun get-block-position (block-ent)
  (setq block-obj (vlax-ename->vla-object block-ent))
  (setq insert-pt (vlax-get block-obj 'InsertionPoint))
  (list (rtos (car insert-pt) 2 2) (rtos (cadr insert-pt) 2 2))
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
            (setq panel-data (read line))
            (setq *NS*-cache (cons panel-data *NS*-cache))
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
        (setq formatted-entry 
          (list 
            (strcat "\"" (car panel-entry) "\"")
            (list 
              (strcat "\"" (car (cadr panel-entry)) "\"")
              (strcat "\"" (cadr (cadr panel-entry)) "\""))
            (mapcar 
              '(lambda (blk)
                 (list
                   (strcat "\"" (car blk) "\"")
                   (strcat "\"" (cadr blk) "\"")
                   (strcat "\"" (caddr blk) "\"")
                   (list
                     (strcat "\"" (car (cadddr blk)) "\"")
                     (strcat "\"" (cadr (cadddr blk)) "\""))))
              (caddr panel-entry))))
        (write-line (vl-princ-to-string formatted-entry) file)
      )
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
  (setq panel-pos (get-panel-position panel-ent))
  (setq block-pos (get-block-position assoc-ent))
  (setq new-block (list assoc-name (rtos snap-pos 2 2) (clean-ename assoc-ent) block-pos))
  (setq panel-entry (find-panel-in-cache panel-ent))

  (if panel-entry
    (progn
      (setq existing-blocks (caddr panel-entry))
      (setq block-exists nil)
      (setq updated-blocks '())
      (foreach blk existing-blocks
        (if (equal (caddr blk) (clean-ename assoc-ent))
          (progn
            (setq updated-blocks (cons new-block updated-blocks))
            (setq block-exists t))
          (setq updated-blocks (cons blk updated-blocks))))
      (if (not block-exists)
        (setq updated-blocks (cons new-block updated-blocks)))
      (setq sorted-blocks (sort-list-by-snap-pos updated-blocks))
      (setq *NS*-cache
        (subst
          (list panel-id panel-pos sorted-blocks)
          panel-entry
          *NS*-cache)))
    (setq *NS*-cache (cons (list panel-id panel-pos (list new-block)) *NS*-cache))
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
                (setq panel-data (read line))
                (setq panel-id (car panel-data))
                (setq panel-pos (cadr panel-data))
                (setq blocks-data (caddr panel-data))
                (setq cleaned-blocks '())
                (foreach block-entry blocks-data 
                  (if (member (caddr block-entry) scene-enames)
                    (setq cleaned-blocks (cons block-entry cleaned-blocks))))
                (if cleaned-blocks
                  (setq updated-cache (cons (list panel-id panel-pos (reverse cleaned-blocks)) updated-cache))))
              (close file)))))
      
      (setq *NS*-cache (reverse updated-cache))
      (setq file (open cache-file "w"))
      (if file
        (progn
          (foreach panel-entry *NS*-cache
            (write-line (vl-princ-to-string panel-entry) file))
          (close file)))
      (princ)))
)