(defun clean-handle (ename)
  (cdr (assoc 5 (entget ename)))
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
  (setq panel-id (clean-handle panel-ent))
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
  (setq panel-id (clean-handle panel-ent))
  (setq panel-pos (get-panel-position panel-ent))
  (setq block-pos (get-block-position assoc-ent))
  (setq new-block (list assoc-name (rtos snap-pos 2 2) (clean-handle assoc-ent) block-pos))
  (setq panel-entry (find-panel-in-cache panel-ent))

  (if panel-entry
    (progn
      (setq existing-blocks (caddr panel-entry))
      (setq block-exists nil)
      (setq updated-blocks '())
      (foreach blk existing-blocks
        (if (equal (caddr blk) (clean-handle assoc-ent))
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

(defun handle-exists-p (handle-str)
  (if (and handle-str (not (equal handle-str "")))
    (not (vl-catch-all-error-p 
      (vl-catch-all-apply 'handent (list handle-str))))
    nil)
)

(defun c:clean-NS-cache ()
  (setq scene-handles '())
  (setq handle-to-ent '())
  (setq ss (ssget "X"))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq handle-str (clean-handle ent))
        (setq scene-handles (cons handle-str scene-handles))
        (setq handle-to-ent (cons (cons handle-str ent) handle-to-ent))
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
                  (if (member (caddr block-entry) scene-handles)
                    (progn
                      (setq block-handle (caddr block-entry))
                      (setq cached-pos (cadddr block-entry))
                      (setq block-ent (cdr (assoc block-handle handle-to-ent)))
                      (setq current-pos (get-block-position block-ent))
                      
                      (if (not (and (equal (car cached-pos) (car current-pos))
                                   (equal (cadr cached-pos) (cadr current-pos))))
                        (progn
                          (setq pos-diff-x (- (atof (car current-pos)) (atof (car cached-pos))))
                          (setq pos-diff-y (- (atof (cadr current-pos)) (atof (cadr cached-pos))))
                          (setq old-snap-pos (atof (cadr block-entry)))
                          (setq new-snap-pos (+ old-snap-pos pos-diff-x))
                          (setq updated-block-entry 
                            (list (car block-entry) 
                                  (rtos new-snap-pos 2 2) 
                                  (caddr block-entry) 
                                  current-pos))
                          (setq cleaned-blocks (cons updated-block-entry cleaned-blocks)))
                        (setq cleaned-blocks (cons block-entry cleaned-blocks))))))
                
                (if cleaned-blocks
                  (progn
                    (setq sorted-blocks (sort-list-by-snap-pos (reverse cleaned-blocks)))
                    (setq updated-cache (cons (list panel-id panel-pos sorted-blocks) updated-cache)))))
              (close file)))))
      
      (setq *NS*-cache (reverse updated-cache))
      (save-NS-cache)
      (princ)))
)