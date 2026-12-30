(defmodule sakura_store
  (import (from sakura_mnesia (open 1) (rows 2) (close 1)))
  (export (run 4) (goal 2) (behaviour_info 1)))

(defun behaviour_info
  (('callbacks) '(#(open 1) #(rows 2) #(close 1)))
  ((_) 'undefined))

;; Keep the store open until the caller has consumed the lazy results.
(defun run (schemas config goal consume)
  (let* ((store (open (lists:append schemas)))
         (start (lambda (state) (funcall goal (mset state 'sakura_store store)))))
    (try (funcall consume (kanren:run-lazy config start))
      (after (close store)))))

(defun goal (key pattern)
  (lambda (state)
    (let ((matches (rows (mref state 'sakura_store) key)))
      (funcall (kanren:bind-results pattern matches) state))))
