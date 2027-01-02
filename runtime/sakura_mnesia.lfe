(defmodule sakura_mnesia
  (behaviour sakura_store)
  (export (open 1) (rows 2) (close 1)))

(defun start ()
  (case (mnesia:system_info 'is_running)
    ('yes 'borrowed)
    ('no
      (case (mnesia:create_schema (list (node)))
        ('ok 'ok)
        ((tuple 'error (tuple _ (tuple 'already_exists _))) 'ok)
        ((tuple 'error reason) (erlang:error reason)))
      (case (mnesia:start)
        ('ok 'owned)
        ((tuple 'error reason) (erlang:error reason))))))

;; A bag preserves distinct rows under the same key. Loading a program
;; again therefore never duplicates an existing fact.
(defun insert
  (((tuple key rows))
   (lists:foreach
     (lambda (row) (mnesia:write (tuple 'sakura_facts key row)))
     rows)))

(defun load (facts)
  (case (mnesia:create_table 'sakura_facts
          (list #(attributes (relation row)) #(type bag)
                (tuple 'disc_copies (list (node)))))
    (#(atomic ok) 'ok)
    (#(aborted #(already_exists sakura_facts)) 'ok)
    ((tuple 'aborted reason) (erlang:error reason)))
  (let (('ok (mnesia:wait_for_tables '(sakura_facts) 30000)))
    (case (mnesia:sync_transaction
            (lambda () (lists:foreach (fun insert 1) facts)))
      (#(atomic ok) 'ok)
      ((tuple 'aborted reason) (erlang:error reason)))))

(defun open (facts)
  (let ((owner (start)))
    (try (progn (load facts) owner)
      (catch ((tuple class reason trace)
               (close owner)
               (erlang:raise class reason trace))))))

(defun rows (_ key)
  ;; FIXME: rows is currently eager. Use qlc.
  (lc ((<- (tuple 'sakura_facts _ row) (mnesia:dirty_read 'sakura_facts key))) row))

(defun close
  (('owned) (mnesia:stop))
  (('borrowed) 'ok))
