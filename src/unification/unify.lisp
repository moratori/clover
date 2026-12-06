(defpackage clover.unification.unify
  (:use :cl
        :clover.conditions
        :clover.logical-predicates
        :clover.unification.substitute
        :clover.types)
  (:import-from :clover.equality
                :term=
                :term/=
                :unifier=)
  (:import-from :clover.lib.util
                :pairwise-collect-if)
  (:import-from :clover.logical-predicates
                :identity-unifier-p)
  (:export 
    :find-most-general-unifier-set)
  )
(in-package :clover.unification.unify)



(defun %collect-disagreement-set (obj1 obj2)
  (let* ((unifier-list
           (%%collect-disagreement-set obj1 obj2))
         (tmp
           (pairwise-collect-if
             (lambda (x y)
               (let ((src-x (unifier.src x))
                     (src-y (unifier.src y))
                     (dst-x (unifier.dst x))
                     (dst-y (unifier.dst y)))
                 (cond
                   ((and (term= src-x src-y)
                         (term/= dst-x dst-y))
                    (let* ((recursive-collects-unifier-set
                             ;;; 適切なエラーハンドリングが必要かどうか要確認
                             (%collect-disagreement-set
                               dst-x dst-y)))
                      (values (consp (unifier-set.unifiers recursive-collects-unifier-set))
                              recursive-collects-unifier-set)))
                   (t (values nil nil)))))
             unifier-list))
         (result
           ;;; unifier-listから、x -> Y, x -> Z のようなunifierの片方（どっち？？どっちでもいいならsrc比較でおもむろにremove-duplicatesすれば良さそう）を削除し、
           ;;; tmp とマージする処理が必要
           (unifier-set
             (remove-if
               #'identity-unifier-p
               (remove-duplicates
                 (append
                   (remove-duplicates unifier-list :key #'unifier.src :test #'term=)
                   (loop :for us :in tmp :append (unifier-set.unifiers us)))
                 :test #'unifier=))))) 
    result
    ))



(defmethod %%collect-disagreement-set ((term1 vterm) (term2 vterm))
  (list 
    (unifier term1 term2)))


(defmethod %%collect-disagreement-set ((term1 vterm) (term2 fterm))
  (when (occurrence-check term1 term2)
    (error 
      (make-condition 'occurrence-check-error
                      :message "occurrence check error while %%collect-disagreement-set"
                      :vterm term1
                      :fterm term2)))
  (list 
    (unifier term1 term2)))


(defmethod %%collect-disagreement-set ((term1 fterm) (term2 vterm))
  (%%collect-disagreement-set term2 term1))


(defmethod %%collect-disagreement-set ((term1 fterm) (term2 fterm))
  (let* ((fsymbol1 (fterm.fsymbol term1))
         (fsymbol2 (fterm.fsymbol term2))
         (args1    (fterm.args term1))
         (args2    (fterm.args term2))
         (length1  (length args1))
         (length2  (length args2)))

    (unless (and (eq fsymbol1 fsymbol2)
                 (=  length1  length2))
      (error (make-condition 'unmatching-fterm-error
                             :message "unmatching fterm error while %%collect-disagreement-set"
                             :fterm1 term1
                             :fterm2 term2)))

    (mapcan #'%%collect-disagreement-set args1 args2)))


(defmethod %%collect-disagreement-set ((literal1 literal) (literal2 literal))
  (let* ((predicate1 (literal.predicate literal1))
         (predicate2 (literal.predicate literal2))
         (args1      (literal.args literal1))
         (args2      (literal.args literal2))
         (length1    (length args1))
         (length2    (length args2)))

    (unless (and (eq predicate1 predicate2)
                 (= length1 length2))
      (error (make-condition 'unmatching-literal-error
                             :message "unmatching literal while %%collect-disagreement-set"
                             :literal1 literal1
                             :literal2 literal2)))

    (mapcan #'%%collect-disagreement-set args1 args2)))



(defmethod %select-one-of-substitutable-unifier ((disagreement-set unifier-set))
  (let ((unifiers 
          (unifier-set.unifiers disagreement-set)))
    (find-if
      (lambda (target)
        (find-if
          (lambda (x)
            (and 
              (not (unifier= target x))
              (or
                (occurrence-check (unifier.src target) (unifier.src x))
                (occurrence-check (unifier.src target) (unifier.dst x)))))
          unifiers))
      unifiers)))


(defmethod %flatten-disagreement-set ((disagreement-set unifier-set) (unifier unifier))
  (unifier-set
    (remove-duplicates
      (mapcar 
        (lambda (target)
          (let* ((target-src (unifier.src target))
                 (target-dst (unifier.dst target))
                 (try1       (handler-case 
                                 (apply-unifier target unifier)
                               (unexpected-unifier-source (e) nil)))
                 (try2       (handler-case 
                                 (when (typep target-dst 'vterm)
                                   (apply-unifier 
                                     (unifier target-dst target-src)
                                     unifier))
                               (unexpected-unifier-source (e) nil)))
                 (result     (or try1 try2)))

            (cond 
              ((unifier= unifier target)
               target)
              ((not result)
               (error
                 (make-condition 'unexpected-unifier-source)))
              ((identity-unifier-p result) result)
              ((occurrence-check (unifier.src result) (unifier.dst result))
               (error (make-condition 'occurrence-check-error
                                      :message "occurrence check error while %flatten-disagreement-set"
                                      :vterm (unifier.src result)
                                      :fterm (unifier.dst result))))
              (t result))))
        (remove-if
          #'identity-unifier-p
          (unifier-set.unifiers disagreement-set)))
      :test #'unifier=)))


(defun %find-most-general-unifier-set (object1 object2)
  (handler-case
      (loop 
        :with result := (%collect-disagreement-set object1 object2)
        :for unifier := (%select-one-of-substitutable-unifier result)
        :while unifier
        :do (setf result (%flatten-disagreement-set result unifier))
        :finally
        (return 
          (when (consistent-unifier-set-p result)
            result)))
    (clover-toplevel-condition (e)
      (declare (ignore e))
      nil)))


(defmethod find-most-general-unifier-set ((literal1 literal) (literal2 literal))
  (when (and (eq (literal.predicate literal1)
                   (literal.predicate literal2))
               (= (length (literal.args literal1))
                  (length (literal.args literal2))))
    (%find-most-general-unifier-set literal1 literal2)))


(defmethod find-most-general-unifier-set ((fterm1 fterm) (fterm2 fterm))
  (when (and (eq (fterm.fsymbol fterm1)
                   (fterm.fsymbol fterm2))
               (= (length (fterm.args fterm1))
                  (length (fterm.args fterm2))))
    (%find-most-general-unifier-set fterm1 fterm2)))

(defmethod find-most-general-unifier-set ((term1 term) (term2 term))
  (%find-most-general-unifier-set term1 term2))


