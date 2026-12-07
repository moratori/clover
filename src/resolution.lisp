(defpackage clover.resolution
  (:use :cl
        :clover.parameters
        :clover.types 
        :clover.logical-predicates
        :clover.simplify
        :clover.rename
        :clover.unification.substitute
        )
  (:import-from
    :clover.unification.unify
    :find-most-general-unifier-set)
  (:import-from
    :clover.subsumption
    :alphabet-equivalent-p)
  (:import-from 
    :clover.lib.util
    :pairwise-collect-if)
  (:import-from 
    :clover.equality
    :literal=
    :clause=)
  (:import-from 
    :clover.selection
    :select-literal)
  (:export
    :resolution
    :resolution-wrapper
    :prepare-resolution))
(in-package :clover.resolution)



(defmethod resolution ((parent1 clause) (parent2 clause) (clause-set clause-set)
                       (resolution-mode (eql :default)) 
                       (get-resolvent-type function)
                       (get-parent1-type function)
                       (get-parent2-type function))
  (declare (ignore clause-set))
  (let* ((literals1 (clause.literals parent1))
         (literals2 (clause.literals parent2))
         (new-parent1
           (clause-from 
             parent1
             :clause-type (funcall get-parent1-type parent1)
             :used-cnt (1+ (clause.used-cnt parent1))))
         (new-parent2
           (clause-from 
             parent2
             :clause-type (funcall get-parent2-type parent2)
             :used-cnt (1+ (clause.used-cnt parent2))))
         (all-resolvents-from-parents
           (loop :for literal1 :in literals1
                 :for unifier-set-list := 
                      (loop :for literal2 :in literals2
                            :for us := (find-most-general-unifier-set
                                             literal1 literal2)
                            :if (and us (not (eq (literal.negation literal1)
                                                 (literal.negation literal2))))
                            :collect us)
                 :if unifier-set-list 
                 :append 
                 (loop :for unifier-set :in unifier-set-list
                       :for res-clause-left  := (apply-unifier-set parent1 unifier-set)
                       :for res-clause-left-literals := (clause.literals res-clause-left)
                       :for res-clause-right := (apply-unifier-set parent2 unifier-set)
                       :for res-clause-right-literals := (clause.literals res-clause-right)
                       :for target-literal   := (apply-unifier-set literal1 unifier-set)
                       :for resolvent := (append 
                                           (remove
                                             target-literal
                                             res-clause-left-literals
                                             :test #'literal=)
                                           (remove
                                             target-literal
                                             res-clause-right-literals
                                             :test #'complement-literal-p))
                       :collect
                       (clause 
                         resolvent
                         (when *save-resolution-history* parent1)
                         (when *save-resolution-history* parent2)
                         (when *save-resolution-history* unifier-set)
                         (funcall get-resolvent-type resolvent))))))
    (values
      new-parent1
      new-parent2
      all-resolvents-from-parents)))


(defmethod resolution ((parent1 clause) (parent2 clause) (clause-set clause-set)
                       (resolution-mode (eql :snl)) 
                       (get-resolvent-type function)
                       (get-parent1-type function)
                       (get-parent2-type function))

  (assert (and (goal-clause-p parent1)
               (or (rule-clause-p parent2)
                   (fact-clause-p parent2))))

  (let* ((literals1 (clause.literals parent1))
         (literals2 (clause.literals parent2))
         (selected-literal (select-literal parent1 clause-set))
         (selected-literal-negation (literal.negation selected-literal))
         ; selected-literalと相補的な関係になるのは、literals2中に1つしかない
         (opposite 
           (find-if #'positive-literal-p literals2))
         (us
           (find-most-general-unifier-set
                 selected-literal opposite))
         (result
           (when us
             (let* ((res-clause-left (apply-unifier-set parent1 us))
                    (res-clause-left-literals (clause.literals res-clause-left))
                    (res-clause-right (apply-unifier-set parent2 us))
                    (res-clause-right-literals (clause.literals res-clause-right))
                    (target-literal (apply-unifier-set selected-literal us))
                    (resolvent (append (remove target-literal res-clause-left-literals
                                               :test #'literal=)
                                       (remove target-literal res-clause-right-literals
                                               :test #'complement-literal-p))))
               (clause 
                 resolvent
                 (when *save-resolution-history* parent1)
                 (when *save-resolution-history* parent2)
                 (when *save-resolution-history* us)
                 (funcall get-resolvent-type resolvent))))))
    (values
      (clause-from 
        parent1
        :clause-type (funcall get-parent1-type parent1)
        :used-cnt (1+ (clause.used-cnt parent1)))
      (clause-from 
        parent2
        :clause-type (funcall get-parent2-type parent2)
        :used-cnt (1+ (clause.used-cnt parent2)))
      (when result (list result)))))


(defmethod factoring ((clause clause) (resolution-mode (eql :snl)) (factor-type function) (target-type function))
  (values clause nil))

(defmethod factoring ((clause clause) (resolution-mode (eql :default)) (factor-type function) (target-type function))
  (let*  ((literals
           (clause.literals clause))
          (all-factors
            (remove-duplicates
              (pairwise-collect-if
                (lambda (l1 l2)
                  (let ((mgu 
                          (find-most-general-unifier-set
                                l1 l2)))
                    (cond
                      ((null mgu) (values nil nil))
                      ((not (eq (literal.negation l1) (literal.negation l2))) (values nil nil))
                      (t
                       (values 
                         t
                         (let ((new-literals
                                 (remove-duplicates
                                   (mapcar 
                                     (lambda (l)
                                       (apply-unifier-set l mgu)) literals)
                                   :test #'literal=)))
                           (clause
                             new-literals
                             (when *save-resolution-history* clause) ;; 導出とは異なり、単一の節からfactorが生成されるため
                             (when *save-resolution-history* clause) ;; 便宜上、左右の親として同一の節を設定する。
                             (when *save-resolution-history* mgu)
                             (funcall factor-type clause))))))))
                literals)
              :test #'alphabet-equivalent-p)))
    (values
      (clause-from
        clause
        :clause-type (funcall target-type clause)
        :used-cnt (1+ (clause.used-cnt clause)))
      all-factors)))


(defmethod factoring-wrapper ((clause-set clause-set) (clause clause) resolution-mode factor-type target-type)
  (let ((base-clauses 
          (remove
            clause
            (clause-set.clauses clause-set)
            :test #'clause=))) 
    (multiple-value-bind
        (org factors)
        (factoring clause resolution-mode factor-type target-type)
      (mapcar
        (lambda (clause)
          (clause-set
            (append (list clause)
                    base-clauses
                    (list org))
            resolution-mode))
        factors))))


(defmethod resolution-wrapper ((clause-set clause-set) 
                                    (parent1 clause) 
                                    (parent2 clause)
                                    resolution-mode
                                    (resolvent-type function)
                                    (parent1-type function)
                                    (parent2-type function))
  (let ((base-clauses 
          (remove-if 
            (lambda (clause)
              ;; todo: clause, parent1, parent2 ともに同じ clause-setに含まれている前提の元、clause=ではなく、同一性の比較を用いることが可能なはず
              (or (clause= clause parent1)
                  (clause= clause parent2)))
            (clause-set.clauses clause-set)))) 
    (multiple-value-bind
        (new-parent1 new-parent2 resoluted-clauses)
        (resolution parent1 parent2 clause-set resolution-mode resolvent-type parent1-type parent2-type)
      (mapcar
        (lambda (clause)
          (clause-set
            (append (list clause new-parent2)
                    base-clauses
                    (list new-parent1))
            resolution-mode))
        resoluted-clauses))))

(defmethod prepare-resolution ((clause-set clause-set))
  "頂節とresolution-modeを決定し、clause-setを返却する"
  (let* ((clauses
           (clause-set.clauses clause-set))
         (conseq
           (find-if (lambda (clause) 
                      (eq :conseq (clause.clause-type clause)))
                    clauses))
         (base-clauses
           (progn
             (when (null conseq)
               (error "consequent clause is required"))
             (remove conseq clauses :test #'clause=)))
         (centerlized-clause
           (clause-from 
             conseq 
             :clause-type :center
             :used-cnt 0)))
    (when (some
            (lambda (c) (null (clause.clause-type c)))
            (clause-set.clauses clause-set))
      (error "clause type must not be null"))

    (when (< 1 
             (count-if 
               (lambda (clause)
                 (eq (clause.clause-type clause) :conseq))
               (clause-set.clauses clause-set)))
      (error "multiple consequence clause found")) 

    ;; 先に簡約してから、モードの判定を行うようにしている。
    (let* ((simplified-clause-set
             (full-simplify
               (rename
                 (clause-set
                   (cons centerlized-clause base-clauses)
                   :default))))
           (base-clauses
             (remove-if 
               (lambda (x) (eq :center (clause.clause-type x)))
               (clause-set.clauses simplified-clause-set)))
           (centerlized-clause
             (or (find-if 
                   (lambda (x) (eq :center (clause.clause-type x)))
                   (clause-set.clauses simplified-clause-set))
                 centerlized-clause))
           (prepared
             (clause-set
               (cons centerlized-clause base-clauses)
               (cond
                 ((and (every 
                         (lambda (c)
                           (or (fact-clause-p c) 
                               (rule-clause-p c)))
                         base-clauses)
                  (goal-clause-p centerlized-clause))
                  :snl)
                 (t :default)))))
      prepared)))

