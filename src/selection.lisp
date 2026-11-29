(defpackage clover.selection
  (:use :cl
        :clover.parameters
        :clover.conditions
        :clover.types 
        :clover.logical-predicates
        :clover.unify
        )
  (:export
    :count-resolvable-clauses
    :select-literal
    )
  )
(in-package :clover.selection)


(defgeneric count-resolvable-clauses (literal clause-set)
  (:documentation 
   "当該リテラルは、どれくらいの数、clause-set 中に相方がいるか。数える。
    数が多いものを使ってしまうと、早期に探索空間が爆発するおそれが高まる"))

(defmethod count-resolvable-clauses ((literal literal) (clause-set clause-set))
  ;; 前提として、リテラルと節集合間で変数の共有がないこと。
  (let ((literal-negation (literal.negation literal))
        (clauses (clause-set.clauses clause-set)))
    (count-if
      (lambda (target)
        (some
          (lambda (target-literal)
            (and 
              (not (eq literal-negation (literal.negation target-literal)))
              (handler-case 
                  (find-most-general-unifier-set
                    literal target-literal)
                (ununifiable-error (e) nil))))
          (clause.literals target)))
      (if (eql (clause-set.resolution-mode clause-set) :snl)
          (remove-if-not
            (lambda (x) (eql (clause.clause-type x) :premise))
            clauses)
          clauses))))


(defgeneric select-literal (clause clause-set)
  (:documentation 
   "clause中のどのリテラルを選択するのが最も適当か、clause-setの内容を踏まえて決定する。")
  )

(defmethod select-literal ((clause clause) (clause-set clause-set))
  (let* ((literals-order-by-resolvable-count
           (stable-sort 
             (copy-list (clause.literals clause))
                 (lambda (x y)
                   (< (count-resolvable-clauses x clause-set)
                      (count-resolvable-clauses y clause-set)))))
         (using-function
           (find-if 
             (lambda (x) (not (all-argument-variable-p x)))
             literals-order-by-resolvable-count)))
    (if using-function using-function (first literals-order-by-resolvable-count))))


