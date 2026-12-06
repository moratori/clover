(defpackage clover.match.matcher
  (:use :cl
        :clover.types 
        :clover.logical-predicates
        )
  (:import-from 
    :clover.equality
    :term=
    :term/=
    :superficial=)
  (:export :match)
  )
(in-package :clover.match.matcher)


;; 現在の、単一化ベースのsubsumptionが複雑すぎ、パフォーマンスも悪いため、片方向マッチを用いる仕組みで書き直す
;; ここでは片方向マッチの道具を実装する。
;; なお、subsumptionは、次の二つの実装を行う予定。
;; theta-subsumption
;; strict-theta-subsumption

(defmethod match ((pattern vterm) (target term) &optional (binding (binding-set nil)))
  (let* ((already
           (remove-if-not
             (lambda (u)
               (term= pattern (binding.src u)))
             (binding-set.bindings binding))
          ))
    (cond
      ((null already)
       (binding-set
         (cons
           (binding pattern target)
           (binding-set.bindings binding))))
      ((some 
         (lambda (u)
           (term/= target (binding.dst u)))
         already)
       nil)
      (t
       binding))))


(defmethod match ((pattern fterm) (target fterm) &optional (binding (binding-set nil))) 
  (when (superficial= pattern target)
    (%recursive-match-inner 
      (fterm.args pattern)
      (fterm.args target)
      binding)))


(defmethod match ((pattern literal) (target literal) &optional (binding (binding-set nil))) 
  (when (superficial= pattern target)
    (%recursive-match-inner 
      (literal.args pattern)
      (literal.args target)
      binding)))

(defmethod match (pattern target &optional (binding (binding-set nil)))
  ;; default
  nil
  )


(defun %recursive-match-inner (pattern-list target-list binding)
  (loop
    :named exit
    :with local-binding := binding
    :for p-arg :in pattern-list
    :for t-arg :in target-list
    :for match-result := (match p-arg t-arg local-binding)
    :do
    (progn
      (when (null match-result)
        (return-from exit nil))
      (setf local-binding match-result))
    :finally
    (return-from exit local-binding)))


