(defpackage clover.opener
  (:use :cl
        :clover.parameters
        :clover.conditions
        :clover.types 
        :clover.logical-predicates
        :clover.unify
        :clover.simplify
        :clover.rename
        :clover.substitute
        )
  (:import-from :clover.resolution
                :resolution-wrapper
                :factoring-wrapper)
  (:export
    :opener))
(in-package :clover.opener)



(defgeneric opener (clause-set resolution-mode)
  (:documentation 
   "探索すべき 節集合の候補 を返却する。"))


(defmethod opener :around ((clause-set clause-set) resolution-mode)
  (call-next-method 
    (incremental-simplify
      (rename clause-set))
    resolution-mode))


(defmethod opener :before ((clause-set clause-set) resolution-mode)
  (when (< 1 (count-if 
               (lambda (c) 
                 (eq (clause.clause-type c) :center))
               (clause-set.clauses clause-set)))
    (error (make-condition 'multiple-clause-found
                           :message ":center"))))


(defmethod opener ((clause-set clause-set) (resolution-mode (eql :default)))
  (let* ((clauses 
           (clause-set.clauses clause-set))
         (center-clause
           (find-if 
             (lambda (c) (eq (clause.clause-type c) :center))
             clauses))) 
    (when center-clause
      (let ((generated-by-resolution
              (loop
                :for clause :in clauses
                :for clause-type := (clause.clause-type clause)
                :unless (eq clause-type :center)
                :append 
                (resolution-wrapper
                  clause-set
                  center-clause
                  clause
                  resolution-mode
                  (lambda (x) :center)
                  (lambda (x) :resolvent)
                  (lambda (x) clause-type))))
            (generated-by-factoring
              (factoring-wrapper
                clause-set
                center-clause
                resolution-mode
                (lambda (x) :center)
                (lambda (x) :resolvent))))
        (append
          generated-by-resolution
          generated-by-factoring)))))


(defmethod opener ((clause-set clause-set) (resolution-mode (eql :snl)))
  (let* ((clauses 
           (clause-set.clauses clause-set))
         (center-clause
           (find-if 
             (lambda (c) (eq (clause.clause-type c) :center))
             clauses))) 
    (when center-clause
      (loop
        :for clause :in clauses
        :for clause-type := (clause.clause-type clause)
        :if (eq clause-type :premise)
        :append
        (resolution-wrapper
          clause-set
          center-clause
          clause
          resolution-mode
          (lambda (x) :center)
          (lambda (x) :resolvent)
          (lambda (x) :premise))))))
 
