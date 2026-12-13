(defpackage clover.forward-chaining
  (:use :cl
        :clover.types 
        :clover.logical-predicates
        )
  (:import-from
    :clover.match.matcher
    :match)
  (:import-from
    :clover.match.instantiate
    :apply-binding
    :apply-binding-set)
  (:export
    :forward-chaining
    )
  )
(in-package :clover.forward-chaining)

;; あらかじめ、can-forward-chaining-p で確認が取れた節集合を与えること

(defun divide (clause-set)
  (loop
    :with facts := nil
    :with rules := nil
    :with others := nil
    :for each in (clause-set.clauses clause-set)
    :do
    (cond 
      ((fact-clause-p each)
       (push each facts))
      ((rule-clause-p each)
       (push each rules))
      (t (push each others)))
    :finally
    (return (values facts rules others))))

(defun fact-literal-to-hash-key (literal)
  ;; factは全てground
  ;; シンボルのリストは、common lisp のハッシュテーブルでキーにできる
  (cons (literal.predicate literal)
        (mapcar
          #'constant.value
          (literal.args literal))))


(defmethod generate-new-fact ((rule clause) htable)
  (let* ((clauses (clause.literals rule))
         (head-literal
          (find-if (lambda (x) (eq (literal.negation x) nil)) clauses))
         (rest-literal
           (remove-if-not (lambda (x) (eq t (literal.negation x))) clauses)))
    (labels
        ((inner (literals-list binding-set)
           (if (null literals-list)
               (let ((tmp 
                       (apply-binding-set head-literal binding-set)))
                 (if (gethash (fact-literal-to-hash-key tmp) htable) nil
                     (list tmp)))
               (let (result)
                 (destructuring-bind (rule-first . rests) literals-list
                   (with-hash-table-iterator (next htable)
                     (loop
                       (multiple-value-bind (present _ value) (next)
                         (declare (ignore _))
                         (unless present (return))
                         (let ((match-result 
                                 (match (flip-negation rule-first) value binding-set)))
                           (when match-result
                             (setf result (nconc result (inner rests match-result)))))))))
                 result))))
      (inner 
        rest-literal 
        (binding-set nil)))))


(defmethod forward-chaining ((clause-set clause-set))
  (multiple-value-bind (facts rules others) (divide clause-set)
    (if (null rules) 
        clause-set
        (let ((already-generated-facts
                (make-hash-table :test #'equal)))
          (loop 
            :for each-clause :in facts
            :for literal := (first (clause.literals each-clause))
            :for key-for-each := (fact-literal-to-hash-key literal)
            :do (setf (gethash key-for-each already-generated-facts) literal))

            ;; 新しい事実が生成されなくなるまで、ループを行う。
          (loop
            :with finish := nil
            :until finish
            :do
            (progn
              (loop
                :with generated := nil
                :for rule :in rules
                :for new-fact := (generate-new-fact rule already-generated-facts) ;; return literal
                :if new-fact
                :do
                (progn
                  (setf generated t)
                  (loop
                    :for nf :in new-fact
                    :do
                    (setf (gethash (fact-literal-to-hash-key nf) already-generated-facts) nf)))
                :finally
                (unless generated
                  (setf finish t))))
            :finally
            ;; clause-setを返却する
            (let ((base others))
              ;; 生成された事実を追加。既存のものも含む
              (maphash 
                (lambda (_ v)
                  (declare (ignore _))
                  (push 
                    (clause 
                      (list v)) base))
                already-generated-facts)
              (return
                (clause-set
                  (append base rules)))))))))


