(defpackage clover.subsumption
  (:use :cl
        :clover.types)
  (:import-from 
    :clover.parser
    :%intern-symbol-to-specified-package)
  (:import-from
    :clover.match.matcher
    :match)
  (:export
    :theta-subsume-p
    :strict-theta-subsume-p 
    :alphabet-equivalent-p)
  )
(in-package :clover.subsumption)


(defun %theta-subsume-p (c1 c2 strict-flag)
  (let* ((c1-literals (clause.literals c1))
         (c2-literals (clause.literals c2)))
    (labels
        ((inner (c1-literals c2-literals used-indexes current-match-result)
           (if (null c1-literals)
               t
               (destructuring-bind (head . rests) c1-literals
                 (some 
                   (lambda (idx c2l)
                     (let ((match-result (match head c2l current-match-result)))
                       (and
                         (or (not strict-flag) (not (find idx used-indexes)))
                         match-result
                         (inner rests c2-literals (cons idx used-indexes) match-result))))
                   (loop :for i :from 0 :below (length c2-literals) :collect i)
                   c2-literals)))))
      (inner c1-literals c2-literals nil (binding-set nil)))))

(defmethod theta-subsume-p ((c1 clause) (c2 clause))
  (%theta-subsume-p c1 c2 nil))

(defmethod strict-theta-subsume-p ((c1 clause) (c2 clause))
  (%theta-subsume-p c1 c2 t))




(defmethod alphabet-equivalent-p ((term1 term) (term2 term))
  (let* ((dummy-pred
           (%intern-symbol-to-specified-package
             "DUMMYPRED"))
         (dummy-clause1 
          (clause
            (list (literal nil dummy-pred (list term1)))))
         (dummy-clause2
          (clause
            (list (literal nil dummy-pred (list term2))))))
    (and (theta-subsume-p dummy-clause2 dummy-clause1)
         (theta-subsume-p dummy-clause1 dummy-clause2))))

(defmethod alphabet-equivalent-p ((clause1 clause) (clause2 clause))
  (and (strict-theta-subsume-p clause2 clause1)
       (strict-theta-subsume-p clause1 clause2)))

(defmethod alphabet-equivalent-p ((clause-set1 clause-set) (clause-set2 clause-set))
  (and 
    (null (set-difference 
            (clause-set.clauses clause-set1)
            (clause-set.clauses clause-set2)
            :test #'alphabet-equivalent-p))
    (null (set-difference 
            (clause-set.clauses clause-set2)
            (clause-set.clauses clause-set1)
            :test #'alphabet-equivalent-p))))

(defun %alphabet-equivalent-p-for-rule-or-eq (rule1-src rule1-dst rule2-src rule2-dst)
  ;; 規則/等式 (src -> dst) のアルファ同値判定。
  ;; src と dst を1つの結合項 §(src, dst) にまとめ、その項レベル alphabet-equivalent-p に帰着する。
  ;; こうすると src と dst をまたぐ変数対応（自由変数・共有変数・同変数/別変数の区別）が、
  ;; 単一の変数全単射として一括かつ正確に扱われる。
  ;; § には衝突を避けるためのダミー関数記号を用い、両辺で同一の記号を使う。
  (let ((pair-symbol
          (%intern-symbol-to-specified-package "DUMMYRULEOREQPAIR")))
    (alphabet-equivalent-p
      (fterm pair-symbol (list rule1-src rule1-dst))
      (fterm pair-symbol (list rule2-src rule2-dst)))))


(defmethod alphabet-equivalent-p ((rewrite-rule1 rewrite-rule) (rewrite-rule2 rewrite-rule))
  (let* ((rule1-src (rewrite-rule.src rewrite-rule1))
         (rule1-dst (rewrite-rule.dst rewrite-rule1))
         (rule2-src (rewrite-rule.src rewrite-rule2))
         (rule2-dst (rewrite-rule.dst rewrite-rule2)))
    (%alphabet-equivalent-p-for-rule-or-eq rule1-src rule1-dst rule2-src rule2-dst)))

(defmethod alphabet-equivalent-p ((rewrite-rule-set1 rewrite-rule-set) (rewrite-rule-set2 rewrite-rule-set))
  (and 
    (null (set-difference 
            (rewrite-rule-set.rewrite-rules rewrite-rule-set1)
            (rewrite-rule-set.rewrite-rules rewrite-rule-set2)
            :test #'alphabet-equivalent-p))
    (null (set-difference 
            (rewrite-rule-set.rewrite-rules rewrite-rule-set2)
            (rewrite-rule-set.rewrite-rules rewrite-rule-set1)
            :test #'alphabet-equivalent-p))))

(defmethod alphabet-equivalent-p ((equation1 equation) (equation2 equation))
  (let* ((eq1-left (equation.left equation1))
         (eq1-right (equation.right equation1))
         (eq2-left (equation.left equation2))
         (eq2-right (equation.right equation2)))
    (and
      (eq (equation.negation equation1)
          (equation.negation equation2))
      (or
        (%alphabet-equivalent-p-for-rule-or-eq
          eq1-left eq1-right eq2-left eq2-right)
        (%alphabet-equivalent-p-for-rule-or-eq
          eq1-left eq1-right eq2-right eq2-left)))))

(defmethod alphabet-equivalent-p ((equation-set1 equation-set) (equation-set2 equation-set))
  (and 
    (null (set-difference 
            (equation-set.equations equation-set1)
            (equation-set.equations equation-set2)
            :test #'alphabet-equivalent-p))
    (null (set-difference 
            (equation-set.equations equation-set2)
            (equation-set.equations equation-set1)
            :test #'alphabet-equivalent-p)))) 
