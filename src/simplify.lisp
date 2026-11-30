(defpackage clover.simplify
  (:use :cl
        :clover.parameters
        :clover.conditions
        :clover.types 
        :clover.logical-predicates
        :clover.unify
        :clover.substitute
        )
  (:import-from :clover.equality
                :literal=)
  (:import-from :clover.lib.util
                :pairwise-find-if
                )
  (:export
    :full-simplify
    :incremental-simplify
    )
  )
(in-package :clover.simplify)


(defmethod %remove-duplicates-literal ((clause clause))
  (clause
    (remove-duplicates
      (clause.literals clause)
      :test #'literal=)
    (clause.parent1  clause)
    (clause.parent2  clause)
    (clause.unifier clause)
    (clause.clause-type clause)
    (clause.used-cnt clause)))

(defmethod condensation ((clause clause))
  (labels
      ((%condensation (literals)
         (pairwise-find-if
           (lambda (l1 l2)
             (let* ((sign-check 
                      (eq (literal.negation l1) (literal.negation l2)))
                    (mgu
                      (when sign-check
                        (handler-case
                            (find-most-general-unifier-set l1 l2)
                          (ununifiable-error (c) 
                            (declare (ignore c))
                            nil))))
                    (generated (when mgu
                                 (remove-duplicates 
                                   (mapcar
                                     (lambda (l)
                                       (apply-unifier-set l mgu))
                                     literals)
                                   :test #'literal=)))
                    (ok 
                      (and generated
                           (subsumption-clause-p
                             (clause generated) (clause literals)))))
               (values 
                 ok
                 (when ok generated))))
           literals)))
    (loop
      :named exit
      :with literals := (clause.literals clause)
      :do
      (multiple-value-bind (flag result) (%condensation literals)
        (unless flag
          (return-from 
            exit 
            (clause
              literals
              (clause.parent1  clause)
              (clause.parent2  clause)
              (clause.unifier clause)
              (clause.clause-type clause)
              (clause.used-cnt clause))))
        (setf literals result)))))


(defmethod %include-law-of-exclude-middle-p ((clause clause))
  (let ((literals (clause.literals clause)))
    (some 
      (lambda (lit1)
        (some 
          (lambda (lit2)
            (complement-literal-p lit1 lit2))
          literals))
      literals)))


(defun %remove-independent-clause (clauses)
  (let* ((predicates
           (remove-duplicates
             (mapcan
               (lambda (c)
                 (mapcar 
                   (lambda (l)
                     (cons (literal.negation l)
                           (literal.predicate l)))
                   (clause.literals c)))
               clauses)
             :test 
             (lambda (x y)
               (and (eq (car x) (car y))
                    (eq (cdr x) (cdr y))))))
         (elim-target-predicates
           (remove-if
             (lambda (p1)
               (destructuring-bind (neg1 . pred1) p1
                 (some
                   (lambda (p2)
                     (destructuring-bind (neg2 . pred2) p2
                       (and 
                         (not (eq neg1 neg2))
                         (eq pred1 pred2))))
                   predicates)))
             predicates)))
    (reduce
      (lambda (result-clauses elim-target)
        (destructuring-bind (neg . pred) elim-target
          (remove-if
            (lambda (c)
              (some
                (lambda (l)
                  (and 
                    (eq neg (literal.negation l))
                    (eq pred (literal.predicate l))))
                (clause.literals c)))
            result-clauses)))
      elim-target-predicates
      :initial-value clauses)))

(defun %remove-subsumption (clauses)
  ;; 各ペア (i<j) を1回だけ調べる。
  ;; - i が j を包摂（strict でも相互でも）→ 後ろの j を削除し、前の i を代表として残す。
  ;; - 前向きが不成立のときだけ逆向きを確認し、j が i を包摂すれば i を削除する。
  ;; これにより前向き呼び出しは各ペア1回（旧 (/= j i) 版の約半分）に減り、逆向き呼び出しは
  ;; 前向きが外れたペアのみとなる。removed フラグで既に削除済みの節を含むペアはスキップする。
  ;; 振る舞いは従来と同値: strict subsumption は順序非依存に削除し、相互包摂（変種・重複節）は
  ;; 最前の1つを代表として残す。
  (let* ((vec (coerce clauses 'vector))
         (n (length vec))
         ;; 各節をループ前に1度だけ standardize-apart(gensym リネーム)しておく。
         ;; これで全節が互いに変数素となり、ペア毎に subsumption-clause-p 内部で行っていた
         ;; clause1/clause2 の二重リネーム(O(n^2)回)をリネーム判定本体直呼びで省ける。
         ;; 戻り値は元の節を返す必要があるため、判定用 renamed と出力用 vec を分離する。
         (renamed (map 'vector #'clover.rename:rename vec))
         (removed (make-array n :initial-element nil)))
    (loop :for i :below n :do
      (loop :for j :from (1+ i) :below n :do
        (unless (or (aref removed i) (aref removed j))
          (cond
            ((clover.unify::%subsumption-clause-p-renamed-in-advance (aref renamed i) (aref renamed j))
             (setf (aref removed j) t))
            ((clover.unify::%subsumption-clause-p-renamed-in-advance (aref renamed j) (aref renamed i))
             (setf (aref removed i) t))))))
    (loop :for i :below n
          :unless (aref removed i)
          :collect (aref vec i))))

(defun %remove-subsumption-incremental (clauses)
  ;; 直近で生成された center節に限って他の節に対して subsumption規則を実行する
  ;; フルフルのsubsumptionは非常に重たい処理なので、本実装を用いる 
  ;; 直近生成の :center 節だけを他節と照合(前提: 非center節は既に相互 subsumption-free)。 
  (let* ((vec  (coerce clauses 'vector))
         (n    (length vec))
         (cidx (position :center vec :key #'clause.clause-type)))
    (if (null cidx)
        clauses
        (let ((rc      (clover.rename:rename (aref vec cidx)))  ; ★ center だけ 1回 rename(fresh gensym)
              (removed (make-array n :initial-element nil)))
          (loop :for j :below n :do
            (when (and (/= j cidx) (not (aref removed cidx)) (not (aref removed j)))
              (let ((bj (aref vec j)))                          ; base[j] は未 rename のまま渡す
                (cond
                  ;; center が base[j] を包摂?  (rc の変数は gensym なので bj と必ず変数素)
                  ((clover.unify::%subsumption-clause-p-renamed-in-advance rc bj)
                   (setf (aref removed j) t))
                  ;; base[j] が center を包摂?
                  ((clover.unify::%subsumption-clause-p-renamed-in-advance bj rc)
                   (setf (aref removed cidx) t))))))
          (loop :for i :below n :unless (aref removed i) :collect (aref vec i))))))

(defun %remove-alphabet-equal-clause (clauses)
  (loop 
    :for target-clause :in clauses
    :for i :from 0
    :for alphabet-clause := 
    (loop
      :named exit
      :for clause :in clauses
      :for j :from 0
      :if (and (> j i)
               (alphabet-equivalent-p clause target-clause))
      :do (return-from exit t))
    :if (not alphabet-clause)
    :collect target-clause))


(defmethod full-simplify ((clause clause))
  (condensation
    (%remove-duplicates-literal clause)))

(defmethod full-simplify ((clause-set clause-set))
  (let* ((clauses 
           (clause-set.clauses clause-set))
         (next-clauses ;; 重複リテラルの削除
           (mapcar #'full-simplify clauses))
         (next-clauses ;; トートロジーを含む節の削除
           (remove-if #'%include-law-of-exclude-middle-p next-clauses))
         (next-clauses ;; subsumption
           (%remove-subsumption next-clauses))
         (next-clauses ;; アルファベット同値な節ペアのうち1つを削除
           (%remove-alphabet-equal-clause next-clauses))
         (next-clauses ;; 単一述語の除去
           (%remove-independent-clause next-clauses)))
    (clause-set
      next-clauses
      (clause-set.resolution-mode clause-set))))


(defmethod incremental-simplify ((clause clause))
  ;; 節についてはfullと同じ
  (full-simplify clause))

(defmethod incremental-simplify :before ((clause-set clause-set))
  (when (< 1 (count-if 
              (lambda (c) 
                (eq (clause.clause-type c) :center))
              (clause-set.clauses clause-set)))
    (error (make-condition 'multiple-clause-found
                           :message ":center"))))

(defmethod incremental-simplify ((clause-set clause-set))
  ;; 実行コストの高い subsumption 規則については特別な実装に差し替える
  (let* ((clauses 
           (clause-set.clauses clause-set))
         (next-clauses ;; 重複リテラルの削除
           (mapcar #'incremental-simplify clauses))
         (next-clauses ;; トートロジーを含む節の削除
           (remove-if #'%include-law-of-exclude-middle-p next-clauses))
         (next-clauses ;; subsumption
           (%remove-subsumption-incremental next-clauses))
         (next-clauses ;; アルファベット同値な節ペアのうち1つを削除
           (%remove-alphabet-equal-clause next-clauses))
         (next-clauses ;; 単一述語の除去
           (%remove-independent-clause next-clauses)))
    (clause-set
      next-clauses
      (clause-set.resolution-mode clause-set))))

