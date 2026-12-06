(defpackage clover.subsumption
  (:use :cl
        :clover.conditions
        :clover.logical-predicates
        :clover.types)
  (:import-from 
    :clover.unification.unify
    :find-most-general-unifier-set)
  (:import-from 
    :clover.equality
    :term=
    :term/=)
  (:import-from 
    :clover.parser
    :%intern-symbol-to-specified-package)
  (:import-from 
    :clover.rename
    :rename) 
  (:import-from 
    :clover.unification.substitute 
    :apply-unifier-set)
  (:import-from
    :clover.match.matcher
    :match
    )
  (:export
    :subsumption-clause-p
    :alphabet-equivalent-p 

    :theta-subsume-p
    :strict-theta-subsume-p
    )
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



(defun %unifier-consistent-with-p (unifier others)
  ;; unifier が others(unifier のリスト)の全要素と整合するか。
  ;; 整合 = src が一致するなら dst も一致する
  ;; (consistent-unifier-set-p の対ごとの判定条件と同一)。
  (let ((src (unifier.src unifier))
        (dst (unifier.dst unifier)))
    (every
      (lambda (target)
        (or (term/= src (unifier.src target))
            (term= dst (unifier.dst target))))
      others)))

(defun %consistent-extension-p (consistent-acc new-unifiers)
  ;; 整合済みと仮定する consistent-acc(unifier のリスト)に new-unifiers を加えても
  ;; 整合かを増分的に判定する。acc 同士は整合済みなので再検査せず、
  ;; (1) new 同士 と (2) new × acc のみを確認する。
  ;; 結果は consistent-unifier-set-p(acc ∪ new) と同値(整合条件は対称)だが、
  ;; O(|acc∪new|^2) ではなく O(|new| * (|new| + |acc|)) で済む。
  (loop :for (u . rest) :on new-unifiers
        :always (and (%unifier-consistent-with-p u rest)
                     (%unifier-consistent-with-p u consistent-acc))))
 

(defmethod subsumption-clause-p ((clause1 clause) (clause2 clause))
  ;; {P(x), Q(x)}
  ;; {P(A), P(B), Q(B)}
  ;; ((unifier unifier) (unifier))
  ;; clause1 と clause2 を standardize-apart(互いに変数素化)してから判定本体へ委譲する。
  (%subsumption-clause-p-renamed-in-advance (rename clause1) clause2))


(defun %subsumption-clause-p-renamed-in-advance (renamed-clause1 renamed-clause2)
  ;; subsumption-clause-p の判定本体。呼び出し側で renamed-clause1 と renamed-clause2 が
  ;; 既に standardize-apart 済み(互いに変数素)であることを前提とし、内部でのリネームを行わない。
  ;; これにより %remove-subsumption のような O(n^2) のペア走査で、各節のリネームを
  ;; ループ前に1度だけ行い、ペア毎の二重リネームを省くことができる。
  ;; subsumption の真偽はリネーム不変なので、結果は従来の subsumption-clause-p と同値。
  (when (<= (clause-length renamed-clause1)
            (clause-length renamed-clause2))
    (let ((found-isolated-literal nil)
          (mgu-list-for-each-literal nil))
      (loop
        :named exit
        :for literal1 :in (clause.literals renamed-clause1)
        :for mgu-list := 
          (loop
            :for literal2 :in (clause.literals renamed-clause2)
            :for mgu := (when  (eq (literal.negation literal1)
                                   (literal.negation literal2))
                          (find-most-general-unifier-set literal1 literal2))
            :if mgu
            :collect mgu)
        :do
        (cond
          ((null mgu-list)
           (setf found-isolated-literal t)
           (return-from exit) )
          (t
           (push mgu-list mgu-list-for-each-literal))))
      (unless found-isolated-literal
        ;; 各 literal1 に candidate mgu を1つ割り当てる組合せを探索する。
        ;; 全タプルを列挙してから整合性を見る(find-in-cartesian)のではなく、
        ;; 累積 unifier acc を持ち回り、割り当てるたびに部分割り当ての整合性を
        ;; 確認して、矛盾した時点でその枝を枝刈りする。
        ;; （整合的な集合の部分集合は必ず整合的なので、矛盾した部分割り当てを
        ;;   含む完全タプルは必ず矛盾する＝枝刈りで解を取りこぼさない。）
        ;; これにより同一述語の長い節で発生する m^n のデカルト積爆発を抑える。
        ;; acc は常に整合済みなので、整合性確認は新規 unifier を acc に対して照合する
        ;; 増分判定(%consistent-extension-p)で行い、毎回 acc 全体を再検査しない。
        (labels ((search-assignment (remaining-mgu-lists acc)
                   (if (null remaining-mgu-lists)
                       ;; 全 literal1 に割り当て済み。acc は整合的なので、
                       ;; 実体に適用して clause2 の部分集合かを最終検証する。
                       (clause-subset
                         (apply-unifier-set renamed-clause1 (unifier-set acc))
                         renamed-clause2)
                       ;; 次の literal1 の候補 mgu を順に試す。
                       (some
                         (lambda (mgu)
                           (let ((new-unifiers (unifier-set.unifiers mgu)))
                             (and
                               (%consistent-extension-p acc new-unifiers)
                               (search-assignment (cdr remaining-mgu-lists)
                                                  (append acc new-unifiers)))))
                         (car remaining-mgu-lists)))))
          (search-assignment mgu-list-for-each-literal nil))))))

 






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
    (and (subsumption-clause-p dummy-clause2 dummy-clause1)
         (subsumption-clause-p dummy-clause1 dummy-clause2))))

(defmethod alphabet-equivalent-p ((clause1 clause) (clause2 clause))
  (and (subsumption-clause-p clause2 clause1)
       (subsumption-clause-p clause1 clause2)))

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
