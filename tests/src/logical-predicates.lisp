(defpackage clover.tests.logical-predicates
  (:use :cl
        :clover.types
        :clover.logical-predicates
        :1am)
  (:import-from :clover.equality
                :term=
                :term/=
                :literal=))
(in-package :clover.tests.logical-predicates)



(test clover.tests.logical-predicates.term=
      (is (term= (vterm 'x) (vterm 'x)))
      (is (term/= (vterm 'x) (vterm 'y)))
      (is (term= (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y))))) 
                 (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y)))))))
      (is (term/= (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y))))) 
                      (fterm 'f (list (vterm 'x) (fterm 'h (list (vterm 'y)))))))
      )


(test clover.tests.logical-predicates.clause-subset.test1
      (is (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))
                (literal t   'R (list (vterm 'x)))))))
      (is (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))
                (literal nil 'R (list (vterm 'x)))))))
      (is (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                (literal nil 'Q (list (vterm 'x)))
                (literal t   'R (list (vterm 'x)))))))
      (is (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                (literal nil 'Q (list (vterm 'x)))
                (literal nil 'R (list (vterm 'x)))))))
      )

(test clover.tests.logical-predicates.clause-subset.test2
      (is (not (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'y) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))
                (literal t   'R (list (vterm 'x))))))))
      (is (not (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'z)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))
                (literal nil 'R (list (vterm 'x))))))))
      (is (not (clause-subset
                 (clause 
                   (list
                     (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                     (literal nil 'Q (list (vterm 'x)))))
                 (clause 
                   (list
                     (literal nil 'S (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                     (literal nil 'T (list (vterm 'x)))
                     (literal t   'R (list (vterm 'x))))))))
      (is (not (clause-subset
                 (clause 
                   (list
                     (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                     (literal nil 'Q (list (vterm 'x)))))
                 (clause 
                   (list
                     (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'z)))))
                     (literal nil 'Q (list (vterm 'x)))
                     (literal nil 'R (list (vterm 'x))))))))
      )


(test clover.tests.logical-predicates.literal=

      (is (literal= (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))
                    (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))))

      (is (not (literal= (literal nil 'P (list (vterm 'x) (vterm 'w) (vterm 'z)))
                         (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z))))))
      
      (is (not (literal= (literal t 'P (list (vterm 'x) (vterm 'w) (vterm 'z)))
                         (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z))))))

      (is (not (literal= (literal nil 'P (list (vterm 'x) (vterm 'w) (vterm 'z) (fterm 'f (list (vterm 'v)))))
                         (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z))))))
      )

(test clover.tests.logical-predicates.horn-p

      (is (horn-p (clause (list (literal nil 'P nil)))))
      (is (horn-p (clause (list (literal nil 'P nil)
                                       (literal t 'Q nil)
                                       (literal t 'R nil)))))
      (is (not (horn-p (clause (list (literal nil 'P nil)
                                            (literal nil 'Q nil)
                                            (literal t 'R nil))))))
      (is (clause-set (list (clause (list (literal nil 'P nil))))))
      (is (clause-set (list (clause (list (literal nil 'P nil)))
                            (clause (list (literal t 'Q nil)))))) 
      )


(test clover.tests.logical-predicates.include-law-of-exclude-middle-p

      (is (include-law-of-exclude-middle-p
            (clause (list (literal nil 'P (list (fterm 'g (list (vterm 'x)))))
                          (literal t 'P   (list (fterm 'g (list (vterm 'x)))))))))

      (is (not (include-law-of-exclude-middle-p
                 (clause (list (literal nil 'P (list (fterm 'g (list (vterm 'x)))
                                                     (fterm 'h (list (vterm 'x)))))
                               (literal t 'P   (list (fterm 'g (list (vterm 'x))))))))))

      (is (not (include-law-of-exclude-middle-p
                 (clause (list 
                           (literal nil 'P   (list (fterm 'g (list (vterm 'x)))))
                           (literal t 'P (list (fterm 'g (list (vterm 'x)))
                                                 (fterm 'h (list (vterm 'x))))))))))

      )


;;; ----------------------------------------------------------------------
;;; ground-p : 変数を1つも含まないか（項・リテラル・節）
;;; ----------------------------------------------------------------------

(test clover.tests.logical-predicates.ground-p.term

      ;; 変数は ground ではない
      (is (not (ground-p (vterm 'x))))

      ;; 定数は ground
      (is (ground-p (constant 'A)))

      ;; 引数がすべて ground な関数項は ground（入れ子でも）
      (is (ground-p (fterm 'f (list (constant 'A) (constant 'B)))))
      (is (ground-p (fterm 'f (list (fterm 'g (list (constant 'A)))))))

      ;; 変数を1つでも含む関数項は ground ではない
      (is (not (ground-p (fterm 'f (list (vterm 'x))))))
      (is (not (ground-p (fterm 'f (list (constant 'A) (vterm 'x))))))

      ;; 入れ子の奥にある変数も見つける
      (is (not (ground-p (fterm 'f (list (constant 'A)
                                         (fterm 'g (list (fterm 'h (list (vterm 'x))))))))))
      )

(test clover.tests.logical-predicates.ground-p.literal

      ;; 引数がすべて ground なリテラルは ground
      (is (ground-p (literal nil 'P (list (constant 'A)))))
      (is (ground-p (literal nil 'P (list (constant 'A)
                                          (fterm 'f (list (constant 'B)))))))

      ;; 引数のない述語は ground
      (is (ground-p (literal nil 'P nil)))

      ;; 否定の有無は結果に関係しない
      (is (ground-p (literal t 'P (list (constant 'A)))))
      (is (not (ground-p (literal t 'P (list (vterm 'x))))))

      ;; 変数を1つでも含むリテラルは ground ではない
      (is (not (ground-p (literal nil 'P (list (vterm 'x))))))
      (is (not (ground-p (literal nil 'P (list (constant 'A) (vterm 'x))))))
      (is (not (ground-p (literal nil 'P (list (fterm 'f (list (vterm 'x))))))))

      ;; 等式（literal のサブタイプ）も、左辺と右辺の両方を見る
      (is (ground-p (equation nil (constant 'A) (fterm 'f (list (constant 'B))))))
      (is (not (ground-p (equation nil (vterm 'x) (constant 'A)))))
      (is (not (ground-p (equation nil (constant 'A) (vterm 'x)))))
      (is (not (ground-p (equation t (constant 'A) (fterm 'f (list (vterm 'x)))))))
      )

(test clover.tests.logical-predicates.ground-p.clause

      ;; リテラルがすべて ground な節は ground
      (is (ground-p (clause (list (literal nil 'P (list (constant 'A)))))))
      (is (ground-p (clause (list (literal t   'P (list (constant 'A)))
                                  (literal nil 'Q (list (constant 'A) (constant 'B)))))))

      ;; 空節は変数を含まないので ground
      (is (ground-p (clause nil)))

      ;; 変数を含むリテラルが1つでもあれば ground ではない
      (is (not (ground-p (clause (list (literal nil 'P (list (vterm 'x))))))))
      (is (not (ground-p (clause (list (literal t   'P (list (constant 'A)))
                                       (literal nil 'Q (list (constant 'A) (vterm 'x))))))))
      (is (not (ground-p (clause (list (literal t   'P (list (fterm 'f (list (vterm 'x)))))
                                       (literal nil 'Q (list (constant 'A))))))))
      )


;;; ----------------------------------------------------------------------
;;; head-variables-bound-p : Horn 節で、頭部（正のリテラル）の変数が
;;; すべて本体（負のリテラル）に現れるか（range-restricted）
;;; ----------------------------------------------------------------------

(test clover.tests.logical-predicates.head-variables-bound-p.fact
      (flet ((bound-p (literals)
               (head-variables-bound-p (clause literals))))

        ;; 事実（本体が空の節）は、頭部に変数がなければ真
        (is (bound-p (list (literal nil 'LOGIN (list (constant 'VENDORACCT) (constant 'VPNGW))))))
        (is (bound-p (list (literal nil 'P (list (fterm 'f (list (constant 'A))))))))
        (is (bound-p (list (literal nil 'P nil))))

        ;; 変数を含む事実は偽（本体がないので、頭部の変数はどこにも現れない）
        (is (not (bound-p (list (literal nil 'P (list (vterm 'x)))))))
        (is (not (bound-p (list (literal nil 'P (list (constant 'A) (vterm 'x)))))))
        (is (not (bound-p (list (literal nil 'P (list (fterm 'f (list (vterm 'x)))))))))))

(test clover.tests.logical-predicates.head-variables-bound-p.fact-agrees-with-ground-p
      ;; 事実については、head-variables-bound-p と ground-p の答えが一致する
      (dolist (fact (list
                      (clause (list (literal nil 'P (list (constant 'A)))))
                      (clause (list (literal nil 'P (list (constant 'A) (constant 'B)))))
                      (clause (list (literal nil 'P (list (fterm 'f (list (constant 'A)))))))
                      (clause (list (literal nil 'P nil)))
                      (clause (list (literal nil 'P (list (vterm 'x)))))
                      (clause (list (literal nil 'P (list (constant 'A) (vterm 'x)))))
                      (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'x)))))))))
        (is (eq (not (ground-p fact))
                (not (head-variables-bound-p fact))))))

(test clover.tests.logical-predicates.head-variables-bound-p.rule-bound
      (flet ((bound-p (literals)
               (head-variables-bound-p (clause literals))))
        (let ((x (vterm 'x))
              (y (vterm 'y))
              (z (vterm 'z)))

          ;; !q(x) | p(x)
          (is (bound-p (list (literal t   'Q (list x))
                             (literal nil 'P (list x)))))

          ;; 推移律 !reach(x,y) | !reach(y,z) | reach(x,z)
          ;; 頭部の変数 x と z が、別々の本体リテラルに現れる
          (is (bound-p (list (literal t   'REACH (list x y))
                             (literal t   'REACH (list y z))
                             (literal nil 'REACH (list x z)))))

          ;; 頭部が変数を含まない: !q(x) | p(A)
          (is (bound-p (list (literal t   'Q (list x))
                             (literal nil 'P (list (constant 'A))))))

          ;; 本体にしか現れない変数があってもよい: !q(x,y) | p(x)
          (is (bound-p (list (literal t   'Q (list x y))
                             (literal nil 'P (list x)))))

          ;; 同じ変数が頭部に2回現れる: !q(x) | p(x,x)
          (is (bound-p (list (literal t   'Q (list x))
                             (literal nil 'P (list x x)))))

          ;; 本体の関数項の奥に現れる変数も、現れたものとして数える: !q(f(x)) | p(x)
          (is (bound-p (list (literal t   'Q (list (fterm 'f (list x))))
                             (literal nil 'P (list x)))))

          ;; 頭部の関数項の奥にある変数も調べる: !q(x) | p(f(x))
          (is (bound-p (list (literal t   'Q (list x))
                             (literal nil 'P (list (fterm 'f (list x)))))))

          ;; リテラルの並び順に依らない（頭部が先頭）: p(x) | !q(x)
          (is (bound-p (list (literal nil 'P (list x))
                             (literal t   'Q (list x)))))

          ;; リテラルの並び順に依らない（頭部が中央）: !q(x) | p(x,y) | !r(y)
          (is (bound-p (list (literal t   'Q (list x))
                             (literal nil 'P (list x y))
                             (literal t   'R (list y))))))))

(test clover.tests.logical-predicates.head-variables-bound-p.rule-unbound
      (flet ((bound-p (literals)
               (head-variables-bound-p (clause literals))))
        (let ((x (vterm 'x))
              (y (vterm 'y))
              (z (vterm 'z)))

          ;; 頭部の変数が本体に現れない: !q(x) | p(y)
          (is (not (bound-p (list (literal t   'Q (list x))
                                  (literal nil 'P (list y))))))

          ;; 頭部の変数の一部だけが本体に現れる: !q(x) | p(x,y)
          (is (not (bound-p (list (literal t   'Q (list x))
                                  (literal nil 'P (list x y))))))

          ;; 本体が複数あっても、どれにも現れない変数がある: !q(x) | !r(x,y) | p(x,z)
          (is (not (bound-p (list (literal t   'Q (list x))
                                  (literal t   'R (list x y))
                                  (literal nil 'P (list x z))))))

          ;; 頭部の関数項の奥にある変数が本体に現れない: !q(x) | p(f(y))
          (is (not (bound-p (list (literal t   'Q (list x))
                                  (literal nil 'P (list (fterm 'f (list y))))))))

          ;; 本体が変数を含まない: !q(A) | p(x)
          (is (not (bound-p (list (literal t   'Q (list (constant 'A)))
                                  (literal nil 'P (list x))))))

          ;; リテラルの並び順に依らない（頭部が先頭）: p(x,y) | !q(x)
          (is (not (bound-p (list (literal nil 'P (list x y))
                                  (literal t   'Q (list x)))))))))

(test clover.tests.logical-predicates.head-variables-bound-p.non-horn
      ;; 正のリテラルが2つ以上ある節（Horn 節でない節）は、変数の現れ方に関わらず偽。
      ;; 実装が最初に horn-p を調べていることに合わせた期待値。
      (flet ((bound-p (literals)
               (head-variables-bound-p (clause literals))))
        (let ((x (vterm 'x)))

          ;; p(x) | q(x) | !r(x) : どちらの正のリテラルの変数も、本体に現れている
          (is (not (bound-p (list (literal nil 'P (list x))
                                  (literal nil 'Q (list x))
                                  (literal t   'R (list x))))))

          ;; p(A) | q(A) : 変数を含まなくても偽
          (is (not (bound-p (list (literal nil 'P (list (constant 'A)))
                                  (literal nil 'Q (list (constant 'A))))))))))

(test clover.tests.logical-predicates.head-variables-bound-p.no-head
      ;; 頭部のない節（ゴール節と空節）は真。
      ;; 「頭部の変数がすべて本体に現れる」は、頭部の変数が1つもなければ成り立つため。
      (flet ((bound-p (literals)
               (head-variables-bound-p (clause literals))))
        (let ((x (vterm 'x))
              (y (vterm 'y)))

          ;; ゴール節 !p(x)
          (is (bound-p (list (literal t 'P (list x)))))

          ;; ゴール節 !p(x) | !q(y)
          (is (bound-p (list (literal t 'P (list x))
                             (literal t 'Q (list y)))))

          ;; ゴール節 !p(A)
          (is (bound-p (list (literal t 'P (list (constant 'A))))))

          ;; 空節
          (is (bound-p nil)))))


;;; ----------------------------------------------------------------------
;;; not-use-function-p : 関数項（引数を持つ関数記号の項）を1つも含まないか
;;; 変数と定数だけでできていれば真。
;;; ----------------------------------------------------------------------

(test clover.tests.logical-predicates.not-use-function-p.term

      ;; 変数と定数は、関数項ではない
      (is (not-use-function-p (vterm 'x)))
      (is (not-use-function-p (constant 'A)))

      ;; 関数項は偽（引数が変数でも定数でも）
      (is (not (not-use-function-p (fterm 'f (list (vterm 'x))))))
      (is (not (not-use-function-p (fterm 'f (list (constant 'A))))))
      (is (not (not-use-function-p (fterm 'f (list (constant 'A) (vterm 'x))))))
      (is (not (not-use-function-p (fterm 'f (list (fterm 'g (list (constant 'A))))))))
      )

(test clover.tests.logical-predicates.not-use-function-p.literal

      ;; 引数が変数と定数だけのリテラルは真
      (is (not-use-function-p (literal nil 'P (list (vterm 'x)))))
      (is (not-use-function-p (literal nil 'P (list (constant 'A)))))
      (is (not-use-function-p (literal nil 'P (list (vterm 'x) (constant 'A) (vterm 'y)))))

      ;; 引数のない述語は真
      (is (not-use-function-p (literal nil 'P nil)))

      ;; 否定の有無は結果に関係しない
      (is (not-use-function-p (literal t 'P (list (vterm 'x) (constant 'A)))))
      (is (not (not-use-function-p (literal t 'P (list (fterm 'f (list (vterm 'x))))))))

      ;; 引数に関数項が1つでもあれば偽（位置に依らない）
      (is (not (not-use-function-p (literal nil 'P (list (fterm 'f (list (vterm 'x))))))))
      (is (not (not-use-function-p (literal nil 'P (list (fterm 'f (list (constant 'A))))))))
      (is (not (not-use-function-p (literal nil 'P (list (constant 'A)
                                                         (fterm 'f (list (constant 'B))))))))
      (is (not (not-use-function-p (literal nil 'P (list (fterm 'f (list (constant 'B)))
                                                         (vterm 'x))))))

      ;; 等式（literal のサブタイプ）も、左辺と右辺の両方を見る
      (is (not-use-function-p (equation nil (vterm 'x) (constant 'A))))
      (is (not (not-use-function-p (equation nil (fterm 'f (list (vterm 'x))) (constant 'A)))))
      (is (not (not-use-function-p (equation nil (constant 'A) (fterm 'f (list (vterm 'x)))))))
      )

(test clover.tests.logical-predicates.not-use-function-p.clause

      ;; すべてのリテラルが関数項を含まない節は真
      (is (not-use-function-p (clause (list (literal nil 'P (list (constant 'A)))))))
      (is (not-use-function-p (clause (list (literal t   'P (list (vterm 'x) (constant 'A)))
                                            (literal nil 'Q (list (vterm 'x)))))))

      ;; 空節は真
      (is (not-use-function-p (clause nil)))

      ;; 関数項を含むリテラルが1つでもあれば偽（正のリテラルでも負のリテラルでも）
      (is (not (not-use-function-p
                 (clause (list (literal t   'P (list (vterm 'x)))
                               (literal nil 'Q (list (fterm 'f (list (vterm 'x))))))))))
      (is (not (not-use-function-p
                 (clause (list (literal t   'P (list (fterm 'f (list (vterm 'x)))))
                               (literal nil 'Q (list (vterm 'x))))))))
      (is (not (not-use-function-p
                 (clause (list (literal nil 'P (list (fterm 'f (list (constant 'A))))))))))
      )


;;; ----------------------------------------------------------------------
;;; can-forward-chaining-p : 節集合に前向き連鎖を行ってよいか
;;;
;;; 期待値の根拠にした定義:
;;;   節集合のすべての節が、次の3つを満たすこと。
;;;     (1) Horn 節である（正のリテラルが1つ以下）
;;;     (2) 関数項を含まない（引数は変数と定数だけ）
;;;     (3) 頭部（正のリテラル）があるなら、頭部の変数がすべて本体（負のリテラル）に現れる
;;;   言い換えると、どの節も関数項を含まず、次のどれかであること。
;;;     - 変数を含まない事実
;;;     - 頭部の変数がすべて本体に現れる規則
;;;     - ゴール節（頭部のない節。変数を含んでよい）
;;;
;;; (1) と (3) が成り立つとき、事実から規則を当て続けて得られる集合は、変数を含まない
;;; 事実だけからなり、入力の事実と規則から導ける事実の全体（最小モデル）と一致する。
;;; (2) が成り立つとき、導かれうる事実は「述語名と、入力に現れる定数の組み合わせ」に
;;; 限られて有限なので、前向き連鎖は必ず止まる。
;;; ----------------------------------------------------------------------

(test clover.tests.logical-predicates.can-forward-chaining-p.accept
      (flet ((can-p (clauses)
               (can-forward-chaining-p (clause-set clauses))))
        (let* ((x (vterm 'x))
               (y (vterm 'y))
               (z (vterm 'z))
               (a (constant 'A))
               (b (constant 'B))
               (c (constant 'C))
               ;; edge(A,B)
               (edge-ab   (clause (list (literal nil 'EDGE (list a b)))))
               ;; edge(B,C)
               (edge-bc   (clause (list (literal nil 'EDGE (list b c)))))
               ;; !edge(x,y) | reach(x,y)
               (rule-base (clause (list (literal t   'EDGE  (list x y))
                                        (literal nil 'REACH (list x y)))))
               ;; !reach(x,y) | !edge(y,z) | reach(x,z)
               (rule-step (clause (list (literal t   'REACH (list x y))
                                        (literal t   'EDGE  (list y z))
                                        (literal nil 'REACH (list x z)))))
               (model     (list edge-ab edge-bc rule-base rule-step)))

          ;; 変数を含まない事実だけ
          (is (can-p (list edge-ab edge-bc)))

          ;; 事実と、頭部の変数がすべて本体に現れる規則
          (is (can-p model))

          ;; 節の並び順に依らない
          (is (can-p (reverse model)))

          ;; 規則だけ（事実が1つもない）
          (is (can-p (list rule-base rule-step)))

          ;; 変数を含まない規則 !edge(A,B) | reach(A,B)
          (is (can-p (list edge-ab
                           (clause (list (literal t   'EDGE  (list a b))
                                         (literal nil 'REACH (list a b)))))))

          ;; 変数を含まないゴール節 !reach(A,C)
          (is (can-p (append model
                             (list (clause (list (literal t 'REACH (list a c))))))))

          ;; 変数を含むゴール節 !reach(A,x)
          (is (can-p (append model
                             (list (clause (list (literal t 'REACH (list a x))))))))

          ;; 複数のリテラルが変数を共有するゴール節 !reach(A,x) | !edge(x,C)
          (is (can-p (append model
                             (list (clause (list (literal t 'REACH (list a x))
                                                 (literal t 'EDGE  (list x c))))))))

          ;; ゴール節が複数ある
          (is (can-p (append model
                             (list (clause (list (literal t 'REACH (list a x))))
                                   (clause (list (literal t 'EDGE  (list y a))))))))

          ;; 節の種別は結果に関係しない（prove が作る :conseq のゴール節）
          (is (can-p (append model
                             (list (clause (list (literal t 'REACH (list a x)))
                                           nil nil nil :conseq)))))

          ;; ゴール節だけ
          (is (can-p (list (clause (list (literal t 'REACH (list a x)))))))

          ;; 引数のない述語: p, !p | q, !q
          (is (can-p (list (clause (list (literal nil 'P nil)))
                           (clause (list (literal t   'P nil)
                                         (literal nil 'Q nil)))
                           (clause (list (literal t   'Q nil))))))

          ;; 空の節集合
          (is (can-p nil)))))

(test clover.tests.logical-predicates.can-forward-chaining-p.reject-function-symbol
      ;; 関数項を含む節が1つでもあれば偽。
      ;; 例: p(A) と !p(x) | p(f(x)) からは p(A), p(f(A)), p(f(f(A))), ... が導かれ、
      ;; 前向き連鎖は止まらない。
      ;; ここに並べた節集合は、関数項を含むこと以外は、すべて定義を満たしている。
      (flet ((can-p (clauses)
               (can-forward-chaining-p (clause-set clauses))))
        (let ((x (vterm 'x))
              (a (constant 'A)))

          ;; 規則の頭部に関数項: p(A), !p(x) | p(f(x))
          (is (not (can-p (list (clause (list (literal nil 'P (list a))))
                                (clause (list (literal t   'P (list x))
                                              (literal nil 'P (list (fterm 'f (list x))))))))))

          ;; 事実に関数項: p(f(A))
          (is (not (can-p (list (clause (list (literal nil 'P (list (fterm 'f (list a))))))))))

          ;; 規則の本体に関数項: p(A), !p(f(x)) | q(x)
          (is (not (can-p (list (clause (list (literal nil 'P (list a))))
                                (clause (list (literal t   'P (list (fterm 'f (list x))))
                                              (literal nil 'Q (list x))))))))

          ;; ゴール節に関数項: p(A), !p(f(x))
          (is (not (can-p (list (clause (list (literal nil 'P (list a))))
                                (clause (list (literal t   'P (list (fterm 'f (list x))))))))))

          ;; 関数項が引数の一部だけ: p(A, f(A))
          (is (not (can-p (list (clause (list (literal nil 'P (list a (fterm 'f (list a))))))))))

          ;; ほかの節がすべて条件を満たしていても、1つあれば偽
          (is (not (can-p (list (clause (list (literal nil 'Q (list a))))
                                (clause (list (literal t   'Q (list x))
                                              (literal nil 'R (list x))))
                                (clause (list (literal nil 'P (list (fterm 'f (list a))))))
                                (clause (list (literal t   'R (list x)))))))))))

(test clover.tests.logical-predicates.can-forward-chaining-p.reject-non-ground-fact
      ;; 変数を含む事実が1つでもあれば偽。
      ;; 例: p(x), !p(A) | q(A) からは q(A) が導けるが、p(x) は変数を含むので
      ;; 「変数を含まない事実の集合」に入れられず、前向き連鎖は q(A) を導けない。
      (flet ((can-p (clauses)
               (can-forward-chaining-p (clause-set clauses))))
        (let ((x (vterm 'x))
              (y (vterm 'y))
              (a (constant 'A))
              (b (constant 'B)))

          ;; p(x) だけ
          (is (not (can-p (list (clause (list (literal nil 'P (list x))))))))

          ;; p(x), !p(A) | q(A)
          (is (not (can-p (list (clause (list (literal nil 'P (list x))))
                                (clause (list (literal t   'P (list a))
                                              (literal nil 'Q (list a))))))))

          ;; 引数の一部だけが変数: edge(A,x)
          (is (not (can-p (list (clause (list (literal nil 'EDGE (list a b))))
                                (clause (list (literal nil 'EDGE (list a x))))))))

          ;; ほかの節がすべて条件を満たしていても、1つあれば偽（先頭・末尾のどちらでも）
          (is (not (can-p (list (clause (list (literal nil 'P (list x))))
                                (clause (list (literal nil 'EDGE (list a b))))
                                (clause (list (literal t   'EDGE (list x y))
                                              (literal nil 'REACH (list x y))))))))
          (is (not (can-p (list (clause (list (literal nil 'EDGE (list a b))))
                                (clause (list (literal t   'EDGE (list x y))
                                              (literal nil 'REACH (list x y))))
                                (clause (list (literal nil 'P (list x)))))))))))

(test clover.tests.logical-predicates.can-forward-chaining-p.reject-unbound-head-variable
      ;; 頭部の変数が本体に現れない規則が1つでもあれば偽。
      ;; 例: q(A), !q(x) | p(x,y) からは p(A,y)（変数を含む事実）が導かれてしまう。
      (flet ((can-p (clauses)
               (can-forward-chaining-p (clause-set clauses))))
        (let ((x (vterm 'x))
              (y (vterm 'y))
              (a (constant 'A)))

          ;; q(A), !q(x) | p(x,y)
          (is (not (can-p (list (clause (list (literal nil 'Q (list a))))
                                (clause (list (literal t   'Q (list x))
                                              (literal nil 'P (list x y))))))))

          ;; q(A), !q(x) | p(y)
          (is (not (can-p (list (clause (list (literal nil 'Q (list a))))
                                (clause (list (literal t   'Q (list x))
                                              (literal nil 'P (list y))))))))

          ;; 本体が変数を含まない: q(A), !q(A) | p(x)
          (is (not (can-p (list (clause (list (literal nil 'Q (list a))))
                                (clause (list (literal t   'Q (list a))
                                              (literal nil 'P (list x))))))))

          ;; 条件を満たす規則と、満たさない規則が混ざっている
          (is (not (can-p (list (clause (list (literal nil 'Q (list a))))
                                (clause (list (literal t   'Q (list x))
                                              (literal nil 'P (list x))))
                                (clause (list (literal t   'P (list x))
                                              (literal nil 'R (list x y)))))))))))

(test clover.tests.logical-predicates.can-forward-chaining-p.reject-non-horn
      ;; Horn 節でない節（正のリテラルが2つ以上）が1つでもあれば偽。
      (flet ((can-p (clauses)
               (can-forward-chaining-p (clause-set clauses))))
        (let ((x (vterm 'x))
              (a (constant 'A)))

          ;; r(A), !r(x) | p(x) | q(x)
          (is (not (can-p (list (clause (list (literal nil 'R (list a))))
                                (clause (list (literal t   'R (list x))
                                              (literal nil 'P (list x))
                                              (literal nil 'Q (list x))))))))

          ;; 本体のない節: p(x) | q(x)
          (is (not (can-p (list (clause (list (literal nil 'P (list x))
                                              (literal nil 'Q (list x)))))))))))

(test clover.tests.logical-predicates.can-forward-chaining-p.reject-ground-non-horn
      ;; 変数を含まなくても、Horn 節でない節があれば偽。
      ;;
      ;; 例: 次の4節は充足不能で、r(A) は導ける（p(A) の場合も q(A) の場合も r(A) になる）。
      ;;   p(A) | q(A)
      ;;   !p(A) | r(A)
      ;;   !q(A) | r(A)
      ;;   !r(A)
      ;; しかし、事実（正のリテラル1つだけの節）が1つもないので、前向き連鎖は何も導かず、
      ;; 「r(A) は導けない」と誤って答えることになる。
      (flet ((can-p (clauses)
               (can-forward-chaining-p (clause-set clauses))))
        (let ((a (constant 'A))
              (b (constant 'B)))

          ;; p(A) | q(A), !p(A) | r(A), !q(A) | r(A), !r(A)
          (is (not (can-p (list (clause (list (literal nil 'P (list a))
                                              (literal nil 'Q (list a))))
                                (clause (list (literal t   'P (list a))
                                              (literal nil 'R (list a))))
                                (clause (list (literal t   'Q (list a))
                                              (literal nil 'R (list a))))
                                (clause (list (literal t   'R (list a))))))))

          ;; p(A) | q(B) だけ
          (is (not (can-p (list (clause (list (literal nil 'P (list a))
                                              (literal nil 'Q (list b))))))))

          ;; 本体つき: !r(A) | p(A) | q(A)
          (is (not (can-p (list (clause (list (literal nil 'R (list a))))
                                (clause (list (literal t   'R (list a))
                                              (literal nil 'P (list a))
                                              (literal nil 'Q (list a)))))))))))
