;;;; 包摂と、変種(変数名だけが違うこと)の判定のテスト
;;;;   clover.subsumption:theta-subsume-p … θ-包摂
;;;;   clover.subsumption:strict-theta-subsume-p … 厳密な θ-包摂(1対1)
;;;;   clover.subsumption:alphabet-equivalent-p … 項・節・等式・書き換え規則などが変種か
;;;;
;;;; 前半の theta-subsume-p のテスト(reflexivity, sign-sensitivity, greedy-incompleteness,
;;;; test1〜test3, boundary)は、以前の包摂関数 subsumption-clause-p (単一化で実装。削除済み)の
;;;; テストだったもの。入力と期待値はそのままで、呼ぶ関数だけを theta-subsume-p に替えてある。
;;;; subsumption-clause-p は「c1 のリテラル数が c2 以下」という条件つきの θ-包摂だったが、
;;;; これらのテストの期待値は、その条件があってもなくても同じになる。

(defpackage clover.tests.subsumption
  (:use :cl
        :clover.conditions
        :clover.subsumption
        :clover.types
        :clover.logical-predicates
        :1am)
  (:import-from :clover.tests.util
                :skip-test
                )
  (:import-from :clover.subsumption
                :theta-subsume-p
                :strict-theta-subsume-p)
  (:import-from :clover.equality
                :term=
                :unifier-set=
                :clause=))
(in-package :clover.tests.subsumption)

(test clover.tests.subsumption.theta-subsume-p.reflexivity
      ;; 反射律: どの節も、何も代入しなければ自分自身を包摂する。
      ;; {P(x),P(A)} は、以前の実装が自分自身を包摂しないと誤って答えた形。
      ;; (P(A) を先頭の P(x) に当てて x:=A とし、P(x) 自身の x:=x と矛盾させていた。)
      (let ((c (clause (list (literal nil 'P (list (vterm 'x)))
                             (literal nil 'P (list (constant 'A)))))))
        (is (theta-subsume-p c c)))
      ;; 対照: 変数だけの節
      (let ((c (clause (list (literal nil 'P (list (vterm 'x)))
                             (literal nil 'P (list (vterm 'y)))))))
        (is (theta-subsume-p c c))))

(test clover.tests.subsumption.theta-subsume-p.sign-sensitivity
      ;; 符号の違うリテラルを相手に選んで、そこで決め打ちしないこと。
      ;; {P(x)} は x:=B で {¬P(A), P(B)} を包摂する。
      ;; 以前の実装は、符号を見ずに先頭の ¬P(A) を相手にして x:=A と決め、包摂しないと誤って答えた。
      (is (theta-subsume-p
            (clause (list (literal nil 'P (list (vterm 'x)))))
            (clause (list (literal t 'P (list (constant 'A)))
                          (literal nil 'P (list (constant 'B)))))))
      ;; 対照: P(B) を先頭にした並び。答えが並び順によらないことを確かめる。
      (is (theta-subsume-p
            (clause (list (literal nil 'P (list (vterm 'x)))))
            (clause (list (literal nil 'P (list (constant 'B)))
                          (literal t 'P (list (constant 'A))))))))

(test clover.tests.subsumption.theta-subsume-p.greedy-incompleteness
      ;; 最初に合った相手で決め打ちせず、行き詰まったら別の相手を試すこと。
      ;;
      ;;   C = {P(x), Q(x)}        （x を共有）
      ;;   D = {P(A), P(B), Q(B)}
      ;;
      ;; x:=B で Cθ = {P(B), Q(B)} ⊆ D なので、C は D を包摂する。
      ;; P(x) を D の先頭の P(A) に当てて x:=A と決めてしまうと、Q(x) の相手がなくなる。
      ;; P(x) を2番目の P(B) に当て直す必要がある。
      (is (theta-subsume-p
            (clause (list (literal nil 'P (list (vterm 'x)))
                          (literal nil 'Q (list (vterm 'x)))))
            (clause (list (literal nil 'P (list (constant 'A)))
                          (literal nil 'P (list (constant 'B)))
                          (literal nil 'Q (list (constant 'B)))))))
      ;; 対照: D を並べ替えて P(B) を先頭にした並び。答えが並び順によらないことを確かめる。
      (is (theta-subsume-p
            (clause (list (literal nil 'P (list (vterm 'x)))
                          (literal nil 'Q (list (vterm 'x)))))
            (clause (list (literal nil 'P (list (constant 'B)))
                          (literal nil 'P (list (constant 'A)))
                          (literal nil 'Q (list (constant 'B))))))))

(test clover.tests.subsumption.theta-subsume-p.test1
      (is (theta-subsume-p
              (clause (list (literal nil 'P 
                                     (list (vterm 'x)))))
              (clause (list (literal nil 'P 
                                     (list (fterm 'f (list (vterm 'y)))))
                            (literal t 'Q
                                     (list (vterm 'y) (vterm 'z)))))))
      (is (theta-subsume-p
              (clause (list (literal nil 'P 
                                     (list (vterm 'x)))))
              (clause (list (literal nil 'P 
                                     (list (fterm 'g (list (vterm 'y)))))
                            (literal nil 'Q
                                     (list (vterm 'y)))))))
      (is (theta-subsume-p
              (clause (list (literal nil 'P 
                                     (list (vterm 'x) (vterm 'y)))))
              (clause (list (literal nil 'P 
                                     (list (constant 'A ) (constant 'B )))
                            (literal nil 'Q
                                     (list (constant 'A ) (constant 'B )))))))
      (is (theta-subsume-p
              (clause (list (literal nil 'P 
                                     (list (vterm 'x) (vterm 'y)))))
              (clause (list (literal nil 'P 
                                     (list (constant 'A ) 
                                           (fterm 'f (list (vterm 'z)))))))))
      (is (theta-subsume-p
              (clause (list (literal nil 'P 
                                     (list (vterm 'x) (vterm 'y)))
                            (literal nil 'Q
                                     (list (vterm 'y) (vterm 'x)))))

              (clause (list (literal nil 'P 
                                     (list (constant 'B ) 
                                           (fterm 'f (list (vterm 'z)
                                                           (fterm 'g (list (vterm 'w)))))))
                            (literal nil 'Q
                                     (list (fterm 'f (list (vterm 'z)
                                                           (fterm 'g (list (vterm 'w)))))
                                           (constant 'B )))
                            (literal t 'R 
                                     (list (constant 'A )
                                           (fterm 'f (list (vterm 'z))))))))))

(test clover.tests.subsumption.theta-subsume-p.test2
      (is (not (theta-subsume-p
                 (clause (list (literal nil 'P
                                        (list (vterm 'x)))
                               (literal nil 'Q
                                        (list (vterm 'x) (vterm 'y)))))
                 (clause (list (literal nil 'P
                                        (list (constant 'A )))
                               (literal nil 'Q
                                        (list (vterm 'w) (constant 'B )))
                               (literal nil 'R
                                        (list (vterm 'w) (vterm 'z))))))))
      (is (not (theta-subsume-p
                 (clause (list (literal nil 'P
                                        (list (vterm 'x) (vterm 'y)))))
                 (clause (list (literal t 'P
                                        (list (constant 'A ) (constant 'B )))
                               (literal nil 'Q
                                        (list (constant 'A ) (constant 'B ))))))))
      (is (not (theta-subsume-p
                 (clause (list (literal nil 'P
                                        (list (constant 'A )))))
                 (clause (list (literal nil 'P
                                        (list (vterm 'x)))
                               (literal t 'Q
                                        (list (vterm 'x))))))))
      (is (not (theta-subsume-p
                 (clause (list (literal nil 'P nil)))
                 (clause (list (literal t 'P nil))))))

      (is (not (theta-subsume-p
              (clause (list (literal nil 'P (list (vterm 'x)))
                            (literal nil 'Q (list (vterm 'x) (vterm 'z)))))
              (clause (list (literal nil 'P (list (constant 'A )))
                            (literal nil 'Q (list (vterm 'w) (vterm 'u)))
                            (literal nil 'R (list (vterm 'w))))))))
      )

(test clover.tests.subsumption.theta-subsume-p.test3
      (is (theta-subsume-p
              (clause (list (literal nil 'P (list (vterm 'x)))
                            (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
              (clause (list (literal nil 'P (list (constant 'A )))
                            (literal nil 'Q (list (vterm 'w) (vterm 'u)))
                            (literal nil 'R (list (vterm 'w)))))))
      )


(test clover.tests.subsumption.alphabet-equivalent-p.test1
      (is (alphabet-equivalent-p
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'x)))
                                                (vterm 'y)))
                          (literal t 'Q (list (fterm 'g (list (vterm 'y)))
                                              (fterm 'g (list (vterm 'z)))))))
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'w)))
                                                (vterm 'u)))
                          (literal t 'Q (list (fterm 'g (list (vterm 'u)))
                                              (fterm 'g (list (vterm 'v)))))))))
      (is (alphabet-equivalent-p
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'x)))
                                                (vterm 'y)))
                          (literal t 'Q (list (fterm 'g (list (vterm 'y)))
                                              (fterm 'g (list (constant 'A )))))))
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'w)))
                                                (vterm 'u)))
                          (literal t 'Q (list (fterm 'g (list (vterm 'u)))
                                              (fterm 'g (list (constant 'A )))))))))
      (is (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (vterm 'x)))
                          (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
            (clause (list (literal nil 'P (list (vterm 'v)))
                          (literal nil 'Q (list (vterm 'w) (vterm 'u)))))))
      (is (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'x)))))
                          (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'v)))))
                          (literal nil 'Q (list (vterm 'w) (vterm 'u)))))))
      (is (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'x)))))
                          (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'v)))))
                          (literal nil 'Q (list (vterm 'w) (vterm 'u)))))))
      (is (not (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (vterm 'x)))))
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'v))))))))))
      (is (not (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'x)))))
                          (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
            (clause (list (literal nil 'P (list (fterm 'g (list (vterm 'v)))))
                          (literal nil 'Q (list (vterm 'w) (vterm 'u))))))))
      (is (not (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (fterm 'f (list (vterm 'x)))))
                          (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
            (clause (list (literal nil 'P (list (fterm 'f (list (constant'A )))))
                          (literal nil 'Q (list (vterm 'w) (vterm 'u))))))))
      (is (not (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (constant 'A )))
                          (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
            (clause (list (literal nil 'P (list (vterm 'v)))
                          (literal nil 'Q (list (vterm 'w) (vterm 'u))))))))
      (is (not (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (vterm 'x)))))
            (clause (list (literal nil 'P (list (constant 'A )))
                          (literal nil 'Q (list (vterm 'w) (vterm 'u))))))))
      (is (not (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (vterm 'x)))
                          (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
            (clause (list (literal nil 'P (list (constant 'A )))
                          (literal nil 'Q (list (vterm 'w) (vterm 'u))))))))
      (is (not (alphabet-equivalent-p 
            (clause (list (literal nil 'P (list (vterm 'x)))
                          (literal nil 'Q (list (vterm 'y) (vterm 'z)))))
            (clause (list (literal nil 'Q (list (vterm 'v)))
                          (literal nil 'P (list (vterm 'w) (vterm 'u))))))))
)


(test clover.tests.subsumption.alphabet-equivalent-p.test2
      (is (not (alphabet-equivalent-p 
                 (clause (list (literal nil 'P (list (vterm 'x)
                                                     (vterm 'v)
                                                     (vterm 'w)))
                               (literal t   'P (list (vterm 'y)
                                                     (vterm 'z)
                                                     (vterm 'v)))
                               (literal t   'P (list (vterm 'x)
                                                     (vterm 'y)
                                                     (vterm 'u)))
                               (literal t   'P (list (vterm 'u)
                                                     (vterm 'z)
                                                     (vterm 'w)))))
                 (clause (list (literal nil 'P (list (vterm 'u)
                                                     (vterm 'z)
                                                     (vterm 'w)))
                               (literal t   'P (list (vterm 'y)
                                                     (vterm 'z)
                                                     (vterm 'v)))
                               (literal t   'P (list (vterm 'x)
                                                     (vterm 'y)
                                                     (vterm 'u)))
                               (literal t   'P (list (vterm 'x)
                                                     (vterm 'v)
                                                     (vterm 'w))))))))
      )


(test clover.tests.subsumption.alphabet-equivalent-p.test3
      (let* ((clause1
              (clause
                (list 
                  (literal nil 'P (list (vterm 'x)
                                        (vterm 'y)))
                  (literal nil 'Q (list (fterm 'F (list (vterm 'x))))))))
            (clause2
              (clause
                (list 
                  (literal t 'R (list (vterm 'z))))))
            (clause3
              (clause
                (list 
                  (literal nil 'P (list (vterm 'w)
                                        (vterm 'u)))
                  (literal nil 'Q (list (fterm 'F (list (vterm 'w))))))))
            (clause4
              (clause
                (list 
                  (literal t 'R (list (vterm 'v))))))
            (clause-set1
              (clause-set
                (list clause1 clause2)))
            (clause-set2
              (clause-set 
                (list clause4 clause3))))
        (is (alphabet-equivalent-p clause-set2 clause-set1))))

(test clover.tests.subsumption.alphabet-equivalent-p.test4
      (let* ((clause1
              (clause
                (list 
                  (literal nil 'P (list (vterm 'x)
                                        (vterm 'y)))
                  (literal nil 'Q (list (fterm 'F (list (vterm 'x))))))))
            (clause2
              (clause
                (list 
                  (literal t 'R (list (vterm 'z))))))
            (clause3
              (clause
                (list 
                  (literal nil 'P (list (vterm 'w)
                                        (vterm 'u)))
                  (literal nil 'Q (list (fterm 'F (list (vterm 'u))))))))
            (clause4
              (clause
                (list 
                  (literal t 'R (list (vterm 'v))))))
            (clause-set1
              (clause-set
                (list clause1 clause2)))
            (clause-set2
              (clause-set 
                (list clause4 clause3))))
        (is (not (alphabet-equivalent-p clause-set2 clause-set1)))))

(test clover.tests.subsumption.alphabet-equivalent-p.test5
      (is (not (alphabet-equivalent-p 
                 (fterm 'f (list (vterm 'x) (vterm 'y)))
                 (fterm 'f (list (vterm 'w) (vterm 'w))))))
      (is (alphabet-equivalent-p 
            (fterm 'f (list (vterm 'x) (vterm 'y)))
            (fterm 'f (list (vterm 'u) (vterm 'v)))))
      (is (alphabet-equivalent-p 
            (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y)))))
            (fterm 'f (list (vterm 'z) (fterm 'g (list (vterm 'w)))))))
      (is (alphabet-equivalent-p 
            (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y) (fterm 'h (list (vterm 'z) (fterm 'i (list (vterm 'p)))))))))
            (fterm 'f (list (vterm 'u) (fterm 'g (list (vterm 'v) (fterm 'h (list (vterm 'w) (fterm 'i (list (vterm 'k)))))))))))
      (is (not (alphabet-equivalent-p 
            (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y) (fterm 'h (list (vterm 'z) (fterm 'i (list (vterm 'p)))))))))
            (fterm 'f (list (vterm 'u) (fterm 'g (list (vterm 'v) (fterm 'h (list (vterm 'w) (vterm 'u))))))))))
      (is (not (alphabet-equivalent-p 
            (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y)))))
            (fterm 'f (list (vterm 'z) (vterm 'u))))))
      (is (not (alphabet-equivalent-p 
            (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y)))))
            (fterm 'f (list (vterm 'z) (fterm 'g (list (vterm 'z))))))))
      (is (not (alphabet-equivalent-p 
            (fterm 'f (list (fterm 'g (list (vterm 'y))) (vterm 'x) ))
            (fterm 'f (list (fterm 'g (list (vterm 'z))) (vterm 'z) )))))
      (is (not (alphabet-equivalent-p 
            (fterm 'f (list (fterm 'g (list (vterm 'y))) (vterm 'x) ))
            (fterm 'f (list (vterm 'z) (fterm 'g (list (vterm 'z))) )))))
      (is (alphabet-equivalent-p (constant 'A) (constant 'A)))
      (is (alphabet-equivalent-p (vterm 'x) (vterm 'y)))

      (is (not (alphabet-equivalent-p (constant 'B) (constant 'A))))
      (is (alphabet-equivalent-p (vterm 'x) (vterm 'x)))

      (is (not (alphabet-equivalent-p (constant 'B) (fterm 'f (list (vterm 'x))))))
      (is (not (alphabet-equivalent-p (vterm 'x) (fterm 'f (list (vterm 'x))))))
      (is (not (alphabet-equivalent-p (vterm 'y) (fterm 'f (list (vterm 'x))))))
      (is (not (alphabet-equivalent-p (constant 'B) (vterm 'b))))
      (is (alphabet-equivalent-p (constant 'B) (constant 'B)))
      ;; (fterm 'B nil) は現在 constant に正規化されるため、これは実質
      ;; constant 同士の比較になる（ゼロ引数 fterm はもう生成されない）。
      (is (typep (fterm 'B nil) 'constant))
      (is (alphabet-equivalent-p (constant 'B) (fterm 'B nil))))

(test clover.tests.subsumption.alphabet-equivalent-p.test6
      (let ((criteria1
              (rewrite-rule
                (fterm 'f (list (vterm 'x) (vterm 'y)))
                (fterm 'g (list (vterm 'x) (fterm 'h (list (vterm 'y))))))))
        (is 
          (alphabet-equivalent-p criteria1
                     (rewrite-rule
                       (fterm 'f (list (vterm 'u) (vterm 'v)))
                       (fterm 'g (list (vterm 'u) (fterm 'h (list (vterm 'v))))))))
        (is 
          (not 
            (alphabet-equivalent-p criteria1
                       (rewrite-rule
                         (fterm 'f (list (vterm 'u) (vterm 'v)))
                         (fterm 'g (list (vterm 'w) (fterm 'h (list (vterm 'z)))))))))
        (is 
          (not 
            (alphabet-equivalent-p criteria1
                       (rewrite-rule
                         (fterm 'f (list (vterm 'u) (vterm 'v)))
                         (fterm 'g (list (vterm 'v) (fterm 'h (list (vterm 'u)))))))))
        (is 
          (not 
            (alphabet-equivalent-p criteria1
                       (rewrite-rule
                         (fterm 'f (list (vterm 'w) (vterm 'w)))
                         (fterm 'g (list (vterm 'w) (fterm 'h (list (vterm 'y)))))))))
        (is 
          (not 
            (alphabet-equivalent-p criteria1
                       (rewrite-rule
                         (fterm 'f (list (vterm 'u) (vterm 'v)))
                         (fterm 'g (list (vterm 'v) (fterm 'h (list (vterm 'u)))))))))
        (is 
          (alphabet-equivalent-p
            (rewrite-rule
              (fterm 'f (list (vterm 'x)))
              (vterm 'x))
            (rewrite-rule
              (fterm 'f (list (vterm 'z)))
              (vterm 'z))))
        (is 
          (not (alphabet-equivalent-p
            (rewrite-rule
              (fterm 'f (list (vterm 'x)))
              (vterm 'x))
            (rewrite-rule
              (fterm 'f (list (vterm 'y)))
              (vterm 'z)))))
        (is 
          (alphabet-equivalent-p
            (rewrite-rule
              (vterm 'x)
              (fterm 'f (list (vterm 'x)))
              )
            (rewrite-rule
              (vterm 'z)
              (fterm 'f (list (vterm 'z))))))
        (is 
          (not (alphabet-equivalent-p
            (rewrite-rule
              (vterm 'x)
              (fterm 'f (list (vterm 'x)))
              )
            (rewrite-rule
              (vterm 'z)
              (fterm 'f (list (vterm 'w)))))))
        (is 
          (alphabet-equivalent-p
            (rewrite-rule
              (vterm 'x)
              (vterm 'x))
            (rewrite-rule
              (vterm 'z)
              (vterm 'z))))
        (is 
          (alphabet-equivalent-p
            (rewrite-rule
              (vterm 'y)
              (vterm 'z))
            (rewrite-rule
              (vterm 'w)
              (vterm 't))))
        (is 
          (not (alphabet-equivalent-p
            (rewrite-rule
              (vterm 'x)
              (vterm 'x))
            (rewrite-rule
              (vterm 'y)
              (vterm 'z)))))))

(test clover.tests.subsumption.alphabet-equivalent-p.test7
      (let ((criteria1
              (equation nil
                (fterm 'f (list (vterm 'x) (vterm 'y)))
                (fterm 'g (list (vterm 'x) (fterm 'h (list (vterm 'y))))))))
        (is 
          (alphabet-equivalent-p criteria1
                     (equation nil
                       (fterm 'f (list (vterm 'u) (vterm 'v)))
                       (fterm 'g (list (vterm 'u) (fterm 'h (list (vterm 'v))))))))
        (is 
          (alphabet-equivalent-p criteria1
                     (equation nil
                       (fterm 'g (list (vterm 'u) (fterm 'h (list (vterm 'v)))))
                       (fterm 'f (list (vterm 'u) (vterm 'v))))))
        (is 
          (not 
            (alphabet-equivalent-p criteria1
                       (equation nil
                         (fterm 'f (list (vterm 'u) (vterm 'v)))
                         (fterm 'g (list (vterm 'w) (fterm 'h (list (vterm 'z)))))))))
        (is 
          (not 
            (alphabet-equivalent-p criteria1
                       (equation nil
                         (fterm 'f (list (vterm 'u) (vterm 'v)))
                         (fterm 'g (list (vterm 'v) (fterm 'h (list (vterm 'u)))))))))
        (is 
          (not 
            (alphabet-equivalent-p criteria1
                       (equation nil
                         (fterm 'f (list (vterm 'w) (vterm 'w)))
                         (fterm 'g (list (vterm 'w) (fterm 'h (list (vterm 'y)))))))))
        (is 
          (not 
            (alphabet-equivalent-p criteria1
                       (equation nil
                         (fterm 'f (list (vterm 'u) (vterm 'v)))
                         (fterm 'g (list (vterm 'v) (fterm 'h (list (vterm 'u)))))))))
        (is 
          (not (alphabet-equivalent-p
            (equation nil
              (vterm 'x)
              (fterm 'f (list (vterm 'x)))
              )
            (equation t
              (vterm 'z)
              (fterm 'f (list (vterm 'z)))))))
        (is 
          (alphabet-equivalent-p
            (equation nil
              (vterm 'x)
              (fterm 'f (list (vterm 'x)))
              )
            (equation nil
              (vterm 'z)
              (fterm 'f (list (vterm 'z))))))
        (is 
          (not (alphabet-equivalent-p
            (equation nil
              (vterm 'x)
              (fterm 'f (list (vterm 'x)))
              )
            (equation nil
              (vterm 'z)
              (fterm 'f (list (vterm 'w)))))))
        (is 
          (alphabet-equivalent-p
            (equation nil
              (vterm 'x)
              (vterm 'x))
            (equation nil
              (vterm 'z)
              (vterm 'z))))
        (is 
          (alphabet-equivalent-p
            (equation nil
              (vterm 'y)
              (vterm 'z))
            (equation nil
              (vterm 'w)
              (vterm 't))))))

(test clover.tests.subsumption.alphabet-equivalent-p.test8
      (is 
          (not (alphabet-equivalent-p
            (equation nil
              (fterm 'plus (list (vterm 'x) (vterm 'y)))
              (fterm 'plus (list (fterm 'plus (list (vterm 'x) 
                                                    (constant 'ZERO)))
                                 (vterm 'y))))
            (equation nil
              (fterm 'plus (list (fterm 'plus (list (fterm 'inv (list (vterm 'u)))
                                                    (constant 'ZERO)))
                                 (vterm 'u)))
              (constant 'ZERO)
              ))))
      )

(test clover.tests.subsumption.alphabet-equivalent-p.test9
      (is 
          (not (alphabet-equivalent-p
            (equation nil
              (fterm 'plus (list (constant 'ZERO) (vterm 'x)))
              (fterm 'plus (list (fterm 'inv (list (fterm 'inv (list (vterm 'x)))))
                                 (constant 'ZERO))))
            (equation nil
              (fterm 'plus (list (constant 'ZERO) (vterm 'u)))
              (vterm 'u)
              )))))


(test clover.tests.subsumption.alphabet-equivalent-p.reflexivity
      ;; あるべき仕様: alphabet-equivalent-p は「変数名の付け替えを除いた同値」を表す同値関係で
      ;; あり、任意の規則/等式 r に対して反射律 (alphabet-equivalent-p r r) = 真 が成り立つべき。
      ;;
      ;; 事実: %alphabet-equivalent-p-for-rule-or-eq の vterm->fterm 分岐は、dst 同士の最汎
      ;; 単一化子に (src1 -> src2) が含まれるかを member で検査する。src の変数が
      ;; dst に出現しない場合、その単一化子集合に src 変数が現れず member 検査が
      ;; 失敗するため、自己比較でも NIL を返す。よって下の「違反」群は現実装で
      ;; FAIL する（反射律が破れている）。

      ;; --- 反射律が成立する形状（対照群・現実装でも真）---
      (let ((r-ff   (rewrite-rule (fterm 'f (list (vterm 'x) (vterm 'y)))
                                  (fterm 'g (list (vterm 'x) (fterm 'h (list (vterm 'y)))))))
            (r-fv   (rewrite-rule (fterm 'f (list (vterm 'x))) (vterm 'x)))
            (r-vv   (rewrite-rule (vterm 'x) (vterm 'y)))
            (r-cf   (rewrite-rule (constant 'A) (fterm 'f (list (vterm 'x)))))
            (e-ff   (equation nil (fterm 'f (list (vterm 'x) (vterm 'y)))
                                  (fterm 'g (list (vterm 'x) (fterm 'h (list (vterm 'y)))))))
            (e-comm (equation nil (fterm 'plus (list (vterm 'x) (vterm 'y)))
                                  (fterm 'plus (list (vterm 'y) (vterm 'x))))))
        (is (alphabet-equivalent-p r-ff   r-ff))
        (is (alphabet-equivalent-p r-fv   r-fv))
        (is (alphabet-equivalent-p r-vv   r-vv))
        (is (alphabet-equivalent-p r-cf   r-cf))
        (is (alphabet-equivalent-p e-ff   e-ff))
        (is (alphabet-equivalent-p e-comm e-comm)))

      ;; --- 反射律が破れている形状（変数 <-> その変数を含まない項）---
      ;; いずれも自分自身との比較。本来 真 であるべきだが現実装は NIL を返し FAIL する。
      (let ((r-vf-nofree (rewrite-rule (vterm 'x) (fterm 'f (list (vterm 'y)))))  ; x -> f(y)
            (r-vc        (rewrite-rule (vterm 'x) (constant 'A)))                 ; x -> A
            (e-vc        (equation nil (vterm 'x) (constant 'A)))                 ; x = A
            (e-vf-nofree (equation nil (vterm 'x) (fterm 'f (list (vterm 'y)))))) ; x = f(y)
        (is (alphabet-equivalent-p r-vf-nofree r-vf-nofree))
        (is (alphabet-equivalent-p r-vc        r-vc))
        (is (alphabet-equivalent-p e-vc        e-vc))
        (is (alphabet-equivalent-p e-vf-nofree e-vf-nofree))))


(test clover.tests.subsumption.alphabet-equivalent-p.constant-dst
      ;; %alphabet-equivalent-p-for-rule-or-eq の「定数を含む規則/等式」のあるべき挙動。
      ;;
      ;; 事実: constant は types.lisp で (:include fterm)。%alphabet-equivalent-p-for-rule-or-eq
      ;; の typecase は (fterm ...) が (constant ...) より先にあるため、定数値は
      ;; (fterm ...) 節に吸い込まれ (constant ...) 節へは到達しない。その結果、
      ;; src=変数・dst=定数の規則/等式は vterm->fterm 経路を通り、mgu(定数,定数) が
      ;; 空集合になるため member 検査が空集合に対して失敗し、本来 T であるべき
      ;; ところ NIL を返す（＝下の [A][B] は現実装では FAIL する）。
      ;;
      ;; あるべき仕様（推測・確度高、要設計確認）: 定数は変数を含まないため
      ;; src<->dst の変数対応制約が無く、各辺が個別に alphabet-equivalent-p であれば規則/等式
      ;; としてもアルファ同値（T）とすべき。

      ;; --- 現実装では FAIL する（本来 T であるべき）---
      ;; [A] x -> A と z -> A は変数 x/z を付け替えれば一致する同一規則。
      (is (alphabet-equivalent-p
            (rewrite-rule (vterm 'x) (constant 'A))
            (rewrite-rule (vterm 'z) (constant 'A))))
      ;; [B] 等式版 x = A と z = A も同様に同値であるべき。
      (is (alphabet-equivalent-p
            (equation nil (vterm 'x) (constant 'A))
            (equation nil (vterm 'z) (constant 'A))))

      ;; --- 対照群（現実装でも T。修正後も維持されるべき）---
      ;; [C] fterm-src + 定数-dst。
      (is (alphabet-equivalent-p
            (rewrite-rule (fterm 'f (list (vterm 'x))) (constant 'A))
            (rewrite-rule (fterm 'f (list (vterm 'z))) (constant 'A))))
      ;; [E] 定数-src + fterm-dst。
      (is (alphabet-equivalent-p
            (rewrite-rule (constant 'A) (fterm 'f (list (vterm 'x))))
            (rewrite-rule (constant 'A) (fterm 'f (list (vterm 'y))))))

      ;; --- 過剰許容の防止（修正後も NIL を維持すべき負のケース）---
      ;; 定数が異なれば不一致。
      (is (not (alphabet-equivalent-p
                 (rewrite-rule (vterm 'x) (constant 'A))
                 (rewrite-rule (vterm 'z) (constant 'B)))))
      (is (not (alphabet-equivalent-p
                 (equation nil (vterm 'x) (constant 'A))
                 (equation nil (vterm 'z) (constant 'B)))))
      ;; src の変数構造が異なれば、dst が定数でも src を無視して T にしてはいけない。
      (is (not (alphabet-equivalent-p
                 (rewrite-rule (fterm 'f (list (vterm 'x) (vterm 'x))) (constant 'A))
                 (rewrite-rule (fterm 'f (list (vterm 'u) (vterm 'v))) (constant 'A))))))


(test clover.tests.subsumption.alphabet-equivalent-p.rule-vterm-symmetry
      ;; vterm->vterm 規則の「同変数 vs 別変数」は、alphabet-equivalent-p が対称な同値関係である以上、
      ;; どちらを第1引数に置いても結果は同じ（NIL）であるべき。
      ;;
      ;; 事実: 既存 test6(633-640行) は (同変数, 別変数) の向きだけを検査しており、
      ;; 逆向き (別変数, 同変数) が未カバー。%alphabet-equivalent-p-for-rule-or-eq の vterm->vterm 分岐は
      ;;   (if (term= rule1-src rule1-dst) (term= rule2-src rule2-dst) t)
      ;; と rule1 が別変数のとき rule2 を見ずに t を返すため、向きに依存して偽陽性になる。

      ;; --- 対称性を保証する両向き（本来どちらも NIL）---
      ;; [A] 別変数 x->y vs 同変数 z->z : 現実装は T を返し FAIL する。
      (is (not (alphabet-equivalent-p (rewrite-rule (vterm 'x) (vterm 'y))
                          (rewrite-rule (vterm 'z) (vterm 'z)))))
      ;; [B] 逆向き 同変数 z->z vs 別変数 x->y : こちらは現実装でも NIL（対称性の対照）。
      (is (not (alphabet-equivalent-p (rewrite-rule (vterm 'z) (vterm 'z))
                          (rewrite-rule (vterm 'x) (vterm 'y)))))

      ;; --- 正例（両向きとも T。修正後も維持されるべき）---
      ;; 別変数同士・同変数同士はアルファ同値。
      (is (alphabet-equivalent-p (rewrite-rule (vterm 'x) (vterm 'y))
                     (rewrite-rule (vterm 'z) (vterm 'w))))
      (is (alphabet-equivalent-p (rewrite-rule (vterm 'x) (vterm 'x))
                     (rewrite-rule (vterm 'z) (vterm 'z)))))


(test clover.tests.subsumption.alphabet-equivalent-p.rule-free-variable
      ;; src 変数が dst に出現しない形（自由変数を持つ）規則/等式の、
      ;; 自己比較ではない「別変数同士のアルファ同値」。
      ;;
      ;; 事実: vterm->fterm 分岐は dst 同士の mgu に src 対応 (rule1-src -> rule2-src) が
      ;; 含まれるかを member で検査する。src 変数が dst に出現しない場合、その mgu に
      ;; src 変数が現れないため member 検査が失敗し、本来 T であるべきところ NIL を返す。
      ;; fterm->vterm・等式版も同型の理由で取りこぼす。→ 下記 [A]-[D] は現実装で FAIL する。

      ;; --- 本来 T であるべき（別変数でのアルファ同値）---
      ;; [A] x->f(y) と z->f(w) は {x:=z, y:=w} で一致する同一規則。
      (is (alphabet-equivalent-p (rewrite-rule (vterm 'x) (fterm 'f (list (vterm 'y))))
                     (rewrite-rule (vterm 'z) (fterm 'f (list (vterm 'w))))))
      ;; [B] 対称性: 逆順も T であるべき。
      (is (alphabet-equivalent-p (rewrite-rule (vterm 'z) (fterm 'f (list (vterm 'w))))
                     (rewrite-rule (vterm 'x) (fterm 'f (list (vterm 'y))))))
      ;; [C] fterm->vterm 版 f(y)->x と f(w)->z。
      (is (alphabet-equivalent-p (rewrite-rule (fterm 'f (list (vterm 'y))) (vterm 'x))
                     (rewrite-rule (fterm 'f (list (vterm 'w))) (vterm 'z))))
      ;; [D] 等式版 x=f(y) と z=f(w)。
      (is (alphabet-equivalent-p (equation nil (vterm 'x) (fterm 'f (list (vterm 'y))))
                     (equation nil (vterm 'z) (fterm 'f (list (vterm 'w))))))

      ;; --- 過剰許容を防ぐ負ケース（現実装でも NIL。修正後も NIL を維持すべき）---
      ;; [E] x->f(x) は src 変数が dst に出現する形。z->f(w)（出現しない形）とは非同値。
      (is (not (alphabet-equivalent-p (rewrite-rule (vterm 'x) (fterm 'f (list (vterm 'x))))
                          (rewrite-rule (vterm 'z) (fterm 'f (list (vterm 'w)))))))
      ;; [F] dst の関数構造が異なれば非同値。
      (is (not (alphabet-equivalent-p (rewrite-rule (vterm 'x) (fterm 'f (list (vterm 'y))))
                          (rewrite-rule (vterm 'z) (fterm 'g (list (vterm 'w) (vterm 'w))))))))


(test clover.tests.subsumption.alphabet-equivalent-p.equation-set
      ;; clause-set 版(test3/test4)と対になる equation-set 版。これまで未カバーだった。
      ;; alphabet-equivalent-p の equation-set メソッドは set-difference を両方向に :test #'alphabet-equivalent-p で取る。
      ;; 変数リネームのみ異なる等式集合 → T。
      (is (alphabet-equivalent-p
            (equation-set (list (equation nil (vterm 'x) (constant 'A))
                                (equation nil (vterm 'x) (fterm 'f (list (vterm 'y))))))
            (equation-set (list (equation nil (vterm 'z) (constant 'A))
                                (equation nil (vterm 'z) (fterm 'f (list (vterm 'w))))))))
      ;; 片方の等式が非同値（A vs B）→ NIL。
      (is (not (alphabet-equivalent-p
                 (equation-set (list (equation nil (vterm 'x) (constant 'A))))
                 (equation-set (list (equation nil (vterm 'z) (constant 'B)))))))
      ;; 要素数が違えば → NIL。
      (is (not (alphabet-equivalent-p
                 (equation-set (list (equation nil (vterm 'x) (constant 'A))
                                     (equation nil (vterm 'x) (fterm 'f (list (vterm 'y))))))
                 (equation-set (list (equation nil (vterm 'z) (constant 'A)))))))
      ;; 空集合同士 → T。
      (is (alphabet-equivalent-p (equation-set nil) (equation-set nil))))


(test clover.tests.subsumption.theta-subsume-p.boundary
      ;; 境界・退化ケース。
      ;; 空節(リテラル0個)の clause1 は任意の節を包摂する(相手を決めるリテラルがない)。
      (is (theta-subsume-p
            (clause nil)
            (clause (list (literal nil 'P (list (constant 'A)))))))
      ;; 空節 vs 空節 も T。
      (is (theta-subsume-p (clause nil) (clause nil)))
      ;; {P(x),Q(y)} は {P(A)} を包摂しない(Q(y) の相手になるリテラルがない)。
      ;; theta-subsume-p にリテラル数の条件はないので、理由は長さではない。
      (is (not (theta-subsume-p
                 (clause (list (literal nil 'P (list (vterm 'x)))
                               (literal nil 'Q (list (vterm 'y)))))
                 (clause (list (literal nil 'P (list (constant 'A))))))))
      ;; 重複リテラル {P(x),P(x)} は {P(A),P(B)} を包摂する（x:=A で {P(A),P(A)} ⊆ {P(A),P(B)}）。
      (is (theta-subsume-p
            (clause (list (literal nil 'P (list (vterm 'x)))
                          (literal nil 'P (list (vterm 'x)))))
            (clause (list (literal nil 'P (list (constant 'A)))
                          (literal nil 'P (list (constant 'B)))))))
      ;; 同長で順列を要する包摂 {P(x),Q(y)} vs {Q(B),P(A)} → T（探索が節の並び順を跨ぐ）。
      (is (theta-subsume-p
            (clause (list (literal nil 'P (list (vterm 'x)))
                          (literal nil 'Q (list (vterm 'y)))))
            (clause (list (literal nil 'Q (list (constant 'B)))
                          (literal nil 'P (list (constant 'A)))))))
      ;; 変数共有が壊れる {P(x),Q(x)} vs {P(A),Q(B)} → NIL（x が A と B で矛盾）。
      (is (not (theta-subsume-p
                 (clause (list (literal nil 'P (list (vterm 'x)))
                               (literal nil 'Q (list (vterm 'x)))))
                 (clause (list (literal nil 'P (list (constant 'A)))
                               (literal nil 'Q (list (constant 'B)))))))))


(test clover.tests.subsumption.alphabet-equivalent-p.rewrite-rule-set
      ;; rewrite-rule-set 用メソッド: 規則ごとの変数リネームとリスト内の並び順を
      ;; 無視した「集合としての両包含」(各規則にα同値な相手が相互に存在)を検査する。
      ;; 既存の clause-set / equation-set 用メソッドと同じ相互 set-difference 方式。
      (let ((peano1
              (rewrite-rule-set
                (list (rewrite-rule
                        (fterm 'plus (list (vterm 'x) (constant 'ZERO)))
                        (vterm 'x))
                      (rewrite-rule
                        (fterm 'plus (list (fterm 's (list (vterm 'x))) (vterm 'y)))
                        (fterm 's (list (fterm 'plus (list (vterm 'x) (vterm 'y)))))))))
            ;; peano1 と同一の規則集合。変数名を変え、リスト順も入れ替えたもの
            (peano2
              (rewrite-rule-set
                (list (rewrite-rule
                        (fterm 'plus (list (fterm 's (list (vterm 'a))) (vterm 'b)))
                        (fterm 's (list (fterm 'plus (list (vterm 'a) (vterm 'b))))))
                      (rewrite-rule
                        (fterm 'plus (list (vterm 'v) (constant 'ZERO)))
                        (vterm 'v)))))
            ;; peano1 の第1規則の向きだけを反転したもの
            (peano-flipped
              (rewrite-rule-set
                (list (rewrite-rule
                        (vterm 'x)
                        (fterm 'plus (list (vterm 'x) (constant 'ZERO))))
                      (rewrite-rule
                        (fterm 'plus (list (fterm 's (list (vterm 'x))) (vterm 'y)))
                        (fterm 's (list (fterm 'plus (list (vterm 'x) (vterm 'y)))))))))
            ;; peano1 の真部分集合(第1規則のみ)
            (peano-subset
              (rewrite-rule-set
                (list (rewrite-rule
                        (fterm 'plus (list (vterm 'v) (constant 'ZERO)))
                        (vterm 'v))))))

        ;; 変数リネーム + 並び順入替は同一視される
        (is (alphabet-equivalent-p peano1 peano2))
        (is (alphabet-equivalent-p peano2 peano1))

        ;; 規則の向きは保持される(反転はα同値でない)
        (is (not (alphabet-equivalent-p peano1 peano-flipped)))

        ;; 真部分集合は両方向とも NIL
        (is (not (alphabet-equivalent-p peano1 peano-subset)))
        (is (not (alphabet-equivalent-p peano-subset peano1))))

      ;; 変数の共有構造の違いは区別される: f(x,y)->x と f(x,x)->x
      (is (not (alphabet-equivalent-p
                 (rewrite-rule-set
                   (list (rewrite-rule
                           (fterm 'f (list (vterm 'x) (vterm 'y)))
                           (vterm 'x))))
                 (rewrite-rule-set
                   (list (rewrite-rule
                           (fterm 'f (list (vterm 'x) (vterm 'x)))
                           (vterm 'x)))))))

      ;; 空集合同士は同値、空と非空は非同値
      (is (alphabet-equivalent-p (rewrite-rule-set nil) (rewrite-rule-set nil)))
      (is (not (alphabet-equivalent-p
                 (rewrite-rule-set nil)
                 (rewrite-rule-set
                   (list (rewrite-rule
                           (fterm 'f (list (vterm 'x)))
                           (vterm 'x)))))))

      ;; 多重度は見ない(set 意味論)ことの固定: α同値な重複2件を含む集合と
      ;; 1件の集合は同値と判定される。既存の clause-set / equation-set 用と
      ;; 一貫した仕様であり、完備化結果は alphabet-equivalent-p による重複排除を
      ;; 通るため実用上の問題はない。
      (is (alphabet-equivalent-p
            (rewrite-rule-set
              (list (rewrite-rule
                      (fterm 'plus (list (vterm 'p) (constant 'ZERO)))
                      (vterm 'p))
                    (rewrite-rule
                      (fterm 'plus (list (vterm 'q) (constant 'ZERO)))
                      (vterm 'q))))
            (rewrite-rule-set
              (list (rewrite-rule
                      (fterm 'plus (list (vterm 'v) (constant 'ZERO)))
                      (vterm 'v)))))))


(test clover.tests.subsumption.alphabet-equivalent-p.as-remove-duplicates-test
      ;; 節の簡約(clover.simplify)は、変数名だけが違う節(変種)の重複を
      ;; (remove-duplicates 節のリスト :test #'alphabet-equivalent-p) で取り除く。
      ;; その使い方が成り立つこと、つまり変種は1つにまとまり、変種でない節は残ることの固定。
      ;; (以前の clover.tests.simplify.%remove-alphabet-equal-clause の検査を引き継いでいる。)
      (flet ((dedupe (clauses)
               (remove-duplicates clauses :test #'alphabet-equivalent-p)))
        (let ((c1 (clause (list (literal nil 'P (list (vterm 'x))))))
              (c2 (clause (list (literal nil 'P (list (vterm 'y))))))
              (c3 (clause (list (literal nil 'P (list (vterm 'z))))))
              (q  (clause (list (literal nil 'Q (list (vterm 'x)))))))
          ;; 変種2節 → 1件。
          (is (= 1 (length (dedupe (list c1 c2)))))
          ;; 変種3節 → 1件。
          (is (= 1 (length (dedupe (list c1 c2 c3)))))
          ;; 変種でない節(P(x) と Q(x))は両方残る。
          (is (= 2 (length (dedupe (list c1 q)))))
          ;; 変種の間に別の節が挟まっていても、変種は1件になる。
          (is (= 2 (length (dedupe (list c1 q c2 c3)))))
          ;; 並び順を変えても、残る件数は同じ(判定が対称であること)。
          (is (= 2 (length (dedupe (list c3 c2 q c1)))))
          ;; 残るのは最後に現れた節(remove-duplicates の既定の動作)。
          (is (eq c3 (first (dedupe (list c1 c2 c3))))))))


;;;; ======================================================================
;;;; theta-subsume-p / strict-theta-subsume-p
;;;;
;;;; (theta-subsume-p c1 c2)        … c1 が c2 を θ-包摂する。
;;;;     c1 の変数への代入 σ があって、c1σ のリテラルがすべて c2 の中にある。
;;;;     c1 の複数のリテラルが、c2 の同じリテラルに重なってもよい(多対1)。
;;;;     リテラルの数についての条件はない(c1 のほうが長くてもよい)。
;;;; (strict-theta-subsume-p c1 c2) … c1 が c2 を厳密に θ-包摂する。
;;;;     上に加えて、c1 の各リテラルが c2 の「相異なる」リテラルに対応する(1対1)。
;;;;
;;;; どちらも、代入するのは c1 の変数だけ。c2 の変数は動かない記号として扱う。
;;;; c1 と c2 に同じ名前の変数があっても、無関係な変数として扱う(事前の改名は不要)。
;;;; 符号の違うリテラルは対応しない。
;;;;
;;;; 用語と定義は Krysia Broda "Automated Reasoning, Slides 6: Controlling Resolution"
;;;; (Imperial College London) の θ-subsumption / strict θ-subsumption による。
;;;;
;;;; 下の表記: 大文字は定数、小文字の x y z u v w p q は変数、f g は関数記号。
;;;; ======================================================================

(defun %pos (predicate &rest args) (literal nil predicate args))
(defun %neg (predicate &rest args) (literal t predicate args))
(defun %cl (&rest literals) (clause literals))
(defun %fn (symbol &rest args) (fterm symbol args))

(defun %answers (c1 c2)
  "(θ-包摂するか 厳密に θ-包摂するか) を、真偽値のリストで返す。"
  (list (and (theta-subsume-p c1 c2) t)
        (and (strict-theta-subsume-p c1 c2) t)))

(defun %both-p (c1 c2)      (equal '(t t)     (%answers c1 c2)))
(defun %neither-p (c1 c2)   (equal '(nil nil) (%answers c1 c2)))
(defun %theta-only-p (c1 c2) (equal '(t nil)  (%answers c1 c2)))

(defun %permutations (list)
  (if (null (rest list))
      (list list)
      (loop :for x :in list
            :append (mapcar (lambda (p) (cons x p))
                            (%permutations (remove x list :count 1 :test #'eq))))))


(test clover.tests.subsumption.theta-subsume-p.basic
      ;; 多対1が関係しない基本の例。θ-包摂と厳密な θ-包摂の答えは同じになる。
      (let ((x (vterm 'x)) (y (vterm 'y)) (u (vterm 'u)) (v (vterm 'v))
            (a (constant 'A)) (b (constant 'B)))
        ;; P(x) | Q(x)  と  P(A) | Q(A)
        (is (%both-p (%cl (%pos 'P x) (%pos 'Q x))
                     (%cl (%pos 'P a) (%pos 'Q a))))
        ;; P(x)  と  P(A) | Q(B): c2 に余分なリテラルがあってよい。
        (is (%both-p (%cl (%pos 'P x))
                     (%cl (%pos 'P a) (%pos 'Q b))))
        ;; P(x) | Q(x)  と  P(A) | Q(B): x を A にも B にもできない。
        (is (%neither-p (%cl (%pos 'P x) (%pos 'Q x))
                        (%cl (%pos 'P a) (%pos 'Q b))))
        ;; 並び順によらない: P(x) | Q(y)  と  Q(B) | P(A)
        (is (%both-p (%cl (%pos 'P x) (%pos 'Q y))
                     (%cl (%pos 'Q b) (%pos 'P a))))
        ;; 述語が違う
        (is (%neither-p (%cl (%pos 'P x)) (%cl (%pos 'Q a))))
        ;; 変数名だけが違う節(変種)は、どちら向きにも包摂する。
        (is (%both-p (%cl (%pos 'P x y) (%pos 'Q y))
                     (%cl (%pos 'P u v) (%pos 'Q v))))
        (is (%both-p (%cl (%pos 'P u v) (%pos 'Q v))
                     (%cl (%pos 'P x y) (%pos 'Q y))))
        ;; 自分自身は包摂する(反射律)。
        (let ((c (%cl (%pos 'P x) (%pos 'P a) (%neg 'Q x y))))
          (is (%both-p c c)))))

(test clover.tests.subsumption.theta-subsume-p.one-way
      ;; 代入できるのは c1 の変数だけ。c2 の変数は束縛しない。
      (let ((x (vterm 'x)) (u (vterm 'u)) (a (constant 'A)))
        ;; P(x) は P(A) を包摂するが、P(A) は P(x) を包摂しない。
        (is (%both-p    (%cl (%pos 'P x)) (%cl (%pos 'P a))))
        (is (%neither-p (%cl (%pos 'P a)) (%cl (%pos 'P x))))
        ;; P(f(x)) と P(u): u を f(x) にはできない。
        (is (%neither-p (%cl (%pos 'P (%fn 'f x))) (%cl (%pos 'P u))))
        ;; P(x) と P(f(u)): x を f(u) にできる。
        (is (%both-p (%cl (%pos 'P x)) (%cl (%pos 'P (%fn 'f u)))))))

(test clover.tests.subsumption.theta-subsume-p.sign
      ;; 符号の違うリテラルは対応しない。
      (let ((x (vterm 'x)) (a (constant 'A)) (b (constant 'B)))
        (is (%neither-p (%cl (%pos 'P x)) (%cl (%neg 'P a))))
        (is (%neither-p (%cl (%neg 'P x)) (%cl (%pos 'P a))))
        ;; 負リテラルどうしは対応する: !P(x)  と  !P(A) | Q(B)
        (is (%both-p (%cl (%neg 'P x)) (%cl (%neg 'P a) (%pos 'Q b))))
        ;; 符号が混ざった節: !P(x) | Q(x)  と  !P(A) | Q(A) | R(B)
        (is (%both-p (%cl (%neg 'P x) (%pos 'Q x))
                     (%cl (%neg 'P a) (%pos 'Q a) (%pos 'R b))))
        ;; !P(x) | Q(x)  と  P(A) | !Q(A): 符号が逆なので対応しない。
        (is (%neither-p (%cl (%neg 'P x) (%pos 'Q x))
                        (%cl (%pos 'P a) (%neg 'Q a))))))

(test clover.tests.subsumption.theta-subsume-p.empty-clause
      (let ((a (constant 'A)))
        ;; 空節は、どの節も包摂する(写すリテラルがない)。
        (is (%both-p (%cl) (%cl (%pos 'P a))))
        (is (%both-p (%cl) (%cl)))
        ;; 空でない節は、空節を包摂しない。
        (is (%neither-p (%cl (%pos 'P a)) (%cl)))))

(test clover.tests.subsumption.theta-subsume-p.backtracking
      ;; 最初に見つけた相手で決め打ちすると失敗する例。別の相手を試し直す必要がある。
      (let ((x (vterm 'x)) (y (vterm 'y))
            (a (constant 'A)) (b (constant 'B)) (c (constant 'C)))
        ;; P(x) | Q(x)  と  P(A) | P(B) | Q(B)
        ;;   P(x) を先頭の P(A) に対応させると Q(A) がなく行き詰まる。P(B) なら成立。
        (is (%both-p (%cl (%pos 'P x) (%pos 'Q x))
                     (%cl (%pos 'P a) (%pos 'P b) (%pos 'Q b))))
        ;; P(x) | P(A)  と  P(A) | P(B)
        ;;   厳密な θ-包摂では、P(x) を P(A) に対応させると P(A) の相手が残らない。
        ;;   P(x) を P(B) に対応させれば成立する。
        (is (%both-p (%cl (%pos 'P x) (%pos 'P a))
                     (%cl (%pos 'P a) (%pos 'P b))))
        ;; P(x,y) | P(y,x)  と  P(A,B) | P(B,C) | P(C,B)
        ;;   x=A,y=B では P(B,A) がない。x=B,y=C (または x=C,y=B) で成立。
        (is (%both-p (%cl (%pos 'P x y) (%pos 'P y x))
                     (%cl (%pos 'P a b) (%pos 'P b c) (%pos 'P c b))))
        ;; どの相手を選んでも成立しない: P(x,y) | P(y,x)  と  P(A,B) | P(B,C)
        (is (%neither-p (%cl (%pos 'P x y) (%pos 'P y x))
                        (%cl (%pos 'P a b) (%pos 'P b c))))))

(test clover.tests.subsumption.strict-theta-subsume-p.many-to-one
      ;; θ-包摂は成立するが、厳密な θ-包摂は成立しない例。
      ;; c1 の複数のリテラルが、c2 の同じリテラルに重なる(多対1)。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)) (w (vterm 'w)) (p (vterm 'p))
            (a (constant 'A)) (b (constant 'B)))
        ;; P(x) | P(y)  と  P(A): c1 のほうが長くても θ-包摂は成立する。
        (is (%theta-only-p (%cl (%pos 'P x) (%pos 'P y))
                           (%cl (%pos 'P a))))
        ;; P(x) | P(y)  と  P(A) | Q(B): c2 のリテラル数が足りていても、P は1つしかない。
        (is (%theta-only-p (%cl (%pos 'P x) (%pos 'P y))
                           (%cl (%pos 'P a) (%pos 'Q b))))
        ;; P(x) | P(y) | P(z)  と  P(A) | P(B): 3つを2つには1対1で対応させられない。
        (is (%theta-only-p (%cl (%pos 'P x) (%pos 'P y) (%pos 'P z))
                           (%cl (%pos 'P a) (%pos 'P b))))
        ;; スライドの例: P(x,A) | P(y,x)  は  P(A,A)  を θ-包摂するが、厳密にではない。
        (is (%theta-only-p (%cl (%pos 'P x a) (%pos 'P y x))
                           (%cl (%pos 'P a a))))
        ;; 凝縮できない c1 の例(簡約の単体テストと同じ組)。
        ;;   !d(x,y) | !d(y,x)  と  !d(w,w) | !c(z)
        (is (%theta-only-p (%cl (%neg 'd x y) (%neg 'd y x))
                           (%cl (%neg 'd w w) (%neg 'c z))))
        ;;   !d(x,A) | !d(B,y)  と  !d(B,A) | !c(z)
        (is (%theta-only-p (%cl (%neg 'd x a) (%neg 'd b y))
                           (%cl (%neg 'd b a) (%neg 'c z))))
        ;; 証明できる問いが unknown になった例の組(c1 と c2 に同じ名前の変数 z がある)。
        ;;   過去のゴール !d(x,y,z) | !d(y,x,w)  と  今のゴール !d(p,p,z) | !c(p)
        (is (%theta-only-p (%cl (%neg 'd x y z) (%neg 'd y x w))
                           (%cl (%neg 'd p p z) (%neg 'c p))))))

(test clover.tests.subsumption.strict-theta-subsume-p.one-to-one
      ;; 上の many-to-one と同じ c1 でも、c2 に相異なる相手が足りていれば、
      ;; 厳密な θ-包摂が成立する。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (a (constant 'A)) (b (constant 'B)))
        ;; P(x) | P(y)  と  P(A) | P(B)
        (is (%both-p (%cl (%pos 'P x) (%pos 'P y))
                     (%cl (%pos 'P a) (%pos 'P b))))
        ;; !d(x,A) | !d(B,y)  と  !d(B,A) | !d(B,B) | !c(z)
        ;;   !d(x,A) を !d(B,A) に、!d(B,y) を !d(B,B) に対応させる。
        (is (%both-p (%cl (%neg 'd x a) (%neg 'd b y))
                     (%cl (%neg 'd b a) (%neg 'd b b) (%neg 'c z))))
        ;; !d(x,y) | !d(y,x)  と  !d(A,B) | !d(B,A) | !c(z)
        (is (%both-p (%cl (%neg 'd x y) (%neg 'd y x))
                     (%cl (%neg 'd a b) (%neg 'd b a) (%neg 'c z))))
        ;; 同じゴールの繰り返し(ループ): !net(HA,HC)  と  !net(HA,HC)
        (is (%both-p (%cl (%neg 'net (constant 'HA) (constant 'HC)))
                     (%cl (%neg 'net (constant 'HA) (constant 'HC)))))
        ;; 過去のゴールのほうが一般的: !d(x)  と  !d(A) | !c(y)
        (is (%both-p (%cl (%neg 'd x))
                     (%cl (%neg 'd a) (%neg 'c y))))))

(test clover.tests.subsumption.theta-subsume-p.slide-exercises
      ;; 講義スライド(6bii)の練習問題
      ;; 「1つ目の節は、2つ目の節を(厳密に) θ-包摂するか」の9問。
      ;; スライドに答えは載っていない。下の答えは、定義から求めたもの。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)) (u (vterm 'u)) (v (vterm 'v))
            (a (constant 'A)) (b (constant 'B)) (c (constant 'C)))
        ;; 1. Q(x,x) | Q(x,y) | Q(y,z)  と  Q(A,A) | Q(B,B)
        ;;    x,y,z をすべて A にすれば、3つとも Q(A,A) に重なる。厳密には不成立(3つを2つへ)。
        (is (%theta-only-p (%cl (%pos 'Q x x) (%pos 'Q x y) (%pos 'Q y z))
                           (%cl (%pos 'Q a a) (%pos 'Q b b))))
        ;; 2. Q(A,x) | !R(x,A)  と  Q(A,B) | Q(A,C): !R の相手がない。
        (is (%neither-p (%cl (%pos 'Q a x) (%neg 'R x a))
                        (%cl (%pos 'Q a b) (%pos 'Q a c))))
        ;; 3. Q(z,y)  と  Q(u,v)
        (is (%both-p (%cl (%pos 'Q z y)) (%cl (%pos 'Q u v))))
        ;; 4. Q(x,x)  と  Q(u,v): x を u にも v にもできない。
        (is (%neither-p (%cl (%pos 'Q x x)) (%cl (%pos 'Q u v))))
        ;; 5. S(f(x),x)  と  S(u,g(u)): f(x) を変数 u には重ねられない。
        (is (%neither-p (%cl (%pos 'S (%fn 'f x) x))
                        (%cl (%pos 'S u (%fn 'g u)))))
        ;; 6. S(f(x),y)  と  S(u,g(u)): 同上。
        (is (%neither-p (%cl (%pos 'S (%fn 'f x) y))
                        (%cl (%pos 'S u (%fn 'g u)))))
        ;; 7. Q(u,v)  と  Q(x,x): u と v をどちらも x にする。
        (is (%both-p (%cl (%pos 'Q u v)) (%cl (%pos 'Q x x))))
        ;; 8. P(x) | P(y)  と  P(A)
        (is (%theta-only-p (%cl (%pos 'P x) (%pos 'P y)) (%cl (%pos 'P a))))
        ;; 9. Q(x,x) | Q(y,x)  と  Q(z,B): Q(x,x) を Q(z,B) に重ねると、x が z と B の両方になる。
        (is (%neither-p (%cl (%pos 'Q x x) (%pos 'Q y x))
                        (%cl (%pos 'Q z b))))))

(test clover.tests.subsumption.theta-subsume-p.shared-variable-names
      ;; c1 と c2 に同じ名前の変数があっても、改名なしで正しく判定する。
      (let ((x (vterm 'x)) (y (vterm 'y)) (a (constant 'A)))
        ;; P(x)  と  P(f(x)): c1 の x を、c2 の項 f(x) にする。
        (is (%both-p (%cl (%pos 'P x)) (%cl (%pos 'P (%fn 'f x)))))
        ;; P(x,y)  と  P(y,x): c1 の x を c2 の y に、c1 の y を c2 の x にする。
        (is (%both-p (%cl (%pos 'P x y)) (%cl (%pos 'P y x))))
        ;; P(x,y) | Q(x)  と  P(y,x) | Q(y)
        (is (%both-p (%cl (%pos 'P x y) (%pos 'Q x))
                     (%cl (%pos 'P y x) (%pos 'Q y))))
        ;; P(x) | Q(x)  と  P(x) | Q(A):
        ;;   c1 の x は c2 の x に対応づくので、Q(A) には対応できない。
        (is (%neither-p (%cl (%pos 'P x) (%pos 'Q x))
                        (%cl (%pos 'P x) (%pos 'Q a))))
        ;; P(x,x)  と  P(x,y): c1 の x が、c2 の x と y の両方になることはない。
        (is (%neither-p (%cl (%pos 'P x x)) (%cl (%pos 'P x y))))))

(test clover.tests.subsumption.theta-subsume-p.literal-order-independence
      ;; 答えは、c1 と c2 のリテラルの並び順に左右されない。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (a (constant 'A)) (b (constant 'B)) (c (constant 'C))
             (c1 (list (%pos 'P x) (%pos 'Q x y) (%pos 'P y)))
             ;; x=B, y=A で、P(B), Q(B,A), P(A) に1対1で対応する。
             (yes (list (%pos 'P a) (%pos 'P b) (%pos 'Q b a) (%pos 'R c)))
             ;; x=B, y=C とするしかないが、P(C) がない。
             (no  (list (%pos 'P a) (%pos 'P b) (%pos 'Q b c) (%pos 'R c))))
        (is (every (lambda (p1)
                     (every (lambda (p2) (%both-p (clause p1) (clause p2)))
                            (%permutations yes)))
                   (%permutations c1)))
        (is (every (lambda (p1)
                     (every (lambda (p2) (%neither-p (clause p1) (clause p2)))
                            (%permutations no)))
                   (%permutations c1)))))

(test clover.tests.subsumption.strict-theta-subsume-p.mutual-means-variant
      ;; 厳密な θ-包摂が双方向に成立するのは、変数名だけが違う節(変種)どうし。
      ;; θ-包摂の双方向では、変種でない節も通ってしまう。
      (let ((x (vterm 'x)) (y (vterm 'y)) (u (vterm 'u)) (v (vterm 'v)))
        (flet ((mutual-p (fn c1 c2)
                 (and (funcall fn c1 c2) (funcall fn c2 c1) t)))
          ;; 変種: P(x,y) | Q(y)  と  P(u,v) | Q(v)
          (let ((c1 (%cl (%pos 'P x y) (%pos 'Q y)))
                (c2 (%cl (%pos 'P u v) (%pos 'Q v))))
            (is (mutual-p #'theta-subsume-p c1 c2))
            (is (mutual-p #'strict-theta-subsume-p c1 c2)))
          ;; 変種でない: P(x) | P(y)  と  P(u)
          ;;   互いに θ-包摂する(同値な節)が、リテラル数が違うので変種ではない。
          (let ((c1 (%cl (%pos 'P x) (%pos 'P y)))
                (c2 (%cl (%pos 'P u))))
            (is (mutual-p #'theta-subsume-p c1 c2))
            (is (not (mutual-p #'strict-theta-subsume-p c1 c2)))))))

(test clover.tests.subsumption.theta-subsume-p.long-clauses
      ;; 同じ述語のリテラルが並ぶ長めの節でも、すぐに答えが出ること。
      ;; 止まらない実装でテスト全体が止まらないよう、制限時間(10秒)をつけて呼ぶ。
      (flet ((chain (terms)
               ;; P(t1,t2) | P(t2,t3) | ... という鎖
               (clause (loop :for (s d) :on terms :while d :collect (%pos 'P s d))))
             (answers-within-limit (c1 c2)
               (handler-case
                   (clover.lib.util:with-optional-timeout (10)
                     (%answers c1 c2))
                 (serious-condition () :timeout))))
        (let ((variables (mapcar #'vterm '(x1 x2 x3 x4 x5 x6 x7 x8)))
              (constants (mapcar #'constant '(A1 A2 A3 A4 A5 A6 A7 A8 A9 A10))))
          ;; 変数7本の鎖は、定数9本の鎖に1対1で写せる。
          (is (equal '(t t) (answers-within-limit (chain variables) (chain constants))))
          ;; 鎖の両端をつないで輪にすると、輪のない鎖には写せない。
          (let ((ring (clause (append (clause.literals (chain variables))
                                      (list (%pos 'P (first (last variables)) (first variables)))))))
            (is (equal '(nil nil) (answers-within-limit ring (chain constants))))))))

(test clover.tests.subsumption.theta-subsume-p.random-clauses
      ;; 乱数で作った節のうち、正しい答えを別の方法で求められる2つの場合を確かめる。
      ;;
      ;; (1) 代入で作った組: c1 に代入 σ を施したものへ、余分なリテラルを足して c2 を作る。
      ;;     作り方から、c1 は c2 を必ず θ-包摂する。
      ;;     c1σ のリテラルがすべて異なっていれば、厳密にも θ-包摂する。
      ;; (2) c1 に変数がない組: 包摂は「c1 のリテラルがすべて c2 の中にある」ことと同じになる。
      ;;     c1 にも c2 にも重複するリテラルはないので、厳密な θ-包摂も同じ答えになる。
      ;;
      ;; 以前はこの位置で、削除前の包摂関数 subsumption-clause-p (単一化で実装)と
      ;; 「リテラル数の条件 + theta-subsume-p」の答えを、乱数の節3,000組で比べていた。
      ;; 削除の直前まで全組で一致していた。比べる相手がなくなったので、このテストに置き換えた。
      (let ((state 20261207)
            (pool-1 (list (vterm 'x) (vterm 'y) (vterm 'z) (constant 'A) (constant 'B)))
            (pool-2 (list (vterm 'u) (vterm 'v) (vterm 'x) (constant 'A) (constant 'B)))
            (ground-pool (list (constant 'A) (constant 'B)))
            (failures nil)
            (strict-checked 0)
            (ground-positive 0)
            (ground-negative 0))
        (labels ((next (n)
                   ;; 実装に依存しない、決まった乱数列
                   (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
                   (mod (floor state 65536) n))
                 (pick (pool) (nth (next (length pool)) pool))
                 (random-term (pool)
                   (if (zerop (next 5))
                       (%fn 'f (pick pool))
                       (pick pool)))
                 (random-literal (pool)
                   (if (zerop (next 2))
                       (literal (zerop (next 4)) 'P (list (random-term pool)))
                       (literal (zerop (next 4)) 'Q (list (random-term pool) (random-term pool)))))
                 (without-duplicates (literals)
                   (remove-duplicates literals :test #'clover.equality:literal=))
                 (random-literals (pool min-length max-length)
                   (without-duplicates
                     (loop :repeat (+ min-length (next (1+ (- max-length min-length))))
                           :collect (random-literal pool))))
                 (substitute-term (term sigma)
                   ;; sigma は (変数名 . 項) の連想リスト。置き換えは1回だけ(置き換えた先は触らない)。
                   (cond
                     ((typep term 'vterm)
                      (let ((hit (assoc (vterm.var term) sigma)))
                        (if hit (cdr hit) term)))
                     ((typep term 'constant) term)
                     (t (fterm (fterm.fsymbol term)
                               (mapcar (lambda (arg) (substitute-term arg sigma))
                                       (fterm.args term))))))
                 (substitute-literal (lit sigma)
                   (literal (literal.negation lit)
                            (literal.predicate lit)
                            (mapcar (lambda (arg) (substitute-term arg sigma))
                                    (literal.args lit))))
                 (all-in-p (literals1 literals2)
                   (every (lambda (l) (member l literals2 :test #'clover.equality:literal=))
                          literals1)))
          (dotimes (i 2000)
            ;; (1) 代入で作った組
            (let* ((c1-literals (random-literals pool-1 1 3))
                   (sigma (list (cons 'x (random-term pool-2))
                                (cons 'y (random-term pool-2))
                                (cons 'z (random-term pool-2))))
                   (image (mapcar (lambda (l) (substitute-literal l sigma)) c1-literals))
                   (extra (random-literals pool-2 0 2))
                   (c1 (clause c1-literals))
                   (c2 (clause (without-duplicates (append extra image)))))
              (unless (theta-subsume-p c1 c2)
                (push (list "代入で作った組を θ-包摂しない" c1 c2) failures))
              (when (= (length image) (length (without-duplicates image)))
                (incf strict-checked)
                (unless (strict-theta-subsume-p c1 c2)
                  (push (list "代入で作った組(像がすべて異なる)を厳密に θ-包摂しない" c1 c2) failures))))
            ;; (2) c1 に変数がない組
            (let* ((c1-literals (random-literals ground-pool 1 2))
                   (c2-literals (random-literals (cons (vterm 'u) ground-pool) 2 6))
                   (expected (and (all-in-p c1-literals c2-literals) t))
                   (answers (%answers (clause c1-literals) (clause c2-literals))))
              (if expected (incf ground-positive) (incf ground-negative))
              (unless (equal answers (list expected expected))
                (push (list (format nil "変数のない c1: 期待 ~A に対して (θ 厳密)=~A" expected answers)
                            (clause c1-literals) (clause c2-literals))
                      failures))))
          (when failures
            (format t "~&[theta-subsume-p.random-clauses] ~D failures, e.g.:~%" (length failures))
            (loop :for (reason c1 c2) :in (subseq (reverse failures) 0 (min 5 (length failures)))
                  :do (format t "~&    ~A: [~A] vs [~A]~%" reason c1 c2)))
          ;; 空振りでないこと
          (is (< 100 strict-checked))
          (is (< 100 ground-positive))
          (is (< 100 ground-negative))
          (is (null failures)))))
