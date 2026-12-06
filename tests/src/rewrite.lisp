(defpackage clover.tests.rewrite
  (:use :cl
        :clover.types
        :clover.logical-predicates
        :clover.unification.unify
        :clover.subsumption
        :clover.rewrite
        :clover.rename
        :1am)
  (:import-from :clover.equality
                :term=))
(in-package :clover.tests.rewrite)


(defun term-set= (list1 list2)
  (and 
    (null (set-difference list1 list2 :test #'term=))
    (null (set-difference list2 list1 :test #'term=))))


(test clover.tests.rewrite.rewrite.shared-variable-names
      ;; 規則と対象の項に同じ名前の変数があっても、正しく書き換わること。
      ;; 規則の変数と項の変数は別物として扱う(事前の改名をしない実装のため)。
      ;; 照合の結果を、束縛を連鎖させる方法で右辺に当てると、ここで誤る。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)) (u (vterm 'u))
            (a (constant 'A)) (zero (constant 'ZERO)))
        (flet ((f (l r) (fterm 'f (list l r)))
               (plus (l r) (fterm 'plus (list l r))))
          ;; 対照: 変数名が重ならない場合。f(A,u) を f(x,y) → y で書き換えると u。
          (is (term= u (rewrite (f a u) (rewrite-rule (f x y) y))))
          ;; f(A,x) を f(x,y) → y で書き換えると x(項の側の x)。A ではない。
          (is (term= x (rewrite (f a x) (rewrite-rule (f x y) y))))
          ;; f(y,x) を f(x,y) → f(y,x) で書き換えると f(x,y)。
          (is (term= (f x y) (rewrite (f y x) (rewrite-rule (f x y) (f y x)))))
          ;; plus(plus(ZERO,x),y) を結合則 plus(plus(x,y),z) → plus(x,plus(y,z)) で
          ;; 書き換えると plus(ZERO,plus(x,y))。
          (is (term= (plus zero (plus x y))
                     (rewrite (plus (plus zero x) y)
                              (rewrite-rule (plus (plus x y) z)
                                            (plus x (plus y z)))))))))


(test clover.tests.rewrite.rewrite-final.test1

      (let* ((target
              (fterm 'f (list (fterm 'f (list (constant 'A ) (vterm 'y)))
                              (constant 'B ))))
             (rule-set
              (rewrite-rule-set
                (list
                  (rewrite-rule (fterm 'f (list (vterm 'x) (vterm 'y)))
                                (vterm 'x)))))
            (result
              (rewrite-final target rule-set))
            (expected
              (constant 'A )))

        (is (term= result expected)))

      (let* ((target
               (fterm 'reverse (list (fterm 'cons (list (constant 'A )
                                                        (fterm 'cons (list (constant 'B )
                                                                           (constant 'NIL )))))))
              )
             (rule-set
              (rewrite-rule-set
                (list
                  (rewrite-rule (fterm 'append (list (constant 'NIL ) (vterm 'x)))
                                (vterm 'x))
                  (rewrite-rule (fterm 'append (list (fterm 'cons
                                                            (list (vterm 'x)
                                                                  (vterm 'y)))
                                                     (vterm 'z)))
                                (fterm 'cons (list (vterm 'x)
                                                   (fterm 'append (list (vterm 'y)
                                                                        (vterm 'z))))))
                  (rewrite-rule (fterm 'reverse (list (constant 'NIL ) ))
                                (constant 'NIL ))

                  (rewrite-rule (fterm 'reverse (list (fterm 'reverse (list
                                                                        (vterm 'x))) ))
                                (vterm 'x))
                  (rewrite-rule (fterm 'reverse (list (fterm 'cons (list (vterm 'x)
                                                                         (vterm 'y))) ))
                                (fterm 'append (list (fterm 'reverse (list (vterm 'y)))
                                                     (fterm 'cons (list (vterm 'x)
                                                                        (constant 'NIL ))))))
                  (rewrite-rule (fterm 'reverse (list (fterm 'append (list (vterm 'x)
                                                                           (fterm 'cons (list (vterm 'y)
                                                                                              (constant 'NIL )))))))
                                (fterm 'cons (list (vterm 'y)
                                                   (fterm 'reverse (list (vterm 'x))))))
                  )))
            (result
              (rewrite-final target rule-set))
            (expected
              (fterm 'cons (list (constant 'B )
                                 (fterm 'cons (list (constant 'A )
                                                    (constant 'NIL )))))))

        (is (term= result expected)))
      )


(test clover.tests.rewrite.rewrite-final.test2

      (let* ((target
               (fterm 'reverse (list (vterm 'x))))
             (rule-set
              (rewrite-rule-set
                (list
                  (rewrite-rule (fterm 'reverse (list (constant 'NIL ) ))
                                (constant 'NIL ))
                  )))
            (result
              (rewrite-final target rule-set))
            (expected
              (fterm 'reverse (list (vterm 'x)))))

        (is (term= result expected)))

      (let* ((target
               (fterm 'f (list (vterm 'x) (vterm 'y))))
             (rule-set
              (rewrite-rule-set
                (list
                  (rewrite-rule (fterm 'f (list (vterm 'u) (vterm 'u)))
                                (vterm 'u)))))
            (result
              (rewrite-final target rule-set))
            (expected
              target))

        (is (term= result expected)))
      )

(test clover.tests.rewrite.rewrite-final.test3

      (let* ((target
               (fterm 'reverse (list (constant 'NIL ))))
             (rule-set
              (rewrite-rule-set
                (list
                  (rewrite-rule (fterm 'reverse (list (constant 'NIL ) ))
                                (constant 'NIL ))
                  )))
            (result
              (rewrite-final target rule-set))
            (expected
              (constant 'NIL )))

        (is (term= result expected)))
      )

(test clover.tests.rewrite.rewrite-final.test4

      (let* ((target
               (fterm 'Inv (list
                             (fterm 'Inv (list 
                                           (fterm 'Inv (list 
                                                         (fterm 'Inv (list (fterm 'mult (list (vterm 'x)
                                                                                              (fterm 'Inv (list (vterm 'x))))))))))))))

             (rule-set
              (rewrite-rule-set
                (list
                  (rewrite-rule (fterm 'Inv (list (constant 'E )))
                                (constant 'E ))
                  (rewrite-rule (fterm 'mult (list (constant 'E ) (vterm 'x)))
                                (vterm 'x))
                  (rewrite-rule (fterm 'mult (list (vterm 'x) (constant 'E )))
                                (vterm 'x))
                  (rewrite-rule (fterm 'Inv (list (fterm 'Inv (list (vterm 'x)))))
                                (vterm 'x))
                  (rewrite-rule (fterm 'mult (list (fterm 'Inv (list (vterm 'x)))
                                                   (vterm 'x)
                                                   ))
                                (constant 'E ))
                  (rewrite-rule (fterm 'mult (list (vterm 'x) 
                                                   (fterm 'Inv (list (vterm 'x)))))
                                (constant 'E ))
                  (rewrite-rule (fterm 'Inv (list (fterm 'mult (list (vterm 'x)
                                                                     (vterm 'y)))))
                                (fterm 'mult (list (fterm 'Inv (list (vterm 'y)))
                                                   (fterm 'Inv (list (vterm 'x))))))
                  (rewrite-rule (fterm 'mult (list (fterm 'mult (list (vterm 'x)
                                                                      (vterm 'y)))
                                                   (vterm 'z)))
                                (fterm 'mult (list (vterm 'x)
                                                   (fterm 'mult (list (vterm 'y)
                                                                      (vterm 'z))))))
                  (rewrite-rule (fterm 'mult (list (fterm 'Inv (list (vterm 'x)))
                                                   (fterm 'mult (list (vterm 'x)
                                                                      (vterm 'y)))))
                                (vterm 'y))
                  (rewrite-rule (fterm 'mult (list (vterm 'x)
                                                   (fterm 'mult (list (fterm 'Inv (list (vterm 'x)))
                                                                      (vterm 'y)))))
                                (vterm 'y)))))
            (result
              (rewrite-final target rule-set))
            (expected
              (constant 'E )))

        (is (term= result expected)))
      )


(test clover.tests.rewrite.rewrite-final.test5
      (let* ((target 
               (fterm 'f (list (vterm 'x))))
             (rule
               (rewrite-rule
                 (fterm 'f (list (vterm 'z)))
                 (constant 'A)))
             (result
               (rewrite-final target rule))
             (expected
               (constant 'A)))
        (is (term= result expected))
        )
      )

(test clover.tests.rewrite.rewrite-final.test6
      (let* ((target 
               (fterm 'mult (list (vterm 'x) (fterm 'mult (list (vterm 'y) (vterm 'z))))))
             (rule
               (rewrite-rule
                 (fterm 'mult (list (fterm 'inv (list (vterm 'w))) (vterm 'w)))
                 (constant 'ONE)))
             (result
               (rewrite-final target rule))
             (expected
               target))
        (is (term= result expected))
        )
      )

(test clover.tests.rewrite.rewrite-all-ways.test1
      (let* ((target 
               (fterm 'f (list (vterm 'x))))
             (rule1
               (rewrite-rule
                 (fterm 'f (list (vterm 'z)))
                 (constant 'A)))
             (rule2
               (rewrite-rule
                 (fterm 'f (list (vterm 'z)))
                 (fterm 'g (list (vterm 'z)))))
             (rule-set
               (rewrite-rule-set
                 (list rule1 rule2)))
             (expected
               (list (constant 'A)
                     (fterm 'g (list (vterm 'x)))))
             (result
               (rewrite-all-ways target rule-set)))
        (is (term-set= result expected))))


(test clover.tests.rewrite.rewrite-all-ways.test2
      (let* ((target 
               (fterm 'f (list (vterm 'x))))
             (rule1
               (rewrite-rule
                 (fterm 'f (list (vterm 'z)))
                 (fterm 'h (list (vterm 'z)))))
             (rule2
               (rewrite-rule
                 (fterm 'f (list (vterm 'w)))
                 (fterm 'g (list (vterm 'w)))))
             (rule-set
               (rewrite-rule-set
                 (list rule1 rule2)))
             (expected
               (list
                 (fterm 'h (list (vterm 'x)))
                 (fterm 'g (list (vterm 'x)))))
             (result
               (rewrite-all-ways target rule-set)))
        (is (term-set= result expected))))


(test clover.tests.rewrite.rewrite-all-ways.test3
      (let* ((target 
               (fterm 'plus (list (fterm 'plus (list (constant 'ZERO) (vterm 'x))) (vterm 'y))))
             (rule1
               (rewrite-rule
                 (fterm 'plus (list (constant 'ZERO) (vterm 'w)))
                 (vterm 'w)))
             (rule2
               (rewrite-rule
                 (fterm 'plus (list (fterm 'plus (list (vterm 'x) (vterm 'y))) (vterm 'z)))
                 (fterm 'plus (list (vterm 'x) (fterm 'plus (list (vterm 'y) (vterm 'z)))))))
             (rule-set
               (rewrite-rule-set
                 (list rule1 rule2)))
             (expected
               (list
                 (fterm 'plus (list (vterm 'x) (vterm 'y)))
                 (fterm 'plus (list (constant 'ZERO) (fterm 'plus (list (vterm 'x) (vterm 'y)))))))
             (result
               (rewrite-all-ways target rule-set)))
        (is (term-set= result expected))))


(test clover.tests.rewrite.rewrite-all-ways.test4
      (let* ((target 
               (fterm 'plus (list 
                              (fterm 'plus 
                                     (list (fterm 'inv (list (vterm 'x))) (vterm 'x))) 
                              (vterm 'y))))
             (rule1
               (rewrite-rule
                 (fterm 'plus (list (fterm 'inv (list (vterm 'w))) (vterm 'w)))
                 (constant 'ZERO)))
             (rule2
               (rewrite-rule
                 (fterm 'plus (list (fterm 'plus (list (vterm 'x) (vterm 'y))) (vterm 'z)))
                 (fterm 'plus (list (vterm 'x) (fterm 'plus (list (vterm 'y) (vterm 'z)))))))
             (rule-set
               (rewrite-rule-set 
                 (list rule1 rule2)))
             (expected
               (list 
                 (fterm 'plus (list (constant 'ZERO) (vterm 'y)))
                 (fterm 'plus (list (fterm 'inv (list (vterm 'x))) 
                                    (fterm 'plus (list (vterm 'x) (vterm 'y)))))))
             (result
               (rewrite-all-ways target rule-set)))
        (is (term-set= result expected))))

(test clover.tests.rewrite.rewrite-all-ways.test5
      (let* ((target 
               (fterm 'plus (list 
                              (fterm 'plus 
                                     (list (fterm 'plus (list (vterm 'x) (vterm 'y))) 
                                           (vterm 'z))) 
                              (vterm 'w))))
             (rule1
               (rewrite-rule
                 (fterm 'plus (list (fterm 'plus (list (vterm 'x) (vterm 'y))) (vterm 'z)))
                 (fterm 'plus (list (vterm 'x) (fterm 'plus (list (vterm 'y) (vterm 'z)))))))
             (rule2
               (rewrite-rule
                 (fterm 'plus (list (fterm 'plus (list (vterm 'v) (vterm 'w))) (vterm 'u)))
                 (fterm 'plus (list (vterm 'v) (fterm 'plus (list (vterm 'w) (vterm 'u)))))))
             (rules-set
               (rewrite-rule-set (list rule1 rule2)))
             (expected
               (list 
                 (fterm 'plus (list (fterm 'plus (list (vterm 'x) (fterm 'plus (list (vterm 'y) (vterm 'z))))) 
                                    (vterm 'w)))
                 (fterm 'plus (list (fterm 'plus (list (vterm 'x) (vterm 'y)))
                                    (fterm 'plus (list (vterm 'z) (vterm 'w)))))))
             (result
               (rewrite-all-ways target rules-set)))
        (is (term-set= result expected))))



#|

todo: 要改善。rewrite-all-ways の不具合実証用テスト。


(test clover.tests.rewrite.rewrite-all-ways.constant-redex
      ;; 横展開調査で判明した不具合: rewrite-all-ways の constant メソッド
      ;; (src/rewrite.lisp の (term constant) メソッドが nil を返す) が
      ;; (term fterm) メソッドを遮蔽し、定数が被書換項(redex)になる場合を取りこぼす。
      ;; rewrite / rewrite-final は定数を正しく書き換えるのと非対称。
      ;; → 下の2つは現実装では FAIL する（NIL が返る）。

      ;; 定数そのもの A を A->B で書き換え
      (is (term-set=
            (rewrite-all-ways (constant 'A)
                              (rewrite-rule (constant 'A) (constant 'B)))
            (list (constant 'B))))

      ;; fterm の引数位置にある定数 g(A,A) を A->B で（2つの書換位置）
      (is (term-set=
            (rewrite-all-ways (fterm 'g (list (constant 'A) (constant 'A)))
                              (rewrite-rule (constant 'A) (constant 'B)))
            (list (fterm 'g (list (constant 'B) (constant 'A)))
                  (fterm 'g (list (constant 'A) (constant 'B))))))

      ;; 対照: 非定数 redex は現状でも正しく列挙される
      (is (term-set=
            (rewrite-all-ways (fterm 'f (list (fterm 'g (list (vterm 'z)))))
                              (rewrite-rule (fterm 'g (list (vterm 'w))) (constant 'C)))
            (list (fterm 'f (list (constant 'C)))))))

|#
