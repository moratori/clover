;;;; clover.match.instantiate のテスト(照合の結果を当てる)
;;;;
;;;; (apply-binding-set term binding-set) は、照合の結果(対応表)どおりに、項の変数を
;;;; 「同時に1回だけ」置き換える。置き換えた結果には、もう対応表を当てない。
;;;; たとえば {x→y, y→A} を x に当てると y になる(A にはならない)。
;;;; 単一化用の apply-unifier-set は束縛を連鎖させるので、ここが違う。
;;;; 対象は、項(変数・定数・関数項)とリテラル。
;;;;
;;;; (apply-binding object binding) は、対応を1つだけ当てる。
;;;;
;;;; 照合そのもの(match)のテストは tests/src/match/matcher.lisp にある。

(defpackage clover.tests.match.instantiate
  (:use :cl
        :clover.types
        :1am)
  (:import-from :clover.match.matcher
                :match)
  (:import-from :clover.match.instantiate
                :apply-binding-set
                :apply-binding)
  (:import-from :clover.equality
                :term=
                :literal=))
(in-package :clover.tests.match.instantiate)


(defun %f (&rest args) (fterm 'f args))
(defun %g (&rest args) (fterm 'g args))


;;; ======================================================================
;;; apply-binding-set: 照合の結果を項に当てる
;;; ======================================================================

(test clover.tests.match.instantiate.apply-binding-set.leaf
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (a (constant 'A)) (b (constant 'B))
             (bindings (binding-set (list (binding x a) (binding y (%f b z))))))
        ;; 対応表にある変数は、対応する項に置き換わる。
        (is (term= a (apply-binding-set x bindings)))
        (is (term= (%f b z) (apply-binding-set y bindings)))
        ;; 対応表にない変数は、そのまま。
        (is (term= z (apply-binding-set z bindings)))
        ;; 定数は、そのまま。
        (is (term= a (apply-binding-set a bindings)))
        (is (term= b (apply-binding-set b bindings)))
        ;; 空の対応表では、何も変わらない。
        (is (term= x (apply-binding-set x (binding-set nil))))
        (is (term= (%f x a) (apply-binding-set (%f x a) (binding-set nil))))))

(test clover.tests.match.instantiate.apply-binding-set.function-term
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (a (constant 'A)) (b (constant 'B))
             (bindings (binding-set (list (binding x a) (binding y (%g b))))))
        ;; f(x,y) → f(A,g(B))
        (is (term= (%f a (%g b)) (apply-binding-set (%f x y) bindings)))
        ;; 入れ子と、同じ変数の複数の出現: f(g(x),x,z) → f(g(A),A,z)
        (is (term= (%f (%g a) a z) (apply-binding-set (%f (%g x) x z) bindings)))
        ;; 変数を含まない項は、そのまま。
        (is (term= (%f a (%g b)) (apply-binding-set (%f a (%g b)) bindings)))
        ;; 対応表にない変数だけの項は、そのまま。
        (is (term= (%f z z) (apply-binding-set (%f z z) bindings)))))

(test clover.tests.match.instantiate.apply-binding-set.no-chaining
      ;; 置き換えは同時に1回だけ。置き換えた結果に、もう一度対応表を当てない。
      ;; 単一化用の apply-unifier-set は連鎖させる({x→y, y→A} を x に当てると A)が、
      ;; 照合の結果では、右辺の y は target 側の別の変数なので、連鎖させてはいけない。
      (let ((x (vterm 'x)) (y (vterm 'y)) (a (constant 'A)))
        ;; {x→y, y→A}: x は y に、y は A に。対応表の並び順によらない。
        (dolist (bindings (list (binding-set (list (binding x y) (binding y a)))
                                (binding-set (list (binding y a) (binding x y)))))
          (is (term= y (apply-binding-set x bindings)))
          (is (term= a (apply-binding-set y bindings)))
          (is (term= (%f y a) (apply-binding-set (%f x y) bindings))))
        ;; {x→y, y→x}: 入れ替わるだけ。f(x,y) → f(y,x)
        (dolist (bindings (list (binding-set (list (binding x y) (binding y x)))
                                (binding-set (list (binding y x) (binding x y)))))
          (is (term= (%f y x) (apply-binding-set (%f x y) bindings))))
        ;; {x→f(x)}: x は f(x) に。f(f(x)) にはならない。
        (let ((bindings (binding-set (list (binding x (%f x))))))
          (is (term= (%f x) (apply-binding-set x bindings)))
          (is (term= (%g (%f x) (%f x)) (apply-binding-set (%g x x) bindings))))))

(test clover.tests.match.instantiate.apply-binding-set.instantiates-pattern-to-target
      ;; match と対になる性質: 照合に成功したとき、その結果を pattern に当てると
      ;; target と同じ項になる。pattern と target に同じ名前の変数があっても成り立つ。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (u (vterm 'u)) (v (vterm 'v))
            (a (constant 'A)) (b (constant 'B)))
        (flet ((round-trip-p (pattern target)
                 (let ((bindings (match pattern target)))
                   (and bindings
                        (term= target (apply-binding-set pattern bindings))))))
          ;; 変数名が重ならない組
          (is (round-trip-p x a))
          (is (round-trip-p x (%f u (%g v))))
          (is (round-trip-p (%f x y) (%f a b)))
          (is (round-trip-p (%f x y) (%f u u)))
          (is (round-trip-p (%f x (%g y) x) (%f (%g u) (%g a) (%g u))))
          (is (round-trip-p (%f (%g x y) z) (%f (%g a (%f u)) (%g v v))))
          ;; 変数名が重なる組
          (is (round-trip-p x x))
          (is (round-trip-p x (%f x)))
          (is (round-trip-p (%f x y) (%f y x)))
          (is (round-trip-p (%f x y) (%f y a)))
          (is (round-trip-p (%f x y z) (%f z x y)))
          (is (round-trip-p (%f x (%g y)) (%f (%g y) (%g x)))))))

(test clover.tests.match.instantiate.apply-binding-set.rule-right-hand-side
      ;; 書き換えでの使い方: 規則の左辺を項に照合し、結果を規則の右辺に当てる。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (a (constant 'A)) (zero (constant 'ZERO)))
        (flet ((plus (l r) (fterm 'plus (list l r))))
          ;; 規則 f(x,y) → y を f(A,x) に使う。右辺 y は、項の側の x になる。
          (is (term= x (apply-binding-set y (match (%f x y) (%f a x)))))
          ;; 規則 plus(plus(x,y),z) → plus(x,plus(y,z)) を plus(plus(ZERO,x),y) に使う。
          ;; 結果は plus(ZERO,plus(x,y))。
          (is (term= (plus zero (plus x y))
                     (apply-binding-set (plus x (plus y z))
                                        (match (plus (plus x y) z)
                                               (plus (plus zero x) y))))))))


;;; ======================================================================
;;; apply-binding-set: 照合の結果をリテラルに当てる
;;; ======================================================================

(test clover.tests.match.instantiate.apply-binding-set.literal
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (a (constant 'A)) (b (constant 'B))
             (bindings (binding-set (list (binding x a) (binding y b)))))
        ;; P(x,y) → P(A,B)
        (is (literal= (literal nil 'P (list a b))
                      (apply-binding-set (literal nil 'P (list x y)) bindings)))
        ;; 符号と述語は変わらない: !Q(y,x) → !Q(B,A)
        (is (literal= (literal t 'Q (list b a))
                      (apply-binding-set (literal t 'Q (list y x)) bindings)))
        ;; 対応表にない変数と、定数は、そのまま: P(x,z,B) → P(A,z,B)
        (is (literal= (literal nil 'P (list a z b))
                      (apply-binding-set (literal nil 'P (list x z b)) bindings)))
        ;; 同じ変数の複数の出現: P(x,x) → P(A,A)
        (is (literal= (literal nil 'P (list a a))
                      (apply-binding-set (literal nil 'P (list x x)) bindings)))
        ;; 引数の関数項の中の変数も置き換わる: P(f(x,g(y))) → P(f(A,g(B)))
        (is (literal= (literal nil 'P (list (%f a (%g b))))
                      (apply-binding-set (literal nil 'P (list (%f x (%g y)))) bindings)))
        ;; 変数を含まないリテラルは、そのまま。
        (is (literal= (literal nil 'P (list a b))
                      (apply-binding-set (literal nil 'P (list a b)) bindings)))
        ;; 引数のない述語は、そのまま。
        (is (literal= (literal t 'P nil)
                      (apply-binding-set (literal t 'P nil) bindings)))
        ;; 空の対応表では、何も変わらない。
        (is (literal= (literal nil 'P (list x y))
                      (apply-binding-set (literal nil 'P (list x y)) (binding-set nil))))))

(test clover.tests.match.instantiate.apply-binding-set.literal.returns-literal
      ;; 結果はリテラルで、元のリテラルは変わらない。
      (let* ((x (vterm 'x)) (a (constant 'A))
             (original (literal t 'P (list x)))
             (result (apply-binding-set original (binding-set (list (binding x a))))))
        (is (typep result 'literal))
        (is (literal= (literal t 'P (list a)) result))
        (is (literal= (literal t 'P (list x)) original))))

(test clover.tests.match.instantiate.apply-binding-set.literal.no-chaining
      ;; 項の場合と同じく、置き換えは同時に1回だけ。
      (let ((x (vterm 'x)) (y (vterm 'y)) (a (constant 'A)))
        ;; {x→y, y→A}: P(x,y) → P(y,A)。対応表の並び順によらない。
        (dolist (bindings (list (binding-set (list (binding x y) (binding y a)))
                                (binding-set (list (binding y a) (binding x y)))))
          (is (literal= (literal nil 'P (list y a))
                        (apply-binding-set (literal nil 'P (list x y)) bindings))))
        ;; {x→y, y→x}: P(x,y) → P(y,x)
        (is (literal= (literal nil 'P (list y x))
                      (apply-binding-set (literal nil 'P (list x y))
                                         (binding-set (list (binding x y) (binding y x))))))))

(test clover.tests.match.instantiate.apply-binding-set.literal.instantiates-pattern-to-target
      ;; match と対になる性質: リテラルどうしの照合に成功したとき、その結果を
      ;; pattern に当てると、target と同じリテラルになる。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (a (constant 'A)) (b (constant 'B)))
        (flet ((round-trip-p (pattern target)
                 (let ((bindings (match pattern target)))
                   (and bindings
                        (literal= target (apply-binding-set pattern bindings))))))
          (is (round-trip-p (literal nil 'P (list x y)) (literal nil 'P (list a b))))
          (is (round-trip-p (literal nil 'P (list x x)) (literal nil 'P (list a a))))
          (is (round-trip-p (literal nil 'P (list x b)) (literal nil 'P (list a b))))
          (is (round-trip-p (literal t 'P (list x (%f y z))) (literal t 'P (list a (%f b a)))))
          (is (round-trip-p (literal nil 'P (list a b)) (literal nil 'P (list a b))))
          (is (round-trip-p (literal nil 'P nil) (literal nil 'P nil)))
          ;; target が変数を含む場合
          (is (round-trip-p (literal nil 'P (list x y)) (literal nil 'P (list y x)))))))

(test clover.tests.match.instantiate.apply-binding-set.literal.rule-head
      ;; 前向き連鎖での使い方: 規則の本体を事実に照合し、結果を頭部に当てる。
      ;; 規則 !reach(x,y) | !edge(y,z) | reach(x,z) に、reach(A,B) と edge(B,C) を当てる。
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (a (constant 'A)) (b (constant 'B)) (c (constant 'C))
             (first-match (match (literal nil 'reach (list x y))
                                 (literal nil 'reach (list a b))))
             (second-match (match (literal nil 'edge (list y z))
                                  (literal nil 'edge (list b c))
                                  first-match)))
        (is (literal= (literal nil 'reach (list a c))
                      (apply-binding-set (literal nil 'reach (list x z)) second-match)))))


;;; ======================================================================
;;; apply-binding: 対応を1つだけ当てる
;;; ======================================================================

(test clover.tests.match.instantiate.apply-binding
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (a (constant 'A)) (b (constant 'B))
             (x-to-a (binding x a)))
        ;; 変数
        (is (term= a (apply-binding x x-to-a)))
        (is (term= y (apply-binding y x-to-a)))
        ;; 定数
        (is (term= b (apply-binding b x-to-a)))
        ;; 関数項: f(x,g(x),y) → f(A,g(A),y)
        (is (term= (%f a (%g a) y) (apply-binding (%f x (%g x) y) x-to-a)))
        ;; リテラル: !P(x,y) → !P(A,y)。符号と述語は変わらない。
        (is (literal= (literal t 'P (list a y))
                      (apply-binding (literal t 'P (list x y)) x-to-a)))
        ;; x→f(x) を当てても、置き換えた結果には当て直さない。
        (is (term= (%f x) (apply-binding x (binding x (%f x)))))))
