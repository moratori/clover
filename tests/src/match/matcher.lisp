;;;; clover.match.matcher:match のテスト(片方向の照合)
;;;;
;;;; (match pattern target) は、pattern の変数だけに代入して pattern を target と
;;;; ちょうど同じ形にできるかを調べる。
;;;;   - できるとき: 変数と項の対応表を binding-set で返す(対応が1つもなくても binding-set)。
;;;;   - できないとき: nil を返す。
;;;;
;;;; 単一化(find-most-general-unifier-set)との違い:
;;;;   - target の変数は束縛しない。定数と同じ「動かない記号」として扱う。
;;;;   - そのため向きがある。(match p t) と (match t p) は別の問い。
;;;;   - pattern と target に同じ名前の変数があっても、無関係な変数として扱う。
;;;;     事前の改名も、出現検査も要らない。
;;;;   - 結果の型が違う。単一化は unifier-set、照合は binding-set を返す。
;;;;     binding-set は「pattern の変数が target のどの項に対応するか」の表で、
;;;;     束縛を連鎖させて適用する apply-unifier-set には渡せない。
;;;;     照合の結果を当てる関数(apply-binding-set)のテストは
;;;;     tests/src/match/instantiate.lisp にある。
;;;;
;;;; 省略できる3つ目の引数は「これまでの束縛」。包摂の判定のように、複数のリテラルを
;;;; 順に照合しながら束縛を引き継ぐときに使う。渡された束縛と矛盾する照合は nil になる。
;;;;
;;;; このテストが前提にしている約束(実装と食い違う場合は、テスト側を見直すこと):
;;;;   1. リテラルどうしの照合は、述語・引数の数に加えて、符号も同じときだけ成功する。
;;;;      (「対応表どおりに置き換えた pattern が target と literal= になる」ことを
;;;;       成功の定義とする。)
;;;;   2. binding-set の中身は、pattern の変数(src)から target の項(dst)への対応。
;;;;      同じ変数の対応は1つだけ入る。

(defpackage clover.tests.match.matcher
  (:use :cl
        :clover.types
        :1am)
  (:import-from :clover.match.matcher
                :match)
  (:import-from :clover.equality
                :term=
                :literal=))
(in-package :clover.tests.match.matcher)


;;; ======================================================================
;;; 共通の道具
;;; ======================================================================

(defun %f (&rest args) (fterm 'f args))
(defun %g (&rest args) (fterm 'g args))

(defun %bound-to (bindings variable)
  "bindings の中で variable に対応づけられた項を返す。なければ nil。"
  (when bindings
    (let ((found (find variable (binding-set.bindings bindings)
                       :key #'binding.src :test #'term=)))
      (when found (binding.dst found)))))

(defun %binds-p (bindings variable term)
  "bindings が variable を term に対応づけているか。"
  (let ((dst (%bound-to bindings variable)))
    (and dst (term= dst term))))

(defun %binding-set= (result expected)
  "照合の結果 result (失敗なら nil) が、expected と同じ対応の集まりか。並び順は問わない。"
  (flet ((included-p (set1 set2)
           (every (lambda (b)
                    (%binds-p set2 (binding.src b) (binding.dst b)))
                  (binding-set.bindings set1))))
    (and (typep result 'binding-set)
         (= (length (binding-set.bindings result))
            (length (binding-set.bindings expected)))
         (included-p result expected)
         (included-p expected result))))

(defun %empty-success-p (result)
  "照合に成功し、対応が1つもないこと。"
  (and (typep result 'binding-set)
       (null (binding-set.bindings result))))

(defun %instantiate (object bindings)
  "テスト用の検算: 対応表どおりに、object の変数を一度だけ置き換える(連鎖させない)。"
  (etypecase object
    (vterm (or (%bound-to bindings object) object))
    (fterm (fterm (fterm.fsymbol object)
                  (mapcar (lambda (arg) (%instantiate arg bindings))
                          (fterm.args object))))
    (literal (literal (literal.negation object)
                      (literal.predicate object)
                      (mapcar (lambda (arg) (%instantiate arg bindings))
                              (literal.args object))))))

(defun %instance-p (pattern target)
  "照合に成功し、結果の対応表どおりに pattern を置き換えると target と同じになるか。"
  (let ((result (match pattern target)))
    (and result
         (let ((applied (%instantiate pattern result)))
           (if (typep pattern 'literal)
               (literal= applied target)
               (term= applied target))))))


;;; ======================================================================
;;; 変数のパターン
;;; ======================================================================

(test clover.tests.match.matcher.match.variable-pattern
      ;; パターンが変数なら、相手が何であっても成功し、その項に対応づける。
      (let ((x (vterm 'x)) (y (vterm 'y)) (a (constant 'A)))
        ;; 定数
        (is (%binding-set= (match x a)
                          (binding-set (list (binding x a)))))
        ;; 別の変数
        (is (%binding-set= (match x y)
                          (binding-set (list (binding x y)))))
        ;; 関数項(中に変数を含む)
        (is (%binding-set= (match x (%f a y))
                          (binding-set (list (binding x (%f a y))))))))

(test clover.tests.match.matcher.match.variable-pattern.same-name-in-target
      ;; target に同じ名前の変数があっても、無関係な記号として扱う。
      (let ((x (vterm 'x)))
        ;; x と x: 成功する。
        (is (match x x))
        ;; x と f(x): 成功する(出現検査をしない)。x は f(x) に対応づく。
        ;; 単一化では x = f(x) となり失敗する形。
        (is (%binds-p (match x (%f x)) x (%f x)))))


;;; ======================================================================
;;; 定数のパターン
;;; ======================================================================

(test clover.tests.match.matcher.match.constant-pattern
      (let ((y (vterm 'y)) (a (constant 'A)) (b (constant 'B)))
        ;; 同じ定数: 成功。束縛は空だが、nil ではなく binding-set が返る。
        (is (%empty-success-p (match a (constant 'A))))
        ;; 違う定数
        (is (null (match a b)))
        ;; 定数と関数項
        (is (null (match a (%f a))))
        (is (null (match (%f a) a)))
        ;; 定数のパターンと、変数の target: target の変数は束縛しないので失敗。
        ;; 単一化では y→A で成功する形。
        (is (null (match a y)))))


;;; ======================================================================
;;; 関数項のパターン
;;; ======================================================================

(test clover.tests.match.matcher.match.function-term
      (let ((x (vterm 'x)) (y (vterm 'y)) (u (vterm 'u))
            (a (constant 'A)) (b (constant 'B)))
        ;; f(x,y) と f(A,g(B))
        (is (%binding-set= (match (%f x y) (%f a (%g b)))
                          (binding-set (list (binding x a)
                                             (binding y (%g b))))))
        ;; 入れ子: f(g(x),B) と f(g(A),B)
        (is (%binding-set= (match (%f (%g x) b) (%f (%g a) b))
                          (binding-set (list (binding x a)))))
        ;; 変数のない同じ項: 成功。束縛は空。
        (is (%empty-success-p (match (%f a (%g b)) (%f a (%g b)))))
        ;; 関数記号が違う
        (is (null (match (%f x) (%g a))))
        ;; 引数の数が違う
        (is (null (match (%f x) (%f a b))))
        (is (null (match (%f x y) (%f a))))
        ;; 入れ子の中で関数記号が違う
        (is (null (match (%f (%g x)) (%f (%f a)))))
        ;; 入れ子の中で定数が違う
        (is (null (match (%f x a) (%f b b))))
        ;; 関数項のパターンと、変数の target: 失敗(target の変数は束縛しない)。
        (is (null (match (%f x) u)))
        (is (null (match (%f (%g x)) (%f u))))))

(test clover.tests.match.matcher.match.repeated-variable
      ;; パターンに同じ変数が複数回現れるとき、すべて同じ項に対応しなければならない。
      (let ((x (vterm 'x)) (u (vterm 'u)) (v (vterm 'v))
            (a (constant 'A)) (b (constant 'B)))
        ;; f(x,x) と f(A,A)
        (is (%binding-set= (match (%f x x) (%f a a))
                          (binding-set (list (binding x a)))))
        ;; f(x,x) と f(A,B): x を A にも B にもできない。
        (is (null (match (%f x x) (%f a b))))
        ;; f(x,x) と f(u,u)
        (is (%binding-set= (match (%f x x) (%f u u))
                          (binding-set (list (binding x u)))))
        ;; f(x,x) と f(u,v): 失敗。単一化では u と v を同じにして成功する形。
        (is (null (match (%f x x) (%f u v))))
        ;; f(x,g(x)) と f(A,g(A))
        (is (%binding-set= (match (%f x (%g x)) (%f a (%g a)))
                          (binding-set (list (binding x a)))))
        ;; f(x,g(x)) と f(A,g(B)): 入れ子の奥で矛盾する。
        (is (null (match (%f x (%g x)) (%f a (%g b)))))
        ;; f(g(x),x) と f(g(A),B): 先に入れ子の中で決まった束縛と矛盾する。
        (is (null (match (%f (%g x) x) (%f (%g a) b))))
        ;; f(x,x) と f(g(u),g(u))
        (is (%binding-set= (match (%f x x) (%f (%g u) (%g u)))
                          (binding-set (list (binding x (%g u))))))
        ;; f(x,x) と f(g(u),g(v)): 失敗。
        (is (null (match (%f x x) (%f (%g u) (%g v)))))))


;;; ======================================================================
;;; 向きがあること
;;; ======================================================================

(test clover.tests.match.matcher.match.one-way
      (let ((x (vterm 'x)) (y (vterm 'y)) (u (vterm 'u)) (v (vterm 'v))
            (a (constant 'A)) (b (constant 'B)))
        ;; f(x) は f(A) に照合できるが、逆はできない。
        (is (match (%f x) (%f a)))
        (is (null (match (%f a) (%f x))))
        ;; f(x,B) と f(A,u): 単一化は成功する(x→A, u→B)が、照合はどちら向きも失敗。
        (is (null (match (%f x b) (%f a u))))
        (is (null (match (%f a u) (%f x b))))
        ;; 変数名だけが違う項(変種)は、どちら向きにも照合できる。
        (is (match (%f x y) (%f u v)))
        (is (match (%f u v) (%f x y)))
        ;; f(x,y) は f(u,u) に照合できるが、逆はできない(一般的なほうがパターン)。
        (is (match (%f x y) (%f u u)))
        (is (null (match (%f u u) (%f x y))))))


;;; ======================================================================
;;; pattern と target に同じ名前の変数がある場合
;;; ======================================================================

(test clover.tests.match.matcher.match.shared-variable-names
      ;; 改名せずに呼んでも正しく動くこと。pattern の x と target の x は別物。
      (let ((x (vterm 'x)) (y (vterm 'y)) (a (constant 'A)))
        ;; f(x,y) と f(y,x): 成功。pattern の x は target の y に、
        ;; pattern の y は target の x に対応する。
        (let ((result (match (%f x y) (%f y x))))
          (is (%binds-p result x y))
          (is (%binds-p result y x)))
        ;; f(x,y) と f(y,A): 成功。x は target の y に、y は A に対応する。
        (let ((result (match (%f x y) (%f y a))))
          (is (%binds-p result x y))
          (is (%binds-p result y a)))
        ;; f(x,x) と f(x,x): 成功。
        (is (match (%f x x) (%f x x)))
        ;; f(x,x) と f(x,A): 失敗。1つ目の引数で x は target の x に対応づいたので、
        ;; 2つ目の引数で A には対応できない。
        ;; (「x と x は同じだから束縛を記録しない」実装だと、誤って成功する。)
        (is (null (match (%f x x) (%f x a))))
        (is (null (match (%f x x) (%f a x))))
        ;; f(x,x) と f(y,x): 失敗。
        (is (null (match (%f x x) (%f y x))))
        ;; f(x,y,x) と f(y,x,y): 成功。x は y に、y は x に対応する。
        (is (match (fterm 'h (list x y x)) (fterm 'h (list y x y))))
        ;; f(x,y,x) と f(y,x,x): 失敗。x が y と x の両方に対応することになる。
        (is (null (match (fterm 'h (list x y x)) (fterm 'h (list y x x)))))))


;;; ======================================================================
;;; リテラルの照合
;;; ======================================================================

(test clover.tests.match.matcher.match.literal
      (let ((x (vterm 'x)) (y (vterm 'y)) (u (vterm 'u))
            (a (constant 'A)) (b (constant 'B)))
        ;; P(x,B) と P(A,B)
        (is (%binding-set= (match (literal nil 'P (list x b))
                                 (literal nil 'P (list a b)))
                          (binding-set (list (binding x a)))))
        ;; 負リテラルどうし: !P(x,y) と !P(A,f(u))
        (is (%binding-set= (match (literal t 'P (list x y))
                                 (literal t 'P (list a (%f u))))
                          (binding-set (list (binding x a)
                                             (binding y (%f u))))))
        ;; 引数のないリテラル: P と P。成功し、束縛は空。
        (is (%empty-success-p (match (literal nil 'P nil) (literal nil 'P nil))))
        ;; 述語が違う
        (is (null (match (literal nil 'P (list x)) (literal nil 'Q (list a)))))
        ;; 引数の数が違う
        (is (null (match (literal nil 'P (list x)) (literal nil 'P (list a b)))))
        (is (null (match (literal nil 'P (list x y)) (literal nil 'P (list a)))))
        ;; 引数が照合できない
        (is (null (match (literal nil 'P (list x x)) (literal nil 'P (list a b)))))
        (is (null (match (literal nil 'P (list a)) (literal nil 'P (list u)))))))

(test clover.tests.match.matcher.match.literal.sign
      ;; 符号が違うリテラルは、述語と引数が照合できても失敗する(冒頭の約束1)。
      ;; find-most-general-unifier-set は符号を見ないが、照合は
      ;; 「代入した pattern が target と同じリテラルになること」を成功とする。
      (let ((x (vterm 'x)) (a (constant 'A)))
        (is (null (match (literal nil 'P (list x)) (literal t 'P (list a)))))
        (is (null (match (literal t 'P (list x)) (literal nil 'P (list a)))))
        (is (null (match (literal nil 'P nil) (literal t 'P nil))))
        ;; 符号が同じなら成功する(正どうし、負どうし)。
        (is (match (literal nil 'P (list x)) (literal nil 'P (list a))))
        (is (match (literal t 'P (list x)) (literal t 'P (list a))))))


;;; ======================================================================
;;; これまでの束縛を引き継ぐ(3つ目の引数)
;;; ======================================================================

(test clover.tests.match.matcher.match.with-bindings
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (a (constant 'A)) (b (constant 'B)) (c (constant 'C))
             (x-is-a (binding-set (list (binding x a)))))
        ;; すでに x→A のとき、x と A の照合は成功し、x→A は保たれる。
        (is (%binds-p (match x a x-is-a) x a))
        ;; すでに x→A のとき、x と B の照合は失敗する。
        (is (null (match x b x-is-a)))
        ;; 新しい変数 y は束縛に加わり、渡した束縛 x→A も残る。
        (let ((result (match y b x-is-a)))
          (is (%binds-p result x a))
          (is (%binds-p result y b)))
        ;; 関数項: f(x,y) と f(A,C)。x→A と矛盾しないので成功し、y→C が加わる。
        (let ((result (match (%f x y) (%f a c) x-is-a)))
          (is (%binds-p result x a))
          (is (%binds-p result y c)))
        ;; 関数項: f(x,y) と f(B,C)。x→A と矛盾するので失敗。
        (is (null (match (%f x y) (%f b c) x-is-a)))
        ;; 関数項: f(y,x) と f(C,B)。後ろの引数で x→A と矛盾するので失敗。
        (is (null (match (%f y x) (%f c b) x-is-a)))
        ;; 照合に関係しない束縛(z→C)も、結果に残る。
        (let ((result (match (%f x) (%f a) (binding-set (list (binding z c))))))
          (is (%binds-p result z c))
          (is (%binds-p result x a)))
        ;; 空の束縛を明示して渡しても、省略したときと同じ。
        (is (%binding-set= (match (%f x y) (%f a b) (binding-set nil))
                          (match (%f x y) (%f a b))))))

(test clover.tests.match.matcher.match.with-bindings.across-literals
      ;; 包摂の判定での使い方: 節のリテラルを順に照合し、束縛を引き継ぐ。
      ;;   節 !p(x) | !q(x) を、!p(A) | !q(A) には写せるが、!p(A) | !q(B) には写せない。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (a (constant 'A)) (b (constant 'B))
             (first-step (match (literal t 'p (list x)) (literal t 'p (list a)))))
        (is (%binds-p first-step x a))
        ;; 2つ目のリテラル !q(x) と !q(A): x→A と合うので成功。
        (is (match (literal t 'q (list x)) (literal t 'q (list a)) first-step))
        ;; 2つ目のリテラル !q(x) と !q(B): x→A と矛盾するので失敗。
        (is (null (match (literal t 'q (list x)) (literal t 'q (list b)) first-step)))
        ;; 2つ目のリテラル !q(x,y) と !q(A,B): 成功し、y→B が加わる。
        (let ((result (match (literal t 'q (list x y)) (literal t 'q (list a b)) first-step)))
          (is (%binds-p result x a))
          (is (%binds-p result y b)))))


;;; ======================================================================
;;; 結果の性質
;;; ======================================================================

(test clover.tests.match.matcher.match.result-instantiates-pattern-to-target
      ;; 照合に成功したとき、結果の対応表どおりに pattern を置き換えると
      ;; target と同じになる。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (u (vterm 'u)) (v (vterm 'v))
            (a (constant 'A)) (b (constant 'B)))
        (is (%instance-p x a))
        (is (%instance-p x (%f u (%g v))))
        (is (%instance-p (%f x y) (%f a b)))
        (is (%instance-p (%f x y) (%f u u)))
        (is (%instance-p (%f x (%g y) x) (%f (%g u) (%g a) (%g u))))
        (is (%instance-p (%f (%g x y) z) (%f (%g a (%f u)) (%g v v))))
        (is (%instance-p (literal t 'P (list x (%f y) x))
                         (literal t 'P (list u (%f (%g v)) u))))
        (is (%instance-p (literal nil 'P (list x y z))
                         (literal nil 'P (list a a a))))))

(test clover.tests.match.matcher.match.binds-only-pattern-variables
      ;; 結果の束縛の左辺に現れるのは、pattern の変数だけ。target の変数は現れない。
      (let* ((x (vterm 'x)) (y (vterm 'y)) (u (vterm 'u)) (v (vterm 'v))
             (result (match (%f x (%g y) x) (%f u (%g (%f v)) u))))
        (is (not (null result)))
        (is (every (lambda (b)
                     (member (binding.src b) (list x y) :test #'term=))
                   (binding-set.bindings result)))
        (is (%binds-p result x u))
        (is (%binds-p result y (%f v)))))
