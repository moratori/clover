(defpackage clover.tests.simplify
  (:use :cl
        :clover.types
        :clover.logical-predicates
        :clover.unification.unify
        :clover.subsumption
        :clover.simplify
        :1am)
  (:import-from :clover.equality
                :clause=
                :clause-set=))
(in-package :clover.tests.simplify)



(test clover.tests.simplify.%remove-independent-clause

      (is 
        (let*((clause1
                (clause (list (literal nil 'P (list (constant 'A )))
                              (literal nil 'P (list (fterm 'g (list (vterm 'x))))))))
              (clause2
                (clause (list (literal nil 'P (list (vterm 'x)))
                              (literal nil 'P (list (constant 'h ))))))
              (clauses
                (list clause1 clause2))
              (expected
                (clause-set nil)))
          (clause-set= (clause-set (clover.simplify::%remove-independent-clause clauses))
                       expected)))
      
      (is 
        (let*((clause1
                (clause (list (literal t 'P (list (constant 'A )))
                              (literal nil 'P (list (fterm 'g (list (vterm 'x))))))))
              (clause2
                (clause (list (literal nil 'Q (list (vterm 'x)))
                              (literal nil 'P (list (constant 'h ))))))
              (clauses
                (list clause1 clause2))
              (expected
                (clause-set (list 
                              (clause (list (literal t 'P (list (constant 'A )))
                                            (literal nil 'P (list (fterm 'g (list (vterm 'x)))))))))))
          (clause-set= (clause-set (clover.simplify::%remove-independent-clause clauses))
                       expected)))
      
      (is 
        (let*((clause1
                (clause (list (literal t 'P (list (constant 'A )))
                              (literal t 'P (list (fterm 'g (list (vterm 'x))))))))
              (clause2
                (clause (list (literal t 'P (list (vterm 'x)))
                              (literal t 'P (list (constant 'h ))))))
              (clauses
                (list clause1 clause2))
              (expected
                (clause-set nil)))
          (clause-set= (clause-set (clover.simplify::%remove-independent-clause clauses))
                       expected)))
      )


(test clover.tests.simplify.simplify

      (is 
        (let*((clause1
                (clause (list (literal t 'P (list (constant 'f )))
                              (literal nil 'P (list (constant 'f ))))))
              (clause2
                (clause (list (literal t 'P (list (vterm 'x)))
                              (literal nil 'P (list (vterm 'x))))))
              (clause-set
                (clause-set (list clause1 clause2)))
              (expected
                (clause-set nil )))
          (clause-set= (full-simplify clause-set) expected)))

      )


(test clover.tests.simplify.%remove-subsumption
      ;; %remove-subsumption は「後続(j>i)の節が target を包摂するとき target を削除」する。
      ;; ここでは現実装で正しく動く（削除が起きる）ケースを固定する。
      (let ((general (clause (list (literal nil 'P (list (vterm 'x))))))    ; P(x)（一般）
            (special (clause (list (literal nil 'P (list (constant 'A))))))) ; P(A)（特殊）
        ;; (特殊, 一般): 後続の一般 P(x) が前の特殊 P(A) を包摂 → 特殊が削除され1件、一般が残る。
        (let ((result (clover.simplify::%remove-subsumption (list special general))))
          (is (= 1 (length result)))
          (is (clause= (first result) general)))
        ;; 互いに包摂しない節同士はどちらも残る。
        (let ((result (clover.simplify::%remove-subsumption
                        (list (clause (list (literal nil 'P (list (constant 'A)))))
                              (clause (list (literal nil 'Q (list (constant 'B)))))))))
          (is (= 2 (length result))))))


(test clover.tests.simplify.%remove-subsumption.order-dependence
      ;; 不具合の実証（現実装では FAIL する）:
      ;; %remove-subsumption の走査は j>i（後方限定）かつ包摂は非対称（一般 P(x) が
      ;; 特殊 P(A) を包摂し、逆は成り立たない）。このため「一般節が特殊節より前に並ぶ」と
      ;; 後方に包摂者が居らず、冗長な特殊節 P(A) が削除されない（並び順依存の削除漏れ）。
      ;; 包摂による冗長節除去は本来並び順に依存すべきでないため、両順序で特殊節は削除され
      ;; 結果1件になるべき。健全性は損なわれない（冗長節が残るだけ）が、削除取りこぼしは
      ;; 探索空間の肥大につながり得る。
      ;; 事実: src/simplify.lisp の %remove-subsumption が内側ループで (> j i) のみを見る。
      ;; 推奨(確度高): 「ある j(≠i) の節が target を包摂し、かつ相互包摂(=同値)でない、
      ;;   または同値なら index で一意の代表のみ残す」形にすれば、非対称包摂を順序に依らず削除できる。
      (let ((general (clause (list (literal nil 'P (list (vterm 'x))))))
            (special (clause (list (literal nil 'P (list (constant 'A)))))))
        ;; (一般, 特殊): 特殊 P(A) は一般 P(x) に包摂されるので削除され1件になるべき。
        ;; 現実装は2件を返すため、この is は FAIL する。
        (let ((result (clover.simplify::%remove-subsumption (list general special))))
          (is (= 1 (length result)))
          (is (clause= (first result) general)))))


;;; 変数名だけが違う節(変種)の重複除去。
;;; 以前は内部関数 %remove-alphabet-equal-clause が行っていた。現在は full-simplify と
;;; incremental-simplify の中で (remove-duplicates ... :test #'alphabet-equivalent-p) として
;;; 行っているので、公開関数を通して確かめる。
;;; alphabet-equivalent-p を remove-duplicates の判定に使えること自体のテストは
;;; tests/src/subsumption.lisp (alphabet-equivalent-p.as-remove-duplicates-test) にある。

(defun %unit (negation predicate &rest args)
  (clause (list (literal negation predicate args))))

(test clover.tests.simplify.full-simplify.variant-clauses-are-merged
      ;; 注: full-simplify では、変種どうしは互いに包摂し合うので、先に走る包摂の削除
      ;; (%remove-subsumption)でも1つにまとまる。このテストは「変種が1つになる」という
      ;; 結果を確かめるもので、どの段階がまとめたかは区別しない。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (a (constant 'A)) (b (constant 'B)) (c (constant 'C)))
        ;; P(x), P(y), P(z) は変種 → 1つになる。!P(A) は述語 P を両方の符号にするための節。
        (let ((result (full-simplify
                        (clause-set (list (%unit nil 'P x) (%unit nil 'P y) (%unit nil 'P z)
                                          (%unit t 'P a))))))
          (is (= 2 (length (clause-set.clauses result))))
          (is (= 1 (count-if (lambda (cl) (alphabet-equivalent-p cl (%unit nil 'P x)))
                             (clause-set.clauses result)))))
        ;; 変種でない節(P(x,A) と P(B,y))は、どちらも残る。
        (let ((result (full-simplify
                        (clause-set (list (%unit nil 'P x a) (%unit nil 'P b y)
                                          (%unit t 'P c c))))))
          (is (= 3 (length (clause-set.clauses result)))))))

(test clover.tests.simplify.incremental-simplify.variant-clauses-are-merged
      ;; incremental-simplify の包摂の削除は、今のゴール(:center)とほかの節の間だけを
      ;; 調べる。そのため、今のゴール以外の節どうしが変種のときは、包摂の削除では
      ;; まとまらず、変種の重複除去だけが働く。
      (flet ((center (negation predicate &rest args)
               (clause (list (literal negation predicate args)) nil nil nil :center)))
        (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
              (a (constant 'A)) (b (constant 'B)) (c (constant 'C)))
          ;; 前提 P(x), P(y), P(z) は変種 → 1つになる。今のゴール !P(A) は残る。
          (let* ((result (incremental-simplify
                           (clause-set (list (%unit nil 'P x) (%unit nil 'P y) (%unit nil 'P z)
                                             (center t 'P a))
                                       :snl)))
                 (clauses (clause-set.clauses result)))
            (is (= 2 (length clauses)))
            (is (= 1 (count :center clauses :key #'clause.clause-type)))
            (is (= 1 (count-if (lambda (cl) (alphabet-equivalent-p cl (%unit nil 'P x)))
                               clauses))))
          ;; 変種でない前提(P(x,A) と P(B,y))は、どちらも残る。
          (let ((result (incremental-simplify
                          (clause-set (list (%unit nil 'P x a) (%unit nil 'P b y)
                                            (center t 'P c c))
                                      :snl))))
            (is (= 3 (length (clause-set.clauses result))))))))


(test clover.tests.simplify.%remove-subsumption.mutual-subsumption
      ;; 回帰ガード: 相互に包摂し合う節（アルファ同値の変種・完全な重複節）は論理的に等価で
      ;; あり、代表を1つ残すべき。素朴な「自分以外のどれかが包摂するなら削除」だと、変種ペアは
      ;; 互いに相手に包摂されるため両方とも削除され、節が丸ごと失われる（完全性の毀損）。
      ;; 現行の %remove-subsumption は strict subsumption（逆向き不成立）なら削除し、
      ;; 相互包摂なら index（< j i）で最前の代表のみ残すため、変種・重複は 1 件に集約される。
      ;; （この回帰が再発すると 0 件になり、下記 (= 1 ...) が FAIL する。）

      ;; 変種 {P(x)} と {P(y)}（アルファ同値）→ 代表1件が残る（両方消えてはいけない）
      (is (= 1 (length
                 (clover.simplify::%remove-subsumption
                   (list (clause (list (literal nil 'P (list (vterm 'x)))))
                         (clause (list (literal nil 'P (list (vterm 'y))))))))))
      ;; 完全な重複節 {P(x)} と {P(x)}（別オブジェクト・同値）→ 代表1件が残る
      (is (= 1 (length
                 (clover.simplify::%remove-subsumption
                   (list (clause (list (literal nil 'P (list (vterm 'x)))))
                         (clause (list (literal nil 'P (list (vterm 'x))))))))))

      ;; 参考: strict subsumption（一般が特殊を包摂し逆は不成立）は方針に依らず
      ;; 冗長な特殊節が消えて 1 件になるべき（順序非依存）。これは正しい修正で PASS する。
      (is (= 1 (length
                 (clover.simplify::%remove-subsumption
                   (list (clause (list (literal nil 'P (list (vterm 'x)))))
                         (clause (list (literal nil 'P (list (constant 'A))))))))))
      (is (= 1 (length
                 (clover.simplify::%remove-subsumption
                   (list (clause (list (literal nil 'P (list (constant 'A)))))
                         (clause (list (literal nil 'P (list (vterm 'x)))))))))))


;;; ======================================================================
;;; incremental-simplify: 今のゴール(:center)の凝縮と、過去のゴール(:resolvent)に
;;; よる枝刈り (documents/clover-plan.md タスク1)
;;;
;;;   - 凝縮: 節全体を、ある代入で自分自身の真部分集合に写せるとき、その部分集合に
;;;     置き換える。結果は元の節と同値。例: !d(x) | !d(y) は y を x に写すと
;;;     !d(x) になるので、!d(x) に置き換える。
;;;   - 1対1の包摂: 過去のゴールが今のゴールを消してよいのは、過去のゴールの
;;;     リテラルを、今のゴールの「相異なる」リテラルに1つずつ対応させられるときだけ。
;;;     2つのリテラルを今のゴールの1つのリテラルに重ねる対応(多対1)では消さない。
;;;
;;; 名前に control を含むテストは、直す前から通る対照。
;;; どのテストも公開関数 incremental-simplify を通して確かめるので、
;;; 内部関数の名前や、凝縮をどの節に適用するかには依存しない。
;;; (多対1のテストでは、過去のゴールに凝縮できない節だけを使っている。)
;;; ======================================================================

(defun %neg (predicate &rest args)
  (literal t predicate args))

(defun %unary-premises ()
  ;; c(A)  /  !c(p) | d(p)
  ;; 述語 c, d が両方の符号で現れるようにして、%remove-independent-clause が
  ;; ゴールを消さないようにする。
  (let ((p (vterm 'p)))
    (list (clause (list (literal nil 'c (list (constant 'A)))))
          (clause (list (%neg 'c p) (literal nil 'd (list p)))))))

(defun %binary-premises ()
  ;; c(A)  /  !c(p) | !c(q) | d(p,q)
  (let ((p (vterm 'p)) (q (vterm 'q)))
    (list (clause (list (literal nil 'c (list (constant 'A)))))
          (clause (list (%neg 'c p) (%neg 'c q) (literal nil 'd (list p q)))))))

(defun %simplified-center (premises past-goal-literals center-literals)
  "前提・過去のゴール(nil なら無し)・今のゴールからなる :snl の状態を
   incremental-simplify に通し、残った今のゴールを返す。消されたら nil。"
  (let ((result (incremental-simplify
                  (clause-set
                    (append premises
                            (when past-goal-literals
                              (list (clause past-goal-literals nil nil nil :resolvent)))
                            (list (clause center-literals nil nil nil :center)))
                    :snl))))
    (find :center (clause-set.clauses result) :key #'clause.clause-type)))

(defun %goal (literals)
  (clause literals nil nil nil :center))


(test clover.tests.simplify.incremental-simplify.center-condensation
      ;; 直す前は失敗する(今のゴールは凝縮されず、そのまま残る)。
      (let ((x (vterm 'x)) (y (vterm 'y)) (a (constant 'A)))
        ;; !d(x) | !d(y)  →  !d(x)   (y を x に写す)
        (let ((center (%simplified-center (%unary-premises) nil
                                          (list (%neg 'd x) (%neg 'd y)))))
          (is (not (null center)))
          (is (alphabet-equivalent-p center (%goal (list (%neg 'd x))))))
        ;; !d(x) | !d(A)  →  !d(A)   (x を A に写す)
        (let ((center (%simplified-center (%unary-premises) nil
                                          (list (%neg 'd x) (%neg 'd a)))))
          (is (not (null center)))
          (is (alphabet-equivalent-p center (%goal (list (%neg 'd a))))))
        ;; !d(x) | !d(y) | !c(y)  →  !d(y) | !c(y)   (x を y に写す)
        (let ((center (%simplified-center (%unary-premises) nil
                                          (list (%neg 'd x) (%neg 'd y) (%neg 'c y)))))
          (is (not (null center)))
          (is (alphabet-equivalent-p center (%goal (list (%neg 'd y) (%neg 'c y))))))
        ;; !d(x,x) | !d(x,y)  →  !d(x,x)   (y を x に写す)
        (let ((center (%simplified-center (%binary-premises) nil
                                          (list (%neg 'd x x) (%neg 'd x y)))))
          (is (not (null center)))
          (is (alphabet-equivalent-p center (%goal (list (%neg 'd x x))))))))

(test clover.tests.simplify.incremental-simplify.control.center-not-condensable
      ;; 対照: 凝縮できないゴールは、リテラルを減らさずに残す(直す前から通る)。
      ;; リテラルを落としすぎると、同値でない(強すぎる)ゴールになり、
      ;; 証明できない問いを PROVABLE と答える誤りにつながる。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (a (constant 'A)) (b (constant 'B)))
        (flet ((unchanged-p (premises literals)
                 (let ((center (%simplified-center premises nil literals)))
                   (and center
                        (alphabet-equivalent-p center (%goal literals))))))
          ;; 2つを重ねると !d(B,A) になるが、これは元の節の一部ではない
          (is (unchanged-p (%binary-premises) (list (%neg 'd x a) (%neg 'd b y))))
          ;; x と y を入れ替えると節全体に写るだけで、真部分集合には写らない
          (is (unchanged-p (%binary-premises) (list (%neg 'd x y) (%neg 'd y x))))
          ;; 変数 y でつながった鎖
          (is (unchanged-p (%binary-premises) (list (%neg 'd x y) (%neg 'd y z))))
          ;; 述語が異なる
          (is (unchanged-p (%unary-premises) (list (%neg 'd x) (%neg 'c x)))))))

(test clover.tests.simplify.incremental-simplify.center-kept-against-many-to-one.symmetric-pair
      ;; 直す前は失敗する(今のゴールが消される)。
      ;; 過去のゴール !d(x,y) | !d(y,x) は、x と y をどちらも w に写すと、2つのリテラルが
      ;; 今のゴール !d(w,w) | !c(z) の1つのリテラル !d(w,w) に重なる(多対1)。
      ;; 今のゴールに !d のリテラルは1つしかないので、1対1には対応させられない。
      ;; 過去のゴール自体は凝縮できない。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)) (w (vterm 'w)))
        (let ((center (%simplified-center (%binary-premises)
                                          (list (%neg 'd x y) (%neg 'd y x))
                                          (list (%neg 'd w w) (%neg 'c z)))))
          (is (not (null center)))
          (is (alphabet-equivalent-p center (%goal (list (%neg 'd w w) (%neg 'c z))))))))

(test clover.tests.simplify.incremental-simplify.center-kept-against-many-to-one.constants
      ;; 直す前は失敗する(今のゴールが消される)。
      ;; 計画書の「凝縮だけでは足りない理由」の形。過去のゴール !d(x,A) | !d(B,y) は
      ;; 凝縮できないが、x を B、y を A に写すと、2つのリテラルが今のゴール
      ;; !d(B,A) | !c(z) の1つのリテラル !d(B,A) に重なる(多対1)。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (a (constant 'A)) (b (constant 'B)))
        (let ((center (%simplified-center (%binary-premises)
                                          (list (%neg 'd x a) (%neg 'd b y))
                                          (list (%neg 'd b a) (%neg 'c z)))))
          (is (not (null center)))
          (is (alphabet-equivalent-p center (%goal (list (%neg 'd b a) (%neg 'c z))))))))

(test clover.tests.simplify.incremental-simplify.control.center-removed-by-one-to-one
      ;; 対照: 1対1に対応させられる包摂では、今のゴールを消す(直す前から通る)。
      ;; 循環する規則で探索を止める枝刈りが、直した後も残っていることの固定。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (a (constant 'A)) (b (constant 'B)))
        ;; 過去 !d(x) / 今 !d(A) | !c(y)
        (is (null (%simplified-center (%unary-premises)
                                      (list (%neg 'd x))
                                      (list (%neg 'd a) (%neg 'c y)))))
        ;; 過去 !d(x,A) | !d(B,y) / 今 !d(B,A) | !d(B,B) | !c(z)
        ;;   !d(x,A) を !d(B,A) に、!d(B,y) を !d(B,B) に対応させられる
        (is (null (%simplified-center (%binary-premises)
                                      (list (%neg 'd x a) (%neg 'd b y))
                                      (list (%neg 'd b a) (%neg 'd b b) (%neg 'c z)))))
        ;; 過去 !d(x,y) | !d(y,x) / 今 !d(A,B) | !d(B,A) | !c(z)
        (is (null (%simplified-center (%binary-premises)
                                      (list (%neg 'd x y) (%neg 'd y x))
                                      (list (%neg 'd a b) (%neg 'd b a) (%neg 'c z)))))))


;;; ======================================================================
;;; リテラル数の条件: 長い節は、短い節を消さない
;;;
;;;   包摂で節を消すのは、包摂する側のリテラル数が、される側以下のときだけ。
;;;   θ-包摂そのもの(theta-subsume-p)にはリテラル数の条件がなく、長い節が、複数の
;;;   リテラルを相手の1つのリテラルに重ねて(多対1で)、短い節を包摂することがある。
;;;   そのときに短い節を消すと、短くて使いやすい節や、堂々巡りを止めるための
;;;   過去のゴールが失われる。条件は、次の3か所で theta-subsume-p の前に置かれている。
;;;     - %remove-subsumption の前向き・後ろ向き (full-simplify)
;;;     - %remove-subsumption-incremental の「今のゴールがほかの節を包摂」の分岐
;;;
;;;   下の2例は、乱数問題(tests/resources/horn_random/problems.txt)を流したときに
;;;   実際に現れた組を、述語名だけ変えたもの。
;;; ======================================================================

(test clover.tests.simplify.%remove-subsumption.longer-clause-does-not-remove-shorter
      ;; 長い規則  !pb(x) | !pb(y) | pd(x,y)
      ;; 短い規則  !pb(z) | pd(z,z)
      ;; 長い規則は、x と y をどちらも z に写すと、!pb(x) と !pb(y) が !pb(z) に重なって
      ;; 短い規則を θ-包摂する。逆向きは成立しない(pd(z,z) は pd(x,y) に写せない)。
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (a (constant 'A)) (b (constant 'B))
             (long-rule  (clause (list (%neg 'pb x) (%neg 'pb y) (literal nil 'pd (list x y)))))
             (short-rule (clause (list (%neg 'pb z) (literal nil 'pd (list z z))))))
        ;; この例の前提: 長い側だけが θ-包摂する
        (is (theta-subsume-p long-rule short-rule))
        (is (not (theta-subsume-p short-rule long-rule)))
        ;; どちらの並び順でも、2つとも残る(並び順で、前向き・後ろ向きの両方の分岐を通す)
        (is (= 2 (length (clover.simplify::%remove-subsumption (list long-rule short-rule)))))
        (is (= 2 (length (clover.simplify::%remove-subsumption (list short-rule long-rule)))))
        ;; 公開関数 full-simplify を通しても、2つとも残る。
        ;; pb(A) と !pd(A,A) は、述語 pb, pd を両方の符号にして、
        ;; %remove-independent-clause が規則を消さないようにするための節。
        (let ((clauses (clause-set.clauses
                         (full-simplify
                           (clause-set (list (clause (list (literal nil 'pb (list a))))
                                             (clause (list (%neg 'pd a a)))
                                             long-rule
                                             short-rule))))))
          (is (= 4 (length clauses)))
          (is (= 1 (count-if (lambda (cl) (alphabet-equivalent-p cl long-rule)) clauses)))
          (is (= 1 (count-if (lambda (cl) (alphabet-equivalent-p cl short-rule)) clauses))))
        ;; 対照: 短い節が長い節を包摂するときは、これまでどおり長い節を消す。
        ;;   !pb(x) | pd(x,y)  が  !pb(A) | !pb(B) | pd(A,B)  を包摂する
        (let ((general (clause (list (%neg 'pb x) (literal nil 'pd (list x y)))))
              (special (clause (list (%neg 'pb a) (%neg 'pb b) (literal nil 'pd (list a b))))))
          (dolist (clauses (list (list general special) (list special general)))
            (let ((result (clover.simplify::%remove-subsumption clauses)))
              (is (= 1 (length result)))
              (is (alphabet-equivalent-p (first result) general)))))))

(test clover.tests.simplify.incremental-simplify.longer-center-does-not-remove-shorter-past-goal
      ;; 今のゴール    !d(x,B) | !d(y,x)
      ;; 過去のゴール  !d(B,B)
      ;; 今のゴールは、x と y をどちらも B に写すと、2つのリテラルが !d(B,B) に重なって
      ;; 過去のゴールを θ-包摂する。今のゴールのほうが長いので、過去のゴールは消さない。
      ;; (過去のゴールは今のゴールを包摂しないので、今のゴールも残る。)
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)) (b (constant 'B)))
        (flet ((simplified (past-goal-literals center-literals)
                 (clause-set.clauses
                   (incremental-simplify
                     (clause-set
                       (append (%binary-premises)
                               (list (clause past-goal-literals nil nil nil :resolvent)
                                     (clause center-literals nil nil nil :center)))
                       :snl))))
               (count-of (clause-type clauses)
                 (count clause-type clauses :key #'clause.clause-type)))
          (let ((center-literals (list (%neg 'd x b) (%neg 'd y x)))
                (past-goal-literals (list (%neg 'd b b))))
            ;; この例の前提: 今のゴールだけが θ-包摂する
            (is (theta-subsume-p (clause center-literals) (clause past-goal-literals)))
            (is (not (theta-subsume-p (clause past-goal-literals) (clause center-literals))))
            (let ((clauses (simplified past-goal-literals center-literals)))
              (is (= 1 (count-of :resolvent clauses)))
              (is (= 1 (count-of :center clauses)))))
          ;; 対照: 今のゴールが過去のゴールより長くなければ、これまでどおり過去のゴールを消す。
          ;;   今のゴール !d(x,y) が、過去のゴール !d(B,B) | !c(z) を包摂する
          (let ((clauses (simplified (list (%neg 'd b b) (%neg 'c z))
                                     (list (%neg 'd x y)))))
            (is (= 0 (count-of :resolvent clauses)))
            (is (= 1 (count-of :center clauses)))))))


;;; ======================================================================
;;; condensation: 節1つの凝縮(内部関数を直接呼ぶ単体テスト)
;;;
;;;   凝縮は、節を同値でより短い節に置き換える。2つのリテラルを単一化して
;;;   節全体に代入し、その結果が元の節を包摂するとき(= 元の節と同値のとき)だけ
;;;   採用する。単一化しただけの節(因子)は、元の節より強い主張になりうるので、
;;;   置き換えてはいけない。
;;;
;;;   結果の変数名は実装に任せ、変数名の違いを除いて比べる。
;;; ======================================================================

(defun %pos (predicate &rest args)
  (literal nil predicate args))

(defun %condensed (literals)
  (clover.simplify::condensation (clause literals)))

(defun %condensed-to-p (literals expected-literals)
  "literals の節を凝縮した結果が、変数名の違いを除いて expected-literals の節と
   同じで、かつ、それ以上は凝縮されないこと。"
  (let ((result (%condensed literals)))
    (and (= (length expected-literals) (length (clause.literals result)))
         (alphabet-equivalent-p result (clause expected-literals))
         (= (length (clause.literals result))
            (length (clause.literals (clover.simplify::condensation result)))))))

(defun %not-condensed-p (literals)
  "literals の節が、凝縮で変わらないこと(リテラルが1つも増減・変化しない)。"
  (let ((result (%condensed literals)))
    (and (= (length literals) (length (clause.literals result)))
         (clause= result (clause literals)))))


(test clover.tests.simplify.condensation.condensable
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)) (u (vterm 'u))
            (a (constant 'A)))
        ;; !d(x) | !d(y)  →  !d(x)
        (is (%condensed-to-p (list (%neg 'd x) (%neg 'd y))
                             (list (%neg 'd x))))
        ;; !d(x) | !d(A)  →  !d(A)   変数のリテラルが、定数のリテラルに吸収される
        (is (%condensed-to-p (list (%neg 'd x) (%neg 'd a))
                             (list (%neg 'd a))))
        ;; !d(x) | !d(y) | !c(y)  →  !d(y) | !c(y)
        (is (%condensed-to-p (list (%neg 'd x) (%neg 'd y) (%neg 'c y))
                             (list (%neg 'd y) (%neg 'c y))))
        ;; !d(x,x) | !d(x,y)  →  !d(x,x)
        ;; 単一化が x を y に写す向きだと !d(y,y) になり、元の節の部分集合には
        ;; ならない。「部分集合か」ではなく「包摂するか」で判定する必要がある形。
        (is (%condensed-to-p (list (%neg 'd x x) (%neg 'd x y))
                             (list (%neg 'd x x))))
        ;; !p(x,y) | !p(y,z) | !p(u,u)  →  !p(u,u)
        ;; 2回の置き換えが要る。1回目の結果も、元の節の部分集合にはならない。
        (is (%condensed-to-p (list (%neg 'p x y) (%neg 'p y z) (%neg 'p u u))
                             (list (%neg 'p u u))))
        ;; !d(x) | !d(x)  →  !d(x)   重複リテラルも1つにまとまる
        (is (%condensed-to-p (list (%neg 'd x) (%neg 'd x))
                             (list (%neg 'd x))))
        ;; 規則 !d(x) | !d(y) | g(A)  →  !d(x) | g(A)
        ;; 正リテラルを含む節でも、同じ符号どうしはまとまる。
        (is (%condensed-to-p (list (%neg 'd x) (%neg 'd y) (%pos 'g a))
                             (list (%neg 'd x) (%pos 'g a))))
        ;; d(x) | d(y) | !c(A)  →  d(x) | !c(A)   正リテラルどうしもまとまる
        (is (%condensed-to-p (list (%pos 'd x) (%pos 'd y) (%neg 'c a))
                             (list (%pos 'd x) (%neg 'c a))))))

(test clover.tests.simplify.condensation.not-condensable
      ;; 単一化はできるが、凝縮してはいけない節。置き換えると元の節より強い
      ;; 主張になり、証明できる問いを unknown と答える誤りにつながる。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
            (a (constant 'A)) (b (constant 'B)))
        ;; 2つを重ねると !d(B,A)。事実が d(C,A) と d(B,D) のとき、元のゴールは
        ;; 証明できるが、!d(B,A) は証明できない。
        (is (%not-condensed-p (list (%neg 'd x a) (%neg 'd b y))))
        ;; 重ねると !d(y,y)
        (is (%not-condensed-p (list (%neg 'd x y) (%neg 'd y x))))
        ;; 重ねると !d(z,z)
        (is (%not-condensed-p (list (%neg 'd x y) (%neg 'd y z))))
        ;; 変数を共有する相手が違う: x は c と、y は e とつながっている
        (is (%not-condensed-p (list (%neg 'd x) (%neg 'd y) (%neg 'c x) (%neg 'e y))))
        ;; 述語が違う
        (is (%not-condensed-p (list (%neg 'd x) (%neg 'c x))))
        ;; 定数が違う
        (is (%not-condensed-p (list (%neg 'd a) (%neg 'd b))))
        ;; 単位節と空節
        (is (%not-condensed-p (list (%neg 'd x))))
        (is (%not-condensed-p nil))))

(test clover.tests.simplify.condensation.opposite-signs-are-not-merged
      ;; 符号の違うリテラルは、述語が同じで単一化できても、重ねてはいけない。
      ;; 再帰する規則はこの形をしている。符号を見ずに単一化すると、
      ;; !net(x,y) | net(y,x) が !net(y,y) | net(y,y) になり、この2つは符号が違って
      ;; 1つにまとまらないので、置き換えが終わらなくなる。
      ;; 止まらない実装でテスト全体が止まらないよう、制限時間をつけて呼ぶ。
      ;; 時間切れの通知は error ではない(serious-condition)ので、ここで受けて
      ;; 失敗(nil)に変える。
      (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)))
        (flet ((not-condensed-p (literals)
                 (handler-case
                     (clover.lib.util:with-optional-timeout (5)
                       (%not-condensed-p literals))
                   (serious-condition () nil))))
          ;; 対称律
          (is (not-condensed-p (list (%neg 'net x y) (%pos 'net y x))))
          ;; 推移律C
          (is (not-condensed-p (list (%neg 'reach x y) (%neg 'reach y z) (%pos 'reach x z))))
          ;; !d(x) | d(y)
          (is (not-condensed-p (list (%neg 'd x) (%pos 'd y)))))))

(test clover.tests.simplify.condensation.keeps-clause-attributes
      ;; 凝縮しても、親・単一化子・節の型・使用回数は元の節のまま。
      ;; 今のゴール(:center)や過去のゴール(:resolvent)の型が変わると、
      ;; 探索が今のゴールを見失う。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (parent1 (clause (list (%neg 'g (constant 'A)))))
             (parent2 (clause (list (%neg 'd x) (%neg 'd y) (%pos 'g (constant 'A)))))
             (mgu (unifier-set nil)))
        (flet ((attributes-kept-p (literals expected-length)
                 (let ((result (clover.simplify::condensation
                                 (clause literals parent1 parent2 mgu :center 3))))
                   (and (= expected-length (length (clause.literals result)))
                        (eq parent1 (clause.parent1 result))
                        (eq parent2 (clause.parent2 result))
                        (eq mgu (clause.unifier result))
                        (eq :center (clause.clause-type result))
                        (= 3 (clause.used-cnt result))))))
          ;; 凝縮される場合
          (is (attributes-kept-p (list (%neg 'd x) (%neg 'd y)) 1))
          ;; 凝縮されない場合
          (is (attributes-kept-p (list (%neg 'd x) (%neg 'c y)) 2)))))
