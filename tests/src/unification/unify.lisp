(defpackage clover.tests.unification.unify
  (:use :cl
        :clover.conditions
        :clover.unification.unify
        :clover.subsumption
        :clover.types
        :clover.logical-predicates
        :1am)
  (:import-from :clover.tests.util
                :skip-test
                )
  (:import-from :clover.equality
                :term=
                :unifier-set=
                :clause=))
(in-package :clover.tests.unification.unify)



(test clover.tests.unification.unify.%collect-disagreement-set 
      (is 
        (let ((us 
                (clover.unification.unify::%collect-disagreement-set 
                  (vterm 'x) (vterm 'y))))
          (unifier-set= 
            us
            (unifier-set 
              (list (unifier (vterm 'x) (vterm 'y)))))))

      (is 
        (let ((us 
                (clover.unification.unify::%collect-disagreement-set 
                  (vterm 'x) (fterm 'f (list (vterm 'z))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (fterm 'f (list (vterm 'z)))))))))

      (is 
        (let ((us 
                (clover.unification.unify::%collect-disagreement-set 
                  (fterm 'f (list (vterm 'x))) (fterm 'f (list (vterm 'z))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (vterm 'z)))))))
      
      (is 
        (let ((us 
                (clover.unification.unify::%collect-disagreement-set 
                  (fterm 'f (list (vterm 'x))) (fterm 'f (list (fterm 'g (list (vterm 'z))))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (fterm 'g (list (vterm 'z)))))))))
      
      (is 
        (let ((us 
                (clover.unification.unify::%collect-disagreement-set 
                  (fterm 'f (list (vterm 'x) 
                                  (vterm 'y))) 
                  (fterm 'f (list (fterm 'g (list (vterm 'z))) 
                                  (fterm 'h (list (vterm 'w))))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (fterm 'g (list (vterm 'z))))
                    (unifier (vterm 'y) (fterm 'h (list (vterm 'w)))))))))
       
      (is 
        (handler-case
            (clover.unification.unify::%collect-disagreement-set 
              (vterm 'x) (fterm 'f (list (vterm 'x))))
            (occurrence-check-error (e)
              t)))
      
      (is 
        (handler-case
            (clover.unification.unify::%collect-disagreement-set 
              (fterm 'f (list (vterm 'x))) (fterm 'f (list (vterm 'x))))
            (occurrence-check-error (e)
              t)))

      (is 
        (handler-case
            (clover.unification.unify::%collect-disagreement-set 
              (fterm 'g (list (vterm 'x))) (fterm 'f (list (vterm 'z))))
            (unmatching-fterm-error (e)
              t)))

      )


(test clover.tests.unification.unify.nested-arity-mismatch
      ;; 不具合1: アリティ不一致が単一化検査をすり抜ける（健全性の問題）。
      ;;
      ;; src/unify.lisp の %%collect-disagreement-set の (fterm fterm) メソッドで、
      ;; ローカル変数 length2 が (length args2) ではなく (length args1) で束縛されて
      ;; いるため、length1 = length2 が常に真となり、引数個数（アリティ）の不一致
      ;; 検査が機能しない。
      ;;
      ;; 低レベルテスト: %%collect-disagreement-set を直接呼ぶ。
      ;; f/1 と f/2 はアリティが異なるため、本来 unmatching-fterm-error が送出される
      ;; べき。現状はバグにより検査をすり抜け、mapcan が短い引数列 (x) で打ち切られて
      ;; (x->A のみ収集し B を捨てて) エラーにならない。よってこのアサーションは FAIL。
      (signals unmatching-fterm-error
        (clover.unification.unify::%%collect-disagreement-set
          (fterm 'f (list (vterm 'x)))
          (fterm 'f (list (constant 'A) (constant 'B)))))

      ;; 高レベルテスト: 公開 API find-most-general-unifier-set 経由。
      ;; トップレベル g/2 同士はアリティが一致するため上位の検査を通過するが、
      ;; 内側の f/1 と f/2 はアリティが異なるので、単一化不能(nil)になるべき。
      ;; (当時は誤って単一化に成功していた。)
      (is (null
        (find-most-general-unifier-set
          (fterm 'g (list (fterm 'f (list (vterm 'x))) (constant 'C)))
          (fterm 'g (list (fterm 'f (list (constant 'A) (constant 'B))) (constant 'C))))))

      ;; 対照群: 内側アリティが一致し、本当に単一化可能なケースは従来どおり成功する。
      ;; 上の signals・(is (null ...)) と、この is が同時に通る形になるべき。
      (is
        (let ((us
                (find-most-general-unifier-set
                  (fterm 'g (list (fterm 'f (list (vterm 'x))) (constant 'C)))
                  (fterm 'g (list (fterm 'f (list (constant 'A))) (constant 'C))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (constant 'A))))))))


(test clover.tests.unification.unify.find-most-general-unifier-set.test1

      (is 
        (let ((us 
                (find-most-general-unifier-set 
                  (literal nil 'P (list (vterm 'x) (vterm 'x)))
                  (literal t   'P (list (vterm 'y) (fterm 'f (list (vterm 'w))))))))

          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (fterm 'f (list (vterm 'w))))
                    (unifier (vterm 'y) (fterm 'f (list (vterm 'w)))))))))
      
      (is 
        (let ((us 
                (find-most-general-unifier-set 
                  (literal nil 'P (list (vterm 'x) (vterm 'x) (vterm 'y)))
                  (literal t   'P (list (vterm 'w) (vterm 'v) (fterm 'f (list (vterm 'v))))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (vterm 'v))
                    (unifier (vterm 'y) (fterm 'f (list (vterm 'v))))
                    (unifier (vterm 'w) (vterm 'v)))))))
      
      (is 
        (let ((us 
                (find-most-general-unifier-set 
                  (literal nil 'P (list (vterm 'x) (vterm 'x)))
                  (literal t   'P (list (vterm 'w) (vterm 'v))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (vterm 'v))
                    (unifier (vterm 'w) (vterm 'v)))))))
      
      (is 
        (null
            (find-most-general-unifier-set 
              (literal nil 'Q (list (vterm 'x) (fterm 'f (list (vterm 'x)))))
              (literal t   'P (list (vterm 'w) (vterm 'w))))))

      (is 
        (null
            (find-most-general-unifier-set 
              (literal t 'P (list (vterm 'x) (fterm 'f (list (vterm 'x)))))
              (literal t   'P (list (vterm 'w) (vterm 'w))))))
      
      (is 
        (null
            (find-most-general-unifier-set 
              (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'x)))))
              (literal t   'P (list (vterm 'w) (vterm 'w))))))
      
      (is 
        (null
            (find-most-general-unifier-set 
              (literal nil 'P (list (vterm 'x) (vterm 'x)))
              (literal t   'P (list (fterm 'f (list (vterm 'w))) 
                                    (fterm 'g (list (vterm 'v))))))))

      )


(test clover.tests.unification.unify.find-most-general-unifier-set.test2

      (is 
        (let ((us 
                (find-most-general-unifier-set 
                  (fterm 'plus (list (constant 'ZERO) (vterm 'x)))
                  (fterm 'plus (list (vterm 'u) (fterm 'inv (list (vterm 'u))))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (fterm 'inv (list (constant 'ZERO))))
                    (unifier (vterm 'u) (constant 'ZERO)))))))
      (is 
        (let ((us 
                (find-most-general-unifier-set 
                  (fterm 'plus (list (vterm 'u) (fterm 'inv (list (vterm 'u)))))
                  (fterm 'plus (list (constant 'ZERO) (vterm 'x))))))
          (unifier-set=
            us
            (unifier-set
              (list (unifier (vterm 'x) (fterm 'inv (list (constant 'ZERO))))
                    (unifier (vterm 'u) (constant 'ZERO)))))))
      )


(test clover.tests.unification.unify.find-most-general-unifier-set.disjoint-repeated-variable
      ;; 【変数素でも発生する単一化バグの再現 / RED / 確度: 高(再現済) / 現状 latent ではない】
      ;;
      ;; 事実: 2つのオペランドが変数を一切共有しない(＝standardize-apart 済み)場合でも、
      ;;   片方のリテラル内で同一変数が重複し、それが相手側の「同一関数記号を持つ2つの項」に
      ;;   対応すると、find-most-general-unifier-set は本来単一化可能なのに ununifiable を返す。
      ;;   例: P(x,x) と P(f(a),f(b))。x=f(a) かつ x=f(b) より f(a)=f(b) すなわち a=b で
      ;;   単一化可能(mgu 例 {x:=f(a), a:=b})。しかし現行実装は UNUNIFIABLE を返す。
      ;;   ※ x と a,b は別リテラル由来で共有していない(変数素)。それでも失敗する点が要点。
      ;;   対照: P(x,x) と P(f(w),g(v)) は f≠g で真に単一化不能(既存 test1 でカバー済)。
      ;;         P(x,x) と P(y,f(w)) は片側が変数なので可解(既存 test1 でカバー済)。
      ;; 根因(推測・確度中): disagreement-set が同一 src の非変数束縛 {x->f(a), x->f(b)} を
      ;;   持つとき、%flatten-disagreement-set(unify.lisp:107-138) が変数 x を相手 unifier の
      ;;   src に代入して src を fterm 化し、apply-unifier(substitute.lisp:77-81) が
      ;;   unexpected-unifier-source を送出、%find-most-general-unifier-set が単一化不能と
      ;;   判定する。本来は2つの dst f(a),f(b) を再帰的に単一化(→ a=b)する分解が必要。
      ;; 影響範囲(事実): 変数重複を含む項/リテラル(反射律 P(x,x)、規則 LHS f(x,x) 等)は一般的で、
      ;;   resolution(resolution.lisp:52,102)・rewrite(rewrite.lisp:50)・
      ;;   critical-pair(criticalpair.lisp:49,63)・subsumption(unify.lisp:263)のいずれも
      ;;   変数素化後の呼び出しで到達可能(＝latent ではなく現に取りこぼしを生む)。
      ;;
      ;; 単一化不能のときは nil が返るので and で受け、クリーンな (is nil) 失敗に落とす。
      ;; 修正後は apply 後の両辺が等しくなり PASS。

      ;; D1: P(x,x) vs P(f(a),f(b))  ─ x はL1のみ, a,b はL2のみ(変数素) / a,b は変数
      (let ((l1 (literal nil 'P (list (vterm 'x) (vterm 'x))))
            (l2 (literal nil 'P (list (fterm 'f (list (vterm 'a)))
                                      (fterm 'f (list (vterm 'b)))))))
        (is (let ((us (find-most-general-unifier-set l1 l2)))
              (and us
                   (clover.equality:literal=
                     (clover.unification.substitute:apply-unifier-set l1 us)
                     (clover.unification.substitute:apply-unifier-set l2 us))))))

      ;; D2: P(f(a),f(b)) vs P(y,y)  ─ D1 の対称形(変数素)
      (let ((l1 (literal nil 'P (list (fterm 'f (list (vterm 'a)))
                                      (fterm 'f (list (vterm 'b))))))
            (l2 (literal nil 'P (list (vterm 'y) (vterm 'y)))))
        (is (let ((us (find-most-general-unifier-set l1 l2)))
              (and us
                   (clover.equality:literal=
                     (clover.unification.substitute:apply-unifier-set l1 us)
                     (clover.unification.substitute:apply-unifier-set l2 us))))))

      ;; 項レベル版(rewrite/critical-pair の呼び出しに相当): f(x,x) vs f(g(a),g(b))
      ;;   x=g(a) かつ x=g(b) より a=b で可解(mgu 例 {x:=g(a), a:=b})。
      (let ((t1 (fterm 'f (list (vterm 'x) (vterm 'x))))
            (t2 (fterm 'f (list (fterm 'g (list (vterm 'a)))
                                (fterm 'g (list (vterm 'b)))))))
        (is (let ((us (find-most-general-unifier-set t1 t2)))
              (and us
                   (term=
                     (clover.unification.substitute:apply-unifier-set t1 us)
                     (clover.unification.substitute:apply-unifier-set t2 us)))))))
 


  (test clover.tests.unification.unify.find-most-general-unifier-set.shared-swap-variables
      ;; 【監査で判明した単一化バグの再現 / RED / 確度: 高(再現済) / 現状は導出では latent】
      ;;
      ;; 事実: find-most-general-unifier-set は「変数を共有し位置が入れ替わった項」を
      ;;   誤って ununifiable と判定する。例: P(x,y) と P(y,x)。これらは mgu {x:=y} で
      ;;   単一化可能（両辺 P(y,y)）だが、現行実装は UNUNIFIABLE を返す。
      ;; 根因(推測・確度中): disagreement-set が相互ペア {x->y, y->x} を含むとき、
      ;;   %flatten-disagreement-set(unify.lisp:107-138) が y->x に x->y を適用して
      ;;   自己参照 y->y を作り、直後の occurrence-check で occurrence-check-error →
      ;;   %find-most-general-unifier-set が単一化不能と判定する。
      ;;   (変数素な f(x1,y1)/f(y2,x2) は相互ペアを生じないため正しく単一化される＝
      ;;    トリガーは「変数共有＋位置入替」)。
      ;; 影響範囲(事実): 導出パイプラインの mgu 呼び出し(resolution.lisp:52,102 と
      ;;   subsumption の unify.lisp:263)は常に standardize-apart 済みの変数素な引数で
      ;;   呼ぶため、本バグは現状 latent(対称述語定理の end-to-end 証明は成功する)。
      ;;   ただし find-most-general-unifier-set 単体の契約違反であり、変数共有項を
      ;;   直接単一化する将来のコード/リファクタで顕在化し得る landmine。
      ;;
      ;; 単一化不能のときは nil が返るので and で受け、クリーンな (is nil) 失敗に落とす
      ;; (修正後は literal= が真になり PASS)。
      (let ((l1 (literal nil 'P (list (vterm 'x) (vterm 'y))))
            (l2 (literal nil 'P (list (vterm 'y) (vterm 'x)))))
        (is (let ((us (find-most-general-unifier-set l1 l2)))
              (and us
                   (clover.equality:literal=
                     (clover.unification.substitute:apply-unifier-set l1 us)
                     (clover.unification.substitute:apply-unifier-set l2 us)))))))


;; ─────────────────────────────────────────────────────────────────────────
;; 症状2(変数共有): 単一化が停止しない
;;
;; 事実: P(y,f(A)) と P(y,y) は mgu {y:=f(A)} で単一化可能(両辺 P(f(A),f(A)))だが、
;;   現行実装は停止しない。y を両リテラルで共有している(＝変数素でない入力)。
;; 根因(推測・確度中): disagreement-set が恒等単一化子 y->y を含み(両リテラルが変数 y を
;;   同位置に共有するため)、%select-one-of-substitutable-unifier が y->y を毎回「代入可能」
;;   と判定するが、y->y による flatten は集合を変化させないため、
;;   %find-most-general-unifier-set のループ(unify.lisp:147-149)が不動点に到達せず回り続ける。
;;   本来は恒等単一化子を除去すべき(disjoint 版 D7 が停止する事実と整合)。
(test clover.tests.unification.unify.find-most-general-unifier-set.shared-nonterminating1
      (let ((l1 (literal nil 'P (list (vterm 'y) (fterm 'f (list (constant 'A))))))
            (l2 (literal nil 'P (list (vterm 'y) (vterm 'y)))))
        (is (let ((us (find-most-general-unifier-set l1 l2)))
              (and us
                   (clover.equality:literal=
                     (clover.unification.substitute:apply-unifier-set l1 us)
                     (clover.unification.substitute:apply-unifier-set l2 us)))))))

(test clover.tests.unification.unify.find-most-general-unifier-set.shared-nonterminating2
      (let ((l1 (literal nil 'P (list (vterm 'y) (fterm 'f (list (constant 'A))))))
            (l2 (literal nil 'P (list (vterm 'z) (vterm 'z)))))
        (is (let ((us (find-most-general-unifier-set l1 l2)))
              (and us
                   (clover.equality:literal=
                     (clover.unification.substitute:apply-unifier-set l1 us)
                     (clover.unification.substitute:apply-unifier-set l2 us)))))))


;; ─────────────────────────────────────────────────────────────────────────
;; 症状3(変数共有): 位置が交差した関数項を誤って ununifiable と判定
;; 事実: P(f(x),y) と P(y,f(B)) は f(x)=y かつ y=f(B) より x=B で単一化可能
;;   (mgu {y:=f(B), x:=B})。しかし現行実装は UNUNIFIABLE を返す。
;;   y を両リテラルで共有している(＝変数素でない入力)。
;; 根因(推測・確度中): disagreement-set {y->f(x), y->f(B)} に対し flatten が変数 y を
;;   相手 unifier の src に代入して src を fterm 化 → unexpected-unifier-source →
;;   単一化不能と判定。本来は2つの dst f(x),f(B) を再帰単一化(→ x=B)すべき。
;;   disjoint-repeated-variable と同型の「分解欠落」だが、こちらは変数共有でも発火する。
(test clover.tests.unification.unify.find-most-general-unifier-set.shared-crossed-function-term1
      (let ((l1 (literal nil 'P (list (fterm 'f (list (vterm 'x))) (vterm 'y))))
            (l2 (literal nil 'P (list (vterm 'y) (fterm 'f (list (constant 'B)))))))
        (is (let ((us (find-most-general-unifier-set l1 l2)))
              (and us
                   (clover.equality:literal=
                     (clover.unification.substitute:apply-unifier-set l1 us)
                     (clover.unification.substitute:apply-unifier-set l2 us)))))))

(test clover.tests.unification.unify.find-most-general-unifier-set.shared-crossed-function-term2
      (let ((l1 (literal nil 'P (list (fterm 'f (list (vterm 'x))) (vterm 'y))))
            (l2 (literal nil 'P (list (vterm 'z) (fterm 'f (list (constant 'B)))))))
        (is (let ((us (find-most-general-unifier-set l1 l2)))
              (and us
                   (clover.equality:literal=
                     (clover.unification.substitute:apply-unifier-set l1 us)
                     (clover.unification.substitute:apply-unifier-set l2 us)))))))



(test clover.tests.unification.unify.find-most-general-unifier-set.disjoint-merge-identity-nonterminating
#|
【merge が生む恒等単一化子による非停止 / 変数素でも発火 / 確度:高(最小再現済) / 現状:非停止】


事実(最小再現): find-most-general-unifier-set は次を停止できない。
    f(a,a) と f(g(x,y),g(z,y))            ← 停止しない
  対して、分解される右辺が変数を共有しないと停止する(対照):
    f(a,a) と f(g(x,y),g(z,w)) => {a:=g(z,w), x:=z, y:=w}   ← 停止する
  ※ a と x,y,z は別オペランド由来で共有なし(変数素)。それでも非停止になる点が要点。

根因(pinpoint済・確度高): disjoint-repeated-variable と同じ merge 経路で、同一 src の2束縛
  {a->g(x,y), a->g(z,y)} の右辺 g(x,y) と g(z,y) を %collect-disagreement-set が再帰分解する。
  両者が変数 y を共有するため、分解が恒等単一化子 y->y を生む。恒等 y->y は a->g(x,y) の dst に
  y が出現するため %select-one-of-substitutable-unifier(unify.lisp:91-104) に毎回選ばれ続け、
  %find-most-general-unifier-set の flatten ループ(unify.lisp:147-149)が不動点に到達せず無限ループ。
  (= step2 の症状2「恒等代入による非停止」を merge が内部で再誘発している。)

推奨修正: %collect-disagreement-set が結果を返す前に (term= src dst) な恒等 unifier を除去する
  (恒等は制約なしで健全性に無影響)。これで本ケースが停止し、step2 の症状1・2 も同時に解消する。

影響(事実): この非停止は completion の内側(all-critical-pair→alphabet-equivalent-p→subsumption→
  find-most-general-unifier-set)で踏まれ、grp012_4 等の完備化を失敗させる(変数共有する部分項は
  群論/等式推論で頻出)。旧unifyは不完全でこの入力に到達しなかったため露見していなかった。

修正後は apply 後の両辺が等しくなり PASS(f(a,a),f(g(x,y),g(z,y)) は a:=g(z,y),x:=z 等で可解)。
|# 
      (let ((t1 (fterm 'f (list (vterm 'a) (vterm 'a))))
            (t2 (fterm 'f (list (fterm 'g (list (vterm 'x) (vterm 'y)))
                                (fterm 'g (list (vterm 'z) (vterm 'y)))))))
        (is (let ((us (find-most-general-unifier-set t1 t2)))
              (and us
                   (term=
                     (clover.unification.substitute:apply-unifier-set t1 us)
                     (clover.unification.substitute:apply-unifier-set t2 us)))))))


;;;; ================================================================
;;;; 単一化 網羅回帰テスト(変数共有 / factoring 前提の担保)
;;;;
;;;; 変数共有リテラルの単一化は factoring(同一節内リテラル同士)の前提。ここが崩れると
;;;; 導出の取りこぼし・非停止に直結するため、停止性・単一化子性・不能検出(occurs/衝突)・
;;;; 対称性・最汎性(over-specialization 検出)を固定する。
;;;; 注: 単一化が非停止に退行すると該当 is がハングしスイート全体が止まる(=大異常として検知)。
;;;; ================================================================

(test clover.tests.unification.unify.find-most-general-unifier-set.variable-sharing-unifiable
      ;; 変数を共有する項/リテラルが停止し、正しい単一化子を返す(apply 後 両辺一致)。
      (labels ((uni? (a b)
                 (let ((us (find-most-general-unifier-set a b)))
                   (if (typep a 'literal)
                       (clover.equality:literal=
                         (clover.unification.substitute:apply-unifier-set a us)
                         (clover.unification.substitute:apply-unifier-set b us))
                       (term=
                         (clover.unification.substitute:apply-unifier-set a us)
                         (clover.unification.substitute:apply-unifier-set b us))))))
        (is (uni? (literal nil 'P (list (vterm 'x) (vterm 'y)))            ; swap
                  (literal nil 'P (list (vterm 'y) (vterm 'x)))))
        (is (uni? (literal nil 'P (list (vterm 'x) (vterm 'y)))            ; chain
                  (literal nil 'P (list (vterm 'y) (vterm 'z)))))
        (is (uni? (literal nil 'P (list (vterm 'x) (vterm 'x) (vterm 'y)))
                  (literal nil 'P (list (vterm 'y) (vterm 'z) (vterm 'z)))))
        (is (uni? (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))
                  (literal nil 'P (list (vterm 'y) (vterm 'z) (constant 'A)))))
        (is (uni? (fterm 'f (list (vterm 'x) (vterm 'y) (vterm 'z)))       ; 3-cycle
                  (fterm 'f (list (vterm 'y) (vterm 'z) (vterm 'x)))))
        (is (uni? (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'x)))))
                  (literal nil 'P (list (vterm 'y) (fterm 'f (list (vterm 'y)))))))
        (is (uni? (literal nil 'P (list (vterm 'x) (vterm 'x)))            ; 恒等+束縛(共有)
                  (literal nil 'P (list (vterm 'x) (vterm 'y)))))
        (is (uni? (literal nil 'P (list (vterm 'x) (fterm 'g (list (vterm 'y)))))
                  (literal nil 'P (list (fterm 'g (list (vterm 'y))) (vterm 'x)))))
        (is (uni? (fterm 'f (list (vterm 'a) (vterm 'a)))                  ; 多重 merge(両側共有 y)
                  (fterm 'f (list (fterm 'g (list (vterm 'x) (vterm 'y)))
                                  (fterm 'g (list (vterm 'y) (vterm 'z)))))))
        (is (uni? (literal nil 'P (list (vterm 'x) (vterm 'x) (vterm 'y) (vterm 'y)))
                  (literal nil 'P (list (vterm 'u) (vterm 'v) (vterm 'v) (vterm 'u)))))))

(test clover.tests.unification.unify.find-most-general-unifier-set.occurs-check-and-clash
      ;; 真に単一化不能なもの(occurs-check / 記号・定数衝突)に対して nil を返す
      ;; (spurious な単一化=偽の推論を防ぐ健全性の担保)。
      ;; 単一化不能はコンディションではなく、戻り値 nil で表す。成功時は unifier-set の
      ;; 構造体が返る(束縛が空でも構造体なので、nil と紛れない)。
      (is (null                                          ; x = f(x)
        (find-most-general-unifier-set
          (literal nil 'P (list (vterm 'x)))
          (literal nil 'P (list (fterm 'f (list (vterm 'x))))))))
      (is (null                                          ; merge 経由 occurs
        (find-most-general-unifier-set
          (literal nil 'P (list (vterm 'x) (vterm 'x)))
          (literal nil 'P (list (vterm 'y) (fterm 'f (list (vterm 'y))))))))
      (is (null                                          ; 共有 occurs
        (find-most-general-unifier-set
          (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'x)))))
          (literal nil 'P (list (fterm 'g (list (vterm 'y))) (vterm 'y))))))
      (is (null                                          ; 共有 恒等+occurs
        (find-most-general-unifier-set
          (literal nil 'P (list (vterm 'x) (vterm 'x)))
          (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'x))))))))
      (is (null                                          ; 相互 occurs
        (find-most-general-unifier-set
          (literal nil 'P (list (vterm 'x) (vterm 'y)))
          (literal nil 'P (list (fterm 'f (list (vterm 'y))) (fterm 'f (list (vterm 'x))))))))
      (is (null                                          ; 連鎖 → occurs
        (find-most-general-unifier-set
          (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'x)))
          (literal nil 'P (list (vterm 'y) (vterm 'z) (fterm 'f (list (vterm 'z))))))))
      (is (null                                          ; 定数衝突
        (find-most-general-unifier-set
          (fterm 'f (list (vterm 'x) (vterm 'x)))
          (fterm 'f (list (constant 'A) (constant 'B))))))
      (is (null                                          ; 記号衝突
        (find-most-general-unifier-set
          (literal nil 'P (list (vterm 'x) (vterm 'x)))
          (literal nil 'P (list (fterm 'f (list (vterm 'a))) (fterm 'g (list (vterm 'b)))))))))

;; 単一化不能は戻り値 nil で表す(コンディションは通知しない)。
;; 最上位の検査(述語・関数記号・引数の数)で不能と分かる場合も同じ。
(test clover.tests.unification.unify.find-most-general-unifier-set.toplevel-mismatch-returns-nil
      ;; リテラル: 述語が違う
      (is (null (find-most-general-unifier-set
                  (literal nil 'P (list (vterm 'x)))
                  (literal nil 'Q (list (vterm 'y))))))
      ;; リテラル: 引数の数が違う
      (is (null (find-most-general-unifier-set
                  (literal nil 'P (list (vterm 'x)))
                  (literal nil 'P (list (vterm 'y) (vterm 'z))))))
      ;; 関数項: 関数記号が違う
      (is (null (find-most-general-unifier-set
                  (fterm 'f (list (vterm 'x)))
                  (fterm 'g (list (vterm 'y))))))
      ;; 関数項: 引数の数が違う
      (is (null (find-most-general-unifier-set
                  (fterm 'f (list (vterm 'x)))
                  (fterm 'f (list (vterm 'y) (vterm 'z))))))
      ;; 定数どうし
      (is (null (find-most-general-unifier-set (constant 'A) (constant 'B))))
      ;; 定数と関数項
      (is (null (find-most-general-unifier-set
                  (constant 'A)
                  (fterm 'f (list (vterm 'x)))))))

(test clover.tests.unification.unify.find-most-general-unifier-set.success-is-never-nil
      ;; 対照: 単一化に成功したときは、束縛が1つもなくても unifier-set の構造体が返る。
      ;; nil(単一化不能)と紛れないことの固定。呼び出し側は戻り値の真偽だけで
      ;; 成否を判定してよい。
      (flet ((empty-unifier-set-p (a b)
               (let ((us (find-most-general-unifier-set a b)))
                 (and (typep us 'unifier-set)
                      (null (unifier-set.unifiers us))))))
        ;; 同じリテラル
        (is (empty-unifier-set-p (literal nil 'P (list (vterm 'x) (constant 'A)))
                                 (literal nil 'P (list (vterm 'x) (constant 'A)))))
        ;; 引数のないリテラル
        (is (empty-unifier-set-p (literal nil 'P nil) (literal nil 'P nil)))
        ;; 同じ定数
        (is (empty-unifier-set-p (constant 'A) (constant 'A)))
        ;; 同じ変数
        (is (empty-unifier-set-p (vterm 'x) (vterm 'x)))))

(test clover.tests.unification.unify.find-most-general-unifier-set.symmetry
      ;; unify(s,t) と unify(t,s) がともに単一化子を返す(向き非依存)。
      (labels ((uni? (a b)
                 (let ((us (find-most-general-unifier-set a b)))
                   (clover.equality:literal=
                     (clover.unification.substitute:apply-unifier-set a us)
                     (clover.unification.substitute:apply-unifier-set b us)))))
        (is (uni? (literal nil 'P (list (fterm 'f (list (vterm 'x))) (vterm 'y)))
                  (literal nil 'P (list (vterm 'y) (fterm 'f (list (constant 'B)))))))
        (is (uni? (literal nil 'P (list (vterm 'y) (fterm 'f (list (constant 'B)))))
                  (literal nil 'P (list (fterm 'f (list (vterm 'x))) (vterm 'y)))))))

(test clover.tests.unification.unify.find-most-general-unifier-set.most-general
      ;; 最汎性(over-specialization 検出)を固定する特性テスト。exact mgu を unifier-set= で照合する
      ;; (apply 後一致だけでは over-specialization を検知できないため設置)。
      ;; 注: 実装リファクタで代表元(残す変数)が変われば失敗する。その際は「依然として最汎か」を
      ;;     確認の上で期待値を更新すること。
      (is (unifier-set=
            (find-most-general-unifier-set
              (literal nil 'P (list (vterm 'x) (vterm 'y)))
              (literal nil 'P (list (vterm 'y) (vterm 'x))))
            (unifier-set (list (unifier (vterm 'x) (vterm 'y))))))
      (is (unifier-set=
            (find-most-general-unifier-set
              (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))
              (literal nil 'P (list (vterm 'y) (vterm 'z) (constant 'A))))
            (unifier-set (list (unifier (vterm 'x) (constant 'A))
                               (unifier (vterm 'y) (constant 'A))
                               (unifier (vterm 'z) (constant 'A))))))
      (is (unifier-set=
            (find-most-general-unifier-set
              (literal nil 'P (list (vterm 'x) (vterm 'x) (vterm 'x)))
              (literal nil 'P (list (fterm 'f (list (vterm 'a)))
                                    (fterm 'f (list (vterm 'b)))
                                    (fterm 'f (list (vterm 'c))))))
            (unifier-set (list (unifier (vterm 'x) (fterm 'f (list (vterm 'c))))
                               (unifier (vterm 'a) (vterm 'c))
                               (unifier (vterm 'b) (vterm 'c)))))))
