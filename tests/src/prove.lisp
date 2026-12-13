;;;; prove 関数(統一証明インターフェース)の受け入れテスト
;;;;
;;;; 検証する仕様:
;;;;  - target は「証明したい式そのもの(肯定形)」。clause の場合は
;;;;    「リテラルの連言(自由変数は存在量化)」として解釈される(types.lisp 参照)。
;;;;  - 戦略選択: 等式ターゲット×(rrs または等式理論) → :rewriting、
;;;;    節ターゲット(変数も関数項も含まない正のリテラルの連言)×
;;;;    (前向き連鎖を行える節集合) → :forward-chaining、
;;;;    それ以外の節ターゲット×(節集合 or 前提なし) → :resolution、その他 → :unknown。
;;;;    「前向き連鎖を行える節集合」は clover.logical-predicates:can-forward-chaining-p
;;;;    が真の節集合(Horn 節だけ・関数項なし・頭部の変数がすべて本体に現れる)。
;;;;  - status: :proved / :disproved(書き換え経路のみ。完備化済み系は決定手続き) /
;;;;    :unknown(探索し尽くし・完備化失敗・未対応入力・前向き連鎖で導けない) / :timeout。
;;;;  - タイムアウト: 残余時間方式。完備化・導出とも制限時間で打ち切られ
;;;;    :timeout の prove-result が返る(条件は外に漏れない)。
;;;;  - completed-rewrite-rule-set: prove 内部で完備化した場合は結果に返却され、
;;;;    呼び出し側がキャッシュして次回 input に渡せる。

(defpackage clover.tests.prove
  (:use :cl
        :clover.types
        :1am)
  (:import-from :clover.clover
                :prove)
  (:import-from :clover.logical-predicates
                :flip-negation)
  (:import-from :clover.parser
                :parse-mkbtt-expression
                :parse-premise-logical-expression
                :parse-conseq-logical-expression))
(in-package :clover.tests.prove)


;;; ---- 素材: ペアノ算術(等式系) ----

(defun %s (a) (fterm 's (list a)))
(defun %p (a b) (fterm 'plus (list a b)))
(defparameter *zero* (constant 'zero))

(defparameter *peano-eqs*
  ;; plus(x,0) = x / plus(x,s(y)) = s(plus(x,y))
  (equation-set
    (list (equation nil (%p (vterm 'x) *zero*) (vterm 'x))
          (equation nil (%p (vterm 'x) (%s (vterm 'y)))
                        (%s (%p (vterm 'x) (vterm 'y)))))))

(defun %peano-clause-premises ()
  ;; 同じ公理を「単位等式節の節集合」として表現したもの(変換経路の検証用)
  (clause-set
    (mapcar (lambda (e) (clause (list e)))
            (equation-set.equations *peano-eqs*))))

(defun %one+one=two ()
  (equation nil (%p (%s *zero*) (%s *zero*)) (%s (%s *zero*))))

;;; ---- 素材: 家系図(節集合) ----

(defparameter *family-premises*
  (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)))
    (clause-set
      (list
        (clause (list (literal nil 'parent (list (constant 'tom) (constant 'bob)))))
        (clause (list (literal nil 'parent (list (constant 'bob) (constant 'ann)))))
        (clause (list (literal nil 'parent (list (constant 'ann) (constant 'pat)))))
        ;; ancestor(x,y) :- parent(x,y)
        (clause (list (literal t 'parent (list x y))
                      (literal nil 'ancestor (list x y))))
        ;; ancestor(x,z) :- parent(x,y), ancestor(y,z)
        (clause (list (literal t 'parent (list x y))
                      (literal t 'ancestor (list y z))
                      (literal nil 'ancestor (list x z))))))))


;;; ======================================================================
;;; 書き換え経路 (:rewriting)
;;; ======================================================================

(test clover.tests.prove.rewriting.internal-completion-proved
      ;; 式集合前提・rrs なし → prove が内部で完備化し、真の等式を :proved。
      ;; 生成した規則集合が結果に返却される(キャッシュ用)。
      (let ((result (prove (prove-input (%one+one=two) *peano-eqs* nil nil nil))))
        (is (eq :proved (prove-result.prove-status result)))
        (is (eq :rewriting (prove-result.prove-engine result)))
        (is (typep (prove-result.completed-rewrite-rule-set result)
                   'rewrite-rule-set))
        ;; supporting-info は各リテラルの正規形(equation)のリスト
        (is (every (lambda (e) (typep e 'equation))
                   (prove-result.supporting-info result)))
        (is (typep (prove-result.elapsed-seconds result) '(real 0)))
        ;; 内部で完備化した場合は、採用した記号順序が結果に返る
        (is (typep (prove-result.function-symbol-ordering result)
                   'function-symbol-ordering))))

(test clover.tests.prove.rewriting.rrs-cache-round-trip
      ;; 1回目の prove が返した rrs を2回目の input に渡す(行1経路)。
      ;; 結果の rrs は入力と同一オブジェクトであること。
      (let* ((first-result (prove (prove-input (%one+one=two) *peano-eqs* nil nil nil)))
             (rrs (prove-result.completed-rewrite-rule-set first-result))
             (second-result (prove (prove-input (%one+one=two) nil rrs nil nil))))
        (is (eq :proved (prove-result.prove-status second-result)))
        (is (eq :rewriting (prove-result.prove-engine second-result)))
        (is (eq rrs (prove-result.completed-rewrite-rule-set second-result)))
        ;; rrs を引数でもらった経路では完備化を行わないため記号順序は不明(nil)
        (is (null (prove-result.function-symbol-ordering second-result)))))

(test clover.tests.prove.rewriting.disproved
      ;; 偽の等式 0+0=1 は決定手続きとして :disproved になる
      (let ((result (prove (prove-input
                             (equation nil (%p *zero* *zero*) (%s *zero*))
                             *peano-eqs* nil nil nil))))
        (is (eq :disproved (prove-result.prove-status result)))
        (is (eq :rewriting (prove-result.prove-engine result)))))

(test clover.tests.prove.rewriting.negated-equation-proved
      ;; 真の不等式 0+0≠1 (negation=t を肯定形の主張として与える) は :proved
      (let ((result (prove (prove-input
                             (equation t (%p *zero* *zero*) (%s *zero*))
                             *peano-eqs* nil nil nil))))
        (is (eq :proved (prove-result.prove-status result)))))

(test clover.tests.prove.rewriting.clause-set-premises-conversion
      ;; 前提が「単位等式節の節集合」でも等式集合へ変換されて書き換え経路に乗る
      (let ((result (prove (prove-input
                             (%one+one=two) (%peano-clause-premises) nil nil nil))))
        (is (eq :proved (prove-result.prove-status result)))
        (is (eq :rewriting (prove-result.prove-engine result)))))

(test clover.tests.prove.rewriting.conjunctive-target
      ;; 等式の連言ターゲット: 全リテラル成立で :proved、1つでも不成立なら :disproved
      (let ((true-conj
              (clause (list (equation nil (%p (%s *zero*) *zero*) (%s *zero*))
                            (equation nil (%p *zero* (%s *zero*)) (%s *zero*)))))
            (half-false-conj
              (clause (list (equation nil (%p (%s *zero*) *zero*) (%s *zero*))
                            (equation nil (%p *zero* *zero*) (%s *zero*))))))
        (is (eq :proved
                (prove-result.prove-status
                  (prove (prove-input true-conj *peano-eqs* nil nil nil)))))
        (is (eq :disproved
                (prove-result.prove-status
                  (prove (prove-input half-false-conj *peano-eqs* nil nil nil)))))))

(test clover.tests.prove.rewriting.completion-failure-unknown
      ;; 向き付け不能な等式系(可換律のみ)は完備化が失敗し :unknown になる。
      ;; supporting-info に理由 :completion-failed が入る。
      (let* ((commutativity
               (equation-set
                 (list (equation nil
                                 (fterm 'f (list (vterm 'x) (vterm 'y)))
                                 (fterm 'f (list (vterm 'y) (vterm 'x)))))))
             (result (prove (prove-input
                              (equation nil
                                        (fterm 'f (list *zero* (%s *zero*)))
                                        (fterm 'f (list (%s *zero*) *zero*)))
                              commutativity nil nil nil))))
        (is (eq :unknown (prove-result.prove-status result)))
        (is (member :completion-failed (prove-result.supporting-info result)))))


;;; ======================================================================
;;; 前向き連鎖経路 (:forward-chaining)
;;;
;;; 前提が「前向き連鎖を行える節集合」で、target のリテラルがどれも
;;; 「変数も関数項も含まない正のリテラル」のとき、prove は前向き連鎖を選ぶ。
;;; 前向き連鎖そのもののテストと、大きなモデル(委託先アカウント、乱数問題など)を
;;; prove に通す結合テストは、tests/src/forward-chaining.lisp にある。
;;; ======================================================================

(defun %ancestor (from to)
  (clause (list (literal nil 'ancestor (list (constant from) (constant to))))))

(test clover.tests.prove.forward-chaining.proved
      ;; ancestor(tom,pat): 3世代の推移閉包。target は肯定形で与える。
      (let ((result (prove (prove-input (%ancestor 'tom 'pat)
                                        *family-premises* nil nil nil))))
        (is (eq :proved (prove-result.prove-status result)))
        (is (eq :forward-chaining (prove-result.prove-engine result)))))

(test clover.tests.prove.forward-chaining.input-fact-proved
      ;; 前提にそのまま書いてある事実も、証明できる。
      (let ((result (prove (prove-input
                             (clause (list (literal nil 'parent
                                                    (list (constant 'tom)
                                                          (constant 'bob)))))
                             *family-premises* nil nil nil))))
        (is (eq :proved (prove-result.prove-status result)))
        (is (eq :forward-chaining (prove-result.prove-engine result)))))

(test clover.tests.prove.forward-chaining.not-derivable-unknown
      ;; 導けない事実 ancestor(pat,tom) は :unknown。
      ;; 設計判断の固定: 前向き連鎖で「導けない」と分かった場合の status は、
      ;; 今は :disproved ではなく :unknown(前提が矛盾している入力では、本当は何でも
      ;; 証明できるので、「導けない」と言い切らない)。この判断を変えるときは、
      ;; ここを直す。
      (let ((result (prove (prove-input (%ancestor 'pat 'tom)
                                        *family-premises* nil 10 nil))))
        (is (eq :unknown (prove-result.prove-status result)))
        (is (eq :forward-chaining (prove-result.prove-engine result)))))

(test clover.tests.prove.forward-chaining.conjunctive-target
      ;; target 節は「連言」として解釈される: P(A)∧Q(A) を {P(A)},{Q(A)} から証明。
      ;; (選言解釈なら前提1つで足りてしまうため、両前提が必要なこの形で連言解釈を固定する)
      (let ((premises (clause-set
                        (list (clause (list (literal nil 'p (list (constant 'a)))))
                              (clause (list (literal nil 'q (list (constant 'a))))))))
            (target (clause (list (literal nil 'p (list (constant 'a)))
                                  (literal nil 'q (list (constant 'a)))))))
        (let ((result (prove (prove-input target premises nil nil nil))))
          (is (eq :proved (prove-result.prove-status result)))
          (is (eq :forward-chaining (prove-result.prove-engine result))))
        ;; 連言の一方 Q(B) が導けなければ、証明できない
        ;; (選言解釈なら、P(A) だけで証明できてしまう)。
        (let ((result (prove (prove-input
                               (clause (list (literal nil 'p (list (constant 'a)))
                                             (literal nil 'q (list (constant 'b)))))
                               premises nil 10 nil))))
          (is (eq :unknown (prove-result.prove-status result)))
          (is (eq :forward-chaining (prove-result.prove-engine result)))))
      ;; 規則で導かれる事実どうしの連言
      (flet ((status (&rest pairs)
               (prove-result.prove-status
                 (prove (prove-input
                          (clause (loop :for (from to) :in pairs
                                        :collect (literal nil 'ancestor
                                                          (list (constant from)
                                                                (constant to)))))
                          *family-premises* nil 10 nil)))))
        (is (eq :proved  (status '(tom ann) '(bob pat) '(tom pat))))
        (is (eq :unknown (status '(tom ann) '(pat tom) '(tom pat))))))

(test clover.tests.prove.forward-chaining.never-disproved-when-provable
      ;; 論理的には証明できる(または、将来証明できるようにする)問いに、前向き連鎖が
      ;; :disproved と答えないこと。今の答えは :unknown。
      ;; 「導けない」ときの status を :disproved に変える場合に、誤った答えを
      ;; 出さないための固定。どのエンジンが選ばれるかは、ここでは決めない。
      (let ((a (constant 'a)) (b (constant 'b)))
        ;; 前提が矛盾している: {P(A)}, {!P(A)} からは、何でも証明できる。
        (is (not (eq :disproved
                     (prove-result.prove-status
                       (prove (prove-input
                                (clause (list (literal nil 'q (list b))))
                                (clause-set
                                  (list (clause (list (literal nil 'p (list a))))
                                        (clause (list (literal t 'p (list a))))))
                                nil 10 nil))))))
        ;; 等式が混ざっている: {A = B}, {P(A)} から P(B)。等式の意味では証明できる
        ;; (clover-plan.md の P4 の完了条件)。前向き連鎖は、= をただの述語として扱う。
        (is (not (eq :disproved
                     (prove-result.prove-status
                       (prove (prove-input
                                (clause (list (literal nil 'p (list b))))
                                (clause-set
                                  (list (clause (list (equation nil a b)))
                                        (clause (list (literal nil 'p (list a))))))
                                nil 10 nil))))))))


;;; ======================================================================
;;; 導出経路 (:resolution)
;;;
;;; 前向き連鎖の条件を1つでも満たさない節ターゲットは、導出に振り分けられる。
;;; 導出そのもののテストは tests/src/resolution*.lisp にあり、prove の振り分けを
;;; 通さずに導出を直接呼ぶ(tests/test-util.lisp の resolution-status)。
;;; ======================================================================

(test clover.tests.prove.resolution.variable-query-proved
      ;; 変数付きターゲット ancestor(tom, w) は存在証明として成功する。
      ;; 変数を含む target は、前向き連鎖ではなく導出に振り分けられる。
      ;; supporting-info は反駁の最終ノード(clause-set)。
      (let ((result (prove (prove-input
                             (clause (list (literal nil 'ancestor
                                                    (list (constant 'tom)
                                                          (vterm 'w)))))
                             *family-premises* nil nil nil))))
        (is (eq :proved (prove-result.prove-status result)))
        (is (eq :resolution (prove-result.prove-engine result)))
        (is (typep (prove-result.supporting-info result) 'clause-set))))

(test clover.tests.prove.resolution.conjunctive-target-proved
      ;; target 節は「連言」として解釈される(導出経路での固定)。
      ;; ∃x. P(x)∧Q(x) を問う。変数を含むので、導出に振り分けられる。
      (let ((target (clause (list (literal nil 'p (list (vterm 'x)))
                                  (literal nil 'q (list (vterm 'x))))))
            (p-a (clause (list (literal nil 'p (list (constant 'a))))))
            (q-a (clause (list (literal nil 'q (list (constant 'a))))))
            (q-b (clause (list (literal nil 'q (list (constant 'b)))))))
        ;; {P(A)},{Q(A)} からは証明できる。
        (let ((result (prove (prove-input target (clause-set (list p-a q-a))
                                          nil 10 nil))))
          (is (eq :proved (prove-result.prove-status result)))
          (is (eq :resolution (prove-result.prove-engine result))))
        ;; {P(A)},{Q(B)} からは証明できない(選言解釈や、リテラルごとに別の x を
        ;; 許す解釈なら、証明できてしまう)。
        (let ((result (prove (prove-input target (clause-set (list p-a q-b))
                                          nil 10 nil))))
          (is (eq :unknown (prove-result.prove-status result)))
          (is (eq :resolution (prove-result.prove-engine result))))))

(test clover.tests.prove.resolution.dispatch.target-out-of-forward-chaining
      ;; 前提は前向き連鎖を行える節集合でも、target が条件を満たさなければ導出になる。
      ;; 前提: {Q(A)}, {!Q(x) | P(x)}
      (let* ((x (vterm 'x)) (a (constant 'a)) (b (constant 'b))
             (premises
               (clause-set
                 (list (clause (list (literal nil 'q (list a))))
                       (clause (list (literal t 'q (list x)) (literal nil 'p (list x))))))))
        (flet ((ask (&rest literals)
                 (prove (prove-input (clause literals) premises nil 10 nil))))
          ;; 対照: 変数も関数項も含まない正のリテラルは、前向き連鎖
          (let ((result (ask (literal nil 'p (list a)))))
            (is (eq :forward-chaining (prove-result.prove-engine result)))
            (is (eq :proved (prove-result.prove-status result))))
          ;; 変数を含む: P(x)
          (let ((result (ask (literal nil 'p (list x)))))
            (is (eq :resolution (prove-result.prove-engine result)))
            (is (eq :proved (prove-result.prove-status result))))
          ;; 否定のリテラル: !P(B)。事実と規則だけの前提からは、否定は証明できない。
          (let ((result (ask (literal t 'p (list b)))))
            (is (eq :resolution (prove-result.prove-engine result)))
            (is (eq :unknown (prove-result.prove-status result))))
          ;; 関数項を含む: P(f(A))
          (let ((result (ask (literal nil 'p (list (fterm 'f (list a)))))))
            (is (eq :resolution (prove-result.prove-engine result)))
            (is (eq :unknown (prove-result.prove-status result))))
          ;; 連言のうち1つでも条件を満たさなければ、全体が導出: P(A)∧Q(x)
          (let ((result (ask (literal nil 'p (list a)) (literal nil 'q (list x)))))
            (is (eq :resolution (prove-result.prove-engine result)))
            (is (eq :proved (prove-result.prove-status result)))))))

(test clover.tests.prove.resolution.dispatch.premises-out-of-forward-chaining
      ;; target が条件を満たしても、前提が前向き連鎖を行える節集合でなければ導出になる。
      ;; どの問いも、導出では証明できる。
      (let ((x (vterm 'x)) (y (vterm 'y)) (a (constant 'a)) (b (constant 'b)))
        (flet ((ask (target-literal &rest premises)
                 (prove (prove-input (clause (list target-literal))
                                     (clause-set premises) nil 10 nil))))
          ;; 関数項を含む前提: {Q(A)}, {!Q(x) | P(x)}, {R(f(A))} から P(A)
          (let ((result (ask (literal nil 'p (list a))
                             (clause (list (literal nil 'q (list a))))
                             (clause (list (literal t 'q (list x)) (literal nil 'p (list x))))
                             (clause (list (literal nil 'r (list (fterm 'f (list a)))))))))
            (is (eq :resolution (prove-result.prove-engine result)))
            (is (eq :proved (prove-result.prove-status result))))
          ;; Horn 節でない前提: {P(A) | Q(A)}, {!P(A) | R(A)}, {!Q(A) | R(A)} から R(A)。
          ;; 事実が1つもないので、前向き連鎖では R(A) を導けない。
          (let ((result (ask (literal nil 'r (list a))
                             (clause (list (literal nil 'p (list a)) (literal nil 'q (list a))))
                             (clause (list (literal t 'p (list a)) (literal nil 'r (list a))))
                             (clause (list (literal t 'q (list a)) (literal nil 'r (list a)))))))
            (is (eq :resolution (prove-result.prove-engine result)))
            (is (eq :proved (prove-result.prove-status result))))
          ;; 頭部の変数が本体に現れない規則: {Q(A)}, {!Q(x) | P(x,y)} から P(A,B)。
          ;; 規則が導くのは「どの y についても P(A,y)」で、変数のない事実にならない。
          (let ((result (ask (literal nil 'p (list a b))
                             (clause (list (literal nil 'q (list a))))
                             (clause (list (literal t 'q (list x)) (literal nil 'p (list x y)))))))
            (is (eq :resolution (prove-result.prove-engine result)))
            (is (eq :proved (prove-result.prove-status result))))
          ;; 変数を含む事実: {P(x)} から P(A)
          (let ((result (ask (literal nil 'p (list a))
                             (clause (list (literal nil 'p (list x)))))))
            (is (eq :resolution (prove-result.prove-engine result)))
            (is (eq :proved (prove-result.prove-status result)))))))

(test clover.tests.prove.resolution.no-premises-unknown
      ;; 前提なしの原子論理式は証明できず、有限の探索で :unknown が返り停止する
      (let ((result (prove (prove-input
                             (clause (list (literal nil 'q (list (constant 'a)))))
                             nil nil nil nil))))
        (is (eq :unknown (prove-result.prove-status result)))
        (is (eq :resolution (prove-result.prove-engine result)))))

(test clover.tests.prove.unknown.bare-equation-without-usable-premises
      ;; 裸の equation ターゲットで書き換え経路が使えない場合は :unknown 直行
      ;; (導出フォールバックはしない、という設計判断の固定)
      (let ((result (prove (prove-input
                             (equation nil *zero* (%s *zero*))
                             nil nil nil nil))))
        (is (eq :unknown (prove-result.prove-status result)))
        (is (eq :none (prove-result.prove-engine result)))))


;;; ======================================================================
;;; タイムアウト (:timeout)
;;; ======================================================================

(test clover.tests.prove.timeout.resolution
      ;; 停止しない問い合わせが timeout で :timeout として打ち切られる
      ;; (タイムアウトなしでは無限走行する入力)。
      ;;
      ;; 入力は規則 big(x) :- big(s(x)) だけの理論で big(zero) を問うもの。
      ;; ゴールは !big(zero) → !big(s(zero)) → !big(s(s(zero))) → ... と、常に
      ;; 基底リテラル1つのまま無限に続く。
      ;;  - ゴールが常に1リテラルなので、リテラルの選択規則に依存しない
      ;;    (以前の入力 ancestor(pat,tom) は、選択規則の導入で即座に :unknown に
      ;;     なり、非停止の素材でなくなった)。
      ;;  - 各ゴールは互いに異なる基底リテラルなので、過去のゴールによる包摂や
      ;;    既出状態の検査でも打ち切られない。
      (let* ((x (vterm 'x))
             (premises
               (clause-set
                 (list (clause (list (literal t   'big (list (%s x)))
                                     (literal nil 'big (list x)))))))
             (result (prove (prove-input
                              (clause (list (literal nil 'big (list *zero*))))
                              premises nil 1 nil))))
        (is (eq :timeout (prove-result.prove-status result)))
        (is (eq :resolution (prove-result.prove-engine result)))
        ;; elapsed は実測値(概ね timeout 近辺)
        (is (<= 0.9 (prove-result.elapsed-seconds result) 30))))

(test clover.tests.prove.timeout.completion
      ;; 完備化が終わらない難問(AD93_Z22: 外部ツールも全て時間切れの系)で
      ;; 完備化フェーズが打ち切られ :timeout になる
      (let* ((hard (parse-mkbtt-expression
                     (alexandria:read-file-into-string
                       (asdf:system-relative-pathname
                         :clover-test
                         "tests/resources/eq_systems_hard/AD93_Z22.trs"))))
             (eq1 (first (equation-set.equations hard)))
             (result (prove (prove-input
                              (equation nil (equation.left eq1) (equation.right eq1))
                              hard nil 2 nil))))
        (is (eq :timeout (prove-result.prove-status result)))
        (is (eq :rewriting (prove-result.prove-engine result)))))

;;; ======================================================================
;;; パーサー往復 (repl 経路の再現)
;;; ======================================================================

(test clover.tests.prove.parser-round-trip
      ;; repl の :DEFAULT と同じ経路: parse-conseq(反駁形を返す) → flip-negation で
      ;; 肯定形へ復元 → prove。前提もパーサー経由で構築する(パーサーが intern する
      ;; 実シンボルと一致させるため。テスト内で直組みした記号とは別シンボルになる)。
      ;;
      ;; 回帰の固定: flip-negation が equation の型を保存しないと(literal 用メソッド
      ;; に落ちて平リテラル化すると)、equation-clause-p が偽になり書き換え経路に
      ;; 乗らず、engine が :resolution に化けて :proved/:disproved も壊れる。
      (let ((premises
              (clause-set
                (mapcar #'parse-premise-logical-expression
                        (list "plus(x, ZERO) = x"
                              "plus(x, s(y)) = s(plus(x, y))")))))
        ;; 真の等式: 書き換えエンジンで :proved になること
        (let* ((target (flip-negation
                         (parse-conseq-logical-expression
                           "plus(s(ZERO), s(ZERO)) = s(s(ZERO))")))
               (result (prove (prove-input target premises nil nil nil))))
          (is (eq :proved (prove-result.prove-status result)))
          (is (eq :rewriting (prove-result.prove-engine result))))
        ;; 偽の等式: 決定手続きとして :disproved になること
        (let* ((target (flip-negation
                         (parse-conseq-logical-expression
                           "plus(ZERO, ZERO) = s(ZERO)")))
               (result (prove (prove-input target premises nil nil nil))))
          (is (eq :disproved (prove-result.prove-status result)))
          (is (eq :rewriting (prove-result.prove-engine result))))))


(test clover.tests.prove.timeout.not-triggered-when-fast
      ;; 十分な時間があれば timeout 指定があっても正常に :proved で返る
      (let ((result (prove (prove-input (%one+one=two) *peano-eqs* nil 30 nil))))
        (is (eq :proved (prove-result.prove-status result)))
        (is (< (prove-result.elapsed-seconds result) 30))))
