;;;; Horn 節モード(:snl)の探索が「節の書き方(リテラルの並び)」に依存しないことのテスト
;;;; (documents/clover-plan.md タスク2「リテラルの選択規則を差し替え可能にする」)
;;;;
;;;; 背景:
;;;;   以前の :snl の resolution は「今のゴール(:center 節)の末尾のリテラル」を
;;;;   固定で選んでいた。導出節は (ゴールの残り) ++ (規則の本体) の順に並ぶため、
;;;;   実質的に「規則本体の末尾に書いたリテラル」が次に解かれていた。
;;;;   引数が未束縛の変数だけのリテラル(例 !on(h))が、それを束縛する
;;;;   リテラル(例 !net(h,g))より先に選ばれると、再帰規則の頭部と何度でも
;;;;   単一化でき、証明できない問いで探索が止まらなかった。
;;;;   現在は clover.selection:select-literal がリテラルを選ぶ。
;;;;
;;;; このファイルの構成:
;;;;   - 「対照」テスト … 末尾固定の頃から通っていたもの。モデルの正しさと、
;;;;     並びを変えても PROVABLE / unknown の別が変わらないことの固定。
;;;;   - 「並びに依存しない」テスト … タスク2の完了条件(仕様)。
;;;;     末尾固定の頃は、一部の並びが制限時間内に止まらず失敗していた
;;;;     (各テストのコメントに、当時止まらなかった並びを記録してある)。
;;;;     失敗時は、止まらなかった並びを標準出力に列挙する。
;;;;
;;;; 判定は、導出を直接呼んだ結果で行う(:unknown = 探索が尽きて停止、
;;;; :timeout = 制限時間内に停止せず)。prove は通さない。prove は、このファイルの
;;;; 問いの一部を前向き連鎖に振り分けるので、導出の試験にならないため
;;;; (tests/test-util.lisp の resolution-status を参照)。

(defpackage clover.tests.resolution.literal-selection
  (:use :cl
        :clover.types
        :1am)
  (:import-from :clover.tests.util
                :resolution-status))
(in-package :clover.tests.resolution.literal-selection)


;;; ======================================================================
;;; 共通の道具
;;; ======================================================================

(defparameter *budget-seconds* 1
  "タスク2の完了条件「節の書き方によらず1秒以内に止まる」の制限時間。")

(defparameter *control-budget-seconds* 10
  "対照テスト用の緩い制限時間。答え(status)だけを見たいので、
   遅い環境で偶発的に :timeout とならないよう余裕を持たせる。")

(defun %permutations (list)
  (if (null (rest list))
      (list list)
      (loop :for x :in list
            :append (mapcar (lambda (p) (cons x p))
                            (%permutations (remove x list :count 1 :test #'eq))))))

(defun %fact (predicate &rest constant-names)
  (clause (list (literal nil predicate (mapcar #'constant constant-names)))))

(defun %rule (body head)
  ;; body は負リテラルのリスト。並びはそのまま保存される。
  (clause (append body (list head))))

(defun %status (target premises timeout)
  ;; prove の振り分けを通さず、導出を直接呼ぶ(tests/test-util.lisp)。
  ;; prove を通すと、このファイルの問いの多くは前向き連鎖で答えが出て、
  ;; 導出の試験にならない。
  (resolution-status target premises timeout))

(defun %statuses-by-ordering (literals make-target make-premises timeout)
  "literals の全順列それぞれについて (順列 . status) を返す。"
  (loop :for ordering :in (%permutations literals)
        :collect (cons ordering
                       (%status (funcall make-target ordering)
                                (funcall make-premises ordering)
                                timeout))))

(defun %orderings-not (expected-status results label)
  "status が expected-status でない並びを返す。あれば標準出力に列挙する。"
  (let ((offenders (remove expected-status results :key #'cdr)))
    (when offenders
      (format t "~&[~A] ~D/~D orderings did not end with ~S:~%"
              label (length offenders) (length results) expected-status)
      (loop :for (ordering . status) :in offenders
            :do (format t "~&    ~10S ~{~A~^ | ~}~%" status ordering)))
    offenders))


;;; ======================================================================
;;; 委託先アカウントの例 (clover-plan.md「ID シナリオ」)
;;;   !stolen(a) | owns(a)                                    盗用
;;;   !owns(a) | !login(a,VPNGW) | on(VPNGW)                  入口
;;;   !on(h) | !net(h,g) | !owns(a) | !login(a,g) | on(g)     横移動 ← 本体を並べ替える
;;;   !on(h) | !cached(h,a) | owns(a)                         資格情報の窃取
;;; ======================================================================

(defun %vendor-lateral-body ()
  ;; 計画書に載っている「元の並び」
  (let ((h (vterm 'h)) (g (vterm 'g)) (a (vterm 'a)))
    (list (literal t 'on    (list h))
          (literal t 'net   (list h g))
          (literal t 'owns  (list a))
          (literal t 'login (list a g)))))

(defun %vendor-premises (lateral-body design)
  (let ((h (vterm 'h)) (g (vterm 'g)) (a (vterm 'a)))
    (append
      (list
        (%rule (list (literal t 'stolen (list a)))
               (literal nil 'owns (list a)))
        (%rule (list (literal t 'owns (list a))
                     (literal t 'login (list a (constant 'VPNGW))))
               (literal nil 'on (list (constant 'VPNGW))))
        (%rule lateral-body
               (literal nil 'on (list g)))
        (%rule (list (literal t 'on (list h))
                     (literal t 'cached (list h a)))
               (literal nil 'owns (list a)))
        (%fact 'stolen 'VENDORACCT)
        (%fact 'login 'VENDORACCT 'VPNGW)
        (%fact 'net 'VPNGW 'FILESRV)
        (%fact 'login 'VENDORACCT 'FILESRV)
        (%fact 'net 'FILESRV 'HYPERVISOR)
        (%fact 'login 'DOMADMIN 'HYPERVISOR)
        (%fact 'login 'BACKUPADMIN 'BACKUP))
      (ecase design
        ;; 欠陥あり: 業務サーバに管理者の資格情報が残っている
        (:flawed
         (list (%fact 'cached 'FILESRV 'DOMADMIN)
               (%fact 'net 'FILESRV 'BACKUP)
               (%fact 'login 'DOMADMIN 'BACKUP)))
        ;; 修正後: 管理者の資格情報は管理用端末だけに置く
        (:fixed
         (list (%fact 'net 'MGMTPC 'HYPERVISOR)
               (%fact 'net 'MGMTPC 'BACKUP)
               (%fact 'cached 'MGMTPC 'DOMADMIN)
               (%fact 'cached 'MGMTPC 'BACKUPADMIN)))))))

(defun %on (host)
  (clause (list (literal nil 'on (list (constant host))))))

(test clover.tests.resolution.literal-selection.vendor.control.original-order
      ;; 対照: 計画書の「元の並び」では、欠陥ありは PROVABLE、修正後は
      ;; 探索が尽きて unknown になる(末尾固定の頃から通る)。
      (let ((body (%vendor-lateral-body)))
        (is (eq :proved
                (%status (%on 'HYPERVISOR) (%vendor-premises body :flawed)
                         *control-budget-seconds*)))
        (is (eq :unknown
                (%status (%on 'HYPERVISOR) (%vendor-premises body :fixed)
                         *control-budget-seconds*)))))

(test clover.tests.resolution.literal-selection.vendor.control.flawed-proved-in-every-ordering
      ;; 対照: 証明できる問い(欠陥あり)は、横移動の規則の本体を24通りの
      ;; どの並びにしても PROVABLE(末尾固定の頃から通る)。
      ;; 選択規則を差し替えた後も、答えの別が変わらないことの固定を兼ねる。
      (let ((results (%statuses-by-ordering
                       (%vendor-lateral-body)
                       (lambda (ordering) (declare (ignore ordering)) (%on 'HYPERVISOR))
                       (lambda (ordering) (%vendor-premises ordering :flawed))
                       *control-budget-seconds*)))
        (is (= 24 (length results)))
        (is (null (%orderings-not :proved results "vendor/flawed on(HYPERVISOR)")))))

(test clover.tests.resolution.literal-selection.vendor.fixed-unknown-in-every-ordering
      ;; 仕様(タスク2の完了条件): 証明できない問い(修正後)は、横移動の規則の
      ;; 本体を24通りのどの並びにしても、1秒以内に探索が尽きて unknown になる。
      ;;
      ;; 末尾固定の頃は 24通り中8通りが止まらず失敗していた
      ;; (2026-11-29, improve ブランチで確認。制限時間40秒でも止まらなかった):
      ;;   - !on(h) が末尾の6通り
      ;;   - !net(h,g) !login(a,g) !on(h) !owns(a) と
      ;;     !login(a,g) !net(h,g) !on(h) !owns(a) の2通り
      ;; いずれも、h を束縛する !net(h,g) より先に !on(h) が選ばれる並び。
      (let ((results (%statuses-by-ordering
                       (%vendor-lateral-body)
                       (lambda (ordering) (declare (ignore ordering)) (%on 'HYPERVISOR))
                       (lambda (ordering) (%vendor-premises ordering :fixed))
                       *budget-seconds*)))
        (is (= 24 (length results)))
        (is (null (%orderings-not :unknown results "vendor/fixed on(HYPERVISOR)")))))


;;; ======================================================================
;;; 推移律 (clover-plan.md「テストで使うモデル」推移律A・B)
;;;   !net(x,y) | reach(x,y)
;;;   net(HA,HB)  net(HB,HC)  net(HC,HA)
;;;   A: !net(x,y) | !reach(y,z) | reach(x,z)   (reach が先に解かれる並び)
;;;   B: !reach(y,z) | !net(x,y) | reach(x,z)   (net が先に解かれる並び)
;;; A と B は同じ規則の本体の2通りの並びにあたる。
;;; (両方が reach の推移律C はタスク2の範囲外。タスク8 の前向き飽和の対象)
;;; ======================================================================

(defun %transitivity-body ()
  ;; 推移律A の並び
  (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)))
    (list (literal t 'net   (list x y))
          (literal t 'reach (list y z)))))

(defun %transitivity-premises (recursive-body)
  (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)))
    (list
      (%rule (list (literal t 'net (list x y)))
             (literal nil 'reach (list x y)))
      (%rule recursive-body
             (literal nil 'reach (list x z)))
      (%fact 'net 'HA 'HB)
      (%fact 'net 'HB 'HC)
      (%fact 'net 'HC 'HA))))

(defun %reach (from to)
  (clause (list (literal nil 'reach (list (constant from) (constant to))))))

(test clover.tests.resolution.literal-selection.transitivity.control.reachable-proved-in-every-ordering
      ;; 対照: reach(HA,HC) は、再帰規則の本体をどちらの並びにしても PROVABLE
      ;; (末尾固定の頃から通る)。
      (let ((results (%statuses-by-ordering
                       (%transitivity-body)
                       (lambda (ordering) (declare (ignore ordering)) (%reach 'HA 'HC))
                       #'%transitivity-premises
                       *control-budget-seconds*)))
        (is (= 2 (length results)))
        (is (null (%orderings-not :proved results "transitivity reach(HA,HC)")))))

(test clover.tests.resolution.literal-selection.transitivity.control.order-b-unknown
      ;; 対照: 推移律B(net が先に解かれる並び)では、経路のない reach(HA,HD) が
      ;; すぐに unknown になる(末尾固定の頃から通る)。
      (is (eq :unknown
              (%status (%reach 'HA 'HD)
                       (%transitivity-premises (reverse (%transitivity-body)))
                       *control-budget-seconds*))))

(test clover.tests.resolution.literal-selection.transitivity.unreachable-unknown-in-every-ordering
      ;; 仕様: 経路のない reach(HA,HD) は、再帰規則の本体をどちらの並びに
      ;; しても、1秒以内に unknown になる。
      ;;
      ;; 末尾固定の頃は推移律A(!net(x,y) | !reach(y,z) の並び)が止まらず失敗していた。
      ;; 末尾の !reach(y,z) が y 未束縛のまま選ばれ、再帰規則の頭部と
      ;; 単一化し続けたため。
      (let ((results (%statuses-by-ordering
                       (%transitivity-body)
                       (lambda (ordering) (declare (ignore ordering)) (%reach 'HA 'HD))
                       #'%transitivity-premises
                       *budget-seconds*)))
        (is (= 2 (length results)))
        (is (null (%orderings-not :unknown results "transitivity reach(HA,HD)")))))


;;; ======================================================================
;;; PKCE の例 (clover-plan.md「テストで使うモデル」)
;;;   know(codep(USER,APP,h(VERIFIER)))
;;;   know(h(VERIFIER))
;;;   public(APP)
;;;   !know(x) | know(h(x))
;;;   !know(codep(u,c,h(v))) | !know(v) | !public(c) | know(token(u,c))  ← 本体を並べ替える
;;; 攻撃者は検証子 VERIFIER を知らないので know(token(USER,APP)) は導けない。
;;; ======================================================================

(defun %h (term) (fterm 'h (list term)))

(defun %know (term) (literal nil 'know (list term)))

(defun %not-know (term) (literal t 'know (list term)))

(defun %codep (user client challenge)
  (fterm 'codep (list user client challenge)))

(defun %pkce-facts ()
  (let ((x (vterm 'x)))
    (list
      (clause (list (%know (%codep (constant 'USER) (constant 'APP)
                                   (%h (constant 'VERIFIER))))))
      (clause (list (%know (%h (constant 'VERIFIER)))))
      (%fact 'public 'APP)
      (%rule (list (%not-know x))
             (%know (%h x))))))

(defun %pkce-token-body ()
  ;; 計画書の「元の語順」
  (let ((u (vterm 'u)) (c (vterm 'c)) (v (vterm 'v)))
    (list (%not-know (%codep u c (%h v)))
          (%not-know v)
          (literal t 'public (list c)))))

(defun %pkce-premises (token-body)
  (append
    (%pkce-facts)
    (list (%rule token-body
                 (%know (fterm 'token (list (vterm 'u) (vterm 'c))))))))

(defun %token-target ()
  (clause (list (%know (fterm 'token (list (constant 'USER) (constant 'APP)))))))

(test clover.tests.resolution.literal-selection.pkce.control.reversed-order-unknown
      ;; 対照: トークン発行規則の本体を「元の語順」の逆順に書くと、
      ;; すぐに unknown になる(末尾固定の頃から通る)。
      (is (eq :unknown
              (%status (%token-target)
                       (%pkce-premises (reverse (%pkce-token-body)))
                       *control-budget-seconds*))))

(test clover.tests.resolution.literal-selection.pkce.token-unknown-in-every-ordering
      ;; 仕様(タスク2の完了条件): know(token(USER,APP)) は、トークン発行規則の
      ;; 本体を6通りのどの並びにしても、1秒以内に unknown になる。
      ;;
      ;; 末尾固定の頃は 6通り中3通りが止まらず失敗していた(「元の語順」を含む)。
      ;; 止まらなかったのは !know(codep(u,c,h(v))) が !know(v) より前に書かれた並び、
      ;; つまり v が未束縛のまま !know(v) が先に選ばれる並び。
      ;; !know(v) は know(h(x)) の規則により無限に多くの解 v = h(VERIFIER),
      ;; h(h(VERIFIER)), ... を持つ。
      (let ((results (%statuses-by-ordering
                       (%pkce-token-body)
                       (lambda (ordering) (declare (ignore ordering)) (%token-target))
                       #'%pkce-premises
                       *budget-seconds*)))
        (is (= 6 (length results)))
        (is (null (%orderings-not :unknown results "pkce know(token(USER,APP))")))))


;;; ======================================================================
;;; 問い(ゴール節)そのもののリテラル順
;;;   前提は PKCE の例の事実と know(h(x)) の規則だけ(トークン発行規則なし)。
;;;   問いは連言 ∃v. know(codep(USER,APP,h(v))) ∧ know(v)。
;;;   これは上のトークン発行規則の本体を、問いに直接書いたものにあたる。
;;;   規則の並びを介さず、ゴール節のリテラル順だけで挙動が変わることを示す。
;;; ======================================================================

(defun %conjunctive-goal-literals ()
  (let ((v (vterm 'v)))
    (list (%know (%codep (constant 'USER) (constant 'APP) (%h v)))
          (%know v))))

(test clover.tests.resolution.literal-selection.goal-order.control.binding-literal-last
      ;; 対照: v を束縛する know(codep(USER,APP,h(v))) を末尾に書くと、
      ;; 先に v = VERIFIER が決まり、know(VERIFIER) が導けず、すぐに unknown になる
      ;; (末尾固定の頃から通る)。
      (is (eq :unknown
              (%status (clause (reverse (%conjunctive-goal-literals)))
                       (%pkce-facts)
                       *control-budget-seconds*))))

(test clover.tests.resolution.literal-selection.goal-order.control.provable-in-every-ordering
      ;; 対照: 証明できる連言 ∃v. know(codep(USER,APP,h(v))) ∧ know(h(v)) は、
      ;; どちらの並びでも PROVABLE(末尾固定の頃から通る)。
      (let* ((v (vterm 'v))
             (results (%statuses-by-ordering
                        (list (%know (%codep (constant 'USER) (constant 'APP) (%h v)))
                              (%know (%h v)))
                        #'clause
                        (lambda (ordering) (declare (ignore ordering)) (%pkce-facts))
                        *control-budget-seconds*)))
        (is (= 2 (length results)))
        (is (null (%orderings-not :proved results "goal-order provable conjunction")))))

(test clover.tests.resolution.literal-selection.goal-order.unknown-in-every-ordering
      ;; 仕様: 証明できない連言の問いは、リテラルをどちらの並びで書いても
      ;; 1秒以内に unknown になる。
      ;;
      ;; 末尾固定の頃は know(codep(USER,APP,h(v))) ∧ know(v) の並び(know(v) が末尾)
      ;; が止まらず失敗していた(制限時間40秒でも止まらなかった)。
      (let ((results (%statuses-by-ordering
                       (%conjunctive-goal-literals)
                       #'clause
                       (lambda (ordering) (declare (ignore ordering)) (%pkce-facts))
                       *budget-seconds*)))
        (is (= 2 (length results)))
        (is (null (%orderings-not :unknown results "goal-order unprovable conjunction")))))
