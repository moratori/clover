;;;; clover.selection:count-resolvable-clauses のテスト
;;;;
;;;; count-resolvable-clauses (literal clause-set) は、
;;;; literal と「符号が逆で、単一化できるリテラル」を持つ節の数を返す。
;;;; モードは節集合の resolution-mode から決まる。
;;;; リテラルの選択規則(documents/clover-plan.md タスク2)が
;;;; 「当てられる節が最も少ないリテラル」を選ぶための部品にあたる。
;;;;
;;;; 検証する仕様:
;;;;  - 数えるのは節の数(1つの節に単一化できるリテラルが複数あっても1)。
;;;;  - 符号が同じリテラルとは、単一化できても数えない。
;;;;  - resolution-mode が :snl の節集合では、:premise 型の節だけを数える
;;;;    (今のゴール・過去のゴールは対象外)。
;;;;  - それ以外のモードの節集合では、型によらず全体を数える。
;;;;
;;;; 呼び出しの前提:
;;;;  literal と節集合の各節は、変数が重なっていないこと(opener の :around で
;;;;  rename した後の節集合と、そこから取り出したリテラルを渡す)。
;;;;  重なっていると本数を誤る。例: !p2(x,A) と事実 p2(B,x) は本来単一化できるが、
;;;;  同じ x のままだと x=B と x=A が衝突して 0 本になる。
;;;;  (前提を破った入力の結果は仕様としないので、ここではアサートしない)

(defpackage clover.tests.selection
  (:use :cl
        :clover.types
        :clover.selection
        :1am)
  (:import-from :clover.rename
                :rename))
(in-package :clover.tests.selection)


(defun %pos (predicate &rest args) (literal nil predicate args))

(defun %neg (predicate &rest args) (literal t predicate args))

(defun %f (term) (fterm 'f (list term)))


;;; ======================================================================
;;; 小さな Horn 節集合
;;;   前提 (:premise)
;;;     p(A)
;;;     p(B)
;;;     !r(x) | p(f(x))      頭部が p の規則
;;;     !p(x) | s(x)         p が本体にだけ現れる規則
;;;     e(x,x)
;;;     p2(B,x)
;;;   今のゴール (:center)     !s(C) | !p(y)
;;;   過去のゴール (:resolvent) !s(z)
;;; 変数名は節ごとに変えてあり、問い合わせるリテラルの変数(w, v)とも重ならない。
;;; ======================================================================

(defun %horn-clause-set ()
  (clause-set
    (list
      (clause (list (%pos 'p (constant 'A))))
      (clause (list (%pos 'p (constant 'B))))
      (clause (list (%neg 'r (vterm 'x1)) (%pos 'p (%f (vterm 'x1)))))
      (clause (list (%neg 'p (vterm 'x2)) (%pos 's (vterm 'x2))))
      (clause (list (%pos 'e (vterm 'x3) (vterm 'x3))))
      (clause (list (%pos 'p2 (constant 'B) (vterm 'x4))))
      (clause (list (%neg 's (constant 'C)) (%neg 'p (vterm 'y)))
              nil nil nil :center)
      (clause (list (%neg 's (vterm 'z)))
              nil nil nil :resolvent))
    :snl))

(defun %count-snl (literal)
  (count-resolvable-clauses literal (%horn-clause-set)))


(test clover.tests.selection.count-resolvable-clauses.snl.counts-facts-and-rule-heads
      ;; !p(w) は事実 p(A), p(B) と、規則の頭部 p(f(x)) の3本に当たる。
      ;; p を本体(負リテラル)に持つ規則 !p(x) | s(x) は、符号が同じなので数えない。
      (is (= 3 (%count-snl (%neg 'p (vterm 'w))))))

(test clover.tests.selection.count-resolvable-clauses.snl.ground-literal-exact-match
      ;; 変数のない完全一致(mgu が空の代入)も1本と数える
      (is (= 1 (%count-snl (%neg 'p (constant 'A))))))

(test clover.tests.selection.count-resolvable-clauses.snl.function-term
      ;; 関数項は規則の頭部 p(f(x)) にだけ当たる
      (is (= 1 (%count-snl (%neg 'p (%f (vterm 'w))))))
      (is (= 1 (%count-snl (%neg 'p (%f (constant 'A)))))))

(test clover.tests.selection.count-resolvable-clauses.snl.zero
      ;; 当てられる節がない場合は 0(そのゴールは行き止まり)
      ;; - 定数が合わない
      (is (= 0 (%count-snl (%neg 'p (constant 'C)))))
      ;; - 節集合に現れない述語
      (is (= 0 (%count-snl (%neg 'unknown (constant 'A)))))
      ;; - 述語名は同じだが引数の数が違う
      (is (= 0 (%count-snl (%neg 'p (constant 'A) (constant 'B)))))
      ;; - 空の節集合
      (is (= 0 (count-resolvable-clauses
                 (%neg 'p (constant 'A)) (clause-set nil :snl)))))

(test clover.tests.selection.count-resolvable-clauses.snl.occurrence-check
      ;; !e(w,f(w)) と e(x,x) は出現検査により単一化できないので 0。
      ;; !e(w,A) は x=A, w=A で単一化できるので 1。
      (is (= 0 (%count-snl (%neg 'e (vterm 'w) (%f (vterm 'w))))))
      (is (= 1 (%count-snl (%neg 'e (vterm 'w) (constant 'A))))))

(test clover.tests.selection.count-resolvable-clauses.snl.same-sign-is-not-counted
      ;; 正リテラル s(C) と符号が逆なのは、今のゴール !s(C) | !p(y) と
      ;; 過去のゴール !s(z) だけで、どちらも :premise ではない。
      ;; 規則 !p(x) | s(x) の頭部 s(x) は単一化できるが、符号が同じなので数えない。
      (is (= 0 (%count-snl (%pos 's (constant 'C))))))

(test clover.tests.selection.count-resolvable-clauses.snl.only-premises-are-counted
      ;; :snl で数えるのは :premise 型の節だけ。
      ;; 実際の :snl の探索では、:premise 以外(今のゴール・過去のゴール)は
      ;; 負リテラルだけなので負リテラルの相方にならないが、ここでは
      ;; 「型で絞っている」こと自体を、:resolvent 型の正の単位節 p(D) で固定する。
      (let* ((clauses
               (cons (clause (list (%pos 'p (constant 'D))) nil nil nil :resolvent)
                     (clause-set.clauses (%horn-clause-set))))
             (literal (%neg 'p (constant 'D))))
        (is (= 0 (count-resolvable-clauses literal (clause-set clauses :snl))))
        ;; 同じ節でも、節集合のモードが :default なら型によらず数える
        (is (= 1 (count-resolvable-clauses literal (clause-set clauses :default))))))

(test clover.tests.selection.count-resolvable-clauses.works-on-renamed-clause-set
      ;; 呼び出しの前提どおり rename 済みの節集合を渡せば、リテラルと同じ名前の
      ;; 変数が元の節にあっても正しく数えられる。
      ;; !p2(x4,A) は p2(B,x4) と(変数名を付け替えれば)単一化できる。
      (is (= 1 (count-resolvable-clauses
                 (%neg 'p2 (vterm 'x4) (constant 'A))
                 (rename (%horn-clause-set)))))
      ;; rename しても本数は変わらない
      (is (= 3 (count-resolvable-clauses
                 (%neg 'p (vterm 'w))
                 (rename (%horn-clause-set))))))

(test clover.tests.selection.count-resolvable-clauses.default.clause-is-counted-once
      ;; 数えるのは節の数。1つの節 p(A) | p(x) の2つのリテラルが両方とも
      ;; !p(A) と単一化できても 1。
      (let ((clause-set
              (clause-set
                (list (clause (list (%pos 'p (constant 'A)) (%pos 'p (vterm 'x))))
                      (clause (list (%pos 'p (constant 'B)) (%pos 'q (constant 'A)))))
                :default)))
        (is (= 1 (count-resolvable-clauses (%neg 'p (constant 'A)) clause-set)))
        ;; !p(w) は2つの節の両方に当たる
        (is (= 2 (count-resolvable-clauses (%neg 'p (vterm 'w)) clause-set)))))

(test clover.tests.selection.count-resolvable-clauses.default.positive-literal
      ;; 正リテラルに対しては、負リテラルを持つ節を数える
      (let ((clause-set
              (clause-set
                (list (clause (list (%neg 'p (vterm 'x)) (%pos 'q (vterm 'x))))
                      (clause (list (%neg 'p (constant 'B))))
                      (clause (list (%pos 'p (constant 'A)))))
                :default)))
        (is (= 1 (count-resolvable-clauses (%pos 'p (constant 'A)) clause-set)))
        (is (= 2 (count-resolvable-clauses (%pos 'p (constant 'B)) clause-set)))))


;;; ======================================================================
;;; 委託先アカウントの例(修正後の設計)での本数
;;;   選択規則が実際に比べることになる数字を固定する。
;;;   横移動の規則を1回使った直後のゴールは
;;;     !on(h) | !net(h,HYPERVISOR) | !owns(a) | !login(a,HYPERVISOR)
;;;   で、本数は 2 / 2 / 2 / 1。最少は !login(a,HYPERVISOR) の1本。
;;;   a = DOMADMIN が決まった後は !on(h), !net(h,HYPERVISOR), !owns(DOMADMIN) が
;;;   どれも2本で並ぶ(本数だけでは決まらず、同数のときの規則が要る)。
;;; ======================================================================

(defun %vendor-fixed-clause-set ()
  (flet ((fact (predicate &rest names)
           (clause (list (apply #'%pos predicate (mapcar #'constant names))))))
    (clause-set
      (list
        ;; !stolen(a) | owns(a)
        (clause (list (%neg 'stolen (vterm 'a1))
                      (%pos 'owns (vterm 'a1))))
        ;; !owns(a) | !login(a,VPNGW) | on(VPNGW)
        (clause (list (%neg 'owns (vterm 'a2))
                      (%neg 'login (vterm 'a2) (constant 'VPNGW))
                      (%pos 'on (constant 'VPNGW))))
        ;; !on(h) | !net(h,g) | !owns(a) | !login(a,g) | on(g)
        (clause (list (%neg 'on (vterm 'h3))
                      (%neg 'net (vterm 'h3) (vterm 'g3))
                      (%neg 'owns (vterm 'a3))
                      (%neg 'login (vterm 'a3) (vterm 'g3))
                      (%pos 'on (vterm 'g3))))
        ;; !on(h) | !cached(h,a) | owns(a)
        (clause (list (%neg 'on (vterm 'h4))
                      (%neg 'cached (vterm 'h4) (vterm 'a4))
                      (%pos 'owns (vterm 'a4))))
        (fact 'stolen 'VENDORACCT)
        (fact 'login 'VENDORACCT 'VPNGW)
        (fact 'net 'VPNGW 'FILESRV)
        (fact 'login 'VENDORACCT 'FILESRV)
        (fact 'net 'FILESRV 'HYPERVISOR)
        (fact 'login 'DOMADMIN 'HYPERVISOR)
        (fact 'login 'BACKUPADMIN 'BACKUP)
        (fact 'net 'MGMTPC 'HYPERVISOR)
        (fact 'net 'MGMTPC 'BACKUP)
        (fact 'cached 'MGMTPC 'DOMADMIN)
        (fact 'cached 'MGMTPC 'BACKUPADMIN))
      :snl)))

(test clover.tests.selection.count-resolvable-clauses.vendor.goal-after-lateral-movement
      (let ((clause-set (%vendor-fixed-clause-set))
            (h (vterm 'h)) (a (vterm 'a))
            (hypervisor (constant 'HYPERVISOR)))
        (flet ((n (literal) (count-resolvable-clauses literal clause-set)))
          ;; on の頭部を持つのは、入口の規則と横移動の規則
          (is (= 2 (n (%neg 'on h))))
          ;; net(FILESRV,HYPERVISOR) と net(MGMTPC,HYPERVISOR)
          (is (= 2 (n (%neg 'net h hypervisor))))
          ;; owns の頭部を持つのは、盗用の規則と資格情報の窃取の規則
          (is (= 2 (n (%neg 'owns a))))
          ;; login(DOMADMIN,HYPERVISOR) だけ
          (is (= 1 (n (%neg 'login a hypervisor))))
          ;; a = DOMADMIN が決まっても、owns の本数は減らない(頭部が owns(a) のため)
          (is (= 2 (n (%neg 'owns (constant 'DOMADMIN))))))))

(test clover.tests.selection.count-resolvable-clauses.vendor.dead-end-literals
      ;; h が具体化されると、修正後の設計では当てられる節がなくなるリテラルがある。
      ;; 0本のリテラルを含むゴールは、ほかのリテラルを解かずに打ち切れる。
      (let ((clause-set (%vendor-fixed-clause-set)))
        (flet ((n (literal) (count-resolvable-clauses literal clause-set)))
          ;; VPN 装置から仮想化基盤への通信はない
          (is (= 0 (n (%neg 'net (constant 'VPNGW) (constant 'HYPERVISOR)))))
          ;; 管理用端末へ通信できるホストはない
          (is (= 0 (n (%neg 'net (vterm 'h) (constant 'MGMTPC)))))
          ;; 管理者アカウントは盗まれていない
          (is (= 0 (n (%neg 'stolen (constant 'DOMADMIN)))))
          ;; 管理者の資格情報が残っているのは管理用端末だけ
          (is (= 1 (n (%neg 'cached (vterm 'h) (constant 'DOMADMIN))))))))
