;;;; 導出のモード(:snl / :default)を、簡約の後の節集合で決めることのテスト
;;;; (documents/clover-plan.md タスク4「モードの判定を簡約の後にする」)
;;;;
;;;; 背景:
;;;;   prepare-resolution(resolution.lisp)は、簡約の前の節集合を見てモードを決める。
;;;;   Horn 節でない節が1つでもあると、全体が既定モード(:default)になる。
;;;;   その節が直後の簡約(full-simplify)で消えても、モードは :default のまま戻らない。
;;;;   そのため、問いに無関係な節を1つ足すだけで、Horn 節モード(:snl)で
;;;;   すぐ終わる問題が、既定モードで解かれて遅くなる(または止まらなくなる)。
;;;;   直し方は、モードを簡約の後の節集合で決めること。
;;;;
;;;; このファイルの構成:
;;;;   - 対照(名前に control を含む) … 直す前から通る。直した後も通り続けること。
;;;;       * Horn 節だけの問題は :snl のまま
;;;;       * 簡約の後にも Horn 節でない節が残る問題は :default のまま
;;;;       * 問いの否定がゴール節でない問題は :default のまま
;;;;       * 今のゴールが簡約で消える問題でも、エラーにならない
;;;;   - それ以外 … タスク4の完了条件。直す前は失敗する。
;;;;
;;;; モードは prepare-resolution の戻り値の clause-set.resolution-mode で見る。
;;;; 答えは、導出を直接呼んだ結果で見る(:proved / :unknown = 探索が尽きて停止 /
;;;; :timeout = 制限時間内に停止せず)。prove は通さない。prove は、このファイルの
;;;; 問いの一部を前向き連鎖に振り分けるので、導出の試験にならないため
;;;; (tests/test-util.lisp の resolution-status を参照)。

(defpackage clover.tests.resolution.mode-decision
  (:use :cl
        :clover.types
        :1am)
  (:import-from :clover.tests.util
                :resolution-status)
  (:import-from :clover.resolution
                :prepare-resolution))
(in-package :clover.tests.resolution.mode-decision)


;;; ======================================================================
;;; 共通の道具
;;; ======================================================================

(defparameter *budget-seconds* 1
  "タスク4の「通すべきテスト」の制限時間(計画書の「1秒以内に」)。")

(defparameter *control-budget-seconds* 10
  "答え(status)だけを見たいテスト用の緩い制限時間。")

(defun %neg (predicate &rest args)
  (literal t predicate args))

(defun %pos (predicate &rest args)
  (literal nil predicate args))

(defun %fact (predicate &rest constant-names)
  (clause (list (literal nil predicate (mapcar #'constant constant-names)))))

(defun %status (target premises timeout)
  ;; prove の振り分けを通さず、導出を直接呼ぶ(tests/test-util.lisp)。
  ;; prove を通すと、このファイルの問いの多くは前向き連鎖で答えが出て、
  ;; 導出の試験にならない。
  (resolution-status target premises timeout))

(defun %mode (target premises)
  ;; prove と同じ形で節集合を作る: 問い(肯定形)の各リテラルの符号を反転した節を
  ;; :conseq とし、前提節(:premise)の前に置く。
  (let ((conseq
          (clause
            (mapcar (lambda (l)
                      (literal (not (literal.negation l))
                               (literal.predicate l)
                               (literal.args l)))
                    (clause.literals target))
            nil nil nil :conseq)))
    (clause-set.resolution-mode
      (prepare-resolution (clause-set (cons conseq premises))))))


;;; ======================================================================
;;; 委託先アカウントの例 (clover-plan.md「ID シナリオ」)
;;;   !stolen(a) | owns(a)                                    盗用
;;;   !owns(a) | !login(a,VPNGW) | on(VPNGW)                  入口
;;;   !on(h) | !net(h,g) | !owns(a) | !login(a,g) | on(g)     横移動
;;;   !on(h) | !cached(h,a) | owns(a)                         資格情報の窃取
;;; ======================================================================

(defun %vendor-premises (design)
  (let ((h (vterm 'h)) (g (vterm 'g)) (a (vterm 'a)) (vpngw (constant 'VPNGW)))
    (append
      (list
        (clause (list (%neg 'stolen a) (%pos 'owns a)))
        (clause (list (%neg 'owns a) (%neg 'login a vpngw) (%pos 'on vpngw)))
        (clause (list (%neg 'on h) (%neg 'net h g) (%neg 'owns a) (%neg 'login a g)
                      (%pos 'on g)))
        (clause (list (%neg 'on h) (%neg 'cached h a) (%pos 'owns a)))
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
  (%fact 'on host))


;;; ======================================================================
;;; 簡約で消える、Horn 節でない節
;;;   どれも正のリテラルが2つあるので Horn 節ではない。
;;;   どれも full-simplify が取り除く。取り除く規則が、節ごとに違う。
;;; ======================================================================

(defun %irrelevant-clause/pure-literal ()
  ;; patched(FILESRV) | legacy(FILESRV)   (計画書タスク4の例)
  ;; patched も legacy も、ほかの節に現れない。片方の符号でしか現れない述語を
  ;; 含む節として消える(%remove-independent-clause)。
  (clause (list (%pos 'patched (constant 'FILESRV))
                (%pos 'legacy (constant 'FILESRV)))))

(defun %irrelevant-clause/tautology ()
  ;; on(x) | owns(x) | !on(x)
  ;; on も owns も、ほかの節に両方の符号で現れるので、上の規則では消えない。
  ;; on(x) と !on(x) を含むトートロジーとして消える。
  (let ((x (vterm 'x)))
    (clause (list (%pos 'on x) (%pos 'owns x) (%neg 'on x)))))

(defun %irrelevant-clause/subsumed ()
  ;; stolen(VENDORACCT) | owns(VENDORACCT)
  ;; 事実 stolen(VENDORACCT) に包摂されて消える(%remove-subsumption)。
  (clause (list (%pos 'stolen (constant 'VENDORACCT))
                (%pos 'owns (constant 'VENDORACCT)))))

(defun %with (extra-clause premises)
  (append premises (list extra-clause)))


;;; ======================================================================
;;; モードの判定
;;; ======================================================================

(test clover.tests.resolution.mode-decision.control.horn-problem-is-snl
      ;; 対照: Horn 節だけの問題は :snl(直す前から通る)。
      (is (eq :snl (%mode (%on 'HYPERVISOR) (%vendor-premises :flawed))))
      (is (eq :snl (%mode (%on 'HYPERVISOR) (%vendor-premises :fixed)))))

(test clover.tests.resolution.mode-decision.pure-literal-clause-does-not-force-default
      ;; 計画書タスク4「上の2つで、prepare-resolution が返すモードが :snl(今は :default)」。
      ;; 直す前は :default。足した節は簡約で消えるのに、簡約の前に見て決めていた。
      (is (eq :snl (%mode (%on 'HYPERVISOR)
                          (%with (%irrelevant-clause/pure-literal)
                                 (%vendor-premises :flawed)))))
      (is (eq :snl (%mode (%on 'HYPERVISOR)
                          (%with (%irrelevant-clause/pure-literal)
                                 (%vendor-premises :fixed))))))

(test clover.tests.resolution.mode-decision.tautology-clause-does-not-force-default
      ;; 直す前は :default。トートロジーとして消える節でも、同じ。
      (is (eq :snl (%mode (%on 'HYPERVISOR)
                          (%with (%irrelevant-clause/tautology)
                                 (%vendor-premises :flawed)))))
      (is (eq :snl (%mode (%on 'HYPERVISOR)
                          (%with (%irrelevant-clause/tautology)
                                 (%vendor-premises :fixed))))))

(test clover.tests.resolution.mode-decision.subsumed-clause-does-not-force-default
      ;; 直す前は :default。事実に包摂されて消える節でも、同じ。
      (is (eq :snl (%mode (%on 'HYPERVISOR)
                          (%with (%irrelevant-clause/subsumed)
                                 (%vendor-premises :flawed)))))
      (is (eq :snl (%mode (%on 'HYPERVISOR)
                          (%with (%irrelevant-clause/subsumed)
                                 (%vendor-premises :fixed))))))

(test clover.tests.resolution.mode-decision.position-of-removed-clause-does-not-matter
      ;; 直す前は :default。消える節を前提の先頭に置いても、モードは同じ。
      (is (eq :snl (%mode (%on 'HYPERVISOR)
                          (cons (%irrelevant-clause/pure-literal)
                                (%vendor-premises :flawed))))))


;;; ======================================================================
;;; 非 Horn の小問題 (clover-plan.md「テストで使うモデル」)
;;;   p(A) | q(A)
;;;   !p(A) | r(A)
;;;   !q(A) | r(A)
;;; r(A) は場合分けで導ける。r(B) は導けない。
;;; p(A) | q(A) は簡約の後にも残るので、既定モードが必要。
;;; ======================================================================

(defun %non-horn-premises ()
  (let ((a (constant 'A)))
    (list (clause (list (%pos 'p a) (%pos 'q a)))
          (clause (list (%neg 'p a) (%pos 'r a)))
          (clause (list (%neg 'q a) (%pos 'r a))))))

(test clover.tests.resolution.mode-decision.control.remaining-non-horn-clause-is-default
      ;; 対照: 簡約の後にも Horn 節でない節が残る問題は :default(直す前から通る)。
      ;; 消える節を足しても、残る節が Horn 節でないので :default のまま。
      (is (eq :default (%mode (%fact 'r 'A) (%non-horn-premises))))
      (is (eq :default (%mode (%fact 'r 'B) (%non-horn-premises))))
      (is (eq :default (%mode (%fact 'r 'A)
                              (%with (%irrelevant-clause/pure-literal)
                                     (%non-horn-premises))))))

(test clover.tests.resolution.mode-decision.control.non-horn-problem-answers
      ;; 計画書タスク4「非 Horn の小問題で r(A) と r(B) を問う：PROVABLE と unknown」
      ;; (今も通る。既定モードが必要な問題を壊さないことの確認)。
      (is (eq :proved
              (%status (%fact 'r 'A) (%non-horn-premises) *control-budget-seconds*)))
      (is (eq :unknown
              (%status (%fact 'r 'B) (%non-horn-premises) *control-budget-seconds*)))
      (is (eq :proved
              (%status (%fact 'r 'A)
                       (%with (%irrelevant-clause/pure-literal) (%non-horn-premises))
                       *control-budget-seconds*)))
      (is (eq :unknown
              (%status (%fact 'r 'B)
                       (%with (%irrelevant-clause/pure-literal) (%non-horn-premises))
                       *control-budget-seconds*))))

(test clover.tests.resolution.mode-decision.control.non-goal-conseq-is-default
      ;; 対照: 問いが否定のリテラル(!on(BACKUP))のとき、その否定 on(BACKUP) は
      ;; ゴール節ではない。前提がすべて事実と規則でも :default(直す前から通る)。
      ;; :snl の導出は「今のゴールがゴール節であること」を assert しているので、
      ;; ここを :snl にしてはいけない。
      (let ((target (clause (list (%neg 'on (constant 'BACKUP))))))
        (is (eq :default (%mode target (%vendor-premises :fixed))))
        (is (eq :default (%mode target
                                (%with (%irrelevant-clause/pure-literal)
                                       (%vendor-premises :fixed)))))))

(test clover.tests.resolution.mode-decision.control.center-removed-by-simplification
      ;; 対照: 問いの述語 nosuch が前提に現れないとき、今のゴール !nosuch(A) は、
      ;; 片方の符号でしか現れない述語を含む節として、簡約で消える。
      ;; 簡約の後の節集合には :center がない。このときも prepare-resolution は
      ;; エラーにならず、答えは unknown(直す前から通る)。
      ;; モードがどちらになるかは、ここでは決めない。
      (let ((target (%fact 'nosuch 'A)))
        (dolist (premises (list (%vendor-premises :fixed)
                                (%with (%irrelevant-clause/pure-literal)
                                       (%vendor-premises :fixed))))
          (is (member (%mode target premises) '(:snl :default)))
          (is (eq :unknown (%status target premises *control-budget-seconds*))))))


;;; ======================================================================
;;; 答えと時間
;;; ======================================================================

(test clover.tests.resolution.mode-decision.flawed-design-with-irrelevant-clause
      ;; 計画書タスク4「委託先アカウント(欠陥あり)に patched(FILESRV) | legacy(FILESRV) を
      ;; 足して on(HYPERVISOR) を問う：1秒以内に PROVABLE」。
      ;; 直す前は既定モードで解かれる(計画書の計測では、節を足す前の約40倍の時間)。
      (is (eq :proved
              (%status (%on 'HYPERVISOR)
                       (%with (%irrelevant-clause/pure-literal) (%vendor-premises :flawed))
                       *budget-seconds*))))

(test clover.tests.resolution.mode-decision.fixed-design-with-irrelevant-clause
      ;; 計画書タスク4「同じ節を修正後の設計に足す：1秒以内に unknown」。
      ;; 直す前は既定モードで探索が広がり、止まらない(計画書の計測ではメモリ切れ)。
      (is (eq :unknown
              (%status (%on 'HYPERVISOR)
                       (%with (%irrelevant-clause/pure-literal) (%vendor-premises :fixed))
                       *budget-seconds*))))

(test clover.tests.resolution.mode-decision.five-queries-unchanged-by-removed-clauses
      ;; 簡約で消える節を足しても、委託先アカウントの5つの問いの答えは、
      ;; 足す前(計画書の付録の表)と同じで、どれも1秒以内に返る。
      ;; 直す前は、修正後の設計の unknown が、既定モードでは1秒以内に返らない。
      (dolist (extra (list (%irrelevant-clause/pure-literal)
                           (%irrelevant-clause/tautology)
                           (%irrelevant-clause/subsumed)))
        (flet ((status (host design)
                 (%status (%on host) (%with extra (%vendor-premises design))
                          *budget-seconds*)))
          (is (eq :proved  (status 'HYPERVISOR :flawed)))
          (is (eq :proved  (status 'BACKUP     :flawed)))
          (is (eq :unknown (status 'HYPERVISOR :fixed)))
          (is (eq :unknown (status 'BACKUP     :fixed)))
          (is (eq :proved  (status 'FILESRV    :fixed))))))
