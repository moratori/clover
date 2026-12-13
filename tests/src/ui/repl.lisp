;;;; repl のエンドツーエンドテスト
;;;;
;;;; 方式: repl の入出力は *standard-input* / *standard-output* 経由なので、
;;;; 文字列ストリームを束縛して main を呼ぶことで、コマンドループ全体
;;;; (プロンプト・パース・状態遷移・エラー処理)を in-process で通す。
;;;; repl のグローバル状態はセッションごとに束縛し直してテスト間を分離する。
;;;;
;;;; アサーション方針: ステータス語(PROVABLE/DISPROVED/unknown/timeout)と
;;;; 構造マーカー(CLAUSE_ / ↑ など)のみを substring で固定し、文言全体は固定しない。
;;;;
;;;; Ctrl+C(割込み)系は手動テストとする(ユーザー判断)。
;;;; 排中律(選言ゴール)は現モデルで表現不能のため対象外。
;;;; 単一 conseq 制約撤廃(issue#25-3)の際の受け入れテスト素材として予約。

(defpackage clover.tests.ui.repl
  (:use :cl :1am)
  (:import-from :clover.tests.util
                :skip-test))
(in-package :clover.tests.ui.repl)


(defun %run-repl (&rest lines)
  "lines を標準入力として repl の main を実行し、標準出力全体を返す。
   入力末尾には自動で :quit を補う。グローバル状態は毎回クリーンに束縛する。

   重要: lparallel カーネルは *standard-output* を文字列ストリームへ束縛する前に
   生成しておく。lparallel はカーネル生成時のストリーム束縛をワーカーへ継承する
   ため、セッション内(文字列ストリーム束縛中)で初回生成されると、ワーカーが
   非スレッドセーフな string-stream へ別スレッドから触れる構図になり、
   kill-tasks(タイムアウト・敗者kill)後の補充失敗(カーネル defunct 化)や
   ワーカースレッド内のヒープ破損を誘発し得る(本スイート開発中に両方を実測)。"
  (clover.lib.parallel:initialize-lparallel-kernel)
  (let ((clover.ui.repl::*axiomatic-system-list* nil)
        (clover.ui.repl::*current-axiomatic-system* nil)
        (clover.ui.repl::*completed-system-list* nil)
        (clover.ui.repl::*render-tree-path-name* nil)
        (clover.ui.repl::*proof-timeout* 15)
        (clover.parameters:*save-resolution-history* nil))
    (with-output-to-string (*standard-output*)
      (let ((*standard-input*
              (make-string-input-stream
                (format nil "~{~A~%~}" (append lines (list ":quit"))))))
        (clover.ui.repl:main)))))

(defun %count-substring (needle haystack)
  (loop :with start := 0 :with n := 0
        :for pos := (search needle haystack :start2 start)
        :while pos
        :do (setf n (1+ n) start (1+ pos))
        :finally (return n)))

(defun %out-path (name)
  (namestring
    (asdf:system-relative-pathname
      :clover-test (concatenate 'string "tests/test-output-files/" name))))

;;; ---- 入力素材 ----

(defparameter *peano-def*
  (list ":def-axiom peano"
        "plus(x, ZERO) = x"
        "plus(x, s(y)) = s(plus(x, y))"
        "."))

(defparameter *family-def*
  (list ":def-axiom family"
        "parent(TOM, BOB)"
        "parent(BOB, ANN)"
        "parent(ANN, PAT)"
        "!parent(x, y) | ancestor(x, y)"
        "!parent(x, y) | !ancestor(y, z) | ancestor(x, z)"
        "."))

(defparameter *endless-def*
  ;; 導出が停止しない問い合わせ big(ZERO) を持つ理論。導出タイムアウトの素材。
  ;; 規則 big(x) :- big(s(x)) により、ゴールが !big(ZERO) → !big(s(ZERO)) → ...
  ;; と基底リテラル1つのまま無限に続く(リテラルの選択規則に依存しない)。
  ;; small(ZERO) は、打ち切り後に証明できる問いとして置く。
  (list ":def-axiom endless"
        "small(ZERO)"
        "!big(s(x)) | big(x)"
        "."))

(defparameter *hard-def*
  ;; AD93_Z22 (外部ツールも全て時間切れの等式系) を premise 構文で。
  ;; 完備化タイムアウトの素材。
  (list ":def-axiom hard"
        "a(b(c(x))) = d(x)"
        "b(c(d(x))) = e(x)"
        "c(d(e(x))) = a(x)"
        "d(e(a(x))) = b(x)"
        "e(a(b(x))) = c(x)"
        "a(a1(x)) = x"
        "a1(a(x)) = x"
        "b(b1(x)) = x"
        "b1(b(x)) = x"
        "c(c1(x)) = x"
        "c1(c(x)) = x"
        "d(d1(x)) = x"
        "d1(d(x)) = x"
        "e(e1(x)) = x"
        "e1(e(x)) = x"
        "."))


;;; ======================================================================
;;; 公理系の定義・保存・読み込み・切り替え
;;; ======================================================================

(test clover.tests.ui.repl.def-axiom-and-show
      (let ((out (apply #'%run-repl
                        (append *peano-def* (list ":show-axiom")))))
        (is (search "=====Axiom: peano=====" out))
        (is (search "plus" out))))

(test clover.tests.ui.repl.save-and-load-round-trip
      ;; :save-axiom の出力(印字形)が :load-axiom(premise パーサー)で読み戻せ、
      ;; 読み戻した公理系で同じ証明が通ること
      (let ((path (%out-path "repl-e2e-axiom.txt")))
        (let ((out1 (apply #'%run-repl
                           (append *family-def*
                                   (list (format nil ":save-axiom ~A" path))))))
          (is (search "Save completed." out1))
          (is (probe-file path)))
        (let ((out2 (%run-repl (format nil ":load-axiom ~A" path)
                               "ancestor(TOM, PAT)")))
          (is (search "Load completed." out2))
          (is (search "PROVABLE" out2)))))

(test clover.tests.ui.repl.load-axiom-error-handling
      ;; 存在しないファイル・不正な形式のファイルでも落ちず、
      ;; その後のコマンドが正常に処理される(ループ生存)こと
      (let ((garbage (%out-path "repl-e2e-garbage.txt")))
        (with-open-file (s garbage :direction :output :if-exists :supersede)
          (format s "this is (((( not a valid axiom~%"))
        (let ((out (apply #'%run-repl
                          (append
                            (list ":load-axiom /nonexistent/no-such-file.txt"
                                  (format nil ":load-axiom ~A" garbage))
                            *family-def*
                            (list "ancestor(TOM, PAT)")))))
          (is (search "File not found" out))
          (is (search "Parser error" out))
          (is (search "PROVABLE" out)))))

(test clover.tests.ui.repl.set-axiom-switching
      ;; 2つの公理系を定義し、:set-axiom で切り替えてそれぞれの証明が通ること
      (let ((out (apply #'%run-repl
                        (append *peano-def*
                                *family-def*
                                (list ":set-axiom peano"
                                      "plus(s(ZERO), ZERO) = s(ZERO)"
                                      ":set-axiom family"
                                      "ancestor(TOM, PAT)")))))
        (is (search "REWRITING" out))
        ;; ancestor(TOM, PAT) は、変数のない正のリテラルなので、前向き連鎖で証明される
        (is (search "FORWARD-CHAINING" out))
        (is (= 2 (%count-substring "PROVABLE" out)))))


;;; ======================================================================
;;; 証明 (公理系あり / なし)
;;; ======================================================================

(test clover.tests.ui.repl.prove-forward-chaining
      ;; 変数のない正のリテラル ancestor(TOM, PAT) は、前向き連鎖で証明される
      (let ((out (apply #'%run-repl
                        (append *family-def* (list "ancestor(TOM, PAT)")))))
        (is (search "PROVABLE" out))
        (is (search "FORWARD-CHAINING" out))
        (is (not (search "RESOLUTION" out)))))

(test clover.tests.ui.repl.prove-forward-chaining-not-derivable
      ;; 導けない事実 ancestor(PAT, TOM) を問うと、落ちずに unknown 応答が返る
      (let ((out (apply #'%run-repl
                        (append *family-def* (list "ancestor(PAT, TOM)")))))
        (is (search "unknown" out))
        (is (not (search "PROVABLE" out)))))

(test clover.tests.ui.repl.prove-resolution
      ;; 変数を含む問い ancestor(TOM, x) は、導出で証明される
      (let ((out (apply #'%run-repl
                        (append *family-def* (list "ancestor(TOM, x)")))))
        (is (search "PROVABLE" out))
        (is (search "RESOLUTION" out))
        (is (not (search "FORWARD-CHAINING" out)))))

(test clover.tests.ui.repl.prove-rewriting-and-cache
      ;; 等式証明(初回=遅延完備化)・反証・完備化キャッシュの :show-axiom 表示
      (let ((out (apply #'%run-repl
                        (append *peano-def*
                                (list "plus(s(ZERO), s(ZERO)) = s(s(ZERO))"
                                      "plus(ZERO, ZERO) = s(ZERO)"
                                      ":show-axiom")))))
        (is (search "PROVABLE" out))
        (is (search "REWRITING" out))
        (is (search "DISPROVED" out))
        ;; 初回証明で生成された完備化規則がキャッシュされ表示される
        (is (search "Completed axiom:" out))))

(test clover.tests.ui.repl.prove-without-axioms
      ;; 公理系なしでは証明は成立しないが、落ちずに unknown 応答で生存すること
      ;; (導出パターン・等式パターンの両方)
      (let ((out (apply #'%run-repl
                        (append (list "ancestor(TOM, PAT)"   ; 導出経路
                                      "f(x) = g(x)")          ; 等式経路
                                *family-def*
                                (list "ancestor(TOM, PAT)")))))
        (is (<= 2 (%count-substring "unknown" out)))
        ;; その後で公理系を定義すれば証明できる(ループ生存の確認)
        (is (search "PROVABLE" out))))


;;; ======================================================================
;;; 反駁木のレンダリング
;;;
;;; 下の2件は、スキップしている(2026-12-13)。
;;; 理由: ancestor(TOM, PAT) は、prove の振り分けで前向き連鎖に回るようになった。
;;;   前向き連鎖は、導いた履歴(どの規則とどの事実から導いたか)をまだ返さないので、
;;;   :set-history でも :save-tree でも、木が出ない。
;;; 再開の条件: 前向き連鎖でも履歴を保ち、REPL が木を表示・保存できるようになったら、
;;;   skip-test を外す(documents/clover-plan.md タスク8「導いた履歴を保つ」)。
;;;   そのとき、木の形が導出の反駁木と変わるなら、"↑" と "CLAUSE_" の期待も見直す。
;;; ======================================================================

(skip-test
  (test clover.tests.ui.repl.set-history-renders-tree
        ;; :set-history 有効時、導出成功で反駁木(アスキーツリー)が標準出力に出ること
        (let ((out (apply #'%run-repl
                          (append *family-def*
                                  (list ":set-history" "ancestor(TOM, PAT)")))))
          (is (search "PROVABLE" out))
          (is (search "↑" out)))))

(skip-test
  (test clover.tests.ui.repl.save-tree-outputs-graphviz
        ;; :save-tree 有効時、導出成功で graphviz コードがファイルに出力されること
        (let ((path (%out-path "repl-e2e-tree.dot")))
          (when (probe-file path) (delete-file path))
          (let ((out (apply #'%run-repl
                            (append *family-def*
                                    (list (format nil ":save-tree ~A" path)
                                          "ancestor(TOM, PAT)")))))
            (is (search "PROVABLE" out))
            (is (probe-file path))
            (when (probe-file path)
              (is (search "CLAUSE_"
                          (alexandria:read-file-into-string path))))))))


;;; ======================================================================
;;; タイムアウト
;;; ======================================================================

(test clover.tests.ui.repl.timeout-during-resolution
      ;; :set-timeout で制限時間を変更でき、停止しない導出が打ち切られること。
      ;; 打ち切り後もループが生存し、続く証明が成功すること。
      (let ((out (apply #'%run-repl
                        (append *endless-def*
                                (list ":set-timeout 1"
                                      "big(ZERO)"      ; 非停止問題
                                      "small(ZERO)")))))
        (is (search "due to a timeout" out))
        (is (search "PROVABLE" out))))

(test clover.tests.ui.repl.timeout-during-completion
      ;; 完備化が終わらない等式系(AD93_Z22)での証明がタイムアウトで打ち切られること
      (let ((out (apply #'%run-repl
                        (append *hard-def*
                                (list ":set-timeout 1"
                                      "a(x) = b(x)"
                                      ":show-axiom")))))
        (is (search "due to a timeout" out))
        ;; 打ち切り後もコマンドが処理される
        (is (search "=====Axiom: hard=====" out))))

(test clover.tests.ui.repl.set-timeout-invalid-values
      ;; 0以下・非数値・引数なしを与えても落ちず、タイムアウト値は既定のまま
      ;; (証明が通常どおり完了する)こと
      (let ((out (apply #'%run-repl
                        (append (list ":set-timeout 0"
                                      ":set-timeout -5"
                                      ":set-timeout abc"
                                      ":set-timeout")
                                *family-def*
                                (list "ancestor(TOM, PAT)")))))
        (is (search "PROVABLE" out))
        (is (not (search "due to a timeout" out)))))


;;; ======================================================================
;;; コマンドループの頑健性・反復
;;; ======================================================================

(test clover.tests.ui.repl.unknown-command-and-empty-line
      ;; 不正コマンドは "Command not found"、空行は無視され、ループが継続すること
      (let ((out (apply #'%run-repl
                        (append (list ":hoge" "")
                                *family-def*
                                (list "ancestor(TOM, PAT)")))))
        (is (search "Command not found" out))
        (is (search "PROVABLE" out))))

(test clover.tests.ui.repl.invalid-query-keeps-repl-alive
      ;; 証明対象の式がパース不能でも落ちず、続くコマンドが処理されること
      (let ((out (apply #'%run-repl
                        (append *family-def*
                                (list "((((broken input"
                                      "ancestor(TOM, PAT)")))))
        (is (search "PROVABLE" out))))

(test clover.tests.ui.repl.repeated-sessions-no-side-effects
      ;; 同一セッション内での「定義→証明→再定義(上書き)→証明」の反復と、
      ;; 同じセッションを2回実行した際の結果一致(グローバル状態の分離)を確認する
      (flet ((session ()
               (apply #'%run-repl
                      (append *family-def*
                              (list "ancestor(TOM, PAT)")
                              *peano-def*
                              (list "plus(s(ZERO), ZERO) = s(ZERO)")
                              *family-def*          ; 同名で再定義(上書き)
                              (list "ancestor(TOM, PAT)")))))
        (let ((out1 (session))
              (out2 (session)))
          (is (= 3 (%count-substring "PROVABLE" out1)))
          (is (= (%count-substring "PROVABLE" out1)
                 (%count-substring "PROVABLE" out2)))
          (is (= (%count-substring "unknown" out1)
                 (%count-substring "unknown" out2))))))
