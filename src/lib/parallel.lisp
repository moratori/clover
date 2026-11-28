(defpackage clover.lib.parallel
  (:use :cl)
  (:import-from
    :bordeaux-threads
    :thread-alive-p
    )
  (:export
    :initialize-lparallel-kernel
    :psome/kill
    ))
(in-package :clover.lib.parallel)


(let (cached)
  (defun get-number-of-processors ()
    (if cached cached
        (let ((num
                (handler-case
                    (cpus:get-number-of-processors)
                  (error (c) 1))))
          (setf cached num)))))


(defparameter +lost-worker-warning-substring+ "Replacing lost or dead worker"
  "lparallel が破棄されたワーカーを補充する際に出す警告メッセージ
   (src/kernel/core.lisp の `(warn \"lparallel: Replacing lost or dead worker.\")`) の判定用部分文字列。")

(defun %muffle-lost-worker-warning (condition)
  "上記の『ワーカー補充』警告だけを抑制する。`psome/kill' は kill-tasks で非勝者ワーカーを
   故意に破棄するため、その補充に伴う本警告は想定内のノイズである。メッセージが一致しない
   警告には何もせず通過させる(=他の警告や『Worker replacement failed』等は従来どおり出る)。"
  (when (search +lost-worker-warning-substring+ (princ-to-string condition))
    (muffle-warning condition)))

(defun %worker-debugger-hook (condition hook)
  (declare (ignore hook))
  ;; 推奨B(バックストップ): ワーカースレッドでデバッガに入ると、SBCL では
  ;; 非フォアグラウンドのため RELEASE-FOREGROUND 待ちで永久ブロックし、
  ;; プロセス全体が固まる(再現実験で全ハングがこの型と確認済み)。
  ;; デバッガには入らず、記録して当該ワーカーだけを abort する(lparallel が補充する)。
  (ignore-errors
    (format *error-output*
            "~&clover: aborting worker on unhandled condition: ~A~%" condition)
    (force-output *error-output*))
  (abort))

(defun %worker-context (worker-loop)
  ;; (既存の muffle に加えて) *debugger-hook* をワーカーループ全体に張る。
  ;; タスク内のエラーは :bindings の *debug-tasks-p* nil により transfer-error で
  ;; 提出側スレッドへ送られるため、本フックが発火するのはタスク外
  ;; (ワーカーループ機構・補充ハンドシェイク等)の異常のみ。
  (handler-bind ((warning #'%muffle-lost-worker-warning))
    (let ((*debugger-hook* #'%worker-debugger-hook))
      (funcall worker-loop))))

(defun %kernel-healthy-p (kernel)
  ;; 推奨D: カーネルが使用可能かの判定。
  ;;  (1) end-kernel 済みでない(alivep は end-kernel でのみ nil になる)
  ;;  (2) 全ワーカースレッドが生存している
  ;; (2) が必要な理由: kill-tasks 後のワーカー補充失敗(defunct)を lparallel は
  ;; warn するだけでカーネルに検出可能なマークを残さない(replace-worker の
  ;; :abort 節)。lparallel 内部シンボルへの依存は本関数に閉じ込める。
  (and (lparallel.kernel::alivep kernel)
       (every (lambda (worker)
                (let ((thread (lparallel.kernel::thread worker)))
                  (and thread (thread-alive-p thread))))
              (lparallel.kernel::workers kernel))))

(defun initialize-lparallel-kernel ()
  ;; 既存カーネルが不健全(ワーカー欠損の蓄積/終了済み)なら畳んで作り直す。
  ;; 後始末は必ず :wait nil で行うこと(推奨C)。:wait t は壊れたワーカーとの
  ;; join で高率にハングする(再現実験 OUT-CHURN 群 6/8)。
  (let ((kernel lparallel:*kernel*))
    (when (and kernel (not (%kernel-healthy-p kernel)))
      (warn "clover: unhealthy lparallel kernel detected; recreating.")
      (ignore-errors (lparallel:end-kernel :wait nil))
      (setf lparallel:*kernel* nil)))
  (unless lparallel:*kernel*
    (let ((cpu-number (get-number-of-processors))
          ;; 推奨A: ワーカーの出力先は「カーネル生成時点の実ストリーム」に固定する。
          ;; 既定の :bindings は生成時の *standard-output* を継承するため、
          ;; 文字列ストリーム束縛中に生成されると、ワーカーが非スレッドセーフな
          ;; string-stream へ別スレッドから触る構図になる(破損の増幅要因)。
          (worker-output *error-output*))
      (setf lparallel:*kernel*
            (lparallel:make-kernel
              (if (>= 1 cpu-number) 1 (1- cpu-number))
              :context #'%worker-context
              ;; 推奨B(本命): タスク内の未処理エラーでワーカーがデバッガに
              ;; 入らないようにする(lparallel 既定は t = デバッガ進入)。
              ;; エラーは transfer-error として提出側スレッドへ送られる。
              ;; グローバルは変更せず、ワーカーにのみ束縛する。
              :bindings `((*standard-output* . ,worker-output)
                          (*error-output*    . ,worker-output)
                          (lparallel:*debug-tasks-p* . nil)))))))


(defun psome/kill (predicate &rest sequences)
  "`lparallel.cognate:psome' の派生版。最初に非 nil を返したタスク(勝者)が出ると psome は
   短絡して返るが、既に走り出している非勝者タスクはそのまま走り続ける
   (psome 内部の打ち切りは『まだ開始していない』タスクしか止められないため)。
   本関数は psome に渡す各タスクへ専用のタスクカテゴリを付与し、psome から戻った後に
   そのカテゴリで実行中のタスクを `kill-tasks' で強制終了して非勝者を直ちに止める。
   これにより『勝者確定後も走り続ける敗者が後続処理と CPU/メモリ帯域を奪い合う』のを防ぐ。
   completion に限らず『複数を並列に試し最初の成功で残りを止めたい』一般用途に使える。

   重要な前提と注意:
   - `kill-tasks' はワーカースレッドを `destroy-thread' で非同期に中断・再生成する強制
     キャンセルである。したがって predicate が表す処理は『副作用を持たず, 任意の地点で
     中断されても共有状態を壊さない(ロック非保持・大域変更なし)』ことが前提。
   - lparallel の `kill-tasks' は『例外的状況向け』とされるが, ここでは専用カテゴリによる
     狙い撃ち kill であり, 公式が想定する使い方の範囲。ABCL では kill-tasks 非対応。"
  (let ((category (cons :psome/kill nil)))   ; eql で一意に識別できるフレッシュなカテゴリ
    (unwind-protect
        (let ((lparallel:*task-category* category))
          (apply #'lparallel.cognate:psome predicate sequences))
      (lparallel:kill-tasks category)))) 
