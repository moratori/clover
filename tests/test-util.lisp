(defpackage clover.tests.util 
  (:use :cl :1am) 
  (:export :skip-test
           :resolution-clause-set
           :resolution-status))
(in-package :clover.tests.util)


(defmacro skip-test (test-form)
  "Wrap a (test NAME ...) form to skip it. The real test body is NOT emitted,
   so its assertions never run (safe even for non-terminating / WIP tests).
   A stub test is registered under the same NAME that only prints a skip
   notice at run time, keeping the skipped test visible in the suite output."
  (let ((name (second test-form)))
    `(test ,name
       (format t "~&[SKIPPED] ~A is skipped!! Please re-enable it at the appropriate time.~%"
               ,(string-downcase (symbol-name name))))))


;;; ----------------------------------------------------------------------
;;; 導出を、prove の振り分けを通さずに直接呼ぶ
;;;
;;; prove は、入力の形を見てエンジン(書き換え・前向き連鎖・導出)を選ぶ。
;;; 関数項のない Horn 節の前提に、変数のない正のリテラルを問うと、前向き連鎖が
;;; 選ばれ、導出は呼ばれない。導出そのものを試験するテストは、prove ではなく
;;; ここの関数を使う。
;;; prove を通した結合テストは、tests/src/prove.lisp と
;;; tests/src/forward-chaining.lisp にある。
;;; ----------------------------------------------------------------------

(defun resolution-clause-set (target premises)
  "prove の導出の分岐と同じ形の節集合を作る。
   target は証明したい式(肯定形。リテラルの連言として解釈される節)、
   premises は前提の節のリスト。
   target の各リテラルの符号を反転した節を :conseq とし、前提の節の前に置く。"
  (clover.types:clause-set
    (cons (clover.types:clause
            (mapcar #'clover.logical-predicates:flip-negation
                    (clover.types:clause.literals target))
            nil nil nil :conseq)
          premises)))

(defun resolution-status (target premises timeout-seconds)
  "target が premises から証明できるかを、導出だけで調べる。
   prove の導出の分岐と同じ手順(同じ節集合、同じ関数、同じ時間切れの扱い)で、
   エンジンの振り分けだけを通さない。timeout-seconds が nil なら無制限。
   戻り値は :proved / :unknown(探索が尽きて停止) / :timeout(制限時間内に停止せず)。"
  (handler-case
      (clover.lib.util:call-with-budget
        (clover.lib.util:make-deadline timeout-seconds)
        nil
        (lambda ()
          (values
            (clover.clover::%prove-clause-set
              (resolution-clause-set target premises)))))
    (sb-ext:timeout ()
      :timeout)))
