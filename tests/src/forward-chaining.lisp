;;;; clover.forward-chaining のテスト(前向き連鎖)
;;;; (documents/clover-plan.md タスク8「前向きの飽和を足す」)
;;;;
;;;; 前向き連鎖は、事実に規則を当てて新しい事実を導くことを、事実が増えなくなるまで
;;;; 繰り返す。得られる事実の全体は、入力の事実と規則から導ける事実のすべてと一致する。
;;;; そのため、ある事実がこの中になければ、その事実は「導けない」と言い切れる。
;;;;
;;;; 対象の関数(どれも export されていないので、二重コロンで参照する):
;;;;   (divide clause-set)
;;;;     節集合を、事実・規則・その他(ゴール節と空節)の3つに分ける。
;;;;   (fact-literal-to-hash-key literal)
;;;;     事実のリテラルを、equal のハッシュ表のキー (述語名 定数名 ...) に直す。
;;;;   (generate-new-fact rule table)
;;;;     規則の本体のリテラルをすべて、表の事実に当てる。当てられた束縛ごとに頭部を
;;;;     具体化し、表にまだない事実のリストを返す。表は書き換えない。
;;;;   (forward-chaining clause-set)
;;;;     事実が増えなくなるまで規則を当て、導いた事実を足した節集合を返す。
;;;;
;;;; 前提:
;;;;   入力の節集合は、clover.logical-predicates:can-forward-chaining-p が真であること
;;;;   (Horn 節だけ・関数項なし・頭部の変数がすべて本体に現れる)。
;;;;   この述語のテストは tests/src/logical-predicates.lisp にある。
;;;;
;;;; 期待値の書き方:
;;;;   事実は (述語名 定数名 ...) のリストで表し、集合として比べる。返る節の並び順と、
;;;;   同じ事実が何回現れるかは、仕様に含めない。
;;;;
;;;; 乱数問題:
;;;;   tests/resources/horn_random/problems.txt の 5,000 問題・13,876 問を使う。
;;;;   読み込みには tests/src/resolution-false-unknown.lisp の関数を使うので、
;;;;   clover-test.asd では、このファイルをそのファイルより後に並べること。
;;;;
;;;; prove を通した結合テスト(このファイルの最後の節):
;;;;   prove は、前提が上の「前提」を満たし、target のリテラルがどれも「変数も
;;;;   関数項も含まない正のリテラル」のとき、前向き連鎖を選ぶ。その振り分けを
;;;;   通して、正しい答えが返ることを確かめる。振り分けの条件そのもののテストは
;;;;   tests/src/prove.lisp にある。

(defpackage clover.tests.forward-chaining
  (:use :cl
        :clover.types
        :clover.logical-predicates
        :1am)
  (:import-from :clover.equality
                :literal=
                :clause=
                :clause-set=)
  (:import-from :clover.clover
                :prove)
  (:import-from :clover.tests.util
                :resolution-status))
(in-package :clover.tests.forward-chaining)


;;; ======================================================================
;;; 共通の道具
;;; ======================================================================

(defun %neg (predicate &rest args)
  (literal t predicate args))

(defun %pos (predicate &rest args)
  (literal nil predicate args))

(defun %atom (predicate &rest constant-names)
  "変数を含まない正のリテラル。"
  (literal nil predicate (mapcar #'constant constant-names)))

(defun %fact (predicate &rest constant-names)
  "事実(変数を含まない正のリテラル1つだけの節)。"
  (clause (list (apply #'%atom predicate constant-names))))

(defun %key (literal)
  "リテラルを (述語名 定数名 ...) にする。期待値との比較に使う。"
  (cons (literal.predicate literal)
        (mapcar #'constant.value (literal.args literal))))

(defun %same-set-p (expected actual)
  (and (subsetp expected actual :test #'equal)
       (subsetp actual expected :test #'equal)))

(defun %same-clauses-p (expected actual)
  "節のリストどうしを、並び順によらずに比べる。"
  (and (= (length expected) (length actual))
       (clause-set= (clause-set expected) (clause-set actual))))

(defun %fact-keys (clause-set)
  "節集合に含まれる事実を、(述語名 定数名 ...) の集合にして返す。"
  (remove-duplicates
    (loop :for each :in (clause-set.clauses clause-set)
          :when (fact-clause-p each)
          :collect (%key (first (clause.literals each))))
    :test #'equal))

(defun %facts-of (predicate clause-set)
  "節集合に含まれる、述語 predicate の事実の引数リストの集合を返す。"
  (loop :for key :in (%fact-keys clause-set)
        :when (eq predicate (first key))
        :collect (rest key)))

(defun %saturate (clauses)
  "節のリストに前向き連鎖を行う。入力が前提を満たすことを、ここで確かめる。"
  (let ((input (clause-set clauses)))
    (assert (can-forward-chaining-p input) ()
            "test input must satisfy can-forward-chaining-p")
    (clover.forward-chaining::forward-chaining input)))

(defun %derived-p (result predicate &rest constant-names)
  (and (member (cons predicate constant-names) (%fact-keys result) :test #'equal)
       t))

(defun %table (&rest literals)
  "generate-new-fact に渡す事実の表を作る。"
  (let ((table (make-hash-table :test #'equal)))
    (dolist (each literals table)
      (setf (gethash (clover.forward-chaining::fact-literal-to-hash-key each) table)
            each))))

(defun %new-facts (rule table)
  "generate-new-fact の結果を、(述語名 定数名 ...) の集合にして返す。"
  (remove-duplicates
    (mapcar #'%key (clover.forward-chaining::generate-new-fact rule table))
    :test #'equal))


;;; ======================================================================
;;; divide: 節集合を、事実・規則・その他に分ける
;;; ======================================================================

(test clover.tests.forward-chaining.divide.three-groups
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (fact1 (%fact 'edge 'A 'B))
             (fact2 (%fact 'edge 'B 'C))
             ;; !edge(x,y) | reach(x,y)
             (rule1 (clause (list (%neg 'edge x y) (%pos 'reach x y))))
             ;; !reach(x,y) | !edge(y,z) | reach(x,z)
             (rule2 (clause (list (%neg 'reach x y) (%neg 'edge y z) (%pos 'reach x z))))
             ;; !reach(A,x)
             (goal1 (clause (list (%neg 'reach (constant 'A) x))))
             ;; !reach(x,y) | !edge(y,x)
             (goal2 (clause (list (%neg 'reach x y) (%neg 'edge y x)))))
        (multiple-value-bind (facts rules others)
            (clover.forward-chaining::divide
              (clause-set (list fact1 rule1 goal1 fact2 rule2 goal2)))
          (is (%same-clauses-p (list fact1 fact2) facts))
          (is (%same-clauses-p (list rule1 rule2) rules))
          (is (%same-clauses-p (list goal1 goal2) others)))))

(test clover.tests.forward-chaining.divide.ground-clauses
      ;; 変数を含まない節でも、形で分ける。事実になるのは、正のリテラル1つだけの節。
      (let* ((a (constant 'A))
             (fact (%fact 'q 'A))
             ;; !q(A) | p(A)
             (ground-rule (clause (list (%neg 'q a) (%pos 'p a))))
             ;; !p(A)
             (ground-goal (clause (list (%neg 'p a))))
             ;; !p(A) | !q(A)
             (ground-goal2 (clause (list (%neg 'p a) (%neg 'q a)))))
        (multiple-value-bind (facts rules others)
            (clover.forward-chaining::divide
              (clause-set (list ground-goal ground-rule fact ground-goal2)))
          (is (%same-clauses-p (list fact) facts))
          (is (%same-clauses-p (list ground-rule) rules))
          (is (%same-clauses-p (list ground-goal ground-goal2) others)))))

(test clover.tests.forward-chaining.divide.head-position
      ;; 規則は、頭部(正のリテラル)がどこにあっても規則に分けられる。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             ;; p(x) | !q(x)
             (head-first  (clause (list (%pos 'p x) (%neg 'q x))))
             ;; !q(x) | p(x,y) | !r(y)
             (head-middle (clause (list (%neg 'q x) (%pos 'p x y) (%neg 'r y))))
             ;; !q(x) | !r(x) | p(x)
             (head-last   (clause (list (%neg 'q x) (%neg 'r x) (%pos 'p x)))))
        (multiple-value-bind (facts rules others)
            (clover.forward-chaining::divide
              (clause-set (list head-first head-middle head-last)))
          (is (null facts))
          (is (%same-clauses-p (list head-first head-middle head-last) rules))
          (is (null others)))))

(test clover.tests.forward-chaining.divide.zero-arity
      ;; 引数のない述語: p は事実、!p | q は規則、!q はゴール節。
      (let ((fact (clause (list (%pos 'p))))
            (rule (clause (list (%neg 'p) (%pos 'q))))
            (goal (clause (list (%neg 'q)))))
        (multiple-value-bind (facts rules others)
            (clover.forward-chaining::divide (clause-set (list rule goal fact)))
          (is (%same-clauses-p (list fact) facts))
          (is (%same-clauses-p (list rule) rules))
          (is (%same-clauses-p (list goal) others)))))

(test clover.tests.forward-chaining.divide.empty
      ;; 空の節集合は、3つとも空。
      (multiple-value-bind (facts rules others)
          (clover.forward-chaining::divide (clause-set nil))
        (is (null facts))
        (is (null rules))
        (is (null others)))
      ;; 空節は、その他に入る。
      (multiple-value-bind (facts rules others)
          (clover.forward-chaining::divide (clause-set (list (clause nil))))
        (is (null facts))
        (is (null rules))
        (is (= 1 (length others)))
        (is (null-clause-p (first others)))))

(test clover.tests.forward-chaining.divide.clause-type-is-irrelevant
      ;; 分け方は節の形だけで決まり、節の種別には依らない。分けた節の種別は保たれる。
      (let* ((x (vterm 'x))
             ;; 問いが否定リテラルのとき、prove が作る :conseq の節は事実の形になる
             (conseq-fact (clause (list (%atom 'p 'A)) nil nil nil :conseq))
             ;; 問いが肯定リテラルのとき、:conseq の節はゴール節の形になる
             (conseq-goal (clause (list (%neg 'q x)) nil nil nil :conseq))
             (rule        (clause (list (%neg 'p x) (%pos 'q x)))))
        (multiple-value-bind (facts rules others)
            (clover.forward-chaining::divide (clause-set (list conseq-goal rule conseq-fact)))
          (is (%same-clauses-p (list conseq-fact) facts))
          (is (eq :conseq (clause.clause-type (first facts))))
          (is (%same-clauses-p (list rule) rules))
          (is (%same-clauses-p (list conseq-goal) others))
          (is (eq :conseq (clause.clause-type (first others)))))))

(test clover.tests.forward-chaining.divide.is-a-partition
      ;; どの節も、3つのうちちょうど1つに入る(数が合い、取りこぼしも重複もない)。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (clauses (list (%fact 'q 'A)
                            (%fact 'q 'B)
                            (%fact 'r 'A 'B)
                            (clause (list (%neg 'q x) (%pos 'p x)))
                            (clause (list (%neg 'r x y) (%neg 'q y) (%pos 's x y)))
                            (clause (list (%neg 's x x)))
                            (clause (list (%neg 'p (constant 'A))))
                            (clause nil))))
        (multiple-value-bind (facts rules others)
            (clover.forward-chaining::divide (clause-set clauses))
          (is (= 3 (length facts)))
          (is (= 2 (length rules)))
          (is (= 3 (length others)))
          (is (%same-clauses-p clauses (append facts rules others)))
          (is (every #'fact-clause-p facts))
          (is (notany #'fact-clause-p (append rules others))))))


;;; ======================================================================
;;; fact-literal-to-hash-key: 事実のリテラルを、ハッシュ表のキーにする
;;; ======================================================================

(test clover.tests.forward-chaining.fact-literal-to-hash-key.shape
      ;; キーは (述語名 定数名 ...) のリスト。
      (is (equal '(login VENDORACCT VPNGW)
                 (clover.forward-chaining::fact-literal-to-hash-key
                   (%atom 'login 'VENDORACCT 'VPNGW))))
      (is (equal '(on VPNGW)
                 (clover.forward-chaining::fact-literal-to-hash-key (%atom 'on 'VPNGW))))
      ;; 引数のない述語は、述語名だけ。
      (is (equal '(p)
                 (clover.forward-chaining::fact-literal-to-hash-key (%atom 'p)))))

(test clover.tests.forward-chaining.fact-literal-to-hash-key.same-fact-same-key
      (flet ((key (literal)
               (clover.forward-chaining::fact-literal-to-hash-key literal)))
        ;; 別々に作った同じ内容のリテラルは、equal なキーになる。
        (is (equal (key (%atom 'login 'A 'B)) (key (%atom 'login 'A 'B))))
        ;; 述語名が違う
        (is (not (equal (key (%atom 'login 'A 'B)) (key (%atom 'net 'A 'B)))))
        ;; 引数が違う
        (is (not (equal (key (%atom 'login 'A 'B)) (key (%atom 'login 'A 'C)))))
        ;; 引数の順が違う
        (is (not (equal (key (%atom 'login 'A 'B)) (key (%atom 'login 'B 'A)))))
        ;; 引数の数が違う
        (is (not (equal (key (%atom 'p 'A)) (key (%atom 'p 'A 'A)))))
        (is (not (equal (key (%atom 'p)) (key (%atom 'p 'A)))))
        ;; 述語名と定数名が入れ替わっただけのものは、別のキー: p(Q) と q(P)
        (is (not (equal (key (%atom 'p 'Q)) (key (%atom 'q 'P)))))))

(test clover.tests.forward-chaining.fact-literal-to-hash-key.agrees-with-literal=
      ;; 正のリテラルどうしでは、「キーが equal」と「literal= が真」が一致する。
      (let ((literals (list (%atom 'p)
                            (%atom 'p 'A)
                            (%atom 'p 'B)
                            (%atom 'q 'A)
                            (%atom 'p 'A 'B)
                            (%atom 'p 'B 'A)
                            (%atom 'q 'A 'B)
                            (%atom 'p 'A 'B 'C)
                            (%atom 'p 'A 'B 'D))))
        (dolist (l1 literals)
          (dolist (l2 (append literals (list (%atom 'p 'A 'B))))
            (is (eq (and (literal= l1 l2) t)
                    (equal (clover.forward-chaining::fact-literal-to-hash-key l1)
                           (clover.forward-chaining::fact-literal-to-hash-key l2))))))))

(test clover.tests.forward-chaining.fact-literal-to-hash-key.usable-as-hash-key
      ;; equal のハッシュ表に入れ、同じ内容の別のリテラルで引ける。
      ;; 引数が多く、最後の引数だけが違う事実どうしも区別される。
      (let ((table (make-hash-table :test #'equal)))
        (flet ((key (literal)
                 (clover.forward-chaining::fact-literal-to-hash-key literal)))
          (setf (gethash (key (%atom 'login 'A 'B)) table) :first)
          (setf (gethash (key (%atom 's 'X1 'X2 'X3 'X4 'A)) table) :second)
          (is (eq :first  (gethash (key (%atom 'login 'A 'B)) table)))
          (is (eq :second (gethash (key (%atom 's 'X1 'X2 'X3 'X4 'A)) table)))
          (is (null (gethash (key (%atom 'login 'B 'A)) table)))
          (is (null (gethash (key (%atom 's 'X1 'X2 'X3 'X4 'B)) table)))
          ;; 同じ事実を入れ直しても、件数は増えない。
          (setf (gethash (key (%atom 'login 'A 'B)) table) :again)
          (is (= 2 (hash-table-count table))))))

(test clover.tests.forward-chaining.fact-literal-to-hash-key.sign-is-not-in-key
      ;; 符号はキーに含めない。表に入れるのは正のリテラルだけで、規則の本体の
      ;; (負の)リテラルに対応する事実を、符号を反転せずに引けるようにするため。
      (is (equal (clover.forward-chaining::fact-literal-to-hash-key
                   (literal nil 'on (list (constant 'VPNGW))))
                 (clover.forward-chaining::fact-literal-to-hash-key
                   (literal t 'on (list (constant 'VPNGW)))))))

(test clover.tests.forward-chaining.fact-literal-to-hash-key.rejects-non-constant
      ;; 事実は変数も関数項も含まない。引数が定数でないリテラルを渡すと、エラーになる
      ;; (前提が崩れたことに、すぐ気づけるようにするため)。
      (signals error
        (clover.forward-chaining::fact-literal-to-hash-key
          (%pos 'p (vterm 'x))))
      (signals error
        (clover.forward-chaining::fact-literal-to-hash-key
          (%pos 'p (constant 'A) (vterm 'x))))
      (signals error
        (clover.forward-chaining::fact-literal-to-hash-key
          (%pos 'p (fterm 'f (list (constant 'A)))))))


;;; ======================================================================
;;; generate-new-fact: 1つの規則から、表にまだない事実を導く
;;; ======================================================================

(test clover.tests.forward-chaining.generate-new-fact.single-body-literal
      ;; !q(x) | p(x)
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%pos 'p x)))))
        ;; q(A), q(B) から p(A), p(B)
        (is (%same-set-p '((p A) (p B))
                         (%new-facts rule (%table (%atom 'q 'A) (%atom 'q 'B)))))
        ;; 本体に当てられる事実がなければ、空
        (is (null (%new-facts rule (%table (%atom 'r 'A)))))
        ;; 表が空でも、空
        (is (null (%new-facts rule (%table))))))

(test clover.tests.forward-chaining.generate-new-fact.returns-positive-ground-literals
      ;; 返るのは、正で、変数を含まないリテラルのリスト。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (rule (clause (list (%neg 'q x y) (%pos 'p y x))))
             (result (clover.forward-chaining::generate-new-fact
                       rule (%table (%atom 'q 'A 'B) (%atom 'q 'C 'D)))))
        (is (listp result))
        (is (every (lambda (each) (typep each 'literal)) result))
        (is (every #'positive-literal-p result))
        (is (every #'ground-p result))
        (is (%same-set-p '((p B A) (p D C)) (mapcar #'%key result)))))

(test clover.tests.forward-chaining.generate-new-fact.join-on-shared-variable
      ;; !reach(x,y) | !edge(y,z) | reach(x,z)
      ;; 本体の2つのリテラルは、共通の変数 y の値がそろう組だけに当たる。
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (rule (clause (list (%neg 'reach x y) (%neg 'edge y z) (%pos 'reach x z)))))
        ;; reach(A,B) と edge(B,C) はつながる。edge(C,D) は、reach(_,C) がないので使えない。
        (is (%same-set-p '((reach A C))
                         (%new-facts rule (%table (%atom 'reach 'A 'B)
                                                  (%atom 'edge 'B 'C)
                                                  (%atom 'edge 'C 'D)))))
        ;; つながる組が複数あれば、すべて導く。
        (is (%same-set-p '((reach A C) (reach A D) (reach E C) (reach E D))
                         (%new-facts rule (%table (%atom 'reach 'A 'B)
                                                  (%atom 'reach 'E 'B)
                                                  (%atom 'edge 'B 'C)
                                                  (%atom 'edge 'B 'D)))))
        ;; 片方のリテラルにしか当てられなければ、空。
        (is (null (%new-facts rule (%table (%atom 'reach 'A 'B) (%atom 'edge 'C 'D)))))
        (is (null (%new-facts rule (%table (%atom 'reach 'A 'B)))))
        (is (null (%new-facts rule (%table (%atom 'edge 'B 'C)))))))

(test clover.tests.forward-chaining.generate-new-fact.same-variable-across-literals
      ;; !q(x) | !r(x) | p(x) : x の値が、両方のリテラルで同じでなければならない。
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%neg 'r x) (%pos 'p x)))))
        (is (%same-set-p '((p B))
                         (%new-facts rule (%table (%atom 'q 'A) (%atom 'q 'B) (%atom 'r 'B)
                                                  (%atom 'r 'C)))))))

(test clover.tests.forward-chaining.generate-new-fact.repeated-variable-in-one-literal
      ;; !q(x,x) | p(x) : 同じ変数が1つのリテラルに2回現れる。
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x x) (%pos 'p x)))))
        (is (%same-set-p '((p A))
                         (%new-facts rule (%table (%atom 'q 'A 'A) (%atom 'q 'A 'B)
                                                  (%atom 'q 'B 'A)))))))

(test clover.tests.forward-chaining.generate-new-fact.constant-in-body
      ;; !login(a,VPNGW) | !owns(a) | on(VPNGW) : 本体に定数がある。
      (let* ((a (vterm 'a)) (vpngw (constant 'VPNGW))
             (rule (clause (list (%neg 'login a vpngw) (%neg 'owns a) (%pos 'on vpngw)))))
        (is (%same-set-p '((on VPNGW))
                         (%new-facts rule (%table (%atom 'login 'ACCT 'VPNGW)
                                                  (%atom 'owns 'ACCT)))))
        ;; 定数が合わない事実には当たらない。
        (is (null (%new-facts rule (%table (%atom 'login 'ACCT 'FILESRV)
                                           (%atom 'owns 'ACCT)))))))

(test clover.tests.forward-chaining.generate-new-fact.constant-in-head
      ;; !q(x) | p(x,A) : 頭部に定数がある。
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%pos 'p x (constant 'A))))))
        (is (%same-set-p '((p B A) (p C A))
                         (%new-facts rule (%table (%atom 'q 'B) (%atom 'q 'C)))))))

(test clover.tests.forward-chaining.generate-new-fact.ground-rule
      ;; !q(A) | p(B) : 変数を含まない規則。
      (let ((rule (clause (list (%neg 'q (constant 'A)) (%pos 'p (constant 'B))))))
        (is (%same-set-p '((p B)) (%new-facts rule (%table (%atom 'q 'A)))))
        (is (null (%new-facts rule (%table (%atom 'q 'B)))))))

(test clover.tests.forward-chaining.generate-new-fact.zero-arity
      ;; !p | !q | r : 引数のない述語。
      (let ((rule (clause (list (%neg 'p) (%neg 'q) (%pos 'r)))))
        (is (%same-set-p '((r)) (%new-facts rule (%table (%atom 'p) (%atom 'q)))))
        (is (null (%new-facts rule (%table (%atom 'p)))))))

(test clover.tests.forward-chaining.generate-new-fact.arity-must-agree
      ;; 述語名が同じでも、引数の数が違う事実には当たらない。
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%pos 'p x)))))
        (is (null (%new-facts rule (%table (%atom 'q 'A 'B)))))
        (is (%same-set-p '((p A))
                         (%new-facts rule (%table (%atom 'q 'A 'B) (%atom 'q 'A)))))))

(test clover.tests.forward-chaining.generate-new-fact.excludes-known-facts
      ;; すでに表にある事実は返さない。
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%pos 'p x)))))
        ;; p(A) は表にあるので、p(B) だけ
        (is (%same-set-p '((p B))
                         (%new-facts rule (%table (%atom 'q 'A) (%atom 'q 'B) (%atom 'p 'A)))))
        ;; 導ける事実がすべて表にあれば、空
        (is (null (%new-facts rule (%table (%atom 'q 'A) (%atom 'q 'B)
                                           (%atom 'p 'A) (%atom 'p 'B)))))))

(test clover.tests.forward-chaining.generate-new-fact.keeps-searching-after-known-fact
      ;; 導いた事実が表にあっても、そこで探すのをやめない。ほかの当て方で導ける
      ;; 新しい事実を、取りこぼさない。表をたどる順に依らないよう、表にある事実を
      ;; 1つずつ替えて確かめる。
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%pos 'p x))))
             (names '(A B C D E)))
        (dolist (known names)
          (is (%same-set-p
                (loop :for name :in names
                      :unless (eq name known)
                      :collect (list 'p name))
                (%new-facts rule
                            (apply #'%table
                                   (%atom 'p known)
                                   (mapcar (lambda (name) (%atom 'q name)) names))))))))

(test clover.tests.forward-chaining.generate-new-fact.one-step-only
      ;; 1回の呼び出しで使うのは、表にある事実だけ。この呼び出しで導いた事実を、
      ;; 同じ呼び出しの中でもう一度本体に当てることはしない。
      ;; !p(x) | !e(x,y) | p(y) と p(A), e(A,B), e(B,C) から導くのは p(B) だけ
      ;; (p(C) は、p(B) を表に足した後の呼び出しで導かれる)。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (rule (clause (list (%neg 'p x) (%neg 'e x y) (%pos 'p y)))))
        (is (%same-set-p '((p B))
                         (%new-facts rule (%table (%atom 'p 'A) (%atom 'e 'A 'B)
                                                  (%atom 'e 'B 'C)))))
        (is (%same-set-p '((p C))
                         (%new-facts rule (%table (%atom 'p 'A) (%atom 'p 'B)
                                                  (%atom 'e 'A 'B) (%atom 'e 'B 'C)))))))

(test clover.tests.forward-chaining.generate-new-fact.same-fact-by-several-bindings
      ;; 別々の当て方が同じ事実を導く場合も、その事実が導かれる。
      ;; !q(x) | p(A) と q(B), q(C) : どちらの当て方でも p(A)
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%pos 'p (constant 'A))))))
        (is (%same-set-p '((p A))
                         (%new-facts rule (%table (%atom 'q 'B) (%atom 'q 'C)))))))

(test clover.tests.forward-chaining.generate-new-fact.literal-order-is-irrelevant
      ;; 頭部の位置と、本体のリテラルの並び順を変えても、導かれる事実は同じ。
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (head  (%pos 'reach x z))
             (body1 (%neg 'reach x y))
             (body2 (%neg 'edge y z))
             (facts (list (%atom 'reach 'A 'B) (%atom 'reach 'B 'C)
                          (%atom 'edge 'B 'C) (%atom 'edge 'C 'D)))
             (expected '((reach A C) (reach B D))))
        (dolist (literals (list (list body1 body2 head)
                                (list body2 body1 head)
                                (list head body1 body2)
                                (list head body2 body1)
                                (list body1 head body2)
                                (list body2 head body1)))
          (is (%same-set-p expected
                           (%new-facts (clause literals) (apply #'%table facts)))))))

(test clover.tests.forward-chaining.generate-new-fact.duplicated-body-literal
      ;; !q(x) | !q(x) | p(x) : 本体に同じリテラルが2つあっても、結果は変わらない。
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%neg 'q x) (%pos 'p x)))))
        (is (%same-set-p '((p A) (p B))
                         (%new-facts rule (%table (%atom 'q 'A) (%atom 'q 'B)))))))

(test clover.tests.forward-chaining.generate-new-fact.five-body-literals
      ;; 委託先アカウントの例の、横移動の規則
      ;; !on(h) | !net(h,g) | !owns(a) | !login(a,g) | on(g)
      (let* ((h (vterm 'h)) (g (vterm 'g)) (a (vterm 'a))
             (rule (clause (list (%neg 'on h) (%neg 'net h g) (%neg 'owns a)
                                 (%neg 'login a g) (%pos 'on g)))))
        ;; VPNGW に居て、FILESRV へ通信でき、使えるアカウントで FILESRV にログインできる
        (is (%same-set-p '((on FILESRV))
                         (%new-facts rule (%table (%atom 'on 'VPNGW)
                                                  (%atom 'net 'VPNGW 'FILESRV)
                                                  (%atom 'net 'VPNGW 'HYPERVISOR)
                                                  (%atom 'owns 'VENDORACCT)
                                                  (%atom 'login 'VENDORACCT 'FILESRV)
                                                  (%atom 'login 'DOMADMIN 'HYPERVISOR)))))
        ;; 条件が1つでも欠ければ、導かない(ここでは、使えるアカウントがない)
        (is (null (%new-facts rule (%table (%atom 'on 'VPNGW)
                                           (%atom 'net 'VPNGW 'FILESRV)
                                           (%atom 'login 'VENDORACCT 'FILESRV)))))))

(test clover.tests.forward-chaining.generate-new-fact.does-not-modify-table
      ;; 表は書き換えない(導いた事実を表に足すのは、呼び出し側)。
      (let* ((x (vterm 'x))
             (rule (clause (list (%neg 'q x) (%pos 'p x))))
             (table (%table (%atom 'q 'A) (%atom 'q 'B))))
        (is (%same-set-p '((p A) (p B)) (%new-facts rule table)))
        (is (= 2 (hash-table-count table)))
        ;; 表が変わっていないので、もう一度呼んでも同じ結果
        (is (%same-set-p '((p A) (p B)) (%new-facts rule table)))))


;;; ======================================================================
;;; forward-chaining: 基本の動き
;;; ======================================================================

(test clover.tests.forward-chaining.forward-chaining.one-step
      ;; q(A), !q(x) | p(x) から p(A)
      (let* ((x (vterm 'x))
             (result (%saturate (list (%fact 'q 'A)
                                      (clause (list (%neg 'q x) (%pos 'p x)))))))
        (is (typep result 'clause-set))
        (is (%same-set-p '((q A) (p A)) (%fact-keys result)))))

(test clover.tests.forward-chaining.forward-chaining.several-rounds
      ;; 導いた事実を使って、さらに導く。edge の事実3件と2つの規則から、
      ;; 1周目に reach が3件、2周目に2件、3周目に1件導かれる。
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (result (%saturate
                       (list (%fact 'edge 'A 'B)
                             (%fact 'edge 'B 'C)
                             (%fact 'edge 'C 'D)
                             (clause (list (%neg 'edge x y) (%pos 'reach x y)))
                             (clause (list (%neg 'reach x y) (%neg 'edge y z)
                                           (%pos 'reach x z)))))))
        (is (%same-set-p '((A B) (B C) (C D)) (%facts-of 'edge result)))
        (is (%same-set-p '((A B) (B C) (C D) (A C) (B D) (A D)) (%facts-of 'reach result)))
        (is (= 9 (length (%fact-keys result))))))

(test clover.tests.forward-chaining.forward-chaining.rule-order-is-irrelevant
      ;; 規則が「使う順」と逆に並んでいても、同じ事実が導かれる。
      ;; p, !p | q, !q | r, !r | s
      (let* ((fact  (clause (list (%pos 'p))))
             (rule1 (clause (list (%neg 'p) (%pos 'q))))
             (rule2 (clause (list (%neg 'q) (%pos 'r))))
             (rule3 (clause (list (%neg 'r) (%pos 's))))
             (expected '((p) (q) (r) (s))))
        (is (%same-set-p expected (%fact-keys (%saturate (list fact rule1 rule2 rule3)))))
        (is (%same-set-p expected (%fact-keys (%saturate (list rule3 rule2 rule1 fact)))))
        (is (%same-set-p expected (%fact-keys (%saturate (list rule2 fact rule3 rule1)))))))

(test clover.tests.forward-chaining.forward-chaining.nothing-to-derive
      (let ((x (vterm 'x)))
        ;; 規則の本体に当てられる事実がない
        (is (%same-set-p '((r A))
                         (%fact-keys (%saturate (list (%fact 'r 'A)
                                                      (clause (list (%neg 'q x) (%pos 'p x))))))))
        ;; 規則だけで、事実がない
        (is (null (%fact-keys (%saturate (list (clause (list (%neg 'q x) (%pos 'p x))))))))
        ;; 事実だけで、規則がない
        (is (%same-set-p '((q A) (q B))
                         (%fact-keys (%saturate (list (%fact 'q 'A) (%fact 'q 'B))))))
        ;; ゴール節だけ
        (is (null (%fact-keys (%saturate (list (clause (list (%neg 'q x))))))))
        ;; 空の節集合
        (is (null (%fact-keys (%saturate nil))))))

(test clover.tests.forward-chaining.forward-chaining.input-facts-are-kept
      ;; 入力の事実は、規則に使われなくても、すべて結果に残る。
      (let* ((x (vterm 'x))
             (result (%saturate (list (%fact 'q 'A)
                                      (%fact 'unused 'B 'C)
                                      (%fact 'unused2)
                                      (clause (list (%neg 'q x) (%pos 'p x)))))))
        (is (%same-set-p '((q A) (unused B C) (unused2) (p A)) (%fact-keys result)))))

(test clover.tests.forward-chaining.forward-chaining.rules-and-goals-are-kept
      ;; 結果の節集合には、入力の規則とゴール節が、そのまま残る。
      ;; ゴール節の種別(:conseq)も保たれる。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (rule1 (clause (list (%neg 'q x) (%pos 'p x))))
             (rule2 (clause (list (%neg 'p x) (%neg 'q y) (%pos 'r x y))))
             (goal  (clause (list (%neg 'r (constant 'A) x)) nil nil nil :conseq))
             (goal2 (clause (list (%neg 'p x) (%neg 'unused x))))
             (result (%saturate (list (%fact 'q 'A) (%fact 'q 'B) rule1 rule2 goal goal2)))
             (non-facts (remove-if #'fact-clause-p (clause-set.clauses result))))
        (is (%same-set-p '((q A) (q B) (p A) (p B) (r A A) (r A B) (r B A) (r B B))
                         (%fact-keys result)))
        (is (%same-clauses-p (list rule1 rule2 goal goal2) non-facts))
        (is (eq :conseq
                (clause.clause-type
                  (find-if (lambda (each) (clause= each goal)) non-facts))))))

(test clover.tests.forward-chaining.forward-chaining.does-not-change-input
      ;; 入力の節集合は変わらない。
      (let* ((x (vterm 'x))
             (clauses (list (%fact 'q 'A)
                            (clause (list (%neg 'q x) (%pos 'p x)))
                            (clause (list (%neg 'p x)))))
             (input (clause-set clauses))
             (result (clover.forward-chaining::forward-chaining input)))
        (is (%same-set-p '((q A) (p A)) (%fact-keys result)))
        (is (= 3 (length (clause-set.clauses input))))
        (is (%same-set-p '((q A)) (%fact-keys input)))
        (is (%same-clauses-p clauses (clause-set.clauses input)))))


;;; ======================================================================
;;; forward-chaining: 規則と事実の形
;;; ======================================================================

(test clover.tests.forward-chaining.forward-chaining.ground-rule
      ;; 変数を含まない規則 !q(A) | p(B)
      (let ((rule (clause (list (%neg 'q (constant 'A)) (%pos 'p (constant 'B))))))
        (is (%same-set-p '((q A) (p B)) (%fact-keys (%saturate (list (%fact 'q 'A) rule)))))
        (is (%same-set-p '((q B)) (%fact-keys (%saturate (list (%fact 'q 'B) rule)))))))

(test clover.tests.forward-chaining.forward-chaining.same-predicate-different-arity
      ;; 述語名が同じで引数の数が違う事実は、別の述語として扱われる。
      (let* ((x (vterm 'x))
             (result (%saturate (list (%fact 'q 'A)
                                      (%fact 'q 'B 'C)
                                      (clause (list (%neg 'q x) (%pos 'p x)))))))
        (is (%same-set-p '((q A) (q B C) (p A)) (%fact-keys result)))))

(test clover.tests.forward-chaining.forward-chaining.duplicated-input-fact
      ;; 同じ事実が入力に2回あっても、導かれる事実の集合は変わらない。
      (let* ((x (vterm 'x))
             (result (%saturate (list (%fact 'q 'A)
                                      (%fact 'q 'A)
                                      (clause (list (%neg 'q x) (%pos 'p x)))))))
        (is (%same-set-p '((q A) (p A)) (%fact-keys result)))))

(test clover.tests.forward-chaining.forward-chaining.several-rules-derive-same-fact
      ;; 別々の規則が同じ事実を導いても、止まる。
      (let* ((x (vterm 'x))
             (result (%saturate (list (%fact 'q 'A)
                                      (%fact 'r 'A)
                                      (clause (list (%neg 'q x) (%pos 'p x)))
                                      (clause (list (%neg 'r x) (%pos 'p x)))))))
        (is (%same-set-p '((q A) (r A) (p A)) (%fact-keys result)))))

(test clover.tests.forward-chaining.forward-chaining.conseq-fact-is-used-as-fact
      ;; 問いが否定リテラルのとき、prove が作る :conseq の節は事実の形になる。
      ;; この節も、ほかの事実と同じように規則に当てられる。
      (let* ((x (vterm 'x))
             (result (%saturate (list (clause (list (%atom 'p 'A)) nil nil nil :conseq)
                                      (clause (list (%neg 'p x) (%pos 'q x)))
                                      (clause (list (%neg 'q x) (%neg 'r x)))))))
        (is (%same-set-p '((p A) (q A)) (%fact-keys result)))))


;;; ======================================================================
;;; forward-chaining: 必ず止まること(循環する規則とデータ)
;;; ======================================================================

(test clover.tests.forward-chaining.forward-chaining.terminates.tautological-rule
      ;; p(x) | !p(x) : 新しい事実を導かない規則
      (let* ((x (vterm 'x))
             (result (%saturate (list (%fact 'p 'A)
                                      (clause (list (%pos 'p x) (%neg 'p x)))))))
        (is (%same-set-p '((p A)) (%fact-keys result)))))

(test clover.tests.forward-chaining.forward-chaining.terminates.mutual-recursion
      ;; !p(x) | q(x) と !q(x) | p(x)
      (let* ((x (vterm 'x))
             (result (%saturate (list (%fact 'p 'A)
                                      (%fact 'q 'B)
                                      (clause (list (%neg 'p x) (%pos 'q x)))
                                      (clause (list (%neg 'q x) (%pos 'p x)))))))
        (is (%same-set-p '((p A) (p B) (q A) (q B)) (%fact-keys result)))))

(test clover.tests.forward-chaining.forward-chaining.terminates.symmetry
      ;; 対称律 (clover-plan.md「テストで使うモデル」)
      ;;   !net(x,y) | net(y,x)
      ;;   net(HA,HB)
      ;; net(HB,HA) は導ける。net(HA,HC) は導けない。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (result (%saturate (list (clause (list (%neg 'net x y) (%pos 'net y x)))
                                      (%fact 'net 'HA 'HB)))))
        (is (%derived-p result 'net 'HB 'HA))
        (is (not (%derived-p result 'net 'HA 'HC)))
        (is (%same-set-p '((net HA HB) (net HB HA)) (%fact-keys result)))))

(defun %transitivity-premises (variant)
  "推移律A、B、C (clover-plan.md「テストで使うモデル」)。
     !net(x,y) | reach(x,y)
     net(HA,HB)  net(HB,HC)  net(HC,HA)
   に、再帰の規則を1つ足す。
     A: !net(x,y) | !reach(y,z) | reach(x,z)
     B: !reach(y,z) | !net(x,y) | reach(x,z)
     C: !reach(x,y) | !reach(y,z) | reach(x,z)"
  (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)))
    (list
      (clause (list (%neg 'net x y) (%pos 'reach x y)))
      (%fact 'net 'HA 'HB)
      (%fact 'net 'HB 'HC)
      (%fact 'net 'HC 'HA)
      (ecase variant
        (:a (clause (list (%neg 'net x y) (%neg 'reach y z) (%pos 'reach x z))))
        (:b (clause (list (%neg 'reach y z) (%neg 'net x y) (%pos 'reach x z))))
        (:c (clause (list (%neg 'reach x y) (%neg 'reach y z) (%pos 'reach x z))))))))

(test clover.tests.forward-chaining.forward-chaining.terminates.transitivity
      ;; 推移律A、B、C のどれでも、reach(HA,HC) は導け、reach(HA,HD) は導けない
      ;; (タスク8の「通すべきテスト」)。net が HA→HB→HC→HA と循環しているので、
      ;; reach は3台のすべての組(自分自身への到達を含む9組)になる。
      ;; 後ろ向きの探索では、A と C の「導けない」が止まらなかった例。
      (dolist (variant '(:a :b :c))
        (let ((result (%saturate (%transitivity-premises variant))))
          (is (%derived-p result 'reach 'HA 'HC))
          (is (not (%derived-p result 'reach 'HA 'HD)))
          (is (%same-set-p '((HA HA) (HA HB) (HA HC)
                             (HB HA) (HB HB) (HB HC)
                             (HC HA) (HC HB) (HC HC))
                           (%facts-of 'reach result)))
          (is (%same-set-p '((HA HB) (HB HC) (HC HA)) (%facts-of 'net result))))))


;;; ======================================================================
;;; forward-chaining: 得られた節集合が「増えなくなった状態」であること
;;; ======================================================================

(defun %vendor-premises (design)
  "委託先アカウントの例 (clover-plan.md「ID シナリオ」)。
     !stolen(a) | owns(a)                                    盗用
     !owns(a) | !login(a,VPNGW) | on(VPNGW)                  入口
     !on(h) | !net(h,g) | !owns(a) | !login(a,g) | on(g)     横移動
     !on(h) | !cached(h,a) | owns(a)                         資格情報の窃取"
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

(defun %example-premises ()
  "性質を確かめるための入力の一覧。"
  (let ((x (vterm 'x)) (y (vterm 'y)))
    (list (%transitivity-premises :a)
          (%transitivity-premises :b)
          (%transitivity-premises :c)
          (%vendor-premises :flawed)
          (%vendor-premises :fixed)
          (list (%fact 'p 'A)
                (%fact 'q 'B)
                (clause (list (%neg 'p x) (%pos 'q x)))
                (clause (list (%neg 'q x) (%pos 'p x)))
                (clause (list (%neg 'p x) (%neg 'q y) (%pos 'r x y)))))))

(test clover.tests.forward-chaining.forward-chaining.result-contains-input-facts
      ;; 入力の事実は、すべて結果に含まれる。
      (dolist (premises (%example-premises))
        (is (subsetp (%fact-keys (clause-set premises))
                     (%fact-keys (%saturate premises))
                     :test #'equal))))

(test clover.tests.forward-chaining.forward-chaining.result-is-saturated
      ;; 結果の事実に、どの規則を当てても、新しい事実は出ない。
      (dolist (premises (%example-premises))
        (let* ((result (%saturate premises))
               (table (apply #'%table
                             (loop :for each :in (clause-set.clauses result)
                                   :when (fact-clause-p each)
                                   :collect (first (clause.literals each))))))
          (dolist (each (clause-set.clauses result))
            (when (and (rule-clause-p each) (not (fact-clause-p each)))
              (is (null (clover.forward-chaining::generate-new-fact each table))))))))

(test clover.tests.forward-chaining.forward-chaining.idempotent
      ;; 結果にもう一度前向き連鎖を行っても、事実は増えない。
      (dolist (premises (%example-premises))
        (let* ((once (%saturate premises))
               (twice (clover.forward-chaining::forward-chaining once)))
          (is (%same-set-p (%fact-keys once) (%fact-keys twice))))))

(test clover.tests.forward-chaining.forward-chaining.clause-order-is-irrelevant
      ;; 入力の節の並び順を変えても、導かれる事実は同じ。
      (dolist (premises (%example-premises))
        (let ((expected (%fact-keys (%saturate premises))))
          (is (%same-set-p expected (%fact-keys (%saturate (reverse premises)))))
          (is (%same-set-p expected
                           (%fact-keys (%saturate (append (rest premises)
                                                          (list (first premises))))))))))


;;; ======================================================================
;;; forward-chaining: 委託先アカウントの例
;;; ======================================================================

(test clover.tests.forward-chaining.vendor.flawed-design
      ;; 欠陥のある設計で導かれる事実(タスク8の「通すべきテスト」):
      ;; on は VPNGW、FILESRV、HYPERVISOR、BACKUP。owns は VENDORACCT、DOMADMIN。
      (let ((result (%saturate (%vendor-premises :flawed))))
        (is (%same-set-p '((VPNGW) (FILESRV) (HYPERVISOR) (BACKUP)) (%facts-of 'on result)))
        (is (%same-set-p '((VENDORACCT) (DOMADMIN)) (%facts-of 'owns result)))
        ;; 入力の10件に、導いた6件が加わる
        (is (= 16 (length (%fact-keys result))))))

(test clover.tests.forward-chaining.vendor.fixed-design
      ;; 修正後の設計で導かれる事実(タスク8の「通すべきテスト」):
      ;; on は VPNGW、FILESRV。owns は VENDORACCT だけ。
      (let ((result (%saturate (%vendor-premises :fixed))))
        (is (%same-set-p '((VPNGW) (FILESRV)) (%facts-of 'on result)))
        (is (%same-set-p '((VENDORACCT)) (%facts-of 'owns result)))
        (is (not (%derived-p result 'on 'HYPERVISOR)))
        (is (not (%derived-p result 'on 'BACKUP)))
        ;; 入力の11件に、導いた3件が加わる
        (is (= 14 (length (%fact-keys result))))))

(test clover.tests.forward-chaining.vendor.agrees-with-backward-search
      ;; 後ろ向きの探索(導出)が証明できる問いと、前向き連鎖が導く事実が一致する
      ;; (タスク8の完了条件。問いは、計画書の付録の表の5つ)。
      ;; 導出は、prove の振り分けを通さずに直接呼ぶ(prove を通すと、これらの問いは
      ;; 前向き連鎖に振り分けられ、同じものどうしの比較になってしまう)。
      (dolist (query '((:flawed HYPERVISOR) (:flawed BACKUP)
                       (:fixed HYPERVISOR) (:fixed BACKUP) (:fixed FILESRV)))
        (destructuring-bind (design host) query
          (let* ((premises (%vendor-premises design))
                 (status (resolution-status (%fact 'on host) premises 10))
                 (derived (%derived-p (%saturate premises) 'on host)))
            ;; 導出が時間切れなら、突き合わせにならない
            (is (not (eq :timeout status)))
            (is (eq (eq :proved status) derived))))))

(test clover.tests.forward-chaining.vendor.with-800-unrelated-facts
      ;; 事実を足したモデル (clover-plan.md「テストで使うモデル」):
      ;; 欠陥のある設計に、ほかに現れない定数どうしの login の事実を800件足す。
      ;; 無関係な事実が増えても、導かれる on と owns は変わらない。
      (let* ((extra (loop :for i :below 800
                          :collect (%fact 'login
                                          (intern (format nil "XACCT~D" i)
                                                  :clover.tests.forward-chaining)
                                          (intern (format nil "XHOST~D" i)
                                                  :clover.tests.forward-chaining))))
             (result (%saturate (append (%vendor-premises :flawed) extra))))
        (is (%derived-p result 'on 'HYPERVISOR))
        (is (%same-set-p '((VPNGW) (FILESRV) (HYPERVISOR) (BACKUP)) (%facts-of 'on result)))
        (is (%same-set-p '((VENDORACCT) (DOMADMIN)) (%facts-of 'owns result)))
        (is (= (+ 16 800) (length (%fact-keys result))))))


;;; ======================================================================
;;; forward-chaining: そのほかのモデル (clover-plan.md「テストで使うモデル」)
;;; ======================================================================

(test clover.tests.forward-chaining.models.random-14
      ;; 乱数14番(pd(CB,CA) は導ける。後ろ向きの探索が、誤って unknown と答えていた例)
      (let* ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z))
             (ca (constant 'CA)) (cb (constant 'CB))
             (result
               (%saturate
                 (list (%fact 'pc 'CA 'CA)
                       (%fact 'pd 'CC 'CC)
                       (%fact 'pb 'CB)
                       (%fact 'pa 'CB)
                       ;; !pd(y,CA) | !pc(z,CA) | pa(z)
                       (clause (list (%neg 'pd y ca) (%neg 'pc z ca) (%pos 'pa z)))
                       ;; !pb(CA) | !pc(x,y) | !pd(CA,z) | pb(CA)
                       (clause (list (%neg 'pb ca) (%neg 'pc x y) (%neg 'pd ca z)
                                     (%pos 'pb ca)))
                       ;; !pc(z,z) | pd(CA,z)
                       (clause (list (%neg 'pc z z) (%pos 'pd ca z)))
                       ;; !pd(x,y) | !pa(y) | pd(CB,y)
                       (clause (list (%neg 'pd x y) (%neg 'pa y) (%pos 'pd cb y)))))))
        (is (%derived-p result 'pd 'CB 'CA))
        ;; pc(CA,CA) から pd(CA,CA)、そこから pa(CA)、そこから pd(CB,CA)
        (is (%same-set-p '((pc CA CA) (pd CC CC) (pb CB) (pa CB)
                           (pd CA CA) (pa CA) (pd CB CA))
                         (%fact-keys result)))))

(defun %confluence-premises (levels)
  "合流モデル。levels 段の場合、述語 T0..T<levels>、L0..、R0.. を使い、
     !L<i>(x) | T<i>(x)      !R<i>(x) | T<i>(x)
     !T<i+1>(x) | L<i>(x)    !T<i+1>(x) | R<i>(x)      (i = 0 .. levels-1)
     T<levels>(M)
   を作る。計画書の2段の例(ta, la, ra, tb, lb, rb, tc)は、T0=ta、T1=tb、T2=tc にあたる。
   T0(M) へは、段ごとに左右2通りの経路があり、経路の数は 2 の levels 乗になる。"
  (flet ((name (prefix i)
           (intern (format nil "~A~D" prefix i) :clover.tests.forward-chaining)))
    (let ((x (vterm 'x)))
      (append
        (loop :for i :below levels
              :append (list (clause (list (%neg (name "L" i) x) (%pos (name "T" i) x)))
                            (clause (list (%neg (name "R" i) x) (%pos (name "T" i) x)))
                            (clause (list (%neg (name "T" (1+ i)) x) (%pos (name "L" i) x)))
                            (clause (list (%neg (name "T" (1+ i)) x) (%pos (name "R" i) x)))))
        (list (%fact (name "T" levels) 'M))))))

(test clover.tests.forward-chaining.models.confluence
      ;; 合流モデル: T0(M) は導ける。T0(K) は導けない。
      ;; 経路が何通りあっても、同じ事実は1回しか数えないので、事実の数は
      ;; 段数に比例する(T が levels+1 件、L と R が levels 件ずつ)。
      ;; 後ろ向きの探索では、10段で展開が4,093回になり、20段は止まらなかった例。
      (dolist (levels '(2 10 20))
        (let ((result (%saturate (%confluence-premises levels))))
          (is (%derived-p result 'T0 'M))
          (is (not (%derived-p result 'T0 'K)))
          (is (= (+ 1 (* 3 levels)) (length (%fact-keys result)))))))

(test clover.tests.forward-chaining.models.confluence.within-one-second
      ;; 合流モデル10段が、1秒以内に終わる(タスク8の「通すべきテスト」)。
      ;; 経路の数(2の10乗)ではなく、事実の数(31件)に見合う時間で終わることを確かめる。
      (let* ((premises (%confluence-premises 10))
             (start (get-internal-real-time))
             (result (%saturate premises))
             (seconds (/ (- (get-internal-real-time) start)
                         internal-time-units-per-second)))
        (is (%derived-p result 'T0 'M))
        (is (< seconds 1))))

(test clover.tests.forward-chaining.models.straight-line
      ;; 一直線モデル: 規則 !on(h) | !net(h,g) | on(g) と、起点の on の事実、
      ;; 80台を順につなぐ net の事実。終点の on が導ける。
      (flet ((host (i)
               (intern (format nil "H~D" i) :clover.tests.forward-chaining)))
        (let* ((h (vterm 'h)) (g (vterm 'g))
               (hosts 80)
               (result
                 (%saturate
                   (append
                     (list (clause (list (%neg 'on h) (%neg 'net h g) (%pos 'on g)))
                           (%fact 'on (host 0)))
                     (loop :for i :below (1- hosts)
                           :collect (%fact 'net (host i) (host (1+ i))))))))
          (is (%derived-p result 'on (host (1- hosts))))
          (is (not (%derived-p result 'on (host hosts))))
          (is (= hosts (length (%facts-of 'on result))))
          (is (= (1- hosts) (length (%facts-of 'net result)))))))


;;; ======================================================================
;;; forward-chaining: 乱数問題
;;; ======================================================================

(test clover.tests.forward-chaining.random.all-queries-agree
      ;; 乱数問題の 13,876 問で、「問いの事実が導かれるか」が、正解と全問一致する
      ;; (タスク8の完了条件)。正解は、最小モデルの計算と、その独立した検査で
      ;; 裏付けてある(tests/src/resolution-false-unknown.lisp の冒頭を参照)。
      ;; 前提が同じ問いは、前向き連鎖を1回だけ行って、まとめて調べる。
      (let ((by-number (make-hash-table))
            (problems 0)
            (provable 0)
            (unprovable 0)
            (wrong nil))
        (dolist (each (clover.tests.resolution.false-unknown::%random-problems))
          (push each (gethash (first each) by-number)))
        (maphash
          (lambda (number queries)
            (let ((premises (clause-set (fifth (first queries)))))
              ;; 対象外の問題があれば、下の件数の確認で失敗する
              (when (can-forward-chaining-p premises)
                (incf problems)
                (let ((derived (make-hash-table :test #'equal)))
                  (dolist (key (%fact-keys (clover.forward-chaining::forward-chaining premises)))
                    (setf (gethash key derived) t))
                  (loop :for (nil query expected target) :in queries
                        :for actual := (and (gethash (%key (first (clause.literals target)))
                                                     derived)
                                            t)
                        :do (if expected (incf provable) (incf unprovable))
                            (unless (eq expected actual)
                              (push (list number query expected actual) wrong)))))))
          by-number)
        (when wrong
          (format t "~&[forward-chaining: wrong answers] ~D件:~%" (length wrong))
          (loop :for (number query expected actual) :in (subseq wrong 0 (min 20 (length wrong)))
                :do (format t "~&    #~D ~A => expected ~A, derived ~A~%"
                            number query expected actual)))
        ;; 問題を読めずに空振りで通ることを防ぐ
        (is (= 5000 problems))
        (is (= 3876 provable))
        (is (= 10000 unprovable))
        (is (null wrong))))



;;; ======================================================================
;;; prove を通した結合テスト
;;;
;;; ここまでのテストは、forward-chaining を直接呼んでいる。この節では、利用者と
;;; 同じ入口の prove を通す。確かめることは次の3つ。
;;;   - 前向き連鎖が選ばれること(engine が :forward-chaining)
;;;   - 導ける問いは :proved、導けない問いは :proved にならないこと
;;;   - 後ろ向きの探索が止まらない問いでも、時間切れにならずに答えが返ること
;;; 導けない問いに返る status(今は :unknown)は、tests/src/prove.lisp で固定している。
;;; ここでは「:proved かどうか」と「:timeout でないこと」だけを見る。
;;; ======================================================================

(defparameter *prove-budget-seconds* 1
  "prove を通す問い1つあたりの制限時間(計画書の「1秒以内に」)。")

(defun %prove (target premises &optional (timeout *prove-budget-seconds*))
  "prove を呼び、(status engine) を返す。target は節、premises は節のリスト。"
  (let ((result (prove (prove-input target (clause-set premises) nil timeout nil))))
    (list (prove-result.prove-status result)
          (prove-result.prove-engine result))))

(defun %proved-by-forward-chaining-p (target premises)
  (equal '(:proved :forward-chaining) (%prove target premises)))

(defun %not-derivable-by-forward-chaining-p (target premises)
  "前向き連鎖が選ばれ、時間切れにならず、:proved でない答えが返る。"
  (destructuring-bind (status engine) (%prove target premises)
    (and (eq :forward-chaining engine)
         (not (member status '(:proved :timeout))))))

(test clover.tests.forward-chaining.prove.transitivity
      ;; 推移律A、B、C のどれでも、reach(HA,HC) は証明でき、reach(HA,HD) は1秒以内に
      ;; 「証明できない」という答えが返る(タスク8の「通すべきテスト」)。
      ;; 後ろ向きの探索では、C の reach(HA,HD) が20秒たっても止まらなかった。
      (dolist (variant '(:a :b :c))
        (let ((premises (%transitivity-premises variant)))
          (is (%proved-by-forward-chaining-p (%fact 'reach 'HA 'HC) premises))
          (is (%not-derivable-by-forward-chaining-p (%fact 'reach 'HA 'HD) premises)))))

(test clover.tests.forward-chaining.prove.symmetry
      ;; 対称律: net(HB,HA) は証明でき、net(HA,HC) は証明できない。
      (let* ((x (vterm 'x)) (y (vterm 'y))
             (premises (list (clause (list (%neg 'net x y) (%pos 'net y x)))
                             (%fact 'net 'HA 'HB))))
        (is (%proved-by-forward-chaining-p (%fact 'net 'HB 'HA) premises))
        (is (%not-derivable-by-forward-chaining-p (%fact 'net 'HA 'HC) premises))))

(test clover.tests.forward-chaining.prove.vendor.five-queries
      ;; 委託先アカウントの5つの問い(計画書の付録の表)。
      (loop :for (design host provable) :in '((:flawed HYPERVISOR t)
                                               (:flawed BACKUP     t)
                                               (:fixed  HYPERVISOR nil)
                                               (:fixed  BACKUP     nil)
                                               (:fixed  FILESRV    t))
            :for premises := (%vendor-premises design)
            :do (if provable
                    (is (%proved-by-forward-chaining-p (%fact 'on host) premises))
                    (is (%not-derivable-by-forward-chaining-p (%fact 'on host) premises)))))

(test clover.tests.forward-chaining.prove.vendor.conjunctive-target
      ;; target の節は連言。すべてのリテラルが導かれるときだけ、証明できる。
      (let ((flawed (%vendor-premises :flawed))
            (fixed  (%vendor-premises :fixed)))
        ;; 欠陥あり: 仮想化基盤とバックアップの両方に到達でき、管理者の資格情報も使える
        (is (%proved-by-forward-chaining-p
              (clause (list (%atom 'on 'HYPERVISOR) (%atom 'on 'BACKUP) (%atom 'owns 'DOMADMIN)))
              flawed))
        ;; 修正後: 業務サーバには到達できるが、仮想化基盤には到達できない
        (is (%proved-by-forward-chaining-p
              (clause (list (%atom 'on 'VPNGW) (%atom 'on 'FILESRV)))
              fixed))
        (is (%not-derivable-by-forward-chaining-p
              (clause (list (%atom 'on 'FILESRV) (%atom 'on 'HYPERVISOR)))
              fixed))
        ;; 導けないリテラルが、連言のどの位置にあっても同じ
        (is (%not-derivable-by-forward-chaining-p
              (clause (list (%atom 'on 'HYPERVISOR) (%atom 'on 'FILESRV)))
              fixed))))

(test clover.tests.forward-chaining.prove.vendor.agrees-with-resolution
      ;; 5つの問いで、prove(前向き連鎖)の答えと、導出を直接呼んだ答えが一致する。
      (dolist (query '((:flawed HYPERVISOR) (:flawed BACKUP)
                       (:fixed HYPERVISOR) (:fixed BACKUP) (:fixed FILESRV)))
        (destructuring-bind (design host) query
          (let ((premises (%vendor-premises design))
                (target (%fact 'on host)))
            (destructuring-bind (status engine) (%prove target premises 10)
              (let ((by-resolution (resolution-status target premises 10)))
                (is (eq :forward-chaining engine))
                (is (not (eq :timeout status)))
                (is (not (eq :timeout by-resolution)))
                (is (eq (eq :proved status) (eq :proved by-resolution)))))))))

(test clover.tests.forward-chaining.prove.confluence
      ;; 合流モデル20段: T0(M) は証明でき、T0(K) は証明できない。どちらも1秒以内。
      ;; 後ろ向きの探索では、10段で展開が4,093回になり、20段は止まらなかった。
      (let ((premises (%confluence-premises 20)))
        (is (%proved-by-forward-chaining-p (%fact 'T0 'M) premises))
        (is (%not-derivable-by-forward-chaining-p (%fact 'T0 'K) premises))))

(test clover.tests.forward-chaining.prove.random.all-queries-agree
      ;; 乱数問題の 13,876 問を、1問ずつ prove に通す。全問で前向き連鎖が選ばれ、
      ;; 「:proved かどうか」が正解と一致し、時間切れが0件(タスク8の「通すべきテスト」)。
      ;; 後ろ向きの探索では、導けない問いのうち9問が2秒で止まらなかった。
      (let ((provable 0)
            (unprovable 0)
            (other-engine nil)
            (timeouts nil)
            (wrong nil))
        (loop :for (number query expected target premises)
                :in (clover.tests.resolution.false-unknown::%random-problems)
              :do (destructuring-bind (status engine) (%prove target premises 10)
                    (if expected (incf provable) (incf unprovable))
                    (unless (eq :forward-chaining engine)
                      (push (list number query engine) other-engine))
                    (cond ((eq :timeout status)
                           (push (list number query) timeouts))
                          ((not (eq expected (eq :proved status)))
                           (push (list number query expected status) wrong)))))
        (flet ((report (label items)
                 (when items
                   (format t "~&[forward-chaining via prove: ~A] ~D件:~%" label (length items))
                   (dolist (item (subseq items 0 (min 20 (length items))))
                     (format t "~&    ~S~%" item)))))
          (report "engine is not :forward-chaining" other-engine)
          (report "timeout" timeouts)
          (report "wrong answers" wrong))
        ;; 問題を読めずに空振りで通ることを防ぐ
        (is (= 3876 provable))
        (is (= 10000 unprovable))
        (is (null other-engine))
        (is (null timeouts))
        (is (null wrong))))
