;;;; 証明があるのに unknown と答える誤りのテスト
;;;; (documents/clover-plan.md タスク1「証明があるのに unknown と答える誤りを直す」)
;;;;
;;;; 背景:
;;;;   Horn 節モード(:snl)の状態には、過去のゴール(:resolvent)が残っている。
;;;;   簡約(simplify.lisp の %remove-subsumption-incremental)は、過去のゴールが
;;;;   今のゴール(:center)を包摂すると今のゴールを消す。この包摂は、過去のゴールの
;;;;   複数のリテラルが今のゴールの1つのリテラルに重なる場合(多対1)も認めるため、
;;;;   証明の途中にあるゴールが消され、探索が尽きて unknown になる。
;;;;   直し方は「今のゴールの凝縮」と「リテラルを1対1に対応させる包摂」の組み合わせ。
;;;;
;;;; このファイルの構成:
;;;;   - 対照(名前に control を含む) … 直す前から通る。直した後も通り続けること。
;;;;     誤った PROVABLE が出ないこと、枝刈りが残っていることの固定。
;;;;   - それ以外 … タスク1の完了条件。直す前は失敗する。
;;;;     凝縮を入れた時点で通るようになったものと、1対1の包摂を入れるまで
;;;;     通らないもの(名前に not-condensable を含む)がある。
;;;;   簡約そのものの単体テストは tests/src/simplify.lisp にある。
;;;;
;;;; 乱数問題:
;;;;   tests/resources/horn_random/problems.txt に、関数記号のない Horn 節の問題
;;;;   5,000個・問い13,876個(導ける3,876問、導けない10,000問)がある。
;;;;   1行が1つの問いで、形式は「問題番号#節;節;...#問い#T か F」。
;;;;   T/F の正解は、最小モデルの計算と、その独立した検査(導ける問いには導出が
;;;;   あること、導けない問いには反例モデルがあること)で裏付けてある。
;;;;
;;;; 判定は、導出を直接呼んだ結果で行う(:proved / :unknown = 探索が尽きて停止 /
;;;; :timeout = 制限時間内に停止せず)。prove は通さない。prove は、このファイルの
;;;; 問いの多くを前向き連鎖に振り分けるので、導出の試験にならないため
;;;; (tests/test-util.lisp の resolution-status を参照)。

(defpackage clover.tests.resolution.false-unknown
  (:use :cl
        :clover.types
        :1am)
  (:import-from :clover.tests.util
                :resolution-status)
  (:import-from :clover.parser
                :parse-premise-logical-expression))
(in-package :clover.tests.resolution.false-unknown)


;;; ======================================================================
;;; 共通の道具
;;; ======================================================================

(defparameter *budget-seconds* 1
  "「枝刈りが残っている」ことの確認に使う制限時間(計画書の「1秒以内に unknown」)。")

(defparameter *control-budget-seconds* 10
  "答え(status)だけを見たいテスト用の緩い制限時間。")

(defparameter *random-budget-seconds* 2
  "乱数問題を全問流すときの、1問あたりの制限時間(計画書の「2秒で止まらない問い」)。")

(defparameter *unprovable-timeout-limit* 15
  "導けない10,000問のうち、制限時間内に止まらなくてよい問いの上限。
   直す前は9問(どれも4秒でも止まらない。残りの9,991問は0.1秒以内に止まる)。
   過去のゴールによる枝刈りを失うと281問に増えるので、それを検出するための上限。")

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


;;; ======================================================================
;;; 3節の例 (clover-plan.md タスク1)
;;;   c(A)
;;;   !c(x) | d(x)
;;;   !d(x) | !d(y) | g(A)
;;; g(A) は c(A) → d(A) → g(A) で導ける。
;;; ======================================================================

(defun %three-clause-premises ()
  (let ((x (vterm 'x)) (y (vterm 'y)) (a (constant 'A)))
    (list (clause (list (%pos 'c a)))
          (clause (list (%neg 'c x) (%pos 'd x)))
          (clause (list (%neg 'd x) (%neg 'd y) (%pos 'g a))))))

(test clover.tests.resolution.false-unknown.three-clause.g-proved
      ;; 直す前は :unknown。ゴールは !g(A) → !d(x) | !d(y) → !d(x) | !c(y) と進むが、
      ;; 過去のゴール !d(x) | !d(y) が、2つのリテラルを !d(x) の1つに重ねて
      ;; 次のゴール !d(x) | !c(y) を包摂し、簡約がこれを消していた。
      (is (eq :proved
              (%status (clause (list (%pos 'g (constant 'A))))
                       (%three-clause-premises)
                       *control-budget-seconds*))))


;;; ======================================================================
;;; 4節の例 (clover-plan.md 付録「追加調査」)
;;;   weak(PC)
;;;   !weak(h) | on(h)
;;;   !on(h) | haskey(ADMIN)
;;;   !on(h) | !haskey(ADMIN) | on(SERVER)
;;; on(SERVER) は weak(PC) → on(PC) → haskey(ADMIN) → on(SERVER) で導ける。
;;; ======================================================================

(defun %four-clause-premises ()
  (let ((h (vterm 'h)) (admin (constant 'ADMIN)))
    (list (%fact 'weak 'PC)
          (clause (list (%neg 'weak h) (%pos 'on h)))
          (clause (list (%neg 'on h) (%pos 'haskey admin)))
          (clause (list (%neg 'on h) (%neg 'haskey admin) (%pos 'on (constant 'SERVER)))))))

(test clover.tests.resolution.false-unknown.four-clause.on-server-proved
      ;; 直す前は :unknown。攻撃経路の解析でいう「経路なし」という誤った答えにあたる。
      (is (eq :proved
              (%status (%fact 'on 'SERVER)
                       (%four-clause-premises)
                       *control-budget-seconds*))))

(test clover.tests.resolution.false-unknown.four-clause.control.intermediate-facts-proved
      ;; 対照: 経路の途中にある on(PC) と haskey(ADMIN) は、直す前から PROVABLE。
      ;; モデルの書き方に誤りがないことの固定。
      (is (eq :proved
              (%status (%fact 'on 'PC)
                       (%four-clause-premises)
                       *control-budget-seconds*)))
      (is (eq :proved
              (%status (%fact 'haskey 'ADMIN)
                       (%four-clause-premises)
                       *control-budget-seconds*))))


;;; ======================================================================
;;; 凝縮では防げない多対1の例
;;;   c(A)
;;;   !c(p) | d(p,p,B)
;;;   !d(x,y,z) | !d(y,x,w) | g(A)
;;; g(A) は c(A) → d(A,A,B) → g(A) で導ける(x と y が A、z と w が B)。
;;; SWI-Prolog(表化つき)でも g(a) は true、g(b) は false。
;;;
;;; ゴールは !g(A) → !d(x,y,z) | !d(y,x,w) → !d(p,p,z) | !c(p) と進む。
;;; 2つ目のゴール !d(x,y,z) | !d(y,x,w) は凝縮できない。しかし x と y を p に、
;;; z と w を同じ変数に写すと、2つのリテラルが3つ目のゴールの !d(p,p,z) の1つに
;;; 重なる(多対1)。多対1の包摂を認める判定では、3つ目のゴールが消され、
;;; ほかに道がないので探索が尽きて unknown になる。
;;; リテラルを1対1に対応させる包摂に替えると、3つ目のゴールは消されない。
;;;
;;; 3節の例・4節の例は凝縮で直ったが、この例は凝縮を入れた後も unknown のまま残る。
;;; (2引数の !d(x,y) | !d(y,x) では再現しない。規則を使った時点で2つのリテラルが
;;;  同一になり、導出が両方をまとめて消すため。束縛されない変数 z が残る3引数にする。)
;;; ======================================================================

(defun %symmetric-triple-premises ()
  (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)) (w (vterm 'w)) (p (vterm 'p))
        (a (constant 'A)) (b (constant 'B)))
    (list (clause (list (%pos 'c a)))
          (clause (list (%neg 'c p) (%pos 'd p p b)))
          (clause (list (%neg 'd x y z) (%neg 'd y x w) (%pos 'g a))))))

(test clover.tests.resolution.false-unknown.not-condensable.g-proved
      ;; 1対1の包摂を入れる前は :unknown。
      (is (eq :proved
              (%status (clause (list (%pos 'g (constant 'A))))
                       (%symmetric-triple-premises)
                       *control-budget-seconds*))))

(test clover.tests.resolution.false-unknown.not-condensable.control
      ;; 対照: 途中の事実 d(A,A,B) は PROVABLE、導けない g(B) は1秒以内に unknown
      ;; (どちらも直す前から通る)。モデルの書き方に誤りがないことと、
      ;; 直した後に誤った PROVABLE が出ないことの固定。
      (is (eq :proved
              (%status (%fact 'd 'A 'A 'B)
                       (%symmetric-triple-premises)
                       *control-budget-seconds*)))
      (is (eq :unknown
              (%status (clause (list (%pos 'g (constant 'B))))
                       (%symmetric-triple-premises)
                       *budget-seconds*))))


;;; ======================================================================
;;; 凝縮では防げない多対1の例(攻撃経路ふうの言い換え)
;;;   host(SRV)
;;;   !host(h) | link(h,h,LOOPBACK)                    どのホストも自分自身につながる
;;;   !link(x,y,p) | !link(y,x,q) | bidir(SRV)         双方向につながる組があれば成立
;;; bidir(SRV) は host(SRV) → link(SRV,SRV,LOOPBACK) → bidir(SRV) で導ける。
;;; 上の例と同じ形で、述語と定数の名前だけが違う。
;;; ======================================================================

(defun %bidirectional-link-premises ()
  (let ((x (vterm 'x)) (y (vterm 'y)) (p (vterm 'p)) (q (vterm 'q)) (h (vterm 'h))
        (srv (constant 'SRV)))
    (list (%fact 'host 'SRV)
          (clause (list (%neg 'host h) (%pos 'link h h (constant 'LOOPBACK))))
          (clause (list (%neg 'link x y p) (%neg 'link y x q) (%pos 'bidir srv))))))

(test clover.tests.resolution.false-unknown.not-condensable.bidirectional-link-proved
      ;; 1対1の包摂を入れる前は :unknown。「経路なし」という誤った答えにあたる。
      (is (eq :proved
              (%status (%fact 'bidir 'SRV)
                       (%bidirectional-link-premises)
                       *control-budget-seconds*)))
      ;; 途中の事実は、直す前から PROVABLE。
      (is (eq :proved
              (%status (%fact 'link 'SRV 'SRV 'LOOPBACK)
                       (%bidirectional-link-premises)
                       *control-budget-seconds*))))


;;; ======================================================================
;;; 乱数問題
;;; ======================================================================

(defun %split (string char)
  (loop :with start := 0
        :for pos := (position char string :start start)
        :collect (string-trim " " (subseq string start pos))
        :while pos
        :do (setf start (1+ pos))))

(defun %load-random-problems ()
  "各行を (問題番号 問いの文字列 導けるか 問いの節 前提の節のリスト) にして返す。"
  (let ((path (asdf:system-relative-pathname
                :clover
                "tests/resources/horn_random/problems.txt")))
    (with-open-file (in path :external-format :utf-8)
      (loop :for line := (read-line in nil)
            :while line
            :unless (string= "" (string-trim " " line))
            :collect (destructuring-bind (number premises query answer) (%split line #\#)
                       (list (parse-integer number)
                             query
                             (string= answer "T")
                             ;; 問いは否定のない単位節なので、前提と同じ読み方でよい
                             (parse-premise-logical-expression query)
                             (mapcar #'parse-premise-logical-expression
                                     (%split premises #\;))))))))

(defvar *random-problems* nil
  "乱数問題のキャッシュ。最初に使うときに読み込む。")

(defun %random-problems ()
  (or *random-problems*
      (setf *random-problems* (%load-random-problems))))

(defun %random-problem (number query)
  (or (find-if (lambda (problem)
                 (and (= number (first problem))
                      (string= query (second problem))))
               (%random-problems))
      (error "random problem #~D ~A is not found" number query)))

(defun %random-statuses (problems timeout)
  "problems の各問いについて (問題 . status) を返す。"
  (loop :for problem :in problems
        :collect (destructuring-bind (number query provable target premises) problem
                   (declare (ignore number query provable))
                   (cons problem (%status target premises timeout)))))

(defun %with-status (status results)
  (remove status results :key #'cdr :test-not #'eq))

(defun %report (label results)
  "results を標準出力に列挙して、そのまま返す。"
  (when results
    (format t "~&[~A] ~D件:~%" label (length results))
    (loop :for ((number query) . status) :in results
          :do (format t "~&    #~D ~A => ~S~%" number query status)))
  results)

(defun %statuses-of (numbers-and-queries timeout)
  (%random-statuses
    (loop :for (number query) :in numbers-and-queries
          :collect (%random-problem number query))
    timeout))

(test clover.tests.resolution.false-unknown.random.control.corpus-size
      ;; 対照: 乱数問題が欠けずに読めていること(導ける3,876問、導けない10,000問)。
      ;; 下の全問テストが、問題を読めずに空振りで通ることを防ぐ。
      (let ((problems (%random-problems)))
        (is (= 13876 (length problems)))
        (is (= 3876 (count-if #'third problems)))
        (is (= 10000 (count-if-not #'third problems)))
        (is (= 5000 (length (remove-duplicates (mapcar #'first problems)))))))

(test clover.tests.resolution.false-unknown.random.unknown-since-last-literal-selection
      ;; 直す前は4問とも :unknown。リテラルの選択が末尾固定だった頃から
      ;; 取りこぼしていた問い。14番は計画書の「通すべきテスト」に載っている。
      (let ((results (%statuses-of '((14   "pd(CB,CA)")
                                     (906  "pb(CC)")
                                     (1407 "pd(CB,CA)")
                                     (3985 "pb(CA)"))
                                   *control-budget-seconds*)))
        (is (= 4 (length results)))
        (is (null (%report "provable but not proved"
                           (remove :proved results :key #'cdr))))))

(test clover.tests.resolution.false-unknown.random.unknown-since-select-literal
      ;; 直す前は3問とも :unknown。末尾固定の頃は PROVABLE だったが、リテラルの
      ;; 選択規則(clover.selection:select-literal)の導入で、多対1の包摂に
      ;; 当たる経路を通るようになった問い。選択規則と枝刈りの誤りが干渉する例。
      (let ((results (%statuses-of '((2649 "pc(CA,CA)")
                                     (2939 "pd(CA,CC)")
                                     (3424 "pc(CC,CC)"))
                                   *control-budget-seconds*)))
        (is (= 3 (length results)))
        (is (null (%report "provable but not proved"
                           (remove :proved results :key #'cdr))))))

(test clover.tests.resolution.false-unknown.random.problem-3981-proved
      ;; 直す前は10秒では止まらず :timeout(30秒でも止まらない)。
      ;; 8段ほどの深い導出が要る問い。証明の途中のゴールが多対1の包摂で消され、
      ;; 残った経路ではゴールが13〜14リテラルまで伸びて包摂の判定が重くなる。
      ;; 凝縮と1対1の包摂の試作では12ミリ秒、1対1の包摂だけの試作では約1秒で PROVABLE。
      ;; 所要時間は環境に左右されるので、ここでは答えだけを緩い制限時間で確かめる
      ;; (凝縮そのものは tests/src/simplify.lisp の単体テストで確かめる)。
      (let ((results (%statuses-of '((3981 "pc(CC,CA)"))
                                   *control-budget-seconds*)))
        (is (null (%report "provable but not proved"
                           (remove :proved results :key #'cdr))))))

(test clover.tests.resolution.false-unknown.random.provable.no-false-unknown
      ;; 完了条件: 導ける3,876問で、誤った unknown が0件。
      ;; 直す前は7件(#14 #906 #1407 #2649 #2939 #3424 #3985)。
      ;;
      ;; ここで数えるのは :unknown だけ。制限時間内に止まらなかった問い(:timeout)は
      ;; 「証明がないと答えた」わけではないので、参考として表示するにとどめる
      ;; (直す前は #3981 の1件。これは上の problem-3981-proved で確かめる)。
      (let* ((problems (remove-if-not #'third (%random-problems)))
             (results (%random-statuses problems *random-budget-seconds*)))
        (is (= 3876 (length results)))
        (%report "provable but timeout (for reference)" (%with-status :timeout results))
        (is (null (%report "provable but unknown" (%with-status :unknown results))))))

(test clover.tests.resolution.false-unknown.random.unprovable.control.no-false-proved
      ;; 対照: 導けない10,000問で、誤った PROVABLE が0件(直す前から0件)。
      ;; 枝刈りを直しても、健全性が保たれていることの固定。
      ;;
      ;; あわせて、止まらない問いが増えないことを確かめる。直す前は9問で、
      ;; 凝縮と1対1の包摂の試作でも9問。枝刈りを失うと281問に増える。
      (let* ((problems (remove-if #'third (%random-problems)))
             (results (%random-statuses problems *random-budget-seconds*))
             (timeouts (%with-status :timeout results)))
        (is (= 10000 (length results)))
        (is (null (%report "unprovable but proved" (%with-status :proved results))))
        (format t "~&[unprovable] ~D timeouts in ~D seconds (limit ~D)~%"
                (length timeouts) *random-budget-seconds* *unprovable-timeout-limit*)
        (when (< *unprovable-timeout-limit* (length timeouts))
          (%report "unprovable and timeout" timeouts))
        (is (<= (length timeouts) *unprovable-timeout-limit*))))


;;; ======================================================================
;;; 枝刈りが残っていることの確認 (clover-plan.md「テストで使うモデル」)
;;;   循環する規則では、同じゴールが繰り返し現れる。直した後も、経路のない問いが
;;;   1秒以内に unknown になること(過去のゴールによる枝刈りを失うと、乱数問題では
;;;   止まらない問いが9問から281問に増える)。
;;; ======================================================================

(defun %symmetry-premises ()
  ;; 対称律
  ;;   !net(x,y) | net(y,x)
  ;;   net(HA,HB)
  (let ((x (vterm 'x)) (y (vterm 'y)))
    (list (clause (list (%neg 'net x y) (%pos 'net y x)))
          (%fact 'net 'HA 'HB))))

(defun %transitivity-b-premises ()
  ;; 推移律B
  ;;   !net(x,y) | reach(x,y)
  ;;   net(HA,HB)  net(HB,HC)  net(HC,HA)
  ;;   !reach(y,z) | !net(x,y) | reach(x,z)
  (let ((x (vterm 'x)) (y (vterm 'y)) (z (vterm 'z)))
    (list (clause (list (%neg 'net x y) (%pos 'reach x y)))
          (%fact 'net 'HA 'HB)
          (%fact 'net 'HB 'HC)
          (%fact 'net 'HC 'HA)
          (clause (list (%neg 'reach y z) (%neg 'net x y) (%pos 'reach x z))))))

(test clover.tests.resolution.false-unknown.pruning.control.symmetry
      ;; 対照: 対称律。net(HB,HA) は導け、net(HA,HC) は1秒以内に unknown。
      ;; ゴールは !net(HA,HC) → !net(HC,HA) → !net(HA,HC) と循環する。
      ;; 今のゴールが過去のゴールと同じ(変種)ときは、今のゴールが過去のゴールを消し、
      ;; 状態が以前と同じになるので、探索(A*)の訪問済みの検査で止まる。
      (is (eq :proved
              (%status (%fact 'net 'HB 'HA)
                       (%symmetry-premises)
                       *control-budget-seconds*)))
      (is (eq :unknown
              (%status (%fact 'net 'HA 'HC)
                       (%symmetry-premises)
                       *budget-seconds*))))

(test clover.tests.resolution.false-unknown.pruning.control.transitivity-b
      ;; 対照: 推移律B。reach(HA,HC) は導け、reach(HA,HD) は1秒以内に unknown。
      (is (eq :proved
              (%status (%fact 'reach 'HA 'HC)
                       (%transitivity-b-premises)
                       *control-budget-seconds*)))
      (is (eq :unknown
              (%status (%fact 'reach 'HA 'HD)
                       (%transitivity-b-premises)
                       *budget-seconds*))))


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

(test clover.tests.resolution.false-unknown.vendor.control.five-queries
      ;; 対照: 委託先アカウントの5つの問いが、計画書の付録の表と同じ答えになる
      ;; (直す前から通る)。
      (flet ((status (host design)
               (%status (%fact 'on host) (%vendor-premises design) *control-budget-seconds*)))
        (is (eq :proved  (status 'HYPERVISOR :flawed)))
        (is (eq :proved  (status 'BACKUP     :flawed)))
        (is (eq :unknown (status 'HYPERVISOR :fixed)))
        (is (eq :unknown (status 'BACKUP     :fixed)))
        (is (eq :proved  (status 'FILESRV    :fixed)))))
