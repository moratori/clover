(defpackage clover.types
  (:use :cl
        :clover.lib.search.common
        :clover.conditions
        )
  (:import-from :clover.parameters
                :*parsed-symbol-intern-package*)
  (:export
        :logical-expression
        :clause-set
        :clause-set.clauses
        :clause-set.resolution-mode
        :clause
        :clause.literals
        :clause.parent1
        :clause.parent2
        :clause.unifier
        :clause.clause-type
        :clause.used-cnt
        :clause-from
        :literal
        :literal.negation
        :literal.predicate
        :literal.args
        :term
        :vterm
        :vterm.var
        :vterm.original-str
        :fterm
        :fterm.fsymbol
        :fterm.args
        :constant
        :constant.value
        :equation
        :equation.negation
        :equation.left
        :equation.right
        :unifier
        :unifier.src
        :unifier.dst
        :unifier-set
        :unifier-set.unifiers
        :binding
        :binding.src
        :binding.dst
        :binding-set
        :binding-set.bindings
        :equation-set
        :equation-set.equations
        :rewrite-rule
        :rewrite-rule.src
        :rewrite-rule.dst
        :rewrite-rule-set
        :rewrite-rule-set.rewrite-rules
        :function-symbol-ordering
        :function-symbol-ordering.ordering
        :mkbtt-form
        :mkbtt-form.value
        :mkbtt-var-form
        :mkbtt-var-form.value
        :mkbtt-rules-form
        :mkbtt-rules-form.value
        :mkbtt-comment-form
        :mkbtt-comment-form.value
        :prove-status
        :prove-engine
        :prove-input
        :prove-input.target
        :prove-input.premises
        :prove-input.completed-rewrite-rule-set
        :prove-input.timeout-seconds
        :prove-input.print-stream
        :prove-result
        :prove-result.prove-status
        :prove-result.prove-engine
        :prove-result.elapsed-seconds
        :prove-result.supporting-info
        :prove-result.completed-rewrite-rule-set
        :prove-result.function-symbol-ordering
  ))
(in-package :clover.types)


(defun %%clause-set (obj)
  (and
    (listp obj)
    (every (lambda (x)
             (typep x 'clause))
           obj)))

(deftype %clause-set ()
  '(satisfies %%clause-set))


(defun %%clause (obj)
  (and
    (listp obj)
    (every (lambda (x)
             (typep x 'literal))
           obj)))

(deftype %clause ()
  '(satisfies %%clause))


(defun %%equation-set (obj)
  (and
    (listp obj)
    (every (lambda (x)
             (typep x 'equation))
           obj)))

(deftype %equation-set ()
  '(satisfies %%equation-set))


(defun %%unifier-set (obj)
  (and
    (listp obj)
    (every (lambda (x)
             (typep x 'unifier))
           obj)))

(deftype %unifier-set ()
  '(satisfies %%unifier-set))


(defun %%binding-set (obj)
  (and
    (listp obj)
    (every (lambda (x)
             (typep x 'binding))
           obj)))

(deftype %binding-set ()
  '(satisfies %%binding-set))


(defun %%rewrite-rule-set (obj)
  (and
    (listp obj)
    (every (lambda (x)
             (typep x 'rewrite-rule))
           obj)))

(deftype %rewrite-rule-set ()
  '(satisfies %%rewrite-rule-set))


(defun %%args (obj)
  (or (null obj)
      (and
          (listp obj)
          (every (lambda (x) (typep x 'term)) obj))))

(deftype %args ()
  '(satisfies %%args))


(defun %%clause-type (obj)
  (and
    (typep obj 'symbol)
    (or
      (eq obj :conseq)
      (eq obj :premise)
      (eq obj :center)
      (eq obj :resolvent))))

(deftype %clause-type ()
  '(satisfies %%clause-type))

(defun %%function-symbol-ordering (obj)
  (or (null obj)
      (and
          (listp obj)
          (every (lambda (x) (typep x 'symbol)) obj))))

(deftype %function-symbol-ordering ()
  '(satisfies %%function-symbol-ordering))

(defun %%mkbtt-var-type (obj)
  (or (null obj)
      (and
          (listp obj)
          (every (lambda (x) (typep x 'vterm)) obj))))

(deftype %mkbtt-var-type ()
  '(satisfies %%mkbtt-var-type))


(defun %%mkbtt-form-type (obj)
  (or
    (null obj)
    (and (listp obj)
         (every 
           (lambda (x)
             (or (typep x 'mkbtt-var-form)
                 (typep x 'mkbtt-comment-form)
                 (typep x 'mkbtt-rules-form)))
           obj))))

(deftype %mkbtt-form-type ()
  '(satisfies %%mkbtt-form-type))

(deftype prove-status ()
  '(member :proved :disproved :unknown :timeout))

(deftype prove-engine ()
  '(member :resolution :forward-chaining :rewriting :none))


(defstruct term)

(defstruct (vterm
             (:print-object
               (lambda (object stream)
                 (format stream "~A" (string-downcase (symbol-name (vterm.var object))))))
             (:include term)
             (:constructor vterm (var &optional original-str))
             (:conc-name vterm.))
  "変数項を表現する構造体
   シンボルを保持する"
   (var (error "default value required") :type symbol :read-only t)
  ; mkbtt形式をパースする際に、大文字小文字を区別する必要があることから
  ; 元の文字列を保持する
   (original-str "" :type string :read-only t))

(defstruct (fterm
             (:print-object
               (lambda (object stream)
                 (let* ((fsymbol (fterm.fsymbol object))
                        (fsymbol-name (symbol-name fsymbol))
                        (args    (fterm.args object)))
                   (if (null args)
                     (format stream "~A" (string-upcase fsymbol-name))
                     (format stream "~A(~{~A~^,~})" (string-downcase fsymbol-name) args)))))
             (:include term)
             (:constructor %fterm (fsymbol args))
             (:conc-name fterm.))
  "関数項を表現する構造体
   関数項のシンボルと引数を保持する"
   (fsymbol (error "default value required") :type symbol :read-only t)
   (args    (error "default value required") :type %args  :read-only t))

(defstruct (constant
             (:include fterm)
             (:print-object
              (lambda (object stream)
                (format stream "~A"
                        (string-upcase (symbol-name (constant.value object))))))
             (:constructor constant
              (fsymbol &aux (args nil)))
             (:conc-name constant.))
  "定数(引数なしのfterm)を表す構造体"
  (value fsymbol :type symbol)
  )

(defun fterm (fsymbol args)
  (if (null args)
      (constant fsymbol)
      (%fterm fsymbol args)))

(defstruct (unifier
             (:print-object
               (lambda (object stream)
                 (format stream "~A->~A"
                         (unifier.src object)
                         (unifier.dst object))))
             (:constructor unifier (src dst))
             (:conc-name unifier.))
  "
  書き換え元、書き換え先を保持する。srcは必ずvterm

  単一化子(両方向)を保持する目的で使用する
  "
   (src (error "default value required") :type vterm :read-only t)
   (dst (error "default value required") :type term  :read-only t))


(defstruct (unifier-set
             (:print-object
               (lambda (object stream)
                 (format stream "{~{~A~^,~}}"
                         (unifier-set.unifiers object))))
             (:constructor unifier-set (unifiers))
             (:conc-name unifier-set.))
  (unifiers nil :type %unifier-set :read-only t))


(defstruct (binding
             (:print-object
               (lambda (object stream)
                 (format stream "~A->~A"
                         (binding.src object)
                         (binding.dst object))))
             (:constructor binding (src dst))
             (:conc-name binding.))
  "
  書き換え元、書き換え先を保持する。srcは必ずvterm

  matchの結果(片方向)を保持するために用いる。
  "
   (src (error "default value required") :type vterm :read-only t)
   (dst (error "default value required") :type term  :read-only t))


(defstruct (binding-set
             (:print-object
               (lambda (object stream)
                 (format stream "{~{~A~^,~}}"
                         (binding-set.bindings object))))
             (:constructor binding-set (bindings))
             (:conc-name binding-set.))
  (bindings nil :type %binding-set :read-only t))


(defstruct (rewrite-rule
             (:print-object
               (lambda (object stream)
                 (format stream "~A -> ~A"
                         (rewrite-rule.src object)
                         (rewrite-rule.dst object))))
             (:constructor rewrite-rule (src dst))
             (:conc-name rewrite-rule.))
  "書き換え規則を保持する。

  unifier構造体との差異は、srcにftermが来ることを許すこと
  例：f (x) -> g (x)
  "
   (src (error "default value required") :type term  :read-only t)
   (dst (error "default value required") :type term  :read-only t))


(defstruct (rewrite-rule-set
             (:print-object
               (lambda (object stream)
                 (format stream "{~{~A~^,~}}"
                         (rewrite-rule-set.rewrite-rules object))))
             (:constructor rewrite-rule-set (rewrite-rules))
             (:conc-name rewrite-rule-set.))
  (rewrite-rules nil :type %rewrite-rule-set :read-only t)) 

(defstruct logical-expression)


(defstruct (literal
             (:print-object
               (lambda (object stream)
                 (let ((negation (literal.negation object))
                       (predicate (literal.predicate object))
                       (args (literal.args object)))
                   (format stream "~A~A(~{~A~^,~})"
                           (if negation "!" "")
                           (string-downcase (symbol-name predicate))
                           args))))
             (:include logical-expression)
             (:constructor literal (negation predicate args))
             (:conc-name literal.))
  "基本論理式を表現する構造体
   否定の有無、述語名、述語の引数を保持する"
   (negation  nil :type boolean :read-only t)
   (predicate nil :type symbol  :read-only t)
   (args      nil :type %args   :read-only t))


(defstruct (clause
             (:print-object
               (lambda (object stream)
                 (cond
                   ((null (clause.literals object))
                    (format stream "□"))
                   (t
                    (format stream "~{~A ~^| ~}"
                         (clause.literals object))))))
             (:include logical-expression)
             (:constructor clause (literals &optional parent1 parent2 unifier clause-type used-cnt))
             (:constructor clause-from
              (base &key 
                    (literals    (clause.literals base))
                    (parent1     (clause.parent1 base))
                    (parent2     (clause.parent2 base))
                    (unifier     (clause.unifier base))
                    (clause-type (clause.clause-type base))
                    (used-cnt    (clause.used-cnt base))))
             (:conc-name clause.))
  "節を表現する構造体
   基本論理式のリストを保持する構造体"
   (literals nil :type %clause :read-only t)
   (parent1  nil :type (or null clause)  :read-only t)
   (parent2  nil :type (or null clause)  :read-only t)
   (unifier  nil :type (or null unifier-set) :read-only t)
   (clause-type :premise :type %clause-type :read-only t)
   (used-cnt 0 :type integer :read-only t))


(defstruct (clause-set
             (:print-object
               (lambda (object stream)
                 (format stream "~{~A~%~}"
                         (clause-set.clauses object))))
             (:include abstract-node)
             (:constructor clause-set (clauses &optional resolution-mode))
             (:conc-name clause-set.))
  "節集合を表現する構造体
   節のリストを保持する"
   (clauses nil :type %clause-set :read-only t)
   (resolution-mode :default :type symbol :read-only t))

(defstruct (equation
             (:include literal)
             (:conc-name equation.)
             (:constructor equation
              (negation left right &aux
                        (predicate (intern "=" *parsed-symbol-intern-package*))
                        (args (list left right))))
             (:print-object
              (lambda (object stream)
                 (let ((negation (literal.negation object))
                       (args (literal.args object)))
                   (format stream "~A ~A ~A"
                           (first args)
                           (if negation "≠" "=")
                           (second args))))))
  "等式または危険対を表す構造体"
  left right
  )

(defstruct (equation-set
             (:print-object
              (lambda (object stream)
                (format stream "{~{~A~^,~}}"
                        (equation-set.equations object))))
             (:constructor equation-set (equations))
             (:conc-name equation-set.))
  "等式の集合を表現する構造体"
  (equations nil :type %equation-set :read-only t))


(defstruct (function-symbol-ordering
             (:print-object
              (lambda (object stream)
                (format stream "~{~A ~^< ~}"
                        (function-symbol-ordering.ordering object))))
             (:constructor function-symbol-ordering (ordering))
             (:conc-name function-symbol-ordering.))
  (ordering nil :type %function-symbol-ordering :read-only t))

(defstruct (mkbtt-form
             (:print-object
               (lambda (object stream)
                 (format stream "~{~A~%~}~%" (mkbtt-form.value object))))
             (:constructor mkbtt-form (value))
             (:conc-name mkbtt-form.))
  (value nil :type %mkbtt-form-type :read-only t))

(defstruct (mkbtt-var-form
             (:print-object
              (lambda (object stream)
                 (format stream "(VAR ~{~A~^ ~})~%"
                         (mkbtt-var-form.value object))))
             (:conc-name mkbtt-var-form.)
             (:constructor mkbtt-var-form (value)))
  (value nil :type %mkbtt-var-type :read-only t))

(defstruct (mkbtt-comment-form
             (:print-object
              (lambda (object stream)
                 (format stream "(COMMENT ~A)~%"
                         (mkbtt-comment-form.value object))))
             (:conc-name mkbtt-comment-form.)
             (:constructor mkbtt-comment-form (value)))
  (value "" :type string :read-only t))

(defstruct (mkbtt-rules-form
             (:print-object
              (lambda (object stream)
                 (format stream "(RULES ~{~A~^ ~})~%"
                         (mkbtt-rules-form.value object))))
             (:conc-name mkbtt-rules-form.)
             (:constructor mkbtt-rules-form (value)))
  (value nil :type (or nil equation-set) :read-only t))


#|
  証明の統一的なインターフェースとして、 prove 関数を定義する予定。
  prove関数への入力、および返却値の型を定義する。
|#
(defstruct (prove-input
             (:conc-name prove-input.)
             (:constructor
              prove-input 
              (target premises completed-rewrite-rule-set timeout-seconds print-stream)))

  ;; 証明したい式そのもの。否定形にするかどうかは、あくまで証明のテクニックになにを用いるか(背理法(反駁)を使うかどうか)に依存する部分。
  ;; 呼び出し側はあくまで、証明したい式そのものを与える。
  ;; 導出原理の場合は、特に注意。ここの節は、 __連言__ の節 (P1 & P2 & ... & Pn) として解釈する。ここ以外のほとんどが、 __選言__ 節 (P1 | P2 | ... | Pn)であることと対照的なので特に注意 
  (target (error "must be required") :type (or clause equation) :read-only t)

  (premises nil :type (or null clause-set equation-set) :read-only t)
  (completed-rewrite-rule-set nil :type (or null rewrite-rule-set) :read-only t)
  (timeout-seconds nil :type  (or null (real (0))) :read-only t)
  (print-stream nil :type (or null (eql t) stream) :read-only t))

(defstruct (prove-result
             (:conc-name prove-result.)
             (:constructor 
              prove-result 
              (prove-status prove-engine elapsed-seconds supporting-info completed-rewrite-rule-set function-symbol-ordering))) 
  (prove-status :unknown :type prove-status :read-only t)
  (prove-engine (error "must be required") :type prove-engine :read-only t)
  (elapsed-seconds 0 :type (real 0) :read-only t)
  (supporting-info nil :read-only t) ;; 証明の裏付けとなる情報を設定する。prove-engineの値を元に解釈する。
  (completed-rewrite-rule-set nil :type (or null rewrite-rule-set) :read-only t)
  (function-symbol-ordering nil :type (or null function-symbol-ordering) :read-only t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
