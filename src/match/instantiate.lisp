(defpackage clover.match.instantiate
  (:use :cl
        :clover.types 
        :clover.logical-predicates
        )
  (:import-from :clover.equality
              :term=
              :term/=
              :superficial=)
  (:export :apply-binding
           :apply-binding-set))
(in-package :clover.match.instantiate)



(defmethod apply-binding ((vterm vterm) (binding binding))
  (let* ((src (binding.src binding))
         (dst (binding.dst binding))
         (orgstr-vterm (vterm.original-str vterm))
         (orgstr-src   (vterm.original-str src)))
    (cond
      ((string/= orgstr-src "")
       (if (and (term= src vterm)
                (string= orgstr-src orgstr-vterm))
           dst
           vterm))
      (t
       (if (term= src vterm)
           dst
           vterm)))))

(defmethod apply-binding ((constant constant) (binding binding))
  constant)

(defmethod apply-binding ((fterm fterm) (binding binding))
  (fterm
    (fterm.fsymbol fterm)
    (mapcar 
      (lambda (arg)
        (apply-binding arg binding))
      (fterm.args fterm))))

(defmethod apply-binding ((literal literal) (binding binding))
  (literal
    (literal.negation literal)
    (literal.predicate literal)
    (mapcar 
      (lambda (arg)
        (apply-binding arg binding))
      (literal.args literal))))

(defmethod apply-binding ((clause clause) (binding binding))
  (clause-from clause
    :literals 
    (mapcar
      (lambda (literal)
        (apply-binding literal binding))
      (clause.literals clause))))

(defmethod apply-binding ((equation equation) (binding binding))
  (equation
    (equation.negation equation)
    (apply-binding (equation.left equation) binding)
    (apply-binding (equation.right equation) binding)))




;; vterm: x
;; binding-set: x -> y, y -> A
;; --- 
;; result: y
(defmethod apply-binding-set ((vterm vterm) (binding-set binding-set))
  (let ((mapping
          (find-if
            (lambda (b)
              (term= (binding.src b) vterm))
            (binding-set.bindings binding-set))))
    (if mapping
        (binding.dst mapping)
        vterm)))

(defmethod apply-binding-set ((constant constant) (binding-set binding-set))
  constant)

(defmethod apply-binding-set ((fterm fterm) (binding-set binding-set))
  (fterm
    (fterm.fsymbol fterm)
    (mapcar
      (lambda (arg)
        (apply-binding-set arg binding-set))
      (fterm.args fterm))))


(defmethod apply-binding-set ((literal literal) (binding-set binding-set))
  (literal
    (literal.negation literal)
    (literal.predicate literal)
    (mapcar 
      (lambda (arg)
        (apply-binding-set arg binding-set))
      (literal.args literal))))
