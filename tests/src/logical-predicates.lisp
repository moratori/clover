(defpackage clover.tests.logical-predicates
  (:use :cl
        :clover.types
        :clover.logical-predicates
        :1am)
  (:import-from :clover.equality
                :term=
                :term/=
                :literal=))
(in-package :clover.tests.logical-predicates)



(test clover.tests.logical-predicates.term=
      (is (term= (vterm 'x) (vterm 'x)))
      (is (term/= (vterm 'x) (vterm 'y)))
      (is (term= (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y))))) 
                 (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y)))))))
      (is (term/= (fterm 'f (list (vterm 'x) (fterm 'g (list (vterm 'y))))) 
                      (fterm 'f (list (vterm 'x) (fterm 'h (list (vterm 'y)))))))
      )


(test clover.tests.logical-predicates.clause-subset.test1
      (is (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))
                (literal t   'R (list (vterm 'x)))))))
      (is (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))
                (literal nil 'R (list (vterm 'x)))))))
      (is (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                (literal nil 'Q (list (vterm 'x)))
                (literal t   'R (list (vterm 'x)))))))
      (is (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                (literal nil 'Q (list (vterm 'x)))
                (literal nil 'R (list (vterm 'x)))))))
      )

(test clover.tests.logical-predicates.clause-subset.test2
      (is (not (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'y) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))
                (literal t   'R (list (vterm 'x))))))))
      (is (not (clause-subset
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'z)))))
            (clause 
              (list
                (literal nil 'P (list (vterm 'x) (vterm 'y)))
                (literal nil 'Q (list (vterm 'x)))
                (literal nil 'R (list (vterm 'x))))))))
      (is (not (clause-subset
                 (clause 
                   (list
                     (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                     (literal nil 'Q (list (vterm 'x)))))
                 (clause 
                   (list
                     (literal nil 'S (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                     (literal nil 'T (list (vterm 'x)))
                     (literal t   'R (list (vterm 'x))))))))
      (is (not (clause-subset
                 (clause 
                   (list
                     (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'y)))))
                     (literal nil 'Q (list (vterm 'x)))))
                 (clause 
                   (list
                     (literal nil 'P (list (vterm 'x) (fterm 'f (list (vterm 'z)))))
                     (literal nil 'Q (list (vterm 'x)))
                     (literal nil 'R (list (vterm 'x))))))))
      )


(test clover.tests.logical-predicates.literal=

      (is (literal= (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))
                    (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))))

      (is (not (literal= (literal nil 'P (list (vterm 'x) (vterm 'w) (vterm 'z)))
                         (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z))))))
      
      (is (not (literal= (literal t 'P (list (vterm 'x) (vterm 'w) (vterm 'z)))
                         (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z))))))

      (is (not (literal= (literal nil 'P (list (vterm 'x) (vterm 'w) (vterm 'z) (fterm 'f (list (vterm 'v)))))
                         (literal nil 'P (list (vterm 'x) (vterm 'y) (vterm 'z))))))
      )

(test clover.tests.logical-predicates.horn-p

      (is (horn-p (clause (list (literal nil 'P nil)))))
      (is (horn-p (clause (list (literal nil 'P nil)
                                       (literal t 'Q nil)
                                       (literal t 'R nil)))))
      (is (not (horn-p (clause (list (literal nil 'P nil)
                                            (literal nil 'Q nil)
                                            (literal t 'R nil))))))
      (is (clause-set (list (clause (list (literal nil 'P nil))))))
      (is (clause-set (list (clause (list (literal nil 'P nil)))
                            (clause (list (literal t 'Q nil)))))) 
      )


(test clover.tests.logical-predicates.include-law-of-exclude-middle-p

      (is (include-law-of-exclude-middle-p
            (clause (list (literal nil 'P (list (fterm 'g (list (vterm 'x)))))
                          (literal t 'P   (list (fterm 'g (list (vterm 'x)))))))))

      (is (not (include-law-of-exclude-middle-p
                 (clause (list (literal nil 'P (list (fterm 'g (list (vterm 'x)))
                                                     (fterm 'h (list (vterm 'x)))))
                               (literal t 'P   (list (fterm 'g (list (vterm 'x))))))))))

      (is (not (include-law-of-exclude-middle-p
                 (clause (list 
                           (literal nil 'P   (list (fterm 'g (list (vterm 'x)))))
                           (literal t 'P (list (fterm 'g (list (vterm 'x)))
                                                 (fterm 'h (list (vterm 'x))))))))))

      )
