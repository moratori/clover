(defpackage clover.tests.clover
  (:use :cl
        :clover.parameters
        :clover.clover
        :clover.types
        :clover.resolution
        :1am)
  (:import-from :clover.equality
                :rewrite-rule-set=)
  (:import-from :clover.rename
                :rename-for-human-readable-printing)
  )
(in-package :clover.tests.clover)


(test clover.tests.clover.finish
         
        (is (clover.clover::finish 
              (clause-set (list (clause nil) 
                                (clause (list (literal t 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))))
                                (clause (list (literal t 'Pred1 (list (vterm 'x) (vterm 'y) (vterm 'z)))
                                              (literal nil 'Pred2 (list (vterm 'x) (vterm 'y) (vterm 'z)))
                                              (literal nil 'Pred3 nil)))))))
        (is (clover.clover::finish 
              (clause-set (list  (clause (list (literal t 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))))
                                 (clause nil)
                                 (clause (list (literal t 'Pred1 (list (vterm 'x) (vterm 'y) (vterm 'z)))
                                               (literal nil 'Pred2 (list (vterm 'x) (vterm 'y) (vterm 'z)))
                                               (literal nil 'Pred3 nil)))))))
        
        (is (not (clover.clover::finish (clause-set (list (clause (list (literal t 'P (list (vterm 'x) (vterm 'y) (vterm 'z)))))
                                                          (clause (list (literal t 'Pred1 (list (vterm 'x) (vterm 'y) (vterm 'z)))
                                                                        (literal nil 'Pred2 (list (vterm 'x) (vterm 'y) (vterm 'z)))
                                                                        (literal nil 'Pred3 nil))))))))
        )



(defparameter *simple-test-clause-set* (list 
(clause-set (list  (clause (list (literal t 'P nil))
                           nil nil nil :conseq)
                                  (clause (list (literal nil 'P nil)))))

(clause-set (list  (clause (list (literal nil 'P nil) (literal nil 'P nil)))
                   (clause (list (literal nil 'P nil) (literal t 'Q nil)))
                   (clause (list (literal t 'P nil))
                           nil nil nil :conseq
                           )))

(clause-set (list  (clause (list (literal nil 'P nil)))
                                  (clause (list (literal t 'P nil) (literal nil 'Q nil)))
                                  (clause (list (literal t 'Q nil))
                                          nil nil nil :conseq)))
(clause-set (list  (clause (list (literal t 'R (list (vterm 'x) (vterm 'y)))
                                                (literal t 'R (list (vterm 'y) (vterm 'x)))
                                                (literal nil 'P (list (vterm 'x)))))
                                  (clause (list (literal t 'R (list (vterm 'x) (vterm 'y)))
                                                (literal t 'R (list (vterm 'y) (vterm 'x)))
                                                (literal nil 'P (list (vterm 'y)))))
                                  (clause (list (literal nil 'R (list (constant 'A )
                                                                      (constant 'B )))))
                                  (clause (list (literal nil 'R (list (constant 'B )
                                                                      (constant 'A )))))
                                  (clause (list (literal t 'P (list (vterm 'x))))
                                          nil nil nil :conseq)))
(clause-set (list  (clause (list (literal nil 'LEN (list (constant 'NIL )
                                                                        (constant 'ZERO )))))
                                  (clause (list (literal t 'LEN (list (vterm 'c)
                                                                      (vterm 'n)))
                                                (literal nil 'LEN (list (fterm 'CONS (list (vterm 'e)
                                                                                           (vterm 'c)))
                                                                        (fterm 'SUCC (list (vterm 'n)))))))
                                  (clause (list (literal t 'LEN (list (fterm 'CONS (list (constant 'A) 
                                                                                         (fterm 'CONS (list (constant 'B) (constant 'NIL)))))
                                                                      (vterm 'x))))
                                          nil nil nil :conseq)))
(clause-set (list  (clause (list (literal nil 'P (list (vterm 'u)
                                                                      (vterm 'z)
                                                                      (vterm 'w)))
                                                (literal t   'P (list (vterm 'w)
                                                                      (vterm 'z)
                                                                      (vterm 'u)))))
                                  (clause (list (literal nil 'P (list (constant 'C )
                                                                      (constant 'A )
                                                                      (constant 'B )))))
                                  (clause (list (literal t   'P (list (constant 'B )
                                                                      (constant 'A )
                                                                      (constant 'C ))))
                                          nil nil nil :conseq)))
(clause-set (list (clause (list (literal t   'P (list (constant 'B )
                                                                  (constant 'A )
                                                                  (constant 'C ))))
                          nil nil nil :conseq)
                              (clause (list (literal nil 'P (list (vterm 'x)
                                                                  (vterm 'x)
                                                                  (constant 'E )))))
                              (clause (list (literal nil 'P (list (constant 'C )
                                                                  (vterm 'z)
                                                                  (constant 'A )))
                                            (literal t   'P (list (constant 'B )
                                                                  (vterm 'z)
                                                                  (constant 'E )))))
                              (clause (list (literal nil 'P (list (vterm 'x)
                                                                  (vterm 'v)
                                                                  (vterm 'w)))
                                            (literal t   'P (list (vterm 'x)
                                                                  (vterm 'w)
                                                                  (vterm 'v)))))
                              (clause (list (literal nil 'P (list (vterm 'u)
                                                                  (vterm 'z)
                                                                  (vterm 'w)))
                                            (literal t   'P (list (vterm 'w)
                                                                  (vterm 'z)
                                                                  (vterm 'u)))))
                              ))
(clause-set 
                    (list (clause 
                            (list (literal nil 'LEN (list (constant 'NIL)
                                                          (constant 'ZERO ))))
                            nil nil nil)
                          (clause 
                            (list (literal t 'LEN (list (vterm 'c)
                                                        (vterm 'n)))
                                  (literal nil 'LEN (list (fterm 'CONS (list (vterm 'e)
                                                                             (vterm 'c)))
                                                          (fterm 'SUCC (list (vterm 'n))))))
                            nil nil nil)
                          (clause 
                            (list (literal t 'LEN (list (fterm 'CONS (list (constant 'A ) 
                                                                           (fterm 'CONS (list (constant 'B ) (constant 'NIL )))))
                                                        (vterm 'x)))) nil nil nil :conseq)))
(clause-set (list  (clause (list (literal t 'P (list (constant 'C )
                                                                 (constant 'B )
                                                                 (constant 'A ))))
                           nil nil nil :conseq) 
                               (clause (list (literal nil 'P (list (constant 'A )
                                                                   (constant 'B )
                                                                   (constant 'C )))))
                               (clause (list (literal nil 'P (list (vterm 'x)
                                                                   (constant 'E )
                                                                   (vterm 'x)))))
                               (clause (list (literal nil 'P (list (vterm 'x)
                                                                   (vterm 'x)
                                                                   (constant 'E )))))
                               (clause (list (literal nil 'P (list (vterm 'u)
                                                                   (vterm 'z)
                                                                   (vterm 'w)))
                                             (literal t   'P (list (vterm 'y)
                                                                   (vterm 'z)
                                                                   (vterm 'v)))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'y)
                                                                   (vterm 'u)))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'v)
                                                                   (vterm 'w)))))))
(clause-set (list  (clause (list (literal nil 'P (list (vterm 'x)
                                                                   (constant 'E )
                                                                   (vterm 'x)))))
                               (clause (list (literal t 'P (list (constant 'B )
                                                                 (constant 'A )
                                                                 (constant 'C ))))
                                       nil nil nil :conseq) 
                               (clause (list (literal nil 'P (list (constant 'C )
                                                                   (constant 'A )
                                                                   (constant 'B )))))
                               (clause (list (literal nil 'P (list (vterm 'x)
                                                                   (vterm 'x)
                                                                   (constant 'E)))))
                               (clause (list (literal nil 'P (list (vterm 'u)
                                                                   (vterm 'z)
                                                                   (vterm 'w)))
                                             (literal t   'P (list (vterm 'y)
                                                                   (vterm 'z)
                                                                   (vterm 'v)))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'y)
                                                                   (vterm 'u)))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'v)
                                                                   (vterm 'w)))))))
(clause-set (list  (clause (list (literal nil 'P (list (constant 'E )
                                                                   (vterm 'x)
                                                                   (vterm 'x)))))

                               (clause (list (literal nil 'P (list (vterm 'x )
                                                                   (vterm 'x )
                                                                   (constant 'E ))))) 

                               (clause (list (literal nil 'P (list (constant 'C )
                                                                   (constant 'B )
                                                                   (constant 'A )))))

                               (clause (list (literal t 'P (list (constant 'C )
                                                                 (constant 'A )
                                                                 (constant 'B ))))
                                       nil nil nil :conseq)

                               (clause (list (literal nil 'P (list (vterm 'x)
                                                                   (vterm 'v)
                                                                   (vterm 'w)))
                                             (literal t   'P (list (vterm 'y)
                                                                   (vterm 'z)
                                                                   (vterm 'v)))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'y)
                                                                   (vterm 'u)))
                                             (literal t   'P (list (vterm 'u)
                                                                   (vterm 'z)
                                                                   (vterm 'w)))))))

(clause-set (list  (clause (list (literal t 'member (list (vterm 'x) (constant 'NIL)))))
                   (clause (list (literal nil 'member (list (vterm 'x) (fterm 'cons (list (vterm 'x) (vterm 'y)))))))
                   (clause (list (literal t 'member (list (vterm 'x) 
                                                          (vterm 'y)))
                                 (literal nil 'member (list (vterm 'x) 
                                                            (fterm 'cons (list (vterm 'z) (vterm 'y)))))
                                 ))
                   (clause (list (literal t 'member (list (constant 'A)
                                                          (fterm 'cons (list (constant 'C)
                                                                             (fterm 'cons (list (constant 'B)
                                                                                                (fterm 'cons (list (constant 'A) (constant 'NIL))))))))))
                           nil nil nil :conseq
                           )))

))


(defparameter *difficult-test-clause-set* (list

(clause-set (list  
              (clause (list (literal t 'P (list (constant 'C )
                                                (constant 'A )
                                                (constant 'B ))))
                      nil nil nil :conseq)

              (clause (list (literal nil 'P (list (constant 'E )
                                                  (vterm 'x)
                                                  (vterm 'x)))))

              (clause (list (literal nil 'P (list (vterm 'x )
                                                  (vterm 'x )
                                                  (constant 'E ))))) 

              (clause (list (literal nil 'P (list (constant 'A)
                                                  (constant 'B )
                                                  (constant 'C)))))

              (clause (list (literal nil 'P (list (vterm 'x )
                                                  (constant 'E )
                                                  (vterm 'x )))))

              (clause (list (literal nil 'P (list (vterm 'x)
                                                  (vterm 'v)
                                                  (vterm 'w)))

                            (literal t   'P (list (vterm 'y)
                                                  (vterm 'z)
                                                  (vterm 'v)))

                            (literal t   'P (list (vterm 'x)
                                                  (vterm 'y)
                                                  (vterm 'u)))

                            (literal t   'P (list (vterm 'u)
                                                  (vterm 'z)
                                                  (vterm 'w)))))

              (clause (list (literal nil 'P (list (vterm 'u)
                                                  (vterm 'z)
                                                  (vterm 'w)))

                            (literal t   'P (list (vterm 'y)
                                                  (vterm 'z)
                                                  (vterm 'v)))

                            (literal t   'P (list (vterm 'x)
                                                  (vterm 'y)
                                                  (vterm 'u)))

                            (literal t   'P (list (vterm 'x)
                                                  (vterm 'v)
                                                  (vterm 'w)))))))


(clause-set (list

              (clause (list 
                        (literal t 'F (list (fterm 's (list (fterm 's (list (fterm 's (list (constant 'Z )))))))
                                            (fterm 's (list (fterm 's (list (fterm 's (list (fterm 's (list (fterm 's (list (fterm 's (list (constant 'Z ))))))) )))))))))
                      nil nil nil :conseq)

              (clause (list (literal nil 'P (list (constant 'Z )
                                                  (vterm 'x)
                                                  (vterm 'x)))))

              (clause (list (literal nil 'M (list (vterm 'x )
                                                  (constant 'Z )
                                                  (constant 'Z ))))) 

              (clause (list (literal nil 'F (list (constant 'Z )
                                                  (fterm 's (list (constant 'Z )))))))

              (clause (list (literal nil 'P (list (fterm 's (list (vterm 'x)))
                                                  (vterm 'y)
                                                  (fterm 's (list (vterm 'z)))))

                            (literal t   'P (list (vterm 'x)
                                                  (vterm 'y)
                                                  (vterm 'z)))))

              (clause (list (literal nil 'M (list (vterm 'm)
                                                  (fterm 's (list (vterm 'n)))
                                                  (vterm 'p)))
                            (literal t   'M (list (vterm 'm)
                                                  (vterm 'n)
                                                  (vterm 'k)))
                            (literal t   'P (list (vterm 'k)
                                                  (vterm 'm)
                                                  (vterm 'p)))))

              (clause (list (literal nil 'F (list (fterm 's (list (vterm 'k)))
                                                  (vterm 'r)))
                            (literal t   'F (list (vterm 'k)
                                                  (vterm 'm)))
                            (literal t   'M (list (vterm 'm)
                                                  (fterm 's (list (vterm 'k)))
                                                  (vterm 'r)))))))


(clause-set (list  (clause (list (literal nil 'P (list (constant 'A )
                                                                   (constant 'B )
                                                                   (constant 'C )))))
                               (clause (list (literal t   'P (list (constant 'B )
                                                                   (constant 'A )
                                                                   (constant 'C ))))
                                       nil nil nil :conseq)
                               (clause (list (literal nil 'P (list (vterm 'x)
                                                                   (constant 'E )
                                                                   (vterm 'x)))))
                               (clause (list (literal nil 'P (list (constant 'E )
                                                                   (vterm 'x)
                                                                   (vterm 'x)))))
                               (clause (list (literal nil 'P (list (vterm 'x)
                                                                   (vterm 'x)
                                                                   (constant 'E )))))
                               (clause (list (literal nil 'P (list (vterm 'u)
                                                                   (vterm 'z)
                                                                   (vterm 'w)))
                                             (literal t   'P (list (vterm 'y)
                                                                   (vterm 'z)
                                                                   (vterm 'v)))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'y)
                                                                   (vterm 'u)))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'v)
                                                                   (vterm 'w)))))
                               (clause (list (literal nil 'P (list (vterm 'x)
                                                                   (vterm 'v)
                                                                   (vterm 'w)))
                                             (literal t   'P (list (vterm 'y)
                                                                   (vterm 'z)
                                                                   (vterm 'v)))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'y)
                                                                   (vterm 'u)))
                                             (literal t   'P (list (vterm 'u)
                                                                   (vterm 'z)
                                                                   (vterm 'w)))))))
))


(defparameter *prepare-resolution-test-data* (list
; snl
(clause-set (list  (clause (list (literal t 'P nil))
                           nil nil nil :conseq)
                                  (clause (list (literal nil 'P nil)))))
;snl (タスク4より前は default)
; 簡約の前は、P | P が正のリテラル2つで Horn 節ではない。
; 簡約の後は、P | P が重複の削除で事実 P になり、P | !Q は(Q が負でしか現れないので)消える。
; 残るのは !P(頂節) と P だけなので、簡約の後で決めると snl。
(clause-set (list  (clause (list (literal nil 'P nil) (literal nil 'P nil)))
                   (clause (list (literal nil 'P nil) (literal t 'Q nil)))
                   (clause (list (literal t 'P nil))
                           nil nil nil :conseq
                           )))
;snl
(clause-set (list  (clause (list (literal nil 'P nil)))
                                  (clause (list (literal t 'P nil) (literal nil 'Q nil)))
                                  (clause (list (literal t 'Q nil))
                                          nil nil nil :conseq)))

;snl
(clause-set (list  (clause (list (literal t 'R (list (vterm 'x) (vterm 'y)))
                                                (literal t 'R (list (vterm 'y) (vterm 'x)))
                                                (literal nil 'P (list (vterm 'x)))))
                                  (clause (list (literal t 'R (list (vterm 'x) (vterm 'y)))
                                                (literal t 'R (list (vterm 'y) (vterm 'x)))
                                                (literal nil 'P (list (vterm 'y)))))
                                  (clause (list (literal nil 'R (list (constant 'A )
                                                                      (constant 'B )))))
                                  (clause (list (literal nil 'R (list (constant 'B )
                                                                      (constant 'A )))))
                                  (clause (list (literal t 'P (list (vterm 'x))))
                                          nil nil nil :conseq)))
;snl
(clause-set (list  (clause (list (literal nil 'LEN (list (constant 'NIL )
                                                                        (constant 'ZERO )))))
                                  (clause (list (literal t 'LEN (list (vterm 'c)
                                                                      (vterm 'n)))
                                                (literal nil 'LEN (list (fterm 'CONS (list (vterm 'e)
                                                                                           (vterm 'c)))
                                                                        (fterm 'SUCC (list (vterm 'n)))))))
                                  (clause (list (literal t 'LEN (list (fterm 'CONS (list (constant 'A) 
                                                                                         (fterm 'CONS (list (constant 'B) (constant 'NIL)))))
                                                                      (vterm 'x))))
                                          nil nil nil :conseq)))
;snl (タスク4より前は default)
; 簡約の前は、!P | Q | R が正のリテラル2つで Horn 節ではない。
; 簡約の後は、この節が(R が正でしか現れないので)消える。
; 残るのは !Q(頂節) と P だけなので、簡約の後で決めると snl。
(clause-set (list  (clause (list (literal nil 'P nil)))
                                  (clause (list (literal t 'P nil) (literal nil 'Q nil) (literal nil 'R nil)))
                                  (clause (list (literal t 'Q nil))
                                          nil nil nil :conseq)))
;snl
(clause-set (list              (clause (list (literal nil 'P (list (constant 'Z )
                                                                   (vterm 'x)
                                                                   (vterm 'x)))))

                               (clause (list (literal nil 'M (list (vterm 'x )
                                                                   (constant 'Z )
                                                                   (constant 'Z ))))) 

                               (clause (list (literal nil 'F (list (constant 'Z )
                                                                   (fterm 's (list (constant 'Z )))))))

                               (clause (list (literal t 'F (list (fterm 's (list (fterm 's (list (fterm 's (list (constant 'Z )))))))
			                                         (fterm 's (list (fterm 's (list (fterm 's (list (fterm 's (list (fterm 's (list (fterm 's (list (constant 'Z ))))))) )))))))))
                                       nil nil nil :conseq)


                               (clause (list (literal nil 'P (list (fterm 's (list (vterm 'x)))
                                                                   (vterm 'y)
                                                                   (fterm 's (list (vterm 'z)))))
                                             (literal t   'P (list (vterm 'x)
                                                                   (vterm 'y)
                                                                   (vterm 'z)))))

			        (clause (list (literal nil 'M (list (vterm 'm)
				                                    (fterm 's (list (vterm 'n)))
                                                                    (vterm 'p)))
                                              (literal t   'M (list (vterm 'm)
                                                                    (vterm 'n)
                                                                    (vterm 'k)))
					      (literal t   'P (list (vterm 'k)
                                                                    (vterm 'm)
                                                                    (vterm 'p)))))

				(clause (list (literal nil 'F (list (fterm 's (list (vterm 'k)))
                                                                    (vterm 'r)))
                                              (literal t   'F (list (vterm 'k)
                                                                    (vterm 'm)))
					      (literal t   'M (list (vterm 'm)
                                                                    (fterm 's (list (vterm 'k)))
                                                                    (vterm 'r)))))))
;default
; 前提に負のリテラルだけの節 !member(x,NIL) があり、簡約の後にも残る。
(clause-set (list  (clause (list (literal t 'member (list (vterm 'x) (constant 'NIL)))))
                   (clause (list (literal nil 'member (list (vterm 'x) (fterm 'cons (list (vterm 'x) (vterm 'y)))))))
                   (clause (list (literal t 'member (list (vterm 'x) 
                                                          (vterm 'y)))
                                 (literal nil 'member (list (vterm 'x) 
                                                            (fterm 'cons (list (vterm 'z) (vterm 'y)))))
                                 ))
                   (clause (list (literal t 'member (list (constant 'A)
                                                          (fterm 'cons (list (constant 'C)
                                                                             (fterm 'cons (list (constant 'B)
                                                                                                (fterm 'cons (list (constant 'A) (constant 'NIL))))))))))
                           nil nil nil :conseq
                           )))
))


(test clover.tests.clover.simple
      (setf *save-resolution-history* nil)
      (loop :for target :in *simple-test-clause-set*
            :do
            (progn
              (format t "~%default~%")
              (multiple-value-bind
                  (foundp value) 
                  (time (clover.clover:start-resolution target))
                (is foundp))
              )))

(test clover.tests.clover.difficult
      (setf *save-resolution-history* nil)
      (loop :for target :in *difficult-test-clause-set*
            :do
            (progn
              (format t "~%default~%")
              (multiple-value-bind
                  (foundp value) 
                  (time (clover.clover:start-resolution target))
                (is foundp)))))

(test clover.tests.clover.prepare-resolution
      ;; モードは、簡約の後の節集合で決まる(documents/clover-plan.md タスク4)。
      ;; 2番目と6番目のデータは、Horn 節でない節が簡約で消えるので :snl。
      ;; タスク4より前の期待値は、どちらも :default だった。
      ;; 簡約の後にも Horn 節でない節が残る場合の :default は、
      ;; tests/src/resolution-mode-decision.lisp の control テストで固定している。
      (loop :for target :in *prepare-resolution-test-data*
            :for expected :in (list :snl :snl :snl :snl :snl :snl :snl :default)
            :for converted := (clover.clover::prepare-resolution target)
            :do
            (is (eq expected (clause-set.resolution-mode converted)))))


;;; start-completion — 並列完備化のトップレベル入口。
;;; src 上で clover.multicompletion から clover.clover へ移設され、その後 toplevel-completion から
;;; start-completion へ改名されたため、テストもこちらへ移動・追随させた。
;;; start-resolution / start-trs と同じ「入口（何をトップレベルから呼ぶか）」層に属する。
;;; 内容は移設前の clover.tests.multicompletion 側のテスト（旧名 toplevel-completion）と同一で、
;;; 参照先シンボルのみ clover.clover:start-completion に変更している。
(test clover.tests.clover.start-completion.test1
      (let* ((target
              (equation-set
                (list
                  (equation
                    nil
                    (fterm 'h (list (fterm 'h (list (vterm 'x)))))
                    (fterm 'g (list (vterm 'x)))))))
            (result
              (rename-for-human-readable-printing
                (multiple-value-bind (_1 _2 completed)
                    (start-completion target 10)
                  completed)))
            (expected1 ;; g < h の場合
              (rewrite-rule-set
                (list
                  (rewrite-rule
                    (fterm 'h (list (fterm 'h (list (vterm 'CLOVER.PARSER::X)))))
                    (fterm 'g (list (vterm 'CLOVER.PARSER::X))))
                  (rewrite-rule
                    (fterm 'h (list (fterm 'g (list (vterm 'CLOVER.PARSER::X)))))
                    (fterm 'g (list (fterm 'h (list (vterm 'CLOVER.PARSER::X)))))))))
            (expected2 ;; h < g の場合
              (rewrite-rule-set
                (list
                  (rewrite-rule
                    (fterm 'g (list (vterm 'CLOVER.PARSER::x)))
                    (fterm 'h (list (fterm 'h (list (vterm 'CLOVER.PARSER::x))))))))))
        (is
          (or
            (rewrite-rule-set= result expected1)
            (rewrite-rule-set= result expected2)))))

