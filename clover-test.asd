#|
  This file is a part of clover project.
  Copyright (c) 2018 moratori
|#


#|
  To execute clover test,
  1. load clover-test      : (ql:quickload :clover-test)
  2. in-package clover-test: (in-package :clover-test)
  3. run tests             : (run)
|#

(defsystem "clover-test"
  :author "moratori"
  :license ""
  :depends-on (:clover
               :1am
               #+sbcl :sb-cover
               )
  :components ((:module "tests"
                :components
                ((:file "test-util")
                 (:module "src"
                  :components
                  ((:module "lib"
                    :components
                    ((:file "parallel")
                     (:module "search"
                      :components
                      ((:file "iddfs")
                       (:file "astar")
                       (:file "dfs")))))
                   (:module "ui"
                    :components
                    ((:file "batch")
                     (:file "repl")))
                   (:module "unification"
                    :components
                    ((:file "unify")
                     (:file "substitute")))
                   (:module "match"
                    :components
                    ((:file "matcher")
                     (:file "instantiate")))
                   (:file "converter")
                   (:file "clover")
                   (:file "prove")
                   (:file "types")
                   (:file "subsumption")
                   (:file "logical-predicates")
                   (:file "termorder")
                   (:file "rename")
                   (:file "simplify")
                   (:file "selection")
                   (:file "resolution")
                   (:file "resolution-prolog-corpus")
                   (:file "resolution-literal-selection")
                   (:file "resolution-false-unknown")
                   (:file "resolution-mode-decision")
                   (:file "forward-chaining")
                   (:file "rewrite")
                   (:file "criticalpair")
                   (:file "completion")
                   (:file "multicompletion")
                   (:file "completion-corpus")
                   (:file "completion-corpus-rules")
                   (:file "rendertree")
                   (:file "parser"))))))
  :description "Test system for clover")
