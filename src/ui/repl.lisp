(defpackage clover.ui.repl
  (:use :cl
        :clover.parameters
        :clover.conditions
        :clover.rendertree
        :clover.types
        :clover.parser
        :clover.logical-predicates
        :clover.clover
        :clover.ui.util
        :ppcre
        )
  (:import-from :clover.rename
                :rename-for-human-readable-printing)
  (:export 
    :main
    ))
(in-package :clover.ui.repl)

(defparameter *current-axiomatic-system* nil
  "name of current axiomatic-system")

(defparameter *axiomatic-system-list* nil
  "assoc list of (axiomatic-system-name . clause-set)")

(defparameter *completed-system-list* nil
  "assoc lis of (axiomatic-system-name . rewrite-rule-set)")

(defparameter *render-tree-path-name* nil
  "file path to output refutation tree")

(defparameter *proof-timeout* 15)


(defmethod %perform-command ((command (eql :SKIPP)) args))

(defmethod %perform-command ((command (eql :EXIT)) args)
  (throw 'exit nil))

(defmethod %perform-command ((command (eql :QUIT)) args)
  (throw 'exit nil))

(defmethod %perform-command ((command (eql :HELP)) args)
  (%stdout
   "Available commands:
    :help                    show this help message
    :quit                    exit the REPL
    :def-axiom    <name>     define an axiomatic system named <name>
    :show-axiom              list all currently defined axiomatic systems
    :set-axiom    <name>     switch the current axiomatic system to <name>
    :save-axiom   <path>     save the current axiomatic system to <path>
    :load-axiom   <path>     load axiomatic systems from <path>
    :set-timeout  <second>   The time limit for the proof. The default value is 15 seconds.
    :set-history             keep the resolution history; automatically
                             enabled while the save-tree option is on
    :unset-history           stop keeping the resolution history
    :save-tree    <path>     save the refutation tree as Graphviz code to <path>
    :unsave-tree             stop saving the refutation tree~%"))

(defmethod update-axiomatic-system ((name string) (clause-set clause-set))
  (setf *axiomatic-system-list*
          (cons (cons name clause-set) 
                (remove-if 
                  (lambda (x)
                    (destructuring-bind (current-name . _) x
                      (declare (ignore _))
                      (string= current-name name)))
                  *axiomatic-system-list*))
          *current-axiomatic-system*
          (first (assoc name *axiomatic-system-list* :test #'string=))))

(defmethod update-axiomatic-system ((name string) (rewrite-rule-set rewrite-rule-set))
  (setf *completed-system-list*
          (cons (cons name rewrite-rule-set) 
                (remove-if 
                  (lambda (x)
                    (destructuring-bind (current-name . _) x
                      (declare (ignore _))
                      (string= current-name name)))
                  *completed-system-list*))
          *current-axiomatic-system*
          (first (assoc name *completed-system-list* :test #'string=))))


(defmethod %perform-command ((command (eql :SHOW-AXIOM)) args)
  (loop
    :for (name . ax) :in *axiomatic-system-list*
    :for completed := (assoc name *completed-system-list* :test #'string=)
    :do
    (progn
      (%stdout "=====Axiom: ~A=====~%~A~%" name ax)
      (when completed
        (%stdout "Completed axiom:~%")
        (loop
          :for each :in (rewrite-rule-set.rewrite-rules 
                          (rename-for-human-readable-printing
                            (cdr completed)))
          :do 
          (%stdout "~A~%" each))
        (%stdout "~%")))))


(defmethod %perform-command :around ((command (eql :DEF-AXIOM)) args)
  (cond 
    ((and 
          (= 1 (length args))
          (stringp (first args))
          (scan "[a-zA-Z0-9\.]+" (first args)))
     (call-next-method))
    (t 
     (%stdout "Invalid command argument: ~A~%" args))))


(defmethod %perform-command :around ((command (eql :SET-AXIOM)) args)
  (cond 
    ((and 
          (= 1 (length args))
          (stringp (first args))
          (scan "[a-zA-Z0-9\.]+" (first args)))
     (call-next-method))
    (t 
     (%stdout "Invalid command argument: ~A~%" args))))

(defmethod %perform-command ((command (eql :SET-AXIOM)) args)
  (let ((name (first args)))
    (setf *current-axiomatic-system*
          (first (assoc name *axiomatic-system-list* :test #'string=)))))




(defmethod %perform-command :around ((command (eql :DEFAULT)) args)
  (cond 
    ((and 
          (= 1 (length args))
          (stringp (first args)))
     (call-next-method))
    (t 
     (%stdout "Invalid command argument: ~A~%" args))))


(defmethod %perform-command ((command (eql :DEFAULT)) args)
  (let* ((line (first args))

         (expr (parse-conseq-logical-expression line)) 
         ;; ↑
         ;; ユーザーが入力した式(形式：P1 & P2 & ... & Pn)の
         ;; 否定形(!P1 | !P2 | ... | Pn)が、返される。パーサーレベルでこの変換をしてしまっているのは課題。
         (original-expr (flip-negation expr))
         ;; ↑
         ;; ユーザーが入力した式自体を得るために、否定を行う
         ;; 上述のパーサーレベルの課題を解決すればこの処理は不要。
         ;; なお、original-exprのclauseは連言を意味することに注意

         (axiomatic-system 
           (cdr (assoc *current-axiomatic-system*
                       *axiomatic-system-list* :test #'string=)))
         (clauses
           (when axiomatic-system
             (clause-set.clauses axiomatic-system)))
         (completed
           (cdr (assoc *current-axiomatic-system*
                       *completed-system-list* :test #'string=)))
         (input
           (prove-input
             original-expr
             axiomatic-system
             completed
             *proof-timeout*
             nil ;; todo: ユーザーが変えられるように
             )))

    (when *render-tree-path-name*
      (setf *save-resolution-history* t)) 

    (catch 
      'exit
      (let* ((result
               (handler-case
                   (time (prove input))
                 (clover-toplevel-condition (con)
                   (%stdout "An unexpected error occurred: ~A~%" con)
                   (throw 'exit nil))
                 (condition (con)
                   (%stdout "Caught a signal: ~A~%" con)
                   (%stdout "Process canceled.~%~%")
                   (throw 'exit nil))))
             (prove-status (prove-result.prove-status result))
             (prove-engine (prove-result.prove-engine result))
             (supporting-info (prove-result.supporting-info result))
             (completed-rewrite-rule-set (prove-result.completed-rewrite-rule-set result)))
        (when (and completed-rewrite-rule-set *current-axiomatic-system*)
          (update-axiomatic-system 
            *current-axiomatic-system*
            completed-rewrite-rule-set))
        (case prove-status
          (:proved
           (%stdout "~A under the ~A using engine ~A~%~%" 
                    (make-bold-string "PROVABLE")
                    *current-axiomatic-system*
                    prove-engine)
           (case prove-engine
             (:resolution
              (when *render-tree-path-name*
                (render-refutation-tree supporting-info *render-tree-path-name*))
              (when *save-resolution-history*
                (render-refutation-tree supporting-info *standard-output*)))
             (:rewriting
              (%stdout "~%Irreducible form under the ~A:~%"
                       *current-axiomatic-system*)
              (loop
                :for each :in supporting-info
                :do
                (%stdout "~A~%" each)))
             (otherwise nil)))
          (:disproved
           (%stdout "~A under the axioms ~A using engine ~A~%"
                    (make-bold-string "DISPROVED")
                   *current-axiomatic-system*
                   prove-engine)
           (case prove-engine
             (:rewriting
              (%stdout "~%Irreducible form under the ~A:~%"
                       *current-axiomatic-system*)
              (loop
                :for each :in supporting-info
                :do
                (%stdout "~A~%" each)))))
          (:unknown
           (%stdout "Provability is unknown under the ~A~%~%"
                    *current-axiomatic-system*))
          (:timeout
           (%stdout "The proof process was interrupted due to a timeout."))
          (otherwise
            (%stdout "Unexpected prove status found: ~A~%~%" prove-status)))))))


(defmethod %perform-command :around ((command (eql :SAVE-AXIOM)) args)
  (cond 
    ((and 
          (= 1 (length args))
          (stringp (first args))
          (pathname (first args))
          (scan "[a-zA-Z0-9\.]+" (pathname-name (pathname (first args)))))
     (call-next-method))
    (t 
     (%stdout "Invalid command argument: ~A~%" args))))

(defmethod %perform-command ((command (eql :SAVE-AXIOM)) args)
  (let ((output
          (pathname (first args))))
    (unless *current-axiomatic-system*
      (%stdout "The current axiomatic system is not set."))
    (when *current-axiomatic-system*
      (with-open-file (handle output :direction :output :if-exists :supersede)
        (let ((axiomatic-system
                (cdr 
                  (assoc *current-axiomatic-system*
                         *axiomatic-system-list* :test #'string=))))
          (format handle "~A" axiomatic-system)))
      (%stdout "Save completed.~%"))))


(defmethod %perform-command ((command (eql :DEF-AXIOM)) args)

  (let* ((name (first args))
         (cnt 1) 
         clauses)

    (%stdout "Enter a single '.' to finish the definition.~%")
    (%prompt-def cnt)
    
    (loop
      :for line   = (%read-line-with-sigint-guard)
      :while        (and line (not (string= "."
                                           (string-trim '(#\Space #\Tab #\Newline #\Return) line))))
      :for parsed = (handler-case 
                        (parse-premise-logical-expression line)
                      (expr-parse-error (con)
                        (%stdout "Parser error: ~A~%" con)))
      :do
      (when parsed
        (setf cnt (1+ cnt)
              clauses (push parsed clauses)))
      (%prompt-def cnt))

    (let* ((cs (clause-set clauses)))
      (update-axiomatic-system name cs)))) 

(defmethod %perform-command :around ((command (eql :LOAD-AXIOM)) args)
  (cond 
    ((and 
          (= 1 (length args))
          (stringp (first args))
          (pathname (first args))
          (scan "[a-zA-Z0-9\.]+" (pathname-name (pathname (first args)))))
     (call-next-method))
    (t 
     (%stdout "Invalid command argument: ~A~%" args)))) 

(defmethod %perform-command ((command (eql :LOAD-AXIOM)) args)
  (let* ((input-fname
          (pathname (first args)))
         (fname 
           (pathname-name input-fname)))
    (catch 
      'exit
      (with-open-file (handle input-fname :direction :input :if-does-not-exist nil)
        (unless handle
          (%stdout "File not found: ~A~%" input-fname)
          (throw 'exit nil))
        (when handle
          (let ((clauses
                (loop
                  :for line := (read-line handle nil nil)
                  :while line
                  :for trimmed := (string-trim '(#\Space #\Tab #\Newline #\Return) line)
                  :if (and (> (length trimmed) 0)
                           (char/= (char trimmed 0) #\#))
                  :collect 
                  (handler-case 
                      (parse-premise-logical-expression trimmed)
                    (expr-parse-error (con)
                      (%stdout "Parser error: ~A~%~A~%" con trimmed)
                      (throw 'exit nil))))))

            (update-axiomatic-system fname (clause-set clauses))
            (%stdout "Load completed.~%")))))))


(defmethod %perform-command :around ((command (eql :SAVE-TREE)) args)
  (cond 
    ((and 
          (= 1 (length args))
          (stringp (first args)))
     (call-next-method))
    (t 
     (%stdout "Invalid command argument: ~A~%" args))))


(defmethod %perform-command ((command (eql :SAVE-TREE)) args)
  (setf *render-tree-path-name* (pathname (first args))))

(defmethod %perform-command ((command (eql :UNSAVE-TREE)) args)
  (setf *render-tree-path-name* nil))
 
(defmethod %perform-command ((command (eql :set-history)) args)
  (setf *save-resolution-history* t))

(defmethod %perform-command ((command (eql :unset-history)) args)
  (setf *save-resolution-history* nil))

(defmethod %perform-command ((command (eql :set-timeout)) args)
  (when (< 0 (length args))
    (let ((sec (parse-integer (first args) :junk-allowed t)))
      (when (and sec (< 0 sec))
        (setf *proof-timeout* sec)))))

(defun main ()
  (%perform-command :help nil)
  (%prompt-toplevel *current-axiomatic-system*) 
  (catch 'exit
      (handler-case 
          (loop 
              :for   line           = (%read-line-with-sigint-guard)
              :while line
              :for   trimmed        = (string-trim '(#\Space #\Tab #\Newline #\Return) line)
              :for   (command args) = (multiple-value-list (%parse-input-line trimmed))
              :for   next-method    = (compute-applicable-methods #'%perform-command (list command args))
              :do 
              (handler-case
                  (progn
                    (cond 
                      (next-method
                       (%perform-command command args))
                      (t 
                       (%stdout "Command not found: ~A~%" command))))
                (clover-toplevel-condition (con)
                  (%stdout "~A~%" con)))
              (%prompt-toplevel *current-axiomatic-system*))
          (condition (con)
            (%stdout "An unhandled condition occurred: ~A~%Quitting.~%" con)))))

