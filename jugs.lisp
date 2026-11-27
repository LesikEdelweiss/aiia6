;;;; Laboratory work No. 6, variant 1: two jugs (4 L and 3 L).
;;;; State id = 4*x + y (x: big jug 0..4, y: small jug 0..3).
;;;; Goal: exactly 2 L in either jug.  Search: BFS, DFS, greedy, A*,
;;;; backward BFS, and a hybrid prefix search + direct rule.

(defconstant +big+ 4)
(defconstant +small+ 3)
(defconstant +goal-amount+ 2)
(defconstant +width+ (1+ +small+))
(defconstant +state-count+ (* (1+ +big+) +width+))
(defconstant +start+ 0)                                      ; (0,0)
(defconstant +direct-x+ (- +big+ (- +small+ +goal-amount+))) ; 3
(defconstant +benchmark-reps+ 10000)                         ; timing repetitions

(defun pack (x y) (+ (* x +width+) y))
(defun unpack (id) (values (floor id +width+) (mod id +width+)))

(defstruct op name fn)

(defparameter *ops*
  (vector (make-op :name "fill big"
                   :fn (lambda (x y) (when (< x +big+) (pack +big+ y))))
          (make-op :name "fill small"
                   :fn (lambda (x y) (when (< y +small+) (pack x +small+))))
          (make-op :name "empty big"
                   :fn (lambda (x y) (when (plusp x) (pack 0 y))))
          (make-op :name "empty small"
                   :fn (lambda (x y) (when (plusp y) (pack x 0))))
          (make-op :name "pour big->small"
                   :fn (lambda (x y)
                         (when (and (plusp x) (< y +small+))
                           (let ((d (min x (- +small+ y))))
                             (pack (- x d) (+ y d))))))
          (make-op :name "pour small->big"
                   :fn (lambda (x y)
                         (when (and (plusp y) (< x +big+))
                           (let ((d (min y (- +big+ x))))
                             (pack (+ x d) (- y d))))))))

(defconstant +fill-small+ 1)
(defconstant +pour-small-big+ 5)

(defun jug-step (id op)
  (multiple-value-bind (x y) (unpack id)
    (funcall (op-fn (aref *ops* op)) x y)))

(defun jug-successors (id)
  (loop for k from 0 below (length *ops*)
        for next = (jug-step id k)
        when next collect (cons next k)))

(defun jug-goal-p (id)
  (multiple-value-bind (x y) (unpack id)
    (or (= x +goal-amount+) (= y +goal-amount+))))

(defun goal-states ()
  (loop for s below +state-count+ when (jug-goal-p s) collect s))

(defun build-graph ()
  (let ((forward (make-array +state-count+ :initial-element nil))
        (backward (make-array +state-count+ :initial-element nil)))
    (dotimes (s +state-count+)
      (dolist (arc (jug-successors s))
        (push arc (aref forward s))
        (push (cons s (cdr arc)) (aref backward (car arc)))))
    (values (map 'vector #'nreverse forward)
            (map 'vector #'nreverse backward))))

(defun reachable-states (start forward)
  (let ((seen (make-array +state-count+ :initial-element nil))
        (queue (list start)) (result '()))
    (setf (aref seen start) t)
    (loop while queue
          for s = (pop queue)
          do (push s result)
             (dolist (arc (aref forward s))
               (unless (aref seen (car arc))
                 (setf (aref seen (car arc)) t
                       queue (nconc queue (list (car arc)))))))
    (nreverse result)))

(defun make-jug-heuristic (forward goal-p)
  (let ((table (make-array +state-count+ :initial-element 2)))
    (dotimes (s +state-count+)
      (setf (aref table s)
            (cond ((funcall goal-p s) 0)
                  ((some (lambda (arc) (funcall goal-p (car arc)))
                         (aref forward s)) 1)
                  (t 2))))
    (lambda (s) (aref table s))))

(defstruct node state (g 0) parent action)
(defstruct result path actions expanded discovered peak found)

(defun node-chain (node)
  (let ((states '()) (actions '()))
    (loop for n = node then (node-parent n)
          while n
          do (push (node-state n) states)
             (when (node-parent n) (push (node-action n) actions)))
    (values states actions)))

(defun node-priority (node strategy h)
  (ecase strategy
    (:bfs (node-g node))
    (:greedy (funcall h (node-state node)))
    (:astar (+ (node-g node) (funcall h (node-state node))))))

(defun push-child (frontier child strategy)
  (if (eq strategy :dfs) (cons child frontier)
      (nconc frontier (list child))))

(defun run-search (starts goal-p neighbors strategy &key (h (constantly 0)))
  (let ((frontier (mapcar (lambda (s) (make-node :state s)) starts))
        (seen (make-array +state-count+ :initial-element nil))
        (best (make-array +state-count+ :initial-element most-positive-fixnum))
        (expanded 0) (discovered 0) (peak 0) found)
    (dolist (s starts)
      (setf (aref seen s) t (aref best s) 0)
      (incf discovered))
    (setf peak (length frontier))
    (loop while frontier
          for node = (if (eq strategy :dfs)
                         (pop frontier)
                         (progn
                           (setf frontier
                                 (stable-sort frontier #'<
                                              :key (lambda (n)
                                                     (node-priority n strategy h))))
                           (pop frontier)))
          do (cond
               ((and (eq strategy :astar)
                     (> (node-g node) (aref best (node-state node)))) nil)
               ((funcall goal-p (node-state node))
                (setf found node) (return))
               (t
                (incf expanded)
                (let ((arcs (aref neighbors (node-state node))))
                  (when (eq strategy :dfs) (setf arcs (reverse arcs)))
                  (dolist (arc arcs)
                    (let ((next (car arc))
                          (g (1+ (node-g node))))
                      (if (eq strategy :astar)
                          (when (< g (aref best next))
                            (unless (aref seen next)
                              (setf (aref seen next) t) (incf discovered))
                            (setf (aref best next) g)
                            (setf frontier
                                  (push-child frontier
                                              (make-node :state next :g g :parent node
                                                         :action (cdr arc))
                                              strategy)))
                          (unless (aref seen next)
                            (setf (aref seen next) t) (incf discovered)
                            (setf frontier
                                  (push-child frontier
                                              (make-node :state next :g g :parent node
                                                         :action (cdr arc))
                                              strategy))))))
                  (setf peak (max peak (length frontier)))))))
    (multiple-value-bind (path actions) (node-chain found)
      (make-result :path path :actions actions :expanded expanded
                   :discovered discovered :peak peak
                   :found (not (null found))))))

(defun reverse-result (result)
  (make-result :path (reverse (result-path result))
               :actions (reverse (result-actions result))
               :expanded (result-expanded result)
               :discovered (result-discovered result)
               :peak (result-peak result) :found (result-found result)))

(defun direct-tail (id)
  "Direct rule for (3,0): fill the small jug and pour it into the big one;
the big jug takes 1 L, leaving exactly 2 L in the small jug."
  (multiple-value-bind (x y) (unpack id)
    (when (and (= x +direct-x+) (zerop y))
      (let* ((s1 (jug-step id +fill-small+))
             (s2 (and s1 (jug-step s1 +pour-small-big+))))
        (when (and s2 (jug-goal-p s2))
          (values (list s1 s2) (list +fill-small+ +pour-small-big+)))))))

(defun run-hybrid (start forward)
  (let ((prefix (run-search (list start)
                            (lambda (s) (or (jug-goal-p s) (direct-tail s)))
                            forward :bfs)))
    (if (not (result-found prefix))
        prefix
        (let ((last (car (last (result-path prefix)))))
          (if (jug-goal-p last)
              prefix
              (multiple-value-bind (states actions) (direct-tail last)
                (make-result :path (append (result-path prefix) states)
                             :actions (append (result-actions prefix) actions)
                             :expanded (result-expanded prefix)
                             :discovered (result-discovered prefix)
                             :peak (result-peak prefix) :found t)))))))

(defun replay (start actions)
  (let ((state start) (states (list start)))
    (dolist (action actions (nreverse states))
      (setf state (jug-step state action))
      (push state states))))

(defun verify-result (start result)
  (let ((states (replay start (result-actions result))))
    (and (equal states (result-path result))
         (jug-goal-p (car (last states))))))

(defun state-string (id)
  (multiple-value-bind (x y) (unpack id)
    (format nil "(~d,~d)" x y)))

(defun path-string (states actions)
  (with-output-to-string (out)
    (loop for state in states
          for action in actions
          do (format out "~a --~a--> " (state-string state)
                     (op-name (aref *ops* action))))
    (format out "~a" (state-string (car (last states))))))

(defun print-result (label result)
  (unless (result-found result)
    (return-from print-result (format t "~&~a: no solution~%" label)))
  (format t "~&~a: ~d moves, ~d expanded, ~d discovered, peak ~d~%  ~a~%  verified: ~:[no~;yes~]~%"
          label (length (result-actions result)) (result-expanded result)
          (result-discovered result) (result-peak result)
          (path-string (result-path result) (result-actions result))
          (verify-result +start+ result)))

(defun print-comparison (rows)
  (format t "~&Comparison (time: average of ~d runs, microseconds):~%"
          +benchmark-reps+)
  (format t "~&~20@a ~6@a ~9@a ~11@a ~6@a ~10@a ~a~%"
          "Strategy" "Moves" "Expanded" "Discovered" "Peak" "Time, us" "Optimal")
  (loop for (name result time optimal) in rows
        do (format t "~20@a ~6d ~9d ~11d ~6d ~10,1f ~a~%"
                   name (length (result-actions result))
                   (result-expanded result) (result-discovered result)
                   (result-peak result) time optimal)))

(defvar *benchmark-checksum* 0
  "Keeps benchmark results live so the compiler cannot discard the calls.")

(defun benchmark (thunk &optional (reps +benchmark-reps+))
  (let ((start (get-internal-real-time)))
    (loop repeat reps
          do (incf *benchmark-checksum*
                   (result-expanded (funcall thunk))))
    (* 1d6 (/ (- (get-internal-real-time) start) reps
              internal-time-units-per-second))))

(defun write-dot (forward reachable path actions filename)
  (let ((solution (loop for (u v) on path for a in actions collect (cons u v))))
    (with-open-file (out filename :direction :output :if-exists :supersede
                                  :if-does-not-exist :create)
      (format out "// Two jugs: 4 L and 3 L, goal ~d L in either jug.~%digraph jugs {~%  rankdir=LR;~%  node [shape=circle];~%"
              +goal-amount+)
      (dotimes (s +state-count+)
        (format out "  s~d [label=~s~a~a];~%" s (state-string s)
                (cond ((= s +start+) ", shape=box")
                      ((jug-goal-p s) ", peripheries=2") (t ""))
                (if (member s reachable) "" ", style=dashed, color=gray, fontcolor=gray")))
      (dotimes (s +state-count+)
        (dolist (arc (aref forward s))
          (format out "  s~d -> s~d [label=~s~a];~%" s (car arc)
                  (op-name (aref *ops* (cdr arc)))
                  (if (member (cons s (car arc)) solution :test #'equal)
                      ", color=blue, penwidth=2" ""))))
      (format out "}~%"))
    filename))

(defun main ()
  (multiple-value-bind (forward backward) (build-graph)
    (let* ((goal-p #'jug-goal-p)
           (h (make-jug-heuristic forward goal-p))
           (reachable (reachable-states +start+ forward))
           (goals (goal-states))
           (runners
             (list
              (list "BFS" (lambda () (run-search (list +start+) goal-p forward :bfs)) "yes")
              (list "DFS" (lambda () (run-search (list +start+) goal-p forward :dfs)) "no")
              (list "Greedy" (lambda () (run-search (list +start+) goal-p forward
                                                    :greedy :h h)) "no")
              (list "A*" (lambda () (run-search (list +start+) goal-p forward
                                                :astar :h h)) "yes")
              (list "A* (h=0)" (lambda () (run-search (list +start+) goal-p forward
                                                      :astar :h (constantly 0))) "yes")
              (list "Backward BFS"
                    (lambda () (reverse-result
                                (run-search goals (lambda (s) (= s +start+))
                                            backward :bfs))) "yes")
              (list "Hybrid" (lambda () (run-hybrid +start+ forward)) "yes*")))
           (rows '()) (bfs nil))
      (format t "~&Laboratory work No. 6 -- variant 1: two jugs (~d L and ~d L)~%Goal: measure ~d L in either jug.~%"
              +big+ +small+ +goal-amount+)
      (format t "States: ~d total, ~d reachable from ~a; goals: ~d (~d reachable).~%Arcs: ~d.  Goal reachable: ~:[no~;yes~].~%"
              +state-count+ (length reachable) (state-string +start+)
              (length goals) (count-if goal-p reachable)
              (loop for arcs across forward sum (length arcs))
              (some goal-p reachable))
      (format t "~&Heuristic h(s): 0 at a goal, 1 if a successor is a goal, else 2.~%Search results:~%")
      (dolist (runner runners)
        (destructuring-bind (name thunk optimal) runner
          (let ((result (funcall thunk)))
            (print-result name result)
            (when (string= name "BFS") (setf bfs result))
            (push (list name result (benchmark thunk) optimal) rows))))
      (print-comparison (nreverse rows))
      (format t "~&* Hybrid is optimal here; a shortest prefix does not guarantee~%  a shortest total path in general.~%")
      (write-dot forward reachable (result-path bfs) (result-actions bfs) "jugs.dot")
      (format t "~&Graph written to jugs.dot~%"))))

(main)
