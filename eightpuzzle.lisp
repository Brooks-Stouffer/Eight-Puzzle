
; Brooks Stouffer
; Lab 4: 8-Part puzzle 
; Dr. Hogg
; Due: 09-16-2025
; 1)

(defun goal-state (lst)
  (equal lst '(1 2 3 8 E 4 7 6 5)))

; 2)

(defun get-direction(lst)
(cond
((equal (car lst) 'L) 'L)
((equal (car lst) 'R) 'R)
((equal (car lst) 'D) 'D)
((equal (car lst) 'U) 'U)
(t nil)
))
; 3)

(defun get-state (lst)
(cond
((equal (car lst) 'L) (car (cdr lst)))
((equal (car lst) 'R) (car (cdr lst)))
((equal (car lst) 'U) (car (cdr lst)))
((equal (car lst) 'D) (car (cdr lst)))
(T (cadr lst))
))


; 4)

(defun same-state(lst1 lst2)
(cond
    ((or (equal lst1 nil) (equal lst2 nil)) nil)
    ((equal (cadr lst1) (cadr lst2)) t)
    (t nil)))

; 5)

(defun path (lst)
  (cond
    ((equal lst nil) nil)
    ((equal (car (car lst)) nil) nil)
    (t (append (path (cdr lst)) (list (car (car lst)))))
))

; 6)

(defun remove-redundant (lst1 lst2)
  (cond
    ((equal lst1 nil) nil)
    ((equal lst2 nil) lst1)
    ((state-in-list (car lst1) lst2)
     (remove-redundant (cdr lst1) lst2))
    (t (cons (car lst1) (remove-redundant (cdr lst1) lst2)))))

(defun state-in-list (move lst2)
  (cond
    ((equal lst2 nil) nil)
    ((same-state move (car lst2)) t)
    (t (state-in-list move (cdr lst2)))))


; 7)
; find-empty helper function to find position of E in the list (0-8)
(defun find-empty (lst)
  (find-empty-helper lst 0)
)


; find-empty-helper 
(defun find-empty-helper (lst pos)
  (cond
    ((null lst) nil)
    ((equal (car lst) 'E) pos)
    (T (find-empty-helper (cdr lst) (+ pos 1)))
  )
)


; get-nth helper function to get element at position n in list
(defun get-nth (lst n)
  (cond
    ((null lst) nil)
    ((= n 0) (car lst))
    (T (get-nth (cdr lst) (- n 1)))
  )
)


; replace-nth helper function to replace element at position n with new value
(defun replace-nth (lst n new-val)
  (replace-nth-helper lst n new-val 0)
)


; replace-nth-helper helper to replace-nth 
(defun replace-nth-helper (lst n new-val current-pos)
  (cond
    ((null lst) '())
    ((= current-pos n) (cons new-val (cdr lst)))
    (T (cons (car lst) (replace-nth-helper (cdr lst) n new-val (+ current-pos 1))))
  )
)


; swap-positions helper function to swap two positions in a list
(defun swap-positions (lst pos1 pos2)
  (let ((val1 (get-nth lst pos1))
        (val2 (get-nth lst pos2)))
    (replace-nth (replace-nth lst pos1 val2) pos2 val1)
  )
)


; try-move will check if move is valid and return the resulting state, 
; or nil if invalid
(defun try-move (direction empty-pos state)
  (cond
    ((and (equal direction 'U) (>= empty-pos 3))
     (swap-positions state empty-pos (- empty-pos 3)))
    
    ((and (equal direction 'D) (<= empty-pos 5))
     (swap-positions state empty-pos (+ empty-pos 3)))
    
    ((and (equal direction 'L) (not (member empty-pos '(0 3 6))))
     (swap-positions state empty-pos (- empty-pos 1)))
    
    ((and (equal direction 'R) (not (member empty-pos '(2 5 8))))
     (swap-positions state empty-pos (+ empty-pos 1)))
    
    (T nil)
  )
)


; make-move helper to create a move if the resulting state is valid
(defun make-move (direction state)
  (let ((empty-pos (find-empty state)))
    (let ((new-state (try-move direction empty-pos state)))
      (cond
        ((null new-state) nil)
        (T (list direction new-state))
      )
    )
  )
)


; remove-nils helper to remove nil values from a list
(defun remove-nils (lst)
  (cond
    ((null lst) '())
    ((null (car lst)) (remove-nils (cdr lst)))
    (T (cons (car lst) (remove-nils (cdr lst))))
  )
)


; Main moves function takes a state and returns the list of possible
; moves the state can have
(defun moves (state)
  (let ((empty-pos (find-empty state)))
    (cond
      ((null empty-pos) '()) 
      (T (remove-nils 
           (list
             (make-move 'U state)
             (make-move 'D state)
             (make-move 'L state)
             (make-move 'R state))))
    )
  )        
)

; 8) 

(defun make-open-init(lst)
  (cond
    ((equal lst nil) nil)
    (t (list (list (list nil lst))))
  )
)

; 9) (

(defun extend-path(path)
  (cond 
    ((equal path nil) nil)
    (t (extended-helper (remove-redundant (moves (get-state (car path))) path) path))
  )
)


(defun extended-helper(moves path)
  (cond 
    ((equal moves nil) nil)
    (t (cons (cons (car moves) path) (extended-helper (cdr moves) path)))  
  )
)

; 10

(defun search-bfs(lst)
  (cond 
    ((equal lst nil) nil)
    ((goal-state (get-state (car (car lst)))) (path (car lst)))
    (t (search-bfs (append (cdr lst) (extend-path (car lst)))))
  )
)

; 11 

(defun search-dfs-fd (lst depth)
  (cond
    ((null lst) nil)
    ((> (length (car lst)) (+ depth 1)) (search-dfs-fd (cdr lst) depth))
    ((goal-state (get-state (car (car lst)))) (path (car lst)))
    (T (search-dfs-fd (append (extend-path (car lst)) (cdr lst)) depth))
  )
)

; 12

(defun search-id(lst &optional (depth 0))
  (if
      (search-dfs-fd lst depth) 
      (search-dfs-fd lst depth)
    (search-id lst (+ 1 depth))
  )
)


; 13

(defun out-of-place (lst)
    (cond
      ((null lst) nil)
      (T (out-of-place-helper lst '(1 2 3 8 E 4 7 6 5) 0))
    )
)

(defun out-of-place-helper (current-state goal-state count)
  (cond 
    ((null current-state) count)
    ((equal (car current-state) 'E) (out-of-place-helper (cdr current-state) (cdr goal-state) count))
    ((not (equal (car current-state) (car goal-state)))
     (out-of-place-helper (cdr current-state) (cdr goal-state) (+ count 1)))
    (T (out-of-place-helper (cdr current-state) (cdr goal-state) count))
  )
)

; 14

(defun out-of-place-f (path)
  (cond 
    ((equal path nil) nil)
    (t (out-of-place-f-helper path 0))
  )
)

(defun out-of-place-f-helper (patha counter)
  (cond 
    ((null patha) count)
    (T (+ (length (path patha)) (out-of-place (car (cdr (car patha))))))
  )
)


; 15

(defun manhattan(state)
  (cond
    ((null state) nil)
    (t (manhattan-helper state '(1 2 3 8 E 4 7 6 5) 0 0))
  )
)

(defun manhattan-helper (state goal count currentPos)
  (cond
    ((null state) count)
    ((equal (car state) 'E) (manhattan-helper (cdr state) (cdr goal) count (+ 1 currentPos)))
    ((equal (car state) (car goal)) (manhattan-helper (cdr state) (cdr goal) count (+ 1 currentPos)))
    (t (manhattan-helper (cdr state) (cdr goal)
     (+ count (get-distance currentPos (find-pos (car state) '(1 2 3 8 E 4 7 6 5))))
     (+ 1 currentPos)))
  ) 
)

(defun find-pos (val lst &optional (index 0))
  (cond
  ((equal lst nil) index)
  ((equal val (car lst)) index)
  (t (find-pos val (cdr lst) (+ 1 index)))
  )
)

(defun get-distance (pos1 pos2)
  (let ((row1 (floor pos1 3))
        (row2 (floor pos2 3))
        (col1 (mod pos1 3))
        (col2 (mod pos2 3)))
        (+ (abs (- row1 row2)) (abs (- col1 col2)))
  )
)


; 16

(defun manhattan-f (path1)
  (cond 
    ((null path1) nil)
    (T (+ (length (path path1)) (manhattan (car (cdr (car path1))))))
  )
)

; 17

(defun better (f)
  (lambda (path1 path2)
    (cond 
      ((null path1) nil)
      ((null path2) T)
      (T (<= (funcall f path1) (funcall f path2))))
  )
)

;18

(defun search-a* (lst f)
  (cond 
    ((null lst) nil)
    ((goal-state (get-state (car (car lst)))) (path (car lst)))
    (T (search-a*
        (merge 'list 
        (cdr lst)
        (sort (extend-path (car lst)) (better f)) (better f))
      f))
  )
)



;19

(defun sss(initial &key (type 'BFS) (depth 7) (f #'out-of-place-f))
  (cond
   ((eq type 'BFS) (search-bfs (make-open-init initial)))
   ((eq type 'DFS) (search-dfs-fd (make-open-init initial) depth))
   ((eq type 'ID)  (search-id (make-open-init initial)))
   ((eq type 'A*)  (search-a* (make-open-init initial) f))
  )
)

; PERFORMANCE COMPARISON: A* with Different Heuristics
; 
; Test Case: (8 5 1 2 E 6 3 4 7)
; 
; RESULTS:
; - BFS: Failed (overflow - ran out of memory)
; - DFS (depth=7): Failed (solution needs 22 moves, way beyond depth limit)
; - ID: Failed (took forever, had to stop it)
; - A* with out-of-place-f: Failed (overflow - too many nodes to track)
; - A* with manhattan-f: SUCCESS Found solution in 22 moves
;   Solution: (L D R R U L U R D L L D R R U L L U R R D L)
;
; ANALYSIS:
; 1. Which finds solutions faster?
;    Manhattan A* blows out-of-place A* out of the water. It searches way
;    fewer nodes because it's smarter about estimating distance - it actually
;    calculates how far each tile needs to move on the grid instead of just
;    counting "wrong tiles." For this particular puzzle, Manhattan was the
;    only one that could actually finish without crashing or timing out.
;
; 2. Which finds better solutions?
;    They both find optimal solutions with the same path length. Since both
;    heuristics are admissible (never overestimate cost), they're guaranteed
;    to find the shortest path. The real difference is how fast they get there,
;    not the quality of the solution itself.
;
; CONCLUSION:
; Manhattan distance is clearly the best choice for Eight-Puzzle. It guides
; the search much more effectively, keeps memory usage reasonable, and still
; guarantees you'll find the optimal solution. Out-of-place just can't handle
; the harder puzzles without choking on the massive search space.
