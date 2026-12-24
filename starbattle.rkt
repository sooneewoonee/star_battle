;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname starbattle) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor mixed-fraction #f #t none #f () #t)))
(require "starbattle-provided.rkt")

;;
;; ***************************************************
;; Sunny W
;; CS 135 Fall 2026
;; Assignment 10
;; ***************************************************
;;

;; ---------- Test helpers ----------

;; shorthand for mk-cell
(define (c x y) (mk-cell x y))

;; build a 10x10 grid where every position is 'free
(define empty-grid
  (build-list grid-dim (lambda (row) (build-list grid-dim (lambda (col) 'free)))))

;; filter for free cells
(define (free-cells loc grid)
  (filter (lambda (cell) (symbol=? (get-state grid cell) 'free)) loc))

;; filter for starred cells
(define (star-cells loc grid)
  (filter (lambda (cell) (symbol=? (get-state grid cell) 'star)) loc))

;; blocks every cell in a list
(define (block-all grid loc)
  (foldr (lambda (cell grid) (update-state grid cell 'blck)) grid loc))

;; stars every cell in a list
(define (star-all grid loc)
  (foldr (lambda (cell grid) (update-state grid cell 'star)) grid loc))

;;
;; Question a)
;;

;; ---------- get-state ----------

;; Get the state of the grid at the given cell
;; get-state: Grid Cell -> State
(define (get-state grid cell)
    (index (get-x cell) (index (get-y cell) grid)))

;; ---------- update-state ----------

;; Update the cell of a grid with a new state
;; update-state: Grid Cell State -> Grid
(define (update-state grid cell state)
  (local [(define (replace-lst lst n a)
            (cond
              [(empty? lst) empty]
              [(zero? n) (cons a (rest lst))]
              [else (cons (first lst) (replace-lst (rest lst) (sub1 n) a))]))]
    (replace-lst grid (get-y cell) (replace-lst (index (get-y cell) grid) (get-x cell) state))))

;; ---------- Tests ----------

(define test-grid
  (list
   (list 'star 'free 'free 'free 'free 'free 'free 'free 'free 'free)
   (list 'free 'free 'free 'free 'free 'free 'free 'blck 'free 'free)
   (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
   (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
   (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
   (list 'free 'free 'star 'free 'free 'free 'free 'free 'free 'free)
   (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
   (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
   (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
   (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'blck)))

;; get-state
(check-expect (get-state test-grid (c 0 0)) 'star) 
(check-expect (get-state test-grid (c 9 9)) 'blck)
(check-expect (get-state test-grid (c 2 5)) 'star)
(check-expect (get-state test-grid (c 5 2)) 'free)
(check-expect (get-state test-grid (c 7 1)) 'blck)
(check-expect (get-state test-grid (c 4 4)) 'free)

;; update-state
(check-expect (update-state empty-grid (c 2 5) 'star)
              (list
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'star 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)
               (list 'free 'free 'free 'free 'free 'free 'free 'free 'free 'free)))
(check-expect (get-state (update-state empty-grid (c 0 0) 'blck) (c 0 0)) 'blck)
(check-expect (get-state (update-state empty-grid (c 9 9) 'star) (c 9 9)) 'star)
(check-expect (get-state (update-state test-grid (c 0 0) 'blck) (c 0 0)) 'blck)
(check-expect (get-state (update-state test-grid (c 0 0) 'blck) (c 2 5)) 'star)
(check-expect (update-state test-grid (c 0 0) 'star) test-grid)

;; ---------- Helper function ----------

;; Index onto a list
;; index: Nat (listof Any) -> Any
(define (index n lst)
            (cond [(empty? lst) empty]
                  [(zero? n) (first lst)]
                  [else (index (sub1 n) (rest lst))]))

;; Test
(check-expect (index 2 empty) empty)

;;
;; Question b)
;;

;; ---------- valid-stars? ----------

;; Produces true if all regions have at most two stars
;; valid-stars?: Grid (listof Region) -> Bool
(define (valid-stars? grid lor)
  (local [(define (valid-region? region)
            (<= (length (filter (lambda (x) (symbol=? (get-state grid x) 'star)) region)) 2))]
    (cond
      [(empty? lor) true]
      [(not (valid-region? (first lor))) false]
      [else (valid-stars? grid (rest lor))])))

;; ---------- Tests ----------

(define star-grid
  (star-all empty-grid
            (list (c 0 0) (c 2 0) (c 4 0) 
                  (c 5 4) (c 5 7)
                  (c 8 8))))

(define zero-stars   (list (c 1 1) (c 3 3)))
(define one-star     (list (c 8 8) (c 9 9)))
(define two-stars    (list (c 5 4) (c 5 7) (c 5 1)))
(define three-stars  (list (c 0 0) (c 2 0) (c 4 0)))

(check-expect (valid-stars? star-grid
                            (list zero-stars one-star two-stars)) true)
(check-expect (valid-stars? star-grid
                            (list three-stars one-star)) false)
(check-expect (valid-stars? star-grid
                            (list one-star two-stars three-stars)) false)

(define blocked-grid
  (foldr (lambda (cell g) (update-state g cell 'blck))
         empty-grid
         (list (c 0 5) (c 1 5) (c 2 5))))

(check-expect (valid-stars? blocked-grid (list (list (c 0 5) (c 1 5) (c 2 5)))) true)

(define row-0 (build-list 10 (lambda (x) (c x 0))))
(define col-5 (build-list 10 (lambda (y) (c 5 y))))

(check-expect (valid-stars? star-grid (list row-0)) false)
(check-expect (valid-stars? star-grid (list col-5)) true)
(check-expect (valid-stars? star-grid (list row-0 col-5)) false)

;;
;; Question c)
;;

;; Produces all possible legal cell pairs in a region
;; region-cell-pairs: Region Grid -> (listof (list Cell Cell))
(define (region-cell-pairs region grid)
  (local [(define (cell-pairs loc)
            (cond [(empty? loc) empty]
                  [else (append
                         (map (lambda (x) (list (first loc) x)) (rest loc))
                         (cell-pairs (rest loc)))]))
          (define (legal-pair? pair)
            (or (> (abs (- (get-x (first pair)) (get-x (second pair)))) 1)
                (> (abs (- (get-y (first pair)) (get-y (second pair)))) 1)))]
    (filter legal-pair? (cell-pairs (free-cells region grid)))))

;; ---------- Tests ----------

(define row0-blocked (block-all empty-grid (list (c 0 0) (c 1 0) (c 2 0))))
(check-expect (region-cell-pairs (list (c 0 0) (c 1 0) (c 2 0)) row0-blocked) empty)

(define one-free-grid (block-all empty-grid (list (c 0 0) (c 1 0))))
(check-expect (region-cell-pairs (list (c 0 0) (c 1 0) (c 2 0)) one-free-grid) empty)

(check-expect (region-cell-pairs (list (c 0 0) (c 1 0)) empty-grid) empty)

(check-expect (region-cell-pairs (list (c 4 4) (c 5 5)) empty-grid) empty)

(check-expect (region-cell-pairs (list (c 0 0) (c 5 5)) empty-grid)
              (list (list (c 0 0) (c 5 5))))

(define middle-blocked (block-all empty-grid (list (c 3 0))))
(check-expect (region-cell-pairs (list (c 2 0) (c 3 0) (c 4 0)) middle-blocked)
              (list (list (c 2 0) (c 4 0))))

(check-expect (region-cell-pairs (list (c 0 0) (c 0 1) (c 1 0) (c 2 0)) empty-grid)
              (list (list (c 0 0) (c 2 0))
                    (list (c 0 1) (c 2 0))))

;;
;; Question d)
;;

;; Produce all legal possible “successor” configurations of the current grid
;; neighbours: Region Grid -> (listof Grid)
(define (neighbours region grid)
  (local
    [(define pairs (region-cell-pairs region grid))
     (define (mk-grid-from-pair grid0 pair)
       (local
         [(define grid1 ; step 1: place the stars
            (update-state (update-state grid0 (first pair) 'star) (second pair) 'star))

          (define grid2 ; step 2: block rest of region
            (block-all grid1 (free-cells region grid1)))

          (define grid3 ; step 3: block adjacent cells around star cells
            (local
              [(define (adjacent-cells cell)
                 (list
                  (cell+ cell (c 1 0))
                  (cell+ cell (c -1 0))
                  (cell+ cell (c 0 1))
                  (cell+ cell (c 0 -1))
                  (cell+ cell (c 1 1))
                  (cell+ cell (c 1 -1))
                  (cell+ cell (c -1 1))
                  (cell+ cell (c -1 -1))))
               (define (within-dim loc)
                 (filter (lambda (cell)
                           (and (and (>= (get-x cell) 0)
                                     (<= (get-x cell) (sub1 grid-dim)))
                                (and (>= (get-y cell) 0)
                                     (<= (get-y cell) (sub1 grid-dim))))) loc))]
              (block-all grid2
                         (free-cells (within-dim
                                      (append (adjacent-cells (first pair))
                                              (adjacent-cells (second pair))))
                                     grid2))))

          (define grid4 ; step 4: block full rows and columns if containing 2 stars
            (local [(define (mk-row cell)
                      (build-list grid-dim (lambda (x) (list x (get-y cell)))))
                    (define (mk-col cell)
                      (build-list grid-dim (lambda (y) (list (get-x cell) y))))
                    (define (block-full-lines lines grid)
                      (foldr (lambda (line grid) (cond [(= 2 (length (star-cells line grid)))
                                                        (block-all grid (free-cells line grid))]
                                                       [else grid])) grid lines))
                    (define lines (list (mk-row (first pair)) (mk-row (second pair))
                                        (mk-col (first pair)) (mk-col (second pair))))]
              (cond
                [(valid-stars? grid3 lines) (block-full-lines lines grid3)]
                [else empty])))]
         grid4))]
    (filter cons?
            (foldr (lambda (pair log) (cons (mk-grid-from-pair grid pair) log)) empty pairs))))

;; ---------- Tests ----------

(define test-region
  (list (c 3 5) (c 3 6) (c 4 6) (c 3 7) (c 4 7)))

(check-expect
 (neighbours test-region (star-all empty-grid (list (c 3 3))))
 (list
  (block-all
   (star-all empty-grid (list (c 3 5) (c 4 7) (c 3 3)))
   (list (c 3 6) (c 4 6) (c 3 7) (c 3 0) (c 3 1) (c 3 2) (c 3 4) (c 3 8) (c 3 9)
         (c 2 4) (c 2 5) (c 2 6) (c 4 4) (c 4 5) (c 5 6) (c 5 7) (c 5 8) (c 4 8)))))

(check-expect
 (neighbours test-region (star-all empty-grid (list (c 4 1) (c 4 9))))
 (list
  (block-all
   (star-all empty-grid (list (c 3 5) (c 3 7) (c 4 1) (c 4 9)))
   (list (c 3 6) (c 4 6) (c 4 7) (c 3 0) (c 3 1) (c 3 2) (c 3 3) (c 3 4) (c 3 8)
         (c 3 9) (c 2 4) (c 2 5) (c 2 6) (c 2 7) (c 2 8) (c 4 4) (c 4 5) (c 4 8)))))

(check-expect
 (neighbours test-region (star-all empty-grid (list (c 0 7) (c 9 7)))) empty)

;;
;; Question e)
;;

;; Provide a solution for a 10x10 Star Battle puzzle
;; solve: Str -> Grid
(define (solve puzzle-str)
  (local [(define solved (solve/grid (parse-puzzle-string puzzle-str) empty-grid))]
    (cond [(empty? solved) false]
          [else solved])))

;; solve/grid: (listof Region) Grid -> Grid
(define (solve/grid lor grid)
  (cond
    [(empty? lor) grid]
    [else (local [(define sorted-lor
                    (sort lor (lambda (a b) (< (length (free-cells a grid))
                                               (length (free-cells b grid))))))
                  (define nbrs (neighbours (first sorted-lor) grid))]
            (solve/grids (rest sorted-lor) nbrs))]))

;; solve/grids: (listof Region) (listof Grid) -> Grid
(define (solve/grids lor log)
  (cond
    [(empty? log) empty]
    [else (local [(define solution (solve/grid lor (first log)))]
            (cond [(empty? solution)
                   (solve/grids lor (rest log))]
                  [else solution]))]))

;; ---------- Tests ----------

(define test-puzzle-string
  "AAABBBBCCDAAABCCBCCDAAABCCCCCDAAAACCEEDDFFEEEEEEDDFFFFEGGGGDFFHFFGGGGDIIHHGGGGGDIJJHHHHGGDIJJJJHGGGG")

(define test-puzzle-solution
  (list
   (list 'blck 'blck 'blck 'blck 'blck 'blck 'star 'blck 'star 'blck)
   (list 'blck 'star 'blck 'star 'blck 'blck 'blck 'blck 'blck 'blck)
   (list 'blck 'blck 'blck 'blck 'blck 'star 'blck 'blck 'blck 'star)
   (list 'blck 'blck 'blck 'star 'blck 'blck 'blck 'star 'blck 'blck)
   (list 'blck 'star 'blck 'blck 'blck 'star 'blck 'blck 'blck 'blck)
   (list 'blck 'blck 'blck 'blck 'blck 'blck 'blck 'star 'blck 'star)
   (list 'blck 'blck 'star 'blck 'star 'blck 'blck 'blck 'blck 'blck)
   (list 'star 'blck 'blck 'blck 'blck 'blck 'blck 'blck 'star 'blck)
   (list 'blck 'blck 'star 'blck 'blck 'blck 'star 'blck 'blck 'blck)
   (list 'star 'blck 'blck 'blck 'star 'blck 'blck 'blck 'blck 'blck)))

(check-expect (solve test-puzzle-string) test-puzzle-solution)

(define unsolvable-puzzle-string
  "ABBBBCDDDDABBBBCDDDDABBEECDDDDABBEEEDDDFBBBEEEEDDFBEEEEDDDFFBGGGGGGGFHBGGGGGIIHHJJJJGGGHHHJJJJJGGHHH")

(check-expect (solve unsolvable-puzzle-string) false)
