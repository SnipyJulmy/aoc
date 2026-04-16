(add-to-load-path "../../shared")

(use-modules (aoc)
  (ice-9 match)
  (srfi srfi-1))

;; increment the value at key, put one if key not found
(define (alist-inc alist key)
  (acons key (+ 1 (or (assoc-ref alist key) 0)) (alist-delete key alist equal?)))

(define (move char pos)
  (match (list char pos)
    ((#\^ (x . y)) (cons x (+ y 1)))
    ((#\v (x . y)) (cons x (- y 1)))
    ((#\> (x . y)) (cons (+ x 1) y))
    ((#\< (x . y)) (cons (- x 1) y))))

(define (step acc char)
  (match-let* (((pos tbl) acc)
               (next (move char pos)))
    (list next (alist-inc tbl next))))

(define (step-robot acc char)
  (match-let* (((pos1 pos2 tbl) acc)
               (next (move char pos1)))
    (list pos2 next (alist-inc tbl next))))

(define (main args)
  (match-let* (
               (filename (cadr args))
               (tbl1 '(((0 . 0) . 1)))
               (tbl2 '(((0 . 0) . 2)))
               ((_ house-presents) (file-char-foldl filename (list (cons 0 0) tbl1) step))
               ((_ _ house-presents2) (file-char-foldl filename (list (cons 0 0) (cons 0 0) tbl2) step-robot))
               (score1 (length house-presents))
               (score2 (length house-presents2)))
    (format #t "score 1 : ~a~%" score1)
    (format #t "score 2 : ~a~%" score2)))

(main (command-line))
