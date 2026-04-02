(add-to-load-path "../../shared")

(use-modules
  (aoc)
  (ice-9 regex)
  (ice-9 match)
  (srfi srfi-9)
  (srfi srfi-1))

(define (parse-box line)
  (let ((m (string-match "([0-9]+)x([0-9]+)x([0-9]+)" line)))
    (list
      (string->number (match:substring m 1))
      (string->number (match:substring m 2))
      (string->number (match:substring m 3)))))

(define (box-surface box)
  (match box
    ((l w h) (+ (* 2 l w) (* 2 w h) (* 2 h l)))))

(define (box-smallest-side box)
  (match box
    ((l w h) (+ (* 2 l w) (* 2 w h) (* 2 h l)))))

(define (box-wrapper box)
  (match box ((l w h)
              (let* ((sides (list (* l w) (* w h) (* h l)))
                     (smallest (apply min sides))
                     (surface (fold + 0 (map (lambda (x) (* 2 x)) sides))))
                (+ smallest surface)))))

(define (box-ribbon box)
  (match box ((l w h)
              (let* ((smallest-sides (take (sort box <) 2))
                     (wrapper (fold + 0 (map (lambda (x) (* 2 x)) smallest-sides)))
                     (bow (* l w h)))
                (+ wrapper bow)))))

(define (main args)
  (let* ((boxes (file-map-lines (cadr args) parse-box))
         (score1 (reduce + 0 (map box-wrapper boxes)))
         (score2 (reduce + 0 (map box-ribbon boxes))))
    (format #t "score 1 : ~a~%" score1)
    (format #t "score 2 : ~a~%" score2)))

(main (command-line))
