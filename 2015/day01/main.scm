(use-modules
  (ice-9 rdelim)
  (ice-9 format)
  (ice-9 match)
  (ice-9 command-line)
  (srfi srfi-1))

(define (file-foldl filename init func)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((ch (read-char port)) (acc init))
        (if (eof-object? ch)
          acc
          (loop (read-char port) (func acc ch)))))))

;; if func returns '(#t value) then early return value
(define (file-find filename init func)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((ch (read-char)) (acc init))
        (if (eof-object? ch)
          acc
          (loop (read-char port) (func acc ch)))))))

(define (find-basement filename)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((ch (read-char port)) (acc 0) (floor 0))
        (if (eof-object? ch) acc
          (match (list floor ch)
            ((0 #\)) (+ acc 1))
            ((f #\)) (loop (read-char port) (+ acc 1) (- floor 1)))
            ((f #\() (loop (read-char port) (+ acc 1) (+ floor 1)))))))))

(define (move-floor floor char)
  (case char
    ((#\() (+ floor 1))
    ((#\)) (- floor 1))
    (else floor)))

(define (main args)
  (let ((score1 (file-foldl (cadr args) 0 move-floor))
        (score2 (find-basement (cadr args))))
    (format #t "score 1 : ~a~%" score1)
    (format #t "score 2 : ~a~%" score2)))

(main (command-line))
