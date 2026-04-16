(define-module (aoc)
  #:export
  (file-map-lines filename func)
  #:export
  (file-char-foldl filename init func))

(use-modules
  (ice-9 rdelim))

(define (file-map-lines filename func)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((line (read-line port)) (acc '()))
        (if (eof-object? line)
          (reverse acc)
          (loop (read-line port) (cons(func line) acc)))))))

(define (file-char-foldl filename init func)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((char (read-char port)) (acc init))
        (if (eof-object? char)
          acc
          (loop (read-char port) (func acc char)))))))
