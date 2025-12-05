(import (chicken io))
(import (chicken string))
(import (chicken sort))
(import srfi-1)

(define (in-range? range x)
  (cond ((< x (car range)) #f)
        ((> x (cdr range)) #f)
        (else #t)))

(define (in-a-range? ranges x)
  (any (cut in-range? <> x) ranges))

(define (parse-ranges lines)
  (map (lambda (line)
         (let ([l (string-split line "-")])
           (cons (string->number (car l))
                 (string->number (cadr l)))))
       lines))

(define (parse-items lines)
  (map string->number lines))

(define (parse-input)
  (let* ([lines (read-lines)]
         [first (member "" (reverse lines))]
         [second (member "" lines)]
         [ranges (parse-ranges (cdr first))]
         [items (parse-items (cdr second))])
    (values ranges items)))

(define (part1) 
  (call-with-values 
    parse-input 
    (lambda (ranges items)
      (count (cut in-a-range? ranges <>) items))))

(define (range<? r1 r2)
  (< (car r1) (car r2)))

(define (part2-helper ranges)
  (let* ([sorted (sort ranges range<?)])
    (let loop ([i 0] ;; last id counted
               [total 0]
               [ranges-left sorted])
      (let* ([r (if (null? ranges-left) '() (car ranges-left))])
        (cond 
          ((null? r) total)
          ((<= (car r) i)
            ;; its range is part of what we already counted
            (loop (max i (cdr r)) (+ total (max 0 (- (cdr r) i))) (cdr ranges-left) ))
          (else
            ;; its in its own range
            (loop (cdr r) (+ total (add1 (- (cdr r) (car r)))) (cdr ranges-left) ))
          )
        ))
    ))

(define (part2) 
  (call-with-values 
    parse-input 
    (lambda (ranges items)
      (part2-helper ranges))))

(define ((run name proc))
  (print name ": " (proc)))

(with-input-from-file "sample.txt" (run "part 1 (sample)" part1))
(with-input-from-file "sample.txt" (run "part 2 (sample)" part2))

(with-input-from-file "input.txt" (run "part 1" part1))
(with-input-from-file "input.txt" (run "part 2" part2))
