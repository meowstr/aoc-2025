(import (chicken io))
(import (chicken string))

(define grid-width  0)
(define grid-height 0)
(define grid (vector))

(define (grid-i x y)
  (+ (* y grid-width) x))

(define (grid-ref x y)
  (vector-ref grid (grid-i x y)))

(define (grid-x i)
  (modulo i grid-width))

(define (grid-y i)
  (quotient i grid-width))

(define (strings->grid lines)
  (let* ([width (string-length (car lines))]
         [height (length lines)]
         [grid (foldl (lambda (out line)
                        (append out (string->list line)))
                      (list)
                      lines)])
    (values (list->vector grid) width height)))

(define (roll-at x y)
  (cond ((< x 0) #f)
        ((< y 0) #f)
        ((>= x grid-width) #f)
        ((>= y grid-height) #f)
        ((char=? #\. (grid-ref x y)) #f)
        (else #t)
        ))

(define (bool->int b) (if b 1 0))

(define (accessible? x y) 
  (let* ([neighbors (list (roll-at (+ x -1) (+ y -1)) 
                          (roll-at (+ x 0) (+ y -1))
                          (roll-at (+ x 1) (+ y -1))
                          (roll-at (+ x -1) (+ y 0))
                          (roll-at (+ x 1) (+ y 0))
                          (roll-at (+ x -1) (+ y 1))
                          (roll-at (+ x 0) (+ y 1))
                          (roll-at (+ x 1) (+ y 1)))]
         [count (apply + (map bool->int neighbors))])
    (if (roll-at x y) (< count 4) #f)))

(define (count-rolls local-grid width height)
  (set! grid local-grid)
  (set! grid-width width)
  (set! grid-height height)
  (let loop ([i 0]
             [count 0])
    (if (< i (* width height))
      (if (accessible? (grid-x i) (grid-y i))
        (loop (add1 i) (add1 count))
        (loop (add1 i) count))
      count))
  )

(define (accessible-list)
  (let loop ([i 0]
             [out (list)])
    (if (< i (* grid-width grid-height))
      (if (accessible? (grid-x i) (grid-y i))
        (loop (add1 i) (cons i out))
        (loop (add1 i) out))
      out)))

(define (remove-all index-list)
  (for-each (lambda (i) 
              (vector-set! grid i #\.)) 
            index-list))

(define (count-and-remove)
  (let ([roll-list (accessible-list)])
    (if (null? roll-list) 0
      (begin (remove-all roll-list)
             (+ (length roll-list) (count-and-remove))))))

(define (count-rolls2 local-grid width height)
  (set! grid local-grid)
  (set! grid-width width)
  (set! grid-height height)
  (count-and-remove))

(define (part1)
  (call-with-values (cut strings->grid (read-lines)) count-rolls))

(define (part2)
  (call-with-values (cut strings->grid (read-lines)) count-rolls2))

(define ((run name proc))
  (print name ": " (proc)))

(with-input-from-file "sample.txt" (run "part 1 (sample)" part1))
(with-input-from-file "sample.txt" (run "part 2 (sample)" part2))
(with-input-from-file "input.txt" (run "part 1" part1))
(with-input-from-file "input.txt" (run "part 2" part2))
