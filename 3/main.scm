(import (chicken io))
(import (chicken string))

(define (joltage-at line i)
  (let* ([c (string-ref line i)]
         [num (char->integer c)])
    (- num (char->integer #\0))
    ))

(define (largest-joltage line from to)
  (let loop ([i from]
             [largest-i from])
    (if (< i to)
      (if (> (joltage-at line i) (joltage-at line largest-i))
        (loop (+ i 1) i)
        (loop (+ i 1) largest-i))
      largest-i)
    ))

(define (max-joltage line)
  (let* ([len (string-length line)]
         [first-i (largest-joltage line 0 (sub1 len))]
         [second-i (largest-joltage line (add1 first-i) len)]
         [first (joltage-at line first-i)]
         [second (joltage-at line second-i)])
    (+ (* first 10) second)
    ))

(define (max-joltage12 line)
  (let loop ([i 0]
             [total 0]
             [start 0])
    (if (< i 12)
      (let* ([len (string-length line)]
             [batteries-left (- 11 i)]
             [end (- len batteries-left)]
             [largest-i (largest-joltage line start end)])
        (loop (add1 i) 
              (+ (* total 10) (joltage-at line largest-i)) 
              (add1 largest-i)))
      total)
    ))

(define (part1)
  (foldl (lambda (total line)
           (+ total (max-joltage line))) 
         0 (read-lines)))

(define (part2)
  (foldl (lambda (total line)
           (+ total (max-joltage12 line))) 
         0 (read-lines)))

(define ((run name proc))
  (print name ": " (proc)))

(with-input-from-file "sample.txt" (run "part 1 (sample)" part1))
(with-input-from-file "sample.txt" (run "part 2 (sample)" part2))
(with-input-from-file "input.txt" (run "part 1" part1))
(with-input-from-file "input.txt" (run "part 2" part2))
