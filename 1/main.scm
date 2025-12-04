(import (chicken io))

(define (add-mod100 a b) (modulo (+ a b) 100))

(define (process-input1 state in)
  (apply (lambda (pos zero-count)
           (let* ((dir (string-ref in 0))
                  (amount (string->number (substring in 1)))
                  (new-pos (cond 
                             ((char=? dir #\L) (add-mod100 pos (- amount)))
                             ((char=? dir #\R) (add-mod100 pos amount))
                             (else (error "invalid dir" dir))
                             ))
                  (new-zero-count (if (= new-pos 0) (+ zero-count 1) zero-count)))
             (list new-pos new-zero-count))
           ) 
         state))

(define (count-zeroes pos amount) 
  (let ((new-pos (+ pos amount)))
    (abs (floor (/ new-pos 100)))
    ))

(define (process-input2 state in)
  (apply (lambda (pos zero-count)
           (let* ((dir (string-ref in 0))
                  (amount (string->number (substring in 1)))
                  (adj-amount (cond 
                             ((char=? dir #\L) (- amount))
                             ((char=? dir #\R) amount)
                             (else (error "invalid dir" dir))
                             ))
                  )
             (list (add-mod100 pos adj-amount) 
                   (+ zero-count (count-zeroes pos adj-amount))))
           ) 
         state))

(define (puzzle1)
  (foldl process-input1 (list 50 0) (read-lines)))

(define (puzzle2)
  (foldl process-input2 (list 50 0) (read-lines)))

(define ((label name proc))
  (print name ": " (proc)))

(with-input-from-file "sample.txt" (label "puzzle 1 (sample)" puzzle1))
(with-input-from-file "input.txt" (label "puzzle 1" puzzle1))
(with-input-from-file "sample.txt" (label "puzzle 2 (sample)" puzzle2))
(with-input-from-file "input.txt" (label "puzzle 2" puzzle2))
