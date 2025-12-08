(import (chicken io))
(import (chicken string))
(import srfi-1)

(define (list-split1 pred l)
  (let* ([first (take-while (complement pred) l)]
         [tail (drop-while (complement pred) l)]
         [second (drop-while pred tail)])
    (list first second)
    ))

(define (list-split pred l)
  (let ([x (list-split1 pred (drop-while pred l))])
    (if (null? l) l
      (cons (car x)
            (list-split pred (cadr x))))))

(define (append-each cols row)
  (map cons row 
       (if (null? cols) 
         (make-list (length row) (list)) 
         cols)))

;; return list of token columns
(define (parse)
  (foldl (lambda (out line)
           (append-each out (string-split line)))
         (list)
         (read-lines)))


(define (col-empty? col)
  (every (cut char=? #\space <>) col))

(define (col->numberstr col)
  (list->string (filter char-numeric? (reverse col))))

(define (recombine-digits section)
  (let* ([bottom (map car section)] ;; look at the bottom characters
         [filtered (filter (complement char-whitespace?) bottom)] ;; filter for operator
         [operator (car filtered)] ;; get the operator
         [numbers (map col->numberstr section)]) ;; convert each col of the section to a number
    (cons (make-string 1 operator) numbers)))

;; return list of character columns
(define (parse2)
  (foldl (lambda (out line)
           (append-each out (string->list line)))
         (list)
         (read-lines)))

(define (alien->normal x)
  (map recombine-digits
       (list-split col-empty? x)))

(define (compute col)
  (cond ((string=? "+" (car col)) 
         (foldl + 0 (map string->number (cdr col))))
        ((string=? "*" (car col))
         (foldl * 1 (map string->number (cdr col))))
        (else #f)))

(define (part1) 
  (foldl + 0 (map compute (parse))))


(define (part2) 
  (foldl + 0 (map compute (alien->normal (parse2)))))

(define ((run name proc))
  (print name ": " (proc)))

(with-input-from-file "sample.txt" (run "part 1 (sample)" part1))
(with-input-from-file "sample.txt" (run "part 2 (sample)" part2))
(with-input-from-file "input.txt" (run "part 1" part1))
(with-input-from-file "input.txt" (run "part 2" part2))
