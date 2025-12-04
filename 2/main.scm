(import (chicken io))
(import (chicken string))

(define invalid? (make-parameter (constantly #f)))

(define (invalid1? id) 
  (let* ((id-string (number->string id))
         (id-len (string-length id-string))
         (id-len2 (/ id-len 2)))
    (if (= 0 (modulo id-len 2))
      (if (string=? 
            (substring id-string 0 id-len2)
            (substring id-string id-len2 )
            ) #t #f
        ) 
      #f)
    ))

(define (dupe str x) 
  (let loop ((sum "")
             (i 0))
    (if (< i x)
      (loop (string-append sum str) (+ i 1))
      sum)))

(define (helper str i len)
  (if (= 0 (modulo len i))
    (string=? str (dupe (substring str 0 i) (/ len i) ))
    #f))

(define (invalid2? id) 
  (let* ((id-string (number->string id))
         (id-len (string-length id-string)))

    (let loop ((i 1))
      ;; iterate [1, len/2]
      (if (<= i (quotient id-len 2))
        (if (helper id-string i id-len)
          #t
          (loop (+ i 1)))
        #f)
      )

    )
  )

(define (sum-invalids-in-range range) 
  (let* ((range-list (string-split range "-"))
         (start (string->number (car range-list)))
         (end (string->number (cadr range-list))))

    (let loop ((id start)
               (sum 0))
      (if (<= id end)
        (loop (+ id 1) 
              (+ sum (if ((invalid?) id) id 0)))
        sum
        ))
    ))

(define (sum-invalids sum range)
  (+ sum (sum-invalids-in-range range)))

(define (puzzle1)
  (parameterize ((invalid? invalid1?))
    (foldl sum-invalids 0 (string-split (read-string) ",\n"))))

(define (puzzle2)
  (parameterize ((invalid? invalid2?))
    (foldl sum-invalids 0 (string-split (read-string) ",\n"))))

(define ((label name proc))
  (print name ": " (proc)))

(with-input-from-file "sample.txt" (label "puzzle 1 (sample)" puzzle1))
(with-input-from-file "sample.txt" (label "puzzle 2 (sample)" puzzle2))
(with-input-from-file "input.txt" (label "puzzle 1" puzzle1))
(with-input-from-file "input.txt" (label "puzzle 2" puzzle2))
