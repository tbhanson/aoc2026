#lang racket

(require rackunit "day1.rkt")

(let ([a-few-IDs
       (open-input-string 
        (format
         (string-append
          "2~n"
          "1~n"
          "3~n"
          "3~n"
          "2~n"
          "3~n"
          )))])
  (let ([ID-stream (read-IDs a-few-IDs)]) 
    (check-equal?
     (stream->list ID-stream)
     (list 2 1 3 3 2 3))

    (check-equal?
     (counts-by-ID ID-stream)
     (make-immutable-hash
      (list (cons 2 2) (cons 3 3) (cons 1 1))))

    (check-equal?
     (hash-discard-smallest-values-retain-at-most-N
      (counts-by-ID ID-stream)
      2)
     
     (make-immutable-hash
      (list (cons 2 2) (cons 3 3))))

    ))

    



; test hash-keep-3-largest-values on their small input

(let ([small-input-string
       (format
        (string-append
         "57~n"
         "57~n"
         "55~n"
         "57~n"
         "76~n"
         "78~n"
         "57~n"
         "45~n"
         "43~n"
         "78~n"
         "43~n"
         "76~n"
         "43~n"
         "78~n"
         "57~n"
         "45~n"
         "57~n"
         "76~n"
         "43~n"
         "43~n"
         "76~n"
         ))])

  (let ([small-input
         (read-IDs
          (open-input-string
           small-input-string))])
    (check-equal?
     (most-frequent-3-keys
      (counts-by-ID small-input))
     (set 76 57 43))
    )

  ; Q1 small
  (let ([answer-Q1-small
         (question-one-product
          (open-input-string small-input-string))])
    (check-equal?
     answer-Q1-small
     (* 76 57 43))
    ))

; Q1 real
;; (let ([answer-Q1-real
;;        (question-one-product
;;         (open-input-file "test-data/input-day1-1.txt"))])
;;   (check-equal?
;;    answer-Q1-real
;;    (* 76 57 43)))
