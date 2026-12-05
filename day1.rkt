#lang racket


(provide
 (contract-out
  ; struct automatics
  [read-IDs (-> port? stream?)]
  [counts-by-ID (-> stream? hash?)]
  [hash-discard-smallest-values-retain-at-most-N (-> hash? exact-nonnegative-integer? hash?)]
  ;[hash-keep-3-largest-values (-> hash? hash?)]
;  [keep-best-N (-> hash? (-> any any boolean?) integer?)]
  [most-frequent-3-keys (-> hash? set?)]
  [question-one-product (-> port? exact-nonnegative-integer?)]
  )
 )

; simply read integers from port, emit a stream

(define (read-IDs a-port)
  (define (process-next-line-iter)
    (let ([number (read a-port)])
      (if (eof-object? number)
          empty-stream
          (stream-cons
           number
           (process-next-line-iter)))))
  
  (process-next-line-iter))

; read a stream of items, compute a hash of counts by unique item
(define (counts-by-ID ID-stream)
  (for/fold ([result (make-immutable-hash)])
            ([next-ID ID-stream])
    (hash-set
     result
     next-ID
     (+ 1 (hash-ref result next-ID 0)))))

; 
(define (hash-discard-smallest-values-retain-at-most-N in-hash N)
  (if (<= (hash-count in-hash) N)
      in-hash
      (let-values
          ([(smallest-value
             key-with-smallest-value)
            (for/fold ([smallest-value-so-far +inf.0]
                       [key-of-smallest #f])
                      ([next-key (hash-keys in-hash)])
              (let ([next-value (hash-ref in-hash next-key)])
                (if (< next-value smallest-value-so-far)
                    (values next-value next-key)
                    (values smallest-value-so-far key-of-smallest))))])
        (hash-discard-smallest-values-retain-at-most-N
         (hash-remove in-hash key-with-smallest-value)
         N))))

; first naive implementation discards N - 3 smallest
(define (most-frequent-3-keys in-hash)
  (list->set
   (hash-keys
    (hash-discard-smallest-values-retain-at-most-N in-hash 3))))

(define (question-one-product a-port)
  (for/fold ([result 1])
            ([next-factor
              ((compose
                most-frequent-3-keys counts-by-ID read-IDs)
               a-port)])
    (* result next-factor)))
         
;; ; now create a reverse hash with 3 largest counts
;; (define (most-common-3 counts-by-item)
;;   (define (add-or-discard-item best-so-far item)
;;     (cond [(hash-empty? best-so-far)
;;            (hash-set (make-immutable-hash) (car item) (cdr item))]
;;           [else
;;            (let ([item-count (cdr item)]
;;                  [smallest-best
;;                   (for/fold ([result +inf.0])
;;                             ([next (values best-so-far)])
;;                     (if (< next result)
;;                         next
;;                         result))])
;;              (let ([almost-new-best-so-far
;;                     (if (> item-count smallest-best)
;;                         (keep-n-largest
;;                          (hash-set 
;;              
;; 
;; 
;;                                    
;;   (for/fold ([result (make-immutable-hash)])
;;             ([next-item (keys counts-by-item)])
