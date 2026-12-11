#lang racket

(require ffi/unsafe
         ffi/unsafe/define
         ffi/unsafe/cvector
         racket/flonum)

(require "ndarray-ffi.rkt"
         "ndarray-ops-ffi.rkt"
         "ndarray-matrix-ffi.rkt")

(require (for-syntax syntax/parse racket/syntax))

(provide make-tensor
         build-tensor
         tensor-copy
         print-tensor
         tshape
         trank
         tlen
         tfill!
         tref
         tset!
         tslice
         in-tensor
         tmap
         tmap/vector
         t*
         t+
         t/
         t-
         t**
         tsqrt
         texpt
         t=?
         tt
         tsum
         (struct-out tensor)
         NDArray?
         _double
         _complex)

(struct tensor
  (type  ; a ctype
   shape ; a vector
   ndarray
   [iter #:auto #:mutable])
  #:auto-value #f
  #:prefab)

(define (print-tensor t #:precision [precision #f])
  (define (insert-padding n)
    (for ([i (in-range 0 n)])
      (display " ")))
  (define (format-number v)
    (if (and precision (inexact? v))
        (real->decimal-string v precision)
        v))
  (define (print-axis it type shape-vec depth)
    (cond
      [(= (vector-length shape-vec) 1)
       (printf "[")
       (for ([i (in-range 0 (sub1 (vector-ref shape-vec 0)))])
         (printf "~a, " (format-number (ndarray-iter-data-advance it type))))
       (printf "~a]" (format-number (ndarray-iter-data-advance it type)))]
      [(= (vector-length shape-vec) 2)
       (define row-shape (vector-drop shape-vec 1))
       (printf "[")
       (for ([i (in-range 0 (sub1 (vector-ref shape-vec 0)))])
         (print-axis it type row-shape (add1 depth))
         (printf ",~n")
         (insert-padding depth))
       (print-axis it type row-shape (add1 depth))
       (printf "]")]
      [else
       (define sub-shape (vector-drop shape-vec 1))
       (printf "[")
       (for ([i (in-range 0 (sub1 (vector-ref shape-vec 0)))])
         (print-axis it type sub-shape (add1 depth))
         (printf ",~n~n")
         (insert-padding depth))
       (print-axis it type sub-shape (add1 depth))
       (printf "]")]))

  (cond
    [(tensor-iter t)
     (ndarray_iter_reset (tensor-iter t))
     (print-axis (tensor-iter t) (tensor-type t) (tshape t) 1)
     (ndarray_iter_reset (tensor-iter t))
     (printf "~n")]
    [else
     (print-axis (ndarray_iter_new (tensor-ndarray t) #f) (tensor-type t) (tshape t) 1)
     (printf "~n")]))

(define (iter-shape it)
  (for/vector #:length (add1 (NDArrayIter-nd_m1 it))
              ([i (in-naturals)])
    (ndarray-iter-dims it i)))

(define (tshape t)
  (tensor-shape t)
  #;(if (tensor-iter t)
      (iter-shape (tensor-iter t))
      (tensor-shape t)))

(define (trank t)
  (vector-length (tensor-shape t)))

(define (tlen t [start-dim #f])
  (if (false? start-dim)
      (if (tensor-iter t)
          (NDArrayIter-length (tensor-iter t))
          (NDArray-num_elems (tensor-ndarray t)))
      (if (tensor-iter t)
          (ndarray-iter-sub-elems (tensor-iter t) start-dim)
          (ndarray-sub-elems (tensor-ndarray t) start-dim))))

;; gets a tensor's iterator or creates a new iterator for it
(define (tensor-as-iter t)
  (or (tensor-iter t)
      (ndarray_iter_new (tensor-ndarray t) #f)))

(define (number->ndarray n type)
  (define scalar-ptr (malloc type 'raw))
  (case (ctype->layout type)
    [(double float) (ptr-set! scalar-ptr type 0 (exact->inexact n))]
    ['(double double) (ptr-set! scalar-ptr type 0 (exact->inexact n))]
    [(int8 int16 int32 int64) (ptr-set! scalar-ptr type 0 (exact-truncate n))]
    [(uint8 uint16 uint32 uint64) (ptr-set! scalar-ptr type 0 (exact-truncate n))]
    [else (error "Unsupported scalar type conversion to tensor")])
  (define nda (ndarray_new 1 (vector 1) (ctype-sizeof type) scalar-ptr))
  (ndarray_set_freedata nda #t)
  nda)

(define (tensor-ndarray-or-iter t type iter?)
  (cond
    [(number? t)
     ; create an iterator from the number t
     (ndarray_iter_new (number->ndarray t type) #f)]
    [iter?
     (tensor-as-iter t)]
    [else
     (tensor-ndarray t)]))

(define (guess-type v)
  (cond
    [(NDArray? v)
     (case (NDArray-elem_bytes v)
       [(16) _complex]
       [(8) _double]
       [(4) _float]
       [(2) _int16]
       [(1) _uint8]
       [else
        (error "Unable to guess tensor's type, supply type with #:ctype")])]
    [(vector? v)
     (define val (vector-ref v 0))
     (cond
       [(double-flonum? val) _double]
       [(single-flonum? val) _float]
       [(exact-integer? val) _int64]
       [else
        _double])]
    [(double-flonum? v) _double]
    [(single-flonum? v) _float]
    [(exact-integer? v) _int64]
    [else
     _double]))

(define (guess-default-value type)
  (case (ctype->layout type)
    [(double float) 0.0]
    [else 0]))
    
(define (tfill! t v)
  (case (ctype->layout (tensor-type t))
    [(double) (ndarray_fill_double (tensor-ndarray t) v)]
    [(float)  (ndarray_fill_float (tensor-ndarray t) v)]
    ['(double double) (ndarray_fill_complex_double (tensor-ndarray t) v)]
    [(int8)   (ndarray_fill_int8_t (tensor-ndarray t) v)]
    [(int16)  (ndarray_fill_int16_t (tensor-ndarray t) v)]
    [(int32)  (ndarray_fill_int32_t (tensor-ndarray t) v)]
    [(int64)  (ndarray_fill_int64_t (tensor-ndarray t) v)]
    [(uint8)  (ndarray_fill_uint8_t (tensor-ndarray t) v)]
    [(uint16) (ndarray_fill_uint16_t (tensor-ndarray t) v)]
    [(uint32) (ndarray_fill_uint32_t (tensor-ndarray t) v)]
    [(uint64) (ndarray_fill_uint64_t (tensor-ndarray t) v)]))

(define (make-tensor shape [val 0.0] #:ctype [ctype #f])
  (define type (if ctype
                   ctype
                   (guess-type val)))
  ;; pick default value if not explicitly set and type isn't double
  (define v (if (and (equal? val 0.0) (not (eq? type 'double)))
                (guess-default-value type)
                val))
  
  ;; initialize tensor
  (cond
    [(NDArray? v)
     (when (not (equal? shape (ndarray-dims->shape v)))
       (error (printf "make-tensor shape ~a doesn't match provided NDArray's shape ~a" shape (ndarray-dims->shape v))))
     (tensor type shape v)]
    [(vector? v)
     (define nda (ndarray_new (vector-length shape) shape (ctype-sizeof type) #f))
     (for ([i (in-range 0 (NDArray-num_elems nda))])
       (ndarray-set! nda type i (vector-ref v i)))
     (tensor type shape nda)]
    [(eq? v 'index)
     (define nda (ndarray_new (vector-length shape) shape (ctype-sizeof type) #f))
     (case (ctype->layout type)
       [(double) (ndarray_fill_index_double nda)]
       [(float) (ndarray_fill_index_float nda)]
       [(int64) (ndarray_fill_index_int64_t nda)]
       [(uint8) (ndarray_fill_index_uint8_t nda)]
       [else
        (error "make-tensor unsupported tensor type for index")])
     (tensor type shape nda)]
    [(bytes? val)
     (define data (malloc _uint8 (bytes-length val) val 'raw 'failok))
     (define t (tensor type shape (ndarray_new (vector-length shape) shape (ctype-sizeof type) data)))
     (ndarray_set_freedata (tensor-ndarray t) #t)
     t]
    [else
     (define nda (ndarray_new (vector-length shape) shape (ctype-sizeof type) #f))
     (case (ctype->layout type)
       [(double) (ndarray_fill_double nda v)]
       [(float) (ndarray_fill_float nda v)]
       ['(double double) (ndarray_fill_complex_double nda v)]
       [(int64) (ndarray_fill_int64_t nda v)]
       [(int32) (ndarray_fill_int32_t nda v)]
       [(int16) (ndarray_fill_int16_t nda v)]
       [(int8)  (ndarray_fill_int8_t  nda v)]
       [(uint64) (ndarray_fill_uint64_t nda v)]
       [(uint32) (ndarray_fill_uint32_t nda v)]
       [(uint16) (ndarray_fill_uint16_t nda v)]
       [(uint8)  (ndarray_fill_uint8_t nda v)]
       [else
        (error "make-tensor unsupported tensor type")])
     (tensor type shape nda)]))

(define (build-tensor shape proc ctype)
  (define t (make-tensor shape #:ctype ctype))
  (define dataptr (NDArray-dataptr (tensor-ndarray t)))
  (for ([v (in-tensor t)]
        [i (in-naturals 0)])
    (ptr-set! dataptr ctype i (proc i)))
  t)

(define (tensor-copy t)
  (define new-tensor (tensor (tensor-type t) (tensor-shape t) (ndarray_copy (tensor-ndarray t))))
  (when (tensor-iter t)
    (error "tensor-copy todo"))
  new-tensor)

;; replace any empty slices with values representing the full slice before calling make-slice
;; (length slice-list) must equal nd
(define (preprocess-slice-list t slice-list skip-dim)
  (define shape (tensor-shape t))
  (let loop ([i 0]
             [old-list slice-list]
             [new-list '()])
    (cond
      [(empty? old-list)
       (reverse new-list)]
      [(equal? i skip-dim)
       (loop (add1 i) old-list new-list)]
      [(empty? (car old-list))
       (loop (add1 i)
             (cdr old-list)
             (cons `(0 ,(sub1 (vector-ref shape i)) 1) new-list))]
      [else
       (loop (add1 i)
             (cdr old-list)
             (cons (car old-list) new-list))])))
      
#|       
  (for/list ([i (in-naturals 0)]
             #:unless (equal? i skip-dim)
             [slice (in-list slice-list)])
    (if (empty? slice)
        `(0 ,(sub1 (vector-ref shape i)) 1)
        slice)))
|#

(define (vector-remove-at v i)
  (define-values (head tail) (vector-split-at v i))
  (vector-append head (vector-drop tail 1)))

(define (vector-insert-at v i)
  (define-values (head tail) (vector-split-at v i))
  (vector-append head (vector 1) tail))

;; returns a new tensor that points to the same ndarray
(define (tslice t slice-list #:skip-dim [skip-dim #f] #:add-dim [add-dim #f])
  (and skip-dim add-dim (error "skip-dim and add-dim keywords are mutually exclusize"))
  (define tnew (tensor (tensor-type t)
                       (cond
                         [skip-dim
                          (if (= skip-dim -1)
                              (vector-drop-right (tensor-shape t) 1)
                              (vector-remove-at (tensor-shape t) skip-dim))]
                         [add-dim
                          (vector-insert-at (tensor-shape t) add-dim)]
                         [else
                          (tensor-shape t)])
                       (tensor-ndarray t)))
  (define nd (vector-length (tensor-shape tnew)))
  
  (unless (or (empty? slice-list)
              (equal? nd (length slice-list)))
    (error "slices don't match tensor dimensions"))
  (define slices (if (empty? slice-list)
                     #f
                     (make-slice nd (preprocess-slice-list t slice-list skip-dim))))
  (define it
    (cond
      [skip-dim
       (let ([dim (malloc _int)])
         (ptr-set! dim _int 0 skip-dim)
         (ndarray_iter_new_all_but_axis (tensor-ndarray t) slices dim))]
      [add-dim
       (ndarray_iter_new_add_axis (tensor-ndarray t) slices add-dim)]
      [else
       (ndarray_iter_new (tensor-ndarray t) slices)]))

  ;; modify shape vector with new sizes
  (for/fold ([shape-idx 0])
            ([it-idx (in-range 0 (add1 (NDArrayIter-nd_m1 it)))])
    (define dim-size (ndarray-iter-dims it it-idx))
    (if (equal? it-idx skip-dim)
        shape-idx
        (begin
          (vector-set! (tensor-shape tnew) shape-idx dim-size)
          (add1 shape-idx))))
  
  (set-tensor-iter! tnew it)
  tnew)

(define-syntax-rule (tref t i ...)
  (cond
    [(> (* (add1 i) ...) (tlen t))
     (error "tref index out of bounds")]
    [(tensor-iter t)
     (error "tref doesn't support iterators")]
    [else
      (ndarray-ref (tensor-ndarray t) (tensor-type t) i ...)]))

(define-syntax-rule (tset! t i ... v)
  (cond
    [(> (* (add1 i) ...) (tlen t))
     (error "tset! index out of bounds")]
    [(tensor-iter t)
     (error "tset! doesn't support iterators")]
    [else
     (ndarray-set! (tensor-ndarray t) (tensor-type t) i ... v)]))

(define (in-tensor/proc t)
  (for/vector ([v (in-tensor t)])
    v))

(define-sequence-syntax in-tensor
  (lambda () #'in-tensor/proc)
  (lambda (stx)
    (syntax-parse stx
      [[(val) (_ expr)]
       #:with t #'expr
       #'[(val)
          (:do-in
           ([(it) (if (tensor-iter t)
                      (tensor-iter t)
                      (ndarray_iter_new (tensor-ndarray t) #f))]
            [(type) (tensor-type t)])
           (unless (NDArrayIter? it)
             (raise-argument-error 'in-tensor "NDArrayiter?" it))
           ([n it])
           #t
           ([(val) (ndarray-iter-data n type)])
           #t
           ;; advance cursor in iterator and continue or reset iterator and quit
           (if (ndarray_iter_next n)
               #t
               (begin
                 (ndarray_iter_reset n)
                 (black-box t)
                 #f))
           [n])]]
      [_ #false])))

;; use tmap when the tensor operation you need doesn't exist
(define tmap
  (case-lambda
    [(proc t)
     (define type (tensor-type t))
     (define result (make-tensor (tshape t) #:ctype type))
     (define result-dataptr (NDArray-dataptr (tensor-ndarray result)))
     (for ([x (in-tensor t)]
           [i (in-naturals 0)])
       (ptr-set! result-dataptr type i (proc x)))
     result]
    [(proc ta tb)
     (define type (tensor-type ta))
     (unless (and (eq? type (tensor-type tb))
                  (equal? (tensor-shape ta) (tensor-shape tb)))
       (error "tensor arguments are incompatible in either shape or type"))
     (define result (make-tensor (tshape ta) #:ctype type))
     (define result-dataptr (NDArray-dataptr (tensor-ndarray result)))
     (for ([x (in-tensor ta)]
           [y (in-tensor tb)]
           [i (in-naturals 0)])
       (ptr-set! result-dataptr type i (proc x y)))
     result]))

;; like tmap but returns a vector instead of a tensor
;; useful for interacting with other racket code
(define tmap/vector
  (case-lambda
    [(proc t)
     (for/vector #:length (tlen t)
                 ([x (in-tensor t)])
       (proc x))]
    [(proc ta tb)
     (define type (tensor-type ta))
     (unless (and (eq? type (tensor-type tb))
                  (equal? (tensor-shape ta) (tensor-shape tb)))
       (error "tensor arguments are incompatible in either shape or type"))
     (for/vector #:length (tlen ta)
                 ([x (in-tensor ta)]
                  [y (in-tensor tb)])
       (proc x y))]))

(define-syntax (define-op-dispatch stx)
  (syntax-parse stx
    [(_ op)
     (with-syntax ([name (format-id stx "dispatch-~a" (syntax-e #'op))]
                   [iter_op_double (format-id stx "ndarray_iter_~a_double" (syntax-e #'op))]
                   [iter_op_float (format-id stx "ndarray_iter_~a_float" (syntax-e #'op))]
                   [iter_op_complex_double (format-id stx "ndarray_iter_~a_complex_double" (syntax-e #'op))]
                   [iter_op_int8_t (format-id stx "ndarray_iter_~a_int8_t" (syntax-e #'op))]
                   [iter_op_int16_t (format-id stx "ndarray_iter_~a_int16_t" (syntax-e #'op))]
                   [iter_op_int32_t (format-id stx "ndarray_iter_~a_int32_t" (syntax-e #'op))]
                   [iter_op_int64_t (format-id stx "ndarray_iter_~a_int64_t" (syntax-e #'op))]
                   [iter_op_uint8_t (format-id stx "ndarray_iter_~a_uint8_t" (syntax-e #'op))]
                   [iter_op_uint16_t (format-id stx "ndarray_iter_~a_uint16_t" (syntax-e #'op))]
                   [iter_op_uint32_t (format-id stx "ndarray_iter_~a_uint32_t" (syntax-e #'op))]
                   [iter_op_uint64_t (format-id stx "ndarray_iter_~a_uint64_t" (syntax-e #'op))]
                   [op_double (format-id stx "ndarray_~a_double" (syntax-e #'op))]
                   [op_float (format-id stx "ndarray_~a_float" (syntax-e #'op))]
                   [op_complex_double (format-id stx "ndarray_~a_complex_double" (syntax-e #'op))]
                   [op_int8_t (format-id stx "ndarray_~a_int8_t" (syntax-e #'op))]
                   [op_int16_t (format-id stx "ndarray_~a_int16_t" (syntax-e #'op))]
                   [op_int32_t (format-id stx "ndarray_~a_int32_t" (syntax-e #'op))]
                   [op_int64_t (format-id stx "ndarray_~a_int64_t" (syntax-e #'op))]
                   [op_uint8_t (format-id stx "ndarray_~a_uint8_t" (syntax-e #'op))]
                   [op_uint16_t (format-id stx "ndarray_~a_uint16_t" (syntax-e #'op))]
                   [op_uint32_t (format-id stx "ndarray_~a_uint32_t" (syntax-e #'op))]
                   [op_uint64_t (format-id stx "ndarray_~a_uint64_t" (syntax-e #'op))])
       #'(define (name type iter?)
           (if iter?
               (case (ctype->layout type)
                 [(double) iter_op_double]
                 [(float) iter_op_float]
                 ['(double double) iter_op_complex_double]
                 [(int8)  iter_op_int8_t]
                 [(int16) iter_op_int16_t]
                 [(int32) iter_op_int32_t]
                 [(int64) iter_op_int64_t]
                 [(uint8)  iter_op_uint8_t]
                 [(uint16) iter_op_uint16_t]
                 [(uint32) iter_op_uint32_t]
                 [(uint64) iter_op_uint64_t]
                 [else
                  (error "unsupported tensor type")])
               (case (ctype->layout type)
                 [(double) op_double]
                 [(float) op_float]
                 ['(double double) op_complex_double]
                 [(int8)  op_int8_t]
                 [(int16) op_int16_t]
                 [(int32) op_int32_t]
                 [(int64) op_int64_t]
                 [(uint8)  op_uint8_t]
                 [(uint16) op_uint16_t]
                 [(uint32) op_uint32_t]
                 [(uint64) op_uint64_t]
                 [else
                  (error "unsupported tensor type")]))))]
    [(_) #'"define-op-dispatch: invalid syntax"]))

(define-op-dispatch mul)
(define-op-dispatch div)
(define-op-dispatch add)
(define-op-dispatch sub)
(define-op-dispatch matmul)

(define (dispatch-equal type iter?)
  (if iter?
      (case (ctype->layout type)
        [(double) ndarray_iter_equal_double]
        [(float) ndarray_iter_equal_float]
        [(int8)  ndarray_iter_equal_int8_t]
        [(int16) ndarray_iter_equal_int16_t]
        [(int32) ndarray_iter_equal_int32_t]
        [(int64) ndarray_iter_equal_int64_t]
        [(uint8)  ndarray_iter_equal_uint8_t]
        [(uint16) ndarray_iter_equal_uint16_t]
        [(uint32) ndarray_iter_equal_uint32_t]
        [(uint64) ndarray_iter_equal_uint64_t]
        [else
         (error "unsupported tensor type")])
      ndarray_equal))

(define (dispatch-transpose type)
  (case (ctype->layout type)
    [(double) ndarray_mat_transpose_double]
    [(float) ndarray_mat_transpose_float]
    [(complex) ndarray_mat_transpose_complex_double]
    [(int8)  ndarray_mat_transpose_int8_t]
    [(int16) ndarray_mat_transpose_int16_t]
    [(int32) ndarray_mat_transpose_int32_t]
    [(int64) ndarray_mat_transpose_int64_t]
    [(uint8)  ndarray_mat_transpose_uint8_t]
    [(uint16) ndarray_mat_transpose_uint16_t]
    [(uint32) ndarray_mat_transpose_uint32_t]
    [(uint64) ndarray_mat_transpose_uint64_t]
    [else
     (error "unsupported tensor type")]))

(define-syntax-rule (define-binary-op name dispatch)
  (define (name a b)
    (define type
      (if (tensor? a)
          (tensor-type a)
          (tensor-type b)))
    (define iter? (or (number? a) (number? b) (tensor-iter a) (tensor-iter b)))
    (define result ((dispatch type iter?) (tensor-ndarray-or-iter a type iter?) (tensor-ndarray-or-iter b type iter?)))
    (tensor type (ndarray-dims->shape result) result)))

(define-binary-op t* dispatch-mul)
(define-binary-op t+ dispatch-add)
(define-binary-op t/ dispatch-div)
(define-binary-op t- dispatch-sub)
(define-binary-op t** dispatch-matmul)

(define (t=? a b)
  (define type (tensor-type a))
  (define iter? (or (tensor-iter a) (tensor-iter b)))
  ((dispatch-equal type iter?) (tensor-ndarray-or-iter a type iter?) (tensor-ndarray-or-iter b type iter?)))

(define (tt a)
  (if (tensor-iter a)
      (error "transpose doesn't support iterators")
      (let ([result ((dispatch-transpose (tensor-type a)) (tensor-ndarray a))])
        (tensor (tensor-type a) (ndarray-dims->shape result) result))))

(define (tsqrt t)
  (define type (tensor-type t))
  (define shape (tshape t))
  (if (tensor-iter t)
      (case (ctype->layout type)
        [(double) (tensor type shape (ndarray_iter_sqrt_double (tensor-iter t)))]
        [(float) (tensor type shape (ndarray_iter_sqrt_float (tensor-iter t)))]
        [else
         (error "unsupported tensor type" type)])
      (case (ctype->layout type)
        [(double) (tensor type shape (ndarray_sqrt_double (tensor-ndarray t)))]
        [(float) (tensor type shape (ndarray_sqrt_float (tensor-ndarray t)))]
        [else
         (error "unsupported tensor type" type)])))

(define (texpt t w)
  (define type (tensor-type t))
  (define shape (tshape t))
  (if (tensor-iter t)
      (case (ctype->layout type)
        [(double) (tensor type shape (ndarray_iter_expt_double (tensor-iter t) (exact->inexact w)))]
        [(float) (tensor type shape (ndarray_iter_expt_float (tensor-iter t) (exact->inexact w)))]
        [else
         (error "unsupported tensor type" type)])
      (case (ctype->layout type)
        [(double) (tensor type shape (ndarray_expt_double (tensor-ndarray t) (exact->inexact w)))]
        [(float) (tensor type shape (ndarray_expt_float (tensor-ndarray t) (exact->inexact w)))]
        [else
         (error "unsupported tensor type" type)])))
#|
>>> a
array([[[ 1,  2,  3],
        [ 4,  8, 12]],

       [[ 2,  4,  6],
        [ 8, 16, 24]],

       [[ 3,  6,  9],
        [12, 24, 36]]])
>>> np.sum(a)
180

>>> np.sum(a, axis=0)
array([[ 6, 12, 18],
       [24, 48, 72]])

>>> np.sum(a, axis=1)
array([[ 5, 10, 15],
       [10, 20, 30],
       [15, 30, 45]])

>>> np.sum(a, axis=2)
array([[ 6, 24],
       [12, 48],
       [18, 72]])

|#
(define (tsum t #:axis [axis #f])
  (cond
    [(false? axis)
     (if (tensor-iter t)
         (case (ctype->layout (tensor-type t))
           [(double) (ndarray_iter_sum_double (tensor-iter t))]
           [(float)  (ndarray_iter_sum_float (tensor-iter t))]
           ['(double double) (ndarray_iter_sum_complex_double (tensor-iter t))]
           [(int32)  (ndarray_iter_sum_int32_t (tensor-iter t))]
           [(int64)  (ndarray_iter_sum_int64_t (tensor-iter t))]
           [(uint32) (ndarray_iter_sum_uint32_t (tensor-iter t))]
           [(uint64) (ndarray_iter_sum_uint64_t (tensor-iter t))]
           [else
            (error "unsupported tensor type" (tensor-type t))])
         (case (ctype->layout (tensor-type t))
           [(double) (ndarray_sum_double (tensor-ndarray t))]
           [(float)  (ndarray_sum_float (tensor-ndarray t))]
           ['(double double) (ndarray_sum_complex_double (tensor-ndarray t))]
           [(int32)  (ndarray_sum_int32_t (tensor-ndarray t))]
           [(int64)  (ndarray_sum_int64_t (tensor-ndarray t))]
           [(uint32) (ndarray_sum_uint32_t (tensor-ndarray t))]
           [(uint64) (ndarray_sum_uint64_t (tensor-ndarray t))]
           [else
            (error "unsupported tensor type" (tensor-type t))]))]
    [(>= axis (NDArray-ndim (tensor-ndarray t)))
     (error "axis tensor dimensions")]
    [else
     (define result-shape (vector-remove-at (tshape t) axis))
     (if (tensor-iter t)
         (error "tsum sum over axis iterator not supported")
         #;(case (ctype->layout (tensor-type t))
           [(double) (ndarray_iter_sum_double (tensor-iter t))]
           [(float)  (ndarray_iter_sum_float (tensor-iter t))]
           ['(double double) (ndarray_iter_sum_complex_double (tensor-iter t))]
           [(int32)  (ndarray_iter_sum_int32_t (tensor-iter t))]
           [(int64)  (ndarray_iter_sum_int64_t (tensor-iter t))]
           [(uint32) (ndarray_iter_sum_uint32_t (tensor-iter t))]
           [(uint64) (ndarray_iter_sum_uint64_t (tensor-iter t))]
           [else
            (error "unsupported tensor type" (tensor-type t))])
         (case (ctype->layout (tensor-type t))
           [(double) (make-tensor result-shape (ndarray_sum_over_axis_double (tensor-ndarray t) axis) #:ctype _double)]
           [(float) (make-tensor result-shape (ndarray_sum_over_axis_float (tensor-ndarray t) axis) #:ctype _float)]
           ['(double double) (make-tensor result-shape (ndarray_sum_over_axis_complex_double (tensor-ndarray t) axis) #:ctype _complex)]
           [(int64) (make-tensor result-shape (ndarray_sum_over_axis_int64_t (tensor-ndarray t) axis) #:ctype _int64)]
           [(int32) (make-tensor result-shape (ndarray_sum_over_axis_int32_t (tensor-ndarray t) axis) #:ctype _int32)]
           [(int64) (make-tensor result-shape (ndarray_sum_over_axis_int64_t (tensor-ndarray t) axis) #:ctype _int64)]
           [(uint32) (make-tensor result-shape (ndarray_sum_over_axis_uint32_t (tensor-ndarray t) axis) #:ctype _uint32)]
           [(uint64) (make-tensor result-shape (ndarray_sum_over_axis_uint64_t (tensor-ndarray t) axis) #:ctype _uint64)]
           [else
            (error "unsupported tensor type" (tensor-type t))]))]))
