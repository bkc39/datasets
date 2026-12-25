#lang racket/base
(require (only-in racket/match match)
         (only-in datasets/core
                  dataset-missing? dataset-table-columns dataset-table-info dataset-table-names)
         (prefix-in pl: (only-in polars dataframe polars-null series)))
(provide table->polars)

(define (empty-dtype type)
  (match type
    ["real" 'f64]
    ["integer" 'i64]
    [_ 'str]))

(define (filled-dtype column)
  (define sample (for/first ([v (in-vector column)] #:unless (dataset-missing? v)) v))
  (cond [(string? sample) 'str]
        [(for/and ([v (in-vector column)]) (or (dataset-missing? v) (exact-integer? v))) 'i64]
        [else 'f64]))

(define (column-type table name)
  (for/first ([c (in-list (hash-ref (dataset-table-info table) "columns" '()))]
              #:when (equal? (hash-ref c "name" #f) name))
    (hash-ref c "type" #f)))

(define (table->polars table)
  (pl:dataframe
   (for/list ([name (in-list (dataset-table-names table))]
              [column (in-vector (dataset-table-columns table))])
     (define values
       (for/list ([v (in-vector column)])
         (if (dataset-missing? v) pl:polars-null v)))
     (define dtype
       (if (null? values) (empty-dtype (column-type table name)) (filled-dtype column)))
     (pl:series values #:name name #:dtype dtype))))
