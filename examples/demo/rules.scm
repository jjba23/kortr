;;; The Amber Coast -- example game rules for Kortr.
;;;
;;; Rust calls (setup) once after loading this file, then (tick n) once for
;;; every campaign tick.  The engine owns provinces and ownership storage;
;;; this file owns the policy: colours, starting realms and expansion.

(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:use-module (srfi srfi-1)
  #:export (setup tick))

(define realms '("aurora" "vesper" "sylva"))

(define (setup)
  ;; A realm's colour can be set before or after its first province.
  (set-realm-color! "aurora" "#3f7fd1")
  (set-realm-color! "vesper" "#cb5946")
  (set-realm-color! "sylva" "#4b9a68")

  ;; Starting holdings.  Every argument is a stable province key, never an
  ;; array index, so reordering provinces in map.kortr cannot break the rules.
  (for-each (lambda (province)
              (set-province-owner! province "aurora"))
            '("northwatch" "frostmere" "westreach"))

  (for-each (lambda (province)
              (set-province-owner! province "vesper"))
            '("eastmarch" "suncoast" "southgate"))

  (set-province-owner! "kingsmere" "sylva"))

;; An unowned land province with at least one land neighbour in `realm`.
(define (frontier? province realm)
  (and (string=? (province-kind province) "land")
       (not (province-owner province))
       (any (lambda (neighbour)
              (and (string=? (province-kind neighbour) "land")
                   (equal? (province-owner neighbour) realm)))
            (province-neighbors province))))

(define (claim-one! realm)
  (let loop ((keys (province-keys)))
    (cond
      ((null? keys) #f)
      ((frontier? (car keys) realm)
       (set-province-owner! (car keys) realm))
      (else (loop (cdr keys))))))

;; Each tick, every realm takes the first unowned land province it can reach.
;; Two ticks fill the demo map; further ticks change nothing.
(define (tick _tick)
  (for-each claim-one! realms))
