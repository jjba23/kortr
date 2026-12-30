;;; Europe -- example game rules for Kortr.
;;;
;;; Rust calls (setup) once after loading this file, then (tick n) once for
;;; every campaign tick.  The engine owns provinces and ownership storage;
;;; this file owns the policy: colours, starting realms and expansion.

(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:use-module (srfi srfi-1)
  #:export (setup tick))

(define realms '("frisia" "holland" "brabant"))

(define (setup)
  ;; A realm's colour can be set before or after its first province.
  (set-realm-color! "frisia" "#3f7fd1")
  (set-realm-color! "holland" "#cb5946")
  (set-realm-color! "brabant" "#4b9a68")

  ;; Each realm's player reads the map in their own language: Frisia in
  ;; Frisian, Holland and Brabant in Dutch.
  (set-realm-language! "frisia" "fy")
  (set-realm-language! "holland" "nl")
  (set-realm-language! "brabant" "nl")

  ;; Starting holdings.  Every argument is a stable province key, never an
  ;; array index, so reordering provinces in map.scm cannot break the rules.
  (for-each (lambda (province)
              (set-province-owner! province "frisia"))
            '("groningen" "friesland" "drenthe"))

  (for-each (lambda (province)
              (set-province-owner! province "holland"))
            '("noord_holland" "zuid_holland" "utrecht"))

  (set-province-owner! "noord_brabant" "brabant"))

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
;; Ticks 1-2 fill the Dutch provinces while Frisia crosses into Germany.
;; Later ticks spread through Belgium, Luxembourg, Denmark, Germany and Poland,
;; then through France, the Alps, Italy, the Balkans, Scandinavia, Iberia and
;; Finland until all 208 land provinces are claimed on tick 84.  Islands and
;; coasts joined by the map's strait links (Zealand to Scania, Corsica to
;; Provence, Sardinia to Corsica, Sicily to Calabria, the Balearic Islands to
;; Valencia) are reached like any other neighbour.
(define (tick _tick)
  (for-each claim-one! realms))
