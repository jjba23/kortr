;;; Europe -- example game rules for Kortr.
;;;
;;; Rust calls (setup) once after loading this file, then (tick n) once for
;;; every campaign tick.  The engine owns provinces and ownership storage;
;;; this file owns the policy: colours, starting realms and expansion.

(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:use-module (srfi srfi-1)
  #:export (setup tick))

;; One entry per realm: its key, colour, the language its player reads the
;; map in, and its starting provinces.  Every province key is stable, never an
;; array index, so reordering provinces in map.scm cannot break the rules.
(define realms
  '(("frisia"   "#3f7fd1" "fy" "groningen" "friesland" "drenthe")
    ("holland"  "#cb5946" "nl" "noord_holland" "zuid_holland" "utrecht")
    ("brabant"  "#4b9a68" "nl" "noord_brabant")
    ("denmark"  "#b0577f" "da" "hovedstaden" "sjaelland" "syddanmark")
    ("sweden"   "#4aa3df" "sv" "stockholm" "ostra_mellansverige")
    ("prussia"  "#6f6a8f" "de" "berlin" "brandenburg")
    ("bavaria"  "#d9a13b" "de" "upper_bavaria" "lower_bavaria")
    ("austria"  "#b5632f" "de" "wien" "niederosterreich")
    ("bohemia"  "#2f9e9e" "cs" "praha" "stredni_cechy")
    ("poland"   "#8fbf3f" "pl" "lesser_poland" "mazovia")
    ("hungary"  "#918c2f" "hu" "budapest" "pest")
    ("venice"   "#9b6bd6" "it" "veneto" "friuli_venezia_giulia")
    ("france"   "#d1495b" "fr" "ile_de_france" "centre_val_de_loire")
    ("castile"  "#8c6239" "es" "madrid" "castilla_la_mancha")
    ("portugal" "#b8860b" "pt" "lisboa" "centro")
    ("england"  "#7b3fa0" "en" "inner_london_west" "kent" "essex")
    ("scotland" "#2f4fa8" "en" "eastern_scotland" "west_central_scotland")
    ("ireland"  "#3aa05f" "ga" "eastern_and_midland" "southern")))

(define (realm-key realm) (first realm))

(define (setup)
  ;; A realm's colour can be set before or after its first province.  Each
  ;; realm's player reads the map in its own language: Frisia in Frisian,
  ;; Holland and Brabant in Dutch, Denmark in Danish, Sweden in Swedish,
  ;; Prussia, Bavaria and Austria in German, Bohemia in Czech, Poland in
  ;; Polish, Hungary in Hungarian, Venice in Italian, France in French,
  ;; Castile in Spanish, Portugal in Portuguese, England and Scotland in
  ;; English and Ireland in Irish.
  (for-each
   (lambda (realm)
     (let ((key (first realm))
           (colour (second realm))
           (language (third realm)))
       (set-realm-color! key colour)
       (set-realm-language! key language)
       (for-each (lambda (province)
                   (set-province-owner! province key))
                 (drop realm 3))))
   realms))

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
;; Eighteen realms start across Europe: the three Dutch realms (Frisia,
;; Holland, Brabant), Denmark and Sweden in the north, Prussia, Bavaria,
;; Austria, Bohemia, Poland and Hungary in the centre, Venice in Italy,
;; France in the west, Castile and Portugal in Iberia, and England, Scotland
;; and Ireland across the water.  They meet in Germany, the Alps, the Balkans,
;; Ukraine and Moldova, and every land province is claimed on tick 38.
;; Islands and coasts joined by the map's strait links (Zealand to
;; Scania, Corsica to Provence, Sardinia to Corsica, Sicily to Calabria, the
;; Balearic Islands to Valencia, Malta to Sicily, and the Aegean and Ionian
;; islands to the Greek mainland) are reached like any other neighbour.
(define (tick _tick)
  (for-each claim-one! (map realm-key realms)))
