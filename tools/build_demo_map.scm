;;; build_demo_map.scm -- build examples/demo/map.scm, the Europe demo map.
;;;
;;; Reads tools/nuts2-2021-level2.geojson, the bundled 29-country subset of the
;;; Eurostat GISCO NUTS 2021 level-2 regions (1:3 million, EPSG:4326),
;;; tools/extra-regions.geojson, the GISCO Countries 2020 outlines for Andorra,
;;; Bosnia and Herzegovina, Monaco, San Marino and Vatican City, and
;;; tools/eastern-subregions.geojson, the GeoBoundaries ADM1 provinces of
;;; Ukraine and Moldova partitioned on the CNTR outlines, and combines them
;;; with the province metadata defined below.  Kosovo's ring is derived from
;;; its NUTS 2021 neighbours.  The output is deterministic: running this
;;; script rewrites examples/demo/map.scm with the same bytes.
;;;
;;; Only GNU Guile 3 and its bundled modules are needed.  See
;;; docs/contributing.org for the rebuild recipe and the data source.
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

(use-modules (ice-9 iconv)
             (ice-9 match)
             (ice-9 textual-ports)
             (rnrs bytevectors)
             (srfi srfi-1))

;;; --- metadata constructors ---
;;;
;;; Province metadata is an association list, so every field keeps its name:
;;; key, nuts, region, name, kind, own-languages, names, country, culture,
;;; religion, inhabitants, divisions, history, polygons and holes.  Sea zones carry only
;;; the map-level fields.  Divisions and eras are association lists too.

(define (ref meta key)
  "Value of KEY in the metadata alist META."
  (cdr (assq key meta)))

(define (set meta key value)
  "META with KEY bound to VALUE, keeping the existing field order."
  (if (assq key meta)
      (map (lambda (pair) (if (eq? (car pair) key) (cons key value) pair)) meta)
      (append meta (list (cons key value)))))

(define (table-ref table key where)
  "Value of KEY in TABLE, reporting WHERE when the key is missing."
  (let ((entry (assoc key table)))
    (unless entry
      (error "no entry in table" where key))
    (cdr entry)))

(define (table-ref-or table key default)
  (let ((entry (assoc key table)))
    (if entry (cdr entry) default)))

(define* (make-division #:key kind name (inhabitants #f) (role #f)
                        (local-kind #f) (names '()))
  (list (cons 'kind kind)
        (cons 'local-kind local-kind)
        (cons 'name name)
        (cons 'inhabitants inhabitants)
        (cons 'role role)
        (cons 'names names)))

(define (city local-kind name inhabitants role)
  "A modern municipality division, LOCAL-KIND being the local word for it."
  (make-division #:kind 'municipality #:local-kind local-kind #:name name
                 #:inhabitants inhabitants #:role role))

(define* (make-era #:key from to country culture religion inhabitants division)
  (list (cons 'from from)
        (cons 'to to)
        (cons 'country country)
        (cons 'culture culture)
        (cons 'religion religion)
        (cons 'inhabitants inhabitants)
        (cons 'division division)))

(define* (make-province #:key key (nuts #f) (region #f) (region-property "iso3166")
                        (name #f) (kind 'land)
                        (own-languages '()) (names '())
                        (country #f) (culture #f) (religion #f) (inhabitants #f)
                        (divisions '()) (traits '()) (history '())
                        (polygons '()) (holes '()))
  (list (cons 'key key)
        (cons 'nuts nuts)
        (cons 'region region)
        (cons 'region-property region-property)
        (cons 'name name)
        (cons 'kind kind)
        (cons 'own-languages own-languages)
        (cons 'names names)
        (cons 'country country)
        (cons 'culture culture)
        (cons 'religion religion)
        (cons 'inhabitants inhabitants)
        (cons 'divisions divisions)
        (cons 'traits traits)
        (cons 'history history)
        (cons 'polygons polygons)
        (cons 'holes holes)))

;; The 0.7.0 map used raw projection coordinates with
;; x = lon*255*cos(52.15)-107.174, y = 13703.745 - lat*255, rounded.
;; Shift for the Europe canvas (8080 x 9500), which spans longitude -10.8 to
;; 40.8 and latitude 34.4 to 71.7 so it reaches Ireland in the west, Ukraine
;; in the east and Crete in the south.
(define dx 1800)
(define dy 4570)
(define map-width 8080)
(define map-height 9500)

;; --- Dutch and Belgian metadata carried over from the 0.7.0 map ---
;;
;; The 23 Dutch and Belgian provinces keep the order, names, cities and
;; history of the 0.7.0 demo so its story and province order stay fixed.
;; Borders come from the NUTS 2021 geometry below, like every other land
;; province.

(define nl-be-provinces
  (list
    (make-province #:key 'groningen #:nuts "NL11" #:name "Groningen" #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Groningen") (fy . "Grins") (de . "Groningen"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 596000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Groningen"
          #:inhabitants 241000 #:role 'provincial-capital
          #:names '((nl . "Groningen") (fy . "Grins")))
        (make-division #:kind 'municipality #:local-kind 'gemeente
          #:name "Midden-Groningen" #:inhabitants 61000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Veendam"
          #:inhabitants 27000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Stadskanaal"
          #:inhabitants 32000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'frisia #:culture 'frisian
          #:religion 'germanic-pagan #:inhabitants 3000
          #:division (make-division #:kind 'tribe #:local-kind 'tribe #:name "Frisii"))
        (make-era #:from 476 #:to 1499 #:country 'frisia #:culture 'frisian
          #:religion 'catholic #:inhabitants 12000
          #:division (make-division #:kind 'lordship #:local-kind 'lordship #:name "Groningen"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 60000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Stad en Lande"))
      ))
    (make-province #:key 'friesland #:nuts "NL12" #:name "Friesland" #:kind 'land
      #:own-languages '(fy)
      #:names '((fy . "Fryslân") (nl . "Friesland") (de . "Friesland"))
      #:country 'netherlands #:culture 'frisian #:religion 'secular #:inhabitants 660000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Leeuwarden"
          #:inhabitants 127000 #:role 'provincial-capital #:names '((fy . "Ljouwert")))
        (make-division #:kind 'municipality #:local-kind 'gemeente
          #:name "Súdwest-Fryslân" #:inhabitants 89000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente
          #:name "Smallingerland" #:inhabitants 56000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Heerenveen"
          #:inhabitants 51000 #:role 'city #:names '((fy . "It Hearrenfean")))
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'frisia #:culture 'frisian
          #:religion 'germanic-pagan #:inhabitants 3000
          #:division (make-division #:kind 'tribe #:local-kind 'tribe #:name "Frisii"))
        (make-era #:from 476 #:to 1499 #:country 'frisia #:culture 'frisian
          #:religion 'catholic #:inhabitants 13000
          #:division (make-division #:kind 'lordship #:local-kind 'lordship #:name "Frisian Freedom"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'frisian
          #:religion 'protestant #:inhabitants 66000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Friesland"))
      ))
    (make-province #:key 'drenthe #:nuts "NL13" #:name "Drenthe" #:kind 'land
      #:own-languages '(nl) #:names '((nl . "Drenthe") (fy . "Drinte") (de . "Drenthe"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 502000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Assen"
          #:inhabitants 69000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Emmen"
          #:inhabitants 107000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Hoogeveen"
          #:inhabitants 56000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Meppel"
          #:inhabitants 35000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'saxonia #:culture 'saxon
          #:religion 'germanic-pagan #:inhabitants 3000
          #:division (make-division #:kind 'tribe #:local-kind 'tribe #:name "Saxons"))
        (make-era #:from 476 #:to 1499 #:country 'drenthe #:culture 'dutch
          #:religion 'catholic #:inhabitants 10000
          #:division (make-division #:kind 'lordship #:local-kind 'lordship #:name "Drenthe"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 50000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Drenthe"))
      ))
    (make-province #:key 'overijssel #:nuts "NL21" #:name "Overijssel" #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Overijssel") (fy . "Oerisel") (de . "Overijssel"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 1184000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Zwolle"
          #:inhabitants 132000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Enschede"
          #:inhabitants 161000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Hengelo"
          #:inhabitants 81000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Almelo"
          #:inhabitants 74000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'saxonia #:culture 'saxon
          #:religion 'germanic-pagan #:inhabitants 6000
          #:division (make-division #:kind 'tribe #:local-kind 'tribe #:name "Saxons"))
        (make-era #:from 476 #:to 1499 #:country 'oversticht #:culture 'dutch
          #:religion 'catholic #:inhabitants 24000
          #:division (make-division #:kind 'lordship #:local-kind 'lordship #:name "Oversticht"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 118000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Overijssel"))
      ))
    (make-province #:key 'flevoland #:nuts "NL23" #:name "Flevoland" #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Flevoland") (fy . "Flevolân") (de . "Flevoland"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 444000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Lelystad"
          #:inhabitants 82000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Almere"
          #:inhabitants 222000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Dronten"
          #:inhabitants 42000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Zeewolde"
          #:inhabitants 23000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'frisia #:culture 'frisian
          #:religion 'germanic-pagan #:inhabitants 3000
          #:division (make-division #:kind 'tribe #:local-kind 'tribe #:name "Frisii"))
        (make-era #:from 476 #:to 1499 #:country 'frisia #:culture 'frisian
          #:religion 'catholic #:inhabitants 9000
          #:division (make-division #:kind 'lordship #:local-kind 'lordship #:name "Flevoland"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 44000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Flevoland"))
      ))
    (make-province #:key 'gelderland #:nuts "NL22" #:name "Gelderland" #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Gelderland") (fy . "Gelderlân") (de . "Geldern"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 2134000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Arnhem"
          #:inhabitants 167000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Nijmegen"
          #:inhabitants 187000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Apeldoorn"
          #:inhabitants 166000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Ede"
          #:inhabitants 122000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 11000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Batavorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_gelderland #:culture 'dutch
          #:religion 'catholic #:inhabitants 43000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Gelderland"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 213000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Gelderland"))
      ))
    (make-province #:key 'utrecht #:nuts "NL31" #:name "Utrecht" #:kind 'land
      #:own-languages '(nl) #:names '((nl . "Utrecht") (fy . "Utert") (de . "Utrecht"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 1388000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Utrecht"
          #:inhabitants 374000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Amersfoort"
          #:inhabitants 161000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Veenendaal"
          #:inhabitants 69000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Zeist"
          #:inhabitants 66000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 7000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Batavorum"))
        (make-era #:from 476 #:to 1499 #:country 'prince_bishopric_of_utrecht
          #:culture 'dutch #:religion 'catholic #:inhabitants 28000
          #:division (make-division #:kind 'prince-bishopric #:local-kind 'prince-bishopric #:name "Prince-Bishopric of Utrecht"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 139000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Utrecht"))
      ))
    (make-province #:key 'noord_holland #:nuts "NL32" #:name "North Holland"
      #:kind 'land #:own-languages '(nl)
      #:names '((nl . "Noord-Holland") (fy . "Noard-Holland") (de . "Nordholland"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 2976000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Haarlem"
          #:inhabitants 167000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Amsterdam"
          #:inhabitants 922000 #:role 'national-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Zaanstad"
          #:inhabitants 158000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente
          #:name "Haarlemmermeer" #:inhabitants 162000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'frisia #:culture 'frisian
          #:religion 'germanic-pagan #:inhabitants 15000
          #:division (make-division #:kind 'tribe #:local-kind 'tribe #:name "Frisii"))
        (make-era #:from 476 #:to 1499 #:country 'county_of_holland #:culture 'dutch
          #:religion 'catholic #:inhabitants 60000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Holland"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 298000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Holland"))
      ))
    (make-province #:key 'zuid_holland #:nuts "NL33" #:name "South Holland" #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Zuid-Holland") (fy . "Súd-Holland") (de . "Südholland"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 3805000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Den Haag"
          #:inhabitants 566000 #:role 'seat-of-government
          #:names '((en . "The Hague") (fr . "La Haye") (de . "Den Haag")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Rotterdam"
          #:inhabitants 672000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Leiden"
          #:inhabitants 130000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Dordrecht"
          #:inhabitants 122000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 19000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Batavorum"))
        (make-era #:from 476 #:to 1499 #:country 'county_of_holland #:culture 'dutch
          #:religion 'catholic #:inhabitants 76000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Holland"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 380000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Holland"))
      ))
    (make-province #:key 'zeeland #:nuts "NL34" #:name "Zeeland" #:kind 'land
      #:own-languages '(nl) #:names '((nl . "Zeeland") (fy . "Seelân") (de . "Seeland"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 391000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Middelburg"
          #:inhabitants 50000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Vlissingen"
          #:inhabitants 45000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Goes"
          #:inhabitants 39000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Terneuzen"
          #:inhabitants 55000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 3000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Menapiorum"))
        (make-era #:from 476 #:to 1499 #:country 'county_of_zeeland #:culture 'dutch
          #:religion 'catholic #:inhabitants 8000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Zeeland"))
        (make-era #:from 1500 #:to 1829 #:country 'dutch_republic #:culture 'dutch
          #:religion 'protestant #:inhabitants 39000
          #:division (make-division #:kind 'province #:local-kind 'province #:name "Zeeland"))
      ))
    (make-province #:key 'noord_brabant #:nuts "NL41" #:name "North Brabant"
      #:kind 'land #:own-languages '(nl)
      #:names '((nl . "Noord-Brabant") (fy . "Noard-Brabân") (de . "Nordbrabant"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 2626000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente
          #:name "'s-Hertogenbosch" #:inhabitants 161000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Eindhoven"
          #:inhabitants 247000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Tilburg"
          #:inhabitants 228000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Breda"
          #:inhabitants 188000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 13000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Tungrorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_brabant #:culture 'dutch
          #:religion 'catholic #:inhabitants 53000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
        (make-era #:from 1500 #:to 1829 #:country 'spanish_netherlands #:culture 'dutch
          #:religion 'catholic #:inhabitants 263000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
      ))
    (make-province #:key 'limburg #:nuts "NL42" #:name "Limburg" #:kind 'land
      #:own-languages '(nl) #:names '((nl . "Limburg") (de . "Limburg"))
      #:country 'netherlands #:culture 'dutch #:religion 'secular #:inhabitants 1128000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Maastricht"
          #:inhabitants 121000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Venlo"
          #:inhabitants 103000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente
          #:name "Sittard-Geleen" #:inhabitants 91000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Heerlen"
          #:inhabitants 86000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 6000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Tungrorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_limburg #:culture 'dutch
          #:religion 'catholic #:inhabitants 23000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Limburg"))
        (make-era #:from 1500 #:to 1829 #:country 'spanish_netherlands #:culture 'dutch
          #:religion 'catholic #:inhabitants 113000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Limburg"))
      ))
    (make-province #:key 'antwerpen #:nuts "BE21" #:name "Antwerp" #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Antwerpen") (fr . "Anvers") (de . "Antwerpen"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 1926000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Antwerpen"
          #:inhabitants 530000 #:role 'provincial-capital
          #:names '((fr . "Anvers") (en . "Antwerp") (de . "Antwerpen")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Mechelen"
          #:inhabitants 88000 #:role 'city #:names '((fr . "Malines")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Turnhout"
          #:inhabitants 46000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Brasschaat"
          #:inhabitants 38000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 10000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Nerviorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_brabant #:culture 'flemish
          #:religion 'catholic #:inhabitants 39000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'flemish #:religion 'catholic #:inhabitants 193000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
      ))
    (make-province #:key 'limburg_be #:nuts "BE22" #:name "Limburg" #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Limburg") (fr . "Limbourg") (de . "Limburg")) #:country 'belgium
      #:culture 'belgian #:religion 'secular #:inhabitants 897000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Hasselt"
          #:inhabitants 80000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Genk"
          #:inhabitants 66000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Sint-Truiden"
          #:inhabitants 41000 #:role 'city #:names '((fr . "Saint-Trond")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Lommel"
          #:inhabitants 35000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 4000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Tungrorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_limburg #:culture 'flemish
          #:religion 'catholic #:inhabitants 18000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Limburg"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'flemish #:religion 'catholic #:inhabitants 90000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Limburg"))
      ))
    (make-province #:key 'oost_vlaanderen #:nuts "BE23" #:name "East Flanders"
      #:kind 'land #:own-languages '(nl)
      #:names '((nl . "Oost-Vlaanderen") (fr . "Flandre-Orientale") (de . "Ostflandern"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 1572000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Gent"
          #:inhabitants 268000 #:role 'provincial-capital
          #:names '((fr . "Gand") (en . "Ghent")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Aalst"
          #:inhabitants 88000 #:role 'city #:names '((fr . "Alost")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Sint-Niklaas"
          #:inhabitants 80000 #:role 'city #:names '((fr . "Saint-Nicolas")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Dendermonde"
          #:inhabitants 46000 #:role 'city #:names '((fr . "Termonde")))
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 8000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Menapiorum"))
        (make-era #:from 476 #:to 1499 #:country 'county_of_flanders #:culture 'flemish
          #:religion 'catholic #:inhabitants 31000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Flanders"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'flemish #:religion 'catholic #:inhabitants 157000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Flanders"))
      ))
    (make-province #:key 'vlaams_brabant #:nuts "BE24" #:name "Flemish Brabant"
      #:kind 'land #:own-languages '(nl)
      #:names '((nl . "Vlaams-Brabant") (fr . "Brabant flamand") (de . "Flämisch-Brabant"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 1196000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Leuven"
          #:inhabitants 102000 #:role 'provincial-capital
          #:names '((fr . "Louvain") (en . "Louvain")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Vilvoorde"
          #:inhabitants 46000 #:role 'city #:names '((fr . "Vilvorde")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Halle"
          #:inhabitants 41000 #:role 'city #:names '((fr . "Hal")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Aarschot"
          #:inhabitants 30000 #:role 'city #:names '((fr . "Aarschot")))
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 6000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Nerviorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_brabant #:culture 'flemish
          #:religion 'catholic #:inhabitants 24000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'flemish #:religion 'catholic #:inhabitants 120000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
      ))
    (make-province #:key 'west_vlaanderen #:nuts "BE25" #:name "West Flanders"
      #:kind 'land #:own-languages '(nl)
      #:names '((nl . "West-Vlaanderen") (fr . "Flandre-Occidentale") (de . "Westflandern"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 1226000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Brugge"
          #:inhabitants 118000 #:role 'provincial-capital
          #:names '((fr . "Bruges") (en . "Bruges")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Kortrijk"
          #:inhabitants 78000 #:role 'city #:names '((fr . "Courtrai")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Oostende"
          #:inhabitants 72000 #:role 'city #:names '((fr . "Ostende")))
        (make-division #:kind 'municipality #:local-kind 'gemeente #:name "Roeselare"
          #:inhabitants 64000 #:role 'city #:names '((fr . "Roulers")))
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 6000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Menapiorum"))
        (make-era #:from 476 #:to 1499 #:country 'county_of_flanders #:culture 'flemish
          #:religion 'catholic #:inhabitants 25000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Flanders"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'flemish #:religion 'catholic #:inhabitants 123000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Flanders"))
      ))
    (make-province #:key 'brabant_wallon #:nuts "BE31" #:name "Walloon Brabant"
      #:kind 'land #:own-languages '(fr)
      #:names '((fr . "Brabant wallon") (nl . "Waals-Brabant") (de . "Wallonisch-Brabant"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 414000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Wavre"
          #:inhabitants 35000 #:role 'provincial-capital)
        (make-division #:kind 'municipality #:local-kind 'commune
          #:name "Ottignies-Louvain-la-Neuve" #:inhabitants 31000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune
          #:name "Braine-l'Alleud" #:inhabitants 40000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Nivelles"
          #:inhabitants 29000 #:role 'city #:names '((nl . "Nijvel")))
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 3000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Nerviorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_brabant #:culture 'walloon
          #:religion 'catholic #:inhabitants 8000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'walloon #:religion 'catholic #:inhabitants 41000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
      ))
    (make-province #:key 'hainaut #:nuts "BE32" #:name "Hainaut" #:kind 'land
      #:own-languages '(fr)
      #:names '((fr . "Hainaut") (nl . "Henegouwen") (de . "Hennegau"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 1360000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Mons"
          #:inhabitants 96000 #:role 'provincial-capital #:names '((nl . "Bergen")))
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Charleroi"
          #:inhabitants 202000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Tournai"
          #:inhabitants 69000 #:role 'city #:names '((nl . "Doornik")))
        (make-division #:kind 'municipality #:local-kind 'commune #:name "La Louvière"
          #:inhabitants 81000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 7000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Nerviorum"))
        (make-era #:from 476 #:to 1499 #:country 'county_of_hainaut #:culture 'walloon
          #:religion 'catholic #:inhabitants 27000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Hainaut"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'walloon #:religion 'catholic #:inhabitants 136000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Hainaut"))
      ))
    (make-province #:key 'liege #:nuts "BE33" #:name "Liège" #:kind 'land
      #:own-languages '(fr) #:names '((fr . "Liège") (nl . "Luik") (de . "Lüttich"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 1119000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Liège"
          #:inhabitants 195000 #:role 'provincial-capital
          #:names '((nl . "Luik") (de . "Lüttich")))
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Verviers"
          #:inhabitants 55000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Seraing"
          #:inhabitants 63000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Herstal"
          #:inhabitants 40000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 6000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Tungrorum"))
        (make-era #:from 476 #:to 1499 #:country 'prince_bishopric_of_liege
          #:culture 'walloon #:religion 'catholic #:inhabitants 22000
          #:division (make-division #:kind 'prince-bishopric #:local-kind 'prince-bishopric #:name "Prince-Bishopric of Liège"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'walloon #:religion 'catholic #:inhabitants 112000
          #:division (make-division #:kind 'prince-bishopric #:local-kind 'prince-bishopric #:name "Prince-Bishopric of Liège"))
      ))
    (make-province #:key 'luxembourg_be #:nuts "BE34" #:name "Luxembourg" #:kind 'land
      #:own-languages '(fr)
      #:names '((fr . "Luxembourg") (nl . "Luxemburg") (de . "Luxemburg"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 297000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Arlon"
          #:inhabitants 30000 #:role 'provincial-capital
          #:names '((nl . "Aarlen") (de . "Arel")))
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Bastogne"
          #:inhabitants 17000 #:role 'city #:names '((nl . "Bastenaken")))
        (make-division #:kind 'municipality #:local-kind 'commune
          #:name "Marche-en-Famenne" #:inhabitants 18000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune
          #:name "Libramont-Chevigny" #:inhabitants 11000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 3000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Treverorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_luxembourg
          #:culture 'luxembourgish #:religion 'catholic #:inhabitants 6000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Luxembourg"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'luxembourgish #:religion 'catholic #:inhabitants 30000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Luxembourg"))
      ))
    (make-province #:key 'namur #:nuts "BE35" #:name "Namur" #:kind 'land
      #:own-languages '(fr) #:names '((fr . "Namur") (nl . "Namen") (de . "Namur"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 503000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Namur"
          #:inhabitants 112000 #:role 'provincial-capital #:names '((nl . "Namen")))
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Dinant"
          #:inhabitants 13000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Sambreville"
          #:inhabitants 28000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Gembloux"
          #:inhabitants 25000 #:role 'city)
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 3000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Tungrorum"))
        (make-era #:from 476 #:to 1499 #:country 'county_of_namur #:culture 'walloon
          #:religion 'catholic #:inhabitants 10000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Namur"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'walloon #:religion 'catholic #:inhabitants 50000
          #:division (make-division #:kind 'county #:local-kind 'county #:name "County of Namur"))
      ))
    (make-province #:key 'brussels #:nuts "BE10" #:name "Brussels-Capital Region"
      #:kind 'land #:own-languages '(nl fr)
      #:names '((nl . "Brussels Hoofdstedelijk Gewest") (fr . "Région de Bruxelles-Capitale") (de . "Region Brüssel-Hauptstadt"))
      #:country 'belgium #:culture 'belgian #:religion 'secular #:inhabitants 1270000
      #:divisions
      (list
        (make-division #:kind 'municipality #:local-kind 'gemeente/commune
          #:name "City of Brussels" #:inhabitants 196000 #:role 'national-capital
          #:names '((fr . "Ville de Bruxelles") (nl . "Stad Brussel")))
        (make-division #:kind 'municipality #:local-kind 'gemeente/commune
          #:name "Schaerbeek" #:inhabitants 132000 #:role 'city
          #:names '((nl . "Schaarbeek")))
        (make-division #:kind 'municipality #:local-kind 'gemeente/commune
          #:name "Anderlecht" #:inhabitants 123000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'gemeente/commune
          #:name "Ixelles" #:inhabitants 87000 #:role 'city #:names '((nl . "Elsene")))
      )
      #:history
      (list
        (make-era #:from -57 #:to 475 #:country 'rome #:culture 'latin
          #:religion 'roman-pagan #:inhabitants 6000
          #:division (make-division #:kind 'civitas #:local-kind 'civitas #:name "Civitas Nerviorum"))
        (make-era #:from 476 #:to 1499 #:country 'duchy_of_brabant #:culture 'flemish
          #:religion 'catholic #:inhabitants 25000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
        (make-era #:from 1500 #:to 1829 #:country 'habsburg_netherlands
          #:culture 'flemish #:religion 'catholic #:inhabitants 127000
          #:division (make-division #:kind 'duchy #:local-kind 'duchy #:name "Duchy of Brabant"))
      ))
  ))

;; German NUTS 2021 level-2 regions: NUTS, key, English, German, Dutch,
;; French, Danish names and population.
(define de-provinces
  (list
    (list "DE94" 'weser_ems "Weser-Ems" "Weser-Ems" "Weser-Ems" "Weser-Ems" "Weser-Ems" 2750000)
    (list "DEF0" 'schleswig_holstein "Schleswig-Holstein" "Schleswig-Holstein" "Sleeswijk-Holstein" "Schleswig-Holstein" "Slesvig-Holsten" 2930000)
    (list "DE60" 'hamburg "Hamburg" "Hamburg" "Hamburg" "Hambourg" "Hamburg" 1900000)
    (list "DE93" 'lueneburg "Lüneburg" "Lüneburg" "Lüneburg" "Lunebourg" "Lüneburg" 1740000)
    (list "DE92" 'hanover "Hanover" "Hannover" "Hannover" "Hanovre" "Hannover" 2170000)
    (list "DE91" 'brunswick "Brunswick" "Braunschweig" "Brunswijk" "Brunswick" "Braunschweig" 1600000)
    (list "DE50" 'bremen "Bremen" "Bremen" "Bremen" "Brême" "Bremen" 685000)
    (list "DE80" 'mecklenburg_vorpommern "Mecklenburg-Western Pomerania" "Mecklenburg-Vorpommern" "Mecklenburg-Voor-Pommeren" "Mecklembourg-Poméranie-Occidentale" "Mecklenburg-Vorpommern" 1610000)
    (list "DE40" 'brandenburg "Brandenburg" "Brandenburg" "Brandenburg" "Brandebourg" "Brandenburg" 2570000)
    (list "DE30" 'berlin "Berlin" "Berlin" "Berlijn" "Berlin" "Berlin" 3870000)
    (list "DEE0" 'saxony_anhalt "Saxony-Anhalt" "Sachsen-Anhalt" "Saksen-Anhalt" "Saxe-Anhalt" "Sachsen-Anhalt" 2180000)
    (list "DED5" 'leipzig "Leipzig" "Leipzig" "Leipzig" "Leipzig" "Leipzig" 1070000)
    (list "DED2" 'dresden "Dresden" "Dresden" "Dresden" "Dresde" "Dresden" 1600000)
    (list "DED4" 'chemnitz "Chemnitz" "Chemnitz" "Chemnitz" "Chemnitz" "Chemnitz" 1090000)
    (list "DEG0" 'thuringia "Thuringia" "Thüringen" "Thüringen" "Thuringe" "Thüringen" 2120000)
    (list "DEA1" 'duesseldorf "Düsseldorf" "Düsseldorf" "Düsseldorf" "Düsseldorf" "Düsseldorf" 5220000)
    (list "DEA2" 'cologne "Cologne" "Köln" "Keulen" "Cologne" "Köln" 4530000)
    (list "DEA5" 'arnsberg "Arnsberg" "Arnsberg" "Arnsberg" "Arnsberg" "Arnsberg" 3590000)
    (list "DEA3" 'muenster "Münster" "Münster" "Münster" "Münster" "Münster" 2630000)
    (list "DEA4" 'detmold "Detmold" "Detmold" "Detmold" "Detmold" "Detmold" 2070000)
    (list "DE73" 'kassel "Kassel" "Kassel" "Kassel" "Cassel" "Kassel" 1220000)
    (list "DE72" 'giessen "Giessen" "Gießen" "Gießen" "Giessen" "Gießen" 1050000)
    (list "DE71" 'darmstadt "Darmstadt" "Darmstadt" "Darmstadt" "Darmstadt" "Darmstadt" 4050000)
    (list "DEB3" 'rhenish_hesse_palatinate "Rhenish Hesse-Palatinate" "Rheinhessen-Pfalz" "Rijn-Hessen-Palts" "Hesse rhénane-Palatinat" "Rhin-Hessen-Pfalz" 2070000)
    (list "DEB1" 'koblenz "Koblenz" "Koblenz" "Koblenz" "Coblence" "Koblenz" 1530000)
    (list "DEB2" 'trier "Trier" "Trier" "Trier" "Trèves" "Trier" 550000)
    (list "DEC0" 'saarland "Saarland" "Saarland" "Saarland" "Sarre" "Saarland" 990000)
    (list "DE12" 'karlsruhe "Karlsruhe" "Karlsruhe" "Karlsruhe" "Karlsruhe" "Karlsruhe" 2806000)
    (list "DE11" 'stuttgart "Stuttgart" "Stuttgart" "Stuttgart" "Stuttgart" "Stuttgart" 4159000)
    (list "DE13" 'freiburg "Freiburg" "Freiburg" "Freiburg" "Fribourg-en-Brisgau" "Freiburg" 2264000)
    (list "DE14" 'tuebingen "Tübingen" "Tübingen" "Tübingen" "Tubingue" "Tübingen" 1854000)
    (list "DE27" 'swabia "Swabia" "Schwaben" "Zwaben" "Souabe" "Schwaben" 1910000)
    (list "DE25" 'middle_franconia "Middle Franconia" "Mittelfranken" "Midden-Franken" "Moyenne-Franconie" "Mellemfranken" 1780000)
    (list "DE26" 'lower_franconia "Lower Franconia" "Unterfranken" "Neder-Franken" "Basse-Franconie" "Nedre Franken" 1320000)
    (list "DE24" 'upper_franconia "Upper Franconia" "Oberfranken" "Opper-Franken" "Haute-Franconie" "Øvre Franken" 1060000)
    (list "DE23" 'upper_palatinate "Upper Palatinate" "Oberpfalz" "Opper-Palts" "Haut-Palatinat" "Øvre Pfalz" 1120000)
    (list "DE22" 'lower_bavaria "Lower Bavaria" "Niederbayern" "Neder-Beieren" "Basse-Bavière" "Nedre Bayern" 1240000)
    (list "DE21" 'upper_bavaria "Upper Bavaria" "Oberbayern" "Opper-Beieren" "Haute-Bavière" "Øvre Bayern" 4720000)
  ))

;; Major divisions per German NUTS region, keyed by NUTS_ID.
(define de-cities
  (list
    (cons "DE94"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Oldenburg"
          #:inhabitants 171000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Osnabrück"
          #:inhabitants 165000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Emden"
          #:inhabitants 51000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Wilhelmshaven"
          #:inhabitants 76000 #:role 'city)
      ))
    (cons "DEF0"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Kiel"
          #:inhabitants 250000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Lübeck"
          #:inhabitants 216000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Flensburg"
          #:inhabitants 90000 #:role 'city #:names '((da . "Flensborg")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Neumünster"
          #:inhabitants 80000 #:role 'city)
      ))
    (cons "DE60"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Hamburg"
          #:inhabitants 1900000 #:role 'state-capital)
        (make-division #:kind 'borough #:local-kind 'bezirk #:name "Altona"
          #:inhabitants 280000 #:role 'city)
        (make-division #:kind 'borough #:local-kind 'bezirk #:name "Harburg"
          #:inhabitants 170000 #:role 'city)
        (make-division #:kind 'borough #:local-kind 'bezirk #:name "Bergedorf"
          #:inhabitants 130000 #:role 'city)
      ))
    (cons "DE93"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Lüneburg"
          #:inhabitants 77000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Celle"
          #:inhabitants 70000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Stade"
          #:inhabitants 48000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Buxtehude"
          #:inhabitants 41000 #:role 'city)
      ))
    (cons "DE92"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Hannover"
          #:inhabitants 538000 #:role 'state-capital
          #:names '((en . "Hanover") (fr . "Hanovre")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Garbsen"
          #:inhabitants 62000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Laatzen"
          #:inhabitants 42000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Lehrte"
          #:inhabitants 45000 #:role 'city)
      ))
    (cons "DE91"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Braunschweig"
          #:inhabitants 251000 #:role 'regional-capital
          #:names '((en . "Brunswick") (fr . "Brunswick") (nl . "Brunswijk")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Wolfsburg"
          #:inhabitants 125000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Salzgitter"
          #:inhabitants 104000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Wolfenbüttel"
          #:inhabitants 52000 #:role 'city)
      ))
    (cons "DE50"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bremen"
          #:inhabitants 570000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bremerhaven"
          #:inhabitants 114000 #:role 'city)
        (make-division #:kind 'borough #:local-kind 'bezirk #:name "Vegesack"
          #:inhabitants 35000 #:role 'city)
        (make-division #:kind 'borough #:local-kind 'bezirk #:name "Blumenthal"
          #:inhabitants 38000 #:role 'city)
      ))
    (cons "DE80"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Schwerin"
          #:inhabitants 96000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Rostock"
          #:inhabitants 209000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Stralsund"
          #:inhabitants 59000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Greifswald"
          #:inhabitants 60000 #:role 'city)
      ))
    (cons "DE40"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Potsdam"
          #:inhabitants 185000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Cottbus"
          #:inhabitants 98000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Brandenburg an der Havel" #:inhabitants 73000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Frankfurt (Oder)" #:inhabitants 58000 #:role 'city)
      ))
    (cons "DE30"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Berlin"
          #:inhabitants 3870000 #:role 'national-capital)
        (make-division #:kind 'borough #:local-kind 'bezirk #:name "Spandau"
          #:inhabitants 250000 #:role 'city)
        (make-division #:kind 'borough #:local-kind 'bezirk #:name "Neukölln"
          #:inhabitants 330000 #:role 'city)
        (make-division #:kind 'borough #:local-kind 'bezirk #:name "Köpenick"
          #:inhabitants 68000 #:role 'city)
      ))
    (cons "DEE0"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Magdeburg"
          #:inhabitants 240000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Halle (Saale)"
          #:inhabitants 240000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Dessau-Roßlau"
          #:inhabitants 78000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Stendal"
          #:inhabitants 39000 #:role 'city)
      ))
    (cons "DED5"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Leipzig"
          #:inhabitants 601000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Grimma"
          #:inhabitants 28000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Delitzsch"
          #:inhabitants 25000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Wurzen"
          #:inhabitants 16000 #:role 'city)
      ))
    (cons "DED2"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Dresden"
          #:inhabitants 557000 #:role 'state-capital #:names '((fr . "Dresde")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Görlitz"
          #:inhabitants 56000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bautzen"
          #:inhabitants 38000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Meißen"
          #:inhabitants 28000 #:role 'city)
      ))
    (cons "DED4"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Chemnitz"
          #:inhabitants 247000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Zwickau"
          #:inhabitants 87000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Plauen"
          #:inhabitants 64000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Freiberg"
          #:inhabitants 40000 #:role 'city)
      ))
    (cons "DEG0"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Erfurt"
          #:inhabitants 215000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Jena"
          #:inhabitants 111000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Gera"
          #:inhabitants 93000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Weimar"
          #:inhabitants 65000 #:role 'city)
      ))
    (cons "DEA1"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Düsseldorf"
          #:inhabitants 619000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Duisburg"
          #:inhabitants 496000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Wuppertal"
          #:inhabitants 355000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Mönchengladbach"
          #:inhabitants 261000 #:role 'city)
      ))
    (cons "DEA2"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Köln"
          #:inhabitants 1080000 #:role 'regional-capital
          #:names '((en . "Cologne") (fr . "Cologne") (nl . "Keulen")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bonn"
          #:inhabitants 330000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Aachen"
          #:inhabitants 249000 #:role 'city
          #:names '((fr . "Aix-la-Chapelle") (nl . "Aken")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Leverkusen"
          #:inhabitants 164000 #:role 'city)
      ))
    (cons "DEA5"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Arnsberg"
          #:inhabitants 74000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Dortmund"
          #:inhabitants 588000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Essen"
          #:inhabitants 583000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bochum"
          #:inhabitants 365000 #:role 'city)
      ))
    (cons "DEA3"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Münster"
          #:inhabitants 317000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Gelsenkirchen"
          #:inhabitants 260000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bottrop"
          #:inhabitants 117000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bocholt"
          #:inhabitants 71000 #:role 'city)
      ))
    (cons "DEA4"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Detmold"
          #:inhabitants 75000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bielefeld"
          #:inhabitants 334000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Paderborn"
          #:inhabitants 152000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Gütersloh"
          #:inhabitants 102000 #:role 'city)
      ))
    (cons "DE73"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Kassel"
          #:inhabitants 201000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Fulda"
          #:inhabitants 69000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bad Hersfeld"
          #:inhabitants 30000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Korbach"
          #:inhabitants 24000 #:role 'city)
      ))
    (cons "DE72"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Gießen"
          #:inhabitants 91000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Marburg"
          #:inhabitants 77000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Wetzlar"
          #:inhabitants 54000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Bad Homburg vor der Höhe" #:inhabitants 54000 #:role 'city)
      ))
    (cons "DE71"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Wiesbaden"
          #:inhabitants 278000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Darmstadt"
          #:inhabitants 162000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Frankfurt am Main" #:inhabitants 755000 #:role 'city
          #:names '((nl . "Frankfurt aan de Main")))
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Offenbach am Main" #:inhabitants 131000 #:role 'city)
      ))
    (cons "DEB3"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Mainz"
          #:inhabitants 218000 #:role 'state-capital #:names '((fr . "Mayence")))
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Ludwigshafen am Rhein" #:inhabitants 173000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Kaiserslautern"
          #:inhabitants 100000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Worms"
          #:inhabitants 85000 #:role 'city)
      ))
    (cons "DEB1"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Koblenz"
          #:inhabitants 115000 #:role 'regional-capital #:names '((fr . "Coblence")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Neuwied"
          #:inhabitants 65000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bad Kreuznach"
          #:inhabitants 52000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Andernach"
          #:inhabitants 30000 #:role 'city)
      ))
    (cons "DEB2"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Trier"
          #:inhabitants 111000 #:role 'regional-capital #:names '((fr . "Trèves")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Idar-Oberstein"
          #:inhabitants 29000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Wittlich"
          #:inhabitants 20000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bitburg"
          #:inhabitants 17000 #:role 'city)
      ))
    (cons "DEC0"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Saarbrücken"
          #:inhabitants 180000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Neunkirchen"
          #:inhabitants 46000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Homburg"
          #:inhabitants 42000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Saarlouis"
          #:inhabitants 35000 #:role 'city)
      ))
    (cons "DE12"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Karlsruhe"
          #:inhabitants 309000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Pforzheim"
          #:inhabitants 126000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Baden-Baden"
          #:inhabitants 56000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Rastatt"
          #:inhabitants 51000 #:role 'city)
      ))
    (cons "DE11"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Stuttgart"
          #:inhabitants 632000 #:role 'state-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Mannheim"
          #:inhabitants 316000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Heilbronn"
          #:inhabitants 130000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Ludwigsburg"
          #:inhabitants 95000 #:role 'city)
      ))
    (cons "DE13"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Freiburg im Breisgau" #:inhabitants 237000 #:role 'regional-capital
          #:names '((en . "Freiburg") (fr . "Fribourg-en-Brisgau")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Konstanz"
          #:inhabitants 86000 #:role 'city #:names '((en . "Constance")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Offenburg"
          #:inhabitants 62000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Lörrach"
          #:inhabitants 51000 #:role 'city)
      ))
    (cons "DE14"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Tübingen"
          #:inhabitants 93000 #:role 'regional-capital #:names '((fr . "Tubingue")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Reutlingen"
          #:inhabitants 118000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Ulm"
          #:inhabitants 128000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Albstadt"
          #:inhabitants 45000 #:role 'city)
      ))
    (cons "DE27"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Augsburg"
          #:inhabitants 302000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Kempten (Allgäu)" #:inhabitants 71000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Memmingen"
          #:inhabitants 46000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Kaufbeuren"
          #:inhabitants 45000 #:role 'city)
      ))
    (cons "DE25"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Ansbach"
          #:inhabitants 42000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Nürnberg"
          #:inhabitants 524000 #:role 'city
          #:names '((en . "Nuremberg") (fr . "Nuremberg") (nl . "Neurenberg")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Fürth"
          #:inhabitants 132000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Erlangen"
          #:inhabitants 117000 #:role 'city)
      ))
    (cons "DE26"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Würzburg"
          #:inhabitants 128000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Aschaffenburg"
          #:inhabitants 73000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Schweinfurt"
          #:inhabitants 56000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Kitzingen"
          #:inhabitants 23000 #:role 'city)
      ))
    (cons "DE24"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bayreuth"
          #:inhabitants 75000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Bamberg"
          #:inhabitants 78000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Hof"
          #:inhabitants 46000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Coburg"
          #:inhabitants 42000 #:role 'city)
      ))
    (cons "DE23"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Regensburg"
          #:inhabitants 158000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Amberg"
          #:inhabitants 43000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt
          #:name "Weiden in der Oberpfalz" #:inhabitants 44000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Schwandorf"
          #:inhabitants 30000 #:role 'city)
      ))
    (cons "DE22"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Landshut"
          #:inhabitants 75000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Passau"
          #:inhabitants 54000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Straubing"
          #:inhabitants 49000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Deggendorf"
          #:inhabitants 38000 #:role 'city)
      ))
    (cons "DE21"
      (list
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "München"
          #:inhabitants 1490000 #:role 'state-capital
          #:names '((en . "Munich") (fr . "Munich")))
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Ingolstadt"
          #:inhabitants 139000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Rosenheim"
          #:inhabitants 65000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'stadt #:name "Freising"
          #:inhabitants 49000 #:role 'city)
      ))
  ))

;; Danish regions: NUTS, key, English, Danish, German, Dutch, French names
;; and population.
(define dk-provinces
  (list
    (list "DK01" 'hovedstaden "Capital Region of Denmark" "Region Hovedstaden" "Region Hauptstadt" "Hoofdstadregio" "Région de la capitale" 1870000)
    (list "DK02" 'sjaelland "Region Zealand" "Region Sjælland" "Region Seeland" "Regio Seeland" "Région de Zélande" 840000)
    (list "DK03" 'syddanmark "Region of Southern Denmark" "Region Syddanmark" "Region Süddänemark" "Regio Zuid-Denemarken" "Région du Danemark du Sud" 1230000)
    (list "DK04" 'midtjylland "Central Denmark Region" "Region Midtjylland" "Region Mitteljütland" "Regio Midden-Jutland" "Région du Danemark central" 1330000)
    (list "DK05" 'nordjylland "North Denmark Region" "Region Nordjylland" "Region Nordjütland" "Regio Noord-Jutland" "Région du Danemark du Nord" 590000)
  ))

;; Major divisions per Danish region, keyed by NUTS_ID.
(define dk-cities
  (list
    (cons "DK01"
      (list
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "København"
          #:inhabitants 654000 #:role 'national-capital
          #:names '((en . "Copenhagen") (de . "Kopenhagen") (fr . "Copenhague") (nl . "Kopenhagen")))
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Frederiksberg"
          #:inhabitants 105000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Gentofte"
          #:inhabitants 75000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Helsingør"
          #:inhabitants 47000 #:role 'city #:names '((en . "Elsinore")))
      ))
    (cons "DK02"
      (list
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Sorø"
          #:inhabitants 8000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Roskilde"
          #:inhabitants 52000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Næstved"
          #:inhabitants 45000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Holbæk"
          #:inhabitants 30000 #:role 'city)
      ))
    (cons "DK03"
      (list
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Vejle"
          #:inhabitants 60000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Odense"
          #:inhabitants 181000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Esbjerg"
          #:inhabitants 72000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Kolding"
          #:inhabitants 63000 #:role 'city)
      ))
    (cons "DK04"
      (list
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Viborg"
          #:inhabitants 42000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Aarhus"
          #:inhabitants 286000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Herning"
          #:inhabitants 51000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Randers"
          #:inhabitants 63000 #:role 'city)
      ))
    (cons "DK05"
      (list
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Aalborg"
          #:inhabitants 145000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Hjørring"
          #:inhabitants 25000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Frederikshavn"
          #:inhabitants 23000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'kommune #:name "Thisted"
          #:inhabitants 13000 #:role 'city)
      ))
  ))

;; Major divisions of the Grand Duchy of Luxembourg.
(define lu-cities
  (list
    (cons "LU00"
      (list
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Luxembourg"
          #:inhabitants 128000 #:role 'national-capital
          #:names '((lb . "Lëtzebuerg") (de . "Luxemburg")))
        (make-division #:kind 'municipality #:local-kind 'commune
          #:name "Esch-sur-Alzette" #:inhabitants 36000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Differdange"
          #:inhabitants 29000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'commune #:name "Dudelange"
          #:inhabitants 21000 #:role 'city)
      ))
  ))

;; German state (ISO 3166-2 code) of each NUTS region, for shared history.
(define de-state
  (list
    (cons "DE11" 'BW)
    (cons "DE12" 'BW)
    (cons "DE13" 'BW)
    (cons "DE14" 'BW)
    (cons "DE21" 'BY)
    (cons "DE22" 'BY)
    (cons "DE23" 'BY)
    (cons "DE24" 'BY)
    (cons "DE25" 'BY)
    (cons "DE26" 'BY)
    (cons "DE27" 'BY)
    (cons "DE30" 'BE)
    (cons "DE40" 'BB)
    (cons "DE50" 'HB)
    (cons "DE60" 'HH)
    (cons "DE71" 'HE)
    (cons "DE72" 'HE)
    (cons "DE73" 'HE)
    (cons "DE80" 'MV)
    (cons "DE91" 'NI)
    (cons "DE92" 'NI)
    (cons "DE93" 'NI)
    (cons "DE94" 'NI)
    (cons "DEA1" 'NW)
    (cons "DEA2" 'NW)
    (cons "DEA3" 'NW)
    (cons "DEA4" 'NW)
    (cons "DEA5" 'NW)
    (cons "DEB1" 'RP)
    (cons "DEB2" 'RP)
    (cons "DEB3" 'RP)
    (cons "DEC0" 'SL)
    (cons "DED2" 'SN)
    (cons "DED4" 'SN)
    (cons "DED5" 'SN)
    (cons "DEE0" 'ST)
    (cons "DEF0" 'SH)
    (cons "DEG0" 'TH)
  ))

;; Whether a German state or NUTS region was inside the Roman Empire.
(define roman
  (list
    (cons 'BW #t)
    (cons 'BY #t)
    (cons 'HE #t)
    (cons 'NW #t)
    (cons 'RP #t)
    (cons 'SL #t)
    (cons 'BE #f)
    (cons 'BB #f)
    (cons 'HB #f)
    (cons 'HH #f)
    (cons 'MV #f)
    (cons 'NI #f)
    (cons 'SN #f)
    (cons 'ST #f)
    (cons 'SH #f)
    (cons 'TH #f)
    (cons 'DEA3 #f)
    (cons 'DEA4 #f)
  ))

;; Tribe or people of each German state or NUTS region outside the Empire.
(define tribe
  (list
    (cons 'BE "Semnones")
    (cons 'BB "Polabian Slavs")
    (cons 'HB "Saxons")
    (cons 'HH "Saxons")
    (cons 'MV "Polabian Slavs")
    (cons 'NI "Saxons")
    (cons 'SN "Sorbs")
    (cons 'ST "Polabian Slavs")
    (cons 'SH "Angles")
    (cons 'TH "Thuringians")
    (cons 'DEA3 "Saxons")
    (cons 'DEA4 "Saxons")
  ))

;; Roman civitas names for NUTS regions inside the Empire.
(define roman-names
  (list
    (cons "DE11" "Civitas Sumelocennae")
    (cons "DE12" "Civitas Lopoduni")
    (cons "DE13" "Civitas Taroduni")
    (cons "DE14" "Civitas Arae Flaviae")
    (cons "DE21" "Civitas Baiuvariorum")
    (cons "DE22" "Civitas Batavis")
    (cons "DE23" "Civitas Castra Regina")
    (cons "DE24" "Civitas Franconiae")
    (cons "DE25" "Civitas Norica")
    (cons "DE26" "Civitas Herbipolensis")
    (cons "DE27" "Civitas Augusta Vindelicorum")
    (cons "DE71" "Civitas Mattiacorum")
    (cons "DE72" "Civitas Chatti")
    (cons "DE73" "Civitas Chatti")
    (cons "DEA1" "Civitas Germaniae Inferioris")
    (cons "DEA2" "Colonia Claudia Ara Agrippinensium")
    (cons "DEA5" "Civitas Germaniae Inferioris")
    (cons "DEB1" "Civitas Confluentes")
    (cons "DEB2" "Augusta Treverorum")
    (cons "DEB3" "Mogontiacum")
    (cons "DEC0" "Civitas Saravica")
  ))

;; Medieval and early-modern polities per German state:
;; (country name kind local-kind religion culture).
(define history-by-state
  (list
    (cons 'BW
      (list
        (cons 'medieval
          (list 'duchy_of_wurttemberg "Duchy of Württemberg" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'duchy_of_wurttemberg "Duchy of Württemberg" 'duchy
                'herzogtum 'protestant 'german))
      ))
    (cons 'BY
      (list
        (cons 'medieval
          (list 'duchy_of_bavaria "Duchy of Bavaria" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'electorate_of_bavaria "Electorate of Bavaria" 'electorate
                'kurfuerstentum 'catholic 'german))
      ))
    (cons 'BE
      (list
        (cons 'medieval
          (list 'margraviate_of_brandenburg "Margraviate of Brandenburg" 'margraviate
                'markgrafschaft 'catholic 'germanic))
        (cons 'early
          (list 'kingdom_of_prussia "Kingdom of Prussia" 'kingdom
                'koenigreich 'protestant 'german))
      ))
    (cons 'BB
      (list
        (cons 'medieval
          (list 'margraviate_of_brandenburg "Margraviate of Brandenburg" 'margraviate
                'markgrafschaft 'catholic 'germanic))
        (cons 'early
          (list 'kingdom_of_prussia "Kingdom of Prussia" 'kingdom
                'koenigreich 'protestant 'german))
      ))
    (cons 'HB
      (list
        (cons 'medieval
          (list 'holy_roman_empire "Free Imperial City of Bremen" 'free_city
                'reichsstadt 'catholic 'germanic))
        (cons 'early
          (list 'holy_roman_empire "Free Imperial City of Bremen" 'free_city
                'reichsstadt 'protestant 'german))
      ))
    (cons 'HH
      (list
        (cons 'medieval
          (list 'holy_roman_empire "Free Imperial City of Hamburg" 'free_city
                'reichsstadt 'catholic 'germanic))
        (cons 'early
          (list 'holy_roman_empire "Free Imperial City of Hamburg" 'free_city
                'reichsstadt 'protestant 'german))
      ))
    (cons 'HE
      (list
        (cons 'medieval
          (list 'landgraviate_of_hesse "Landgraviate of Hesse" 'landgraviate
                'landgrafschaft 'catholic 'germanic))
        (cons 'early
          (list 'landgraviate_of_hesse "Landgraviate of Hesse" 'landgraviate
                'landgrafschaft 'protestant 'german))
      ))
    (cons 'MV
      (list
        (cons 'medieval
          (list 'duchy_of_mecklenburg "Duchy of Mecklenburg" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'duchy_of_mecklenburg "Duchy of Mecklenburg" 'duchy
                'herzogtum 'protestant 'german))
      ))
    (cons 'NI
      (list
        (cons 'medieval
          (list 'duchy_of_brunswick_luneburg "Duchy of Brunswick-Lüneburg" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'electorate_of_hanover "Electorate of Hanover" 'electorate
                'kurfuerstentum 'protestant 'german))
      ))
    (cons 'NW
      (list
        (cons 'medieval
          (list 'duchy_of_westphalia "Duchy of Westphalia" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'kingdom_of_prussia "Kingdom of Prussia" 'kingdom
                'koenigreich 'catholic 'german))
      ))
    (cons 'RP
      (list
        (cons 'medieval
          (list 'electorate_of_trier "Electorate of Trier" 'electorate
                'kurfuerstentum 'catholic 'germanic))
        (cons 'early
          (list 'electorate_of_trier "Electorate of Trier" 'electorate
                'kurfuerstentum 'catholic 'german))
      ))
    (cons 'SL
      (list
        (cons 'medieval
          (list 'county_of_saarbruecken "County of Saarbrücken" 'county
                'grafschaft 'catholic 'germanic))
        (cons 'early
          (list 'county_of_saarbruecken "County of Saarbrücken" 'county
                'grafschaft 'catholic 'german))
      ))
    (cons 'SN
      (list
        (cons 'medieval
          (list 'electorate_of_saxony "Electorate of Saxony" 'electorate
                'kurfuerstentum 'catholic 'germanic))
        (cons 'early
          (list 'electorate_of_saxony "Electorate of Saxony" 'electorate
                'kurfuerstentum 'protestant 'german))
      ))
    (cons 'ST
      (list
        (cons 'medieval
          (list 'archbishopric_of_magdeburg "Prince-Archbishopric of Magdeburg" 'prince-bishopric
                'erzbistum 'catholic 'germanic))
        (cons 'early
          (list 'kingdom_of_prussia "Kingdom of Prussia" 'kingdom
                'koenigreich 'protestant 'german))
      ))
    (cons 'SH
      (list
        (cons 'medieval
          (list 'duchy_of_schleswig "Duchy of Schleswig" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'duchy_of_schleswig_holstein "Duchy of Schleswig-Holstein" 'duchy
                'herzogtum 'protestant 'german))
      ))
    (cons 'TH
      (list
        (cons 'medieval
          (list 'landgraviate_of_thuringia "Landgraviate of Thuringia" 'landgraviate
                'landgrafschaft 'catholic 'germanic))
        (cons 'early
          (list 'landgraviate_of_thuringia "Landgraviate of Thuringia" 'landgraviate
                'landgrafschaft 'protestant 'german))
      ))
  ))

;; Region-specific refinements for the Rhineland and Palatinate, keyed by
;; NUTS_ID.
(define history-by-region
  (list
    (cons "DEB1"
      (list
        (cons 'medieval
          (list 'electorate_of_trier "Electorate of Trier" 'electorate
                'kurfuerstentum 'catholic 'germanic))
        (cons 'early
          (list 'electorate_of_trier "Electorate of Trier" 'electorate
                'kurfuerstentum 'catholic 'german))
      ))
    (cons "DEB2"
      (list
        (cons 'medieval
          (list 'electorate_of_trier "Electorate of Trier" 'electorate
                'kurfuerstentum 'catholic 'germanic))
        (cons 'early
          (list 'electorate_of_trier "Electorate of Trier" 'electorate
                'kurfuerstentum 'catholic 'german))
      ))
    (cons "DEB3"
      (list
        (cons 'medieval
          (list 'electorate_of_the_palatinate "Electorate of the Palatinate" 'electorate
                'kurfuerstentum 'catholic 'germanic))
        (cons 'early
          (list 'electorate_of_the_palatinate "Electorate of the Palatinate" 'electorate
                'kurfuerstentum 'protestant 'german))
      ))
    (cons "DEA1"
      (list
        (cons 'medieval
          (list 'duchy_of_julich_cleves_berg "Duchy of Jülich-Cleves-Berg" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'duchy_of_julich_cleves_berg "Duchy of Jülich-Cleves-Berg" 'duchy
                'herzogtum 'catholic 'german))
      ))
    (cons "DEA2"
      (list
        (cons 'medieval
          (list 'electorate_of_cologne "Electorate of Cologne" 'electorate
                'kurfuerstentum 'catholic 'germanic))
        (cons 'early
          (list 'electorate_of_cologne "Electorate of Cologne" 'electorate
                'kurfuerstentum 'catholic 'german))
      ))
    (cons "DEA5"
      (list
        (cons 'medieval
          (list 'electorate_of_cologne "Electorate of Cologne" 'electorate
                'kurfuerstentum 'catholic 'germanic))
        (cons 'early
          (list 'kingdom_of_prussia "Kingdom of Prussia" 'kingdom
                'koenigreich 'protestant 'german))
      ))
    (cons "DEA3"
      (list
        (cons 'medieval
          (list 'prince_bishopric_of_muenster "Prince-Bishopric of Münster" 'prince-bishopric
                'hochstift 'catholic 'germanic))
        (cons 'early
          (list 'prince_bishopric_of_muenster "Prince-Bishopric of Münster" 'prince-bishopric
                'hochstift 'catholic 'german))
      ))
    (cons "DEA4"
      (list
        (cons 'medieval
          (list 'county_of_lippe "County of Lippe" 'county
                'grafschaft 'catholic 'germanic))
        (cons 'early
          (list 'county_of_lippe "County of Lippe" 'county
                'grafschaft 'protestant 'german))
      ))
    (cons "DE71"
      (list
        (cons 'medieval
          (list 'landgraviate_of_hesse "Landgraviate of Hesse" 'landgraviate
                'landgrafschaft 'catholic 'germanic))
        (cons 'early
          (list 'grand_duchy_of_hesse "Grand Duchy of Hesse" 'grand_duchy
                'grossherzogtum 'protestant 'german))
      ))
    (cons "DE12"
      (list
        (cons 'medieval
          (list 'margraviate_of_baden "Margraviate of Baden" 'margraviate
                'markgrafschaft 'catholic 'germanic))
        (cons 'early
          (list 'grand_duchy_of_baden "Grand Duchy of Baden" 'grand_duchy
                'grossherzogtum 'protestant 'german))
      ))
    (cons "DE13"
      (list
        (cons 'medieval
          (list 'margraviate_of_baden "Margraviate of Baden" 'margraviate
                'markgrafschaft 'catholic 'germanic))
        (cons 'early
          (list 'grand_duchy_of_baden "Grand Duchy of Baden" 'grand_duchy
                'grossherzogtum 'protestant 'german))
      ))
    (cons "DE14"
      (list
        (cons 'medieval
          (list 'duchy_of_wurttemberg "Duchy of Württemberg" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'duchy_of_wurttemberg "Duchy of Württemberg" 'duchy
                'herzogtum 'protestant 'german))
      ))
    (cons "DE11"
      (list
        (cons 'medieval
          (list 'duchy_of_wurttemberg "Duchy of Württemberg" 'duchy
                'herzogtum 'catholic 'germanic))
        (cons 'early
          (list 'duchy_of_wurttemberg "Duchy of Württemberg" 'duchy
                'herzogtum 'protestant 'german))
      ))
  ))

;; Polish NUTS 2021 level-2 regions: NUTS, key, English, Polish, German,
;; Dutch, French, Danish names and population.
(define pl-provinces
  (list
    (list "PL42" 'west_pomerania "West Pomerania" "Zachodniopomorskie" "Westpommern" "West-Pommeren" "Poméranie-Occidentale" "Vestpommern" 1660000)
    (list "PL43" 'lubusz "Lubusz" "Lubuskie" "Lebus" "Lubusz" "Lubusz" "Lubusz" 980000)
    (list "PL41" 'greater_poland "Greater Poland" "Wielkopolskie" "Großpolen" "Groot-Polen" "Grande-Pologne" "Storpolen" 3500000)
    (list "PL61" 'kuyavia_pomerania "Kuyavia-Pomerania" "Kujawsko-pomorskie" "Kujawien-Pommern" "Kujavië-Pommeren" "Cujavie-Poméranie" "Kujavien-Pommern" 2020000)
    (list "PL63" 'pomerania "Pomerania" "Pomorskie" "Pommern" "Pommeren" "Poméranie" "Pommern" 2360000)
    (list "PL62" 'warmia_masuria "Warmia-Masuria" "Warmińsko-mazurskie" "Ermland-Masuren" "Warmië-Mazurië" "Varmie-Mazurie" "Ermland-Masurien" 1390000)
    (list "PL84" 'podlasie "Podlasie" "Podlaskie" "Podlachien" "Podlachië" "Podlachie" "Podlachien" 1150000)
    (list "PL91" 'warsaw_capital "Warsaw Capital Region" "Warszawski stołeczny" "Hauptstadtregion Warschau" "Hoofdstedelijke regio Warschau" "Région de la capitale Varsovie" "Hovedstadsregionen Warszawa" 3110000)
    (list "PL92" 'mazovia "Mazovia" "Mazowiecki regionalny" "Mazowien" "Mazovië" "Mazovie" "Mazovien" 2420000)
    (list "PL71" 'lodz "Łódź Voivodeship" "Łódzkie" "Lodz" "Łódź" "Łódź" "Lodz" 2390000)
    (list "PL81" 'lublin "Lublin Voivodeship" "Lubelskie" "Lublin" "Lublin" "Lublin" "Lublin" 2050000)
    (list "PL51" 'lower_silesia "Lower Silesia" "Dolnośląskie" "Niederschlesien" "Neder-Silezië" "Basse-Silésie" "Nedreschlesien" 2900000)
    (list "PL52" 'opole "Opole Voivodeship" "Opolskie" "Oppeln" "Opole" "Opole" "Opole" 940000)
    (list "PL22" 'silesia "Silesia" "Śląskie" "Schlesien" "Silezië" "Silésie" "Schlesien" 4280000)
    (list "PL21" 'lesser_poland "Lesser Poland" "Małopolskie" "Kleinpolen" "Klein-Polen" "Petite-Pologne" "Lillepolen" 3430000)
    (list "PL72" 'holy_cross "Holy Cross Voivodeship" "Świętokrzyskie" "Heiligkreuz" "Heilig Kruis" "Sainte-Croix" "Helligkors" 1180000)
    (list "PL82" 'subcarpathia "Subcarpathia" "Podkarpackie" "Karpatenvorland" "Subkarpaten" "Basses-Carpates" "Subkarpater" 2090000)
  ))

;; Major divisions per Polish NUTS region, keyed by NUTS_ID.
(define pl-cities
  (list
    (cons "PL42"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Szczecin"
          #:inhabitants 396000 #:role 'regional-capital
          #:names '((de . "Stettin") (nl . "Stettin") (fr . "Stettin") (da . "Stettin")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Koszalin"
          #:inhabitants 107000 #:role 'city #:names '((de . "Köslin")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Stargard"
          #:inhabitants 68000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Kołobrzeg"
          #:inhabitants 46000 #:role 'city #:names '((de . "Kolberg")))
      ))
    (cons "PL43"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto
          #:name "Gorzów Wielkopolski" #:inhabitants 123000 #:role 'regional-capital
          #:names '((de . "Landsberg an der Warthe")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Zielona Góra"
          #:inhabitants 141000 #:role 'regional-capital #:names '((de . "Grünberg")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Nowa Sól"
          #:inhabitants 38000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Żary"
          #:inhabitants 37000 #:role 'city #:names '((de . "Sorau")))
      ))
    (cons "PL41"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Poznań"
          #:inhabitants 540000 #:role 'regional-capital
          #:names '((de . "Posen") (nl . "Posen") (fr . "Posnanie") (da . "Posen")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Kalisz"
          #:inhabitants 99000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Konin"
          #:inhabitants 72000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Piła"
          #:inhabitants 72000 #:role 'city #:names '((de . "Schneidemühl")))
      ))
    (cons "PL61"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Bydgoszcz"
          #:inhabitants 344000 #:role 'regional-capital #:names '((de . "Bromberg")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Toruń"
          #:inhabitants 198000 #:role 'regional-capital #:names '((de . "Thorn")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Włocławek"
          #:inhabitants 107000 #:role 'city #:names '((de . "Leslau")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Grudziądz"
          #:inhabitants 93000 #:role 'city #:names '((de . "Graudenz")))
      ))
    (cons "PL63"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Gdańsk"
          #:inhabitants 486000 #:role 'regional-capital
          #:names '((de . "Danzig") (nl . "Danzig") (fr . "Dantzig") (da . "Danzig")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Gdynia"
          #:inhabitants 244000 #:role 'city #:names '((de . "Gdingen")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Słupsk"
          #:inhabitants 90000 #:role 'city #:names '((de . "Stolp")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Tczew"
          #:inhabitants 60000 #:role 'city #:names '((de . "Dirschau")))
      ))
    (cons "PL62"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Olsztyn"
          #:inhabitants 170000 #:role 'regional-capital #:names '((de . "Allenstein")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Elbląg"
          #:inhabitants 118000 #:role 'city #:names '((de . "Elbing")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Ełk"
          #:inhabitants 62000 #:role 'city #:names '((de . "Lyck")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Iława"
          #:inhabitants 33000 #:role 'city #:names '((de . "Deutsch Eylau")))
      ))
    (cons "PL84"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Białystok"
          #:inhabitants 295000 #:role 'regional-capital
          #:names '((de . "Bialystok") (nl . "Bialystok") (fr . "Bialystok")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Suwałki"
          #:inhabitants 69000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Łomża"
          #:inhabitants 62000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Augustów"
          #:inhabitants 30000 #:role 'city)
      ))
    (cons "PL91"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Warszawa"
          #:inhabitants 1860000 #:role 'national-capital
          #:names '((en . "Warsaw") (de . "Warschau") (nl . "Warschau") (fr . "Varsovie") (da . "Warszawa")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Pruszków"
          #:inhabitants 62000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Legionowo"
          #:inhabitants 54000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Otwock"
          #:inhabitants 44000 #:role 'city)
      ))
    (cons "PL92"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Radom"
          #:inhabitants 198000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Płock"
          #:inhabitants 115000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Siedlce"
          #:inhabitants 77000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Ostrołęka"
          #:inhabitants 51000 #:role 'city)
      ))
    (cons "PL71"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Łódź"
          #:inhabitants 660000 #:role 'regional-capital
          #:names '((de . "Lodz") (nl . "Lodz") (da . "Lodz")))
        (make-division #:kind 'municipality #:local-kind 'miasto
          #:name "Piotrków Trybunalski" #:inhabitants 72000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Pabianice"
          #:inhabitants 64000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto
          #:name "Tomaszów Mazowiecki" #:inhabitants 61000 #:role 'city)
      ))
    (cons "PL81"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Lublin"
          #:inhabitants 331000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Chełm"
          #:inhabitants 61000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Zamość"
          #:inhabitants 63000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Biała Podlaska"
          #:inhabitants 56000 #:role 'city)
      ))
    (cons "PL51"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Wrocław"
          #:inhabitants 640000 #:role 'regional-capital
          #:names '((de . "Breslau") (nl . "Breslau") (fr . "Breslau") (da . "Breslau")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Wałbrzych"
          #:inhabitants 110000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Legnica"
          #:inhabitants 98000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Jelenia Góra"
          #:inhabitants 78000 #:role 'city)
      ))
    (cons "PL52"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Opole"
          #:inhabitants 128000 #:role 'regional-capital #:names '((de . "Oppeln")))
        (make-division #:kind 'municipality #:local-kind 'miasto
          #:name "Kędzierzyn-Koźle" #:inhabitants 58000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Nysa"
          #:inhabitants 43000 #:role 'city #:names '((de . "Neisse")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Brzeg"
          #:inhabitants 35000 #:role 'city #:names '((de . "Brieg")))
      ))
    (cons "PL22"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Katowice"
          #:inhabitants 290000 #:role 'regional-capital #:names '((de . "Kattowitz")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Częstochowa"
          #:inhabitants 210000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Gliwice"
          #:inhabitants 175000 #:role 'city #:names '((de . "Gleiwitz")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Bielsko-Biała"
          #:inhabitants 169000 #:role 'city)
      ))
    (cons "PL21"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Kraków"
          #:inhabitants 780000 #:role 'regional-capital
          #:names '((en . "Cracow") (de . "Krakau") (nl . "Krakau") (fr . "Cracovie") (da . "Krakau")))
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Tarnów"
          #:inhabitants 106000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Nowy Sącz"
          #:inhabitants 83000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Oświęcim"
          #:inhabitants 37000 #:role 'city #:names '((de . "Auschwitz")))
      ))
    (cons "PL72"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Kielce"
          #:inhabitants 193000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'miasto
          #:name "Ostrowiec Świętokrzyski" #:inhabitants 66000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Starachowice"
          #:inhabitants 48000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Sandomierz"
          #:inhabitants 23000 #:role 'city)
      ))
    (cons "PL82"
      (list
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Rzeszów"
          #:inhabitants 196000 #:role 'regional-capital)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Przemyśl"
          #:inhabitants 60000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Stalowa Wola"
          #:inhabitants 60000 #:role 'city)
        (make-division #:kind 'municipality #:local-kind 'miasto #:name "Krosno"
          #:inhabitants 46000 #:role 'city)
      ))
  ))

;; Tribe or people of each Polish region in antiquity.
(define pl-tribes
  (list
    (cons "PL42" "Goths")
    (cons "PL43" "Vandals")
    (cons "PL41" "Vandals")
    (cons "PL61" "Goths")
    (cons "PL63" "Goths")
    (cons "PL62" "Balts")
    (cons "PL84" "Balts")
    (cons "PL91" "Lugii")
    (cons "PL92" "Lugii")
    (cons "PL71" "Vandals")
    (cons "PL81" "Lugii")
    (cons "PL51" "Vandals")
    (cons "PL52" "Vandals")
    (cons "PL22" "Vandals")
    (cons "PL21" "Lugii")
    (cons "PL72" "Vandals")
    (cons "PL82" "Lugii")
  ))

;; Medieval polities of the Polish regions:
;; (country name kind local-kind religion culture).
(define pl-medieval
  (list
    (cons "PL42"
      (list
        'duchy_of_pomerania "Duchy of Pomerania" 'duchy
        'ksiestwo 'catholic 'slavic))
    (cons "PL43"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
    (cons "PL41"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
    (cons "PL61"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
    (cons "PL63"
      (list
        'duchy_of_pomerania "Duchy of Pomerania" 'duchy
        'ksiestwo 'catholic 'slavic))
    (cons "PL62"
      (list
        'teutonic_order "Teutonic Order" 'monastic_state
        'zakon 'catholic 'germanic))
    (cons "PL84"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
    (cons "PL91"
      (list
        'duchy_of_mazovia "Duchy of Mazovia" 'duchy
        'ksiestwo 'catholic 'slavic))
    (cons "PL92"
      (list
        'duchy_of_mazovia "Duchy of Mazovia" 'duchy
        'ksiestwo 'catholic 'slavic))
    (cons "PL71"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
    (cons "PL81"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
    (cons "PL51"
      (list
        'duchy_of_silesia "Duchy of Silesia" 'duchy
        'ksiestwo 'catholic 'slavic))
    (cons "PL52"
      (list
        'duchy_of_opole "Duchy of Opole" 'duchy
        'ksiestwo 'catholic 'slavic))
    (cons "PL22"
      (list
        'duchy_of_silesia "Duchy of Silesia" 'duchy
        'ksiestwo 'catholic 'slavic))
    (cons "PL21"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
    (cons "PL72"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
    (cons "PL82"
      (list
        'kingdom_of_poland "Kingdom of Poland" 'kingdom
        'krolestwo 'catholic 'slavic))
  ))

;; Early-modern Polish-Lithuanian Commonwealth.
(define pl-commonwealth
  (list 'polish_lithuanian_commonwealth "Polish-Lithuanian Commonwealth" 'commonwealth 'rzeczpospolita 'catholic 'polish))

;; Early-modern Kingdom of Prussia, Protestant and German.
(define pl-prussia-protestant
  (list 'kingdom_of_prussia "Kingdom of Prussia" 'kingdom 'krolestwo 'protestant 'german))

;; Early-modern Kingdom of Prussia, Catholic and Polish.
(define pl-prussia-catholic
  (list 'kingdom_of_prussia "Kingdom of Prussia" 'kingdom 'krolestwo 'catholic 'polish))

;; Early-modern polity of each Polish region.
(define pl-early
  (list
    (cons "PL42" pl-prussia-protestant)
    (cons "PL43" pl-prussia-protestant)
    (cons "PL51" pl-prussia-catholic)
    (cons "PL52" pl-prussia-catholic)
    (cons "PL22" pl-prussia-catholic)
    (cons "PL63" pl-prussia-protestant)
    (cons "PL62" pl-prussia-protestant)
    (cons "PL41" pl-commonwealth)
    (cons "PL61" pl-commonwealth)
    (cons "PL84" pl-commonwealth)
    (cons "PL91" pl-commonwealth)
    (cons "PL92" pl-commonwealth)
    (cons "PL71" pl-commonwealth)
    (cons "PL81" pl-commonwealth)
    (cons "PL21" pl-commonwealth)
    (cons "PL72" pl-commonwealth)
    (cons "PL82" pl-commonwealth)
  ))
;; --- France ---
;;
;; French regions: NUTS, key, English name, population, own languages, endonym
;; and the other names (co-official endonyms and exonyms).

(define fr-provinces
  (list
    (list "FR10" 'ile_de_france "Île-de-France" 12300000 '(fr) "Île-de-France" '())
    (list "FRB0" 'centre_val_de_loire "Centre-Val de Loire" 2570000 '(fr)
          "Centre-Val de Loire" '())
    (list "FRC1" 'bourgogne "Burgundy" 1610000 '(fr) "Bourgogne"
          '((de . "Burgund") (nl . "Bourgondië")))
    (list "FRC2" 'franche_comte "Franche-Comté" 1170000 '(fr) "Franche-Comté" '())
    (list "FRD1" 'basse_normandie "Lower Normandy" 1470000 '(fr) "Basse-Normandie"
          '((nl . "Laag-Normandië")))
    (list "FRD2" 'haute_normandie "Upper Normandy" 1840000 '(fr) "Haute-Normandie"
          '((nl . "Hoog-Normandië")))
    (list "FRE1" 'nord_pas_de_calais "Nord-Pas-de-Calais" 4060000 '(fr)
          "Nord-Pas-de-Calais" '())
    (list "FRE2" 'picardie "Picardy" 1930000 '(fr) "Picardie"
          '((nl . "Picardië")))
    (list "FRF1" 'alsace "Alsace" 1880000 '(fr) "Alsace"
          '((de . "Elsass") (nl . "Elzas")))
    (list "FRF2" 'champagne_ardenne "Champagne-Ardenne" 1330000 '(fr)
          "Champagne-Ardenne" '())
    (list "FRF3" 'lorraine "Lorraine" 2340000 '(fr) "Lorraine"
          '((de . "Lothringen") (nl . "Lotharingen")))
    (list "FRG0" 'pays_de_la_loire "Pays de la Loire" 3660000 '(fr)
          "Pays de la Loire" '())
    (list "FRH0" 'brittany "Brittany" 3340000 '(fr br) "Bretagne"
          '((br . "Breizh") (de . "Bretagne") (nl . "Bretagne")))
    (list "FRI1" 'aquitaine "Aquitaine" 3300000 '(fr) "Aquitaine"
          '((de . "Aquitanien")))
    (list "FRI2" 'limousin "Limousin" 740000 '(fr) "Limousin" '())
    (list "FRI3" 'poitou_charentes "Poitou-Charentes" 1790000 '(fr)
          "Poitou-Charentes" '())
    (list "FRJ1" 'languedoc_roussillon "Languedoc-Roussillon" 2820000 '(fr)
          "Languedoc-Roussillon" '())
    (list "FRJ2" 'midi_pyrenees "Midi-Pyrénées" 2950000 '(fr oc) "Midi-Pyrénées"
          '((oc . "Miègjorn-Pirenèus")))
    (list "FRK1" 'auvergne "Auvergne" 1350000 '(fr oc) "Auvergne"
          '((oc . "Auvèrnhe")))
    (list "FRK2" 'rhone_alpes "Rhône-Alpes" 6400000 '(fr) "Rhône-Alpes" '())
    (list "FRL0" 'provence_alpes_cote_d_azur "Provence-Alpes-Côte d'Azur" 5020000
          '(fr) "Provence-Alpes-Côte d'Azur" '())
    (list "FRM0" 'corse "Corsica" 340000 '(fr co) "Corse"
          '((co . "Corsica") (de . "Korsika") (nl . "Corsica")))))

(define fr-cities
  (list
    (cons "FR10"
      (list (city 'commune "Paris" 2100000 'national-capital)
            (city 'commune "Boulogne-Billancourt" 121000 'city)
            (city 'commune "Saint-Denis" 113000 'city)
            (city 'commune "Argenteuil" 110000 'city)))
    (cons "FRB0"
      (list (city 'commune "Orléans" 116000 'regional-capital)
            (city 'commune "Tours" 136000 'city)
            (city 'commune "Bourges" 65000 'city)
            (city 'commune "Blois" 46000 'city)))
    (cons "FRC1"
      (list (city 'commune "Dijon" 159000 'regional-capital)
            (city 'commune "Chalon-sur-Saône" 45000 'city)
            (city 'commune "Auxerre" 35000 'city)
            (city 'commune "Nevers" 32000 'city)))
    (cons "FRC2"
      (list (city 'commune "Besançon" 116000 'regional-capital)
            (city 'commune "Belfort" 47000 'city)
            (city 'commune "Montbéliard" 25000 'city)
            (city 'commune "Lons-le-Saunier" 17000 'city)))
    (cons "FRD1"
      (list (city 'commune "Caen" 106000 'regional-capital)
            (city 'commune "Cherbourg-en-Cotentin" 35000 'city)
            (city 'commune "Alençon" 26000 'city)
            (city 'commune "Lisieux" 20000 'city)))
    (cons "FRD2"
      (list (city 'commune "Rouen" 112000 'regional-capital)
            (city 'commune "Le Havre" 170000 'city)
            (city 'commune "Évreux" 47000 'city)
            (city 'commune "Dieppe" 30000 'city)))
    (cons "FRE1"
      (list (city 'commune "Lille" 232000 'regional-capital)
            (city 'commune "Dunkerque" 87000 'city)
            (city 'commune "Calais" 72000 'city)
            (city 'commune "Arras" 42000 'city)))
    (cons "FRE2"
      (list (city 'commune "Amiens" 133000 'regional-capital)
            (city 'commune "Beauvais" 56000 'city)
            (city 'commune "Saint-Quentin" 53000 'city)
            (city 'commune "Laon" 24000 'city)))
    (cons "FRF1"
      (list (city 'commune "Strasbourg" 285000 'regional-capital)
            (city 'commune "Mulhouse" 108000 'city)
            (city 'commune "Colmar" 69000 'city)
            (city 'commune "Haguenau" 34000 'city)))
    (cons "FRF2"
      (list (city 'commune "Châlons-en-Champagne" 44000 'regional-capital)
            (city 'commune "Reims" 182000 'city)
            (city 'commune "Troyes" 61000 'city)
            (city 'commune "Charleville-Mézières" 46000 'city)))
    (cons "FRF3"
      (list (city 'commune "Metz" 116000 'regional-capital)
            (city 'commune "Nancy" 104000 'city)
            (city 'commune "Thionville" 40000 'city)
            (city 'commune "Épinal" 31000 'city)))
    (cons "FRG0"
      (list (city 'commune "Nantes" 314000 'regional-capital)
            (city 'commune "Angers" 155000 'city)
            (city 'commune "Le Mans" 143000 'city)
            (city 'commune "Laval" 49000 'city)))
    (cons "FRH0"
      (list (city 'commune "Rennes" 222000 'regional-capital)
            (city 'commune "Brest" 139000 'city)
            (city 'commune "Quimper" 63000 'city)
            (city 'commune "Lorient" 57000 'city)))
    (cons "FRI1"
      (list (city 'commune "Bordeaux" 257000 'regional-capital)
            (city 'commune "Pau" 77000 'city)
            (city 'commune "Bayonne" 51000 'city)
            (city 'commune "Périgueux" 30000 'city)))
    (cons "FRI2"
      (list (city 'commune "Limoges" 130000 'regional-capital)
            (city 'commune "Brive-la-Gaillarde" 47000 'city)
            (city 'commune "Tulle" 14000 'city)
            (city 'commune "Guéret" 13000 'city)))
    (cons "FRI3"
      (list (city 'commune "Poitiers" 88000 'regional-capital)
            (city 'commune "La Rochelle" 77000 'city)
            (city 'commune "Niort" 59000 'city)
            (city 'commune "Angoulême" 42000 'city)))
    (cons "FRJ1"
      (list (city 'commune "Montpellier" 285000 'regional-capital)
            (city 'commune "Nîmes" 148000 'city)
            (city 'commune "Perpignan" 119000 'city)
            (city 'commune "Béziers" 77000 'city)))
    (cons "FRJ2"
      (list (city 'commune "Toulouse" 493000 'regional-capital)
            (city 'commune "Montauban" 60000 'city)
            (city 'commune "Albi" 50000 'city)
            (city 'commune "Tarbes" 41000 'city)))
    (cons "FRK1"
      (list (city 'commune "Clermont-Ferrand" 143000 'regional-capital)
            (city 'commune "Aurillac" 26000 'city)
            (city 'commune "Vichy" 25000 'city)
            (city 'commune "Le Puy-en-Velay" 19000 'city)))
    (cons "FRK2"
      (list (city 'commune "Lyon" 522000 'regional-capital)
            (city 'commune "Saint-Étienne" 174000 'city)
            (city 'commune "Grenoble" 158000 'city)
            (city 'commune "Valence" 65000 'city)))
    (cons "FRL0"
      (list (city 'commune "Marseille" 870000 'regional-capital)
            (city 'commune "Nice" 342000 'city)
            (city 'commune "Toulon" 176000 'city)
            (city 'commune "Aix-en-Provence" 143000 'city)))
    (cons "FRM0"
      (list (city 'commune "Ajaccio" 71000 'regional-capital)
            (city 'commune "Bastia" 48000 'city)
            (city 'commune "Porto-Vecchio" 12000 'city)
            (city 'commune "Corte" 7000 'city)))))

;; France: Roman Gaul, the medieval lordships and the early-modern provinces.
;; A region absent from a table takes the default in france-history.

(define fr-antiquity
  (list (cons "FR10" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Parisiorum"))
        (cons "FRB0" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Turonorum"))
        (cons "FRC1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Aeduorum"))
        (cons "FRC2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Sequanorum"))
        (cons "FRD1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Baiocassensium"))
        (cons "FRD2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Rotomagensium"))
        (cons "FRE1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Atrebatum"))
        (cons "FRE2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Ambianorum"))
        (cons "FRF1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Argentoratensium"))
        (cons "FRF2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Remorum"))
        (cons "FRF3" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Mediomatricorum"))
        (cons "FRG0" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Namnetum"))
        (cons "FRH0" (list 'armorica 'celtic 'celtic-pagan 'tribe 'tribe "Armoricani"))
        (cons "FRI1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Burdigalensium"))
        (cons "FRI2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Lemovicum"))
        (cons "FRI3" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Pictonum"))
        (cons "FRJ1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Narbonensium"))
        (cons "FRJ2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Tolosatium"))
        (cons "FRK1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Arvernorum"))
        (cons "FRK2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Lugdunensium"))
        (cons "FRL0" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Massiliensium"))
        (cons "FRM0" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Aleriensium"))))

(define fr-medieval
  (list (cons "FRB0" (list 'county_of_anjou 'french 'catholic 'county 'comte "County of Anjou"))
        (cons "FRC1" (list 'duchy_of_burgundy 'french 'catholic 'duchy 'duche "Duchy of Burgundy"))
        (cons "FRC2" (list 'county_of_burgundy 'french 'catholic 'county 'comte "County of Burgundy"))
        (cons "FRD1" (list 'duchy_of_normandy 'norman 'catholic 'duchy 'duche "Duchy of Normandy"))
        (cons "FRD2" (list 'duchy_of_normandy 'norman 'catholic 'duchy 'duche "Duchy of Normandy"))
        (cons "FRE1" (list 'county_of_flanders 'flemish 'catholic 'county 'comte "County of Flanders"))
        (cons "FRF1" (list 'holy_roman_empire 'german 'catholic 'landgraviate 'landgrafschaft "Landgraviate of Alsace"))
        (cons "FRF2" (list 'county_of_champagne 'french 'catholic 'county 'comte "County of Champagne"))
        (cons "FRF3" (list 'duchy_of_lorraine 'french 'catholic 'duchy 'duche "Duchy of Lorraine"))
        (cons "FRG0" (list 'duchy_of_anjou 'french 'catholic 'duchy 'duche "Duchy of Anjou"))
        (cons "FRH0" (list 'duchy_of_brittany 'breton 'catholic 'duchy 'duche "Duchy of Brittany"))
        (cons "FRI1" (list 'duchy_of_aquitaine 'occitan 'catholic 'duchy 'duche "Duchy of Aquitaine"))
        (cons "FRI2" (list 'viscounty_of_limoges 'occitan 'catholic 'county 'comte "Viscounty of Limoges"))
        (cons "FRI3" (list 'county_of_poitou 'french 'catholic 'county 'comte "County of Poitou"))
        (cons "FRJ1" (list 'county_of_toulouse 'occitan 'catholic 'county 'comte "County of Toulouse"))
        (cons "FRJ2" (list 'county_of_toulouse 'occitan 'catholic 'county 'comte "County of Toulouse"))
        (cons "FRK1" (list 'county_of_auvergne 'occitan 'catholic 'county 'comte "County of Auvergne"))
        (cons "FRK2" (list 'dauphiny_of_vienne 'french 'catholic 'dauphiny 'dauphine "Dauphiné of Viennois"))
        (cons "FRL0" (list 'county_of_provence 'provencal 'catholic 'county 'comte "County of Provence"))
        (cons "FRM0" (list 'republic_of_pisa 'corsican 'catholic 'province 'province "Corsica"))))

(define fr-early
  (list (cons "FRD1" (list 'kingdom_of_france 'norman 'catholic 'province 'province "Province of Normandy"))
        (cons "FRD2" (list 'kingdom_of_france 'norman 'catholic 'province 'province "Province of Normandy"))
        (cons "FRE1" (list 'spanish_netherlands 'flemish 'catholic 'county 'comte "County of Artois"))
        (cons "FRF1" (list 'kingdom_of_france 'german 'catholic 'province 'province "Province of Alsace"))
        (cons "FRF3" (list 'duchy_of_lorraine 'french 'catholic 'duchy 'duche "Duchy of Lorraine"))
        (cons "FRH0" (list 'kingdom_of_france 'breton 'catholic 'province 'province "Province of Brittany"))
        (cons "FRM0" (list 'republic_of_genoa 'corsican 'catholic 'province 'province "Corsica"))))

(define (france-history nuts-id pop)
  (build-history pop
                 (table-ref-or fr-antiquity nuts-id
                               (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Gallorum"))
                 (table-ref-or fr-medieval nuts-id
                               (list 'kingdom_of_france 'french 'catholic 'province 'province "Kingdom of France"))
                 (table-ref-or fr-early nuts-id
                               (list 'kingdom_of_france 'french 'catholic 'province 'province "Kingdom of France"))))

;; --- Switzerland ---

(define ch-provinces
  (list
    (list "CH01" 'region_lemanique "Lake Geneva Region" 1600000 '(fr)
          "Région lémanique" '((de . "Genferseeregion")))
    (list "CH02" 'espace_mittelland "Espace Mittelland" 1850000 '(de fr)
          "Espace Mittelland" '())
    (list "CH03" 'nordwestschweiz "Northwestern Switzerland" 1150000 '(de)
          "Nordwestschweiz" '((fr . "Suisse du Nord-Ouest")))
    (list "CH04" 'zurich "Zurich" 1550000 '(de) "Zürich"
          '((fr . "Zurich") (it . "Zurigo")))
    (list "CH05" 'ostschweiz "Eastern Switzerland" 1150000 '(de) "Ostschweiz"
          '((fr . "Suisse orientale")))
    (list "CH06" 'zentralschweiz "Central Switzerland" 800000 '(de)
          "Zentralschweiz" '((fr . "Suisse centrale")))
    (list "CH07" 'ticino "Ticino" 350000 '(it) "Ticino"
          '((de . "Tessin") (fr . "Tessin")))))

(define ch-cities
  (list
    (cons "CH01"
      (list (city 'commune "Lausanne" 140000 'regional-capital)
            (city 'commune "Genève" 200000 'city)
            (city 'commune "Montreux" 26000 'city)
            (city 'commune "Sion" 35000 'city)))
    (cons "CH02"
      (list (city 'commune "Bern" 134000 'national-capital)
            (city 'commune "Biel/Bienne" 55000 'city)
            (city 'commune "Fribourg" 38000 'city)
            (city 'commune "Neuchâtel" 33000 'city)))
    (cons "CH03"
      (list (city 'gemeinde "Basel" 178000 'regional-capital)
            (city 'gemeinde "Aarau" 21000 'city)
            (city 'gemeinde "Olten" 18000 'city)
            (city 'gemeinde "Liestal" 14000 'city)))
    (cons "CH04"
      (list (city 'gemeinde "Zürich" 420000 'regional-capital)
            (city 'gemeinde "Winterthur" 111000 'city)
            (city 'gemeinde "Uster" 34000 'city)
            (city 'gemeinde "Dietikon" 27000 'city)))
    (cons "CH05"
      (list (city 'gemeinde "St. Gallen" 76000 'regional-capital)
            (city 'gemeinde "Schaffhausen" 36000 'city)
            (city 'gemeinde "Chur" 35000 'city)
            (city 'gemeinde "Frauenfeld" 25000 'city)))
    (cons "CH06"
      (list (city 'gemeinde "Luzern" 82000 'regional-capital)
            (city 'gemeinde "Zug" 30000 'city)
            (city 'gemeinde "Schwyz" 15000 'city)
            (city 'gemeinde "Altdorf" 9000 'city)))
    (cons "CH07"
      (list (city 'comune "Bellinzona" 43000 'regional-capital)
            (city 'comune "Lugano" 62000 'city)
            (city 'comune "Locarno" 16000 'city)
            (city 'comune "Mendrisio" 15000 'city)))))

(define ch-antiquity
  (list (cons "CH01" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Sedunorum"))
        (cons "CH04" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Turicensis"))
        (cons "CH07" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Ticinensis"))))

(define ch-medieval
  (list (cons "CH01" (list 'county_of_savoy 'savoyard 'catholic 'county 'comte "County of Savoy"))
        (cons "CH07" (list 'duchy_of_milan 'italian 'catholic 'duchy 'ducato "Duchy of Milan"))))

(define ch-early
  (list (cons "CH01" (list 'swiss_confederacy 'swiss 'reformed 'canton 'canton "Canton of Vaud"))
        (cons "CH02" (list 'swiss_confederacy 'swiss 'reformed 'canton 'canton "Canton of Bern"))
        (cons "CH07" (list 'swiss_confederacy 'italian 'catholic 'canton 'cantone "Canton of Ticino"))))

(define (swiss-history nuts-id pop)
  (build-history pop
                 (table-ref-or ch-antiquity nuts-id
                               (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Helvetiorum"))
                 (table-ref-or ch-medieval nuts-id
                               (list 'old_swiss_confederacy 'swiss 'catholic 'confederation 'eidgenossenschaft "Old Swiss Confederacy"))
                 (table-ref-or ch-early nuts-id
                               (list 'swiss_confederacy 'swiss 'reformed 'confederation 'eidgenossenschaft "Swiss Confederacy"))))

;; --- Austria ---

(define at-provinces
  (list
    (list "AT11" 'burgenland "Burgenland" 290000 '(de) "Burgenland"
          '((fr . "Burgenland") (nl . "Burgenland")))
    (list "AT12" 'niederosterreich "Lower Austria" 1690000 '(de) "Niederösterreich"
          '((fr . "Basse-Autriche") (nl . "Neder-Oostenrijk")))
    (list "AT13" 'wien "Vienna" 1930000 '(de) "Wien"
          '((fr . "Vienne") (nl . "Wenen")))
    (list "AT21" 'karnten "Carinthia" 560000 '(de) "Kärnten"
          '((fr . "Carinthie") (nl . "Karinthië")))
    (list "AT22" 'steiermark "Styria" 1250000 '(de) "Steiermark"
          '((fr . "Styrie") (nl . "Stiermarken")))
    (list "AT31" 'oberosterreich "Upper Austria" 1480000 '(de) "Oberösterreich"
          '((fr . "Haute-Autriche") (nl . "Opper-Oostenrijk")))
    (list "AT32" 'salzburg "Salzburg" 560000 '(de) "Salzburg"
          '((fr . "Salzbourg") (nl . "Salzburg")))
    (list "AT33" 'tirol "Tyrol" 760000 '(de) "Tirol"
          '((fr . "Tyrol") (nl . "Tirol")))
    (list "AT34" 'vorarlberg "Vorarlberg" 400000 '(de) "Vorarlberg"
          '((fr . "Vorarlberg") (nl . "Vorarlberg")))))

(define at-cities
  (list
    (cons "AT11"
      (list (city 'gemeinde "Eisenstadt" 15000 'regional-capital)
            (city 'gemeinde "Neusiedl am See" 8000 'city)
            (city 'gemeinde "Oberwart" 7000 'city)
            (city 'gemeinde "Mattersburg" 7000 'city)))
    (cons "AT12"
      (list (city 'gemeinde "St. Pölten" 55000 'regional-capital)
            (city 'gemeinde "Wiener Neustadt" 45000 'city)
            (city 'gemeinde "Baden" 26000 'city)
            (city 'gemeinde "Krems an der Donau" 25000 'city)))
    (cons "AT13"
      (list (city 'gemeinde "Wien" 1930000 'national-capital)
            (city 'gemeinde "Favoriten" 210000 'city)
            (city 'gemeinde "Donaustadt" 195000 'city)
            (city 'gemeinde "Floridsdorf" 175000 'city)))
    (cons "AT21"
      (list (city 'gemeinde "Klagenfurt" 100000 'regional-capital)
            (city 'gemeinde "Villach" 60000 'city)
            (city 'gemeinde "Wolfsberg" 25000 'city)
            (city 'gemeinde "Spittal an der Drau" 16000 'city)))
    (cons "AT22"
      (list (city 'gemeinde "Graz" 290000 'regional-capital)
            (city 'gemeinde "Leoben" 25000 'city)
            (city 'gemeinde "Kapfenberg" 22000 'city)
            (city 'gemeinde "Judenburg" 9000 'city)))
    (cons "AT31"
      (list (city 'gemeinde "Linz" 206000 'regional-capital)
            (city 'gemeinde "Wels" 62000 'city)
            (city 'gemeinde "Steyr" 38000 'city)
            (city 'gemeinde "Leonding" 28000 'city)))
    (cons "AT32"
      (list (city 'gemeinde "Salzburg" 155000 'regional-capital)
            (city 'gemeinde "Hallein" 21000 'city)
            (city 'gemeinde "Saalfelden" 16000 'city)
            (city 'gemeinde "Bischofshofen" 10000 'city)))
    (cons "AT33"
      (list (city 'gemeinde "Innsbruck" 132000 'regional-capital)
            (city 'gemeinde "Kufstein" 19000 'city)
            (city 'gemeinde "Telfs" 16000 'city)
            (city 'gemeinde "Reutte" 7000 'city)))
    (cons "AT34"
      (list (city 'gemeinde "Bregenz" 29000 'regional-capital)
            (city 'gemeinde "Dornbirn" 50000 'city)
            (city 'gemeinde "Feldkirch" 34000 'city)
            (city 'gemeinde "Bludenz" 15000 'city)))))

(define at-antiquity
  (list (cons "AT11" (list 'quadi 'germanic 'germanic-pagan 'tribe 'stamm "Quadi"))
        (cons "AT12" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Carnuntensis"))
        (cons "AT13" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Vindobonensis"))
        (cons "AT21" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Virunensis"))
        (cons "AT22" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Flaviae Solae"))
        (cons "AT31" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Ovilavensis"))
        (cons "AT32" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Iuvavensis"))
        (cons "AT33" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Veldidensis"))
        (cons "AT34" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Brigantina"))))

(define at-medieval
  (list (cons "AT11" (list 'kingdom_of_hungary 'hungarian 'catholic 'kingdom 'kiralysag "Kingdom of Hungary"))
        (cons "AT21" (list 'duchy_of_carinthia 'german 'catholic 'duchy 'herzogtum "Duchy of Carinthia"))
        (cons "AT22" (list 'duchy_of_styria 'german 'catholic 'duchy 'herzogtum "Duchy of Styria"))
        (cons "AT33" (list 'county_of_tyrol 'german 'catholic 'county 'grafschaft "County of Tyrol"))
        (cons "AT34" (list 'county_of_tyrol 'german 'catholic 'county 'grafschaft "County of Tyrol"))))

(define at-early
  (list (cons "AT11" (list 'habsburg_monarchy 'hungarian 'catholic 'kingdom 'kiralysag "Kingdom of Hungary"))
        (cons "AT21" (list 'habsburg_monarchy 'german 'catholic 'duchy 'herzogtum "Duchy of Carinthia"))
        (cons "AT22" (list 'habsburg_monarchy 'german 'catholic 'duchy 'herzogtum "Duchy of Styria"))
        (cons "AT33" (list 'habsburg_monarchy 'german 'catholic 'county 'grafschaft "County of Tyrol"))
        (cons "AT34" (list 'habsburg_monarchy 'german 'catholic 'county 'grafschaft "County of Tyrol"))))

(define (austrian-history nuts-id pop)
  (build-history pop
                 (table-ref-or at-antiquity nuts-id
                               (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Romanorum"))
                 (table-ref-or at-medieval nuts-id
                               (list 'duchy_of_austria 'german 'catholic 'duchy 'herzogtum "Duchy of Austria"))
                 (table-ref-or at-early nuts-id
                               (list 'habsburg_monarchy 'german 'catholic 'archduchy 'erzherzogtum "Archduchy of Austria"))))

;; --- Czechia ---

(define cz-provinces
  (list
    (list "CZ01" 'praha "Prague" 1300000 '(cs) "Praha"
          '((de . "Prag") (fr . "Prague") (nl . "Praag")))
    (list "CZ02" 'stredni_cechy "Central Bohemian Region" 1400000 '(cs) "Střední Čechy"
          '((de . "Mittelböhmen") (fr . "Bohême-Centrale")))
    (list "CZ03" 'jihozapad "Southwest" 1220000 '(cs) "Jihozápad"
          '((de . "Südwesten") (fr . "Sud-Ouest")))
    (list "CZ04" 'severozapad "Northwest" 1120000 '(cs) "Severozápad"
          '((de . "Nordwesten") (fr . "Nord-Ouest")))
    (list "CZ05" 'severovychod "Northeast" 1500000 '(cs) "Severovýchod"
          '((de . "Nordosten") (fr . "Nord-Est")))
    (list "CZ06" 'jihovychod "Southeast" 1700000 '(cs) "Jihovýchod"
          '((de . "Südosten") (fr . "Sud-Est")))
    (list "CZ07" 'stredni_morava "Central Moravia" 1200000 '(cs) "Střední Morava"
          '((de . "Mittelmähren") (fr . "Moravie centrale")))
    (list "CZ08" 'moravskoslezsko "Moravian-Silesian Region" 1200000 '(cs)
          "Moravskoslezsko" '((de . "Mährisch-Schlesien") (fr . "Moravie-Silésie")))))

(define cz-cities
  (list
    (cons "CZ01"
      (list (city 'mesto "Praha" 1300000 'national-capital)
            (city 'mesto "Smíchov" 60000 'city)
            (city 'mesto "Žižkov" 58000 'city)
            (city 'mesto "Dejvice" 22000 'city)))
    (cons "CZ02"
      (list (city 'mesto "Kladno" 68000 'regional-capital)
            (city 'mesto "Mladá Boleslav" 44000 'city)
            (city 'mesto "Příbram" 32000 'city)
            (city 'mesto "Kolín" 31000 'city)))
    (cons "CZ03"
      (list (city 'mesto "Plzeň" 175000 'regional-capital)
            (city 'mesto "České Budějovice" 94000 'city)
            (city 'mesto "Tábor" 34000 'city)
            (city 'mesto "Písek" 30000 'city)))
    (cons "CZ04"
      (list (city 'mesto "Ústí nad Labem" 92000 'regional-capital)
            (city 'mesto "Most" 66000 'city)
            (city 'mesto "Teplice" 50000 'city)
            (city 'mesto "Karlovy Vary" 48000 'city)))
    (cons "CZ05"
      (list (city 'mesto "Liberec" 104000 'regional-capital)
            (city 'mesto "Hradec Králové" 92000 'city)
            (city 'mesto "Pardubice" 91000 'city)
            (city 'mesto "Trutnov" 30000 'city)))
    (cons "CZ06"
      (list (city 'mesto "Brno" 380000 'regional-capital)
            (city 'mesto "Jihlava" 51000 'city)
            (city 'mesto "Třebíč" 35000 'city)
            (city 'mesto "Znojmo" 34000 'city)))
    (cons "CZ07"
      (list (city 'mesto "Olomouc" 100000 'regional-capital)
            (city 'mesto "Zlín" 75000 'city)
            (city 'mesto "Přerov" 44000 'city)
            (city 'mesto "Prostějov" 44000 'city)))
    (cons "CZ08"
      (list (city 'mesto "Ostrava" 290000 'regional-capital)
            (city 'mesto "Opava" 56000 'city)
            (city 'mesto "Frýdek-Místek" 56000 'city)
            (city 'mesto "Karviná" 52000 'city)))))

(define cz-antiquity
  (list (cons "CZ01" (list 'marcomanni 'germanic 'germanic-pagan 'tribe 'stamm "Marcomanni"))
        (cons "CZ02" (list 'boii 'celtic 'celtic-pagan 'tribe 'tribe "Boii"))
        (cons "CZ03" (list 'boii 'celtic 'celtic-pagan 'tribe 'tribe "Boii"))
        (cons "CZ04" (list 'marcomanni 'germanic 'germanic-pagan 'tribe 'stamm "Marcomanni"))
        (cons "CZ05" (list 'marcomanni 'germanic 'germanic-pagan 'tribe 'stamm "Marcomanni"))
        (cons "CZ06" (list 'quadi 'germanic 'germanic-pagan 'tribe 'stamm "Quadi"))
        (cons "CZ07" (list 'quadi 'germanic 'germanic-pagan 'tribe 'stamm "Quadi"))
        (cons "CZ08" (list 'quadi 'germanic 'germanic-pagan 'tribe 'stamm "Quadi"))))

(define cz-medieval
  (list (cons "CZ01" (list 'kingdom_of_bohemia 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ02" (list 'kingdom_of_bohemia 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ03" (list 'kingdom_of_bohemia 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ04" (list 'kingdom_of_bohemia 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ05" (list 'kingdom_of_bohemia 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ06" (list 'margraviate_of_moravia 'czech 'catholic 'margraviate 'markrabstvi "Margraviate of Moravia"))
        (cons "CZ07" (list 'margraviate_of_moravia 'czech 'catholic 'margraviate 'markrabstvi "Margraviate of Moravia"))
        (cons "CZ08" (list 'margraviate_of_moravia 'czech 'catholic 'margraviate 'markrabstvi "Margraviate of Moravia"))))

(define cz-early
  (list (cons "CZ01" (list 'habsburg_monarchy 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ02" (list 'habsburg_monarchy 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ03" (list 'habsburg_monarchy 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ04" (list 'habsburg_monarchy 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ05" (list 'habsburg_monarchy 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
        (cons "CZ06" (list 'habsburg_monarchy 'czech 'catholic 'margraviate 'markrabstvi "Margraviate of Moravia"))
        (cons "CZ07" (list 'habsburg_monarchy 'czech 'catholic 'margraviate 'markrabstvi "Margraviate of Moravia"))
        (cons "CZ08" (list 'habsburg_monarchy 'czech 'catholic 'margraviate 'markrabstvi "Margraviate of Moravia"))))

(define (czech-history nuts-id pop)
  (build-history pop
                 (table-ref-or cz-antiquity nuts-id
                               (list 'marcomanni 'germanic 'germanic-pagan 'tribe 'stamm "Marcomanni"))
                 (table-ref-or cz-medieval nuts-id
                               (list 'kingdom_of_bohemia 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))
                 (table-ref-or cz-early nuts-id
                               (list 'habsburg_monarchy 'czech 'catholic 'kingdom 'kralovstvi "Kingdom of Bohemia"))))

;; --- Slovakia ---

(define sk-provinces
  (list
    (list "SK01" 'bratislava_region "Bratislava Region" 720000 '(sk)
          "Bratislavský kraj" '((de . "Region Pressburg") (fr . "Région de Bratislava")))
    (list "SK02" 'zapadne_slovensko "Western Slovakia" 1850000 '(sk)
          "Západné Slovensko" '((de . "Westslowakei") (fr . "Slovaquie occidentale")))
    (list "SK03" 'stredne_slovensko "Central Slovakia" 1350000 '(sk)
          "Stredné Slovensko" '((de . "Mittelslowakei") (fr . "Slovaquie centrale")))
    (list "SK04" 'vychodne_slovensko "Eastern Slovakia" 1600000 '(sk)
          "Východné Slovensko" '((de . "Ostslowakei") (fr . "Slovaquie orientale")))))

(define sk-cities
  (list
    (cons "SK01"
      (list (city 'mesto "Bratislava" 475000 'national-capital)
            (city 'mesto "Pezinok" 24000 'city)
            (city 'mesto "Senec" 20000 'city)
            (city 'mesto "Malacky" 18000 'city)))
    (cons "SK02"
      (list (city 'mesto "Trnava" 65000 'regional-capital)
            (city 'mesto "Nitra" 80000 'city)
            (city 'mesto "Trenčín" 55000 'city)
            (city 'mesto "Piešťany" 27000 'city)))
    (cons "SK03"
      (list (city 'mesto "Banská Bystrica" 78000 'regional-capital)
            (city 'mesto "Žilina" 82000 'city)
            (city 'mesto "Martin" 55000 'city)
            (city 'mesto "Zvolen" 42000 'city)))
    (cons "SK04"
      (list (city 'mesto "Košice" 238000 'regional-capital)
            (city 'mesto "Prešov" 84000 'city)
            (city 'mesto "Poprad" 50000 'city)
            (city 'mesto "Michalovce" 36000 'city)))))

(define sk-antiquity
  (list (cons "SK01" (list 'boii 'celtic 'celtic-pagan 'tribe 'tribe "Boii"))))

(define sk-medieval
  (list (cons "SK01" (list 'county_of_pressburg 'hungarian 'catholic 'county 'varmegye "County of Pressburg"))))

(define sk-early
  (list (cons "SK01" (list 'habsburg_monarchy 'hungarian 'catholic 'county 'varmegye "County of Pressburg"))))

(define (slovak-history nuts-id pop)
  (build-history pop
                 (table-ref-or sk-antiquity nuts-id
                               (list 'quadi 'germanic 'germanic-pagan 'tribe 'stamm "Quadi"))
                 (table-ref-or sk-medieval nuts-id
                               (list 'kingdom_of_hungary 'hungarian 'catholic 'kingdom 'kiralysag "Kingdom of Hungary"))
                 (table-ref-or sk-early nuts-id
                               (list 'habsburg_monarchy 'hungarian 'catholic 'kingdom 'kiralysag "Kingdom of Hungary"))))

;; --- Hungary ---

(define hu-provinces
  (list
    (list "HU11" 'budapest "Budapest" 1750000 '(hu) "Budapest" '())
    (list "HU12" 'pest "Pest County" 1250000 '(hu) "Pest"
          '((de . "Pest") (fr . "Pest")))
    (list "HU21" 'kozep_dunantul "Central Transdanubia" 1060000 '(hu)
          "Közép-Dunántúl" '((de . "Mitteltransdanubien") (fr . "Transdanubie centrale")))
    (list "HU22" 'nyugat_dunantul "Western Transdanubia" 990000 '(hu)
          "Nyugat-Dunántúl" '((de . "Westtransdanubien") (fr . "Transdanubie occidentale")))
    (list "HU23" 'del_dunantul "Southern Transdanubia" 940000 '(hu)
          "Dél-Dunántúl" '((de . "Südtransdanubien") (fr . "Transdanubie méridionale")))
    (list "HU31" 'eszak_magyarorszag "Northern Hungary" 1130000 '(hu)
          "Észak-Magyarország" '((de . "Nordungarn") (fr . "Hongrie du Nord")))
    (list "HU32" 'eszak_alfold "Northern Great Plain" 1490000 '(hu) "Észak-Alföld"
          '((de . "Nördliche Große Tiefebene") (fr . "Grande Plaine septentrionale")))
    (list "HU33" 'del_alfold "Southern Great Plain" 1270000 '(hu) "Dél-Alföld"
          '((de . "Südliche Große Tiefebene") (fr . "Grande Plaine méridionale")))))

(define hu-cities
  (list
    (cons "HU11"
      (list (city 'varos "Budapest" 1750000 'national-capital)
            (city 'varos "Újpest" 95000 'city)
            (city 'varos "Kispest" 58000 'city)
            (city 'varos "Budafok" 27000 'city)))
    (cons "HU12"
      (list (city 'varos "Érd" 68000 'regional-capital)
            (city 'varos "Cegléd" 36000 'city)
            (city 'varos "Vác" 33000 'city)
            (city 'varos "Gödöllő" 32000 'city)))
    (cons "HU21"
      (list (city 'varos "Székesfehérvár" 96000 'regional-capital)
            (city 'varos "Tatabánya" 65000 'city)
            (city 'varos "Veszprém" 59000 'city)
            (city 'varos "Dunaújváros" 43000 'city)))
    (cons "HU22"
      (list (city 'varos "Győr" 130000 'regional-capital)
            (city 'varos "Szombathely" 78000 'city)
            (city 'varos "Sopron" 62000 'city)
            (city 'varos "Zalaegerszeg" 58000 'city)))
    (cons "HU23"
      (list (city 'varos "Pécs" 145000 'regional-capital)
            (city 'varos "Kaposvár" 60000 'city)
            (city 'varos "Nagykanizsa" 46000 'city)
            (city 'varos "Szekszárd" 32000 'city)))
    (cons "HU31"
      (list (city 'varos "Miskolc" 155000 'regional-capital)
            (city 'varos "Eger" 52000 'city)
            (city 'varos "Salgótarján" 34000 'city)
            (city 'varos "Ózd" 33000 'city)))
    (cons "HU32"
      (list (city 'varos "Debrecen" 200000 'regional-capital)
            (city 'varos "Nyíregyháza" 117000 'city)
            (city 'varos "Szolnok" 71000 'city)
            (city 'varos "Hajdúböszörmény" 30000 'city)))
    (cons "HU33"
      (list (city 'varos "Szeged" 160000 'regional-capital)
            (city 'varos "Kecskemét" 110000 'city)
            (city 'varos "Békéscsaba" 60000 'city)
            (city 'varos "Hódmezővásárhely" 44000 'city)))))

(define hu-antiquity
  (list (cons "HU11" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Aquincensis"))
        (cons "HU12" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Aquincensis"))
        (cons "HU21" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Gorsium"))
        (cons "HU22" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Savariensis"))
        (cons "HU23" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Sopianensis"))
        (cons "HU31" (list 'iaziges 'sarmatian 'pagan 'tribe 'tribe "Iazyges"))
        (cons "HU32" (list 'iaziges 'sarmatian 'pagan 'tribe 'tribe "Iazyges"))
        (cons "HU33" (list 'dacians 'dacian 'pagan 'tribe 'tribe "Dacians"))))

(define hu-medieval
  (list (cons "HU11" (list 'kingdom_of_hungary 'hungarian 'catholic 'kingdom 'kiralysag "Kingdom of Hungary"))
        (cons "HU22" (list 'kingdom_of_hungary 'hungarian 'catholic 'county 'varmegye "County of Sopron"))
        (cons "HU33" (list 'kingdom_of_hungary 'hungarian 'catholic 'county 'varmegye "County of Csongrád"))))

(define hu-early
  (list (cons "HU11" (list 'ottoman_empire 'hungarian 'muslim 'eyalet 'eyalet "Budin Eyalet"))
        (cons "HU12" (list 'ottoman_empire 'hungarian 'muslim 'eyalet 'eyalet "Budin Eyalet"))
        (cons "HU21" (list 'ottoman_empire 'hungarian 'muslim 'eyalet 'eyalet "Budin Eyalet"))
        (cons "HU22" (list 'habsburg_monarchy 'hungarian 'catholic 'kingdom 'kiralysag "Royal Hungary"))
        (cons "HU23" (list 'ottoman_empire 'hungarian 'muslim 'eyalet 'eyalet "Kanije Eyalet"))
        (cons "HU31" (list 'habsburg_monarchy 'hungarian 'catholic 'kingdom 'kiralysag "Royal Hungary"))
        (cons "HU32" (list 'principality_of_transylvania 'hungarian 'reformed 'principality 'fejedelmseg "Principality of Transylvania"))
        (cons "HU33" (list 'ottoman_empire 'hungarian 'muslim 'eyalet 'eyalet "Temesvar Eyalet"))))

(define (hungarian-history nuts-id pop)
  (build-history pop
                 (table-ref-or hu-antiquity nuts-id
                               (list 'iaziges 'sarmatian 'pagan 'tribe 'tribe "Iazyges"))
                 (table-ref-or hu-medieval nuts-id
                               (list 'kingdom_of_hungary 'hungarian 'catholic 'kingdom 'kiralysag "Kingdom of Hungary"))
                 (table-ref-or hu-early nuts-id
                               (list 'habsburg_monarchy 'hungarian 'catholic 'kingdom 'kiralysag "Royal Hungary"))))

;; --- Slovenia ---

(define si-provinces
  (list
    (list "SI03" 'vzhodna_slovenija "Eastern Slovenia" 1090000 '(sl)
          "Vzhodna Slovenija" '((de . "Ostslowenien") (fr . "Slovénie orientale")))
    (list "SI04" 'zahodna_slovenija "Western Slovenia" 930000 '(sl)
          "Zahodna Slovenija" '((de . "Westslowenien") (fr . "Slovénie occidentale")))))

(define si-cities
  (list
    (cons "SI03"
      (list (city 'mesto "Maribor" 96000 'regional-capital)
            (city 'mesto "Celje" 38000 'city)
            (city 'mesto "Novo Mesto" 24000 'city)
            (city 'mesto "Ptuj" 18000 'city)))
    (cons "SI04"
      (list (city 'mesto "Ljubljana" 295000 'national-capital)
            (city 'mesto "Kranj" 38000 'city)
            (city 'mesto "Koper" 26000 'city)
            (city 'mesto "Nova Gorica" 13000 'city)))))

(define si-antiquity
  (list (cons "SI03" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Celeiensium"))
        (cons "SI04" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Emonensis"))))

(define si-medieval
  (list (cons "SI03" (list 'county_of_celje 'german 'catholic 'county 'grafschaft "County of Celje"))))

(define si-early
  (list (cons "SI03" (list 'habsburg_monarchy 'german 'catholic 'duchy 'herzogtum "Duchy of Styria"))))

(define (slovenian-history nuts-id pop)
  (build-history pop
                 (table-ref-or si-antiquity nuts-id
                               (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Carnuntensis"))
                 (table-ref-or si-medieval nuts-id
                               (list 'duchy_of_carniola 'german 'catholic 'duchy 'herzogtum "Duchy of Carniola"))
                 (table-ref-or si-early nuts-id
                               (list 'habsburg_monarchy 'german 'catholic 'duchy 'herzogtum "Duchy of Carniola"))))

;; --- Croatia ---

(define hr-provinces
  (list
    (list "HR05" 'grad_zagreb "City of Zagreb" 770000 '(hr) "Grad Zagreb"
          '((de . "Zagreb") (fr . "Zagreb")))
    (list "HR06" 'sjeverna_hrvatska "Northern Croatia" 1100000 '(hr)
          "Sjeverna Hrvatska" '((de . "Nordkroatien") (fr . "Croatie du Nord")))
    (list "HR02" 'panonska_hrvatska "Pannonian Croatia" 1400000 '(hr)
          "Panonska Hrvatska" '((de . "Pannonisch-Kroatien") (fr . "Croatie pannonienne")))
    (list "HR03" 'jadranska_hrvatska "Adriatic Croatia" 1500000 '(hr)
          "Jadranska Hrvatska" '((de . "Adriakroatien") (fr . "Croatie adriatique")))))

(define hr-cities
  (list
    (cons "HR05"
      (list (city 'grad "Zagreb" 770000 'national-capital)
            (city 'grad "Sesvete" 70000 'city)
            (city 'grad "Stenjevec" 55000 'city)
            (city 'grad "Črnomerec" 38000 'city)))
    (cons "HR06"
      (list (city 'grad "Varaždin" 38000 'regional-capital)
            (city 'grad "Koprivnica" 23000 'city)
            (city 'grad "Čakovec" 15000 'city)
            (city 'grad "Virovitica" 14000 'city)))
    (cons "HR02"
      (list (city 'grad "Osijek" 96000 'regional-capital)
            (city 'grad "Slavonski Brod" 45000 'city)
            (city 'grad "Vinkovci" 32000 'city)
            (city 'grad "Požega" 19000 'city)))
    (cons "HR03"
      (list (city 'grad "Rijeka" 108000 'regional-capital)
            (city 'grad "Split" 160000 'city)
            (city 'grad "Zadar" 67000 'city)
            (city 'grad "Pula" 52000 'city)))))

(define hr-antiquity
  (list (cons "HR05" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Andautoniensis"))
        (cons "HR06" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Pannoniae"))
        (cons "HR02" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Mursensis"))
        (cons "HR03" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Salonitana"))))

(define hr-medieval
  (list (cons "HR02" (list 'kingdom_of_hungary 'croatian 'catholic 'kingdom 'kraljevstvo "Kingdom of Slavonia"))))

(define hr-early
  (list (cons "HR02" (list 'habsburg_monarchy 'croatian 'catholic 'kingdom 'kraljevstvo "Kingdom of Slavonia"))
        (cons "HR03" (list 'republic_of_venice 'croatian 'catholic 'province 'province "Venetian Dalmatia"))))

(define (croatian-history nuts-id pop)
  (build-history pop
                 (table-ref-or hr-antiquity nuts-id
                               (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Pannoniae"))
                 (table-ref-or hr-medieval nuts-id
                               (list 'kingdom_of_croatia 'croatian 'catholic 'kingdom 'kraljevstvo "Kingdom of Croatia"))
                 (table-ref-or hr-early nuts-id
                               (list 'habsburg_monarchy 'croatian 'catholic 'kingdom 'kraljevstvo "Kingdom of Croatia"))))

;; --- Italy ---

(define it-provinces
  (list
    (list "ITC1" 'piemonte "Piedmont" 4340000 '(it) "Piemonte"
          '((de . "Piemont") (fr . "Piémont")))
    (list "ITC2" 'valle_d_aosta "Aosta Valley" 126000 '(it fr) "Valle d'Aosta"
          '((fr . "Vallée d'Aoste") (de . "Aostatal")))
    (list "ITC3" 'liguria "Liguria" 1550000 '(it) "Liguria"
          '((de . "Ligurien") (fr . "Ligurie")))
    (list "ITC4" 'lombardia "Lombardy" 10000000 '(it) "Lombardia"
          '((de . "Lombardei") (fr . "Lombardie")))
    (list "ITH1" 'bolzano "South Tyrol" 530000 '(it de) "Bolzano"
          '((de . "Bozen") (fr . "Tyrol du Sud")))
    (list "ITH2" 'trento "Trentino" 540000 '(it) "Trento"
          '((de . "Trient") (fr . "Trentin")))
    (list "ITH3" 'veneto "Veneto" 4900000 '(it) "Veneto"
          '((de . "Venetien") (fr . "Vénétie")))
    (list "ITH4" 'friuli_venezia_giulia "Friuli-Venezia Giulia" 1210000 '(it)
          "Friuli-Venezia Giulia" '((de . "Friaul-Julisch Venetien") (fr . "Frioul-Vénétie Julienne")))
    (list "ITH5" 'emilia_romagna "Emilia-Romagna" 4460000 '(it) "Emilia-Romagna"
          '((de . "Emilia-Romagna") (fr . "Émilie-Romagne")))
    (list "ITI1" 'toscana "Tuscany" 3700000 '(it) "Toscana"
          '((de . "Toskana") (fr . "Toscane")))
    (list "ITI2" 'umbria "Umbria" 860000 '(it) "Umbria"
          '((de . "Umbrien") (fr . "Ombrie")))
    (list "ITI3" 'marche "Marche" 1500000 '(it) "Marche"
          '((de . "Marken") (fr . "Marches")))
    (list "ITI4" 'lazio "Lazio" 5700000 '(it) "Lazio"
          '((de . "Latium") (fr . "Latium")))
    (list "ITF1" 'abruzzo "Abruzzo" 1270000 '(it) "Abruzzo"
          '((de . "Abruzzen") (fr . "Abruzzes")))
    (list "ITF2" 'molise "Molise" 290000 '(it) "Molise"
          '((de . "Molise") (fr . "Molise")))
    (list "ITF3" 'campania "Campania" 5600000 '(it) "Campania"
          '((de . "Kampanien") (fr . "Campanie")))
    (list "ITF4" 'puglia "Apulia" 3900000 '(it) "Puglia"
          '((de . "Apulien") (fr . "Pouilles")))
    (list "ITF5" 'basilicata "Basilicata" 540000 '(it) "Basilicata"
          '((de . "Basilikata") (fr . "Basilicate")))
    (list "ITF6" 'calabria "Calabria" 1850000 '(it) "Calabria"
          '((de . "Kalabrien") (fr . "Calabre")))
    (list "ITG1" 'sicilia "Sicily" 4800000 '(it) "Sicilia"
          '((de . "Sizilien") (fr . "Sicile")))
    (list "ITG2" 'sardegna "Sardinia" 1600000 '(it) "Sardegna"
          '((de . "Sardinien") (fr . "Sardaigne")))))

(define it-cities
  (list
    (cons "ITC1"
      (list (city 'comune "Torino" 850000 'regional-capital)
            (city 'comune "Novara" 104000 'city)
            (city 'comune "Alessandria" 94000 'city)
            (city 'comune "Asti" 76000 'city)))
    (cons "ITC2"
      (list (city 'comune "Aosta" 34000 'regional-capital)
            (city 'comune "Châtillon" 5000 'city)
            (city 'comune "Saint-Vincent" 5000 'city)
            (city 'comune "Courmayeur" 3000 'city)))
    (cons "ITC3"
      (list (city 'comune "Genova" 560000 'regional-capital)
            (city 'comune "La Spezia" 94000 'city)
            (city 'comune "Savona" 60000 'city)
            (city 'comune "Sanremo" 54000 'city)))
    (cons "ITC4"
      (list (city 'comune "Milano" 1370000 'regional-capital)
            (city 'comune "Brescia" 197000 'city)
            (city 'comune "Monza" 122000 'city)
            (city 'comune "Bergamo" 120000 'city)))
    (cons "ITH1"
      (list (city 'comune "Bolzano" 106000 'regional-capital)
            (city 'comune "Merano" 41000 'city)
            (city 'comune "Bressanone" 22000 'city)
            (city 'comune "Brunico" 16000 'city)))
    (cons "ITH2"
      (list (city 'comune "Trento" 118000 'regional-capital)
            (city 'comune "Rovereto" 40000 'city)
            (city 'comune "Pergine Valsugana" 21000 'city)
            (city 'comune "Arco" 17000 'city)))
    (cons "ITH3"
      (list (city 'comune "Venezia" 260000 'regional-capital)
            (city 'comune "Verona" 257000 'city)
            (city 'comune "Padova" 210000 'city)
            (city 'comune "Vicenza" 111000 'city)))
    (cons "ITH4"
      (list (city 'comune "Trieste" 200000 'regional-capital)
            (city 'comune "Udine" 100000 'city)
            (city 'comune "Pordenone" 51000 'city)
            (city 'comune "Gorizia" 34000 'city)))
    (cons "ITH5"
      (list (city 'comune "Bologna" 400000 'regional-capital)
            (city 'comune "Parma" 197000 'city)
            (city 'comune "Modena" 186000 'city)
            (city 'comune "Reggio Emilia" 172000 'city)))
    (cons "ITI1"
      (list (city 'comune "Firenze" 380000 'regional-capital)
            (city 'comune "Livorno" 158000 'city)
            (city 'comune "Pisa" 90000 'city)
            (city 'comune "Siena" 54000 'city)))
    (cons "ITI2"
      (list (city 'comune "Perugia" 165000 'regional-capital)
            (city 'comune "Terni" 110000 'city)
            (city 'comune "Foligno" 57000 'city)
            (city 'comune "Spoleto" 38000 'city)))
    (cons "ITI3"
      (list (city 'comune "Ancona" 100000 'regional-capital)
            (city 'comune "Pesaro" 94000 'city)
            (city 'comune "Fano" 61000 'city)
            (city 'comune "Ascoli Piceno" 48000 'city)))
    (cons "ITI4"
      (list (city 'comune "Roma" 2800000 'national-capital)
            (city 'comune "Latina" 126000 'city)
            (city 'comune "Rieti" 47000 'city)
            (city 'comune "Frosinone" 46000 'city)))
    (cons "ITF1"
      (list (city 'comune "L'Aquila" 70000 'regional-capital)
            (city 'comune "Pescara" 120000 'city)
            (city 'comune "Teramo" 54000 'city)
            (city 'comune "Chieti" 50000 'city)))
    (cons "ITF2"
      (list (city 'comune "Campobasso" 49000 'regional-capital)
            (city 'comune "Termoli" 33000 'city)
            (city 'comune "Isernia" 21000 'city)
            (city 'comune "Larino" 7000 'city)))
    (cons "ITF3"
      (list (city 'comune "Napoli" 950000 'regional-capital)
            (city 'comune "Salerno" 133000 'city)
            (city 'comune "Caserta" 76000 'city)
            (city 'comune "Benevento" 60000 'city)))
    (cons "ITF4"
      (list (city 'comune "Bari" 320000 'regional-capital)
            (city 'comune "Taranto" 195000 'city)
            (city 'comune "Foggia" 150000 'city)
            (city 'comune "Lecce" 95000 'city)))
    (cons "ITF5"
      (list (city 'comune "Potenza" 66000 'regional-capital)
            (city 'comune "Matera" 60000 'city)
            (city 'comune "Melfi" 17000 'city)
            (city 'comune "Pisticci" 17000 'city)))
    (cons "ITF6"
      (list (city 'comune "Catanzaro" 86000 'regional-capital)
            (city 'comune "Reggio Calabria" 172000 'city)
            (city 'comune "Cosenza" 66000 'city)
            (city 'comune "Crotone" 62000 'city)))
    (cons "ITG1"
      (list (city 'comune "Palermo" 640000 'regional-capital)
            (city 'comune "Catania" 300000 'city)
            (city 'comune "Messina" 220000 'city)
            (city 'comune "Siracusa" 120000 'city)))
    (cons "ITG2"
      (list (city 'comune "Cagliari" 150000 'regional-capital)
            (city 'comune "Sassari" 127000 'city)
            (city 'comune "Nuoro" 36000 'city)
            (city 'comune "Oristano" 32000 'city)))))

(define it-antiquity
  (list (cons "ITC1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Taurinorum"))
        (cons "ITC2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Augustae Praetoriae"))
        (cons "ITC3" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Genuensium"))
        (cons "ITC4" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Mediolanensis"))
        (cons "ITH1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Bauzanensis"))
        (cons "ITH2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Tridentina"))
        (cons "ITH3" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Veronensis"))
        (cons "ITH4" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Tergestina"))
        (cons "ITH5" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Bononiensis"))
        (cons "ITI1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Florentina"))
        (cons "ITI2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Perusina"))
        (cons "ITI3" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Anconitana"))
        (cons "ITI4" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Romana"))
        (cons "ITF1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Teatina"))
        (cons "ITF2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Saepinensis"))
        (cons "ITF3" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Neapolitana"))
        (cons "ITF4" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Barensis"))
        (cons "ITF5" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Potentina"))
        (cons "ITF6" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Consentina"))
        (cons "ITG1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Panormitana"))
        (cons "ITG2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Calaritana"))))

(define it-medieval
  (list (cons "ITC1" (list 'duchy_of_savoy 'italian 'catholic 'duchy 'ducato "Duchy of Savoy"))
        (cons "ITC2" (list 'duchy_of_savoy 'italian 'catholic 'duchy 'ducato "Duchy of Savoy"))
        (cons "ITC3" (list 'republic_of_genoa 'italian 'catholic 'republic 'repubblica "Republic of Genoa"))
        (cons "ITC4" (list 'duchy_of_milan 'italian 'catholic 'duchy 'ducato "Duchy of Milan"))
        (cons "ITH1" (list 'county_of_tyrol 'german 'catholic 'county 'grafschaft "County of Tyrol"))
        (cons "ITH2" (list 'prince_bishopric_of_trent 'italian 'catholic 'prince-bishopric 'hochstift "Prince-Bishopric of Trent"))
        (cons "ITH3" (list 'republic_of_venice 'italian 'catholic 'republic 'repubblica "Republic of Venice"))
        (cons "ITH4" (list 'patriarchate_of_aquileia 'italian 'catholic 'patriarchate 'patriarcato "Patriarchate of Aquileia"))
        (cons "ITI1" (list 'republic_of_florence 'italian 'catholic 'republic 'repubblica "Republic of Florence"))
        (cons "ITI2" (list 'papal_states 'italian 'catholic 'theocracy 'stato "Papal States"))
        (cons "ITI3" (list 'papal_states 'italian 'catholic 'theocracy 'stato "Papal States"))
        (cons "ITI4" (list 'papal_states 'italian 'catholic 'theocracy 'stato "Papal States"))
        (cons "ITF1" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF2" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF3" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF4" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF5" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF6" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITG1" (list 'kingdom_of_sicily 'italian 'catholic 'kingdom 'regno "Kingdom of Sicily"))
        (cons "ITG2" (list 'crown_of_aragon 'italian 'catholic 'kingdom 'regno "Kingdom of Sardinia"))))

(define it-early
  (list (cons "ITC1" (list 'kingdom_of_sardinia 'italian 'catholic 'kingdom 'regno "Kingdom of Sardinia"))
        (cons "ITC2" (list 'kingdom_of_sardinia 'italian 'catholic 'kingdom 'regno "Kingdom of Sardinia"))
        (cons "ITC3" (list 'republic_of_genoa 'italian 'catholic 'republic 'repubblica "Republic of Genoa"))
        (cons "ITC4" (list 'habsburg_monarchy 'italian 'catholic 'duchy 'ducato "Duchy of Milan"))
        (cons "ITH1" (list 'habsburg_monarchy 'german 'catholic 'county 'grafschaft "County of Tyrol"))
        (cons "ITH2" (list 'prince_bishopric_of_trent 'italian 'catholic 'prince-bishopric 'hochstift "Prince-Bishopric of Trent"))
        (cons "ITH3" (list 'republic_of_venice 'italian 'catholic 'republic 'repubblica "Republic of Venice"))
        (cons "ITH4" (list 'habsburg_monarchy 'italian 'catholic 'province 'province "Trieste"))
        (cons "ITH5" (list 'papal_states 'italian 'catholic 'theocracy 'stato "Papal Legations"))
        (cons "ITI1" (list 'grand_duchy_of_tuscany 'italian 'catholic 'grand_duchy 'granducato "Grand Duchy of Tuscany"))
        (cons "ITI2" (list 'papal_states 'italian 'catholic 'theocracy 'stato "Papal States"))
        (cons "ITI3" (list 'papal_states 'italian 'catholic 'theocracy 'stato "Papal States"))
        (cons "ITI4" (list 'papal_states 'italian 'catholic 'theocracy 'stato "Papal States"))
        (cons "ITF1" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF2" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF3" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF4" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF5" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITF6" (list 'kingdom_of_naples 'italian 'catholic 'kingdom 'regno "Kingdom of Naples"))
        (cons "ITG1" (list 'kingdom_of_sicily 'italian 'catholic 'kingdom 'regno "Kingdom of Sicily"))
        (cons "ITG2" (list 'kingdom_of_sardinia 'italian 'catholic 'kingdom 'regno "Kingdom of Sardinia"))))

(define (italian-history nuts-id pop)
  (build-history pop
                 (table-ref-or it-antiquity nuts-id
                               (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Italiae"))
                 (table-ref-or it-medieval nuts-id
                               (list 'holy_roman_empire 'italian 'catholic 'kingdom 'regno "Kingdom of Italy"))
                 (table-ref-or it-early nuts-id
                               (list 'holy_roman_empire 'italian 'catholic 'state 'stato "Imperial Italy"))))

;; --- Spain ---

(define es-provinces
  (list
    (list "ES11" 'galicia "Galicia" 2700000 '(es gl) "Galicia"
          '((gl . "Galiza") (de . "Galicien") (fr . "Galice")))
    (list "ES12" 'asturias "Asturias" 1010000 '(es ast) "Asturias"
          '((ast . "Asturies") (de . "Asturien") (fr . "Asturies")))
    (list "ES13" 'cantabria "Cantabria" 590000 '(es) "Cantabria"
          '((de . "Kantabrien") (fr . "Cantabrie")))
    (list "ES21" 'pais_vasco "Basque Country" 2200000 '(es eu) "País Vasco"
          '((eu . "Euskadi") (de . "Baskenland") (fr . "Pays basque")))
    (list "ES22" 'navarra "Navarre" 660000 '(es eu) "Comunidad Foral de Navarra"
          '((eu . "Nafarroa") (de . "Navarra") (fr . "Navarre")))
    (list "ES23" 'la_rioja "La Rioja" 320000 '(es) "La Rioja"
          '((de . "La Rioja") (fr . "La Rioja")))
    (list "ES24" 'aragon "Aragon" 1330000 '(es) "Aragón"
          '((de . "Aragonien") (fr . "Aragon")))
    (list "ES30" 'madrid "Community of Madrid" 6700000 '(es)
          "Comunidad de Madrid" '((de . "Autonome Gemeinschaft Madrid") (fr . "Communauté de Madrid")))
    (list "ES41" 'castilla_y_leon "Castile and León" 2400000 '(es) "Castilla y León"
          '((de . "Kastilien und León") (fr . "Castille-et-León")))
    (list "ES42" 'castilla_la_mancha "Castilla–La Mancha" 2050000 '(es)
          "Castilla-La Mancha" '((de . "Kastilien-La Mancha") (fr . "Castille-La Manche")))
    (list "ES43" 'extremadura "Extremadura" 1050000 '(es) "Extremadura"
          '((de . "Extremadura") (fr . "Estrémadure")))
    (list "ES51" 'cataluna "Catalonia" 7680000 '(es ca) "Cataluña"
          '((ca . "Catalunya") (de . "Katalonien") (fr . "Catalogne")))
    (list "ES52" 'comunitat_valenciana "Valencian Community" 5000000 '(ca es)
          "Comunitat Valenciana" '((es . "Comunidad Valenciana") (de . "Valencianische Gemeinschaft") (fr . "Communauté valencienne")))
    (list "ES53" 'illes_balears "Balearic Islands" 1190000 '(ca es) "Illes Balears"
          '((es . "Islas Baleares") (de . "Balearische Inseln") (fr . "Îles Baléares")))
    (list "ES61" 'andalucia "Andalusia" 8500000 '(es) "Andalucía"
          '((de . "Andalusien") (fr . "Andalousie")))
    (list "ES62" 'region_de_murcia "Region of Murcia" 1500000 '(es)
          "Región de Murcia" '((de . "Region Murcia") (fr . "Région de Murcie")))))

(define es-cities
  (list
    (cons "ES11"
      (list (city 'municipio "A Coruña" 245000 'regional-capital)
            (city 'municipio "Vigo" 295000 'city)
            (city 'municipio "Santiago de Compostela" 98000 'city)
            (city 'municipio "Lugo" 98000 'city)))
    (cons "ES12"
      (list (city 'municipio "Oviedo" 220000 'regional-capital)
            (city 'municipio "Gijón" 271000 'city)
            (city 'municipio "Avilés" 78000 'city)
            (city 'municipio "Mieres" 40000 'city)))
    (cons "ES13"
      (list (city 'municipio "Santander" 172000 'regional-capital)
            (city 'municipio "Torrelavega" 52000 'city)
            (city 'municipio "Castro Urdiales" 32000 'city)
            (city 'municipio "Camargo" 30000 'city)))
    (cons "ES21"
      (list (city 'municipio "Bilbao" 345000 'regional-capital)
            (city 'municipio "Vitoria-Gasteiz" 253000 'city)
            (city 'municipio "Donostia" 188000 'city)
            (city 'municipio "Barakaldo" 100000 'city)))
    (cons "ES22"
      (list (city 'municipio "Pamplona" 200000 'regional-capital)
            (city 'municipio "Tudela" 37000 'city)
            (city 'municipio "Barañáin" 20000 'city)
            (city 'municipio "Estella" 14000 'city)))
    (cons "ES23"
      (list (city 'municipio "Logroño" 150000 'regional-capital)
            (city 'municipio "Calahorra" 24000 'city)
            (city 'municipio "Arnedo" 15000 'city)
            (city 'municipio "Haro" 11000 'city)))
    (cons "ES24"
      (list (city 'municipio "Zaragoza" 675000 'regional-capital)
            (city 'municipio "Huesca" 53000 'city)
            (city 'municipio "Teruel" 36000 'city)
            (city 'municipio "Calatayud" 20000 'city)))
    (cons "ES30"
      (list (city 'municipio "Madrid" 3300000 'national-capital)
            (city 'municipio "Móstoles" 210000 'city)
            (city 'municipio "Alcalá de Henares" 195000 'city)
            (city 'municipio "Fuenlabrada" 195000 'city)))
    (cons "ES41"
      (list (city 'municipio "Valladolid" 300000 'regional-capital)
            (city 'municipio "Burgos" 175000 'city)
            (city 'municipio "Salamanca" 145000 'city)
            (city 'municipio "León" 125000 'city)))
    (cons "ES42"
      (list (city 'municipio "Toledo" 85000 'regional-capital)
            (city 'municipio "Albacete" 175000 'city)
            (city 'municipio "Ciudad Real" 75000 'city)
            (city 'municipio "Cuenca" 55000 'city)))
    (cons "ES43"
      (list (city 'municipio "Mérida" 60000 'regional-capital)
            (city 'municipio "Badajoz" 150000 'city)
            (city 'municipio "Cáceres" 95000 'city)
            (city 'municipio "Plasencia" 40000 'city)))
    (cons "ES51"
      (list (city 'municipio "Barcelona" 1660000 'regional-capital)
            (city 'municipio "L'Hospitalet de Llobregat" 265000 'city)
            (city 'municipio "Tarragona" 135000 'city)
            (city 'municipio "Girona" 105000 'city)))
    (cons "ES52"
      (list (city 'municipio "València" 800000 'regional-capital)
            (city 'municipio "Alacant" 340000 'city)
            (city 'municipio "Elx" 235000 'city)
            (city 'municipio "Castelló de la Plana" 175000 'city)))
    (cons "ES53"
      (list (city 'municipio "Palma" 420000 'regional-capital)
            (city 'municipio "Calvià" 52000 'city)
            (city 'municipio "Eivissa" 50000 'city)
            (city 'municipio "Manacor" 43000 'city)))
    (cons "ES61"
      (list (city 'municipio "Sevilla" 690000 'regional-capital)
            (city 'municipio "Málaga" 580000 'city)
            (city 'municipio "Córdoba" 325000 'city)
            (city 'municipio "Granada" 230000 'city)))
    (cons "ES62"
      (list (city 'municipio "Murcia" 460000 'regional-capital)
            (city 'municipio "Cartagena" 215000 'city)
            (city 'municipio "Lorca" 95000 'city)
            (city 'municipio "Molina de Segura" 70000 'city)))))

(define es-antiquity
  (list (cons "ES11" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Lucensis"))
        (cons "ES12" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Asturicensis"))
        (cons "ES13" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Portus Victoriae"))
        (cons "ES21" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Flaviobriga"))
        (cons "ES22" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Pompaelonensis"))
        (cons "ES23" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Calagurris"))
        (cons "ES24" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Caesaraugustana"))
        (cons "ES30" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Complutensis"))
        (cons "ES41" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Numantina"))
        (cons "ES42" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Toletana"))
        (cons "ES43" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Emeritensis"))
        (cons "ES51" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Barcinonensis"))
        (cons "ES52" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Valentina"))
        (cons "ES53" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Palmensis"))
        (cons "ES61" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Hispalensis"))
        (cons "ES62" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Carthaginis Novae"))))

(define es-medieval
  (list (cons "ES11" (list 'kingdom_of_galicia 'galician 'catholic 'kingdom 'reino "Kingdom of Galicia"))
        (cons "ES12" (list 'kingdom_of_asturias 'asturian 'catholic 'kingdom 'reino "Kingdom of Asturias"))
        (cons "ES21" (list 'lordship_of_biscay 'basque 'catholic 'lordship 'senorio "Lordship of Biscay"))
        (cons "ES22" (list 'kingdom_of_navarre 'basque 'catholic 'kingdom 'reino "Kingdom of Navarre"))
        (cons "ES24" (list 'crown_of_aragon 'aragonese 'catholic 'kingdom 'corona "Crown of Aragon"))
        (cons "ES51" (list 'crown_of_aragon 'catalan 'catholic 'kingdom 'corona "Crown of Aragon"))
        (cons "ES52" (list 'crown_of_aragon 'catalan 'catholic 'kingdom 'corona "Crown of Aragon"))
        (cons "ES53" (list 'crown_of_aragon 'catalan 'catholic 'kingdom 'corona "Crown of Aragon"))))

(define es-early
  (list (cons "ES11" (list 'crown_of_spain 'galician 'catholic 'kingdom 'corona "Crown of Spain"))
        (cons "ES21" (list 'crown_of_spain 'basque 'catholic 'kingdom 'corona "Crown of Spain"))
        (cons "ES22" (list 'crown_of_spain 'basque 'catholic 'kingdom 'corona "Crown of Spain"))
        (cons "ES51" (list 'crown_of_spain 'catalan 'catholic 'kingdom 'corona "Crown of Spain"))
        (cons "ES52" (list 'crown_of_spain 'catalan 'catholic 'kingdom 'corona "Crown of Spain"))
        (cons "ES53" (list 'crown_of_spain 'catalan 'catholic 'kingdom 'corona "Crown of Spain"))))

(define (spanish-history nuts-id pop)
  (build-history pop
                 (table-ref-or es-antiquity nuts-id
                               (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Hispaniae"))
                 (table-ref-or es-medieval nuts-id
                               (list 'crown_of_castile 'spanish 'catholic 'kingdom 'corona "Crown of Castile"))
                 (table-ref-or es-early nuts-id
                               (list 'crown_of_spain 'spanish 'catholic 'kingdom 'corona "Crown of Spain"))))

;; --- Portugal ---

(define pt-provinces
  (list
    (list "PT11" 'norte "North" 3600000 '(pt) "Norte"
          '((de . "Nordportugal") (fr . "Nord")))
    (list "PT16" 'centro "Centre" 2200000 '(pt) "Centro"
          '((de . "Mittelportugal") (fr . "Centre")))
    (list "PT17" 'lisboa "Lisbon Metropolitan Area" 2900000 '(pt)
          "Área Metropolitana de Lisboa" '((de . "Großraum Lissabon") (fr . "Aire métropolitaine de Lisbonne")))
    (list "PT18" 'alentejo "Alentejo" 700000 '(pt) "Alentejo"
          '((de . "Alentejo") (fr . "Alentejo")))
    (list "PT15" 'algarve "Algarve" 470000 '(pt) "Algarve"
          '((de . "Algarve") (fr . "Algarve")))))

(define pt-cities
  (list
    (cons "PT11"
      (list (city 'concelho "Porto" 230000 'regional-capital)
            (city 'concelho "Vila Nova de Gaia" 300000 'city)
            (city 'concelho "Braga" 195000 'city)
            (city 'concelho "Guimarães" 155000 'city)))
    (cons "PT16"
      (list (city 'concelho "Coimbra" 105000 'regional-capital)
            (city 'concelho "Leiria" 130000 'city)
            (city 'concelho "Viseu" 100000 'city)
            (city 'concelho "Aveiro" 80000 'city)))
    (cons "PT17"
      (list (city 'concelho "Lisboa" 550000 'national-capital)
            (city 'concelho "Sintra" 380000 'city)
            (city 'concelho "Cascais" 210000 'city)
            (city 'concelho "Almada" 175000 'city)))
    (cons "PT18"
      (list (city 'concelho "Évora" 55000 'regional-capital)
            (city 'concelho "Beja" 35000 'city)
            (city 'concelho "Elvas" 23000 'city)
            (city 'concelho "Sines" 14000 'city)))
    (cons "PT15"
      (list (city 'concelho "Faro" 65000 'regional-capital)
            (city 'concelho "Portimão" 55000 'city)
            (city 'concelho "Olhão" 45000 'city)
            (city 'concelho "Lagos" 31000 'city)))))

(define pt-antiquity
  (list (cons "PT11" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Bracarensis"))
        (cons "PT16" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Conimbrigensis"))
        (cons "PT17" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Olisiponensis"))
        (cons "PT18" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Eborensis"))
        (cons "PT15" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Ossonobensis"))))

(define pt-medieval
  (list (cons "PT11" (list 'county_of_portugal 'portuguese 'catholic 'county 'condado "County of Portugal"))))

(define (portuguese-history nuts-id pop)
  (build-history pop
                 (table-ref-or pt-antiquity nuts-id
                               (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Lusitaniae"))
                 (table-ref-or pt-medieval nuts-id
                               (list 'kingdom_of_portugal 'portuguese 'catholic 'kingdom 'reino "Kingdom of Portugal"))
                 (list 'kingdom_of_portugal 'portuguese 'catholic 'kingdom 'reino "Kingdom of Portugal")))

;; --- Sweden ---

(define se-provinces
  (list
    (list "SE11" 'stockholm "Stockholm" 2400000 '(sv) "Stockholm"
          '((de . "Stockholm") (fr . "Stockholm")))
    (list "SE12" 'ostra_mellansverige "East Middle Sweden" 1750000 '(sv)
          "Östra Mellansverige" '((de . "Ostmittelschweden") (fr . "Suède de l'Est central")))
    (list "SE21" 'smaland_med_oarna "Småland and the islands" 850000 '(sv)
          "Småland med öarna" '((de . "Småland mit den Inseln") (fr . "Småland et les îles")))
    (list "SE22" 'sydsverige "South Sweden" 1400000 '(sv) "Sydsverige"
          '((de . "Südschweden") (fr . "Suède du Sud")))
    (list "SE23" 'vastsverige "West Sweden" 2100000 '(sv) "Västsverige"
          '((de . "Westschweden") (fr . "Suède de l'Ouest")))
    (list "SE31" 'norra_mellansverige "North Middle Sweden" 850000 '(sv)
          "Norra Mellansverige" '((de . "Nordmittelschweden") (fr . "Suède du Nord central")))
    (list "SE32" 'mellersta_norrland "Central Norrland" 380000 '(sv)
          "Mellersta Norrland" '((de . "Mittleres Norrland") (fr . "Norrland central")))
    (list "SE33" 'ovre_norrland "Upper Norrland" 530000 '(sv) "Övre Norrland"
          '((de . "Oberes Norrland") (fr . "Norrland supérieur")))))

(define se-cities
  (list
    (cons "SE11"
      (list (city 'kommun "Stockholm" 980000 'national-capital)
            (city 'kommun "Södertälje" 100000 'city)
            (city 'kommun "Solna" 85000 'city)
            (city 'kommun "Täby" 75000 'city)))
    (cons "SE12"
      (list (city 'kommun "Uppsala" 175000 'regional-capital)
            (city 'kommun "Linköping" 165000 'city)
            (city 'kommun "Västerås" 130000 'city)
            (city 'kommun "Örebro" 125000 'city)))
    (cons "SE21"
      (list (city 'kommun "Växjö" 95000 'regional-capital)
            (city 'kommun "Jönköping" 145000 'city)
            (city 'kommun "Kalmar" 70000 'city)
            (city 'kommun "Visby" 25000 'city)))
    (cons "SE22"
      (list (city 'kommun "Malmö" 355000 'regional-capital)
            (city 'kommun "Helsingborg" 150000 'city)
            (city 'kommun "Lund" 95000 'city)
            (city 'kommun "Kristianstad" 45000 'city)))
    (cons "SE23"
      (list (city 'kommun "Göteborg" 600000 'regional-capital)
            (city 'kommun "Borås" 115000 'city)
            (city 'kommun "Halmstad" 105000 'city)
            (city 'kommun "Varberg" 65000 'city)))
    (cons "SE31"
      (list (city 'kommun "Gävle" 105000 'regional-capital)
            (city 'kommun "Karlstad" 95000 'city)
            (city 'kommun "Falun" 60000 'city)
            (city 'kommun "Borlänge" 50000 'city)))
    (cons "SE32"
      (list (city 'kommun "Sundsvall" 100000 'regional-capital)
            (city 'kommun "Östersund" 65000 'city)
            (city 'kommun "Örnsköldsvik" 55000 'city)
            (city 'kommun "Härnösand" 25000 'city)))
    (cons "SE33"
      (list (city 'kommun "Umeå" 130000 'regional-capital)
            (city 'kommun "Luleå" 80000 'city)
            (city 'kommun "Skellefteå" 75000 'city)
            (city 'kommun "Kiruna" 23000 'city)))))

(define se-antiquity
  (list (cons "SE11" (list 'svear 'norse 'norse-pagan 'tribe 'stam "Svear"))
        (cons "SE12" (list 'svear 'norse 'norse-pagan 'tribe 'stam "Svear"))
        (cons "SE21" (list 'gotar 'norse 'norse-pagan 'tribe 'stam "Götar"))
        (cons "SE22" (list 'gotar 'norse 'norse-pagan 'tribe 'stam "Götar"))
        (cons "SE23" (list 'gotar 'norse 'norse-pagan 'tribe 'stam "Götar"))
        (cons "SE31" (list 'svear 'norse 'norse-pagan 'tribe 'stam "Svear"))
        (cons "SE32" (list 'sami 'sami 'pagan 'tribe 'tribe "Sámi"))
        (cons "SE33" (list 'sami 'sami 'pagan 'tribe 'tribe "Sámi"))))

(define se-medieval
  (list (cons "SE22" (list 'kingdom_of_denmark 'danish 'catholic 'kingdom 'kongerige "Kingdom of Denmark"))))

(define (swedish-history nuts-id pop)
  (build-history pop
                 (table-ref-or se-antiquity nuts-id
                               (list 'svear 'norse 'norse-pagan 'tribe 'stam "Svear"))
                 (table-ref-or se-medieval nuts-id
                               (list 'kingdom_of_sweden 'swedish 'catholic 'kingdom 'kungarike "Kingdom of Sweden"))
                 (list 'swedish_empire 'swedish 'lutheran 'kingdom 'kungarike "Swedish Empire")))

;; --- Norway ---

(define no-provinces
  (list
    (list "NO08" 'oslo_og_viken "Oslo and Viken" 2500000 '(no) "Oslo og Viken"
          '((de . "Oslo und Viken") (fr . "Oslo et Viken")))
    (list "NO02" 'innlandet "Innlandet" 370000 '(no) "Innlandet"
          '((de . "Innlandet") (fr . "Innlandet")))
    (list "NO09" 'agder "Agder and South-Eastern Norway" 1400000 '(no)
          "Agder og Sør-Østlandet" '((de . "Agder und Südostnorwegen") (fr . "Agder et Norvège du Sud-Est")))
    (list "NO0A" 'vestlandet "Western Norway" 1500000 '(no) "Vestlandet"
          '((de . "Westnorwegen") (fr . "Norvège occidentale")))
    (list "NO06" 'trondelag "Trøndelag" 480000 '(no) "Trøndelag"
          '((de . "Trøndelag") (fr . "Trøndelag")))
    (list "NO07" 'nord_norge "Northern Norway" 490000 '(no) "Nord-Norge"
          '((de . "Nordnorwegen") (fr . "Norvège du Nord")))))

(define no-cities
  (list
    (cons "NO08"
      (list (city 'kommune "Oslo" 700000 'national-capital)
            (city 'kommune "Drammen" 105000 'city)
            (city 'kommune "Fredrikstad" 85000 'city)
            (city 'kommune "Sarpsborg" 60000 'city)))
    (cons "NO02"
      (list (city 'kommune "Hamar" 32000 'regional-capital)
            (city 'kommune "Gjøvik" 30000 'city)
            (city 'kommune "Lillehammer" 28000 'city)
            (city 'kommune "Kongsvinger" 18000 'city)))
    (cons "NO09"
      (list (city 'kommune "Kristiansand" 115000 'regional-capital)
            (city 'kommune "Tønsberg" 55000 'city)
            (city 'kommune "Skien" 55000 'city)
            (city 'kommune "Arendal" 45000 'city)))
    (cons "NO0A"
      (list (city 'kommune "Bergen" 290000 'regional-capital)
            (city 'kommune "Stavanger" 145000 'city)
            (city 'kommune "Haugesund" 45000 'city)
            (city 'kommune "Molde" 32000 'city)))
    (cons "NO06"
      (list (city 'kommune "Trondheim" 210000 'regional-capital)
            (city 'kommune "Steinkjer" 25000 'city)
            (city 'kommune "Namsos" 15000 'city)
            (city 'kommune "Orkanger" 12000 'city)))
    (cons "NO07"
      (list (city 'kommune "Tromsø" 78000 'regional-capital)
            (city 'kommune "Bodø" 55000 'city)
            (city 'kommune "Narvik" 22000 'city)
            (city 'kommune "Hammerfest" 11000 'city)))))

(define no-antiquity
  (list (cons "NO08" (list 'raumarici 'norse 'norse-pagan 'tribe 'tribe "Raumarici"))
        (cons "NO02" (list 'raumarici 'norse 'norse-pagan 'tribe 'tribe "Raumarici"))
        (cons "NO09" (list 'agdir 'norse 'norse-pagan 'tribe 'tribe "Agdir"))
        (cons "NO0A" (list 'horder 'norse 'norse-pagan 'tribe 'tribe "Horder"))
        (cons "NO06" (list 'tronders 'norse 'norse-pagan 'tribe 'tribe "Trønder"))
        (cons "NO07" (list 'sami 'sami 'pagan 'tribe 'tribe "Sámi"))))

(define (norwegian-history nuts-id pop)
  (build-history pop
                 (table-ref-or no-antiquity nuts-id
                               (list 'norse 'norse 'norse-pagan 'tribe 'tribe "Norse"))
                 (list 'kingdom_of_norway 'norwegian 'catholic 'kingdom 'kongerike "Kingdom of Norway")
                 (list 'denmark_norway 'norwegian 'lutheran 'kingdom 'kongerike "Denmark-Norway")))

;; --- Finland ---

(define fi-provinces
  (list
    (list "FI1B" 'helsinki_uusimaa "Helsinki-Uusimaa" 1700000 '(fi sv)
          "Helsinki-Uusimaa" '((sv . "Helsingfors-Nyland") (de . "Helsinki-Uusimaa") (fr . "Helsinki-Uusimaa")))
    (list "FI19" 'lansi_suomi "West Finland" 1400000 '(fi) "Länsi-Suomi"
          '((sv . "Västra Finland") (de . "Westfinnland") (fr . "Finlande de l'Ouest")))
    (list "FI1C" 'etela_suomi "South Finland" 1200000 '(fi) "Etelä-Suomi"
          '((sv . "Södra Finland") (de . "Südfinnland") (fr . "Finlande du Sud")))
    (list "FI1D" 'pohjois_ja_ita_suomi "North and East Finland" 1300000 '(fi)
          "Pohjois- ja Itä-Suomi" '((sv . "Norra och Östra Finland") (de . "Nord- und Ostfinnland") (fr . "Finlande du Nord et de l'Est")))))

(define fi-cities
  (list
    (cons "FI1B"
      (list (city 'kunta "Helsinki" 660000 'national-capital)
            (city 'kunta "Espoo" 300000 'city)
            (city 'kunta "Vantaa" 240000 'city)
            (city 'kunta "Porvoo" 50000 'city)))
    (cons "FI19"
      (list (city 'kunta "Turku" 200000 'regional-capital)
            (city 'kunta "Tampere" 245000 'city)
            (city 'kunta "Jyväskylä" 145000 'city)
            (city 'kunta "Pori" 85000 'city)))
    (cons "FI1C"
      (list (city 'kunta "Hämeenlinna" 68000 'regional-capital)
            (city 'kunta "Lahti" 120000 'city)
            (city 'kunta "Kouvola" 80000 'city)
            (city 'kunta "Lappeenranta" 73000 'city)))
    (cons "FI1D"
      (list (city 'kunta "Oulu" 210000 'regional-capital)
            (city 'kunta "Kuopio" 120000 'city)
            (city 'kunta "Joensuu" 77000 'city)
            (city 'kunta "Rovaniemi" 63000 'city)))))

(define fi-antiquity
  (list (cons "FI1B" (list 'finns 'finnish 'pagan 'tribe 'heimo "Finns"))
        (cons "FI19" (list 'finns 'finnish 'pagan 'tribe 'heimo "Finns"))
        (cons "FI1C" (list 'tavastians 'finnish 'pagan 'tribe 'heimo "Tavastians"))
        (cons "FI1D" (list 'sami 'sami 'pagan 'tribe 'tribe "Sámi"))))

(define (finnish-history nuts-id pop)
  (build-history pop
                 (table-ref-or fi-antiquity nuts-id
                               (list 'finns 'finnish 'pagan 'tribe 'heimo "Finns"))
                 (list 'kingdom_of_sweden 'finnish 'catholic 'duchy 'hertigdome "Duchy of Finland")
                 (list 'kingdom_of_sweden 'finnish 'lutheran 'duchy 'hertigdome "Duchy of Finland")))

;; --- the Balkans, Ukraine, Moldova and the European microstates ---
;;
;; The Balkan countries that NUTS 2021 covers use their level-2 regions
;; (Albania, Bulgaria, Greece, Montenegro, North Macedonia, Romania and
;; Serbia); each keeps a country-wide antiquity, medieval and early-modern
;; tuple with region refinements where the history differs.  Ukraine and
;; Moldova use the GeoBoundaries ADM1 provinces partitioned on the countries'
;; GISCO outlines: Ukraine keeps its 24 oblasts plus Kyiv, Crimea and
;; Sevastopol, while Moldova's 37 districts, municipalities and autonomous
;; units are merged into its three development regions and kept as the
;; province cities.  Bosnia and Herzegovina, Kosovo and the microstates are
;; single provinces.

(define (region-history nuts-id pop antiquity medieval early)
  (build-history pop
                 (table-ref-or antiquity nuts-id (cdr (assq 'default antiquity)))
                 (table-ref-or medieval nuts-id (cdr (assq 'default medieval)))
                 (table-ref-or early nuts-id (cdr (assq 'default early)))))

;; --- Albania ---

(define al-provinces
  (list
    (list "AL01" 'northern_albania "Northern Albania" 700000 '(sq) "Veri"
          '((de . "Nordalbanien") (fr . "Albanie du Nord")))
    (list "AL02" 'central_albania "Central Albania" 1200000 '(sq) "Qendër"
          '((de . "Zentralalbanien") (fr . "Albanie centrale")))
    (list "AL03" 'southern_albania "Southern Albania" 900000 '(sq) "Jug"
          '((de . "Südalbanien") (fr . "Albanie du Sud")))))

(define al-cities
  (list
    (cons "AL01"
      (list (city 'bashki "Shkodër" 135000 'regional-capital)
            (city 'bashki "Kukës" 16000 'city)
            (city 'bashki "Lezhë" 15000 'city)
            (city 'bashki "Pukë" 3000 'city)))
    (cons "AL02"
      (list (city 'bashki "Tiranë" 420000 'national-capital)
            (city 'bashki "Durrës" 175000 'city)
            (city 'bashki "Elbasan" 78000 'city)
            (city 'bashki "Berat" 36000 'city)))
    (cons "AL03"
      (list (city 'bashki "Vlorë" 90000 'regional-capital)
            (city 'bashki "Korçë" 75000 'city)
            (city 'bashki "Gjirokastër" 35000 'city)
            (city 'bashki "Sarandë" 17000 'city)))))

(define al-antiquity
  (list (cons 'default (list 'illyria 'illyrian 'pagan 'tribe 'fis "Illyrians"))))

(define al-medieval
  (list (cons 'default (list 'principality_of_arbanon 'albanian 'catholic 'principality 'principata "Principality of Arbanon"))))

(define al-early
  (list (cons 'default (list 'ottoman_empire 'albanian 'muslim 'sanjak 'sanxhak "Sanjak of Albania"))))

(define (albanian-history nuts-id pop)
  (region-history nuts-id pop al-antiquity al-medieval al-early))

;; --- Bulgaria ---

(define bg-provinces
  (list
    (list "BG31" 'northwest_bulgaria "Northwest Bulgaria" 720000 '(bg) "Северозападен"
          '((de . "Nordwestbulgarien") (fr . "Bulgarie du Nord-Ouest")))
    (list "BG32" 'north_central_bulgaria "North Central Bulgaria" 780000 '(bg) "Северен централен"
          '((de . "Nordmittelbulgarien") (fr . "Bulgarie du Centre-Nord")))
    (list "BG33" 'northeast_bulgaria "Northeast Bulgaria" 980000 '(bg) "Североизточен"
          '((de . "Nordostbulgarien") (fr . "Bulgarie du Nord-Est")))
    (list "BG34" 'southeast_bulgaria "Southeast Bulgaria" 1050000 '(bg) "Югоизточен"
          '((de . "Südostbulgarien") (fr . "Bulgarie du Sud-Est")))
    (list "BG41" 'southwest_bulgaria "Southwest Bulgaria" 1950000 '(bg) "Югозападен"
          '((de . "Südwestbulgarien") (fr . "Bulgarie du Sud-Ouest")))
    (list "BG42" 'south_central_bulgaria "South Central Bulgaria" 1400000 '(bg) "Южен централен"
          '((de . "Südzentralbulgarien") (fr . "Bulgarie du Centre-Sud")))))

(define bg-cities
  (list
    (cons "BG31"
      (list (city 'obshtina "Vratsa" 60000 'regional-capital)
            (city 'obshtina "Pleven" 100000 'city)
            (city 'obshtina "Montana" 40000 'city)
            (city 'obshtina "Vidin" 35000 'city)))
    (cons "BG32"
      (list (city 'obshtina "Ruse" 145000 'regional-capital)
            (city 'obshtina "Veliko Tarnovo" 70000 'city)
            (city 'obshtina "Gabrovo" 55000 'city)
            (city 'obshtina "Razgrad" 35000 'city)))
    (cons "BG33"
      (list (city 'obshtina "Varna" 335000 'regional-capital)
            (city 'obshtina "Dobrich" 85000 'city)
            (city 'obshtina "Shumen" 75000 'city)
            (city 'obshtina "Targovishte" 35000 'city)))
    (cons "BG34"
      (list (city 'obshtina "Burgas" 200000 'regional-capital)
            (city 'obshtina "Sliven" 90000 'city)
            (city 'obshtina "Yambol" 70000 'city)
            (city 'obshtina "Stara Zagora" 150000 'city)))
    (cons "BG41"
      (list (city 'obshtina "Sofia" 1250000 'national-capital)
            (city 'obshtina "Pernik" 70000 'city)
            (city 'obshtina "Blagoevgrad" 70000 'city)
            (city 'obshtina "Bansko" 9000 'city)))
    (cons "BG42"
      (list (city 'obshtina "Plovdiv" 340000 'regional-capital)
            (city 'obshtina "Haskovo" 75000 'city)
            (city 'obshtina "Kardzhali" 60000 'city)
            (city 'obshtina "Smolyan" 30000 'city)))))

(define bg-antiquity
  (list (cons 'default (list 'thrace 'thracian 'pagan 'tribe 'tribe "Thracians"))))

(define bg-medieval
  (list (cons 'default (list 'second_bulgarian_empire 'bulgarian 'orthodox 'tsardom 'tsarstvo "Second Bulgarian Empire"))))

(define bg-early
  (list (cons 'default (list 'ottoman_empire 'bulgarian 'muslim 'sanjak 'sanxhak "Sanjak of Sofia"))))

(define (bulgarian-history nuts-id pop)
  (region-history nuts-id pop bg-antiquity bg-medieval bg-early))

;; --- Greece ---

(define el-provinces
  (list
    (list "EL30" 'attica "Attica" 3700000 '(el) "Αττική"
          '((de . "Attika") (fr . "Attique")))
    (list "EL41" 'north_aegean "North Aegean" 500000 '(el) "Βόρειο Αιγαίο"
          '((de . "Nordägäis") (fr . "Égée-Septentrionale")))
    (list "EL42" 'south_aegean "South Aegean" 600000 '(el) "Νότιο Αιγαίο"
          '((de . "Südägäis") (fr . "Égée-Méridionale")))
    (list "EL43" 'crete "Crete" 620000 '(el) "Κρήτη"
          '((de . "Kreta") (fr . "Crète")))
    (list "EL51" 'eastern_macedonia_and_thrace "Eastern Macedonia and Thrace" 560000 '(el)
          "Ανατολική Μακεδονία και Θράκη"
          '((de . "Ostmakedonien und Thrakien") (fr . "Macédoine-Orientale-et-Thrace")))
    (list "EL52" 'central_macedonia "Central Macedonia" 1800000 '(el) "Κεντρική Μακεδονία"
          '((de . "Zentralmakedonien") (fr . "Macédoine centrale")))
    (list "EL53" 'western_macedonia "Western Macedonia" 250000 '(el) "Δυτική Μακεδονία"
          '((de . "Westmakedonien") (fr . "Macédoine-Occidentale")))
    (list "EL54" 'epirus "Epirus" 320000 '(el) "Ήπειρος"
          '((de . "Epirus") (fr . "Épire")))
    (list "EL61" 'thessaly "Thessaly" 690000 '(el) "Θεσσαλία"
          '((de . "Thessalien") (fr . "Thessalie")))
    (list "EL62" 'ionian_islands "Ionian Islands" 200000 '(el) "Ιόνια Νησιά"
          '((de . "Ionische Inseln") (fr . "Îles Ioniennes")))
    (list "EL63" 'western_greece "Western Greece" 650000 '(el) "Δυτική Ελλάδα"
          '((de . "Westgriechenland") (fr . "Grèce-Occidentale")))
    (list "EL64" 'central_greece "Central Greece" 550000 '(el) "Στερεά Ελλάδα"
          '((de . "Mittelgriechenland") (fr . "Grèce-Centrale")))
    (list "EL65" 'peloponnese "Peloponnese" 570000 '(el) "Πελοπόννησος"
          '((de . "Peloponnes") (fr . "Péloponnèse")))))

(define el-cities
  (list
    (cons "EL30"
      (list (city 'dimos "Αθήνα" 640000 'national-capital)
            (city 'dimos "Πειραιάς" 165000 'city)
            (city 'dimos "Περιστέρι" 140000 'city)
            (city 'dimos "Καλλιθέα" 100000 'city)))
    (cons "EL41"
      (list (city 'dimos "Μυτιλήνη" 36000 'regional-capital)
            (city 'dimos "Χίος" 27000 'city)
            (city 'dimos "Σάμος" 26000 'city)
            (city 'dimos "Ερμούπολη" 13000 'city)))
    (cons "EL42"
      (list (city 'dimos "Ερμούπολη" 13000 'regional-capital)
            (city 'dimos "Ρόδος" 50000 'city)
            (city 'dimos "Νάξος" 7000 'city)
            (city 'dimos "Πάρος" 6000 'city)))
    (cons "EL43"
      (list (city 'dimos "Ηράκλειο" 145000 'regional-capital)
            (city 'dimos "Χανιά" 110000 'city)
            (city 'dimos "Ρέθυμνο" 35000 'city)
            (city 'dimos "Άγιος Νικόλαος" 20000 'city)))
    (cons "EL51"
      (list (city 'dimos "Κομοτηνή" 65000 'regional-capital)
            (city 'dimos "Καβάλα" 70000 'city)
            (city 'dimos "Αλεξανδρούπολη" 60000 'city)
            (city 'dimos "Δράμα" 55000 'city)))
    (cons "EL52"
      (list (city 'dimos "Θεσσαλονίκη" 320000 'regional-capital)
            (city 'dimos "Κατερίνη" 60000 'city)
            (city 'dimos "Σέρρες" 75000 'city)
            (city 'dimos "Βέροια" 45000 'city)))
    (cons "EL53"
      (list (city 'dimos "Κοζάνη" 70000 'regional-capital)
            (city 'dimos "Πτολεμαΐδα" 32000 'city)
            (city 'dimos "Καστοριά" 35000 'city)
            (city 'dimos "Φλώρινα" 17000 'city)))
    (cons "EL54"
      (list (city 'dimos "Ιωάννινα" 110000 'regional-capital)
            (city 'dimos "Άρτα" 43000 'city)
            (city 'dimos "Πρέβεζα" 20000 'city)
            (city 'dimos "Ηγουμενίτσα" 25000 'city)))
    (cons "EL61"
      (list (city 'dimos "Λάρισα" 145000 'regional-capital)
            (city 'dimos "Βόλος" 145000 'city)
            (city 'dimos "Τρίκαλα" 80000 'city)
            (city 'dimos "Καρδίτσα" 55000 'city)))
    (cons "EL62"
      (list (city 'dimos "Κέρκυρα" 40000 'regional-capital)
            (city 'dimos "Ζάκυνθος" 16000 'city)
            (city 'dimos "Αργοστόλι" 10000 'city)
            (city 'dimos "Λευκάδα" 8000 'city)))
    (cons "EL63"
      (list (city 'dimos "Πάτρα" 170000 'regional-capital)
            (city 'dimos "Αγρίνιο" 90000 'city)
            (city 'dimos "Πύργος" 47000 'city)
            (city 'dimos "Μεσολόγγι" 13000 'city)))
    (cons "EL64"
      (list (city 'dimos "Λαμία" 50000 'regional-capital)
            (city 'dimos "Χαλκίδα" 60000 'city)
            (city 'dimos "Λιβαδειά" 20000 'city)
            (city 'dimos "Θήβα" 25000 'city)))
    (cons "EL65"
      (list (city 'dimos "Τρίπολη" 45000 'regional-capital)
            (city 'dimos "Καλαμάτα" 70000 'city)
            (city 'dimos "Κόρινθος" 38000 'city)
            (city 'dimos "Σπάρτη" 18000 'city)))))

(define el-antiquity
  (list (cons 'default (list 'ancient_greece 'greek 'pagan 'polis 'polis "Ancient Greece"))
        (cons "EL52" (list 'macedon 'greek 'pagan 'kingdom 'basileion "Kingdom of Macedon"))
        (cons "EL51" (list 'macedon 'greek 'pagan 'kingdom 'basileion "Kingdom of Macedon"))
        (cons "EL53" (list 'macedon 'greek 'pagan 'kingdom 'basileion "Kingdom of Macedon"))))

(define el-medieval
  (list (cons 'default (list 'byzantine_empire 'greek 'orthodox 'theme 'thema "Byzantine Empire"))
        (cons "EL62" (list 'republic_of_venice 'greek 'catholic 'province 'provincia "Venetian Ionian Islands"))
        (cons "EL43" (list 'kingdom_of_candia 'greek 'catholic 'kingdom 'regno "Kingdom of Candia"))))

(define el-early
  (list (cons 'default (list 'ottoman_empire 'greek 'muslim 'eyalet 'eyalet "Eyalet of Rumelia"))
        (cons "EL62" (list 'republic_of_venice 'greek 'catholic 'province 'provincia "Venetian Ionian Islands"))))

(define (greek-history nuts-id pop)
  (region-history nuts-id pop el-antiquity el-medieval el-early))

;; --- Liechtenstein ---

(define li-provinces
  (list
    (list "LI00" 'liechtenstein "Liechtenstein" 40000 '(de) "Liechtenstein"
          '((fr . "Liechtenstein")))))

(define li-cities
  (list
    (cons "LI00"
      (list (city 'gemeinde "Vaduz" 5700 'national-capital)
            (city 'gemeinde "Schaan" 6000 'city)
            (city 'gemeinde "Triesen" 5000 'city)
            (city 'gemeinde "Balzers" 4600 'city)))))

(define li-antiquity
  (list (cons 'default (list 'raetia 'raetian 'pagan 'tribe 'stamm "Raetians"))))

(define li-medieval
  (list (cons 'default (list 'holy_roman_empire 'german 'catholic 'county 'grafschaft "County of Vaduz"))))

(define li-early
  (list (cons 'default (list 'holy_roman_empire 'german 'catholic 'principality 'fuerstentum "Principality of Liechtenstein"))))

(define (liechtenstein-history nuts-id pop)
  (region-history nuts-id pop li-antiquity li-medieval li-early))

;; --- Malta ---

(define mt-provinces
  (list
    (list "MT00" 'malta "Malta" 520000 '(mt) "Malta"
          '((de . "Malta") (fr . "Malte") (it . "Malta")))))

(define mt-cities
  (list
    (cons "MT00"
      (list (city 'kunsill "Valletta" 6000 'national-capital)
            (city 'kunsill "Birkirkara" 24000 'city)
            (city 'kunsill "Mosta" 20000 'city)
            (city 'kunsill "Sliema" 22000 'city)))))

(define mt-antiquity
  (list (cons 'default (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Melita"))))

(define mt-medieval
  (list (cons 'default (list 'kingdom_of_sicily 'maltese 'catholic 'county 'county "County of Malta"))))

(define mt-early
  (list (cons 'default (list 'order_of_saint_john 'maltese 'catholic 'sovereignty 'signoria "Hospitaller Malta"))))

(define (maltese-history nuts-id pop)
  (region-history nuts-id pop mt-antiquity mt-medieval mt-early))

;; --- Montenegro ---

(define me-provinces
  (list
    (list "ME00" 'montenegro "Montenegro" 620000 '(cnr) "Crna Gora"
          '((de . "Montenegro") (fr . "Monténégro") (sr . "Црна Гора")))))

(define me-cities
  (list
    (cons "ME00"
      (list (city 'opstina "Podgorica" 180000 'national-capital)
            (city 'opstina "Nikšić" 70000 'city)
            (city 'opstina "Pljevlja" 30000 'city)
            (city 'opstina "Cetinje" 15000 'city)))))

(define me-antiquity
  (list (cons 'default (list 'illyria 'illyrian 'pagan 'tribe 'pleme "Illyrians"))))

(define me-medieval
  (list (cons 'default (list 'duchy_of_zeta 'montenegrin 'orthodox 'duchy 'vojvodstvo "Duchy of Zeta"))))

(define me-early
  (list (cons 'default (list 'prince_bishopric_of_montenegro 'montenegrin 'orthodox 'prince-bishopric 'vladika "Prince-Bishopric of Montenegro"))))

(define (montenegrin-history nuts-id pop)
  (region-history nuts-id pop me-antiquity me-medieval me-early))

;; --- North Macedonia ---

(define mk-provinces
  (list
    (list "MK00" 'north_macedonia "North Macedonia" 1800000 '(mk) "Северна Македонија"
          '((de . "Nordmazedonien") (fr . "Macédoine du Nord")))))

(define mk-cities
  (list
    (cons "MK00"
      (list (city 'opstina "Скопје" 550000 'national-capital)
            (city 'opstina "Битола" 75000 'city)
            (city 'opstina "Куманово" 100000 'city)
            (city 'opstina "Охрид" 42000 'city)))))

(define mk-antiquity
  (list (cons 'default (list 'macedon 'greek 'pagan 'kingdom 'basileion "Kingdom of Macedon"))))

(define mk-medieval
  (list (cons 'default (list 'byzantine_empire 'macedonian 'orthodox 'theme 'thema "Byzantine Macedonia"))))

(define mk-early
  (list (cons 'default (list 'ottoman_empire 'macedonian 'muslim 'eyalet 'eyalet "Eyalet of Rumelia"))))

(define (macedonian-history nuts-id pop)
  (region-history nuts-id pop mk-antiquity mk-medieval mk-early))

;; --- Romania ---

(define ro-provinces
  (list
    (list "RO11" 'northwest_romania "Northwest Romania" 2600000 '(ro) "Nord-Vest"
          '((de . "Nordwestrumänien") (fr . "Roumanie du Nord-Ouest")))
    (list "RO12" 'centre_romania "Centre Romania" 2400000 '(ro) "Centru"
          '((de . "Zentrum") (fr . "Centre")))
    (list "RO21" 'northeast_romania "Northeast Romania" 3300000 '(ro) "Nord-Est"
          '((de . "Nordostrumänien") (fr . "Roumanie du Nord-Est")))
    (list "RO22" 'southeast_romania "Southeast Romania" 2500000 '(ro) "Sud-Est"
          '((de . "Südostrumänien") (fr . "Roumanie du Sud-Est")))
    (list "RO31" 'south_muntenia "South Muntenia" 3000000 '(ro) "Sud-Muntenia"
          '((de . "Südmuntenien") (fr . "Munténie du Sud")))
    (list "RO32" 'bucharest_ilfov "Bucharest-Ilfov" 2300000 '(ro) "București-Ilfov"
          '((de . "Bukarest-Ilfov") (fr . "Bucarest-Ilfov")))
    (list "RO41" 'southwest_oltenia "Southwest Oltenia" 2000000 '(ro) "Sud-Vest Oltenia"
          '((de . "Südwest-Oltenien") (fr . "Olténie du Sud-Ouest")))
    (list "RO42" 'west_romania "West Romania" 1800000 '(ro) "Vest"
          '((de . "Westrumänien") (fr . "Roumanie de l'Ouest")))))

(define ro-cities
  (list
    (cons "RO11"
      (list (city 'municipiu "Cluj-Napoca" 320000 'regional-capital)
            (city 'municipiu "Oradea" 200000 'city)
            (city 'municipiu "Baia Mare" 120000 'city)
            (city 'municipiu "Satu Mare" 100000 'city)))
    (cons "RO12"
      (list (city 'municipiu "Brașov" 280000 'regional-capital)
            (city 'municipiu "Sibiu" 150000 'city)
            (city 'municipiu "Târgu Mureș" 135000 'city)
            (city 'municipiu "Alba Iulia" 65000 'city)))
    (cons "RO21"
      (list (city 'municipiu "Iași" 320000 'regional-capital)
            (city 'municipiu "Bacău" 190000 'city)
            (city 'municipiu "Suceava" 100000 'city)
            (city 'municipiu "Piatra Neamț" 85000 'city)))
    (cons "RO22"
      (list (city 'municipiu "Constanța" 280000 'regional-capital)
            (city 'municipiu "Galați" 250000 'city)
            (city 'municipiu "Brăila" 180000 'city)
            (city 'municipiu "Tulcea" 75000 'city)))
    (cons "RO31"
      (list (city 'municipiu "Ploiești" 230000 'regional-capital)
            (city 'municipiu "Pitești" 170000 'city)
            (city 'municipiu "Târgoviște" 80000 'city)
            (city 'municipiu "Călărași" 65000 'city)))
    (cons "RO32"
      (list (city 'municipiu "București" 1800000 'national-capital)
            (city 'municipiu "Voluntari" 40000 'city)
            (city 'municipiu "Buftea" 25000 'city)
            (city 'municipiu "Otopeni" 15000 'city)))
    (cons "RO41"
      (list (city 'municipiu "Craiova" 270000 'regional-capital)
            (city 'municipiu "Râmnicu Vâlcea" 100000 'city)
            (city 'municipiu "Drobeta-Turnu Severin" 100000 'city)
            (city 'municipiu "Târgu Jiu" 80000 'city)))
    (cons "RO42"
      (list (city 'municipiu "Timișoara" 300000 'regional-capital)
            (city 'municipiu "Arad" 160000 'city)
            (city 'municipiu "Reșița" 75000 'city)
            (city 'municipiu "Deva" 65000 'city)))))

(define ro-antiquity
  (list (cons 'default (list 'dacia 'dacian 'pagan 'kingdom 'regat "Dacian Kingdom"))
        (cons "RO41" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Drobetae"))
        (cons "RO42" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Tibiscensis"))))

(define ro-medieval
  (list (cons 'default (list 'principality_of_wallachia 'romanian 'orthodox 'principality 'principat "Principality of Wallachia"))
        (cons "RO11" (list 'kingdom_of_hungary 'romanian 'catholic 'kingdom 'regat "Kingdom of Hungary"))
        (cons "RO12" (list 'kingdom_of_hungary 'romanian 'catholic 'kingdom 'regat "Kingdom of Hungary"))
        (cons "RO42" (list 'kingdom_of_hungary 'romanian 'catholic 'kingdom 'regat "Kingdom of Hungary"))
        (cons "RO21" (list 'principality_of_moldavia 'romanian 'orthodox 'principality 'principat "Principality of Moldavia"))
        (cons "RO22" (list 'principality_of_moldavia 'romanian 'orthodox 'principality 'principat "Principality of Moldavia"))))

(define ro-early
  (list (cons 'default (list 'ottoman_empire 'romanian 'orthodox 'principality 'principat "Wallachia"))
        (cons "RO11" (list 'habsburg_monarchy 'romanian 'orthodox 'grand_principality 'principat "Grand Principality of Transylvania"))
        (cons "RO12" (list 'habsburg_monarchy 'romanian 'orthodox 'grand_principality 'principat "Grand Principality of Transylvania"))
        (cons "RO42" (list 'habsburg_monarchy 'romanian 'orthodox 'grand_principality 'principat "Grand Principality of Transylvania"))
        (cons "RO21" (list 'ottoman_empire 'romanian 'orthodox 'principality 'principat "Principality of Moldavia"))
        (cons "RO22" (list 'ottoman_empire 'romanian 'orthodox 'principality 'principat "Principality of Moldavia"))))

(define (romanian-history nuts-id pop)
  (region-history nuts-id pop ro-antiquity ro-medieval ro-early))

;; --- Serbia ---

(define rs-provinces
  (list
    (list "RS11" 'belgrade "Belgrade" 1700000 '(sr) "Београд"
          '((de . "Belgrad") (fr . "Belgrade")))
    (list "RS12" 'vojvodina "Vojvodina" 1800000 '(sr) "Војводина"
          '((de . "Woiwodina") (fr . "Voïvodine")))
    (list "RS21" 'sumadija_and_western_serbia "Šumadija and Western Serbia" 1800000 '(sr)
          "Шумадија и Западна Србија"
          '((de . "Šumadija und Westserbien") (fr . "Šumadija et Serbie occidentale")))
    (list "RS22" 'southern_and_eastern_serbia "Southern and Eastern Serbia" 1600000 '(sr)
          "Јужна и Источна Србија"
          '((de . "Süd- und Ostserbien") (fr . "Serbie du Sud et de l'Est")))))

(define rs-cities
  (list
    (cons "RS11"
      (list (city 'opstina "Београд" 1200000 'national-capital)
            (city 'opstina "Нови Београд" 210000 'city)
            (city 'opstina "Земун" 170000 'city)
            (city 'opstina "Сурчин" 45000 'city)))
    (cons "RS12"
      (list (city 'opstina "Нови Сад" 300000 'regional-capital)
            (city 'opstina "Зрењанин" 120000 'city)
            (city 'opstina "Суботица" 105000 'city)
            (city 'opstina "Панчево" 90000 'city)))
    (cons "RS21"
      (list (city 'opstina "Крагујевац" 150000 'regional-capital)
            (city 'opstina "Краљево" 125000 'city)
            (city 'opstina "Чачак" 110000 'city)
            (city 'opstina "Ужице" 60000 'city)))
    (cons "RS22"
      (list (city 'opstina "Ниш" 250000 'regional-capital)
            (city 'opstina "Лесковац" 145000 'city)
            (city 'opstina "Врање" 55000 'city)
            (city 'opstina "Зајечар" 50000 'city)))))

(define rs-antiquity
  (list (cons 'default (list 'illyria 'illyrian 'pagan 'tribe 'pleme "Illyrians"))
        (cons "RS12" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Sirmium"))))

(define rs-medieval
  (list (cons 'default (list 'serbian_empire 'serbian 'orthodox 'tsardom 'carstvo "Serbian Empire"))
        (cons "RS12" (list 'kingdom_of_hungary 'serbian 'catholic 'kingdom 'regat "Kingdom of Hungary"))))

(define rs-early
  (list (cons 'default (list 'ottoman_empire 'serbian 'muslim 'sanjak 'sanxhak "Sanjak of Smederevo"))
        (cons "RS12" (list 'habsburg_monarchy 'serbian 'orthodox 'province 'province "Vojvodina"))))

(define (serbian-history nuts-id pop)
  (region-history nuts-id pop rs-antiquity rs-medieval rs-early))

; --- Ukraine ---

(define ua-provinces
  (list
    (list "UA-07" 'volyn "Volyn Oblast" 1030000 '(uk)
          "Волинська область" '((de . "Wolhynien") (fr . "Volhynie")))
    (list "UA-56" 'rivne "Rivne Oblast" 1150000 '(uk)
          "Рівненська область" '((de . "Riwne") (fr . "Rivne")))
    (list "UA-46" 'lviv "Lviv Oblast" 2500000 '(uk)
          "Львівська область" '((de . "Lwiw") (fr . "Lviv")))
    (list "UA-21" 'zakarpattia "Zakarpattia Oblast" 1250000 '(uk)
          "Закарпатська область" '((de . "Transkarpatien") (fr . "Transcarpatie")))
    (list "UA-26" 'ivano_frankivsk "Ivano-Frankivsk Oblast" 1360000 '(uk)
          "Івано-Франківська область" '((de . "Iwano-Frankiwsk") (fr . "Ivano-Frankivsk")))
    (list "UA-61" 'ternopil "Ternopil Oblast" 1040000 '(uk)
          "Тернопільська область" '((de . "Ternopil") (fr . "Ternopil")))
    (list "UA-77" 'chernivtsi "Chernivtsi Oblast" 900000 '(uk)
          "Чернівецька область" '((de . "Tscherniwzi") (fr . "Tchernivtsi")))
    (list "UA-68" 'khmelnytskyi "Khmelnytskyi Oblast" 1250000 '(uk)
          "Хмельницька область" '((de . "Chmelnyzkyj") (fr . "Khmelnytskyï")))
    (list "UA-05" 'vinnytsia "Vinnytsia Oblast" 1530000 '(uk)
          "Вінницька область" '((de . "Winnyzja") (fr . "Vinnytsia")))
    (list "UA-18" 'zhytomyr "Zhytomyr Oblast" 1180000 '(uk)
          "Житомирська область" '((de . "Schytomyr") (fr . "Jytomyr")))
    (list "UA-32" 'kyiv_oblast "Kyiv Oblast" 1790000 '(uk)
          "Київська область" '((de . "Kiew") (fr . "Kiev")))
    (list "UA-30" 'kyiv "Kyiv" 2950000 '(uk)
          "Київ" '((de . "Kiew") (fr . "Kiev")))
    (list "UA-74" 'chernihiv "Chernihiv Oblast" 1000000 '(uk)
          "Чернігівська область" '((de . "Tschernihiw") (fr . "Tchernihiv")))
    (list "UA-59" 'sumy "Sumy Oblast" 1080000 '(uk)
          "Сумська область" '((de . "Sumy") (fr . "Soumy")))
    (list "UA-53" 'poltava "Poltava Oblast" 1380000 '(uk)
          "Полтавська область" '((de . "Poltawa") (fr . "Poltava")))
    (list "UA-71" 'cherkasy "Cherkasy Oblast" 1200000 '(uk)
          "Черкаська область" '((de . "Tscherkassy") (fr . "Tcherkassy")))
    (list "UA-35" 'kirovohrad "Kirovohrad Oblast" 920000 '(uk)
          "Кіровоградська область" '((de . "Kirowohrad") (fr . "Kirovohrad")))
    (list "UA-12" 'dnipropetrovsk "Dnipropetrovsk Oblast" 3100000 '(uk)
          "Дніпропетровська область" '((de . "Dnipropetrowsk") (fr . "Dnipropetrovsk")))
    (list "UA-63" 'kharkiv "Kharkiv Oblast" 2650000 '(uk)
          "Харківська область" '((de . "Charkiw") (fr . "Kharkiv")))
    (list "UA-09" 'luhansk "Luhansk Oblast" 2100000 '(uk)
          "Луганська область" '((de . "Luhansk") (fr . "Louhansk")))
    (list "UA-14" 'donetsk "Donetsk Oblast" 4100000 '(uk)
          "Донецька область" '((de . "Donezk") (fr . "Donetsk")))
    (list "UA-51" 'odesa "Odesa Oblast" 2370000 '(uk)
          "Одеська область" '((de . "Odesa") (fr . "Odessa")))
    (list "UA-48" 'mykolaiv "Mykolaiv Oblast" 1110000 '(uk)
          "Миколаївська область" '((de . "Mykolajiw") (fr . "Mykolaïv")))
    (list "UA-65" 'kherson "Kherson Oblast" 1040000 '(uk)
          "Херсонська область" '((de . "Cherson") (fr . "Kherson")))
    (list "UA-23" 'zaporizhzhia "Zaporizhzhia Oblast" 1640000 '(uk)
          "Запорізька область" '((de . "Saporischschja") (fr . "Zaporijjia")))
    (list "UA-43" 'crimea "Crimea" 1900000 '(uk)
          "Автономна Республіка Крим" '((de . "Krim") (fr . "Crimée")))
    (list "UA-40" 'sevastopol "Sevastopol" 550000 '(uk)
          "Севастополь" '((de . "Sewastopol") (fr . "Sébastopol")))
  ))

(define ua-cities
  (list
    (cons "UA-07"
      (list
        (city 'misto "Луцьк" 215000 'regional-capital)
        (city 'misto "Ковель" 68000 'city)
        (city 'misto "Нововолинськ" 50000 'city)
        (city 'misto "Володимир" 38000 'city)
      ))
    (cons "UA-56"
      (list
        (city 'misto "Рівне" 245000 'regional-capital)
        (city 'misto "Вараш" 42000 'city)
        (city 'misto "Дубно" 38000 'city)
        (city 'misto "Костопіль" 32000 'city)
      ))
    (cons "UA-46"
      (list
        (city 'misto "Львів" 720000 'regional-capital)
        (city 'misto "Дрогобич" 75000 'city)
        (city 'misto "Червоноград" 65000 'city)
        (city 'misto "Стрий" 60000 'city)
      ))
    (cons "UA-21"
      (list
        (city 'misto "Ужгород" 115000 'regional-capital)
        (city 'misto "Мукачево" 85000 'city)
        (city 'misto "Хуст" 32000 'city)
        (city 'misto "Берегове" 23000 'city)
      ))
    (cons "UA-26"
      (list
        (city 'misto "Івано-Франківськ" 235000 'regional-capital)
        (city 'misto "Калуш" 65000 'city)
        (city 'misto "Коломия" 61000 'city)
        (city 'misto "Надвірна" 22000 'city)
      ))
    (cons "UA-61"
      (list
        (city 'misto "Тернопіль" 225000 'regional-capital)
        (city 'misto "Чортків" 30000 'city)
        (city 'misto "Кременець" 22000 'city)
        (city 'misto "Бережани" 18000 'city)
      ))
    (cons "UA-77"
      (list
        (city 'misto "Чернівці" 265000 'regional-capital)
        (city 'misto "Сторожинець" 15000 'city)
        (city 'misto "Хотин" 11000 'city)
        (city 'misto "Новодністровськ" 10000 'city)
      ))
    (cons "UA-68"
      (list
        (city 'misto "Хмельницький" 270000 'regional-capital)
        (city 'misto "Кам'янець-Подільський" 100000 'city)
        (city 'misto "Шепетівка" 42000 'city)
        (city 'misto "Старокостянтинів" 35000 'city)
      ))
    (cons "UA-05"
      (list
        (city 'misto "Вінниця" 370000 'regional-capital)
        (city 'misto "Жмеринка" 35000 'city)
        (city 'misto "Могилів-Подільський" 30000 'city)
        (city 'misto "Хмільник" 27000 'city)
      ))
    (cons "UA-18"
      (list
        (city 'misto "Житомир" 265000 'regional-capital)
        (city 'misto "Бердичів" 75000 'city)
        (city 'misto "Коростень" 62000 'city)
        (city 'misto "Новоград-Волинський" 56000 'city)
      ))
    (cons "UA-32"
      (list
        (city 'misto "Біла Церква" 210000 'regional-capital)
        (city 'misto "Бровари" 110000 'city)
        (city 'misto "Бориспіль" 65000 'city)
        (city 'misto "Фастів" 45000 'city)
      ))
    (cons "UA-30"
      (list
        (city 'misto "Київ" 2950000 'national-capital)
        (city 'raion "Шевченківський" 220000 'city)
        (city 'raion "Печерський" 160000 'city)
        (city 'raion "Подільський" 200000 'city)
      ))
    (cons "UA-74"
      (list
        (city 'misto "Чернігів" 285000 'regional-capital)
        (city 'misto "Ніжин" 70000 'city)
        (city 'misto "Прилуки" 55000 'city)
        (city 'misto "Бахмач" 18000 'city)
      ))
    (cons "UA-59"
      (list
        (city 'misto "Суми" 265000 'regional-capital)
        (city 'misto "Конотоп" 88000 'city)
        (city 'misto "Шостка" 75000 'city)
        (city 'misto "Охтирка" 48000 'city)
      ))
    (cons "UA-53"
      (list
        (city 'misto "Полтава" 285000 'regional-capital)
        (city 'misto "Кременчук" 220000 'city)
        (city 'misto "Лубни" 45000 'city)
        (city 'misto "Миргород" 40000 'city)
      ))
    (cons "UA-71"
      (list
        (city 'misto "Черкаси" 275000 'regional-capital)
        (city 'misto "Умань" 85000 'city)
        (city 'misto "Сміла" 65000 'city)
        (city 'misto "Золотоноша" 28000 'city)
      ))
    (cons "UA-35"
      (list
        (city 'misto "Кропивницький" 220000 'regional-capital)
        (city 'misto "Олександрія" 80000 'city)
        (city 'misto "Світловодськ" 45000 'city)
        (city 'misto "Знам'янка" 22000 'city)
      ))
    (cons "UA-12"
      (list
        (city 'misto "Дніпро" 980000 'regional-capital)
        (city 'misto "Кривий Ріг" 610000 'city)
        (city 'misto "Кам'янське" 230000 'city)
        (city 'misto "Нікополь" 105000 'city)
      ))
    (cons "UA-63"
      (list
        (city 'misto "Харків" 1430000 'regional-capital)
        (city 'misto "Лозова" 60000 'city)
        (city 'misto "Ізюм" 55000 'city)
        (city 'misto "Куп'янськ" 30000 'city)
      ))
    (cons "UA-09"
      (list
        (city 'misto "Луганськ" 400000 'regional-capital)
        (city 'misto "Алчевськ" 105000 'city)
        (city 'misto "Сєвєродонецьк" 100000 'city)
        (city 'misto "Лисичанськ" 95000 'city)
      ))
    (cons "UA-14"
      (list
        (city 'misto "Донецьк" 900000 'regional-capital)
        (city 'misto "Маріуполь" 430000 'city)
        (city 'misto "Макіївка" 340000 'city)
        (city 'misto "Горлівка" 240000 'city)
      ))
    (cons "UA-51"
      (list
        (city 'misto "Одеса" 1010000 'regional-capital)
        (city 'misto "Ізмаїл" 72000 'city)
        (city 'misto "Чорноморськ" 58000 'city)
        (city 'misto "Білгород-Дністровський" 50000 'city)
      ))
    (cons "UA-48"
      (list
        (city 'misto "Миколаїв" 480000 'regional-capital)
        (city 'misto "Первомайськ" 65000 'city)
        (city 'misto "Южноукраїнськ" 40000 'city)
        (city 'misto "Вознесенськ" 35000 'city)
      ))
    (cons "UA-65"
      (list
        (city 'misto "Херсон" 285000 'regional-capital)
        (city 'misto "Нова Каховка" 45000 'city)
        (city 'misto "Каховка" 35000 'city)
        (city 'misto "Скадовськ" 18000 'city)
      ))
    (cons "UA-23"
      (list
        (city 'misto "Запоріжжя" 710000 'regional-capital)
        (city 'misto "Мелітополь" 150000 'city)
        (city 'misto "Бердянськ" 110000 'city)
        (city 'misto "Енергодар" 52000 'city)
      ))
    (cons "UA-43"
      (list
        (city 'misto "Сімферополь" 340000 'regional-capital)
        (city 'misto "Керч" 150000 'city)
        (city 'misto "Євпаторія" 110000 'city)
        (city 'misto "Феодосія" 70000 'city)
      ))
    (cons "UA-40"
      (list
        (city 'misto "Севастополь" 550000 'regional-capital)
        (city 'raion "Гагарінський" 150000 'city)
        (city 'raion "Нахімовський" 120000 'city)
        (city 'raion "Ленінський" 110000 'city)
      ))
  ))

(define ua-antiquity
  (list (cons 'default (list 'scythia 'scythian 'pagan 'tribe 'pleme "Scythians"))))
(define ua-medieval
  (list (cons 'default (list 'kyivan_rus 'ukrainian 'orthodox 'principality 'kniazivstvo "Kyivan Rus'"))
        (cons "UA-07" (list 'principality_of_galicia_volhynia 'ukrainian 'orthodox 'principality 'kniazivstvo "Principality of Galicia-Volhynia"))
        (cons "UA-56" (list 'principality_of_galicia_volhynia 'ukrainian 'orthodox 'principality 'kniazivstvo "Principality of Galicia-Volhynia"))
        (cons "UA-46" (list 'principality_of_galicia_volhynia 'ukrainian 'orthodox 'principality 'kniazivstvo "Principality of Galicia-Volhynia"))
        (cons "UA-21" (list 'principality_of_galicia_volhynia 'ukrainian 'orthodox 'principality 'kniazivstvo "Principality of Galicia-Volhynia"))
        (cons "UA-26" (list 'principality_of_galicia_volhynia 'ukrainian 'orthodox 'principality 'kniazivstvo "Principality of Galicia-Volhynia"))
        (cons "UA-61" (list 'principality_of_galicia_volhynia 'ukrainian 'orthodox 'principality 'kniazivstvo "Principality of Galicia-Volhynia"))
        (cons "UA-77" (list 'principality_of_galicia_volhynia 'ukrainian 'orthodox 'principality 'kniazivstvo "Principality of Galicia-Volhynia"))
        (cons "UA-43" (list 'crimean_khanate 'crimean_tatar 'muslim 'khanate 'khanate "Crimean Khanate"))
        (cons "UA-40" (list 'crimean_khanate 'crimean_tatar 'muslim 'khanate 'khanate "Crimean Khanate"))
  ))
(define ua-early
  (list (cons 'default (list 'cossack_hetmanate 'ukrainian 'orthodox 'hetmanate 'hetmanate "Cossack Hetmanate"))
        (cons "UA-07" (list 'habsburg_monarchy 'ukrainian 'orthodox 'kingdom 'korolivstvo "Kingdom of Galicia and Lodomeria"))
        (cons "UA-56" (list 'habsburg_monarchy 'ukrainian 'orthodox 'kingdom 'korolivstvo "Kingdom of Galicia and Lodomeria"))
        (cons "UA-46" (list 'habsburg_monarchy 'ukrainian 'orthodox 'kingdom 'korolivstvo "Kingdom of Galicia and Lodomeria"))
        (cons "UA-21" (list 'habsburg_monarchy 'ukrainian 'orthodox 'kingdom 'korolivstvo "Kingdom of Galicia and Lodomeria"))
        (cons "UA-26" (list 'habsburg_monarchy 'ukrainian 'orthodox 'kingdom 'korolivstvo "Kingdom of Galicia and Lodomeria"))
        (cons "UA-61" (list 'habsburg_monarchy 'ukrainian 'orthodox 'kingdom 'korolivstvo "Kingdom of Galicia and Lodomeria"))
        (cons "UA-77" (list 'habsburg_monarchy 'ukrainian 'orthodox 'kingdom 'korolivstvo "Kingdom of Galicia and Lodomeria"))
        (cons "UA-43" (list 'ottoman_empire 'crimean_tatar 'muslim 'khanate 'khanate "Crimean Khanate"))
        (cons "UA-40" (list 'ottoman_empire 'crimean_tatar 'muslim 'khanate 'khanate "Crimean Khanate"))
  ))
(define (ukrainian-history region-id pop)
  (region-history region-id pop ua-antiquity ua-medieval ua-early))


; --- Moldova ---
;;
;; Moldova keeps its three development regions as provinces -- Nord, Centru
;; and Sud -- so its shape reads like its neighbours'.  The 37 ADM1 units
;; become the province cities: every district seat, Bălți, Chișinău's sectors,
;; Gagauzia's towns and Transnistria's cities stay on the map as divisions.

(define md-provinces
  (list
    (list "MD-NORD" 'north_moldova "North Moldova" 961000 '(ro)
          "Moldova de Nord" '((de . "Nordmoldau") (fr . "Moldavie du Nord")))
    (list "MD-CENTRU" 'centre_moldova "Centre Moldova" 1337000 '(ro)
          "Moldova Centrală" '((de . "Zentralmoldau") (fr . "Moldavie centrale")))
    (list "MD-SUD" 'south_moldova "South Moldova" 1140000 '(ro)
          "Moldova de Sud" '((de . "Südmoldau") (fr . "Moldavie du Sud")))))

(define md-cities
  (list
    (cons "MD-NORD"
      (list
        (city 'municipiu "Bălți" 100000 'regional-capital)
        (city 'oras "Briceni" 9000 'city)
        (city 'oras "Ocnița" 7000 'city)
        (city 'oras "Edineț" 20000 'city)
        (city 'oras "Dondușeni" 6000 'city)
        (city 'oras "Drochia" 16000 'city)
        (city 'oras "Soroca" 22000 'city)
        (city 'oras "Rîșcani" 12000 'city)
        (city 'oras "Glodeni" 8000 'city)
        (city 'oras "Fălești" 12000 'city)
        (city 'oras "Sîngerei" 14000 'city)
        (city 'oras "Florești" 15000 'city)
        (city 'oras "Șoldănești" 5000 'city)
        (city 'oras "Rezina" 12000 'city)
        (city 'oras "Telenești" 9000 'city)
      ))
    (cons "MD-CENTRU"
      (list
        (city 'municipiu "Chișinău" 550000 'national-capital)
        (city 'sector "Buiucani" 110000 'city)
        (city 'sector "Botanica" 170000 'city)
        (city 'sector "Rîșcani" 150000 'city)
        (city 'municipiu "Ungheni" 35000 'city)
        (city 'oras "Călărași" 16000 'city)
        (city 'oras "Nisporeni" 10000 'city)
        (city 'oras "Orhei" 22000 'city)
        (city 'oras "Criuleni" 8000 'city)
        (city 'oras "Dubăsari" 25000 'city)
        (city 'oras "Strășeni" 20000 'city)
        (city 'oras "Ialoveni" 15000 'city)
        (city 'oras "Hîncești" 15000 'city)
        (city 'oras "Anenii Noi" 12000 'city)
      ))
    (cons "MD-SUD"
      (list
        (city 'municipiu "Cahul" 40000 'regional-capital)
        (city 'municipiu "Tiraspol" 135000 'city)
        (city 'municipiu "Bender" 90000 'city)
        (city 'municipiu "Comrat" 26000 'city)
        (city 'oras "Rîbnița" 48000 'city)
        (city 'oras "Slobozia" 20000 'city)
        (city 'oras "Ceadîr-Lunga" 16000 'city)
        (city 'oras "Vulcănești" 12000 'city)
        (city 'oras "Congaz" 11000 'city)
        (city 'oras "Dnestrovsc" 10000 'city)
        (city 'oras "Căușeni" 20000 'city)
        (city 'oras "Cimișlia" 16000 'city)
        (city 'oras "Taraclia" 13000 'city)
        (city 'oras "Basarabeasca" 12000 'city)
        (city 'oras "Leova" 9000 'city)
        (city 'oras "Ștefan Vodă" 8000 'city)
        (city 'oras "Cantemir" 6000 'city)
      ))))

(define md-antiquity
  (list (cons 'default (list 'dacia 'dacian 'pagan 'kingdom 'regat "Dacian Kingdom"))))
(define md-medieval
  (list (cons 'default (list 'principality_of_moldavia 'moldovan 'orthodox 'principality 'principat "Principality of Moldavia"))
  ))
(define md-early
  (list (cons 'default (list 'ottoman_empire 'moldovan 'orthodox 'principality 'principat "Principality of Moldavia"))
        (cons "MD-SUD" (list 'russian_empire 'moldovan 'orthodox 'guberniya 'guberniya "Bessarabia Governorate"))
  ))
(define (moldovan-history region-id pop)
  (region-history region-id pop md-antiquity md-medieval md-early))


;; --- Ireland and the United Kingdom ---
;;
;; Ireland's three NUTS 2021 level-2 regions and the 41 level-2 regions of
;; the United Kingdom, which come from NUTS 2016 because the 2021 release no
;; longer covers the United Kingdom.  England, Wales, Scotland and Northern
;; Ireland keep their own endonyms and the co-official Welsh, Gaelic and
;; Irish names; the history tables follow the same three eras as the rest of
;; the map.

(define ie-provinces
  (list
    (list "IE04" 'northern_and_western "Northern and Western" 900000 '(en ga)
          "Northern and Western"
          '(
            (ga . "An Réigiún Thuaidh agus Thiar") (de . "Norden und Westen")
            (fr . "Nord et Ouest")
          ))
    (list "IE05" 'southern "Southern" 1700000 '(en ga)
          "Southern"
          '((ga . "An Réigiún Theas") (de . "Süden") (fr . "Sud")))
    (list "IE06" 'eastern_and_midland "Eastern and Midland" 2600000 '(en ga)
          "Eastern and Midland"
          '(
            (ga . "An Réigiún Thoir agus Lár-Tíre") (de . "Osten und Midlands")
            (fr . "Est et Midlands")
          ))
  ))

(define ie-cities
  (list
    (cons "IE04"
      (list
        (city 'county "Galway" 85000 'regional-capital)
        (city 'county "Sligo" 20000 'city)
        (city 'county "Letterkenny" 20000 'city)
        (city 'county "Castlebar" 13000 'city)
      ))
    (cons "IE05"
      (list
        (city 'county "Cork" 225000 'regional-capital)
        (city 'county "Limerick" 100000 'city)
        (city 'county "Waterford" 60000 'city)
        (city 'county "Tralee" 26000 'city)
      ))
    (cons "IE06"
      (list
        (city 'county "Dublin" 590000 'national-capital)
        (city 'county "Drogheda" 44000 'city)
        (city 'county "Dundalk" 43000 'city)
        (city 'county "Athlone" 22000 'city)
      ))
  ))

(define ie-antiquity
  (list
    (cons 'default (list 'hibernia 'celtic 'pagan 'tribe 'tuath "Gaelic túatha"))
  ))
(define ie-medieval
  (list
    (cons 'default (list 'lordship_of_ireland 'irish 'catholic 'lordship 'lordship "Lordship of Ireland"))
  ))
(define ie-early
  (list
    (cons 'default (list 'united_kingdom 'irish 'catholic 'kingdom 'kingdom "United Kingdom of Great Britain and Ireland"))
  ))
(define (irish-history region-id pop)
  (region-history region-id pop ie-antiquity ie-medieval ie-early))

(define uk-provinces
  (list
    (list "UKC1" 'tees_valley_and_durham "Tees Valley and Durham" 1200000 '(en)
          "Tees Valley and Durham"
          '(
            (de . "Tees Valley und Durham") (fr . "Tees Valley et Durham")
          ))
    (list "UKC2" 'northumberland_and_tyne_and_wear "Northumberland and Tyne and Wear" 1450000 '(en)
          "Northumberland and Tyne and Wear"
          '(
            (de . "Northumberland und Tyne and Wear")
            (fr . "Northumberland et Tyne and Wear")
          ))
    (list "UKD1" 'cumbria "Cumbria" 500000 '(en)
          "Cumbria"
          '((de . "Cumbria") (fr . "Cumbria")))
    (list "UKD3" 'greater_manchester "Greater Manchester" 2870000 '(en)
          "Greater Manchester"
          '((de . "Greater Manchester") (fr . "Grand Manchester")))
    (list "UKD4" 'lancashire "Lancashire" 1520000 '(en)
          "Lancashire"
          '((de . "Lancashire") (fr . "Lancashire")))
    (list "UKD6" 'cheshire "Cheshire" 1060000 '(en)
          "Cheshire"
          '((de . "Cheshire") (fr . "Cheshire")))
    (list "UKD7" 'merseyside "Merseyside" 1420000 '(en)
          "Merseyside"
          '((de . "Merseyside") (fr . "Merseyside")))
    (list "UKE1" 'east_yorkshire_and_northern_lincolnshire "East Yorkshire and Northern Lincolnshire" 920000 '(en)
          "East Yorkshire and Northern Lincolnshire"
          '(
            (de . "East Yorkshire und North Lincolnshire")
            (fr . "Yorkshire de l'Est et Lincolnshire du Nord")
          ))
    (list "UKE2" 'north_yorkshire "North Yorkshire" 830000 '(en)
          "North Yorkshire"
          '((de . "North Yorkshire") (fr . "Yorkshire du Nord")))
    (list "UKE3" 'south_yorkshire "South Yorkshire" 1400000 '(en)
          "South Yorkshire"
          '((de . "South Yorkshire") (fr . "Yorkshire du Sud")))
    (list "UKE4" 'west_yorkshire "West Yorkshire" 2350000 '(en)
          "West Yorkshire"
          '((de . "West Yorkshire") (fr . "Yorkshire de l'Ouest")))
    (list "UKF1" 'derbyshire_and_nottinghamshire "Derbyshire and Nottinghamshire" 2200000 '(en)
          "Derbyshire and Nottinghamshire"
          '(
            (de . "Derbyshire und Nottinghamshire")
            (fr . "Derbyshire et Nottinghamshire")
          ))
    (list "UKF2" 'leicestershire_rutland_and_northamptonshire "Leicestershire, Rutland and Northamptonshire" 2000000 '(en)
          "Leicestershire, Rutland and Northamptonshire"
          '(
            (de . "Leicestershire, Rutland und Northamptonshire")
            (fr . "Leicestershire, Rutland et Northamptonshire")
          ))
    (list "UKF3" 'lincolnshire "Lincolnshire" 760000 '(en)
          "Lincolnshire"
          '((de . "Lincolnshire") (fr . "Lincolnshire")))
    (list "UKG1" 'herefordshire_worcestershire_and_warwickshire "Herefordshire, Worcestershire and Warwickshire" 1770000 '(en)
          "Herefordshire, Worcestershire and Warwickshire"
          '(
            (de . "Herefordshire, Worcestershire und Warwickshire")
            (fr . "Herefordshire, Worcestershire et Warwickshire")
          ))
    (list "UKG2" 'shropshire_and_staffordshire "Shropshire and Staffordshire" 1580000 '(en)
          "Shropshire and Staffordshire"
          '(
            (de . "Shropshire und Staffordshire")
            (fr . "Shropshire et Staffordshire")
          ))
    (list "UKG3" 'west_midlands "West Midlands" 2930000 '(en)
          "West Midlands"
          '((de . "West Midlands") (fr . "Midlands de l'Ouest")))
    (list "UKH1" 'east_anglia "East Anglia" 2530000 '(en)
          "East Anglia"
          '((de . "East Anglia") (fr . "Est-Anglie")))
    (list "UKH2" 'bedfordshire_and_hertfordshire "Bedfordshire and Hertfordshire" 1900000 '(en)
          "Bedfordshire and Hertfordshire"
          '(
            (de . "Bedfordshire und Hertfordshire")
            (fr . "Bedfordshire et Hertfordshire")
          ))
    (list "UKH3" 'essex "Essex" 1900000 '(en)
          "Essex"
          '((de . "Essex") (fr . "Essex")))
    (list "UKI3" 'inner_london_west "Inner London - West" 950000 '(en)
          "Inner London - West"
          '(
            (de . "Inner London (West)") (fr . "Londres intérieur (Ouest)")
          ))
    (list "UKI4" 'inner_london_east "Inner London - East" 1000000 '(en)
          "Inner London - East"
          '(
            (de . "Inner London (Ost)") (fr . "Londres intérieur (Est)")
          ))
    (list "UKI5" 'outer_london_east_and_north_east "Outer London - East and North East" 1050000 '(en)
          "Outer London - East and North East"
          '(
            (de . "Outer London (Ost und Nordost)")
            (fr . "Londres extérieur (Est et Nord-Est)")
          ))
    (list "UKI6" 'outer_london_south "Outer London - South" 970000 '(en)
          "Outer London - South"
          '(
            (de . "Outer London (Süd)") (fr . "Londres extérieur (Sud)")
          ))
    (list "UKI7" 'outer_london_west_and_north_west "Outer London - West and North West" 2600000 '(en)
          "Outer London - West and North West"
          '(
            (de . "Outer London (West und Nordwest)")
            (fr . "Londres extérieur (Ouest et Nord-Ouest)")
          ))
    (list "UKJ1" 'berkshire_buckinghamshire_and_oxfordshire "Berkshire, Buckinghamshire and Oxfordshire" 2200000 '(en)
          "Berkshire, Buckinghamshire and Oxfordshire"
          '(
            (de . "Berkshire, Buckinghamshire und Oxfordshire")
            (fr . "Berkshire, Buckinghamshire et Oxfordshire")
          ))
    (list "UKJ2" 'surrey_east_and_west_sussex "Surrey, East and West Sussex" 2900000 '(en)
          "Surrey, East and West Sussex"
          '(
            (de . "Surrey, East Sussex und West Sussex")
            (fr . "Surrey, Sussex de l'Est et de l'Ouest")
          ))
    (list "UKJ3" 'hampshire_and_isle_of_wight "Hampshire and Isle of Wight" 2000000 '(en)
          "Hampshire and Isle of Wight"
          '(
            (de . "Hampshire und Isle of Wight") (fr . "Hampshire et île de Wight")
          ))
    (list "UKJ4" 'kent "Kent" 1870000 '(en)
          "Kent"
          '((de . "Kent") (fr . "Kent")))
    (list "UKK1" 'gloucestershire_wiltshire_and_bristol "Gloucestershire, Wiltshire and Bristol/Bath area" 2700000 '(en)
          "Gloucestershire, Wiltshire and Bristol/Bath area"
          '(
            (de . "Gloucestershire, Wiltshire und Bristol/Bath")
            (fr . "Gloucestershire, Wiltshire et Bristol/Bath")
          ))
    (list "UKK2" 'dorset_and_somerset "Dorset and Somerset" 1600000 '(en)
          "Dorset and Somerset"
          '((de . "Dorset und Somerset") (fr . "Dorset et Somerset")))
    (list "UKK3" 'cornwall_and_isles_of_scilly "Cornwall and Isles of Scilly" 570000 '(en)
          "Cornwall and Isles of Scilly"
          '(
            (de . "Cornwall und Isles of Scilly")
            (fr . "Cornouailles et îles Scilly")
          ))
    (list "UKK4" 'devon "Devon" 1200000 '(en)
          "Devon"
          '((de . "Devon") (fr . "Devon")))
    (list "UKL1" 'west_wales_and_the_valleys "West Wales and The Valleys" 1900000 '(en cy)
          "West Wales and The Valleys"
          '(
            (cy . "Gorllewin Cymru a'r Cymoedd") (de . "Westwales und die Täler")
            (fr . "Pays de Galles occidental et les Vallées")
          ))
    (list "UKL2" 'east_wales "East Wales" 1250000 '(en cy)
          "East Wales"
          '(
            (cy . "Dwyrain Cymru") (de . "Ostwales")
            (fr . "Pays de Galles oriental")
          ))
    (list "UKM5" 'north_eastern_scotland "North Eastern Scotland" 1000000 '(en)
          "North Eastern Scotland"
          '((de . "Nordostschottland") (fr . "Écosse du Nord-Est")))
    (list "UKM6" 'highlands_and_islands "Highlands and Islands" 470000 '(en)
          "Highlands and Islands"
          '(
            (gd . "A' Ghàidhealtachd agus na h-Eileanan")
            (de . "Highlands and Islands") (fr . "Hautes-Terres et Îles")
          ))
    (list "UKM7" 'eastern_scotland "Eastern Scotland" 1350000 '(en)
          "Eastern Scotland"
          '((de . "Ostschottland") (fr . "Écosse de l'Est")))
    (list "UKM8" 'west_central_scotland "West Central Scotland" 1900000 '(en)
          "West Central Scotland"
          '(
            (de . "Westmittelschottland") (fr . "Écosse du Centre-Ouest")
          ))
    (list "UKM9" 'southern_scotland "Southern Scotland" 1150000 '(en)
          "Southern Scotland"
          '((de . "Südschottland") (fr . "Écosse du Sud")))
    (list "UKN0" 'northern_ireland "Northern Ireland" 1900000 '(en)
          "Northern Ireland"
          '(
            (ga . "Tuaisceart Éireann") (de . "Nordirland")
            (fr . "Irlande du Nord")
          ))
  ))

(define uk-cities
  (list
    (cons "UKC1"
      (list
        (city 'district "Middlesbrough" 148000 'regional-capital)
        (city 'district "Stockton-on-Tees" 84000 'city)
        (city 'district "Darlington" 108000 'city)
        (city 'district "Durham" 50000 'city)
      ))
    (cons "UKC2"
      (list
        (city 'district "Newcastle upon Tyne" 300000 'regional-capital)
        (city 'district "Sunderland" 275000 'city)
        (city 'district "Gateshead" 120000 'city)
        (city 'district "Blyth" 37000 'city)
      ))
    (cons "UKD1"
      (list
        (city 'district "Carlisle" 108000 'regional-capital)
        (city 'district "Barrow-in-Furness" 56000 'city)
        (city 'district "Kendal" 30000 'city)
        (city 'district "Whitehaven" 25000 'city)
      ))
    (cons "UKD3"
      (list
        (city 'district "Manchester" 552000 'regional-capital)
        (city 'district "Salford" 260000 'city)
        (city 'district "Bolton" 195000 'city)
        (city 'district "Stockport" 136000 'city)
      ))
    (cons "UKD4"
      (list
        (city 'district "Preston" 145000 'regional-capital)
        (city 'district "Blackpool" 141000 'city)
        (city 'district "Blackburn" 120000 'city)
        (city 'district "Burnley" 87000 'city)
      ))
    (cons "UKD6"
      (list
        (city 'district "Chester" 92000 'regional-capital)
        (city 'district "Warrington" 210000 'city)
        (city 'district "Crewe" 71000 'city)
        (city 'district "Macclesfield" 51000 'city)
      ))
    (cons "UKD7"
      (list
        (city 'district "Liverpool" 490000 'regional-capital)
        (city 'district "Birkenhead" 153000 'city)
        (city 'district "St Helens" 183000 'city)
        (city 'district "Bootle" 50000 'city)
      ))
    (cons "UKE1"
      (list
        (city 'district "Kingston upon Hull" 267000 'regional-capital)
        (city 'district "Grimsby" 86000 'city)
        (city 'district "Scunthorpe" 79000 'city)
        (city 'district "Bridlington" 34000 'city)
      ))
    (cons "UKE2"
      (list
        (city 'district "Northallerton" 17000 'regional-capital)
        (city 'district "York" 210000 'city)
        (city 'district "Harrogate" 75000 'city)
        (city 'district "Scarborough" 61000 'city)
      ))
    (cons "UKE3"
      (list
        (city 'district "Sheffield" 580000 'regional-capital)
        (city 'district "Doncaster" 110000 'city)
        (city 'district "Rotherham" 110000 'city)
        (city 'district "Barnsley" 96000 'city)
      ))
    (cons "UKE4"
      (list
        (city 'district "Leeds" 800000 'regional-capital)
        (city 'district "Bradford" 546000 'city)
        (city 'district "Huddersfield" 162000 'city)
        (city 'district "Wakefield" 96000 'city)
      ))
    (cons "UKF1"
      (list
        (city 'district "Nottingham" 320000 'regional-capital)
        (city 'district "Derby" 260000 'city)
        (city 'district "Chesterfield" 103000 'city)
        (city 'district "Mansfield" 107000 'city)
      ))
    (cons "UKF2"
      (list
        (city 'district "Leicester" 360000 'regional-capital)
        (city 'district "Northampton" 245000 'city)
        (city 'district "Loughborough" 66000 'city)
        (city 'district "Oakham" 11000 'city)
      ))
    (cons "UKF3"
      (list
        (city 'district "Lincoln" 104000 'regional-capital)
        (city 'district "Boston" 70000 'city)
        (city 'district "Grantham" 44000 'city)
        (city 'district "Skegness" 25000 'city)
      ))
    (cons "UKG1"
      (list
        (city 'district "Worcester" 100000 'regional-capital)
        (city 'district "Hereford" 61000 'city)
        (city 'district "Warwick" 32000 'city)
        (city 'district "Stratford-upon-Avon" 30000 'city)
      ))
    (cons "UKG2"
      (list
        (city 'district "Stafford" 71000 'regional-capital)
        (city 'district "Shrewsbury" 76000 'city)
        (city 'district "Stoke-on-Trent" 258000 'city)
        (city 'district "Telford" 162000 'city)
      ))
    (cons "UKG3"
      (list
        (city 'district "Birmingham" 1140000 'regional-capital)
        (city 'district "Coventry" 345000 'city)
        (city 'district "Wolverhampton" 263000 'city)
        (city 'district "Dudley" 313000 'city)
      ))
    (cons "UKH1"
      (list
        (city 'district "Cambridge" 145000 'regional-capital)
        (city 'district "Norwich" 200000 'city)
        (city 'district "Ipswich" 145000 'city)
        (city 'district "Peterborough" 200000 'city)
      ))
    (cons "UKH2"
      (list
        (city 'district "Bedford" 92000 'regional-capital)
        (city 'district "Luton" 225000 'city)
        (city 'district "Watford" 96000 'city)
        (city 'district "Stevenage" 89000 'city)
      ))
    (cons "UKH3"
      (list
        (city 'district "Chelmsford" 111000 'regional-capital)
        (city 'district "Colchester" 130000 'city)
        (city 'district "Basildon" 110000 'city)
        (city 'district "Southend-on-Sea" 180000 'city)
      ))
    (cons "UKI3"
      (list
        (city 'borough "City of Westminster" 200000 'national-capital)
        (city 'borough "Camden" 210000 'city)
        (city 'borough "Kensington and Chelsea" 143000 'city)
        (city 'borough "Hammersmith and Fulham" 183000 'city)
      ))
    (cons "UKI4"
      (list
        (city 'borough "Tower Hamlets" 310000 'regional-capital)
        (city 'borough "Hackney" 260000 'city)
        (city 'borough "Islington" 216000 'city)
        (city 'borough "Newham" 350000 'city)
      ))
    (cons "UKI5"
      (list
        (city 'borough "Redbridge" 300000 'regional-capital)
        (city 'borough "Barking and Dagenham" 218000 'city)
        (city 'borough "Havering" 260000 'city)
        (city 'borough "Waltham Forest" 278000 'city)
      ))
    (cons "UKI6"
      (list
        (city 'borough "Croydon" 390000 'regional-capital)
        (city 'borough "Bromley" 330000 'city)
        (city 'borough "Sutton" 210000 'city)
        (city 'borough "Kingston upon Thames" 170000 'city)
      ))
    (cons "UKI7"
      (list
        (city 'borough "Barnet" 390000 'regional-capital)
        (city 'borough "Ealing" 370000 'city)
        (city 'borough "Brent" 340000 'city)
        (city 'borough "Hounslow" 270000 'city)
      ))
    (cons "UKJ1"
      (list
        (city 'district "Oxford" 162000 'regional-capital)
        (city 'district "Reading" 175000 'city)
        (city 'district "Milton Keynes" 250000 'city)
        (city 'district "Slough" 160000 'city)
      ))
    (cons "UKJ2"
      (list
        (city 'district "Guildford" 143000 'regional-capital)
        (city 'district "Brighton" 290000 'city)
        (city 'district "Crawley" 118000 'city)
        (city 'district "Eastbourne" 100000 'city)
      ))
    (cons "UKJ3"
      (list
        (city 'district "Winchester" 45000 'regional-capital)
        (city 'district "Southampton" 253000 'city)
        (city 'district "Portsmouth" 215000 'city)
        (city 'district "Newport" 26000 'city)
      ))
    (cons "UKJ4"
      (list
        (city 'district "Maidstone" 170000 'regional-capital)
        (city 'district "Canterbury" 55000 'city)
        (city 'district "Dover" 31000 'city)
        (city 'district "Ashford" 140000 'city)
      ))
    (cons "UKK1"
      (list
        (city 'district "Bristol" 460000 'regional-capital)
        (city 'district "Gloucester" 132000 'city)
        (city 'district "Swindon" 220000 'city)
        (city 'district "Salisbury" 41000 'city)
      ))
    (cons "UKK2"
      (list
        (city 'district "Dorchester" 20000 'regional-capital)
        (city 'district "Bournemouth" 195000 'city)
        (city 'district "Taunton" 70000 'city)
        (city 'district "Yeovil" 45000 'city)
      ))
    (cons "UKK3"
      (list
        (city 'district "Truro" 19000 'regional-capital)
        (city 'district "Falmouth" 23000 'city)
        (city 'district "Penzance" 21000 'city)
        (city 'district "Hugh Town" 1000 'city)
      ))
    (cons "UKK4"
      (list
        (city 'district "Exeter" 130000 'regional-capital)
        (city 'district "Plymouth" 265000 'city)
        (city 'district "Torquay" 65000 'city)
        (city 'district "Barnstaple" 34000 'city)
      ))
    (cons "UKL1"
      (list
        (city 'county "Swansea" 246000 'regional-capital)
        (city 'county "Merthyr Tydfil" 60000 'city)
        (city 'county "Llanelli" 47000 'city)
        (city 'county "Aberystwyth" 16000 'city)
      ))
    (cons "UKL2"
      (list
        (city 'county "Cardiff" 360000 'regional-capital)
        (city 'county "Newport" 150000 'city)
        (city 'county "Wrexham" 65000 'city)
        (city 'county "Brecon" 8000 'city)
      ))
    (cons "UKM5"
      (list
        (city 'council-area "Aberdeen" 198000 'regional-capital)
        (city 'council-area "Dundee" 148000 'city)
        (city 'council-area "Peterhead" 19000 'city)
        (city 'council-area "Saint Andrews" 17000 'city)
      ))
    (cons "UKM6"
      (list
        (city 'council-area "Inverness" 47000 'regional-capital)
        (city 'council-area "Fort William" 10000 'city)
        (city 'council-area "Kirkwall" 9000 'city)
        (city 'council-area "Stornoway" 7000 'city)
      ))
    (cons "UKM7"
      (list
        (city 'council-area "Edinburgh" 500000 'regional-capital)
        (city 'council-area "Livingston" 56000 'city)
        (city 'council-area "Perth" 47000 'city)
        (city 'council-area "Falkirk" 35000 'city)
      ))
    (cons "UKM8"
      (list
        (city 'council-area "Glasgow" 630000 'regional-capital)
        (city 'council-area "Paisley" 77000 'city)
        (city 'council-area "East Kilbride" 75000 'city)
        (city 'council-area "Greenock" 44000 'city)
      ))
    (cons "UKM9"
      (list
        (city 'council-area "Dumfries" 33000 'regional-capital)
        (city 'council-area "Ayr" 46000 'city)
        (city 'council-area "Galashiels" 13000 'city)
        (city 'council-area "Stranraer" 10000 'city)
      ))
    (cons "UKN0"
      (list
        (city 'district "Belfast" 345000 'regional-capital)
        (city 'district "Lisburn" 120000 'city)
        (city 'district "Derry" 85000 'city)
        (city 'district "Newry" 27000 'city)
      ))
  ))

(define uk-antiquity
  (list
    (cons 'default (list 'rome 'latin 'roman-pagan 'province 'provincia "Britannia"))
    (cons "UKM5" (list 'caledonia 'celtic 'pagan 'tribe 'tribe "Caledonians"))
    (cons "UKM6" (list 'caledonia 'celtic 'pagan 'tribe 'tribe "Caledonians"))
    (cons "UKM7" (list 'caledonia 'celtic 'pagan 'tribe 'tribe "Caledonians"))
    (cons "UKM8" (list 'caledonia 'celtic 'pagan 'tribe 'tribe "Caledonians"))
    (cons "UKM9" (list 'caledonia 'celtic 'pagan 'tribe 'tribe "Caledonians"))
    (cons "UKL1" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Silurum"))
    (cons "UKL2" (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Silurum"))
    (cons "UKN0" (list 'hibernia 'celtic 'pagan 'tribe 'tuath "Gaelic túatha"))
  ))
(define uk-medieval
  (list
    (cons 'default (list 'kingdom_of_england 'english 'catholic 'kingdom 'kingdom "Kingdom of England"))
    (cons "UKM5" (list 'kingdom_of_scotland 'scottish 'catholic 'kingdom 'kingdom "Kingdom of Scotland"))
    (cons "UKM6" (list 'kingdom_of_scotland 'scottish 'catholic 'kingdom 'kingdom "Kingdom of Scotland"))
    (cons "UKM7" (list 'kingdom_of_scotland 'scottish 'catholic 'kingdom 'kingdom "Kingdom of Scotland"))
    (cons "UKM8" (list 'kingdom_of_scotland 'scottish 'catholic 'kingdom 'kingdom "Kingdom of Scotland"))
    (cons "UKM9" (list 'kingdom_of_scotland 'scottish 'catholic 'kingdom 'kingdom "Kingdom of Scotland"))
    (cons "UKL1" (list 'principality_of_wales 'welsh 'catholic 'principality 'principality "Principality of Wales"))
    (cons "UKL2" (list 'principality_of_wales 'welsh 'catholic 'principality 'principality "Principality of Wales"))
    (cons "UKN0" (list 'gaelic_ulster 'irish 'catholic 'lordship 'lordship "Gaelic Ulster"))
  ))
(define uk-early
  (list
    (cons 'default (list 'kingdom_of_great_britain 'english 'protestant 'kingdom 'kingdom "Kingdom of Great Britain"))
    (cons "UKM5" (list 'kingdom_of_great_britain 'scottish 'presbyterian 'kingdom 'kingdom "Kingdom of Great Britain"))
    (cons "UKM6" (list 'kingdom_of_great_britain 'scottish 'presbyterian 'kingdom 'kingdom "Kingdom of Great Britain"))
    (cons "UKM7" (list 'kingdom_of_great_britain 'scottish 'presbyterian 'kingdom 'kingdom "Kingdom of Great Britain"))
    (cons "UKM8" (list 'kingdom_of_great_britain 'scottish 'presbyterian 'kingdom 'kingdom "Kingdom of Great Britain"))
    (cons "UKM9" (list 'kingdom_of_great_britain 'scottish 'presbyterian 'kingdom 'kingdom "Kingdom of Great Britain"))
    (cons "UKL1" (list 'kingdom_of_great_britain 'welsh 'protestant 'kingdom 'kingdom "Kingdom of Great Britain"))
    (cons "UKL2" (list 'kingdom_of_great_britain 'welsh 'protestant 'kingdom 'kingdom "Kingdom of Great Britain"))
    (cons "UKN0" (list 'united_kingdom 'british 'protestant 'kingdom 'kingdom "United Kingdom of Great Britain and Ireland"))
  ))
(define (british-history region-id pop)
  (region-history region-id pop uk-antiquity uk-medieval uk-early))

;; --- Bosnia and Herzegovina, Kosovo and the microstates ---

(define (extra-divisions local-kind entries)
  "Municipality divisions from (name inhabitants role) triples."
  (map (lambda (entry)
         (match entry
           ((name inhabitants role)
            (city local-kind name inhabitants role))))
       entries))

(define (extra-history pop antiquity medieval early)
  (build-history pop antiquity medieval early))

;; --- helpers written into the generated map program ---
;; Helpers use keyword arguments (#:name style) so each map definition reads
;; as named fields instead of a long line of positional values; every helper
;; checks its keywords and reports the missing or unknown one.
(define helpers
  "; --- helpers available to the map program ---

;;; Helpers use keyword arguments (#:name style) so each map definition
;;; reads as named fields instead of a long line of positional values.
;;; Every helper checks its keywords and reports the missing or unknown one.

(define (keyword-args where args allowed)
  (let loop ((rest args) (options '()))
    (cond
      ((null? rest) options)
      ((or (not (pair? rest)) (null? (cdr rest)))
       (error \"keyword argument needs a value\" where rest))
      ((not (memq (car rest) allowed))
       (error \"unknown keyword argument\" where (car rest)))
      (else
       (loop (cddr rest) (cons (cons (car rest) (cadr rest)) options))))))

(define (required-keyword where options keyword)
  (let ((entry (assq keyword options)))
    (if entry (cdr entry) (error \"missing keyword argument\" where keyword))))

(define (optional-keyword options keyword default)
  (let ((entry (assq keyword options)))
    (if entry (cdr entry) default)))

(define (division-list . args)
  (let* ((options
          (keyword-args 'division-list args
                        '(#:kind #:local-kind #:name #:inhabitants #:role #:names)))
         (kind (required-keyword 'division-list options #:kind))
         (local-kind (optional-keyword options #:local-kind #f))
         (name (required-keyword 'division-list options #:name))
         (inhabitants (optional-keyword options #:inhabitants #f))
         (role (optional-keyword options #:role #f))
         (names (optional-keyword options #:names '())))
    `(division
       (kind ,kind)
       ,@(if local-kind `((local-kind ,local-kind)) '())
       (name ,name)
       ,@(if inhabitants `((inhabitants ,inhabitants)) '())
       ,@(if role `((role ,role)) '())
       ,@(if (null? names) '()
             `((names ,@(map (lambda (pair) `(,(car pair) ,(cdr pair)))
                             names)))))))

(define (era . args)
  (let* ((options
          (keyword-args 'era args
                        '(#:from #:to #:country #:culture #:religion
                          #:inhabitants #:division-kind #:local-kind #:name)))
         (from (required-keyword 'era options #:from))
         (to (required-keyword 'era options #:to))
         (country (required-keyword 'era options #:country))
         (culture (required-keyword 'era options #:culture))
         (religion (required-keyword 'era options #:religion))
         (inhabitants (required-keyword 'era options #:inhabitants))
         (division-kind (required-keyword 'era options #:division-kind))
         (local-kind (optional-keyword options #:local-kind #f))
         (name (required-keyword 'era options #:name)))
    `(era (years ,from ,to)
          (country ,country)
          (culture ,culture)
          (religion ,religion)
          (inhabitants ,inhabitants)
          (division
            (kind ,division-kind)
            ,@(if local-kind `((local-kind ,local-kind)) '())
            (name ,name)))))

(define (province-form . args)
  (let* ((options
          (keyword-args 'province-form args
                        '(#:key #:name #:kind #:own-languages #:names
                          #:data #:history #:polygons #:holes)))
         (key (required-keyword 'province-form options #:key))
         (name (required-keyword 'province-form options #:name))
         (kind (required-keyword 'province-form options #:kind))
         (own-languages (optional-keyword options #:own-languages '()))
         (names (optional-keyword options #:names '()))
         (data (optional-keyword options #:data '()))
         (history (optional-keyword options #:history '()))
         (polygons (required-keyword 'province-form options #:polygons))
         (holes (optional-keyword options #:holes '())))
    `(province ,key
       (name ,name)
       (kind ,kind)
       ,@(map (lambda (language) `(own-language ,language)) own-languages)
       ,@(if (null? names)
             '()
             `((names ,@(map (lambda (pair) `(,(car pair) ,(cdr pair)))
                             names))))
       ,@data
       ,@(if (null? history) '() `((history ,@history)))
       ,@(map (lambda (ring) `(polygon ,@ring)) polygons)
       ,@(map (lambda (ring) `(hole ,@ring)) holes))))

(define (link-form . args)
  (let* ((options (keyword-args 'link-form args '(#:left #:right)))
         (left (required-keyword 'link-form options #:left))
         (right (required-keyword 'link-form options #:right)))
    `(link ,left ,right)))
"
)

;;; --- the bundled GeoJSON and the generated map ---

(define tools-dir
  ;; The script may be started from any directory, so resolve the bundled data
  ;; and the generated map relative to this file.
  (let* ((script (car (command-line)))
         (dir (dirname script)))
    (canonicalize-path (if (string=? dir "") "." dir))))

(define nuts-file-name "nuts2-2021-level2.geojson")
(define nuts-path (string-append tools-dir "/" nuts-file-name))
(define uk-file-name "nuts2-2016-united-kingdom.geojson")
(define uk-path (string-append tools-dir "/" uk-file-name))
(define extra-file-name "extra-regions.geojson")
(define extra-path (string-append tools-dir "/" extra-file-name))
(define eastern-file-name "eastern-subregions.geojson")
(define eastern-path (string-append tools-dir "/" eastern-file-name))
(define out-path (string-append (dirname tools-dir) "/examples/demo/map.scm"))
(define out-name "examples/demo/map.scm")


;;; --- a small JSON reader ---
;;;
;;; The bundled GeoJSON is plain data, so the generator reads it with a compact
;;; RFC 8259 reader instead of pulling in a library: objects become association
;;; lists with symbol keys, arrays become lists and strings stay strings.

(define (json-parse text)
  (define len (string-length text))
  (define pos 0)

  (define (skip-space!)
    (let loop ()
      (when (and (< pos len)
                 (memv (string-ref text pos) '(#\space #\tab #\newline #\return)))
        (set! pos (+ pos 1))
        (loop))))

  (define (read-hex4)
    (let ((value (string->number (substring text pos (+ pos 4)) 16)))
      (set! pos (+ pos 4))
      value))

  (define (read-string)
    ;; Positioned at the opening quote; returns the decoded string.
    (set! pos (+ pos 1))
    (let loop ((chars '()))
      (let ((c (string-ref text pos)))
        (set! pos (+ pos 1))
        (cond
          ((char=? c #\") (list->string (reverse chars)))
          ((char=? c #\\)
           (let ((esc (string-ref text pos)))
             (set! pos (+ pos 1))
             (loop (cons (case esc
                           ((#\n) #\newline)
                           ((#\t) #\tab)
                           ((#\r) #\return)
                           ((#\b) (integer->char 8))
                           ((#\f) (integer->char 12))
                           ((#\u) (integer->char (read-hex4)))
                           (else esc))
                         chars))))
          (else (loop (cons c chars)))))))

  (define (read-number)
    (let ((start pos))
      (while (and (< pos len)
                  (let ((c (string-ref text pos)))
                    (or (char-numeric? c) (memv c '(#\- #\+ #\. #\e #\E)))))
        (set! pos (+ pos 1)))
      (string->number (substring text start pos))))

  (define (read-literal)
    (cond
      ((and (<= (+ pos 4) len) (string=? (substring text pos (+ pos 4)) "true"))
       (set! pos (+ pos 4))
       #t)
      ((and (<= (+ pos 5) len) (string=? (substring text pos (+ pos 5)) "false"))
       (set! pos (+ pos 5))
       #f)
      ((and (<= (+ pos 4) len) (string=? (substring text pos (+ pos 4)) "null"))
       (set! pos (+ pos 4))
       'null)
      (else (error "unexpected JSON token" (substring text pos (min len (+ pos 8)))))))

  (define (read-value)
    (skip-space!)
    (let ((c (string-ref text pos)))
      (cond
        ((char=? c #\{) (read-object))
        ((char=? c #\[) (read-array))
        ((char=? c #\") (read-string))
        ((or (char-numeric? c) (char=? c #\-)) (read-number))
        (else (read-literal)))))

  (define (read-object)
    (set! pos (+ pos 1))
    (skip-space!)
    (if (and (< pos len) (char=? (string-ref text pos) #\}))
        (begin (set! pos (+ pos 1)) '())
        (let loop ((pairs '()))
          (skip-space!)
          (let ((key (string->symbol (read-string))))
            (skip-space!)
            (unless (and (< pos len) (char=? (string-ref text pos) #\:))
              (error "expected ':' in JSON object" pos))
            (set! pos (+ pos 1))
            (let ((value (read-value)))
              (skip-space!)
              (cond
                ((and (< pos len) (char=? (string-ref text pos) #\,))
                 (set! pos (+ pos 1))
                 (loop (cons (cons key value) pairs)))
                ((and (< pos len) (char=? (string-ref text pos) #\}))
                 (set! pos (+ pos 1))
                 (reverse (cons (cons key value) pairs)))
                (else (error "expected ',' or '}' in JSON object" pos))))))))

  (define (read-array)
    (set! pos (+ pos 1))
    (skip-space!)
    (if (and (< pos len) (char=? (string-ref text pos) #\]))
        (begin (set! pos (+ pos 1)) '())
        (let loop ((items '()))
          (let ((value (read-value)))
            (skip-space!)
            (cond
              ((and (< pos len) (char=? (string-ref text pos) #\,))
               (set! pos (+ pos 1))
               (loop (cons value items)))
              ((and (< pos len) (char=? (string-ref text pos) #\]))
               (set! pos (+ pos 1))
               (reverse (cons value items)))
              (else (error "expected ',' or ']' in JSON array" pos)))))))

  (skip-space!)
  (let ((value (read-value)))
    (skip-space!)
    (unless (= pos len)
      (error "trailing data after JSON value" pos))
    value))


;;; --- projection and geometry ---

(define cos-standard-parallel
  (cos (* 52.15 (/ (acos -1) 180))))

(define (project lon lat)
  ;; Equirectangular projection at standard parallel 52.15 degrees with 255
  ;; units per degree of latitude, rounded to integer map units and shifted
  ;; for the wider canvas.
  (list (+ dx (inexact->exact (round (- (* (* lon 255) cos-standard-parallel) 107.174))))
        (+ dy (inexact->exact (round (- 13703.745 (* lat 255)))))))

(define (ring-area2 ring)
  ;; Twice the signed area of RING, in exact map units.
  (let loop ((rest ring) (area 0))
    (if (null? rest)
        area
        (let ((p0 (car rest))
              (p1 (if (null? (cdr rest)) (car ring) (cadr rest))))
          (loop (cdr rest)
                (+ area (- (* (car p0) (cadr p1)) (* (car p1) (cadr p0)))))))))

(define (dedup-points pts)
  ;; Drop consecutive equal points, keeping the first of each run.
  (let loop ((rest pts) (acc '()))
    (cond ((null? rest) (reverse acc))
          ((and (pair? acc) (equal? (car acc) (car rest))) (loop (cdr rest) acc))
          (else (loop (cdr rest) (cons (car rest) acc))))))

(define (drop-closing pts)
  ;; Drop a closing point that repeats the first one.
  (if (and (> (length pts) 1) (equal? (car pts) (car (reverse pts))))
      (drop-right pts 1)
      pts))

(define (clean-ring coords)
  ;; Project a GeoJSON linear ring, drop repeated points (including the closing
  ;; point) and reject rings that collapse to a point or a line.
  (let ((ring (drop-closing
               (dedup-points
                (drop-closing
                 (dedup-points
                  (map (lambda (coord) (project (car coord) (cadr coord)))
                       coords)))))))
    (if (or (< (length ring) 3) (= (ring-area2 ring) 0))
        #f
        ring)))

(define (feature-geometry feature)
  ;; Return the polygon rings and hole rings of a GeoJSON feature.
  (let* ((geometry (table-ref feature 'geometry 'feature))
         (type (table-ref geometry 'type 'geometry))
         (polygons (if (string=? type "Polygon")
                       (list (table-ref geometry 'coordinates 'geometry))
                       (table-ref geometry 'coordinates 'geometry))))
    (let loop ((rest polygons) (outers '()) (holes '()))
      (if (null? rest)
          (values (reverse outers) (reverse holes))
          (let* ((polygon (car rest))
                 (outer (clean-ring (car polygon))))
            (if (not outer)
                (loop (cdr rest) outers holes)
                (let ((clean-holes (filter-map clean-ring (cdr polygon))))
                  (loop (cdr rest)
                        (cons outer outers)
                        (append (reverse clean-holes) holes)))))))))

(define (point<? a b)
  (or (< (car a) (car b))
      (and (= (car a) (car b)) (< (cadr a) (cadr b)))))

(define (ring<? a b)
  ;; Lexicographic comparison of two rings as sequences of points.
  (cond ((and (null? a) (null? b)) #f)
        ((null? a) #t)
        ((null? b) #f)
        ((equal? (car a) (car b)) (ring<? (cdr a) (cdr b)))
        (else (point<? (car a) (car b)))))

(define (rotate-ring ring start)
  (append (list-tail ring start) (list-head ring start)))

(define (min-index ring)
  ;; Index of the first point that is smallest in map order.
  (let loop ((i 1) (best 0) (point (car ring)) (rest (cdr ring)))
    (cond ((null? rest) best)
          ((point<? (car rest) point) (loop (+ i 1) i (car rest) (cdr rest)))
          (else (loop (+ i 1) best point (cdr rest))))))

(define (cycle-key ring)
  ;; Canonical form of a ring: its smallest rotation in either direction, so an
  ;; enclave hole and the polygon that fills it have the same key.
  (let* ((reversed (reverse ring))
         (forward (rotate-ring ring (min-index ring)))
         (backward (rotate-ring reversed (min-index reversed))))
    (if (ring<? backward forward) backward forward)))

(define (feature-id feature)
  ;; A NUTS feature carries NUTS_ID; a supplementary country feature carries id.
  (let ((properties (table-ref feature 'properties 'feature)))
    (or (table-ref-or properties 'NUTS_ID #f)
        (table-ref-or properties 'id #f))))

(define (read-features)
  (append
   (table-ref (json-parse (call-with-input-file nuts-path get-string-all))
              'features 'geojson)
   (table-ref (json-parse (call-with-input-file uk-path get-string-all))
              'features 'geojson)
   (table-ref (json-parse (call-with-input-file extra-path get-string-all))
              'features 'geojson)
   (table-ref (json-parse (call-with-input-file eastern-path get-string-all))
              'features 'geojson)))


;;; --- water cut-outs ---
;;;
;;; The NUTS 2021 regions include inland water in the provinces around it: the
;;; IJsselmeer and the Markermeer belong to Flevoland, Friesland and
;;; Noord-Holland, and big lakes such as Vänern, Saimaa or Balaton sit inside a
;;; single region.  In real life there is water there, so the bundled lake
;;; outlines in tools/lakes-10m.geojson (Natural Earth 1:10m lakes) are cut out
;;; of the provinces: a "water" ring is subtracted from every province it
;;; crosses and an "island" ring (land inside a lake) is put back into the
;;; province it lies in.  Everything the lake rings do not touch keeps the NUTS
;;; outline exactly, and the sea zone underneath shows through the water.
;;;
;;; The clipping below works on exact rationals: the projected rings are
;;; integers, so split points and inside tests are exact, and two provinces cut
;;; by the same lake always get the same point where it crosses their shared
;;; border.

(define lakes-file-name "lakes-10m.geojson")
(define lakes-path (string-append tools-dir "/" lakes-file-name))

(define (read-water-rings)
  ;; Return (values water islets): the projected water rings to cut out of the
  ;; provinces, and the rings of land inside a lake to keep.
  (define features
    (table-ref (json-parse (call-with-input-file lakes-path get-string-all))
               'features 'lakes))
  (let loop ((rest features) (water '()) (islets '()))
    (if (null? rest)
        (values (reverse water) (reverse islets))
        (let* ((feature (car rest))
               (ring (clean-ring
                      (car (table-ref (table-ref feature 'geometry 'lakes)
                                      'coordinates 'lakes)))))
          (if (not ring)
              (loop (cdr rest) water islets)
              (if (string=? (table-ref (table-ref feature 'properties 'lakes)
                                       'role 'lakes)
                            "water")
                  (loop (cdr rest) (cons ring water) islets)
                  (loop (cdr rest) water (cons ring islets))))))))

(define (ring-bounds ring)
  ;; (min-x min-y max-x max-y) of a ring.
  (let loop ((rest (cdr ring))
             (min-x (car (car ring))) (min-y (cadr (car ring)))
             (max-x (car (car ring))) (max-y (cadr (car ring))))
    (if (null? rest)
        (list min-x min-y max-x max-y)
        (let ((x (car (car rest))) (y (cadr (car rest))))
          (loop (cdr rest) (min min-x x) (min min-y y) (max max-x x) (max max-y y))))))

(define (bounds-overlap? a b)
  (and (<= (first a) (third b)) (<= (first b) (third a))
       (<= (second a) (fourth b)) (<= (second b) (fourth a))))

(define (edge-bounds a b)
  (list (min (car a) (car b)) (min (cadr a) (cadr b))
        (max (car a) (car b)) (max (cadr a) (cadr b))))

(define (ring-edges ring)
  ;; The directed edges of RING as (from . to) pairs.
  (let loop ((rest ring) (edges '()))
    (if (null? rest)
        (reverse edges)
        (let ((next (if (null? (cdr rest)) (car ring) (cadr rest))))
          (loop (cdr rest) (cons (cons (car rest) next) edges))))))

(define (ring-contains? ring x y)
  ;; Even-odd test.  X and Y may be exact rationals, so the answer is exact.
  (let loop ((rest ring) (inside? #f))
    (if (null? rest)
        inside?
        (let* ((a (car rest))
               (b (if (null? (cdr rest)) (car ring) (cadr rest)))
               (x0 (car a)) (y0 (cadr a))
               (x1 (car b)) (y1 (cadr b)))
          (loop (cdr rest)
                (if (and (not (eq? (< y0 y) (< y1 y)))
                         (< x (+ x0 (/ (* (- x1 x0) (- y y0)) (- y1 y0)))))
                    (not inside?)
                    inside?))))))

(define (ring-positive ring)
  ;; RING oriented so that its signed area is positive.
  (if (< (ring-area2 ring) 0) (reverse ring) ring))

(define (cross ax ay bx by)
  (- (* ax by) (* ay bx)))

(define (segment-crossing p0 p1 q0 q1)
  ;; Where segment P0->P1 meets Q0->Q1, as a (t . u) parameter pair, or #f when
  ;; they are parallel or apart.  Exact rationals.
  (let* ((px (- (car p1) (car p0))) (py (- (cadr p1) (cadr p0)))
         (qx (- (car q1) (car q0))) (qy (- (cadr q1) (cadr q0)))
         (rx (- (car q0) (car p0))) (ry (- (cadr q0) (cadr p0)))
         (denom (cross px py qx qy)))
    (and (not (zero? denom))
         (let ((t (/ (cross rx ry qx qy) denom))
               (u (/ (cross rx ry px py) denom)))
           (and (<= 0 t 1) (<= 0 u 1) (cons t u))))))

(define (edge-parameter edge point)
  ;; Where POINT falls along EDGE, as an exact rational.  POINT must lie on the
  ;; line of the edge; the caller has checked that.
  (let* ((p0 (car edge)) (p1 (cdr edge))
         (dx (- (car p1) (car p0))) (dy (- (cadr p1) (cadr p0))))
    (/ (+ (* (- (car point) (car p0)) dx) (* (- (cadr point) (cadr p0)) dy))
       (+ (* dx dx) (* dy dy)))))

(define (collinear-overlap? p0 p1 q0 q1)
  ;; True when the two segments lie on one line and share more than a point.
  ;; A water outline can run along a province edge; the shared stretch is then
  ;; split at both segments' ends so it cancels out cleanly.
  (let* ((px (- (car p1) (car p0))) (py (- (cadr p1) (cadr p0))))
    (and (zero? (cross px py (- (car q0) (car p0)) (- (cadr q0) (cadr p0))))
         (zero? (cross px py (- (car q1) (car p0)) (- (cadr q1) (cadr p0))))
         (bounds-overlap? (edge-bounds p0 p1) (edge-bounds q0 q1)))))

(define (split-edge edge cuts)
  ;; Split EDGE at the parameters in CUTS, returning (from . to) sub-edges with
  ;; exact rational endpoints.
  (let* ((p0 (car edge)) (p1 (cdr edge))
         (dx (- (car p1) (car p0))) (dy (- (cadr p1) (cadr p0)))
         (params (delete-duplicates
                  (sort (cons 0 (cons 1 (filter (lambda (t) (< 0 t 1)) cuts))) <)))
         (points (map (lambda (t) (list (+ (car p0) (* t dx))
                                        (+ (cadr p0) (* t dy))))
                      params)))
    (map cons points (cdr points))))

(define (split-against edges other)
  ;; Split every edge of EDGES where it crosses an edge of OTHER, and at the
  ;; ends of any stretch the two share.
  (let* ((other-edges (ring-edges other))
         (other-boxes (map (lambda (edge) (edge-bounds (car edge) (cdr edge)))
                           other-edges)))
    (append-map
     (lambda (edge)
       (let ((box (edge-bounds (car edge) (cdr edge))))
         (split-edge
          edge
          (let loop ((rest other-edges) (boxes other-boxes) (cuts '()))
            (if (null? rest)
                cuts
                (if (not (bounds-overlap? box (car boxes)))
                    (loop (cdr rest) (cdr boxes) cuts)
                    (let* ((o (car rest))
                           (hit (segment-crossing (car edge) (cdr edge) (car o) (cdr o))))
                      (loop (cdr rest) (cdr boxes)
                            (cond
                             (hit (cons (car hit) cuts))
                             ((collinear-overlap? (car edge) (cdr edge) (car o) (cdr o))
                              (append (list (edge-parameter edge (car o))
                                            (edge-parameter edge (cdr o)))
                                      cuts))
                             (else cuts))))))))))
     edges)))

(define (midpoint edge)
  (let ((a (car edge)) (b (cdr edge)))
    (list (/ (+ (car a) (car b)) 2) (/ (+ (cadr a) (cadr b)) 2))))

(define (stitch-segments segments)
  ;; Join (from . to) segments into closed rings.  Where several kept segments
  ;; leave one vertex - a water outline can pass through a province corner -
  ;; the walk takes the sharpest left turn, which keeps the region on the left
  ;; of every edge and so never jumps between touching rings.
  (define outgoing (make-hash-table))
  (for-each (lambda (segment)
              (hash-set! outgoing (car segment)
                         (append (hash-ref outgoing (car segment) '())
                                 (list segment))))
            segments)
  (define (take-any point)
    ;; Remove and return one of the segments starting at POINT.
    (let ((here (hash-ref outgoing point '())))
      (and (pair? here)
           (begin
             (hash-set! outgoing point (cdr here))
             (car here)))))
  (define (take-turning point previous)
    ;; Remove and return the segment starting at POINT that turns furthest to
    ;; the left after arriving from PREVIOUS.
    (let ((here (hash-ref outgoing point '())))
      (if (null? here)
          #f
          (let* ((half-turn (acos -1))
                 (incoming (+ (atan (- (cadr point) (cadr previous))
                                    (- (car point) (car previous)))
                              half-turn))
                 (turn (lambda (segment)
                         (let* ((angle (atan (- (cadr (cdr segment)) (cadr point))
                                             (- (car (cdr segment)) (car point))))
                                (offset (- incoming angle))
                                (period (* 2 half-turn)))
                           (- offset (* period (floor (/ offset period)))))))
                 (best (fold (lambda (segment chosen)
                               (if (or (not chosen) (< (turn segment) (car chosen)))
                                   (cons (turn segment) segment)
                                   chosen))
                             #f
                             here)))
            (hash-set! outgoing point (delete (cdr best) here))
            (cdr best)))))
  (let loop ((rest segments) (rings '()))
    (if (null? rest)
        (reverse rings)
        (let* ((first (car rest))
               (start (car first)))
          (if (not (member first (hash-ref outgoing start '())))
              (loop (cdr rest) rings)
              (let walk ((segment (take-any start)) (path (list start)))
                (let ((point (cdr segment)))
                  (if (equal? point start)
                      (loop (cdr rest) (cons (reverse path) rings))
                      (let ((next (take-turning point (car segment))))
                        (if (not next)
                            (error "water cut left an open ring" point)
                            (walk next (cons point path))))))))))))

(define (round-ring ring)
  ;; Round an exact-rational ring to integer map units and drop it when fewer
  ;; than three distinct points or no area is left.
  (let* ((rounded (dedup-points
                   (map (lambda (point)
                          (list (inexact->exact (round (car point)))
                                (inexact->exact (round (cadr point)))))
                        ring)))
         (ring* (drop-closing rounded)))
    (if (or (< (length ring*) 3) (= (ring-area2 ring*) 0))
        #f
        ring*)))

(define (segment-key edge)
  ;; A segment's key, the same in either direction.
  (let ((from (car edge)) (to (cdr edge)))
    (if (or (< (car from) (car to))
            (and (= (car from) (car to)) (<= (cadr from) (cadr to))))
        (cons from to)
        (cons to from))))

(define (clip-ring ring water mode)
  ;; Clip RING against WATER: 'difference removes the water, 'intersection
  ;; keeps only what lies inside it.  Returns (values outers holes) as integer
  ;; rings, outer rings first.
  (define a (ring-positive ring))
  (define b (ring-positive water))
  (define a-edges (ring-edges a))
  (define b-edges (ring-edges b))
  (define a-parts (split-against a-edges b))
  (define b-parts (split-against b-edges a))
  (define difference? (eq? mode 'difference))
  ;; Stretches that both rings cover with the same segment are shared, not
  ;; crossed.  Both rings are wound the same way, so two shared segments that
  ;; run the same way have their interiors on the same side: the province is
  ;; inside the water there, and only an intersection keeps the stretch.  Two
  ;; that run opposite ways have their interiors on opposite sides: the
  ;; province edge survives a difference and is not part of an intersection.
  (define a-by-key (make-hash-table))
  (define b-by-key (make-hash-table))
  (for-each (lambda (part) (hash-set! a-by-key (segment-key part) part)) a-parts)
  (for-each (lambda (part) (hash-set! b-by-key (segment-key part) part)) b-parts)
  (define (finish rings)
    (let loop ((rest rings) (outers '()) (holes '()))
      (if (null? rest)
          (values (reverse outers) (reverse holes))
          (let ((rounded (round-ring (car rest))))
            (cond
             ((not rounded) (loop (cdr rest) outers holes))
             ((> (ring-area2 rounded) 0) (loop (cdr rest) (cons rounded outers) holes))
             (else (loop (cdr rest) outers (cons rounded holes))))))))
  (if (or (> (length a-parts) (length a-edges))
          (> (length b-parts) (length b-edges)))
      (finish
       (stitch-segments
        (append
         (filter-map
          (lambda (part)
            (let ((shared (hash-ref b-by-key (segment-key part) #f)))
              (if shared
                  (and (eq? (equal? (car part) (car shared)) (not difference?))
                       part)
                  (let ((mid (midpoint part)))
                    (and (eq? (ring-contains? b (car mid) (cadr mid))
                              (not difference?))
                         part)))))
          a-parts)
         (filter-map
          (lambda (part)
            ;; The water's arcs inside the province walk the other way round
            ;; for a difference, and keep their direction for an intersection.
            (and (not (hash-ref a-by-key (segment-key part) #f))
                 (ring-contains? a (car (midpoint part)) (cadr (midpoint part)))
                 (if difference? (cons (cdr part) (car part)) part)))
          b-parts))))
      ;; No crossings: one ring lies wholly inside the other, or they are apart.
      (let ((a-in-b (ring-contains? b (car (car a)) (cadr (car a))))
            (b-in-a (ring-contains? a (car (car b)) (cadr (car b)))))
        (cond
         (difference?
          (cond (a-in-b (finish '()))
                (b-in-a (finish (list a b)))
                (else (finish (list a)))))
         (else
          (cond (a-in-b (finish (list a)))
                (b-in-a (finish (list b)))
                (else (finish '()))))))))

(define (cut-water polygons holes water islets)
  ;; Cut the WATER rings out of a province's outer rings, put the ISLET rings
  ;; (land inside a lake) back, and keep only the dry part of its holes.
  ;; Returns (values polygons holes).
  (define (cut rings water-ring)
    (let ((box (ring-bounds water-ring)))
      (let loop ((rest rings) (outers '()) (cut-holes '()))
        (if (null? rest)
            (values (reverse outers) (reverse cut-holes))
            (if (not (bounds-overlap? (ring-bounds (car rest)) box))
                (loop (cdr rest) (cons (car rest) outers) cut-holes)
                (call-with-values
                    (lambda () (clip-ring (car rest) water-ring 'difference))
                  (lambda (out new-holes)
                    (loop (cdr rest)
                          (append (reverse out) outers)
                          (append (reverse new-holes) cut-holes)))))))))
  (define (islet-pieces islet rings)
    ;; The parts of the province that lie inside ISLET: land the lake outline
    ;; had left out of the water ring, so it is put back as land.
    (let ((box (ring-bounds islet)))
      (append-map
       (lambda (ring)
         (if (not (bounds-overlap? (ring-bounds ring) box))
             '()
             (call-with-values
                 (lambda () (clip-ring ring islet 'intersection))
               (lambda (out kept-holes) (append out kept-holes)))))
       rings)))
  (define (dry-holes)
    ;; A hole (an enclave, or a gap the NUTS outline leaves) that the water
    ;; swallows is dropped, and one the water crosses keeps only its dry part.
    (fold (lambda (water-ring holes)
            (append-map
             (lambda (hole)
               (if (not (bounds-overlap? (ring-bounds hole) (ring-bounds water-ring)))
                   (list hole)
                   (call-with-values
                       (lambda () (clip-ring hole water-ring 'difference))
                     (lambda (out kept-holes) (append out kept-holes)))))
             holes))
          holes
          water))
  (define (restored)
    ;; Intersections are taken with the province rings as they came from the
    ;; NUTS outline, because the water cut has already removed the lake.
    (fold (lambda (islet acc) (append acc (islet-pieces islet polygons)))
          '()
          islets))
  ;; Most water rings are nowhere near a given province: skip them on their
  ;; bounding boxes before any clipping work.
  (define province-box
    (let ((boxes (map ring-bounds polygons)))
      (list (apply min (map first boxes)) (apply min (map second boxes))
            (apply max (map third boxes)) (apply max (map fourth boxes)))))
  (let loop ((rest water) (outers polygons) (cut-holes '()))
    (if (null? rest)
        (values (append outers (restored)) (append (dry-holes) cut-holes))
        (if (not (bounds-overlap? province-box (ring-bounds (car rest))))
            (loop (cdr rest) outers cut-holes)
            (call-with-values
                (lambda () (cut outers (car rest)))
              (lambda (out new-holes)
                (loop (cdr rest) out (append cut-holes new-holes))))))))

;;; --- history builders ---

(define (rounded-population pop fraction)
  ;; A period's population as a multiple of a thousand, never below 1000.
  (let ((value (* pop fraction)))
    (if (< value 1000)
        1000
        (* (inexact->exact (round (/ value 1000.0))) 1000))))

(define (history-era from to pop fraction tuple)
  ;; One era from a (country culture religion kind local-kind name) tuple.
  (match tuple
    ((country culture religion kind local-kind name)
     (make-era #:from from #:to to #:country country #:culture culture
               #:religion religion
               #:inhabitants (rounded-population pop fraction)
               #:division (make-division #:kind kind #:local-kind local-kind
                                         #:name name)))))

(define (build-history pop antiquity medieval early)
  ;; The three dated eras of a province from the three polity tuples.
  (list (history-era -57 475 pop 0.005 antiquity)
        (history-era 476 1499 pop 0.02 medieval)
        (history-era 1500 1829 pop 0.10 early)))

(define (german-history nuts-id pop)
  (let* ((nuts-symbol (string->symbol nuts-id))
         (state (table-ref de-state nuts-id 'de-state))
         (is-roman (table-ref-or roman nuts-symbol (table-ref roman state 'roman)))
         (roman-era
          (if is-roman
              (make-era #:from -57 #:to 475
                        #:country 'rome #:culture 'latin #:religion 'roman-pagan
                        #:inhabitants (rounded-population pop 0.005)
                        #:division (make-division
                                    #:kind 'civitas #:local-kind 'civitas
                                    #:name (table-ref-or roman-names nuts-id
                                                         "Civitas Romanorum")))
              (make-era #:from -57 #:to 475
                        #:country 'free_germania #:culture 'germanic
                        #:religion 'germanic-pagan
                        #:inhabitants (rounded-population pop 0.005)
                        #:division (make-division
                                    #:kind 'tribe #:local-kind 'stamm
                                    #:name (table-ref-or
                                            tribe nuts-symbol
                                            (table-ref-or tribe state "Germans"))))))
         (history (table-ref-or history-by-region nuts-id
                                (table-ref history-by-state state 'history-by-state))))
    (list
     roman-era
     (match (table-ref history 'medieval 'history)
       ((country name kind local-kind religion culture)
        (make-era #:from 476 #:to 1499
                  #:country country #:culture culture #:religion religion
                  #:inhabitants (rounded-population pop 0.02)
                  #:division (make-division #:kind kind #:local-kind local-kind
                                            #:name name))))
     (match (table-ref history 'early 'history)
       ((country name kind local-kind religion culture)
        (make-era #:from 1500 #:to 1829
                  #:country country #:culture culture #:religion religion
                  #:inhabitants (rounded-population pop 0.10)
                  #:division (make-division #:kind kind #:local-kind local-kind
                                            #:name name)))))))

(define (danish-history region pop)
  ;; Tribe names for antiquity and county names for the early-modern period.
  (define tribe-by-region
    '(("DK01" . "Danes")
      ("DK02" . "Danes")
      ("DK03" . "Jutes and Angles")
      ("DK04" . "Jutes")
      ("DK05" . "Jutes")))
  (define county-by-region
    '(("DK01" . "Copenhagen County")
      ("DK02" . "Roskilde County")
      ("DK03" . "Vejle County")
      ("DK04" . "Viborg County")
      ("DK05" . "Aalborg County")))
  (list
   (make-era #:from -57 #:to 475
             #:country 'denmark #:culture 'danish #:religion 'norse-pagan
             #:inhabitants (rounded-population pop 0.005)
             #:division (make-division
                         #:kind 'tribe #:local-kind 'stamme
                         #:name (table-ref tribe-by-region region 'tribe-by-region)))
   (make-era #:from 476 #:to 1499
             #:country 'denmark #:culture 'danish #:religion 'catholic
             #:inhabitants (rounded-population pop 0.02)
             #:division (make-division
                         #:kind 'kingdom #:local-kind 'kongerige
                         #:name "Kingdom of Denmark"))
   (make-era #:from 1500 #:to 1829
             #:country 'denmark_norway #:culture 'danish #:religion 'lutheran
             #:inhabitants (rounded-population pop 0.08)
             #:division (make-division
                         #:kind 'county #:local-kind 'amt
                         #:name (table-ref county-by-region region 'county-by-region)))))

(define (luxembourg-history pop)
  (list
   (make-era #:from -57 #:to 475
             #:country 'rome #:culture 'latin #:religion 'roman-pagan
             #:inhabitants (rounded-population pop 0.005)
             #:division (make-division #:kind 'civitas #:local-kind 'civitas
                                       #:name "Civitas Treverorum"))
   (make-era #:from 476 #:to 1499
             #:country 'county_of_luxembourg #:culture 'luxembourgish
             #:religion 'catholic
             #:inhabitants (rounded-population pop 0.02)
             #:division (make-division #:kind 'county #:local-kind 'county
                                       #:name "County of Luxembourg"))
   (make-era #:from 1500 #:to 1829
             #:country 'habsburg_netherlands #:culture 'luxembourgish
             #:religion 'catholic
             #:inhabitants (rounded-population pop 0.10)
             #:division (make-division #:kind 'duchy #:local-kind 'duchy
                                       #:name "Duchy of Luxembourg"))))

(define (polish-history region pop)
  (match (list (table-ref pl-medieval region 'pl-medieval)
               (table-ref pl-early region 'pl-early))
    (((med-country med-name med-kind med-local med-religion med-culture)
      (early-country early-name early-kind early-local early-religion early-culture))
     (list
      (make-era #:from -57 #:to 475
                #:country 'barbaricum #:culture 'germanic #:religion 'germanic-pagan
                #:inhabitants (rounded-population pop 0.005)
                #:division (make-division
                            #:kind 'tribe #:local-kind 'plemie
                            #:name (table-ref pl-tribes region 'pl-tribes)))
      (make-era #:from 476 #:to 1499
                #:country med-country #:culture med-culture #:religion med-religion
                #:inhabitants (rounded-population pop 0.02)
                #:division (make-division #:kind med-kind #:local-kind med-local
                                          #:name med-name))
      (make-era #:from 1500 #:to 1829
                #:country early-country #:culture early-culture
                #:religion early-religion
                #:inhabitants (rounded-population pop 0.10)
                #:division (make-division #:kind early-kind #:local-kind early-local
                                          #:name early-name))))))


;;; --- metadata for all land provinces ---

(define* (country-provinces table cities history
                            #:key country culture religion (code 'nuts))
  ;; The provinces of one country from its region table: the English name is
  ;; the default, the endonym is listed for the region's own languages and the
  ;; rest of the names are co-official endonyms and exonyms.  With
  ;; #:code 'iso3166 the first column is an ISO 3166-2 code for a non-NUTS
  ;; region and with #:code 'development a development-region id; both are
  ;; emitted as properties instead of a NUTS 2021 code.
  (map (lambda (row)
         (match row
           ((region key english population own-languages endonym exonyms)
            (make-province
             #:key key
             #:nuts (if (eq? code 'nuts) region #f)
             #:region (if (eq? code 'nuts) #f region)
             #:region-property (case code
                                 ((iso3166) "iso3166")
                                 ((development) "development-region")
                                 (else "iso3166"))
             #:name english
             #:kind 'land
             #:own-languages own-languages
             #:names (cons (cons (car own-languages) endonym) exonyms)
             #:country country
             #:culture culture
             #:religion religion
             #:inhabitants population
             #:divisions (table-ref cities region 'cities)
             #:history (history region population)))))
       table))

;;; --- terrain traits ---
;;;
;;; Every province carries at least one terrain trait, dominant first: the land
;;; lies mountainous, hilly, marshy or plain, or the sea is rough, calm, shallow
;;; or tidal.  Terrain mode colours a province by its first trait, so the order
;;; is the meaning: mountain ranges before their valleys, plains before their
;;; marshes, the open sea before its tide.  The table is hand-written for the
;;; demo map; a province missing from it stops the generator.

(define demo-traits
  '(
    (atlantic_sea rough deep)
    (celtic_sea rough shallow tidal)
    (bay_of_biscay rough deep)
    (irish_sea rough shallow tidal)
    (north_channel rough deep tidal)
    (st_georges_channel rough tidal)
    (english_channel rough shallow tidal)
    (norwegian_sea rough deep icy)
    (north_sea rough shallow tidal)
    (wadden_sea calm shallow tidal)
    (skagerrak rough deep tidal)
    (kattegat calm shallow tidal)
    (kiel_canal calm shallow)
    (baltic_sea calm shallow icy)
    (gulf_of_bothnia calm shallow icy)
    (gulf_of_finland calm shallow icy)
    (gulf_of_riga calm shallow icy)
    (barents_sea rough deep icy)
    (white_sea calm icy shallow)
    (ligurian_sea calm deep)
    (tyrrhenian_sea calm deep)
    (adriatic_sea calm shallow)
    (ionian_sea calm deep)
    (mediterranean_sea calm deep)
    (alboran_sea calm deep)
    (aegean_sea calm reefs)
    (sea_of_azov calm shallow icy)
    (black_sea calm deep icy)
    (groningen marsh plain)
    (friesland marsh plain)
    (drenthe plain forest)
    (overijssel plain forest)
    (flevoland plain marsh)
    (gelderland forest hilly)
    (utrecht plain)
    (noord_holland plain marsh)
    (zuid_holland plain marsh)
    (zeeland marsh island)
    (noord_brabant plain forest)
    (limburg hilly valley)
    (antwerpen plain)
    (limburg_be plain forest)
    (oost_vlaanderen plain valley)
    (vlaams_brabant hilly forest)
    (west_vlaanderen marsh plain)
    (brabant_wallon hilly forest)
    (hainaut plain valley)
    (liege hilly valley)
    (luxembourg_be hilly forest)
    (namur hilly valley forest)
    (brussels plain)
    (luxembourg hilly forest)
    (hovedstaden plain)
    (sjaelland plain island)
    (syddanmark marsh plain island)
    (midtjylland plain hilly forest)
    (nordjylland plain marsh)
    (weser_ems marsh plain)
    (schleswig_holstein marsh plain)
    (hamburg plain valley)
    (lueneburg plain forest)
    (hanover plain hilly)
    (brunswick plain hilly forest)
    (bremen marsh plain valley)
    (mecklenburg_vorpommern plain marsh island)
    (brandenburg plain forest)
    (berlin plain valley)
    (saxony_anhalt plain valley)
    (leipzig plain)
    (dresden hilly valley)
    (chemnitz hilly forest)
    (thuringia hilly forest)
    (duesseldorf plain valley)
    (cologne plain valley)
    (arnsberg hilly forest)
    (muenster plain)
    (detmold hilly forest)
    (kassel hilly forest)
    (giessen hilly forest)
    (darmstadt plain hilly)
    (rhenish_hesse_palatinate hilly valley forest)
    (koblenz hilly valley forest)
    (trier hilly valley forest)
    (saarland hilly forest)
    (karlsruhe plain valley)
    (stuttgart hilly valley)
    (freiburg mountainous hilly forest)
    (tuebingen hilly forest)
    (swabia hilly forest)
    (middle_franconia hilly)
    (lower_franconia hilly valley)
    (upper_franconia hilly forest)
    (upper_palatinate hilly forest)
    (lower_bavaria plain valley)
    (upper_bavaria mountainous valley)
    (west_pomerania plain marsh island)
    (lubusz plain forest)
    (greater_poland plain)
    (kuyavia_pomerania plain valley)
    (pomerania plain marsh island)
    (warmia_masuria plain marsh)
    (podlasie plain marsh forest)
    (warsaw_capital plain valley)
    (mazovia plain valley)
    (lodz plain)
    (lublin plain hilly)
    (lower_silesia plain mountainous valley)
    (opole plain valley)
    (silesia hilly plain)
    (lesser_poland mountainous hilly valley)
    (holy_cross hilly forest)
    (subcarpathia mountainous hilly forest)
    (ile_de_france plain valley)
    (centre_val_de_loire plain valley)
    (bourgogne hilly valley)
    (franche_comte hilly forest)
    (basse_normandie hilly plain)
    (haute_normandie plain valley hilly)
    (nord_pas_de_calais plain marsh)
    (picardie plain)
    (alsace plain valley forest)
    (champagne_ardenne plain forest)
    (lorraine hilly valley forest)
    (pays_de_la_loire plain valley marsh)
    (brittany hilly island marsh)
    (aquitaine plain forest valley)
    (limousin hilly plateau forest)
    (poitou_charentes plain marsh)
    (languedoc_roussillon plain hilly)
    (midi_pyrenees mountainous hilly forest)
    (auvergne mountainous volcanic valley)
    (rhone_alpes mountainous valley)
    (provence_alpes_cote_d_azur mountainous hilly island)
    (corse mountainous island forest)
    (region_lemanique mountainous valley)
    (espace_mittelland hilly plain valley)
    (nordwestschweiz hilly valley)
    (zurich hilly plateau)
    (ostschweiz mountainous hilly)
    (zentralschweiz mountainous valley)
    (ticino mountainous valley forest)
    (burgenland plain marsh)
    (niederosterreich plain valley hilly)
    (wien plain valley)
    (karnten mountainous valley forest)
    (steiermark mountainous hilly forest)
    (oberosterreich plain valley hilly)
    (salzburg mountainous valley)
    (tirol mountainous valley forest)
    (vorarlberg mountainous valley)
    (praha hilly valley)
    (stredni_cechy plain valley hilly)
    (jihozapad hilly forest)
    (severozapad mountainous hilly forest)
    (severovychod mountainous hilly forest)
    (jihovychod hilly plain)
    (stredni_morava hilly valley)
    (moravskoslezsko mountainous hilly forest)
    (bratislava_region plain valley hilly)
    (zapadne_slovensko plain valley)
    (stredne_slovensko mountainous valley forest)
    (vychodne_slovensko mountainous hilly forest)
    (budapest hilly valley)
    (pest plain valley)
    (kozep_dunantul hilly forest plain)
    (nyugat_dunantul plain forest hilly)
    (del_dunantul plain hilly)
    (eszak_magyarorszag mountainous hilly forest)
    (eszak_alfold plain steppe)
    (del_alfold plain steppe)
    (vzhodna_slovenija hilly valley forest)
    (zahodna_slovenija mountainous valley forest)
    (grad_zagreb plain valley)
    (sjeverna_hrvatska hilly valley)
    (panonska_hrvatska plain forest valley)
    (jadranska_hrvatska island mountainous hilly)
    (piemonte mountainous valley plain)
    (valle_d_aosta mountainous valley forest)
    (liguria hilly mountainous)
    (lombardia plain valley mountainous)
    (bolzano mountainous valley forest)
    (trento mountainous valley forest)
    (veneto plain valley marsh mountainous)
    (friuli_venezia_giulia plain mountainous hilly)
    (emilia_romagna plain valley hilly)
    (toscana hilly forest island)
    (umbria hilly valley forest)
    (marche hilly mountainous)
    (lazio hilly plain volcanic island)
    (abruzzo mountainous hilly forest)
    (molise hilly mountainous)
    (campania hilly plain volcanic island)
    (puglia plain hilly)
    (basilicata hilly mountainous)
    (calabria mountainous hilly forest)
    (sicilia island hilly volcanic plain)
    (sardegna island hilly mountainous forest)
    (galicia hilly forest valley)
    (asturias mountainous hilly)
    (cantabria mountainous hilly)
    (pais_vasco hilly mountainous)
    (navarra mountainous hilly valley)
    (la_rioja valley hilly)
    (aragon mountainous valley steppe)
    (madrid hilly plain)
    (castilla_y_leon plain plateau)
    (castilla_la_mancha plain plateau)
    (extremadura hilly plain forest)
    (cataluna hilly mountainous plain valley)
    (comunitat_valenciana plain hilly marsh)
    (illes_balears island hilly plain)
    (andalucia plain valley mountainous)
    (region_de_murcia hilly plain steppe)
    (norte hilly mountainous valley forest)
    (centro hilly mountainous forest)
    (lisboa plain hilly)
    (alentejo plain plateau)
    (algarve hilly plain)
    (stockholm hilly forest island)
    (ostra_mellansverige plain forest hilly)
    (smaland_med_oarna forest hilly island)
    (sydsverige plain forest)
    (vastsverige hilly forest island)
    (norra_mellansverige mountainous forest hilly)
    (mellersta_norrland forest mountainous hilly)
    (ovre_norrland mountainous forest tundra)
    (oslo_og_viken hilly forest valley)
    (innlandet mountainous valley forest)
    (agder hilly forest island)
    (vestlandet mountainous valley forest)
    (trondelag hilly mountainous forest valley)
    (nord_norge mountainous tundra island)
    (helsinki_uusimaa plain forest island)
    (lansi_suomi forest marsh plain)
    (etela_suomi forest marsh island)
    (pohjois_ja_ita_suomi forest marsh tundra)
    (northern_albania mountainous valley forest)
    (central_albania plain hilly valley)
    (southern_albania mountainous hilly valley)
    (northwest_bulgaria plain valley hilly)
    (north_central_bulgaria plain valley)
    (northeast_bulgaria plain steppe)
    (southeast_bulgaria hilly plain forest)
    (southwest_bulgaria mountainous valley forest)
    (south_central_bulgaria mountainous plain valley)
    (attica hilly plain mountainous island)
    (north_aegean island hilly)
    (south_aegean island hilly volcanic)
    (crete island mountainous hilly)
    (eastern_macedonia_and_thrace plain mountainous hilly)
    (central_macedonia plain hilly mountainous)
    (western_macedonia mountainous hilly forest)
    (epirus mountainous valley forest)
    (thessaly plain valley mountainous)
    (ionian_islands island hilly forest)
    (western_greece mountainous valley hilly)
    (central_greece mountainous plain hilly)
    (peloponnese mountainous hilly plain)
    (liechtenstein mountainous valley)
    (malta island plain)
    (montenegro mountainous valley forest)
    (north_macedonia mountainous valley forest)
    (northwest_romania hilly mountainous valley)
    (centre_romania mountainous valley forest)
    (northeast_romania hilly plain forest valley)
    (southeast_romania plain valley marsh)
    (south_muntenia plain valley)
    (bucharest_ilfov plain valley)
    (southwest_oltenia plain hilly valley)
    (west_romania plain hilly valley)
    (belgrade plain valley)
    (vojvodina plain valley steppe)
    (sumadija_and_western_serbia hilly mountainous forest valley)
    (southern_and_eastern_serbia mountainous valley forest)
    (volyn plain forest marsh)
    (rivne plain forest marsh)
    (lviv hilly forest plain)
    (zakarpattia mountainous valley forest)
    (ivano_frankivsk mountainous forest valley)
    (ternopil plain hilly)
    (chernivtsi hilly forest valley)
    (khmelnytskyi plain hilly)
    (vinnytsia plain hilly)
    (zhytomyr plain forest marsh)
    (kyiv_oblast plain forest valley)
    (kyiv hilly valley)
    (chernihiv plain forest marsh)
    (sumy plain forest steppe)
    (poltava plain steppe valley)
    (cherkasy plain hilly valley)
    (kirovohrad plain steppe)
    (dnipropetrovsk plain steppe valley)
    (kharkiv plain hilly steppe)
    (luhansk steppe hilly)
    (donetsk steppe hilly)
    (odesa plain steppe)
    (mykolaiv plain steppe valley)
    (kherson plain steppe)
    (zaporizhzhia plain steppe)
    (crimea mountainous steppe island)
    (sevastopol hilly mountainous island)
    (north_moldova hilly plain valley)
    (centre_moldova hilly plain forest valley)
    (south_moldova plain steppe valley)
    (northern_and_western hilly mountainous marsh island)
    (southern hilly mountainous valley plain)
    (eastern_and_midland plain hilly)
    (tees_valley_and_durham hilly plain valley)
    (northumberland_and_tyne_and_wear hilly mountainous plain)
    (cumbria mountainous hilly valley forest)
    (greater_manchester plain hilly)
    (lancashire plain hilly)
    (cheshire plain)
    (merseyside plain island)
    (east_yorkshire_and_northern_lincolnshire plain marsh)
    (north_yorkshire mountainous hilly valley plain)
    (south_yorkshire hilly plain)
    (west_yorkshire hilly plain)
    (derbyshire_and_nottinghamshire hilly plain valley)
    (leicestershire_rutland_and_northamptonshire plain hilly)
    (lincolnshire plain marsh)
    (herefordshire_worcestershire_and_warwickshire plain hilly valley)
    (shropshire_and_staffordshire hilly plain)
    (west_midlands plain)
    (east_anglia plain marsh)
    (bedfordshire_and_hertfordshire plain hilly)
    (essex plain marsh)
    (inner_london_west plain valley)
    (inner_london_east plain valley)
    (outer_london_east_and_north_east plain hilly)
    (outer_london_south hilly plain)
    (outer_london_west_and_north_west plain valley)
    (berkshire_buckinghamshire_and_oxfordshire plain hilly valley)
    (surrey_east_and_west_sussex hilly plain forest)
    (hampshire_and_isle_of_wight hilly plain island)
    (kent hilly plain marsh)
    (gloucestershire_wiltshire_and_bristol hilly plain valley)
    (dorset_and_somerset hilly plain marsh)
    (cornwall_and_isles_of_scilly hilly island forest)
    (devon hilly mountainous forest)
    (west_wales_and_the_valleys mountainous hilly valley forest island)
    (east_wales hilly mountainous valley)
    (north_eastern_scotland mountainous hilly valley)
    (highlands_and_islands mountainous island forest valley)
    (eastern_scotland hilly valley plain forest)
    (west_central_scotland hilly valley plain)
    (southern_scotland hilly forest valley)
    (northern_ireland hilly plain valley)
    (andorra mountainous valley forest)
    (bosnia_and_herzegovina mountainous valley forest)
    (kosovo mountainous valley)
    (monaco hilly)
    (san_marino hilly mountainous)
    (vatican_city plain)
  ))

(define (traits-of key)
  "The terrain traits of the province with KEY, dominant first."
  (let ((entry (assq key demo-traits)))
    (if entry
        (cdr entry)
        (error "province has no terrain trait in demo-traits" key))))

(define (attach-traits provinces)
  "Give every province its terrain traits, refusing one that has none."
  (map (lambda (meta)
         (let ((traits (traits-of (ref meta 'key))))
           (unless (pair? traits)
             (error "province has an empty terrain trait list" (ref meta 'key)))
           (set meta 'traits traits)))
       provinces))

(define (build-metadata)
  (append
   ;; Keep the 0.7.0 order for the Dutch and Belgian provinces so the existing
   ;; starting story and tick order stay intact.
   nl-be-provinces
   ;; Luxembourg, then Denmark, then Germany.  Putting the small neighbours
   ;; before Germany lets frontier expansion reach them without waiting for
   ;; all of Germany.
   (list
    (make-province
     #:key 'luxembourg
     #:nuts "LU00"
     #:name "Luxembourg"
     #:kind 'land
     #:own-languages '(lb fr de)
     #:names '((lb . "Lëtzebuerg") (fr . "Luxembourg") (de . "Luxemburg")
               (nl . "Luxemburg") (da . "Luxembourg"))
     #:country 'luxembourg
     #:culture 'luxembourgish
     #:religion 'secular
     #:inhabitants 660000
     #:divisions (table-ref lu-cities "LU00" 'lu-cities)
     #:history (luxembourg-history 660000)))
   (map (lambda (info)
          (match info
            ((nuts-id key en da de nl fr pop)
             (make-province
              #:key key
              #:nuts nuts-id
              #:name en
              #:kind 'land
              #:own-languages '(da)
              #:names `((da . ,da) (de . ,de) (nl . ,nl) (fr . ,fr))
              #:country 'denmark
              #:culture 'danish
              #:religion 'secular
              #:inhabitants pop
              #:divisions (table-ref dk-cities nuts-id 'dk-cities)
              #:history (danish-history nuts-id pop)))))
        dk-provinces)
   (map (lambda (info)
          (match info
            ((nuts-id key en de nl fr da pop)
             (make-province
              #:key key
              #:nuts nuts-id
              #:name en
              #:kind 'land
              #:own-languages '(de)
              #:names `((de . ,de) (nl . ,nl) (fr . ,fr) (da . ,da))
              #:country 'germany
              #:culture 'german
              #:religion 'secular
              #:inhabitants pop
              #:divisions (table-ref de-cities nuts-id 'de-cities)
              #:history (german-history nuts-id pop)))))
        de-provinces)
   (map (lambda (info)
          (match info
            ((nuts-id key en pl de nl fr da pop)
             (make-province
              #:key key
              #:nuts nuts-id
              #:name en
              #:kind 'land
              #:own-languages '(pl)
              #:names `((pl . ,pl) (de . ,de) (nl . ,nl) (fr . ,fr) (da . ,da))
              #:country 'poland
              #:culture 'polish
              #:religion 'secular
              #:inhabitants pop
              #:divisions (table-ref pl-cities nuts-id 'pl-cities)
              #:history (polish-history nuts-id pop)))))
        pl-provinces)
   ;; France, Switzerland, Austria, Czechia, Slovakia, Hungary, Slovenia,
   ;; Croatia, Italy, Spain, Portugal, Sweden, Norway and Finland, westward
   ;; and then north through the rest of the map.
   (country-provinces fr-provinces fr-cities france-history
                      #:country 'france #:culture 'french #:religion 'secular)
   (country-provinces ch-provinces ch-cities swiss-history
                      #:country 'switzerland #:culture 'swiss #:religion 'secular)
   (country-provinces at-provinces at-cities austrian-history
                      #:country 'austria #:culture 'austrian #:religion 'secular)
   (country-provinces cz-provinces cz-cities czech-history
                      #:country 'czechia #:culture 'czech #:religion 'secular)
   (country-provinces sk-provinces sk-cities slovak-history
                      #:country 'slovakia #:culture 'slovak #:religion 'secular)
   (country-provinces hu-provinces hu-cities hungarian-history
                      #:country 'hungary #:culture 'hungarian #:religion 'secular)
   (country-provinces si-provinces si-cities slovenian-history
                      #:country 'slovenia #:culture 'slovenian #:religion 'secular)
   (country-provinces hr-provinces hr-cities croatian-history
                      #:country 'croatia #:culture 'croatian #:religion 'secular)
   (country-provinces it-provinces it-cities italian-history
                      #:country 'italy #:culture 'italian #:religion 'secular)
   (country-provinces es-provinces es-cities spanish-history
                      #:country 'spain #:culture 'spanish #:religion 'secular)
   (country-provinces pt-provinces pt-cities portuguese-history
                      #:country 'portugal #:culture 'portuguese #:religion 'secular)
   (country-provinces se-provinces se-cities swedish-history
                      #:country 'sweden #:culture 'swedish #:religion 'secular)
   (country-provinces no-provinces no-cities norwegian-history
                      #:country 'norway #:culture 'norwegian #:religion 'secular)
   (country-provinces fi-provinces fi-cities finnish-history
                      #:country 'finland #:culture 'finnish #:religion 'secular)
   ;; The Balkans, Ukraine and the European microstates, eastward and then
   ;; south from the existing map.
   (country-provinces al-provinces al-cities albanian-history
                      #:country 'albania #:culture 'albanian #:religion 'secular)
   (country-provinces bg-provinces bg-cities bulgarian-history
                      #:country 'bulgaria #:culture 'bulgarian #:religion 'secular)
   (country-provinces el-provinces el-cities greek-history
                      #:country 'greece #:culture 'greek #:religion 'secular)
   (country-provinces li-provinces li-cities liechtenstein-history
                      #:country 'liechtenstein #:culture 'liechtensteiner #:religion 'secular)
   (country-provinces mt-provinces mt-cities maltese-history
                      #:country 'malta #:culture 'maltese #:religion 'secular)
   (country-provinces me-provinces me-cities montenegrin-history
                      #:country 'montenegro #:culture 'montenegrin #:religion 'secular)
   (country-provinces mk-provinces mk-cities macedonian-history
                      #:country 'north_macedonia #:culture 'macedonian #:religion 'secular)
   (country-provinces ro-provinces ro-cities romanian-history
                      #:country 'romania #:culture 'romanian #:religion 'secular)
   (country-provinces rs-provinces rs-cities serbian-history
                      #:country 'serbia #:culture 'serbian #:religion 'secular)
   (country-provinces ua-provinces ua-cities ukrainian-history
                      #:country 'ukraine #:culture 'ukrainian #:religion 'secular
                      #:code 'iso3166)
   (country-provinces md-provinces md-cities moldovan-history
                      #:country 'moldova #:culture 'moldovan #:religion 'secular
                      #:code 'development)
   ;; Ireland and the United Kingdom, across the water in the north-west.
   (country-provinces ie-provinces ie-cities irish-history
                      #:country 'ireland #:culture 'irish #:religion 'secular)
   (country-provinces uk-provinces uk-cities british-history
                      #:country 'united_kingdom #:culture 'british #:religion 'secular)
   (list
    (make-province
     #:key 'andorra #:region "AD" #:name "Andorra" #:kind 'land
     #:own-languages '(ca)
     #:names '((ca . "Andorra") (es . "Andorra") (fr . "Andorre"))
     #:country 'andorra #:culture 'andorran #:religion 'secular #:inhabitants 80000
     #:divisions
     (extra-divisions 'parroquia
                      '(("Andorra la Vella" 23000 national-capital)
                        ("Escaldes-Engordany" 15000 city)
                        ("Encamp" 12000 city)
                        ("Sant Julià de Lòria" 8000 city)))
     #:history
     (extra-history 80000
                    (list 'iberia 'iberian 'pagan 'tribe 'tribe "Iberians")
                    (list 'county_of_urgell 'andorran 'catholic 'lordship 'senyoria
                          "Lordship of Andorra")
                    (list 'andorra 'andorran 'catholic 'principality 'principat
                          "Principality of Andorra")))
    (make-province
     #:key 'bosnia_and_herzegovina #:region "BA"
     #:name "Bosnia and Herzegovina" #:kind 'land
     #:own-languages '(bs)
     #:names '((bs . "Bosna i Hercegovina") (hr . "Bosna i Hercegovina")
               (sr . "Босна и Херцеговина"))
     #:country 'bosnia_and_herzegovina #:culture 'bosnian #:religion 'secular
     #:inhabitants 3200000
     #:divisions
     (extra-divisions 'opstina
                      '(("Sarajevo" 275000 national-capital)
                        ("Banja Luka" 185000 city)
                        ("Tuzla" 110000 city)
                        ("Mostar" 105000 city)))
     #:history
     (extra-history 3200000
                    (list 'illyria 'illyrian 'pagan 'tribe 'pleme "Illyrians")
                    (list 'banate_of_bosnia 'bosnian 'catholic 'banate 'banovina
                          "Banate of Bosnia")
                    (list 'ottoman_empire 'bosnian 'muslim 'eyalet 'eyalet
                          "Eyalet of Bosnia")))
    (make-province
     #:key 'kosovo #:region "XK" #:name "Kosovo" #:kind 'land
     #:own-languages '(sq sr)
     #:names '((sq . "Kosova") (sr . "Косово"))
     #:country 'kosovo #:culture 'kosovar #:religion 'secular #:inhabitants 1800000
     #:divisions
     (extra-divisions 'komuna
                      '(("Pristina" 200000 national-capital)
                        ("Prizren" 180000 city)
                        ("Peja" 95000 city)
                        ("Mitrovica" 70000 city)))
     #:history
     (extra-history 1800000
                    (list 'dardania 'dardanian 'pagan 'tribe 'pleme "Dardani")
                    (list 'serbian_empire 'serbian 'orthodox 'tsardom 'carstvo
                          "Serbian Empire")
                    (list 'ottoman_empire 'albanian 'muslim 'vilayet 'vilajet
                          "Vilayet of Kosovo")))
    (make-province
     #:key 'monaco #:region "MC" #:name "Monaco" #:kind 'land
     #:own-languages '(fr) #:names '((fr . "Monaco") (it . "Monaco"))
     #:country 'monaco #:culture 'monegasque #:religion 'secular #:inhabitants 39000
     #:divisions
     (extra-divisions 'commune
                      '(("Monaco" 3800 national-capital)
                        ("Monte-Carlo" 9000 city)
                        ("La Condamine" 12000 city)
                        ("Fontvieille" 4000 city)))
     #:history
     (extra-history 39000
                    (list 'liguria 'ligurian 'pagan 'tribe 'tribe "Ligurians")
                    (list 'republic_of_genoa 'monegasque 'catholic 'lordship 'signoria
                          "Lordship of Monaco")
                    (list 'principality_of_monaco 'monegasque 'catholic 'principality
                          'principat "Principality of Monaco")))
    (make-province
     #:key 'san_marino #:region "SM" #:name "San Marino" #:kind 'land
     #:own-languages '(it) #:names '((it . "San Marino"))
     #:country 'san_marino #:culture 'sammarinese #:religion 'secular
     #:inhabitants 34000
     #:divisions
     (extra-divisions 'castello
                      '(("San Marino" 4000 national-capital)
                        ("Serravalle" 11000 city)
                        ("Borgo Maggiore" 7000 city)
                        ("Domagnano" 3500 city)))
     #:history
     (extra-history 34000
                    (list 'rome 'latin 'roman-pagan 'municipality 'municipium
                          "Municipium Sancti Marini")
                    (list 'republic_of_san_marino 'sammarinese 'catholic 'commune
                          'castello "Commune of San Marino")
                    (list 'republic_of_san_marino 'sammarinese 'catholic 'republic
                          'repubblica "Most Serene Republic of San Marino")))
    (make-province
     #:key 'vatican_city #:region "VA" #:name "Vatican City" #:kind 'land
     #:own-languages '(it)
     #:names '((it . "Città del Vaticano") (la . "Civitas Vaticana"))
     #:country 'vatican_city #:culture 'italian #:religion 'secular
     #:inhabitants 800
     #:divisions
     (list (city 'quartiere "Città del Vaticano" 800 'national-capital))
     #:history
     (extra-history 800
                    (list 'rome 'latin 'roman-pagan 'civitas 'civitas "Civitas Vaticana")
                    (list 'papal_states 'italian 'catholic 'papacy 'papato "Papal States")
                    (list 'papal_states 'italian 'catholic 'papacy 'papato "Papal States"))))))

(define (kosovo-gap-ring features)
  ;; Kosovo is not a NUTS 2021 region, but its neighbours Albania, Montenegro,
  ;; North Macedonia and Serbia are.  Their shared borders cancel out, leaving
  ;; the outline of their union and the Kosovo hole; return the hole ring.
  (define (feature-country feature)
    (table-ref-or (table-ref feature 'properties 'feature) 'CNTR_CODE #f))
  (define (ring-negative ring)
    (if (> (ring-area2 ring) 0) (reverse ring) ring))
  (define neighbours
    (filter (lambda (feature)
              (member (feature-country feature) '("AL" "ME" "MK" "RS")))
            features))
  (define rings
    (append-map
     (lambda (feature)
       (call-with-values
           (lambda () (feature-geometry feature))
         (lambda (outers holes)
           (append (map ring-positive outers)
                   (map ring-negative holes)))))
     neighbours))
  (define segments (append-map ring-edges rings))
  (define counts (make-hash-table))
  (for-each (lambda (segment)
              (let ((key (segment-key segment)))
                (hash-set! counts key (+ 1 (hash-ref counts key 0)))))
            segments)
  (define boundary
    (filter (lambda (segment)
              (= 1 (hash-ref counts (segment-key segment) 0)))
            segments))
  (define loops (stitch-segments boundary))
  (define pristina (project 21.166 42.663))
  (let loop ((rest loops) (best #f) (best-area #f))
    (if (null? rest)
        (if best
            (ring-positive best)
            (error "no Kosovo gap ring in the NUTS 2021 neighbours"))
        (let* ((ring (car rest))
               (area (abs (ring-area2 ring))))
          (if (and (ring-contains? ring (car pristina) (cadr pristina))
                   (or (not best) (< area best-area)))
              (loop (cdr rest) ring area)
              (loop (cdr rest) best best-area))))))

(define (build-provinces features provinces)
  ;; Attach the NUTS 2021 or supplementary country geometry to every land
  ;; province; Kosovo is derived from its NUTS 2021 neighbours.
  (define by-id
    (map (lambda (feature)
           (cons (feature-id feature) feature))
         features))
  (define (attach meta feature)
    (call-with-values
        (lambda () (feature-geometry feature))
      (lambda (polygons holes)
        (when (null? polygons)
          (error "province has no polygon after rounding" (ref meta 'key)))
        (set (set meta 'polygons polygons) 'holes holes))))
  (define with-geometry
    (map (lambda (meta)
           (let* ((id (or (ref meta 'region) (ref meta 'nuts)))
                  (entry (and id (assoc id by-id))))
             (cond
              (entry (attach meta (cdr entry)))
              ((string=? (or (ref meta 'region) "") "XK")
               (set (set meta 'polygons (list (kosovo-gap-ring features)))
                    'holes '()))
              (else
               (error "no GeoJSON feature for region" (or id (ref meta 'key)))))))
         provinces))
  ;; An enclave hole and the enclave polygon that fills it are the same
  ;; boundary.  Use the polygon's exact ring for the hole so both provinces
  ;; carry identical point order at their shared seam (and tests can compare
  ;; the rings directly).
  (define polygon-by-ring
    (fold (lambda (meta acc)
            (fold (lambda (ring acc)
                    (let ((key (cycle-key ring)))
                      (if (assoc key acc)
                          acc
                          (append acc (list (cons key ring))))))
                  acc
                  (ref meta 'polygons)))
          '()
          with-geometry))
  (define with-enclaves
    (map (lambda (meta)
           (set meta 'holes
                (map (lambda (hole)
                       (let ((entry (assoc (cycle-key hole) polygon-by-ring)))
                         (if entry (cdr entry) hole)))
                     (ref meta 'holes))))
         with-geometry))
  ;; Cut the inland water that the NUTS regions include out of every land
  ;; province, so the sea zone underneath shows through (see "water cut-outs").
  (call-with-values
      (lambda () (read-water-rings))
    (lambda (water islets)
      (map (lambda (meta)
             (if (not (eq? (ref meta 'kind) 'land))
                 meta
                 (call-with-values
                     (lambda () (cut-water (ref meta 'polygons) (ref meta 'holes)
                                           water islets))
                   (lambda (polygons holes)
                     (when (null? polygons)
                       (error "water cut removed every polygon of a province"
                              (ref meta 'key)))
                     (set (set meta 'polygons polygons) 'holes holes)))))
           with-enclaves))))

(define (check-feature-ids features metadata)
  ;; Check that the GeoJSON features and the script metadata list the same
  ;; region IDs, naming any missing, extra or duplicate ID.  Kosovo has no
  ;; feature: its ring is derived from the NUTS 2021 neighbours.
  (define (region-id meta)
    (or (ref meta 'region) (ref meta 'nuts)))
  (define expected
    (delete-duplicates
     (filter-map (lambda (meta)
                   (let ((id (region-id meta)))
                     (and id (not (string=? id "XK")) id)))
                 metadata)))
  (define ids (map (lambda (feature)
                     (let ((id (feature-id feature)))
                       (and (string? id) id)))
                   features))
  (define named (filter string? ids))
  (define unnamed (filter (lambda (id) (not id)) ids))
  (define duplicate
    (sort (delete-duplicates
           (filter (lambda (id)
                     (> (count (lambda (other) (string=? other id)) named) 1))
                   named))
          string<?))
  (define missing (sort (filter (lambda (id) (not (member id named))) expected)
                        string<?))
  (define extra (sort (delete-duplicates
                       (filter (lambda (id) (not (member id expected))) named))
                      string<?))
  (define problems
    (append
     (if (null? unnamed)
         '()
         (list (string-append (number->string (length unnamed))
                              " feature(s) without an id string")))
     (if (null? duplicate)
         '()
         (list (string-append "duplicate in GeoJSON: " (string-join duplicate ", "))))
     (if (null? missing)
         '()
         (list (string-append "missing from GeoJSON: " (string-join missing ", "))))
     (if (null? extra)
         '()
         (list (string-append "missing from script metadata: " (string-join extra ", "))))))
  (unless (null? problems)
    (display (string-append "bundled GeoJSON: " (string-join problems "; ") "\n")
             (current-error-port))
    (exit 1)))


;;; --- sea zones: a partition of the whole canvas, with land painted on top ---

(define (sea-zone key name names . rects)
  ;; One sea zone of the partition, named after the water it shows where no
  ;; land covers it.  A zone is declared as one or more rectangles
  ;; (x0 y0 x1 y1) that tile part of the canvas; a sea that wraps around
  ;; another zone is several rectangles.
  (make-province
   #:key key
   #:name name
   #:kind 'sea
   #:names names
   #:polygons
   (map (lambda (rect)
          (match rect
            ((x0 y0 x1 y1)
             (list (list x0 y0) (list x1 y0) (list x1 y1) (list x0 y1)))))
        rects)))

(define (sea-zone-rect polygon)
  ;; (x0 y0 x1 y1) of a rectangular sea zone ring.
  (let loop ((rest polygon)
             (x0 (car (car polygon))) (y0 (cadr (car polygon)))
             (x1 (car (car polygon))) (y1 (cadr (car polygon))))
    (if (null? rest)
        (list x0 y0 x1 y1)
        (let ((x (car (car rest))) (y (cadr (car rest))))
          (loop (cdr rest) (min x0 x) (min y0 y) (max x1 x) (max y1 y))))))

(define (check-sea-partition zones)
  ;; The sea zones must tile the canvas exactly, because the checker reports
  ;; any uncovered area as a gap and any sea-sea overlap as an error.
  (define (area rect)
    (* (- (third rect) (first rect)) (- (fourth rect) (second rect))))
  (define (overlap? a b)
    (and (< (max (first a) (first b)) (min (third a) (third b)))
         (< (max (second a) (second b)) (min (fourth a) (fourth b)))))
  (define rects
    (append-map (lambda (zone)
                  (map sea-zone-rect (ref zone 'polygons)))
                zones))
  (for-each (lambda (rect)
              (unless (and (<= 0 (first rect)) (<= 0 (second rect))
                           (<= (third rect) map-width) (<= (fourth rect) map-height)
                           (< (first rect) (third rect)) (< (second rect) (fourth rect)))
                (error "sea zone rectangle outside the canvas" rect)))
            rects)
  (let loop ((rest rects))
    (unless (null? rest)
      (for-each (lambda (other)
                  (when (overlap? (car rest) other)
                    (error "sea zones overlap" (car rest) other)))
                (cdr rest))
      (loop (cdr rest))))
  (let ((tiled (apply + (map area rects))))
    (unless (= tiled (* map-width map-height))
      (error "sea zones do not tile the canvas" tiled (* map-width map-height)))))

(define (sea-zones)
  ;; The zones tile the canvas: the Atlantic in the west; the Bay of Biscay, the
  ;; Celtic Sea, the English Channel, the Irish Sea, the North Channel and
  ;; St George's Channel around the British Isles; the Norwegian Sea and the
  ;; North Sea in the north-west, with the Wadden Sea, the Skagerrak, the Kattegat
  ;; and the Kiel Canal at the Danish straits; the Baltic Sea with the Gulf of
  ;; Bothnia, the Gulf of Finland and the Gulf of Riga in the north-east; the
  ;; Barents Sea and the White Sea in the far north; the Black Sea and the Sea of
  ;; Azov in the east; and the Mediterranean with the Alboran, Ligurian,
  ;; Tyrrhenian, Adriatic, Ionian and Aegean Seas along the south.
  (list
   (sea-zone 'atlantic_sea "The Atlantic Ocean"
             '((nl . "De Atlantische Oceaan") (fr . "L'océan Atlantique")
               (de . "Der Atlantik") (fy . "De Atlantyske Oseaan")
               (da . "Atlanterhavet") (pl . "Ocean Atlantycki")
               (es . "El océano Atlántico") (pt . "O Oceano Atlântico")
               (it . "L'oceano Atlantico") (sv . "Atlanten") (no . "Atlanterhavet")
               (ga . "An tAigéan Atlantach") (cy . "Yr Iwerydd"))
             (list 0 0 1580 4250)
             (list 0 4250 700 5150)
             (list 0 7400 1580 8710)
             (list 0 8710 900 map-height))
   (sea-zone 'celtic_sea "The Celtic Sea"
             '((nl . "De Keltische Zee") (fr . "La mer Celtique")
               (de . "Die Keltische See") (ga . "An Mhuir Cheltach")
               (cy . "Môr Celtaidd"))
             (list 0 5150 950 5900))
   (sea-zone 'bay_of_biscay "The Bay of Biscay"
             '((nl . "De Golf van Biskaje") (fr . "Le golfe de Gascogne")
               (de . "Der Golf von Biskaya") (es . "El golfo de Vizcaya"))
             (list 0 5900 1580 7400))
   (sea-zone 'irish_sea "The Irish Sea"
             '((nl . "De Ierse Zee") (fr . "La mer d'Irlande")
               (de . "Die Irische See") (ga . "Muir Éireann")
               (cy . "Môr Iwerddon"))
             (list 700 4350 1580 4550)
             (list 950 4550 1580 5150))
   (sea-zone 'north_channel "The North Channel"
             '((nl . "Het Noorderkanaal") (fr . "Le canal du Nord")
               (de . "Der Nordkanal") (ga . "An Caol Thuaidh"))
             (list 700 4250 1580 4350))
   (sea-zone 'st_georges_channel "St George's Channel"
             '((nl . "Het Sint-Georgekanaal") (fr . "Le canal Saint-Georges")
               (de . "Der St.-Georgs-Kanal") (cy . "Sianel San Siôr")
               (ga . "Cuan San Seoirse"))
             (list 700 4550 950 5150))
   (sea-zone 'english_channel "The English Channel"
             '((nl . "Het Kanaal") (fr . "La Manche") (de . "Der Ärmelkanal")
               (cy . "Môr Udd"))
             (list 950 5150 2050 5900))
   (sea-zone 'norwegian_sea "The Norwegian Sea"
             '((nl . "De Noorse Zee") (fr . "La mer de Norvège")
               (de . "Das Europäische Nordmeer") (da . "Norskehavet")
               (no . "Norskehavet") (sv . "Norska havet") (pl . "Morze Norweskie"))
             (list 1580 0 2980 1900))
   (sea-zone 'north_sea "The North Sea"
             '((nl . "De Noordzee") (fr . "La Mer du Nord") (de . "Die Nordsee")
               (fy . "De Noardsee") (da . "Nordsøen") (pl . "Morze Północne")
               (no . "Nordsjøen") (sv . "Nordsjön"))
             (list 1580 1900 2980 4100)
             (list 1580 4100 2350 5150)
             (list 2350 4800 2980 6900)
             (list 2050 5150 2350 6900)
             (list 1580 5900 2050 6900))
   (sea-zone 'wadden_sea "The Wadden Sea"
             '((nl . "De Waddenzee") (fy . "De Waadsee") (de . "Das Wattenmeer")
               (da . "Vadehavet"))
             (list 2350 4100 2980 4800))
   (sea-zone 'skagerrak "The Skagerrak"
             '((nl . "Het Skagerrak") (fr . "Le Skagerrak") (de . "Das Skagerrak")
               (da . "Skagerrak") (no . "Skagerrak") (sv . "Skagerrak"))
             (list 2980 3300 3320 3900))
   (sea-zone 'kattegat "The Kattegat"
             '((nl . "Het Kattegat") (fr . "Le Kattegat") (de . "Das Kattegat")
               (da . "Kattegat") (sv . "Kattegatt"))
             (list 3320 3300 3600 4350))
   (sea-zone 'kiel_canal "The Kiel Canal"
             '((de . "Der Nord-Ostsee-Kanal") (nl . "Het Kielerkanaal")
               (fr . "Le canal de Kiel") (da . "Kielerkanalen"))
             (list 2980 4350 3320 4550))
   (sea-zone 'baltic_sea "The Baltic Sea"
             '((nl . "De Oostzee") (fr . "La Mer Baltique") (de . "Die Ostsee")
               (da . "Østersøen") (fy . "De Eastsee") (pl . "Morze Bałtyckie")
               (sv . "Östersjön") (fi . "Itämeri"))
             (list 2980 0 5480 1490)
             (list 2980 1490 4430 3300)
             (list 4430 2820 5050 6600)
             (list 3600 3300 4430 6600)
             (list 2980 3900 3320 4350)
             (list 5050 3900 5480 6900)
             (list 3320 4350 3600 6900)
             (list 2980 4550 3320 6900)
             (list 4750 6600 5050 6900))
   (sea-zone 'gulf_of_bothnia "The Gulf of Bothnia"
             '((nl . "De Botnische Golf") (fr . "Le golfe de Botnie")
               (de . "Der Bottnische Meerbusen") (sv . "Bottniska viken")
               (fi . "Pohjanlahti"))
             (list 4430 1490 5480 2820))
   (sea-zone 'gulf_of_finland "The Gulf of Finland"
             '((nl . "De Finse Golf") (fr . "Le golfe de Finlande")
               (de . "Der Finnische Meerbusen") (sv . "Finska viken")
               (fi . "Suomenlahti"))
             (list 5050 2820 5480 3300))
   (sea-zone 'gulf_of_riga "The Gulf of Riga"
             '((nl . "De Golf van Riga") (fr . "Le golfe de Riga")
               (de . "Der Rigaer Meerbusen") (fi . "Riianlahti")
               (sv . "Rigabukten"))
             (list 5050 3300 5480 3900))
   (sea-zone 'barents_sea "The Barents Sea"
             '((nl . "De Barentszzee") (fr . "La mer de Barents")
               (de . "Die Barentssee") (pl . "Morze Barentsa")
               (no . "Barentshavet") (fi . "Barentsinmeri"))
             (list 5480 0 6850 1900))
   (sea-zone 'white_sea "The White Sea"
             '((nl . "De Witte Zee") (fr . "La mer Blanche")
               (de . "Das Weiße Meer") (fi . "Vienanmeri") (sv . "Vita havet"))
             (list 6850 0 map-width 1900))
   (sea-zone 'ligurian_sea "The Ligurian Sea"
             '((nl . "De Ligurische Zee") (fr . "La mer Ligure")
               (de . "Das Ligurische Meer") (it . "Il mar Ligure"))
             (list 3180 6900 3600 7180))
   (sea-zone 'tyrrhenian_sea "The Tyrrhenian Sea"
             '((nl . "De Tyrreense Zee") (fr . "La mer Tyrrhénienne")
               (de . "Das Tyrrhenische Meer") (it . "Il mar Tirreno"))
             (list 3180 7180 3600 8380))
   (sea-zone 'adriatic_sea "The Adriatic Sea"
             '((nl . "De Adriatische Zee") (fr . "La mer Adriatique")
               (de . "Die Adria") (it . "Il mare Adriatico") (hr . "Jadransko more"))
             (list 3600 6600 4750 7900))
   (sea-zone 'ionian_sea "The Ionian Sea"
             '((nl . "De Ionische Zee") (fr . "La mer Ionienne")
               (de . "Das Ionische Meer") (it . "Il mar Ionio"))
             (list 4200 7900 5130 8900))
   (sea-zone 'mediterranean_sea "The Mediterranean Sea"
             '((nl . "De Middellandse Zee") (fr . "La mer Méditerranée")
               (de . "Das Mittelmeer") (da . "Middelhavet")
               (pl . "Morze Śródziemne") (es . "El mar Mediterráneo")
               (pt . "O mar Mediterrâneo") (it . "Il mar Mediterraneo")
               (sv . "Medelhavet"))
             (list 1580 6900 3180 map-height)
             (list 4750 6900 5480 7900)
             (list 3600 7900 4200 map-height)
             (list 5130 7900 5480 map-height)
             (list 3180 8380 3600 map-height)
             (list 4200 8900 5130 map-height))
   (sea-zone 'alboran_sea "The Alboran Sea"
             '((nl . "De Alboránzee") (fr . "La mer d'Alboran")
               (de . "Das Alborán-Meer") (es . "El mar de Alborán"))
             (list 900 8710 1580 map-height))
   (sea-zone 'aegean_sea "The Aegean Sea"
             '((nl . "De Egeïsche Zee") (fr . "La mer Égée")
               (de . "Die Ägäis") (pl . "Morze Egejskie"))
             (list 5480 7600 map-width map-height))
   (sea-zone 'sea_of_azov "The Sea of Azov"
             '((nl . "De Zee van Azov") (fr . "La mer d'Azov")
               (de . "Das Asowsche Meer"))
             (list 7100 6200 7900 6780))
   (sea-zone 'black_sea "The Black Sea"
             '((nl . "De Zwarte Zee") (fr . "La mer Noire")
               (de . "Das Schwarze Meer") (pl . "Morze Czarne")
               (sv . "Svarta havet"))
             (list 5480 1900 map-width 6200)
             (list 5480 6200 7100 7600)
             (list 7900 6200 map-width 7600)
             (list 7100 6780 7900 7600))))

(define links
  '(
    ;; Sea zones bordering each other: the Atlantic with the Norwegian Sea, the
    ;; North Sea, the Celtic Sea, the Irish Sea and the Bay of Biscay; the
    ;; Norwegian Sea with the Barents Sea; the North Sea with the Baltic, the
    ;; Irish Sea and the Skagerrak; the Celtic Sea with the Irish Sea, the Bay
    ;; of Biscay and the English Channel; the English Channel with the North
    ;; Sea; the Wadden Sea with the North Sea and the Kiel Canal; the Kiel
    ;; Canal and the Skagerrak with the Baltic; the Mediterranean with the
    ;; Atlantic and the Aegean; and the Aegean with the Black Sea.
    (atlantic_sea . norwegian_sea)
    (atlantic_sea . north_sea)
    (atlantic_sea . mediterranean_sea)
    (atlantic_sea . celtic_sea)
    (atlantic_sea . irish_sea)
    (atlantic_sea . bay_of_biscay)
    (norwegian_sea . north_sea)
    (norwegian_sea . barents_sea)
    (north_sea . baltic_sea)
    (north_sea . irish_sea)
    (north_sea . skagerrak)
    (mediterranean_sea . aegean_sea)
    (aegean_sea . black_sea)
    (celtic_sea . irish_sea)
    (celtic_sea . bay_of_biscay)
    (celtic_sea . english_channel)
    (english_channel . north_sea)
    (wadden_sea . kiel_canal)
    (kiel_canal . baltic_sea)
    (skagerrak . baltic_sea)
    ;; The newer zones: the channels around the British Isles, the Danish
    ;; straits, the Baltic gulfs, the White Sea, the Mediterranean sub-seas and
    ;; the Sea of Azov.
    (atlantic_sea . north_channel)
    (atlantic_sea . st_georges_channel)
    (north_channel . irish_sea)
    (st_georges_channel . irish_sea)
    (st_georges_channel . celtic_sea)
    (skagerrak . kattegat)
    (kattegat . baltic_sea)
    (gulf_of_bothnia . baltic_sea)
    (gulf_of_finland . baltic_sea)
    (gulf_of_riga . baltic_sea)
    (barents_sea . white_sea)
    (ligurian_sea . tyrrhenian_sea)
    (ligurian_sea . mediterranean_sea)
    (tyrrhenian_sea . mediterranean_sea)
    (tyrrhenian_sea . ionian_sea)
    (adriatic_sea . mediterranean_sea)
    (adriatic_sea . ionian_sea)
    (ionian_sea . mediterranean_sea)
    (alboran_sea . atlantic_sea)
    (alboran_sea . mediterranean_sea)
    (sea_of_azov . black_sea)
    ;; Atlantic and Bay of Biscay coast: Iberia, France and Ireland.
    (atlantic_sea . norte)
    (atlantic_sea . centro)
    (atlantic_sea . lisboa)
    (atlantic_sea . alentejo)
    (atlantic_sea . algarve)
    (atlantic_sea . andalucia)
    (atlantic_sea . galicia)
    (bay_of_biscay . galicia)
    (bay_of_biscay . asturias)
    (bay_of_biscay . cantabria)
    (bay_of_biscay . pais_vasco)
    (bay_of_biscay . aquitaine)
    (bay_of_biscay . poitou_charentes)
    (bay_of_biscay . pays_de_la_loire)
    (bay_of_biscay . brittany)
    (celtic_sea . brittany)
    (english_channel . brittany)
    (english_channel . basse_normandie)
    (english_channel . haute_normandie)
    (english_channel . picardie)
    (english_channel . nord_pas_de_calais)
    ;; Ireland: the Atlantic and Celtic Sea coasts and the Irish Sea coast.
    (atlantic_sea . northern_and_western)
    (atlantic_sea . southern)
    (celtic_sea . southern)
    (irish_sea . southern)
    (irish_sea . eastern_and_midland)
    (st_georges_channel . southern)
    (st_georges_channel . west_wales_and_the_valleys)
    (north_channel . northern_ireland)
    (north_channel . southern_scotland)
    ;; The British Isles: the North Sea, the Irish Sea, the Atlantic, the
    ;; English Channel and the Celtic Sea coasts.
    (north_sea . groningen)
    (wadden_sea . groningen)
    (north_sea . friesland)
    (wadden_sea . friesland)
    (north_sea . noord_holland)
    (wadden_sea . noord_holland)
    (north_sea . zuid_holland)
    (north_sea . zeeland)
    (north_sea . west_vlaanderen)
    (north_sea . weser_ems)
    (wadden_sea . weser_ems)
    (north_sea . schleswig_holstein)
    (wadden_sea . schleswig_holstein)
    (kiel_canal . schleswig_holstein)
    (baltic_sea . schleswig_holstein)
    (north_sea . lueneburg)
    (north_sea . nordjylland)
    (skagerrak . nordjylland)
    (north_sea . midtjylland)
    (north_sea . syddanmark)
    (wadden_sea . syddanmark)
    (baltic_sea . syddanmark)
    (baltic_sea . sjaelland)
    (baltic_sea . hovedstaden)
    (kattegat . nordjylland)
    (kattegat . midtjylland)
    (kattegat . syddanmark)
    (kattegat . sjaelland)
    (kattegat . hovedstaden)
    (kattegat . vastsverige)
    (kattegat . smaland_med_oarna)
    (north_sea . agder)
    (skagerrak . agder)
    (north_sea . oslo_og_viken)
    (north_sea . vestlandet)
    (north_sea . northumberland_and_tyne_and_wear)
    (north_sea . tees_valley_and_durham)
    (north_sea . north_yorkshire)
    (north_sea . east_yorkshire_and_northern_lincolnshire)
    (north_sea . lincolnshire)
    (north_sea . east_anglia)
    (north_sea . essex)
    (north_sea . north_eastern_scotland)
    (north_sea . eastern_scotland)
    (north_sea . highlands_and_islands)
    (atlantic_sea . highlands_and_islands)
    (atlantic_sea . west_central_scotland)
    (atlantic_sea . southern_scotland)
    (irish_sea . southern_scotland)
    (irish_sea . northern_ireland)
    (irish_sea . cumbria)
    (irish_sea . lancashire)
    (irish_sea . merseyside)
    (irish_sea . west_wales_and_the_valleys)
    (irish_sea . east_wales)
    (atlantic_sea . west_wales_and_the_valleys)
    (english_channel . east_wales)
    (english_channel . gloucestershire_wiltshire_and_bristol)
    (english_channel . dorset_and_somerset)
    (celtic_sea . devon)
    (english_channel . devon)
    (celtic_sea . cornwall_and_isles_of_scilly)
    (english_channel . hampshire_and_isle_of_wight)
    (english_channel . surrey_east_and_west_sussex)
    (english_channel . kent)
    ;; Norwegian Sea, Barents Sea and Baltic coast.
    (norwegian_sea . trondelag)
    (norwegian_sea . nord_norge)
    (barents_sea . nord_norge)
    (barents_sea . pohjois_ja_ita_suomi)
    (baltic_sea . mecklenburg_vorpommern)
    (baltic_sea . west_pomerania)
    (baltic_sea . pomerania)
    (baltic_sea . warmia_masuria)
    (baltic_sea . stockholm)
    (baltic_sea . ostra_mellansverige)
    (baltic_sea . smaland_med_oarna)
    (baltic_sea . sydsverige)
    (baltic_sea . vastsverige)
    (baltic_sea . norra_mellansverige)
    (baltic_sea . mellersta_norrland)
    (baltic_sea . ovre_norrland)
    (baltic_sea . helsinki_uusimaa)
    (baltic_sea . lansi_suomi)
    (baltic_sea . etela_suomi)
    (baltic_sea . pohjois_ja_ita_suomi)
    ;; The Baltic gulfs: Bothnia's Swedish and Finnish coasts, the Gulf of
    ;; Finland and the Gulf of Riga.
    (gulf_of_bothnia . ovre_norrland)
    (gulf_of_bothnia . mellersta_norrland)
    (gulf_of_bothnia . norra_mellansverige)
    (gulf_of_bothnia . lansi_suomi)
    (gulf_of_bothnia . pohjois_ja_ita_suomi)
    (gulf_of_finland . helsinki_uusimaa)
    (gulf_of_finland . etela_suomi)
    (gulf_of_finland . lansi_suomi)
    ;; The Mediterranean and its sub-seas: the Alboran and Balearic coasts, the
    ;; Ligurian and Tyrrhenian coasts, the Adriatic, and the Ionian.
    (mediterranean_sea . cataluna)
    (mediterranean_sea . comunitat_valenciana)
    (mediterranean_sea . illes_balears)
    (mediterranean_sea . region_de_murcia)
    (mediterranean_sea . andalucia)
    (mediterranean_sea . languedoc_roussillon)
    (mediterranean_sea . provence_alpes_cote_d_azur)
    (mediterranean_sea . corse)
    (mediterranean_sea . sardegna)
    (mediterranean_sea . sicilia)
    (alboran_sea . andalucia)
    (ligurian_sea . provence_alpes_cote_d_azur)
    (ligurian_sea . monaco)
    (ligurian_sea . liguria)
    (ligurian_sea . toscana)
    (tyrrhenian_sea . toscana)
    (tyrrhenian_sea . lazio)
    (tyrrhenian_sea . campania)
    (tyrrhenian_sea . calabria)
    (tyrrhenian_sea . sicilia)
    (tyrrhenian_sea . sardegna)
    (tyrrhenian_sea . corse)
    (adriatic_sea . veneto)
    (adriatic_sea . friuli_venezia_giulia)
    (adriatic_sea . emilia_romagna)
    (adriatic_sea . marche)
    (adriatic_sea . abruzzo)
    (adriatic_sea . molise)
    (adriatic_sea . puglia)
    (adriatic_sea . zahodna_slovenija)
    (adriatic_sea . jadranska_hrvatska)
    (ionian_sea . puglia)
    (ionian_sea . basilicata)
    (ionian_sea . calabria)
    (ionian_sea . sicilia)
    (ionian_sea . peloponnese)
    (ionian_sea . western_greece)
    (ionian_sea . ionian_islands)
    (ionian_sea . epirus)
    (ionian_sea . southern_albania)
    ;; Straits and island crossings: the Danish belts, the Øresund crossing
    ;; between Zealand and Scania, the Strait of Bonifacio between Sardinia and
    ;; Corsica, the Strait of Messina, and the Balearic Sea crossing to the
    ;; Valencian coast.
    (sjaelland . syddanmark)
    (hovedstaden . sjaelland)
    (hovedstaden . sydsverige)
    (sardegna . corse)
    (corse . provence_alpes_cote_d_azur)
    (sicilia . calabria)
    (illes_balears . comunitat_valenciana)
    ;; The Balkans, Ukraine and the microstates: the Adriatic and Ionian
    ;; coasts, the Black Sea coast, and the island crossings for Malta, Crete,
    ;; the Aegean and the Ionian Islands.
    (adriatic_sea . bosnia_and_herzegovina)
    (mediterranean_sea . central_greece)
    (mediterranean_sea . crete)
    (aegean_sea . attica)
    (aegean_sea . north_aegean)
    (aegean_sea . south_aegean)
    (aegean_sea . crete)
    (aegean_sea . eastern_macedonia_and_thrace)
    (aegean_sea . central_macedonia)
    (aegean_sea . thessaly)
    (aegean_sea . central_greece)
    (black_sea . northeast_bulgaria)
    (black_sea . southeast_bulgaria)
    (black_sea . southeast_romania)
    (black_sea . odesa)
    (black_sea . mykolaiv)
    (black_sea . kherson)
    (black_sea . zaporizhzhia)
    (black_sea . donetsk)
    (black_sea . crimea)
    (black_sea . sevastopol)
    (adriatic_sea . montenegro)
    (adriatic_sea . northern_albania)
    (adriatic_sea . central_albania)
    (sea_of_azov . crimea)
    (sea_of_azov . zaporizhzhia)
    (sea_of_azov . donetsk)
    ;; Greek and Maltese islands are joined to the mainland and each other by
    ;; strait links, like the western Mediterranean islands.
    (north_aegean . attica)
    (north_aegean . south_aegean)
    (south_aegean . attica)
    (south_aegean . crete)
    (crete . attica)
    (ionian_islands . epirus)
    (ionian_islands . western_greece)
    (malta . sicilia)))

;;; --- writing the map program ---

(define (scheme-string text)
  (string-append
   "\""
   (string-concatenate
    (map (lambda (c)
           (case c
             ((#\\) "\\\\")
             ((#\") "\\\"")
             ((#\newline) "\\n")
             ((#\tab) "\\t")
             (else (string c))))
         (string->list text)))
   "\""))

(define (format-names names)
  (string-append
   "'("
   (string-join
    (map (lambda (pair)
           (string-append "(" (symbol->string (car pair)) " . "
                          (scheme-string (cdr pair)) ")"))
         names)
    " ")
   ")"))

(define (format-division division indent)
  (let* ((pad (string-append indent "  "))
         (local-kind (ref division 'local-kind))
         (inhabitants (ref division 'inhabitants))
         (role (ref division 'role))
         (names (ref division 'names))
         (lines
          (append
           (list (string-append indent "(division-list")
                 (string-append pad "#:kind '" (symbol->string (ref division 'kind))))
           (if local-kind
               (list (string-append pad "#:local-kind '" (symbol->string local-kind)))
               '())
           (list (string-append pad "#:name "
                                (scheme-string (ref division 'name))))
           (if inhabitants
               (list (string-append pad "#:inhabitants " (number->string inhabitants)))
               '())
           (if role
               (list (string-append pad "#:role '" (symbol->string role)))
               '())
           (if (pair? names)
               (list (string-append pad "#:names " (format-names names)))
               '())
           (list (string-append indent ")")))))
    (string-join lines "\n")))

(define (format-era era indent)
  (let* ((pad (string-append indent "  "))
         (division (ref era 'division))
         (local-kind (ref division 'local-kind))
         (lines
          (append
           (list (string-append indent "(era")
                 (string-append pad "#:from " (number->string (ref era 'from)))
                 (string-append pad "#:to " (number->string (ref era 'to)))
                 (string-append pad "#:country '" (symbol->string (ref era 'country)))
                 (string-append pad "#:culture '" (symbol->string (ref era 'culture)))
                 (string-append pad "#:religion '" (symbol->string (ref era 'religion)))
                 (string-append pad "#:inhabitants "
                                (number->string (ref era 'inhabitants)))
                 (string-append pad "#:division-kind '"
                                (symbol->string (ref division 'kind))))
           (if local-kind
               (list (string-append pad "#:local-kind '" (symbol->string local-kind)))
               '())
           (list (string-append pad "#:name " (scheme-string (ref division 'name)))
                 (string-append indent ")")))))
    (string-join lines "\n")))

(define (format-polygons name rings indent)
  (if (null? rings)
      ""
      (let ((pad (string-append indent "  ")))
        (string-append
         indent "#:" name " '(\n"
         (string-join
          (map (lambda (ring)
                 (string-append
                  pad "("
                  (string-join
                   (map (lambda (point)
                          (string-append (number->string (car point)) " "
                                         (number->string (cadr point))))
                        ring)
                   " ")
                  ")"))
               rings)
          "\n")
         "\n" indent ")"))))

(define (trait-lines traits)
  ;; One (trait NAME) line per terrain trait, dominant first.
  (map (lambda (trait)
         (string-append "        '(trait " (symbol->string trait) ")"))
       traits))

(define (sea-data-lines meta)
  ;; A sea zone carries terrain traits too: rough, calm, shallow, tidal and the
  ;; rest, with no country, culture or inhabitants of its own.
  (let ((traits (ref meta 'traits)))
    (if (null? traits)
        '()
        (append
         (list "      #:data"
               "      (list")
         (trait-lines traits)
         (list "      )")))))

(define (land-data-lines meta)
  (let ((history (ref meta 'history))
        (nuts (ref meta 'nuts))
        (region (ref meta 'region))
        (region-property (ref meta 'region-property)))
    (append
     (list "      #:data"
           "      (list"
           (string-append "        '(country " (symbol->string (ref meta 'country)) ")")
           (string-append "        '(culture " (symbol->string (ref meta 'culture)) ")")
           (string-append "        '(religion " (symbol->string (ref meta 'religion)) ")")
           (string-append "        '(inhabitants "
                          (number->string (ref meta 'inhabitants)) ")"))
     (trait-lines (ref meta 'traits))
     (if (string? nuts)
         (list (string-append "        '(property nuts2021 " nuts ")"))
         '())
     (if (string? region)
         (list (string-append "        '(property " region-property " " region ")"))
         '())
     (map (lambda (division) (format-division division "        "))
          (ref meta 'divisions))
     (list "      )")
     (if (null? history)
         '()
         (append
          (list "      #:history"
                "      (list")
          (map (lambda (era) (format-era era "        ")) history)
          (list "      )"))))))

(define (format-province meta)
  (let* ((own-languages (ref meta 'own-languages))
         (names (ref meta 'names))
         (holes (ref meta 'holes))
         (lines
          (append
           (list "    (province-form"
                 (string-append "      #:key '" (symbol->string (ref meta 'key)))
                 (string-append "      #:name " (scheme-string (ref meta 'name)))
                 (string-append "      #:kind '" (symbol->string (ref meta 'kind))))
           (if (null? own-languages)
               '()
               (list (string-append "      #:own-languages '("
                                    (string-join (map symbol->string own-languages) " ")
                                    ")")))
           (if (null? names)
               '()
               (list (string-append "      #:names " (format-names names))))
           (if (eq? (ref meta 'kind) 'land)
               (land-data-lines meta)
               (sea-data-lines meta))
           (list (format-polygons "polygons" (ref meta 'polygons) "      "))
           (if (null? holes)
               '()
               (list (format-polygons "holes" holes "      ")))
           (list "    )"))))
    (string-join (filter (lambda (line) (not (string=? line ""))) lines) "\n")))

(define (map-header)
  (string-append
   (string-join
    (list
     ";;; Europe -- Kortr's example map as a sandboxed Scheme program."
     ";;;"
     ";;; `map.scm` is evaluated in a fresh `(ice-9 sandbox)` module with pure"
     ";;; Guile bindings, SRFI-1 and `(ice-9 match)`: no file, network, process,"
     ";;; clock or random bindings, with time and allocation limits.  This"
     ";;; program uses helper functions with keyword arguments (#:name style),"
     ";;; quasiquote and list processing; its final value is the `(map ...)`"
     ";;; datum."
     ";;;"
     ";;; A pure quoted `'(map ...)` datum is still accepted by the fast static"
     ";;; data parser (with 1-based line numbers), but this demo is a program."
     ";;;"
     ";;; The map covers 39 countries of Europe: the Netherlands, Belgium,"
     ";;; Luxembourg, Denmark, Germany and Poland, with France, Switzerland,"
     ";;; Austria, Czechia, Slovakia, Hungary, Slovenia, Croatia, Italy, Spain,"
     ";;; Portugal, Sweden, Norway and Finland; the Balkans (Albania, Bosnia and"
     ";;; Herzegovina, Bulgaria, Greece, Kosovo, Montenegro, North Macedonia,"
     ";;; Romania and Serbia); Moldova in its three development regions; Ukraine"
     ";;; with its 27 oblasts, Crimea and Sevastopol; the British Isles (the 41"
     ";;; NUTS regions of the United Kingdom and the three regions of Ireland);"
     ";;; and the microstates (Andorra, Liechtenstein, Malta, Monaco, San Marino"
     ";;; and Vatican City): 326 land provinces and twenty-eight sea zones.  The"
     ";;; sea is cut into the Atlantic, the Norwegian and Barents Seas, the White"
     ";;; Sea, the North Sea with the Wadden Sea, the Skagerrak, the Kattegat and"
     ";;; the Kiel Canal, the Baltic Sea with the Gulf of Bothnia, the Gulf of"
     ";;; Finland and the Gulf of Riga, the Bay of Biscay, the Celtic Sea, the"
     ";;; English Channel, the Irish Sea, the North Channel and St George's"
     ";;; Channel, the Mediterranean with the Alboran, Ligurian, Tyrrhenian,"
     ";;; Adriatic, Ionian and Aegean Seas, and the Black Sea with the Sea of"
     ";;; Azov.  The NUTS"
     ";;; 2021 level-2 regions cover 30 countries, the United Kingdom keeps the"
     ";;; 41 level-2 regions of NUTS 2016 (the last release that covers it),"
     ";;; the Ukrainian provinces and the three Moldovan development regions"
     ";;; come from GeoBoundaries ADM1, and Bosnia and Herzegovina, Kosovo,"
     ";;; Andorra, Monaco, San Marino and Vatican City are single provinces."
     ";;; Sea zones come first and partition the 8080 x 9500 canvas; land"
     ";;; polygons paint over them.  Two provinces are neighbours when they"
     ";;; share a complete polygon edge, so the international borders come from"
     ";;; the shapes."
     ";;; Enclaves and exclave rings use holes and later declarations: Brussels"
     ";;; in Flemish Brabant, the Antwerp ring in Noord-Brabant, Berlin in"
     ";;; Brandenburg, a small Bremen exclave ring in Lüneburg, Kyiv in Kyiv"
     ";;; Oblast, and San Marino and the Vatican in Italy; shared hole edges"
     ";;; make the neighbours without a link.  Hamburg shares outer boundary"
     ";;; edges.  The Warsaw Capital Region is cut out of Mazovia."
     ";;; Islands are extra rings of the same province, including Texel, the"
     ";;; Wadden islands, Zeeland's delta, Rügen, Sylt, Fehmarn, Bornholm,"
     ";;; Funen, Zealand, Lolland, Falster, Møn, the Hel peninsula, the"
     ";;; Croatian archipelago, the Greek and Ionian archipelagos, Malta's"
     ";;; islands, the Swedish skerries and the Norwegian fjord coast.  Corsica,"
     ";;; Sardinia, Sicily, the Balearic Islands, Malta, Crete and the Aegean"
     ";;; and Ionian Islands are joined to the mainland by strait links."
     ";;;"
     ";;; Inland water is cut out of the provinces that the NUTS regions give it"
     ";;; to: the IJsselmeer and the Markermeer out of Flevoland, Friesland and"
     ";;; Noord-Holland, and lakes such as Vänern, Saimaa, Balaton, Lake Geneva"
     ";;; and Bodensee out of the regions around them.  The lake outlines come"
     ";;; from Natural Earth 1:10m lakes (tools/lakes-10m.geojson); the sea"
     ";;; zone underneath shows through, and land inside a lake is put back."
     ";;; Gaps the outlines leave with no province or water outline show the"
     ";;; sea zone too; the microstates are filled by their own provinces."
     ";;;"
     ";;; Outlines adapted from Eurostat GISCO NUTS 2021 level-2 regions"
     ";;; (1:3 million generalisation), GISCO NUTS 2016 level-2 regions for the"
     ";;; United Kingdom, GISCO Countries 2020 (1:3 million) for the non-NUTS"
     ";;; countries and GeoBoundaries ADM1 for Ukraine and Moldova (clipped and"
     ";;; partitioned on the CNTR outlines, with Moldova's districts merged into"
     ";;; its three development regions), projected with an equirectangular"
     ";;; projection at standard parallel 52.15 degrees (255 pixels per degree"
     ";;; of latitude) and rounded to integer map units.  Kosovo's ring is the"
     ";;; gap left by its NUTS 2021 neighbours.  Rebuild this file with"
     ";;; tools/build_demo_map.scm; the bundled source data and the recipe are"
     ";;; in the repository (docs/contributing.org)."
     ";;;"
     ";;; Names are localised: default names are English (`language en`),"
     ";;; `own-language` gives endonym languages, and `names` holds translations"
     ";;; and exonyms.  Province data is dated: default data describes 2024"
     ";;; (country, culture, religion, inhabitants, major cities, terrain traits"
     ";;; and a nuts2021, iso3166 or development-region property); `history`"
     ";;; adds inclusive Roman (-57..475), medieval (476..1499) and"
     ";;; early-modern (1500..1829) eras.  Every province carries at least one"
     ";;; terrain trait, dominant first: land is mountainous, hilly, plateau,"
     ";;; valley, plain, forest, marsh, swamp, steppe, tundra, desert, volcanic"
     ";;; or island, and sea is rough, calm, shallow, deep, tidal, icy or reefs."
     ";;; Terrain mode colours a province by its first trait.  Population"
     ";;; figures, terrain and historical polities are approximate and"
     ";;; illustrative.")
    "\n")
   "\n"))

(define (render-map provinces)
  (string-join
   (append
    (list (map-header)
          helpers
          "\n(define provinces\n  (list")
    (map format-province provinces)
    (list "  ))\n"
          "(define links\n  (list")
    (map (lambda (link)
           (string-append "    (link-form #:left '" (symbol->string (car link))
                          " #:right '" (symbol->string (cdr link)) ")"))
         links)
    (list "  ))\n"
          (string-append
           "(cons 'map\n"
           "  (append\n"
           "    (list '(name \"Europe\")\n"
           "          '(language en)\n"
           "          '(size " (number->string map-width) " "
           (number->string map-height) ")\n"
           "          '(year 2024)\n"
           "          '(names\n"
           "             (nl \"Europa\")\n"
           "             (fr \"Europe\")\n"
           "             (de \"Europa\")\n"
           "             (fy \"Jeropa\")\n"
           "             (da \"Europa\")\n"
           "             (pl \"Europa\")\n"
           "             (es \"Europa\")\n"
           "             (it \"Europa\")\n"
           "             (pt \"Europa\")\n"
           "             (sv \"Europa\")\n"
           "             (no \"Europa\")\n"
           "             (fi \"Eurooppa\")))\n"
           "    provinces\n"
           "    links))\n")))
   "\n"))

(define (main)
  (define features (read-features))
  (define metadata (attach-traits (build-metadata)))
  (check-feature-ids features metadata)
  (define land (build-provinces features metadata))
  (define seas (attach-traits (sea-zones)))
  (check-sea-partition seas)
  (define provinces (append seas land))
  (define text (render-map provinces))
  (call-with-output-file out-path
    (lambda (port)
      (set-port-encoding! port "UTF-8")
      (put-string port text)))
  (display (string-append "wrote " out-name ": "
                          (number->string (length provinces)) " provinces, "
                          (number->string (bytevector-length (string->bytevector text "UTF-8")))
                          " bytes\n"))
  (display (string-append "land provinces: " (number->string (length land))
                          " sea zones: " (number->string (length seas)) "\n")))

(main)
