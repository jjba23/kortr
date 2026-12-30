;;; build_demo_map.scm -- build examples/demo/map.scm, the Low Countries demo map.
;;;
;;; Reads tools/nuts2-2021-level2.geojson, the bundled six-country subset of the
;;; Eurostat GISCO NUTS 2021 level-2 regions (1:3 million, EPSG:4326), and
;;; combines it with the Dutch, Belgian, Luxembourg, Danish, German and Polish
;;; metadata defined below.  The output is deterministic: running this script
;;; rewrites examples/demo/map.scm with the same bytes.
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
;;; key, nuts, name, kind, own-languages, names, country, culture, religion,
;;; inhabitants, divisions, history, polygons and holes.  Sea zones carry only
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

(define* (make-era #:key from to country culture religion inhabitants division)
  (list (cons 'from from)
        (cons 'to to)
        (cons 'country country)
        (cons 'culture culture)
        (cons 'religion religion)
        (cons 'inhabitants inhabitants)
        (cons 'division division)))

(define* (make-province #:key key (nuts #f) (name #f) (kind 'land)
                        (own-languages '()) (names '())
                        (country #f) (culture #f) (religion #f) (inhabitants #f)
                        (divisions '()) (history '())
                        (polygons '()) (holes '()))
  (list (cons 'key key)
        (cons 'nuts nuts)
        (cons 'name name)
        (cons 'kind kind)
        (cons 'own-languages own-languages)
        (cons 'names names)
        (cons 'country country)
        (cons 'culture culture)
        (cons 'religion religion)
        (cons 'inhabitants inhabitants)
        (cons 'divisions divisions)
        (cons 'history history)
        (cons 'polygons polygons)
        (cons 'holes holes)))

;; The 0.7.0 map used raw projection coordinates with
;; x = lon*255*cos(52.15)-107.174, y = 13703.745 - lat*255, rounded.
;; Shift for the wider canvas (3600 x 2880).
(define dx -140)
(define dy 1100)
(define map-width 3600)
(define map-height 2880)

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

(define (read-features)
  (table-ref (json-parse (call-with-input-file nuts-path get-string-all))
             'features 'geojson))


;;; --- history builders ---

(define (rounded-population pop fraction)
  ;; A period's population as a multiple of a thousand, never below 1000.
  (let ((value (* pop fraction)))
    (if (< value 1000)
        1000
        (* (inexact->exact (round (/ value 1000.0))) 1000))))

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
        pl-provinces)))

(define (build-provinces features provinces)
  ;; Attach the NUTS 2021 geometry to every land province.
  (define by-nuts
    (map (lambda (feature)
           (cons (table-ref (table-ref feature 'properties 'feature) 'NUTS_ID 'property)
                 feature))
         features))
  (define with-geometry
    (map (lambda (meta)
           (let* ((nuts (ref meta 'nuts))
                  (feature (let ((entry (assoc nuts by-nuts)))
                             (if entry
                                 (cdr entry)
                                 (error "no GeoJSON feature for NUTS region" nuts)))))
             (call-with-values
                 (lambda () (feature-geometry feature))
               (lambda (polygons holes)
                 (when (null? polygons)
                   (error "province has no polygon after rounding" (ref meta 'key)))
                 (set (set meta 'polygons polygons) 'holes holes)))))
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
  (map (lambda (meta)
         (set meta 'holes
              (map (lambda (hole)
                     (let ((entry (assoc (cycle-key hole) polygon-by-ring)))
                       (if entry (cdr entry) hole)))
                   (ref meta 'holes))))
       with-geometry))

(define (check-feature-ids features metadata)
  ;; Check that the GeoJSON features and the script metadata list the same NUTS
  ;; IDs, naming any missing, extra or duplicate ID.
  (define expected (delete-duplicates (map (lambda (meta) (ref meta 'nuts)) metadata)))
  (define ids (map (lambda (feature)
                     (let ((nuts (table-ref (table-ref feature 'properties 'feature)
                                            'NUTS_ID 'property)))
                       (and (string? nuts) nuts)))
                   features))
  (define named (filter string? ids))
  (define unnamed (filter (lambda (nuts) (not nuts)) ids))
  (define duplicate
    (sort (delete-duplicates
           (filter (lambda (nuts)
                     (> (count (lambda (other) (string=? other nuts)) named) 1))
                   named))
          string<?))
  (define missing (sort (filter (lambda (nuts) (not (member nuts named))) expected)
                        string<?))
  (define extra (sort (delete-duplicates
                       (filter (lambda (nuts) (not (member nuts expected))) named))
                      string<?))
  (define problems
    (append
     (if (null? unnamed)
         '()
         (list (string-append (number->string (length unnamed))
                              " feature(s) without a NUTS_ID string")))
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
    (display (string-append nuts-file-name ": " (string-join problems "; ") "\n")
             (current-error-port))
    (exit 1)))


;;; --- sea zones: a partition of the whole canvas, with land painted on top ---

(define (sea-zones)
  ;; The west strip is the North Sea.  A rectangle along the Dutch/German coast
  ;; is the Wadden Sea; the east is Skagerrak, Kattegat and the Baltic Sea.
  (list
   (make-province
    #:key 'north_sea
    #:name "The North Sea"
    #:kind 'sea
    #:names '((nl . "De Noordzee") (fr . "La Mer du Nord") (de . "Die Nordsee")
              (fy . "De Noardsee") (da . "Nordsøen"))
    #:polygons
    (list '((0 0) (1050 0) (1050 430) (1050 700) (1050 1050) (650 1050) (650 1300)
            (1050 1300) (1050 2880) (0 2880))))
   (make-province
    #:key 'wadden_sea
    #:name "The Wadden Sea"
    #:kind 'sea
    #:names '((nl . "De Waddenzee") (fr . "La Mer des Wadden")
              (de . "Das Wattenmeer") (fy . "De Waadsee") (da . "Vadehavet"))
    #:polygons
    (list '((650 1050) (1050 1050) (1050 1300) (650 1300))))
   (make-province
    #:key 'skagerrak
    #:name "Skagerrak"
    #:kind 'sea
    #:names '((nl . "Skagerrak") (fr . "Skagerrak") (de . "Skagerrak")
              (da . "Skagerrak"))
    #:polygons
    (list '((1050 0) (3600 0) (3600 430) (1050 430))))
   (make-province
    #:key 'kattegat
    #:name "Kattegat"
    #:kind 'sea
    #:names '((nl . "Kattegat") (fr . "Kattegat") (de . "Kattegat")
              (da . "Kattegat"))
    #:polygons
    (list '((1050 430) (3600 430) (3600 700) (1050 700))))
   (make-province
    #:key 'baltic_sea
    #:name "The Baltic Sea"
    #:kind 'sea
    #:names '((nl . "De Oostzee") (fr . "La Mer Baltique") (de . "Die Ostsee")
              (da . "Østersøen") (fy . "De Eastsee"))
    #:polygons
    (list '((1050 700) (3600 700) (3600 2880) (1050 2880))))))

(define links
  '(
    ;; Sea zones bordering each other.
    (north_sea . wadden_sea)
    (north_sea . skagerrak)
    (north_sea . kattegat)
    (north_sea . baltic_sea)
    (wadden_sea . baltic_sea)
    (skagerrak . kattegat)
    (kattegat . baltic_sea)
    ;; North Sea and Wadden Sea coast.
    (north_sea . noord_holland)
    (north_sea . zuid_holland)
    (north_sea . zeeland)
    (north_sea . west_vlaanderen)
    (north_sea . nordjylland)
    (north_sea . midtjylland)
    (north_sea . syddanmark)
    (wadden_sea . groningen)
    (wadden_sea . friesland)
    (wadden_sea . noord_holland)
    (wadden_sea . weser_ems)
    (wadden_sea . schleswig_holstein)
    ;; Skagerrak, Kattegat and Baltic coast.
    (skagerrak . nordjylland)
    (kattegat . nordjylland)
    (kattegat . midtjylland)
    (kattegat . sjaelland)
    (kattegat . hovedstaden)
    (baltic_sea . schleswig_holstein)
    (baltic_sea . mecklenburg_vorpommern)
    (baltic_sea . hovedstaden)
    (baltic_sea . sjaelland)
    (baltic_sea . syddanmark)
    (baltic_sea . west_pomerania)
    (baltic_sea . pomerania)
    (baltic_sea . warmia_masuria)
    ;; Danish straits: Bornholm and the islands belong to the listed regions,
    ;; while the Great Belt connects Zealand and Funen/Jutland.
    (sjaelland . syddanmark)
    (hovedstaden . sjaelland)))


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

(define (land-data-lines meta)
  (let ((history (ref meta 'history)))
    (append
     (list "      #:data"
           "      (list"
           (string-append "        '(country " (symbol->string (ref meta 'country)) ")")
           (string-append "        '(culture " (symbol->string (ref meta 'culture)) ")")
           (string-append "        '(religion " (symbol->string (ref meta 'religion)) ")")
           (string-append "        '(inhabitants "
                          (number->string (ref meta 'inhabitants)) ")")
           (string-append "        '(property nuts2021 " (ref meta 'nuts) ")"))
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
               '())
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
     ";;; The Low Countries -- Kortr's example map as a sandboxed Scheme program."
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
     ";;; The map covers the Netherlands, Belgium, Luxembourg, Denmark, Germany"
     ";;; and Poland: 84 land provinces (NUTS 2021 level 2) and five sea zones."
     ";;; Sea zones come first and partition the canvas; land polygons paint"
     ";;; over them.  Two provinces are neighbours when they share a complete"
     ";;; polygon edge, so the international borders come from the shapes."
     ";;; Enclaves and exclave rings use holes and later declarations: Brussels"
     ";;; in Flemish Brabant, the Antwerp ring in Noord-Brabant, Berlin in"
     ";;; Brandenburg and a small Bremen exclave ring in Lüneburg; shared hole"
     ";;; edges make the neighbours without a link.  Hamburg shares outer"
     ";;; boundary edges.  The Warsaw Capital Region is cut out of Mazovia."
     ";;; Islands are extra rings of the same province, including Texel, the"
     ";;; Wadden islands, Zeeland's delta, Rügen, Sylt, Fehmarn, Bornholm,"
     ";;; Funen, Zealand, Lolland, Falster, Møn and the Hel peninsula."
     ";;;"
     ";;; Outlines adapted from Eurostat GISCO NUTS 2021 level-2 regions"
     ";;; (1:3 million generalisation), projected with an equirectangular"
     ";;; projection at standard parallel 52.15 degrees (255 pixels per"
     ";;; degree of latitude) and rounded to integer map units."
     ";;; Rebuild this file with tools/build_demo_map.scm; the bundled source"
     ";;; data and the recipe are in the repository (docs/contributing.org)."
     ";;;"
     ";;; Names are localised: default names are English (`language en`),"
     ";;; `own-language` gives endonym languages, and `names` holds translations"
     ";;; and exonyms.  Province data is dated: default data describes 2024"
     ";;; (country, culture, religion, inhabitants, major cities and a"
     ";;; nuts2021 property); `history` adds inclusive Roman (-57..475),"
     ";;; medieval (476..1499) and early-modern (1500..1829) eras.  Population"
     ";;; figures and historical polities are approximate and illustrative.")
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
           "    (list '(name \"The Low Countries\")\n"
           "          '(language en)\n"
           "          '(size " (number->string map-width) " "
           (number->string map-height) ")\n"
           "          '(year 2024)\n"
           "          '(names\n"
           "             (nl \"De Lage Landen\")\n"
           "             (fr \"Les Pays-Bas\")\n"
           "             (de \"Die Niederen Lande\")\n"
           "             (fy \"De Lege Lannen\")\n"
           "             (da \"Lavlandene\")\n"
           "             (pl \"Niderlandy\")))\n"
           "    provinces\n"
           "    links))\n")))
   "\n"))

(define (main)
  (define features (read-features))
  (define metadata (build-metadata))
  (check-feature-ids features metadata)
  (define land (build-provinces features metadata))
  (define seas (sea-zones))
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
