;;; The Low Countries -- Kortr's example map as a sandboxed Scheme program.
;;;
;;; `map.scm` is evaluated in a fresh `(ice-9 sandbox)` module with pure
;;; Guile bindings, SRFI-1 and `(ice-9 match)`: no file, network, process,
;;; clock or random bindings, with time and allocation limits.  This
;;; program uses helper functions with keyword arguments (#:name style),
;;; quasiquote and list processing; its final value is the `(map ...)`
;;; datum.
;;;
;;; A pure quoted `'(map ...)` datum is still accepted by the fast static
;;; data parser (with 1-based line numbers), but this demo is a program.
;;;
;;; The map covers the Netherlands, Belgium, Luxembourg, Denmark, Germany
;;; and Poland: 84 land provinces (NUTS 2021 level 2) and five sea zones.
;;; Sea zones come first and partition the canvas; land polygons paint
;;; over them.  Two provinces are neighbours when they share a complete
;;; polygon edge, so the international borders come from the shapes.
;;; Enclaves and exclave rings use holes and later declarations: Brussels
;;; in Flemish Brabant, the Antwerp ring in Noord-Brabant, Berlin in
;;; Brandenburg and a small Bremen exclave ring in Lüneburg; shared hole
;;; edges make the neighbours without a link.  Hamburg shares outer
;;; boundary edges.  The Warsaw Capital Region is cut out of Mazovia.
;;; Islands are extra rings of the same province, including Texel, the
;;; Wadden islands, Zeeland's delta, Rügen, Sylt, Fehmarn, Bornholm,
;;; Funen, Zealand, Lolland, Falster, Møn and the Hel peninsula.
;;;
;;; Outlines adapted from Eurostat GISCO NUTS 2021 level-2 regions
;;; (1:3 million generalisation), projected with an equirectangular
;;; projection at standard parallel 52.15 degrees (255 pixels per
;;; degree of latitude) and rounded to integer map units.
;;; Rebuild this file with tools/build_demo_map.scm; the bundled source
;;; data and the recipe are in the repository (docs/contributing.org).
;;;
;;; Names are localised: default names are English (`language en`),
;;; `own-language` gives endonym languages, and `names` holds translations
;;; and exonyms.  Province data is dated: default data describes 2024
;;; (country, culture, religion, inhabitants, major cities and a
;;; nuts2021 property); `history` adds inclusive Roman (-57..475),
;;; medieval (476..1499) and early-modern (1500..1829) eras.  Population
;;; figures and historical polities are approximate and illustrative.

; --- helpers available to the map program ---

;;; Helpers use keyword arguments (#:name style) so each map definition
;;; reads as named fields instead of a long line of positional values.
;;; Every helper checks its keywords and reports the missing or unknown one.

(define (keyword-args where args allowed)
  (let loop ((rest args) (options '()))
    (cond
      ((null? rest) options)
      ((or (not (pair? rest)) (null? (cdr rest)))
       (error "keyword argument needs a value" where rest))
      ((not (memq (car rest) allowed))
       (error "unknown keyword argument" where (car rest)))
      (else
       (loop (cddr rest) (cons (cons (car rest) (cadr rest)) options))))))

(define (required-keyword where options keyword)
  (let ((entry (assq keyword options)))
    (if entry (cdr entry) (error "missing keyword argument" where keyword))))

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


(define provinces
  (list
    (province-form
      #:key 'north_sea
      #:name "The North Sea"
      #:kind 'sea
      #:names '((nl . "De Noordzee") (fr . "La Mer du Nord") (de . "Die Nordsee") (fy . "De Noardsee") (da . "Nordsøen"))
      #:polygons '(
        (0 0 1050 0 1050 430 1050 700 1050 1050 650 1050 650 1300 1050 1300 1050 2880 0 2880)
      )
    )
    (province-form
      #:key 'wadden_sea
      #:name "The Wadden Sea"
      #:kind 'sea
      #:names '((nl . "De Waddenzee") (fr . "La Mer des Wadden") (de . "Das Wattenmeer") (fy . "De Waadsee") (da . "Vadehavet"))
      #:polygons '(
        (650 1050 1050 1050 1050 1300 650 1300)
      )
    )
    (province-form
      #:key 'skagerrak
      #:name "Skagerrak"
      #:kind 'sea
      #:names '((nl . "Skagerrak") (fr . "Skagerrak") (de . "Skagerrak") (da . "Skagerrak"))
      #:polygons '(
        (1050 0 3600 0 3600 430 1050 430)
      )
    )
    (province-form
      #:key 'kattegat
      #:name "Kattegat"
      #:kind 'sea
      #:names '((nl . "Kattegat") (fr . "Kattegat") (de . "Kattegat") (da . "Kattegat"))
      #:polygons '(
        (1050 430 3600 430 3600 700 1050 700)
      )
    )
    (province-form
      #:key 'baltic_sea
      #:name "The Baltic Sea"
      #:kind 'sea
      #:names '((nl . "De Oostzee") (fr . "La Mer Baltique") (de . "Die Ostsee") (da . "Østersøen") (fy . "De Eastsee"))
      #:polygons '(
        (1050 700 3600 700 3600 2880 1050 2880)
      )
    )
    (province-form
      #:key 'groningen
      #:name "Groningen"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Groningen") (fy . "Grins") (de . "Groningen"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 596000)
        '(property nuts2021 NL11)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Groningen"
          #:inhabitants 241000
          #:role 'provincial-capital
          #:names '((nl . "Groningen") (fy . "Grins"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Midden-Groningen"
          #:inhabitants 61000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Veendam"
          #:inhabitants 27000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Stadskanaal"
          #:inhabitants 32000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'frisia
          #:culture 'frisian
          #:religion 'germanic-pagan
          #:inhabitants 3000
          #:division-kind 'tribe
          #:local-kind 'tribe
          #:name "Frisii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'frisia
          #:culture 'frisian
          #:religion 'catholic
          #:inhabitants 12000
          #:division-kind 'lordship
          #:local-kind 'lordship
          #:name "Groningen"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 60000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Stad en Lande"
        )
      )
      #:polygons '(
        (820 1171 822 1175 825 1173 827 1174 829 1177 829 1185 833 1199 838 1205 853 1211 862 1212 861 1219 863 1223 879 1228 881 1227 881 1230 882 1242 879 1246 876 1254 877 1258 880 1260 879 1269 882 1287 879 1294 876 1304 862 1326 863 1330 860 1330 854 1322 851 1321 855 1311 850 1307 840 1294 838 1290 819 1271 807 1259 800 1258 791 1261 774 1239 767 1237 756 1244 752 1250 746 1265 741 1265 738 1264 737 1263 735 1261 733 1260 729 1260 724 1259 721 1256 719 1254 719 1248 723 1239 727 1234 726 1230 726 1228 731 1220 732 1216 736 1210 736 1202 728 1201 719 1194 718 1189 722 1184 732 1183 740 1187 749 1183 809 1170)
        (768 1155 766 1157 763 1151 765 1148 768 1147 770 1149 772 1152 768 1153)
        (786 1155 785 1157 782 1155 783 1154 781 1151 782 1150 784 1150 785 1151 784 1154)
      )
    )
    (province-form
      #:key 'friesland
      #:name "Friesland"
      #:kind 'land
      #:own-languages '(fy)
      #:names '((fy . "Fryslân") (nl . "Friesland") (de . "Friesland"))
      #:data
      (list
        '(country netherlands)
        '(culture frisian)
        '(religion secular)
        '(inhabitants 660000)
        '(property nuts2021 NL12)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Leeuwarden"
          #:inhabitants 127000
          #:role 'provincial-capital
          #:names '((fy . "Ljouwert"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Súdwest-Fryslân"
          #:inhabitants 89000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Smallingerland"
          #:inhabitants 56000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Heerenveen"
          #:inhabitants 51000
          #:role 'city
          #:names '((fy . "It Hearrenfean"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'frisia
          #:culture 'frisian
          #:religion 'germanic-pagan
          #:inhabitants 3000
          #:division-kind 'tribe
          #:local-kind 'tribe
          #:name "Frisii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'frisia
          #:culture 'frisian
          #:religion 'catholic
          #:inhabitants 13000
          #:division-kind 'lordship
          #:local-kind 'lordship
          #:name "Frisian Freedom"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'frisian
          #:religion 'protestant
          #:inhabitants 66000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Friesland"
        )
      )
      #:polygons '(
        (724 1259 729 1260 733 1260 735 1261 737 1263 738 1264 741 1265 740 1268 749 1272 749 1281 757 1294 758 1296 754 1305 749 1309 744 1312 738 1308 731 1308 724 1317 710 1326 701 1330 700 1333 696 1335 691 1335 689 1333 687 1330 681 1331 679 1333 673 1339 663 1335 660 1338 659 1339 658 1335 657 1334 655 1333 653 1330 649 1329 649 1331 647 1330 646 1331 639 1332 638 1333 637 1335 635 1338 634 1339 616 1343 594 1349 588 1341 582 1333 579 1329 573 1321 569 1310 568 1309 563 1294 562 1290 561 1289 573 1278 581 1271 589 1269 593 1265 594 1264 594 1261 597 1259 598 1258 599 1255 600 1250 600 1244 605 1233 609 1230 616 1224 618 1222 627 1212 675 1190 696 1186 722 1184 718 1189 719 1194 728 1201 736 1202 736 1210 732 1216 731 1220 726 1228 726 1230 727 1234 723 1239 719 1248 719 1254 721 1256)
        (571 1196 565 1200 560 1198 563 1191 567 1188 616 1175 618 1175 620 1176 620 1178 616 1179 610 1182 608 1185 596 1186 587 1192)
        (653 1171 657 1171 681 1169 686 1169 686 1171 682 1172 677 1172 674 1174 661 1177 657 1177 649 1176 645 1179 642 1180 636 1180 632 1177 631 1174 632 1173 636 1169 638 1169 642 1170)
        (717 1169 715 1171 712 1168 713 1164 717 1161 748 1158 748 1159 731 1167 721 1168)
        (523 1233 522 1234 517 1233 514 1236 512 1236 512 1235 513 1232 516 1230 540 1212 545 1210 548 1211 548 1212 532 1220 530 1227 526 1230)
        (576 1224 576 1225 573 1225 574 1223)
      )
    )
    (province-form
      #:key 'drenthe
      #:name "Drenthe"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Drenthe") (fy . "Drinte") (de . "Drenthe"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 502000)
        '(property nuts2021 NL13)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Assen"
          #:inhabitants 69000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Emmen"
          #:inhabitants 107000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Hoogeveen"
          #:inhabitants 56000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Meppel"
          #:inhabitants 35000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'saxonia
          #:culture 'saxon
          #:religion 'germanic-pagan
          #:inhabitants 3000
          #:division-kind 'tribe
          #:local-kind 'tribe
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'drenthe
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 10000
          #:division-kind 'lordship
          #:local-kind 'lordship
          #:name "Drenthe"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 50000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Drenthe"
        )
      )
      #:polygons '(
        (774 1239 791 1261 800 1258 807 1259 819 1271 838 1290 840 1294 850 1307 855 1311 851 1321 854 1322 860 1330 863 1330 861 1333 859 1337 859 1343 859 1348 859 1351 857 1380 856 1381 854 1382 849 1381 845 1379 837 1381 829 1377 815 1378 808 1379 803 1384 801 1378 790 1373 777 1375 772 1379 772 1387 765 1385 762 1386 759 1384 752 1387 748 1380 742 1373 733 1374 725 1369 718 1371 711 1352 717 1348 723 1341 716 1333 710 1326 724 1317 731 1308 738 1308 744 1312 749 1309 754 1305 758 1296 757 1294 749 1281 749 1272 740 1268 741 1265 746 1265 752 1250 756 1244 767 1237)
      )
    )
    (province-form
      #:key 'overijssel
      #:name "Overijssel"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Overijssel") (fy . "Oerisel") (de . "Overijssel"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 1184000)
        '(property nuts2021 NL21)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Zwolle"
          #:inhabitants 132000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Enschede"
          #:inhabitants 161000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Hengelo"
          #:inhabitants 81000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Almelo"
          #:inhabitants 74000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'saxonia
          #:culture 'saxon
          #:religion 'germanic-pagan
          #:inhabitants 6000
          #:division-kind 'tribe
          #:local-kind 'tribe
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'oversticht
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 24000
          #:division-kind 'lordship
          #:local-kind 'lordship
          #:name "Oversticht"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 118000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Overijssel"
        )
      )
      #:polygons '(
        (716 1333 723 1341 717 1348 711 1352 718 1371 725 1369 733 1374 742 1373 748 1380 752 1387 759 1384 762 1386 765 1385 772 1387 772 1379 777 1375 790 1373 801 1378 803 1384 805 1387 805 1394 809 1399 800 1404 801 1412 801 1420 811 1426 824 1427 838 1432 842 1431 845 1425 847 1426 850 1434 854 1441 857 1443 859 1448 859 1454 852 1471 854 1477 858 1482 853 1486 846 1487 840 1497 834 1499 830 1503 828 1508 826 1513 811 1514 796 1511 796 1508 797 1503 793 1500 788 1501 784 1498 768 1498 757 1482 751 1481 743 1486 718 1485 715 1485 715 1481 712 1479 708 1468 703 1462 704 1455 706 1453 704 1450 710 1447 712 1444 709 1439 710 1434 709 1431 707 1424 698 1415 693 1416 687 1421 680 1422 674 1412 670 1412 668 1402 663 1397 657 1395 657 1389 681 1387 691 1383 694 1379 682 1372 686 1366 679 1351 669 1344 663 1343 660 1338 663 1335 673 1339 679 1333 681 1331 687 1330 689 1333 691 1335 696 1335 700 1333 701 1330 710 1326)
      )
    )
    (province-form
      #:key 'flevoland
      #:name "Flevoland"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Flevoland") (fy . "Flevolân") (de . "Flevoland"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 444000)
        '(property nuts2021 NL23)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Lelystad"
          #:inhabitants 82000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Almere"
          #:inhabitants 222000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Dronten"
          #:inhabitants 42000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Zeewolde"
          #:inhabitants 23000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'frisia
          #:culture 'frisian
          #:religion 'germanic-pagan
          #:inhabitants 3000
          #:division-kind 'tribe
          #:local-kind 'tribe
          #:name "Frisii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'frisia
          #:culture 'frisian
          #:religion 'catholic
          #:inhabitants 9000
          #:division-kind 'lordship
          #:local-kind 'lordship
          #:name "Flevoland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 44000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Flevoland"
        )
      )
      #:polygons '(
        (660 1338 663 1343 669 1344 679 1351 686 1366 682 1372 694 1379 691 1383 681 1387 657 1389 657 1395 663 1397 668 1402 670 1412 667 1422 664 1425 663 1430 660 1434 638 1450 627 1452 618 1474 598 1480 588 1470 577 1462 570 1461 558 1462 548 1450 548 1445 557 1438 559 1438 564 1438 559 1425 553 1417 551 1414 548 1405 545 1396 547 1395 556 1390 559 1388 575 1379 576 1371 577 1370 580 1367 582 1367 592 1371 594 1349 616 1343 634 1339 635 1338 637 1335 638 1333 639 1332 646 1331 647 1330 649 1331 649 1329 653 1330 655 1333 657 1334 658 1335 659 1339)
      )
    )
    (province-form
      #:key 'gelderland
      #:name "Gelderland"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Gelderland") (fy . "Gelderlân") (de . "Geldern"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 2134000)
        '(property nuts2021 NL22)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Arnhem"
          #:inhabitants 167000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Nijmegen"
          #:inhabitants 187000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Apeldoorn"
          #:inhabitants 166000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Ede"
          #:inhabitants 122000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 11000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Batavorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_gelderland
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 43000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Gelderland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 213000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Gelderland"
        )
      )
      #:polygons '(
        (674 1412 680 1422 687 1421 693 1416 698 1415 707 1424 709 1431 710 1434 709 1439 712 1444 710 1447 704 1450 706 1453 704 1455 703 1462 708 1468 712 1479 715 1481 715 1485 718 1485 743 1486 751 1481 757 1482 768 1498 784 1498 788 1501 793 1500 797 1503 796 1508 796 1511 811 1514 808 1523 801 1526 799 1531 800 1533 809 1537 821 1546 821 1552 817 1555 813 1563 805 1570 797 1565 765 1580 753 1577 753 1578 755 1581 755 1588 749 1586 746 1582 740 1582 736 1576 724 1577 718 1569 712 1571 716 1579 716 1583 702 1579 693 1585 686 1587 685 1591 689 1601 684 1608 682 1609 679 1607 674 1601 671 1602 671 1606 653 1606 639 1595 635 1590 629 1588 619 1590 612 1587 609 1591 605 1592 598 1590 593 1598 591 1606 582 1610 555 1611 557 1606 556 1602 551 1598 546 1599 535 1589 539 1589 540 1586 535 1583 535 1580 543 1579 544 1576 553 1571 559 1561 563 1553 568 1554 572 1550 586 1555 591 1552 604 1548 611 1548 630 1558 633 1555 632 1551 628 1542 627 1535 623 1530 621 1519 620 1518 617 1523 614 1525 609 1523 614 1509 613 1508 610 1502 605 1500 603 1492 598 1488 598 1480 618 1474 627 1452 638 1450 660 1434 663 1430 664 1425 667 1422 670 1412)
      )
    )
    (province-form
      #:key 'utrecht
      #:name "Utrecht"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Utrecht") (fy . "Utert") (de . "Utrecht"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 1388000)
        '(property nuts2021 NL31)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Utrecht"
          #:inhabitants 374000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Amersfoort"
          #:inhabitants 161000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Veenendaal"
          #:inhabitants 69000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Zeist"
          #:inhabitants 66000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 7000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Batavorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'prince_bishopric_of_utrecht
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 28000
          #:division-kind 'prince-bishopric
          #:local-kind 'prince-bishopric
          #:name "Prince-Bishopric of Utrecht"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 139000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Utrecht"
        )
      )
      #:polygons '(
        (539 1467 539 1470 541 1472 540 1476 543 1483 541 1495 544 1500 565 1498 576 1473 588 1470 598 1480 598 1488 603 1492 605 1500 610 1502 613 1508 614 1509 609 1523 614 1525 617 1523 620 1518 621 1519 623 1530 627 1535 628 1542 632 1551 633 1555 630 1558 611 1548 604 1548 591 1552 586 1555 572 1550 568 1554 563 1553 559 1561 545 1555 544 1551 542 1550 539 1551 535 1550 530 1553 526 1554 522 1558 516 1560 508 1545 512 1541 505 1539 512 1527 509 1525 507 1518 505 1512 508 1508 512 1508 515 1508 516 1502 505 1492 503 1486 509 1484 515 1479 521 1479 524 1473 530 1472)
      )
    )
    (province-form
      #:key 'noord_holland
      #:name "North Holland"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Noord-Holland") (fy . "Noard-Holland") (de . "Nordholland"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 2976000)
        '(property nuts2021 NL32)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Haarlem"
          #:inhabitants 167000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Amsterdam"
          #:inhabitants 922000
          #:role 'national-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Zaanstad"
          #:inhabitants 158000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Haarlemmermeer"
          #:inhabitants 162000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'frisia
          #:culture 'frisian
          #:religion 'germanic-pagan
          #:inhabitants 15000
          #:division-kind 'tribe
          #:local-kind 'tribe
          #:name "Frisii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_holland
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 60000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Holland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 298000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Holland"
        )
      )
      #:polygons '(
        (569 1310 573 1321 579 1329 582 1333 588 1341 594 1349 592 1371 582 1367 580 1367 577 1370 576 1371 575 1379 559 1388 556 1390 547 1395 545 1396 548 1405 551 1414 553 1417 559 1425 564 1438 559 1438 557 1438 548 1445 548 1450 558 1462 570 1461 577 1462 588 1470 576 1473 565 1498 544 1500 541 1495 543 1483 540 1476 541 1472 539 1470 539 1467 530 1472 524 1473 521 1479 515 1479 509 1484 503 1486 501 1486 500 1486 498 1488 495 1489 494 1491 493 1490 490 1484 476 1489 466 1487 468 1475 474 1464 466 1464 456 1460 466 1432 466 1427 470 1424 469 1421 474 1398 480 1351 486 1333 489 1320 491 1303 493 1299 504 1299 503 1305 505 1310 517 1317 525 1313 531 1306 542 1305 555 1294 561 1289 562 1290 563 1294 568 1309)
        (507 1281 501 1288 499 1287 499 1289 497 1291 491 1293 490 1289 490 1283 490 1278 491 1273 494 1268 496 1264 502 1255 504 1254 504 1252 510 1242 513 1242 521 1254 520 1257 519 1264 520 1266 519 1269 515 1272 515 1275 513 1278 511 1281)
      )
    )
    (province-form
      #:key 'zuid_holland
      #:name "South Holland"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Zuid-Holland") (fy . "Súd-Holland") (de . "Südholland"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 3805000)
        '(property nuts2021 NL33)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Den Haag"
          #:inhabitants 566000
          #:role 'seat-of-government
          #:names '((en . "The Hague") (fr . "La Haye") (de . "Den Haag"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Rotterdam"
          #:inhabitants 672000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Leiden"
          #:inhabitants 130000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Dordrecht"
          #:inhabitants 122000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 19000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Batavorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_holland
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 76000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Holland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 380000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Holland"
        )
      )
      #:polygons '(
        (456 1460 466 1464 474 1464 468 1475 466 1487 476 1489 490 1484 493 1490 494 1491 495 1489 498 1488 500 1486 501 1486 503 1486 505 1492 516 1502 515 1508 512 1508 508 1508 505 1512 507 1518 509 1525 512 1527 505 1539 512 1541 508 1545 516 1560 522 1558 526 1554 530 1553 535 1550 539 1551 542 1550 544 1551 545 1555 559 1561 553 1571 544 1576 543 1579 535 1580 535 1583 540 1586 539 1589 535 1589 522 1588 513 1594 501 1596 497 1599 493 1607 485 1614 480 1615 476 1617 460 1622 445 1618 433 1631 423 1634 417 1634 402 1624 387 1621 380 1605 370 1602 360 1608 354 1605 357 1601 357 1593 358 1590 379 1582 384 1588 389 1583 384 1573 387 1565 376 1563 373 1554 375 1550 379 1547 390 1549 399 1544 404 1536 410 1530 428 1508 437 1496 442 1488 443 1486 448 1476)
      )
    )
    (province-form
      #:key 'zeeland
      #:name "Zeeland"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Zeeland") (fy . "Seelân") (de . "Seeland"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 391000)
        '(property nuts2021 NL34)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Middelburg"
          #:inhabitants 50000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Vlissingen"
          #:inhabitants 45000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Goes"
          #:inhabitants 39000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Terneuzen"
          #:inhabitants 55000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 3000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Menapiorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_zeeland
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 8000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Zeeland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'dutch_republic
          #:culture 'dutch
          #:religion 'protestant
          #:inhabitants 39000
          #:division-kind 'province
          #:local-kind 'province
          #:name "Zeeland"
        )
      )
      #:polygons '(
        (380 1605 387 1621 402 1624 417 1634 415 1637 410 1641 409 1645 415 1658 413 1670 421 1689 421 1699 422 1703 417 1703 411 1697 401 1697 391 1694 374 1683 368 1686 362 1697 349 1699 336 1692 328 1683 320 1686 311 1685 292 1665 294 1659 312 1648 353 1645 360 1651 361 1660 383 1668 396 1686 402 1688 412 1685 412 1675 407 1669 390 1663 378 1650 380 1647 388 1644 399 1644 396 1637 398 1634 403 1633 402 1628 396 1629 388 1638 375 1641 363 1637 358 1628 351 1623 336 1628 332 1626 330 1623 330 1617 333 1613 348 1610 354 1605 360 1608 370 1602)
        (329 1704 342 1712 345 1710 350 1713 356 1713 372 1705 374 1697 377 1696 382 1697 387 1705 398 1710 398 1707 404 1710 404 1705 409 1703 415 1710 404 1725 388 1736 380 1737 375 1741 370 1744 367 1743 362 1747 360 1746 361 1743 356 1745 346 1744 346 1734 345 1732 315 1721 313 1725 304 1726 304 1734 303 1736 291 1737 282 1729 279 1719 282 1713 279 1704 288 1700 304 1695)
        (330 1640 330 1642 329 1640 332 1636 333 1635 334 1636 332 1639)
      )
    )
    (province-form
      #:key 'noord_brabant
      #:name "North Brabant"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Noord-Brabant") (fy . "Noard-Brabân") (de . "Nordbrabant"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 2626000)
        '(property nuts2021 NL41)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "'s-Hertogenbosch"
          #:inhabitants 161000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Eindhoven"
          #:inhabitants 247000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Tilburg"
          #:inhabitants 228000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Breda"
          #:inhabitants 188000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 13000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Tungrorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brabant
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 53000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'spanish_netherlands
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 263000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
      )
      #:polygons '(
        (612 1587 619 1590 629 1588 635 1590 639 1595 653 1606 671 1606 675 1614 685 1618 686 1632 695 1641 698 1655 696 1657 692 1654 678 1658 666 1654 672 1683 680 1700 672 1708 667 1710 640 1719 633 1729 632 1740 624 1742 622 1731 616 1724 613 1723 600 1732 590 1729 587 1732 572 1732 571 1730 573 1721 566 1716 562 1718 561 1720 556 1718 556 1710 554 1708 553 1706 546 1698 551 1689 548 1680 543 1678 540 1675 537 1678 535 1686 524 1698 517 1693 502 1694 500 1692 500 1689 508 1690 508 1685 510 1677 505 1672 498 1671 496 1672 495 1674 494 1675 493 1675 491 1679 489 1680 487 1683 483 1685 483 1690 469 1689 463 1690 462 1685 464 1677 454 1677 440 1684 441 1688 439 1693 446 1703 446 1705 438 1708 433 1707 430 1703 422 1703 421 1699 421 1689 413 1670 415 1658 409 1645 410 1641 415 1637 417 1634 423 1634 433 1631 445 1618 460 1622 476 1617 480 1615 485 1614 493 1607 497 1599 501 1596 513 1594 522 1588 535 1589 546 1599 551 1598 556 1602 557 1606 555 1611 582 1610 591 1606 593 1598 598 1590 605 1592 609 1591)
      )
      #:holes '(
        (526 1689 524 1689 522 1688 523 1686 525 1686)
      )
    )
    (province-form
      #:key 'limburg
      #:name "Limburg"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Limburg") (de . "Limburg"))
      #:data
      (list
        '(country netherlands)
        '(culture dutch)
        '(religion secular)
        '(inhabitants 1128000)
        '(property nuts2021 NL42)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Maastricht"
          #:inhabitants 121000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Venlo"
          #:inhabitants 103000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Sittard-Geleen"
          #:inhabitants 91000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Heerlen"
          #:inhabitants 86000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 6000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Tungrorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_limburg
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 23000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Limburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'spanish_netherlands
          #:culture 'dutch
          #:religion 'catholic
          #:inhabitants 113000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Limburg"
        )
      )
      #:polygons '(
        (679 1607 682 1609 684 1608 685 1610 691 1611 697 1615 696 1619 698 1627 709 1632 706 1644 716 1654 725 1668 726 1680 724 1696 726 1697 726 1700 727 1706 718 1715 711 1729 703 1737 704 1741 703 1743 703 1747 705 1754 707 1755 717 1750 719 1752 715 1754 718 1758 718 1760 707 1764 698 1774 692 1777 685 1789 682 1789 678 1783 672 1786 672 1791 676 1799 676 1805 684 1802 695 1803 693 1810 695 1815 705 1821 703 1836 696 1838 694 1846 690 1849 695 1856 695 1861 689 1862 688 1861 687 1860 685 1859 684 1860 682 1861 681 1861 679 1862 678 1861 677 1861 676 1862 675 1861 674 1858 670 1859 668 1861 667 1859 665 1860 662 1861 659 1858 658 1858 657 1855 656 1854 655 1855 652 1858 651 1861 649 1860 648 1859 644 1861 642 1861 644 1854 643 1847 638 1844 636 1836 637 1832 642 1828 644 1822 648 1821 653 1811 649 1808 654 1801 655 1797 656 1793 654 1790 656 1784 660 1783 660 1776 665 1773 662 1769 668 1762 665 1757 657 1759 656 1753 653 1751 639 1751 636 1748 624 1742 632 1740 633 1729 640 1719 667 1710 672 1708 680 1700 672 1683 666 1654 678 1658 692 1654 696 1657 698 1655 695 1641 686 1632 685 1618 675 1614 671 1606 671 1602 674 1601)
      )
    )
    (province-form
      #:key 'antwerpen
      #:name "Antwerp"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Antwerpen") (fr . "Anvers") (de . "Antwerpen"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 1926000)
        '(property nuts2021 BE21)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Antwerpen"
          #:inhabitants 530000
          #:role 'provincial-capital
          #:names '((fr . "Anvers") (en . "Antwerp") (de . "Antwerpen"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Mechelen"
          #:inhabitants 88000
          #:role 'city
          #:names '((fr . "Malines"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Turnhout"
          #:inhabitants 46000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Brasschaat"
          #:inhabitants 38000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 10000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Nerviorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brabant
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 39000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 193000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
      )
      #:polygons '(
        (508 1685 508 1690 500 1689 500 1692 502 1694 517 1693 524 1698 535 1686 537 1678 540 1675 543 1678 548 1680 551 1689 546 1698 553 1706 554 1708 556 1710 556 1718 561 1720 562 1718 566 1716 573 1721 571 1730 572 1732 569 1736 569 1743 576 1752 576 1761 572 1764 568 1763 564 1768 556 1769 549 1777 537 1780 532 1790 529 1788 507 1796 502 1789 490 1795 485 1793 474 1796 471 1801 465 1798 461 1801 456 1797 453 1801 449 1798 441 1799 437 1793 433 1794 423 1788 416 1789 409 1788 409 1784 406 1773 412 1768 427 1767 430 1763 430 1754 427 1746 425 1733 429 1726 422 1721 421 1712 417 1708 414 1707 413 1704 417 1703 422 1703 430 1703 433 1707 438 1708 446 1705 446 1703 439 1693 441 1688 440 1684 454 1677 464 1677 462 1685 463 1690 469 1689 483 1690 483 1685 487 1683 489 1680 491 1679 493 1675 494 1675 495 1674 496 1672 498 1671 505 1672 510 1677)
        (526 1689 524 1689 522 1688 523 1686 525 1686)
      )
    )
    (province-form
      #:key 'limburg_be
      #:name "Limburg"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Limburg") (fr . "Limbourg") (de . "Limburg"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 897000)
        '(property nuts2021 BE22)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Hasselt"
          #:inhabitants 80000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Genk"
          #:inhabitants 66000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Sint-Truiden"
          #:inhabitants 41000
          #:role 'city
          #:names '((fr . "Saint-Trond"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Lommel"
          #:inhabitants 35000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 4000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Tungrorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_limburg
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 18000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Limburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 90000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Limburg"
        )
      )
      #:polygons '(
        (622 1731 624 1742 636 1748 639 1751 653 1751 656 1753 657 1759 665 1757 668 1762 662 1769 665 1773 660 1776 660 1783 656 1784 654 1790 656 1793 655 1797 654 1801 649 1808 653 1811 648 1821 644 1822 642 1828 637 1832 636 1836 638 1844 643 1847 638 1849 634 1854 618 1861 616 1865 611 1868 608 1866 606 1870 603 1870 600 1869 596 1864 590 1864 583 1870 579 1868 575 1871 572 1868 570 1870 563 1870 563 1874 560 1876 551 1873 553 1867 552 1863 553 1854 557 1849 556 1844 557 1837 560 1831 563 1828 564 1823 556 1819 548 1821 544 1819 543 1815 549 1803 554 1799 554 1794 558 1792 555 1788 550 1787 545 1794 532 1790 537 1780 549 1777 556 1769 564 1768 568 1763 572 1764 576 1761 576 1752 569 1743 569 1736 572 1732 587 1732 590 1729 600 1732 613 1723 616 1724)
        (657 1855 658 1858 659 1858 662 1861 665 1860 667 1859 668 1861 670 1859 674 1858 675 1861 677 1866 674 1872 663 1872 657 1863 647 1863 642 1861 644 1861 648 1859 649 1860 651 1861 652 1858 655 1855 656 1854)
      )
    )
    (province-form
      #:key 'oost_vlaanderen
      #:name "East Flanders"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Oost-Vlaanderen") (fr . "Flandre-Orientale") (de . "Ostflandern"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 1572000)
        '(property nuts2021 BE23)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Gent"
          #:inhabitants 268000
          #:role 'provincial-capital
          #:names '((fr . "Gand") (en . "Ghent"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Aalst"
          #:inhabitants 88000
          #:role 'city
          #:names '((fr . "Alost"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Sint-Niklaas"
          #:inhabitants 80000
          #:role 'city
          #:names '((fr . "Saint-Nicolas"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Dendermonde"
          #:inhabitants 46000
          #:role 'city
          #:names '((fr . "Termonde"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 8000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Menapiorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_flanders
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 31000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Flanders"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 157000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Flanders"
        )
      )
      #:polygons '(
        (425 1733 427 1746 430 1754 430 1763 427 1767 412 1768 406 1773 409 1784 409 1788 416 1789 413 1801 409 1803 404 1802 402 1807 403 1812 403 1817 400 1819 394 1817 394 1822 391 1824 392 1829 386 1840 389 1842 390 1845 388 1852 376 1858 371 1856 368 1861 371 1864 370 1867 362 1867 360 1863 353 1864 350 1862 344 1863 340 1856 335 1857 333 1855 328 1857 322 1869 307 1867 307 1863 305 1859 298 1860 294 1858 304 1849 302 1845 302 1841 294 1833 296 1828 295 1824 290 1824 288 1821 290 1817 293 1815 289 1810 290 1803 292 1799 290 1790 291 1787 274 1774 276 1772 277 1772 278 1770 280 1770 281 1769 282 1768 282 1766 283 1765 286 1761 285 1760 287 1758 283 1751 279 1750 282 1747 280 1741 284 1737 282 1729 291 1737 303 1736 304 1734 304 1726 313 1725 315 1721 345 1732 346 1734 346 1744 356 1745 361 1743 360 1746 362 1747 367 1743 370 1744 375 1741 380 1737 388 1736 404 1725 415 1710 417 1708 421 1712 422 1721 429 1726)
      )
    )
    (province-form
      #:key 'vlaams_brabant
      #:name "Flemish Brabant"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "Vlaams-Brabant") (fr . "Brabant flamand") (de . "Flämisch-Brabant"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 1196000)
        '(property nuts2021 BE24)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Leuven"
          #:inhabitants 102000
          #:role 'provincial-capital
          #:names '((fr . "Louvain") (en . "Louvain"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Vilvoorde"
          #:inhabitants 46000
          #:role 'city
          #:names '((fr . "Vilvorde"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Halle"
          #:inhabitants 41000
          #:role 'city
          #:names '((fr . "Hal"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Aarschot"
          #:inhabitants 30000
          #:role 'city
          #:names '((fr . "Aarschot"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 6000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Nerviorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brabant
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 24000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 120000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
      )
      #:polygons '(
        (558 1792 554 1794 554 1799 549 1803 543 1815 544 1819 548 1821 556 1819 564 1823 563 1828 560 1831 557 1837 556 1844 557 1849 553 1854 552 1863 553 1867 551 1873 546 1873 543 1869 542 1865 538 1862 532 1858 523 1864 521 1862 520 1858 510 1859 502 1850 497 1848 491 1852 480 1851 479 1857 481 1861 478 1864 473 1864 472 1859 468 1863 462 1865 461 1868 456 1864 456 1862 453 1861 438 1867 436 1871 431 1867 430 1870 428 1871 425 1876 421 1875 417 1877 408 1873 403 1868 394 1874 391 1872 388 1876 369 1878 365 1877 362 1872 362 1867 370 1867 371 1864 368 1861 371 1856 376 1858 388 1852 390 1845 389 1842 386 1840 392 1829 391 1824 394 1822 394 1817 400 1819 403 1817 403 1812 402 1807 404 1802 409 1803 413 1801 416 1789 423 1788 433 1794 437 1793 441 1799 449 1798 453 1801 456 1797 461 1801 465 1798 471 1801 474 1796 485 1793 490 1795 502 1789 507 1796 529 1788 532 1790 545 1794 550 1787 555 1788)
      )
      #:holes '(
        (453 1845 450 1847 454 1851 438 1858 431 1855 426 1848 421 1847 419 1844 423 1838 423 1833 426 1827 441 1821 446 1828 446 1833 451 1837)
      )
    )
    (province-form
      #:key 'west_vlaanderen
      #:name "West Flanders"
      #:kind 'land
      #:own-languages '(nl)
      #:names '((nl . "West-Vlaanderen") (fr . "Flandre-Occidentale") (de . "Westflandern"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 1226000)
        '(property nuts2021 BE25)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Brugge"
          #:inhabitants 118000
          #:role 'provincial-capital
          #:names '((fr . "Bruges") (en . "Bruges"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Kortrijk"
          #:inhabitants 78000
          #:role 'city
          #:names '((fr . "Courtrai"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Oostende"
          #:inhabitants 72000
          #:role 'city
          #:names '((fr . "Ostende"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente
          #:name "Roeselare"
          #:inhabitants 64000
          #:role 'city
          #:names '((fr . "Roulers"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 6000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Menapiorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_flanders
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 25000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Flanders"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 123000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Flanders"
        )
      )
      #:polygons '(
        (279 1704 282 1713 279 1719 282 1729 284 1737 280 1741 282 1747 279 1750 283 1751 287 1758 285 1760 286 1761 283 1765 282 1766 282 1768 281 1769 280 1770 278 1770 277 1772 276 1772 274 1774 291 1787 290 1790 292 1799 290 1803 289 1810 293 1815 290 1817 288 1821 290 1824 295 1824 296 1828 294 1833 302 1841 302 1845 304 1849 294 1858 286 1864 278 1872 273 1870 273 1867 270 1862 264 1862 257 1859 250 1861 245 1853 240 1852 238 1855 225 1856 224 1849 222 1848 215 1851 215 1856 209 1861 199 1862 198 1867 201 1873 198 1870 194 1871 190 1868 188 1862 181 1854 178 1847 174 1846 165 1845 160 1837 161 1821 159 1819 164 1811 160 1802 156 1798 151 1776 160 1771 168 1766 172 1764 174 1763 176 1762 183 1757 240 1719 246 1716 250 1714 249 1709 251 1707 253 1706 257 1707 258 1709 258 1712 262 1711 268 1708)
      )
    )
    (province-form
      #:key 'brabant_wallon
      #:name "Walloon Brabant"
      #:kind 'land
      #:own-languages '(fr)
      #:names '((fr . "Brabant wallon") (nl . "Waals-Brabant") (de . "Wallonisch-Brabant"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 414000)
        '(property nuts2021 BE31)
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Wavre"
          #:inhabitants 35000
          #:role 'provincial-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Ottignies-Louvain-la-Neuve"
          #:inhabitants 31000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Braine-l'Alleud"
          #:inhabitants 40000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Nivelles"
          #:inhabitants 29000
          #:role 'city
          #:names '((nl . "Nijvel"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 3000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Nerviorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brabant
          #:culture 'walloon
          #:religion 'catholic
          #:inhabitants 8000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'walloon
          #:religion 'catholic
          #:inhabitants 41000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
      )
      #:polygons '(
        (394 1874 403 1868 408 1873 417 1877 421 1875 425 1876 428 1871 430 1870 431 1867 436 1871 438 1867 453 1861 456 1862 456 1864 461 1868 462 1865 468 1863 472 1859 473 1864 478 1864 481 1861 479 1857 480 1851 491 1852 497 1848 502 1850 510 1859 520 1858 521 1862 523 1864 532 1858 538 1862 537 1866 535 1869 537 1874 533 1890 528 1889 523 1894 496 1902 493 1898 489 1901 483 1899 482 1902 483 1909 471 1910 469 1911 469 1915 459 1919 457 1917 452 1918 452 1912 442 1910 435 1911 431 1914 431 1909 427 1909 422 1903 417 1902 418 1897 410 1894 410 1888 407 1885 400 1893 395 1891 393 1883)
      )
    )
    (province-form
      #:key 'hainaut
      #:name "Hainaut"
      #:kind 'land
      #:own-languages '(fr)
      #:names '((fr . "Hainaut") (nl . "Henegouwen") (de . "Hennegau"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 1360000)
        '(property nuts2021 BE32)
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Mons"
          #:inhabitants 96000
          #:role 'provincial-capital
          #:names '((nl . "Bergen"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Charleroi"
          #:inhabitants 202000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Tournai"
          #:inhabitants 69000
          #:role 'city
          #:names '((nl . "Doornik"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "La Louvière"
          #:inhabitants 81000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 7000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Nerviorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_hainaut
          #:culture 'walloon
          #:religion 'catholic
          #:inhabitants 27000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Hainaut"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'walloon
          #:religion 'catholic
          #:inhabitants 136000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Hainaut"
        )
      )
      #:polygons '(
        (333 1855 335 1857 340 1856 344 1863 350 1862 353 1864 360 1863 362 1867 362 1872 365 1877 369 1878 388 1876 391 1872 394 1874 393 1883 395 1891 400 1893 407 1885 410 1888 410 1894 418 1897 417 1902 422 1903 427 1909 431 1909 431 1914 435 1911 442 1910 452 1912 452 1918 457 1917 459 1919 469 1915 467 1926 472 1930 472 1933 469 1939 470 1943 474 1946 471 1953 473 1955 470 1961 471 1972 460 1973 457 1970 453 1970 450 1975 442 1975 440 1979 430 1983 424 1989 432 1995 437 1992 441 1995 440 2007 436 2012 441 2022 439 2026 440 2040 442 2042 444 2055 448 2064 446 2069 434 2066 428 2062 415 2064 412 2065 411 2065 410 2065 409 2062 407 2061 406 2060 403 2060 401 2059 404 2055 400 2049 403 2044 414 2036 411 2028 409 2020 399 2019 403 2012 403 1999 413 1988 411 1984 405 1981 403 1983 404 1987 401 1988 398 1983 397 1977 391 1974 386 1966 383 1962 363 1970 354 1964 339 1965 337 1967 336 1973 333 1976 327 1964 326 1959 328 1949 325 1936 318 1929 311 1926 301 1929 300 1926 303 1921 300 1919 296 1918 292 1924 282 1928 268 1919 266 1916 265 1901 260 1886 263 1881 263 1875 261 1872 255 1872 250 1861 257 1859 264 1862 270 1862 273 1867 273 1870 278 1872 286 1864 294 1858 298 1860 305 1859 307 1863 307 1867 322 1869 328 1857)
        (211 1873 208 1876 201 1873 198 1867 199 1862 209 1861 215 1856 215 1851 222 1848 224 1849 225 1856 214 1863)
      )
    )
    (province-form
      #:key 'liege
      #:name "Liège"
      #:kind 'land
      #:own-languages '(fr)
      #:names '((fr . "Liège") (nl . "Luik") (de . "Lüttich"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 1119000)
        '(property nuts2021 BE33)
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Liège"
          #:inhabitants 195000
          #:role 'provincial-capital
          #:names '((nl . "Luik") (de . "Lüttich"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Verviers"
          #:inhabitants 55000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Seraing"
          #:inhabitants 63000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Herstal"
          #:inhabitants 40000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 6000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Tungrorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'prince_bishopric_of_liege
          #:culture 'walloon
          #:religion 'catholic
          #:inhabitants 22000
          #:division-kind 'prince-bishopric
          #:local-kind 'prince-bishopric
          #:name "Prince-Bishopric of Liège"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'walloon
          #:religion 'catholic
          #:inhabitants 112000
          #:division-kind 'prince-bishopric
          #:local-kind 'prince-bishopric
          #:name "Prince-Bishopric of Liège"
        )
      )
      #:polygons '(
        (642 1861 647 1863 657 1863 663 1872 674 1872 677 1866 675 1861 676 1862 677 1861 678 1861 679 1862 681 1861 682 1861 684 1860 685 1859 687 1860 688 1861 689 1862 695 1861 697 1864 698 1869 710 1870 719 1887 720 1894 723 1892 733 1894 729 1903 721 1909 719 1913 722 1917 722 1921 724 1922 727 1927 741 1927 745 1929 745 1936 750 1940 749 1950 746 1957 754 1967 755 1971 748 1975 741 1972 737 1979 736 1985 726 1989 720 1994 718 1997 721 2001 721 2007 714 2010 714 2015 715 2017 713 2021 710 2019 710 2015 709 2011 705 2010 703 2014 700 2014 697 2012 696 2007 696 2002 694 2000 693 1994 694 1977 689 1970 670 1966 669 1969 671 1974 668 1981 672 1982 671 1985 661 1987 648 1987 652 1977 648 1976 646 1972 647 1962 641 1963 641 1960 635 1960 627 1952 620 1954 615 1946 608 1949 602 1945 599 1947 602 1952 597 1957 590 1955 582 1960 579 1957 579 1953 572 1951 570 1947 572 1943 566 1932 561 1934 559 1930 557 1929 556 1924 552 1924 549 1919 542 1918 543 1915 540 1904 533 1896 533 1890 537 1874 535 1869 537 1866 538 1862 542 1865 543 1869 546 1873 551 1873 560 1876 563 1874 563 1870 570 1870 572 1868 575 1871 579 1868 583 1870 590 1864 596 1864 600 1869 603 1870 606 1870 608 1866 611 1868 616 1865 618 1861 634 1854 638 1849 643 1847 644 1854)
      )
    )
    (province-form
      #:key 'luxembourg_be
      #:name "Luxembourg"
      #:kind 'land
      #:own-languages '(fr)
      #:names '((fr . "Luxembourg") (nl . "Luxemburg") (de . "Luxemburg"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 297000)
        '(property nuts2021 BE34)
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Arlon"
          #:inhabitants 30000
          #:role 'provincial-capital
          #:names '((nl . "Aarlen") (de . "Arel"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Bastogne"
          #:inhabitants 17000
          #:role 'city
          #:names '((nl . "Bastenaken"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Marche-en-Famenne"
          #:inhabitants 18000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Libramont-Chevigny"
          #:inhabitants 11000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 3000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Treverorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_luxembourg
          #:culture 'luxembourgish
          #:religion 'catholic
          #:inhabitants 6000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Luxembourg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'luxembourgish
          #:religion 'catholic
          #:inhabitants 30000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Luxembourg"
        )
      )
      #:polygons '(
        (602 1945 608 1949 615 1946 620 1954 627 1952 635 1960 641 1960 641 1963 647 1962 646 1972 648 1976 652 1977 648 1987 661 1987 671 1985 672 1982 668 1981 671 1974 669 1969 670 1966 689 1970 694 1977 693 1994 694 2000 696 2002 696 2007 687 2010 685 2020 676 2026 673 2033 670 2037 669 2046 664 2051 665 2058 657 2064 654 2074 652 2078 656 2085 652 2091 653 2093 651 2096 654 2106 659 2107 665 2118 665 2124 670 2124 673 2127 670 2135 677 2140 677 2146 673 2150 672 2154 668 2157 671 2159 671 2162 663 2169 661 2168 659 2168 658 2166 657 2166 656 2165 654 2166 653 2167 654 2170 651 2171 650 2170 646 2171 637 2168 633 2173 631 2179 623 2174 609 2182 606 2177 608 2173 605 2168 606 2164 597 2151 590 2149 584 2152 584 2149 586 2141 580 2134 563 2132 559 2126 555 2127 554 2120 549 2114 538 2110 534 2105 530 2104 533 2099 533 2092 543 2084 543 2081 547 2076 552 2073 550 2064 544 2058 538 2058 532 2047 535 2043 538 2043 542 2039 545 2028 559 2029 576 2026 575 2020 578 2014 571 1998 579 1992 585 1990 595 1981 595 1976 592 1973 596 1967 597 1957 602 1952 599 1947)
      )
    )
    (province-form
      #:key 'namur
      #:name "Namur"
      #:kind 'land
      #:own-languages '(fr)
      #:names '((fr . "Namur") (nl . "Namen") (de . "Namur"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 503000)
        '(property nuts2021 BE35)
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Namur"
          #:inhabitants 112000
          #:role 'provincial-capital
          #:names '((nl . "Namen"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Dinant"
          #:inhabitants 13000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Sambreville"
          #:inhabitants 28000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Gembloux"
          #:inhabitants 25000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 3000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Tungrorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_namur
          #:culture 'walloon
          #:religion 'catholic
          #:inhabitants 10000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Namur"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'walloon
          #:religion 'catholic
          #:inhabitants 50000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Namur"
        )
      )
      #:polygons '(
        (533 1896 540 1904 543 1915 542 1918 549 1919 552 1924 556 1924 557 1929 559 1930 561 1934 566 1932 572 1943 570 1947 572 1951 579 1953 579 1957 582 1960 590 1955 597 1957 596 1967 592 1973 595 1976 595 1981 585 1990 579 1992 571 1998 578 2014 575 2020 576 2026 559 2029 545 2028 542 2039 538 2043 535 2043 532 2047 538 2058 544 2058 550 2064 552 2073 547 2076 543 2081 543 2084 533 2092 533 2099 530 2104 523 2108 513 2106 515 2100 512 2089 517 2076 511 2067 503 2065 503 2062 506 2055 507 2048 510 2044 508 2038 510 2035 511 2029 515 2030 515 2023 518 2019 515 2015 510 2015 507 2012 503 2016 499 2019 496 2025 489 2029 487 2034 486 2037 488 2040 486 2054 469 2058 459 2067 446 2069 448 2064 444 2055 442 2042 440 2040 439 2026 441 2022 436 2012 440 2007 441 1995 437 1992 432 1995 424 1989 430 1983 440 1979 442 1975 450 1975 453 1970 457 1970 460 1973 471 1972 470 1961 473 1955 471 1953 474 1946 470 1943 469 1939 472 1933 472 1930 467 1926 469 1915 469 1911 471 1910 483 1909 482 1902 483 1899 489 1901 493 1898 496 1902 523 1894 528 1889 533 1890)
      )
    )
    (province-form
      #:key 'brussels
      #:name "Brussels-Capital Region"
      #:kind 'land
      #:own-languages '(nl fr)
      #:names '((nl . "Brussels Hoofdstedelijk Gewest") (fr . "Région de Bruxelles-Capitale") (de . "Region Brüssel-Hauptstadt"))
      #:data
      (list
        '(country belgium)
        '(culture belgian)
        '(religion secular)
        '(inhabitants 1270000)
        '(property nuts2021 BE10)
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente/commune
          #:name "City of Brussels"
          #:inhabitants 196000
          #:role 'national-capital
          #:names '((fr . "Ville de Bruxelles") (nl . "Stad Brussel"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente/commune
          #:name "Schaerbeek"
          #:inhabitants 132000
          #:role 'city
          #:names '((nl . "Schaarbeek"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente/commune
          #:name "Anderlecht"
          #:inhabitants 123000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'gemeente/commune
          #:name "Ixelles"
          #:inhabitants 87000
          #:role 'city
          #:names '((nl . "Elsene"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 6000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Nerviorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brabant
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 25000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'flemish
          #:religion 'catholic
          #:inhabitants 127000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Brabant"
        )
      )
      #:polygons '(
        (453 1845 450 1847 454 1851 438 1858 431 1855 426 1848 421 1847 419 1844 423 1838 423 1833 426 1827 441 1821 446 1828 446 1833 451 1837)
      )
    )
    (province-form
      #:key 'luxembourg
      #:name "Luxembourg"
      #:kind 'land
      #:own-languages '(lb fr de)
      #:names '((lb . "Lëtzebuerg") (fr . "Luxembourg") (de . "Luxemburg") (nl . "Luxemburg") (da . "Luxembourg"))
      #:data
      (list
        '(country luxembourg)
        '(culture luxembourgish)
        '(religion secular)
        '(inhabitants 660000)
        '(property nuts2021 LU00)
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Luxembourg"
          #:inhabitants 128000
          #:role 'national-capital
          #:names '((lb . "Lëtzebuerg") (de . "Luxemburg"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Esch-sur-Alzette"
          #:inhabitants 36000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Differdange"
          #:inhabitants 29000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'commune
          #:name "Dudelange"
          #:inhabitants 21000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 3000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Treverorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_luxembourg
          #:culture 'luxembourgish
          #:religion 'catholic
          #:inhabitants 13000
          #:division-kind 'county
          #:local-kind 'county
          #:name "County of Luxembourg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'habsburg_netherlands
          #:culture 'luxembourgish
          #:religion 'catholic
          #:inhabitants 66000
          #:division-kind 'duchy
          #:local-kind 'duchy
          #:name "Duchy of Luxembourg"
        )
      )
      #:polygons '(
        (663 2169 671 2162 671 2159 668 2157 672 2154 673 2150 677 2146 677 2140 670 2135 673 2127 670 2124 665 2124 665 2118 659 2107 654 2106 651 2096 653 2093 652 2091 656 2085 652 2078 654 2074 657 2064 665 2058 664 2051 669 2046 670 2037 673 2033 676 2026 685 2020 687 2010 696 2007 697 2012 700 2014 703 2014 705 2010 709 2011 710 2015 710 2019 713 2021 710 2039 714 2048 713 2050 715 2055 718 2058 718 2063 720 2065 721 2063 723 2066 726 2067 729 2079 733 2084 740 2088 743 2095 748 2092 754 2099 759 2102 766 2099 774 2103 771 2107 772 2114 770 2118 770 2127 759 2139 760 2143 758 2150 748 2163 751 2168 748 2172 748 2174 749 2179 749 2181 749 2184 749 2189 749 2191 744 2189 738 2185 735 2180 730 2178 719 2179 715 2184 712 2184 707 2193 701 2190 697 2194 690 2192 688 2189 687 2184 683 2182 675 2182 668 2178 666 2176 667 2172 663 2171)
      )
    )
    (province-form
      #:key 'hovedstaden
      #:name "Capital Region of Denmark"
      #:kind 'land
      #:own-languages '(da)
      #:names '((da . "Region Hovedstaden") (de . "Region Hauptstadt") (nl . "Hoofdstadregio") (fr . "Région de la capitale"))
      #:data
      (list
        '(country denmark)
        '(culture danish)
        '(religion secular)
        '(inhabitants 1870000)
        '(property nuts2021 DK01)
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "København"
          #:inhabitants 654000
          #:role 'national-capital
          #:names '((en . "Copenhagen") (de . "Kopenhagen") (fr . "Copenhague") (nl . "Kopenhagen"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Frederiksberg"
          #:inhabitants 105000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Gentofte"
          #:inhabitants 75000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Helsingør"
          #:inhabitants 47000
          #:role 'city
          #:names '((en . "Elsinore"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'denmark
          #:culture 'danish
          #:religion 'norse-pagan
          #:inhabitants 9000
          #:division-kind 'tribe
          #:local-kind 'stamme
          #:name "Danes"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'denmark
          #:culture 'danish
          #:religion 'catholic
          #:inhabitants 37000
          #:division-kind 'kingdom
          #:local-kind 'kongerige
          #:name "Kingdom of Denmark"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'denmark_norway
          #:culture 'danish
          #:religion 'lutheran
          #:inhabitants 150000
          #:division-kind 'county
          #:local-kind 'amt
          #:name "Copenhagen County"
        )
      )
      #:polygons '(
        (1718 527 1712 543 1715 551 1718 558 1719 561 1720 563 1722 573 1724 585 1722 595 1725 596 1725 599 1724 602 1729 603 1731 606 1732 614 1737 619 1736 629 1724 636 1720 636 1711 628 1710 624 1713 618 1709 616 1707 625 1692 622 1687 627 1687 626 1674 621 1666 621 1662 624 1656 622 1656 621 1655 609 1656 607 1669 599 1665 593 1664 589 1656 588 1644 580 1643 578 1640 568 1637 564 1638 561 1640 558 1641 556 1639 551 1633 535 1631 532 1627 532 1613 538 1608 537 1606 532 1608 529 1631 516 1656 499 1663 494 1676 491 1678 491 1687 494 1691 498 1714 503 1727 513 1724 520)
        (2083 721 2091 725 2096 725 2103 733 2123 744 2124 747 2124 756 2118 768 2118 775 2113 781 2096 778 2080 770 2063 764 2051 753 2054 745 2053 731 2055 723 2063 704 2069 708 2073 714)
        (1640 581 1640 590 1639 592 1634 594 1629 592 1627 593 1620 589 1615 592 1611 591 1608 588 1610 576 1613 571 1621 568 1623 561 1622 558 1619 551 1615 544 1616 541 1618 540 1624 542 1633 548 1632 551 1630 558 1635 564)
        (1754 623 1753 624 1750 624 1749 622 1747 621 1745 617 1747 609 1751 608 1752 609 1753 616 1753 620)
        (1644 593 1643 594 1641 592 1643 589)
        (1750 628 1748 629 1747 627 1748 625 1750 626)
        (1586 473 1587 475 1584 475 1583 473 1583 472)
        (2131 697 2130 699 2128 697 2129 695 2130 695)
      )
    )
    (province-form
      #:key 'sjaelland
      #:name "Region Zealand"
      #:kind 'land
      #:own-languages '(da)
      #:names '((da . "Region Sjælland") (de . "Region Seeland") (nl . "Regio Seeland") (fr . "Région de Zélande"))
      #:data
      (list
        '(country denmark)
        '(culture danish)
        '(religion secular)
        '(inhabitants 840000)
        '(property nuts2021 DK02)
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Sorø"
          #:inhabitants 8000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Roskilde"
          #:inhabitants 52000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Næstved"
          #:inhabitants 45000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Holbæk"
          #:inhabitants 30000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'denmark
          #:culture 'danish
          #:religion 'norse-pagan
          #:inhabitants 4000
          #:division-kind 'tribe
          #:local-kind 'stamme
          #:name "Danes"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'denmark
          #:culture 'danish
          #:religion 'catholic
          #:inhabitants 17000
          #:division-kind 'kingdom
          #:local-kind 'kongerige
          #:name "Kingdom of Denmark"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'denmark_norway
          #:culture 'danish
          #:religion 'lutheran
          #:inhabitants 67000
          #:division-kind 'county
          #:local-kind 'amt
          #:name "Roskilde County"
        )
      )
      #:polygons '(
        (1525 529 1551 535 1565 535 1574 538 1594 533 1594 536 1591 545 1582 547 1580 550 1585 562 1586 569 1578 573 1574 578 1577 581 1590 582 1590 587 1585 593 1597 599 1598 604 1596 611 1600 609 1604 603 1606 599 1606 597 1608 593 1611 591 1615 592 1620 589 1627 593 1626 599 1623 607 1628 606 1631 601 1633 603 1633 607 1642 611 1643 604 1646 599 1647 597 1644 580 1656 588 1664 589 1665 593 1669 599 1656 607 1655 609 1656 621 1656 622 1662 624 1666 621 1674 621 1687 626 1687 627 1678 632 1667 642 1662 655 1662 665 1665 670 1685 677 1694 684 1700 694 1700 703 1696 711 1689 716 1671 718 1657 725 1650 732 1645 740 1641 737 1636 739 1636 742 1638 745 1650 746 1656 751 1655 756 1651 763 1653 779 1637 786 1621 780 1613 780 1599 769 1598 762 1592 756 1589 750 1595 742 1587 736 1583 729 1575 735 1547 726 1535 729 1520 728 1515 725 1509 706 1493 689 1493 686 1500 681 1505 675 1504 665 1500 654 1492 645 1496 638 1495 628 1489 620 1477 612 1482 609 1482 605 1475 599 1466 590 1484 591 1498 588 1506 590 1517 590 1530 582 1536 567 1549 562 1554 556 1555 547 1552 541 1545 537 1529 533 1525 531)
        (1554 822 1560 822 1563 822 1565 817 1573 814 1575 807 1579 806 1589 812 1598 828 1600 829 1599 820 1593 812 1591 801 1587 795 1592 790 1600 793 1605 790 1616 799 1620 795 1625 795 1631 805 1649 809 1655 821 1638 840 1626 859 1625 867 1625 888 1625 890 1621 888 1619 887 1617 879 1611 868 1612 859 1615 852 1611 848 1611 842 1609 839 1608 846 1606 846 1603 848 1601 851 1606 857 1607 858 1606 860 1603 867 1600 869 1581 865 1567 865 1560 869 1545 877 1529 868 1514 855 1482 843 1473 835 1470 831 1477 827 1484 828 1489 823 1483 817 1482 813 1478 809 1480 800 1487 794 1502 789 1518 792 1529 800 1534 808)
        (1715 781 1717 788 1715 792 1711 793 1696 788 1687 788 1675 794 1673 797 1662 809 1656 809 1654 809 1649 803 1648 798 1649 797 1652 794 1650 790 1656 786 1658 786 1657 782 1664 786 1673 783 1674 774 1671 770 1668 768 1669 765 1672 764 1678 771 1687 772 1702 773 1711 776)
        (1538 787 1541 788 1545 788 1548 791 1547 793 1542 793 1538 797 1537 799 1535 797 1532 795 1531 792 1533 790 1537 792 1538 791)
        (1606 578 1606 580 1604 586 1601 587 1598 585 1596 580 1598 577 1602 578 1604 573)
        (1632 796 1634 796 1636 794 1641 794 1644 797 1642 802 1632 799 1630 797 1629 795 1630 794)
        (1504 558 1503 558 1497 556 1488 548 1487 546 1492 547 1503 556)
        (1560 789 1558 791 1552 784 1555 781 1560 782 1563 786)
        (1506 728 1504 730 1501 728 1501 720 1501 717 1501 716 1501 715 1504 717 1502 720 1504 722)
        (1667 763 1665 770 1660 769 1659 767 1663 764)
        (1499 739 1497 743 1496 739 1495 738 1498 735 1502 734 1502 736)
        (1553 807 1549 808 1548 805 1549 804 1548 802 1549 800 1551 801 1551 804 1553 806)
        (1521 581 1521 584 1520 582 1518 577 1518 576 1520 577 1519 579)
        (1532 770 1528 773 1527 772 1528 771 1532 768)
        (1473 691 1472 694 1469 693 1470 692)
        (1630 790 1630 794 1627 791 1629 789)
        (1469 823 1467 824 1467 822 1468 820 1469 820)
        (1584 739 1583 741 1580 738 1581 737)
        (1646 790 1642 792 1641 791 1645 788)
        (1531 788 1531 790 1529 790 1528 787 1530 787)
        (1478 819 1477 822 1476 819 1476 817 1477 817)
        (1524 787 1522 789 1521 786 1523 785)
      )
    )
    (province-form
      #:key 'syddanmark
      #:name "Region of Southern Denmark"
      #:kind 'land
      #:own-languages '(da)
      #:names '((da . "Region Syddanmark") (de . "Region Süddänemark") (nl . "Regio Zuid-Denemarken") (fr . "Région du Danemark du Sud"))
      #:data
      (list
        '(country denmark)
        '(culture danish)
        '(religion secular)
        '(inhabitants 1230000)
        '(property nuts2021 DK03)
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Vejle"
          #:inhabitants 60000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Odense"
          #:inhabitants 181000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Esbjerg"
          #:inhabitants 72000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Kolding"
          #:inhabitants 63000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'denmark
          #:culture 'danish
          #:religion 'norse-pagan
          #:inhabitants 6000
          #:division-kind 'tribe
          #:local-kind 'stamme
          #:name "Jutes and Angles"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'denmark
          #:culture 'danish
          #:religion 'catholic
          #:inhabitants 25000
          #:division-kind 'kingdom
          #:local-kind 'kongerige
          #:name "Kingdom of Denmark"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'denmark_norway
          #:culture 'danish
          #:religion 'lutheran
          #:inhabitants 98000
          #:division-kind 'county
          #:local-kind 'amt
          #:name "Vejle County"
        )
      )
      #:polygons '(
        (1222 543 1232 558 1231 561 1232 566 1233 566 1239 568 1243 578 1246 581 1250 581 1254 581 1253 585 1254 587 1264 586 1267 587 1268 591 1266 597 1263 601 1288 624 1274 644 1255 647 1252 649 1265 660 1263 666 1257 672 1255 684 1262 695 1270 720 1264 730 1253 732 1243 739 1240 747 1244 755 1244 760 1231 770 1239 774 1255 771 1278 787 1290 791 1290 786 1284 780 1270 775 1265 768 1266 764 1270 761 1283 761 1312 780 1323 796 1326 806 1318 812 1307 807 1313 814 1312 816 1299 811 1298 805 1277 804 1275 808 1277 816 1274 818 1263 812 1260 806 1260 800 1259 799 1248 809 1227 822 1225 819 1221 820 1214 829 1201 827 1198 823 1198 817 1189 814 1179 811 1169 811 1152 804 1132 803 1126 806 1119 806 1111 802 1104 801 1105 797 1107 785 1104 765 1111 744 1109 740 1111 736 1106 709 1109 692 1101 670 1090 663 1075 662 1052 637 1051 634 1054 630 1050 628 1046 628 1042 636 1046 643 1045 645 1052 652 1052 657 1038 649 1025 640 1017 637 1016 635 1019 628 1020 626 1024 615 1025 612 1032 586 1031 571 1033 570 1035 567 1038 569 1047 575 1055 575 1060 570 1077 581 1084 579 1085 573 1090 569 1088 564 1092 563 1098 565 1110 563 1115 565 1119 572 1123 573 1126 572 1132 570 1130 565 1133 561 1136 555 1141 551 1155 553 1156 555 1155 561 1155 564 1163 566 1172 563 1173 561 1176 556 1180 557 1184 553 1189 547 1191 545 1195 538 1196 536 1201 536 1204 538 1207 540 1216 540)
        (1382 629 1394 639 1393 645 1395 651 1387 658 1385 666 1388 667 1392 665 1396 659 1414 654 1413 650 1408 646 1415 645 1412 633 1415 633 1415 626 1416 624 1426 640 1433 654 1423 661 1423 664 1437 680 1442 691 1449 703 1447 704 1442 702 1440 703 1442 712 1444 722 1444 732 1442 737 1438 753 1429 764 1428 770 1423 770 1419 767 1420 772 1416 782 1420 783 1424 781 1424 784 1414 791 1405 792 1401 785 1399 779 1400 777 1411 766 1397 771 1382 768 1376 764 1369 765 1354 754 1350 761 1338 757 1330 757 1332 752 1342 746 1336 734 1334 732 1322 732 1302 718 1300 712 1300 700 1298 691 1286 685 1291 680 1289 672 1279 667 1276 662 1285 666 1286 665 1274 654 1269 656 1268 651 1269 648 1277 648 1282 641 1290 638 1293 640 1297 647 1307 648 1324 637 1340 633 1353 625 1360 625 1364 629 1364 622 1366 621)
        (1432 844 1426 849 1423 845 1420 831 1414 822 1419 821 1423 810 1429 809 1428 805 1424 803 1426 797 1432 789 1442 781 1445 779 1450 769 1455 753 1458 747 1459 743 1465 738 1467 740 1466 747 1457 780 1448 794 1447 797 1442 813)
        (1090 761 1086 763 1082 762 1080 759 1078 755 1077 751 1079 742 1079 735 1080 731 1081 729 1085 725 1090 727 1093 727 1097 730 1097 732 1094 736 1093 741 1092 741 1091 743 1092 748 1091 753 1094 757 1091 759 1089 759)
        (1362 794 1376 808 1380 805 1381 802 1383 804 1382 806 1387 813 1392 808 1398 814 1399 817 1389 820 1383 825 1362 806 1356 799 1354 791)
        (1084 690 1077 692 1072 689 1063 673 1058 666 1057 662 1067 660 1070 668 1075 670 1077 674 1076 679 1078 685 1084 689)
        (1324 744 1322 748 1318 747 1315 745 1316 734)
        (1094 711 1089 711 1088 710 1088 707 1090 704 1092 703 1097 704)
        (1289 696 1291 700 1290 702 1286 704 1285 698 1285 696 1287 696)
        (1280 715 1277 716 1274 713 1275 712 1274 710 1278 709 1280 709 1280 711 1282 711)
        (1344 770 1340 771 1337 768 1337 765 1339 763 1339 765 1341 766 1345 766 1346 768)
        (1414 806 1412 806 1410 802 1410 801 1413 799 1415 800 1415 805)
        (1361 773 1360 774 1358 774 1354 771 1355 769 1357 769 1359 771)
        (1384 783 1387 786 1384 788 1380 785 1381 784 1383 785)
        (1251 750 1248 750 1246 747 1247 746 1249 746 1251 748)
        (1347 616 1346 619 1344 617 1343 614 1344 614 1347 615)
        (1274 688 1271 689 1269 688 1270 686 1273 686)
        (1056 649 1055 650 1054 650 1052 647 1054 646)
        (1392 777 1391 779 1388 778 1390 775)
        (1391 656 1392 660 1389 660 1389 658)
        (1406 647 1405 648 1401 645 1401 644 1403 644)
        (1398 797 1395 798 1394 795 1396 794)
        (1428 790 1428 792 1423 790 1424 789)
        (1378 785 1375 787 1373 785 1377 783)
        (1348 624 1346 626 1345 623 1346 621)
        (1394 790 1393 790 1391 788 1392 787 1394 787)
        (1371 778 1369 778 1368 776 1370 774)
        (1359 764 1358 765 1355 762 1356 761)
        (1442 649 1439 649 1439 647 1441 646)
        (1410 804 1408 806 1406 804 1407 803)
        (1394 797 1394 801 1391 800 1392 798)
        (1411 622 1411 624 1409 623 1410 619)
        (1300 715 1299 718 1297 715 1298 713)
      )
    )
    (province-form
      #:key 'midtjylland
      #:name "Central Denmark Region"
      #:kind 'land
      #:own-languages '(da)
      #:names '((da . "Region Midtjylland") (de . "Region Mitteljütland") (nl . "Regio Midden-Jutland") (fr . "Région du Danemark central"))
      #:data
      (list
        '(country denmark)
        '(culture danish)
        '(religion secular)
        '(inhabitants 1330000)
        '(property nuts2021 DK04)
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Viborg"
          #:inhabitants 42000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Aarhus"
          #:inhabitants 286000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Herning"
          #:inhabitants 51000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Randers"
          #:inhabitants 63000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'denmark
          #:culture 'danish
          #:religion 'norse-pagan
          #:inhabitants 7000
          #:division-kind 'tribe
          #:local-kind 'stamme
          #:name "Jutes"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'denmark
          #:culture 'danish
          #:religion 'catholic
          #:inhabitants 27000
          #:division-kind 'kingdom
          #:local-kind 'kongerige
          #:name "Kingdom of Denmark"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'denmark_norway
          #:culture 'danish
          #:religion 'lutheran
          #:inhabitants 106000
          #:division-kind 'county
          #:local-kind 'amt
          #:name "Viborg County"
        )
      )
      #:polygons '(
        (1176 322 1187 342 1178 353 1176 359 1170 366 1169 373 1171 380 1175 378 1178 370 1182 368 1181 364 1184 359 1188 364 1201 364 1208 367 1211 360 1211 352 1221 355 1230 360 1233 356 1236 353 1241 350 1252 362 1265 364 1266 367 1262 370 1262 375 1270 374 1279 381 1286 381 1291 383 1297 382 1300 378 1309 376 1312 372 1326 370 1335 364 1337 359 1341 358 1343 354 1344 352 1348 349 1368 346 1371 347 1373 351 1371 363 1355 379 1354 388 1368 372 1378 384 1390 391 1403 392 1442 389 1446 388 1451 392 1466 411 1463 418 1459 437 1444 458 1442 460 1435 466 1432 479 1428 486 1424 485 1420 480 1421 472 1420 469 1412 468 1403 480 1403 495 1400 497 1395 491 1397 484 1397 481 1389 479 1380 481 1375 476 1382 470 1390 470 1391 463 1394 457 1385 450 1378 452 1369 464 1356 477 1354 482 1356 485 1352 491 1360 517 1358 537 1357 544 1350 553 1347 562 1327 554 1318 555 1318 558 1315 556 1300 561 1302 564 1319 567 1325 572 1325 575 1322 582 1325 588 1320 593 1319 600 1289 607 1278 605 1266 597 1268 591 1267 587 1264 586 1254 587 1253 585 1254 581 1250 581 1246 581 1243 578 1239 568 1233 566 1232 566 1231 561 1232 558 1222 543 1216 540 1207 540 1204 538 1201 536 1196 536 1195 538 1191 545 1189 547 1184 553 1180 557 1176 556 1173 561 1172 563 1163 566 1155 564 1155 561 1156 555 1155 553 1141 551 1136 555 1133 561 1130 565 1132 570 1126 572 1123 573 1119 572 1115 565 1110 563 1098 565 1092 563 1088 564 1090 569 1085 573 1084 579 1077 581 1060 570 1055 575 1047 575 1038 569 1035 567 1032 566 1032 568 1033 570 1031 571 1026 538 1020 513 1025 465 1024 459 1023 427 1023 390 1025 377 1031 357 1038 345 1038 347 1040 350 1038 353 1035 361 1038 363 1043 369 1050 373 1052 380 1056 377 1064 377 1085 385 1093 380 1098 390 1098 396 1103 402 1109 404 1119 399 1120 388 1122 383 1115 374 1112 366 1120 363 1126 356 1132 348 1145 345 1144 343 1136 340 1141 329 1153 321 1164 322 1171 320)
        (1418 576 1414 583 1404 582 1401 577 1401 562 1401 561 1407 558 1409 557 1411 548 1408 542 1400 538 1399 529 1405 524 1409 538 1417 544 1414 549 1417 554 1423 555 1421 558 1420 561 1418 564)
        (1096 352 1095 357 1097 362 1097 368 1089 372 1088 375 1080 363 1068 352 1068 351 1071 352 1078 350 1082 352 1084 353 1085 352 1090 349 1096 348 1096 350)
        (1172 314 1170 315 1166 315 1165 319 1162 321 1157 316 1155 313 1153 311 1155 310 1157 310 1165 308 1171 309 1170 311)
        (1575 337 1570 341 1565 348 1559 349 1557 347 1556 344 1554 341 1556 338 1560 339 1566 339 1575 336)
        (1369 584 1368 589 1366 590 1363 588 1355 588 1354 587 1356 585 1360 585 1364 584 1364 582 1365 580 1366 577 1368 579)
        (1104 361 1103 364 1098 361 1098 358 1097 357 1097 355 1101 355 1105 356 1103 359)
        (1330 562 1323 563 1323 562 1325 559 1327 557 1334 558 1334 559)
        (1104 390 1103 391 1102 387 1102 385 1100 383 1103 377 1104 376 1106 379 1104 383 1103 385)
        (1334 568 1331 570 1328 570 1326 567 1330 566 1333 567)
        (1387 538 1385 538 1382 536 1381 534 1382 534 1389 535 1389 537)
        (1420 552 1417 553 1416 551 1418 549)
        (1438 539 1436 540 1435 538 1436 536 1438 537)
        (1445 489 1442 491 1442 489 1443 488)
      )
    )
    (province-form
      #:key 'nordjylland
      #:name "North Denmark Region"
      #:kind 'land
      #:own-languages '(da)
      #:names '((da . "Region Nordjylland") (de . "Region Nordjütland") (nl . "Regio Noord-Jutland") (fr . "Région du Danemark du Nord"))
      #:data
      (list
        '(country denmark)
        '(culture danish)
        '(religion secular)
        '(inhabitants 590000)
        '(property nuts2021 DK05)
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Aalborg"
          #:inhabitants 145000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Hjørring"
          #:inhabitants 25000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Frederikshavn"
          #:inhabitants 23000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'kommune
          #:name "Thisted"
          #:inhabitants 13000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'denmark
          #:culture 'danish
          #:religion 'norse-pagan
          #:inhabitants 3000
          #:division-kind 'tribe
          #:local-kind 'stamme
          #:name "Jutes"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'denmark
          #:culture 'danish
          #:religion 'catholic
          #:inhabitants 12000
          #:division-kind 'kingdom
          #:local-kind 'kongerige
          #:name "Kingdom of Denmark"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'denmark_norway
          #:culture 'danish
          #:religion 'lutheran
          #:inhabitants 47000
          #:division-kind 'county
          #:local-kind 'amt
          #:name "Aalborg County"
        )
      )
      #:polygons '(
        (1068 352 1059 348 1051 332 1048 328 1045 330 1043 340 1041 340 1040 331 1043 317 1062 280 1097 240 1105 238 1125 242 1140 238 1159 229 1186 233 1225 225 1250 205 1267 181 1285 148 1309 121 1334 118 1355 113 1369 105 1401 83 1409 82 1389 108 1386 118 1386 124 1388 131 1402 154 1399 173 1402 203 1385 230 1373 263 1368 267 1352 269 1323 251 1345 270 1362 277 1360 304 1362 321 1366 338 1347 344 1348 349 1344 352 1343 354 1341 358 1337 359 1335 364 1326 370 1312 372 1309 376 1300 378 1297 382 1291 383 1286 381 1279 381 1270 374 1262 375 1262 370 1266 367 1265 364 1252 362 1241 350 1236 353 1233 356 1230 360 1221 355 1211 352 1205 347 1192 352 1188 351 1196 340 1198 334 1196 330 1190 324 1189 317 1193 306 1189 298 1188 294 1191 288 1203 272 1181 260 1170 265 1162 264 1155 266 1146 273 1137 271 1134 276 1126 281 1110 283 1104 295 1103 303 1100 308 1095 314 1088 317 1080 324 1081 331 1080 339 1084 343 1085 347 1075 347 1068 351)
        (1085 336 1090 330 1091 323 1102 321 1107 318 1107 316 1103 313 1105 309 1107 298 1131 293 1139 282 1146 282 1148 289 1145 298 1138 298 1135 303 1137 312 1141 320 1136 327 1135 334 1126 345 1106 352 1098 339 1094 343 1092 337 1086 337)
        (1455 202 1463 193 1472 191 1475 191 1479 188 1497 185 1504 186 1505 189 1504 192 1502 191 1487 195 1486 197 1488 199 1487 204 1482 209 1474 213 1472 213)
        (1172 296 1175 293 1177 297 1176 299 1173 298)
        (1472 216 1473 215 1479 214 1480 215 1478 217 1474 217)
        (1148 278 1148 274 1150 274 1150 278)
        (1087 345 1090 343 1091 345 1089 347)
      )
    )
    (province-form
      #:key 'weser_ems
      #:name "Weser-Ems"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Weser-Ems") (nl . "Weser-Ems") (fr . "Weser-Ems") (da . "Weser-Ems"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2750000)
        '(property nuts2021 DE94)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Oldenburg"
          #:inhabitants 171000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Osnabrück"
          #:inhabitants 165000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Emden"
          #:inhabitants 51000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Wilhelmshaven"
          #:inhabitants 76000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 14000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brunswick_luneburg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 55000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Brunswick-Lüneburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_hanover
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 275000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Hanover"
        )
      )
      #:polygons '(
        (1009 1114 1011 1124 1019 1126 1024 1135 1028 1138 1027 1142 1031 1150 1029 1156 1025 1159 1023 1160 1018 1161 1016 1161 1014 1160 1015 1168 1017 1172 1020 1175 1026 1173 1028 1175 1035 1184 1036 1186 1038 1186 1040 1187 1043 1187 1045 1186 1048 1184 1050 1180 1051 1179 1051 1178 1051 1176 1053 1174 1053 1173 1054 1171 1054 1168 1054 1158 1053 1156 1041 1155 1043 1140 1045 1138 1047 1135 1052 1132 1058 1134 1062 1138 1067 1143 1077 1148 1085 1148 1090 1152 1091 1155 1084 1163 1082 1168 1083 1195 1081 1231 1087 1240 1101 1246 1107 1261 1109 1262 1109 1265 1110 1266 1114 1268 1115 1269 1116 1271 1115 1275 1116 1277 1114 1279 1113 1279 1112 1280 1111 1284 1109 1284 1107 1286 1106 1294 1107 1297 1112 1299 1113 1308 1111 1310 1106 1312 1103 1326 1091 1332 1090 1333 1085 1338 1076 1339 1075 1343 1078 1353 1077 1356 1068 1360 1053 1369 1051 1381 1054 1395 1058 1398 1059 1403 1054 1408 1053 1416 1051 1427 1054 1435 1055 1441 1066 1446 1073 1452 1078 1464 1076 1469 1078 1476 1075 1490 1077 1493 1084 1497 1080 1503 1072 1508 1069 1509 1069 1514 1064 1516 1047 1510 1038 1518 1034 1525 1026 1525 1020 1529 1017 1527 1009 1527 1001 1534 992 1531 987 1523 1000 1515 1006 1513 1005 1508 1005 1504 1008 1502 1007 1500 994 1498 989 1493 993 1485 993 1477 998 1474 994 1469 1001 1465 999 1461 994 1451 988 1447 975 1449 960 1441 955 1428 943 1423 938 1433 942 1438 936 1449 927 1452 917 1459 914 1463 908 1466 903 1471 898 1472 894 1476 869 1477 864 1482 858 1482 854 1477 852 1471 859 1454 859 1448 857 1443 854 1441 850 1434 847 1426 845 1425 842 1431 838 1432 824 1427 811 1426 801 1420 801 1412 800 1404 809 1399 805 1394 805 1387 803 1384 808 1379 815 1378 829 1377 837 1381 845 1379 849 1381 854 1382 856 1381 857 1380 859 1351 859 1348 859 1343 859 1337 861 1333 863 1330 862 1326 876 1304 879 1294 882 1287 879 1269 880 1260 877 1258 876 1254 879 1246 882 1242 881 1230 881 1227 882 1225 883 1223 885 1219 885 1215 884 1214 886 1211 887 1206 889 1206 853 1203 848 1197 848 1194 849 1192 850 1190 849 1188 850 1185 850 1180 852 1168 855 1159 854 1153 860 1154 864 1158 865 1155 868 1153 869 1151 863 1144 863 1141 865 1138 873 1129 885 1119 903 1114 934 1117 957 1110 975 1108 991 1106 1007 1108 1009 1109)
        (807 1143 801 1144 796 1141 794 1138 796 1135 810 1131 817 1135 816 1136 808 1138 806 1140)
        (898 1107 890 1109 882 1109 881 1109 879 1110 876 1110 875 1108 874 1111 872 1111 870 1108 871 1107 877 1104 891 1104 900 1103 902 1104 902 1105)
        (946 1097 947 1098 944 1099 938 1098 932 1099 929 1099 927 1100 927 1102 925 1104 924 1104 922 1105 920 1104 922 1098 923 1096 925 1096 934 1095 941 1095)
        (961 1089 969 1090 975 1089 975 1091 967 1095 964 1095 957 1094 955 1097 953 1096 952 1095 954 1091 957 1090)
        (835 1119 830 1119 827 1119 827 1118 832 1117 845 1115 856 1114 862 1114 862 1116 856 1116 851 1117 843 1117)
        (989 1086 998 1088 1000 1089 1000 1091 997 1089 994 1090 990 1090 985 1088 984 1091 981 1088 983 1086)
        (915 1105 909 1105 906 1105 905 1103 908 1101 915 1102 916 1103)
        (831 1128 831 1129 829 1128 827 1126 827 1124 833 1122 833 1124)
        (811 1145 808 1147 807 1144 810 1144)
      )
    )
    (province-form
      #:key 'schleswig_holstein
      #:name "Schleswig-Holstein"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Schleswig-Holstein") (nl . "Sleeswijk-Holstein") (fr . "Schleswig-Holstein") (da . "Slesvig-Holsten"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2930000)
        '(property nuts2021 DEF0)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Kiel"
          #:inhabitants 250000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Lübeck"
          #:inhabitants 216000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Flensburg"
          #:inhabitants 90000
          #:role 'city
          #:names '((da . "Flensborg"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Neumünster"
          #:inhabitants 80000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 15000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Angles"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_schleswig
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 59000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Schleswig"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'duchy_of_schleswig_holstein
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 293000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Schleswig-Holstein"
        )
      )
      #:polygons '(
        (1111 802 1119 806 1126 806 1132 803 1152 804 1169 811 1179 811 1189 814 1198 817 1198 823 1201 827 1214 829 1221 820 1225 819 1227 822 1227 824 1229 827 1228 830 1229 831 1230 829 1232 827 1233 826 1234 825 1238 824 1254 812 1254 818 1256 821 1285 832 1293 840 1297 841 1300 839 1302 837 1303 832 1304 831 1311 836 1316 850 1321 857 1318 859 1315 857 1313 861 1322 866 1322 871 1322 888 1322 892 1317 900 1311 906 1293 913 1294 916 1298 919 1337 910 1348 917 1344 923 1347 932 1341 941 1341 951 1343 950 1345 946 1353 929 1369 923 1379 926 1393 934 1411 941 1417 945 1426 955 1429 956 1442 953 1464 936 1470 936 1472 938 1473 939 1484 938 1490 933 1494 936 1492 939 1484 944 1485 947 1488 983 1473 994 1472 995 1455 1011 1444 1009 1442 1012 1441 1014 1436 1020 1436 1025 1437 1027 1440 1033 1442 1034 1449 1036 1454 1037 1456 1044 1459 1045 1458 1052 1465 1055 1466 1057 1461 1059 1459 1055 1456 1054 1442 1065 1438 1066 1435 1073 1437 1082 1438 1087 1437 1098 1442 1100 1443 1100 1445 1106 1451 1110 1461 1111 1465 1115 1466 1124 1463 1129 1461 1138 1461 1142 1452 1144 1447 1142 1447 1150 1445 1157 1442 1158 1441 1159 1436 1165 1427 1168 1426 1172 1420 1171 1417 1173 1415 1180 1414 1190 1411 1196 1409 1197 1407 1197 1405 1195 1404 1195 1400 1194 1398 1194 1396 1193 1391 1190 1376 1181 1366 1178 1366 1176 1356 1166 1355 1162 1352 1161 1350 1157 1344 1156 1342 1150 1341 1142 1348 1139 1348 1138 1348 1132 1352 1128 1348 1126 1347 1121 1341 1116 1343 1109 1346 1107 1347 1103 1344 1101 1336 1106 1330 1106 1329 1111 1327 1116 1317 1116 1315 1123 1309 1122 1303 1122 1299 1130 1292 1138 1291 1139 1288 1138 1287 1137 1281 1129 1278 1138 1275 1147 1267 1145 1256 1138 1248 1132 1245 1127 1241 1114 1237 1108 1233 1105 1227 1100 1217 1081 1211 1072 1204 1067 1192 1064 1183 1065 1180 1065 1178 1064 1174 1064 1173 1064 1170 1064 1169 1064 1167 1064 1165 1064 1164 1060 1157 1061 1155 1060 1151 1057 1151 1055 1148 1053 1146 1050 1144 1046 1141 1038 1139 1034 1137 1032 1137 1031 1135 1028 1142 1023 1155 1024 1158 1020 1149 1001 1140 1002 1134 995 1132 987 1135 977 1137 966 1133 960 1127 962 1116 959 1113 962 1109 962 1100 955 1099 951 1100 947 1105 947 1112 943 1112 939 1107 937 1109 933 1142 930 1147 927 1155 918 1161 916 1163 910 1158 900 1153 903 1149 912 1145 916 1136 916 1132 914 1132 906 1141 898 1141 890 1141 888 1144 881 1137 874 1134 867 1126 862 1123 861 1120 851 1113 848 1116 845 1112 832 1108 831 1100 819 1100 808 1104 805 1104 801)
        (1517 917 1518 920 1520 924 1523 929 1523 931 1519 930 1515 929 1511 929 1506 929 1506 927 1503 927 1501 928 1501 931 1498 931 1493 931 1489 929 1489 923 1488 920 1484 919 1482 920 1476 921 1475 918 1476 911 1479 904 1481 900 1485 898 1500 901 1505 904 1510 906 1512 908 1514 914)
        (1066 807 1077 811 1077 812 1069 817 1059 810 1053 816 1051 819 1051 838 1050 844 1048 841 1049 832 1051 802 1053 797 1065 768 1068 765 1070 765 1069 768 1071 771 1072 774 1065 779 1061 786 1061 797 1062 801)
        (1093 842 1097 845 1096 848 1098 850 1096 853 1095 857 1093 860 1091 861 1087 860 1081 860 1078 859 1075 857 1071 857 1068 855 1067 854 1066 851 1068 848 1070 845 1073 843 1079 842 1081 843 1085 841 1085 842 1088 841)
        (1105 909 1102 909 1100 908 1097 904 1096 900 1098 898 1103 897 1105 895 1109 893 1112 892 1114 892 1116 893 1114 900 1114 902 1110 907)
        (1066 877 1062 878 1058 874 1052 867 1051 864 1052 860 1058 855 1058 858 1061 868 1064 870 1064 872 1067 876)
        (1105 871 1100 872 1096 872 1093 874 1090 876 1087 874 1089 872 1091 872 1099 870 1105 868 1107 866 1108 867 1107 870)
        (1095 891 1090 892 1089 890 1085 888 1084 886 1092 886 1093 888)
        (1120 872 1117 874 1116 873 1116 871 1119 870)
        (1113 1019 1111 1021 1111 1020 1111 1017 1113 1016 1114 1017)
        (1134 893 1134 896 1130 893 1131 892)
        (1092 916 1090 917 1089 915 1090 913 1092 915)
        (1134 880 1133 883 1131 881 1133 879)
        (988 988 987 989 984 986 986 985)
        (992 987 989 988 988 986 991 985)
        (1120 916 1118 917 1117 915 1119 913)
        (1076 768 1075 769 1073 766 1073 765 1076 766)
        (1117 860 1116 863 1113 861 1114 860)
      )
      #:holes '(
        (1272 900 1262 901 1257 900 1251 904 1253 905 1261 904 1266 907 1271 908 1271 902 1276 899 1279 893 1287 888 1307 875 1309 871 1281 888)
      )
    )
    (province-form
      #:key 'hamburg
      #:name "Hamburg"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Hamburg") (nl . "Hamburg") (fr . "Hambourg") (da . "Hamburg"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1900000)
        '(property nuts2021 DE60)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Hamburg"
          #:inhabitants 1900000
          #:role 'state-capital
        )
        (division-list
          #:kind 'borough
          #:local-kind 'bezirk
          #:name "Altona"
          #:inhabitants 280000
          #:role 'city
        )
        (division-list
          #:kind 'borough
          #:local-kind 'bezirk
          #:name "Harburg"
          #:inhabitants 170000
          #:role 'city
        )
        (division-list
          #:kind 'borough
          #:local-kind 'bezirk
          #:name "Bergedorf"
          #:inhabitants 130000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 10000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'holy_roman_empire
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 38000
          #:division-kind 'free_city
          #:local-kind 'reichsstadt
          #:name "Free Imperial City of Hamburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'holy_roman_empire
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 190000
          #:division-kind 'free_city
          #:local-kind 'reichsstadt
          #:name "Free Imperial City of Hamburg"
        )
      )
      #:polygons '(
        (1329 1111 1330 1106 1336 1106 1344 1101 1347 1103 1346 1107 1343 1109 1341 1116 1347 1121 1348 1126 1352 1128 1348 1132 1348 1138 1348 1139 1341 1142 1342 1150 1344 1156 1350 1157 1352 1161 1355 1162 1356 1166 1366 1176 1366 1178 1359 1182 1354 1188 1345 1187 1326 1171 1321 1176 1321 1179 1315 1182 1310 1179 1304 1183 1305 1177 1302 1173 1295 1177 1286 1168 1286 1164 1281 1160 1282 1148 1275 1147 1278 1138 1281 1129 1287 1137 1288 1138 1291 1139 1292 1138 1299 1130 1303 1122 1309 1122 1315 1123 1317 1116 1327 1116)
        (1081 1056 1081 1052 1083 1051 1086 1053 1085 1055 1083 1056)
        (1070 1047 1071 1045 1073 1045 1074 1043 1075 1044 1073 1048 1071 1048)
      )
    )
    (province-form
      #:key 'lueneburg
      #:name "Lüneburg"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Lüneburg") (nl . "Lüneburg") (fr . "Lunebourg") (da . "Lüneburg"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1740000)
        '(property nuts2021 DE93)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Lüneburg"
          #:inhabitants 77000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Celle"
          #:inhabitants 70000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Stade"
          #:inhabitants 48000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Buxtehude"
          #:inhabitants 41000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 9000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brunswick_luneburg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 35000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Brunswick-Lüneburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_hanover
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 174000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Hanover"
        )
      )
      #:polygons '(
        (1128 1076 1146 1077 1158 1075 1164 1076 1163 1075 1164 1074 1166 1074 1170 1071 1172 1071 1174 1070 1183 1068 1189 1068 1195 1069 1197 1069 1201 1070 1204 1070 1204 1067 1211 1072 1217 1081 1227 1100 1233 1105 1237 1108 1241 1114 1245 1127 1248 1132 1256 1138 1267 1145 1275 1147 1282 1148 1281 1160 1286 1164 1286 1168 1295 1177 1302 1173 1305 1177 1304 1183 1310 1179 1315 1182 1321 1179 1321 1176 1326 1171 1345 1187 1354 1188 1359 1182 1366 1178 1376 1181 1391 1190 1396 1193 1398 1194 1400 1194 1404 1195 1405 1195 1407 1197 1409 1197 1411 1196 1428 1195 1438 1206 1442 1208 1448 1210 1462 1200 1471 1204 1472 1205 1474 1208 1475 1216 1478 1218 1485 1230 1487 1233 1495 1238 1496 1240 1499 1241 1504 1243 1503 1246 1501 1249 1502 1250 1503 1254 1504 1254 1505 1254 1507 1252 1510 1252 1512 1254 1514 1256 1516 1258 1517 1264 1527 1275 1543 1269 1553 1276 1559 1276 1567 1280 1561 1289 1554 1288 1552 1294 1551 1298 1553 1304 1547 1305 1537 1313 1523 1320 1518 1318 1512 1319 1507 1315 1499 1313 1491 1315 1488 1311 1480 1311 1474 1312 1472 1318 1464 1326 1456 1328 1449 1326 1442 1328 1438 1329 1437 1333 1436 1335 1436 1341 1422 1348 1410 1340 1405 1333 1404 1332 1399 1332 1397 1333 1390 1337 1387 1336 1381 1345 1380 1351 1375 1359 1380 1375 1378 1382 1382 1389 1378 1397 1380 1400 1372 1402 1360 1414 1359 1419 1346 1413 1339 1416 1334 1413 1329 1407 1317 1407 1313 1404 1315 1397 1312 1394 1299 1393 1298 1390 1291 1391 1276 1381 1273 1383 1271 1390 1265 1390 1262 1388 1261 1382 1255 1378 1252 1372 1247 1372 1245 1375 1241 1371 1240 1365 1237 1363 1235 1358 1227 1359 1220 1356 1218 1358 1216 1361 1213 1361 1213 1360 1215 1357 1212 1348 1209 1345 1207 1336 1201 1339 1198 1334 1192 1335 1193 1333 1195 1328 1190 1325 1193 1321 1189 1317 1187 1313 1185 1315 1179 1315 1174 1313 1170 1309 1164 1308 1161 1309 1158 1316 1154 1316 1147 1300 1147 1294 1150 1291 1148 1286 1157 1278 1155 1272 1157 1264 1154 1259 1159 1257 1153 1250 1147 1254 1140 1255 1134 1247 1122 1247 1117 1243 1109 1244 1103 1239 1097 1241 1096 1239 1098 1235 1097 1234 1091 1235 1085 1231 1081 1231 1083 1195 1082 1168 1100 1164 1106 1157 1105 1149 1102 1143 1104 1138 1104 1136 1097 1137 1086 1134 1081 1121 1080 1113 1090 1081 1093 1074 1101 1064 1112 1061 1112 1064 1119 1071)
      )
      #:holes '(
        (1108 1133 1107 1136 1105 1134 1107 1132)
      )
    )
    (province-form
      #:key 'hanover
      #:name "Hanover"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Hannover") (nl . "Hannover") (fr . "Hanovre") (da . "Hannover"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2170000)
        '(property nuts2021 DE92)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Hannover"
          #:inhabitants 538000
          #:role 'state-capital
          #:names '((en . "Hanover") (fr . "Hanovre"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Garbsen"
          #:inhabitants 62000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Laatzen"
          #:inhabitants 42000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Lehrte"
          #:inhabitants 45000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 11000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brunswick_luneburg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 43000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Brunswick-Lüneburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_hanover
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 217000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Hanover"
        )
      )
      #:polygons '(
        (1125 1276 1133 1283 1138 1284 1141 1281 1148 1286 1150 1291 1147 1294 1147 1300 1154 1316 1158 1316 1161 1309 1164 1308 1170 1309 1174 1313 1179 1315 1185 1315 1187 1313 1189 1317 1193 1321 1190 1325 1195 1328 1193 1333 1192 1335 1198 1334 1201 1339 1207 1336 1209 1345 1212 1348 1215 1357 1213 1360 1213 1361 1216 1361 1218 1358 1220 1356 1227 1359 1235 1358 1237 1363 1240 1365 1241 1371 1245 1375 1247 1372 1252 1372 1255 1378 1261 1382 1262 1388 1265 1390 1271 1390 1273 1383 1276 1381 1291 1391 1298 1390 1299 1393 1312 1394 1315 1397 1313 1404 1317 1407 1329 1407 1334 1413 1339 1416 1346 1413 1359 1419 1360 1414 1362 1415 1361 1420 1363 1424 1362 1428 1363 1430 1358 1432 1356 1436 1350 1435 1346 1442 1339 1443 1338 1445 1341 1451 1339 1453 1337 1460 1331 1457 1329 1466 1323 1471 1322 1476 1318 1479 1318 1485 1327 1487 1338 1484 1343 1486 1347 1484 1356 1490 1358 1497 1354 1500 1353 1498 1349 1499 1346 1506 1347 1508 1348 1512 1345 1518 1349 1525 1348 1533 1350 1542 1348 1544 1349 1552 1348 1554 1332 1554 1328 1562 1323 1558 1317 1559 1319 1566 1314 1569 1309 1567 1301 1568 1287 1573 1284 1578 1272 1575 1267 1585 1263 1586 1261 1590 1252 1597 1248 1609 1240 1613 1231 1621 1228 1628 1229 1632 1226 1634 1221 1634 1220 1633 1221 1629 1223 1627 1222 1623 1224 1620 1222 1615 1223 1612 1220 1611 1220 1609 1221 1606 1224 1605 1225 1602 1230 1597 1230 1594 1228 1592 1230 1588 1230 1587 1229 1585 1233 1581 1233 1579 1225 1580 1218 1578 1212 1581 1214 1579 1215 1570 1213 1566 1209 1563 1204 1561 1204 1557 1205 1553 1203 1550 1197 1550 1193 1553 1191 1552 1189 1548 1191 1540 1188 1531 1190 1525 1185 1519 1183 1518 1185 1513 1182 1509 1176 1509 1173 1508 1170 1506 1167 1508 1164 1509 1164 1508 1163 1500 1159 1494 1167 1496 1167 1488 1171 1485 1158 1476 1157 1473 1160 1463 1165 1457 1173 1453 1181 1439 1176 1430 1182 1421 1176 1417 1170 1417 1163 1426 1159 1429 1157 1434 1151 1441 1145 1441 1137 1444 1116 1443 1115 1416 1112 1412 1106 1409 1092 1416 1083 1414 1077 1418 1075 1426 1070 1430 1062 1430 1051 1427 1053 1416 1054 1408 1059 1403 1058 1398 1054 1395 1051 1381 1053 1369 1068 1360 1077 1356 1078 1353 1075 1343 1076 1339 1085 1338 1090 1333 1091 1332 1103 1326 1106 1312 1111 1310 1113 1308 1112 1299 1107 1297 1106 1294 1107 1286 1109 1284 1111 1284 1112 1280 1113 1279 1114 1279 1116 1277 1119 1279)
      )
    )
    (province-form
      #:key 'brunswick
      #:name "Brunswick"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Braunschweig") (nl . "Brunswijk") (fr . "Brunswick") (da . "Braunschweig"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1600000)
        '(property nuts2021 DE91)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Braunschweig"
          #:inhabitants 251000
          #:role 'regional-capital
          #:names '((en . "Brunswick") (fr . "Brunswick") (nl . "Brunswijk"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Wolfsburg"
          #:inhabitants 125000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Salzgitter"
          #:inhabitants 104000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Wolfenbüttel"
          #:inhabitants 52000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 8000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_brunswick_luneburg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 32000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Brunswick-Lüneburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_hanover
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 160000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Hanover"
        )
      )
      #:polygons '(
        (1405 1333 1410 1340 1422 1348 1436 1341 1437 1345 1441 1353 1442 1360 1447 1362 1453 1372 1462 1387 1470 1385 1469 1389 1465 1394 1465 1400 1468 1407 1475 1417 1467 1418 1464 1423 1468 1432 1476 1442 1484 1449 1482 1454 1473 1458 1479 1465 1477 1469 1477 1472 1481 1476 1486 1485 1477 1493 1477 1498 1483 1501 1481 1508 1467 1518 1469 1524 1468 1529 1466 1529 1454 1529 1453 1530 1452 1531 1449 1531 1447 1532 1443 1532 1420 1533 1420 1537 1416 1541 1409 1541 1405 1543 1410 1550 1417 1555 1414 1562 1419 1569 1418 1573 1409 1583 1408 1592 1409 1600 1415 1606 1422 1618 1423 1628 1427 1635 1423 1636 1418 1640 1417 1645 1418 1649 1421 1652 1420 1656 1412 1651 1405 1656 1398 1657 1394 1652 1385 1648 1376 1649 1376 1655 1375 1660 1371 1666 1366 1668 1364 1673 1353 1678 1349 1676 1346 1678 1345 1684 1340 1685 1340 1689 1331 1688 1329 1691 1326 1689 1319 1692 1316 1697 1306 1703 1306 1699 1302 1692 1299 1695 1295 1694 1295 1703 1293 1702 1292 1696 1287 1695 1286 1700 1272 1706 1277 1717 1282 1716 1281 1720 1276 1723 1266 1718 1260 1718 1259 1716 1250 1712 1248 1709 1248 1707 1251 1705 1249 1702 1251 1698 1261 1693 1259 1685 1261 1679 1253 1667 1257 1664 1257 1658 1262 1658 1262 1656 1261 1656 1259 1654 1259 1652 1259 1650 1260 1650 1262 1650 1266 1654 1268 1654 1269 1652 1268 1650 1261 1644 1259 1637 1250 1639 1246 1636 1242 1639 1239 1637 1238 1632 1230 1633 1229 1633 1226 1634 1229 1632 1228 1628 1231 1621 1240 1613 1248 1609 1252 1597 1261 1590 1263 1586 1267 1585 1272 1575 1284 1578 1287 1573 1301 1568 1309 1567 1314 1569 1319 1566 1317 1559 1323 1558 1328 1562 1332 1554 1348 1554 1349 1552 1348 1544 1350 1542 1348 1533 1349 1525 1345 1518 1348 1512 1347 1508 1346 1506 1349 1499 1353 1498 1354 1500 1358 1497 1356 1490 1347 1484 1343 1486 1338 1484 1327 1487 1318 1485 1318 1479 1322 1476 1323 1471 1329 1466 1331 1457 1337 1460 1339 1453 1341 1451 1338 1445 1339 1443 1346 1442 1350 1435 1356 1436 1358 1432 1363 1430 1362 1428 1363 1424 1361 1420 1362 1415 1360 1414 1372 1402 1380 1400 1378 1397 1382 1389 1378 1382 1380 1375 1375 1359 1380 1351 1381 1345 1387 1336 1390 1337 1397 1333 1399 1332 1404 1332)
      )
    )
    (province-form
      #:key 'bremen
      #:name "Bremen"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Bremen") (nl . "Bremen") (fr . "Brême") (da . "Bremen"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 685000)
        '(property nuts2021 DE50)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bremen"
          #:inhabitants 570000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bremerhaven"
          #:inhabitants 114000
          #:role 'city
        )
        (division-list
          #:kind 'borough
          #:local-kind 'bezirk
          #:name "Vegesack"
          #:inhabitants 35000
          #:role 'city
        )
        (division-list
          #:kind 'borough
          #:local-kind 'bezirk
          #:name "Blumenthal"
          #:inhabitants 38000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 3000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'holy_roman_empire
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 14000
          #:division-kind 'free_city
          #:local-kind 'reichsstadt
          #:name "Free Imperial City of Bremen"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'holy_roman_empire
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 68000
          #:division-kind 'free_city
          #:local-kind 'reichsstadt
          #:name "Free Imperial City of Bremen"
        )
      )
      #:polygons '(
        (1085 1231 1091 1235 1097 1234 1098 1235 1096 1239 1097 1241 1103 1239 1109 1244 1117 1243 1122 1247 1134 1247 1140 1255 1147 1254 1153 1250 1159 1257 1154 1259 1157 1264 1155 1272 1157 1278 1148 1286 1141 1281 1138 1284 1133 1283 1125 1276 1119 1279 1116 1277 1115 1275 1116 1271 1115 1269 1114 1268 1110 1266 1109 1265 1109 1262 1107 1261 1101 1246 1087 1240 1081 1231)
        (1086 1134 1097 1137 1104 1136 1104 1138 1102 1143 1105 1149 1106 1157 1100 1164 1082 1168 1084 1163 1091 1155 1091 1152 1084 1143 1081 1138)
        (1108 1133 1107 1136 1105 1134 1107 1132)
      )
    )
    (province-form
      #:key 'mecklenburg_vorpommern
      #:name "Mecklenburg-Western Pomerania"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Mecklenburg-Vorpommern") (nl . "Mecklenburg-Voor-Pommeren") (fr . "Mecklembourg-Poméranie-Occidentale") (da . "Mecklenburg-Vorpommern"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1610000)
        '(property nuts2021 DE80)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Schwerin"
          #:inhabitants 96000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Rostock"
          #:inhabitants 209000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Stralsund"
          #:inhabitants 59000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Greifswald"
          #:inhabitants 60000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 8000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Polabian Slavs"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_mecklenburg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 32000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Mecklenburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'duchy_of_mecklenburg
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 161000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Mecklenburg"
        )
      )
      #:polygons '(
        (1740 933 1744 937 1753 936 1759 944 1765 942 1773 931 1784 925 1785 921 1788 920 1791 923 1792 933 1800 940 1800 948 1805 956 1805 962 1814 965 1822 972 1831 974 1837 984 1841 990 1850 991 1850 996 1859 1009 1862 1011 1863 1010 1863 1005 1865 1003 1879 999 1895 991 1897 992 1899 996 1906 1000 1906 993 1913 990 1918 1001 1924 1008 1945 1020 1979 1052 1975 1056 1977 1068 1952 1066 1934 1073 1920 1072 1920 1067 1927 1064 1931 1058 1932 1051 1929 1042 1930 1039 1936 1038 1939 1045 1947 1046 1949 1034 1941 1022 1936 1019 1931 1019 1929 1027 1924 1031 1922 1030 1922 1025 1921 1023 1909 1028 1928 1053 1926 1058 1916 1068 1915 1071 1917 1073 1938 1091 1955 1098 1970 1100 1981 1097 1983 1101 1982 1107 1985 1111 1987 1115 1986 1119 1988 1127 1993 1132 1992 1138 1991 1149 1994 1159 1998 1163 1999 1168 2001 1174 2002 1183 2005 1192 2005 1198 2008 1205 1994 1210 1983 1223 1961 1222 1962 1216 1978 1197 1981 1188 1980 1180 1971 1180 1964 1177 1955 1183 1944 1178 1931 1180 1929 1178 1930 1173 1925 1168 1923 1160 1916 1156 1911 1148 1909 1151 1909 1156 1915 1162 1914 1165 1909 1167 1899 1167 1898 1167 1888 1175 1884 1183 1874 1187 1873 1194 1869 1198 1867 1208 1862 1214 1856 1214 1849 1225 1847 1225 1843 1219 1834 1218 1827 1222 1825 1230 1821 1233 1815 1226 1809 1226 1805 1228 1800 1236 1785 1247 1782 1244 1783 1240 1782 1239 1768 1242 1762 1238 1751 1240 1747 1238 1747 1232 1736 1230 1735 1225 1733 1224 1725 1226 1713 1221 1700 1224 1697 1219 1693 1216 1692 1212 1682 1208 1681 1207 1671 1206 1666 1198 1661 1199 1658 1202 1654 1197 1651 1198 1645 1200 1642 1195 1639 1195 1638 1200 1634 1204 1633 1211 1627 1213 1622 1218 1614 1219 1608 1225 1602 1225 1603 1229 1602 1230 1601 1230 1590 1232 1581 1227 1572 1228 1564 1233 1562 1236 1562 1249 1557 1256 1552 1257 1540 1253 1537 1254 1534 1260 1516 1258 1514 1256 1512 1254 1510 1252 1507 1252 1505 1254 1504 1254 1503 1254 1502 1250 1501 1249 1503 1246 1504 1243 1499 1241 1496 1240 1495 1238 1487 1233 1485 1230 1478 1218 1475 1216 1474 1208 1472 1205 1471 1204 1462 1200 1448 1210 1442 1208 1438 1206 1428 1195 1411 1196 1414 1190 1415 1180 1417 1173 1420 1171 1426 1172 1427 1168 1436 1165 1441 1159 1442 1158 1445 1157 1447 1150 1447 1142 1452 1144 1461 1142 1461 1138 1463 1129 1466 1124 1465 1115 1461 1111 1451 1110 1445 1106 1443 1100 1442 1100 1437 1098 1438 1087 1437 1082 1435 1073 1438 1066 1442 1065 1456 1054 1459 1055 1461 1059 1466 1057 1465 1055 1458 1052 1459 1045 1485 1032 1500 1031 1511 1038 1513 1046 1516 1049 1528 1047 1543 1057 1548 1052 1548 1046 1543 1040 1537 1041 1535 1035 1542 1030 1548 1028 1550 1030 1551 1035 1557 1027 1562 1027 1565 1023 1566 1018 1571 1014 1572 1011 1570 1006 1576 1000 1582 995 1606 997 1630 989 1644 989 1645 1003 1646 1004 1647 996 1651 992 1649 987 1662 971 1675 964 1684 956 1711 912 1719 918 1734 921 1775 922 1774 925 1768 927 1739 929)
        (1848 869 1847 873 1848 880 1853 886 1859 888 1885 885 1889 888 1892 891 1892 899 1881 909 1877 913 1877 917 1878 923 1882 929 1893 933 1903 946 1899 963 1896 963 1891 958 1895 952 1892 946 1884 948 1877 945 1866 947 1845 965 1846 967 1850 967 1852 970 1852 973 1848 976 1839 973 1836 967 1828 968 1820 965 1817 960 1811 960 1811 959 1812 955 1806 948 1808 940 1822 939 1825 936 1820 927 1813 925 1812 920 1808 918 1810 913 1813 909 1820 910 1822 914 1825 912 1821 904 1813 903 1812 895 1826 893 1834 899 1835 892 1843 887 1845 894 1844 899 1849 899 1853 909 1862 912 1862 918 1864 921 1864 925 1871 925 1872 915 1867 910 1867 901 1865 895 1850 888 1844 879 1837 886 1827 890 1831 872 1829 870 1822 873 1822 870 1832 862 1852 860 1854 861 1854 863)
        (1810 880 1811 883 1809 885 1808 882 1806 884 1804 885 1805 887 1804 888 1806 895 1800 901 1800 900 1803 888 1802 883 1806 880)
        (1560 1017 1558 1020 1558 1014 1562 1009 1568 1007 1568 1009 1565 1011 1564 1013)
        (1814 891 1813 891 1812 889 1813 888 1823 879 1823 883 1817 888)
        (1799 910 1797 917 1796 916 1797 911 1797 908)
        (1796 919 1793 921 1792 920 1795 916)
        (1933 1026 1931 1030 1930 1029 1932 1025)
        (1932 971 1931 973 1929 971 1932 968)
        (1873 951 1869 952 1869 950 1872 949)
      )
    )
    (province-form
      #:key 'brandenburg
      #:name "Brandenburg"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Brandenburg") (nl . "Brandenburg") (fr . "Brandebourg") (da . "Brandenburg"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2570000)
        '(property nuts2021 DE40)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Potsdam"
          #:inhabitants 185000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Cottbus"
          #:inhabitants 98000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Brandenburg an der Havel"
          #:inhabitants 73000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Frankfurt (Oder)"
          #:inhabitants 58000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 13000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Polabian Slavs"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'margraviate_of_brandenburg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 51000
          #:division-kind 'margraviate
          #:local-kind 'markgrafschaft
          #:name "Margraviate of Brandenburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 257000
          #:division-kind 'kingdom
          #:local-kind 'koenigreich
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (1923 1160 1925 1168 1930 1173 1929 1178 1931 1180 1944 1178 1955 1183 1964 1177 1971 1180 1980 1180 1981 1188 1978 1197 1962 1216 1961 1222 1983 1223 1994 1210 2008 1205 2007 1210 2009 1217 2013 1219 2013 1222 2009 1230 2006 1235 2002 1239 2001 1246 2004 1254 2000 1270 1997 1276 1988 1284 1973 1294 1966 1299 1966 1304 1968 1315 1968 1320 1963 1328 1964 1332 1968 1333 1977 1335 1987 1346 1998 1352 2012 1370 2014 1371 2015 1372 2016 1374 2017 1376 2021 1379 2024 1381 2032 1384 2037 1388 2043 1397 2038 1408 2039 1413 2042 1418 2038 1427 2029 1434 2027 1443 2029 1448 2032 1460 2034 1464 2034 1470 2037 1474 2051 1478 2054 1483 2054 1488 2052 1494 2053 1501 2050 1508 2050 1514 2062 1526 2060 1537 2056 1543 2054 1551 2056 1557 2051 1569 2039 1581 2036 1588 2038 1593 2044 1597 2048 1613 2058 1624 2061 1629 2063 1643 2058 1650 2053 1647 2053 1651 2049 1658 2039 1658 2037 1653 2033 1651 2025 1657 2015 1657 2013 1661 2004 1661 1995 1669 1993 1666 1987 1663 1969 1661 1965 1661 1964 1665 1960 1666 1956 1673 1956 1677 1950 1677 1952 1685 1950 1688 1950 1692 1944 1698 1943 1703 1940 1703 1939 1699 1937 1698 1927 1703 1919 1701 1918 1703 1902 1706 1895 1703 1888 1704 1881 1704 1879 1701 1876 1701 1872 1704 1869 1701 1868 1696 1860 1694 1857 1690 1854 1691 1850 1684 1846 1690 1838 1688 1831 1696 1828 1697 1828 1700 1821 1698 1820 1696 1818 1688 1818 1682 1816 1678 1819 1667 1816 1658 1810 1654 1811 1646 1806 1642 1801 1643 1795 1634 1811 1624 1812 1618 1815 1615 1810 1604 1812 1594 1807 1582 1811 1580 1810 1576 1807 1574 1799 1577 1793 1576 1792 1575 1794 1570 1783 1568 1783 1565 1780 1560 1775 1560 1771 1562 1765 1560 1762 1553 1753 1553 1751 1549 1734 1541 1726 1548 1716 1548 1714 1543 1708 1541 1705 1535 1699 1539 1689 1532 1683 1527 1680 1520 1674 1517 1672 1511 1669 1508 1668 1507 1665 1500 1669 1496 1670 1490 1675 1486 1669 1479 1672 1469 1678 1456 1676 1451 1678 1448 1677 1445 1677 1441 1674 1438 1680 1428 1681 1422 1678 1418 1673 1418 1670 1412 1667 1411 1663 1416 1660 1417 1657 1415 1659 1408 1653 1407 1658 1397 1658 1385 1662 1385 1667 1383 1667 1372 1662 1359 1665 1355 1663 1349 1665 1343 1669 1342 1670 1338 1669 1333 1666 1325 1660 1321 1651 1325 1650 1320 1650 1317 1646 1320 1635 1317 1626 1319 1608 1312 1604 1309 1606 1304 1605 1301 1590 1292 1583 1293 1579 1287 1573 1285 1573 1279 1567 1280 1559 1276 1553 1276 1543 1269 1527 1275 1517 1264 1516 1258 1534 1260 1537 1254 1540 1253 1552 1257 1557 1256 1562 1249 1562 1236 1564 1233 1572 1228 1581 1227 1590 1232 1601 1230 1602 1230 1603 1229 1602 1225 1608 1225 1614 1219 1622 1218 1627 1213 1633 1211 1634 1204 1638 1200 1639 1195 1642 1195 1645 1200 1651 1198 1654 1197 1658 1202 1661 1199 1666 1198 1671 1206 1681 1207 1682 1208 1692 1212 1693 1216 1697 1219 1700 1224 1713 1221 1725 1226 1733 1224 1735 1225 1736 1230 1747 1232 1747 1238 1751 1240 1762 1238 1768 1242 1782 1239 1783 1240 1782 1244 1785 1247 1800 1236 1805 1228 1809 1226 1815 1226 1821 1233 1825 1230 1827 1222 1834 1218 1843 1219 1847 1225 1849 1225 1856 1214 1862 1214 1867 1208 1869 1198 1873 1194 1874 1187 1884 1183 1888 1175 1898 1167 1899 1167 1909 1167 1914 1165 1915 1162 1909 1156 1909 1151 1911 1148 1916 1156)
        (1817 1687 1816 1691 1814 1690 1814 1688)
      )
      #:holes '(
        (1853 1448 1848 1447 1840 1440 1836 1442 1833 1438 1827 1440 1825 1437 1823 1437 1814 1440 1812 1443 1806 1442 1801 1438 1805 1433 1804 1428 1805 1423 1811 1416 1811 1413 1806 1409 1810 1399 1809 1393 1813 1391 1820 1393 1819 1389 1821 1385 1828 1383 1832 1376 1834 1376 1835 1383 1839 1385 1845 1384 1849 1378 1854 1381 1859 1377 1859 1374 1863 1373 1868 1380 1865 1387 1866 1391 1876 1397 1878 1399 1879 1404 1882 1405 1889 1409 1886 1414 1883 1423 1891 1423 1899 1427 1904 1430 1902 1437 1902 1440 1899 1442 1896 1444 1896 1447 1888 1457 1887 1455 1888 1450 1887 1448 1882 1448 1879 1444 1876 1445 1871 1444 1869 1442 1863 1442 1859 1437 1853 1440)
      )
    )
    (province-form
      #:key 'berlin
      #:name "Berlin"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Berlin") (nl . "Berlijn") (fr . "Berlin") (da . "Berlin"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 3870000)
        '(property nuts2021 DE30)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Berlin"
          #:inhabitants 3870000
          #:role 'national-capital
        )
        (division-list
          #:kind 'borough
          #:local-kind 'bezirk
          #:name "Spandau"
          #:inhabitants 250000
          #:role 'city
        )
        (division-list
          #:kind 'borough
          #:local-kind 'bezirk
          #:name "Neukölln"
          #:inhabitants 330000
          #:role 'city
        )
        (division-list
          #:kind 'borough
          #:local-kind 'bezirk
          #:name "Köpenick"
          #:inhabitants 68000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 19000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Semnones"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'margraviate_of_brandenburg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 77000
          #:division-kind 'margraviate
          #:local-kind 'markgrafschaft
          #:name "Margraviate of Brandenburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 387000
          #:division-kind 'kingdom
          #:local-kind 'koenigreich
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (1853 1448 1848 1447 1840 1440 1836 1442 1833 1438 1827 1440 1825 1437 1823 1437 1814 1440 1812 1443 1806 1442 1801 1438 1805 1433 1804 1428 1805 1423 1811 1416 1811 1413 1806 1409 1810 1399 1809 1393 1813 1391 1820 1393 1819 1389 1821 1385 1828 1383 1832 1376 1834 1376 1835 1383 1839 1385 1845 1384 1849 1378 1854 1381 1859 1377 1859 1374 1863 1373 1868 1380 1865 1387 1866 1391 1876 1397 1878 1399 1879 1404 1882 1405 1889 1409 1886 1414 1883 1423 1891 1423 1899 1427 1904 1430 1902 1437 1902 1440 1899 1442 1896 1444 1896 1447 1888 1457 1887 1455 1888 1450 1887 1448 1882 1448 1879 1444 1876 1445 1871 1444 1869 1442 1863 1442 1859 1437 1853 1440)
      )
    )
    (province-form
      #:key 'saxony_anhalt
      #:name "Saxony-Anhalt"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Sachsen-Anhalt") (nl . "Saksen-Anhalt") (fr . "Saxe-Anhalt") (da . "Sachsen-Anhalt"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2180000)
        '(property nuts2021 DEE0)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Magdeburg"
          #:inhabitants 240000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Halle (Saale)"
          #:inhabitants 240000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Dessau-Roßlau"
          #:inhabitants 78000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Stendal"
          #:inhabitants 39000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 11000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Polabian Slavs"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'archbishopric_of_magdeburg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 44000
          #:division-kind 'prince-bishopric
          #:local-kind 'erzbistum
          #:name "Prince-Archbishopric of Magdeburg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 218000
          #:division-kind 'kingdom
          #:local-kind 'koenigreich
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (1579 1287 1583 1293 1590 1292 1605 1301 1606 1304 1604 1309 1608 1312 1626 1319 1635 1317 1646 1320 1650 1317 1650 1320 1651 1325 1660 1321 1666 1325 1669 1333 1670 1338 1669 1342 1665 1343 1663 1349 1665 1355 1662 1359 1667 1372 1667 1383 1662 1385 1658 1385 1658 1397 1653 1407 1659 1408 1657 1415 1660 1417 1663 1416 1667 1411 1670 1412 1673 1418 1678 1418 1681 1422 1680 1428 1674 1438 1677 1441 1677 1445 1678 1448 1676 1451 1678 1456 1672 1469 1669 1479 1675 1486 1670 1490 1669 1496 1665 1500 1668 1507 1669 1508 1672 1511 1674 1517 1680 1520 1683 1527 1689 1532 1699 1539 1705 1535 1708 1541 1714 1543 1716 1548 1726 1548 1734 1541 1751 1549 1753 1553 1762 1553 1765 1560 1771 1562 1775 1560 1780 1560 1783 1565 1783 1568 1794 1570 1792 1575 1793 1576 1799 1577 1807 1574 1810 1576 1811 1580 1807 1582 1812 1594 1810 1604 1815 1615 1812 1618 1811 1624 1795 1634 1791 1635 1789 1630 1786 1628 1783 1629 1782 1632 1778 1635 1772 1634 1770 1630 1766 1631 1762 1625 1751 1633 1738 1630 1734 1638 1730 1641 1727 1639 1721 1639 1718 1643 1708 1646 1700 1644 1696 1650 1684 1650 1675 1656 1668 1655 1662 1663 1661 1666 1662 1674 1654 1681 1655 1688 1660 1691 1658 1696 1661 1714 1654 1718 1657 1728 1657 1731 1660 1734 1662 1744 1658 1751 1663 1753 1661 1762 1667 1765 1666 1769 1666 1772 1675 1775 1670 1788 1675 1789 1676 1793 1669 1804 1668 1810 1666 1813 1664 1814 1664 1810 1659 1806 1656 1809 1651 1808 1645 1805 1634 1807 1631 1801 1626 1800 1626 1794 1621 1791 1617 1791 1616 1788 1613 1785 1594 1787 1590 1783 1589 1782 1584 1781 1583 1776 1578 1771 1571 1772 1564 1769 1559 1772 1550 1772 1547 1770 1545 1762 1548 1759 1547 1751 1543 1745 1536 1746 1532 1742 1534 1736 1538 1737 1548 1724 1541 1715 1541 1712 1538 1711 1537 1711 1537 1710 1536 1709 1535 1707 1535 1701 1528 1700 1524 1695 1514 1697 1508 1694 1499 1696 1498 1696 1485 1690 1476 1692 1471 1690 1468 1680 1469 1676 1465 1671 1464 1666 1464 1661 1458 1658 1456 1650 1457 1647 1463 1647 1461 1642 1457 1643 1453 1639 1452 1638 1447 1639 1445 1636 1438 1634 1427 1635 1423 1628 1422 1618 1415 1606 1409 1600 1408 1592 1409 1583 1418 1573 1419 1569 1414 1562 1417 1555 1410 1550 1405 1543 1409 1541 1416 1541 1420 1537 1420 1533 1443 1532 1447 1532 1449 1531 1452 1531 1453 1530 1454 1529 1466 1529 1468 1529 1469 1524 1467 1518 1481 1508 1483 1501 1477 1498 1477 1493 1486 1485 1481 1476 1477 1472 1477 1469 1479 1465 1473 1458 1482 1454 1484 1449 1476 1442 1468 1432 1464 1423 1467 1418 1475 1417 1468 1407 1465 1400 1465 1394 1469 1389 1470 1385 1462 1387 1453 1372 1447 1362 1442 1360 1441 1353 1437 1345 1436 1341 1436 1335 1437 1333 1438 1329 1442 1328 1449 1326 1456 1328 1464 1326 1472 1318 1474 1312 1480 1311 1488 1311 1491 1315 1499 1313 1507 1315 1512 1319 1518 1318 1523 1320 1537 1313 1547 1305 1553 1304 1551 1298 1552 1294 1554 1288 1561 1289 1567 1280 1573 1279 1573 1285)
      )
    )
    (province-form
      #:key 'leipzig
      #:name "Leipzig"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Leipzig") (nl . "Leipzig") (fr . "Leipzig") (da . "Leipzig"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1070000)
        '(property nuts2021 DED5)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Leipzig"
          #:inhabitants 601000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Grimma"
          #:inhabitants 28000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Delitzsch"
          #:inhabitants 25000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Wurzen"
          #:inhabitants 16000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 5000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Sorbs"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'electorate_of_saxony
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 21000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Saxony"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_saxony
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 107000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Saxony"
        )
      )
      #:polygons '(
        (1762 1625 1766 1631 1770 1630 1772 1634 1778 1635 1782 1632 1783 1629 1786 1628 1789 1630 1791 1635 1795 1634 1801 1643 1806 1642 1811 1646 1810 1654 1816 1658 1819 1667 1816 1678 1818 1682 1818 1688 1820 1696 1816 1702 1819 1705 1820 1723 1820 1731 1818 1734 1818 1740 1804 1742 1803 1744 1796 1744 1791 1747 1784 1742 1775 1743 1770 1746 1765 1758 1769 1765 1769 1773 1759 1775 1755 1773 1747 1773 1743 1782 1744 1787 1743 1792 1744 1797 1741 1798 1737 1802 1727 1804 1725 1800 1721 1802 1714 1799 1714 1793 1710 1791 1709 1783 1704 1782 1702 1778 1689 1779 1683 1773 1675 1775 1666 1772 1666 1769 1667 1765 1661 1762 1663 1753 1658 1751 1662 1744 1660 1734 1657 1731 1657 1728 1654 1718 1661 1714 1658 1696 1660 1691 1655 1688 1654 1681 1662 1674 1661 1666 1662 1663 1668 1655 1675 1656 1684 1650 1696 1650 1700 1644 1708 1646 1718 1643 1721 1639 1727 1639 1730 1641 1734 1638 1738 1630 1751 1633)
      )
      #:holes '(
        (1817 1687 1816 1691 1814 1690 1814 1688)
      )
    )
    (province-form
      #:key 'dresden
      #:name "Dresden"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Dresden") (nl . "Dresden") (fr . "Dresde") (da . "Dresden"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1600000)
        '(property nuts2021 DED2)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Dresden"
          #:inhabitants 557000
          #:role 'state-capital
          #:names '((fr . "Dresde"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Görlitz"
          #:inhabitants 56000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bautzen"
          #:inhabitants 38000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Meißen"
          #:inhabitants 28000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 8000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Sorbs"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'electorate_of_saxony
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 32000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Saxony"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_saxony
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 160000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Saxony"
        )
      )
      #:polygons '(
        (2055 1656 2059 1665 2068 1667 2077 1673 2087 1676 2092 1679 2095 1686 2094 1698 2097 1703 2096 1706 2097 1714 2105 1725 2105 1736 2102 1746 2099 1758 2099 1767 2097 1770 2097 1777 2094 1785 2087 1801 2087 1805 2084 1807 2083 1814 2072 1827 2072 1832 2070 1838 2068 1843 2064 1844 2057 1843 2055 1840 2049 1838 2047 1837 2045 1837 2042 1836 2041 1835 2040 1835 2045 1822 2045 1817 2035 1820 2032 1819 2032 1817 2036 1808 2037 1802 2032 1797 2028 1797 2022 1793 2022 1788 2020 1788 2020 1792 2015 1790 2008 1794 2004 1792 2002 1788 1996 1788 1993 1785 1991 1785 1988 1789 1988 1794 1985 1797 1984 1802 1988 1804 1994 1803 1994 1805 1992 1807 1993 1811 2005 1815 2006 1818 2004 1824 1991 1828 1986 1826 1981 1828 1978 1834 1968 1838 1955 1847 1948 1848 1941 1845 1934 1852 1928 1852 1926 1857 1927 1863 1922 1865 1920 1868 1907 1866 1900 1867 1897 1871 1889 1868 1888 1866 1884 1863 1881 1857 1875 1855 1874 1852 1874 1846 1867 1840 1865 1830 1859 1822 1855 1812 1860 1804 1855 1801 1856 1793 1853 1790 1843 1787 1826 1793 1826 1761 1820 1752 1818 1740 1818 1734 1820 1731 1820 1723 1819 1705 1816 1702 1820 1696 1821 1698 1828 1700 1828 1697 1831 1696 1838 1688 1846 1690 1850 1684 1854 1691 1857 1690 1860 1694 1868 1696 1869 1701 1872 1704 1876 1701 1879 1701 1881 1704 1888 1704 1895 1703 1902 1706 1918 1703 1919 1701 1927 1703 1937 1698 1939 1699 1940 1703 1943 1703 1944 1698 1950 1692 1950 1688 1952 1685 1950 1677 1956 1677 1956 1673 1960 1666 1964 1665 1965 1661 1969 1661 1987 1663 1993 1666 1995 1669 2004 1661 2013 1661 2015 1657 2025 1657 2033 1651 2037 1653 2039 1658 2049 1658 2053 1651 2053 1647 2058 1650)
        (1824 1769 1825 1772 1822 1772 1822 1769)
      )
    )
    (province-form
      #:key 'chemnitz
      #:name "Chemnitz"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Chemnitz") (nl . "Chemnitz") (fr . "Chemnitz") (da . "Chemnitz"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1090000)
        '(property nuts2021 DED4)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Chemnitz"
          #:inhabitants 247000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Zwickau"
          #:inhabitants 87000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Plauen"
          #:inhabitants 64000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Freiberg"
          #:inhabitants 40000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 5000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Sorbs"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'electorate_of_saxony
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 22000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Saxony"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_saxony
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 109000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Saxony"
        )
      )
      #:polygons '(
        (1818 1740 1820 1752 1826 1761 1826 1793 1843 1787 1853 1790 1856 1793 1855 1801 1860 1804 1855 1812 1859 1822 1865 1830 1867 1840 1874 1846 1874 1852 1875 1855 1881 1857 1884 1863 1888 1866 1889 1868 1888 1868 1883 1872 1871 1874 1871 1882 1868 1886 1868 1890 1865 1892 1859 1900 1853 1897 1849 1890 1846 1888 1845 1894 1838 1899 1837 1905 1833 1907 1830 1903 1826 1904 1817 1925 1807 1922 1800 1926 1793 1924 1790 1931 1790 1940 1779 1951 1760 1938 1757 1941 1754 1940 1746 1943 1741 1952 1736 1948 1722 1950 1711 1953 1707 1958 1707 1964 1703 1964 1698 1971 1693 1972 1692 1979 1687 1984 1686 1992 1682 1993 1682 2001 1683 2005 1681 2009 1676 2008 1674 2004 1675 1997 1669 1991 1672 1989 1671 1987 1662 1984 1661 1976 1659 1972 1651 1972 1646 1973 1644 1970 1636 1969 1628 1964 1627 1955 1623 1952 1621 1947 1618 1945 1618 1944 1614 1942 1614 1940 1621 1936 1622 1933 1624 1929 1619 1921 1613 1922 1611 1916 1613 1913 1619 1911 1619 1905 1622 1903 1632 1894 1635 1904 1635 1911 1639 1912 1644 1907 1652 1906 1650 1902 1654 1895 1659 1896 1663 1892 1671 1892 1678 1885 1680 1881 1673 1878 1671 1872 1673 1867 1666 1865 1667 1859 1672 1859 1675 1855 1670 1852 1669 1848 1670 1845 1683 1844 1691 1837 1698 1839 1703 1829 1712 1823 1730 1823 1733 1818 1729 1814 1727 1804 1737 1802 1741 1798 1744 1797 1743 1792 1744 1787 1743 1782 1747 1773 1755 1773 1759 1775 1769 1773 1769 1765 1765 1758 1770 1746 1775 1743 1784 1742 1791 1747 1796 1744 1803 1744 1804 1742)
      )
      #:holes '(
        (1824 1769 1825 1772 1822 1772 1822 1769)
      )
    )
    (province-form
      #:key 'thuringia
      #:name "Thuringia"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Thüringen") (nl . "Thüringen") (fr . "Thuringe") (da . "Thüringen"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2120000)
        '(property nuts2021 DEG0)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Erfurt"
          #:inhabitants 215000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Jena"
          #:inhabitants 111000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Gera"
          #:inhabitants 93000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Weimar"
          #:inhabitants 65000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 11000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Thuringians"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'landgraviate_of_thuringia
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 42000
          #:division-kind 'landgraviate
          #:local-kind 'landgrafschaft
          #:name "Landgraviate of Thuringia"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'landgraviate_of_thuringia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 212000
          #:division-kind 'landgraviate
          #:local-kind 'landgrafschaft
          #:name "Landgraviate of Thuringia"
        )
      )
      #:polygons '(
        (1445 1636 1447 1639 1452 1638 1453 1639 1457 1643 1461 1642 1463 1647 1457 1647 1456 1650 1458 1658 1464 1661 1464 1666 1465 1671 1469 1676 1468 1680 1471 1690 1476 1692 1485 1690 1498 1696 1499 1696 1508 1694 1514 1697 1524 1695 1528 1700 1535 1701 1535 1707 1536 1709 1537 1710 1537 1711 1538 1711 1541 1712 1541 1715 1548 1724 1538 1737 1534 1736 1532 1742 1536 1746 1543 1745 1547 1751 1548 1759 1545 1762 1547 1770 1550 1772 1559 1772 1564 1769 1571 1772 1578 1771 1583 1776 1584 1781 1589 1782 1590 1783 1594 1787 1613 1785 1616 1788 1617 1791 1621 1791 1626 1794 1626 1800 1631 1801 1634 1807 1645 1805 1651 1808 1656 1809 1659 1806 1664 1810 1664 1814 1666 1813 1668 1810 1669 1804 1676 1793 1675 1789 1670 1788 1675 1775 1683 1773 1689 1779 1702 1778 1704 1782 1709 1783 1710 1791 1714 1793 1714 1799 1721 1802 1725 1800 1727 1804 1729 1814 1733 1818 1730 1823 1712 1823 1703 1829 1698 1839 1691 1837 1683 1844 1670 1845 1669 1848 1670 1852 1675 1855 1672 1859 1667 1859 1666 1865 1673 1867 1671 1872 1673 1878 1680 1881 1678 1885 1671 1892 1663 1892 1659 1896 1654 1895 1650 1902 1652 1906 1644 1907 1639 1912 1635 1911 1635 1904 1632 1894 1622 1903 1619 1905 1619 1911 1613 1913 1611 1916 1613 1922 1619 1921 1624 1929 1622 1933 1621 1936 1614 1940 1614 1942 1618 1944 1618 1945 1603 1954 1597 1947 1590 1950 1581 1953 1572 1955 1568 1952 1564 1952 1561 1955 1556 1958 1554 1953 1550 1951 1549 1944 1545 1944 1540 1940 1540 1929 1543 1926 1540 1922 1529 1921 1525 1924 1523 1929 1516 1931 1513 1934 1513 1939 1516 1944 1515 1952 1518 1961 1516 1964 1516 1967 1515 1969 1516 1975 1514 1978 1514 1983 1512 1985 1505 1980 1504 1985 1499 1981 1496 1979 1495 1975 1498 1970 1495 1964 1492 1963 1491 1961 1481 1965 1479 1962 1474 1961 1472 1965 1465 1955 1463 1954 1458 1956 1455 1953 1453 1953 1448 1954 1440 1956 1435 1962 1430 1962 1429 1964 1431 1966 1430 1972 1438 1979 1442 1979 1444 1982 1449 1984 1451 1987 1450 1991 1447 1993 1442 1990 1437 1992 1432 1990 1432 1995 1431 1999 1430 2001 1420 1996 1413 1996 1412 1992 1413 1989 1411 1984 1412 1979 1410 1974 1411 1969 1405 1967 1402 1961 1398 1964 1395 1963 1394 1959 1390 1957 1388 1951 1384 1953 1379 1952 1378 1950 1380 1945 1376 1943 1371 1935 1370 1929 1354 1923 1353 1918 1349 1913 1339 1915 1335 1910 1324 1922 1324 1918 1326 1912 1324 1897 1326 1895 1330 1895 1330 1891 1325 1883 1318 1881 1310 1885 1312 1891 1310 1893 1299 1891 1299 1882 1304 1877 1304 1874 1308 1866 1308 1862 1306 1860 1306 1858 1310 1855 1309 1850 1311 1844 1323 1839 1323 1837 1321 1836 1321 1834 1326 1828 1323 1822 1320 1819 1318 1819 1316 1820 1315 1822 1313 1822 1315 1816 1311 1817 1311 1814 1319 1815 1326 1813 1321 1804 1321 1801 1323 1796 1325 1796 1337 1796 1340 1800 1346 1799 1349 1796 1349 1791 1340 1783 1341 1777 1344 1770 1339 1763 1344 1761 1349 1769 1350 1762 1350 1758 1354 1752 1350 1750 1345 1745 1329 1741 1328 1736 1325 1733 1326 1728 1314 1726 1309 1720 1309 1716 1306 1707 1306 1703 1316 1697 1319 1692 1326 1689 1329 1691 1331 1688 1340 1689 1340 1685 1345 1684 1346 1678 1349 1676 1353 1678 1364 1673 1366 1668 1371 1666 1375 1660 1376 1655 1376 1649 1385 1648 1394 1652 1398 1657 1405 1656 1412 1651 1420 1656 1421 1652 1418 1649 1417 1645 1418 1640 1423 1636 1427 1635 1438 1634)
      )
    )
    (province-form
      #:key 'duesseldorf
      #:name "Düsseldorf"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Düsseldorf") (nl . "Düsseldorf") (fr . "Düsseldorf") (da . "Düsseldorf"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 5220000)
        '(property nuts2021 DEA1)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Düsseldorf"
          #:inhabitants 619000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Duisburg"
          #:inhabitants 496000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Wuppertal"
          #:inhabitants 355000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Mönchengladbach"
          #:inhabitants 261000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 26000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Germaniae Inferioris"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_julich_cleves_berg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 104000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Jülich-Cleves-Berg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'duchy_of_julich_cleves_berg
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 522000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Jülich-Cleves-Berg"
        )
      )
      #:polygons '(
        (718 1569 724 1577 736 1576 740 1582 746 1582 749 1586 755 1588 759 1594 768 1592 772 1591 781 1597 785 1595 791 1595 797 1600 802 1600 805 1603 810 1602 813 1608 821 1612 827 1612 834 1608 838 1617 835 1621 832 1630 833 1637 827 1638 828 1640 825 1644 827 1647 826 1648 822 1651 827 1654 832 1667 837 1672 846 1669 848 1663 850 1663 851 1666 856 1668 857 1672 859 1672 859 1673 859 1675 864 1676 869 1690 866 1695 867 1702 872 1704 871 1712 874 1719 878 1723 888 1719 888 1725 891 1729 891 1733 896 1738 894 1746 896 1752 894 1760 890 1762 889 1761 888 1759 887 1758 885 1758 882 1758 879 1760 877 1759 875 1760 874 1759 873 1767 871 1769 864 1764 858 1767 852 1766 848 1769 847 1775 846 1779 844 1781 843 1781 842 1780 840 1781 839 1780 838 1779 837 1778 835 1778 832 1782 826 1780 825 1779 825 1777 821 1779 821 1784 819 1786 815 1782 813 1782 810 1782 810 1788 808 1788 803 1795 791 1792 783 1794 778 1790 778 1785 775 1784 769 1786 767 1790 763 1788 766 1785 762 1782 762 1778 761 1776 755 1776 748 1773 746 1767 739 1760 737 1754 730 1751 725 1756 719 1752 717 1750 707 1755 705 1754 703 1747 703 1743 704 1741 703 1737 711 1729 718 1715 727 1706 726 1700 726 1697 724 1696 726 1680 725 1668 716 1654 706 1644 709 1632 698 1627 696 1619 697 1615 691 1611 685 1610 684 1608 689 1601 685 1591 686 1587 693 1585 702 1579 716 1583 716 1579 712 1571)
      )
    )
    (province-form
      #:key 'cologne
      #:name "Cologne"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Köln") (nl . "Keulen") (fr . "Cologne") (da . "Köln"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 4530000)
        '(property nuts2021 DEA2)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Köln"
          #:inhabitants 1080000
          #:role 'regional-capital
          #:names '((en . "Cologne") (fr . "Cologne") (nl . "Keulen"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bonn"
          #:inhabitants 330000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Aachen"
          #:inhabitants 249000
          #:role 'city
          #:names '((fr . "Aix-la-Chapelle") (nl . "Aken"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Leverkusen"
          #:inhabitants 164000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 23000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Colonia Claudia Ara Agrippinensium"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'electorate_of_cologne
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 91000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Cologne"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_cologne
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 453000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Cologne"
        )
      )
      #:polygons '(
        (899 1736 902 1738 910 1737 911 1741 915 1742 916 1744 914 1750 917 1756 922 1758 924 1765 926 1766 927 1772 941 1773 942 1774 943 1778 946 1781 956 1777 960 1780 958 1783 962 1790 962 1799 965 1804 970 1804 971 1814 965 1820 965 1822 967 1824 966 1832 967 1835 966 1838 962 1838 957 1843 952 1845 954 1847 955 1852 951 1857 942 1859 940 1865 934 1864 917 1872 906 1872 905 1875 906 1882 902 1890 881 1895 881 1888 879 1888 879 1890 877 1894 871 1900 866 1898 862 1904 856 1900 848 1909 843 1912 837 1911 836 1917 831 1920 833 1927 831 1935 825 1937 816 1930 808 1933 808 1935 811 1936 809 1942 813 1946 813 1954 817 1961 813 1961 801 1967 796 1960 793 1965 790 1965 789 1959 785 1955 773 1961 766 1967 764 1966 761 1960 758 1959 756 1955 753 1956 753 1960 758 1971 755 1971 754 1967 746 1957 749 1950 750 1940 745 1936 745 1929 741 1927 727 1927 724 1922 722 1921 722 1917 719 1913 721 1909 729 1903 733 1894 723 1892 720 1894 719 1887 710 1870 698 1869 697 1864 695 1861 695 1856 690 1849 694 1846 696 1838 703 1836 705 1821 695 1815 693 1810 695 1803 684 1802 676 1805 676 1799 672 1791 672 1786 678 1783 682 1789 685 1789 692 1777 698 1774 707 1764 718 1760 718 1758 715 1754 719 1752 725 1756 730 1751 737 1754 739 1760 746 1767 748 1773 755 1776 761 1776 762 1778 762 1782 766 1785 763 1788 767 1790 769 1786 775 1784 778 1785 778 1790 783 1794 791 1792 803 1795 808 1788 810 1788 810 1782 813 1782 815 1782 819 1786 821 1784 821 1779 825 1777 825 1779 826 1780 832 1782 835 1778 837 1778 838 1779 839 1780 840 1781 842 1780 843 1781 844 1781 846 1779 847 1775 848 1769 852 1766 858 1767 864 1764 871 1769 873 1767 874 1759 875 1760 877 1759 879 1760 882 1758 885 1758 887 1758 888 1759 889 1761 890 1762 894 1760 896 1752 894 1746 896 1738)
      )
    )
    (province-form
      #:key 'arnsberg
      #:name "Arnsberg"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Arnsberg") (nl . "Arnsberg") (fr . "Arnsberg") (da . "Arnsberg"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 3590000)
        '(property nuts2021 DEA5)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Arnsberg"
          #:inhabitants 74000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Dortmund"
          #:inhabitants 588000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Essen"
          #:inhabitants 583000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bochum"
          #:inhabitants 365000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 18000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Germaniae Inferioris"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'electorate_of_cologne
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 72000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Cologne"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 359000
          #:division-kind 'kingdom
          #:local-kind 'koenigreich
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (980 1613 985 1614 988 1619 996 1620 1001 1615 1020 1619 1023 1616 1028 1617 1037 1622 1036 1630 1044 1630 1050 1626 1055 1614 1068 1615 1077 1615 1081 1624 1094 1632 1096 1641 1082 1649 1079 1655 1080 1660 1084 1664 1086 1673 1090 1679 1098 1676 1106 1676 1116 1681 1122 1681 1125 1684 1135 1672 1132 1665 1133 1662 1143 1659 1146 1663 1152 1669 1156 1670 1144 1677 1148 1684 1149 1688 1153 1691 1151 1699 1144 1699 1138 1702 1130 1699 1120 1703 1112 1703 1107 1711 1102 1713 1093 1727 1099 1736 1113 1729 1117 1729 1119 1732 1120 1742 1124 1746 1122 1749 1122 1754 1113 1765 1117 1770 1107 1774 1090 1773 1084 1778 1087 1783 1084 1788 1088 1794 1080 1804 1079 1807 1077 1808 1076 1819 1070 1822 1060 1834 1053 1834 1050 1829 1047 1830 1025 1852 1025 1855 1030 1866 1027 1875 1024 1879 1020 1875 1011 1876 1010 1869 1000 1855 1001 1843 999 1839 991 1838 985 1830 979 1829 979 1822 981 1818 971 1814 970 1804 965 1804 962 1799 962 1790 958 1783 960 1780 956 1777 946 1781 943 1778 942 1774 941 1773 927 1772 926 1766 924 1765 922 1758 917 1756 914 1750 916 1744 915 1742 911 1741 910 1737 902 1738 899 1736 896 1738 891 1733 891 1729 888 1725 888 1719 878 1723 874 1719 871 1712 872 1704 867 1702 866 1695 869 1690 864 1676 869 1674 870 1670 868 1659 871 1658 876 1658 886 1653 892 1657 894 1663 897 1666 899 1665 901 1666 902 1665 903 1665 905 1664 905 1663 903 1661 903 1657 903 1654 901 1652 903 1650 906 1650 906 1648 909 1649 910 1649 911 1648 913 1646 919 1643 921 1638 917 1631 912 1629 918 1626 918 1622 915 1617 921 1612 924 1616 929 1615 933 1623 944 1617 950 1618 955 1614 958 1617 960 1615 962 1613 963 1612 963 1611 969 1614 978 1609)
      )
    )
    (province-form
      #:key 'muenster
      #:name "Münster"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Münster") (nl . "Münster") (fr . "Münster") (da . "Münster"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2630000)
        '(property nuts2021 DEA3)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Münster"
          #:inhabitants 317000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Gelsenkirchen"
          #:inhabitants 260000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bottrop"
          #:inhabitants 117000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bocholt"
          #:inhabitants 71000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 13000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'prince_bishopric_of_muenster
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 53000
          #:division-kind 'prince-bishopric
          #:local-kind 'hochstift
          #:name "Prince-Bishopric of Münster"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'prince_bishopric_of_muenster
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 263000
          #:division-kind 'prince-bishopric
          #:local-kind 'hochstift
          #:name "Prince-Bishopric of Münster"
        )
      )
      #:polygons '(
        (960 1441 975 1449 988 1447 994 1451 999 1461 1001 1465 994 1469 998 1474 993 1477 993 1485 989 1493 994 1498 1007 1500 1008 1502 1005 1504 1005 1508 1006 1513 1000 1515 987 1523 992 1531 1001 1534 1009 1527 1017 1527 1020 1529 1017 1541 1020 1544 1022 1544 1022 1554 1031 1563 1030 1571 1033 1578 1038 1583 1037 1588 1041 1589 1044 1594 1045 1601 1048 1603 1055 1614 1050 1626 1044 1630 1036 1630 1037 1622 1028 1617 1023 1616 1020 1619 1001 1615 996 1620 988 1619 985 1614 980 1613 978 1609 969 1614 963 1611 963 1612 962 1613 960 1615 958 1617 955 1614 950 1618 944 1617 933 1623 929 1615 924 1616 921 1612 915 1617 918 1622 918 1626 912 1629 917 1631 921 1638 919 1643 913 1646 911 1648 910 1649 909 1649 906 1648 906 1650 903 1650 901 1652 903 1654 903 1657 903 1661 905 1663 905 1664 903 1665 902 1665 901 1666 899 1665 897 1666 894 1663 892 1657 886 1653 876 1658 871 1658 868 1659 870 1670 869 1674 864 1676 859 1675 859 1673 859 1672 857 1672 856 1668 851 1666 850 1663 848 1663 846 1669 837 1672 832 1667 827 1654 822 1651 826 1648 827 1647 825 1644 828 1640 827 1638 833 1637 832 1630 835 1621 838 1617 834 1608 827 1612 821 1612 813 1608 810 1602 805 1603 802 1600 797 1600 791 1595 785 1595 781 1597 772 1591 768 1592 759 1594 755 1588 755 1581 753 1578 753 1577 765 1580 797 1565 805 1570 813 1563 817 1555 821 1552 821 1546 809 1537 800 1533 799 1531 801 1526 808 1523 811 1514 826 1513 828 1508 830 1503 834 1499 840 1497 846 1487 853 1486 858 1482 864 1482 869 1477 894 1476 898 1472 903 1471 908 1466 914 1463 917 1459 927 1452 936 1449 942 1438 938 1433 943 1423 955 1428)
      )
    )
    (province-form
      #:key 'detmold
      #:name "Detmold"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Detmold") (nl . "Detmold") (fr . "Detmold") (da . "Detmold"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2070000)
        '(property nuts2021 DEA4)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Detmold"
          #:inhabitants 75000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bielefeld"
          #:inhabitants 334000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Paderborn"
          #:inhabitants 152000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Gütersloh"
          #:inhabitants 102000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'free_germania
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 10000
          #:division-kind 'tribe
          #:local-kind 'stamm
          #:name "Saxons"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_lippe
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 41000
          #:division-kind 'county
          #:local-kind 'grafschaft
          #:name "County of Lippe"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'county_of_lippe
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 207000
          #:division-kind 'county
          #:local-kind 'grafschaft
          #:name "County of Lippe"
        )
      )
      #:polygons '(
        (1112 1412 1115 1416 1116 1443 1137 1444 1145 1441 1151 1441 1157 1434 1159 1429 1163 1426 1170 1417 1176 1417 1182 1421 1176 1430 1181 1439 1173 1453 1165 1457 1160 1463 1157 1473 1158 1476 1171 1485 1167 1488 1167 1496 1159 1494 1163 1500 1164 1508 1164 1509 1167 1508 1170 1506 1173 1508 1176 1509 1182 1509 1185 1513 1183 1518 1185 1519 1190 1525 1188 1531 1191 1540 1189 1548 1191 1552 1193 1553 1197 1550 1203 1550 1205 1553 1204 1557 1204 1561 1209 1563 1213 1566 1215 1570 1214 1579 1212 1581 1218 1578 1225 1580 1233 1579 1233 1581 1229 1585 1230 1587 1230 1588 1228 1592 1230 1594 1230 1597 1225 1602 1224 1605 1221 1606 1220 1609 1220 1611 1223 1612 1222 1615 1224 1620 1222 1623 1223 1627 1221 1629 1220 1633 1221 1634 1226 1634 1229 1633 1230 1633 1227 1637 1215 1643 1218 1649 1212 1658 1209 1667 1197 1674 1194 1680 1189 1681 1185 1686 1175 1684 1174 1679 1175 1674 1174 1671 1168 1671 1164 1667 1156 1670 1152 1669 1146 1663 1143 1659 1133 1662 1132 1665 1135 1672 1125 1684 1122 1681 1116 1681 1106 1676 1098 1676 1090 1679 1086 1673 1084 1664 1080 1660 1079 1655 1082 1649 1096 1641 1094 1632 1081 1624 1077 1615 1068 1615 1055 1614 1048 1603 1045 1601 1044 1594 1041 1589 1037 1588 1038 1583 1033 1578 1030 1571 1031 1563 1022 1554 1022 1544 1020 1544 1017 1541 1020 1529 1026 1525 1034 1525 1038 1518 1047 1510 1064 1516 1069 1514 1069 1509 1072 1508 1080 1503 1084 1497 1077 1493 1075 1490 1078 1476 1076 1469 1078 1464 1073 1452 1066 1446 1055 1441 1054 1435 1051 1427 1062 1430 1070 1430 1075 1426 1077 1418 1083 1414 1092 1416 1106 1409)
      )
    )
    (province-form
      #:key 'kassel
      #:name "Kassel"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Kassel") (nl . "Kassel") (fr . "Cassel") (da . "Kassel"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1220000)
        '(property nuts2021 DE73)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Kassel"
          #:inhabitants 201000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Fulda"
          #:inhabitants 69000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bad Hersfeld"
          #:inhabitants 30000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Korbach"
          #:inhabitants 24000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 6000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Chatti"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'landgraviate_of_hesse
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 24000
          #:division-kind 'landgraviate
          #:local-kind 'landgrafschaft
          #:name "Landgraviate of Hesse"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'landgraviate_of_hesse
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 122000
          #:division-kind 'landgraviate
          #:local-kind 'landgrafschaft
          #:name "Landgraviate of Hesse"
        )
      )
      #:polygons '(
        (1239 1637 1242 1639 1246 1636 1250 1639 1259 1637 1261 1644 1268 1650 1269 1652 1268 1654 1266 1654 1262 1650 1260 1650 1259 1650 1259 1652 1259 1654 1261 1656 1262 1656 1262 1658 1257 1658 1257 1664 1253 1667 1261 1679 1259 1685 1261 1693 1251 1698 1249 1702 1251 1705 1248 1707 1248 1709 1250 1712 1259 1716 1260 1718 1266 1718 1276 1723 1281 1720 1282 1716 1277 1717 1272 1706 1286 1700 1287 1695 1292 1696 1293 1702 1295 1703 1295 1694 1299 1695 1302 1692 1306 1699 1306 1703 1306 1707 1309 1716 1309 1720 1314 1726 1326 1728 1325 1733 1328 1736 1329 1741 1345 1745 1350 1750 1354 1752 1350 1758 1350 1762 1349 1769 1344 1761 1339 1763 1344 1770 1341 1777 1340 1783 1349 1791 1349 1796 1346 1799 1340 1800 1337 1796 1325 1796 1323 1796 1321 1801 1321 1804 1326 1813 1319 1815 1311 1814 1311 1817 1315 1816 1313 1822 1315 1822 1316 1820 1318 1819 1320 1819 1323 1822 1326 1828 1321 1834 1321 1836 1323 1837 1323 1839 1311 1844 1309 1850 1310 1855 1306 1858 1306 1860 1308 1862 1308 1866 1304 1874 1304 1877 1299 1882 1299 1891 1310 1893 1312 1891 1310 1885 1318 1881 1325 1883 1330 1891 1330 1895 1326 1895 1324 1897 1326 1912 1324 1918 1324 1922 1324 1928 1321 1934 1311 1945 1307 1947 1300 1951 1297 1950 1295 1952 1290 1950 1286 1946 1280 1946 1279 1948 1279 1955 1276 1963 1270 1962 1257 1954 1247 1956 1238 1949 1236 1941 1233 1937 1232 1933 1228 1931 1233 1915 1238 1910 1236 1905 1239 1898 1235 1893 1235 1886 1240 1891 1246 1891 1248 1895 1253 1898 1256 1899 1260 1895 1261 1893 1258 1888 1262 1881 1258 1877 1256 1871 1257 1866 1255 1861 1251 1859 1240 1866 1237 1860 1230 1857 1230 1851 1222 1856 1218 1852 1217 1850 1203 1849 1201 1846 1198 1844 1184 1840 1179 1828 1181 1824 1178 1821 1169 1820 1165 1823 1162 1818 1157 1814 1150 1808 1148 1807 1146 1811 1137 1808 1128 1810 1124 1805 1119 1807 1114 1801 1110 1801 1104 1808 1097 1811 1085 1810 1079 1807 1080 1804 1088 1794 1084 1788 1087 1783 1084 1778 1090 1773 1107 1774 1117 1770 1113 1765 1122 1754 1122 1749 1124 1746 1120 1742 1119 1732 1117 1729 1113 1729 1099 1736 1093 1727 1102 1713 1107 1711 1112 1703 1120 1703 1130 1699 1138 1702 1144 1699 1151 1699 1153 1691 1149 1688 1148 1684 1144 1677 1156 1670 1164 1667 1168 1671 1174 1671 1175 1674 1174 1679 1175 1684 1185 1686 1189 1681 1194 1680 1197 1674 1209 1667 1212 1658 1218 1649 1215 1643 1227 1637 1230 1633 1238 1632)
      )
    )
    (province-form
      #:key 'giessen
      #:name "Giessen"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Gießen") (nl . "Gießen") (fr . "Giessen") (da . "Gießen"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1050000)
        '(property nuts2021 DE72)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Gießen"
          #:inhabitants 91000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Marburg"
          #:inhabitants 77000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Wetzlar"
          #:inhabitants 54000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bad Homburg vor der Höhe"
          #:inhabitants 54000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 5000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Chatti"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'landgraviate_of_hesse
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 21000
          #:division-kind 'landgraviate
          #:local-kind 'landgrafschaft
          #:name "Landgraviate of Hesse"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'landgraviate_of_hesse
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 105000
          #:division-kind 'landgraviate
          #:local-kind 'landgrafschaft
          #:name "Landgraviate of Hesse"
        )
      )
      #:polygons '(
        (1114 1801 1119 1807 1124 1805 1128 1810 1137 1808 1146 1811 1148 1807 1150 1808 1157 1814 1162 1818 1165 1823 1169 1820 1178 1821 1181 1824 1179 1828 1184 1840 1198 1844 1201 1846 1203 1849 1217 1850 1218 1852 1222 1856 1230 1851 1230 1857 1237 1860 1240 1866 1251 1859 1255 1861 1257 1866 1256 1871 1258 1877 1262 1881 1258 1888 1261 1893 1260 1895 1256 1899 1253 1898 1248 1895 1246 1891 1240 1891 1235 1886 1235 1893 1239 1898 1236 1905 1238 1910 1233 1915 1228 1931 1232 1933 1233 1937 1236 1941 1230 1945 1229 1949 1223 1953 1218 1955 1217 1955 1215 1952 1216 1945 1214 1939 1207 1936 1206 1942 1204 1941 1200 1936 1186 1942 1176 1942 1175 1938 1172 1937 1171 1934 1172 1927 1168 1927 1159 1929 1159 1937 1154 1943 1147 1943 1145 1945 1140 1941 1137 1943 1131 1942 1129 1939 1130 1936 1128 1932 1124 1934 1106 1930 1096 1939 1096 1941 1098 1945 1095 1948 1089 1948 1087 1949 1085 1952 1081 1952 1078 1948 1066 1952 1065 1955 1061 1958 1059 1962 1055 1967 1060 1974 1058 1976 1060 1979 1054 1984 1049 1983 1045 1986 1039 1980 1031 1983 1024 1983 1023 1978 1021 1975 1020 1970 1017 1969 1014 1959 1011 1956 1008 1956 1008 1952 1000 1950 1000 1948 1006 1938 1001 1929 1004 1920 1011 1912 1020 1918 1026 1913 1028 1901 1025 1899 1026 1893 1022 1885 1024 1879 1027 1875 1030 1866 1025 1855 1025 1852 1047 1830 1050 1829 1053 1834 1060 1834 1070 1822 1076 1819 1077 1808 1079 1807 1085 1810 1097 1811 1104 1808 1110 1801)
      )
    )
    (province-form
      #:key 'darmstadt
      #:name "Darmstadt"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Darmstadt") (nl . "Darmstadt") (fr . "Darmstadt") (da . "Darmstadt"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 4050000)
        '(property nuts2021 DE71)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Wiesbaden"
          #:inhabitants 278000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Darmstadt"
          #:inhabitants 162000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Frankfurt am Main"
          #:inhabitants 755000
          #:role 'city
          #:names '((nl . "Frankfurt aan de Main"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Offenbach am Main"
          #:inhabitants 131000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 20000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Mattiacorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'landgraviate_of_hesse
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 81000
          #:division-kind 'landgraviate
          #:local-kind 'landgrafschaft
          #:name "Landgraviate of Hesse"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'grand_duchy_of_hesse
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 405000
          #:division-kind 'grand_duchy
          #:local-kind 'grossherzogtum
          #:name "Grand Duchy of Hesse"
        )
      )
      #:polygons '(
        (1175 1938 1176 1942 1186 1942 1200 1936 1204 1941 1206 1942 1207 1936 1214 1939 1216 1945 1215 1952 1217 1955 1218 1955 1223 1953 1229 1949 1230 1945 1236 1941 1238 1949 1247 1956 1257 1954 1270 1962 1276 1963 1277 1968 1277 1976 1271 1982 1264 1985 1262 1990 1263 1993 1259 1995 1256 1997 1250 1995 1246 1996 1239 1993 1239 1996 1241 2003 1239 2009 1244 2012 1241 2017 1242 2028 1228 2032 1224 2031 1218 2021 1195 2017 1191 2019 1186 2027 1179 2022 1165 2026 1162 2030 1160 2037 1158 2042 1165 2044 1168 2055 1164 2056 1165 2076 1169 2088 1167 2088 1167 2093 1171 2096 1174 2094 1174 2100 1175 2106 1182 2108 1178 2115 1184 2120 1180 2130 1175 2133 1177 2144 1172 2151 1172 2155 1177 2161 1177 2166 1174 2165 1173 2163 1173 2162 1172 2165 1175 2169 1180 2176 1178 2178 1174 2175 1170 2175 1167 2181 1159 2179 1155 2181 1150 2189 1152 2193 1146 2197 1144 2201 1139 2207 1131 2206 1131 2202 1135 2199 1134 2189 1138 2186 1141 2189 1145 2185 1145 2180 1135 2182 1132 2176 1128 2177 1118 2175 1112 2163 1112 2149 1098 2154 1101 2169 1096 2176 1094 2176 1092 2177 1091 2176 1088 2172 1087 2169 1082 2163 1080 2162 1079 2160 1077 2158 1074 2158 1073 2160 1071 2160 1069 2157 1064 2148 1061 2133 1062 2130 1074 2122 1075 2122 1079 2114 1071 2113 1067 2104 1064 2098 1064 2091 1059 2085 1060 2075 1058 2069 1055 2061 1050 2055 1047 2051 1043 2047 1041 2046 1034 2045 1032 2045 1020 2050 999 2059 986 2061 984 2058 982 2051 970 2041 969 2037 974 2033 979 2032 979 2027 981 2022 992 2026 993 2017 988 2012 987 2009 991 2002 1003 1994 1007 1998 1010 1998 1013 1994 1009 1988 1011 1985 1015 1984 1020 1987 1024 1983 1031 1983 1039 1980 1045 1986 1049 1983 1054 1984 1060 1979 1058 1976 1060 1974 1055 1967 1059 1962 1061 1958 1065 1955 1066 1952 1078 1948 1081 1952 1085 1952 1087 1949 1089 1948 1095 1948 1098 1945 1096 1941 1096 1939 1106 1930 1124 1934 1128 1932 1130 1936 1129 1939 1131 1942 1137 1943 1140 1941 1145 1945 1147 1943 1154 1943 1159 1937 1159 1929 1168 1927 1172 1927 1171 1934 1172 1937)
      )
    )
    (province-form
      #:key 'rhenish_hesse_palatinate
      #:name "Rhenish Hesse-Palatinate"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Rheinhessen-Pfalz") (nl . "Rijn-Hessen-Palts") (fr . "Hesse rhénane-Palatinat") (da . "Rhin-Hessen-Pfalz"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2070000)
        '(property nuts2021 DEB3)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Mainz"
          #:inhabitants 218000
          #:role 'state-capital
          #:names '((fr . "Mayence"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Ludwigshafen am Rhein"
          #:inhabitants 173000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Kaiserslautern"
          #:inhabitants 100000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Worms"
          #:inhabitants 85000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 10000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Mogontiacum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'electorate_of_the_palatinate
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 41000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of the Palatinate"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_the_palatinate
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 207000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of the Palatinate"
        )
      )
      #:polygons '(
        (984 2058 986 2061 999 2059 1020 2050 1032 2045 1034 2045 1041 2046 1043 2047 1047 2051 1050 2055 1055 2061 1058 2069 1060 2075 1059 2085 1064 2091 1064 2098 1067 2104 1071 2113 1079 2114 1075 2122 1074 2122 1062 2130 1061 2133 1064 2148 1069 2157 1071 2160 1071 2162 1070 2165 1069 2167 1071 2171 1073 2179 1074 2183 1075 2184 1077 2189 1077 2190 1074 2192 1074 2194 1076 2195 1078 2196 1083 2197 1082 2204 1078 2211 1078 2213 1083 2211 1082 2217 1078 2222 1076 2227 1080 2231 1081 2235 1080 2236 1078 2237 1069 2245 1065 2250 1067 2254 1063 2265 1061 2282 1058 2288 1054 2295 1051 2306 1048 2311 1045 2314 1042 2317 1041 2317 1020 2311 1015 2309 1012 2305 1001 2301 995 2295 991 2297 987 2297 983 2300 973 2293 967 2297 958 2294 954 2297 948 2295 946 2290 936 2288 931 2284 925 2274 927 2270 925 2266 920 2267 915 2263 907 2265 906 2268 905 2268 903 2267 902 2265 901 2264 901 2262 898 2260 895 2256 894 2248 897 2244 899 2244 902 2237 907 2236 910 2228 909 2226 911 2215 910 2214 906 2215 903 2212 894 2209 894 2205 893 2203 891 2201 889 2201 888 2199 888 2195 895 2188 892 2184 893 2178 896 2175 892 2171 891 2169 898 2167 905 2157 916 2157 918 2152 917 2150 916 2142 919 2137 929 2135 930 2128 932 2127 935 2133 942 2135 951 2131 953 2133 953 2138 951 2142 951 2145 953 2146 958 2142 963 2131 962 2125 967 2120 968 2115 977 2117 982 2114 988 2115 990 2117 994 2113 993 2102 999 2096 998 2093 999 2089 996 2085 992 2083 988 2072 981 2069 974 2070 974 2068 976 2065 970 2061 967 2056 963 2054 953 2044 959 2037 968 2033 969 2037 970 2041 982 2051)
      )
    )
    (province-form
      #:key 'koblenz
      #:name "Koblenz"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Koblenz") (nl . "Koblenz") (fr . "Coblence") (da . "Koblenz"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1530000)
        '(property nuts2021 DEB1)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Koblenz"
          #:inhabitants 115000
          #:role 'regional-capital
          #:names '((fr . "Coblence"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Neuwied"
          #:inhabitants 65000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bad Kreuznach"
          #:inhabitants 52000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Andernach"
          #:inhabitants 30000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 8000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Confluentes"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'electorate_of_trier
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 31000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Trier"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_trier
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 153000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Trier"
        )
      )
      #:polygons '(
        (991 1838 999 1839 1001 1843 1000 1855 1010 1869 1011 1876 1020 1875 1024 1879 1022 1885 1026 1893 1025 1899 1028 1901 1026 1913 1020 1918 1011 1912 1004 1920 1001 1929 1006 1938 1000 1948 1000 1950 1008 1952 1008 1956 1011 1956 1014 1959 1017 1969 1020 1970 1021 1975 1023 1978 1024 1983 1020 1987 1015 1984 1011 1985 1009 1988 1013 1994 1010 1998 1007 1998 1003 1994 991 2002 987 2009 988 2012 993 2017 992 2026 981 2022 979 2027 979 2032 974 2033 969 2037 968 2033 959 2037 953 2044 963 2054 967 2056 970 2061 976 2065 974 2068 974 2070 981 2069 988 2072 992 2083 996 2085 999 2089 998 2093 999 2096 993 2102 994 2113 990 2117 988 2115 982 2114 977 2117 968 2115 967 2120 962 2125 963 2131 958 2142 953 2146 951 2145 951 2142 953 2138 953 2133 951 2131 942 2135 935 2133 932 2127 930 2128 929 2135 919 2137 916 2142 917 2150 918 2152 916 2157 905 2157 898 2167 891 2169 889 2161 882 2164 876 2160 875 2156 862 2155 859 2150 857 2148 852 2146 856 2141 857 2136 855 2133 868 2116 869 2110 888 2091 888 2089 883 2083 882 2078 887 2069 880 2062 878 2057 872 2056 870 2053 863 2038 852 2037 849 2033 846 2032 845 2029 846 2020 843 2015 843 2010 841 2001 842 1997 846 1993 849 1997 853 1996 857 1991 859 1982 852 1979 849 1980 845 1977 847 1973 852 1968 849 1965 846 1965 839 1974 835 1975 830 1972 817 1970 817 1961 813 1954 813 1946 809 1942 811 1936 808 1935 808 1933 816 1930 825 1937 831 1935 833 1927 831 1920 836 1917 837 1911 843 1912 848 1909 856 1900 862 1904 866 1898 871 1900 877 1894 879 1890 879 1888 881 1888 881 1895 902 1890 906 1882 905 1875 906 1872 917 1872 934 1864 940 1865 942 1859 951 1857 955 1852 954 1847 952 1845 957 1843 962 1838 966 1838 967 1835 966 1832 967 1824 965 1822 965 1820 971 1814 981 1818 979 1822 979 1829 985 1830)
      )
    )
    (province-form
      #:key 'trier
      #:name "Trier"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Trier") (nl . "Trier") (fr . "Trèves") (da . "Trier"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 550000)
        '(property nuts2021 DEB2)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Trier"
          #:inhabitants 111000
          #:role 'regional-capital
          #:names '((fr . "Trèves"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Idar-Oberstein"
          #:inhabitants 29000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Wittlich"
          #:inhabitants 20000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bitburg"
          #:inhabitants 17000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 3000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Augusta Treverorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'electorate_of_trier
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 11000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Trier"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_trier
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 55000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Trier"
        )
      )
      #:polygons '(
        (764 1966 766 1967 773 1961 785 1955 789 1959 790 1965 793 1965 796 1960 801 1967 813 1961 817 1961 817 1970 830 1972 835 1975 839 1974 846 1965 849 1965 852 1968 847 1973 845 1977 849 1980 852 1979 859 1982 857 1991 853 1996 849 1997 846 1993 842 1997 841 2001 843 2010 843 2015 846 2020 845 2029 846 2032 849 2033 852 2037 863 2038 870 2053 872 2056 878 2057 880 2062 887 2069 882 2078 883 2083 888 2089 888 2091 869 2110 868 2116 855 2133 857 2136 856 2141 852 2146 850 2148 839 2147 838 2150 831 2152 826 2155 822 2159 818 2158 813 2163 802 2169 800 2171 798 2169 790 2171 785 2176 780 2171 769 2173 765 2171 751 2168 748 2163 758 2150 760 2143 759 2139 770 2127 770 2118 772 2114 771 2107 774 2103 766 2099 759 2102 754 2099 748 2092 743 2095 740 2088 733 2084 729 2079 726 2067 723 2066 721 2063 720 2065 718 2063 718 2058 715 2055 713 2050 714 2048 710 2039 713 2021 715 2017 714 2015 714 2010 721 2007 721 2001 718 1997 720 1994 726 1989 736 1985 737 1979 741 1972 748 1975 755 1971 758 1971 753 1960 753 1956 756 1955 758 1959 761 1960)
      )
    )
    (province-form
      #:key 'saarland
      #:name "Saarland"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Saarland") (nl . "Saarland") (fr . "Sarre") (da . "Saarland"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 990000)
        '(property nuts2021 DEC0)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Saarbrücken"
          #:inhabitants 180000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Neunkirchen"
          #:inhabitants 46000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Homburg"
          #:inhabitants 42000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Saarlouis"
          #:inhabitants 35000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 5000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Saravica"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'county_of_saarbruecken
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 20000
          #:division-kind 'county
          #:local-kind 'grafschaft
          #:name "County of Saarbrücken"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'county_of_saarbruecken
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 99000
          #:division-kind 'county
          #:local-kind 'grafschaft
          #:name "County of Saarbrücken"
        )
      )
      #:polygons '(
        (852 2146 857 2148 859 2150 862 2155 875 2156 876 2160 882 2164 889 2161 891 2169 892 2171 896 2175 893 2178 892 2184 895 2188 888 2195 888 2199 889 2201 891 2201 893 2203 894 2205 894 2209 903 2212 906 2215 910 2214 911 2215 909 2226 910 2228 907 2236 902 2237 899 2244 897 2244 894 2248 895 2256 898 2260 901 2262 901 2264 902 2265 903 2267 905 2268 906 2268 904 2272 899 2273 894 2279 886 2276 879 2279 877 2276 872 2277 868 2273 865 2273 864 2269 861 2271 861 2276 857 2280 853 2267 853 2260 849 2260 844 2256 841 2256 837 2252 832 2255 826 2252 823 2254 826 2263 823 2270 813 2266 807 2267 803 2261 806 2256 805 2253 802 2254 800 2252 799 2245 796 2243 796 2238 787 2230 781 2220 780 2218 784 2218 785 2216 783 2211 777 2206 776 2204 779 2202 759 2188 753 2190 749 2189 749 2184 749 2181 749 2179 748 2174 748 2172 751 2168 765 2171 769 2173 780 2171 785 2176 790 2171 798 2169 800 2171 802 2169 813 2163 818 2158 822 2159 826 2155 831 2152 838 2150 839 2147 850 2148)
      )
    )
    (province-form
      #:key 'karlsruhe
      #:name "Karlsruhe"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Karlsruhe") (nl . "Karlsruhe") (fr . "Karlsruhe") (da . "Karlsruhe"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2806000)
        '(property nuts2021 DE12)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Karlsruhe"
          #:inhabitants 309000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Pforzheim"
          #:inhabitants 126000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Baden-Baden"
          #:inhabitants 56000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Rastatt"
          #:inhabitants 51000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 14000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Lopoduni"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'margraviate_of_baden
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 56000
          #:division-kind 'margraviate
          #:local-kind 'markgrafschaft
          #:name "Margraviate of Baden"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'grand_duchy_of_baden
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 281000
          #:division-kind 'grand_duchy
          #:local-kind 'grossherzogtum
          #:name "Grand Duchy of Baden"
        )
      )
      #:polygons '(
        (1234 2144 1246 2147 1247 2150 1245 2155 1241 2156 1240 2159 1243 2171 1246 2175 1239 2181 1238 2184 1241 2187 1241 2195 1248 2195 1256 2200 1251 2203 1253 2208 1250 2212 1240 2213 1233 2208 1231 2210 1230 2216 1220 2216 1218 2215 1212 2211 1210 2213 1209 2218 1201 2231 1192 2226 1188 2226 1184 2234 1183 2238 1172 2237 1169 2234 1166 2233 1167 2238 1162 2243 1162 2246 1154 2254 1144 2257 1144 2263 1140 2264 1133 2259 1133 2267 1136 2270 1135 2276 1141 2276 1144 2281 1144 2287 1141 2290 1142 2294 1142 2300 1150 2310 1149 2314 1152 2320 1152 2324 1147 2324 1146 2325 1146 2328 1149 2329 1147 2332 1150 2343 1146 2344 1143 2350 1142 2354 1145 2355 1143 2359 1140 2361 1135 2360 1130 2365 1135 2372 1135 2376 1141 2379 1140 2383 1138 2388 1130 2396 1128 2402 1130 2407 1129 2411 1122 2411 1125 2431 1123 2435 1133 2445 1125 2452 1126 2458 1122 2466 1120 2467 1115 2466 1110 2462 1100 2462 1097 2460 1088 2461 1086 2465 1081 2467 1082 2472 1080 2476 1082 2480 1082 2483 1074 2486 1072 2482 1066 2481 1061 2477 1060 2468 1059 2466 1056 2466 1054 2473 1052 2475 1045 2471 1045 2467 1042 2461 1045 2457 1047 2441 1039 2434 1038 2422 1041 2417 1038 2410 1039 2410 1042 2408 1042 2404 1036 2403 1027 2397 1020 2397 1016 2392 1001 2388 1002 2384 1001 2383 998 2381 1001 2371 1006 2369 1010 2363 1016 2361 1020 2356 1028 2334 1035 2320 1041 2317 1042 2317 1045 2314 1048 2311 1051 2306 1054 2295 1058 2288 1061 2282 1063 2265 1067 2254 1065 2250 1069 2245 1078 2237 1080 2236 1081 2235 1080 2231 1076 2227 1078 2222 1082 2217 1083 2211 1078 2213 1078 2211 1082 2204 1083 2197 1078 2196 1076 2195 1074 2194 1074 2192 1077 2190 1077 2189 1075 2184 1074 2183 1073 2179 1071 2171 1069 2167 1070 2165 1071 2162 1071 2160 1073 2160 1074 2158 1077 2158 1079 2160 1080 2162 1082 2163 1087 2169 1088 2172 1091 2176 1092 2177 1094 2176 1096 2176 1101 2169 1098 2154 1112 2149 1112 2163 1118 2175 1128 2177 1132 2176 1135 2182 1145 2180 1145 2185 1141 2189 1138 2186 1134 2189 1135 2199 1131 2202 1131 2206 1139 2207 1144 2201 1146 2197 1152 2193 1150 2189 1155 2181 1159 2179 1167 2181 1170 2175 1174 2175 1178 2178 1180 2176 1175 2169 1172 2165 1173 2162 1173 2163 1174 2165 1177 2166 1177 2161 1198 2160 1204 2153 1204 2147 1207 2144 1218 2142 1223 2144 1226 2142 1225 2140)
      )
      #:holes '(
        (1016 2384 1013 2384 1014 2382 1017 2382)
      )
    )
    (province-form
      #:key 'stuttgart
      #:name "Stuttgart"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Stuttgart") (nl . "Stuttgart") (fr . "Stuttgart") (da . "Stuttgart"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 4159000)
        '(property nuts2021 DE11)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Stuttgart"
          #:inhabitants 632000
          #:role 'state-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Mannheim"
          #:inhabitants 316000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Heilbronn"
          #:inhabitants 130000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Ludwigsburg"
          #:inhabitants 95000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 21000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Sumelocennae"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_wurttemberg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 83000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Württemberg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'duchy_of_wurttemberg
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 416000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Württemberg"
        )
      )
      #:polygons '(
        (1263 2107 1260 2131 1266 2132 1268 2127 1272 2124 1276 2133 1280 2127 1286 2123 1291 2130 1292 2134 1290 2139 1295 2146 1297 2152 1293 2157 1293 2162 1290 2167 1295 2169 1298 2162 1303 2159 1302 2165 1305 2167 1306 2184 1310 2186 1320 2185 1325 2178 1325 2174 1328 2170 1331 2170 1330 2177 1336 2179 1334 2184 1336 2188 1333 2194 1338 2198 1342 2208 1335 2211 1336 2218 1335 2223 1339 2227 1339 2232 1341 2237 1336 2242 1338 2257 1348 2267 1356 2272 1357 2276 1351 2283 1355 2286 1355 2289 1358 2294 1358 2297 1371 2302 1373 2307 1382 2314 1381 2316 1387 2324 1388 2329 1385 2333 1388 2337 1388 2345 1385 2350 1387 2354 1384 2360 1385 2366 1383 2368 1384 2374 1389 2377 1392 2383 1394 2386 1394 2388 1391 2392 1383 2395 1382 2394 1385 2387 1381 2386 1378 2393 1373 2397 1370 2389 1366 2389 1360 2385 1358 2391 1359 2397 1367 2409 1364 2412 1366 2420 1365 2426 1366 2430 1361 2432 1354 2434 1347 2422 1336 2421 1333 2417 1323 2409 1312 2411 1312 2407 1309 2403 1301 2406 1297 2413 1293 2415 1289 2421 1275 2421 1268 2431 1263 2430 1257 2426 1253 2427 1252 2426 1244 2431 1237 2432 1236 2428 1233 2425 1223 2428 1218 2426 1212 2425 1210 2417 1206 2419 1195 2418 1192 2411 1185 2410 1181 2410 1177 2405 1174 2408 1173 2413 1169 2413 1166 2416 1157 2413 1154 2414 1151 2419 1146 2419 1144 2421 1143 2425 1138 2427 1139 2431 1136 2436 1125 2431 1122 2411 1129 2411 1130 2407 1128 2402 1130 2396 1138 2388 1140 2383 1141 2379 1135 2376 1135 2372 1130 2365 1135 2360 1140 2361 1143 2359 1145 2355 1142 2354 1143 2350 1146 2344 1150 2343 1147 2332 1149 2329 1146 2328 1146 2325 1147 2324 1152 2324 1152 2320 1149 2314 1150 2310 1142 2300 1142 2294 1141 2290 1144 2287 1144 2281 1141 2276 1135 2276 1136 2270 1133 2267 1133 2259 1140 2264 1144 2263 1144 2257 1154 2254 1162 2246 1162 2243 1167 2238 1166 2233 1169 2234 1172 2237 1183 2238 1184 2234 1188 2226 1192 2226 1201 2231 1209 2218 1210 2213 1212 2211 1218 2215 1220 2216 1230 2216 1231 2210 1233 2208 1240 2213 1250 2212 1253 2208 1251 2203 1256 2200 1248 2195 1241 2195 1241 2187 1238 2184 1239 2181 1246 2175 1243 2171 1240 2159 1241 2156 1245 2155 1247 2150 1246 2147 1234 2144 1225 2140 1225 2137 1226 2131 1225 2126 1222 2124 1220 2128 1218 2128 1216 2123 1211 2120 1211 2115 1226 2109 1232 2111 1235 2110 1239 2108 1242 2113 1246 2114 1249 2118 1249 2110)
        (1355 2435 1355 2436 1354 2435)
      )
    )
    (province-form
      #:key 'freiburg
      #:name "Freiburg"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Freiburg") (nl . "Freiburg") (fr . "Fribourg-en-Brisgau") (da . "Freiburg"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 2264000)
        '(property nuts2021 DE13)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Freiburg im Breisgau"
          #:inhabitants 237000
          #:role 'regional-capital
          #:names '((en . "Freiburg") (fr . "Fribourg-en-Brisgau"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Konstanz"
          #:inhabitants 86000
          #:role 'city
          #:names '((en . "Constance"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Offenburg"
          #:inhabitants 62000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Lörrach"
          #:inhabitants 51000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 11000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Taroduni"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'margraviate_of_baden
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 45000
          #:division-kind 'margraviate
          #:local-kind 'markgrafschaft
          #:name "Margraviate of Baden"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'grand_duchy_of_baden
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 226000
          #:division-kind 'grand_duchy
          #:local-kind 'grossherzogtum
          #:name "Grand Duchy of Baden"
        )
      )
      #:polygons '(
        (1045 2471 1052 2475 1054 2473 1056 2466 1059 2466 1060 2468 1061 2477 1066 2481 1072 2482 1074 2486 1082 2483 1082 2480 1080 2476 1082 2472 1081 2467 1086 2465 1088 2461 1097 2460 1100 2462 1110 2462 1115 2466 1120 2467 1120 2473 1116 2479 1116 2483 1108 2490 1114 2499 1116 2508 1120 2513 1119 2516 1118 2519 1122 2523 1125 2517 1131 2517 1135 2525 1139 2527 1143 2536 1154 2536 1160 2546 1158 2549 1152 2549 1151 2551 1154 2555 1157 2554 1162 2558 1164 2568 1163 2580 1172 2579 1172 2585 1184 2590 1184 2594 1181 2599 1181 2603 1178 2604 1172 2601 1173 2611 1168 2611 1167 2612 1166 2613 1173 2621 1188 2632 1189 2639 1195 2648 1190 2649 1190 2651 1188 2652 1187 2650 1186 2649 1184 2649 1183 2649 1182 2649 1181 2649 1180 2648 1176 2646 1173 2646 1170 2644 1166 2644 1164 2644 1163 2644 1158 2647 1155 2649 1152 2651 1146 2653 1145 2653 1143 2652 1141 2652 1141 2648 1138 2644 1141 2640 1133 2637 1130 2631 1125 2637 1130 2641 1129 2646 1127 2646 1123 2643 1118 2642 1119 2636 1116 2632 1120 2628 1120 2626 1117 2624 1113 2625 1111 2619 1107 2616 1106 2623 1103 2624 1101 2614 1093 2614 1094 2620 1084 2621 1079 2624 1076 2629 1075 2634 1069 2639 1070 2644 1069 2648 1077 2652 1078 2654 1087 2654 1088 2651 1092 2648 1099 2648 1102 2653 1101 2656 1100 2653 1098 2655 1099 2661 1098 2664 1096 2667 1094 2667 1093 2666 1093 2661 1086 2658 1077 2666 1079 2671 1071 2674 1068 2672 1064 2674 1056 2673 1052 2669 1050 2663 1041 2664 1037 2661 1031 2666 1022 2671 1019 2676 1015 2675 1009 2678 999 2677 996 2679 992 2679 988 2669 987 2669 984 2669 981 2670 979 2670 978 2669 977 2669 976 2669 975 2673 972 2677 967 2679 966 2680 961 2680 960 2681 957 2683 955 2683 954 2683 953 2682 952 2680 950 2679 949 2678 947 2676 954 2675 955 2672 951 2667 944 2671 940 2668 940 2665 937 2658 930 2648 928 2640 933 2635 934 2629 931 2620 934 2612 936 2604 935 2596 939 2589 940 2581 945 2571 944 2565 937 2554 938 2534 939 2533 947 2516 952 2507 955 2498 956 2490 958 2486 964 2480 963 2463 967 2448 968 2440 974 2433 974 2414 980 2400 987 2394 996 2383 998 2381 1001 2383 1002 2384 1001 2388 1016 2392 1020 2397 1027 2397 1036 2403 1042 2404 1042 2408 1039 2410 1038 2410 1041 2417 1038 2422 1039 2434 1047 2441 1045 2457 1042 2461 1045 2467)
        (1115 2638 1117 2643 1116 2643 1114 2642 1113 2642 1109 2644 1108 2644 1111 2637)
        (1016 2384 1013 2384 1014 2382 1017 2382)
      )
    )
    (province-form
      #:key 'tuebingen
      #:name "Tübingen"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Tübingen") (nl . "Tübingen") (fr . "Tubingue") (da . "Tübingen"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1854000)
        '(property nuts2021 DE14)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Tübingen"
          #:inhabitants 93000
          #:role 'regional-capital
          #:names '((fr . "Tubingue"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Reutlingen"
          #:inhabitants 118000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Ulm"
          #:inhabitants 128000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Albstadt"
          #:inhabitants 45000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 9000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Arae Flaviae"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_wurttemberg
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 37000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Württemberg"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'duchy_of_wurttemberg
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 185000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Württemberg"
        )
      )
      #:polygons '(
        (1312 2407 1312 2411 1323 2409 1333 2417 1336 2421 1347 2422 1354 2434 1354 2435 1355 2436 1354 2438 1347 2442 1344 2446 1338 2448 1334 2442 1329 2447 1323 2447 1323 2455 1313 2468 1314 2470 1317 2471 1317 2474 1319 2477 1319 2479 1321 2481 1323 2486 1324 2487 1324 2489 1325 2490 1327 2492 1327 2503 1331 2516 1332 2522 1335 2530 1339 2536 1340 2547 1338 2555 1339 2558 1338 2560 1336 2563 1336 2564 1336 2566 1335 2570 1334 2570 1331 2572 1331 2575 1332 2578 1335 2580 1333 2593 1331 2598 1338 2610 1338 2612 1329 2618 1335 2625 1336 2636 1339 2640 1337 2646 1332 2649 1330 2656 1327 2646 1321 2644 1317 2646 1311 2652 1294 2646 1278 2664 1277 2662 1272 2665 1269 2663 1264 2663 1261 2668 1255 2671 1248 2681 1245 2680 1243 2679 1239 2678 1222 2660 1218 2659 1202 2651 1190 2651 1190 2649 1195 2648 1189 2639 1188 2632 1173 2621 1166 2613 1167 2612 1168 2611 1173 2611 1172 2601 1178 2604 1181 2603 1181 2599 1184 2594 1184 2590 1172 2585 1172 2579 1163 2580 1164 2568 1162 2558 1157 2554 1154 2555 1151 2551 1152 2549 1158 2549 1160 2546 1154 2536 1143 2536 1139 2527 1135 2525 1131 2517 1125 2517 1122 2523 1118 2519 1119 2516 1120 2513 1116 2508 1114 2499 1108 2490 1116 2483 1116 2479 1120 2473 1120 2467 1122 2466 1126 2458 1125 2452 1133 2445 1123 2435 1125 2431 1136 2436 1139 2431 1138 2427 1143 2425 1144 2421 1146 2419 1151 2419 1154 2414 1157 2413 1166 2416 1169 2413 1173 2413 1174 2408 1177 2405 1181 2410 1185 2410 1192 2411 1195 2418 1206 2419 1210 2417 1212 2425 1218 2426 1223 2428 1233 2425 1236 2428 1237 2432 1244 2431 1252 2426 1253 2427 1257 2426 1263 2430 1268 2431 1275 2421 1289 2421 1293 2415 1297 2413 1301 2406 1309 2403)
      )
    )
    (province-form
      #:key 'swabia
      #:name "Swabia"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Schwaben") (nl . "Zwaben") (fr . "Souabe") (da . "Schwaben"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1910000)
        '(property nuts2021 DE27)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Augsburg"
          #:inhabitants 302000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Kempten (Allgäu)"
          #:inhabitants 71000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Memmingen"
          #:inhabitants 46000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Kaufbeuren"
          #:inhabitants 45000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 10000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Augusta Vindelicorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_bavaria
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 38000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Bavaria"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_bavaria
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 191000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Bavaria"
        )
      )
      #:polygons '(
        (1418 2305 1417 2311 1422 2313 1426 2321 1426 2324 1423 2329 1424 2330 1430 2334 1434 2328 1438 2330 1440 2326 1444 2322 1447 2328 1445 2332 1446 2334 1451 2336 1453 2339 1454 2340 1459 2339 1464 2344 1473 2349 1475 2354 1468 2358 1470 2362 1470 2367 1473 2370 1472 2383 1472 2387 1476 2397 1480 2399 1480 2403 1478 2406 1482 2410 1491 2410 1498 2413 1499 2418 1495 2421 1495 2423 1505 2429 1508 2438 1514 2444 1520 2443 1521 2443 1521 2446 1521 2448 1523 2448 1515 2450 1503 2457 1504 2465 1500 2470 1500 2479 1499 2480 1494 2482 1492 2490 1493 2494 1492 2495 1490 2497 1486 2493 1484 2494 1481 2505 1483 2513 1479 2515 1472 2511 1467 2512 1462 2504 1459 2503 1457 2514 1456 2516 1453 2522 1449 2526 1442 2526 1443 2537 1445 2538 1444 2540 1436 2553 1444 2556 1444 2561 1446 2566 1442 2579 1439 2582 1440 2588 1439 2592 1440 2594 1435 2600 1438 2604 1436 2612 1435 2614 1439 2622 1434 2624 1430 2640 1434 2643 1443 2635 1447 2634 1446 2636 1443 2639 1440 2650 1453 2650 1460 2651 1460 2656 1467 2662 1463 2668 1454 2673 1456 2682 1453 2683 1439 2687 1435 2682 1428 2680 1425 2677 1412 2674 1409 2676 1407 2682 1399 2682 1390 2677 1391 2669 1385 2671 1388 2678 1386 2691 1387 2695 1390 2697 1391 2707 1386 2714 1385 2719 1379 2724 1370 2740 1369 2741 1355 2749 1345 2750 1346 2744 1350 2740 1350 2734 1354 2725 1353 2721 1346 2720 1343 2724 1337 2724 1333 2727 1330 2715 1333 2710 1332 2704 1327 2700 1324 2695 1317 2696 1316 2690 1312 2685 1312 2679 1311 2682 1305 2683 1300 2679 1297 2683 1289 2679 1290 2670 1285 2667 1281 2669 1276 2682 1274 2683 1267 2685 1248 2681 1255 2671 1261 2668 1264 2663 1269 2663 1272 2665 1277 2662 1278 2664 1294 2646 1311 2652 1317 2646 1321 2644 1327 2646 1330 2656 1332 2649 1337 2646 1339 2640 1336 2636 1335 2625 1329 2618 1338 2612 1338 2610 1331 2598 1333 2593 1335 2580 1332 2578 1331 2575 1331 2572 1334 2570 1335 2570 1336 2566 1336 2564 1336 2563 1338 2560 1339 2558 1338 2555 1340 2547 1339 2536 1335 2530 1332 2522 1331 2516 1327 2503 1327 2492 1325 2490 1324 2489 1324 2487 1323 2486 1321 2481 1319 2479 1319 2477 1317 2474 1317 2471 1314 2470 1313 2468 1323 2455 1323 2447 1329 2447 1334 2442 1338 2448 1344 2446 1347 2442 1354 2438 1355 2436 1355 2435 1354 2435 1354 2434 1361 2432 1366 2430 1365 2426 1366 2420 1364 2412 1367 2409 1359 2397 1358 2391 1360 2385 1366 2389 1370 2389 1373 2397 1378 2393 1381 2386 1385 2387 1382 2394 1383 2395 1391 2392 1394 2388 1394 2386 1392 2383 1389 2377 1384 2374 1383 2368 1385 2366 1384 2360 1387 2354 1385 2350 1388 2345 1388 2337 1385 2333 1388 2329 1387 2324 1381 2316 1382 2314 1383 2313 1385 2308 1391 2306 1402 2307 1405 2300 1410 2300 1413 2304)
      )
    )
    (province-form
      #:key 'middle_franconia
      #:name "Middle Franconia"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Mittelfranken") (nl . "Midden-Franken") (fr . "Moyenne-Franconie") (da . "Mellemfranken"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1780000)
        '(property nuts2021 DE25)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Ansbach"
          #:inhabitants 42000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Nürnberg"
          #:inhabitants 524000
          #:role 'city
          #:names '((en . "Nuremberg") (fr . "Nuremberg") (nl . "Neurenberg"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Fürth"
          #:inhabitants 132000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Erlangen"
          #:inhabitants 117000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 9000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Norica"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_bavaria
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 36000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Bavaria"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_bavaria
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 178000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Bavaria"
        )
      )
      #:polygons '(
        (1439 2114 1444 2120 1453 2116 1454 2115 1455 2112 1458 2110 1460 2110 1463 2113 1462 2120 1466 2125 1463 2129 1470 2135 1476 2134 1477 2137 1482 2136 1482 2142 1478 2147 1479 2148 1484 2147 1486 2149 1488 2155 1493 2158 1499 2159 1503 2159 1508 2154 1513 2157 1518 2155 1521 2148 1525 2147 1528 2141 1532 2139 1535 2143 1536 2148 1540 2151 1548 2145 1554 2143 1560 2145 1562 2139 1561 2134 1560 2132 1562 2127 1561 2132 1563 2142 1567 2150 1562 2154 1562 2161 1556 2168 1559 2171 1559 2179 1566 2187 1561 2202 1558 2204 1545 2199 1544 2202 1545 2204 1536 2217 1533 2218 1534 2222 1534 2224 1526 2231 1513 2226 1512 2229 1507 2230 1505 2233 1508 2238 1517 2240 1517 2243 1520 2246 1522 2254 1517 2255 1516 2259 1522 2264 1525 2271 1525 2277 1529 2280 1534 2289 1540 2295 1533 2304 1529 2304 1525 2309 1516 2306 1515 2301 1512 2297 1505 2297 1503 2300 1503 2304 1500 2305 1499 2308 1497 2311 1496 2317 1488 2318 1483 2325 1485 2331 1478 2337 1470 2340 1468 2344 1464 2344 1459 2339 1454 2340 1453 2339 1451 2336 1446 2334 1445 2332 1447 2328 1444 2322 1440 2326 1438 2330 1434 2328 1430 2334 1424 2330 1423 2329 1426 2324 1426 2321 1422 2313 1417 2311 1418 2305 1413 2304 1410 2300 1405 2300 1402 2307 1391 2306 1385 2308 1383 2313 1382 2314 1373 2307 1371 2302 1358 2297 1358 2294 1355 2289 1355 2286 1351 2283 1357 2276 1356 2272 1348 2267 1338 2257 1336 2242 1341 2237 1339 2232 1339 2227 1335 2223 1336 2218 1335 2211 1342 2208 1338 2198 1333 2194 1336 2188 1334 2184 1336 2179 1330 2177 1331 2170 1329 2158 1335 2150 1344 2157 1348 2155 1349 2150 1352 2148 1363 2150 1375 2148 1377 2146 1374 2134 1370 2131 1370 2129 1373 2129 1377 2124 1386 2118 1393 2119 1404 2116 1408 2117 1410 2119 1414 2120 1417 2120 1420 2125 1427 2121 1427 2119 1423 2115 1430 2108)
      )
      #:holes '(
        (1379 2133 1378 2135 1376 2135 1376 2133 1378 2131)
      )
    )
    (province-form
      #:key 'lower_franconia
      #:name "Lower Franconia"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Unterfranken") (nl . "Neder-Franken") (fr . "Basse-Franconie") (da . "Nedre Franken"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1320000)
        '(property nuts2021 DE26)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Würzburg"
          #:inhabitants 128000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Aschaffenburg"
          #:inhabitants 73000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Schweinfurt"
          #:inhabitants 56000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Kitzingen"
          #:inhabitants 23000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 7000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Herbipolensis"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_bavaria
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 26000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Bavaria"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_bavaria
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 132000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Bavaria"
        )
      )
      #:polygons '(
        (1335 1910 1339 1915 1349 1913 1353 1918 1354 1923 1370 1929 1371 1935 1376 1943 1380 1945 1378 1950 1379 1952 1384 1953 1388 1951 1390 1957 1394 1959 1395 1963 1398 1964 1402 1961 1405 1967 1411 1969 1410 1974 1412 1979 1411 1984 1413 1989 1412 1992 1413 1996 1420 1996 1430 2001 1431 1999 1432 1995 1436 1997 1439 2004 1439 2015 1442 2017 1449 2016 1451 2014 1453 2016 1454 2017 1453 2024 1452 2030 1447 2042 1440 2043 1436 2048 1435 2061 1433 2064 1432 2069 1427 2075 1425 2082 1421 2083 1413 2090 1403 2085 1397 2085 1389 2086 1387 2093 1389 2096 1388 2099 1392 2103 1392 2108 1398 2105 1401 2106 1404 2113 1404 2116 1393 2119 1386 2118 1377 2124 1373 2129 1370 2129 1370 2131 1374 2134 1377 2146 1375 2148 1363 2150 1352 2148 1349 2150 1348 2155 1344 2157 1335 2150 1329 2158 1331 2170 1328 2170 1325 2174 1325 2178 1320 2185 1310 2186 1306 2184 1305 2167 1302 2165 1303 2159 1298 2162 1295 2169 1290 2167 1293 2162 1293 2157 1297 2152 1295 2146 1290 2139 1292 2134 1291 2130 1286 2123 1280 2127 1276 2133 1272 2124 1268 2127 1266 2132 1260 2131 1263 2107 1249 2110 1249 2118 1246 2114 1242 2113 1239 2108 1235 2110 1232 2111 1226 2109 1211 2115 1211 2120 1216 2123 1218 2128 1220 2128 1222 2124 1225 2126 1226 2131 1225 2137 1225 2140 1226 2142 1223 2144 1218 2142 1207 2144 1204 2147 1204 2153 1198 2160 1177 2161 1172 2155 1172 2151 1177 2144 1175 2133 1180 2130 1184 2120 1178 2115 1182 2108 1175 2106 1174 2100 1174 2094 1171 2096 1167 2093 1167 2088 1169 2088 1165 2076 1164 2056 1168 2055 1165 2044 1158 2042 1160 2037 1162 2030 1165 2026 1179 2022 1186 2027 1191 2019 1195 2017 1218 2021 1224 2031 1228 2032 1242 2028 1241 2017 1244 2012 1239 2009 1241 2003 1239 1996 1239 1993 1246 1996 1250 1995 1256 1997 1259 1995 1263 1993 1262 1990 1264 1985 1271 1982 1277 1976 1277 1968 1276 1963 1279 1955 1279 1948 1280 1946 1286 1946 1290 1950 1295 1952 1297 1950 1300 1951 1307 1947 1311 1945 1321 1934 1324 1928 1324 1922)
        (1379 2133 1378 2135 1376 2135 1376 2133 1378 2131)
      )
    )
    (province-form
      #:key 'upper_franconia
      #:name "Upper Franconia"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Oberfranken") (nl . "Opper-Franken") (fr . "Haute-Franconie") (da . "Øvre Franken"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1060000)
        '(property nuts2021 DE24)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bayreuth"
          #:inhabitants 75000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Bamberg"
          #:inhabitants 78000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Hof"
          #:inhabitants 46000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Coburg"
          #:inhabitants 42000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 5000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Franconiae"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_bavaria
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 21000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Bavaria"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_bavaria
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 106000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Bavaria"
        )
      )
      #:polygons '(
        (1540 1940 1545 1944 1549 1944 1550 1951 1554 1953 1556 1958 1561 1955 1564 1952 1568 1952 1572 1955 1581 1953 1590 1950 1597 1947 1603 1954 1618 1945 1621 1947 1623 1952 1627 1955 1628 1964 1636 1969 1644 1970 1646 1973 1649 1976 1651 1982 1646 1990 1656 1998 1661 2006 1664 2011 1661 2018 1662 2026 1669 2030 1673 2034 1671 2039 1668 2044 1662 2046 1660 2053 1651 2057 1647 2059 1641 2056 1638 2058 1618 2061 1615 2059 1609 2063 1601 2065 1602 2070 1605 2075 1604 2079 1607 2081 1606 2086 1608 2091 1608 2093 1591 2095 1590 2096 1584 2100 1583 2104 1574 2103 1573 2115 1568 2117 1566 2123 1561 2122 1562 2127 1560 2132 1561 2134 1562 2139 1560 2145 1554 2143 1548 2145 1540 2151 1536 2148 1535 2143 1532 2139 1528 2141 1525 2147 1521 2148 1518 2155 1513 2157 1508 2154 1503 2159 1499 2159 1493 2158 1488 2155 1486 2149 1484 2147 1479 2148 1478 2147 1482 2142 1482 2136 1477 2137 1476 2134 1470 2135 1463 2129 1466 2125 1462 2120 1463 2113 1460 2110 1458 2110 1455 2112 1454 2115 1453 2116 1444 2120 1439 2114 1430 2108 1423 2115 1427 2119 1427 2121 1420 2125 1417 2120 1414 2120 1410 2119 1408 2117 1404 2116 1404 2113 1401 2106 1398 2105 1392 2108 1392 2103 1388 2099 1389 2096 1387 2093 1389 2086 1397 2085 1403 2085 1413 2090 1421 2083 1425 2082 1427 2075 1432 2069 1433 2064 1435 2061 1436 2048 1440 2043 1447 2042 1452 2030 1453 2024 1454 2017 1453 2016 1451 2014 1449 2016 1442 2017 1439 2015 1439 2004 1436 1997 1432 1995 1432 1990 1437 1992 1442 1990 1447 1993 1450 1991 1451 1987 1449 1984 1444 1982 1442 1979 1438 1979 1430 1972 1431 1966 1429 1964 1430 1962 1435 1962 1440 1956 1448 1954 1453 1953 1455 1953 1458 1956 1463 1954 1465 1955 1472 1965 1474 1961 1479 1962 1481 1965 1491 1961 1492 1963 1495 1964 1498 1970 1495 1975 1496 1979 1499 1981 1504 1985 1505 1980 1512 1985 1514 1983 1514 1978 1516 1975 1515 1969 1516 1967 1516 1964 1518 1961 1515 1952 1516 1944 1513 1939 1513 1934 1516 1931 1523 1929 1525 1924 1529 1921 1540 1922 1543 1926 1540 1929)
      )
    )
    (province-form
      #:key 'upper_palatinate
      #:name "Upper Palatinate"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Oberpfalz") (nl . "Opper-Palts") (fr . "Haut-Palatinat") (da . "Øvre Pfalz"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1120000)
        '(property nuts2021 DE23)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Regensburg"
          #:inhabitants 158000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Amberg"
          #:inhabitants 43000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Weiden in der Oberpfalz"
          #:inhabitants 44000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Schwandorf"
          #:inhabitants 30000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 6000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Castra Regina"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_bavaria
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 22000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Bavaria"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_bavaria
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 112000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Bavaria"
        )
      )
      #:polygons '(
        (1679 2040 1681 2044 1684 2044 1688 2049 1693 2050 1698 2055 1698 2057 1703 2056 1707 2059 1708 2062 1705 2066 1705 2069 1715 2073 1717 2078 1708 2094 1705 2096 1704 2108 1693 2115 1694 2120 1700 2129 1712 2135 1713 2149 1718 2151 1720 2160 1720 2165 1723 2170 1731 2175 1731 2184 1730 2187 1732 2191 1734 2198 1741 2201 1748 2207 1750 2214 1753 2220 1768 2224 1769 2223 1769 2220 1771 2220 1783 2224 1791 2232 1792 2240 1800 2246 1801 2251 1804 2253 1805 2257 1814 2264 1812 2272 1807 2280 1799 2276 1794 2270 1782 2267 1778 2272 1774 2272 1773 2275 1762 2275 1756 2277 1753 2275 1751 2277 1751 2279 1745 2279 1738 2283 1733 2281 1717 2286 1713 2294 1708 2294 1705 2298 1705 2301 1707 2304 1706 2313 1699 2315 1701 2318 1699 2325 1701 2329 1698 2335 1697 2340 1689 2347 1681 2344 1676 2349 1671 2346 1670 2350 1667 2352 1666 2357 1652 2365 1652 2368 1646 2367 1647 2358 1647 2347 1651 2343 1651 2340 1647 2333 1644 2333 1642 2324 1635 2319 1630 2321 1627 2318 1619 2322 1619 2318 1616 2316 1617 2313 1614 2307 1609 2304 1601 2304 1594 2313 1590 2310 1589 2309 1586 2305 1577 2305 1575 2307 1571 2308 1568 2321 1564 2312 1561 2310 1558 2303 1555 2300 1558 2293 1558 2292 1553 2290 1550 2292 1543 2292 1534 2289 1529 2280 1525 2277 1525 2271 1522 2264 1516 2259 1517 2255 1522 2254 1520 2246 1517 2243 1517 2240 1508 2238 1505 2233 1507 2230 1512 2229 1513 2226 1526 2231 1534 2224 1534 2222 1533 2218 1536 2217 1545 2204 1544 2202 1545 2199 1558 2204 1561 2202 1566 2187 1559 2179 1559 2171 1556 2168 1562 2161 1562 2154 1567 2150 1563 2142 1561 2132 1562 2127 1561 2122 1566 2123 1568 2117 1573 2115 1574 2103 1583 2104 1584 2100 1590 2096 1591 2095 1608 2093 1608 2091 1606 2086 1607 2081 1604 2079 1605 2075 1602 2070 1601 2065 1609 2063 1615 2059 1618 2061 1638 2058 1641 2056 1647 2059 1651 2057 1660 2053 1662 2046 1668 2044 1671 2039)
      )
    )
    (province-form
      #:key 'lower_bavaria
      #:name "Lower Bavaria"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Niederbayern") (nl . "Neder-Beieren") (fr . "Basse-Bavière") (da . "Nedre Bayern"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 1240000)
        '(property nuts2021 DE22)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Landshut"
          #:inhabitants 75000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Passau"
          #:inhabitants 54000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Straubing"
          #:inhabitants 49000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Deggendorf"
          #:inhabitants 38000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 6000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Batavis"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_bavaria
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 25000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Bavaria"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_bavaria
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 124000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Bavaria"
        )
      )
      #:polygons '(
        (1817 2276 1824 2279 1832 2279 1848 2296 1850 2311 1852 2314 1865 2323 1867 2317 1873 2317 1876 2317 1878 2317 1882 2323 1885 2322 1888 2331 1889 2334 1893 2339 1902 2339 1906 2350 1910 2352 1914 2360 1913 2365 1918 2367 1918 2369 1917 2370 1915 2371 1915 2377 1914 2378 1911 2382 1913 2383 1917 2386 1915 2389 1916 2405 1913 2411 1912 2417 1908 2422 1905 2421 1903 2428 1901 2433 1888 2424 1881 2419 1876 2420 1867 2413 1864 2419 1860 2422 1857 2421 1855 2424 1858 2434 1854 2446 1855 2453 1851 2468 1837 2482 1828 2488 1815 2489 1813 2490 1791 2498 1778 2511 1771 2504 1771 2497 1767 2495 1763 2490 1755 2481 1746 2482 1738 2476 1733 2478 1725 2474 1723 2466 1719 2461 1715 2461 1714 2458 1706 2454 1704 2457 1698 2459 1699 2464 1697 2468 1686 2479 1682 2478 1679 2482 1677 2480 1670 2482 1666 2475 1661 2469 1660 2465 1655 2456 1651 2456 1643 2455 1635 2458 1633 2454 1630 2448 1631 2438 1625 2436 1626 2433 1624 2418 1616 2415 1609 2416 1599 2408 1593 2410 1590 2409 1585 2407 1583 2404 1585 2398 1582 2394 1582 2389 1577 2385 1577 2383 1578 2380 1577 2375 1585 2371 1583 2365 1587 2364 1589 2360 1588 2356 1585 2356 1584 2351 1586 2349 1587 2343 1590 2340 1587 2335 1587 2327 1584 2329 1581 2327 1574 2326 1573 2323 1568 2321 1571 2308 1575 2307 1577 2305 1586 2305 1589 2309 1590 2310 1594 2313 1601 2304 1609 2304 1614 2307 1617 2313 1616 2316 1619 2318 1619 2322 1627 2318 1630 2321 1635 2319 1642 2324 1644 2333 1647 2333 1651 2340 1651 2343 1647 2347 1647 2358 1646 2367 1652 2368 1652 2365 1666 2357 1667 2352 1670 2350 1671 2346 1676 2349 1681 2344 1689 2347 1697 2340 1698 2335 1701 2329 1699 2325 1701 2318 1699 2315 1706 2313 1707 2304 1705 2301 1705 2298 1708 2294 1713 2294 1717 2286 1733 2281 1738 2283 1745 2279 1751 2279 1751 2277 1753 2275 1756 2277 1762 2275 1773 2275 1774 2272 1778 2272 1782 2267 1794 2270 1799 2276 1807 2280 1812 2272 1814 2264 1814 2272)
      )
    )
    (province-form
      #:key 'upper_bavaria
      #:name "Upper Bavaria"
      #:kind 'land
      #:own-languages '(de)
      #:names '((de . "Oberbayern") (nl . "Opper-Beieren") (fr . "Haute-Bavière") (da . "Øvre Bayern"))
      #:data
      (list
        '(country germany)
        '(culture german)
        '(religion secular)
        '(inhabitants 4720000)
        '(property nuts2021 DE21)
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "München"
          #:inhabitants 1490000
          #:role 'state-capital
          #:names '((en . "Munich") (fr . "Munich"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Ingolstadt"
          #:inhabitants 139000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Rosenheim"
          #:inhabitants 65000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'stadt
          #:name "Freising"
          #:inhabitants 49000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'rome
          #:culture 'latin
          #:religion 'roman-pagan
          #:inhabitants 24000
          #:division-kind 'civitas
          #:local-kind 'civitas
          #:name "Civitas Baiuvariorum"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_bavaria
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 94000
          #:division-kind 'duchy
          #:local-kind 'herzogtum
          #:name "Duchy of Bavaria"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'electorate_of_bavaria
          #:culture 'german
          #:religion 'catholic
          #:inhabitants 472000
          #:division-kind 'electorate
          #:local-kind 'kurfuerstentum
          #:name "Electorate of Bavaria"
        )
      )
      #:polygons '(
        (1534 2289 1543 2292 1550 2292 1553 2290 1558 2292 1558 2293 1555 2300 1558 2303 1561 2310 1564 2312 1568 2321 1573 2323 1574 2326 1581 2327 1584 2329 1587 2327 1587 2335 1590 2340 1587 2343 1586 2349 1584 2351 1585 2356 1588 2356 1589 2360 1587 2364 1583 2365 1585 2371 1577 2375 1578 2380 1577 2383 1577 2385 1582 2389 1582 2394 1585 2398 1583 2404 1585 2407 1590 2409 1593 2410 1599 2408 1609 2416 1616 2415 1624 2418 1626 2433 1625 2436 1631 2438 1630 2448 1633 2454 1635 2458 1643 2455 1651 2456 1655 2456 1660 2465 1661 2469 1666 2475 1670 2482 1677 2480 1679 2482 1682 2478 1686 2479 1697 2468 1699 2464 1698 2459 1704 2457 1706 2454 1714 2458 1715 2461 1719 2461 1723 2466 1725 2474 1733 2478 1738 2476 1746 2482 1755 2481 1763 2490 1767 2495 1771 2497 1771 2504 1778 2511 1767 2512 1765 2516 1764 2518 1763 2521 1761 2522 1761 2523 1760 2525 1757 2525 1756 2526 1755 2530 1753 2532 1751 2531 1749 2531 1749 2533 1748 2535 1749 2545 1762 2558 1765 2565 1767 2572 1767 2573 1773 2575 1777 2579 1787 2602 1783 2612 1781 2614 1778 2619 1777 2625 1773 2634 1776 2637 1783 2638 1790 2635 1799 2644 1802 2657 1797 2665 1797 2669 1794 2671 1795 2677 1792 2683 1794 2686 1794 2693 1788 2700 1784 2696 1781 2697 1773 2692 1763 2680 1758 2679 1754 2676 1753 2671 1758 2661 1750 2653 1752 2649 1739 2645 1725 2647 1720 2658 1715 2657 1709 2659 1703 2653 1700 2646 1699 2642 1688 2644 1683 2641 1671 2645 1669 2641 1671 2632 1669 2631 1665 2636 1657 2641 1661 2656 1661 2663 1651 2664 1640 2661 1634 2662 1631 2660 1617 2663 1608 2666 1605 2670 1595 2668 1590 2669 1579 2670 1573 2668 1573 2670 1569 2672 1566 2677 1566 2684 1564 2687 1553 2690 1542 2688 1538 2692 1537 2694 1535 2696 1534 2698 1535 2700 1538 2700 1540 2705 1527 2705 1520 2710 1519 2715 1516 2717 1509 2717 1513 2709 1507 2709 1499 2712 1495 2713 1491 2718 1477 2718 1475 2718 1473 2718 1470 2715 1471 2709 1464 2699 1463 2696 1454 2695 1454 2691 1460 2687 1456 2682 1454 2673 1463 2668 1467 2662 1460 2656 1460 2651 1453 2650 1440 2650 1443 2639 1446 2636 1447 2634 1443 2635 1434 2643 1430 2640 1434 2624 1439 2622 1435 2614 1436 2612 1438 2604 1435 2600 1440 2594 1439 2592 1440 2588 1439 2582 1442 2579 1446 2566 1444 2561 1444 2556 1436 2553 1444 2540 1445 2538 1443 2537 1442 2526 1449 2526 1453 2522 1456 2516 1457 2514 1459 2503 1462 2504 1467 2512 1472 2511 1479 2515 1483 2513 1481 2505 1484 2494 1486 2493 1490 2497 1492 2495 1493 2494 1492 2490 1494 2482 1499 2480 1500 2479 1500 2470 1504 2465 1503 2457 1515 2450 1523 2448 1521 2448 1521 2446 1521 2443 1520 2443 1514 2444 1508 2438 1505 2429 1495 2423 1495 2421 1499 2418 1498 2413 1491 2410 1482 2410 1478 2406 1480 2403 1480 2399 1476 2397 1472 2387 1472 2383 1473 2370 1470 2367 1470 2362 1468 2358 1475 2354 1473 2349 1464 2344 1468 2344 1470 2340 1478 2337 1485 2331 1483 2325 1488 2318 1496 2317 1497 2311 1499 2308 1500 2305 1503 2304 1503 2300 1505 2297 1512 2297 1515 2301 1516 2306 1525 2309 1529 2304 1533 2304 1540 2295)
      )
    )
    (province-form
      #:key 'west_pomerania
      #:name "West Pomerania"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Zachodniopomorskie") (de . "Westpommern") (nl . "West-Pommeren") (fr . "Poméranie-Occidentale") (da . "Vestpommern"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 1660000)
        '(property nuts2021 PL42)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Szczecin"
          #:inhabitants 396000
          #:role 'regional-capital
          #:names '((de . "Stettin") (nl . "Stettin") (fr . "Stettin") (da . "Stettin"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Koszalin"
          #:inhabitants 107000
          #:role 'city
          #:names '((de . "Köslin"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Stargard"
          #:inhabitants 68000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Kołobrzeg"
          #:inhabitants 46000
          #:role 'city
          #:names '((de . "Kolberg"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 8000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Goths"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_pomerania
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 33000
          #:division-kind 'duchy
          #:local-kind 'ksiestwo
          #:name "Duchy of Pomerania"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 166000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (2380 1037 2383 1039 2382 1036 2384 1034 2388 1035 2393 1040 2394 1048 2404 1056 2410 1058 2408 1064 2397 1065 2392 1070 2393 1076 2398 1080 2399 1084 2404 1084 2401 1091 2391 1099 2396 1121 2389 1128 2385 1126 2379 1128 2376 1130 2373 1136 2372 1138 2369 1154 2358 1164 2334 1168 2328 1165 2327 1166 2325 1171 2329 1172 2327 1176 2332 1190 2344 1198 2354 1201 2365 1212 2357 1222 2354 1230 2355 1233 2352 1235 2349 1231 2344 1230 2340 1234 2340 1237 2334 1246 2330 1246 2322 1250 2319 1248 2317 1255 2311 1261 2313 1269 2305 1279 2297 1277 2275 1286 2250 1278 2254 1274 2256 1269 2253 1261 2242 1258 2236 1258 2233 1260 2233 1265 2228 1267 2228 1272 2225 1274 2225 1277 2220 1282 2221 1285 2220 1288 2216 1291 2207 1290 2200 1294 2197 1294 2190 1292 2186 1286 2166 1293 2165 1294 2156 1303 2145 1300 2145 1304 2151 1314 2151 1315 2112 1331 2105 1325 2098 1328 2096 1323 2086 1318 2083 1324 2086 1329 2084 1330 2079 1328 2077 1333 2078 1341 2068 1351 2067 1366 2059 1379 2053 1382 2042 1376 2032 1384 2024 1381 2021 1379 2017 1376 2016 1374 2015 1372 2014 1371 2012 1370 1998 1352 1987 1346 1977 1335 1968 1333 1964 1332 1963 1328 1968 1320 1968 1315 1966 1304 1966 1299 1973 1294 1988 1284 1997 1276 2000 1270 2004 1254 2001 1246 2002 1239 2006 1235 2009 1230 2013 1222 2013 1219 2009 1217 2007 1210 2008 1205 2005 1198 2005 1192 2002 1183 2001 1174 1999 1168 1998 1163 1994 1159 1991 1149 1992 1138 1993 1132 1988 1127 1986 1119 1987 1115 1985 1111 1991 1110 1991 1107 1988 1104 1991 1100 1993 1101 2006 1115 2025 1120 2033 1134 2036 1137 2036 1130 2039 1128 2040 1124 2029 1117 2028 1109 2031 1096 2039 1092 2039 1078 2036 1079 2035 1083 2033 1080 2034 1075 2033 1073 2028 1070 2011 1068 2010 1066 2011 1061 2004 1061 2001 1065 2003 1067 2003 1070 2007 1070 2007 1073 1999 1076 1993 1081 1986 1077 1977 1068 1975 1056 1979 1052 1988 1055 2004 1055 2025 1042 2060 1030 2060 1032 2053 1037 2050 1050 2043 1062 2043 1065 2053 1053 2060 1050 2061 1047 2057 1045 2056 1042 2063 1039 2072 1024 2096 1015 2142 998 2161 993 2176 991 2187 986 2206 982 2233 972 2257 969 2271 964 2291 951 2303 939 2305 936 2324 909 2333 901 2348 892 2366 889 2372 898 2372 903 2375 909 2379 910 2381 910 2385 913 2388 922 2386 928 2390 936 2383 941 2385 946 2384 952 2389 955 2391 958 2391 967 2387 971 2379 973 2372 975 2369 979 2372 988 2377 995 2379 1003 2382 1005 2381 1013 2383 1017 2379 1027 2381 1033)
      )
    )
    (province-form
      #:key 'lubusz
      #:name "Lubusz"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Lubuskie") (de . "Lebus") (nl . "Lubusz") (fr . "Lubusz") (da . "Lubusz"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 980000)
        '(property nuts2021 PL43)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Gorzów Wielkopolski"
          #:inhabitants 123000
          #:role 'regional-capital
          #:names '((de . "Landsberg an der Warthe"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Zielona Góra"
          #:inhabitants 141000
          #:role 'regional-capital
          #:names '((de . "Grünberg"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Nowa Sól"
          #:inhabitants 38000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Żary"
          #:inhabitants 37000
          #:role 'city
          #:names '((de . "Sorau"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 5000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Vandals"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 20000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 98000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (2249 1291 2249 1294 2253 1305 2252 1315 2253 1319 2251 1325 2246 1331 2242 1331 2241 1333 2240 1335 2241 1338 2246 1340 2245 1345 2248 1351 2247 1357 2242 1361 2225 1364 2227 1372 2223 1374 2222 1380 2224 1383 2224 1387 2229 1394 2229 1398 2233 1404 2231 1410 2236 1414 2239 1422 2240 1429 2237 1432 2232 1433 2229 1429 2226 1431 2232 1441 2240 1445 2238 1455 2239 1464 2238 1470 2234 1477 2233 1490 2234 1499 2237 1505 2236 1508 2232 1516 2232 1518 2242 1525 2248 1522 2254 1526 2256 1531 2252 1536 2251 1541 2258 1548 2265 1549 2272 1546 2275 1547 2277 1552 2277 1563 2274 1570 2281 1571 2289 1576 2297 1570 2309 1573 2311 1578 2318 1586 2318 1596 2321 1599 2316 1604 2311 1617 2301 1623 2298 1628 2290 1617 2283 1616 2283 1605 2271 1603 2263 1599 2259 1595 2254 1595 2252 1598 2254 1601 2252 1603 2251 1610 2240 1613 2236 1617 2232 1627 2233 1632 2229 1642 2228 1652 2211 1657 2212 1667 2206 1669 2203 1677 2199 1678 2193 1684 2191 1683 2192 1678 2177 1665 2174 1667 2169 1665 2161 1664 2158 1671 2159 1678 2153 1680 2151 1694 2140 1685 2132 1685 2131 1681 2129 1681 2114 1690 2111 1697 2103 1699 2101 1706 2096 1706 2097 1703 2094 1698 2095 1686 2092 1679 2087 1676 2077 1673 2068 1667 2059 1665 2055 1656 2058 1650 2063 1643 2061 1629 2058 1624 2048 1613 2044 1597 2038 1593 2036 1588 2039 1581 2051 1569 2056 1557 2054 1551 2056 1543 2060 1537 2062 1526 2050 1514 2050 1508 2053 1501 2052 1494 2054 1488 2054 1483 2051 1478 2037 1474 2034 1470 2034 1464 2032 1460 2029 1448 2027 1443 2029 1434 2038 1427 2042 1418 2039 1413 2038 1408 2043 1397 2037 1388 2032 1384 2042 1376 2053 1382 2059 1379 2067 1366 2068 1351 2078 1341 2077 1333 2079 1328 2084 1330 2086 1329 2083 1324 2086 1318 2096 1323 2098 1328 2105 1325 2112 1331 2151 1315 2151 1314 2145 1304 2145 1300 2156 1303 2165 1294 2166 1293 2186 1286 2190 1292 2197 1294 2200 1294 2207 1290 2216 1291 2220 1288 2221 1285 2220 1282 2225 1277 2225 1274 2228 1272 2228 1267 2233 1265 2233 1260 2236 1258 2242 1258 2253 1261 2256 1269 2254 1274 2250 1278)
      )
    )
    (province-form
      #:key 'greater_poland
      #:name "Greater Poland"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Wielkopolskie") (de . "Großpolen") (nl . "Groot-Polen") (fr . "Grande-Pologne") (da . "Storpolen"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 3500000)
        '(property nuts2021 PL41)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Poznań"
          #:inhabitants 540000
          #:role 'regional-capital
          #:names '((de . "Posen") (nl . "Posen") (fr . "Posnanie") (da . "Posen"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Kalisz"
          #:inhabitants 99000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Konin"
          #:inhabitants 72000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Piła"
          #:inhabitants 72000
          #:role 'city
          #:names '((de . "Schneidemühl"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 18000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Vandals"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 70000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 350000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (2396 1121 2397 1130 2401 1138 2403 1140 2405 1149 2412 1148 2413 1152 2412 1154 2413 1156 2421 1156 2428 1151 2438 1154 2455 1152 2466 1162 2474 1164 2473 1168 2459 1182 2458 1187 2452 1193 2454 1196 2465 1201 2475 1215 2481 1221 2477 1230 2466 1235 2467 1247 2472 1253 2469 1257 2468 1266 2464 1270 2464 1282 2461 1289 2464 1294 2477 1295 2488 1302 2493 1308 2494 1323 2493 1333 2492 1339 2489 1342 2482 1343 2478 1346 2479 1351 2485 1355 2488 1359 2489 1363 2487 1369 2493 1371 2504 1365 2511 1365 2513 1368 2512 1377 2518 1379 2520 1389 2528 1383 2527 1380 2528 1378 2531 1378 2534 1381 2538 1379 2551 1384 2555 1388 2556 1395 2566 1399 2568 1404 2571 1403 2578 1405 2584 1403 2585 1405 2584 1410 2585 1412 2599 1416 2603 1420 2611 1420 2621 1412 2624 1406 2628 1407 2629 1409 2628 1416 2630 1423 2641 1422 2646 1416 2652 1417 2656 1421 2658 1425 2662 1425 2670 1429 2672 1435 2675 1437 2676 1441 2680 1442 2687 1452 2688 1459 2696 1454 2701 1455 2711 1451 2714 1447 2714 1443 2721 1448 2721 1453 2726 1454 2729 1458 2733 1459 2732 1465 2732 1473 2739 1475 2741 1478 2741 1481 2738 1485 2739 1490 2725 1490 2715 1494 2712 1508 2713 1511 2717 1512 2717 1516 2713 1523 2704 1522 2699 1527 2692 1528 2687 1525 2682 1527 2682 1535 2684 1543 2682 1546 2684 1550 2682 1552 2685 1554 2686 1560 2689 1563 2682 1576 2679 1578 2676 1589 2666 1586 2662 1583 2651 1586 2648 1581 2643 1582 2642 1588 2639 1589 2638 1595 2634 1597 2636 1604 2635 1608 2635 1613 2633 1615 2633 1619 2625 1628 2628 1633 2625 1638 2626 1641 2625 1645 2628 1647 2627 1659 2626 1662 2629 1668 2629 1677 2626 1680 2620 1691 2603 1683 2600 1686 2602 1691 2600 1699 2593 1699 2590 1707 2585 1707 2582 1709 2586 1720 2586 1731 2596 1731 2597 1742 2595 1747 2596 1751 2595 1755 2590 1755 2585 1759 2582 1757 2580 1762 2576 1765 2560 1771 2552 1772 2542 1768 2541 1764 2543 1762 2545 1753 2543 1750 2537 1749 2532 1746 2529 1736 2529 1728 2532 1722 2532 1717 2524 1706 2528 1698 2530 1696 2530 1694 2526 1692 2525 1695 2523 1696 2512 1691 2502 1695 2498 1692 2499 1687 2495 1681 2494 1669 2502 1663 2502 1656 2499 1650 2483 1638 2464 1634 2453 1635 2446 1639 2445 1653 2442 1652 2433 1654 2429 1652 2424 1654 2422 1659 2418 1657 2408 1660 2401 1657 2395 1651 2386 1653 2377 1641 2378 1635 2364 1634 2357 1630 2357 1625 2362 1619 2357 1614 2356 1608 2349 1608 2346 1603 2342 1603 2340 1600 2321 1599 2318 1596 2318 1586 2311 1578 2309 1573 2297 1570 2289 1576 2281 1571 2274 1570 2277 1563 2277 1552 2275 1547 2272 1546 2265 1549 2258 1548 2251 1541 2252 1536 2256 1531 2254 1526 2248 1522 2242 1525 2232 1518 2232 1516 2236 1508 2237 1505 2234 1499 2233 1490 2234 1477 2238 1470 2239 1464 2238 1455 2240 1445 2232 1441 2226 1431 2229 1429 2232 1433 2237 1432 2240 1429 2239 1422 2236 1414 2231 1410 2233 1404 2229 1398 2229 1394 2224 1387 2224 1383 2222 1380 2223 1374 2227 1372 2225 1364 2242 1361 2247 1357 2248 1351 2245 1345 2246 1340 2241 1338 2240 1335 2241 1333 2242 1331 2246 1331 2251 1325 2253 1319 2252 1315 2253 1305 2249 1294 2249 1291 2250 1278 2275 1286 2297 1277 2305 1279 2313 1269 2311 1261 2317 1255 2319 1248 2322 1250 2330 1246 2334 1246 2340 1237 2340 1234 2344 1230 2349 1231 2352 1235 2355 1233 2354 1230 2357 1222 2365 1212 2354 1201 2344 1198 2332 1190 2327 1176 2329 1172 2325 1171 2327 1166 2328 1165 2334 1168 2358 1164 2369 1154 2372 1138 2373 1136 2376 1130 2379 1128 2385 1126 2389 1128)
      )
    )
    (province-form
      #:key 'kuyavia_pomerania
      #:name "Kuyavia-Pomerania"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Kujawsko-pomorskie") (de . "Kujawien-Pommern") (nl . "Kujavië-Pommeren") (fr . "Cujavie-Poméranie") (da . "Kujavien-Pommern"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 2020000)
        '(property nuts2021 PL61)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Bydgoszcz"
          #:inhabitants 344000
          #:role 'regional-capital
          #:names '((de . "Bromberg"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Toruń"
          #:inhabitants 198000
          #:role 'regional-capital
          #:names '((de . "Thorn"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Włocławek"
          #:inhabitants 107000
          #:role 'city
          #:names '((de . "Leslau"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Grudziądz"
          #:inhabitants 93000
          #:role 'city
          #:names '((de . "Graudenz"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 10000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Goths"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 40000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 202000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (2609 1100 2611 1104 2611 1108 2613 1110 2629 1113 2639 1113 2648 1110 2657 1121 2660 1117 2666 1116 2673 1112 2683 1113 2689 1112 2686 1124 2688 1135 2707 1136 2711 1138 2712 1141 2714 1138 2723 1138 2734 1137 2740 1138 2746 1139 2756 1143 2756 1148 2758 1150 2760 1154 2756 1158 2762 1168 2761 1172 2764 1173 2765 1179 2763 1183 2769 1189 2772 1189 2774 1184 2784 1184 2787 1189 2794 1193 2795 1197 2800 1195 2802 1196 2806 1195 2808 1204 2826 1201 2833 1203 2833 1210 2838 1212 2839 1218 2833 1223 2834 1228 2838 1230 2842 1232 2842 1237 2845 1250 2839 1253 2836 1257 2831 1261 2825 1261 2828 1271 2827 1273 2828 1278 2833 1283 2830 1292 2831 1294 2833 1298 2829 1298 2816 1293 2816 1299 2810 1303 2795 1304 2804 1322 2793 1330 2793 1333 2793 1334 2804 1348 2806 1353 2805 1357 2806 1362 2796 1360 2794 1371 2785 1382 2791 1389 2786 1397 2780 1400 2781 1409 2785 1412 2785 1414 2775 1428 2768 1431 2771 1435 2771 1444 2759 1451 2760 1456 2756 1453 2751 1456 2741 1456 2733 1459 2729 1458 2726 1454 2721 1453 2721 1448 2714 1443 2714 1447 2711 1451 2701 1455 2696 1454 2688 1459 2687 1452 2680 1442 2676 1441 2675 1437 2672 1435 2670 1429 2662 1425 2658 1425 2656 1421 2652 1417 2646 1416 2641 1422 2630 1423 2628 1416 2629 1409 2628 1407 2624 1406 2621 1412 2611 1420 2603 1420 2599 1416 2585 1412 2584 1410 2585 1405 2584 1403 2578 1405 2571 1403 2568 1404 2566 1399 2556 1395 2555 1388 2551 1384 2538 1379 2534 1381 2531 1378 2528 1378 2527 1380 2528 1383 2520 1389 2518 1379 2512 1377 2513 1368 2511 1365 2504 1365 2493 1371 2487 1369 2489 1363 2488 1359 2485 1355 2479 1351 2478 1346 2482 1343 2489 1342 2492 1339 2493 1333 2494 1323 2493 1308 2488 1302 2477 1295 2464 1294 2461 1289 2464 1282 2464 1270 2468 1266 2469 1257 2472 1253 2467 1247 2466 1235 2477 1230 2481 1221 2475 1215 2465 1201 2454 1196 2452 1193 2458 1187 2459 1182 2473 1168 2474 1164 2478 1152 2479 1141 2482 1138 2483 1136 2492 1133 2495 1136 2497 1138 2499 1140 2508 1138 2517 1141 2518 1138 2526 1135 2526 1125 2532 1113 2540 1114 2551 1108 2552 1104 2552 1098 2573 1103 2576 1100 2581 1090 2587 1094 2592 1094 2596 1098)
      )
      #:holes '(
        (2779 1407 2780 1411 2778 1410 2776 1408)
      )
    )
    (province-form
      #:key 'pomerania
      #:name "Pomerania"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Pomorskie") (de . "Pommern") (nl . "Pommeren") (fr . "Poméranie") (da . "Pommern"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 2360000)
        '(property nuts2021 PL63)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Gdańsk"
          #:inhabitants 486000
          #:role 'regional-capital
          #:names '((de . "Danzig") (nl . "Danzig") (fr . "Dantzig") (da . "Danzig"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Gdynia"
          #:inhabitants 244000
          #:role 'city
          #:names '((de . "Gdingen"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Słupsk"
          #:inhabitants 90000
          #:role 'city
          #:names '((de . "Stolp"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Tczew"
          #:inhabitants 60000
          #:role 'city
          #:names '((de . "Dirschau"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 12000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Goths"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_pomerania
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 47000
          #:division-kind 'duchy
          #:local-kind 'ksiestwo
          #:name "Duchy of Pomerania"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 236000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (2655 888 2657 896 2656 903 2658 909 2657 916 2663 925 2669 929 2674 929 2684 938 2707 945 2713 945 2718 942 2719 942 2721 944 2724 946 2738 946 2748 945 2761 943 2773 941 2778 940 2786 938 2789 937 2795 935 2803 931 2812 927 2813 926 2819 922 2826 917 2827 918 2812 929 2789 940 2762 948 2766 955 2765 959 2766 963 2766 965 2772 971 2776 982 2775 985 2765 990 2765 997 2760 1004 2764 1011 2762 1016 2768 1021 2767 1025 2769 1028 2776 1028 2786 1034 2784 1044 2786 1050 2790 1051 2807 1047 2814 1048 2816 1050 2803 1077 2803 1084 2801 1087 2784 1082 2776 1083 2771 1098 2760 1112 2758 1124 2750 1130 2746 1138 2746 1139 2740 1138 2734 1137 2723 1138 2714 1138 2712 1141 2711 1138 2707 1136 2688 1135 2686 1124 2689 1112 2683 1113 2673 1112 2666 1116 2660 1117 2657 1121 2648 1110 2639 1113 2629 1113 2613 1110 2611 1108 2611 1104 2609 1100 2596 1098 2592 1094 2587 1094 2581 1090 2576 1100 2573 1103 2552 1098 2552 1104 2551 1108 2540 1114 2532 1113 2526 1125 2526 1135 2518 1138 2517 1141 2508 1138 2499 1140 2497 1138 2495 1136 2492 1133 2483 1136 2482 1138 2479 1141 2478 1152 2474 1164 2466 1162 2455 1152 2438 1154 2428 1151 2421 1156 2413 1156 2412 1154 2413 1152 2412 1148 2405 1149 2403 1140 2401 1138 2397 1130 2396 1121 2391 1099 2401 1091 2404 1084 2399 1084 2398 1080 2393 1076 2392 1070 2397 1065 2408 1064 2410 1058 2404 1056 2394 1048 2393 1040 2388 1035 2384 1034 2382 1036 2383 1039 2380 1037 2381 1033 2379 1027 2383 1017 2381 1013 2382 1005 2379 1003 2377 995 2372 988 2369 979 2372 975 2379 973 2387 971 2391 967 2391 958 2389 955 2384 952 2385 946 2383 941 2390 936 2386 928 2388 922 2385 913 2381 910 2379 910 2375 909 2372 903 2372 898 2366 889 2369 889 2373 889 2376 888 2377 888 2379 887 2400 880 2421 863 2452 847 2517 834 2543 827 2564 822 2621 821 2635 831 2631 847 2642 856 2643 872 2649 872 2650 879 2654 885)
        (2699 879 2697 883 2694 881 2695 880 2691 877 2691 875 2689 871 2681 861 2681 860 2682 859 2692 867 2698 874)
        (2677 857 2675 857 2674 856 2671 855 2669 852 2670 851 2677 856)
      )
    )
    (province-form
      #:key 'warmia_masuria
      #:name "Warmia-Masuria"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Warmińsko-mazurskie") (de . "Ermland-Masuren") (nl . "Warmië-Mazurië") (fr . "Varmie-Mazurie") (da . "Ermland-Masurien"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 1390000)
        '(property nuts2021 PL62)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Olsztyn"
          #:inhabitants 170000
          #:role 'regional-capital
          #:names '((de . "Allenstein"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Elbląg"
          #:inhabitants 118000
          #:role 'city
          #:names '((de . "Elbing"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Ełk"
          #:inhabitants 62000
          #:role 'city
          #:names '((de . "Lyck"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Iława"
          #:inhabitants 33000
          #:role 'city
          #:names '((de . "Deutsch Eylau"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 7000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Balts"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'teutonic_order
          #:culture 'germanic
          #:religion 'catholic
          #:inhabitants 28000
          #:division-kind 'monastic_state
          #:local-kind 'zakon
          #:name "Teutonic Order"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'german
          #:religion 'protestant
          #:inhabitants 139000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (2970 938 2981 940 2990 939 3039 944 3080 950 3098 949 3109 952 3126 952 3128 952 3129 951 3138 950 3145 950 3154 950 3167 949 3185 949 3190 949 3193 948 3197 948 3217 948 3223 948 3230 946 3231 947 3245 947 3246 946 3255 946 3261 945 3263 945 3265 945 3269 945 3272 945 3278 945 3285 944 3289 944 3292 943 3296 943 3301 942 3309 942 3319 941 3320 945 3318 949 3318 953 3317 958 3309 961 3304 963 3296 962 3291 966 3279 970 3271 982 3281 997 3289 998 3294 1008 3290 1014 3290 1019 3300 1027 3304 1040 3309 1045 3317 1054 3317 1067 3309 1077 3309 1082 3308 1084 3305 1092 3302 1096 3294 1097 3290 1105 3286 1103 3276 1110 3270 1111 3268 1119 3261 1116 3252 1121 3246 1127 3239 1130 3232 1138 3225 1144 3216 1150 3205 1154 3200 1161 3194 1156 3184 1159 3181 1162 3179 1168 3178 1170 3177 1171 3173 1172 3170 1171 3167 1170 3148 1163 3135 1166 3127 1166 3125 1167 3119 1167 3115 1168 3107 1171 3107 1177 3104 1179 3094 1182 3087 1181 3084 1183 3082 1180 3077 1182 3048 1203 3038 1197 3029 1198 3025 1201 3026 1205 3024 1209 3019 1207 3015 1213 2999 1208 2998 1210 2995 1210 2991 1212 2988 1220 2984 1224 2979 1225 2970 1230 2969 1231 2964 1231 2961 1230 2954 1227 2950 1230 2946 1234 2941 1243 2935 1247 2937 1251 2929 1253 2909 1249 2904 1252 2898 1246 2887 1251 2879 1252 2869 1244 2869 1237 2866 1235 2856 1243 2856 1252 2845 1250 2842 1237 2842 1232 2838 1230 2834 1228 2833 1223 2839 1218 2838 1212 2833 1210 2833 1203 2826 1201 2808 1204 2806 1195 2802 1196 2800 1195 2795 1197 2794 1193 2787 1189 2784 1184 2774 1184 2772 1189 2769 1189 2763 1183 2765 1179 2764 1173 2761 1172 2762 1168 2756 1158 2760 1154 2758 1150 2756 1148 2756 1143 2746 1139 2746 1138 2750 1130 2758 1124 2760 1112 2771 1098 2776 1083 2784 1082 2801 1087 2803 1084 2803 1077 2816 1050 2814 1048 2807 1047 2790 1051 2786 1050 2784 1044 2786 1034 2776 1028 2769 1028 2767 1025 2768 1021 2762 1016 2764 1011 2760 1004 2765 997 2765 990 2775 985 2776 982 2772 971 2766 965 2766 963 2785 966 2784 975 2785 975 2790 965 2804 953 2828 945 2836 936 2843 924 2851 921 2869 923 2931 931)
      )
    )
    (province-form
      #:key 'podlasie
      #:name "Podlasie"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Podlaskie") (de . "Podlachien") (nl . "Podlachië") (fr . "Podlachie") (da . "Podlachien"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 1150000)
        '(property nuts2021 PL84)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Białystok"
          #:inhabitants 295000
          #:role 'regional-capital
          #:names '((de . "Bialystok") (nl . "Bialystok") (fr . "Bialystok"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Suwałki"
          #:inhabitants 69000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Łomża"
          #:inhabitants 62000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Augustów"
          #:inhabitants 30000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 6000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Balts"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 23000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 115000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (3361 954 3367 957 3374 954 3377 958 3383 961 3389 967 3402 969 3412 976 3418 988 3423 989 3428 996 3429 1004 3434 1018 3433 1025 3432 1027 3427 1035 3428 1040 3432 1045 3432 1055 3434 1067 3434 1069 3435 1070 3437 1070 3438 1072 3437 1073 3438 1074 3437 1076 3438 1077 3437 1078 3437 1086 3437 1093 3443 1099 3443 1103 3443 1109 3444 1111 3444 1114 3450 1138 3454 1153 3459 1168 3479 1225 3485 1230 3487 1238 3494 1249 3489 1267 3496 1284 3498 1294 3499 1297 3495 1305 3495 1313 3496 1316 3496 1331 3497 1333 3499 1338 3498 1362 3491 1370 3471 1386 3451 1389 3444 1392 3436 1396 3425 1403 3407 1425 3402 1434 3379 1472 3372 1470 3368 1468 3361 1471 3358 1461 3351 1458 3343 1449 3328 1452 3314 1447 3309 1449 3305 1444 3286 1443 3280 1435 3281 1425 3278 1425 3275 1421 3277 1410 3266 1395 3259 1388 3265 1385 3267 1380 3264 1367 3267 1348 3266 1344 3256 1342 3254 1345 3249 1347 3247 1353 3244 1352 3242 1346 3239 1343 3235 1333 3242 1328 3239 1319 3229 1319 3226 1325 3218 1328 3203 1326 3200 1320 3196 1316 3195 1310 3198 1304 3195 1297 3183 1291 3177 1285 3179 1279 3184 1277 3184 1271 3175 1273 3165 1261 3154 1260 3149 1255 3148 1246 3139 1223 3142 1210 3150 1210 3151 1208 3143 1202 3144 1195 3135 1178 3133 1170 3135 1166 3148 1163 3167 1170 3170 1171 3173 1172 3177 1171 3178 1170 3179 1168 3181 1162 3184 1159 3194 1156 3200 1161 3205 1154 3216 1150 3225 1144 3232 1138 3239 1130 3246 1127 3252 1121 3261 1116 3268 1119 3270 1111 3276 1110 3286 1103 3290 1105 3294 1097 3302 1096 3305 1092 3308 1084 3309 1082 3309 1077 3317 1067 3317 1054 3309 1045 3304 1040 3300 1027 3290 1019 3290 1014 3294 1008 3289 998 3281 997 3271 982 3279 970 3291 966 3296 962 3304 963 3309 961 3317 958 3318 953 3318 949 3320 945 3319 941 3329 930 3348 934 3352 937 3353 942 3360 946 3359 952)
      )
    )
    (province-form
      #:key 'warsaw_capital
      #:name "Warsaw Capital Region"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Warszawski stołeczny") (de . "Hauptstadtregion Warschau") (nl . "Hoofdstedelijke regio Warschau") (fr . "Région de la capitale Varsovie") (da . "Hovedstadsregionen Warszawa"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 3110000)
        '(property nuts2021 PL91)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Warszawa"
          #:inhabitants 1860000
          #:role 'national-capital
          #:names '((en . "Warsaw") (de . "Warschau") (nl . "Warschau") (fr . "Varsovie") (da . "Warszawa"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Pruszków"
          #:inhabitants 62000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Legionowo"
          #:inhabitants 54000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Otwock"
          #:inhabitants 44000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 16000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Lugii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_mazovia
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 62000
          #:division-kind 'duchy
          #:local-kind 'ksiestwo
          #:name "Duchy of Mazovia"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 311000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (3023 1392 3025 1398 3028 1401 3033 1402 3036 1406 3041 1405 3045 1407 3047 1406 3048 1404 3057 1400 3058 1403 3058 1407 3063 1413 3073 1408 3086 1408 3088 1415 3093 1416 3099 1424 3105 1425 3120 1421 3123 1414 3127 1412 3126 1404 3132 1403 3138 1412 3147 1414 3152 1419 3152 1426 3147 1429 3150 1440 3160 1455 3155 1462 3160 1466 3164 1476 3172 1481 3175 1488 3183 1486 3185 1490 3181 1501 3185 1508 3187 1516 3190 1521 3176 1534 3177 1540 3176 1546 3169 1546 3167 1547 3165 1549 3160 1550 3143 1538 3138 1542 3129 1535 3122 1539 3118 1547 3113 1550 3114 1556 3109 1561 3113 1567 3101 1570 3088 1569 3086 1571 3085 1575 3082 1575 3076 1569 3072 1570 3067 1563 3053 1559 3043 1561 3034 1566 3027 1561 3014 1561 3007 1555 3000 1557 2990 1556 2982 1560 2976 1552 2978 1532 2970 1531 2966 1531 2960 1535 2956 1534 2952 1519 2947 1508 2946 1503 2944 1501 2947 1495 2958 1498 2959 1493 2958 1484 2951 1483 2948 1488 2946 1482 2941 1484 2935 1482 2934 1471 2942 1468 2944 1466 2942 1464 2942 1462 2948 1458 2948 1451 2945 1448 2946 1446 2959 1437 2958 1433 2959 1430 2967 1425 2970 1425 2972 1425 2974 1415 2979 1408 2978 1399 2985 1395 2986 1392 2993 1393 2995 1386 3001 1380 3016 1382 3017 1388)
        (2988 1563 2985 1563 2984 1562 2984 1561 2988 1561)
      )
      #:holes '(
        (2947 1465 2946 1469 2944 1467 2945 1465)
      )
    )
    (province-form
      #:key 'mazovia
      #:name "Mazovia"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Mazowiecki regionalny") (de . "Mazowien") (nl . "Mazovië") (fr . "Mazovie") (da . "Mazovien"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 2420000)
        '(property nuts2021 PL92)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Radom"
          #:inhabitants 198000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Płock"
          #:inhabitants 115000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Siedlce"
          #:inhabitants 77000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Ostrołęka"
          #:inhabitants 51000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 12000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Lugii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_mazovia
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 48000
          #:division-kind 'duchy
          #:local-kind 'ksiestwo
          #:name "Duchy of Mazovia"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 242000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (3135 1178 3144 1195 3143 1202 3151 1208 3150 1210 3142 1210 3139 1223 3148 1246 3149 1255 3154 1260 3165 1261 3175 1273 3184 1271 3184 1277 3179 1279 3177 1285 3183 1291 3195 1297 3198 1304 3195 1310 3196 1316 3200 1320 3203 1326 3218 1328 3226 1325 3229 1319 3239 1319 3242 1328 3235 1333 3239 1343 3242 1346 3244 1352 3247 1353 3249 1347 3254 1345 3256 1342 3266 1344 3267 1348 3264 1367 3267 1380 3265 1385 3259 1388 3266 1395 3277 1410 3275 1421 3278 1425 3281 1425 3280 1435 3286 1443 3305 1444 3309 1449 3314 1447 3328 1452 3343 1449 3351 1458 3358 1461 3361 1471 3368 1468 3372 1470 3364 1483 3357 1488 3357 1493 3359 1499 3349 1500 3348 1504 3343 1508 3342 1509 3346 1514 3345 1516 3336 1517 3335 1520 3337 1525 3336 1527 3328 1526 3325 1523 3318 1526 3313 1520 3309 1517 3304 1514 3297 1520 3299 1525 3299 1533 3293 1539 3290 1535 3282 1533 3275 1527 3272 1527 3263 1539 3255 1540 3250 1544 3246 1542 3245 1535 3243 1534 3235 1542 3220 1537 3216 1542 3212 1543 3201 1538 3190 1546 3185 1546 3178 1550 3175 1558 3181 1572 3177 1580 3171 1584 3174 1587 3183 1586 3186 1589 3187 1596 3184 1600 3174 1603 3170 1608 3179 1620 3176 1626 3171 1628 3169 1633 3167 1633 3158 1636 3155 1642 3153 1641 3151 1637 3140 1631 3139 1632 3138 1639 3135 1641 3142 1650 3147 1653 3167 1656 3167 1658 3172 1668 3172 1675 3174 1679 3170 1690 3167 1690 3164 1690 3159 1696 3165 1702 3167 1703 3169 1703 3171 1707 3167 1719 3167 1720 3164 1724 3167 1726 3171 1728 3167 1732 3166 1734 3166 1740 3162 1750 3164 1780 3162 1782 3159 1787 3157 1789 3149 1787 3144 1780 3138 1780 3137 1783 3125 1786 3119 1784 3115 1793 3111 1795 3099 1788 3098 1784 3095 1781 3093 1777 3064 1778 3063 1767 3054 1759 3057 1750 3055 1747 3051 1745 3048 1758 3040 1761 3038 1761 3037 1757 3026 1749 3020 1759 3011 1754 3009 1756 3010 1759 3009 1761 3003 1761 2996 1755 2990 1760 2990 1755 2992 1751 2991 1748 2977 1736 2970 1738 2967 1739 2965 1732 2965 1729 2961 1726 2960 1722 2960 1720 2963 1719 2962 1715 2950 1712 2949 1706 2952 1695 2958 1693 2959 1686 2964 1682 2965 1679 2963 1669 2956 1671 2953 1669 2955 1655 2954 1653 2951 1652 2948 1644 2949 1643 2947 1638 2942 1635 2945 1628 2954 1622 2961 1624 2965 1629 2970 1629 2980 1629 2983 1625 2984 1616 2983 1613 2974 1606 2973 1592 2977 1587 2974 1579 2970 1573 2959 1570 2957 1563 2952 1559 2942 1560 2932 1565 2929 1560 2921 1560 2921 1556 2925 1551 2922 1544 2915 1538 2921 1530 2921 1526 2924 1522 2923 1517 2921 1514 2913 1513 2908 1508 2906 1506 2897 1504 2893 1495 2893 1484 2887 1478 2877 1475 2872 1467 2869 1466 2865 1465 2861 1468 2861 1472 2859 1474 2852 1472 2842 1477 2835 1473 2832 1478 2826 1478 2821 1470 2807 1466 2803 1462 2803 1459 2797 1455 2792 1457 2777 1455 2776 1451 2772 1449 2773 1446 2771 1444 2771 1435 2768 1431 2775 1428 2785 1414 2785 1412 2781 1409 2780 1400 2786 1397 2791 1389 2785 1382 2794 1371 2796 1360 2806 1362 2805 1357 2806 1353 2804 1348 2793 1334 2793 1333 2793 1330 2804 1322 2795 1304 2810 1303 2816 1299 2816 1293 2829 1298 2833 1298 2831 1294 2830 1292 2833 1283 2828 1278 2827 1273 2828 1271 2825 1261 2831 1261 2836 1257 2839 1253 2845 1250 2856 1252 2856 1243 2866 1235 2869 1237 2869 1244 2879 1252 2887 1251 2898 1246 2904 1252 2909 1249 2929 1253 2937 1251 2935 1247 2941 1243 2946 1234 2950 1230 2954 1227 2961 1230 2964 1231 2969 1231 2970 1230 2979 1225 2984 1224 2988 1220 2991 1212 2995 1210 2998 1210 2999 1208 3015 1213 3019 1207 3024 1209 3026 1205 3025 1201 3029 1198 3038 1197 3048 1203 3077 1182 3082 1180 3084 1183 3087 1181 3094 1182 3104 1179 3107 1177 3107 1171 3115 1168 3119 1167 3125 1167 3127 1166 3135 1166 3133 1170)
        (2947 1465 2946 1469 2944 1467 2945 1465)
        (2779 1407 2780 1411 2778 1410 2776 1408)
      )
      #:holes '(
        (3023 1392 3025 1398 3028 1401 3033 1402 3036 1406 3041 1405 3045 1407 3047 1406 3048 1404 3057 1400 3058 1403 3058 1407 3063 1413 3073 1408 3086 1408 3088 1415 3093 1416 3099 1424 3105 1425 3120 1421 3123 1414 3127 1412 3126 1404 3132 1403 3138 1412 3147 1414 3152 1419 3152 1426 3147 1429 3150 1440 3160 1455 3155 1462 3160 1466 3164 1476 3172 1481 3175 1488 3183 1486 3185 1490 3181 1501 3185 1508 3187 1516 3190 1521 3176 1534 3177 1540 3176 1546 3169 1546 3167 1547 3165 1549 3160 1550 3143 1538 3138 1542 3129 1535 3122 1539 3118 1547 3113 1550 3114 1556 3109 1561 3113 1567 3101 1570 3088 1569 3086 1571 3085 1575 3082 1575 3076 1569 3072 1570 3067 1563 3053 1559 3043 1561 3034 1566 3027 1561 3014 1561 3007 1555 3000 1557 2990 1556 2982 1560 2976 1552 2978 1532 2970 1531 2966 1531 2960 1535 2956 1534 2952 1519 2947 1508 2946 1503 2944 1501 2947 1495 2958 1498 2959 1493 2958 1484 2951 1483 2948 1488 2946 1482 2941 1484 2935 1482 2934 1471 2942 1468 2944 1466 2942 1464 2942 1462 2948 1458 2948 1451 2945 1448 2946 1446 2959 1437 2958 1433 2959 1430 2967 1425 2970 1425 2972 1425 2974 1415 2979 1408 2978 1399 2985 1395 2986 1392 2993 1393 2995 1386 3001 1380 3016 1382 3017 1388)
        (2988 1563 2985 1563 2984 1562 2984 1561 2988 1561)
      )
    )
    (province-form
      #:key 'lodz
      #:name "Łódź Voivodeship"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Łódzkie") (de . "Lodz") (nl . "Łódź") (fr . "Łódź") (da . "Lodz"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 2390000)
        '(property nuts2021 PL71)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Łódź"
          #:inhabitants 660000
          #:role 'regional-capital
          #:names '((de . "Lodz") (nl . "Lodz") (da . "Lodz"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Piotrków Trybunalski"
          #:inhabitants 72000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Pabianice"
          #:inhabitants 64000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Tomaszów Mazowiecki"
          #:inhabitants 61000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 12000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Vandals"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 48000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 239000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (2777 1455 2792 1457 2797 1455 2803 1459 2803 1462 2807 1466 2821 1470 2826 1478 2832 1478 2835 1473 2842 1477 2852 1472 2859 1474 2861 1472 2861 1468 2865 1465 2869 1466 2872 1467 2877 1475 2887 1478 2893 1484 2893 1495 2897 1504 2906 1506 2908 1508 2913 1513 2921 1514 2923 1517 2924 1522 2921 1526 2921 1530 2915 1538 2922 1544 2925 1551 2921 1556 2921 1560 2929 1560 2932 1565 2942 1560 2952 1559 2957 1563 2959 1570 2970 1573 2974 1579 2977 1587 2973 1592 2974 1606 2983 1613 2984 1616 2983 1625 2980 1629 2970 1629 2965 1629 2961 1624 2954 1622 2945 1628 2942 1635 2947 1638 2949 1643 2948 1644 2951 1652 2954 1653 2955 1655 2953 1669 2956 1671 2963 1669 2965 1679 2964 1682 2959 1686 2958 1693 2952 1695 2949 1706 2950 1712 2947 1717 2940 1720 2943 1729 2940 1738 2935 1734 2929 1737 2922 1733 2920 1736 2923 1744 2918 1747 2911 1746 2900 1750 2889 1747 2882 1751 2886 1758 2880 1766 2880 1779 2890 1783 2888 1801 2888 1805 2884 1808 2876 1801 2872 1793 2869 1792 2867 1791 2863 1787 2860 1797 2856 1807 2858 1814 2857 1818 2850 1823 2848 1829 2843 1833 2839 1838 2833 1838 2830 1836 2828 1831 2822 1829 2816 1823 2806 1828 2801 1828 2799 1825 2798 1817 2788 1800 2782 1800 2777 1794 2776 1788 2764 1789 2765 1798 2763 1801 2759 1802 2748 1796 2745 1798 2740 1790 2734 1792 2734 1788 2729 1785 2726 1780 2714 1774 2708 1783 2703 1780 2675 1784 2670 1783 2665 1778 2660 1778 2655 1764 2651 1764 2650 1771 2645 1775 2641 1769 2637 1769 2626 1764 2618 1764 2609 1759 2599 1758 2595 1755 2596 1751 2595 1747 2597 1742 2596 1731 2586 1731 2586 1720 2582 1709 2585 1707 2590 1707 2593 1699 2600 1699 2602 1691 2600 1686 2603 1683 2620 1691 2626 1680 2629 1677 2629 1668 2626 1662 2627 1659 2628 1647 2625 1645 2626 1641 2625 1638 2628 1633 2625 1628 2633 1619 2633 1615 2635 1613 2635 1608 2636 1604 2634 1597 2638 1595 2639 1589 2642 1588 2643 1582 2648 1581 2651 1586 2662 1583 2666 1586 2676 1589 2679 1578 2682 1576 2689 1563 2686 1560 2685 1554 2682 1552 2684 1550 2682 1546 2684 1543 2682 1535 2682 1527 2687 1525 2692 1528 2699 1527 2704 1522 2713 1523 2717 1516 2717 1512 2713 1511 2712 1508 2715 1494 2725 1490 2739 1490 2738 1485 2741 1481 2741 1478 2739 1475 2732 1473 2732 1465 2733 1459 2741 1456 2751 1456 2756 1453 2760 1456 2759 1451 2771 1444 2773 1446 2772 1449 2776 1451)
      )
    )
    (province-form
      #:key 'lublin
      #:name "Lublin Voivodeship"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Lubelskie") (de . "Lublin") (nl . "Lublin") (fr . "Lublin") (da . "Lublin"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 2050000)
        '(property nuts2021 PL81)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Lublin"
          #:inhabitants 331000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Chełm"
          #:inhabitants 61000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Zamość"
          #:inhabitants 63000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Biała Podlaska"
          #:inhabitants 56000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 10000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Lugii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 41000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 205000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (3415 1498 3418 1499 3422 1497 3428 1498 3429 1500 3428 1504 3431 1508 3437 1514 3444 1515 3446 1515 3453 1525 3453 1529 3455 1533 3455 1539 3459 1546 3456 1552 3452 1555 3452 1561 3448 1564 3451 1571 3450 1575 3447 1576 3448 1581 3446 1586 3448 1587 3451 1595 3449 1600 3444 1604 3443 1605 3439 1605 3434 1611 3437 1615 3439 1621 3438 1629 3436 1633 3437 1645 3441 1656 3440 1662 3444 1663 3447 1664 3449 1667 3448 1669 3450 1674 3456 1676 3457 1678 3453 1684 3458 1686 3461 1695 3459 1698 3458 1704 3455 1707 3452 1714 3452 1718 3454 1725 3458 1725 3463 1728 3468 1744 3478 1752 3480 1757 3487 1760 3487 1764 3485 1767 3486 1773 3489 1778 3494 1780 3496 1790 3496 1797 3502 1803 3504 1811 3517 1826 3530 1833 3527 1838 3520 1841 3508 1840 3505 1842 3502 1850 3504 1856 3511 1858 3511 1869 3519 1872 3518 1880 3521 1884 3523 1892 3522 1912 3519 1926 3513 1940 3509 1943 3507 1948 3477 1951 3465 1955 3461 1959 3459 1969 3452 1972 3444 1983 3442 1986 3437 1990 3432 1986 3431 1981 3432 1978 3416 1975 3419 1966 3411 1959 3409 1954 3412 1951 3409 1949 3402 1954 3392 1961 3385 1955 3380 1954 3355 1980 3322 1977 3312 1977 3309 1978 3306 1979 3295 1976 3292 1974 3291 1971 3300 1967 3301 1964 3283 1963 3274 1965 3268 1961 3265 1954 3260 1950 3261 1947 3265 1944 3267 1936 3275 1936 3279 1938 3283 1934 3281 1931 3283 1926 3279 1923 3277 1918 3278 1911 3276 1905 3272 1906 3267 1903 3260 1905 3246 1896 3235 1895 3229 1885 3219 1883 3227 1862 3220 1857 3220 1850 3204 1845 3195 1853 3191 1853 3186 1857 3177 1855 3174 1849 3174 1845 3171 1839 3171 1833 3166 1815 3167 1799 3165 1793 3167 1786 3164 1780 3162 1750 3166 1740 3166 1734 3167 1732 3171 1728 3167 1726 3164 1724 3167 1720 3167 1719 3171 1707 3169 1703 3167 1703 3165 1702 3159 1696 3164 1690 3167 1690 3170 1690 3174 1679 3172 1675 3172 1668 3167 1658 3167 1656 3147 1653 3142 1650 3135 1641 3138 1639 3139 1632 3140 1631 3151 1637 3153 1641 3155 1642 3158 1636 3167 1633 3169 1633 3171 1628 3176 1626 3179 1620 3170 1608 3174 1603 3184 1600 3187 1596 3186 1589 3183 1586 3174 1587 3171 1584 3177 1580 3181 1572 3175 1558 3178 1550 3185 1546 3190 1546 3201 1538 3212 1543 3216 1542 3220 1537 3235 1542 3243 1534 3245 1535 3246 1542 3250 1544 3255 1540 3263 1539 3272 1527 3275 1527 3282 1533 3290 1535 3293 1539 3299 1533 3299 1525 3297 1520 3304 1514 3309 1517 3313 1520 3318 1526 3325 1523 3328 1526 3336 1527 3337 1525 3335 1520 3336 1517 3345 1516 3346 1514 3342 1509 3343 1508 3348 1504 3349 1500 3359 1499 3357 1493 3357 1488 3364 1483 3372 1470 3379 1472 3383 1474 3382 1483 3384 1486 3402 1490 3409 1491 3413 1494)
      )
    )
    (province-form
      #:key 'lower_silesia
      #:name "Lower Silesia"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Dolnośląskie") (de . "Niederschlesien") (nl . "Neder-Silezië") (fr . "Basse-Silésie") (da . "Nedreschlesien"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 2900000)
        '(property nuts2021 PL51)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Wrocław"
          #:inhabitants 640000
          #:role 'regional-capital
          #:names '((de . "Breslau") (nl . "Breslau") (fr . "Breslau") (da . "Breslau"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Wałbrzych"
          #:inhabitants 110000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Legnica"
          #:inhabitants 98000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Jelenia Góra"
          #:inhabitants 78000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 14000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Vandals"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_silesia
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 58000
          #:division-kind 'duchy
          #:local-kind 'ksiestwo
          #:name "Duchy of Silesia"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 290000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (2290 1617 2298 1628 2301 1623 2311 1617 2316 1604 2321 1599 2340 1600 2342 1603 2346 1603 2349 1608 2356 1608 2357 1614 2362 1619 2357 1625 2357 1630 2364 1634 2378 1635 2377 1641 2386 1653 2395 1651 2401 1657 2408 1660 2418 1657 2422 1659 2424 1654 2429 1652 2433 1654 2442 1652 2445 1653 2446 1639 2453 1635 2464 1634 2483 1638 2499 1650 2502 1656 2502 1663 2494 1669 2495 1681 2499 1687 2498 1692 2502 1695 2512 1691 2523 1696 2525 1695 2526 1692 2530 1694 2530 1696 2528 1698 2524 1706 2532 1717 2532 1722 2529 1728 2529 1736 2532 1746 2537 1749 2518 1757 2508 1752 2499 1760 2499 1762 2502 1766 2502 1774 2503 1778 2495 1784 2495 1789 2494 1796 2497 1800 2494 1802 2490 1800 2491 1805 2482 1807 2479 1821 2471 1820 2469 1824 2473 1827 2474 1829 2472 1834 2465 1838 2465 1845 2467 1849 2467 1851 2456 1853 2455 1857 2458 1864 2448 1873 2452 1878 2450 1883 2450 1895 2439 1897 2432 1899 2424 1914 2423 1918 2424 1922 2422 1925 2422 1931 2420 1935 2406 1930 2403 1936 2398 1939 2394 1941 2392 1949 2399 1955 2404 1973 2414 1978 2416 1983 2414 1989 2417 1995 2413 1998 2408 1992 2406 1997 2398 1997 2394 2002 2391 2003 2388 2001 2383 2006 2378 2017 2373 2020 2367 2029 2356 2025 2351 2019 2347 2017 2347 2015 2344 2011 2343 1997 2332 1984 2324 1972 2321 1971 2318 1971 2314 1965 2313 1958 2304 1957 2300 1959 2295 1949 2290 1949 2287 1943 2289 1939 2292 1940 2296 1932 2302 1931 2306 1925 2313 1926 2318 1919 2317 1916 2320 1914 2321 1909 2326 1905 2323 1900 2321 1898 2308 1884 2303 1885 2293 1883 2290 1892 2285 1893 2282 1889 2273 1885 2267 1891 2265 1898 2260 1900 2255 1897 2258 1893 2254 1880 2250 1878 2235 1882 2228 1862 2211 1865 2194 1856 2184 1855 2169 1848 2162 1855 2159 1855 2158 1850 2158 1843 2156 1838 2148 1834 2144 1827 2142 1818 2145 1811 2142 1805 2138 1803 2136 1800 2128 1803 2126 1794 2123 1796 2120 1801 2117 1800 2116 1796 2110 1794 2107 1795 2103 1793 2097 1797 2096 1802 2101 1803 2103 1807 2102 1814 2099 1819 2099 1832 2094 1834 2086 1831 2072 1832 2072 1827 2083 1814 2084 1807 2087 1805 2087 1801 2094 1785 2097 1777 2097 1770 2099 1767 2099 1758 2102 1746 2105 1736 2105 1725 2097 1714 2096 1706 2101 1706 2103 1699 2111 1697 2114 1690 2129 1681 2131 1681 2132 1685 2140 1685 2151 1694 2153 1680 2159 1678 2158 1671 2161 1664 2169 1665 2174 1667 2177 1665 2192 1678 2191 1683 2193 1684 2199 1678 2203 1677 2206 1669 2212 1667 2211 1657 2228 1652 2229 1642 2233 1632 2232 1627 2236 1617 2240 1613 2251 1610 2252 1603 2254 1601 2252 1598 2254 1595 2259 1595 2263 1599 2271 1603 2283 1605 2283 1616)
      )
    )
    (province-form
      #:key 'opole
      #:name "Opole Voivodeship"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Opolskie") (de . "Oppeln") (nl . "Opole") (fr . "Opole") (da . "Opole"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 940000)
        '(property nuts2021 PL52)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Opole"
          #:inhabitants 128000
          #:role 'regional-capital
          #:names '((de . "Oppeln"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Kędzierzyn-Koźle"
          #:inhabitants 58000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Nysa"
          #:inhabitants 43000
          #:role 'city
          #:names '((de . "Neisse"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Brzeg"
          #:inhabitants 35000
          #:role 'city
          #:names '((de . "Brieg"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 5000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Vandals"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_opole
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 19000
          #:division-kind 'duchy
          #:local-kind 'ksiestwo
          #:name "Duchy of Opole"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 94000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (2545 1753 2543 1762 2541 1764 2542 1768 2552 1772 2560 1771 2576 1765 2580 1762 2582 1757 2585 1759 2590 1755 2595 1755 2599 1758 2609 1759 2618 1764 2626 1764 2637 1769 2641 1769 2645 1775 2650 1771 2651 1764 2655 1764 2660 1778 2665 1778 2670 1783 2675 1784 2678 1795 2673 1798 2673 1806 2666 1810 2667 1815 2670 1817 2671 1820 2666 1836 2661 1837 2657 1841 2656 1847 2650 1850 2653 1857 2658 1862 2646 1874 2646 1880 2651 1893 2662 1900 2662 1906 2665 1910 2664 1913 2656 1916 2644 1913 2638 1915 2637 1918 2639 1926 2642 1927 2645 1934 2644 1936 2641 1936 2639 1932 2629 1932 2630 1943 2627 1946 2630 1954 2626 1963 2631 1969 2633 1972 2631 1975 2632 1983 2635 1985 2636 1990 2626 1989 2617 1995 2608 1998 2606 2005 2590 2007 2587 2010 2579 2009 2578 2018 2580 2026 2575 2037 2571 2040 2570 2043 2571 2045 2576 2045 2576 2051 2569 2050 2562 2053 2557 2059 2549 2060 2543 2055 2542 2051 2534 2048 2531 2035 2525 2026 2521 2024 2518 2027 2516 2026 2513 2021 2508 2017 2506 2013 2507 2011 2522 2007 2525 2002 2531 2001 2532 1994 2526 1987 2530 1978 2524 1972 2521 1971 2520 1977 2510 1985 2505 1983 2500 1985 2492 1984 2480 1989 2479 1984 2474 1982 2471 1982 2468 1986 2467 1982 2467 1976 2466 1971 2458 1973 2452 1969 2445 1962 2443 1955 2435 1956 2429 1951 2422 1950 2413 1945 2408 1947 2398 1939 2403 1936 2406 1930 2420 1935 2422 1931 2422 1925 2424 1922 2423 1918 2424 1914 2432 1899 2439 1897 2450 1895 2450 1883 2452 1878 2448 1873 2458 1864 2455 1857 2456 1853 2467 1851 2467 1849 2465 1845 2465 1838 2472 1834 2474 1829 2473 1827 2469 1824 2471 1820 2479 1821 2482 1807 2491 1805 2490 1800 2494 1802 2497 1800 2494 1796 2495 1789 2495 1784 2503 1778 2502 1774 2502 1766 2499 1762 2499 1760 2508 1752 2518 1757 2537 1749 2543 1750)
      )
    )
    (province-form
      #:key 'silesia
      #:name "Silesia"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Śląskie") (de . "Schlesien") (nl . "Silezië") (fr . "Silésie") (da . "Schlesien"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 4280000)
        '(property nuts2021 PL22)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Katowice"
          #:inhabitants 290000
          #:role 'regional-capital
          #:names '((de . "Kattowitz"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Częstochowa"
          #:inhabitants 210000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Gliwice"
          #:inhabitants 175000
          #:role 'city
          #:names '((de . "Gleiwitz"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Bielsko-Biała"
          #:inhabitants 169000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 21000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Vandals"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'duchy_of_silesia
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 86000
          #:division-kind 'duchy
          #:local-kind 'ksiestwo
          #:name "Duchy of Silesia"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'kingdom_of_prussia
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 428000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Prussia"
        )
      )
      #:polygons '(
        (2726 1780 2729 1785 2734 1788 2734 1792 2740 1790 2745 1798 2748 1796 2759 1802 2763 1801 2765 1798 2764 1789 2776 1788 2777 1794 2782 1800 2788 1800 2798 1817 2799 1825 2801 1828 2806 1828 2816 1823 2822 1829 2828 1831 2830 1836 2833 1838 2839 1838 2843 1833 2852 1838 2855 1843 2854 1848 2849 1846 2848 1850 2849 1854 2843 1860 2840 1858 2837 1860 2837 1868 2844 1871 2851 1871 2861 1878 2861 1882 2858 1887 2867 1890 2868 1893 2866 1896 2860 1897 2851 1911 2866 1916 2869 1923 2874 1925 2877 1932 2869 1933 2867 1933 2866 1938 2860 1940 2858 1943 2836 1940 2826 1949 2806 1949 2803 1953 2802 1959 2799 1960 2801 1965 2801 1970 2791 1971 2786 1982 2778 1988 2781 1991 2791 1995 2792 1999 2780 2006 2779 2016 2769 2018 2767 2023 2765 2020 2759 2033 2760 2037 2750 2041 2744 2053 2744 2062 2740 2065 2745 2069 2755 2067 2756 2082 2751 2088 2753 2091 2759 2087 2771 2092 2771 2100 2776 2110 2789 2114 2791 2111 2794 2117 2795 2121 2785 2132 2788 2136 2795 2136 2799 2139 2801 2149 2799 2152 2796 2153 2794 2156 2784 2164 2782 2171 2767 2174 2763 2178 2761 2188 2761 2192 2759 2194 2755 2197 2755 2204 2744 2206 2738 2202 2730 2208 2723 2208 2721 2204 2723 2199 2720 2192 2721 2180 2716 2177 2702 2177 2701 2174 2703 2169 2700 2165 2700 2159 2695 2136 2691 2134 2685 2136 2682 2134 2679 2129 2671 2128 2668 2124 2667 2119 2659 2097 2663 2089 2658 2084 2659 2077 2658 2074 2655 2073 2653 2079 2647 2078 2636 2070 2623 2068 2623 2071 2619 2074 2614 2070 2612 2063 2604 2061 2601 2055 2597 2054 2594 2058 2587 2054 2582 2043 2575 2037 2580 2026 2578 2018 2579 2009 2587 2010 2590 2007 2606 2005 2608 1998 2617 1995 2626 1989 2636 1990 2635 1985 2632 1983 2631 1975 2633 1972 2631 1969 2626 1963 2630 1954 2627 1946 2630 1943 2629 1932 2639 1932 2641 1936 2644 1936 2645 1934 2642 1927 2639 1926 2637 1918 2638 1915 2644 1913 2656 1916 2664 1913 2665 1910 2662 1906 2662 1900 2651 1893 2646 1880 2646 1874 2658 1862 2653 1857 2650 1850 2656 1847 2657 1841 2661 1837 2666 1836 2671 1820 2670 1817 2667 1815 2666 1810 2673 1806 2673 1798 2678 1795 2675 1784 2703 1780 2708 1783 2714 1774)
        (2784 2007 2783 2011 2780 2009 2781 2008)
      )
    )
    (province-form
      #:key 'lesser_poland
      #:name "Lesser Poland"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Małopolskie") (de . "Kleinpolen") (nl . "Klein-Polen") (fr . "Petite-Pologne") (da . "Lillepolen"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 3430000)
        '(property nuts2021 PL21)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Kraków"
          #:inhabitants 780000
          #:role 'regional-capital
          #:names '((en . "Cracow") (de . "Krakau") (nl . "Krakau") (fr . "Cracovie") (da . "Krakau"))
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Tarnów"
          #:inhabitants 106000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Nowy Sącz"
          #:inhabitants 83000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Oświęcim"
          #:inhabitants 37000
          #:role 'city
          #:names '((de . "Auschwitz"))
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 17000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Lugii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 69000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 343000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (2879 1922 2887 1925 2893 1924 2899 1929 2914 1928 2923 1934 2924 1944 2934 1961 2929 1965 2929 1970 2933 1974 2938 1981 2935 1986 2942 1992 2942 1999 2948 2004 2956 2003 2963 2006 2970 2003 2972 2005 2982 2000 2989 2001 2989 1999 2996 1995 2997 1990 3005 1981 3013 1983 3016 1979 3022 1976 3028 1977 3031 1974 3047 1973 3059 1964 3062 1964 3066 1969 3068 1965 3071 1963 3073 1974 3068 1977 3062 1988 3065 1992 3062 1994 3065 2001 3065 2010 3063 2015 3064 2018 3062 2020 3067 2023 3068 2028 3065 2031 3066 2034 3062 2041 3068 2047 3063 2054 3062 2058 3064 2067 3067 2071 3083 2073 3083 2076 3083 2080 3075 2083 3074 2091 3078 2094 3085 2094 3091 2098 3092 2102 3087 2105 3082 2104 3076 2111 3079 2116 3088 2119 3090 2126 3089 2130 3093 2133 3092 2140 3095 2147 3091 2158 3097 2164 3096 2170 3099 2173 3100 2177 3103 2182 3100 2185 3102 2189 3100 2193 3101 2198 3082 2192 3076 2198 3070 2206 3067 2205 3058 2198 3049 2201 3047 2205 3053 2212 3054 2214 3045 2217 3038 2224 3036 2230 3028 2232 3018 2221 3013 2223 3009 2221 3002 2213 2997 2203 2991 2202 2984 2206 2978 2202 2977 2206 2976 2210 2971 2213 2970 2212 2955 2203 2951 2203 2949 2207 2945 2208 2941 2206 2934 2207 2933 2217 2931 2220 2917 2220 2910 2225 2908 2230 2905 2229 2898 2246 2895 2262 2886 2257 2882 2252 2879 2250 2869 2250 2864 2257 2858 2259 2845 2255 2846 2248 2850 2240 2854 2237 2850 2232 2851 2216 2849 2205 2844 2204 2838 2209 2825 2204 2827 2199 2826 2193 2822 2194 2816 2191 2809 2173 2808 2163 2800 2158 2799 2152 2801 2149 2799 2139 2795 2136 2788 2136 2785 2132 2795 2121 2794 2117 2791 2111 2789 2114 2776 2110 2771 2100 2771 2092 2759 2087 2753 2091 2751 2088 2756 2082 2755 2067 2745 2069 2740 2065 2744 2062 2744 2053 2750 2041 2760 2037 2759 2033 2765 2020 2767 2023 2769 2018 2779 2016 2780 2006 2792 1999 2791 1995 2781 1991 2778 1988 2786 1982 2791 1971 2801 1970 2801 1965 2799 1960 2802 1959 2803 1953 2806 1949 2826 1949 2836 1940 2858 1943 2860 1940 2866 1938 2867 1933 2869 1933 2877 1932 2874 1925)
      )
      #:holes '(
        (2784 2007 2783 2011 2780 2009 2781 2008)
      )
    )
    (province-form
      #:key 'holy_cross
      #:name "Holy Cross Voivodeship"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Świętokrzyskie") (de . "Heiligkreuz") (nl . "Heilig Kruis") (fr . "Sainte-Croix") (da . "Helligkors"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 1180000)
        '(property nuts2021 PL72)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Kielce"
          #:inhabitants 193000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Ostrowiec Świętokrzyski"
          #:inhabitants 66000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Starachowice"
          #:inhabitants 48000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Sandomierz"
          #:inhabitants 23000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 6000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Vandals"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 24000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 118000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (2965 1732 2967 1739 2970 1738 2977 1736 2991 1748 2992 1751 2990 1755 2990 1760 2996 1755 3003 1761 3009 1761 3010 1759 3009 1756 3011 1754 3020 1759 3026 1749 3037 1757 3038 1761 3040 1761 3048 1758 3051 1745 3055 1747 3057 1750 3054 1759 3063 1767 3064 1778 3093 1777 3095 1781 3098 1784 3099 1788 3111 1795 3115 1793 3119 1784 3125 1786 3137 1783 3138 1780 3144 1780 3149 1787 3157 1789 3159 1787 3162 1782 3164 1780 3167 1786 3165 1793 3167 1799 3166 1815 3171 1833 3171 1839 3174 1845 3174 1849 3167 1875 3167 1877 3162 1880 3160 1889 3156 1887 3152 1890 3144 1899 3141 1909 3133 1920 3125 1921 3110 1928 3108 1930 3109 1935 3108 1937 3088 1946 3071 1963 3068 1965 3066 1969 3062 1964 3059 1964 3047 1973 3031 1974 3028 1977 3022 1976 3016 1979 3013 1983 3005 1981 2997 1990 2996 1995 2989 1999 2989 2001 2982 2000 2972 2005 2970 2003 2963 2006 2956 2003 2948 2004 2942 1999 2942 1992 2935 1986 2938 1981 2933 1974 2929 1970 2929 1965 2934 1961 2924 1944 2923 1934 2914 1928 2899 1929 2893 1924 2887 1925 2879 1922 2874 1925 2869 1923 2866 1916 2851 1911 2860 1897 2866 1896 2868 1893 2867 1890 2858 1887 2861 1882 2861 1878 2851 1871 2844 1871 2837 1868 2837 1860 2840 1858 2843 1860 2849 1854 2848 1850 2849 1846 2854 1848 2855 1843 2852 1838 2843 1833 2848 1829 2850 1823 2857 1818 2858 1814 2856 1807 2860 1797 2863 1787 2867 1791 2869 1792 2872 1793 2876 1801 2884 1808 2888 1805 2888 1801 2890 1783 2880 1779 2880 1766 2886 1758 2882 1751 2889 1747 2900 1750 2911 1746 2918 1747 2923 1744 2920 1736 2922 1733 2929 1737 2935 1734 2940 1738 2943 1729 2940 1720 2947 1717 2950 1712 2962 1715 2963 1719 2960 1720 2960 1722 2961 1726 2965 1729)
      )
    )
    (province-form
      #:key 'subcarpathia
      #:name "Subcarpathia"
      #:kind 'land
      #:own-languages '(pl)
      #:names '((pl . "Podkarpackie") (de . "Karpatenvorland") (nl . "Subkarpaten") (fr . "Basses-Carpates") (da . "Subkarpater"))
      #:data
      (list
        '(country poland)
        '(culture polish)
        '(religion secular)
        '(inhabitants 2090000)
        '(property nuts2021 PL82)
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Rzeszów"
          #:inhabitants 196000
          #:role 'regional-capital
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Przemyśl"
          #:inhabitants 60000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Stalowa Wola"
          #:inhabitants 60000
          #:role 'city
        )
        (division-list
          #:kind 'municipality
          #:local-kind 'miasto
          #:name "Krosno"
          #:inhabitants 46000
          #:role 'city
        )
      )
      #:history
      (list
        (era
          #:from -57
          #:to 475
          #:country 'barbaricum
          #:culture 'germanic
          #:religion 'germanic-pagan
          #:inhabitants 10000
          #:division-kind 'tribe
          #:local-kind 'plemie
          #:name "Lugii"
        )
        (era
          #:from 476
          #:to 1499
          #:country 'kingdom_of_poland
          #:culture 'slavic
          #:religion 'catholic
          #:inhabitants 42000
          #:division-kind 'kingdom
          #:local-kind 'krolestwo
          #:name "Kingdom of Poland"
        )
        (era
          #:from 1500
          #:to 1829
          #:country 'polish_lithuanian_commonwealth
          #:culture 'polish
          #:religion 'catholic
          #:inhabitants 209000
          #:division-kind 'commonwealth
          #:local-kind 'rzeczpospolita
          #:name "Polish-Lithuanian Commonwealth"
        )
      )
      #:polygons '(
        (3220 1857 3227 1862 3219 1883 3229 1885 3235 1895 3246 1896 3260 1905 3267 1903 3272 1906 3276 1905 3278 1911 3277 1918 3279 1923 3283 1926 3281 1931 3283 1934 3279 1938 3275 1936 3267 1936 3265 1944 3261 1947 3260 1950 3265 1954 3268 1961 3274 1965 3283 1963 3301 1964 3300 1967 3291 1971 3292 1974 3295 1976 3306 1979 3309 1978 3312 1977 3322 1977 3355 1980 3380 1954 3385 1955 3392 1961 3402 1954 3409 1949 3412 1951 3409 1954 3411 1959 3419 1966 3416 1975 3432 1978 3431 1981 3432 1986 3437 1990 3425 1998 3402 2022 3396 2029 3351 2093 3347 2096 3345 2104 3337 2112 3327 2129 3320 2134 3317 2142 3309 2154 3302 2163 3300 2169 3296 2175 3298 2180 3305 2184 3309 2202 3309 2206 3312 2215 3312 2228 3311 2244 3309 2248 3307 2250 3309 2251 3311 2254 3309 2259 3306 2264 3308 2266 3309 2265 3313 2263 3312 2269 3318 2269 3325 2280 3334 2285 3331 2292 3331 2298 3334 2306 3328 2308 3325 2303 3316 2296 3313 2297 3309 2296 3306 2296 3302 2298 3297 2295 3293 2289 3288 2285 3284 2286 3273 2286 3268 2283 3261 2283 3252 2272 3244 2274 3231 2270 3232 2265 3230 2262 3225 2264 3217 2258 3204 2254 3200 2251 3201 2244 3200 2238 3193 2230 3189 2221 3180 2219 3177 2214 3173 2214 3170 2209 3167 2210 3164 2213 3161 2218 3158 2211 3153 2206 3151 2204 3143 2203 3137 2195 3108 2203 3101 2198 3100 2193 3102 2189 3100 2185 3103 2182 3100 2177 3099 2173 3096 2170 3097 2164 3091 2158 3095 2147 3092 2140 3093 2133 3089 2130 3090 2126 3088 2119 3079 2116 3076 2111 3082 2104 3087 2105 3092 2102 3091 2098 3085 2094 3078 2094 3074 2091 3075 2083 3083 2080 3083 2076 3083 2073 3067 2071 3064 2067 3062 2058 3063 2054 3068 2047 3062 2041 3066 2034 3065 2031 3068 2028 3067 2023 3062 2020 3064 2018 3063 2015 3065 2010 3065 2001 3062 1994 3065 1992 3062 1988 3068 1977 3073 1974 3071 1963 3088 1946 3108 1937 3109 1935 3108 1930 3110 1928 3125 1921 3133 1920 3141 1909 3144 1899 3152 1890 3156 1887 3160 1889 3162 1880 3167 1877 3167 1875 3174 1849 3177 1855 3186 1857 3191 1853 3195 1853 3204 1845 3220 1850)
      )
    )
  ))

(define links
  (list
    (link-form #:left 'north_sea #:right 'wadden_sea)
    (link-form #:left 'north_sea #:right 'skagerrak)
    (link-form #:left 'north_sea #:right 'kattegat)
    (link-form #:left 'north_sea #:right 'baltic_sea)
    (link-form #:left 'wadden_sea #:right 'baltic_sea)
    (link-form #:left 'skagerrak #:right 'kattegat)
    (link-form #:left 'kattegat #:right 'baltic_sea)
    (link-form #:left 'north_sea #:right 'noord_holland)
    (link-form #:left 'north_sea #:right 'zuid_holland)
    (link-form #:left 'north_sea #:right 'zeeland)
    (link-form #:left 'north_sea #:right 'west_vlaanderen)
    (link-form #:left 'north_sea #:right 'nordjylland)
    (link-form #:left 'north_sea #:right 'midtjylland)
    (link-form #:left 'north_sea #:right 'syddanmark)
    (link-form #:left 'wadden_sea #:right 'groningen)
    (link-form #:left 'wadden_sea #:right 'friesland)
    (link-form #:left 'wadden_sea #:right 'noord_holland)
    (link-form #:left 'wadden_sea #:right 'weser_ems)
    (link-form #:left 'wadden_sea #:right 'schleswig_holstein)
    (link-form #:left 'skagerrak #:right 'nordjylland)
    (link-form #:left 'kattegat #:right 'nordjylland)
    (link-form #:left 'kattegat #:right 'midtjylland)
    (link-form #:left 'kattegat #:right 'sjaelland)
    (link-form #:left 'kattegat #:right 'hovedstaden)
    (link-form #:left 'baltic_sea #:right 'schleswig_holstein)
    (link-form #:left 'baltic_sea #:right 'mecklenburg_vorpommern)
    (link-form #:left 'baltic_sea #:right 'hovedstaden)
    (link-form #:left 'baltic_sea #:right 'sjaelland)
    (link-form #:left 'baltic_sea #:right 'syddanmark)
    (link-form #:left 'baltic_sea #:right 'west_pomerania)
    (link-form #:left 'baltic_sea #:right 'pomerania)
    (link-form #:left 'baltic_sea #:right 'warmia_masuria)
    (link-form #:left 'sjaelland #:right 'syddanmark)
    (link-form #:left 'hovedstaden #:right 'sjaelland)
  ))

(cons 'map
  (append
    (list '(name "The Low Countries")
          '(language en)
          '(size 3600 2880)
          '(year 2024)
          '(names
             (nl "De Lage Landen")
             (fr "Les Pays-Bas")
             (de "Die Niederen Lande")
             (fy "De Lege Lannen")
             (da "Lavlandene")
             (pl "Niderlandy")))
    provinces
    links))
