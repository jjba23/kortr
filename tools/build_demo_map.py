#!/usr/bin/env python3
"""Build examples/demo/map.scm, the Low Countries demo map.

Reads tools/nuts2-2021-level2.geojson, the bundled six-country subset of the
Eurostat GISCO NUTS 2021 level-2 regions (1:3 million, EPSG:4326), and
combines it with the Dutch, Belgian, Luxembourg, Danish, German and Polish
metadata defined below.  The output is deterministic: running this script
rewrites examples/demo/map.scm with the same bytes.

Only the Python standard library is needed.  See docs/contributing.org for
the rebuild recipe and the data source.
"""
import json
import math
from collections import OrderedDict
from pathlib import Path

TOOLS_DIR = Path(__file__).resolve().parent
NUTS_PATH = TOOLS_DIR / "nuts2-2021-level2.geojson"
OUT_PATH = TOOLS_DIR.parent / "examples" / "demo" / "map.scm"

# The 0.7.0 map used raw projection coordinates with x = lon*255*cos(52.15)-107.174,
# y = 13703.745 - lat*255, rounded.  Shift for the wider canvas (3600 x 2880).
DX = -140
DY = 1100
MAP_WIDTH = 3600
MAP_HEIGHT = 2880


# --- Dutch and Belgian metadata carried over from the 0.7.0 map ---

# The 23 Dutch and Belgian provinces keep the order, names, cities and history
# of the 0.7.0 demo so its story and province order stay fixed.  Borders come
# from the NUTS 2021 geometry below, like every other land province.


def nl_be_division(kind, name, inhabitants=None, role=None, local_kind=None, names=None):
    div = {"kind": kind, "name": name}
    if local_kind:
        div["local_kind"] = local_kind
    if inhabitants is not None:
        div["inhabitants"] = inhabitants
    if role:
        div["role"] = role
    if names:
        div["names"] = list(names)
    return div


def nl_be_era(years, country, culture, religion, inhabitants, kind, name, local_kind=None):
    return {
        "from": years[0],
        "to": years[1],
        "country": country,
        "culture": culture,
        "religion": religion,
        "inhabitants": inhabitants,
        "division": nl_be_division(kind, name, local_kind=local_kind),
    }


def nl_be_province(
    key, nuts, name, languages, names, country, culture, religion, inhabitants, divisions, history
):
    return {
        "key": key,
        "nuts": nuts,
        "name": name,
        "kind": "land",
        "own_languages": languages,
        "names": names,
        "country": country,
        "culture": culture,
        "religion": religion,
        "inhabitants": inhabitants,
        "divisions": divisions,
        "history": history,
    }


NL_BE_PROVINCES = [
    nl_be_province(
        "groningen", "NL11", "Groningen", ["nl"],
        [("nl", "Groningen"), ("fy", "Grins"), ("de", "Groningen")],
        "netherlands", "dutch", "secular", 596000,
        [
            nl_be_division(
                "municipality", "Groningen", 241000, "provincial-capital", "gemeente",
                [("nl", "Groningen"), ("fy", "Grins")],
            ),
            nl_be_division("municipality", "Midden-Groningen", 61000, "city", "gemeente"),
            nl_be_division("municipality", "Veendam", 27000, "city", "gemeente"),
            nl_be_division("municipality", "Stadskanaal", 32000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "frisia", "frisian", "germanic-pagan", 3000, "tribe", "Frisii", "tribe",
            ),
            nl_be_era(
                (476, 1499), "frisia", "frisian", "catholic", 12000, "lordship", "Groningen",
                "lordship",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 60000, "province",
                "Stad en Lande", "province",
            ),
        ],
    ),
    nl_be_province(
        "friesland", "NL12", "Friesland", ["fy"],
        [("fy", "Fryslân"), ("nl", "Friesland"), ("de", "Friesland")],
        "netherlands", "frisian", "secular", 660000,
        [
            nl_be_division(
                "municipality", "Leeuwarden", 127000, "provincial-capital", "gemeente",
                [("fy", "Ljouwert")],
            ),
            nl_be_division("municipality", "Súdwest-Fryslân", 89000, "city", "gemeente"),
            nl_be_division("municipality", "Smallingerland", 56000, "city", "gemeente"),
            nl_be_division(
                "municipality", "Heerenveen", 51000, "city", "gemeente", [("fy", "It Hearrenfean")],
            ),
        ],
        [
            nl_be_era(
                (-57, 475), "frisia", "frisian", "germanic-pagan", 3000, "tribe", "Frisii", "tribe",
            ),
            nl_be_era(
                (476, 1499), "frisia", "frisian", "catholic", 13000, "lordship", "Frisian Freedom",
                "lordship",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "frisian", "protestant", 66000, "province",
                "Friesland", "province",
            ),
        ],
    ),
    nl_be_province(
        "drenthe", "NL13", "Drenthe", ["nl"],
        [("nl", "Drenthe"), ("fy", "Drinte"), ("de", "Drenthe")],
        "netherlands", "dutch", "secular", 502000,
        [
            nl_be_division("municipality", "Assen", 69000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Emmen", 107000, "city", "gemeente"),
            nl_be_division("municipality", "Hoogeveen", 56000, "city", "gemeente"),
            nl_be_division("municipality", "Meppel", 35000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "saxonia", "saxon", "germanic-pagan", 3000, "tribe", "Saxons", "tribe",
            ),
            nl_be_era(
                (476, 1499), "drenthe", "dutch", "catholic", 10000, "lordship", "Drenthe",
                "lordship",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 50000, "province", "Drenthe",
                "province",
            ),
        ],
    ),
    nl_be_province(
        "overijssel", "NL21", "Overijssel", ["nl"],
        [("nl", "Overijssel"), ("fy", "Oerisel"), ("de", "Overijssel")],
        "netherlands", "dutch", "secular", 1184000,
        [
            nl_be_division("municipality", "Zwolle", 132000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Enschede", 161000, "city", "gemeente"),
            nl_be_division("municipality", "Hengelo", 81000, "city", "gemeente"),
            nl_be_division("municipality", "Almelo", 74000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "saxonia", "saxon", "germanic-pagan", 6000, "tribe", "Saxons", "tribe",
            ),
            nl_be_era(
                (476, 1499), "oversticht", "dutch", "catholic", 24000, "lordship", "Oversticht",
                "lordship",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 118000, "province",
                "Overijssel", "province",
            ),
        ],
    ),
    nl_be_province(
        "flevoland", "NL23", "Flevoland", ["nl"],
        [("nl", "Flevoland"), ("fy", "Flevolân"), ("de", "Flevoland")],
        "netherlands", "dutch", "secular", 444000,
        [
            nl_be_division("municipality", "Lelystad", 82000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Almere", 222000, "city", "gemeente"),
            nl_be_division("municipality", "Dronten", 42000, "city", "gemeente"),
            nl_be_division("municipality", "Zeewolde", 23000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "frisia", "frisian", "germanic-pagan", 3000, "tribe", "Frisii", "tribe",
            ),
            nl_be_era(
                (476, 1499), "frisia", "frisian", "catholic", 9000, "lordship", "Flevoland",
                "lordship",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 44000, "province",
                "Flevoland", "province",
            ),
        ],
    ),
    nl_be_province(
        "gelderland", "NL22", "Gelderland", ["nl"],
        [("nl", "Gelderland"), ("fy", "Gelderlân"), ("de", "Geldern")],
        "netherlands", "dutch", "secular", 2134000,
        [
            nl_be_division("municipality", "Arnhem", 167000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Nijmegen", 187000, "city", "gemeente"),
            nl_be_division("municipality", "Apeldoorn", 166000, "city", "gemeente"),
            nl_be_division("municipality", "Ede", 122000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 11000, "civitas", "Civitas Batavorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_gelderland", "dutch", "catholic", 43000, "duchy",
                "Duchy of Gelderland", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 213000, "province",
                "Gelderland", "province",
            ),
        ],
    ),
    nl_be_province(
        "utrecht", "NL31", "Utrecht", ["nl"],
        [("nl", "Utrecht"), ("fy", "Utert"), ("de", "Utrecht")],
        "netherlands", "dutch", "secular", 1388000,
        [
            nl_be_division("municipality", "Utrecht", 374000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Amersfoort", 161000, "city", "gemeente"),
            nl_be_division("municipality", "Veenendaal", 69000, "city", "gemeente"),
            nl_be_division("municipality", "Zeist", 66000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 7000, "civitas", "Civitas Batavorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "prince_bishopric_of_utrecht", "dutch", "catholic", 28000,
                "prince-bishopric", "Prince-Bishopric of Utrecht", "prince-bishopric",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 139000, "province",
                "Utrecht", "province",
            ),
        ],
    ),
    nl_be_province(
        "noord_holland", "NL32", "North Holland", ["nl"],
        [("nl", "Noord-Holland"), ("fy", "Noard-Holland"), ("de", "Nordholland")],
        "netherlands", "dutch", "secular", 2976000,
        [
            nl_be_division("municipality", "Haarlem", 167000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Amsterdam", 922000, "national-capital", "gemeente"),
            nl_be_division("municipality", "Zaanstad", 158000, "city", "gemeente"),
            nl_be_division("municipality", "Haarlemmermeer", 162000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "frisia", "frisian", "germanic-pagan", 15000, "tribe", "Frisii",
                "tribe",
            ),
            nl_be_era(
                (476, 1499), "county_of_holland", "dutch", "catholic", 60000, "county",
                "County of Holland", "county",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 298000, "province",
                "Holland", "province",
            ),
        ],
    ),
    nl_be_province(
        "zuid_holland", "NL33", "South Holland", ["nl"],
        [("nl", "Zuid-Holland"), ("fy", "Súd-Holland"), ("de", "Südholland")],
        "netherlands", "dutch", "secular", 3805000,
        [
            nl_be_division(
                "municipality", "Den Haag", 566000, "seat-of-government", "gemeente",
                [("en", "The Hague"), ("fr", "La Haye"), ("de", "Den Haag")],
            ),
            nl_be_division("municipality", "Rotterdam", 672000, "city", "gemeente"),
            nl_be_division("municipality", "Leiden", 130000, "city", "gemeente"),
            nl_be_division("municipality", "Dordrecht", 122000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 19000, "civitas", "Civitas Batavorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "county_of_holland", "dutch", "catholic", 76000, "county",
                "County of Holland", "county",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 380000, "province",
                "Holland", "province",
            ),
        ],
    ),
    nl_be_province(
        "zeeland", "NL34", "Zeeland", ["nl"],
        [("nl", "Zeeland"), ("fy", "Seelân"), ("de", "Seeland")],
        "netherlands", "dutch", "secular", 391000,
        [
            nl_be_division("municipality", "Middelburg", 50000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Vlissingen", 45000, "city", "gemeente"),
            nl_be_division("municipality", "Goes", 39000, "city", "gemeente"),
            nl_be_division("municipality", "Terneuzen", 55000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 3000, "civitas", "Civitas Menapiorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "county_of_zeeland", "dutch", "catholic", 8000, "county",
                "County of Zeeland", "county",
            ),
            nl_be_era(
                (1500, 1829), "dutch_republic", "dutch", "protestant", 39000, "province", "Zeeland",
                "province",
            ),
        ],
    ),
    nl_be_province(
        "noord_brabant", "NL41", "North Brabant", ["nl"],
        [("nl", "Noord-Brabant"), ("fy", "Noard-Brabân"), ("de", "Nordbrabant")],
        "netherlands", "dutch", "secular", 2626000,
        [
            nl_be_division(
                "municipality", "'s-Hertogenbosch", 161000, "provincial-capital", "gemeente",
            ),
            nl_be_division("municipality", "Eindhoven", 247000, "city", "gemeente"),
            nl_be_division("municipality", "Tilburg", 228000, "city", "gemeente"),
            nl_be_division("municipality", "Breda", 188000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 13000, "civitas", "Civitas Tungrorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_brabant", "dutch", "catholic", 53000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "spanish_netherlands", "dutch", "catholic", 263000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
        ],
    ),
    nl_be_province(
        "limburg", "NL42", "Limburg", ["nl"],
        [("nl", "Limburg"), ("de", "Limburg")],
        "netherlands", "dutch", "secular", 1128000,
        [
            nl_be_division("municipality", "Maastricht", 121000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Venlo", 103000, "city", "gemeente"),
            nl_be_division("municipality", "Sittard-Geleen", 91000, "city", "gemeente"),
            nl_be_division("municipality", "Heerlen", 86000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 6000, "civitas", "Civitas Tungrorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_limburg", "dutch", "catholic", 23000, "duchy",
                "Duchy of Limburg", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "spanish_netherlands", "dutch", "catholic", 113000, "duchy",
                "Duchy of Limburg", "duchy",
            ),
        ],
    ),
    nl_be_province(
        "antwerpen", "BE21", "Antwerp", ["nl"],
        [("nl", "Antwerpen"), ("fr", "Anvers"), ("de", "Antwerpen")],
        "belgium", "belgian", "secular", 1926000,
        [
            nl_be_division(
                "municipality", "Antwerpen", 530000, "provincial-capital", "gemeente",
                [("fr", "Anvers"), ("en", "Antwerp"), ("de", "Antwerpen")],
            ),
            nl_be_division(
                "municipality", "Mechelen", 88000, "city", "gemeente", [("fr", "Malines")],
            ),
            nl_be_division("municipality", "Turnhout", 46000, "city", "gemeente"),
            nl_be_division("municipality", "Brasschaat", 38000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 10000, "civitas", "Civitas Nerviorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_brabant", "flemish", "catholic", 39000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "flemish", "catholic", 193000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
        ],
    ),
    nl_be_province(
        "limburg_be", "BE22", "Limburg", ["nl"],
        [("nl", "Limburg"), ("fr", "Limbourg"), ("de", "Limburg")],
        "belgium", "belgian", "secular", 897000,
        [
            nl_be_division("municipality", "Hasselt", 80000, "provincial-capital", "gemeente"),
            nl_be_division("municipality", "Genk", 66000, "city", "gemeente"),
            nl_be_division(
                "municipality", "Sint-Truiden", 41000, "city", "gemeente", [("fr", "Saint-Trond")],
            ),
            nl_be_division("municipality", "Lommel", 35000, "city", "gemeente"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 4000, "civitas", "Civitas Tungrorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_limburg", "flemish", "catholic", 18000, "duchy",
                "Duchy of Limburg", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "flemish", "catholic", 90000, "duchy",
                "Duchy of Limburg", "duchy",
            ),
        ],
    ),
    nl_be_province(
        "oost_vlaanderen", "BE23", "East Flanders", ["nl"],
        [("nl", "Oost-Vlaanderen"), ("fr", "Flandre-Orientale"), ("de", "Ostflandern")],
        "belgium", "belgian", "secular", 1572000,
        [
            nl_be_division(
                "municipality", "Gent", 268000, "provincial-capital", "gemeente",
                [("fr", "Gand"), ("en", "Ghent")],
            ),
            nl_be_division("municipality", "Aalst", 88000, "city", "gemeente", [("fr", "Alost")]),
            nl_be_division(
                "municipality", "Sint-Niklaas", 80000, "city", "gemeente",
                [("fr", "Saint-Nicolas")],
            ),
            nl_be_division(
                "municipality", "Dendermonde", 46000, "city", "gemeente", [("fr", "Termonde")],
            ),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 8000, "civitas", "Civitas Menapiorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "county_of_flanders", "flemish", "catholic", 31000, "county",
                "County of Flanders", "county",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "flemish", "catholic", 157000, "county",
                "County of Flanders", "county",
            ),
        ],
    ),
    nl_be_province(
        "vlaams_brabant", "BE24", "Flemish Brabant", ["nl"],
        [("nl", "Vlaams-Brabant"), ("fr", "Brabant flamand"), ("de", "Flämisch-Brabant")],
        "belgium", "belgian", "secular", 1196000,
        [
            nl_be_division(
                "municipality", "Leuven", 102000, "provincial-capital", "gemeente",
                [("fr", "Louvain"), ("en", "Louvain")],
            ),
            nl_be_division(
                "municipality", "Vilvoorde", 46000, "city", "gemeente", [("fr", "Vilvorde")],
            ),
            nl_be_division("municipality", "Halle", 41000, "city", "gemeente", [("fr", "Hal")]),
            nl_be_division(
                "municipality", "Aarschot", 30000, "city", "gemeente", [("fr", "Aarschot")],
            ),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 6000, "civitas", "Civitas Nerviorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_brabant", "flemish", "catholic", 24000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "flemish", "catholic", 120000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
        ],
    ),
    nl_be_province(
        "west_vlaanderen", "BE25", "West Flanders", ["nl"],
        [("nl", "West-Vlaanderen"), ("fr", "Flandre-Occidentale"), ("de", "Westflandern")],
        "belgium", "belgian", "secular", 1226000,
        [
            nl_be_division(
                "municipality", "Brugge", 118000, "provincial-capital", "gemeente",
                [("fr", "Bruges"), ("en", "Bruges")],
            ),
            nl_be_division(
                "municipality", "Kortrijk", 78000, "city", "gemeente", [("fr", "Courtrai")],
            ),
            nl_be_division(
                "municipality", "Oostende", 72000, "city", "gemeente", [("fr", "Ostende")],
            ),
            nl_be_division(
                "municipality", "Roeselare", 64000, "city", "gemeente", [("fr", "Roulers")],
            ),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 6000, "civitas", "Civitas Menapiorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "county_of_flanders", "flemish", "catholic", 25000, "county",
                "County of Flanders", "county",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "flemish", "catholic", 123000, "county",
                "County of Flanders", "county",
            ),
        ],
    ),
    nl_be_province(
        "brabant_wallon", "BE31", "Walloon Brabant", ["fr"],
        [("fr", "Brabant wallon"), ("nl", "Waals-Brabant"), ("de", "Wallonisch-Brabant")],
        "belgium", "belgian", "secular", 414000,
        [
            nl_be_division("municipality", "Wavre", 35000, "provincial-capital", "commune"),
            nl_be_division("municipality", "Ottignies-Louvain-la-Neuve", 31000, "city", "commune"),
            nl_be_division("municipality", "Braine-l'Alleud", 40000, "city", "commune"),
            nl_be_division("municipality", "Nivelles", 29000, "city", "commune", [("nl", "Nijvel")]),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 3000, "civitas", "Civitas Nerviorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_brabant", "walloon", "catholic", 8000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "walloon", "catholic", 41000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
        ],
    ),
    nl_be_province(
        "hainaut", "BE32", "Hainaut", ["fr"],
        [("fr", "Hainaut"), ("nl", "Henegouwen"), ("de", "Hennegau")],
        "belgium", "belgian", "secular", 1360000,
        [
            nl_be_division(
                "municipality", "Mons", 96000, "provincial-capital", "commune", [("nl", "Bergen")],
            ),
            nl_be_division("municipality", "Charleroi", 202000, "city", "commune"),
            nl_be_division("municipality", "Tournai", 69000, "city", "commune", [("nl", "Doornik")]),
            nl_be_division("municipality", "La Louvière", 81000, "city", "commune"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 7000, "civitas", "Civitas Nerviorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "county_of_hainaut", "walloon", "catholic", 27000, "county",
                "County of Hainaut", "county",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "walloon", "catholic", 136000, "county",
                "County of Hainaut", "county",
            ),
        ],
    ),
    nl_be_province(
        "liege", "BE33", "Liège", ["fr"],
        [("fr", "Liège"), ("nl", "Luik"), ("de", "Lüttich")],
        "belgium", "belgian", "secular", 1119000,
        [
            nl_be_division(
                "municipality", "Liège", 195000, "provincial-capital", "commune",
                [("nl", "Luik"), ("de", "Lüttich")],
            ),
            nl_be_division("municipality", "Verviers", 55000, "city", "commune"),
            nl_be_division("municipality", "Seraing", 63000, "city", "commune"),
            nl_be_division("municipality", "Herstal", 40000, "city", "commune"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 6000, "civitas", "Civitas Tungrorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "prince_bishopric_of_liege", "walloon", "catholic", 22000,
                "prince-bishopric", "Prince-Bishopric of Liège", "prince-bishopric",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "walloon", "catholic", 112000,
                "prince-bishopric", "Prince-Bishopric of Liège", "prince-bishopric",
            ),
        ],
    ),
    nl_be_province(
        "luxembourg_be", "BE34", "Luxembourg", ["fr"],
        [("fr", "Luxembourg"), ("nl", "Luxemburg"), ("de", "Luxemburg")],
        "belgium", "belgian", "secular", 297000,
        [
            nl_be_division(
                "municipality", "Arlon", 30000, "provincial-capital", "commune",
                [("nl", "Aarlen"), ("de", "Arel")],
            ),
            nl_be_division(
                "municipality", "Bastogne", 17000, "city", "commune", [("nl", "Bastenaken")],
            ),
            nl_be_division("municipality", "Marche-en-Famenne", 18000, "city", "commune"),
            nl_be_division("municipality", "Libramont-Chevigny", 11000, "city", "commune"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 3000, "civitas", "Civitas Treverorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_luxembourg", "luxembourgish", "catholic", 6000, "duchy",
                "Duchy of Luxembourg", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "luxembourgish", "catholic", 30000, "duchy",
                "Duchy of Luxembourg", "duchy",
            ),
        ],
    ),
    nl_be_province(
        "namur", "BE35", "Namur", ["fr"],
        [("fr", "Namur"), ("nl", "Namen"), ("de", "Namur")],
        "belgium", "belgian", "secular", 503000,
        [
            nl_be_division(
                "municipality", "Namur", 112000, "provincial-capital", "commune", [("nl", "Namen")],
            ),
            nl_be_division("municipality", "Dinant", 13000, "city", "commune"),
            nl_be_division("municipality", "Sambreville", 28000, "city", "commune"),
            nl_be_division("municipality", "Gembloux", 25000, "city", "commune"),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 3000, "civitas", "Civitas Tungrorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "county_of_namur", "walloon", "catholic", 10000, "county",
                "County of Namur", "county",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "walloon", "catholic", 50000, "county",
                "County of Namur", "county",
            ),
        ],
    ),
    nl_be_province(
        "brussels", "BE10", "Brussels-Capital Region", ["nl", "fr"],
        [
            ("nl", "Brussels Hoofdstedelijk Gewest"),
            ("fr", "Région de Bruxelles-Capitale"),
            ("de", "Region Brüssel-Hauptstadt"),
        ],
        "belgium", "belgian", "secular", 1270000,
        [
            nl_be_division(
                "municipality", "City of Brussels", 196000, "national-capital", "gemeente/commune",
                [("fr", "Ville de Bruxelles"), ("nl", "Stad Brussel")],
            ),
            nl_be_division(
                "municipality", "Schaerbeek", 132000, "city", "gemeente/commune",
                [("nl", "Schaarbeek")],
            ),
            nl_be_division("municipality", "Anderlecht", 123000, "city", "gemeente/commune"),
            nl_be_division(
                "municipality", "Ixelles", 87000, "city", "gemeente/commune", [("nl", "Elsene")],
            ),
        ],
        [
            nl_be_era(
                (-57, 475), "rome", "latin", "roman-pagan", 6000, "civitas", "Civitas Nerviorum",
                "civitas",
            ),
            nl_be_era(
                (476, 1499), "duchy_of_brabant", "flemish", "catholic", 25000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
            nl_be_era(
                (1500, 1829), "habsburg_netherlands", "flemish", "catholic", 127000, "duchy",
                "Duchy of Brabant", "duchy",
            ),
        ],
    ),
]


# --- projection and geometry ---
def project(lon, lat):
    x = lon * 255 * math.cos(math.radians(52.15)) - 107.174
    y = 13703.745 - lat * 255
    return (round(x) + DX, round(y) + DY)


def ring_area2(pts):
    area = 0
    for i in range(len(pts)):
        x0, y0 = pts[i]
        x1, y1 = pts[(i + 1) % len(pts)]
        area += x0 * y1 - x1 * y0
    return area


def clean_ring(coords):
    pts = []
    for lon, lat in coords:
        q = project(lon, lat)
        if not pts or pts[-1] != q:
            pts.append(q)
    if len(pts) > 1 and pts[0] == pts[-1]:
        pts.pop()
    # Drop consecutive duplicates again after removing the closing point.
    dedup = []
    for q in pts:
        if not dedup or dedup[-1] != q:
            dedup.append(q)
    if len(dedup) > 1 and dedup[0] == dedup[-1]:
        dedup.pop()
    if len(dedup) < 3 or ring_area2(dedup) == 0:
        return None
    return dedup


def feature_geometry(feature):
    g = feature["geometry"]
    polys = [g["coordinates"]] if g["type"] == "Polygon" else g["coordinates"]
    polygons = []
    holes = []
    for poly in polys:
        outer = clean_ring(poly[0])
        if outer is None:
            continue
        clean_holes = []
        for ring in poly[1:]:
            h = clean_ring(ring)
            if h is not None:
                clean_holes.append(h)
        polygons.append(outer)
        holes.extend(clean_holes)
    return polygons, holes


# --- city and province data for the new countries ---
def C(name, pop, role="city", names=None, kind="municipality", local_kind="stadt"):
    return {
        "name": name,
        "inhabitants": pop,
        "role": role,
        "names": list(names.items()) if names else [],
        "kind": kind,
        "local_kind": local_kind,
    }


DE_PROVINCES = OrderedDict(
    [
        # NUTS: (key, en, de, nl, fr, da, population)
        ("DE94", ("weser_ems", "Weser-Ems", "Weser-Ems", "Weser-Ems", "Weser-Ems", "Weser-Ems", 2750000)),
        ("DEF0", ("schleswig_holstein", "Schleswig-Holstein", "Schleswig-Holstein", "Sleeswijk-Holstein", "Schleswig-Holstein", "Slesvig-Holsten", 2930000)),
        ("DE60", ("hamburg", "Hamburg", "Hamburg", "Hamburg", "Hambourg", "Hamburg", 1900000)),
        ("DE93", ("lueneburg", "Lüneburg", "Lüneburg", "Lüneburg", "Lunebourg", "Lüneburg", 1740000)),
        ("DE92", ("hanover", "Hanover", "Hannover", "Hannover", "Hanovre", "Hannover", 2170000)),
        ("DE91", ("brunswick", "Brunswick", "Braunschweig", "Brunswijk", "Brunswick", "Braunschweig", 1600000)),
        ("DE50", ("bremen", "Bremen", "Bremen", "Bremen", "Brême", "Bremen", 685000)),
        ("DE80", ("mecklenburg_vorpommern", "Mecklenburg-Western Pomerania", "Mecklenburg-Vorpommern", "Mecklenburg-Voor-Pommeren", "Mecklembourg-Poméranie-Occidentale", "Mecklenburg-Vorpommern", 1610000)),
        ("DE40", ("brandenburg", "Brandenburg", "Brandenburg", "Brandenburg", "Brandebourg", "Brandenburg", 2570000)),
        ("DE30", ("berlin", "Berlin", "Berlin", "Berlijn", "Berlin", "Berlin", 3870000)),
        ("DEE0", ("saxony_anhalt", "Saxony-Anhalt", "Sachsen-Anhalt", "Saksen-Anhalt", "Saxe-Anhalt", "Sachsen-Anhalt", 2180000)),
        ("DED5", ("leipzig", "Leipzig", "Leipzig", "Leipzig", "Leipzig", "Leipzig", 1070000)),
        ("DED2", ("dresden", "Dresden", "Dresden", "Dresden", "Dresde", "Dresden", 1600000)),
        ("DED4", ("chemnitz", "Chemnitz", "Chemnitz", "Chemnitz", "Chemnitz", "Chemnitz", 1090000)),
        ("DEG0", ("thuringia", "Thuringia", "Thüringen", "Thüringen", "Thuringe", "Thüringen", 2120000)),
        ("DEA1", ("duesseldorf", "Düsseldorf", "Düsseldorf", "Düsseldorf", "Düsseldorf", "Düsseldorf", 5220000)),
        ("DEA2", ("cologne", "Cologne", "Köln", "Keulen", "Cologne", "Köln", 4530000)),
        ("DEA5", ("arnsberg", "Arnsberg", "Arnsberg", "Arnsberg", "Arnsberg", "Arnsberg", 3590000)),
        ("DEA3", ("muenster", "Münster", "Münster", "Münster", "Münster", "Münster", 2630000)),
        ("DEA4", ("detmold", "Detmold", "Detmold", "Detmold", "Detmold", "Detmold", 2070000)),
        ("DE73", ("kassel", "Kassel", "Kassel", "Kassel", "Cassel", "Kassel", 1220000)),
        ("DE72", ("giessen", "Giessen", "Gießen", "Gießen", "Giessen", "Gießen", 1050000)),
        ("DE71", ("darmstadt", "Darmstadt", "Darmstadt", "Darmstadt", "Darmstadt", "Darmstadt", 4050000)),
        ("DEB3", ("rhenish_hesse_palatinate", "Rhenish Hesse-Palatinate", "Rheinhessen-Pfalz", "Rijn-Hessen-Palts", "Hesse rhénane-Palatinat", "Rhin-Hessen-Pfalz", 2070000)),
        ("DEB1", ("koblenz", "Koblenz", "Koblenz", "Koblenz", "Coblence", "Koblenz", 1530000)),
        ("DEB2", ("trier", "Trier", "Trier", "Trier", "Trèves", "Trier", 550000)),
        ("DEC0", ("saarland", "Saarland", "Saarland", "Saarland", "Sarre", "Saarland", 990000)),
        ("DE12", ("karlsruhe", "Karlsruhe", "Karlsruhe", "Karlsruhe", "Karlsruhe", "Karlsruhe", 2806000)),
        ("DE11", ("stuttgart", "Stuttgart", "Stuttgart", "Stuttgart", "Stuttgart", "Stuttgart", 4159000)),
        ("DE13", ("freiburg", "Freiburg", "Freiburg", "Freiburg", "Fribourg-en-Brisgau", "Freiburg", 2264000)),
        ("DE14", ("tuebingen", "Tübingen", "Tübingen", "Tübingen", "Tubingue", "Tübingen", 1854000)),
        ("DE27", ("swabia", "Swabia", "Schwaben", "Zwaben", "Souabe", "Schwaben", 1910000)),
        ("DE25", ("middle_franconia", "Middle Franconia", "Mittelfranken", "Midden-Franken", "Moyenne-Franconie", "Mellemfranken", 1780000)),
        ("DE26", ("lower_franconia", "Lower Franconia", "Unterfranken", "Neder-Franken", "Basse-Franconie", "Nedre Franken", 1320000)),
        ("DE24", ("upper_franconia", "Upper Franconia", "Oberfranken", "Opper-Franken", "Haute-Franconie", "Øvre Franken", 1060000)),
        ("DE23", ("upper_palatinate", "Upper Palatinate", "Oberpfalz", "Opper-Palts", "Haut-Palatinat", "Øvre Pfalz", 1120000)),
        ("DE22", ("lower_bavaria", "Lower Bavaria", "Niederbayern", "Neder-Beieren", "Basse-Bavière", "Nedre Bayern", 1240000)),
        ("DE21", ("upper_bavaria", "Upper Bavaria", "Oberbayern", "Opper-Beieren", "Haute-Bavière", "Øvre Bayern", 4720000)),
    ]
)

DE_CITIES = {
    "DE94": [
        C("Oldenburg", 171000, "regional-capital"),
        C("Osnabrück", 165000),
        C("Emden", 51000),
        C("Wilhelmshaven", 76000),
    ],
    "DEF0": [
        C("Kiel", 250000, "state-capital"),
        C("Lübeck", 216000),
        C("Flensburg", 90000, names={"da": "Flensborg"}),
        C("Neumünster", 80000),
    ],
    "DE60": [
        C("Hamburg", 1900000, "state-capital"),
        C("Altona", 280000, kind="borough", local_kind="bezirk"),
        C("Harburg", 170000, kind="borough", local_kind="bezirk"),
        C("Bergedorf", 130000, kind="borough", local_kind="bezirk"),
    ],
    "DE93": [
        C("Lüneburg", 77000, "regional-capital"),
        C("Celle", 70000),
        C("Stade", 48000),
        C("Buxtehude", 41000),
    ],
    "DE92": [
        C("Hannover", 538000, "state-capital", names={"en": "Hanover", "fr": "Hanovre"}),
        C("Garbsen", 62000),
        C("Laatzen", 42000),
        C("Lehrte", 45000),
    ],
    "DE91": [
        C("Braunschweig", 251000, "regional-capital", names={"en": "Brunswick", "fr": "Brunswick", "nl": "Brunswijk"}),
        C("Wolfsburg", 125000),
        C("Salzgitter", 104000),
        C("Wolfenbüttel", 52000),
    ],
    "DE50": [
        C("Bremen", 570000, "state-capital"),
        C("Bremerhaven", 114000),
        C("Vegesack", 35000, kind="borough", local_kind="bezirk"),
        C("Blumenthal", 38000, kind="borough", local_kind="bezirk"),
    ],
    "DE80": [
        C("Schwerin", 96000, "state-capital"),
        C("Rostock", 209000),
        C("Stralsund", 59000),
        C("Greifswald", 60000),
    ],
    "DE40": [
        C("Potsdam", 185000, "state-capital"),
        C("Cottbus", 98000),
        C("Brandenburg an der Havel", 73000),
        C("Frankfurt (Oder)", 58000),
    ],
    "DE30": [
        C("Berlin", 3870000, "national-capital"),
        C("Spandau", 250000, kind="borough", local_kind="bezirk"),
        C("Neukölln", 330000, kind="borough", local_kind="bezirk"),
        C("Köpenick", 68000, kind="borough", local_kind="bezirk"),
    ],
    "DEE0": [
        C("Magdeburg", 240000, "state-capital"),
        C("Halle (Saale)", 240000),
        C("Dessau-Roßlau", 78000),
        C("Stendal", 39000),
    ],
    "DED5": [
        C("Leipzig", 601000, "regional-capital"),
        C("Grimma", 28000),
        C("Delitzsch", 25000),
        C("Wurzen", 16000),
    ],
    "DED2": [
        C("Dresden", 557000, "state-capital", names={"fr": "Dresde"}),
        C("Görlitz", 56000),
        C("Bautzen", 38000),
        C("Meißen", 28000),
    ],
    "DED4": [
        C("Chemnitz", 247000, "regional-capital"),
        C("Zwickau", 87000),
        C("Plauen", 64000),
        C("Freiberg", 40000),
    ],
    "DEG0": [
        C("Erfurt", 215000, "state-capital"),
        C("Jena", 111000),
        C("Gera", 93000),
        C("Weimar", 65000),
    ],
    "DEA1": [
        C("Düsseldorf", 619000, "state-capital"),
        C("Duisburg", 496000),
        C("Wuppertal", 355000),
        C("Mönchengladbach", 261000),
    ],
    "DEA2": [
        C("Köln", 1080000, "regional-capital", names={"en": "Cologne", "fr": "Cologne", "nl": "Keulen"}),
        C("Bonn", 330000),
        C("Aachen", 249000, names={"fr": "Aix-la-Chapelle", "nl": "Aken"}),
        C("Leverkusen", 164000),
    ],
    "DEA5": [
        C("Arnsberg", 74000, "regional-capital"),
        C("Dortmund", 588000),
        C("Essen", 583000),
        C("Bochum", 365000),
    ],
    "DEA3": [
        C("Münster", 317000, "regional-capital"),
        C("Gelsenkirchen", 260000),
        C("Bottrop", 117000),
        C("Bocholt", 71000),
    ],
    "DEA4": [
        C("Detmold", 75000, "regional-capital"),
        C("Bielefeld", 334000),
        C("Paderborn", 152000),
        C("Gütersloh", 102000),
    ],
    "DE73": [
        C("Kassel", 201000, "regional-capital"),
        C("Fulda", 69000),
        C("Bad Hersfeld", 30000),
        C("Korbach", 24000),
    ],
    "DE72": [
        C("Gießen", 91000, "regional-capital"),
        C("Marburg", 77000),
        C("Wetzlar", 54000),
        C("Bad Homburg vor der Höhe", 54000),
    ],
    "DE71": [
        C("Wiesbaden", 278000, "state-capital"),
        C("Darmstadt", 162000, "regional-capital"),
        C("Frankfurt am Main", 755000, names={"nl": "Frankfurt aan de Main"}),
        C("Offenbach am Main", 131000),
    ],
    "DEB3": [
        C("Mainz", 218000, "state-capital", names={"fr": "Mayence"}),
        C("Ludwigshafen am Rhein", 173000),
        C("Kaiserslautern", 100000),
        C("Worms", 85000),
    ],
    "DEB1": [
        C("Koblenz", 115000, "regional-capital", names={"fr": "Coblence"}),
        C("Neuwied", 65000),
        C("Bad Kreuznach", 52000),
        C("Andernach", 30000),
    ],
    "DEB2": [
        C("Trier", 111000, "regional-capital", names={"fr": "Trèves"}),
        C("Idar-Oberstein", 29000),
        C("Wittlich", 20000),
        C("Bitburg", 17000),
    ],
    "DEC0": [
        C("Saarbrücken", 180000, "state-capital"),
        C("Neunkirchen", 46000),
        C("Homburg", 42000),
        C("Saarlouis", 35000),
    ],
    "DE12": [
        C("Karlsruhe", 309000, "regional-capital"),
        C("Pforzheim", 126000),
        C("Baden-Baden", 56000),
        C("Rastatt", 51000),
    ],
    "DE11": [
        C("Stuttgart", 632000, "state-capital"),
        C("Mannheim", 316000),
        C("Heilbronn", 130000),
        C("Ludwigsburg", 95000),
    ],
    "DE13": [
        C("Freiburg im Breisgau", 237000, "regional-capital", names={"en": "Freiburg", "fr": "Fribourg-en-Brisgau"}),
        C("Konstanz", 86000, names={"en": "Constance"}),
        C("Offenburg", 62000),
        C("Lörrach", 51000),
    ],
    "DE14": [
        C("Tübingen", 93000, "regional-capital", names={"fr": "Tubingue"}),
        C("Reutlingen", 118000),
        C("Ulm", 128000),
        C("Albstadt", 45000),
    ],
    "DE27": [
        C("Augsburg", 302000, "regional-capital"),
        C("Kempten (Allgäu)", 71000),
        C("Memmingen", 46000),
        C("Kaufbeuren", 45000),
    ],
    "DE25": [
        C("Ansbach", 42000, "regional-capital"),
        C("Nürnberg", 524000, names={"en": "Nuremberg", "fr": "Nuremberg", "nl": "Neurenberg"}),
        C("Fürth", 132000),
        C("Erlangen", 117000),
    ],
    "DE26": [
        C("Würzburg", 128000, "regional-capital"),
        C("Aschaffenburg", 73000),
        C("Schweinfurt", 56000),
        C("Kitzingen", 23000),
    ],
    "DE24": [
        C("Bayreuth", 75000, "regional-capital"),
        C("Bamberg", 78000),
        C("Hof", 46000),
        C("Coburg", 42000),
    ],
    "DE23": [
        C("Regensburg", 158000, "regional-capital"),
        C("Amberg", 43000),
        C("Weiden in der Oberpfalz", 44000),
        C("Schwandorf", 30000),
    ],
    "DE22": [
        C("Landshut", 75000, "regional-capital"),
        C("Passau", 54000),
        C("Straubing", 49000),
        C("Deggendorf", 38000),
    ],
    "DE21": [
        C("München", 1490000, "state-capital", names={"en": "Munich", "fr": "Munich"}),
        C("Ingolstadt", 139000),
        C("Rosenheim", 65000),
        C("Freising", 49000),
    ],
}

DK_PROVINCES = OrderedDict(
    [
        ("DK01", ("hovedstaden", "Capital Region of Denmark", "Region Hovedstaden", "Region Hauptstadt", "Hoofdstadregio", "Région de la capitale", 1870000)),
        ("DK02", ("sjaelland", "Region Zealand", "Region Sjælland", "Region Seeland", "Regio Seeland", "Région de Zélande", 840000)),
        ("DK03", ("syddanmark", "Region of Southern Denmark", "Region Syddanmark", "Region Süddänemark", "Regio Zuid-Denemarken", "Région du Danemark du Sud", 1230000)),
        ("DK04", ("midtjylland", "Central Denmark Region", "Region Midtjylland", "Region Mitteljütland", "Regio Midden-Jutland", "Région du Danemark central", 1330000)),
        ("DK05", ("nordjylland", "North Denmark Region", "Region Nordjylland", "Region Nordjütland", "Regio Noord-Jutland", "Région du Danemark du Nord", 590000)),
    ]
)

DK_CITIES = {
    "DK01": [
        C("København", 654000, "national-capital", kind="municipality", local_kind="kommune", names={"en": "Copenhagen", "de": "Kopenhagen", "fr": "Copenhague", "nl": "Kopenhagen"}),
        C("Frederiksberg", 105000, kind="municipality", local_kind="kommune"),
        C("Gentofte", 75000, kind="municipality", local_kind="kommune"),
        C("Helsingør", 47000, kind="municipality", local_kind="kommune", names={"en": "Elsinore"}),
    ],
    "DK02": [
        C("Sorø", 8000, "regional-capital", kind="municipality", local_kind="kommune"),
        C("Roskilde", 52000, kind="municipality", local_kind="kommune"),
        C("Næstved", 45000, kind="municipality", local_kind="kommune"),
        C("Holbæk", 30000, kind="municipality", local_kind="kommune"),
    ],
    "DK03": [
        C("Vejle", 60000, "regional-capital", kind="municipality", local_kind="kommune"),
        C("Odense", 181000, kind="municipality", local_kind="kommune"),
        C("Esbjerg", 72000, kind="municipality", local_kind="kommune"),
        C("Kolding", 63000, kind="municipality", local_kind="kommune"),
    ],
    "DK04": [
        C("Viborg", 42000, "regional-capital", kind="municipality", local_kind="kommune"),
        C("Aarhus", 286000, kind="municipality", local_kind="kommune"),
        C("Herning", 51000, kind="municipality", local_kind="kommune"),
        C("Randers", 63000, kind="municipality", local_kind="kommune"),
    ],
    "DK05": [
        C("Aalborg", 145000, "regional-capital", kind="municipality", local_kind="kommune"),
        C("Hjørring", 25000, kind="municipality", local_kind="kommune"),
        C("Frederikshavn", 23000, kind="municipality", local_kind="kommune"),
        C("Thisted", 13000, kind="municipality", local_kind="kommune"),
    ],
}

LU_PROVINCE = ("luxembourg", "Luxembourg", "Lëtzebuerg", "Luxembourg", "Luxemburg", "Luxemburg", "Luxembourg", 660000)
LU_CITIES = [
    C("Luxembourg", 128000, "national-capital", kind="municipality", local_kind="commune", names={"lb": "Lëtzebuerg", "de": "Luxemburg"}),
    C("Esch-sur-Alzette", 36000, kind="municipality", local_kind="commune"),
    C("Differdange", 29000, kind="municipality", local_kind="commune"),
    C("Dudelange", 21000, kind="municipality", local_kind="commune"),
]

# State-level history for German NUTS2 regions.
DE_STATE = {
    "DE11": "BW", "DE12": "BW", "DE13": "BW", "DE14": "BW",
    "DE21": "BY", "DE22": "BY", "DE23": "BY", "DE24": "BY",
    "DE25": "BY", "DE26": "BY", "DE27": "BY",
    "DE30": "BE", "DE40": "BB", "DE50": "HB", "DE60": "HH",
    "DE71": "HE", "DE72": "HE", "DE73": "HE",
    "DE80": "MV",
    "DE91": "NI", "DE92": "NI", "DE93": "NI", "DE94": "NI",
    "DEA1": "NW", "DEA2": "NW", "DEA3": "NW", "DEA4": "NW", "DEA5": "NW",
    "DEB1": "RP", "DEB2": "RP", "DEB3": "RP",
    "DEC0": "SL",
    "DED2": "SN", "DED4": "SN", "DED5": "SN",
    "DEE0": "ST", "DEF0": "SH", "DEG0": "TH",
}

ROMAN = {
    "BW": True, "BY": True, "HE": True, "NW": True, "RP": True, "SL": True,
    "BE": False, "BB": False, "HB": False, "HH": False, "MV": False,
    "NI": False, "SN": False, "ST": False, "SH": False, "TH": False,
}
# Per-region exceptions: most of Westphalia (Münster/Detmold) was outside Rome.
ROMAN["DEA3"] = False
ROMAN["DEA4"] = False

TRIBE = {
    "BE": "Semnones", "BB": "Polabian Slavs", "HB": "Saxons", "HH": "Saxons",
    "MV": "Polabian Slavs", "NI": "Saxons", "SN": "Sorbs", "ST": "Polabian Slavs",
    "SH": "Angles", "TH": "Thuringians",
    "DEA3": "Saxons", "DEA4": "Saxons",
}

ROMAN_NAMES = {
    "DE11": "Civitas Sumelocennae", "DE12": "Civitas Lopoduni",
    "DE13": "Civitas Taroduni", "DE14": "Civitas Arae Flaviae",
    "DE21": "Civitas Baiuvariorum", "DE22": "Civitas Batavis",
    "DE23": "Civitas Castra Regina", "DE24": "Civitas Franconiae",
    "DE25": "Civitas Norica", "DE26": "Civitas Herbipolensis",
    "DE27": "Civitas Augusta Vindelicorum", "DE71": "Civitas Mattiacorum",
    "DE72": "Civitas Chatti", "DE73": "Civitas Chatti",
    "DEA1": "Civitas Germaniae Inferioris", "DEA2": "Colonia Claudia Ara Agrippinensium",
    "DEA5": "Civitas Germaniae Inferioris", "DEB1": "Civitas Confluentes",
    "DEB2": "Augusta Treverorum", "DEB3": "Mogontiacum",
    "DEC0": "Civitas Saravica",
}

HISTORY_BY_STATE = {
    "BW": {
        "medieval": ("duchy_of_wurttemberg", "Duchy of Württemberg", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("duchy_of_wurttemberg", "Duchy of Württemberg", "duchy", "herzogtum", "protestant", "german"),
    },
    "BY": {
        "medieval": ("duchy_of_bavaria", "Duchy of Bavaria", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("electorate_of_bavaria", "Electorate of Bavaria", "electorate", "kurfuerstentum", "catholic", "german"),
    },
    "BE": {
        "medieval": ("margraviate_of_brandenburg", "Margraviate of Brandenburg", "margraviate", "markgrafschaft", "catholic", "germanic"),
        "early": ("kingdom_of_prussia", "Kingdom of Prussia", "kingdom", "koenigreich", "protestant", "german"),
    },
    "BB": {
        "medieval": ("margraviate_of_brandenburg", "Margraviate of Brandenburg", "margraviate", "markgrafschaft", "catholic", "germanic"),
        "early": ("kingdom_of_prussia", "Kingdom of Prussia", "kingdom", "koenigreich", "protestant", "german"),
    },
    "HB": {
        "medieval": ("holy_roman_empire", "Free Imperial City of Bremen", "free_city", "reichsstadt", "catholic", "germanic"),
        "early": ("holy_roman_empire", "Free Imperial City of Bremen", "free_city", "reichsstadt", "protestant", "german"),
    },
    "HH": {
        "medieval": ("holy_roman_empire", "Free Imperial City of Hamburg", "free_city", "reichsstadt", "catholic", "germanic"),
        "early": ("holy_roman_empire", "Free Imperial City of Hamburg", "free_city", "reichsstadt", "protestant", "german"),
    },
    "HE": {
        "medieval": ("landgraviate_of_hesse", "Landgraviate of Hesse", "landgraviate", "landgrafschaft", "catholic", "germanic"),
        "early": ("landgraviate_of_hesse", "Landgraviate of Hesse", "landgraviate", "landgrafschaft", "protestant", "german"),
    },
    "MV": {
        "medieval": ("duchy_of_mecklenburg", "Duchy of Mecklenburg", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("duchy_of_mecklenburg", "Duchy of Mecklenburg", "duchy", "herzogtum", "protestant", "german"),
    },
    "NI": {
        "medieval": ("duchy_of_brunswick_luneburg", "Duchy of Brunswick-Lüneburg", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("electorate_of_hanover", "Electorate of Hanover", "electorate", "kurfuerstentum", "protestant", "german"),
    },
    "NW": {
        "medieval": ("duchy_of_westphalia", "Duchy of Westphalia", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("kingdom_of_prussia", "Kingdom of Prussia", "kingdom", "koenigreich", "catholic", "german"),
    },
    "RP": {
        "medieval": ("electorate_of_trier", "Electorate of Trier", "electorate", "kurfuerstentum", "catholic", "germanic"),
        "early": ("electorate_of_trier", "Electorate of Trier", "electorate", "kurfuerstentum", "catholic", "german"),
    },
    "SL": {
        "medieval": ("county_of_saarbruecken", "County of Saarbrücken", "county", "grafschaft", "catholic", "germanic"),
        "early": ("county_of_saarbruecken", "County of Saarbrücken", "county", "grafschaft", "catholic", "german"),
    },
    "SN": {
        "medieval": ("electorate_of_saxony", "Electorate of Saxony", "electorate", "kurfuerstentum", "catholic", "germanic"),
        "early": ("electorate_of_saxony", "Electorate of Saxony", "electorate", "kurfuerstentum", "protestant", "german"),
    },
    "ST": {
        "medieval": ("archbishopric_of_magdeburg", "Prince-Archbishopric of Magdeburg", "prince-bishopric", "erzbistum", "catholic", "germanic"),
        "early": ("kingdom_of_prussia", "Kingdom of Prussia", "kingdom", "koenigreich", "protestant", "german"),
    },
    "SH": {
        "medieval": ("duchy_of_schleswig", "Duchy of Schleswig", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("duchy_of_schleswig_holstein", "Duchy of Schleswig-Holstein", "duchy", "herzogtum", "protestant", "german"),
    },
    "TH": {
        "medieval": ("landgraviate_of_thuringia", "Landgraviate of Thuringia", "landgraviate", "landgrafschaft", "catholic", "germanic"),
        "early": ("landgraviate_of_thuringia", "Landgraviate of Thuringia", "landgraviate", "landgrafschaft", "protestant", "german"),
    },
}

# Region-specific refinements for the Rhineland and Palatinate.
HISTORY_BY_REGION = {
    "DEB1": {
        "medieval": ("electorate_of_trier", "Electorate of Trier", "electorate", "kurfuerstentum", "catholic", "germanic"),
        "early": ("electorate_of_trier", "Electorate of Trier", "electorate", "kurfuerstentum", "catholic", "german"),
    },
    "DEB2": {
        "medieval": ("electorate_of_trier", "Electorate of Trier", "electorate", "kurfuerstentum", "catholic", "germanic"),
        "early": ("electorate_of_trier", "Electorate of Trier", "electorate", "kurfuerstentum", "catholic", "german"),
    },
    "DEB3": {
        "medieval": ("electorate_of_the_palatinate", "Electorate of the Palatinate", "electorate", "kurfuerstentum", "catholic", "germanic"),
        "early": ("electorate_of_the_palatinate", "Electorate of the Palatinate", "electorate", "kurfuerstentum", "protestant", "german"),
    },
    "DEA1": {
        "medieval": ("duchy_of_julich_cleves_berg", "Duchy of Jülich-Cleves-Berg", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("duchy_of_julich_cleves_berg", "Duchy of Jülich-Cleves-Berg", "duchy", "herzogtum", "catholic", "german"),
    },
    "DEA2": {
        "medieval": ("electorate_of_cologne", "Electorate of Cologne", "electorate", "kurfuerstentum", "catholic", "germanic"),
        "early": ("electorate_of_cologne", "Electorate of Cologne", "electorate", "kurfuerstentum", "catholic", "german"),
    },
    "DEA5": {
        "medieval": ("electorate_of_cologne", "Electorate of Cologne", "electorate", "kurfuerstentum", "catholic", "germanic"),
        "early": ("kingdom_of_prussia", "Kingdom of Prussia", "kingdom", "koenigreich", "protestant", "german"),
    },
    "DEA3": {
        "medieval": ("prince_bishopric_of_muenster", "Prince-Bishopric of Münster", "prince-bishopric", "hochstift", "catholic", "germanic"),
        "early": ("prince_bishopric_of_muenster", "Prince-Bishopric of Münster", "prince-bishopric", "hochstift", "catholic", "german"),
    },
    "DEA4": {
        "medieval": ("county_of_lippe", "County of Lippe", "county", "grafschaft", "catholic", "germanic"),
        "early": ("county_of_lippe", "County of Lippe", "county", "grafschaft", "protestant", "german"),
    },
    "DE71": {
        "medieval": ("landgraviate_of_hesse", "Landgraviate of Hesse", "landgraviate", "landgrafschaft", "catholic", "germanic"),
        "early": ("grand_duchy_of_hesse", "Grand Duchy of Hesse", "grand_duchy", "grossherzogtum", "protestant", "german"),
    },
    "DE12": {
        "medieval": ("margraviate_of_baden", "Margraviate of Baden", "margraviate", "markgrafschaft", "catholic", "germanic"),
        "early": ("grand_duchy_of_baden", "Grand Duchy of Baden", "grand_duchy", "grossherzogtum", "protestant", "german"),
    },
    "DE13": {
        "medieval": ("margraviate_of_baden", "Margraviate of Baden", "margraviate", "markgrafschaft", "catholic", "germanic"),
        "early": ("grand_duchy_of_baden", "Grand Duchy of Baden", "grand_duchy", "grossherzogtum", "protestant", "german"),
    },
    "DE14": {
        "medieval": ("duchy_of_wurttemberg", "Duchy of Württemberg", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("duchy_of_wurttemberg", "Duchy of Württemberg", "duchy", "herzogtum", "protestant", "german"),
    },
    "DE11": {
        "medieval": ("duchy_of_wurttemberg", "Duchy of Württemberg", "duchy", "herzogtum", "catholic", "germanic"),
        "early": ("duchy_of_wurttemberg", "Duchy of Württemberg", "duchy", "herzogtum", "protestant", "german"),
    },
}


def rounded_pop(pop, fraction):
    value = pop * fraction
    if value < 1000:
        return 1000
    return int(round(value / 1000.0) * 1000)


def german_history(nuts_id, pop):
    state = DE_STATE[nuts_id]
    is_roman = ROMAN.get(nuts_id, ROMAN[state])
    if is_roman:
        roman = {
            "from": -57,
            "to": 475,
            "country": "rome",
            "culture": "latin",
            "religion": "roman-pagan",
            "inhabitants": rounded_pop(pop, 0.005),
            "division": {
                "kind": "civitas",
                "local_kind": "civitas",
                "name": ROMAN_NAMES.get(nuts_id, "Civitas Romanorum"),
            },
        }
    else:
        tribe = TRIBE.get(nuts_id, TRIBE.get(state, "Germans"))
        roman = {
            "from": -57,
            "to": 475,
            "country": "free_germania",
            "culture": "germanic",
            "religion": "germanic-pagan",
            "inhabitants": rounded_pop(pop, 0.005),
            "division": {
                "kind": "tribe",
                "local_kind": "stamm",
                "name": tribe,
            },
        }
    hist = HISTORY_BY_REGION.get(nuts_id, HISTORY_BY_STATE[state])
    med_country, med_name, med_kind, med_local, med_religion, med_culture = hist["medieval"]
    early_country, early_name, early_kind, early_local, early_religion, early_culture = hist["early"]
    medieval = {
        "from": 476,
        "to": 1499,
        "country": med_country,
        "culture": med_culture,
        "religion": med_religion,
        "inhabitants": rounded_pop(pop, 0.02),
        "division": {"kind": med_kind, "local_kind": med_local, "name": med_name},
    }
    early = {
        "from": 1500,
        "to": 1829,
        "country": early_country,
        "culture": early_culture,
        "religion": early_religion,
        "inhabitants": rounded_pop(pop, 0.10),
        "division": {"kind": early_kind, "local_kind": early_local, "name": early_name},
    }
    return [roman, medieval, early]


def danish_history(region, pop):
    tribe_by_region = {
        "DK01": "Danes",
        "DK02": "Danes",
        "DK03": "Jutes and Angles",
        "DK04": "Jutes",
        "DK05": "Jutes",
    }
    roman = {
        "from": -57,
        "to": 475,
        "country": "denmark",
        "culture": "danish",
        "religion": "norse-pagan",
        "inhabitants": rounded_pop(pop, 0.005),
        "division": {
            "kind": "tribe",
            "local_kind": "stamme",
            "name": tribe_by_region[region],
        },
    }
    medieval = {
        "from": 476,
        "to": 1499,
        "country": "denmark",
        "culture": "danish",
        "religion": "catholic",
        "inhabitants": rounded_pop(pop, 0.02),
        "division": {
            "kind": "kingdom",
            "local_kind": "kongerige",
            "name": "Kingdom of Denmark",
        },
    }
    county_by_region = {
        "DK01": "Copenhagen County",
        "DK02": "Roskilde County",
        "DK03": "Vejle County",
        "DK04": "Viborg County",
        "DK05": "Aalborg County",
    }
    early = {
        "from": 1500,
        "to": 1829,
        "country": "denmark_norway",
        "culture": "danish",
        "religion": "lutheran",
        "inhabitants": rounded_pop(pop, 0.08),
        "division": {
            "kind": "county",
            "local_kind": "amt",
            "name": county_by_region[region],
        },
    }
    return [roman, medieval, early]


def luxembourg_history(pop):
    return [
        {
            "from": -57,
            "to": 475,
            "country": "rome",
            "culture": "latin",
            "religion": "roman-pagan",
            "inhabitants": rounded_pop(pop, 0.005),
            "division": {
                "kind": "civitas",
                "local_kind": "civitas",
                "name": "Civitas Treverorum",
            },
        },
        {
            "from": 476,
            "to": 1499,
            "country": "county_of_luxembourg",
            "culture": "luxembourgish",
            "religion": "catholic",
            "inhabitants": rounded_pop(pop, 0.02),
            "division": {
                "kind": "county",
                "local_kind": "county",
                "name": "County of Luxembourg",
            },
        },
        {
            "from": 1500,
            "to": 1829,
            "country": "habsburg_netherlands",
            "culture": "luxembourgish",
            "religion": "catholic",
            "inhabitants": rounded_pop(pop, 0.10),
            "division": {
                "kind": "duchy",
                "local_kind": "duchy",
                "name": "Duchy of Luxembourg",
            },
        },
    ]



PL_PROVINCES = OrderedDict(
    [
        # NUTS: (key, en, pl, de, nl, fr, da, population)
        ("PL42", ("west_pomerania", "West Pomerania", "Zachodniopomorskie", "Westpommern", "West-Pommeren", "Poméranie-Occidentale", "Vestpommern", 1660000)),
        ("PL43", ("lubusz", "Lubusz", "Lubuskie", "Lebus", "Lubusz", "Lubusz", "Lubusz", 980000)),
        ("PL41", ("greater_poland", "Greater Poland", "Wielkopolskie", "Großpolen", "Groot-Polen", "Grande-Pologne", "Storpolen", 3500000)),
        ("PL61", ("kuyavia_pomerania", "Kuyavia-Pomerania", "Kujawsko-pomorskie", "Kujawien-Pommern", "Kujavië-Pommeren", "Cujavie-Poméranie", "Kujavien-Pommern", 2020000)),
        ("PL63", ("pomerania", "Pomerania", "Pomorskie", "Pommern", "Pommeren", "Poméranie", "Pommern", 2360000)),
        ("PL62", ("warmia_masuria", "Warmia-Masuria", "Warmińsko-mazurskie", "Ermland-Masuren", "Warmië-Mazurië", "Varmie-Mazurie", "Ermland-Masurien", 1390000)),
        ("PL84", ("podlasie", "Podlasie", "Podlaskie", "Podlachien", "Podlachië", "Podlachie", "Podlachien", 1150000)),
        ("PL91", ("warsaw_capital", "Warsaw Capital Region", "Warszawski stołeczny", "Hauptstadtregion Warschau", "Hoofdstedelijke regio Warschau", "Région de la capitale Varsovie", "Hovedstadsregionen Warszawa", 3110000)),
        ("PL92", ("mazovia", "Mazovia", "Mazowiecki regionalny", "Mazowien", "Mazovië", "Mazovie", "Mazovien", 2420000)),
        ("PL71", ("lodz", "Łódź Voivodeship", "Łódzkie", "Lodz", "Łódź", "Łódź", "Lodz", 2390000)),
        ("PL81", ("lublin", "Lublin Voivodeship", "Lubelskie", "Lublin", "Lublin", "Lublin", "Lublin", 2050000)),
        ("PL51", ("lower_silesia", "Lower Silesia", "Dolnośląskie", "Niederschlesien", "Neder-Silezië", "Basse-Silésie", "Nedreschlesien", 2900000)),
        ("PL52", ("opole", "Opole Voivodeship", "Opolskie", "Oppeln", "Opole", "Opole", "Opole", 940000)),
        ("PL22", ("silesia", "Silesia", "Śląskie", "Schlesien", "Silezië", "Silésie", "Schlesien", 4280000)),
        ("PL21", ("lesser_poland", "Lesser Poland", "Małopolskie", "Kleinpolen", "Klein-Polen", "Petite-Pologne", "Lillepolen", 3430000)),
        ("PL72", ("holy_cross", "Holy Cross Voivodeship", "Świętokrzyskie", "Heiligkreuz", "Heilig Kruis", "Sainte-Croix", "Helligkors", 1180000)),
        ("PL82", ("subcarpathia", "Subcarpathia", "Podkarpackie", "Karpatenvorland", "Subkarpaten", "Basses-Carpates", "Subkarpater", 2090000)),
    ]
)

PL_CITIES = {
    "PL42": [
        C("Szczecin", 396000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Stettin", "nl": "Stettin", "fr": "Stettin", "da": "Stettin"}),
        C("Koszalin", 107000, kind="municipality", local_kind="miasto", names={"de": "Köslin"}),
        C("Stargard", 68000, kind="municipality", local_kind="miasto"),
        C("Kołobrzeg", 46000, kind="municipality", local_kind="miasto", names={"de": "Kolberg"}),
    ],
    "PL43": [
        C("Gorzów Wielkopolski", 123000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Landsberg an der Warthe"}),
        C("Zielona Góra", 141000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Grünberg"}),
        C("Nowa Sól", 38000, kind="municipality", local_kind="miasto"),
        C("Żary", 37000, kind="municipality", local_kind="miasto", names={"de": "Sorau"}),
    ],
    "PL41": [
        C("Poznań", 540000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Posen", "nl": "Posen", "fr": "Posnanie", "da": "Posen"}),
        C("Kalisz", 99000, kind="municipality", local_kind="miasto"),
        C("Konin", 72000, kind="municipality", local_kind="miasto"),
        C("Piła", 72000, kind="municipality", local_kind="miasto", names={"de": "Schneidemühl"}),
    ],
    "PL61": [
        C("Bydgoszcz", 344000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Bromberg"}),
        C("Toruń", 198000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Thorn"}),
        C("Włocławek", 107000, kind="municipality", local_kind="miasto", names={"de": "Leslau"}),
        C("Grudziądz", 93000, kind="municipality", local_kind="miasto", names={"de": "Graudenz"}),
    ],
    "PL63": [
        C("Gdańsk", 486000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Danzig", "nl": "Danzig", "fr": "Dantzig", "da": "Danzig"}),
        C("Gdynia", 244000, kind="municipality", local_kind="miasto", names={"de": "Gdingen"}),
        C("Słupsk", 90000, kind="municipality", local_kind="miasto", names={"de": "Stolp"}),
        C("Tczew", 60000, kind="municipality", local_kind="miasto", names={"de": "Dirschau"}),
    ],
    "PL62": [
        C("Olsztyn", 170000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Allenstein"}),
        C("Elbląg", 118000, kind="municipality", local_kind="miasto", names={"de": "Elbing"}),
        C("Ełk", 62000, kind="municipality", local_kind="miasto", names={"de": "Lyck"}),
        C("Iława", 33000, kind="municipality", local_kind="miasto", names={"de": "Deutsch Eylau"}),
    ],
    "PL84": [
        C("Białystok", 295000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Bialystok", "nl": "Bialystok", "fr": "Bialystok"}),
        C("Suwałki", 69000, kind="municipality", local_kind="miasto"),
        C("Łomża", 62000, kind="municipality", local_kind="miasto"),
        C("Augustów", 30000, kind="municipality", local_kind="miasto"),
    ],
    "PL91": [
        C("Warszawa", 1860000, "national-capital", kind="municipality", local_kind="miasto", names={"en": "Warsaw", "de": "Warschau", "nl": "Warschau", "fr": "Varsovie", "da": "Warszawa"}),
        C("Pruszków", 62000, kind="municipality", local_kind="miasto"),
        C("Legionowo", 54000, kind="municipality", local_kind="miasto"),
        C("Otwock", 44000, kind="municipality", local_kind="miasto"),
    ],
    "PL92": [
        C("Radom", 198000, "regional-capital", kind="municipality", local_kind="miasto"),
        C("Płock", 115000, kind="municipality", local_kind="miasto"),
        C("Siedlce", 77000, kind="municipality", local_kind="miasto"),
        C("Ostrołęka", 51000, kind="municipality", local_kind="miasto"),
    ],
    "PL71": [
        C("Łódź", 660000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Lodz", "nl": "Lodz", "da": "Lodz"}),
        C("Piotrków Trybunalski", 72000, kind="municipality", local_kind="miasto"),
        C("Pabianice", 64000, kind="municipality", local_kind="miasto"),
        C("Tomaszów Mazowiecki", 61000, kind="municipality", local_kind="miasto"),
    ],
    "PL81": [
        C("Lublin", 331000, "regional-capital", kind="municipality", local_kind="miasto"),
        C("Chełm", 61000, kind="municipality", local_kind="miasto"),
        C("Zamość", 63000, kind="municipality", local_kind="miasto"),
        C("Biała Podlaska", 56000, kind="municipality", local_kind="miasto"),
    ],
    "PL51": [
        C("Wrocław", 640000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Breslau", "nl": "Breslau", "fr": "Breslau", "da": "Breslau"}),
        C("Wałbrzych", 110000, kind="municipality", local_kind="miasto"),
        C("Legnica", 98000, kind="municipality", local_kind="miasto"),
        C("Jelenia Góra", 78000, kind="municipality", local_kind="miasto"),
    ],
    "PL52": [
        C("Opole", 128000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Oppeln"}),
        C("Kędzierzyn-Koźle", 58000, kind="municipality", local_kind="miasto"),
        C("Nysa", 43000, kind="municipality", local_kind="miasto", names={"de": "Neisse"}),
        C("Brzeg", 35000, kind="municipality", local_kind="miasto", names={"de": "Brieg"}),
    ],
    "PL22": [
        C("Katowice", 290000, "regional-capital", kind="municipality", local_kind="miasto", names={"de": "Kattowitz"}),
        C("Częstochowa", 210000, kind="municipality", local_kind="miasto"),
        C("Gliwice", 175000, kind="municipality", local_kind="miasto", names={"de": "Gleiwitz"}),
        C("Bielsko-Biała", 169000, kind="municipality", local_kind="miasto"),
    ],
    "PL21": [
        C("Kraków", 780000, "regional-capital", kind="municipality", local_kind="miasto", names={"en": "Cracow", "de": "Krakau", "nl": "Krakau", "fr": "Cracovie", "da": "Krakau"}),
        C("Tarnów", 106000, kind="municipality", local_kind="miasto"),
        C("Nowy Sącz", 83000, kind="municipality", local_kind="miasto"),
        C("Oświęcim", 37000, kind="municipality", local_kind="miasto", names={"de": "Auschwitz"}),
    ],
    "PL72": [
        C("Kielce", 193000, "regional-capital", kind="municipality", local_kind="miasto"),
        C("Ostrowiec Świętokrzyski", 66000, kind="municipality", local_kind="miasto"),
        C("Starachowice", 48000, kind="municipality", local_kind="miasto"),
        C("Sandomierz", 23000, kind="municipality", local_kind="miasto"),
    ],
    "PL82": [
        C("Rzeszów", 196000, "regional-capital", kind="municipality", local_kind="miasto"),
        C("Przemyśl", 60000, kind="municipality", local_kind="miasto"),
        C("Stalowa Wola", 60000, kind="municipality", local_kind="miasto"),
        C("Krosno", 46000, kind="municipality", local_kind="miasto"),
    ],
}

PL_TRIBES = {
    "PL42": "Goths", "PL43": "Vandals", "PL41": "Vandals", "PL61": "Goths",
    "PL63": "Goths", "PL62": "Balts", "PL84": "Balts", "PL91": "Lugii",
    "PL92": "Lugii", "PL71": "Vandals", "PL81": "Lugii", "PL51": "Vandals",
    "PL52": "Vandals", "PL22": "Vandals", "PL21": "Lugii", "PL72": "Vandals",
    "PL82": "Lugii",
}

PL_MEDIEVAL = {
    "PL42": ("duchy_of_pomerania", "Duchy of Pomerania", "duchy", "ksiestwo", "catholic", "slavic"),
    "PL43": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
    "PL41": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
    "PL61": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
    "PL63": ("duchy_of_pomerania", "Duchy of Pomerania", "duchy", "ksiestwo", "catholic", "slavic"),
    "PL62": ("teutonic_order", "Teutonic Order", "monastic_state", "zakon", "catholic", "germanic"),
    "PL84": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
    "PL91": ("duchy_of_mazovia", "Duchy of Mazovia", "duchy", "ksiestwo", "catholic", "slavic"),
    "PL92": ("duchy_of_mazovia", "Duchy of Mazovia", "duchy", "ksiestwo", "catholic", "slavic"),
    "PL71": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
    "PL81": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
    "PL51": ("duchy_of_silesia", "Duchy of Silesia", "duchy", "ksiestwo", "catholic", "slavic"),
    "PL52": ("duchy_of_opole", "Duchy of Opole", "duchy", "ksiestwo", "catholic", "slavic"),
    "PL22": ("duchy_of_silesia", "Duchy of Silesia", "duchy", "ksiestwo", "catholic", "slavic"),
    "PL21": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
    "PL72": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
    "PL82": ("kingdom_of_poland", "Kingdom of Poland", "kingdom", "krolestwo", "catholic", "slavic"),
}

PL_COMMONWEALTH = (
    "polish_lithuanian_commonwealth",
    "Polish-Lithuanian Commonwealth",
    "commonwealth",
    "rzeczpospolita",
    "catholic",
    "polish",
)
PL_PRUSSIA_PROTESTANT = (
    "kingdom_of_prussia",
    "Kingdom of Prussia",
    "kingdom",
    "krolestwo",
    "protestant",
    "german",
)
PL_PRUSSIA_CATHOLIC = (
    "kingdom_of_prussia",
    "Kingdom of Prussia",
    "kingdom",
    "krolestwo",
    "catholic",
    "polish",
)
PL_EARLY = {
    "PL42": PL_PRUSSIA_PROTESTANT,
    "PL43": PL_PRUSSIA_PROTESTANT,
    "PL51": PL_PRUSSIA_CATHOLIC,
    "PL52": PL_PRUSSIA_CATHOLIC,
    "PL22": PL_PRUSSIA_CATHOLIC,
    "PL63": PL_PRUSSIA_PROTESTANT,
    "PL62": PL_PRUSSIA_PROTESTANT,
    "PL41": PL_COMMONWEALTH,
    "PL61": PL_COMMONWEALTH,
    "PL84": PL_COMMONWEALTH,
    "PL91": PL_COMMONWEALTH,
    "PL92": PL_COMMONWEALTH,
    "PL71": PL_COMMONWEALTH,
    "PL81": PL_COMMONWEALTH,
    "PL21": PL_COMMONWEALTH,
    "PL72": PL_COMMONWEALTH,
    "PL82": PL_COMMONWEALTH,
}


def polish_history(region, pop):
    med_country, med_name, med_kind, med_local, med_religion, med_culture = PL_MEDIEVAL[region]
    early_country, early_name, early_kind, early_local, early_religion, early_culture = PL_EARLY[region]
    return [
        {
            "from": -57,
            "to": 475,
            "country": "barbaricum",
            "culture": "germanic",
            "religion": "germanic-pagan",
            "inhabitants": rounded_pop(pop, 0.005),
            "division": {
                "kind": "tribe",
                "local_kind": "plemie",
                "name": PL_TRIBES[region],
            },
        },
        {
            "from": 476,
            "to": 1499,
            "country": med_country,
            "culture": med_culture,
            "religion": med_religion,
            "inhabitants": rounded_pop(pop, 0.02),
            "division": {"kind": med_kind, "local_kind": med_local, "name": med_name},
        },
        {
            "from": 1500,
            "to": 1829,
            "country": early_country,
            "culture": early_culture,
            "religion": early_religion,
            "inhabitants": rounded_pop(pop, 0.10),
            "division": {"kind": early_kind, "local_kind": early_local, "name": early_name},
        },
    ]


# --- build metadata for all land provinces ---
def build_metadata():
    provinces = OrderedDict()
    # Keep the 0.7.0 order for the Dutch and Belgian provinces so the existing
    # starting story and tick order stay intact.
    for meta in NL_BE_PROVINCES:
        # Use the geometry from the NUTS source so all borders match exactly.
        provinces[meta["key"]] = meta

    # Luxembourg, then Denmark, then Germany.  Putting the small neighbours
    # before Germany lets frontier expansion reach them without waiting for
    # all of Germany.
    lux_key, lux_en, lux_lb, lux_fr, lux_de, lux_nl, lux_da, lux_pop = LU_PROVINCE
    provinces[lux_key] = {
        "key": lux_key,
        "nuts": "LU00",
        "name": lux_en,
        "kind": "land",
        "own_languages": ["lb", "fr", "de"],
        "names": [
            ("lb", lux_lb),
            ("fr", lux_fr),
            ("de", lux_de),
            ("nl", lux_nl),
            ("da", lux_da),
        ],
        "country": "luxembourg",
        "culture": "luxembourgish",
        "religion": "secular",
        "inhabitants": lux_pop,
        "divisions": LU_CITIES,
        "history": luxembourg_history(lux_pop),
    }

    for nuts_id, info in DK_PROVINCES.items():
        key, en, da, de, nl, fr, pop = info
        provinces[key] = {
            "key": key,
            "nuts": nuts_id,
            "name": en,
            "kind": "land",
            "own_languages": ["da"],
            "names": [("da", da), ("de", de), ("nl", nl), ("fr", fr)],
            "country": "denmark",
            "culture": "danish",
            "religion": "secular",
            "inhabitants": pop,
            "divisions": DK_CITIES[nuts_id],
            "history": danish_history(nuts_id, pop),
        }

    for nuts_id, info in DE_PROVINCES.items():
        key, en, de, nl, fr, da, pop = info
        provinces[key] = {
            "key": key,
            "nuts": nuts_id,
            "name": en,
            "kind": "land",
            "own_languages": ["de"],
            "names": [("de", de), ("nl", nl), ("fr", fr), ("da", da)],
            "country": "germany",
            "culture": "german",
            "religion": "secular",
            "inhabitants": pop,
            "divisions": DE_CITIES[nuts_id],
            "history": german_history(nuts_id, pop),
        }

    for nuts_id, info in PL_PROVINCES.items():
        key, en, pl, de, nl, fr, da, pop = info
        provinces[key] = {
            "key": key,
            "nuts": nuts_id,
            "name": en,
            "kind": "land",
            "own_languages": ["pl"],
            "names": [("pl", pl), ("de", de), ("nl", nl), ("fr", fr), ("da", da)],
            "country": "poland",
            "culture": "polish",
            "religion": "secular",
            "inhabitants": pop,
            "divisions": PL_CITIES[nuts_id],
            "history": polish_history(nuts_id, pop),
        }

    return provinces


def build_provinces(features, provinces):
    by_nuts = {f["properties"]["NUTS_ID"]: f for f in features}
    # Attach geometry from NUTS2 to every land province.
    for meta in provinces.values():
        feature = by_nuts[meta["nuts"]]
        polygons, holes = feature_geometry(feature)
        assert polygons, f"{meta['key']} has no polygon after rounding"
        meta["polygons"] = polygons
        meta["holes"] = holes

    # An enclave hole and the enclave polygon that fills it are the same
    # boundary.  Use the polygon's exact ring for the hole so both provinces
    # carry identical point order at their shared seam (and tests can compare
    # the rings directly).
    def cycle_key(ring):
        points = list(ring)
        best = None
        for sequence in (points, list(reversed(points))):
            start = min(range(len(sequence)), key=lambda i: sequence[i])
            candidate = tuple(sequence[start:] + sequence[:start])
            if best is None or candidate < best:
                best = candidate
        return best

    polygon_by_ring = {}
    for meta in provinces.values():
        for ring in meta["polygons"]:
            polygon_by_ring.setdefault(cycle_key(ring), ring)
    for meta in provinces.values():
        meta["holes"] = [
            polygon_by_ring.get(cycle_key(hole), hole) for hole in meta["holes"]
        ]
    return provinces


# --- sea zones: a partition of the whole canvas, with land painted on top ---
def sea_zones():
    # The west strip is the North Sea.  A rectangle along the Dutch/German coast
    # is the Wadden Sea; the east is Skagerrak, Kattegat and the Baltic Sea.
    north_sea = [
        [(0, 0), (1050, 0), (1050, 430), (1050, 700), (1050, 1050),
         (650, 1050), (650, 1300), (1050, 1300), (1050, 2880), (0, 2880)]
    ]
    wadden_sea = [[(650, 1050), (1050, 1050), (1050, 1300), (650, 1300)]]
    skagerrak = [[(1050, 0), (3600, 0), (3600, 430), (1050, 430)]]
    kattegat = [[(1050, 430), (3600, 430), (3600, 700), (1050, 700)]]
    baltic_sea = [[(1050, 700), (3600, 700), (3600, 2880), (1050, 2880)]]
    return OrderedDict(
        [
            ("north_sea", {
                "key": "north_sea",
                "name": "The North Sea",
                "kind": "sea",
                "own_languages": [],
                "names": [
                    ("nl", "De Noordzee"), ("fr", "La Mer du Nord"),
                    ("de", "Die Nordsee"), ("fy", "De Noardsee"),
                    ("da", "Nordsøen"),
                ],
                "polygons": north_sea,
                "holes": [],
            }),
            ("wadden_sea", {
                "key": "wadden_sea",
                "name": "The Wadden Sea",
                "kind": "sea",
                "own_languages": [],
                "names": [
                    ("nl", "De Waddenzee"), ("fr", "La Mer des Wadden"),
                    ("de", "Das Wattenmeer"), ("fy", "De Waadsee"),
                    ("da", "Vadehavet"),
                ],
                "polygons": wadden_sea,
                "holes": [],
            }),
            ("skagerrak", {
                "key": "skagerrak",
                "name": "Skagerrak",
                "kind": "sea",
                "own_languages": [],
                "names": [
                    ("nl", "Skagerrak"), ("fr", "Skagerrak"),
                    ("de", "Skagerrak"), ("da", "Skagerrak"),
                ],
                "polygons": skagerrak,
                "holes": [],
            }),
            ("kattegat", {
                "key": "kattegat",
                "name": "Kattegat",
                "kind": "sea",
                "own_languages": [],
                "names": [
                    ("nl", "Kattegat"), ("fr", "Kattegat"),
                    ("de", "Kattegat"), ("da", "Kattegat"),
                ],
                "polygons": kattegat,
                "holes": [],
            }),
            ("baltic_sea", {
                "key": "baltic_sea",
                "name": "The Baltic Sea",
                "kind": "sea",
                "own_languages": [],
                "names": [
                    ("nl", "De Oostzee"), ("fr", "La Mer Baltique"),
                    ("de", "Die Ostsee"), ("da", "Østersøen"),
                    ("fy", "De Eastsee"),
                ],
                "polygons": baltic_sea,
                "holes": [],
            }),
        ]
    )


LINKS = [
    # Sea zones bordering each other.
    ("north_sea", "wadden_sea"),
    ("north_sea", "skagerrak"),
    ("north_sea", "kattegat"),
    ("north_sea", "baltic_sea"),
    ("wadden_sea", "baltic_sea"),
    ("skagerrak", "kattegat"),
    ("kattegat", "baltic_sea"),
    # North Sea and Wadden Sea coast.
    ("north_sea", "noord_holland"),
    ("north_sea", "zuid_holland"),
    ("north_sea", "zeeland"),
    ("north_sea", "west_vlaanderen"),
    ("north_sea", "nordjylland"),
    ("north_sea", "midtjylland"),
    ("north_sea", "syddanmark"),
    ("wadden_sea", "groningen"),
    ("wadden_sea", "friesland"),
    ("wadden_sea", "noord_holland"),
    ("wadden_sea", "weser_ems"),
    ("wadden_sea", "schleswig_holstein"),
    # Skagerrak, Kattegat and Baltic coast.
    ("skagerrak", "nordjylland"),
    ("kattegat", "nordjylland"),
    ("kattegat", "midtjylland"),
    ("kattegat", "sjaelland"),
    ("kattegat", "hovedstaden"),
    ("baltic_sea", "schleswig_holstein"),
    ("baltic_sea", "mecklenburg_vorpommern"),
    ("baltic_sea", "hovedstaden"),
    ("baltic_sea", "sjaelland"),
    ("baltic_sea", "syddanmark"),
    ("baltic_sea", "west_pomerania"),
    ("baltic_sea", "pomerania"),
    ("baltic_sea", "warmia_masuria"),
    # Danish straits: Bornholm and the islands belong to the listed regions,
    # while the Great Belt connects Zealand and Funen/Jutland.
    ("sjaelland", "syddanmark"),
    ("hovedstaden", "sjaelland"),
]


def scheme_string(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n").replace("\t", "\\t") + '"'


def format_names(names):
    return "'(" + " ".join(f"({lang} . {scheme_string(text)})" for lang, text in names) + ")"


def format_division(div, indent):
    lines = [f"{indent}(division-list"]
    pad = indent + "  "
    lines.append(f"{pad}#:kind '{div['kind']}")
    if div.get("local_kind"):
        lines.append(f"{pad}#:local-kind '{div['local_kind']}")
    lines.append(f"{pad}#:name {scheme_string(div['name'])}")
    if div.get("inhabitants") is not None:
        lines.append(f"{pad}#:inhabitants {div['inhabitants']}")
    if div.get("role"):
        lines.append(f"{pad}#:role '{div['role']}")
    if div.get("names"):
        lines.append(f"{pad}#:names {format_names(div['names'])}")
    lines.append(f"{indent})")
    return "\n".join(lines)


def format_era(era, indent):
    lines = [f"{indent}(era"]
    pad = indent + "  "
    lines.append(f"{pad}#:from {era['from']}")
    lines.append(f"{pad}#:to {era['to']}")
    lines.append(f"{pad}#:country '{era['country']}")
    lines.append(f"{pad}#:culture '{era['culture']}")
    lines.append(f"{pad}#:religion '{era['religion']}")
    lines.append(f"{pad}#:inhabitants {era['inhabitants']}")
    div = era["division"]
    lines.append(f"{pad}#:division-kind '{div['kind']}")
    if div.get("local_kind"):
        lines.append(f"{pad}#:local-kind '{div['local_kind']}")
    lines.append(f"{pad}#:name {scheme_string(div['name'])}")
    lines.append(f"{indent})")
    return "\n".join(lines)


def format_polygons(name, rings, indent):
    if not rings:
        return ""
    pad = indent + "  "
    ring_texts = []
    for ring in rings:
        coords = " ".join(f"{x} {y}" for x, y in ring)
        ring_texts.append(f"{pad}({coords})")
    return f"{indent}#:{name} '(\n" + "\n".join(ring_texts) + f"\n{indent})"


def format_province(meta):
    lines = ["    (province-form"]
    lines.append(f"      #:key '{meta['key']}")
    lines.append(f"      #:name {scheme_string(meta['name'])}")
    lines.append(f"      #:kind '{meta['kind']}")
    if meta.get("own_languages"):
        langs = " ".join(meta["own_languages"])
        lines.append(f"      #:own-languages '({langs})")
    if meta.get("names"):
        lines.append(f"      #:names {format_names(meta['names'])}")
    if meta["kind"] == "land":
        lines.append("      #:data")
        lines.append("      (list")
        lines.append(f"        '(country {meta['country']})")
        lines.append(f"        '(culture {meta['culture']})")
        lines.append(f"        '(religion {meta['religion']})")
        lines.append(f"        '(inhabitants {meta['inhabitants']})")
        lines.append(f"        '(property nuts2021 {meta['nuts']})")
        for div in meta.get("divisions", []):
            lines.append(format_division(div, "        "))
        lines.append("      )")
        if meta.get("history"):
            lines.append("      #:history")
            lines.append("      (list")
            for era in meta["history"]:
                lines.append(format_era(era, "        "))
            lines.append("      )")
    lines.append(format_polygons("polygons", meta["polygons"], "      "))
    if meta.get("holes"):
        lines.append(format_polygons("holes", meta["holes"], "      "))
    lines.append("    )")
    return "\n".join(x for x in lines if x != "")


HELPERS = r'''; --- helpers available to the map program ---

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
'''


def check_feature_ids(features, metadata):
    """Check that the GeoJSON features and the script metadata list the same NUTS IDs."""
    expected = {meta["nuts"] for meta in metadata.values()}
    ids = [feature["properties"].get("NUTS_ID") for feature in features]
    unnamed = [nuts for nuts in ids if not isinstance(nuts, str)]
    duplicates = sorted({nuts for nuts in ids if isinstance(nuts, str) and ids.count(nuts) > 1})
    missing = sorted(expected - set(ids))
    extra = sorted({nuts for nuts in ids if isinstance(nuts, str) and nuts not in expected})
    problems = []
    if unnamed:
        problems.append(f"{len(unnamed)} feature(s) without a NUTS_ID string")
    if duplicates:
        problems.append("duplicate in GeoJSON: " + ", ".join(duplicates))
    if missing:
        problems.append("missing from GeoJSON: " + ", ".join(missing))
    if extra:
        problems.append("missing from script metadata: " + ", ".join(extra))
    if problems:
        raise SystemExit(f"{NUTS_PATH.name}: " + "; ".join(problems))


def main():
    with NUTS_PATH.open(encoding="utf-8") as handle:
        data = json.load(handle)
    features = data["features"]
    metadata = build_metadata()
    check_feature_ids(features, metadata)

    land = build_provinces(features, metadata)
    seas = sea_zones()
    provinces = list(seas.values()) + list(land.values())

    out = []
    out.append(
        ";;; The Low Countries -- Kortr's example map as a sandboxed Scheme program.\n"
        ";;;\n"
        ";;; `map.scm` is evaluated in a fresh `(ice-9 sandbox)` module with pure\n"
        ";;; Guile bindings, SRFI-1 and `(ice-9 match)`: no file, network, process,\n"
        ";;; clock or random bindings, with time and allocation limits.  This\n"
        ";;; program uses helper functions with keyword arguments (#:name style),\n"
        ";;; quasiquote and list processing; its final value is the `(map ...)`\n"
        ";;; datum.\n"
        ";;;\n"
        ";;; A pure quoted `'(map ...)` datum is still accepted by the fast static\n"
        ";;; data parser (with 1-based line numbers), but this demo is a program.\n"
        ";;;\n"
        ";;; The map covers the Netherlands, Belgium, Luxembourg, Denmark, Germany\n"
        ";;; and Poland: 84 land provinces (NUTS 2021 level 2) and five sea zones.\n"
        ";;; Sea zones come first and partition the canvas; land polygons paint\n"
        ";;; over them.  Two provinces are neighbours when they share a complete\n"
        ";;; polygon edge, so the international borders come from the shapes.\n"
        ";;; Enclaves and exclave rings use holes and later declarations: Brussels\n"
        ";;; in Flemish Brabant, the Antwerp ring in Noord-Brabant, Berlin in\n"
        ";;; Brandenburg and a small Bremen exclave ring in Lüneburg; shared hole\n"
        ";;; edges make the neighbours without a link.  Hamburg shares outer\n"
        ";;; boundary edges.  The Warsaw Capital Region is cut out of Mazovia.\n"
        ";;; Islands are extra rings of the same province, including Texel, the\n"
        ";;; Wadden islands, Zeeland's delta, Rügen, Sylt, Fehmarn, Bornholm,\n"
        ";;; Funen, Zealand, Lolland, Falster, Møn and the Hel peninsula.\n"
        ";;;\n"
        ";;; Outlines adapted from Eurostat GISCO NUTS 2021 level-2 regions\n"
        ";;; (1:3 million generalisation), projected with an equirectangular\n"
        ";;; projection at standard parallel 52.15 degrees (255 pixels per\n"
        ";;; degree of latitude) and rounded to integer map units.\n"
        ";;; Rebuild this file with tools/build_demo_map.py; the bundled source\n"
        ";;; data and the recipe are in the repository (docs/contributing.org).\n"
        ";;;\n"
        ";;; Names are localised: default names are English (`language en`),\n"
        ";;; `own-language` gives endonym languages, and `names` holds translations\n"
        ";;; and exonyms.  Province data is dated: default data describes 2024\n"
        ";;; (country, culture, religion, inhabitants, major cities and a\n"
        ";;; nuts2021 property); `history` adds inclusive Roman (-57..475),\n"
        ";;; medieval (476..1499) and early-modern (1500..1829) eras.  Population\n"
        ";;; figures and historical polities are approximate and illustrative.\n"
    )
    out.append(HELPERS)
    out.append("\n(define provinces\n  (list")
    for meta in provinces:
        out.append(format_province(meta))
    out.append("  ))\n")
    out.append("(define links\n  (list")
    for left, right in LINKS:
        out.append(
            f"    (link-form #:left '{left} #:right '{right})"
        )
    out.append("  ))\n")
    out.append(
        "(cons 'map\n"
        "  (append\n"
        "    (list '(name \"The Low Countries\")\n"
        "          '(language en)\n"
        f"          '(size {MAP_WIDTH} {MAP_HEIGHT})\n"
        "          '(year 2024)\n"
        "          '(names\n"
        "             (nl \"De Lage Landen\")\n"
        "             (fr \"Les Pays-Bas\")\n"
        "             (de \"Die Niederen Lande\")\n"
        "             (fy \"De Lege Lannen\")\n"
        "             (da \"Lavlandene\")\n"
        "             (pl \"Niderlandy\")))\n"
        "    provinces\n"
        "    links))\n"
    )
    text = "\n".join(out)
    OUT_PATH.write_text(text, encoding="utf-8")
    display = OUT_PATH.relative_to(TOOLS_DIR.parent)
    print(f"wrote {display}: {len(provinces)} provinces, {len(text.encode('utf-8'))} bytes")
    print("land provinces:", len(land), "sea zones:", len(seas))


if __name__ == "__main__":
    main()
