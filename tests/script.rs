// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! One end-to-end check of the Rust core, the Guile callbacks, the tick loop
//! and the software renderer.  A custom main keeps everything on the main
//! thread, which libguile requires.

use std::fmt::Debug;
use std::path::Path;
use std::process::ExitCode;

use kortr::campaign::Campaign;
use kortr::map::Map;
use kortr::render::RendererHost;
use kortr::render::plan::{RenderTier, RendererRequest};
use kortr::render::software::render_software;
use kortr::save::{load_save, save_text};
use kortr::script::ScriptEngine;
use kortr::{MapMode, ProvinceId, Rgb, Viewer};

fn main() -> ExitCode {
    match run() {
        Ok(()) => {
            println!("script integration: ok");
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("script integration failed: {message}");
            ExitCode::FAILURE
        }
    }
}

fn check(condition: bool, message: impl Into<String>) -> Result<(), String> {
    if condition {
        Ok(())
    } else {
        Err(message.into())
    }
}

fn check_eq<T: PartialEq + Debug>(actual: T, expected: T, label: &str) -> Result<(), String> {
    if actual == expected {
        Ok(())
    } else {
        Err(format!("{label}: expected {expected:?}, got {actual:?}"))
    }
}

fn province(map: &Map, key: &str) -> Result<ProvinceId, String> {
    map.id_of(key)
        .ok_or_else(|| format!("missing province `{key}`"))
}

fn run() -> Result<(), String> {
    let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/demo");
    let map = Map::from_file(&directory.join("map.scm")).map_err(|error| error.to_string())?;
    check_eq(map.name(), "The Low Countries", "map name")?;
    check_eq(map.len(), 89, "province count")?;
    check_eq(map.width(), 3600, "map width")?;
    check_eq(map.height(), 2880, "map height")?;
    check_eq(map.primary_language(), Some("en"), "map primary language")?;
    check_eq(
        map.name_for(&Viewer::default()),
        "The Low Countries",
        "default map name",
    )?;
    check_eq(
        map.name_for(&Viewer::new(["nl"])),
        "De Lage Landen",
        "Dutch map name",
    )?;
    check_eq(
        map.name_for(&Viewer::new(["fy"])),
        "De Lege Lannen",
        "Frisian map name",
    )?;
    check_eq(
        map.province_endonym("friesland"),
        Some("Fryslân"),
        "Friesland endonym",
    )?;
    check_eq(
        map.province_endonym("brussels"),
        Some("Brussels Hoofdstedelijk Gewest"),
        "Brussels first endonym",
    )?;
    check_eq(
        map.province_exonym("brussels", "fr"),
        None,
        "French is also a Brussels own language",
    )?;
    check_eq(
        map.province_exonym("brussels", "de"),
        Some("Region Brüssel-Hauptstadt"),
        "German exonym for Brussels",
    )?;
    check_eq(
        map.province_name_in("noord_holland", "en"),
        Some("North Holland"),
        "default English name for Noord-Holland",
    )?;
    check_eq(
        map.province_exonym("noord_holland", "de"),
        Some("Nordholland"),
        "German exonym for Noord-Holland",
    )?;
    check_eq(
        map.province_name_in("limburg", "fr"),
        Some("Limburg"),
        "untranslated language falls back to the endonym",
    )?;

    // The expanded countries bring their own endonyms and exonyms.
    check_eq(
        map.province_endonym("cologne"),
        Some("Köln"),
        "Cologne endonym",
    )?;
    check_eq(
        map.province_exonym("cologne", "nl"),
        Some("Keulen"),
        "Dutch exonym for Cologne",
    )?;
    check_eq(
        map.province_name_in("upper_bavaria", "fr"),
        Some("Haute-Bavière"),
        "French name for Upper Bavaria",
    )?;
    check_eq(
        map.province_endonym("upper_bavaria"),
        Some("Oberbayern"),
        "Upper Bavaria endonym",
    )?;
    check_eq(
        map.province_endonym("hovedstaden"),
        Some("Region Hovedstaden"),
        "Capital Region endonym",
    )?;
    check_eq(
        map.province_exonym("hovedstaden", "de"),
        Some("Region Hauptstadt"),
        "German exonym for the Capital Region",
    )?;
    check_eq(
        map.province_name_in("hovedstaden", "en"),
        Some("Capital Region of Denmark"),
        "English name for the Capital Region",
    )?;
    check_eq(
        map.province_endonym("luxembourg"),
        Some("Lëtzebuerg"),
        "Luxembourg endonym",
    )?;
    check_eq(
        map.province_exonym("luxembourg", "nl"),
        Some("Luxemburg"),
        "Dutch exonym for Luxembourg",
    )?;
    check_eq(
        map.province_exonym("schleswig_holstein", "da"),
        Some("Slesvig-Holsten"),
        "Danish exonym for Schleswig-Holstein",
    )?;
    check_eq(
        map.name_for(&Viewer::new(["pl"])),
        "Niderlandy",
        "Polish map name",
    )?;
    check_eq(
        map.province_endonym("warsaw_capital"),
        Some("Warszawski stołeczny"),
        "Warsaw Capital Region endonym",
    )?;
    check_eq(
        map.province_exonym("warsaw_capital", "de"),
        Some("Hauptstadtregion Warschau"),
        "German exonym for the Warsaw Capital Region",
    )?;
    check_eq(
        map.province_endonym("lesser_poland"),
        Some("Małopolskie"),
        "Lesser Poland endonym",
    )?;
    check_eq(
        map.province_exonym("lesser_poland", "fr"),
        Some("Petite-Pologne"),
        "French exonym for Lesser Poland",
    )?;
    check_eq(
        map.province_name_in("silesia", "nl"),
        Some("Silezië"),
        "Dutch name for Silesia",
    )?;
    check_eq(
        map.province_endonym("lodz"),
        Some("Łódzkie"),
        "Łódź Voivodeship endonym",
    )?;
    check_eq(
        map.province_exonym("lower_silesia", "pl"),
        None,
        "Polish is an own language of Lower Silesia",
    )?;

    check_eq(map.year(), Some(2024), "map reference year")?;
    let modern_groningen = map
        .province_data("groningen")
        .ok_or_else(|| "groningen has no province data".to_owned())?;
    check_eq(
        modern_groningen.country.as_deref(),
        Some("netherlands"),
        "modern groningen country",
    )?;
    check_eq(
        modern_groningen.culture.as_deref(),
        Some("dutch"),
        "modern groningen culture",
    )?;
    check_eq(
        modern_groningen.religion.as_deref(),
        Some("secular"),
        "modern groningen religion",
    )?;
    check_eq(
        modern_groningen.inhabitants,
        Some(596_000),
        "modern groningen inhabitants",
    )?;
    check_eq(
        modern_groningen.property("nuts2021"),
        Some("NL11"),
        "groningen nuts property",
    )?;
    check_eq(
        modern_groningen.divisions.len(),
        4,
        "modern groningen divisions",
    )?;
    check_eq(
        modern_groningen.divisions[0].local_kind.as_deref(),
        Some("gemeente"),
        "Dutch municipality local kind",
    )?;
    check_eq(
        modern_groningen.divisions[0].role.as_deref(),
        Some("provincial-capital"),
        "Groningen city role",
    )?;
    check_eq(
        modern_groningen.divisions[0].localized_name("fy"),
        Some("Grins"),
        "Groningen localized division name",
    )?;

    let roman_liege = map
        .province_data_at("liege", 100)
        .ok_or_else(|| "liege has no data at year 100".to_owned())?;
    check_eq(
        roman_liege.country.as_deref(),
        Some("rome"),
        "Roman-era Liege country",
    )?;
    check_eq(
        roman_liege.culture.as_deref(),
        Some("latin"),
        "Roman-era Liege culture",
    )?;
    check_eq(
        roman_liege.religion.as_deref(),
        Some("roman-pagan"),
        "Roman-era Liege religion",
    )?;
    check_eq(
        roman_liege.divisions[0].kind.as_str(),
        "civitas",
        "Roman-era Liege division kind",
    )?;

    let medieval_groningen = map
        .province_data_at("groningen", 1200)
        .ok_or_else(|| "groningen has no data at year 1200".to_owned())?;
    check_eq(
        medieval_groningen.country.as_deref(),
        Some("frisia"),
        "medieval groningen country",
    )?;
    check_eq(
        medieval_groningen.culture.as_deref(),
        Some("frisian"),
        "medieval groningen culture",
    )?;
    check_eq(
        medieval_groningen.religion.as_deref(),
        Some("catholic"),
        "medieval groningen religion",
    )?;

    let roman_cologne = map
        .province_data_at("cologne", 100)
        .ok_or_else(|| "cologne has no data at year 100".to_owned())?;
    check_eq(
        roman_cologne.country.as_deref(),
        Some("rome"),
        "Roman-era Cologne country",
    )?;
    check_eq(
        roman_cologne.culture.as_deref(),
        Some("latin"),
        "Roman-era Cologne culture",
    )?;
    check_eq(
        roman_cologne.religion.as_deref(),
        Some("roman-pagan"),
        "Roman-era Cologne religion",
    )?;
    check_eq(
        roman_cologne.divisions[0].kind.as_str(),
        "civitas",
        "Roman-era Cologne division kind",
    )?;
    check_eq(
        roman_cologne.divisions[0].name.as_str(),
        "Colonia Claudia Ara Agrippinensium",
        "Roman-era Cologne civitas",
    )?;

    let medieval_cologne = map
        .province_data_at("cologne", 1200)
        .ok_or_else(|| "cologne has no data at year 1200".to_owned())?;
    check_eq(
        medieval_cologne.country.as_deref(),
        Some("electorate_of_cologne"),
        "medieval Cologne country",
    )?;
    check_eq(
        medieval_cologne.culture.as_deref(),
        Some("germanic"),
        "medieval Cologne culture",
    )?;
    check_eq(
        medieval_cologne.religion.as_deref(),
        Some("catholic"),
        "medieval Cologne religion",
    )?;
    check_eq(
        medieval_cologne.divisions[0].kind.as_str(),
        "electorate",
        "medieval Cologne division kind",
    )?;
    check_eq(
        medieval_cologne.divisions[0].local_kind.as_deref(),
        Some("kurfuerstentum"),
        "medieval Cologne local kind",
    )?;

    let early_berlin = map
        .province_data_at("berlin", 1700)
        .ok_or_else(|| "berlin has no data at year 1700".to_owned())?;
    check_eq(
        early_berlin.country.as_deref(),
        Some("kingdom_of_prussia"),
        "early-modern Berlin country",
    )?;
    check_eq(
        early_berlin.religion.as_deref(),
        Some("protestant"),
        "early-modern Berlin religion",
    )?;

    let medieval_luxembourg = map
        .province_data_at("luxembourg", 1200)
        .ok_or_else(|| "luxembourg has no data at year 1200".to_owned())?;
    check_eq(
        medieval_luxembourg.country.as_deref(),
        Some("county_of_luxembourg"),
        "medieval Luxembourg country",
    )?;
    check_eq(
        medieval_luxembourg.culture.as_deref(),
        Some("luxembourgish"),
        "medieval Luxembourg culture",
    )?;
    check_eq(
        medieval_luxembourg.religion.as_deref(),
        Some("catholic"),
        "medieval Luxembourg religion",
    )?;
    check_eq(
        medieval_luxembourg.divisions[0].kind.as_str(),
        "county",
        "medieval Luxembourg division kind",
    )?;

    let medieval_hovedstaden = map
        .province_data_at("hovedstaden", 1200)
        .ok_or_else(|| "hovedstaden has no data at year 1200".to_owned())?;
    check_eq(
        medieval_hovedstaden.country.as_deref(),
        Some("denmark"),
        "medieval Capital Region country",
    )?;
    check_eq(
        medieval_hovedstaden.religion.as_deref(),
        Some("catholic"),
        "medieval Capital Region religion",
    )?;
    check_eq(
        medieval_hovedstaden.divisions[0].kind.as_str(),
        "kingdom",
        "medieval Capital Region division kind",
    )?;

    let early_hovedstaden = map
        .province_data_at("hovedstaden", 1600)
        .ok_or_else(|| "hovedstaden has no data at year 1600".to_owned())?;
    check_eq(
        early_hovedstaden.country.as_deref(),
        Some("denmark_norway"),
        "early-modern Capital Region country",
    )?;
    check_eq(
        early_hovedstaden.religion.as_deref(),
        Some("lutheran"),
        "early-modern Capital Region religion",
    )?;
    check_eq(
        early_hovedstaden.divisions[0].local_kind.as_deref(),
        Some("amt"),
        "early-modern Danish amt",
    )?;
    check_eq(
        early_hovedstaden.divisions[0].name.as_str(),
        "Copenhagen County",
        "early-modern Capital Region name",
    )?;
    for (key, expected) in [
        ("hovedstaden", "Copenhagen County"),
        ("sjaelland", "Roskilde County"),
        ("syddanmark", "Vejle County"),
        ("midtjylland", "Viborg County"),
        ("nordjylland", "Aalborg County"),
    ] {
        let data = map
            .province_data_at(key, 1600)
            .ok_or_else(|| format!("{key} has no data at year 1600"))?;
        check_eq(
            data.divisions[0].name.as_str(),
            expected,
            &format!("{key} early-modern era name"),
        )?;
    }

    let modern_brussels = map
        .province_data("brussels")
        .ok_or_else(|| "brussels has no province data".to_owned())?;
    check_eq(
        modern_brussels.country.as_deref(),
        Some("belgium"),
        "modern brussels country",
    )?;
    check_eq(
        modern_brussels.culture.as_deref(),
        Some("belgian"),
        "modern brussels culture",
    )?;
    check_eq(
        modern_brussels.inhabitants,
        Some(1_270_000),
        "modern brussels inhabitants",
    )?;
    check_eq(
        modern_brussels.divisions[0].local_kind.as_deref(),
        Some("gemeente/commune"),
        "Brussels bilingual local kind",
    )?;
    check_eq(
        modern_brussels.divisions[0].role.as_deref(),
        Some("national-capital"),
        "Brussels city role",
    )?;

    let modern_luxembourg = map
        .province_data("luxembourg")
        .ok_or_else(|| "luxembourg has no province data".to_owned())?;
    check_eq(
        modern_luxembourg.country.as_deref(),
        Some("luxembourg"),
        "modern Luxembourg country",
    )?;
    check_eq(
        modern_luxembourg.culture.as_deref(),
        Some("luxembourgish"),
        "modern Luxembourg culture",
    )?;
    check_eq(
        modern_luxembourg.religion.as_deref(),
        Some("secular"),
        "modern Luxembourg religion",
    )?;
    check_eq(
        modern_luxembourg.inhabitants,
        Some(660_000),
        "modern Luxembourg inhabitants",
    )?;
    check_eq(
        modern_luxembourg.property("nuts2021"),
        Some("LU00"),
        "Luxembourg NUTS property",
    )?;
    check_eq(
        modern_luxembourg.divisions.len(),
        4,
        "modern Luxembourg divisions",
    )?;
    check_eq(
        modern_luxembourg.divisions[0].local_kind.as_deref(),
        Some("commune"),
        "Luxembourg commune local kind",
    )?;
    check_eq(
        modern_luxembourg.divisions[0].role.as_deref(),
        Some("national-capital"),
        "Luxembourg city role",
    )?;
    check_eq(
        modern_luxembourg.divisions[0].localized_name("lb"),
        Some("Lëtzebuerg"),
        "Luxembourg city endonym",
    )?;

    let modern_berlin = map
        .province_data("berlin")
        .ok_or_else(|| "berlin has no province data".to_owned())?;
    check_eq(
        modern_berlin.country.as_deref(),
        Some("germany"),
        "modern Berlin country",
    )?;
    check_eq(
        modern_berlin.culture.as_deref(),
        Some("german"),
        "modern Berlin culture",
    )?;
    check_eq(
        modern_berlin.religion.as_deref(),
        Some("secular"),
        "modern Berlin religion",
    )?;
    check_eq(
        modern_berlin.inhabitants,
        Some(3_870_000),
        "modern Berlin inhabitants",
    )?;
    check_eq(
        modern_berlin.property("nuts2021"),
        Some("DE30"),
        "Berlin NUTS property",
    )?;
    check_eq(
        modern_berlin.divisions[0].role.as_deref(),
        Some("national-capital"),
        "Berlin city role",
    )?;
    check_eq(
        modern_berlin.divisions[0].local_kind.as_deref(),
        Some("stadt"),
        "German city local kind",
    )?;

    let modern_upper_bavaria = map
        .province_data("upper_bavaria")
        .ok_or_else(|| "upper_bavaria has no province data".to_owned())?;
    check_eq(
        modern_upper_bavaria.country.as_deref(),
        Some("germany"),
        "modern Upper Bavaria country",
    )?;
    check_eq(
        modern_upper_bavaria.inhabitants,
        Some(4_720_000),
        "modern Upper Bavaria inhabitants",
    )?;
    check_eq(
        modern_upper_bavaria.property("nuts2021"),
        Some("DE21"),
        "Upper Bavaria NUTS property",
    )?;
    check_eq(
        modern_upper_bavaria.divisions[0].localized_name("en"),
        Some("Munich"),
        "Munich English division name",
    )?;
    check_eq(
        modern_upper_bavaria.divisions[0].role.as_deref(),
        Some("state-capital"),
        "Munich city role",
    )?;

    let modern_hovedstaden = map
        .province_data("hovedstaden")
        .ok_or_else(|| "hovedstaden has no province data".to_owned())?;
    check_eq(
        modern_hovedstaden.country.as_deref(),
        Some("denmark"),
        "modern Capital Region country",
    )?;
    check_eq(
        modern_hovedstaden.culture.as_deref(),
        Some("danish"),
        "modern Capital Region culture",
    )?;
    check_eq(
        modern_hovedstaden.religion.as_deref(),
        Some("secular"),
        "modern Capital Region religion",
    )?;
    check_eq(
        modern_hovedstaden.inhabitants,
        Some(1_870_000),
        "modern Capital Region inhabitants",
    )?;
    check_eq(
        modern_hovedstaden.property("nuts2021"),
        Some("DK01"),
        "Capital Region NUTS property",
    )?;
    check_eq(
        modern_hovedstaden.divisions.len(),
        4,
        "modern Capital Region divisions",
    )?;
    check_eq(
        modern_hovedstaden.divisions[0].local_kind.as_deref(),
        Some("kommune"),
        "Danish municipality local kind",
    )?;
    check_eq(
        modern_hovedstaden.divisions[0].name.as_str(),
        "København",
        "Copenhagen local name",
    )?;
    check_eq(
        modern_hovedstaden.divisions[0].localized_name("en"),
        Some("Copenhagen"),
        "Copenhagen English division name",
    )?;
    check_eq(
        modern_hovedstaden.divisions[0].role.as_deref(),
        Some("national-capital"),
        "Copenhagen city role",
    )?;

    let modern_warsaw_capital = map
        .province_data("warsaw_capital")
        .ok_or_else(|| "warsaw_capital has no province data".to_owned())?;
    check_eq(
        modern_warsaw_capital.country.as_deref(),
        Some("poland"),
        "modern Warsaw Capital Region country",
    )?;
    check_eq(
        modern_warsaw_capital.culture.as_deref(),
        Some("polish"),
        "modern Warsaw Capital Region culture",
    )?;
    check_eq(
        modern_warsaw_capital.religion.as_deref(),
        Some("secular"),
        "modern Warsaw Capital Region religion",
    )?;
    check_eq(
        modern_warsaw_capital.inhabitants,
        Some(3_110_000),
        "modern Warsaw Capital Region inhabitants",
    )?;
    check_eq(
        modern_warsaw_capital.property("nuts2021"),
        Some("PL91"),
        "Warsaw Capital Region NUTS property",
    )?;
    check_eq(
        modern_warsaw_capital.divisions.len(),
        4,
        "modern Warsaw Capital Region divisions",
    )?;
    check_eq(
        modern_warsaw_capital.divisions[0].name.as_str(),
        "Warszawa",
        "Warsaw local name",
    )?;
    check_eq(
        modern_warsaw_capital.divisions[0].localized_name("en"),
        Some("Warsaw"),
        "Warsaw English division name",
    )?;
    check_eq(
        modern_warsaw_capital.divisions[0].local_kind.as_deref(),
        Some("miasto"),
        "Polish city local kind",
    )?;
    check_eq(
        modern_warsaw_capital.divisions[0].role.as_deref(),
        Some("national-capital"),
        "Warsaw city role",
    )?;

    let medieval_lesser_poland = map
        .province_data_at("lesser_poland", 1200)
        .ok_or_else(|| "lesser_poland has no data at year 1200".to_owned())?;
    check_eq(
        medieval_lesser_poland.country.as_deref(),
        Some("kingdom_of_poland"),
        "medieval Lesser Poland country",
    )?;
    check_eq(
        medieval_lesser_poland.culture.as_deref(),
        Some("slavic"),
        "medieval Lesser Poland culture",
    )?;
    check_eq(
        medieval_lesser_poland.religion.as_deref(),
        Some("catholic"),
        "medieval Lesser Poland religion",
    )?;

    let early_silesia = map
        .province_data_at("silesia", 1700)
        .ok_or_else(|| "silesia has no data at year 1700".to_owned())?;
    check_eq(
        early_silesia.country.as_deref(),
        Some("kingdom_of_prussia"),
        "early-modern Silesia country",
    )?;
    check_eq(
        early_silesia.religion.as_deref(),
        Some("catholic"),
        "early-modern Silesia religion",
    )?;

    let neighbours = |key: &str| -> Result<Vec<String>, String> {
        let id = province(&map, key)?;
        let province = map
            .province(id)
            .ok_or_else(|| format!("missing province data for `{key}`"))?;
        Ok(province
            .neighbors
            .iter()
            .map(|neighbor| map.province(*neighbor).unwrap().key.clone())
            .collect())
    };

    // Lock the whole neighbour graph: shared-edge land borders between all
    // 84 land provinces, links across straits and sea zones, enclave holes
    // (Brussels, Antwerp, Berlin, Bremen, and the Polish NUTS holes) and the
    // shared seams of the five sea zones.
    let topology: &[(&str, &[&str])] = &[
        (
            "north_sea",
            &[
                "baltic_sea",
                "kattegat",
                "midtjylland",
                "noord_holland",
                "nordjylland",
                "skagerrak",
                "syddanmark",
                "wadden_sea",
                "west_vlaanderen",
                "zeeland",
                "zuid_holland",
            ],
        ),
        (
            "wadden_sea",
            &[
                "baltic_sea",
                "friesland",
                "groningen",
                "noord_holland",
                "north_sea",
                "schleswig_holstein",
                "weser_ems",
            ],
        ),
        ("skagerrak", &["kattegat", "nordjylland", "north_sea"]),
        (
            "kattegat",
            &[
                "baltic_sea",
                "hovedstaden",
                "midtjylland",
                "nordjylland",
                "north_sea",
                "sjaelland",
                "skagerrak",
            ],
        ),
        (
            "baltic_sea",
            &[
                "hovedstaden",
                "kattegat",
                "mecklenburg_vorpommern",
                "north_sea",
                "pomerania",
                "schleswig_holstein",
                "sjaelland",
                "syddanmark",
                "wadden_sea",
                "warmia_masuria",
                "west_pomerania",
            ],
        ),
        (
            "groningen",
            &["drenthe", "friesland", "wadden_sea", "weser_ems"],
        ),
        (
            "friesland",
            &[
                "drenthe",
                "flevoland",
                "groningen",
                "noord_holland",
                "overijssel",
                "wadden_sea",
            ],
        ),
        (
            "drenthe",
            &["friesland", "groningen", "overijssel", "weser_ems"],
        ),
        (
            "overijssel",
            &[
                "drenthe",
                "flevoland",
                "friesland",
                "gelderland",
                "muenster",
                "weser_ems",
            ],
        ),
        (
            "flevoland",
            &[
                "friesland",
                "gelderland",
                "noord_holland",
                "overijssel",
                "utrecht",
            ],
        ),
        (
            "gelderland",
            &[
                "duesseldorf",
                "flevoland",
                "limburg",
                "muenster",
                "noord_brabant",
                "overijssel",
                "utrecht",
                "zuid_holland",
            ],
        ),
        (
            "utrecht",
            &["flevoland", "gelderland", "noord_holland", "zuid_holland"],
        ),
        (
            "noord_holland",
            &[
                "flevoland",
                "friesland",
                "north_sea",
                "utrecht",
                "wadden_sea",
                "zuid_holland",
            ],
        ),
        (
            "zuid_holland",
            &[
                "gelderland",
                "noord_brabant",
                "noord_holland",
                "north_sea",
                "utrecht",
                "zeeland",
            ],
        ),
        (
            "zeeland",
            &[
                "antwerpen",
                "noord_brabant",
                "north_sea",
                "oost_vlaanderen",
                "west_vlaanderen",
                "zuid_holland",
            ],
        ),
        (
            "noord_brabant",
            &[
                "antwerpen",
                "gelderland",
                "limburg",
                "limburg_be",
                "zeeland",
                "zuid_holland",
            ],
        ),
        (
            "limburg",
            &[
                "cologne",
                "duesseldorf",
                "gelderland",
                "liege",
                "limburg_be",
                "noord_brabant",
            ],
        ),
        (
            "antwerpen",
            &[
                "limburg_be",
                "noord_brabant",
                "oost_vlaanderen",
                "vlaams_brabant",
                "zeeland",
            ],
        ),
        (
            "limburg_be",
            &[
                "antwerpen",
                "liege",
                "limburg",
                "noord_brabant",
                "vlaams_brabant",
            ],
        ),
        (
            "oost_vlaanderen",
            &[
                "antwerpen",
                "hainaut",
                "vlaams_brabant",
                "west_vlaanderen",
                "zeeland",
            ],
        ),
        (
            "vlaams_brabant",
            &[
                "antwerpen",
                "brabant_wallon",
                "brussels",
                "hainaut",
                "liege",
                "limburg_be",
                "oost_vlaanderen",
            ],
        ),
        (
            "west_vlaanderen",
            &["hainaut", "north_sea", "oost_vlaanderen", "zeeland"],
        ),
        (
            "brabant_wallon",
            &["hainaut", "liege", "namur", "vlaams_brabant"],
        ),
        (
            "hainaut",
            &[
                "brabant_wallon",
                "namur",
                "oost_vlaanderen",
                "vlaams_brabant",
                "west_vlaanderen",
            ],
        ),
        (
            "liege",
            &[
                "brabant_wallon",
                "cologne",
                "limburg",
                "limburg_be",
                "luxembourg",
                "luxembourg_be",
                "namur",
                "trier",
                "vlaams_brabant",
            ],
        ),
        ("luxembourg_be", &["liege", "luxembourg", "namur"]),
        (
            "namur",
            &["brabant_wallon", "hainaut", "liege", "luxembourg_be"],
        ),
        ("brussels", &["vlaams_brabant"]),
        (
            "luxembourg",
            &["liege", "luxembourg_be", "saarland", "trier"],
        ),
        ("hovedstaden", &["baltic_sea", "kattegat", "sjaelland"]),
        (
            "sjaelland",
            &["baltic_sea", "hovedstaden", "kattegat", "syddanmark"],
        ),
        (
            "syddanmark",
            &[
                "baltic_sea",
                "midtjylland",
                "north_sea",
                "schleswig_holstein",
                "sjaelland",
            ],
        ),
        (
            "midtjylland",
            &["kattegat", "nordjylland", "north_sea", "syddanmark"],
        ),
        (
            "nordjylland",
            &["kattegat", "midtjylland", "north_sea", "skagerrak"],
        ),
        (
            "weser_ems",
            &[
                "bremen",
                "detmold",
                "drenthe",
                "groningen",
                "hanover",
                "lueneburg",
                "muenster",
                "overijssel",
                "wadden_sea",
            ],
        ),
        (
            "schleswig_holstein",
            &[
                "baltic_sea",
                "hamburg",
                "lueneburg",
                "mecklenburg_vorpommern",
                "syddanmark",
                "wadden_sea",
            ],
        ),
        ("hamburg", &["lueneburg", "schleswig_holstein"]),
        (
            "lueneburg",
            &[
                "brandenburg",
                "bremen",
                "brunswick",
                "hamburg",
                "hanover",
                "mecklenburg_vorpommern",
                "saxony_anhalt",
                "schleswig_holstein",
                "weser_ems",
            ],
        ),
        (
            "hanover",
            &["bremen", "brunswick", "detmold", "lueneburg", "weser_ems"],
        ),
        (
            "brunswick",
            &[
                "detmold",
                "hanover",
                "kassel",
                "lueneburg",
                "saxony_anhalt",
                "thuringia",
            ],
        ),
        ("bremen", &["hanover", "lueneburg", "weser_ems"]),
        (
            "mecklenburg_vorpommern",
            &[
                "baltic_sea",
                "brandenburg",
                "lueneburg",
                "schleswig_holstein",
                "west_pomerania",
            ],
        ),
        (
            "brandenburg",
            &[
                "berlin",
                "dresden",
                "leipzig",
                "lubusz",
                "lueneburg",
                "mecklenburg_vorpommern",
                "saxony_anhalt",
                "west_pomerania",
            ],
        ),
        ("berlin", &["brandenburg"]),
        (
            "saxony_anhalt",
            &[
                "brandenburg",
                "brunswick",
                "leipzig",
                "lueneburg",
                "thuringia",
            ],
        ),
        (
            "leipzig",
            &[
                "brandenburg",
                "chemnitz",
                "dresden",
                "saxony_anhalt",
                "thuringia",
            ],
        ),
        (
            "dresden",
            &[
                "brandenburg",
                "chemnitz",
                "leipzig",
                "lower_silesia",
                "lubusz",
            ],
        ),
        (
            "chemnitz",
            &["dresden", "leipzig", "thuringia", "upper_franconia"],
        ),
        (
            "thuringia",
            &[
                "brunswick",
                "chemnitz",
                "kassel",
                "leipzig",
                "lower_franconia",
                "saxony_anhalt",
                "upper_franconia",
            ],
        ),
        (
            "duesseldorf",
            &["arnsberg", "cologne", "gelderland", "limburg", "muenster"],
        ),
        (
            "cologne",
            &[
                "arnsberg",
                "duesseldorf",
                "koblenz",
                "liege",
                "limburg",
                "trier",
            ],
        ),
        (
            "arnsberg",
            &[
                "cologne",
                "detmold",
                "duesseldorf",
                "giessen",
                "kassel",
                "koblenz",
                "muenster",
            ],
        ),
        (
            "muenster",
            &[
                "arnsberg",
                "detmold",
                "duesseldorf",
                "gelderland",
                "overijssel",
                "weser_ems",
            ],
        ),
        (
            "detmold",
            &[
                "arnsberg",
                "brunswick",
                "hanover",
                "kassel",
                "muenster",
                "weser_ems",
            ],
        ),
        (
            "kassel",
            &[
                "arnsberg",
                "brunswick",
                "darmstadt",
                "detmold",
                "giessen",
                "lower_franconia",
                "thuringia",
            ],
        ),
        ("giessen", &["arnsberg", "darmstadt", "kassel", "koblenz"]),
        (
            "darmstadt",
            &[
                "giessen",
                "karlsruhe",
                "kassel",
                "koblenz",
                "lower_franconia",
                "rhenish_hesse_palatinate",
            ],
        ),
        (
            "rhenish_hesse_palatinate",
            &["darmstadt", "karlsruhe", "koblenz", "saarland"],
        ),
        (
            "koblenz",
            &[
                "arnsberg",
                "cologne",
                "darmstadt",
                "giessen",
                "rhenish_hesse_palatinate",
                "saarland",
                "trier",
            ],
        ),
        (
            "trier",
            &["cologne", "koblenz", "liege", "luxembourg", "saarland"],
        ),
        (
            "saarland",
            &["koblenz", "luxembourg", "rhenish_hesse_palatinate", "trier"],
        ),
        (
            "karlsruhe",
            &[
                "darmstadt",
                "freiburg",
                "lower_franconia",
                "rhenish_hesse_palatinate",
                "stuttgart",
                "tuebingen",
            ],
        ),
        (
            "stuttgart",
            &[
                "karlsruhe",
                "lower_franconia",
                "middle_franconia",
                "swabia",
                "tuebingen",
            ],
        ),
        ("freiburg", &["karlsruhe", "tuebingen"]),
        (
            "tuebingen",
            &["freiburg", "karlsruhe", "stuttgart", "swabia"],
        ),
        (
            "swabia",
            &[
                "middle_franconia",
                "stuttgart",
                "tuebingen",
                "upper_bavaria",
            ],
        ),
        (
            "middle_franconia",
            &[
                "lower_franconia",
                "stuttgart",
                "swabia",
                "upper_bavaria",
                "upper_franconia",
                "upper_palatinate",
            ],
        ),
        (
            "lower_franconia",
            &[
                "darmstadt",
                "karlsruhe",
                "kassel",
                "middle_franconia",
                "stuttgart",
                "thuringia",
                "upper_franconia",
            ],
        ),
        (
            "upper_franconia",
            &[
                "chemnitz",
                "lower_franconia",
                "middle_franconia",
                "thuringia",
                "upper_palatinate",
            ],
        ),
        (
            "upper_palatinate",
            &[
                "lower_bavaria",
                "middle_franconia",
                "upper_bavaria",
                "upper_franconia",
            ],
        ),
        ("lower_bavaria", &["upper_bavaria", "upper_palatinate"]),
        (
            "upper_bavaria",
            &[
                "lower_bavaria",
                "middle_franconia",
                "swabia",
                "upper_palatinate",
            ],
        ),
        (
            "west_pomerania",
            &[
                "baltic_sea",
                "brandenburg",
                "greater_poland",
                "lubusz",
                "mecklenburg_vorpommern",
                "pomerania",
            ],
        ),
        (
            "lubusz",
            &[
                "brandenburg",
                "dresden",
                "greater_poland",
                "lower_silesia",
                "west_pomerania",
            ],
        ),
        (
            "greater_poland",
            &[
                "kuyavia_pomerania",
                "lodz",
                "lower_silesia",
                "lubusz",
                "opole",
                "pomerania",
                "west_pomerania",
            ],
        ),
        (
            "kuyavia_pomerania",
            &[
                "greater_poland",
                "lodz",
                "mazovia",
                "pomerania",
                "warmia_masuria",
            ],
        ),
        (
            "pomerania",
            &[
                "baltic_sea",
                "greater_poland",
                "kuyavia_pomerania",
                "warmia_masuria",
                "west_pomerania",
            ],
        ),
        (
            "warmia_masuria",
            &[
                "baltic_sea",
                "kuyavia_pomerania",
                "mazovia",
                "podlasie",
                "pomerania",
            ],
        ),
        ("podlasie", &["lublin", "mazovia", "warmia_masuria"]),
        ("warsaw_capital", &["mazovia"]),
        (
            "mazovia",
            &[
                "holy_cross",
                "kuyavia_pomerania",
                "lodz",
                "lublin",
                "podlasie",
                "warmia_masuria",
                "warsaw_capital",
            ],
        ),
        (
            "lodz",
            &[
                "greater_poland",
                "holy_cross",
                "kuyavia_pomerania",
                "mazovia",
                "opole",
                "silesia",
            ],
        ),
        (
            "lublin",
            &["holy_cross", "mazovia", "podlasie", "subcarpathia"],
        ),
        (
            "lower_silesia",
            &["dresden", "greater_poland", "lubusz", "opole"],
        ),
        (
            "opole",
            &["greater_poland", "lodz", "lower_silesia", "silesia"],
        ),
        ("silesia", &["holy_cross", "lesser_poland", "lodz", "opole"]),
        ("lesser_poland", &["holy_cross", "silesia", "subcarpathia"]),
        (
            "holy_cross",
            &[
                "lesser_poland",
                "lodz",
                "lublin",
                "mazovia",
                "silesia",
                "subcarpathia",
            ],
        ),
        ("subcarpathia", &["holy_cross", "lesser_poland", "lublin"]),
    ];
    for &(key, expected) in topology {
        let mut actual = neighbours(key)?;
        actual.sort();
        let expected: Vec<String> = expected.iter().map(|key| (*key).to_owned()).collect();
        check_eq(actual, expected, &format!("neighbours of {key}"))?;
    }

    // Extra rings belong to their province and need no separate link: Texel
    // and the Wadden islands, Zeeland's delta, Belgian exclaves, the German
    // and Danish islands (including Rügen, Sylt, Fehmarn and Bornholm),
    // detached rings in the Netherlands, Belgium, Denmark and Germany, and
    // the Hel peninsula and NUTS exclave rings of Polish Pomerania, Silesia,
    // Mazovia and the Warsaw Capital Region.
    let ring_count = |key: &str| map.province_by_key(key).map(|p| p.polygons.len());
    for (key, expected) in [
        ("north_sea", 1),
        ("wadden_sea", 1),
        ("skagerrak", 1),
        ("kattegat", 1),
        ("baltic_sea", 1),
        ("groningen", 3),
        ("friesland", 6),
        ("drenthe", 1),
        ("overijssel", 1),
        ("flevoland", 1),
        ("gelderland", 1),
        ("utrecht", 1),
        ("noord_holland", 2),
        ("zuid_holland", 1),
        ("zeeland", 3),
        ("noord_brabant", 1),
        ("limburg", 1),
        ("antwerpen", 2),
        ("limburg_be", 2),
        ("oost_vlaanderen", 1),
        ("vlaams_brabant", 1),
        ("west_vlaanderen", 1),
        ("brabant_wallon", 1),
        ("hainaut", 2),
        ("liege", 1),
        ("luxembourg_be", 1),
        ("namur", 1),
        ("brussels", 1),
        ("luxembourg", 1),
        ("hovedstaden", 8),
        ("sjaelland", 22),
        ("syddanmark", 33),
        ("midtjylland", 14),
        ("nordjylland", 7),
        ("weser_ems", 10),
        ("schleswig_holstein", 18),
        ("hamburg", 3),
        ("lueneburg", 1),
        ("hanover", 1),
        ("brunswick", 1),
        ("bremen", 3),
        ("mecklenburg_vorpommern", 10),
        ("brandenburg", 2),
        ("berlin", 1),
        ("saxony_anhalt", 1),
        ("leipzig", 1),
        ("dresden", 2),
        ("chemnitz", 1),
        ("thuringia", 1),
        ("duesseldorf", 1),
        ("cologne", 1),
        ("arnsberg", 1),
        ("muenster", 1),
        ("detmold", 1),
        ("kassel", 1),
        ("giessen", 1),
        ("darmstadt", 1),
        ("rhenish_hesse_palatinate", 1),
        ("koblenz", 1),
        ("trier", 1),
        ("saarland", 1),
        ("karlsruhe", 1),
        ("stuttgart", 2),
        ("freiburg", 3),
        ("tuebingen", 1),
        ("swabia", 1),
        ("middle_franconia", 1),
        ("lower_franconia", 2),
        ("upper_franconia", 1),
        ("upper_palatinate", 1),
        ("lower_bavaria", 1),
        ("upper_bavaria", 1),
        ("west_pomerania", 1),
        ("lubusz", 1),
        ("greater_poland", 1),
        ("kuyavia_pomerania", 1),
        ("pomerania", 3),
        ("warmia_masuria", 1),
        ("podlasie", 1),
        ("warsaw_capital", 2),
        ("mazovia", 3),
        ("lodz", 1),
        ("lublin", 1),
        ("lower_silesia", 1),
        ("opole", 1),
        ("silesia", 2),
        ("lesser_poland", 1),
        ("holy_cross", 1),
        ("subcarpathia", 1),
    ] {
        check_eq(
            ring_count(key),
            Some(expected),
            &format!("{key} ring count"),
        )?;
    }

    // Brussels is a real hole cut out of Flemish Brabant.  Its ring matches
    // the Brussels polygon, and the shared hole edges make the two provinces
    // neighbours without a link.
    let vlaams_brabant = map
        .province_by_key("vlaams_brabant")
        .ok_or_else(|| "vlaams_brabant missing".to_owned())?;
    let brussels = map
        .province_by_key("brussels")
        .ok_or_else(|| "brussels missing".to_owned())?;
    check_eq(vlaams_brabant.holes.len(), 1, "vlaams_brabant hole count")?;
    check_eq(
        vlaams_brabant.holes[0].outer,
        0,
        "vlaams_brabant hole outer ring",
    )?;
    check_eq(
        &vlaams_brabant.holes[0].ring,
        &brussels.polygons[0],
        "Brussels hole ring",
    )?;
    // Noord-Brabant cuts out the Antwerp exclave ring (Baarle-Hertog) so the
    // later Antwerpen polygon fills a hole instead of overlapping land.
    let noord_brabant = map
        .province_by_key("noord_brabant")
        .ok_or_else(|| "noord_brabant missing".to_owned())?;
    let antwerpen = map
        .province_by_key("antwerpen")
        .ok_or_else(|| "antwerpen missing".to_owned())?;
    check_eq(noord_brabant.holes.len(), 1, "noord_brabant hole count")?;
    check_eq(
        noord_brabant.holes[0].outer,
        0,
        "noord_brabant hole outer ring",
    )?;
    check_eq(
        &noord_brabant.holes[0].ring,
        &antwerpen.polygons[1],
        "Antwerp exclave hole ring",
    )?;
    // Berlin fills the hole cut out of Brandenburg; Bremen's small exclave
    // ring fills the hole cut out of Lüneburg.  NUTS2's small exclave rings
    // use the same mechanism in Leipzig, Chemnitz, Karlsruhe, Middle
    // Franconia, and the Polish holes shared by Mazovia, the Warsaw Capital
    // Region, Kuyavia-Pomerania and Lesser Poland.
    let brandenburg = map
        .province_by_key("brandenburg")
        .ok_or_else(|| "brandenburg missing".to_owned())?;
    let berlin = map
        .province_by_key("berlin")
        .ok_or_else(|| "berlin missing".to_owned())?;
    check_eq(brandenburg.holes.len(), 1, "Brandenburg hole count")?;
    check_eq(brandenburg.holes[0].outer, 0, "Brandenburg hole outer ring")?;
    check_eq(
        brandenburg.holes[0].ring.len(),
        berlin.polygons[0].len(),
        "Berlin hole and polygon point count",
    )?;
    let lueneburg = map
        .province_by_key("lueneburg")
        .ok_or_else(|| "lueneburg missing".to_owned())?;
    let bremen = map
        .province_by_key("bremen")
        .ok_or_else(|| "bremen missing".to_owned())?;
    check_eq(lueneburg.holes.len(), 1, "Lüneburg hole count")?;
    check_eq(
        lueneburg.holes[0].ring.len(),
        bremen.polygons[2].len(),
        "Bremen hole and polygon point count",
    )?;
    let hole_count = |key: &str| map.province_by_key(key).map(|p| p.holes.len());
    for (key, expected) in [
        ("vlaams_brabant", 1),
        ("noord_brabant", 1),
        ("schleswig_holstein", 1),
        ("lueneburg", 1),
        ("brandenburg", 1),
        ("leipzig", 1),
        ("chemnitz", 1),
        ("karlsruhe", 1),
        ("middle_franconia", 1),
        ("brussels", 0),
        ("antwerpen", 0),
        ("berlin", 0),
        ("hamburg", 0),
        ("bremen", 0),
        ("luxembourg", 0),
        ("kuyavia_pomerania", 1),
        ("warsaw_capital", 1),
        ("mazovia", 2),
        ("lesser_poland", 1),
    ] {
        check_eq(
            hole_count(key),
            Some(expected),
            &format!("{key} hole count"),
        )?;
    }

    let mut campaign = Campaign::new(map);
    let groningen_id = province(campaign.map(), "groningen")?;
    let friesland_id = province(campaign.map(), "friesland")?;
    let drenthe_id = province(campaign.map(), "drenthe")?;
    let overijssel_id = province(campaign.map(), "overijssel")?;
    let flevoland_id = province(campaign.map(), "flevoland")?;
    let gelderland_id = province(campaign.map(), "gelderland")?;
    let utrecht_id = province(campaign.map(), "utrecht")?;
    let noord_holland_id = province(campaign.map(), "noord_holland")?;
    let zuid_holland_id = province(campaign.map(), "zuid_holland")?;
    let zeeland_id = province(campaign.map(), "zeeland")?;
    let noord_brabant_id = province(campaign.map(), "noord_brabant")?;
    let limburg_id = province(campaign.map(), "limburg")?;
    let north_sea_id = province(campaign.map(), "north_sea")?;
    let antwerpen_id = province(campaign.map(), "antwerpen")?;
    let limburg_be_id = province(campaign.map(), "limburg_be")?;
    let oost_vlaanderen_id = province(campaign.map(), "oost_vlaanderen")?;
    let vlaams_brabant_id = province(campaign.map(), "vlaams_brabant")?;
    let brussels_id = province(campaign.map(), "brussels")?;
    let weser_ems_id = province(campaign.map(), "weser_ems")?;
    let lueneburg_id = province(campaign.map(), "lueneburg")?;
    let schleswig_holstein_id = province(campaign.map(), "schleswig_holstein")?;
    let hovedstaden_id = province(campaign.map(), "hovedstaden")?;
    let luxembourg_id = province(campaign.map(), "luxembourg")?;
    let berlin_id = province(campaign.map(), "berlin")?;
    let upper_bavaria_id = province(campaign.map(), "upper_bavaria")?;

    let engine = ScriptEngine::new().map_err(|error| error.to_string())?;

    // map.scm is a sandboxed Scheme program: helpers, macros, SRFI-1 and
    // (ice-9 match) work, and its final value is validated as map data.
    let program_map = engine
        .load_map_source(
            r#"
(define-syntax-rule (scaled n) (* 2 n))
(define (choose xs) (car (delete-duplicates xs)))
(let ((n 21))
  (match (list 'alpha n)
    (('alpha value)
     `(map
        (name "Sandbox Map")
        (size 100 100)
        (province alpha
          (name "Alpha")
          (kind land)
          (culture ,(choose '(latin latin dutch)))
          (inhabitants ,(scaled value))
          (polygon 0 0 100 0 100 100 0 100))))))
"#,
        )
        .map_err(|error| format!("sandboxed map program failed: {error}"))?;
    check_eq(program_map.name(), "Sandbox Map", "sandbox map name")?;
    check_eq(
        program_map
            .province_data("alpha")
            .and_then(|data| data.culture.as_deref()),
        Some("latin"),
        "sandbox map culture from SRFI-1 helper",
    )?;
    check_eq(
        program_map
            .province_data("alpha")
            .and_then(|data| data.inhabitants),
        Some(42),
        "sandbox map computed inhabitants",
    )?;

    // The static data path is still fast and keeps source line numbers.
    let static_error = engine
        .load_map_source(
            r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 5 5 10 10)))"#,
        )
        .unwrap_err();
    check_eq(static_error.line, Some(6), "static map error line")?;
    check(
        static_error.to_string().contains("zero area"),
        format!("static map error lost its reason: {static_error}"),
    )?;

    // File, process and clock bindings are absent from the map sandbox.
    let escaped =
        std::env::temp_dir().join(format!("kortr-sandbox-escaped-{}", std::process::id()));
    for source in [
        r#"(open-input-file "/etc/passwd")"#.to_owned(),
        format!(r#"(system "touch {}")"#, escaped.display()),
        "(get-internal-real-time)".to_owned(),
    ] {
        let error = engine.load_map_source(&source).unwrap_err();
        check(
            error.to_string().contains("map program failed"),
            format!("forbidden map operation was not rejected: {error}"),
        )?;
    }
    check(
        !escaped.exists(),
        "sandboxed map program executed a shell command",
    )?;

    // Infinite programs are stopped by the sandbox time limit.
    let timeout_error = engine.load_map_source("(let loop () (loop))").unwrap_err();
    check(
        timeout_error.to_string().contains("map program failed"),
        format!("infinite map program was not stopped: {timeout_error}"),
    )?;

    // The runtime and static path still work after a rejected program.
    let after_rejection = engine
        .load_map_source(
            r#"'(map
  (size 10 10)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
        )
        .map_err(|error| format!("map load after sandbox errors failed: {error}"))?;
    check_eq(after_rejection.len(), 1, "map load after sandbox errors")?;

    // A rules file that never defines (kortr scenario) gets a clear error.
    let no_module_rules =
        std::env::temp_dir().join(format!("kortr-no-module-{}.scm", std::process::id()));
    std::fs::write(&no_module_rules, "(define (setup) #t)\n")
        .map_err(|error| format!("could not write no-module rules test file: {error}"))?;
    let result = engine.load_scenario(&mut campaign, &no_module_rules);
    let _ = std::fs::remove_file(&no_module_rules);
    let error = result
        .err()
        .ok_or_else(|| "a rules file without (kortr scenario) was accepted".to_owned())?;
    check(
        error
            .to_string()
            .contains("does not define the (kortr scenario) module"),
        format!("missing scenario module gave the wrong error: {error}"),
    )?;
    check_eq(campaign.owned_count(), 0, "owned after no-module rules")?;

    // A setup-only scenario: bad callback arguments must answer #f and leave
    // state alone, and a missing optional `tick` export must simply do nothing.
    let probe_rules =
        std::env::temp_dir().join(format!("kortr-probe-rules-{}.scm", std::process::id()));
    std::fs::write(
        &probe_rules,
        r##"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup))
(define (setup)
  (unless (eq? #f (set-province-owner! "missing" "frisia"))
    (error "accepted a missing province"))
  (unless (eq? #f (set-province-owner! "groningen" "bad realm"))
    (error "accepted a bad realm key"))
  (unless (eq? #f (set-realm-color! "frisia" "not-a-colour"))
    (error "accepted a bad colour"))
  (unless (eq? #f (set-realm-color! "bad realm" "#112233"))
    (error "accepted a bad realm colour"))
  (unless (string=? "land" (province-kind "groningen"))
    (error "wrong province kind"))
  (unless (string=? "Groningen" (province-name "groningen"))
    (error "wrong province name"))
  (unless (not (province-owner "groningen"))
    (error "groningen should be unowned"))
  (unless (eq? #f (province-neighbors "missing"))
    (error "missing neighbours should be #f"))
  (when (null? (province-neighbors "groningen"))
    (error "groningen should have neighbours"))
  (unless (= 89 (province-count))
    (error "wrong province count"))
  (unless (string=? "en" (map-language))
    (error "wrong map language"))
  (unless (string=? "De Lage Landen" (map-name-in "nl"))
    (error "wrong Dutch map name"))
  (unless (string=? "The Low Countries" (map-name-in "en"))
    (error "wrong default map name"))
  (unless (eq? #f (map-name-in "bad tag"))
    (error "bad map language should be #f"))
  (unless (string=? "Fryslân" (province-endonym "friesland"))
    (error "wrong Frisian endonym"))
  (unless (string=? "Fryslân" (province-name-in "friesland" "FY"))
    (error "wrong province name in Frisian"))
  (unless (string=? "Friesland" (province-exonym "friesland" "nl"))
    (error "wrong exonym for Friesland"))
  (unless (eq? #f (province-exonym "friesland" "fy"))
    (error "Frisian should not be an exonym of Friesland"))
  (unless (string=? "North Holland" (province-name-in "noord_holland" "en"))
    (error "wrong English name for Noord-Holland"))
  (unless (string=? "Noord-Holland" (province-name-in "noord_holland" "nl"))
    (error "wrong Dutch name for Noord-Holland"))
  (unless (string=? "Région de Bruxelles-Capitale"
                    (province-name-in "brussels" "fr"))
    (error "wrong French name for Brussels"))
  (unless (string=? "Brussels Hoofdstedelijk Gewest"
                    (province-endonym "brussels"))
    (error "wrong first endonym for Brussels"))
  (unless (eq? #f (province-exonym "brussels" "fr"))
    (error "French should not be an exonym of Brussels"))
  (unless (string=? "Region Brüssel-Hauptstadt"
                    (province-exonym "brussels" "de"))
    (error "wrong German exonym for Brussels"))
  (unless (equal? '("fy" "nl" "de") (province-languages "friesland"))
    (error "wrong language list for Friesland"))
  (unless (eq? #f (province-languages "missing"))
    (error "missing province languages should be #f"))
  (unless (eq? #f (set-realm-language! "frisia" "bad tag"))
    (error "accepted a bad realm language"))
  (unless (string=? "Köln" (province-endonym "cologne"))
    (error "wrong Cologne endonym"))
  (unless (string=? "Keulen" (province-exonym "cologne" "nl"))
    (error "wrong Dutch exonym for Cologne"))
  (unless (string=? "Oberbayern" (province-endonym "upper_bavaria"))
    (error "wrong Upper Bavaria endonym"))
  (unless (string=? "Region Hovedstaden" (province-endonym "hovedstaden"))
    (error "wrong Capital Region endonym"))
  (unless (string=? "Capital Region of Denmark" (province-name-in "hovedstaden" "en"))
    (error "wrong English name for the Capital Region"))
  (unless (string=? "Lëtzebuerg" (province-endonym "luxembourg"))
    (error "wrong Luxembourg endonym"))
  (unless (string=? "Niderlandy" (map-name-in "pl"))
    (error "wrong Polish map name"))
  (unless (string=? "Małopolskie" (province-endonym "lesser_poland"))
    (error "wrong Lesser Poland endonym"))
  (unless (string=? "Hauptstadtregion Warschau"
                    (province-exonym "warsaw_capital" "de"))
    (error "wrong German exonym for the Warsaw Capital Region"))
  (unless (= 2024 (map-year))
    (error "wrong map year"))
  (let ((data (province-data "limburg")))
    (unless (eq? 'netherlands (cdr (assq 'country data)))
      (error "wrong modern country for limburg"))
    (unless (eq? 'dutch (cdr (assq 'culture data)))
      (error "wrong modern culture for limburg"))
    (unless (= 1128000 (cdr (assq 'inhabitants data)))
      (error "wrong modern inhabitants for limburg"))
    (unless (string=? "NL42"
                      (cdr (assq 'nuts2021
                                 (cdr (assq 'properties data)))))
      (error "wrong nuts property for limburg"))
    (let* ((divisions (cdr (assq 'divisions data)))
           (capital (car divisions)))
      (unless (eq? 'municipality (cdr (assq 'kind capital)))
        (error "wrong division kind for limburg"))
      (unless (eq? 'gemeente (cdr (assq 'local-kind capital)))
        (error "wrong division local kind for limburg"))
      (unless (string=? "Maastricht" (cdr (assq 'name capital)))
        (error "wrong division name for limburg"))
      (unless (= 121000 (cdr (assq 'inhabitants capital)))
        (error "wrong division inhabitants for limburg"))
      (unless (eq? 'provincial-capital (cdr (assq 'role capital)))
        (error "wrong division role for limburg"))))
  (let ((roman (province-data-at "limburg" 100)))
    (unless (eq? 'rome (cdr (assq 'country roman)))
      (error "wrong Roman country for limburg"))
    (unless (eq? 'latin (cdr (assq 'culture roman)))
      (error "wrong Roman culture for limburg"))
    (unless (eq? 'roman-pagan (cdr (assq 'religion roman)))
      (error "wrong Roman religion for limburg")))
  (let ((medieval (province-data-at "groningen" 1200)))
    (unless (eq? 'frisia (cdr (assq 'country medieval)))
      (error "wrong medieval country for groningen")))
  (let ((data (province-data "upper_bavaria")))
    (unless (eq? 'germany (cdr (assq 'country data)))
      (error "wrong modern country for upper_bavaria"))
    (unless (eq? 'german (cdr (assq 'culture data)))
      (error "wrong modern culture for upper_bavaria"))
    (unless (= 4720000 (cdr (assq 'inhabitants data)))
      (error "wrong modern inhabitants for upper_bavaria"))
    (unless (string=? "DE21"
                      (cdr (assq 'nuts2021
                                 (cdr (assq 'properties data)))))
      (error "wrong nuts property for upper_bavaria")))
  (let ((data (province-data "hovedstaden")))
    (unless (eq? 'denmark (cdr (assq 'country data)))
      (error "wrong modern country for hovedstaden"))
    (let* ((divisions (cdr (assq 'divisions data)))
           (capital (car divisions)))
      (unless (eq? 'kommune (cdr (assq 'local-kind capital)))
        (error "wrong division local kind for hovedstaden"))
      (unless (string=? "København" (cdr (assq 'name capital)))
        (error "wrong division name for hovedstaden"))))
  (let ((medieval (province-data-at "luxembourg" 1200)))
    (unless (eq? 'county_of_luxembourg (cdr (assq 'country medieval)))
      (error "wrong medieval country for luxembourg")))
  (let ((early (province-data-at "hovedstaden" 1600)))
    (unless (eq? 'denmark_norway (cdr (assq 'country early)))
      (error "wrong early-modern country for hovedstaden")))
  (let ((data (province-data "warsaw_capital")))
    (unless (eq? 'poland (cdr (assq 'country data)))
      (error "wrong modern country for warsaw_capital"))
    (unless (eq? 'polish (cdr (assq 'culture data)))
      (error "wrong modern culture for warsaw_capital"))
    (unless (string=? "PL91"
                      (cdr (assq 'nuts2021
                                 (cdr (assq 'properties data)))))
      (error "wrong nuts property for warsaw_capital")))
  (let ((medieval (province-data-at "lesser_poland" 1200)))
    (unless (eq? 'kingdom_of_poland (cdr (assq 'country medieval)))
      (error "wrong medieval country for lesser_poland")))
  (unless (eq? #f (province-data "missing"))
    (error "missing province data should be #f"))
  (unless (eq? #f (province-data-at "limburg" "not-a-year"))
    (error "bad year should answer #f"))
  (unless (eq? #f (province-data-at "missing" 100))
    (error "missing province data-at should be #f"))
  #t)
"##,
    )
    .map_err(|error| format!("could not write probe rules test file: {error}"))?;
    engine
        .load_scenario(&mut campaign, &probe_rules)
        .map_err(|error| format!("probe setup failed: {error}"))?;
    let _ = std::fs::remove_file(&probe_rules);
    check_eq(campaign.owned_count(), 0, "owned after bad callbacks")?;
    check_eq(campaign.realm_count(), 0, "realms after bad callbacks")?;
    engine
        .run_tick(&mut campaign, 1)
        .map_err(|error| format!("setup-only scenario tick failed: {error}"))?;
    check_eq(campaign.owned_count(), 0, "owned after tick without hook")?;
    check_eq(campaign.realm_count(), 0, "realms after tick without hook")?;

    // Now the real scenario: setup and ticks run through the callbacks.
    engine
        .load_scenario(&mut campaign, &directory.join("rules.scm"))
        .map_err(|error| error.to_string())?;
    for (id, realm, label) in [
        (groningen_id, "frisia", "groningen owner after setup"),
        (friesland_id, "frisia", "friesland owner after setup"),
        (drenthe_id, "frisia", "drenthe owner after setup"),
        (
            noord_holland_id,
            "holland",
            "noord_holland owner after setup",
        ),
        (zuid_holland_id, "holland", "zuid_holland owner after setup"),
        (utrecht_id, "holland", "utrecht owner after setup"),
        (
            noord_brabant_id,
            "brabant",
            "noord_brabant owner after setup",
        ),
    ] {
        check_eq(campaign.owner_key(id), Some(realm), label)?;
    }
    check_eq(
        campaign.owner_key(overijssel_id),
        None,
        "overijssel owner after setup",
    )?;
    check_eq(
        campaign.owner_key(zeeland_id),
        None,
        "zeeland owner after setup",
    )?;
    check_eq(
        campaign
            .realm_by_key("frisia")
            .and_then(|realm| realm.color),
        Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "frisia colour",
    )?;
    check_eq(
        campaign.realm_language("frisia"),
        Some("fy"),
        "frisia language",
    )?;
    check_eq(
        campaign.realm_language("holland"),
        Some("nl"),
        "holland language",
    )?;
    check_eq(campaign.owned_count(), 7, "owned after setup")?;

    // Tick 1: each realm claims the first frontier province it can reach.
    engine
        .run_tick(&mut campaign, 1)
        .map_err(|error| error.to_string())?;
    check_eq(
        campaign.owner_key(overijssel_id),
        Some("frisia"),
        "overijssel owner after tick 1",
    )?;
    check_eq(
        campaign.owner_key(flevoland_id),
        Some("holland"),
        "flevoland owner after tick 1",
    )?;
    check_eq(
        campaign.owner_key(gelderland_id),
        Some("brabant"),
        "gelderland owner after tick 1",
    )?;
    check_eq(campaign.owned_count(), 10, "owned after tick 1")?;

    // Reloading a setup-only file must drop the old `tick` export.  If the
    // persistent scenario module kept it, tick 2 would claim Zeeland and
    // Limburg here.
    let setup_only_rules =
        std::env::temp_dir().join(format!("kortr-setup-only-{}.scm", std::process::id()));
    std::fs::write(
        &setup_only_rules,
        "(define-module (kortr scenario)\n  #:use-module (kortr engine)\n  #:export (setup))\n(define (setup) #t)\n",
    )
    .map_err(|error| format!("could not write setup-only rules test file: {error}"))?;
    engine
        .load_scenario(&mut campaign, &setup_only_rules)
        .map_err(|error| format!("setup-only reload failed: {error}"))?;
    let _ = std::fs::remove_file(&setup_only_rules);
    engine
        .run_tick(&mut campaign, 2)
        .map_err(|error| format!("tick after setup-only reload failed: {error}"))?;
    check_eq(campaign.owned_count(), 10, "owned after stale-hook check")?;
    check_eq(
        campaign.owner_key(zeeland_id),
        None,
        "zeeland must stay unowned when the new scenario has no tick",
    )?;
    check_eq(
        campaign.owner_key(limburg_id),
        None,
        "limburg must stay unowned when the new scenario has no tick",
    )?;

    // Reload the full scenario, then run tick 2: Holland claims Zeeland,
    // Brabant claims Limburg, and Frisia crosses into Germany at Weser-Ems.
    // All twelve Dutch land provinces are owned.
    engine
        .load_scenario(&mut campaign, &directory.join("rules.scm"))
        .map_err(|error| format!("demo reload failed: {error}"))?;
    engine
        .run_tick(&mut campaign, 2)
        .map_err(|error| error.to_string())?;
    check_eq(
        campaign.owner_key(zeeland_id),
        Some("holland"),
        "zeeland owner after tick 2",
    )?;
    check_eq(
        campaign.owner_key(limburg_id),
        Some("brabant"),
        "limburg owner after tick 2",
    )?;
    check_eq(
        campaign.owner_key(weser_ems_id),
        Some("frisia"),
        "frisia claims Weser-Ems on tick 2",
    )?;
    check_eq(campaign.owned_count(), 13, "owned provinces after tick 2")?;
    check_eq(
        campaign.owner_key(north_sea_id),
        None,
        "north_sea stays unowned",
    )?;
    check_eq(campaign.realm_count(), 3, "realm count")?;
    check_eq(
        campaign.owner_key(antwerpen_id),
        None,
        "antwerpen stays unowned after Dutch ticks",
    )?;
    check_eq(
        campaign.owner_key(brussels_id),
        None,
        "brussels stays unowned after Dutch ticks",
    )?;

    // Tick 3 crosses into Belgium: Holland reaches Antwerpen through Zeeland
    // and Brabant reaches Belgian Limburg through Noord-Brabant and Limburg;
    // Frisia continues into Lower Saxony at Lüneburg.
    let mut expanded = campaign.clone();
    engine
        .run_tick(&mut expanded, 3)
        .map_err(|error| format!("tick 3 failed: {error}"))?;
    check_eq(
        expanded.owner_key(antwerpen_id),
        Some("holland"),
        "holland claims Antwerpen on tick 3",
    )?;
    check_eq(
        expanded.owner_key(limburg_be_id),
        Some("brabant"),
        "brabant claims Belgian Limburg on tick 3",
    )?;
    check_eq(
        expanded.owner_key(lueneburg_id),
        Some("frisia"),
        "frisia claims Lüneburg on tick 3",
    )?;
    check_eq(expanded.owned_count(), 16, "owned provinces after tick 3")?;
    check_eq(
        expanded.owner_key(brussels_id),
        None,
        "brussels still unowned after tick 3",
    )?;

    // Tick 4 continues through Flanders: Holland claims Oost-Vlaanderen,
    // Brabant claims Vlaams-Brabant and Frisia claims Schleswig-Holstein.
    engine
        .run_tick(&mut expanded, 4)
        .map_err(|error| format!("tick 4 failed: {error}"))?;
    check_eq(
        expanded.owner_key(oost_vlaanderen_id),
        Some("holland"),
        "holland claims Oost-Vlaanderen on tick 4",
    )?;
    check_eq(
        expanded.owner_key(vlaams_brabant_id),
        Some("brabant"),
        "brabant claims Vlaams-Brabant on tick 4",
    )?;
    check_eq(
        expanded.owner_key(schleswig_holstein_id),
        Some("frisia"),
        "frisia claims Schleswig-Holstein on tick 4",
    )?;
    check_eq(expanded.owned_count(), 19, "owned provinces after tick 4")?;

    // Later ticks spread through Denmark, Luxembourg, Germany and Poland.
    // The full thirty-five tick run claims every land province and leaves the
    // sea alone.
    let mut finished = expanded.clone();
    for tick in 5..=35 {
        engine
            .run_tick(&mut finished, tick)
            .map_err(|error| format!("tick {tick} failed: {error}"))?;
    }
    check_eq(finished.owned_count(), 84, "owned provinces after tick 35")?;
    check_eq(finished.owner_key(north_sea_id), None, "sea stays unowned")?;
    check_eq(
        finished.owner_key(hovedstaden_id),
        Some("frisia"),
        "frisia holds the Danish Capital Region",
    )?;
    check_eq(
        finished.owner_key(luxembourg_id),
        Some("brabant"),
        "brabant holds Luxembourg",
    )?;
    check_eq(
        finished.owner_key(berlin_id),
        Some("frisia"),
        "frisia holds Berlin",
    )?;
    check_eq(
        finished.owner_key(upper_bavaria_id),
        Some("brabant"),
        "brabant holds Upper Bavaria",
    )?;
    check_eq(
        finished.owner_key(province(finished.map(), "west_pomerania")?),
        Some("frisia"),
        "frisia holds West Pomerania",
    )?;
    check_eq(
        finished.owner_key(province(finished.map(), "subcarpathia")?),
        Some("frisia"),
        "frisia holds Subcarpathia",
    )?;

    // The campaign clock, deterministic state hash and save round-trip.
    let hash_before_tick = campaign.state_hash();
    campaign.set_tick(2);
    check_eq(campaign.tick(), 2, "campaign tick")?;
    check(
        campaign.state_hash() != hash_before_tick,
        "state hash must cover the campaign clock",
    )?;

    let save = save_text(&campaign);
    check(
        save.starts_with(
            "kortr-save 2\nmap \"The Low Countries\"\nsize 3600 2880\nprovinces 89\ntick 2\n",
        ),
        "unexpected save header",
    )?;
    check(
        save.contains("realm-language frisia fy\n"),
        "save should record realm languages",
    )?;
    let mut resumed = Campaign::new(campaign.map().clone());
    load_save(&mut resumed, &save).map_err(|error| format!("save did not load: {error}"))?;
    check_eq(
        resumed.state_hash(),
        campaign.state_hash(),
        "save round-trip state hash",
    )?;
    check_eq(resumed.tick(), 2, "resumed tick")?;
    check_eq(resumed.realm_count(), 3, "resumed realm count")?;
    check_eq(resumed.owned_count(), 13, "resumed owned count")?;
    check_eq(
        resumed.owner_key(zeeland_id),
        Some("holland"),
        "resumed zeeland owner",
    )?;
    check_eq(
        resumed.realm_by_key("frisia").and_then(|realm| realm.color),
        Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "resumed realm colour",
    )?;
    check_eq(
        resumed.realm_language("frisia"),
        Some("fy"),
        "resumed realm language",
    )?;

    // Resuming evaluates the rules module without calling setup: this setup
    // would raise if it ran, while tick 3 reassigns Limburg.
    let resume_rules =
        std::env::temp_dir().join(format!("kortr-resume-rules-{}.scm", std::process::id()));
    std::fs::write(
        &resume_rules,
        r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup tick))
(define (setup)
  (error "setup must not run when resuming a save"))
(define (tick n)
  (if (= n 3)
      (set-province-owner! "limburg" "frisia")
      (error "expected tick 3")))
"#,
    )
    .map_err(|error| format!("could not write resume rules test file: {error}"))?;
    engine
        .load_rules(&mut resumed, &resume_rules)
        .map_err(|error| format!("load_rules failed: {error}"))?;
    let _ = std::fs::remove_file(&resume_rules);
    check_eq(
        resumed.owned_count(),
        13,
        "owned after load_rules without setup",
    )?;
    check_eq(
        resumed.owner_key(limburg_id),
        Some("brabant"),
        "limburg owner before the resumed tick",
    )?;
    engine
        .run_tick(&mut resumed, 3)
        .map_err(|error| format!("resumed tick failed: {error}"))?;
    check_eq(
        resumed.owner_key(limburg_id),
        Some("frisia"),
        "limburg owner after the resumed tick",
    )?;

    // Render at 480x270: the 3600x2880 map is letterboxed left and right at
    // scale 270/2880.
    let frame = render_software(&campaign, 480, 270, MapMode::Political)
        .map_err(|error| error.to_string())?;
    let pixel_of = |id: ProvinceId| -> Result<(u32, u32), String> {
        (0..frame.height)
            .flat_map(|y| (0..frame.width).map(move |x| (x, y)))
            .find(|&(x, y)| frame.province_at(x, y) == Some(id))
            .ok_or_else(|| format!("province {id} has no pixel in the 480x270 frame"))
    };
    let interior = |id: ProvinceId| -> Result<(u32, u32), String> {
        let mut fallback = None;
        for y in 0..frame.height {
            for x in 0..frame.width {
                if frame.province_at(x, y) != Some(id) {
                    continue;
                }
                fallback.get_or_insert((x, y));
                let inside = x > 0
                    && y > 0
                    && x + 1 < frame.width
                    && y + 1 < frame.height
                    && frame.province_at(x - 1, y) == Some(id)
                    && frame.province_at(x + 1, y) == Some(id)
                    && frame.province_at(x, y - 1) == Some(id)
                    && frame.province_at(x, y + 1) == Some(id);
                if inside {
                    return Ok((x, y));
                }
            }
        }
        fallback.ok_or_else(|| format!("province {id} has no pixel in the 480x270 frame"))
    };
    let groningen_at = interior(groningen_id)?;
    let noord_holland_at = interior(noord_holland_id)?;
    let antwerpen_at = interior(antwerpen_id)?;
    let north_sea_at = interior(north_sea_id)?;
    let brussels_at = pixel_of(brussels_id)?;
    check_eq(
        frame.province_at(groningen_at.0, groningen_at.1),
        Some(groningen_id),
        "picking groningen",
    )?;
    check_eq(
        frame.pixel(groningen_at.0, groningen_at.1),
        Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "groningen colour",
    )?;
    // Texel's ring shifts with the map: pixel (119,118) samples the island.
    check_eq(
        frame.province_at(119, 118),
        Some(noord_holland_id),
        "picking Texel as part of Noord-Holland",
    )?;
    check_eq(
        frame.pixel(noord_holland_at.0, noord_holland_at.1),
        Some(Rgb::new(0xcb, 0x59, 0x46)),
        "Noord-Holland colour",
    )?;
    check_eq(
        frame.province_at(0, 0),
        None,
        "left letterbox is background",
    )?;
    check_eq(
        frame.province_at(north_sea_at.0, north_sea_at.1),
        Some(north_sea_id),
        "picking the North Sea",
    )?;
    check_eq(
        frame.province_at(antwerpen_at.0, antwerpen_at.1),
        Some(antwerpen_id),
        "picking Antwerpen south of the Netherlands",
    )?;
    check_eq(
        frame.province_at(brussels_at.0, brussels_at.1),
        Some(brussels_id),
        "picking Brussels inside Flemish Brabant",
    )?;

    // The same render in data modes keeps the geography and picking and
    // colours from map data instead of owners.  In the demo's default 2024
    // data Groningen and Drenthe are Dutch, Friesland is Frisian, and
    // Groningen and Friesland are both secular and part of the Netherlands.
    let friesland_at = interior(province(campaign.map(), "friesland")?)?;
    let drenthe_at = interior(province(campaign.map(), "drenthe")?)?;

    let culture_frame = render_software(&campaign, 480, 270, MapMode::Culture)
        .map_err(|error| error.to_string())?;
    check_eq(
        culture_frame.province_at(groningen_at.0, groningen_at.1),
        Some(groningen_id),
        "picking Groningen in culture mode",
    )?;
    check_eq(
        culture_frame.province_at(brussels_at.0, brussels_at.1),
        Some(brussels_id),
        "picking Brussels in culture mode",
    )?;
    let groningen_culture = culture_frame.pixel(groningen_at.0, groningen_at.1);
    check_eq(
        groningen_culture,
        culture_frame.pixel(drenthe_at.0, drenthe_at.1),
        "Groningen and Drenthe share the Dutch culture colour",
    )?;
    check(
        groningen_culture != culture_frame.pixel(friesland_at.0, friesland_at.1),
        "Frisian Friesland has its own culture colour",
    )?;
    check(
        groningen_culture != Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "culture mode must not use the Frisia realm colour",
    )?;

    let religion_frame = render_software(&campaign, 480, 270, MapMode::Religion)
        .map_err(|error| error.to_string())?;
    check_eq(
        religion_frame.province_at(groningen_at.0, groningen_at.1),
        Some(groningen_id),
        "picking Groningen in religion mode",
    )?;
    let groningen_religion = religion_frame.pixel(groningen_at.0, groningen_at.1);
    check_eq(
        groningen_religion,
        religion_frame.pixel(friesland_at.0, friesland_at.1),
        "Groningen and Friesland share the secular religion colour",
    )?;
    check(
        groningen_religion != Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "religion mode must not use the Frisia realm colour",
    )?;

    let country_frame = render_software(&campaign, 480, 270, MapMode::Country)
        .map_err(|error| error.to_string())?;
    let groningen_country = country_frame.pixel(groningen_at.0, groningen_at.1);
    check_eq(
        groningen_country,
        country_frame.pixel(friesland_at.0, friesland_at.1),
        "Groningen and Friesland share the Netherlands country colour",
    )?;
    check(
        groningen_country != country_frame.pixel(antwerpen_at.0, antwerpen_at.1),
        "Belgian Antwerpen has its own country colour",
    )?;

    let terrain_frame = render_software(&campaign, 480, 270, MapMode::Terrain)
        .map_err(|error| error.to_string())?;
    check_eq(
        terrain_frame.province_at(north_sea_at.0, north_sea_at.1),
        Some(north_sea_id),
        "picking the North Sea in terrain mode",
    )?;
    check(
        terrain_frame.pixel(groningen_at.0, groningen_at.1)
            != terrain_frame.pixel(north_sea_at.0, north_sea_at.1),
        "terrain mode must colour land differently from sea",
    )?;

    // The built-in renderer host resolves Auto to the one backend built today
    // and refuses an explicit request for an unavailable tier.
    let host = RendererHost::built_in();
    let selected = host
        .select(RendererRequest::Auto)
        .map_err(|error| error.to_string())?;
    check_eq(selected.tier(), RenderTier::Software, "auto renderer tier")?;
    check(
        host.select(RendererRequest::Native).is_err(),
        "a native request must fail while no native backend is registered",
    )?;

    // A Scheme exception comes back as an error, not a crash.
    let bad_rules =
        std::env::temp_dir().join(format!("kortr-bad-rules-{}.scm", std::process::id()));
    std::fs::write(&bad_rules, "(error \"deliberate boom\")\n")
        .map_err(|error| format!("could not write bad rules test file: {error}"))?;
    let result = engine.load_scenario(&mut campaign, &bad_rules);
    let _ = std::fs::remove_file(&bad_rules);

    let error = result
        .err()
        .ok_or_else(|| "a rules file that raises an error was accepted".to_owned())?;
    let message = error.to_string();
    check(
        message.contains("deliberate boom"),
        format!("Scheme error lost its reason: {message}"),
    )?;

    Ok(())
}
