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
use kortr::map::{Map, Trait};
use kortr::render::RendererHost;
use kortr::render::plan::{RenderTier, RendererRequest};
use kortr::render::software::render_software;
use kortr::save::{load_save, save_text};
use kortr::script::ScriptEngine;
use kortr::{MapMode, ProvinceId, Rgb, RunOptions, Scenario, Viewer};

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
    check_eq(map.name(), "Europe", "map name")?;
    check_eq(map.len(), 354, "province count")?;
    check_eq(map.width(), 8080, "map width")?;
    check_eq(map.height(), 9500, "map height")?;
    check_eq(map.primary_language(), Some("en"), "map primary language")?;
    check_eq(
        map.name_for(&Viewer::default()),
        "Europe",
        "default map name",
    )?;
    check_eq(
        map.name_for(&Viewer::new(["nl"])),
        "Europa",
        "Dutch map name",
    )?;
    check_eq(
        map.name_for(&Viewer::new(["fy"])),
        "Jeropa",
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
        "Europa",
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

    // France, the Alpine countries, Italy, Iberia and Scandinavia bring their
    // own endonyms, co-official names and exonyms.
    check_eq(
        map.province_endonym("brittany"),
        Some("Bretagne"),
        "Brittany endonym",
    )?;
    check_eq(
        map.province_name_in("brittany", "br"),
        Some("Breizh"),
        "Breton name for Brittany",
    )?;
    check_eq(
        map.province_exonym("brittany", "br"),
        None,
        "Breton is an own language of Brittany",
    )?;
    check_eq(
        map.province_name_in("brittany", "en"),
        Some("Brittany"),
        "English name for Brittany",
    )?;
    check_eq(
        map.province_exonym("alsace", "de"),
        Some("Elsass"),
        "German exonym for Alsace",
    )?;
    check_eq(
        map.province_endonym("corse"),
        Some("Corse"),
        "Corsica endonym",
    )?;
    check_eq(
        map.province_exonym("corse", "de"),
        Some("Korsika"),
        "German exonym for Corsica",
    )?;
    check_eq(map.province_endonym("wien"), Some("Wien"), "Vienna endonym")?;
    check_eq(
        map.province_exonym("wien", "fr"),
        Some("Vienne"),
        "French exonym for Vienna",
    )?;
    check_eq(
        map.province_name_in("niederosterreich", "en"),
        Some("Lower Austria"),
        "English name for Lower Austria",
    )?;
    check_eq(
        map.province_endonym("praha"),
        Some("Praha"),
        "Prague endonym",
    )?;
    check_eq(
        map.province_exonym("praha", "de"),
        Some("Prag"),
        "German exonym for Prague",
    )?;
    check_eq(
        map.province_endonym("budapest"),
        Some("Budapest"),
        "Budapest endonym",
    )?;
    check_eq(
        map.province_exonym("kozep_dunantul", "de"),
        Some("Mitteltransdanubien"),
        "German exonym for Central Transdanubia",
    )?;
    check_eq(
        map.province_endonym("jadranska_hrvatska"),
        Some("Jadranska Hrvatska"),
        "Adriatic Croatia endonym",
    )?;
    check_eq(
        map.province_endonym("lombardia"),
        Some("Lombardia"),
        "Lombardy endonym",
    )?;
    check_eq(
        map.province_exonym("lombardia", "de"),
        Some("Lombardei"),
        "German exonym for Lombardy",
    )?;
    check_eq(
        map.province_name_in("puglia", "en"),
        Some("Apulia"),
        "English name for Apulia",
    )?;
    check_eq(
        map.province_endonym("bolzano"),
        Some("Bolzano"),
        "South Tyrol endonym",
    )?;
    check_eq(
        map.province_name_in("bolzano", "de"),
        Some("Bozen"),
        "German name for South Tyrol",
    )?;
    check_eq(
        map.province_endonym("cataluna"),
        Some("Cataluña"),
        "Catalonia Spanish endonym",
    )?;
    check_eq(
        map.province_name_in("cataluna", "ca"),
        Some("Catalunya"),
        "Catalan name for Catalonia",
    )?;
    check_eq(
        map.province_exonym("cataluna", "fr"),
        Some("Catalogne"),
        "French exonym for Catalonia",
    )?;
    check_eq(
        map.province_endonym("pais_vasco"),
        Some("País Vasco"),
        "Basque Country endonym",
    )?;
    check_eq(
        map.province_name_in("pais_vasco", "eu"),
        Some("Euskadi"),
        "Basque name for the Basque Country",
    )?;
    check_eq(
        map.province_name_in("illes_balears", "en"),
        Some("Balearic Islands"),
        "English name for the Balearic Islands",
    )?;
    check_eq(
        map.province_endonym("norte"),
        Some("Norte"),
        "North Portugal endonym",
    )?;
    check_eq(
        map.province_exonym("lisboa", "de"),
        Some("Großraum Lissabon"),
        "German exonym for Lisbon",
    )?;
    check_eq(
        map.province_endonym("stockholm"),
        Some("Stockholm"),
        "Stockholm endonym",
    )?;
    check_eq(
        map.province_exonym("sydsverige", "de"),
        Some("Südschweden"),
        "German exonym for South Sweden",
    )?;
    check_eq(
        map.province_name_in("vestlandet", "en"),
        Some("Western Norway"),
        "English name for Western Norway",
    )?;
    check_eq(
        map.province_endonym("vestlandet"),
        Some("Vestlandet"),
        "Western Norway endonym",
    )?;
    check_eq(
        map.province_name_in("helsinki_uusimaa", "sv"),
        Some("Helsingfors-Nyland"),
        "Swedish name for Helsinki-Uusimaa",
    )?;
    check_eq(
        map.province_exonym("etela_suomi", "de"),
        Some("Südfinnland"),
        "German exonym for South Finland",
    )?;
    check_eq(
        map.province_endonym("not_a_province"),
        None,
        "unknown province has no endonym",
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

    // The countries added for the wider map carry the same dated data: modern
    // country, culture, religion, inhabitants, divisions and three eras.
    let modern_brittany = map
        .province_data("brittany")
        .ok_or_else(|| "brittany has no province data".to_owned())?;
    check_eq(
        modern_brittany.country.as_deref(),
        Some("france"),
        "modern Brittany country",
    )?;
    check_eq(
        modern_brittany.culture.as_deref(),
        Some("french"),
        "modern Brittany culture",
    )?;
    check_eq(
        modern_brittany.religion.as_deref(),
        Some("secular"),
        "modern Brittany religion",
    )?;
    check_eq(
        modern_brittany.divisions.len(),
        4,
        "modern Brittany divisions",
    )?;
    check_eq(
        modern_brittany.divisions[0].name.as_str(),
        "Rennes",
        "modern Brittany capital",
    )?;
    check_eq(
        modern_brittany.divisions[0].local_kind.as_deref(),
        Some("commune"),
        "modern Brittany local kind",
    )?;
    check_eq(
        modern_brittany.divisions[0].role.as_deref(),
        Some("regional-capital"),
        "modern Brittany capital role",
    )?;
    let roman_brittany = map
        .province_data_at("brittany", 100)
        .ok_or_else(|| "brittany has no data at year 100".to_owned())?;
    check_eq(
        roman_brittany.country.as_deref(),
        Some("armorica"),
        "Roman Brittany country",
    )?;
    check_eq(
        roman_brittany.culture.as_deref(),
        Some("celtic"),
        "Roman Brittany culture",
    )?;
    let medieval_brittany = map
        .province_data_at("brittany", 1200)
        .ok_or_else(|| "brittany has no data at year 1200".to_owned())?;
    check_eq(
        medieval_brittany.country.as_deref(),
        Some("duchy_of_brittany"),
        "medieval Brittany country",
    )?;
    check_eq(
        medieval_brittany.divisions[0].name.as_str(),
        "Duchy of Brittany",
        "medieval Brittany division",
    )?;
    let modern_lombardy = map
        .province_data("lombardia")
        .ok_or_else(|| "lombardia has no province data".to_owned())?;
    check_eq(
        modern_lombardy.country.as_deref(),
        Some("italy"),
        "modern Lombardy country",
    )?;
    check_eq(
        modern_lombardy.divisions[0].local_kind.as_deref(),
        Some("comune"),
        "modern Lombardy local kind",
    )?;
    check_eq(
        modern_lombardy.divisions[0].name.as_str(),
        "Milano",
        "modern Lombardy capital",
    )?;
    let roman_lombardy = map
        .province_data_at("lombardia", 100)
        .ok_or_else(|| "lombardia has no data at year 100".to_owned())?;
    check_eq(
        roman_lombardy.divisions[0].name.as_str(),
        "Civitas Mediolanensis",
        "Roman Lombardy division",
    )?;
    let modern_catalonia = map
        .province_data("cataluna")
        .ok_or_else(|| "cataluna has no province data".to_owned())?;
    check_eq(
        modern_catalonia.country.as_deref(),
        Some("spain"),
        "modern Catalonia country",
    )?;
    check_eq(
        modern_catalonia.divisions.len(),
        4,
        "modern Catalonia divisions",
    )?;
    check_eq(
        modern_catalonia.divisions[0].name.as_str(),
        "Barcelona",
        "modern Catalonia capital",
    )?;
    check_eq(
        modern_catalonia.divisions[0].role.as_deref(),
        Some("regional-capital"),
        "modern Catalonia capital role",
    )?;
    let medieval_catalonia = map
        .province_data_at("cataluna", 1200)
        .ok_or_else(|| "cataluna has no data at year 1200".to_owned())?;
    check_eq(
        medieval_catalonia.country.as_deref(),
        Some("crown_of_aragon"),
        "medieval Catalonia country",
    )?;
    let early_catalonia = map
        .province_data_at("cataluna", 1700)
        .ok_or_else(|| "cataluna has no data at year 1700".to_owned())?;
    check_eq(
        early_catalonia.country.as_deref(),
        Some("crown_of_spain"),
        "early-modern Catalonia country",
    )?;
    let modern_stockholm = map
        .province_data("stockholm")
        .ok_or_else(|| "stockholm has no province data".to_owned())?;
    check_eq(
        modern_stockholm.country.as_deref(),
        Some("sweden"),
        "modern Stockholm country",
    )?;
    check_eq(
        modern_stockholm.divisions[0].role.as_deref(),
        Some("national-capital"),
        "modern Stockholm capital role",
    )?;
    let medieval_scania = map
        .province_data_at("sydsverige", 1200)
        .ok_or_else(|| "sydsverige has no data at year 1200".to_owned())?;
    check_eq(
        medieval_scania.country.as_deref(),
        Some("kingdom_of_denmark"),
        "medieval Scania country",
    )?;
    let early_stockholm = map
        .province_data_at("stockholm", 1700)
        .ok_or_else(|| "stockholm has no data at year 1700".to_owned())?;
    check_eq(
        early_stockholm.country.as_deref(),
        Some("swedish_empire"),
        "early-modern Stockholm country",
    )?;
    check_eq(
        early_stockholm.religion.as_deref(),
        Some("lutheran"),
        "early-modern Stockholm religion",
    )?;
    let modern_finland = map
        .province_data("helsinki_uusimaa")
        .ok_or_else(|| "helsinki_uusimaa has no province data".to_owned())?;
    check_eq(
        modern_finland.country.as_deref(),
        Some("finland"),
        "modern Helsinki-Uusimaa country",
    )?;
    check_eq(
        modern_finland.divisions[0].local_kind.as_deref(),
        Some("kunta"),
        "modern Helsinki-Uusimaa local kind",
    )?;
    let modern_austria = map
        .province_data("wien")
        .ok_or_else(|| "wien has no province data".to_owned())?;
    check_eq(
        modern_austria.country.as_deref(),
        Some("austria"),
        "modern Vienna country",
    )?;
    let early_hungary = map
        .province_data_at("budapest", 1600)
        .ok_or_else(|| "budapest has no data at year 1600".to_owned())?;
    check_eq(
        early_hungary.country.as_deref(),
        Some("ottoman_empire"),
        "early-modern Budapest country",
    )?;
    check_eq(
        early_hungary.religion.as_deref(),
        Some("muslim"),
        "early-modern Budapest religion",
    )?;
    check_eq(
        early_hungary.divisions[0].name.as_str(),
        "Budin Eyalet",
        "early-modern Budapest division",
    )?;
    let medieval_switzerland = map
        .province_data_at("zurich", 1200)
        .ok_or_else(|| "zurich has no data at year 1200".to_owned())?;
    check_eq(
        medieval_switzerland.country.as_deref(),
        Some("old_swiss_confederacy"),
        "medieval Zurich country",
    )?;
    let early_lisbon = map
        .province_data_at("lisboa", 1700)
        .ok_or_else(|| "lisboa has no data at year 1700".to_owned())?;
    check_eq(
        early_lisbon.country.as_deref(),
        Some("kingdom_of_portugal"),
        "early-modern Lisbon country",
    )?;

    // The Balkans, Ukraine and the European microstates carry localised names,
    // dated data and historical eras too.
    for (key, endonym, exonym_language, exonym) in [
        ("central_albania", "Qendër", "de", "Zentralalbanien"),
        (
            "southwest_bulgaria",
            "Югозападен",
            "fr",
            "Bulgarie du Sud-Ouest",
        ),
        ("attica", "Αττική", "de", "Attika"),
        ("liechtenstein", "Liechtenstein", "fr", "Liechtenstein"),
        ("malta", "Malta", "fr", "Malte"),
        ("montenegro", "Crna Gora", "fr", "Monténégro"),
        (
            "north_macedonia",
            "Северна Македонија",
            "fr",
            "Macédoine du Nord",
        ),
        ("bucharest_ilfov", "București-Ilfov", "de", "Bukarest-Ilfov"),
        ("belgrade", "Београд", "fr", "Belgrade"),
        ("andorra", "Andorra", "fr", "Andorre"),
        (
            "bosnia_and_herzegovina",
            "Bosna i Hercegovina",
            "sr",
            "Босна и Херцеговина",
        ),
        ("monaco", "Monaco", "it", "Monaco"),
        (
            "vatican_city",
            "Città del Vaticano",
            "la",
            "Civitas Vaticana",
        ),
        ("kyiv", "Київ", "de", "Kiew"),
        ("lviv", "Львівська область", "fr", "Lviv"),
        ("north_moldova", "Moldova de Nord", "de", "Nordmoldau"),
        ("centre_moldova", "Moldova Centrală", "de", "Zentralmoldau"),
        ("south_moldova", "Moldova de Sud", "fr", "Moldavie du Sud"),
        (
            "west_wales_and_the_valleys",
            "West Wales and The Valleys",
            "fr",
            "Pays de Galles occidental et les Vallées",
        ),
        (
            "highlands_and_islands",
            "Highlands and Islands",
            "gd",
            "A' Ghàidhealtachd agus na h-Eileanan",
        ),
        (
            "northern_and_western",
            "Northern and Western",
            "fr",
            "Nord et Ouest",
        ),
        (
            "inner_london_west",
            "Inner London - West",
            "fr",
            "Londres intérieur (Ouest)",
        ),
    ] {
        check_eq(
            map.province_endonym(key),
            Some(endonym),
            &format!("{key} endonym"),
        )?;
        check_eq(
            map.province_exonym(key, exonym_language),
            Some(exonym),
            &format!("{key} exonym"),
        )?;
    }
    check_eq(
        map.province_name_in("kosovo", "sr"),
        Some("Косово"),
        "Kosovo Serbian name",
    )?;
    check_eq(
        map.province_name_in("san_marino", "it"),
        Some("San Marino"),
        "San Marino Italian name",
    )?;
    // Wales learns Welsh, the Highlands Gaelic and Ireland Irish: the
    // co-official languages are own languages, so their names are not
    // exonyms.
    check_eq(
        map.province_name_in("west_wales_and_the_valleys", "cy"),
        Some("Gorllewin Cymru a'r Cymoedd"),
        "West Wales Welsh name",
    )?;
    check_eq(
        map.province_name_in("east_wales", "cy"),
        Some("Dwyrain Cymru"),
        "East Wales Welsh name",
    )?;
    check_eq(
        map.province_exonym("west_wales_and_the_valleys", "cy"),
        None,
        "Welsh is also a West Wales own language",
    )?;
    check_eq(
        map.province_name_in("northern_and_western", "ga"),
        Some("An Réigiún Thuaidh agus Thiar"),
        "Northern and Western Irish name",
    )?;
    check_eq(
        map.province_exonym("southern", "ga"),
        None,
        "Irish is also a Southern own language",
    )?;
    check_eq(
        map.province_exonym("northern_ireland", "ga"),
        Some("Tuaisceart Éireann"),
        "Irish exonym for Northern Ireland",
    )?;
    check_eq(
        map.province_languages("west_wales_and_the_valleys")
            .map(|languages| languages.join(" ")),
        Some("en cy de fr".to_owned()),
        "West Wales language list",
    )?;
    for (key, property, value) in [
        ("central_albania", "nuts2021", "AL02"),
        ("belgrade", "nuts2021", "RS11"),
        ("attica", "nuts2021", "EL30"),
        ("bucharest_ilfov", "nuts2021", "RO32"),
        ("andorra", "iso3166", "AD"),
        ("bosnia_and_herzegovina", "iso3166", "BA"),
        ("kosovo", "iso3166", "XK"),
        ("monaco", "iso3166", "MC"),
        ("san_marino", "iso3166", "SM"),
        ("vatican_city", "iso3166", "VA"),
        ("kyiv", "iso3166", "UA-30"),
        ("lviv", "iso3166", "UA-46"),
        ("north_moldova", "development-region", "MD-NORD"),
        ("centre_moldova", "development-region", "MD-CENTRU"),
        ("south_moldova", "development-region", "MD-SUD"),
        ("inner_london_west", "nuts2021", "UKI3"),
        ("eastern_scotland", "nuts2021", "UKM7"),
        ("northern_and_western", "nuts2021", "IE04"),
        ("eastern_and_midland", "nuts2021", "IE06"),
    ] {
        let data = map
            .province_data(key)
            .ok_or_else(|| format!("{key} has no province data"))?;
        check_eq(
            data.property(property),
            Some(value),
            &format!("{key} {property} property"),
        )?;
    }
    // Terrain traits: every province has at least one, land provinces carry
    // land traits and sea zones carry sea traits, in dominant-first order.
    for province in map.provinces() {
        let data = &province.data;
        assert!(
            !data.traits.is_empty(),
            "{} has no terrain trait",
            province.key
        );
        for trait_ in &data.traits {
            assert_eq!(
                trait_.kind(),
                province.kind,
                "{} carries the {} trait",
                province.key,
                trait_
            );
        }
    }
    for (key, expected) in [
        ("groningen", vec![Trait::Marsh, Trait::Plain]),
        ("upper_bavaria", vec![Trait::Mountainous, Trait::Valley]),
        ("friesland", vec![Trait::Marsh, Trait::Plain]),
        (
            "veneto",
            vec![
                Trait::Plain,
                Trait::Valley,
                Trait::Marsh,
                Trait::Mountainous,
            ],
        ),
        (
            "auvergne",
            vec![Trait::Mountainous, Trait::Volcanic, Trait::Valley],
        ),
        (
            "highlands_and_islands",
            vec![
                Trait::Mountainous,
                Trait::Island,
                Trait::Forest,
                Trait::Valley,
            ],
        ),
        (
            "north_sea",
            vec![Trait::Rough, Trait::Shallow, Trait::Tidal],
        ),
        (
            "wadden_sea",
            vec![Trait::Calm, Trait::Shallow, Trait::Tidal],
        ),
        ("baltic_sea", vec![Trait::Calm, Trait::Shallow, Trait::Icy]),
        ("aegean_sea", vec![Trait::Calm, Trait::Reefs]),
    ] {
        let data = map
            .province_data(key)
            .ok_or_else(|| format!("{key} has no province data"))?;
        check_eq(
            data.traits.clone(),
            expected,
            &format!("{key} terrain traits"),
        )?;
        let _ = data.primary_trait();
    }
    check_eq(
        map.province_data("veneto")
            .and_then(|data| data.primary_trait()),
        Some(Trait::Plain),
        "Veneto's dominant trait",
    )?;
    check(
        map.province_data("groningen")
            .is_some_and(|data| data.has_trait(Trait::Marsh)),
        "Groningen should be marsh",
    )?;

    let modern_andorra = map
        .province_data("andorra")
        .ok_or_else(|| "andorra has no data".to_owned())?;
    check_eq(
        modern_andorra.country.as_deref(),
        Some("andorra"),
        "modern Andorra country",
    )?;
    check_eq(
        modern_andorra.divisions[0].local_kind.as_deref(),
        Some("parroquia"),
        "Andorra parish local kind",
    )?;
    check_eq(
        modern_andorra.divisions[0].role.as_deref(),
        Some("national-capital"),
        "Andorra la Vella role",
    )?;
    let modern_kyiv = map
        .province_data("kyiv")
        .ok_or_else(|| "kyiv has no data".to_owned())?;
    check_eq(
        modern_kyiv.inhabitants,
        Some(2_950_000),
        "modern Kyiv inhabitants",
    )?;
    check_eq(
        modern_kyiv.divisions[0].name.as_str(),
        "Київ",
        "modern Kyiv division",
    )?;
    check_eq(
        modern_kyiv.divisions[0].local_kind.as_deref(),
        Some("misto"),
        "Ukrainian city local kind",
    )?;
    // Moldova keeps its three development regions as provinces and its 37
    // ADM1 units as the province cities.
    let modern_centre_moldova = map
        .province_data("centre_moldova")
        .ok_or_else(|| "centre_moldova has no data".to_owned())?;
    check_eq(
        modern_centre_moldova.country.as_deref(),
        Some("moldova"),
        "modern Centre Moldova country",
    )?;
    check_eq(
        modern_centre_moldova.inhabitants,
        Some(1_337_000),
        "modern Centre Moldova inhabitants",
    )?;
    check_eq(
        modern_centre_moldova.divisions[0].name.as_str(),
        "Chișinău",
        "modern Centre Moldova division",
    )?;
    check_eq(
        modern_centre_moldova.divisions[0].local_kind.as_deref(),
        Some("municipiu"),
        "Moldovan municipality local kind",
    )?;
    check_eq(
        modern_centre_moldova.divisions[0].role.as_deref(),
        Some("national-capital"),
        "Chișinău role",
    )?;
    check_eq(
        modern_centre_moldova.divisions.len(),
        14,
        "Centre Moldova division count",
    )?;
    check_eq(
        map.province_data("north_moldova")
            .map(|data| data.divisions.len()),
        Some(15),
        "North Moldova division count",
    )?;
    check_eq(
        map.province_data("south_moldova")
            .map(|data| data.divisions.len()),
        Some(17),
        "South Moldova division count",
    )?;
    for (key, year, country) in [
        ("andorra", 100, "iberia"),
        ("andorra", 1200, "county_of_urgell"),
        ("belgrade", 1200, "serbian_empire"),
        ("belgrade", 1700, "ottoman_empire"),
        ("attica", 100, "ancient_greece"),
        ("attica", 1200, "byzantine_empire"),
        ("attica", 1700, "ottoman_empire"),
        ("southwest_bulgaria", 1200, "second_bulgarian_empire"),
        ("bucharest_ilfov", 100, "dacia"),
        ("bucharest_ilfov", 1200, "principality_of_wallachia"),
        ("kosovo", 1200, "serbian_empire"),
        ("kosovo", 1700, "ottoman_empire"),
        ("malta", 1700, "order_of_saint_john"),
        ("san_marino", 1700, "republic_of_san_marino"),
        ("vatican_city", 1200, "papal_states"),
        ("kyiv", 100, "scythia"),
        ("kyiv", 1200, "kyivan_rus"),
        ("kyiv", 1700, "cossack_hetmanate"),
        ("north_moldova", 100, "dacia"),
        ("north_moldova", 1200, "principality_of_moldavia"),
        ("north_moldova", 1700, "ottoman_empire"),
        ("centre_moldova", 100, "dacia"),
        ("centre_moldova", 1200, "principality_of_moldavia"),
        ("centre_moldova", 1700, "ottoman_empire"),
        ("south_moldova", 1200, "principality_of_moldavia"),
        ("south_moldova", 1700, "russian_empire"),
        ("inner_london_west", 100, "rome"),
        ("inner_london_west", 1200, "kingdom_of_england"),
        ("inner_london_west", 1700, "kingdom_of_great_britain"),
        ("eastern_scotland", 100, "caledonia"),
        ("eastern_scotland", 1200, "kingdom_of_scotland"),
        ("eastern_scotland", 1700, "kingdom_of_great_britain"),
        ("east_wales", 1200, "principality_of_wales"),
        ("northern_ireland", 1200, "gaelic_ulster"),
        ("northern_ireland", 1700, "united_kingdom"),
        ("northern_and_western", 100, "hibernia"),
        ("northern_and_western", 1200, "lordship_of_ireland"),
        ("southern", 1700, "united_kingdom"),
    ] {
        let era = map
            .province_data_at(key, year)
            .ok_or_else(|| format!("{key} has no data at year {year}"))?;
        check_eq(
            era.country.as_deref(),
            Some(country),
            &format!("{key} country at year {year}"),
        )?;
    }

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
    // 326 land provinces, links across straits and sea zones (including the
    // island crossings to Corsica, Sardinia, Sicily, the Balearic Islands,
    // Malta, Crete and the Aegean and Ionian islands, and Zealand's crossing
    // to Scania), enclave holes (Brussels, Antwerp, Berlin, Bremen, Budapest,
    // San Marino, the Vatican and the Polish NUTS holes), the Irish border
    // with Northern Ireland and the seams of the twenty-eight sea zones.
    let topology: &[(&str, &[&str])] = &[
        (
            "atlantic_sea",
            &[
                "alboran_sea",
                "alentejo",
                "algarve",
                "andalucia",
                "bay_of_biscay",
                "celtic_sea",
                "centro",
                "galicia",
                "highlands_and_islands",
                "irish_sea",
                "lisboa",
                "mediterranean_sea",
                "norte",
                "north_channel",
                "north_sea",
                "northern_and_western",
                "norwegian_sea",
                "southern",
                "southern_scotland",
                "st_georges_channel",
                "west_central_scotland",
                "west_wales_and_the_valleys",
            ],
        ),
        (
            "celtic_sea",
            &[
                "atlantic_sea",
                "bay_of_biscay",
                "brittany",
                "cornwall_and_isles_of_scilly",
                "devon",
                "english_channel",
                "irish_sea",
                "southern",
                "st_georges_channel",
            ],
        ),
        (
            "bay_of_biscay",
            &[
                "aquitaine",
                "asturias",
                "atlantic_sea",
                "brittany",
                "cantabria",
                "celtic_sea",
                "galicia",
                "pais_vasco",
                "pays_de_la_loire",
                "poitou_charentes",
            ],
        ),
        (
            "irish_sea",
            &[
                "atlantic_sea",
                "celtic_sea",
                "cumbria",
                "east_wales",
                "eastern_and_midland",
                "lancashire",
                "merseyside",
                "north_channel",
                "north_sea",
                "northern_ireland",
                "southern",
                "southern_scotland",
                "st_georges_channel",
                "west_wales_and_the_valleys",
            ],
        ),
        (
            "north_channel",
            &[
                "atlantic_sea",
                "irish_sea",
                "northern_ireland",
                "southern_scotland",
            ],
        ),
        (
            "st_georges_channel",
            &[
                "atlantic_sea",
                "celtic_sea",
                "irish_sea",
                "southern",
                "west_wales_and_the_valleys",
            ],
        ),
        (
            "english_channel",
            &[
                "basse_normandie",
                "brittany",
                "celtic_sea",
                "devon",
                "dorset_and_somerset",
                "east_wales",
                "gloucestershire_wiltshire_and_bristol",
                "hampshire_and_isle_of_wight",
                "haute_normandie",
                "kent",
                "nord_pas_de_calais",
                "north_sea",
                "picardie",
                "surrey_east_and_west_sussex",
            ],
        ),
        (
            "norwegian_sea",
            &[
                "atlantic_sea",
                "barents_sea",
                "nord_norge",
                "north_sea",
                "trondelag",
            ],
        ),
        (
            "north_sea",
            &[
                "agder",
                "atlantic_sea",
                "baltic_sea",
                "east_anglia",
                "east_yorkshire_and_northern_lincolnshire",
                "eastern_scotland",
                "english_channel",
                "essex",
                "friesland",
                "groningen",
                "highlands_and_islands",
                "irish_sea",
                "lincolnshire",
                "lueneburg",
                "midtjylland",
                "noord_holland",
                "nordjylland",
                "north_eastern_scotland",
                "north_yorkshire",
                "northumberland_and_tyne_and_wear",
                "norwegian_sea",
                "oslo_og_viken",
                "schleswig_holstein",
                "skagerrak",
                "syddanmark",
                "tees_valley_and_durham",
                "vestlandet",
                "wadden_sea",
                "weser_ems",
                "west_vlaanderen",
                "zeeland",
                "zuid_holland",
            ],
        ),
        (
            "wadden_sea",
            &[
                "friesland",
                "groningen",
                "kiel_canal",
                "noord_holland",
                "north_sea",
                "schleswig_holstein",
                "syddanmark",
                "weser_ems",
            ],
        ),
        (
            "skagerrak",
            &[
                "agder",
                "baltic_sea",
                "kattegat",
                "nordjylland",
                "north_sea",
            ],
        ),
        (
            "kattegat",
            &[
                "baltic_sea",
                "hovedstaden",
                "midtjylland",
                "nordjylland",
                "sjaelland",
                "skagerrak",
                "smaland_med_oarna",
                "syddanmark",
                "vastsverige",
            ],
        ),
        (
            "kiel_canal",
            &["baltic_sea", "schleswig_holstein", "wadden_sea"],
        ),
        (
            "baltic_sea",
            &[
                "etela_suomi",
                "gulf_of_bothnia",
                "gulf_of_finland",
                "gulf_of_riga",
                "helsinki_uusimaa",
                "hovedstaden",
                "kattegat",
                "kiel_canal",
                "lansi_suomi",
                "mecklenburg_vorpommern",
                "mellersta_norrland",
                "norra_mellansverige",
                "north_sea",
                "ostra_mellansverige",
                "ovre_norrland",
                "pohjois_ja_ita_suomi",
                "pomerania",
                "schleswig_holstein",
                "sjaelland",
                "skagerrak",
                "smaland_med_oarna",
                "stockholm",
                "syddanmark",
                "sydsverige",
                "vastsverige",
                "warmia_masuria",
                "west_pomerania",
            ],
        ),
        (
            "gulf_of_bothnia",
            &[
                "baltic_sea",
                "lansi_suomi",
                "mellersta_norrland",
                "norra_mellansverige",
                "ovre_norrland",
                "pohjois_ja_ita_suomi",
            ],
        ),
        (
            "gulf_of_finland",
            &[
                "baltic_sea",
                "etela_suomi",
                "gulf_of_riga",
                "helsinki_uusimaa",
                "lansi_suomi",
            ],
        ),
        ("gulf_of_riga", &["baltic_sea", "gulf_of_finland"]),
        (
            "barents_sea",
            &[
                "nord_norge",
                "norwegian_sea",
                "pohjois_ja_ita_suomi",
                "white_sea",
            ],
        ),
        ("white_sea", &["barents_sea"]),
        (
            "ligurian_sea",
            &[
                "liguria",
                "mediterranean_sea",
                "monaco",
                "provence_alpes_cote_d_azur",
                "toscana",
                "tyrrhenian_sea",
            ],
        ),
        (
            "tyrrhenian_sea",
            &[
                "calabria",
                "campania",
                "corse",
                "ionian_sea",
                "lazio",
                "ligurian_sea",
                "mediterranean_sea",
                "sardegna",
                "sicilia",
                "toscana",
            ],
        ),
        (
            "adriatic_sea",
            &[
                "abruzzo",
                "bosnia_and_herzegovina",
                "central_albania",
                "emilia_romagna",
                "friuli_venezia_giulia",
                "ionian_sea",
                "jadranska_hrvatska",
                "marche",
                "mediterranean_sea",
                "molise",
                "montenegro",
                "northern_albania",
                "puglia",
                "veneto",
                "zahodna_slovenija",
            ],
        ),
        (
            "ionian_sea",
            &[
                "adriatic_sea",
                "basilicata",
                "calabria",
                "epirus",
                "ionian_islands",
                "mediterranean_sea",
                "peloponnese",
                "puglia",
                "sicilia",
                "southern_albania",
                "tyrrhenian_sea",
                "western_greece",
            ],
        ),
        (
            "mediterranean_sea",
            &[
                "adriatic_sea",
                "aegean_sea",
                "alboran_sea",
                "andalucia",
                "atlantic_sea",
                "cataluna",
                "central_greece",
                "comunitat_valenciana",
                "corse",
                "crete",
                "illes_balears",
                "ionian_sea",
                "languedoc_roussillon",
                "ligurian_sea",
                "provence_alpes_cote_d_azur",
                "region_de_murcia",
                "sardegna",
                "sicilia",
                "tyrrhenian_sea",
            ],
        ),
        (
            "alboran_sea",
            &["andalucia", "atlantic_sea", "mediterranean_sea"],
        ),
        (
            "aegean_sea",
            &[
                "attica",
                "black_sea",
                "central_greece",
                "central_macedonia",
                "crete",
                "eastern_macedonia_and_thrace",
                "mediterranean_sea",
                "north_aegean",
                "south_aegean",
                "thessaly",
            ],
        ),
        (
            "sea_of_azov",
            &["black_sea", "crimea", "donetsk", "zaporizhzhia"],
        ),
        (
            "black_sea",
            &[
                "aegean_sea",
                "crimea",
                "donetsk",
                "kherson",
                "mykolaiv",
                "northeast_bulgaria",
                "odesa",
                "sea_of_azov",
                "sevastopol",
                "southeast_bulgaria",
                "southeast_romania",
                "zaporizhzhia",
            ],
        ),
        (
            "groningen",
            &[
                "drenthe",
                "friesland",
                "north_sea",
                "wadden_sea",
                "weser_ems",
            ],
        ),
        (
            "friesland",
            &[
                "drenthe",
                "flevoland",
                "groningen",
                "noord_holland",
                "north_sea",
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
            &[
                "hainaut",
                "nord_pas_de_calais",
                "north_sea",
                "oost_vlaanderen",
                "zeeland",
            ],
        ),
        (
            "brabant_wallon",
            &["hainaut", "liege", "namur", "vlaams_brabant"],
        ),
        (
            "hainaut",
            &[
                "brabant_wallon",
                "champagne_ardenne",
                "namur",
                "nord_pas_de_calais",
                "oost_vlaanderen",
                "picardie",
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
        (
            "luxembourg_be",
            &[
                "champagne_ardenne",
                "liege",
                "lorraine",
                "luxembourg",
                "namur",
            ],
        ),
        (
            "namur",
            &[
                "brabant_wallon",
                "champagne_ardenne",
                "hainaut",
                "liege",
                "luxembourg_be",
            ],
        ),
        ("brussels", &["vlaams_brabant"]),
        (
            "luxembourg",
            &["liege", "lorraine", "luxembourg_be", "saarland", "trier"],
        ),
        (
            "hovedstaden",
            &["baltic_sea", "kattegat", "sjaelland", "sydsverige"],
        ),
        (
            "sjaelland",
            &["baltic_sea", "hovedstaden", "kattegat", "syddanmark"],
        ),
        (
            "syddanmark",
            &[
                "baltic_sea",
                "kattegat",
                "midtjylland",
                "north_sea",
                "schleswig_holstein",
                "sjaelland",
                "wadden_sea",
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
                "north_sea",
                "overijssel",
                "wadden_sea",
            ],
        ),
        (
            "schleswig_holstein",
            &[
                "baltic_sea",
                "hamburg",
                "kiel_canal",
                "lueneburg",
                "mecklenburg_vorpommern",
                "north_sea",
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
                "north_sea",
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
                "severovychod",
                "severozapad",
            ],
        ),
        (
            "chemnitz",
            &[
                "dresden",
                "leipzig",
                "severozapad",
                "thuringia",
                "upper_franconia",
            ],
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
            &[
                "alsace",
                "darmstadt",
                "karlsruhe",
                "koblenz",
                "lorraine",
                "saarland",
            ],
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
            &[
                "koblenz",
                "lorraine",
                "luxembourg",
                "rhenish_hesse_palatinate",
                "trier",
            ],
        ),
        (
            "karlsruhe",
            &[
                "alsace",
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
        (
            "freiburg",
            &[
                "alsace",
                "karlsruhe",
                "nordwestschweiz",
                "ostschweiz",
                "tuebingen",
                "zurich",
            ],
        ),
        (
            "tuebingen",
            &["freiburg", "karlsruhe", "ostschweiz", "stuttgart", "swabia"],
        ),
        (
            "swabia",
            &[
                "middle_franconia",
                "stuttgart",
                "tirol",
                "tuebingen",
                "upper_bavaria",
                "vorarlberg",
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
                "severozapad",
                "thuringia",
                "upper_palatinate",
            ],
        ),
        (
            "upper_palatinate",
            &[
                "jihozapad",
                "lower_bavaria",
                "middle_franconia",
                "severozapad",
                "upper_bavaria",
                "upper_franconia",
            ],
        ),
        (
            "lower_bavaria",
            &[
                "jihozapad",
                "oberosterreich",
                "upper_bavaria",
                "upper_palatinate",
            ],
        ),
        (
            "upper_bavaria",
            &[
                "lower_bavaria",
                "middle_franconia",
                "oberosterreich",
                "salzburg",
                "swabia",
                "tirol",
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
            &[
                "holy_cross",
                "lviv",
                "mazovia",
                "podlasie",
                "subcarpathia",
                "volyn",
            ],
        ),
        (
            "lower_silesia",
            &[
                "dresden",
                "greater_poland",
                "lubusz",
                "opole",
                "severovychod",
                "stredni_morava",
            ],
        ),
        (
            "opole",
            &[
                "greater_poland",
                "lodz",
                "lower_silesia",
                "moravskoslezsko",
                "silesia",
                "stredni_morava",
            ],
        ),
        (
            "silesia",
            &[
                "holy_cross",
                "lesser_poland",
                "lodz",
                "moravskoslezsko",
                "opole",
                "stredne_slovensko",
            ],
        ),
        (
            "lesser_poland",
            &[
                "holy_cross",
                "silesia",
                "stredne_slovensko",
                "subcarpathia",
                "vychodne_slovensko",
            ],
        ),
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
        (
            "subcarpathia",
            &[
                "holy_cross",
                "lesser_poland",
                "lublin",
                "lviv",
                "vychodne_slovensko",
                "zakarpattia",
            ],
        ),
        (
            "ile_de_france",
            &[
                "bourgogne",
                "centre_val_de_loire",
                "champagne_ardenne",
                "haute_normandie",
                "picardie",
            ],
        ),
        (
            "centre_val_de_loire",
            &[
                "auvergne",
                "basse_normandie",
                "bourgogne",
                "haute_normandie",
                "ile_de_france",
                "limousin",
                "pays_de_la_loire",
                "poitou_charentes",
            ],
        ),
        (
            "bourgogne",
            &[
                "auvergne",
                "centre_val_de_loire",
                "champagne_ardenne",
                "franche_comte",
                "ile_de_france",
                "rhone_alpes",
            ],
        ),
        (
            "franche_comte",
            &[
                "alsace",
                "bourgogne",
                "champagne_ardenne",
                "espace_mittelland",
                "lorraine",
                "region_lemanique",
                "rhone_alpes",
            ],
        ),
        (
            "basse_normandie",
            &[
                "brittany",
                "centre_val_de_loire",
                "english_channel",
                "haute_normandie",
                "pays_de_la_loire",
            ],
        ),
        (
            "haute_normandie",
            &[
                "basse_normandie",
                "centre_val_de_loire",
                "english_channel",
                "ile_de_france",
                "picardie",
            ],
        ),
        (
            "nord_pas_de_calais",
            &["english_channel", "hainaut", "picardie", "west_vlaanderen"],
        ),
        (
            "picardie",
            &[
                "champagne_ardenne",
                "english_channel",
                "hainaut",
                "haute_normandie",
                "ile_de_france",
                "nord_pas_de_calais",
            ],
        ),
        (
            "alsace",
            &[
                "espace_mittelland",
                "franche_comte",
                "freiburg",
                "karlsruhe",
                "lorraine",
                "nordwestschweiz",
                "rhenish_hesse_palatinate",
            ],
        ),
        (
            "champagne_ardenne",
            &[
                "bourgogne",
                "franche_comte",
                "hainaut",
                "ile_de_france",
                "lorraine",
                "luxembourg_be",
                "namur",
                "picardie",
            ],
        ),
        (
            "lorraine",
            &[
                "alsace",
                "champagne_ardenne",
                "franche_comte",
                "luxembourg",
                "luxembourg_be",
                "rhenish_hesse_palatinate",
                "saarland",
            ],
        ),
        (
            "pays_de_la_loire",
            &[
                "basse_normandie",
                "bay_of_biscay",
                "brittany",
                "centre_val_de_loire",
                "poitou_charentes",
            ],
        ),
        (
            "brittany",
            &[
                "basse_normandie",
                "bay_of_biscay",
                "celtic_sea",
                "english_channel",
                "pays_de_la_loire",
            ],
        ),
        (
            "aquitaine",
            &[
                "aragon",
                "bay_of_biscay",
                "limousin",
                "midi_pyrenees",
                "navarra",
                "pais_vasco",
                "poitou_charentes",
            ],
        ),
        (
            "limousin",
            &[
                "aquitaine",
                "auvergne",
                "centre_val_de_loire",
                "midi_pyrenees",
                "poitou_charentes",
            ],
        ),
        (
            "poitou_charentes",
            &[
                "aquitaine",
                "bay_of_biscay",
                "centre_val_de_loire",
                "limousin",
                "pays_de_la_loire",
            ],
        ),
        (
            "languedoc_roussillon",
            &[
                "andorra",
                "auvergne",
                "cataluna",
                "mediterranean_sea",
                "midi_pyrenees",
                "provence_alpes_cote_d_azur",
                "rhone_alpes",
            ],
        ),
        (
            "midi_pyrenees",
            &[
                "andorra",
                "aquitaine",
                "aragon",
                "auvergne",
                "cataluna",
                "languedoc_roussillon",
                "limousin",
            ],
        ),
        (
            "auvergne",
            &[
                "bourgogne",
                "centre_val_de_loire",
                "languedoc_roussillon",
                "limousin",
                "midi_pyrenees",
                "rhone_alpes",
            ],
        ),
        (
            "rhone_alpes",
            &[
                "auvergne",
                "bourgogne",
                "franche_comte",
                "languedoc_roussillon",
                "piemonte",
                "provence_alpes_cote_d_azur",
                "region_lemanique",
                "valle_d_aosta",
            ],
        ),
        (
            "provence_alpes_cote_d_azur",
            &[
                "corse",
                "languedoc_roussillon",
                "liguria",
                "ligurian_sea",
                "mediterranean_sea",
                "monaco",
                "piemonte",
                "rhone_alpes",
            ],
        ),
        (
            "corse",
            &[
                "mediterranean_sea",
                "provence_alpes_cote_d_azur",
                "sardegna",
                "tyrrhenian_sea",
            ],
        ),
        (
            "region_lemanique",
            &[
                "espace_mittelland",
                "franche_comte",
                "piemonte",
                "rhone_alpes",
                "ticino",
                "valle_d_aosta",
                "zentralschweiz",
            ],
        ),
        (
            "espace_mittelland",
            &[
                "alsace",
                "franche_comte",
                "nordwestschweiz",
                "region_lemanique",
                "zentralschweiz",
            ],
        ),
        (
            "nordwestschweiz",
            &[
                "alsace",
                "espace_mittelland",
                "freiburg",
                "zentralschweiz",
                "zurich",
            ],
        ),
        (
            "zurich",
            &[
                "freiburg",
                "nordwestschweiz",
                "ostschweiz",
                "zentralschweiz",
            ],
        ),
        (
            "ostschweiz",
            &[
                "bolzano",
                "freiburg",
                "liechtenstein",
                "lombardia",
                "ticino",
                "tirol",
                "tuebingen",
                "vorarlberg",
                "zentralschweiz",
                "zurich",
            ],
        ),
        (
            "zentralschweiz",
            &[
                "espace_mittelland",
                "nordwestschweiz",
                "ostschweiz",
                "region_lemanique",
                "ticino",
                "zurich",
            ],
        ),
        (
            "ticino",
            &[
                "lombardia",
                "ostschweiz",
                "piemonte",
                "region_lemanique",
                "zentralschweiz",
            ],
        ),
        (
            "burgenland",
            &[
                "bratislava_region",
                "niederosterreich",
                "nyugat_dunantul",
                "steiermark",
                "vzhodna_slovenija",
            ],
        ),
        (
            "niederosterreich",
            &[
                "bratislava_region",
                "burgenland",
                "jihovychod",
                "jihozapad",
                "oberosterreich",
                "steiermark",
                "wien",
                "zapadne_slovensko",
            ],
        ),
        ("wien", &["niederosterreich"]),
        (
            "karnten",
            &[
                "friuli_venezia_giulia",
                "salzburg",
                "steiermark",
                "tirol",
                "veneto",
                "vzhodna_slovenija",
                "zahodna_slovenija",
            ],
        ),
        (
            "steiermark",
            &[
                "burgenland",
                "karnten",
                "niederosterreich",
                "oberosterreich",
                "salzburg",
                "vzhodna_slovenija",
            ],
        ),
        (
            "oberosterreich",
            &[
                "jihozapad",
                "lower_bavaria",
                "niederosterreich",
                "salzburg",
                "steiermark",
                "upper_bavaria",
            ],
        ),
        (
            "salzburg",
            &[
                "bolzano",
                "karnten",
                "oberosterreich",
                "steiermark",
                "tirol",
                "upper_bavaria",
            ],
        ),
        (
            "tirol",
            &[
                "bolzano",
                "karnten",
                "ostschweiz",
                "salzburg",
                "swabia",
                "upper_bavaria",
                "veneto",
                "vorarlberg",
            ],
        ),
        (
            "vorarlberg",
            &["liechtenstein", "ostschweiz", "swabia", "tirol"],
        ),
        ("praha", &["stredni_cechy"]),
        (
            "stredni_cechy",
            &[
                "jihovychod",
                "jihozapad",
                "praha",
                "severovychod",
                "severozapad",
            ],
        ),
        (
            "jihozapad",
            &[
                "jihovychod",
                "lower_bavaria",
                "niederosterreich",
                "oberosterreich",
                "severozapad",
                "stredni_cechy",
                "upper_palatinate",
            ],
        ),
        (
            "severozapad",
            &[
                "chemnitz",
                "dresden",
                "jihozapad",
                "severovychod",
                "stredni_cechy",
                "upper_franconia",
                "upper_palatinate",
            ],
        ),
        (
            "severovychod",
            &[
                "dresden",
                "jihovychod",
                "lower_silesia",
                "severozapad",
                "stredni_cechy",
                "stredni_morava",
            ],
        ),
        (
            "jihovychod",
            &[
                "jihozapad",
                "niederosterreich",
                "severovychod",
                "stredni_cechy",
                "stredni_morava",
                "zapadne_slovensko",
            ],
        ),
        (
            "stredni_morava",
            &[
                "jihovychod",
                "lower_silesia",
                "moravskoslezsko",
                "opole",
                "severovychod",
                "stredne_slovensko",
                "zapadne_slovensko",
            ],
        ),
        (
            "moravskoslezsko",
            &["opole", "silesia", "stredne_slovensko", "stredni_morava"],
        ),
        (
            "bratislava_region",
            &[
                "burgenland",
                "niederosterreich",
                "nyugat_dunantul",
                "zapadne_slovensko",
            ],
        ),
        (
            "zapadne_slovensko",
            &[
                "bratislava_region",
                "eszak_magyarorszag",
                "jihovychod",
                "kozep_dunantul",
                "niederosterreich",
                "nyugat_dunantul",
                "pest",
                "stredne_slovensko",
                "stredni_morava",
            ],
        ),
        (
            "stredne_slovensko",
            &[
                "eszak_magyarorszag",
                "lesser_poland",
                "moravskoslezsko",
                "silesia",
                "stredni_morava",
                "vychodne_slovensko",
                "zapadne_slovensko",
            ],
        ),
        (
            "vychodne_slovensko",
            &[
                "eszak_alfold",
                "eszak_magyarorszag",
                "lesser_poland",
                "stredne_slovensko",
                "subcarpathia",
                "zakarpattia",
            ],
        ),
        ("budapest", &["pest"]),
        (
            "pest",
            &[
                "budapest",
                "del_alfold",
                "eszak_alfold",
                "eszak_magyarorszag",
                "kozep_dunantul",
                "zapadne_slovensko",
            ],
        ),
        (
            "kozep_dunantul",
            &[
                "del_alfold",
                "del_dunantul",
                "nyugat_dunantul",
                "pest",
                "zapadne_slovensko",
            ],
        ),
        (
            "nyugat_dunantul",
            &[
                "bratislava_region",
                "burgenland",
                "del_dunantul",
                "kozep_dunantul",
                "sjeverna_hrvatska",
                "vzhodna_slovenija",
                "zapadne_slovensko",
            ],
        ),
        (
            "del_dunantul",
            &[
                "del_alfold",
                "kozep_dunantul",
                "nyugat_dunantul",
                "panonska_hrvatska",
                "sjeverna_hrvatska",
            ],
        ),
        (
            "eszak_magyarorszag",
            &[
                "eszak_alfold",
                "pest",
                "stredne_slovensko",
                "vychodne_slovensko",
                "zapadne_slovensko",
            ],
        ),
        (
            "eszak_alfold",
            &[
                "del_alfold",
                "eszak_magyarorszag",
                "northwest_romania",
                "pest",
                "vychodne_slovensko",
                "zakarpattia",
            ],
        ),
        (
            "del_alfold",
            &[
                "del_dunantul",
                "eszak_alfold",
                "kozep_dunantul",
                "northwest_romania",
                "panonska_hrvatska",
                "pest",
                "vojvodina",
                "west_romania",
            ],
        ),
        (
            "vzhodna_slovenija",
            &[
                "burgenland",
                "jadranska_hrvatska",
                "karnten",
                "nyugat_dunantul",
                "panonska_hrvatska",
                "sjeverna_hrvatska",
                "steiermark",
                "zahodna_slovenija",
            ],
        ),
        (
            "zahodna_slovenija",
            &[
                "adriatic_sea",
                "friuli_venezia_giulia",
                "jadranska_hrvatska",
                "karnten",
                "vzhodna_slovenija",
            ],
        ),
        ("grad_zagreb", &["sjeverna_hrvatska"]),
        (
            "sjeverna_hrvatska",
            &[
                "del_dunantul",
                "grad_zagreb",
                "nyugat_dunantul",
                "panonska_hrvatska",
                "vzhodna_slovenija",
            ],
        ),
        (
            "panonska_hrvatska",
            &[
                "bosnia_and_herzegovina",
                "del_alfold",
                "del_dunantul",
                "jadranska_hrvatska",
                "sjeverna_hrvatska",
                "vojvodina",
                "vzhodna_slovenija",
            ],
        ),
        (
            "jadranska_hrvatska",
            &[
                "adriatic_sea",
                "bosnia_and_herzegovina",
                "montenegro",
                "panonska_hrvatska",
                "vzhodna_slovenija",
                "zahodna_slovenija",
            ],
        ),
        (
            "piemonte",
            &[
                "emilia_romagna",
                "liguria",
                "lombardia",
                "provence_alpes_cote_d_azur",
                "region_lemanique",
                "rhone_alpes",
                "ticino",
                "valle_d_aosta",
            ],
        ),
        (
            "valle_d_aosta",
            &["piemonte", "region_lemanique", "rhone_alpes"],
        ),
        (
            "liguria",
            &[
                "emilia_romagna",
                "ligurian_sea",
                "piemonte",
                "provence_alpes_cote_d_azur",
                "toscana",
            ],
        ),
        (
            "lombardia",
            &[
                "bolzano",
                "emilia_romagna",
                "ostschweiz",
                "piemonte",
                "ticino",
                "trento",
                "veneto",
            ],
        ),
        (
            "bolzano",
            &[
                "lombardia",
                "ostschweiz",
                "salzburg",
                "tirol",
                "trento",
                "veneto",
            ],
        ),
        ("trento", &["bolzano", "lombardia", "veneto"]),
        (
            "veneto",
            &[
                "adriatic_sea",
                "bolzano",
                "emilia_romagna",
                "friuli_venezia_giulia",
                "karnten",
                "lombardia",
                "tirol",
                "trento",
            ],
        ),
        (
            "friuli_venezia_giulia",
            &["adriatic_sea", "karnten", "veneto", "zahodna_slovenija"],
        ),
        (
            "emilia_romagna",
            &[
                "adriatic_sea",
                "liguria",
                "lombardia",
                "marche",
                "piemonte",
                "san_marino",
                "toscana",
                "veneto",
            ],
        ),
        (
            "toscana",
            &[
                "emilia_romagna",
                "lazio",
                "liguria",
                "ligurian_sea",
                "marche",
                "tyrrhenian_sea",
                "umbria",
            ],
        ),
        ("umbria", &["lazio", "marche", "toscana"]),
        (
            "marche",
            &[
                "abruzzo",
                "adriatic_sea",
                "emilia_romagna",
                "lazio",
                "san_marino",
                "toscana",
                "umbria",
            ],
        ),
        (
            "lazio",
            &[
                "abruzzo",
                "campania",
                "marche",
                "molise",
                "toscana",
                "tyrrhenian_sea",
                "umbria",
                "vatican_city",
            ],
        ),
        ("abruzzo", &["adriatic_sea", "lazio", "marche", "molise"]),
        (
            "molise",
            &["abruzzo", "adriatic_sea", "campania", "lazio", "puglia"],
        ),
        (
            "campania",
            &["basilicata", "lazio", "molise", "puglia", "tyrrhenian_sea"],
        ),
        (
            "puglia",
            &[
                "adriatic_sea",
                "basilicata",
                "campania",
                "ionian_sea",
                "molise",
            ],
        ),
        (
            "basilicata",
            &["calabria", "campania", "ionian_sea", "puglia"],
        ),
        (
            "calabria",
            &["basilicata", "ionian_sea", "sicilia", "tyrrhenian_sea"],
        ),
        (
            "sicilia",
            &[
                "calabria",
                "ionian_sea",
                "malta",
                "mediterranean_sea",
                "tyrrhenian_sea",
            ],
        ),
        (
            "sardegna",
            &["corse", "mediterranean_sea", "tyrrhenian_sea"],
        ),
        (
            "galicia",
            &[
                "asturias",
                "atlantic_sea",
                "bay_of_biscay",
                "castilla_y_leon",
                "norte",
            ],
        ),
        (
            "asturias",
            &["bay_of_biscay", "cantabria", "castilla_y_leon", "galicia"],
        ),
        (
            "cantabria",
            &["asturias", "bay_of_biscay", "castilla_y_leon", "pais_vasco"],
        ),
        (
            "pais_vasco",
            &[
                "aquitaine",
                "bay_of_biscay",
                "cantabria",
                "castilla_y_leon",
                "la_rioja",
                "navarra",
            ],
        ),
        (
            "navarra",
            &["aquitaine", "aragon", "la_rioja", "pais_vasco"],
        ),
        (
            "la_rioja",
            &["aragon", "castilla_y_leon", "navarra", "pais_vasco"],
        ),
        (
            "aragon",
            &[
                "aquitaine",
                "castilla_la_mancha",
                "castilla_y_leon",
                "cataluna",
                "comunitat_valenciana",
                "la_rioja",
                "midi_pyrenees",
                "navarra",
            ],
        ),
        ("madrid", &["castilla_la_mancha", "castilla_y_leon"]),
        (
            "castilla_y_leon",
            &[
                "aragon",
                "asturias",
                "cantabria",
                "castilla_la_mancha",
                "centro",
                "extremadura",
                "galicia",
                "la_rioja",
                "madrid",
                "norte",
                "pais_vasco",
            ],
        ),
        (
            "castilla_la_mancha",
            &[
                "andalucia",
                "aragon",
                "castilla_y_leon",
                "comunitat_valenciana",
                "extremadura",
                "madrid",
                "region_de_murcia",
            ],
        ),
        (
            "extremadura",
            &[
                "alentejo",
                "andalucia",
                "castilla_la_mancha",
                "castilla_y_leon",
                "centro",
            ],
        ),
        (
            "cataluna",
            &[
                "andorra",
                "aragon",
                "comunitat_valenciana",
                "languedoc_roussillon",
                "mediterranean_sea",
                "midi_pyrenees",
            ],
        ),
        (
            "comunitat_valenciana",
            &[
                "aragon",
                "castilla_la_mancha",
                "cataluna",
                "illes_balears",
                "mediterranean_sea",
                "region_de_murcia",
            ],
        ),
        (
            "illes_balears",
            &["comunitat_valenciana", "mediterranean_sea"],
        ),
        (
            "andalucia",
            &[
                "alboran_sea",
                "alentejo",
                "algarve",
                "atlantic_sea",
                "castilla_la_mancha",
                "extremadura",
                "mediterranean_sea",
                "region_de_murcia",
            ],
        ),
        (
            "region_de_murcia",
            &[
                "andalucia",
                "castilla_la_mancha",
                "comunitat_valenciana",
                "mediterranean_sea",
            ],
        ),
        (
            "norte",
            &["atlantic_sea", "castilla_y_leon", "centro", "galicia"],
        ),
        (
            "centro",
            &[
                "alentejo",
                "atlantic_sea",
                "castilla_y_leon",
                "extremadura",
                "lisboa",
                "norte",
            ],
        ),
        ("lisboa", &["alentejo", "atlantic_sea", "centro"]),
        (
            "alentejo",
            &[
                "algarve",
                "andalucia",
                "atlantic_sea",
                "centro",
                "extremadura",
                "lisboa",
            ],
        ),
        ("algarve", &["alentejo", "andalucia", "atlantic_sea"]),
        ("stockholm", &["baltic_sea", "ostra_mellansverige"]),
        (
            "ostra_mellansverige",
            &[
                "baltic_sea",
                "norra_mellansverige",
                "smaland_med_oarna",
                "stockholm",
                "vastsverige",
            ],
        ),
        (
            "smaland_med_oarna",
            &[
                "baltic_sea",
                "kattegat",
                "ostra_mellansverige",
                "sydsverige",
                "vastsverige",
            ],
        ),
        (
            "sydsverige",
            &[
                "baltic_sea",
                "hovedstaden",
                "smaland_med_oarna",
                "vastsverige",
            ],
        ),
        (
            "vastsverige",
            &[
                "baltic_sea",
                "kattegat",
                "norra_mellansverige",
                "oslo_og_viken",
                "ostra_mellansverige",
                "smaland_med_oarna",
                "sydsverige",
            ],
        ),
        (
            "norra_mellansverige",
            &[
                "baltic_sea",
                "gulf_of_bothnia",
                "innlandet",
                "mellersta_norrland",
                "oslo_og_viken",
                "ostra_mellansverige",
                "vastsverige",
            ],
        ),
        (
            "mellersta_norrland",
            &[
                "baltic_sea",
                "gulf_of_bothnia",
                "innlandet",
                "norra_mellansverige",
                "ovre_norrland",
                "trondelag",
            ],
        ),
        (
            "ovre_norrland",
            &[
                "baltic_sea",
                "gulf_of_bothnia",
                "mellersta_norrland",
                "nord_norge",
                "pohjois_ja_ita_suomi",
            ],
        ),
        (
            "oslo_og_viken",
            &[
                "agder",
                "innlandet",
                "norra_mellansverige",
                "north_sea",
                "vastsverige",
                "vestlandet",
            ],
        ),
        (
            "innlandet",
            &[
                "mellersta_norrland",
                "norra_mellansverige",
                "oslo_og_viken",
                "trondelag",
                "vestlandet",
            ],
        ),
        (
            "agder",
            &["north_sea", "oslo_og_viken", "skagerrak", "vestlandet"],
        ),
        (
            "vestlandet",
            &[
                "agder",
                "innlandet",
                "north_sea",
                "oslo_og_viken",
                "trondelag",
            ],
        ),
        (
            "trondelag",
            &[
                "innlandet",
                "mellersta_norrland",
                "nord_norge",
                "norwegian_sea",
                "vestlandet",
            ],
        ),
        (
            "nord_norge",
            &[
                "barents_sea",
                "norwegian_sea",
                "ovre_norrland",
                "pohjois_ja_ita_suomi",
                "trondelag",
            ],
        ),
        (
            "helsinki_uusimaa",
            &["baltic_sea", "etela_suomi", "gulf_of_finland"],
        ),
        (
            "lansi_suomi",
            &[
                "baltic_sea",
                "etela_suomi",
                "gulf_of_bothnia",
                "gulf_of_finland",
                "pohjois_ja_ita_suomi",
            ],
        ),
        (
            "etela_suomi",
            &[
                "baltic_sea",
                "gulf_of_finland",
                "helsinki_uusimaa",
                "lansi_suomi",
                "pohjois_ja_ita_suomi",
            ],
        ),
        (
            "pohjois_ja_ita_suomi",
            &[
                "baltic_sea",
                "barents_sea",
                "etela_suomi",
                "gulf_of_bothnia",
                "lansi_suomi",
                "nord_norge",
                "ovre_norrland",
            ],
        ),
        (
            "northern_albania",
            &[
                "adriatic_sea",
                "central_albania",
                "kosovo",
                "montenegro",
                "north_macedonia",
            ],
        ),
        (
            "central_albania",
            &[
                "adriatic_sea",
                "north_macedonia",
                "northern_albania",
                "southern_albania",
            ],
        ),
        (
            "southern_albania",
            &[
                "central_albania",
                "epirus",
                "ionian_sea",
                "north_macedonia",
                "western_macedonia",
            ],
        ),
        (
            "northwest_bulgaria",
            &[
                "north_central_bulgaria",
                "south_central_bulgaria",
                "south_muntenia",
                "southeast_bulgaria",
                "southern_and_eastern_serbia",
                "southwest_bulgaria",
                "southwest_oltenia",
            ],
        ),
        (
            "north_central_bulgaria",
            &[
                "northeast_bulgaria",
                "northwest_bulgaria",
                "south_muntenia",
                "southeast_bulgaria",
                "southeast_romania",
            ],
        ),
        (
            "northeast_bulgaria",
            &[
                "black_sea",
                "north_central_bulgaria",
                "southeast_bulgaria",
                "southeast_romania",
            ],
        ),
        (
            "southeast_bulgaria",
            &[
                "black_sea",
                "north_central_bulgaria",
                "northeast_bulgaria",
                "northwest_bulgaria",
                "south_central_bulgaria",
            ],
        ),
        (
            "southwest_bulgaria",
            &[
                "central_macedonia",
                "eastern_macedonia_and_thrace",
                "north_macedonia",
                "northwest_bulgaria",
                "south_central_bulgaria",
                "southern_and_eastern_serbia",
            ],
        ),
        (
            "south_central_bulgaria",
            &[
                "eastern_macedonia_and_thrace",
                "northwest_bulgaria",
                "southeast_bulgaria",
                "southwest_bulgaria",
            ],
        ),
        (
            "attica",
            &[
                "aegean_sea",
                "central_greece",
                "crete",
                "north_aegean",
                "peloponnese",
                "south_aegean",
            ],
        ),
        ("north_aegean", &["aegean_sea", "attica", "south_aegean"]),
        (
            "south_aegean",
            &["aegean_sea", "attica", "crete", "north_aegean"],
        ),
        (
            "crete",
            &["aegean_sea", "attica", "mediterranean_sea", "south_aegean"],
        ),
        (
            "eastern_macedonia_and_thrace",
            &[
                "aegean_sea",
                "central_macedonia",
                "south_central_bulgaria",
                "southwest_bulgaria",
            ],
        ),
        (
            "central_macedonia",
            &[
                "aegean_sea",
                "eastern_macedonia_and_thrace",
                "north_macedonia",
                "southwest_bulgaria",
                "thessaly",
                "western_macedonia",
            ],
        ),
        (
            "western_macedonia",
            &[
                "central_macedonia",
                "epirus",
                "north_macedonia",
                "southern_albania",
                "thessaly",
            ],
        ),
        (
            "epirus",
            &[
                "ionian_islands",
                "ionian_sea",
                "southern_albania",
                "thessaly",
                "western_greece",
                "western_macedonia",
            ],
        ),
        (
            "thessaly",
            &[
                "aegean_sea",
                "central_greece",
                "central_macedonia",
                "epirus",
                "western_greece",
                "western_macedonia",
            ],
        ),
        (
            "ionian_islands",
            &["epirus", "ionian_sea", "western_greece"],
        ),
        (
            "western_greece",
            &[
                "central_greece",
                "epirus",
                "ionian_islands",
                "ionian_sea",
                "peloponnese",
                "thessaly",
            ],
        ),
        (
            "central_greece",
            &[
                "aegean_sea",
                "attica",
                "mediterranean_sea",
                "thessaly",
                "western_greece",
            ],
        ),
        ("peloponnese", &["attica", "ionian_sea", "western_greece"]),
        ("liechtenstein", &["ostschweiz", "vorarlberg"]),
        ("malta", &["sicilia"]),
        (
            "montenegro",
            &[
                "adriatic_sea",
                "bosnia_and_herzegovina",
                "jadranska_hrvatska",
                "kosovo",
                "northern_albania",
                "sumadija_and_western_serbia",
            ],
        ),
        (
            "north_macedonia",
            &[
                "central_albania",
                "central_macedonia",
                "kosovo",
                "northern_albania",
                "southern_albania",
                "southern_and_eastern_serbia",
                "southwest_bulgaria",
                "western_macedonia",
            ],
        ),
        (
            "northwest_romania",
            &[
                "centre_romania",
                "del_alfold",
                "eszak_alfold",
                "ivano_frankivsk",
                "northeast_romania",
                "west_romania",
                "zakarpattia",
            ],
        ),
        (
            "centre_romania",
            &[
                "northeast_romania",
                "northwest_romania",
                "south_muntenia",
                "southeast_romania",
                "southwest_oltenia",
                "west_romania",
            ],
        ),
        (
            "northeast_romania",
            &[
                "centre_moldova",
                "centre_romania",
                "chernivtsi",
                "north_moldova",
                "northwest_romania",
                "south_moldova",
                "southeast_romania",
            ],
        ),
        (
            "southeast_romania",
            &[
                "black_sea",
                "centre_romania",
                "north_central_bulgaria",
                "northeast_bulgaria",
                "northeast_romania",
                "odesa",
                "south_moldova",
                "south_muntenia",
            ],
        ),
        (
            "south_muntenia",
            &[
                "bucharest_ilfov",
                "centre_romania",
                "north_central_bulgaria",
                "northwest_bulgaria",
                "southeast_romania",
                "southwest_oltenia",
            ],
        ),
        ("bucharest_ilfov", &["south_muntenia"]),
        (
            "southwest_oltenia",
            &[
                "centre_romania",
                "northwest_bulgaria",
                "south_muntenia",
                "southern_and_eastern_serbia",
                "west_romania",
            ],
        ),
        (
            "west_romania",
            &[
                "centre_romania",
                "del_alfold",
                "northwest_romania",
                "southern_and_eastern_serbia",
                "southwest_oltenia",
                "vojvodina",
            ],
        ),
        (
            "belgrade",
            &[
                "southern_and_eastern_serbia",
                "sumadija_and_western_serbia",
                "vojvodina",
            ],
        ),
        (
            "vojvodina",
            &[
                "belgrade",
                "bosnia_and_herzegovina",
                "del_alfold",
                "panonska_hrvatska",
                "southern_and_eastern_serbia",
                "sumadija_and_western_serbia",
                "west_romania",
            ],
        ),
        (
            "sumadija_and_western_serbia",
            &[
                "belgrade",
                "bosnia_and_herzegovina",
                "kosovo",
                "montenegro",
                "southern_and_eastern_serbia",
                "vojvodina",
            ],
        ),
        (
            "southern_and_eastern_serbia",
            &[
                "belgrade",
                "kosovo",
                "north_macedonia",
                "northwest_bulgaria",
                "southwest_bulgaria",
                "southwest_oltenia",
                "sumadija_and_western_serbia",
                "vojvodina",
                "west_romania",
            ],
        ),
        ("volyn", &["lublin", "lviv", "rivne"]),
        (
            "rivne",
            &["khmelnytskyi", "lviv", "ternopil", "volyn", "zhytomyr"],
        ),
        (
            "lviv",
            &[
                "ivano_frankivsk",
                "lublin",
                "rivne",
                "subcarpathia",
                "ternopil",
                "volyn",
                "zakarpattia",
            ],
        ),
        (
            "zakarpattia",
            &[
                "eszak_alfold",
                "ivano_frankivsk",
                "lviv",
                "northwest_romania",
                "subcarpathia",
                "vychodne_slovensko",
            ],
        ),
        (
            "ivano_frankivsk",
            &[
                "chernivtsi",
                "lviv",
                "northwest_romania",
                "ternopil",
                "zakarpattia",
            ],
        ),
        (
            "ternopil",
            &[
                "chernivtsi",
                "ivano_frankivsk",
                "khmelnytskyi",
                "lviv",
                "rivne",
            ],
        ),
        (
            "chernivtsi",
            &[
                "ivano_frankivsk",
                "khmelnytskyi",
                "north_moldova",
                "northeast_romania",
                "ternopil",
                "vinnytsia",
            ],
        ),
        (
            "khmelnytskyi",
            &["chernivtsi", "rivne", "ternopil", "vinnytsia", "zhytomyr"],
        ),
        (
            "vinnytsia",
            &[
                "cherkasy",
                "chernivtsi",
                "khmelnytskyi",
                "kirovohrad",
                "kyiv_oblast",
                "north_moldova",
                "odesa",
                "south_moldova",
                "zhytomyr",
            ],
        ),
        (
            "zhytomyr",
            &["khmelnytskyi", "kyiv_oblast", "rivne", "vinnytsia"],
        ),
        (
            "kyiv_oblast",
            &[
                "cherkasy",
                "chernihiv",
                "kyiv",
                "poltava",
                "vinnytsia",
                "zhytomyr",
            ],
        ),
        ("kyiv", &["kyiv_oblast"]),
        ("chernihiv", &["kyiv_oblast", "poltava", "sumy"]),
        ("sumy", &["chernihiv", "kharkiv", "poltava"]),
        (
            "poltava",
            &[
                "cherkasy",
                "chernihiv",
                "dnipropetrovsk",
                "kharkiv",
                "kirovohrad",
                "kyiv_oblast",
                "sumy",
            ],
        ),
        (
            "cherkasy",
            &["kirovohrad", "kyiv_oblast", "poltava", "vinnytsia"],
        ),
        (
            "kirovohrad",
            &[
                "cherkasy",
                "dnipropetrovsk",
                "mykolaiv",
                "odesa",
                "poltava",
                "vinnytsia",
            ],
        ),
        (
            "dnipropetrovsk",
            &[
                "donetsk",
                "kharkiv",
                "kherson",
                "kirovohrad",
                "mykolaiv",
                "poltava",
                "zaporizhzhia",
            ],
        ),
        (
            "kharkiv",
            &["dnipropetrovsk", "donetsk", "luhansk", "poltava", "sumy"],
        ),
        ("luhansk", &["donetsk", "kharkiv"]),
        (
            "donetsk",
            &[
                "black_sea",
                "dnipropetrovsk",
                "kharkiv",
                "luhansk",
                "sea_of_azov",
                "zaporizhzhia",
            ],
        ),
        (
            "odesa",
            &[
                "black_sea",
                "centre_moldova",
                "kirovohrad",
                "mykolaiv",
                "south_moldova",
                "southeast_romania",
                "vinnytsia",
            ],
        ),
        (
            "mykolaiv",
            &[
                "black_sea",
                "dnipropetrovsk",
                "kherson",
                "kirovohrad",
                "odesa",
            ],
        ),
        (
            "kherson",
            &[
                "black_sea",
                "crimea",
                "dnipropetrovsk",
                "mykolaiv",
                "zaporizhzhia",
            ],
        ),
        (
            "zaporizhzhia",
            &[
                "black_sea",
                "dnipropetrovsk",
                "donetsk",
                "kherson",
                "sea_of_azov",
            ],
        ),
        (
            "crimea",
            &["black_sea", "kherson", "sea_of_azov", "sevastopol"],
        ),
        ("sevastopol", &["black_sea", "crimea"]),
        (
            "north_moldova",
            &[
                "centre_moldova",
                "chernivtsi",
                "northeast_romania",
                "south_moldova",
                "vinnytsia",
            ],
        ),
        (
            "centre_moldova",
            &[
                "north_moldova",
                "northeast_romania",
                "odesa",
                "south_moldova",
            ],
        ),
        (
            "south_moldova",
            &[
                "centre_moldova",
                "north_moldova",
                "northeast_romania",
                "odesa",
                "southeast_romania",
                "vinnytsia",
            ],
        ),
        (
            "northern_and_western",
            &[
                "atlantic_sea",
                "eastern_and_midland",
                "northern_ireland",
                "southern",
            ],
        ),
        (
            "southern",
            &[
                "atlantic_sea",
                "celtic_sea",
                "eastern_and_midland",
                "irish_sea",
                "northern_and_western",
                "st_georges_channel",
            ],
        ),
        (
            "eastern_and_midland",
            &[
                "irish_sea",
                "northern_and_western",
                "northern_ireland",
                "southern",
            ],
        ),
        (
            "tees_valley_and_durham",
            &[
                "cumbria",
                "north_sea",
                "north_yorkshire",
                "northumberland_and_tyne_and_wear",
            ],
        ),
        (
            "northumberland_and_tyne_and_wear",
            &[
                "cumbria",
                "north_sea",
                "southern_scotland",
                "tees_valley_and_durham",
            ],
        ),
        (
            "cumbria",
            &[
                "irish_sea",
                "lancashire",
                "north_yorkshire",
                "northumberland_and_tyne_and_wear",
                "southern_scotland",
                "tees_valley_and_durham",
            ],
        ),
        (
            "greater_manchester",
            &[
                "cheshire",
                "derbyshire_and_nottinghamshire",
                "lancashire",
                "merseyside",
                "west_yorkshire",
            ],
        ),
        (
            "lancashire",
            &[
                "cumbria",
                "greater_manchester",
                "irish_sea",
                "merseyside",
                "north_yorkshire",
                "west_yorkshire",
            ],
        ),
        (
            "cheshire",
            &[
                "derbyshire_and_nottinghamshire",
                "east_wales",
                "greater_manchester",
                "merseyside",
                "shropshire_and_staffordshire",
            ],
        ),
        (
            "merseyside",
            &["cheshire", "greater_manchester", "irish_sea", "lancashire"],
        ),
        (
            "east_yorkshire_and_northern_lincolnshire",
            &[
                "derbyshire_and_nottinghamshire",
                "lincolnshire",
                "north_sea",
                "north_yorkshire",
                "south_yorkshire",
            ],
        ),
        (
            "north_yorkshire",
            &[
                "cumbria",
                "east_yorkshire_and_northern_lincolnshire",
                "lancashire",
                "north_sea",
                "south_yorkshire",
                "tees_valley_and_durham",
                "west_yorkshire",
            ],
        ),
        (
            "south_yorkshire",
            &[
                "derbyshire_and_nottinghamshire",
                "east_yorkshire_and_northern_lincolnshire",
                "north_yorkshire",
                "west_yorkshire",
            ],
        ),
        (
            "west_yorkshire",
            &[
                "derbyshire_and_nottinghamshire",
                "greater_manchester",
                "lancashire",
                "north_yorkshire",
                "south_yorkshire",
            ],
        ),
        (
            "derbyshire_and_nottinghamshire",
            &[
                "cheshire",
                "east_yorkshire_and_northern_lincolnshire",
                "greater_manchester",
                "leicestershire_rutland_and_northamptonshire",
                "lincolnshire",
                "shropshire_and_staffordshire",
                "south_yorkshire",
                "west_yorkshire",
            ],
        ),
        (
            "leicestershire_rutland_and_northamptonshire",
            &[
                "bedfordshire_and_hertfordshire",
                "berkshire_buckinghamshire_and_oxfordshire",
                "derbyshire_and_nottinghamshire",
                "east_anglia",
                "herefordshire_worcestershire_and_warwickshire",
                "lincolnshire",
                "shropshire_and_staffordshire",
            ],
        ),
        (
            "lincolnshire",
            &[
                "derbyshire_and_nottinghamshire",
                "east_anglia",
                "east_yorkshire_and_northern_lincolnshire",
                "leicestershire_rutland_and_northamptonshire",
                "north_sea",
            ],
        ),
        (
            "herefordshire_worcestershire_and_warwickshire",
            &[
                "berkshire_buckinghamshire_and_oxfordshire",
                "east_wales",
                "gloucestershire_wiltshire_and_bristol",
                "leicestershire_rutland_and_northamptonshire",
                "shropshire_and_staffordshire",
                "west_midlands",
            ],
        ),
        (
            "shropshire_and_staffordshire",
            &[
                "cheshire",
                "derbyshire_and_nottinghamshire",
                "east_wales",
                "herefordshire_worcestershire_and_warwickshire",
                "leicestershire_rutland_and_northamptonshire",
                "west_midlands",
            ],
        ),
        (
            "west_midlands",
            &[
                "herefordshire_worcestershire_and_warwickshire",
                "shropshire_and_staffordshire",
            ],
        ),
        (
            "east_anglia",
            &[
                "bedfordshire_and_hertfordshire",
                "essex",
                "leicestershire_rutland_and_northamptonshire",
                "lincolnshire",
                "north_sea",
            ],
        ),
        (
            "bedfordshire_and_hertfordshire",
            &[
                "berkshire_buckinghamshire_and_oxfordshire",
                "east_anglia",
                "essex",
                "leicestershire_rutland_and_northamptonshire",
                "outer_london_east_and_north_east",
                "outer_london_west_and_north_west",
            ],
        ),
        (
            "essex",
            &[
                "bedfordshire_and_hertfordshire",
                "east_anglia",
                "north_sea",
                "outer_london_east_and_north_east",
            ],
        ),
        (
            "inner_london_west",
            &[
                "inner_london_east",
                "outer_london_south",
                "outer_london_west_and_north_west",
            ],
        ),
        (
            "inner_london_east",
            &[
                "inner_london_west",
                "outer_london_east_and_north_east",
                "outer_london_south",
                "outer_london_west_and_north_west",
            ],
        ),
        (
            "outer_london_east_and_north_east",
            &[
                "bedfordshire_and_hertfordshire",
                "essex",
                "inner_london_east",
                "kent",
                "outer_london_south",
                "outer_london_west_and_north_west",
            ],
        ),
        (
            "outer_london_south",
            &[
                "inner_london_east",
                "inner_london_west",
                "kent",
                "outer_london_east_and_north_east",
                "outer_london_west_and_north_west",
                "surrey_east_and_west_sussex",
            ],
        ),
        (
            "outer_london_west_and_north_west",
            &[
                "bedfordshire_and_hertfordshire",
                "berkshire_buckinghamshire_and_oxfordshire",
                "inner_london_east",
                "inner_london_west",
                "outer_london_east_and_north_east",
                "outer_london_south",
                "surrey_east_and_west_sussex",
            ],
        ),
        (
            "berkshire_buckinghamshire_and_oxfordshire",
            &[
                "bedfordshire_and_hertfordshire",
                "gloucestershire_wiltshire_and_bristol",
                "hampshire_and_isle_of_wight",
                "herefordshire_worcestershire_and_warwickshire",
                "leicestershire_rutland_and_northamptonshire",
                "outer_london_west_and_north_west",
                "surrey_east_and_west_sussex",
            ],
        ),
        (
            "surrey_east_and_west_sussex",
            &[
                "berkshire_buckinghamshire_and_oxfordshire",
                "english_channel",
                "hampshire_and_isle_of_wight",
                "kent",
                "outer_london_south",
                "outer_london_west_and_north_west",
            ],
        ),
        (
            "hampshire_and_isle_of_wight",
            &[
                "berkshire_buckinghamshire_and_oxfordshire",
                "dorset_and_somerset",
                "english_channel",
                "gloucestershire_wiltshire_and_bristol",
                "surrey_east_and_west_sussex",
            ],
        ),
        (
            "kent",
            &[
                "english_channel",
                "outer_london_east_and_north_east",
                "outer_london_south",
                "surrey_east_and_west_sussex",
            ],
        ),
        (
            "gloucestershire_wiltshire_and_bristol",
            &[
                "berkshire_buckinghamshire_and_oxfordshire",
                "dorset_and_somerset",
                "east_wales",
                "english_channel",
                "hampshire_and_isle_of_wight",
                "herefordshire_worcestershire_and_warwickshire",
            ],
        ),
        (
            "dorset_and_somerset",
            &[
                "devon",
                "english_channel",
                "gloucestershire_wiltshire_and_bristol",
                "hampshire_and_isle_of_wight",
            ],
        ),
        ("cornwall_and_isles_of_scilly", &["celtic_sea", "devon"]),
        (
            "devon",
            &[
                "celtic_sea",
                "cornwall_and_isles_of_scilly",
                "dorset_and_somerset",
                "english_channel",
            ],
        ),
        (
            "west_wales_and_the_valleys",
            &[
                "atlantic_sea",
                "east_wales",
                "irish_sea",
                "st_georges_channel",
            ],
        ),
        (
            "east_wales",
            &[
                "cheshire",
                "english_channel",
                "gloucestershire_wiltshire_and_bristol",
                "herefordshire_worcestershire_and_warwickshire",
                "irish_sea",
                "shropshire_and_staffordshire",
                "west_wales_and_the_valleys",
            ],
        ),
        (
            "north_eastern_scotland",
            &["eastern_scotland", "highlands_and_islands", "north_sea"],
        ),
        (
            "highlands_and_islands",
            &[
                "atlantic_sea",
                "eastern_scotland",
                "north_eastern_scotland",
                "north_sea",
                "west_central_scotland",
            ],
        ),
        (
            "eastern_scotland",
            &[
                "highlands_and_islands",
                "north_eastern_scotland",
                "north_sea",
                "southern_scotland",
                "west_central_scotland",
            ],
        ),
        (
            "west_central_scotland",
            &[
                "atlantic_sea",
                "eastern_scotland",
                "highlands_and_islands",
                "southern_scotland",
            ],
        ),
        (
            "southern_scotland",
            &[
                "atlantic_sea",
                "cumbria",
                "eastern_scotland",
                "irish_sea",
                "north_channel",
                "northumberland_and_tyne_and_wear",
                "west_central_scotland",
            ],
        ),
        (
            "northern_ireland",
            &[
                "eastern_and_midland",
                "irish_sea",
                "north_channel",
                "northern_and_western",
            ],
        ),
        (
            "andorra",
            &["cataluna", "languedoc_roussillon", "midi_pyrenees"],
        ),
        (
            "bosnia_and_herzegovina",
            &[
                "adriatic_sea",
                "jadranska_hrvatska",
                "montenegro",
                "panonska_hrvatska",
                "sumadija_and_western_serbia",
                "vojvodina",
            ],
        ),
        (
            "kosovo",
            &[
                "montenegro",
                "north_macedonia",
                "northern_albania",
                "southern_and_eastern_serbia",
                "sumadija_and_western_serbia",
            ],
        ),
        ("monaco", &["ligurian_sea", "provence_alpes_cote_d_azur"]),
        ("san_marino", &["emilia_romagna", "marche"]),
        ("vatican_city", &["lazio"]),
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
    // detached rings in the Netherlands, Belgium, Denmark and Germany, the
    // Hel peninsula and NUTS exclave rings of Polish Pomerania, Silesia,
    // Mazovia and the Warsaw Capital Region, the Baltic and Atlantic islands
    // of Norway, Sweden, Finland, Croatia and Portugal, and the inland lakes
    // cut out of the Alpine, Central European and Nordic regions.
    let ring_count = |key: &str| map.province_by_key(key).map(|p| p.polygons.len());
    for (key, expected) in [
        ("atlantic_sea", 4),
        ("celtic_sea", 1),
        ("bay_of_biscay", 1),
        ("irish_sea", 2),
        ("north_channel", 1),
        ("st_georges_channel", 1),
        ("english_channel", 1),
        ("norwegian_sea", 1),
        ("north_sea", 5),
        ("wadden_sea", 1),
        ("skagerrak", 1),
        ("kattegat", 1),
        ("kiel_canal", 1),
        ("baltic_sea", 9),
        ("gulf_of_bothnia", 1),
        ("gulf_of_finland", 1),
        ("gulf_of_riga", 1),
        ("barents_sea", 1),
        ("white_sea", 1),
        ("ligurian_sea", 1),
        ("tyrrhenian_sea", 1),
        ("adriatic_sea", 1),
        ("ionian_sea", 1),
        ("mediterranean_sea", 6),
        ("alboran_sea", 1),
        ("aegean_sea", 1),
        ("sea_of_azov", 1),
        ("black_sea", 4),
        ("groningen", 3),
        ("friesland", 7),
        ("drenthe", 1),
        ("overijssel", 3),
        ("flevoland", 5),
        ("gelderland", 2),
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
        ("schleswig_holstein", 19),
        ("hamburg", 3),
        ("lueneburg", 1),
        ("hanover", 1),
        ("brunswick", 1),
        ("bremen", 3),
        ("mecklenburg_vorpommern", 12),
        ("brandenburg", 3),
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
        ("tuebingen", 4),
        ("swabia", 1),
        ("middle_franconia", 1),
        ("lower_franconia", 2),
        ("upper_franconia", 1),
        ("upper_palatinate", 1),
        ("lower_bavaria", 1),
        ("upper_bavaria", 1),
        ("west_pomerania", 2),
        ("lubusz", 1),
        ("greater_poland", 1),
        ("kuyavia_pomerania", 1),
        ("pomerania", 3),
        ("warmia_masuria", 7),
        ("podlasie", 2),
        ("warsaw_capital", 2),
        ("mazovia", 3),
        ("lodz", 1),
        ("lublin", 1),
        ("lower_silesia", 1),
        ("opole", 1),
        ("silesia", 3),
        ("lesser_poland", 1),
        ("holy_cross", 1),
        ("subcarpathia", 1),
        ("ile_de_france", 1),
        ("centre_val_de_loire", 1),
        ("bourgogne", 1),
        ("franche_comte", 1),
        ("basse_normandie", 2),
        ("haute_normandie", 1),
        ("nord_pas_de_calais", 1),
        ("picardie", 2),
        ("alsace", 1),
        ("champagne_ardenne", 1),
        ("lorraine", 1),
        ("pays_de_la_loire", 3),
        ("brittany", 15),
        ("aquitaine", 3),
        ("limousin", 1),
        ("poitou_charentes", 5),
        ("languedoc_roussillon", 1),
        ("midi_pyrenees", 2),
        ("auvergne", 1),
        ("rhone_alpes", 1),
        ("provence_alpes_cote_d_azur", 11),
        ("corse", 3),
        ("region_lemanique", 2),
        ("espace_mittelland", 5),
        ("nordwestschweiz", 2),
        ("zurich", 1),
        ("ostschweiz", 2),
        ("zentralschweiz", 1),
        ("ticino", 1),
        ("burgenland", 1),
        ("niederosterreich", 1),
        ("wien", 1),
        ("karnten", 1),
        ("steiermark", 1),
        ("oberosterreich", 1),
        ("salzburg", 1),
        ("tirol", 2),
        ("vorarlberg", 1),
        ("praha", 1),
        ("stredni_cechy", 1),
        ("jihozapad", 1),
        ("severozapad", 1),
        ("severovychod", 1),
        ("jihovychod", 1),
        ("stredni_morava", 1),
        ("moravskoslezsko", 1),
        ("bratislava_region", 1),
        ("zapadne_slovensko", 1),
        ("stredne_slovensko", 1),
        ("vychodne_slovensko", 1),
        ("budapest", 1),
        ("pest", 1),
        ("kozep_dunantul", 1),
        ("nyugat_dunantul", 1),
        ("del_dunantul", 2),
        ("eszak_magyarorszag", 1),
        ("eszak_alfold", 1),
        ("del_alfold", 1),
        ("vzhodna_slovenija", 1),
        ("zahodna_slovenija", 1),
        ("grad_zagreb", 1),
        ("sjeverna_hrvatska", 2),
        ("panonska_hrvatska", 1),
        ("jadranska_hrvatska", 92),
        ("piemonte", 1),
        ("valle_d_aosta", 1),
        ("liguria", 1),
        ("lombardia", 2),
        ("bolzano", 1),
        ("trento", 1),
        ("veneto", 10),
        ("friuli_venezia_giulia", 7),
        ("emilia_romagna", 1),
        ("toscana", 10),
        ("umbria", 2),
        ("marche", 1),
        ("lazio", 7),
        ("abruzzo", 1),
        ("molise", 1),
        ("campania", 4),
        ("puglia", 4),
        ("basilicata", 1),
        ("calabria", 1),
        ("sicilia", 17),
        ("sardegna", 15),
        ("galicia", 9),
        ("asturias", 1),
        ("cantabria", 2),
        ("pais_vasco", 1),
        ("navarra", 3),
        ("la_rioja", 1),
        ("aragon", 1),
        ("madrid", 2),
        ("castilla_y_leon", 4),
        ("castilla_la_mancha", 5),
        ("extremadura", 3),
        ("cataluna", 3),
        ("comunitat_valenciana", 2),
        ("illes_balears", 12),
        ("andalucia", 2),
        ("region_de_murcia", 4),
        ("norte", 2),
        ("centro", 2),
        ("lisboa", 2),
        ("alentejo", 1),
        ("algarve", 4),
        ("stockholm", 114),
        ("ostra_mellansverige", 64),
        ("smaland_med_oarna", 43),
        ("sydsverige", 18),
        ("vastsverige", 64),
        ("norra_mellansverige", 34),
        ("mellersta_norrland", 37),
        ("ovre_norrland", 133),
        ("oslo_og_viken", 26),
        ("innlandet", 3),
        ("agder", 48),
        ("vestlandet", 247),
        ("trondelag", 120),
        ("nord_norge", 390),
        ("helsinki_uusimaa", 59),
        ("lansi_suomi", 91),
        ("etela_suomi", 216),
        ("pohjois_ja_ita_suomi", 60),
        ("northern_albania", 1),
        ("central_albania", 1),
        ("southern_albania", 2),
        ("northwest_bulgaria", 1),
        ("north_central_bulgaria", 1),
        ("northeast_bulgaria", 2),
        ("southeast_bulgaria", 3),
        ("southwest_bulgaria", 1),
        ("south_central_bulgaria", 1),
        ("attica", 22),
        ("north_aegean", 17),
        ("south_aegean", 97),
        ("crete", 14),
        ("eastern_macedonia_and_thrace", 4),
        ("central_macedonia", 3),
        ("western_macedonia", 1),
        ("epirus", 2),
        ("thessaly", 15),
        ("ionian_islands", 26),
        ("western_greece", 2),
        ("central_greece", 13),
        ("peloponnese", 11),
        ("liechtenstein", 1),
        ("malta", 3),
        ("montenegro", 1),
        ("north_macedonia", 1),
        ("northwest_romania", 1),
        ("centre_romania", 1),
        ("northeast_romania", 1),
        ("southeast_romania", 3),
        ("south_muntenia", 2),
        ("bucharest_ilfov", 1),
        ("southwest_oltenia", 1),
        ("west_romania", 2),
        ("belgrade", 1),
        ("vojvodina", 1),
        ("sumadija_and_western_serbia", 1),
        ("southern_and_eastern_serbia", 1),
        ("volyn", 1),
        ("rivne", 1),
        ("lviv", 1),
        ("zakarpattia", 1),
        ("ivano_frankivsk", 2),
        ("ternopil", 1),
        ("chernivtsi", 1),
        ("khmelnytskyi", 1),
        ("vinnytsia", 1),
        ("zhytomyr", 1),
        ("kyiv_oblast", 3),
        ("kyiv", 1),
        ("chernihiv", 2),
        ("sumy", 1),
        ("poltava", 1),
        ("cherkasy", 1),
        ("kirovohrad", 2),
        ("dnipropetrovsk", 1),
        ("kharkiv", 1),
        ("luhansk", 1),
        ("donetsk", 2),
        ("odesa", 1),
        ("mykolaiv", 1),
        ("kherson", 1),
        ("zaporizhzhia", 1),
        ("crimea", 1),
        ("sevastopol", 2),
        ("north_moldova", 2),
        ("centre_moldova", 1),
        ("south_moldova", 5),
        ("northern_and_western", 38),
        ("southern", 25),
        ("eastern_and_midland", 4),
        ("tees_valley_and_durham", 1),
        ("northumberland_and_tyne_and_wear", 3),
        ("cumbria", 3),
        ("greater_manchester", 1),
        ("lancashire", 1),
        ("cheshire", 1),
        ("merseyside", 2),
        ("east_yorkshire_and_northern_lincolnshire", 1),
        ("north_yorkshire", 1),
        ("south_yorkshire", 1),
        ("west_yorkshire", 1),
        ("derbyshire_and_nottinghamshire", 1),
        ("leicestershire_rutland_and_northamptonshire", 1),
        ("lincolnshire", 1),
        ("herefordshire_worcestershire_and_warwickshire", 1),
        ("shropshire_and_staffordshire", 1),
        ("west_midlands", 1),
        ("east_anglia", 1),
        ("bedfordshire_and_hertfordshire", 1),
        ("essex", 2),
        ("inner_london_west", 2),
        ("inner_london_east", 2),
        ("outer_london_east_and_north_east", 2),
        ("outer_london_south", 1),
        ("outer_london_west_and_north_west", 1),
        ("berkshire_buckinghamshire_and_oxfordshire", 1),
        ("surrey_east_and_west_sussex", 1),
        ("hampshire_and_isle_of_wight", 3),
        ("kent", 2),
        ("gloucestershire_wiltshire_and_bristol", 1),
        ("dorset_and_somerset", 3),
        ("cornwall_and_isles_of_scilly", 5),
        ("devon", 3),
        ("west_wales_and_the_valleys", 7),
        ("east_wales", 1),
        ("north_eastern_scotland", 1),
        ("highlands_and_islands", 165),
        ("eastern_scotland", 1),
        ("west_central_scotland", 1),
        ("southern_scotland", 2),
        ("northern_ireland", 4),
        ("andorra", 1),
        ("bosnia_and_herzegovina", 1),
        ("kosovo", 1),
        ("monaco", 1),
        ("san_marino", 1),
        ("vatican_city", 1),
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
        ("northwest_bulgaria", 1),
        ("north_central_bulgaria", 1),
        ("south_muntenia", 1),
        ("southwest_oltenia", 2),
        ("northern_ireland", 1),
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
    let schleswig_holstein_id = province(campaign.map(), "schleswig_holstein")?;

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
  (unless (= 354 (province-count))
    (error "wrong province count"))
  (unless (string=? "en" (map-language))
    (error "wrong map language"))
  (unless (string=? "Europa" (map-name-in "nl"))
    (error "wrong Dutch map name"))
  (unless (string=? "Europe" (map-name-in "en"))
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
  (unless (string=? "Europa" (map-name-in "pl"))
    (error "wrong Polish map name"))
  (unless (string=? "Małopolskie" (province-endonym "lesser_poland"))
    (error "wrong Lesser Poland endonym"))
  (unless (string=? "Bretagne" (province-endonym "brittany"))
    (error "wrong Brittany endonym"))
  (unless (string=? "Breizh" (province-name-in "brittany" "br"))
    (error "wrong Breton name for Brittany"))
  (unless (string=? "Elsass" (province-exonym "alsace" "de"))
    (error "wrong German exonym for Alsace"))
  (unless (string=? "Bozen" (province-name-in "bolzano" "de"))
    (error "wrong German name for South Tyrol"))
  (unless (string=? "Catalunya" (province-name-in "cataluna" "ca"))
    (error "wrong Catalan name for Catalonia"))
  (unless (string=? "Euskadi" (province-name-in "pais_vasco" "eu"))
    (error "wrong Basque name for the Basque Country"))
  (unless (string=? "Helsingfors-Nyland"
                    (province-name-in "helsinki_uusimaa" "sv"))
    (error "wrong Swedish name for Helsinki-Uusimaa"))
  (let ((medieval (province-data-at "brittany" 1200)))
    (unless (eq? 'duchy_of_brittany (cdr (assq 'country medieval)))
      (error "wrong medieval country for brittany")))
  (let ((early (province-data-at "budapest" 1600)))
    (unless (eq? 'ottoman_empire (cdr (assq 'country early)))
      (error "wrong early-modern country for budapest")))
  (let ((data (province-data "lombardia")))
    (unless (eq? 'italy (cdr (assq 'country data)))
      (error "wrong modern country for lombardia"))
    (let* ((divisions (cdr (assq 'divisions data)))
           (capital (car divisions)))
      (unless (eq? 'comune (cdr (assq 'local-kind capital)))
        (error "wrong division local kind for lombardia"))
      (unless (string=? "Milano" (cdr (assq 'name capital)))
        (error "wrong division name for lombardia"))))
  (unless (string=? "Hauptstadtregion Warschau"
                    (province-exonym "warsaw_capital" "de"))
    (error "wrong German exonym for the Warsaw Capital Region"))
  ;; Terrain traits, both from the dedicated callback and in province-data.
  (unless (equal? '(mountainous valley) (province-traits "upper_bavaria"))
    (error "wrong traits for upper_bavaria"))
  (unless (equal? '(marsh plain) (province-traits "groningen"))
    (error "wrong traits for groningen"))
  (unless (equal? '(rough shallow tidal) (province-traits "north_sea"))
    (error "wrong traits for the North Sea"))
  (unless (equal? '(calm reefs) (province-traits "aegean_sea"))
    (error "wrong traits for the Aegean Sea"))
  (unless (equal? '(trait mountainous) (assq 'trait '((trait mountainous))))
    (error "trait forms are not read"))
  (unless (equal? '(mountainous valley)
                  (cdr (assq 'traits (province-data "upper_bavaria"))))
    (error "province-data lost the traits of upper_bavaria"))
  (unless (equal? '(plain valley marsh mountainous)
                  (cdr (assq 'traits (province-data "veneto"))))
    (error "province-data should list traits dominant first"))
  (unless (eq? #f (province-traits "missing"))
    (error "missing province traits should be #f"))
  (unless (eq? #f (province-traits 42))
    (error "non-string province traits should be #f"))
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
    check_eq(campaign.owned_count(), 39, "owned after setup")?;
    check_eq(campaign.realm_count(), 18, "realm count after setup")?;

    // Tick 1: each realm claims the first frontier province it can reach.
    // The three Dutch realms keep the first three provinces of the map order;
    // the twelve realms further east, north, west and south claim one each.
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
    for (key, realm, label) in [
        (
            "midtjylland",
            "denmark",
            "denmark claims Central Denmark on tick 1",
        ),
        (
            "smaland_med_oarna",
            "sweden",
            "sweden claims Småland on tick 1",
        ),
        ("lueneburg", "prussia", "prussia claims Lüneburg on tick 1"),
        ("swabia", "bavaria", "bavaria claims Swabia on tick 1"),
        (
            "burgenland",
            "austria",
            "austria claims Burgenland on tick 1",
        ),
        ("jihozapad", "bohemia", "bohemia claims Southwest on tick 1"),
        (
            "kuyavia_pomerania",
            "poland",
            "poland claims Kuyavia-Pomerania on tick 1",
        ),
        (
            "zapadne_slovensko",
            "hungary",
            "hungary claims Western Slovakia on tick 1",
        ),
        ("karnten", "venice", "venice claims Carinthia on tick 1"),
        ("bourgogne", "france", "france claims Burgundy on tick 1"),
        ("aragon", "castile", "castile claims Aragon on tick 1"),
        (
            "castilla_y_leon",
            "portugal",
            "portugal claims Castile and León on tick 1",
        ),
    ] {
        check_eq(
            campaign.owner_key(province(campaign.map(), key)?),
            Some(realm),
            label,
        )?;
    }
    check_eq(campaign.owned_count(), 57, "owned after tick 1")?;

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
    check_eq(campaign.owned_count(), 57, "owned after stale-hook check")?;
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
    // All twelve Dutch land provinces are owned while the other realms
    // continue in their own countries.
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
    check_eq(
        campaign.owner_key(schleswig_holstein_id),
        Some("prussia"),
        "prussia claims Schleswig-Holstein on tick 2",
    )?;
    check_eq(
        campaign.owner_key(province(campaign.map(), "aquitaine")?),
        Some("castile"),
        "castile claims Aquitaine on tick 2",
    )?;
    check_eq(campaign.owned_count(), 75, "owned provinces after tick 2")?;
    check_eq(
        campaign.owner_key(north_sea_id),
        None,
        "north_sea stays unowned",
    )?;
    check_eq(campaign.realm_count(), 18, "realm count")?;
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
    // Frisia continues into Lower Saxony at Hanover.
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
        expanded.owner_key(province(expanded.map(), "hanover")?),
        Some("frisia"),
        "frisia claims Hanover on tick 3",
    )?;
    check_eq(expanded.owned_count(), 91, "owned provinces after tick 3")?;
    check_eq(
        expanded.owner_key(brussels_id),
        None,
        "brussels still unowned after tick 3",
    )?;

    // Tick 4 continues through Flanders: Holland claims Oost-Vlaanderen,
    // Brabant claims Vlaams-Brabant and Frisia claims Brunswick.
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
        expanded.owner_key(province(expanded.map(), "brunswick")?),
        Some("frisia"),
        "frisia claims Brunswick on tick 4",
    )?;
    check_eq(expanded.owned_count(), 107, "owned provinces after tick 4")?;

    // Later ticks fill the spaces between the eighteen realms: the Dutch and
    // German lands, Luxembourg, France, the Alps, Italy, the Balkans,
    // Scandinavia, Iberia, Finland, Ukraine, the microstates and the British
    // Isles.  The full thirty-eight tick run claims every land province and
    // leaves the sea alone.
    let mut finished = expanded.clone();
    for tick in 5..=38 {
        engine
            .run_tick(&mut finished, tick)
            .map_err(|error| format!("tick {tick} failed: {error}"))?;
    }
    check_eq(finished.owned_count(), 326, "owned provinces after tick 38")?;
    check_eq(finished.owner_key(north_sea_id), None, "sea stays unowned")?;
    // Each realm ends where its neighbours left room: Denmark keeps its
    // islands, Prussia holds Berlin, Bavaria keeps Upper Bavaria, Poland holds
    // West Pomerania, Austria reaches Subcarpathia, Ireland holds all three
    // Irish regions and the eighteen realms share the rest of the map.
    for (key, realm, label) in [
        (
            "hovedstaden",
            "denmark",
            "denmark holds the Danish Capital Region",
        ),
        ("luxembourg", "brabant", "brabant holds Luxembourg"),
        ("berlin", "prussia", "prussia holds Berlin"),
        ("upper_bavaria", "bavaria", "bavaria holds Upper Bavaria"),
        ("west_pomerania", "poland", "poland holds West Pomerania"),
        ("subcarpathia", "austria", "austria holds Subcarpathia"),
        ("brittany", "castile", "castile holds Brittany"),
        (
            "corse",
            "castile",
            "castile holds Corsica across the strait",
        ),
        ("wien", "austria", "austria holds Vienna"),
        ("praha", "bohemia", "bohemia holds Prague"),
        ("budapest", "hungary", "hungary holds Budapest"),
        ("grad_zagreb", "austria", "austria holds Zagreb"),
        (
            "zahodna_slovenija",
            "venice",
            "venice holds Western Slovenia",
        ),
        (
            "stockholm",
            "sweden",
            "sweden holds Stockholm across the Øresund",
        ),
        ("oslo_og_viken", "sweden", "sweden holds Oslo and Viken"),
        (
            "sicilia",
            "castile",
            "castile holds Sicily across the strait",
        ),
        ("sardegna", "castile", "castile holds Sardinia"),
        ("cataluna", "portugal", "portugal holds Catalonia"),
        (
            "illes_balears",
            "portugal",
            "portugal holds the Balearic Islands",
        ),
        ("madrid", "castile", "castile holds Madrid"),
        ("lisboa", "portugal", "portugal holds Lisbon"),
        (
            "helsinki_uusimaa",
            "sweden",
            "sweden holds Helsinki-Uusimaa",
        ),
        (
            "pohjois_ja_ita_suomi",
            "sweden",
            "sweden holds North and East Finland",
        ),
        ("veneto", "venice", "venice holds Veneto"),
        ("ile_de_france", "france", "france holds Île-de-France"),
        (
            "highlands_and_islands",
            "scotland",
            "scotland holds the Highlands",
        ),
        ("east_wales", "england", "england holds East Wales"),
        (
            "northern_ireland",
            "ireland",
            "ireland holds Northern Ireland",
        ),
        (
            "northern_and_western",
            "ireland",
            "ireland holds Northern and Western",
        ),
    ] {
        check_eq(
            finished.owner_key(province(finished.map(), key)?),
            Some(realm),
            label,
        )?;
    }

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
        save.starts_with("kortr-save 2\nmap \"Europe\"\nsize 8080 9500\nprovinces 354\ntick 2\n"),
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
    check_eq(resumed.realm_count(), 18, "resumed realm count")?;
    check_eq(resumed.owned_count(), 75, "resumed owned count")?;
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
        75,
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

    // Render at 808x950, one tenth of the 8080x9500 canvas, so even the
    // smallest enclaves cover a pixel.
    let frame = render_software(&campaign, 808, 950, MapMode::Political)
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
    // Texel's ring shifts with the map: pixel (244,472) samples the island.
    check_eq(
        frame.province_at(244, 472),
        Some(noord_holland_id),
        "picking Texel as part of Noord-Holland",
    )?;
    check_eq(
        frame.pixel(noord_holland_at.0, noord_holland_at.1),
        Some(Rgb::new(0xcb, 0x59, 0x46)),
        "Noord-Holland colour",
    )?;
    // A 480x270 window letterboxes the 8080x9500 map left and right at scale
    // 270/9500, so the corner shows the background.
    let letterboxed = render_software(&campaign, 480, 270, MapMode::Political)
        .map_err(|error| error.to_string())?;
    check_eq(
        letterboxed.province_at(0, 0),
        None,
        "left letterbox is background",
    )?;
    check_eq(
        letterboxed.province_at(479, 269),
        None,
        "right letterbox is background",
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

    let culture_frame = render_software(&campaign, 808, 950, MapMode::Culture)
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

    let religion_frame = render_software(&campaign, 808, 950, MapMode::Religion)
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

    let country_frame = render_software(&campaign, 808, 950, MapMode::Country)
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

    let terrain_frame = render_software(&campaign, 808, 950, MapMode::Terrain)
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

    // The NUTS regions include inland water: the IJsselmeer and the
    // Markermeer sit inside Flevoland, Friesland and Noord-Holland, and lakes
    // such as Vänern, Balaton, Geneva and Saimaa sit inside a region.  The
    // generator cuts the bundled lake outlines out of the provinces, so the
    // sea zone underneath shows through.  At one fifth of the canvas
    // (1616x1900) these pixels land on water, not on land.
    let water_frame = render_software(&campaign, 1616, 1900, MapMode::Political)
        .map_err(|error| error.to_string())?;
    for (label, x, y) in [
        ("the Markermeer", 501, 974),
        ("the IJsselmeer", 505, 959),
        ("Vänern", 750, 650),
        ("Lake Balaton", 903, 1256),
        ("Lake Geneva", 540, 1286),
        ("Lake Saimaa", 1230, 528),
    ] {
        let picked = water_frame.province_at(x, y).map(|id| {
            let province = campaign.map().province(id).unwrap();
            (province.key.clone(), province.kind.as_str())
        });
        check(
            matches!(picked, Some((_, "sea"))),
            format!("{label} should be water, picked {picked:?}"),
        )?;
    }
    // Flevoland keeps its polders as land: the Noordoostpolder, the southern
    // polders that the lake outline leaves as an island, and three small
    // polder rings.
    check_eq(
        campaign
            .map()
            .province_by_key("flevoland")
            .map(|province| province.polygons.len()),
        Some(5),
        "Flevoland polder rings after the water cut",
    )?;
    check_eq(
        campaign
            .map()
            .province_by_key("etela_suomi")
            .map(|province| province.holes.len()),
        Some(0),
        "Etelä-Suomi keeps no hole once its lake is cut",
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

    // The interactive session keeps the rules engine alive beside the
    // campaign: it opens at setup, steps one tick on demand, and writes the
    // requested save and log when the window would close.
    let session_save =
        std::env::temp_dir().join(format!("kortr-session-save-{}.save", std::process::id()));
    let session_log =
        std::env::temp_dir().join(format!("kortr-session-log-{}.log", std::process::id()));
    let scenario = Scenario::open(&directory).map_err(|error| error.to_string())?;
    let mut session = scenario
        .open_session(&RunOptions {
            ticks: 0,
            save: Some(session_save.clone()),
            log: Some(session_log.clone()),
            ..RunOptions::default()
        })
        .map_err(|error| error.to_string())?;
    check(session.can_advance(), "a rules session can advance ticks")?;
    check_eq(session.campaign().tick(), 0, "session opens at tick 0")?;
    check_eq(session.ticks_run(), 0, "session ticks run")?;
    check_eq(
        session.campaign().owned_count(),
        39,
        "session setup owned provinces",
    )?;
    session.advance_tick().map_err(|error| error.to_string())?;
    check_eq(session.campaign().tick(), 1, "session advances one tick")?;
    check_eq(session.ticks_run(), 1, "session ticks after advance")?;
    check_eq(
        session.campaign().owned_count(),
        57,
        "session owned provinces after one tick",
    )?;
    let (saved, logged) = session.finish().map_err(|error| error.to_string())?;
    check_eq(saved, Some(session_save.clone()), "session saved path")?;
    check_eq(logged, Some(session_log.clone()), "session logged path")?;
    let save_text = std::fs::read_to_string(&session_save)
        .map_err(|error| format!("could not read the session save: {error}"))?;
    check(
        save_text.contains("provinces 354\ntick 1\n"),
        format!("session save did not include the stepped tick: {save_text}"),
    )?;
    let log_text = std::fs::read_to_string(&session_log)
        .map_err(|error| format!("could not read the session log: {error}"))?;
    check(
        log_text.contains("owner overijssel frisia\n"),
        format!("session log did not record the stepped tick: {log_text}"),
    )?;
    let _ = std::fs::remove_file(&session_save);
    let _ = std::fs::remove_file(&session_log);

    Ok(())
}
