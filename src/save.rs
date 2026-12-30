// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Save games: a versioned, readable text file for campaign state.
//!
//! A save stores what changes during a game, not the map: the tick, every
//! realm with its optional colour and language, every pending event, and
//! every owned province.  Provinces and realms are named by their stable
//! keys, never by array index, so reordering a map file does not silently
//! give provinces the wrong owners.  The file also records the map name, size
//! and province count, and loading checks them, so a save cannot be applied
//! to a different map by accident.
//!
//! ```text
//! kortr-save 2
//! map "The Netherlands"
//! size 1440 810
//! provinces 15
//! tick 2
//! event 3 harvest
//! event 4 festival "north field"
//! realm frisia "#3f7fd1"
//! realm holland "#cb5946"
//! owner groningen frisia
//! owner friesland frisia
//! ```
//!
//! Version 2 adds `event TICK NAME` lines for events scheduled for future
//! ticks.  A pending event with a payload writes a quoted fourth token:
//! `event TICK NAME "PAYLOAD"`.  Old version 2 saves without payloads and
//! version 1 saves still load; version 1 saves simply have no pending events.
//!
//! Saves share the map format's lexical rules: blank lines, `#` comments,
//! quoted strings with `\"` and `\\`, and bare ASCII keys.  Colours are quoted
//! because `#` outside quotes would start a comment.  Events appear in firing
//! order, owners in map order and realms in ID order, so the same state
//! always produces the same bytes.
//!
//! Loading is atomic: the whole file is parsed and checked before the campaign
//! is cleared, so a bad save leaves the current state untouched.  Every error
//! that comes from a known line reports its 1-based line number.

use std::collections::HashSet;
use std::fmt::{self, Write as _};
use std::path::Path;

use crate::campaign::{Campaign, CampaignError, Rgb};
use crate::map::{Map, ProvinceId, is_valid_key, is_valid_language_tag, normalize_language_tag};

/// The save format version written by this build.  Loading accepts this
/// version and every earlier version from [`MIN_SAVE_FORMAT_VERSION`] up,
/// and rejects other versions with a clear message instead of guessing.
pub const SAVE_FORMAT_VERSION: u32 = 2;

/// The oldest save format version this build can still load.
pub const MIN_SAVE_FORMAT_VERSION: u32 = 1;

/// A save file that cannot be read, parsed or applied.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SaveError {
    /// 1-based source line when the error belongs to one.
    pub line: Option<usize>,
    pub message: String,
}

impl SaveError {
    fn general(message: impl Into<String>) -> Self {
        Self {
            line: None,
            message: message.into(),
        }
    }

    fn at(line: usize, message: impl Into<String>) -> Self {
        Self {
            line: Some(line),
            message: message.into(),
        }
    }
}

impl fmt::Display for SaveError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.line {
            Some(line) => write!(formatter, "line {line}: {}", self.message),
            None => formatter.write_str(&self.message),
        }
    }
}

impl std::error::Error for SaveError {}

/// Everything needed to restore a campaign, already validated against a map.
struct ParsedSave {
    realms: Vec<(String, Option<Rgb>, Option<String>)>,
    owners: Vec<Option<String>>,
    events: Vec<(usize, u32, String, Option<String>)>,
    tick: u32,
}

/// Serialise a campaign to the `kortr-save 2` text format.
///
/// The output is deterministic: pending events follow firing order (payloads
/// are quoted strings), realms follow the campaign's realm order, owned
/// provinces follow map order, and map names are quoted with the same escapes
/// the map parser accepts.
pub fn save_text(campaign: &Campaign) -> String {
    let map = campaign.map();
    let mut out = String::new();

    let _ = writeln!(out, "kortr-save {SAVE_FORMAT_VERSION}");
    let _ = writeln!(out, "map {}", quote(map.name()));
    let _ = writeln!(out, "size {} {}", map.width(), map.height());
    let _ = writeln!(out, "provinces {}", map.len());
    let _ = writeln!(out, "tick {}", campaign.tick());

    for event in campaign.events() {
        let _ = writeln!(
            out,
            "{}",
            format_event_line(event.tick, &event.name, event.payload.as_deref())
        );
    }

    for realm in campaign.realms() {
        match realm.color {
            Some(color) => {
                let _ = writeln!(out, "realm {} \"{color}\"", realm.key);
            }
            None => {
                let _ = writeln!(out, "realm {}", realm.key);
            }
        }
        if let Some(language) = realm.language.as_deref() {
            let _ = writeln!(out, "realm-language {} {language}", realm.key);
        }
    }

    for province in map.provinces() {
        if let Some(owner) = campaign.owner_key(province.id) {
            let _ = writeln!(out, "owner {} {}", province.key, owner);
        }
    }

    out
}

/// Write a campaign's state to a save file.
pub fn save_to_file(campaign: &Campaign, path: &Path) -> Result<(), SaveError> {
    std::fs::write(path, save_text(campaign))
        .map_err(|error| SaveError::general(format!("could not write {}: {error}", path.display())))
}

/// Replace `campaign`'s state with the contents of a save file.
///
/// The campaign's map is kept.  The file must describe that same map; a
/// mismatch or any other error leaves the campaign unchanged.
pub fn load_save_file(campaign: &mut Campaign, path: &Path) -> Result<(), SaveError> {
    let source = std::fs::read_to_string(path).map_err(|error| {
        SaveError::general(format!("could not read {}: {error}", path.display()))
    })?;
    load_save(campaign, &source)
}

/// Replace `campaign`'s state with a save in `kortr-save` text format.
///
/// Loading clears the old owners, realms, colours, pending events and tick
/// only after the whole save has parsed and validated, so an error leaves the
/// campaign exactly as it was.
pub fn load_save(campaign: &mut Campaign, source: &str) -> Result<(), SaveError> {
    let parsed = parse_save(campaign.map(), source)?;
    apply_save(campaign, parsed)
}

fn parse_save(map: &Map, source: &str) -> Result<ParsedSave, SaveError> {
    let mut header_seen = false;
    let mut save_version = 0u32;
    let mut seen_map = false;
    let mut seen_size = false;
    let mut seen_provinces = false;
    let mut tick: Option<u32> = None;
    let mut events: Vec<(usize, u32, String, Option<String>)> = Vec::new();
    let mut realms: Vec<(String, Option<Rgb>, Option<String>)> = Vec::new();
    let mut declared_realms: HashSet<String> = HashSet::new();
    let mut realm_languages: Vec<(usize, String, String)> = Vec::new();
    let mut languages_set: HashSet<String> = HashSet::new();
    let mut owners: Vec<Option<(usize, String)>> = vec![None; map.len()];

    for (line_index, raw_line) in source.lines().enumerate() {
        let line = line_index + 1;
        let tokens = tokenize(raw_line).map_err(|message| SaveError::at(line, message))?;

        if tokens.is_empty() {
            continue;
        }

        if !header_seen {
            if tokens[0] != "kortr-save" {
                return Err(SaveError::at(
                    line,
                    format!(
                        "save must start with `kortr-save` and a version from {MIN_SAVE_FORMAT_VERSION} to {SAVE_FORMAT_VERSION}"
                    ),
                ));
            }
            if tokens.len() != 2 {
                return Err(SaveError::at(line, "kortr-save needs a version number"));
            }
            let version = parse_whole_u32(&tokens[1], line, "version")?;
            if !(MIN_SAVE_FORMAT_VERSION..=SAVE_FORMAT_VERSION).contains(&version) {
                return Err(SaveError::at(
                    line,
                    format!(
                        "unsupported save version {version} (this build reads versions {MIN_SAVE_FORMAT_VERSION} and {SAVE_FORMAT_VERSION})"
                    ),
                ));
            }
            save_version = version;
            header_seen = true;
            continue;
        }

        match tokens[0].as_str() {
            "kortr-save" => {
                return Err(SaveError::at(line, "kortr-save may appear only once"));
            }
            "map" => {
                if tokens.len() != 2 {
                    return Err(SaveError::at(line, "map needs one name"));
                }
                if seen_map {
                    return Err(SaveError::at(line, "map may appear only once"));
                }
                if tokens[1] != map.name() {
                    return Err(SaveError::at(
                        line,
                        format!(
                            "save is for map `{}`, but this map is `{}`",
                            tokens[1],
                            map.name()
                        ),
                    ));
                }
                seen_map = true;
            }
            "size" => {
                if tokens.len() != 3 {
                    return Err(SaveError::at(line, "size needs WIDTH HEIGHT"));
                }
                if seen_size {
                    return Err(SaveError::at(line, "size may appear only once"));
                }
                let width = parse_whole_u32(&tokens[1], line, "width")?;
                let height = parse_whole_u32(&tokens[2], line, "height")?;
                if width != map.width() || height != map.height() {
                    return Err(SaveError::at(
                        line,
                        format!(
                            "save map size {width}x{height} does not match the map size {}x{}",
                            map.width(),
                            map.height()
                        ),
                    ));
                }
                seen_size = true;
            }
            "provinces" => {
                if tokens.len() != 2 {
                    return Err(SaveError::at(line, "provinces needs a count"));
                }
                if seen_provinces {
                    return Err(SaveError::at(line, "provinces may appear only once"));
                }
                let count = tokens[1].parse::<usize>().map_err(|_| {
                    SaveError::at(
                        line,
                        format!("provinces `{}` is not a whole number", tokens[1]),
                    )
                })?;
                if count != map.len() {
                    return Err(SaveError::at(
                        line,
                        format!("save has {count} provinces, but this map has {}", map.len()),
                    ));
                }
                seen_provinces = true;
            }
            "tick" => {
                if tokens.len() != 2 {
                    return Err(SaveError::at(line, "tick needs a number"));
                }
                if tick.is_some() {
                    return Err(SaveError::at(line, "tick may appear only once"));
                }
                tick = Some(parse_whole_u32(&tokens[1], line, "tick")?);
            }
            "event" => {
                if save_version < 2 {
                    return Err(SaveError::at(line, "event lines need `kortr-save 2`"));
                }
                let (event_tick, name, payload) =
                    parse_event_tokens(&tokens).map_err(|message| SaveError::at(line, message))?;
                events.push((line, event_tick, name, payload));
            }
            "realm" => {
                if tokens.len() != 2 && tokens.len() != 3 {
                    return Err(SaveError::at(
                        line,
                        "realm needs KEY and an optional colour",
                    ));
                }
                let key = &tokens[1];
                if !is_valid_key(key) {
                    return Err(SaveError::at(
                        line,
                        format!(
                            "invalid realm key `{key}` (use 1-64 ASCII letters, digits, `_` or `-`)"
                        ),
                    ));
                }
                if !declared_realms.insert(key.clone()) {
                    return Err(SaveError::at(line, format!("duplicate realm key `{key}`")));
                }
                let color = match tokens.get(2) {
                    Some(text) => Some(Rgb::from_hex(text).ok_or_else(|| {
                        SaveError::at(line, format!("realm colour `{text}` is not #rrggbb"))
                    })?),
                    None => None,
                };
                realms.push((key.clone(), color, None));
            }
            "realm-language" => {
                if tokens.len() != 3 {
                    return Err(SaveError::at(line, "realm-language needs REALM LANGUAGE"));
                }
                let realm_key = &tokens[1];
                let language = &tokens[2];
                if !is_valid_key(realm_key) {
                    return Err(SaveError::at(
                        line,
                        format!(
                            "invalid realm key `{realm_key}` (use 1-64 ASCII letters, digits, `_` or `-`)"
                        ),
                    ));
                }
                if !is_valid_language_tag(language) {
                    return Err(SaveError::at(
                        line,
                        format!(
                            "invalid language tag `{language}` (use 1-64 ASCII letters, digits, `-` or `_`)"
                        ),
                    ));
                }
                if !languages_set.insert(realm_key.clone()) {
                    return Err(SaveError::at(
                        line,
                        format!("realm `{realm_key}` has more than one realm-language line"),
                    ));
                }
                realm_languages.push((line, realm_key.clone(), normalize_language_tag(language)));
            }
            "owner" => {
                if tokens.len() != 3 {
                    return Err(SaveError::at(line, "owner needs PROVINCE REALM"));
                }
                let province_key = &tokens[1];
                let realm_key = &tokens[2];
                if !is_valid_key(realm_key) {
                    return Err(SaveError::at(
                        line,
                        format!(
                            "invalid realm key `{realm_key}` (use 1-64 ASCII letters, digits, `_` or `-`)"
                        ),
                    ));
                }
                let Some(province) = map.id_of(province_key) else {
                    return Err(SaveError::at(
                        line,
                        format!("owner names unknown province `{province_key}`"),
                    ));
                };
                if owners[province.index()].is_some() {
                    return Err(SaveError::at(
                        line,
                        format!("province `{province_key}` has more than one owner line"),
                    ));
                }
                owners[province.index()] = Some((line, realm_key.clone()));
            }
            directive => {
                return Err(SaveError::at(
                    line,
                    format!(
                        "unknown save directive `{directive}` (expected map, size, provinces, tick, event, realm, realm-language or owner)"
                    ),
                ));
            }
        }
    }

    if !header_seen {
        return Err(SaveError::general(format!(
            "save must start with `kortr-save` and a version from {MIN_SAVE_FORMAT_VERSION} to {SAVE_FORMAT_VERSION}"
        )));
    }
    if !seen_map {
        return Err(SaveError::general("save is missing a map line"));
    }
    if !seen_size {
        return Err(SaveError::general("save is missing a size line"));
    }
    if !seen_provinces {
        return Err(SaveError::general("save is missing a provinces line"));
    }
    let Some(tick) = tick else {
        return Err(SaveError::general("save is missing a tick line"));
    };

    // Pending events must still be in the future for the saved clock.
    for (line, event_tick, name, _) in &events {
        if *event_tick <= tick {
            return Err(SaveError::at(
                *line,
                format!(
                    "event `{name}` is scheduled for tick {event_tick}, which is not after the saved tick {tick}"
                ),
            ));
        }
    }

    for (line, realm_key, language) in realm_languages {
        let Some(entry) = realms
            .iter_mut()
            .find(|(key, _, _)| key.as_str() == realm_key.as_str())
        else {
            return Err(SaveError::at(
                line,
                format!("realm-language names realm `{realm_key}` that the save does not declare"),
            ));
        };
        entry.2 = Some(language);
    }

    let max_realms = usize::from(u16::MAX) + 1;
    if realms.len() > max_realms {
        return Err(SaveError::general(format!(
            "save declares {} realms, but a campaign can hold at most {max_realms}",
            realms.len()
        )));
    }

    let mut resolved_owners: Vec<Option<String>> = vec![None; map.len()];
    for (index, owner) in owners.into_iter().enumerate() {
        if let Some((line, realm_key)) = owner {
            if !declared_realms.contains(realm_key.as_str()) {
                return Err(SaveError::at(
                    line,
                    format!("owner names realm `{realm_key}` that the save does not declare"),
                ));
            }
            resolved_owners[index] = Some(realm_key);
        }
    }

    Ok(ParsedSave {
        realms,
        owners: resolved_owners,
        events,
        tick,
    })
}

fn apply_save(campaign: &mut Campaign, parsed: ParsedSave) -> Result<(), SaveError> {
    campaign.clear();

    for (key, color, language) in parsed.realms {
        campaign.ensure_realm(&key).map_err(campaign_error)?;
        if let Some(color) = color {
            campaign
                .set_realm_color(&key, color)
                .map_err(campaign_error)?;
        }
        if let Some(language) = language {
            campaign
                .set_realm_language(&key, &language)
                .map_err(campaign_error)?;
        }
    }

    for (index, realm_key) in parsed.owners.into_iter().enumerate() {
        if let Some(realm_key) = realm_key {
            let raw_id = u16::try_from(index)
                .map_err(|_| SaveError::general("save province index does not fit in 16 bits"))?;
            campaign
                .set_owner(ProvinceId(raw_id), &realm_key)
                .map_err(campaign_error)?;
        }
    }

    campaign.set_tick(parsed.tick);

    for (line, event_tick, name, payload) in parsed.events {
        campaign
            .schedule_event_with_payload(event_tick, &name, payload.as_deref())
            .map_err(|error| SaveError::at(line, error.to_string()))?;
    }

    Ok(())
}

fn campaign_error(error: CampaignError) -> SaveError {
    SaveError::general(error.to_string())
}

fn parse_whole_u32(token: &str, line: usize, label: &str) -> Result<u32, SaveError> {
    token
        .parse::<u32>()
        .map_err(|_| SaveError::at(line, format!("{label} `{token}` is not a whole number")))
}

/// Split a save or command log line into words, with `"quoted strings"`,
/// backslash escapes and `#` comments.  A quoted token can contain spaces.
pub(crate) fn tokenize(line: &str) -> Result<Vec<String>, String> {
    let mut tokens = Vec::new();
    let mut chars = line.chars().peekable();

    while let Some(&character) = chars.peek() {
        if character.is_whitespace() {
            chars.next();
            continue;
        }
        if character == '#' {
            break;
        }

        if character == '"' {
            chars.next();
            let mut token = String::new();
            let mut closed = false;

            while let Some(next) = chars.next() {
                match next {
                    '"' => {
                        closed = true;
                        break;
                    }
                    '\\' => match chars.next() {
                        Some('"') => token.push('"'),
                        Some('\\') => token.push('\\'),
                        Some('n') => token.push('\n'),
                        Some('t') => token.push('\t'),
                        Some('r') => token.push('\r'),
                        Some(other) => {
                            token.push('\\');
                            token.push(other);
                        }
                        None => return Err("unterminated escape in string".to_owned()),
                    },
                    other => token.push(other),
                }
            }

            if !closed {
                return Err("unterminated quoted string".to_owned());
            }
            if let Some(&next) = chars.peek()
                && !next.is_whitespace()
                && next != '#'
            {
                return Err("expected whitespace after a quoted string".to_owned());
            }

            tokens.push(token);
        } else {
            let mut token = String::new();
            while let Some(&next) = chars.peek() {
                if next.is_whitespace() || next == '#' {
                    break;
                }
                if next == '"' {
                    return Err("unexpected quote inside a bare word".to_owned());
                }
                token.push(next);
                chars.next();
            }
            tokens.push(token);
        }
    }

    Ok(tokens)
}

/// Format one `event TICK NAME ["PAYLOAD"]` save or log line without its
/// trailing newline.  Payloads are always quoted so spaces, escapes and an
/// empty payload round-trip through the shared tokenizer.
pub(crate) fn format_event_line(tick: u32, name: &str, payload: Option<&str>) -> String {
    match payload {
        Some(payload) => format!("event {tick} {name} {}", quote(payload)),
        None => format!("event {tick} {name}"),
    }
}

/// Parse the tokens of an `event` save or log line after the directive check.
/// The caller adds its own line-number wrapper, so both formats share the
/// exact arity, tick and name rules and error wording.
pub(crate) fn parse_event_tokens(
    tokens: &[String],
) -> Result<(u32, String, Option<String>), String> {
    if tokens.len() != 3 && tokens.len() != 4 {
        return Err("event needs TICK, NAME and an optional PAYLOAD".to_owned());
    }
    let tick = tokens[1]
        .parse::<u32>()
        .map_err(|_| format!("event tick `{}` is not a whole number", tokens[1]))?;
    let name = &tokens[2];
    if !is_valid_key(name) {
        return Err(format!(
            "invalid event name `{name}` (use 1-64 ASCII letters, digits, `_` or `-`)"
        ));
    }
    Ok((tick, name.clone(), tokens.get(3).cloned()))
}

/// Quote text for the save and log tokenizer, escaping the five sequences it
/// understands inside a string.
pub(crate) fn quote(text: &str) -> String {
    let mut out = String::with_capacity(text.len() + 2);
    out.push('"');
    for character in text.chars() {
        match character {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\t' => out.push_str("\\t"),
            '\r' => out.push_str("\\r"),
            other => out.push(other),
        }
    }
    out.push('"');
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::map::{Map, Point, ProvinceDraft, ProvinceKind};

    fn tiny_drafts() -> Vec<ProvinceDraft> {
        let square = |key: &str, x: i32| {
            ProvinceDraft::new(
                key,
                key,
                ProvinceKind::Land,
                vec![vec![
                    Point::new(x, 0),
                    Point::new(x + 10, 0),
                    Point::new(x + 10, 10),
                    Point::new(x, 10),
                ]],
            )
        };
        vec![square("a", 0), square("b", 10)]
    }

    fn tiny_map() -> Map {
        Map::from_provinces("Tiny", 20, 10, tiny_drafts()).unwrap()
    }

    #[test]
    fn round_trips_realms_colours_owners_and_tick() {
        let map = tiny_map();
        let a = map.id_of("a").unwrap();
        let b = map.id_of("b").unwrap();
        let mut campaign = Campaign::new(map.clone());
        campaign
            .set_realm_color("red", Rgb::new(0x11, 0x22, 0x33))
            .unwrap();
        campaign.set_owner(a, "red").unwrap();
        campaign.set_owner(b, "blue").unwrap();
        campaign.set_realm_language("red", "NL_nl").unwrap();
        campaign.ensure_realm("ghost").unwrap();
        campaign.set_tick(7);
        campaign.schedule_event(9, "harvest").unwrap();
        campaign.schedule_event(8, "plague").unwrap();
        campaign.schedule_event(9, "festival").unwrap();

        let text = save_text(&campaign);
        assert_eq!(
            text,
            "kortr-save 2\n\
             map \"Tiny\"\n\
             size 20 10\n\
             provinces 2\n\
             tick 7\n\
             event 8 plague\n\
             event 9 harvest\n\
             event 9 festival\n\
             realm red \"#112233\"\n\
             realm-language red nl-nl\n\
             realm blue\n\
             realm ghost\n\
             owner a red\n\
             owner b blue\n"
        );

        // Loading into a dirty campaign replaces, rather than merges, state.
        let mut loaded = Campaign::new(map);
        loaded.set_owner(a, "stale").unwrap();
        loaded.set_tick(99);
        load_save(&mut loaded, &text).unwrap();

        assert_eq!(loaded.tick(), 7);
        assert_eq!(loaded.state_hash(), campaign.state_hash());
        assert_eq!(loaded.realm_count(), 3);
        assert_eq!(
            loaded.realm_by_key("red").unwrap().color,
            Some(Rgb::new(0x11, 0x22, 0x33))
        );
        assert_eq!(
            loaded.realm_by_key("red").unwrap().language.as_deref(),
            Some("nl-nl")
        );
        assert_eq!(loaded.realm_by_key("blue").unwrap().color, None);
        assert_eq!(loaded.realm_by_key("ghost").unwrap().color, None);
        assert_eq!(loaded.owner_key(a), Some("red"));
        assert_eq!(loaded.owner_key(b), Some("blue"));
        let events: Vec<(u32, &str)> = loaded
            .events()
            .iter()
            .map(|event| (event.tick, event.name.as_str()))
            .collect();
        assert_eq!(events, vec![(8, "plague"), (9, "harvest"), (9, "festival")]);
    }

    #[test]
    fn round_trips_event_payloads_and_keeps_old_event_lines_loading() {
        let map = tiny_map();
        let mut campaign = Campaign::new(map.clone());
        campaign.set_tick(3);
        campaign
            .schedule_event_with_payload(4, "quoted", Some("line \"one\"\n\ttwo\r\\é"))
            .unwrap();
        campaign
            .schedule_event_with_payload(5, "empty", Some(""))
            .unwrap();
        campaign.schedule_event(6, "plain").unwrap();

        let text = save_text(&campaign);
        assert!(
            text.contains(
                "event 4 quoted \"line \\\"one\\\"\\n\\ttwo\\r\\\\é\"\nevent 5 empty \"\"\nevent 6 plain\n"
            ),
            "{text}"
        );

        let mut loaded = Campaign::new(map.clone());
        load_save(&mut loaded, &text).unwrap();
        assert_eq!(loaded.state_hash(), campaign.state_hash());
        let events: Vec<(u32, &str, Option<&str>)> = loaded
            .events()
            .iter()
            .map(|event| (event.tick, event.name.as_str(), event.payload.as_deref()))
            .collect();
        assert_eq!(
            events,
            vec![
                (4, "quoted", Some("line \"one\"\n\ttwo\r\\é")),
                (5, "empty", Some("")),
                (6, "plain", None),
            ]
        );
        assert_eq!(save_text(&loaded), text);

        // An older version 2 save without payload tokens still loads.
        let old = "kortr-save 2\n\
                   map \"Tiny\"\n\
                   size 20 10\n\
                   provinces 2\n\
                   tick 3\n\
                   event 4 harvest\n";
        let mut old_loaded = Campaign::new(map);
        load_save(&mut old_loaded, old).unwrap();
        assert_eq!(old_loaded.events().len(), 1);
        assert_eq!(old_loaded.events()[0].payload, None);
    }

    #[test]
    fn loads_version_1_saves_without_events() {
        let map = tiny_map();
        let mut campaign = Campaign::new(map);
        let a = campaign.map().id_of("a").unwrap();
        campaign.set_owner(a, "stale").unwrap();
        campaign.set_tick(99);

        let text = "kortr-save 1\n\
                    map \"Tiny\"\n\
                    size 20 10\n\
                    provinces 2\n\
                    tick 4\n\
                    realm red \"#112233\"\n\
                    owner a red\n";
        load_save(&mut campaign, text).unwrap();

        assert_eq!(campaign.tick(), 4);
        assert_eq!(campaign.owner_key(a), Some("red"));
        assert_eq!(campaign.realm_count(), 1);
        assert!(campaign.events().is_empty());
        // A version 2 save of the same state only differs in the header.
        assert_eq!(
            save_text(&campaign),
            text.replace("kortr-save 1", "kortr-save 2")
        );
    }

    #[test]
    fn quotes_map_names_with_spaces_hashes_and_escapes() {
        let name = "The \"Amber\" #1\nCoast\\";
        let map = Map::from_provinces(name, 20, 10, tiny_drafts()).unwrap();
        let mut campaign = Campaign::new(map.clone());
        campaign.set_tick(1);
        let text = save_text(&campaign);

        assert!(
            text.contains("map \"The \\\"Amber\\\" #1\\nCoast\\\\\"\n"),
            "{text}"
        );

        let mut loaded = Campaign::new(map);
        load_save(&mut loaded, &text).unwrap();
        assert_eq!(loaded.state_hash(), campaign.state_hash());
        assert_eq!(loaded.map().name(), name);
    }

    #[test]
    fn file_round_trip_and_errors_name_the_path() {
        let map = tiny_map();
        let a = map.id_of("a").unwrap();
        let mut campaign = Campaign::new(map.clone());
        campaign.set_owner(a, "red").unwrap();
        campaign.set_realm_color("red", Rgb::new(9, 8, 7)).unwrap();
        campaign.set_tick(3);

        let path = std::env::temp_dir().join(format!("kortr-save-{}.save", std::process::id()));
        save_to_file(&campaign, &path).unwrap();
        let mut loaded = Campaign::new(map);
        load_save_file(&mut loaded, &path).unwrap();
        let _ = std::fs::remove_file(&path);
        assert_eq!(loaded.state_hash(), campaign.state_hash());

        let missing = std::env::temp_dir()
            .join(format!("kortr-missing-save-{}", std::process::id()))
            .join("state.save");
        let write_error = save_to_file(&campaign, &missing).unwrap_err();
        assert!(
            write_error
                .to_string()
                .contains(&missing.display().to_string()),
            "{write_error}"
        );
        let read_error = load_save_file(&mut Campaign::new(tiny_map()), &missing).unwrap_err();
        assert!(
            read_error
                .to_string()
                .contains(&missing.display().to_string()),
            "{read_error}"
        );
    }

    #[test]
    fn reports_bad_saves_with_line_numbers_and_leaves_state_alone() {
        let map = tiny_map();
        let mut campaign = Campaign::new(map.clone());
        let a = map.id_of("a").unwrap();
        campaign.set_owner(a, "red").unwrap();
        campaign.set_tick(5);
        let baseline = campaign.state_hash();

        let cases: &[(&str, Option<usize>, &str)] = &[
            ("", None, "must start with `kortr-save`"),
            ("map \"Tiny\"\n", Some(1), "must start with `kortr-save`"),
            ("kortr-save 3\n", Some(1), "unsupported save version 3"),
            ("kortr-save 0\n", Some(1), "unsupported save version 0"),
            (
                "kortr-save 1\nkortr-save 1\n",
                Some(2),
                "may appear only once",
            ),
            (
                "kortr-save 1\nsize 20 10\nprovinces 2\ntick 0\n",
                None,
                "missing a map line",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nprovinces 2\ntick 0\n",
                None,
                "missing a size line",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\ntick 0\n",
                None,
                "missing a provinces line",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\n",
                None,
                "missing a tick line",
            ),
            (
                "kortr-save 1\nmap \"Other\"\nsize 20 10\nprovinces 2\ntick 0\n",
                Some(2),
                "save is for map `Other`",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 21 10\nprovinces 2\ntick 0\n",
                Some(3),
                "does not match",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 3\ntick 0\n",
                Some(4),
                "save has 3 provinces",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick nope\n",
                Some(5),
                "not a whole number",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nrealm \"bad key\"\n",
                Some(6),
                "invalid realm key",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nrealm red\nrealm red\n",
                Some(7),
                "duplicate realm key",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nrealm red \"not-a-colour\"\n",
                Some(6),
                "is not #rrggbb",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nowner missing red\n",
                Some(6),
                "unknown province `missing`",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nrealm red\nowner a blue\n",
                Some(7),
                "does not declare",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nrealm red\nowner a red\nowner a red\n",
                Some(8),
                "more than one owner line",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nbogus x\n",
                Some(6),
                "unknown save directive",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nrealm red\nrealm-language red \"bad tag\"\n",
                Some(7),
                "invalid language tag",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nrealm red\nrealm-language red nl\nrealm-language red en\n",
                Some(8),
                "more than one realm-language line",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nrealm red\nrealm-language blue nl\n",
                Some(7),
                "does not declare",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nevent 1 harvest\n",
                Some(6),
                "event lines need `kortr-save 2`",
            ),
            (
                "kortr-save 1\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nevent 1 harvest \"x\"\n",
                Some(6),
                "event lines need `kortr-save 2`",
            ),
            (
                "kortr-save 2\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nevent 1\n",
                Some(6),
                "event needs TICK, NAME and an optional PAYLOAD",
            ),
            (
                "kortr-save 2\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nevent 1 harvest \"x\" extra\n",
                Some(6),
                "event needs TICK, NAME and an optional PAYLOAD",
            ),
            (
                "kortr-save 2\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nevent tomorrow harvest\n",
                Some(6),
                "not a whole number",
            ),
            (
                "kortr-save 2\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nevent 1 \"bad name\"\n",
                Some(6),
                "invalid event name",
            ),
            (
                "kortr-save 2\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 5\nevent 5 harvest\n",
                Some(6),
                "not after the saved tick 5",
            ),
            (
                "kortr-save 2\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 5\nevent 4 harvest\n",
                Some(6),
                "not after the saved tick 5",
            ),
            (
                "kortr-save 2\nmap \"Tiny\"\nsize 20 10\nprovinces 2\ntick 0\nevent 1 harvest\nevent 1 \"bad name\"\n",
                Some(7),
                "invalid event name",
            ),
        ];

        for (source, line, expected) in cases {
            let error = load_save(&mut campaign, source).unwrap_err();
            assert_eq!(error.line, *line, "for {source:?}: {error}");
            assert!(error.message.contains(expected), "for {source:?}: {error}");
            assert_eq!(
                campaign.state_hash(),
                baseline,
                "campaign changed by failed load of {source:?}"
            );
        }
    }
}
