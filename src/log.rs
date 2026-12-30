// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Command logs: a readable, replayable record of every state change.
//!
//! A campaign with recording enabled captures each successful state change
//! as a [`Command`]: the clock, province owners, realm colours and languages,
//! scheduled events with optional payloads, cancelled events and fired events.
//! The log names provinces and realms by their stable keys, never by array
//! index, so a log replays on any copy of the same map.
//!
//! ```text
//! kortr-log 1
//! map "The Netherlands"
//! size 1440 810
//! provinces 15
//! realm-color frisia "#3f7fd1"
//! event 2 harvest
//! event 3 festival "north field"
//! tick 1
//! owner groningen frisia
//! tick 2
//! event-fired 2 harvest
//! owner overijssel frisia
//! ```
//!
//! Replaying a log rebuilds the campaign from the map alone: the rules file
//! is not read, no rules run and the replay code never starts Guile.  (A
//! program `map.scm` still uses the map sandbox when a scenario is opened;
//! static map data needs no Guile.)  The final state hash, save file and
//! rendered image match the run that recorded the log.  Failed calls and
//! no-op calls (cancelling an event name that is not pending) are not logged.
//!
//! The text format shares the map and save lexical rules: blank lines, `#`
//! comments, quoted strings with `\"` and `\\`, and bare ASCII keys.
//! Colours are quoted because `#` outside quotes would start a comment.
//! Applying a log is atomic: the whole file is parsed first, the commands are
//! applied to a fresh staging campaign, and the campaign is replaced only when
//! every command succeeds.  Every error that comes from a known line reports
//! its 1-based line number.

use std::fmt::{self, Write as _};
use std::path::Path;

use crate::campaign::{Campaign, Rgb};
use crate::map::{Map, is_valid_key, is_valid_language_tag, normalize_language_tag};
use crate::save::{format_event_line, parse_event_tokens, quote, tokenize};

/// The command log format version written by this build.
pub const LOG_FORMAT_VERSION: u32 = 1;

/// One recorded state change, in the order it happened.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Command {
    /// The campaign clock was set to this tick.
    Tick(u32),
    /// A province was given to a realm.
    Owner { province: String, realm: String },
    /// A realm's colour was set.
    RealmColor { realm: String, color: Rgb },
    /// A realm's preferred language was set, already in canonical form.
    RealmLanguage { realm: String, language: String },
    /// A named event was scheduled for a future tick, with an optional
    /// payload string.
    ScheduleEvent {
        tick: u32,
        name: String,
        payload: Option<String>,
    },
    /// Every pending event with this name was cancelled.
    CancelEvents { name: String },
    /// One pending event was removed because it fired.
    EventFired { tick: u32, name: String },
}

/// A deterministic log of every state change in a campaign run.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CommandLog {
    map_name: String,
    map_width: u32,
    map_height: u32,
    province_count: usize,
    commands: Vec<Command>,
}

impl CommandLog {
    pub(crate) fn new(map: &Map, commands: Vec<Command>) -> Self {
        Self {
            map_name: map.name().to_owned(),
            map_width: map.width(),
            map_height: map.height(),
            province_count: map.len(),
            commands,
        }
    }

    /// The recorded commands in order.
    pub fn commands(&self) -> &[Command] {
        &self.commands
    }

    /// The number of recorded commands.
    pub fn len(&self) -> usize {
        self.commands.len()
    }

    /// Whether no command was recorded.
    pub fn is_empty(&self) -> bool {
        self.commands.is_empty()
    }

    /// Serialise the log to the `kortr-log 1` text format.
    ///
    /// The output is deterministic: the header names the map, and commands
    /// follow the order they happened.  Map names are quoted with the same
    /// escapes the map parser accepts.
    pub fn text(&self) -> String {
        let mut out = String::new();

        let _ = writeln!(out, "kortr-log {LOG_FORMAT_VERSION}");
        let _ = writeln!(out, "map {}", quote(&self.map_name));
        let _ = writeln!(out, "size {} {}", self.map_width, self.map_height);
        let _ = writeln!(out, "provinces {}", self.province_count);

        for command in &self.commands {
            write_command(&mut out, command);
        }

        out
    }
}

fn write_command(out: &mut String, command: &Command) {
    let _ = match command {
        Command::Tick(tick) => writeln!(out, "tick {tick}"),
        Command::Owner { province, realm } => writeln!(out, "owner {province} {realm}"),
        Command::RealmColor { realm, color } => {
            writeln!(out, "realm-color {realm} \"{color}\"")
        }
        Command::RealmLanguage { realm, language } => {
            writeln!(out, "realm-language {realm} {language}")
        }
        Command::ScheduleEvent {
            tick,
            name,
            payload,
        } => writeln!(
            out,
            "{}",
            format_event_line(*tick, name, payload.as_deref())
        ),
        Command::CancelEvents { name } => writeln!(out, "cancel-event {name}"),
        Command::EventFired { tick, name } => writeln!(out, "event-fired {tick} {name}"),
    };
}

/// A command log that cannot be read, parsed or applied.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LogError {
    /// 1-based source line when the error belongs to one.
    pub line: Option<usize>,
    pub message: String,
}

impl LogError {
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

impl fmt::Display for LogError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.line {
            Some(line) => write!(formatter, "line {line}: {}", self.message),
            None => formatter.write_str(&self.message),
        }
    }
}

impl std::error::Error for LogError {}

/// What replaying a command log did.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ReplaySummary {
    /// Number of commands applied.
    pub commands: usize,
    /// Number of `event-fired` commands applied.
    pub events_fired: u32,
}

/// Write a campaign's command log to a text file.
///
/// The campaign must have been recording since its fresh start; see
/// [`Campaign::start_recording`].  A campaign that is not recording is an
/// error, so a missing log cannot be mistaken for an empty game.
pub fn write_log_file(campaign: &Campaign, path: &Path) -> Result<(), LogError> {
    if !campaign.is_recording() {
        return Err(LogError::general(
            "campaign is not recording a command log (call Campaign::start_recording on a fresh campaign first)",
        ));
    }
    std::fs::write(path, campaign.command_log().text())
        .map_err(|error| LogError::general(format!("could not write {}: {error}", path.display())))
}

/// Replace `campaign`'s state with a fresh campaign replayed from a command
/// log file.
pub fn apply_log_file(campaign: &mut Campaign, path: &Path) -> Result<ReplaySummary, LogError> {
    let source = std::fs::read_to_string(path).map_err(|error| {
        LogError::general(format!("could not read {}: {error}", path.display()))
    })?;
    apply_log(campaign, &source)
}

/// Replace `campaign`'s state with a fresh campaign replayed from a command
/// log in `kortr-log` text format.
///
/// The campaign's map is kept.  The log must describe that same map.  The
/// commands are applied to a fresh staging campaign, and `campaign` is
/// replaced only when every command succeeds, so an error leaves the campaign
/// exactly as it was.
pub fn apply_log(campaign: &mut Campaign, source: &str) -> Result<ReplaySummary, LogError> {
    let parsed = parse_log(campaign.map(), source)?;
    let mut staged = Campaign::new(campaign.map().clone());
    let mut events_fired = 0u32;

    for entry in &parsed {
        apply_command(&mut staged, &entry.command)
            .map_err(|message| LogError::at(entry.line, message))?;
        if matches!(entry.command, Command::EventFired { .. }) {
            events_fired = events_fired.saturating_add(1);
        }
    }

    *campaign = staged;
    Ok(ReplaySummary {
        commands: parsed.len(),
        events_fired,
    })
}

struct ParsedCommand {
    line: usize,
    command: Command,
}

fn parse_log(map: &Map, source: &str) -> Result<Vec<ParsedCommand>, LogError> {
    let mut header_seen = false;
    let mut seen_map = false;
    let mut seen_size = false;
    let mut seen_provinces = false;
    let mut commands: Vec<ParsedCommand> = Vec::new();

    for (line_index, raw_line) in source.lines().enumerate() {
        let line = line_index + 1;
        let tokens = tokenize(raw_line).map_err(|message| LogError::at(line, message))?;

        if tokens.is_empty() {
            continue;
        }

        if !header_seen {
            if tokens[0] != "kortr-log" {
                return Err(LogError::at(
                    line,
                    format!("log must start with `kortr-log` and version {LOG_FORMAT_VERSION}"),
                ));
            }
            if tokens.len() != 2 {
                return Err(LogError::at(line, "kortr-log needs a version number"));
            }
            let version = parse_whole_u32(&tokens[1], line, "version")?;
            if version != LOG_FORMAT_VERSION {
                return Err(LogError::at(
                    line,
                    format!(
                        "unsupported log version {version} (this build reads version {LOG_FORMAT_VERSION})"
                    ),
                ));
            }
            header_seen = true;
            continue;
        }

        match tokens[0].as_str() {
            "kortr-log" => {
                return Err(LogError::at(line, "kortr-log may appear only once"));
            }
            "map" => {
                if tokens.len() != 2 {
                    return Err(LogError::at(line, "map needs one name"));
                }
                if seen_map {
                    return Err(LogError::at(line, "map may appear only once"));
                }
                if tokens[1] != map.name() {
                    return Err(LogError::at(
                        line,
                        format!(
                            "log is for map `{}`, but this map is `{}`",
                            tokens[1],
                            map.name()
                        ),
                    ));
                }
                seen_map = true;
            }
            "size" => {
                if tokens.len() != 3 {
                    return Err(LogError::at(line, "size needs WIDTH HEIGHT"));
                }
                if seen_size {
                    return Err(LogError::at(line, "size may appear only once"));
                }
                let width = parse_whole_u32(&tokens[1], line, "width")?;
                let height = parse_whole_u32(&tokens[2], line, "height")?;
                if width != map.width() || height != map.height() {
                    return Err(LogError::at(
                        line,
                        format!(
                            "log map size {width}x{height} does not match the map size {}x{}",
                            map.width(),
                            map.height()
                        ),
                    ));
                }
                seen_size = true;
            }
            "provinces" => {
                if tokens.len() != 2 {
                    return Err(LogError::at(line, "provinces needs a count"));
                }
                if seen_provinces {
                    return Err(LogError::at(line, "provinces may appear only once"));
                }
                let count = tokens[1].parse::<usize>().map_err(|_| {
                    LogError::at(
                        line,
                        format!("provinces `{}` is not a whole number", tokens[1]),
                    )
                })?;
                if count != map.len() {
                    return Err(LogError::at(
                        line,
                        format!("log has {count} provinces, but this map has {}", map.len()),
                    ));
                }
                seen_provinces = true;
            }
            directive => {
                if !(seen_map && seen_size && seen_provinces) {
                    return Err(LogError::at(
                        line,
                        "log header needs map, size and provinces lines before commands",
                    ));
                }
                let command = parse_command(&tokens, map, line, directive)?;
                commands.push(ParsedCommand { line, command });
            }
        }
    }

    if !header_seen {
        return Err(LogError::general(format!(
            "log must start with `kortr-log` and version {LOG_FORMAT_VERSION}"
        )));
    }
    if !seen_map {
        return Err(LogError::general("log is missing a map line"));
    }
    if !seen_size {
        return Err(LogError::general("log is missing a size line"));
    }
    if !seen_provinces {
        return Err(LogError::general("log is missing a provinces line"));
    }

    Ok(commands)
}

fn parse_command(
    tokens: &[String],
    map: &Map,
    line: usize,
    directive: &str,
) -> Result<Command, LogError> {
    match directive {
        "tick" => {
            expect_tokens(tokens, 2, line, "tick needs a number")?;
            Ok(Command::Tick(parse_whole_u32(&tokens[1], line, "tick")?))
        }
        "owner" => {
            expect_tokens(tokens, 3, line, "owner needs PROVINCE and REALM")?;
            if map.id_of(&tokens[1]).is_none() {
                return Err(LogError::at(
                    line,
                    format!("owner names unknown province `{}`", tokens[1]),
                ));
            }
            check_key(&tokens[2], line, "realm key")?;
            Ok(Command::Owner {
                province: tokens[1].clone(),
                realm: tokens[2].clone(),
            })
        }
        "realm-color" => {
            expect_tokens(tokens, 3, line, "realm-color needs REALM and a colour")?;
            check_key(&tokens[1], line, "realm key")?;
            let color = Rgb::from_hex(&tokens[2]).ok_or_else(|| {
                LogError::at(
                    line,
                    format!("invalid colour `{}` (use `#rrggbb`)", tokens[2]),
                )
            })?;
            Ok(Command::RealmColor {
                realm: tokens[1].clone(),
                color,
            })
        }
        "realm-language" => {
            expect_tokens(
                tokens,
                3,
                line,
                "realm-language needs REALM and a language tag",
            )?;
            check_key(&tokens[1], line, "realm key")?;
            if !is_valid_language_tag(&tokens[2]) {
                return Err(LogError::at(
                    line,
                    format!(
                        "invalid language tag `{}` (use 1-64 ASCII letters, digits, `-` or `_`)",
                        tokens[2]
                    ),
                ));
            }
            Ok(Command::RealmLanguage {
                realm: tokens[1].clone(),
                language: normalize_language_tag(&tokens[2]),
            })
        }
        "event" => {
            let (tick, name, payload) =
                parse_event_tokens(tokens).map_err(|message| LogError::at(line, message))?;
            Ok(Command::ScheduleEvent {
                tick,
                name,
                payload,
            })
        }
        "cancel-event" => {
            expect_tokens(tokens, 2, line, "cancel-event needs NAME")?;
            check_key(&tokens[1], line, "event name")?;
            Ok(Command::CancelEvents {
                name: tokens[1].clone(),
            })
        }
        "event-fired" => {
            expect_tokens(tokens, 3, line, "event-fired needs TICK and NAME")?;
            let tick = parse_whole_u32(&tokens[1], line, "event-fired tick")?;
            check_key(&tokens[2], line, "event name")?;
            Ok(Command::EventFired {
                tick,
                name: tokens[2].clone(),
            })
        }
        other => Err(LogError::at(
            line,
            format!(
                "unknown log directive `{other}` (expected tick, owner, realm-color, realm-language, event, cancel-event or event-fired)"
            ),
        )),
    }
}

fn apply_command(campaign: &mut Campaign, command: &Command) -> Result<(), String> {
    match command {
        Command::Tick(tick) => {
            campaign.set_tick(*tick);
            Ok(())
        }
        Command::Owner { province, realm } => {
            let Some(id) = campaign.map().id_of(province) else {
                return Err(format!("owner names unknown province `{province}`"));
            };
            campaign
                .set_owner(id, realm)
                .map_err(|error| error.to_string())
        }
        Command::RealmColor { realm, color } => campaign
            .set_realm_color(realm, *color)
            .map_err(|error| error.to_string()),
        Command::RealmLanguage { realm, language } => campaign
            .set_realm_language(realm, language)
            .map_err(|error| error.to_string()),
        Command::ScheduleEvent {
            tick,
            name,
            payload,
        } => campaign
            .schedule_event_with_payload(*tick, name, payload.as_deref())
            .map_err(|error| error.to_string()),
        Command::CancelEvents { name } => {
            campaign.cancel_events(name);
            Ok(())
        }
        Command::EventFired { tick, name } => {
            if campaign.remove_event(*tick, name) {
                Ok(())
            } else {
                Err(format!(
                    "event-fired names event `{name}` for tick {tick}, but it is not pending"
                ))
            }
        }
    }
}

fn expect_tokens(
    tokens: &[String],
    count: usize,
    line: usize,
    message: &str,
) -> Result<(), LogError> {
    if tokens.len() == count {
        Ok(())
    } else {
        Err(LogError::at(line, message))
    }
}

fn check_key(token: &str, line: usize, what: &str) -> Result<(), LogError> {
    if is_valid_key(token) {
        Ok(())
    } else {
        Err(LogError::at(
            line,
            format!("invalid {what} `{token}` (use 1-64 ASCII letters, digits, `_` or `-`)"),
        ))
    }
}

fn parse_whole_u32(token: &str, line: usize, label: &str) -> Result<u32, LogError> {
    token
        .parse::<u32>()
        .map_err(|_| LogError::at(line, format!("{label} `{token}` is not a whole number")))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::map::{Point, ProvinceDraft, ProvinceKind};
    use crate::save::save_text;

    fn tiny_map() -> Map {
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
        Map::from_provinces("Tiny", 20, 10, vec![square("a", 0), square("b", 10)]).unwrap()
    }

    fn header(map: &Map) -> String {
        format!(
            "kortr-log 1\nmap \"{}\"\nsize {} {}\nprovinces {}\n",
            map.name(),
            map.width(),
            map.height(),
            map.len()
        )
    }

    #[test]
    fn records_and_replays_every_command() {
        let map = tiny_map();
        let a = map.id_of("a").unwrap();
        let b = map.id_of("b").unwrap();
        let mut campaign = Campaign::new(map.clone());
        assert!(campaign.command_log().is_empty());
        campaign.start_recording();
        assert!(campaign.is_recording());

        // Failed calls and no-op cancellations are not recorded.
        assert!(campaign.set_owner(a, "bad key").is_err());
        assert!(campaign.schedule_event(0, "too-early").is_err());
        assert_eq!(campaign.cancel_events("ghost"), 0);
        assert!(!campaign.remove_event(2, "ghost"));
        assert!(campaign.command_log().is_empty());

        campaign
            .set_realm_color("red", Rgb::new(0x11, 0x22, 0x33))
            .unwrap();
        campaign.set_realm_language("red", "NL_nl").unwrap();
        campaign.set_owner(a, "red").unwrap();
        campaign.set_owner(b, "blue").unwrap();
        campaign.schedule_event(2, "plague").unwrap();
        campaign.schedule_event(2, "cancel-me").unwrap();
        campaign.schedule_event(3, "harvest").unwrap();
        assert_eq!(campaign.cancel_events("cancel-me"), 1);
        campaign.set_tick(2);
        // Setting the same tick again is a no-op and adds no command.
        campaign.set_tick(2);
        assert_eq!(campaign.take_due_events(2), vec!["plague".to_owned()]);
        assert!(campaign.remove_event(3, "harvest"));

        let log = campaign.command_log();
        let expected = format!(
            "{}realm-color red \"#112233\"\n\
             realm-language red nl-nl\n\
             owner a red\n\
             owner b blue\n\
             event 2 plague\n\
             event 2 cancel-me\n\
             event 3 harvest\n\
             cancel-event cancel-me\n\
             tick 2\n\
             event-fired 2 plague\n\
             event-fired 3 harvest\n",
            header(&map)
        );
        assert_eq!(log.text(), expected);
        assert_eq!(log.len(), 11);
        assert_eq!(
            log.commands(),
            &[
                Command::RealmColor {
                    realm: "red".to_owned(),
                    color: Rgb::new(0x11, 0x22, 0x33)
                },
                Command::RealmLanguage {
                    realm: "red".to_owned(),
                    language: "nl-nl".to_owned()
                },
                Command::Owner {
                    province: "a".to_owned(),
                    realm: "red".to_owned()
                },
                Command::Owner {
                    province: "b".to_owned(),
                    realm: "blue".to_owned()
                },
                Command::ScheduleEvent {
                    tick: 2,
                    name: "plague".to_owned(),
                    payload: None
                },
                Command::ScheduleEvent {
                    tick: 2,
                    name: "cancel-me".to_owned(),
                    payload: None
                },
                Command::ScheduleEvent {
                    tick: 3,
                    name: "harvest".to_owned(),
                    payload: None
                },
                Command::CancelEvents {
                    name: "cancel-me".to_owned()
                },
                Command::Tick(2),
                Command::EventFired {
                    tick: 2,
                    name: "plague".to_owned()
                },
                Command::EventFired {
                    tick: 3,
                    name: "harvest".to_owned()
                },
            ]
        );

        // Replaying replaces a dirty campaign with the recorded state.
        let mut replayed = Campaign::new(map.clone());
        replayed.set_owner(a, "stale").unwrap();
        replayed.set_tick(99);
        let summary = apply_log(&mut replayed, &expected).unwrap();
        assert_eq!(
            summary,
            ReplaySummary {
                commands: 11,
                events_fired: 2
            }
        );
        assert_eq!(replayed.state_hash(), campaign.state_hash());
        assert_eq!(save_text(&replayed), save_text(&campaign));
        assert_eq!(replayed.tick(), 2);
        assert_eq!(replayed.owner_key(a), Some("red"));
        assert_eq!(replayed.owner_key(b), Some("blue"));
        assert!(replayed.events().is_empty());
        assert_eq!(replayed.realm_language("red"), Some("nl-nl"));
        assert_eq!(
            replayed.realm_by_key("red").unwrap().color,
            Some(Rgb::new(0x11, 0x22, 0x33))
        );
    }

    #[test]
    fn replays_event_payloads_and_keeps_old_logs_loading() {
        let map = tiny_map();
        let mut campaign = Campaign::new(map.clone());
        campaign.start_recording();
        campaign
            .schedule_event_with_payload(2, "harvest", Some("north \"field\"\nline\r\\é"))
            .unwrap();
        campaign
            .schedule_event_with_payload(3, "empty", Some(""))
            .unwrap();
        campaign.schedule_event(4, "plain").unwrap();
        let text = campaign.command_log().text();
        assert!(
            text.contains(
                "event 2 harvest \"north \\\"field\\\"\\nline\\r\\\\é\"\nevent 3 empty \"\"\nevent 4 plain\n"
            ),
            "{text}"
        );
        let mut replayed = Campaign::new(map.clone());
        apply_log(&mut replayed, &text).unwrap();
        assert_eq!(replayed.state_hash(), campaign.state_hash());
        let payloads: Vec<Option<&str>> = replayed
            .events()
            .iter()
            .map(|event| event.payload.as_deref())
            .collect();
        assert_eq!(
            payloads,
            vec![Some("north \"field\"\nline\r\\é"), Some(""), None]
        );

        // An old log without payload tokens still replays.
        let old = format!("{}event 2 harvest\n", header(&map));
        let mut old_replayed = Campaign::new(map);
        apply_log(&mut old_replayed, &old).unwrap();
        assert_eq!(old_replayed.events().len(), 1);
        assert_eq!(old_replayed.events()[0].payload, None);
    }

    #[test]
    fn replays_an_empty_log_to_a_fresh_campaign() {
        let map = tiny_map();
        let mut campaign = Campaign::new(map.clone());
        campaign.start_recording();
        let text = campaign.command_log().text();
        assert_eq!(text, header(&map));

        let mut replayed = Campaign::new(map.clone());
        replayed
            .set_owner(map.id_of("a").unwrap(), "stale")
            .unwrap();
        replayed.set_tick(5);
        let summary = apply_log(&mut replayed, &text).unwrap();
        assert_eq!(summary.commands, 0);
        assert_eq!(summary.events_fired, 0);
        assert_eq!(replayed.state_hash(), Campaign::new(map).state_hash());
    }

    #[test]
    fn clear_resets_the_log_and_recording_continues() {
        let map = tiny_map();
        let a = map.id_of("a").unwrap();
        let mut campaign = Campaign::new(map);
        campaign.start_recording();
        campaign.set_owner(a, "red").unwrap();
        assert_eq!(campaign.command_log().len(), 1);

        campaign.clear();
        assert!(campaign.command_log().is_empty());

        campaign.set_tick(4);
        assert_eq!(
            campaign.command_log().commands(),
            &[Command::Tick(4)],
            "recording stays enabled after clear"
        );

        campaign.start_recording();
        assert!(campaign.command_log().is_empty());
    }

    #[test]
    fn quotes_map_names_with_spaces_hashes_and_escapes() {
        let name = "The \"Amber\" #1\nCoast\\";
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
        let map = Map::from_provinces(name, 20, 10, vec![square("a", 0), square("b", 10)]).unwrap();
        let mut campaign = Campaign::new(map.clone());
        campaign.start_recording();
        let text = campaign.command_log().text();

        assert!(
            text.contains("map \"The \\\"Amber\\\" #1\\nCoast\\\\\"\n"),
            "{text}"
        );

        let mut replayed = Campaign::new(map.clone());
        replayed
            .set_owner(map.id_of("a").unwrap(), "stale")
            .unwrap();
        apply_log(&mut replayed, &text).unwrap();
        assert_eq!(replayed.state_hash(), Campaign::new(map).state_hash());
    }

    #[test]
    fn file_output_and_errors_name_the_path() {
        let map = tiny_map();
        let mut campaign = Campaign::new(map.clone());
        let path = std::env::temp_dir().join(format!("kortr-log-test-{}.log", std::process::id()));
        let _ = std::fs::remove_file(&path);

        // A campaign that never started recording refuses to write a log, so
        // a missing recording cannot look like an empty game.
        let error = write_log_file(&campaign, &path).unwrap_err();
        assert!(error.to_string().contains("not recording"), "{error}");
        assert!(!path.exists(), "a refused log write must not create a file");

        campaign.start_recording();
        campaign.set_tick(1);
        campaign.set_owner(map.id_of("a").unwrap(), "red").unwrap();
        write_log_file(&campaign, &path).unwrap();
        assert_eq!(
            std::fs::read_to_string(&path).unwrap(),
            campaign.command_log().text()
        );

        let mut loaded = Campaign::new(map.clone());
        let summary = apply_log_file(&mut loaded, &path).unwrap();
        assert_eq!(
            summary,
            ReplaySummary {
                commands: 2,
                events_fired: 0
            }
        );
        assert_eq!(loaded.state_hash(), campaign.state_hash());

        // Write and read errors name the path.
        let directory = std::env::temp_dir();
        let error = write_log_file(&campaign, &directory).unwrap_err();
        assert!(error.to_string().contains("could not write"), "{error}");
        assert!(
            error.to_string().contains(&directory.display().to_string()),
            "{error}"
        );

        let missing =
            std::env::temp_dir().join(format!("kortr-log-missing-{}.log", std::process::id()));
        let _ = std::fs::remove_file(&missing);
        let mut target = Campaign::new(map);
        let error = apply_log_file(&mut target, &missing).unwrap_err();
        assert!(error.to_string().contains("could not read"), "{error}");
        assert!(
            error.to_string().contains(&missing.display().to_string()),
            "{error}"
        );

        let _ = std::fs::remove_file(&path);
    }

    #[test]
    fn rejects_bad_logs_with_line_numbers_and_leaves_the_campaign_untouched() {
        let map = tiny_map();
        let a = map.id_of("a").unwrap();
        let good = header(&map);
        let mut campaign = Campaign::new(map.clone());
        campaign.set_owner(a, "red").unwrap();
        campaign.set_tick(3);
        let before = campaign.state_hash();

        let cases: &[(&str, &str)] = &[
            ("", "must start with `kortr-log`"),
            ("tick 1\n", "line 1: log must start with `kortr-log`"),
            ("kortr-log\n", "line 1: kortr-log needs a version number"),
            (
                "kortr-log two\n",
                "line 1: version `two` is not a whole number",
            ),
            ("kortr-log 2\n", "line 1: unsupported log version 2"),
            (
                "kortr-log 1\nmap \"Other\"\nsize 20 10\nprovinces 2\n",
                "line 2: log is for map `Other`, but this map is `Tiny`",
            ),
            (
                "kortr-log 1\nmap \"Tiny\"\nsize 21 10\nprovinces 2\n",
                "line 3: log map size 21x10 does not match the map size 20x10",
            ),
            (
                "kortr-log 1\nmap \"Tiny\"\nsize 20 10\nprovinces 3\n",
                "line 4: log has 3 provinces, but this map has 2",
            ),
            (
                "kortr-log 1\nsize 20 10\nprovinces 2\n",
                "log is missing a map line",
            ),
            (
                "kortr-log 1\nmap \"Tiny\"\nprovinces 2\n",
                "log is missing a size line",
            ),
            (
                "kortr-log 1\nmap \"Tiny\"\nsize 20 10\n",
                "log is missing a provinces line",
            ),
            (
                "kortr-log 1\nmap \"Tiny\"\ntick 1\n",
                "line 3: log header needs map, size and provinces lines before commands",
            ),
            (
                "kortr-log 1\nkortr-log 1\n",
                "line 2: kortr-log may appear only once",
            ),
        ];
        for (source, needle) in cases {
            let error = apply_log(&mut campaign, source).unwrap_err();
            assert!(
                error.to_string().contains(needle),
                "source {source:?}: expected {needle:?}, got {error}"
            );
            assert_eq!(
                campaign.state_hash(),
                before,
                "source {source:?} changed state"
            );
        }

        // Command-level syntax errors in a log with a full header.
        let bad_commands: &[(&str, &str)] = &[
            ("tick\n", "line 5: tick needs a number"),
            ("tick -1\n", "line 5: tick `-1` is not a whole number"),
            (
                "tick 5000000000\n",
                "line 5: tick `5000000000` is not a whole number",
            ),
            ("jump 1\n", "line 5: unknown log directive `jump`"),
            (
                "owner a red blue\n",
                "line 5: owner needs PROVINCE and REALM",
            ),
            ("owner z red\n", "line 5: owner names unknown province `z`"),
            (
                "owner a \"bad key\"\n",
                "line 5: invalid realm key `bad key`",
            ),
            (
                "realm-color red 112233\n",
                "line 5: invalid colour `112233`",
            ),
            (
                "realm-color red \"#11223\"\n",
                "line 5: invalid colour `#11223`",
            ),
            (
                "realm-color \"bad key\" \"#112233\"\n",
                "line 5: invalid realm key `bad key`",
            ),
            (
                "realm-language red \"bad tag\"\n",
                "line 5: invalid language tag `bad tag`",
            ),
            (
                "realm-language\n",
                "line 5: realm-language needs REALM and a language tag",
            ),
            (
                "event 2 \"bad name\"\n",
                "line 5: invalid event name `bad name`",
            ),
            (
                "event 2\n",
                "line 5: event needs TICK, NAME and an optional PAYLOAD",
            ),
            (
                "event 2 harvest \"x\" extra\n",
                "line 5: event needs TICK, NAME and an optional PAYLOAD",
            ),
            (
                "cancel-event \"bad name\"\n",
                "line 5: invalid event name `bad name`",
            ),
            ("cancel-event\n", "line 5: cancel-event needs NAME"),
            (
                "event-fired 2 \"bad name\"\n",
                "line 5: invalid event name `bad name`",
            ),
            ("event-fired 2\n", "line 5: event-fired needs TICK and NAME"),
            (
                "realm-color red \"#112233\" extra\n",
                "line 5: realm-color needs REALM and a colour",
            ),
        ];
        for (command, needle) in bad_commands {
            let source = format!("{good}{command}");
            let error = apply_log(&mut campaign, &source).unwrap_err();
            assert!(
                error.to_string().contains(needle),
                "source {source:?}: expected {needle:?}, got {error}"
            );
            assert_eq!(
                campaign.state_hash(),
                before,
                "source {source:?} changed state"
            );
        }

        // Semantic errors happen during replay and also leave the campaign
        // untouched, because commands run on a staging campaign first.
        let semantic: &[(&str, &str)] = &[
            (
                "tick 3\nevent 3 too-soon\n",
                "line 6: event tick 3 is not after the current tick 3",
            ),
            (
                "event-fired 1 missing\n",
                "line 5: event-fired names event `missing` for tick 1, but it is not pending",
            ),
            (
                "event 1 ping\nevent-fired 1 ping\nevent-fired 1 ping\n",
                "line 7: event-fired names event `ping` for tick 1, but it is not pending",
            ),
        ];
        for (commands, needle) in semantic {
            let source = format!("{good}{commands}");
            let error = apply_log(&mut campaign, &source).unwrap_err();
            assert!(
                error.to_string().contains(needle),
                "source {source:?}: expected {needle:?}, got {error}"
            );
            assert_eq!(
                campaign.state_hash(),
                before,
                "source {source:?} changed state"
            );
        }

        // Comments, blank lines and inline trailing comments are accepted.
        let commented =
            format!("{good}# a comment\ntick 7 # the clock\n\nrealm-color red \"#112233\"\n");
        let mut target = Campaign::new(map);
        apply_log(&mut target, &commented).unwrap();
        assert_eq!(target.tick(), 7);
        assert_eq!(
            target.realm_by_key("red").unwrap().color,
            Some(Rgb::new(0x11, 0x22, 0x33))
        );
    }
}
