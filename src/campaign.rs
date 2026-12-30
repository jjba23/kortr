// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Campaign state over a map: realms, owners, colours and scheduled events.
//!
//! Province geometry and keys stay in [`Map`].  A campaign adds the small,
//! changeable layer: which realm owns each province, which colour a realm
//! uses and which events wait for a future tick.  Realm IDs and owner slots
//! are dense integers so a tick, a save or a palette upload never needs
//! string hashing per province.  A campaign can also record each successful
//! state change as a [`Command`] for the command log in [`crate::log`].

use std::collections::HashMap;
use std::fmt;

use crate::log::{Command, CommandLog};
use crate::map::{Map, ProvinceId, is_valid_key, is_valid_language_tag, normalize_language_tag};

/// A realm is a political owner (a country, tribe, city league, and so on).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct RealmId(pub u16);

impl RealmId {
    pub const fn index(self) -> usize {
        self.0 as usize
    }
}

/// An 8-bit-per-channel colour.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Rgb {
    pub r: u8,
    pub g: u8,
    pub b: u8,
}

impl Rgb {
    pub const fn new(r: u8, g: u8, b: u8) -> Self {
        Self { r, g, b }
    }

    /// Parse `#rrggbb` (six hexadecimal digits after a leading `#`).
    pub fn from_hex(text: &str) -> Option<Self> {
        let hex = text.strip_prefix('#')?;
        if hex.len() != 6 || !hex.bytes().all(|byte| byte.is_ascii_hexdigit()) {
            return None;
        }

        let red = u8::from_str_radix(&hex[0..2], 16).ok()?;
        let green = u8::from_str_radix(&hex[2..4], 16).ok()?;
        let blue = u8::from_str_radix(&hex[4..6], 16).ok()?;

        Some(Self::new(red, green, blue))
    }
}

impl fmt::Display for Rgb {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "#{:02x}{:02x}{:02x}", self.r, self.g, self.b)
    }
}

/// A realm in a campaign.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Realm {
    pub id: RealmId,
    pub key: String,
    /// The colour set by a script, if any.  Renderers fall back to a stable
    /// colour derived from the key, so a realm is visible before it is styled.
    pub color: Option<Rgb>,
    /// Canonical language tag set by a script, if any.  A viewer playing this
    /// realm prefers this language when resolving localized names.
    pub language: Option<String>,
}

/// One event waiting for a future tick.  The scenario runner delivers the
/// event's name, and its payload string when one is present, to the scenario's
/// `event` procedure when the clock reaches `tick`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScheduledEvent {
    pub tick: u32,
    pub name: String,
    /// Optional string carried by the event.  Any UTF-8 text is allowed,
    /// including empty text; `None` means the event has no payload.
    pub payload: Option<String>,
}

/// A campaign that does not fit its map or the key rules.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CampaignError {
    InvalidProvince(ProvinceId),
    InvalidRealmKey(String),
    InvalidLanguageTag(String),
    InvalidEventName(String),
    PastEvent { tick: u32, current: u32 },
    TooManyRealms,
}

impl fmt::Display for CampaignError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidProvince(id) => write!(formatter, "province {id} does not exist"),
            Self::InvalidRealmKey(key) => write!(
                formatter,
                "invalid realm key `{key}` (use 1-64 ASCII letters, digits, `_` or `-`)"
            ),
            Self::InvalidLanguageTag(tag) => write!(
                formatter,
                "invalid language tag `{tag}` (use 1-64 ASCII letters, digits, `-` or `_`)"
            ),
            Self::InvalidEventName(name) => write!(
                formatter,
                "invalid event name `{name}` (use 1-64 ASCII letters, digits, `_` or `-`)"
            ),
            Self::PastEvent { tick, current } => write!(
                formatter,
                "event tick {tick} is not after the current tick {current}"
            ),
            Self::TooManyRealms => formatter.write_str("campaign has too many realms"),
        }
    }
}

impl std::error::Error for CampaignError {}

/// FNV-1a 64-bit parameters for [`Campaign::state_hash`].  The hash is built
/// only from explicit byte sequences, so it does not depend on the platform,
/// on Rust's randomly seeded hasher or on map lookup order.
const STATE_HASH_OFFSET: u64 = 0xcbf2_9ce4_8422_2325;
const STATE_HASH_PRIME: u64 = 0x0000_0100_0000_01b3;
const STATE_HASH_TAG: &[u8] = b"kortr-state-3";

/// Mutable campaign state for one map.
#[derive(Debug, Clone)]
pub struct Campaign {
    map: Map,
    owners: Vec<Option<RealmId>>,
    realms: Vec<Realm>,
    realm_by_key: HashMap<String, RealmId>,
    events: Vec<ScheduledEvent>,
    tick: u32,
    recording: bool,
    log: Vec<Command>,
}

impl Campaign {
    /// Start a campaign with every province unowned, no realms, no pending
    /// events and tick 0.
    pub fn new(map: Map) -> Self {
        let owners = vec![None; map.len()];
        Self {
            map,
            owners,
            realms: Vec::new(),
            realm_by_key: HashMap::new(),
            events: Vec::new(),
            tick: 0,
            recording: false,
            log: Vec::new(),
        }
    }

    pub fn map(&self) -> &Map {
        &self.map
    }

    pub fn realms(&self) -> &[Realm] {
        &self.realms
    }

    pub fn realm(&self, id: RealmId) -> Option<&Realm> {
        self.realms.get(id.index())
    }

    pub fn realm_by_key(&self, key: &str) -> Option<&Realm> {
        let id = self.realm_by_key.get(key).copied()?;
        self.realm(id)
    }

    pub fn realm_count(&self) -> usize {
        self.realms.len()
    }

    pub fn owner(&self, province: ProvinceId) -> Option<RealmId> {
        self.owners.get(province.index()).copied().flatten()
    }

    pub fn owner_key(&self, province: ProvinceId) -> Option<&str> {
        let realm = self.owner(province)?;
        self.realm(realm).map(|realm| realm.key.as_str())
    }

    pub fn owned_count(&self) -> usize {
        self.owners.iter().filter(|owner| owner.is_some()).count()
    }

    /// The current simulation tick.  Setup runs at tick 0; each tick call
    /// advances it before the rules see it.
    pub fn tick(&self) -> u32 {
        self.tick
    }

    /// Set the simulation tick.  The scenario runner does this before each
    /// tick call; save files also restore it.  A tick that changes the clock
    /// is recorded in the command log when recording is enabled.
    pub fn set_tick(&mut self, tick: u32) {
        if self.tick != tick {
            self.tick = tick;
            self.record(Command::Tick(tick));
        }
    }

    /// Remove every owner, realm, colour and pending event and reset the tick
    /// to 0, keeping the map.  Loading a save file into an existing campaign
    /// starts here.  The command log is cleared too; recording stays enabled.
    pub fn clear(&mut self) {
        self.owners.fill(None);
        self.realms.clear();
        self.realm_by_key.clear();
        self.events.clear();
        self.tick = 0;
        self.log.clear();
    }

    /// Start recording state changes as a command log.  The log starts empty;
    /// call this on a fresh campaign (the scenario runner does) so the log
    /// replays from the beginning of the game.
    pub fn start_recording(&mut self) {
        self.recording = true;
        self.log.clear();
    }

    /// Whether state changes are being recorded.
    pub fn is_recording(&self) -> bool {
        self.recording
    }

    /// The command log recorded so far, with the map identity.  The log is
    /// empty unless [`Campaign::start_recording`] was called.
    pub fn command_log(&self) -> CommandLog {
        CommandLog::new(&self.map, self.log.clone())
    }

    fn record(&mut self, command: Command) {
        if self.recording {
            self.log.push(command);
        }
    }

    /// Pending events in firing order: by tick, and by scheduling order for
    /// events on the same tick.
    pub fn events(&self) -> &[ScheduledEvent] {
        &self.events
    }

    /// Schedule `name` for a future `tick` without a payload.  The tick must
    /// be after the current campaign clock; scheduling for the current or a
    /// past tick is an error.  Events on the same tick fire in the order they
    /// were scheduled.  Scheduling the same name twice adds two events.
    pub fn schedule_event(&mut self, tick: u32, name: &str) -> Result<(), CampaignError> {
        self.schedule_event_with_payload(tick, name, None)
    }

    /// Schedule `name` for a future `tick` with an optional payload string.
    /// The payload is kept in saves, logs and the state hash, and the scenario
    /// runner passes it to the `event` hook after the name.  Any UTF-8 text is
    /// allowed, including empty text; `None` means no payload.
    pub fn schedule_event_with_payload(
        &mut self,
        tick: u32,
        name: &str,
        payload: Option<&str>,
    ) -> Result<(), CampaignError> {
        if !is_valid_key(name) {
            return Err(CampaignError::InvalidEventName(name.to_owned()));
        }
        if tick <= self.tick {
            return Err(CampaignError::PastEvent {
                tick,
                current: self.tick,
            });
        }

        // Keep the queue in firing order: insert after every event whose tick
        // is not later than the new event's tick.
        let position = self.events.partition_point(|queued| queued.tick <= tick);
        self.events.insert(
            position,
            ScheduledEvent {
                tick,
                name: name.to_owned(),
                payload: payload.map(str::to_owned),
            },
        );
        self.record(Command::ScheduleEvent {
            tick,
            name: name.to_owned(),
            payload: payload.map(str::to_owned),
        });
        Ok(())
    }

    /// Remove every pending event named `name` and answer how many were
    /// removed.  An unknown or invalid name removes nothing, and a no-op
    /// cancellation is not recorded in the command log.
    pub fn cancel_events(&mut self, name: &str) -> usize {
        let before = self.events.len();
        self.events.retain(|event| event.name != name);
        let removed = before - self.events.len();
        if removed > 0 {
            self.record(Command::CancelEvents {
                name: name.to_owned(),
            });
        }
        removed
    }

    /// The names of every event scheduled for `tick`, in firing order,
    /// without changing the queue.  Use [`Campaign::due_scheduled_events`] to
    /// include payloads.
    pub fn due_events(&self, tick: u32) -> Vec<String> {
        self.due_scheduled_events(tick)
            .into_iter()
            .map(|event| event.name)
            .collect()
    }

    /// Every event scheduled for `tick`, in firing order, without changing
    /// the queue, including each event's optional payload.
    pub fn due_scheduled_events(&self, tick: u32) -> Vec<ScheduledEvent> {
        self.events
            .iter()
            .filter(|event| event.tick == tick)
            .cloned()
            .collect()
    }

    /// Remove the first pending event with this `tick` and `name`, answering
    /// whether one was removed.  The event dispatcher calls this once per
    /// delivered event, so a failing handler leaves its event and every later
    /// event in the queue.
    pub fn remove_event(&mut self, tick: u32, name: &str) -> bool {
        let Some(position) = self
            .events
            .iter()
            .position(|event| event.tick == tick && event.name == name)
        else {
            return false;
        };
        self.events.remove(position);
        self.record(Command::EventFired {
            tick,
            name: name.to_owned(),
        });
        true
    }

    /// Remove and return, in firing order, the events scheduled for `tick`,
    /// including their optional payloads.  Each removed event is recorded as
    /// an `EventFired` command when recording is enabled.
    pub fn take_due_scheduled_events(&mut self, tick: u32) -> Vec<ScheduledEvent> {
        let mut due = Vec::new();
        self.events.retain(|event| {
            if event.tick == tick {
                due.push(event.clone());
                false
            } else {
                true
            }
        });
        for event in &due {
            self.record(Command::EventFired {
                tick,
                name: event.name.clone(),
            });
        }
        due
    }

    /// Remove and return, in firing order, the names of every event
    /// scheduled for `tick`.  Useful for runners and tests that consume a
    /// whole tick's events at once.  Each removed event is recorded as an
    /// `EventFired` command when recording is enabled.  Use
    /// [`Campaign::take_due_scheduled_events`] to keep payloads.
    pub fn take_due_events(&mut self, tick: u32) -> Vec<String> {
        self.take_due_scheduled_events(tick)
            .into_iter()
            .map(|event| event.name)
            .collect()
    }

    /// A deterministic 64-bit hash of the changeable campaign state.
    ///
    /// The hash covers the map identity, the tick, every realm with its
    /// colour and language, every pending event in firing order (tick, name
    /// and optional payload), and every province's owner.  Realms are hashed
    /// in sorted key order and provinces in map order, so the same logical
    /// state hashes the same no matter which realm was interned first.  Same
    /// commands therefore produce the same hash on every machine.
    pub fn state_hash(&self) -> u64 {
        let mut hash = STATE_HASH_OFFSET;
        hash_bytes(&mut hash, STATE_HASH_TAG);

        hash_text(&mut hash, self.map.name());
        hash_u32(&mut hash, self.map.width());
        hash_u32(&mut hash, self.map.height());
        hash_u32(&mut hash, self.tick);
        hash_u32(&mut hash, self.map.len() as u32);

        let mut realms: Vec<&Realm> = self.realms.iter().collect();
        realms.sort_by(|left, right| left.key.cmp(&right.key));
        hash_u32(&mut hash, realms.len() as u32);
        for realm in realms {
            hash_text(&mut hash, &realm.key);
            match realm.color {
                Some(color) => hash_bytes(&mut hash, &[1, color.r, color.g, color.b]),
                None => hash_bytes(&mut hash, &[0]),
            }
            match realm.language.as_deref() {
                Some(language) => {
                    hash_bytes(&mut hash, &[1]);
                    hash_text(&mut hash, language);
                }
                None => hash_bytes(&mut hash, &[0]),
            }
        }

        hash_u32(&mut hash, self.events.len() as u32);
        for event in &self.events {
            hash_u32(&mut hash, event.tick);
            hash_text(&mut hash, &event.name);
            match event.payload.as_deref() {
                Some(payload) => {
                    hash_bytes(&mut hash, &[1]);
                    hash_text(&mut hash, payload);
                }
                None => hash_bytes(&mut hash, &[0]),
            }
        }

        for province in self.map.provinces() {
            hash_text(&mut hash, &province.key);
            match self
                .owner(province.id)
                .and_then(|realm_id| self.realm(realm_id))
            {
                Some(realm) => {
                    hash_bytes(&mut hash, &[1]);
                    hash_text(&mut hash, &realm.key);
                }
                None => hash_bytes(&mut hash, &[0]),
            }
        }

        hash
    }

    /// Give a province to a realm.  The realm is created on first use, so a
    /// script can name a new realm simply by assigning a province to it.
    pub fn set_owner(
        &mut self,
        province: ProvinceId,
        realm_key: &str,
    ) -> Result<(), CampaignError> {
        if province.index() >= self.owners.len() {
            return Err(CampaignError::InvalidProvince(province));
        }
        let realm = self.ensure_realm(realm_key)?;
        self.owners[province.index()] = Some(realm);
        let province_key = self.map.province(province).map(|entry| entry.key.clone());
        if let Some(province) = province_key {
            self.record(Command::Owner {
                province,
                realm: realm_key.to_owned(),
            });
        }
        Ok(())
    }

    /// Set the colour a realm uses in political maps.  This creates the realm
    /// if it does not exist yet.
    pub fn set_realm_color(&mut self, realm_key: &str, color: Rgb) -> Result<(), CampaignError> {
        let realm = self.ensure_realm(realm_key)?;
        self.realms[realm.index()].color = Some(color);
        self.record(Command::RealmColor {
            realm: realm_key.to_owned(),
            color,
        });
        Ok(())
    }

    /// Set the language a realm's player prefers when reading localized
    /// names.  This creates the realm if needed.  The tag is validated and
    /// stored in canonical form.
    pub fn set_realm_language(
        &mut self,
        realm_key: &str,
        language: &str,
    ) -> Result<(), CampaignError> {
        if !is_valid_language_tag(language) {
            return Err(CampaignError::InvalidLanguageTag(language.to_owned()));
        }
        let realm = self.ensure_realm(realm_key)?;
        let normalized = normalize_language_tag(language);
        self.realms[realm.index()].language = Some(normalized.clone());
        self.record(Command::RealmLanguage {
            realm: realm_key.to_owned(),
            language: normalized,
        });
        Ok(())
    }

    /// The language tag a realm's player prefers, if one was set.
    pub fn realm_language(&self, realm_key: &str) -> Option<&str> {
        self.realm_by_key(realm_key)
            .and_then(|realm| realm.language.as_deref())
    }

    /// Return the realm's ID, creating an uncoloured realm if it is new.
    /// Calling this again with the same key returns the same ID.
    pub fn ensure_realm(&mut self, realm_key: &str) -> Result<RealmId, CampaignError> {
        if !is_valid_key(realm_key) {
            return Err(CampaignError::InvalidRealmKey(realm_key.to_owned()));
        }

        if let Some(id) = self.realm_by_key.get(realm_key) {
            return Ok(*id);
        }

        let Ok(raw_id) = u16::try_from(self.realms.len()) else {
            return Err(CampaignError::TooManyRealms);
        };

        let id = RealmId(raw_id);
        self.realms.push(Realm {
            id,
            key: realm_key.to_owned(),
            color: None,
            language: None,
        });
        self.realm_by_key.insert(realm_key.to_owned(), id);

        Ok(id)
    }
}

fn hash_bytes(hash: &mut u64, bytes: &[u8]) {
    for &byte in bytes {
        *hash ^= u64::from(byte);
        *hash = hash.wrapping_mul(STATE_HASH_PRIME);
    }
}

fn hash_u32(hash: &mut u64, value: u32) {
    hash_bytes(hash, &value.to_le_bytes());
}

/// Length-prefix text so that two adjacent fields can never concatenate into
/// the same byte stream.
fn hash_text(hash: &mut u64, text: &str) {
    hash_bytes(hash, &(text.len() as u64).to_le_bytes());
    hash_bytes(hash, text.as_bytes());
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::map::{Point, ProvinceDraft, ProvinceKind};

    fn tiny_map() -> Map {
        let polygon = |x: i32| {
            vec![vec![
                Point::new(x, 0),
                Point::new(x + 10, 0),
                Point::new(x + 10, 10),
                Point::new(x, 10),
            ]]
        };

        Map::from_provinces(
            "Tiny",
            20,
            10,
            vec![
                ProvinceDraft::new("a", "A", ProvinceKind::Land, polygon(0)),
                ProvinceDraft::new("b", "B", ProvinceKind::Land, polygon(10)),
            ],
        )
        .unwrap()
    }

    #[test]
    fn parses_hex_colours() {
        assert_eq!(Rgb::from_hex("#3f7fd1"), Some(Rgb::new(0x3f, 0x7f, 0xd1)));
        assert_eq!(Rgb::from_hex("3f7fd1"), None);
        assert_eq!(Rgb::from_hex("#3f7fd"), None);
        assert_eq!(Rgb::from_hex("#gggggg"), None);
        assert_eq!(Rgb::new(10, 20, 30).to_string(), "#0a141e");
    }

    #[test]
    fn interns_realms_and_assigns_owners() {
        let map = tiny_map();
        let a = map.id_of("a").unwrap();
        let b = map.id_of("b").unwrap();
        let mut campaign = Campaign::new(map);

        assert_eq!(campaign.owned_count(), 0);
        campaign.set_owner(a, "aurora").unwrap();
        campaign
            .set_realm_color("aurora", Rgb::new(1, 2, 3))
            .unwrap();
        campaign.set_owner(b, "aurora").unwrap();

        assert_eq!(campaign.realm_count(), 1);
        assert_eq!(campaign.owner_key(a), Some("aurora"));
        assert_eq!(campaign.owner_key(b), Some("aurora"));
        assert_eq!(campaign.owned_count(), 2);
        assert_eq!(
            campaign.realm_by_key("aurora").unwrap().color,
            Some(Rgb::new(1, 2, 3))
        );

        assert!(campaign.set_owner(a, "not a key").is_err());
        assert!(campaign.set_realm_color("", Rgb::new(0, 0, 0)).is_err());
        assert_eq!(campaign.realm_count(), 1);
    }

    #[test]
    fn stores_realm_languages_for_viewer_perspective() {
        let mut campaign = Campaign::new(tiny_map());
        assert_eq!(campaign.realm_language("aurora"), None);

        campaign.set_realm_language("aurora", "NL_nl").unwrap();
        assert_eq!(campaign.realm_language("aurora"), Some("nl-nl"));
        assert_eq!(
            campaign.realm_by_key("aurora").unwrap().language.as_deref(),
            Some("nl-nl")
        );

        assert!(campaign.set_realm_language("aurora", "bad tag").is_err());
        assert_eq!(campaign.realm_language("aurora"), Some("nl-nl"));
        assert_eq!(campaign.realm_count(), 1);

        let baseline = campaign.state_hash();
        campaign.set_realm_language("aurora", "fy").unwrap();
        assert_ne!(campaign.state_hash(), baseline);
    }

    #[test]
    fn tracks_the_tick_and_clears_to_an_empty_campaign() {
        let map = tiny_map();
        let a = map.id_of("a").unwrap();
        let mut campaign = Campaign::new(map);
        let initial = campaign.state_hash();

        assert_eq!(campaign.tick(), 0);
        campaign.set_owner(a, "aurora").unwrap();
        campaign.set_tick(4);
        assert_eq!(campaign.tick(), 4);
        assert_ne!(campaign.state_hash(), initial);

        campaign.clear();
        assert_eq!(campaign.tick(), 0);
        assert_eq!(campaign.realm_count(), 0);
        assert_eq!(campaign.owned_count(), 0);
        assert!(campaign.realm_by_key("aurora").is_none());
        assert_eq!(campaign.state_hash(), initial);
    }

    #[test]
    fn ensures_realm_ids_are_stable() {
        let mut campaign = Campaign::new(tiny_map());
        let first = campaign.ensure_realm("aurora").unwrap();
        let second = campaign.ensure_realm("aurora").unwrap();
        assert_eq!(first, second);
        assert_eq!(campaign.realm_count(), 1);
        assert!(campaign.realm(first).unwrap().color.is_none());
        assert!(campaign.ensure_realm("not a key").is_err());
    }

    #[test]
    fn schedules_and_cancels_events_in_firing_order() {
        let mut campaign = Campaign::new(tiny_map());
        let initial = campaign.state_hash();

        // The clock is 0: tick 0 is not in the future, and names must be keys.
        assert!(campaign.schedule_event(0, "too-early").is_err());
        assert!(campaign.schedule_event(1, "bad name").is_err());
        assert!(campaign.events().is_empty());

        // Schedule out of tick order; the queue stays in firing order and
        // keeps scheduling order within one tick.
        campaign.schedule_event(4, "harvest").unwrap();
        campaign.schedule_event(2, "plague").unwrap();
        campaign.schedule_event(4, "festival").unwrap();
        campaign.schedule_event(4, "plague").unwrap();
        let queue: Vec<(u32, &str)> = campaign
            .events()
            .iter()
            .map(|event| (event.tick, event.name.as_str()))
            .collect();
        assert_eq!(
            queue,
            vec![
                (2, "plague"),
                (4, "harvest"),
                (4, "festival"),
                (4, "plague")
            ]
        );
        assert_ne!(campaign.state_hash(), initial);

        campaign.set_tick(1);
        assert!(campaign.schedule_event(1, "current").is_err());
        assert!(campaign.events().iter().all(|event| event.tick > 1));

        assert!(campaign.take_due_events(1).is_empty());
        assert_eq!(campaign.due_events(2), vec!["plague".to_owned()]);
        assert_eq!(campaign.events().len(), 4);
        assert!(!campaign.remove_event(2, "missing"));
        assert!(!campaign.remove_event(3, "plague"));
        assert_eq!(campaign.due_events(2), vec!["plague".to_owned()]);
        assert_eq!(campaign.take_due_events(2), vec!["plague".to_owned()]);
        assert_eq!(campaign.events().len(), 3);

        assert_eq!(campaign.cancel_events("plague"), 1);
        assert_eq!(campaign.cancel_events("missing"), 0);
        assert_eq!(
            campaign.take_due_events(4),
            vec!["harvest".to_owned(), "festival".to_owned()]
        );
        assert!(campaign.events().is_empty());
        assert_eq!(campaign.take_due_events(4), Vec::<String>::new());

        // Clearing drops pending events too and returns to the initial hash.
        campaign.schedule_event(9, "later").unwrap();
        assert_ne!(campaign.state_hash(), initial);
        campaign.clear();
        assert!(campaign.events().is_empty());
        assert_eq!(campaign.state_hash(), initial);
    }

    #[test]
    fn carries_event_payloads_in_the_queue_and_state_hash() {
        let mut campaign = Campaign::new(tiny_map());
        campaign.set_tick(1);
        campaign.schedule_event(4, "plain").unwrap();
        campaign
            .schedule_event_with_payload(2, "plague", Some("north wind"))
            .unwrap();
        campaign
            .schedule_event_with_payload(2, "plague", Some("south wind"))
            .unwrap();
        campaign
            .schedule_event_with_payload(3, "empty", Some(""))
            .unwrap();
        let events: Vec<(u32, &str, Option<&str>)> = campaign
            .events()
            .iter()
            .map(|event| (event.tick, event.name.as_str(), event.payload.as_deref()))
            .collect();
        assert_eq!(
            events,
            vec![
                (2, "plague", Some("north wind")),
                (2, "plague", Some("south wind")),
                (3, "empty", Some("")),
                (4, "plain", None),
            ]
        );
        assert_eq!(
            campaign.due_events(2),
            vec!["plague".to_owned(), "plague".to_owned()]
        );
        let due = campaign.due_scheduled_events(2);
        assert_eq!(due.len(), 2);
        assert_eq!(due[0].payload.as_deref(), Some("north wind"));
        assert_eq!(due[1].payload.as_deref(), Some("south wind"));
        assert!(campaign.due_scheduled_events(9).is_empty());

        let hashed = campaign.state_hash();
        let mut no_payload = Campaign::new(tiny_map());
        no_payload.set_tick(1);
        no_payload.schedule_event(2, "plague").unwrap();
        assert_ne!(hashed, no_payload.state_hash());
        let mut empty_payload = Campaign::new(tiny_map());
        empty_payload.set_tick(1);
        empty_payload
            .schedule_event_with_payload(2, "plague", Some(""))
            .unwrap();
        assert_ne!(empty_payload.state_hash(), no_payload.state_hash());
        let mut same = Campaign::new(tiny_map());
        same.set_tick(1);
        same.schedule_event(4, "plain").unwrap();
        same.schedule_event_with_payload(2, "plague", Some("north wind"))
            .unwrap();
        same.schedule_event_with_payload(2, "plague", Some("south wind"))
            .unwrap();
        same.schedule_event_with_payload(3, "empty", Some(""))
            .unwrap();
        assert_eq!(same.state_hash(), hashed);
        let taken = same.take_due_scheduled_events(2);
        assert_eq!(taken.len(), 2);
        assert_eq!(taken[0].name, "plague");
        assert_eq!(taken[0].payload.as_deref(), Some("north wind"));
        assert_eq!(taken[1].payload.as_deref(), Some("south wind"));
        assert_eq!(
            same.take_due_events(3),
            vec!["empty".to_owned()],
            "take_due_events keeps returning names"
        );
        same.set_tick(5);
        same.clear();
        assert!(same.events().is_empty());
        assert_ne!(same.state_hash(), hashed);
    }

    #[test]
    fn state_hash_is_semantic_and_sensitive() {
        let map = tiny_map();
        let a = map.id_of("a").unwrap();
        let b = map.id_of("b").unwrap();

        let mut left = Campaign::new(map.clone());
        left.ensure_realm("alpha").unwrap();
        left.ensure_realm("beta").unwrap();
        left.set_owner(a, "alpha").unwrap();
        left.set_owner(b, "beta").unwrap();
        left.set_realm_color("alpha", Rgb::new(1, 2, 3)).unwrap();

        // The same logical state, built with the realms interned in the
        // opposite order and the provinces assigned in reverse order.
        let mut right = Campaign::new(map.clone());
        right.ensure_realm("beta").unwrap();
        right.ensure_realm("alpha").unwrap();
        right.set_owner(b, "beta").unwrap();
        right.set_owner(a, "alpha").unwrap();
        right.set_realm_color("alpha", Rgb::new(1, 2, 3)).unwrap();
        assert_eq!(left.state_hash(), right.state_hash());

        let baseline = left.state_hash();

        left.set_tick(1);
        assert_ne!(left.state_hash(), baseline);
        left.set_tick(0);
        assert_eq!(left.state_hash(), baseline);

        left.set_owner(a, "beta").unwrap();
        assert_ne!(left.state_hash(), baseline);
        left.set_owner(a, "alpha").unwrap();

        left.set_realm_color("alpha", Rgb::new(1, 2, 4)).unwrap();
        assert_ne!(left.state_hash(), baseline);
        left.set_realm_color("alpha", Rgb::new(1, 2, 3)).unwrap();

        left.ensure_realm("gamma").unwrap();
        assert_ne!(left.state_hash(), baseline);
        right.ensure_realm("gamma").unwrap();
        assert_eq!(left.state_hash(), right.state_hash());

        // Pending events are part of the state; the same queue built in a
        // different scheduling order inside one tick is identical.
        left.schedule_event(3, "harvest").unwrap();
        assert_ne!(left.state_hash(), right.state_hash());
        right.schedule_event(3, "harvest").unwrap();
        assert_eq!(left.state_hash(), right.state_hash());
        right.cancel_events("harvest");
        right.schedule_event(2, "first").unwrap();
        right.schedule_event(3, "harvest").unwrap();
        left.schedule_event(2, "first").unwrap();
        assert_eq!(left.state_hash(), right.state_hash());
    }
}
