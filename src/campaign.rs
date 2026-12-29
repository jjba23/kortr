// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Campaign state over a map: realms, owners and colours.
//!
//! Province geometry and keys stay in [`Map`].  A campaign adds the small,
//! changeable layer: which realm owns each province and which colour a realm
//! uses.  Realm IDs and owner slots are dense integers so a tick, a save or a
//! palette upload never needs string hashing per province.

use std::collections::HashMap;
use std::fmt;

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

/// A campaign that does not fit its map or the key rules.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CampaignError {
    InvalidProvince(ProvinceId),
    InvalidRealmKey(String),
    InvalidLanguageTag(String),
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
const STATE_HASH_TAG: &[u8] = b"kortr-state-1";

/// Mutable campaign state for one map.
#[derive(Debug, Clone)]
pub struct Campaign {
    map: Map,
    owners: Vec<Option<RealmId>>,
    realms: Vec<Realm>,
    realm_by_key: HashMap<String, RealmId>,
    tick: u32,
}

impl Campaign {
    /// Start a campaign with every province unowned, no realms and tick 0.
    pub fn new(map: Map) -> Self {
        let owners = vec![None; map.len()];
        Self {
            map,
            owners,
            realms: Vec::new(),
            realm_by_key: HashMap::new(),
            tick: 0,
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
    /// tick call; save files also restore it.
    pub fn set_tick(&mut self, tick: u32) {
        self.tick = tick;
    }

    /// Remove every owner, realm and colour and reset the tick to 0, keeping
    /// the map.  Loading a save file into an existing campaign starts here.
    pub fn clear(&mut self) {
        self.owners.fill(None);
        self.realms.clear();
        self.realm_by_key.clear();
        self.tick = 0;
    }

    /// A deterministic 64-bit hash of the changeable campaign state.
    ///
    /// The hash covers the map identity, the tick, every realm with its
    /// colour, and every province's owner.  Realms are hashed in sorted key
    /// order and provinces in map order, so the same logical state hashes the
    /// same no matter which realm was interned first.  Same commands therefore
    /// produce the same hash on every machine.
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
        Ok(())
    }

    /// Set the colour a realm uses in political maps.  This creates the realm
    /// if it does not exist yet.
    pub fn set_realm_color(&mut self, realm_key: &str, color: Rgb) -> Result<(), CampaignError> {
        let realm = self.ensure_realm(realm_key)?;
        self.realms[realm.index()].color = Some(color);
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
        self.realms[realm.index()].language = Some(normalize_language_tag(language));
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
    }
}
