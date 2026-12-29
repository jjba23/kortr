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

use crate::map::{Map, ProvinceId, is_valid_key};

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
}

/// A campaign that does not fit its map or the key rules.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CampaignError {
    InvalidProvince(ProvinceId),
    InvalidRealmKey(String),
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
            Self::TooManyRealms => formatter.write_str("campaign has too many realms"),
        }
    }
}

impl std::error::Error for CampaignError {}

/// Mutable campaign state for one map.
#[derive(Debug, Clone)]
pub struct Campaign {
    map: Map,
    owners: Vec<Option<RealmId>>,
    realms: Vec<Realm>,
    realm_by_key: HashMap<String, RealmId>,
}

impl Campaign {
    /// Start a campaign with every province unowned and no realms.
    pub fn new(map: Map) -> Self {
        let owners = vec![None; map.len()];
        Self {
            map,
            owners,
            realms: Vec::new(),
            realm_by_key: HashMap::new(),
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
        let realm = self.intern_realm(realm_key)?;
        self.owners[province.index()] = Some(realm);
        Ok(())
    }

    /// Set the colour a realm uses in political maps.  This creates the realm
    /// if it does not exist yet.
    pub fn set_realm_color(&mut self, realm_key: &str, color: Rgb) -> Result<(), CampaignError> {
        let realm = self.intern_realm(realm_key)?;
        self.realms[realm.index()].color = Some(color);
        Ok(())
    }

    fn intern_realm(&mut self, realm_key: &str) -> Result<RealmId, CampaignError> {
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
        });
        self.realm_by_key.insert(realm_key.to_owned(), id);

        Ok(id)
    }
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
}
