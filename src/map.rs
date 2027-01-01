// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! The map: vector provinces, their topology and the Scheme/Lisp `map.scm`
//! format.
//!
//! Coordinates are integer map units, with the origin at the top left and `y`
//! growing down.  Polygons must share complete edges for provinces to become
//! neighbours; touching at one corner is not enough.  A `(hole ...)` ring
//! cuts a hole out of one outer ring of a province; hole edges count for
//! topology like outer edges, so an enclave in the hole shares edges with the
//! province around it.  Most borders therefore need no separate adjacency
//! table.  For crossings that share no edge, such as a strait or an island
//! drawn inside a sea zone, a `(link A B)` form adds a two-way connection
//! explicitly.
//!
//! `map.scm` is a Scheme/Lisp program evaluated in a sandboxed Guile module
//! (see [`crate::script::ScriptEngine::load_map_source`]) whose final value
//! is the `(map ...)` datum.  The program may use helper functions, macros,
//! SRFI-1 and `(ice-9 match)` but no file, network, process, clock or random
//! bindings, under time and allocation limits.  The resulting datum is
//! serialized and validated here.  A single quoted `(map ...)` datum is read
//! directly by the deterministic Rust S-expression reader (see `src/sexp.rs`)
//! and keeps 1-based line numbers on every map error.  Rust still owns every
//! invariant: keys, bounds, polygon and hole area, hole placement,
//! shared-edge topology and links.

use std::collections::{HashMap, HashSet};
use std::fmt;
use std::path::Path;

use crate::sexp::{Sexp, parse as parse_sexp};

/// The number of usable provinces.  IDs are 16-bit; `u16::MAX` is reserved
/// for "no province" in the software ID buffer and in the planned GPU path.
pub const MAX_PROVINCES: usize = u16::MAX as usize;

/// The ID that means "outside every province" in an ID buffer.
pub const EMPTY_PROVINCE_ID: u16 = u16::MAX;

/// A point in map units.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Point {
    pub x: i32,
    pub y: i32,
}

impl Point {
    pub const fn new(x: i32, y: i32) -> Self {
        Self { x, y }
    }
}

/// A dense province identifier.  `0..map.len()` are valid province indices.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ProvinceId(pub u16);

impl ProvinceId {
    /// The index of this province in [`Map::provinces`].
    pub const fn index(self) -> usize {
        self.0 as usize
    }
}

impl fmt::Display for ProvinceId {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}", self.0)
    }
}

/// The broad kind of a province.  Game rules decide what each kind means.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ProvinceKind {
    Land,
    Sea,
}

impl ProvinceKind {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Land => "land",
            Self::Sea => "sea",
        }
    }

    pub fn parse(text: &str) -> Option<Self> {
        match text {
            "land" => Some(Self::Land),
            "sea" => Some(Self::Sea),
            _ => None,
        }
    }
}

impl fmt::Display for ProvinceKind {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.as_str())
    }
}

/// The axis-aligned bounding box of a province, in map units.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Bounds {
    pub min_x: i32,
    pub min_y: i32,
    pub max_x: i32,
    pub max_y: i32,
}

impl Bounds {
    fn from_points(points: &[Point]) -> Option<Self> {
        let first = points.first()?;
        let mut bounds = Self {
            min_x: first.x,
            min_y: first.y,
            max_x: first.x,
            max_y: first.y,
        };

        for point in &points[1..] {
            bounds.min_x = bounds.min_x.min(point.x);
            bounds.min_y = bounds.min_y.min(point.y);
            bounds.max_x = bounds.max_x.max(point.x);
            bounds.max_y = bounds.max_y.max(point.y);
        }

        Some(bounds)
    }

    fn include(&mut self, other: Self) {
        self.min_x = self.min_x.min(other.min_x);
        self.min_y = self.min_y.min(other.min_y);
        self.max_x = self.max_x.max(other.max_x);
        self.max_y = self.max_y.max(other.max_y);
    }
}

/// A name in one language.  `language` is stored in canonical form: lower
/// case ASCII with `_` written as `-`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LocalizedName {
    pub language: String,
    pub name: String,
}

/// One administrative or settlement unit inside a province: a city, town,
/// municipality (=gemeente= or =commune=), county, duchy, civitas and so on.
///
/// `kind` is the canonical English kind and `local_kind` is the
/// country-specific term, so one province can hold a Dutch =gemeente=, a
/// Walloon =commune=, a medieval =county= or a Roman =civitas= without
/// changing the schema.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Division {
    /// Canonical kind, e.g. `municipality`, `county`, `duchy` or `civitas`.
    pub kind: String,
    /// Display name, e.g. `Amsterdam`.
    pub name: String,
    /// Country- or language-specific term for the kind, e.g. `gemeente`,
    /// `commune` or `county`.
    pub local_kind: Option<String>,
    /// Inhabitants of this division, when known.
    pub inhabitants: Option<u64>,
    /// Optional role such as `national-capital`, `provincial-capital` or
    /// `city`.
    pub role: Option<String>,
    /// Localized names for this division, in declaration order.
    pub names: Vec<LocalizedName>,
}

impl Division {
    /// The explicit localized division name for `language`, matching
    /// case-insensitively and falling back from a region tag to its base.
    pub fn localized_name(&self, language: &str) -> Option<&str> {
        find_localized(&self.names, language)
    }
}

/// The descriptive data of a province for one period.
///
/// A province has a default `ProvinceData` (the map's reference period, for
/// example the present day) and may override it with [`HistoricalEra`]
/// entries for earlier years.  Missing fields are absent, not inherited, so
/// an era is a complete description of its period.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct ProvinceData {
    /// Sovereign or polity key, e.g. `netherlands`, `belgium` or `rome`.
    pub country: Option<String>,
    /// Culture tag, e.g. `dutch`, `belgian`, `latin` or `frisian`.
    pub culture: Option<String>,
    /// Religion tag, e.g. `secular`, `catholic` or `roman-pagan`.
    pub religion: Option<String>,
    /// Total inhabitants of the province, when known.
    pub inhabitants: Option<u64>,
    /// Cities, municipalities, counties and other divisions.
    pub divisions: Vec<Division>,
    /// Terrain traits in declaration order: the land lies mountainous, hilly,
    /// marshy and so on, or the sea is rough, calm, tidal.  The first trait is
    /// the dominant one and the one terrain mode colours the province by.
    pub traits: Vec<Trait>,
    /// Free-form scalar properties `(key, value)` for future attributes, in
    /// declaration order.
    pub properties: Vec<(String, String)>,
}

impl ProvinceData {
    /// The value of a free-form property, when defined.
    pub fn property(&self, key: &str) -> Option<&str> {
        self.properties
            .iter()
            .find(|(name, _)| name == key)
            .map(|(_, value)| value.as_str())
    }

    /// Whether the province carries `trait`.
    pub fn has_trait(&self, trait_: Trait) -> bool {
        self.traits.contains(&trait_)
    }

    /// The dominant trait: the first one the province declares.
    pub fn primary_trait(&self) -> Option<Trait> {
        self.traits.first().copied()
    }
}

/// A terrain characteristic of a province: how the land lies, or what the sea
/// is like.
///
/// Land provinces carry land traits and sea provinces sea traits; a map may
/// give a province several, in dominant-first order (a mountainous valley with
/// forest, a rough shallow tidal sea).  Terrain mode colours a province by its
/// first trait, so the order matters.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Trait {
    /// High mountains.
    Mountainous,
    /// Hills and uplands.
    Hilly,
    /// Tableland and high plains.
    Plateau,
    /// A river valley or lowland corridor.
    Valley,
    /// Open lowland plain.
    Plain,
    /// Woodland.
    Forest,
    /// Freshwater marsh.
    Marsh,
    /// Wooded swamp or bog.
    Swamp,
    /// Dry grassland.
    Steppe,
    /// Treeless arctic ground.
    Tundra,
    /// Arid ground.
    Desert,
    /// Volcanic ground.
    Volcanic,
    /// An island or archipelago province.
    Island,
    /// Rough sea.
    Rough,
    /// Calm sea.
    Calm,
    /// Shallow shelf water.
    Shallow,
    /// Deep water.
    Deep,
    /// Strong tides.
    Tidal,
    /// Ice-bound in winter.
    Icy,
    /// Reefs and skerries.
    Reefs,
}

impl Trait {
    /// Every trait, land first, then sea.
    pub const ALL: [Self; 20] = [
        Self::Mountainous,
        Self::Hilly,
        Self::Plateau,
        Self::Valley,
        Self::Plain,
        Self::Forest,
        Self::Marsh,
        Self::Swamp,
        Self::Steppe,
        Self::Tundra,
        Self::Desert,
        Self::Volcanic,
        Self::Island,
        Self::Rough,
        Self::Calm,
        Self::Shallow,
        Self::Deep,
        Self::Tidal,
        Self::Icy,
        Self::Reefs,
    ];

    /// The trait's name in maps, rules and documentation.
    pub const fn name(self) -> &'static str {
        match self {
            Self::Mountainous => "mountainous",
            Self::Hilly => "hilly",
            Self::Plateau => "plateau",
            Self::Valley => "valley",
            Self::Plain => "plain",
            Self::Forest => "forest",
            Self::Marsh => "marsh",
            Self::Swamp => "swamp",
            Self::Steppe => "steppe",
            Self::Tundra => "tundra",
            Self::Desert => "desert",
            Self::Volcanic => "volcanic",
            Self::Island => "island",
            Self::Rough => "rough",
            Self::Calm => "calm",
            Self::Shallow => "shallow",
            Self::Deep => "deep",
            Self::Tidal => "tidal",
            Self::Icy => "icy",
            Self::Reefs => "reefs",
        }
    }

    /// Whether the trait describes land or sea.
    pub const fn kind(self) -> ProvinceKind {
        match self {
            Self::Mountainous
            | Self::Hilly
            | Self::Plateau
            | Self::Valley
            | Self::Plain
            | Self::Forest
            | Self::Marsh
            | Self::Swamp
            | Self::Steppe
            | Self::Tundra
            | Self::Desert
            | Self::Volcanic
            | Self::Island => ProvinceKind::Land,
            Self::Rough
            | Self::Calm
            | Self::Shallow
            | Self::Deep
            | Self::Tidal
            | Self::Icy
            | Self::Reefs => ProvinceKind::Sea,
        }
    }

    /// Read a trait name, accepting the obvious aliases.
    pub fn parse(text: &str) -> Option<Self> {
        let trait_ = match text.to_ascii_lowercase().as_str() {
            "mountainous" | "mountain" | "mountains" => Self::Mountainous,
            "hilly" | "hills" => Self::Hilly,
            "plateau" | "tableland" => Self::Plateau,
            "valley" | "vale" => Self::Valley,
            "plain" | "plains" | "lowland" => Self::Plain,
            "forest" | "woodland" | "woods" => Self::Forest,
            "marsh" | "marshland" | "fen" => Self::Marsh,
            "swamp" | "bog" | "morass" => Self::Swamp,
            "steppe" | "grassland" => Self::Steppe,
            "tundra" | "arctic" => Self::Tundra,
            "desert" | "arid" => Self::Desert,
            "volcanic" | "volcano" => Self::Volcanic,
            "island" | "islands" | "archipelago" => Self::Island,
            "rough" | "rough-sea" | "stormy" => Self::Rough,
            "calm" | "calm-sea" | "sheltered" => Self::Calm,
            "shallow" | "shelf" => Self::Shallow,
            "deep" => Self::Deep,
            "tidal" => Self::Tidal,
            "icy" | "frozen" => Self::Icy,
            "reefs" | "reef" | "skerries" => Self::Reefs,
            _ => return None,
        };
        Some(trait_)
    }
}

impl fmt::Display for Trait {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.name())
    }
}

/// A dated description of a province.  `from` and `to` are inclusive years;
/// a negative year is BCE.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HistoricalEra {
    pub from: i32,
    pub to: i32,
    pub data: ProvinceData,
}

/// A hole cut out of a province's outer ring: a closed ring strictly inside
/// one outer ring.  Nothing is painted for the province inside the hole, so
/// an earlier province shows through, or a later province (such as an
/// enclave) fills it.  Hole edges take part in shared-edge topology like
/// outer edges do.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProvinceHole {
    /// Index into [`Province::polygons`] of the outer ring this hole cuts.
    pub outer: usize,
    /// The hole ring, as declared.
    pub ring: Vec<Point>,
}

/// A province in a loaded map.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Province {
    /// Dense ID, equal to this province's index in the map.
    pub id: ProvinceId,
    /// Stable ASCII key used by map files and Scheme scripts.
    pub key: String,
    /// Default display name, used when no localized name applies.  May
    /// contain any Unicode text.
    pub name: String,
    /// The province's own local languages, from `own-language` forms.  A
    /// province can be bilingual; the localized name in one of these
    /// languages is an endonym.
    pub own_languages: Vec<String>,
    /// Localized names from the province's `names` form, in declaration
    /// order.  A name in an own language is an endonym; a name in another
    /// language is an exonym.
    pub names: Vec<LocalizedName>,
    pub kind: ProvinceKind,
    /// Outer rings.  A province with islands has more than one ring; holes
    /// cut out of these rings live in [`Province::holes`].
    pub polygons: Vec<Vec<Point>>,
    /// Hole rings cut out of the outer rings, in declaration order.  Each
    /// hole lies strictly inside one outer ring; see [`ProvinceHole::outer`].
    pub holes: Vec<ProvinceHole>,
    /// Provinces that share at least one complete edge with this province,
    /// plus any provinces joined to it by a `link` directive in a map file.
    pub neighbors: Vec<ProvinceId>,
    /// Default descriptive data for the map's reference period.
    pub data: ProvinceData,
    /// Historical overrides, sorted by `from` and non-overlapping.
    pub history: Vec<HistoricalEra>,
    /// Bounding box of all rings.
    pub bounds: Bounds,
}

impl Province {
    /// The explicit localized name for `language`, matching
    /// case-insensitively and falling back from a region tag such as `nl-NL`
    /// to its base `nl`.  Does not fall back to the default name.
    pub fn localized_name(&self, language: &str) -> Option<&str> {
        find_localized(&self.names, language)
    }

    /// The province's endonym: its name in the first own language that has a
    /// translation, otherwise the default name.
    pub fn endonym(&self) -> &str {
        self.own_languages
            .iter()
            .find_map(|language| self.localized_name(language))
            .unwrap_or(&self.name)
    }

    /// A name a foreign viewer sees, or `None` when `language` matches one
    /// of the province's own languages or no translation exists.
    pub fn exonym(&self, language: &str) -> Option<&str> {
        if self
            .own_languages
            .iter()
            .any(|own| same_language(language, own))
        {
            return None;
        }
        self.localized_name(language)
    }

    /// Resolve the name a viewer sees.
    ///
    /// An empty viewer gets the default name.  Otherwise the viewer's
    /// preferred languages are tried in order, then the province's own
    /// language (the endonym), then the map's primary language, then the
    /// default name.
    pub fn name_for(&self, viewer: &Viewer, map_primary: Option<&str>) -> &str {
        if viewer.is_empty() {
            return &self.name;
        }
        for language in viewer.languages() {
            if let Some(name) = self.localized_name(language) {
                return name;
            }
            if map_primary.is_some_and(|primary| same_language(language, primary)) {
                return &self.name;
            }
        }
        self.fallback_name(map_primary)
    }

    fn fallback_name(&self, map_primary: Option<&str>) -> &str {
        for own in &self.own_languages {
            if let Some(name) = self.localized_name(own) {
                return name;
            }
        }
        if let Some(primary) = map_primary
            && let Some(name) = self.localized_name(primary)
        {
            return name;
        }
        &self.name
    }

    /// The historical era covering `year`, if any.
    pub fn era_at(&self, year: i32) -> Option<&HistoricalEra> {
        self.history
            .iter()
            .find(|era| era.from <= year && year <= era.to)
    }

    /// Descriptive data for `year`: the era covering it, or the default data
    /// when no era matches.
    pub fn data_at(&self, year: i32) -> &ProvinceData {
        self.era_at(year).map(|era| &era.data).unwrap_or(&self.data)
    }
}

/// A province before it receives an ID and its derived topology.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProvinceDraft {
    pub key: String,
    pub name: String,
    pub kind: ProvinceKind,
    pub polygons: Vec<Vec<Point>>,
    /// Hole rings cut out of the outer rings.  Each must lie strictly inside
    /// exactly one outer ring; validation happens when the map is built.
    pub holes: Vec<Vec<Point>>,
    pub own_languages: Vec<String>,
    pub names: Vec<LocalizedName>,
    pub data: ProvinceData,
    pub history: Vec<HistoricalEra>,
}

impl ProvinceDraft {
    pub fn new(
        key: impl Into<String>,
        name: impl Into<String>,
        kind: ProvinceKind,
        polygons: Vec<Vec<Point>>,
    ) -> Self {
        Self {
            key: key.into(),
            name: name.into(),
            kind,
            polygons,
            holes: Vec::new(),
            own_languages: Vec::new(),
            names: Vec::new(),
            data: ProvinceData::default(),
            history: Vec::new(),
        }
    }

    /// Add a hole cut out of one outer ring.  When the map is built, the
    /// hole must lie strictly inside exactly one outer ring and must not
    /// touch, cross or nest with another hole.
    pub fn with_hole(mut self, ring: Vec<Point>) -> Self {
        self.holes.push(ring);
        self
    }

    /// Replace this province's default descriptive data.
    pub fn with_data(mut self, data: ProvinceData) -> Self {
        self.data = data;
        self
    }

    /// Add a historical era override.
    pub fn with_history(mut self, era: HistoricalEra) -> Self {
        self.history.push(era);
        self
    }

    /// Declare one of this province's own languages (an endonym language).
    /// Call it more than once for a bilingual province.
    pub fn with_own_language(mut self, language: impl Into<String>) -> Self {
        self.own_languages.push(language.into());
        self
    }

    /// Add a localized name for `language`.
    pub fn with_name(mut self, language: impl Into<String>, name: impl Into<String>) -> Self {
        self.names.push(LocalizedName {
            language: language.into(),
            name: name.into(),
        });
        self
    }
}

/// Who is reading the map: a player, spectator or interface with an ordered
/// list of preferred language tags.  An empty viewer asks for the map's
/// default names.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Viewer {
    languages: Vec<String>,
}

impl Viewer {
    /// Build a viewer from preferred language tags, most preferred first.
    /// Tags are canonicalised, duplicates are dropped and invalid tags are
    /// ignored; the remaining order is preserved.
    pub fn new(languages: impl IntoIterator<Item = impl Into<String>>) -> Self {
        let mut preferred: Vec<String> = Vec::new();
        for language in languages {
            let language = language.into();
            if !is_valid_language_tag(&language) {
                continue;
            }
            let language = normalize_language_tag(&language);
            if !preferred.contains(&language) {
                preferred.push(language);
            }
        }
        Self {
            languages: preferred,
        }
    }

    pub fn languages(&self) -> &[String] {
        &self.languages
    }

    pub fn is_empty(&self) -> bool {
        self.languages.is_empty()
    }
}

/// A loaded map and its province graph.
#[derive(Debug, Clone)]
pub struct Map {
    name: String,
    primary_language: Option<String>,
    names: Vec<LocalizedName>,
    year: Option<i32>,
    width: u32,
    height: u32,
    provinces: Vec<Province>,
    index_by_key: HashMap<String, ProvinceId>,
}

/// A map file or topology error.  An error found on a known source line
/// carries its 1-based line number.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MapError {
    pub line: Option<usize>,
    pub message: String,
}

impl MapError {
    pub(crate) fn general(message: impl Into<String>) -> Self {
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

impl fmt::Display for MapError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.line {
            Some(line) => write!(formatter, "line {line}: {}", self.message),
            None => formatter.write_str(&self.message),
        }
    }
}

impl std::error::Error for MapError {}

/// Keys are the stable names that map files and Scheme share.  Keeping them
/// ASCII and short avoids locale and quoting surprises at the script boundary.
pub fn is_valid_key(key: &str) -> bool {
    !key.is_empty()
        && key.len() <= 64
        && key
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_' || byte == b'-')
}

/// Language tags use the same short ASCII shape as keys: `nl`, `en-GB` or
/// `zh_CN`.
pub fn is_valid_language_tag(tag: &str) -> bool {
    is_valid_key(tag)
}

/// Canonical form used for matching and storage: ASCII lower case with `_`
/// written as `-`.  `en-GB` and `en_gb` therefore name the same language.
pub fn normalize_language_tag(tag: &str) -> String {
    tag.chars()
        .map(|character| match character {
            '_' => '-',
            other => other.to_ascii_lowercase(),
        })
        .collect()
}

/// True when two tags name the same language or one is a region/script
/// variant of the other's base language.
fn same_language(left: &str, right: &str) -> bool {
    let left = normalize_language_tag(left);
    let right = normalize_language_tag(right);
    left == right || left.split('-').next().unwrap_or("") == right.split('-').next().unwrap_or("")
}

/// Find an explicit localized name: exact canonical tag first, then the base
/// language of a region tag such as `nl-NL` -> `nl`.
fn find_localized<'a>(names: &'a [LocalizedName], language: &str) -> Option<&'a str> {
    let wanted = normalize_language_tag(language);
    if wanted.is_empty() {
        return None;
    }
    if let Some(entry) = names.iter().find(|entry| entry.language == wanted) {
        return Some(&entry.name);
    }
    let base = wanted.split('-').next().unwrap_or(wanted.as_str());
    if base != wanted.as_str()
        && let Some(entry) = names.iter().find(|entry| entry.language.as_str() == base)
    {
        return Some(&entry.name);
    }
    None
}

impl Map {
    /// Read and evaluate a Scheme/Lisp `map.scm` file.
    ///
    /// The file is evaluated as a sandboxed Scheme program (see
    /// [`crate::script::ScriptEngine::load_map_source`]).  A single quoted
    /// `(map ...)` datum still takes the deterministic static data parser and
    /// keeps 1-based line numbers on schema errors.
    pub fn from_file(path: &Path) -> Result<Self, MapError> {
        let source = std::fs::read_to_string(path).map_err(|error| {
            MapError::general(format!("could not read {}: {error}", path.display()))
        })?;

        crate::script::evaluate_map_source(&source)
    }

    /// Parse a static Scheme/Lisp `map.scm` datum with the Rust data reader.
    ///
    /// This reads the declarative data subset (a single `(map ...)` form,
    /// conventionally quoted) without starting Guile, keeping 1-based line
    /// numbers on schema errors.  Use [`Map::from_file`] or
    /// [`crate::script::ScriptEngine::load_map_source`] to evaluate a full
    /// sandboxed `map.scm` program with helpers and macros.  The map form
    /// carries the default name, primary language, size and localised names;
    /// each `province` form carries its key, name, kind, own languages,
    /// localised names, data, history and polygons; each `link` form adds an
    /// explicit two-way neighbour link.
    ///
    /// ```scheme
    /// '(map
    ///    (name "A Tiny Coast")
    ///    (language nl)
    ///    (size 100 100)
    ///    (province a
    ///      (name "Alpha")
    ///      (kind land)
    ///      (polygon 0 0  100 0  100 100  0 100)))
    /// ```
    ///
    /// Province order is the province ID order and the paint order.  Map-level
    /// forms may appear in any order around the provinces; a province may have
    /// several `polygon` forms (islands) and several `own-language` forms (a
    /// bilingual province).  Every error on a known form carries its 1-based
    /// line number.
    pub fn parse(source: &str) -> Result<Self, MapError> {
        let datum = parse_sexp(source).map_err(|error| MapError::at(error.line, error.message))?;
        Self::parse_datum(datum)
    }

    /// Validate and build a map from a parsed Scheme/Lisp datum.  Line numbers
    /// on the datum are preserved in errors when the datum came from source.
    pub(crate) fn parse_datum(datum: Sexp) -> Result<Self, MapError> {
        let items = datum.list().ok_or_else(|| {
            MapError::at(
                datum.line,
                format!(
                    "map file must contain a (map ...) form, found {}",
                    datum.describe()
                ),
            )
        })?;
        let Some(head) = items.first() else {
            return Err(MapError::at(datum.line, "the map form is empty"));
        };
        if head.text() != Some("map") {
            return Err(MapError::at(
                datum.line,
                "map file must start with a `(map ...)` form",
            ));
        }

        let mut name = "Unnamed map".to_owned();
        let mut seen_name = false;
        let mut primary_language: Option<String> = None;
        let mut map_names: Vec<LocalizedName> = Vec::new();
        let mut seen_map_names = false;
        let mut size: Option<(u32, u32)> = None;
        let mut year: Option<i32> = None;

        // First pass: map-level forms, so the size is known before polygons
        // are checked.  Province and link order is preserved for pass two.
        for form in &items[1..] {
            let entries = form.list().ok_or_else(|| {
                MapError::at(
                    form.line,
                    format!(
                        "map entry must be a list such as (size W H), found {}",
                        form.describe()
                    ),
                )
            })?;
            let keyword = form_keyword(entries, form.line, "map entry")?;

            match keyword {
                "province" | "link" => continue,
                "name" => {
                    if seen_name {
                        return Err(MapError::at(form.line, "name may appear only once"));
                    }
                    name = string_value(entries, form.line, "name")?;
                    seen_name = true;
                }
                "language" => {
                    if primary_language.is_some() {
                        return Err(MapError::at(form.line, "language may appear only once"));
                    }
                    primary_language = Some(language_tag_value(entries, form.line, "language")?);
                }
                "size" => {
                    if size.is_some() {
                        return Err(MapError::at(form.line, "size may appear only once"));
                    }
                    size = Some(size_value(entries, form.line)?);
                }
                "names" => {
                    if seen_map_names {
                        return Err(MapError::at(form.line, "names may appear only once"));
                    }
                    map_names = parse_name_entries(&entries[1..], "map")?;
                    seen_map_names = true;
                }
                "year" => {
                    if year.is_some() {
                        return Err(MapError::at(form.line, "year may appear only once"));
                    }
                    year = Some(year_value(entries, form.line, "year")?);
                }
                other => {
                    return Err(MapError::at(
                        form.line,
                        format!(
                            "unknown map form `{other}` (expected name, language, size, names, year, province or link)"
                        ),
                    ));
                }
            }
        }

        let Some((width, height)) = size else {
            return Err(MapError::general(
                "map needs a size form: (size WIDTH HEIGHT)",
            ));
        };

        let mut drafts: Vec<ProvinceDraft> = Vec::new();
        let mut links: Vec<(usize, String, String)> = Vec::new();
        let mut keys: HashSet<String> = HashSet::new();

        for form in &items[1..] {
            let entries = form.list().expect("checked in the first pass");
            let keyword = form_keyword(entries, form.line, "map entry")?;
            match keyword {
                "province" => {
                    if drafts.len() >= MAX_PROVINCES {
                        return Err(MapError::at(
                            form.line,
                            format!("a map can hold at most {MAX_PROVINCES} provinces"),
                        ));
                    }
                    let draft = parse_province(entries, form.line, width, height, &keys)?;
                    keys.insert(draft.key.clone());
                    drafts.push(draft);
                }
                "link" => {
                    let (left, right) = link_value(entries, form.line)?;
                    if left == right {
                        return Err(MapError::at(
                            form.line,
                            "link needs two different provinces",
                        ));
                    }
                    links.push((form.line, left, right));
                }
                _ => {}
            }
        }

        let mut map = Self::from_provinces_with_metadata(
            &name,
            width,
            height,
            primary_language.as_deref(),
            map_names,
            year,
            drafts,
        )?;
        map.add_links(links)?;
        Ok(map)
    }

    /// Add the two-way links declared by `link` lines.  Unknown keys and
    /// self-links are errors; a duplicate link is harmless.
    fn add_links(&mut self, links: Vec<(usize, String, String)>) -> Result<(), MapError> {
        for (line, left_key, right_key) in links {
            let left = self.id_of(&left_key).ok_or_else(|| {
                MapError::at(line, format!("link names unknown province `{left_key}`"))
            })?;
            let right = self.id_of(&right_key).ok_or_else(|| {
                MapError::at(line, format!("link names unknown province `{right_key}`"))
            })?;

            if left == right {
                return Err(MapError::at(line, "link needs two different provinces"));
            }

            let left_neighbours = &mut self.provinces[left.index()].neighbors;
            if !left_neighbours.contains(&right) {
                left_neighbours.push(right);
                left_neighbours.sort_unstable();
            }

            let right_neighbours = &mut self.provinces[right.index()].neighbors;
            if !right_neighbours.contains(&left) {
                right_neighbours.push(left);
                right_neighbours.sort_unstable();
            }
        }

        Ok(())
    }

    /// Build a map from provinces already in memory.  Shared edges are turned
    /// into the neighbour graph here; the input order becomes the province IDs.
    pub fn from_provinces(
        name: &str,
        width: u32,
        height: u32,
        drafts: Vec<ProvinceDraft>,
    ) -> Result<Self, MapError> {
        Self::from_provinces_with_names(name, width, height, None, Vec::new(), drafts)
    }

    /// Build a map with a primary language and localized map names.
    ///
    /// `primary_language` is the language of the default names (the map's and
    /// each province's `name`) and the fallback presentation language for
    /// viewers.  `map_names` adds localized map names; each draft may carry
    /// its own `own_languages` and localized `names`.  Tags are validated and
    /// canonicalised, and duplicate tags are errors.
    pub fn from_provinces_with_names(
        name: &str,
        width: u32,
        height: u32,
        primary_language: Option<&str>,
        map_names: Vec<LocalizedName>,
        drafts: Vec<ProvinceDraft>,
    ) -> Result<Self, MapError> {
        Self::from_provinces_with_metadata(
            name,
            width,
            height,
            primary_language,
            map_names,
            None,
            drafts,
        )
    }

    /// Build a map with a primary language, localized map names, a reference
    /// year and per-province descriptive data and history.
    ///
    /// `year` is the map's reference year for the default `ProvinceData`
    /// (the present day in the demo).  Each draft may carry default data and
    /// non-overlapping historical eras.  Tags, keys and era ranges are
    /// validated here once more so programmatic drafts obey the same rules
    /// as `map.scm` files.
    pub fn from_provinces_with_metadata(
        name: &str,
        width: u32,
        height: u32,
        primary_language: Option<&str>,
        map_names: Vec<LocalizedName>,
        year: Option<i32>,
        drafts: Vec<ProvinceDraft>,
    ) -> Result<Self, MapError> {
        let primary_language = match primary_language {
            Some(tag) => {
                if !is_valid_language_tag(tag) {
                    return Err(MapError::general(format!("invalid language tag `{tag}`")));
                }
                Some(normalize_language_tag(tag))
            }
            None => None,
        };

        let mut normalized_map_names = Vec::with_capacity(map_names.len());
        let mut map_name_languages: HashSet<String> = HashSet::new();
        for entry in map_names {
            if !is_valid_language_tag(&entry.language) {
                return Err(MapError::general(format!(
                    "invalid language tag `{}` for map name",
                    entry.language
                )));
            }
            let language = normalize_language_tag(&entry.language);
            if !map_name_languages.insert(language.clone()) {
                return Err(MapError::general(format!(
                    "map has more than one name for language `{language}`"
                )));
            }
            normalized_map_names.push(LocalizedName {
                language,
                name: entry.name,
            });
        }

        if width == 0 || height == 0 {
            return Err(MapError::general(
                "map width and height must be greater than zero",
            ));
        }
        if width > i32::MAX as u32 || height > i32::MAX as u32 {
            return Err(MapError::general(
                "map width and height must fit in a signed 32-bit integer",
            ));
        }
        if drafts.is_empty() {
            return Err(MapError::general("map needs at least one province"));
        }
        if drafts.len() > MAX_PROVINCES {
            return Err(MapError::general(format!(
                "a map can hold at most {MAX_PROVINCES} provinces"
            )));
        }

        let count = drafts.len();
        let mut keys: HashSet<String> = HashSet::with_capacity(count);
        let mut entries = Vec::with_capacity(count);
        let mut edge_owners: HashMap<(Point, Point), Vec<u16>> = HashMap::new();

        for (index, mut draft) in drafts.into_iter().enumerate() {
            if !is_valid_key(&draft.key) {
                return Err(MapError::general(format!(
                    "invalid province key `{}`",
                    draft.key
                )));
            }
            if !keys.insert(draft.key.clone()) {
                return Err(MapError::general(format!(
                    "duplicate province key `{}`",
                    draft.key
                )));
            }
            if draft.polygons.is_empty() {
                return Err(MapError::general(format!(
                    "province `{}` has no polygon",
                    draft.key
                )));
            }

            let mut own_languages = Vec::with_capacity(draft.own_languages.len());
            let mut own_language_set: HashSet<String> = HashSet::new();
            for tag in &draft.own_languages {
                if !is_valid_language_tag(tag) {
                    return Err(MapError::general(format!(
                        "province `{}` has invalid language tag `{tag}`",
                        draft.key
                    )));
                }
                let language = normalize_language_tag(tag);
                if !own_language_set.insert(language.clone()) {
                    return Err(MapError::general(format!(
                        "province `{}` declares own-language `{language}` more than once",
                        draft.key
                    )));
                }
                own_languages.push(language);
            }
            let mut names = Vec::with_capacity(draft.names.len());
            let mut name_languages: HashSet<String> = HashSet::new();
            for entry in &draft.names {
                if !is_valid_language_tag(&entry.language) {
                    return Err(MapError::general(format!(
                        "province `{}` has invalid language tag `{}`",
                        draft.key, entry.language
                    )));
                }
                let language = normalize_language_tag(&entry.language);
                if !name_languages.insert(language.clone()) {
                    return Err(MapError::general(format!(
                        "province `{}` has more than one name for language `{language}`",
                        draft.key
                    )));
                }
                names.push(LocalizedName {
                    language,
                    name: entry.name.clone(),
                });
            }
            draft.own_languages = own_languages;
            draft.names = names;
            normalize_province_data(&mut draft.data, &format!("province `{}`", draft.key))?;
            let mut history = std::mem::take(&mut draft.history);
            history.sort_by_key(|era| era.from);
            for era in &history {
                if era.from > era.to {
                    return Err(MapError::general(format!(
                        "province `{}` historical era {}..{} is not ordered (from <= to)",
                        draft.key, era.from, era.to
                    )));
                }
            }
            for pair in history.windows(2) {
                if pair[0].to >= pair[1].from {
                    return Err(MapError::general(format!(
                        "province `{}` historical eras overlap: {}..{} and {}..{}",
                        draft.key, pair[0].from, pair[0].to, pair[1].from, pair[1].to
                    )));
                }
            }
            for era in &mut history {
                normalize_province_data(
                    &mut era.data,
                    &format!("province `{}` era {}..{}", draft.key, era.from, era.to),
                )?;
            }
            draft.history = history;

            let mut bounds: Option<Bounds> = None;
            for (ring_index, polygon) in draft.polygons.iter().enumerate() {
                if polygon.len() < 3 {
                    return Err(MapError::general(format!(
                        "province `{}` polygon {} needs at least 3 points",
                        draft.key,
                        ring_index + 1
                    )));
                }
                if polygon_area2(polygon) == 0 {
                    return Err(MapError::general(format!(
                        "province `{}` polygon {} has zero area",
                        draft.key,
                        ring_index + 1
                    )));
                }

                for point in polygon {
                    if point.x < 0
                        || point.y < 0
                        || point.x > width as i32
                        || point.y > height as i32
                    {
                        return Err(MapError::general(format!(
                            "province `{}` has point ({}, {}) outside the {width}x{height} map",
                            draft.key, point.x, point.y
                        )));
                    }
                }

                let ring_bounds = Bounds::from_points(polygon).ok_or_else(|| {
                    MapError::general(format!("province `{}` has an empty polygon", draft.key))
                })?;
                match &mut bounds {
                    Some(all) => all.include(ring_bounds),
                    None => bounds = Some(ring_bounds),
                }

                record_ring_edges(polygon, index as u16, &mut edge_owners);
            }

            for (hole_index, hole) in draft.holes.iter().enumerate() {
                if hole.len() < 3 {
                    return Err(MapError::general(format!(
                        "province `{}` hole {} needs at least 3 points",
                        draft.key,
                        hole_index + 1
                    )));
                }
                if polygon_area2(hole) == 0 {
                    return Err(MapError::general(format!(
                        "province `{}` hole {} has zero area",
                        draft.key,
                        hole_index + 1
                    )));
                }
                for point in hole {
                    if point.x < 0
                        || point.y < 0
                        || point.x > width as i32
                        || point.y > height as i32
                    {
                        return Err(MapError::general(format!(
                            "province `{}` has point ({}, {}) outside the {width}x{height} map",
                            draft.key, point.x, point.y
                        )));
                    }
                }
                record_ring_edges(hole, index as u16, &mut edge_owners);
            }

            let assigned_holes =
                assign_holes(&draft.polygons, &draft.holes).map_err(|(_, message)| {
                    MapError::general(format!("province `{}`: {message}", draft.key))
                })?;

            entries.push((
                draft,
                bounds.expect("a province has at least one polygon"),
                assigned_holes,
            ));
        }

        let mut neighbours: Vec<Vec<u16>> = vec![Vec::new(); count];
        for owners in edge_owners.values() {
            let mut owners = owners.clone();
            owners.sort_unstable();
            owners.dedup();
            if owners.len() < 2 {
                continue;
            }

            for left in 0..owners.len() {
                for right in (left + 1)..owners.len() {
                    neighbours[owners[left] as usize].push(owners[right]);
                    neighbours[owners[right] as usize].push(owners[left]);
                }
            }
        }

        let mut provinces = Vec::with_capacity(count);
        let mut index_by_key = HashMap::with_capacity(count);

        for (index, (draft, bounds, holes)) in entries.into_iter().enumerate() {
            let mut province_neighbours = std::mem::take(&mut neighbours[index]);
            province_neighbours.sort_unstable();
            province_neighbours.dedup();
            province_neighbours.retain(|neighbour| *neighbour != index as u16);

            let id = ProvinceId(index as u16);
            index_by_key.insert(draft.key.clone(), id);
            provinces.push(Province {
                id,
                key: draft.key,
                name: draft.name,
                own_languages: draft.own_languages,
                names: draft.names,
                kind: draft.kind,
                polygons: draft.polygons,
                holes,
                neighbors: province_neighbours.into_iter().map(ProvinceId).collect(),
                data: draft.data,
                history: draft.history,
                bounds,
            });
        }

        Ok(Self {
            name: name.to_owned(),
            primary_language,
            names: normalized_map_names,
            year,
            width,
            height,
            provinces,
            index_by_key,
        })
    }

    pub fn name(&self) -> &str {
        &self.name
    }

    /// The map's primary language, from a `language` line: the language of
    /// its default names and the fallback presentation language.
    pub fn primary_language(&self) -> Option<&str> {
        self.primary_language.as_deref()
    }

    /// Localized map names from the map's `(names ...)` form, in declaration
    /// order.
    pub fn names(&self) -> &[LocalizedName] {
        &self.names
    }

    /// The explicit localized map name for `language`, if one was declared.
    pub fn localized_name(&self, language: &str) -> Option<&str> {
        find_localized(&self.names, language)
    }

    /// Resolve the map name for a viewer.
    ///
    /// An empty viewer gets the default `map` name.  Otherwise the viewer's
    /// preferred languages are tried in order, then the map's primary
    /// language, then the default name.
    pub fn name_for(&self, viewer: &Viewer) -> &str {
        if viewer.is_empty() {
            return &self.name;
        }
        for language in viewer.languages() {
            if let Some(name) = self.localized_name(language) {
                return name;
            }
            if self
                .primary_language
                .as_deref()
                .is_some_and(|primary| same_language(language, primary))
            {
                return &self.name;
            }
        }
        if let Some(primary) = self.primary_language.as_deref()
            && let Some(name) = self.localized_name(primary)
        {
            return name;
        }
        &self.name
    }

    /// The map name a viewer speaking one `language` sees, or `None` for an
    /// invalid language tag.
    pub fn name_in(&self, language: &str) -> Option<&str> {
        if !is_valid_language_tag(language) {
            return None;
        }
        Some(self.name_for(&Viewer::new([language])))
    }

    /// The map's reference year, from a `(year N)` form, when declared.
    pub fn year(&self) -> Option<i32> {
        self.year
    }

    pub fn width(&self) -> u32 {
        self.width
    }

    pub fn height(&self) -> u32 {
        self.height
    }

    pub fn len(&self) -> usize {
        self.provinces.len()
    }

    pub fn is_empty(&self) -> bool {
        self.provinces.is_empty()
    }

    pub fn provinces(&self) -> &[Province] {
        &self.provinces
    }

    pub fn province(&self, id: ProvinceId) -> Option<&Province> {
        self.provinces.get(id.index())
    }

    pub fn province_by_key(&self, key: &str) -> Option<&Province> {
        self.id_of(key).and_then(|id| self.province(id))
    }

    pub fn id_of(&self, key: &str) -> Option<ProvinceId> {
        self.index_by_key.get(key).copied()
    }

    /// A province's default descriptive data for the map's reference period.
    pub fn province_data(&self, key: &str) -> Option<&ProvinceData> {
        self.province_by_key(key).map(|province| &province.data)
    }

    /// A province's descriptive data for `year`, falling back to the default
    /// data when no historical era covers that year.
    pub fn province_data_at(&self, key: &str, year: i32) -> Option<&ProvinceData> {
        self.province_by_key(key)
            .map(|province| province.data_at(year))
    }

    /// Resolve a province's name for a viewer; see [`Province::name_for`].
    pub fn province_name_for(&self, key: &str, viewer: &Viewer) -> Option<&str> {
        let province = self.province_by_key(key)?;
        Some(province.name_for(viewer, self.primary_language.as_deref()))
    }

    /// A province's name for one viewer language, or `None` for an unknown
    /// province or an invalid language tag.
    pub fn province_name_in(&self, key: &str, language: &str) -> Option<&str> {
        if !is_valid_language_tag(language) {
            return None;
        }
        let province = self.province_by_key(key)?;
        if let Some(name) = province.localized_name(language) {
            return Some(name);
        }
        if self
            .primary_language
            .as_deref()
            .is_some_and(|primary| same_language(language, primary))
        {
            return Some(&province.name);
        }
        Some(province.fallback_name(self.primary_language.as_deref()))
    }

    /// The province's endonym: its own-language name, else its name in the
    /// map's primary language, else the default name.
    pub fn province_endonym(&self, key: &str) -> Option<&str> {
        let province = self.province_by_key(key)?;
        for own in &province.own_languages {
            if let Some(name) = province.localized_name(own) {
                return Some(name);
            }
        }
        if let Some(primary) = self.primary_language.as_deref()
            && let Some(name) = province.localized_name(primary)
        {
            return Some(name);
        }
        Some(&province.name)
    }

    /// A province's exonym for a viewer speaking `language`: an explicit
    /// localized name in a language other than the province's own languages
    /// (or the map primary language when the province declares none).
    pub fn province_exonym(&self, key: &str, language: &str) -> Option<&str> {
        if !is_valid_language_tag(language) {
            return None;
        }
        let province = self.province_by_key(key)?;
        if province
            .own_languages
            .iter()
            .any(|own| same_language(language, own))
        {
            return None;
        }
        if province.own_languages.is_empty()
            && let Some(primary) = self.primary_language.as_deref()
            && same_language(language, primary)
        {
            return None;
        }
        province.localized_name(language)
    }

    /// Every language tag this province has a name for: its own languages
    /// first when declared, then each localized name in declaration order.
    pub fn province_languages(&self, key: &str) -> Option<Vec<&str>> {
        let province = self.province_by_key(key)?;
        let mut languages: Vec<&str> = Vec::new();
        for own in &province.own_languages {
            if !languages.contains(&own.as_str()) {
                languages.push(own.as_str());
            }
        }
        for entry in &province.names {
            if !languages.contains(&entry.language.as_str()) {
                languages.push(entry.language.as_str());
            }
        }
        Some(languages)
    }
}

/// The keyword at the head of a form: the first element as a symbol or string.
fn form_keyword<'a>(entries: &'a [Sexp], line: usize, label: &str) -> Result<&'a str, MapError> {
    let Some(head) = entries.first() else {
        return Err(MapError::at(line, format!("{label} is empty")));
    };
    head.text().ok_or_else(|| {
        MapError::at(
            head.line,
            format!(
                "{label} name must be a symbol or string, found {}",
                head.describe()
            ),
        )
    })
}

fn string_value(entries: &[Sexp], line: usize, label: &str) -> Result<String, MapError> {
    if entries.len() != 2 {
        return Err(MapError::at(line, format!("{label} needs one string")));
    }
    entries[1].string().map(str::to_owned).ok_or_else(|| {
        MapError::at(
            entries[1].line,
            format!("{label} must be a string, found {}", entries[1].describe()),
        )
    })
}

fn language_tag_value(entries: &[Sexp], line: usize, label: &str) -> Result<String, MapError> {
    if entries.len() != 2 {
        return Err(MapError::at(
            line,
            format!("{label} needs one language tag"),
        ));
    }
    let Some(tag) = entries[1].text() else {
        return Err(MapError::at(
            entries[1].line,
            format!(
                "{label} needs a language tag symbol or string, found {}",
                entries[1].describe()
            ),
        ));
    };
    if !is_valid_language_tag(tag) {
        return Err(MapError::at(
            entries[1].line,
            format!("invalid language tag `{tag}` (use 1-64 ASCII letters, digits, `-` or `_`)"),
        ));
    }
    Ok(normalize_language_tag(tag))
}

fn size_value(entries: &[Sexp], line: usize) -> Result<(u32, u32), MapError> {
    if entries.len() != 3 {
        return Err(MapError::at(line, "size needs WIDTH HEIGHT"));
    }
    let width = dimension_value(&entries[1], "width")?;
    let height = dimension_value(&entries[2], "height")?;
    Ok((width, height))
}

fn dimension_value(value: &Sexp, label: &str) -> Result<u32, MapError> {
    let Some(integer) = value.integer() else {
        return Err(MapError::at(
            value.line,
            format!("{label} must be a positive whole number"),
        ));
    };
    if integer <= 0 {
        return Err(MapError::at(
            value.line,
            format!("{label} must be greater than zero"),
        ));
    }
    let Ok(number) = u32::try_from(integer) else {
        return Err(MapError::at(
            value.line,
            format!("{label} must fit in a signed 32-bit integer"),
        ));
    };
    if number > i32::MAX as u32 {
        return Err(MapError::at(
            value.line,
            format!("{label} must fit in a signed 32-bit integer"),
        ));
    }
    Ok(number)
}

fn parse_name_entries(entries: &[Sexp], owner: &str) -> Result<Vec<LocalizedName>, MapError> {
    let mut names = Vec::with_capacity(entries.len());
    let mut seen: HashSet<String> = HashSet::new();

    for entry in entries {
        let pair = entry.list().ok_or_else(|| {
            MapError::at(
                entry.line,
                format!(
                    "a `names` entry must be a (LANGUAGE \"Name\") list, found {}",
                    entry.describe()
                ),
            )
        })?;
        if pair.len() != 2 {
            return Err(MapError::at(
                entry.line,
                "a `names` entry needs a language and a name",
            ));
        }
        let Some(tag) = pair[0].text() else {
            return Err(MapError::at(
                pair[0].line,
                format!(
                    "name language must be a symbol or string, found {}",
                    pair[0].describe()
                ),
            ));
        };
        if !is_valid_language_tag(tag) {
            return Err(MapError::at(
                pair[0].line,
                format!(
                    "invalid language tag `{tag}` (use 1-64 ASCII letters, digits, `-` or `_`)"
                ),
            ));
        }
        let language = normalize_language_tag(tag);
        if !seen.insert(language.clone()) {
            return Err(MapError::at(
                entry.line,
                format!("{owner} already has a name for language `{language}`"),
            ));
        }
        let Some(name) = pair[1].string() else {
            return Err(MapError::at(
                pair[1].line,
                format!("name must be a string, found {}", pair[1].describe()),
            ));
        };
        names.push(LocalizedName {
            language,
            name: name.to_owned(),
        });
    }

    Ok(names)
}

fn key_value(value: &Sexp, label: &str) -> Result<String, MapError> {
    let Some(key) = value.text() else {
        return Err(MapError::at(
            value.line,
            format!(
                "{label} needs a province key symbol or string, found {}",
                value.describe()
            ),
        ));
    };
    if !is_valid_key(key) {
        return Err(MapError::at(
            value.line,
            format!("invalid province key `{key}` (use 1-64 ASCII letters, digits, `_` or `-`)"),
        ));
    }
    Ok(key.to_owned())
}

fn link_value(entries: &[Sexp], line: usize) -> Result<(String, String), MapError> {
    if entries.len() != 3 {
        return Err(MapError::at(line, "link needs KEY_A KEY_B"));
    }
    let left = key_value(&entries[1], "link")?;
    let right = key_value(&entries[2], "link")?;
    Ok((left, right))
}

fn coordinate_value(value: &Sexp, axis: &str) -> Result<i32, MapError> {
    let Some(integer) = value.integer() else {
        return Err(MapError::at(
            value.line,
            format!(
                "{axis} coordinate must be a whole number, found {}",
                value.describe()
            ),
        ));
    };
    i32::try_from(integer).map_err(|_| {
        MapError::at(
            value.line,
            format!("{axis} coordinate `{integer}` does not fit in 32 bits"),
        )
    })
}

fn parse_polygon(
    coordinates: &[Sexp],
    line: usize,
    key: &str,
    width: u32,
    height: u32,
    label: &str,
) -> Result<Vec<Point>, MapError> {
    if coordinates.len() < 6 || !coordinates.len().is_multiple_of(2) {
        return Err(MapError::at(
            line,
            format!("{label} needs x y pairs for at least 3 points"),
        ));
    }

    let mut points = Vec::with_capacity(coordinates.len() / 2);
    for pair in coordinates.as_chunks::<2>().0 {
        let [x_sexp, y_sexp] = pair;
        let x = coordinate_value(x_sexp, "x")?;
        let y = coordinate_value(y_sexp, "y")?;
        if x < 0 || y < 0 || x > width as i32 || y > height as i32 {
            return Err(MapError::at(
                line,
                format!("point ({x}, {y}) is outside the {width}x{height} map"),
            ));
        }
        points.push(Point::new(x, y));
    }

    if polygon_area2(&points) == 0 {
        return Err(MapError::at(
            line,
            format!("{label} for province `{key}` has zero area"),
        ));
    }

    Ok(points)
}

fn year_value(entries: &[Sexp], line: usize, label: &str) -> Result<i32, MapError> {
    if entries.len() != 2 {
        return Err(MapError::at(line, format!("{label} needs one year")));
    }
    year_atom(&entries[1], label)
}

fn year_atom(value: &Sexp, label: &str) -> Result<i32, MapError> {
    let Some(integer) = value.integer() else {
        return Err(MapError::at(
            value.line,
            format!(
                "{label} year must be a whole number, found {}",
                value.describe()
            ),
        ));
    };
    i32::try_from(integer).map_err(|_| {
        MapError::at(
            value.line,
            format!("{label} year `{integer}` does not fit in 32 bits"),
        )
    })
}

fn inhabitants_value(entries: &[Sexp], line: usize, scope: &str) -> Result<u64, MapError> {
    if entries.len() != 2 {
        return Err(MapError::at(
            line,
            format!("{scope} inhabitants needs one whole number"),
        ));
    }
    let Some(integer) = entries[1].integer() else {
        return Err(MapError::at(
            entries[1].line,
            format!(
                "{scope} inhabitants must be a whole number, found {}",
                entries[1].describe()
            ),
        ));
    };
    if integer < 0 {
        return Err(MapError::at(
            entries[1].line,
            format!("{scope} inhabitants must be zero or greater"),
        ));
    }
    Ok(integer as u64)
}

fn data_key_value(
    entries: &[Sexp],
    line: usize,
    label: &str,
    scope: &str,
) -> Result<String, MapError> {
    if entries.len() != 2 {
        return Err(MapError::at(line, format!("{scope} {label} needs one key")));
    }
    let Some(text) = entries[1].text() else {
        return Err(MapError::at(
            entries[1].line,
            format!(
                "{scope} {label} must be a symbol or string, found {}",
                entries[1].describe()
            ),
        ));
    };
    if !is_valid_key(text) {
        return Err(MapError::at(
            entries[1].line,
            format!("invalid {label} key `{text}` (use 1-64 ASCII letters, digits, `_` or `-`)"),
        ));
    }
    Ok(text.to_owned())
}

fn parse_property(
    entries: &[Sexp],
    line: usize,
    data: &mut ProvinceData,
    scope: &str,
) -> Result<(), MapError> {
    if entries.len() != 3 {
        return Err(MapError::at(
            line,
            format!("{scope} property needs KEY VALUE"),
        ));
    }
    let Some(key) = entries[1].text() else {
        return Err(MapError::at(
            entries[1].line,
            format!(
                "property key must be a symbol or string, found {}",
                entries[1].describe()
            ),
        ));
    };
    if !is_valid_key(key) {
        return Err(MapError::at(
            entries[1].line,
            format!("invalid property key `{key}` (use 1-64 ASCII letters, digits, `_` or `-`)"),
        ));
    }
    let Some(value) = entries[2].text() else {
        return Err(MapError::at(
            entries[2].line,
            format!(
                "property value must be a symbol or string, found {}",
                entries[2].describe()
            ),
        ));
    };
    if data.properties.iter().any(|(existing, _)| existing == key) {
        return Err(MapError::at(
            line,
            format!("{scope} already has a property `{key}`"),
        ));
    }
    data.properties.push((key.to_owned(), value.to_owned()));
    Ok(())
}

fn parse_division(entries: &[Sexp], line: usize, scope: &str) -> Result<Division, MapError> {
    let mut kind: Option<String> = None;
    let mut name: Option<String> = None;
    let mut local_kind: Option<String> = None;
    let mut inhabitants: Option<u64> = None;
    let mut role: Option<String> = None;
    let mut names: Vec<LocalizedName> = Vec::new();
    let mut seen_names = false;

    for property in &entries[1..] {
        let prop = property.list().ok_or_else(|| {
            MapError::at(
                property.line,
                format!(
                    "division property must be a list such as (kind municipality), found {}",
                    property.describe()
                ),
            )
        })?;
        let keyword = form_keyword(prop, property.line, "division property")?;
        match keyword {
            "kind" => {
                if kind.is_some() {
                    return Err(MapError::at(
                        property.line,
                        "kind may appear only once per division",
                    ));
                }
                kind = Some(data_key_value(prop, property.line, "division kind", scope)?);
            }
            "name" => {
                if name.is_some() {
                    return Err(MapError::at(
                        property.line,
                        "name may appear only once per division",
                    ));
                }
                name = Some(string_value(prop, property.line, "division name")?);
            }
            "local-kind" => {
                if local_kind.is_some() {
                    return Err(MapError::at(
                        property.line,
                        "local-kind may appear only once per division",
                    ));
                }
                if prop.len() != 2 {
                    return Err(MapError::at(property.line, "local-kind needs one term"));
                }
                let Some(text) = prop[1].text() else {
                    return Err(MapError::at(
                        prop[1].line,
                        format!(
                            "local-kind must be a symbol or string, found {}",
                            prop[1].describe()
                        ),
                    ));
                };
                if text.trim().is_empty() {
                    return Err(MapError::at(property.line, "local-kind cannot be empty"));
                }
                local_kind = Some(text.to_owned());
            }
            "inhabitants" => {
                if inhabitants.is_some() {
                    return Err(MapError::at(
                        property.line,
                        "inhabitants may appear only once per division",
                    ));
                }
                inhabitants = Some(inhabitants_value(
                    prop,
                    property.line,
                    &format!("{scope} division"),
                )?);
            }
            "role" => {
                if role.is_some() {
                    return Err(MapError::at(
                        property.line,
                        "role may appear only once per division",
                    ));
                }
                role = Some(data_key_value(prop, property.line, "division role", scope)?);
            }
            "names" => {
                if seen_names {
                    return Err(MapError::at(
                        property.line,
                        "names may appear only once per division",
                    ));
                }
                names = parse_name_entries(&prop[1..], &format!("{scope} division"))?;
                seen_names = true;
            }
            other => {
                return Err(MapError::at(
                    property.line,
                    format!(
                        "unknown division property `{other}` (expected kind, name, local-kind, inhabitants, role or names)"
                    ),
                ));
            }
        }
    }

    let Some(kind) = kind else {
        return Err(MapError::at(
            line,
            format!("{scope} division needs a kind form: (kind municipality)"),
        ));
    };
    let Some(name) = name else {
        return Err(MapError::at(
            line,
            format!("{scope} division needs a name form: (name \"...\")"),
        ));
    };

    Ok(Division {
        kind,
        name,
        local_kind,
        inhabitants,
        role,
        names,
    })
}

fn apply_data_form(
    data: &mut ProvinceData,
    property: &Sexp,
    prop: &[Sexp],
    keyword: &str,
    scope: &str,
) -> Result<bool, MapError> {
    match keyword {
        "country" => {
            if data.country.is_some() {
                return Err(MapError::at(
                    property.line,
                    format!("{scope} already has a country form"),
                ));
            }
            data.country = Some(data_key_value(prop, property.line, "country", scope)?);
            Ok(true)
        }
        "culture" => {
            if data.culture.is_some() {
                return Err(MapError::at(
                    property.line,
                    format!("{scope} already has a culture form"),
                ));
            }
            data.culture = Some(data_key_value(prop, property.line, "culture", scope)?);
            Ok(true)
        }
        "religion" => {
            if data.religion.is_some() {
                return Err(MapError::at(
                    property.line,
                    format!("{scope} already has a religion form"),
                ));
            }
            data.religion = Some(data_key_value(prop, property.line, "religion", scope)?);
            Ok(true)
        }
        "inhabitants" => {
            if data.inhabitants.is_some() {
                return Err(MapError::at(
                    property.line,
                    format!("{scope} already has an inhabitants form"),
                ));
            }
            data.inhabitants = Some(inhabitants_value(prop, property.line, scope)?);
            Ok(true)
        }
        "division" => {
            data.divisions
                .push(parse_division(prop, property.line, scope)?);
            Ok(true)
        }
        "trait" => {
            if prop.len() != 2 {
                return Err(MapError::at(property.line, "trait needs one name"));
            }
            let Some(text) = prop[1].text() else {
                return Err(MapError::at(
                    prop[1].line,
                    format!(
                        "trait name must be a symbol or string, found {}",
                        prop[1].describe()
                    ),
                ));
            };
            let parsed = Trait::parse(text).ok_or_else(|| {
                MapError::at(
                    prop[1].line,
                    format!(
                        "unknown terrain trait `{text}` (use mountainous, hilly, plateau, valley, plain, forest, marsh, swamp, steppe, tundra, desert, volcanic or island for land, and rough, calm, shallow, deep, tidal, icy or reefs for sea)"
                    ),
                )
            })?;
            if data.traits.contains(&parsed) {
                return Err(MapError::at(
                    property.line,
                    format!("{scope} already has the trait `{parsed}`"),
                ));
            }
            data.traits.push(parsed);
            Ok(true)
        }
        "property" => {
            parse_property(prop, property.line, data, scope)?;
            Ok(true)
        }
        _ => Ok(false),
    }
}

fn parse_history(entries: &[Sexp], scope: &str) -> Result<Vec<HistoricalEra>, MapError> {
    let mut eras: Vec<(usize, HistoricalEra)> = Vec::new();

    for form in &entries[1..] {
        let era_entries = form.list().ok_or_else(|| {
            MapError::at(
                form.line,
                format!("history needs era forms, found {}", form.describe()),
            )
        })?;
        let keyword = form_keyword(era_entries, form.line, "history entry")?;
        if keyword != "era" {
            return Err(MapError::at(
                form.line,
                format!("unknown history entry `{keyword}` (expected era)"),
            ));
        }
        if era_entries.len() < 2 {
            return Err(MapError::at(form.line, "era needs a (years FROM TO) form"));
        }
        let years_form = &era_entries[1];
        let years_entries = years_form.list().ok_or_else(|| {
            MapError::at(
                years_form.line,
                format!(
                    "era needs a (years FROM TO) form, found {}",
                    years_form.describe()
                ),
            )
        })?;
        let years_keyword = form_keyword(years_entries, years_form.line, "era years")?;
        if years_keyword != "years" {
            return Err(MapError::at(
                years_form.line,
                "era needs a (years FROM TO) form",
            ));
        }
        if years_entries.len() != 3 {
            return Err(MapError::at(years_form.line, "years needs FROM TO"));
        }
        let from = year_atom(&years_entries[1], "from")?;
        let to = year_atom(&years_entries[2], "to")?;
        if from > to {
            return Err(MapError::at(
                years_form.line,
                format!("era years {from} {to} are not ordered (from <= to)"),
            ));
        }

        let era_scope = format!("{scope} era {from}..{to}");
        let mut data = ProvinceData::default();
        for child in &era_entries[2..] {
            let prop = child.list().ok_or_else(|| {
                MapError::at(
                    child.line,
                    format!("era data form must be a list, found {}", child.describe()),
                )
            })?;
            let kw = form_keyword(prop, child.line, "era data form")?;
            if kw == "trait" {
                return Err(MapError::at(
                    child.line,
                    "terrain traits describe the province, not an era: declare them in the province's own data",
                ));
            }
            if !apply_data_form(&mut data, child, prop, kw, &era_scope)? {
                return Err(MapError::at(
                    child.line,
                    format!(
                        "unknown era data form `{kw}` (expected country, culture, religion, inhabitants, division or property)"
                    ),
                ));
            }
        }
        eras.push((form.line, HistoricalEra { from, to, data }));
    }

    eras.sort_by_key(|(_, era)| era.from);
    for pair in eras.windows(2) {
        if pair[0].1.to >= pair[1].1.from {
            return Err(MapError::at(
                pair[1].0,
                format!(
                    "historical eras overlap: {}..{} and {}..{}",
                    pair[0].1.from, pair[0].1.to, pair[1].1.from, pair[1].1.to
                ),
            ));
        }
    }

    Ok(eras.into_iter().map(|(_, era)| era).collect())
}

fn normalize_province_data(data: &mut ProvinceData, label: &str) -> Result<(), MapError> {
    for (field, value) in [
        ("country", data.country.as_deref()),
        ("culture", data.culture.as_deref()),
        ("religion", data.religion.as_deref()),
    ] {
        if let Some(value) = value
            && !is_valid_key(value)
        {
            return Err(MapError::general(format!(
                "{label} has invalid {field} key `{value}`"
            )));
        }
    }

    let mut seen_traits = HashSet::new();
    for trait_ in &data.traits {
        if !seen_traits.insert(*trait_) {
            return Err(MapError::general(format!(
                "{label} has more than one `{trait_}` trait"
            )));
        }
    }

    let mut property_keys = HashSet::new();
    for (key, _) in &data.properties {
        if !is_valid_key(key) {
            return Err(MapError::general(format!(
                "{label} has invalid property key `{key}`"
            )));
        }
        if !property_keys.insert(key.clone()) {
            return Err(MapError::general(format!(
                "{label} has more than one property `{key}`"
            )));
        }
    }

    for division in &mut data.divisions {
        if !is_valid_key(&division.kind) {
            return Err(MapError::general(format!(
                "{label} has invalid division kind `{}`",
                division.kind
            )));
        }
        if division.name.trim().is_empty() {
            return Err(MapError::general(format!(
                "{label} has a division without a name"
            )));
        }
        if let Some(local_kind) = &division.local_kind
            && local_kind.trim().is_empty()
        {
            return Err(MapError::general(format!(
                "{label} has an empty division local-kind"
            )));
        }
        if let Some(role) = &division.role
            && !is_valid_key(role)
        {
            return Err(MapError::general(format!(
                "{label} has invalid division role `{role}`"
            )));
        }
        let mut normalized = Vec::with_capacity(division.names.len());
        let mut seen = HashSet::new();
        for entry in &division.names {
            if !is_valid_language_tag(&entry.language) {
                return Err(MapError::general(format!(
                    "{label} division `{}` has invalid language tag `{}`",
                    division.name, entry.language
                )));
            }
            let language = normalize_language_tag(&entry.language);
            if !seen.insert(language.clone()) {
                return Err(MapError::general(format!(
                    "{label} division `{}` has more than one name for language `{language}`",
                    division.name
                )));
            }
            normalized.push(LocalizedName {
                language,
                name: entry.name.clone(),
            });
        }
        division.names = normalized;
    }

    Ok(())
}

fn parse_province(
    entries: &[Sexp],
    line: usize,
    width: u32,
    height: u32,
    keys: &HashSet<String>,
) -> Result<ProvinceDraft, MapError> {
    if entries.len() < 2 {
        return Err(MapError::at(line, "province needs a key"));
    }
    let key = key_value(&entries[1], "province")?;
    if keys.contains(&key) {
        return Err(MapError::at(
            line,
            format!("duplicate province key `{key}`"),
        ));
    }

    let mut name: Option<String> = None;
    let mut kind: Option<ProvinceKind> = None;
    let mut own_languages: Vec<String> = Vec::new();
    let mut names: Vec<LocalizedName> = Vec::new();
    let mut seen_names = false;
    let mut polygons: Vec<Vec<Point>> = Vec::new();
    let mut holes: Vec<Vec<Point>> = Vec::new();
    let mut hole_lines: Vec<usize> = Vec::new();
    let mut data = ProvinceData::default();
    let mut trait_lines: Vec<usize> = Vec::new();
    let mut history: Vec<HistoricalEra> = Vec::new();
    let mut seen_history = false;
    let province_scope = format!("province `{key}`");

    for property in &entries[2..] {
        let prop = property.list().ok_or_else(|| {
            MapError::at(
                property.line,
                format!(
                    "province property must be a list such as (kind land), found {}",
                    property.describe()
                ),
            )
        })?;
        let keyword = form_keyword(prop, property.line, "province property")?;

        let traits_before = data.traits.len();
        if apply_data_form(&mut data, property, prop, keyword, &province_scope)? {
            if data.traits.len() > traits_before {
                trait_lines.push(property.line);
            }
            continue;
        }

        match keyword {
            "name" => {
                if name.is_some() {
                    return Err(MapError::at(
                        property.line,
                        "name may appear only once per province",
                    ));
                }
                name = Some(string_value(prop, property.line, "province name")?);
            }
            "kind" => {
                if kind.is_some() {
                    return Err(MapError::at(
                        property.line,
                        "kind may appear only once per province",
                    ));
                }
                if prop.len() != 2 {
                    return Err(MapError::at(property.line, "kind needs land or sea"));
                }
                let Some(text) = prop[1].text() else {
                    return Err(MapError::at(
                        prop[1].line,
                        format!("kind needs land or sea, found {}", prop[1].describe()),
                    ));
                };
                kind = Some(ProvinceKind::parse(text).ok_or_else(|| {
                    MapError::at(
                        prop[1].line,
                        format!("unknown province kind `{text}` (use land or sea)"),
                    )
                })?);
            }
            "own-language" => {
                let language = language_tag_value(prop, property.line, "own-language")?;
                if own_languages.contains(&language) {
                    return Err(MapError::at(
                        property.line,
                        format!("province `{key}` already declares own-language `{language}`"),
                    ));
                }
                own_languages.push(language);
            }
            "names" => {
                if seen_names {
                    return Err(MapError::at(
                        property.line,
                        "names may appear only once per province",
                    ));
                }
                names = parse_name_entries(&prop[1..], &format!("province `{key}`"))?;
                seen_names = true;
            }
            "polygon" => {
                let polygon =
                    parse_polygon(&prop[1..], property.line, &key, width, height, "polygon")?;
                polygons.push(polygon);
            }
            "hole" => {
                let hole = parse_polygon(&prop[1..], property.line, &key, width, height, "hole")?;
                holes.push(hole);
                hole_lines.push(property.line);
            }
            "history" => {
                if seen_history {
                    return Err(MapError::at(
                        property.line,
                        "history may appear only once per province",
                    ));
                }
                history = parse_history(prop, &province_scope)?;
                seen_history = true;
            }
            other => {
                return Err(MapError::at(
                    property.line,
                    format!(
                        "unknown province property `{other}` (expected name, kind, own-language, names, polygon, hole, country, culture, religion, inhabitants, division, trait, property or history)"
                    ),
                ));
            }
        }
    }

    let Some(name) = name else {
        return Err(MapError::at(
            line,
            format!("province `{key}` needs a name form: (name \"...\")"),
        ));
    };
    let Some(kind) = kind else {
        return Err(MapError::at(
            line,
            format!("province `{key}` needs a kind form: (kind land) or (kind sea)"),
        ));
    };
    if polygons.is_empty() {
        return Err(MapError::at(
            line,
            format!("province `{key}` has no polygon"),
        ));
    }
    for (index, trait_) in data.traits.iter().enumerate() {
        if trait_.kind() != kind {
            let at_line = trait_lines.get(index).copied().unwrap_or(line);
            return Err(MapError::at(
                at_line,
                format!(
                    "province `{key}` is a {} province but trait `{trait_}` describes {}",
                    kind.as_str(),
                    trait_.kind().as_str()
                ),
            ));
        }
    }
    if !holes.is_empty() {
        assign_holes(&polygons, &holes).map_err(|(index, message)| {
            MapError::at(hole_lines[index], format!("province `{key}`: {message}"))
        })?;
    }

    Ok(ProvinceDraft {
        key,
        name,
        kind,
        polygons,
        holes,
        own_languages,
        names,
        data,
        history,
    })
}

/// Twice the signed area of a ring, using 128-bit arithmetic so extreme
/// coordinates cannot overflow.
fn polygon_area2(points: &[Point]) -> i128 {
    let mut area = 0i128;
    for index in 0..points.len() {
        let a = points[index];
        let b = points[(index + 1) % points.len()];
        area += a.x as i128 * b.y as i128 - b.x as i128 * a.y as i128;
    }
    area
}

/// Where a point lies relative to a closed ring.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum RingPlacement {
    Inside,
    Outside,
    Boundary,
}

fn record_ring_edges(
    ring: &[Point],
    province_index: u16,
    edge_owners: &mut HashMap<(Point, Point), Vec<u16>>,
) {
    for (a, b) in ring_edges(ring) {
        if a == b {
            continue;
        }
        let edge = if a < b { (a, b) } else { (b, a) };
        edge_owners.entry(edge).or_default().push(province_index);
    }
}

fn ring_edges(ring: &[Point]) -> impl Iterator<Item = (Point, Point)> + '_ {
    (0..ring.len()).map(move |index| (ring[index], ring[(index + 1) % ring.len()]))
}

fn orientation(a: Point, b: Point, c: Point) -> i128 {
    (b.x as i128 - a.x as i128) * (c.y as i128 - a.y as i128)
        - (b.y as i128 - a.y as i128) * (c.x as i128 - a.x as i128)
}

fn point_on_segment(point: Point, a: Point, b: Point) -> bool {
    orientation(a, b, point) == 0
        && point.x >= a.x.min(b.x)
        && point.x <= a.x.max(b.x)
        && point.y >= a.y.min(b.y)
        && point.y <= a.y.max(b.y)
}

fn segments_intersect(a: Point, b: Point, c: Point, d: Point) -> bool {
    let abc = orientation(a, b, c);
    let abd = orientation(a, b, d);
    let cda = orientation(c, d, a);
    let cdb = orientation(c, d, b);
    let straddles_left = (abc > 0 && abd < 0) || (abc < 0 && abd > 0);
    let straddles_right = (cda > 0 && cdb < 0) || (cda < 0 && cdb > 0);
    if straddles_left && straddles_right {
        return true;
    }
    (abc == 0 && point_on_segment(c, a, b))
        || (abd == 0 && point_on_segment(d, a, b))
        || (cda == 0 && point_on_segment(a, c, d))
        || (cdb == 0 && point_on_segment(b, c, d))
}

fn rings_touch_or_cross(left: &[Point], right: &[Point]) -> bool {
    for (a, b) in ring_edges(left) {
        if a == b {
            continue;
        }
        for (c, d) in ring_edges(right) {
            if c == d {
                continue;
            }
            if segments_intersect(a, b, c, d) {
                return true;
            }
        }
    }
    false
}

fn placement_in_ring(point: Point, ring: &[Point]) -> RingPlacement {
    for (a, b) in ring_edges(ring) {
        if point_on_segment(point, a, b) {
            return RingPlacement::Boundary;
        }
    }
    let inside = ring_edges(ring).fold(false, |inside, (a, b)| {
        let ay = a.y as i128;
        let by = b.y as i128;
        let py = point.y as i128;
        if (ay > py) == (by > py) {
            return inside;
        }
        let ax = a.x as i128;
        let bx = b.x as i128;
        let px = point.x as i128;
        let dy = by - ay;
        let cross_right = (ax - px) * dy + (py - ay) * (bx - ax);
        let crosses = if dy > 0 {
            cross_right > 0
        } else {
            cross_right < 0
        };
        if crosses { !inside } else { inside }
    });
    if inside {
        RingPlacement::Inside
    } else {
        RingPlacement::Outside
    }
}

/// Assign each hole to the outer ring that strictly contains it.  A hole
/// must lie strictly inside exactly one outer ring and must not touch, cross
/// or nest with another hole.  Returns the hole index and a message on error.
fn assign_holes(
    polygons: &[Vec<Point>],
    holes: &[Vec<Point>],
) -> Result<Vec<ProvinceHole>, (usize, String)> {
    for (index, hole) in holes.iter().enumerate() {
        for (other_index, other) in holes.iter().enumerate().take(index) {
            if rings_touch_or_cross(hole, other) {
                return Err((
                    index,
                    format!(
                        "hole {} touches or crosses hole {}; holes must be separate and strictly inside one polygon",
                        index + 1,
                        other_index + 1
                    ),
                ));
            }
            if placement_in_ring(hole[0], other) == RingPlacement::Inside
                || placement_in_ring(other[0], hole) == RingPlacement::Inside
            {
                return Err((
                    index,
                    format!(
                        "hole {} overlaps hole {}; holes cannot be nested",
                        index + 1,
                        other_index + 1
                    ),
                ));
            }
        }
    }

    let mut assigned = Vec::with_capacity(holes.len());
    for (index, hole) in holes.iter().enumerate() {
        let mut candidates: Vec<usize> = Vec::new();
        let mut touching: Option<usize> = None;
        for (outer_index, outer) in polygons.iter().enumerate() {
            if rings_touch_or_cross(hole, outer) {
                touching.get_or_insert(outer_index);
                continue;
            }
            if hole
                .iter()
                .all(|point| placement_in_ring(*point, outer) == RingPlacement::Inside)
            {
                candidates.push(outer_index);
            }
        }
        if let Some(outer_index) = touching {
            return Err((
                index,
                format!(
                    "hole {} touches or crosses polygon {}",
                    index + 1,
                    outer_index + 1
                ),
            ));
        }
        match candidates.as_slice() {
            [outer] => assigned.push(ProvinceHole {
                outer: *outer,
                ring: hole.clone(),
            }),
            [] => {
                for (outer_index, outer) in polygons.iter().enumerate() {
                    if outer
                        .iter()
                        .all(|point| placement_in_ring(*point, hole) == RingPlacement::Inside)
                    {
                        return Err((
                            index,
                            format!(
                                "hole {} contains polygon {}; a hole must lie strictly inside one polygon",
                                index + 1,
                                outer_index + 1
                            ),
                        ));
                    }
                }
                return Err((
                    index,
                    format!("hole {} is not inside any polygon", index + 1),
                ));
            }
            _ => {
                return Err((
                    index,
                    format!("hole {} lies inside more than one polygon", index + 1),
                ));
            }
        }
    }
    Ok(assigned)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn square(key: &str, min_x: i32, min_y: i32, max_x: i32, max_y: i32) -> ProvinceDraft {
        ProvinceDraft::new(
            key,
            key,
            ProvinceKind::Land,
            vec![vec![
                Point::new(min_x, min_y),
                Point::new(max_x, min_y),
                Point::new(max_x, max_y),
                Point::new(min_x, max_y),
            ]],
        )
    }

    #[test]
    fn parses_terrain_traits_in_dominant_first_order() {
        let source = r#"
            '(map
               (name "Traits")
               (size 300 100)
               (province mountains (name "Alps") (kind land)
                 (trait mountainous) (trait valley) (trait forest)
                 (polygon 0 0 100 0 100 100 0 100))
               (province plain (name "Puszta") (kind land)
                 (trait plain)
                 (polygon 100 0 200 0 200 100 100 100))
               (province sea (name "North Sea") (kind sea)
                 (trait rough) (trait shallow) (trait tidal)
                 (polygon 200 0 300 0 300 100 200 100)))
        "#;
        let map = Map::parse(source).unwrap();
        let alps = map.province_data("mountains").unwrap();
        assert_eq!(
            alps.traits,
            vec![Trait::Mountainous, Trait::Valley, Trait::Forest]
        );
        assert_eq!(alps.primary_trait(), Some(Trait::Mountainous));
        assert!(alps.has_trait(Trait::Valley));
        assert!(!alps.has_trait(Trait::Marsh));
        assert_eq!(
            map.province_data("plain").unwrap().traits,
            vec![Trait::Plain]
        );
        let sea = map.province_data("sea").unwrap();
        assert_eq!(sea.traits, vec![Trait::Rough, Trait::Shallow, Trait::Tidal]);
        // A province with no traits of its own answers none.
        assert_eq!(Trait::parse("Mountainous"), Some(Trait::Mountainous));
        assert_eq!(Trait::parse("rough-sea"), Some(Trait::Rough));
        assert_eq!(Trait::parse("marshland"), Some(Trait::Marsh));
        assert_eq!(Trait::parse("glacier"), None);
        assert_eq!(Trait::Rough.kind(), ProvinceKind::Sea);
        assert_eq!(Trait::Marsh.kind(), ProvinceKind::Land);
        assert_eq!(Trait::ALL.len(), 20);
        for trait_ in Trait::ALL {
            assert_eq!(Trait::parse(trait_.name()), Some(trait_));
            assert_eq!(trait_.to_string(), trait_.name());
        }
    }

    #[test]
    fn rejects_bad_traits_with_the_reason() {
        let land_with_sea_trait = r#"
            '(map
               (name "Bad")
               (size 100 100)
               (province a (name "A") (kind land)
                 (trait mountainous) (trait rough)
                 (polygon 0 0 100 0 100 100 0 100)))
        "#;
        let error = Map::parse(land_with_sea_trait).unwrap_err().to_string();
        assert!(
            error.contains("province `a` is a land province but trait `rough` describes sea"),
            "{error}"
        );

        let sea_with_land_trait = r#"
            '(map
               (name "Bad")
               (size 100 100)
               (province a (name "A") (kind sea)
                 (trait marsh)
                 (polygon 0 0 100 0 100 100 0 100)))
        "#;
        let error = Map::parse(sea_with_land_trait).unwrap_err().to_string();
        assert!(
            error.contains("province `a` is a sea province but trait `marsh` describes land"),
            "{error}"
        );

        let unknown = r#"
            '(map
               (name "Bad")
               (size 100 100)
               (province a (name "A") (kind land)
                 (trait glacier)
                 (polygon 0 0 100 0 100 100 0 100)))
        "#;
        let error = Map::parse(unknown).unwrap_err().to_string();
        assert!(error.contains("unknown terrain trait `glacier`"), "{error}");

        let duplicate = r#"
            '(map
               (name "Bad")
               (size 100 100)
               (province a (name "A") (kind land)
                 (trait hilly) (trait hilly)
                 (polygon 0 0 100 0 100 100 0 100)))
        "#;
        let error = Map::parse(duplicate).unwrap_err().to_string();
        assert!(error.contains("already has the trait `hilly`"), "{error}");

        let in_era = r#"
            '(map
               (name "Bad")
               (size 100 100)
               (province a (name "A") (kind land)
                 (history (era (years 500 900) (trait marsh)))
                 (polygon 0 0 100 0 100 100 0 100)))
        "#;
        let error = Map::parse(in_era).unwrap_err().to_string();
        assert!(
            error.contains("terrain traits describe the province, not an era"),
            "{error}"
        );

        let no_name = r#"
            '(map
               (name "Bad")
               (size 100 100)
               (province a (name "A") (kind land)
                 (trait)
                 (polygon 0 0 100 0 100 100 0 100)))
        "#;
        let error = Map::parse(no_name).unwrap_err().to_string();
        assert!(error.contains("trait needs one name"), "{error}");
    }

    #[test]
    fn parses_a_two_by_two_map_and_derives_edge_neighbours() {
        let source = r#"
            ; a tiny map
            '(map
               (name "Tiny")
               (size 200 100)
               (province a (name "Alpha") (kind land)
                 (polygon 0 0 100 0 100 50 0 50))
               (province b (name "Beta") (kind land)
                 (polygon 100 0 200 0 200 50 100 50))
               (province c (name "Gamma") (kind land)
                 (polygon 0 50 100 50 100 100 0 100))
               (province d (name "Delta") (kind land)
                 (polygon 100 50 200 50 200 100 100 100)))
        "#;

        let map = Map::parse(source).unwrap();
        assert_eq!(map.len(), 4);

        let id = |key| map.id_of(key).unwrap();
        assert_eq!(
            map.province(id("a")).unwrap().neighbors,
            vec![id("b"), id("c")]
        );
        assert_eq!(
            map.province(id("b")).unwrap().neighbors,
            vec![id("a"), id("d")]
        );
        assert_eq!(map.province(id("a")).unwrap().bounds.max_x, 100);
        assert!(!map.province(id("a")).unwrap().neighbors.contains(&id("d")));
    }

    #[test]
    fn map_level_forms_may_follow_provinces() {
        let source = r#"'(map
            (province a (name "Alpha") (kind land)
              (polygon 0 0 100 0 100 100 0 100))
            (size 100 100)
            (name "Late Size")
            (language nl))"#;
        let map = Map::parse(source).unwrap();
        assert_eq!(map.name(), "Late Size");
        assert_eq!(map.primary_language(), Some("nl"));
        assert_eq!(map.len(), 1);
    }

    #[test]
    fn parses_escaped_names_comments_and_multiple_rings() {
        let source = r#"
            '(map
               #| a block comment with ; punctuation |#
               (name "The \"Amber\" Coast") ; trailing comment
               (size 100 100)
               (province isle
                 (name "Isle") (kind land)
                 (polygon 10 10 30 10 30 30 10 30)
                 (polygon 50 50 70 50 70 70 50 70))
               (province sea
                 (name "Sea") (kind sea)
                 (polygon 0 0 100 0 100 100 0 100))
               ; The island rings share no edge with the sea; link it by hand.
               (link isle sea))
        "#;

        let map = Map::parse(source).unwrap();
        assert_eq!(map.name(), "The \"Amber\" Coast");
        let isle = map.province_by_key("isle").unwrap();
        let sea = map.id_of("sea").unwrap();
        assert_eq!(isle.polygons.len(), 2);
        assert_eq!(isle.neighbors, vec![sea]);
        assert_eq!(map.province(sea).unwrap().neighbors, vec![isle.id]);
    }

    #[test]
    fn links_add_two_way_connections_and_reject_bad_targets() {
        let source = r#"'(map
            (size 100 100)
            (link a b)
            (province a (name "A") (kind land)
              (polygon 0 0 100 0 100 100 0 100))
            (province b (name "B") (kind land)
              (polygon 10 10 20 10 20 20 10 20)))"#;

        let map = Map::parse(source).unwrap();
        let a = map.id_of("a").unwrap();
        let b = map.id_of("b").unwrap();
        assert_eq!(map.province(a).unwrap().neighbors, vec![b]);
        assert_eq!(map.province(b).unwrap().neighbors, vec![a]);

        let cases: &[(&str, Option<usize>, &str)] = &[
            (
                r#"'(map
  (size 100 100)
  (link a b)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "unknown province `b`",
            ),
            (
                r#"'(map
  (size 100 100)
  (link a a)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "two different provinces",
            ),
            (
                r#"'(map
  (size 100 100)
  (link a b c)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "link needs KEY_A KEY_B",
            ),
            (
                r#"'(map
  (size 100 100)
  (link a "bad key")
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "invalid province key",
            ),
        ];

        for (source, line, expected) in cases {
            let error = Map::parse(source).unwrap_err();
            assert_eq!(error.line, *line, "for {source:?}: {error}");
            assert!(
                error.to_string().contains(expected),
                "for {source:?}: {error}"
            );
        }
    }

    #[test]
    fn rejects_bad_polygons_and_provinces_with_line_numbers() {
        let cases: &[(&str, Option<usize>, &str)] = &[
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 50 0)))"#,
                Some(6),
                "at least 3 points",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 101 0 0 50)))"#,
                Some(6),
                "outside",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 5 5 10 10)))"#,
                Some(6),
                "zero area",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 10 x 20 20)))"#,
                Some(6),
                "whole number",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)))"#,
                Some(3),
                "no polygon",
            ),
            (
                r#"'(map
  (size 100 100)
  (province "bad key"
    (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "invalid province key",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a (name "A") (kind water)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "unknown province kind",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10))
  (province a (name "Again") (kind land) (polygon 50 0 100 0 50 50)))"#,
                Some(4),
                "duplicate province key",
            ),
        ];

        for (source, line, expected) in cases {
            let error = Map::parse(source).unwrap_err();
            assert_eq!(error.line, *line, "for {source:?}: {error}");
            assert!(
                error.to_string().contains(expected),
                "for {source:?}: {error}"
            );
        }

        let error = Map::parse(
            r#"'(map
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
        )
        .unwrap_err();
        assert_eq!(error.line, None);
        assert!(error.to_string().contains("map needs a size form"));
    }

    #[test]
    fn parses_holes_and_derives_enclave_neighbours() {
        let map = Map::parse(
            r#"'(map
  (size 100 100)
  (province under (name "Under") (kind land) (polygon 0 0 100 0 100 100 0 100))
  (province around (name "Around") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 40 40 60 40 60 60 40 60))
  (province enclave (name "Enclave") (kind land) (polygon 40 40 60 40 60 60 40 60)))"#,
        )
        .unwrap();
        let around = map.province_by_key("around").unwrap();
        assert_eq!(around.holes.len(), 1);
        assert_eq!(around.holes[0].outer, 0);
        assert_eq!(around.holes[0].ring.len(), 4);
        let enclave = map.province_by_key("enclave").unwrap();
        assert!(around.neighbors.contains(&enclave.id));
        assert!(enclave.neighbors.contains(&around.id));

        // An enclave declared before the province around it shares the hole
        // edges in the same way.
        let map = Map::parse(
            r#"'(map
  (size 100 100)
  (province enclave (name "Enclave") (kind land) (polygon 40 40 60 40 60 60 40 60))
  (province around (name "Around") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 40 40 60 40 60 60 40 60)))"#,
        )
        .unwrap();
        let around = map.province_by_key("around").unwrap();
        let enclave = map.province_by_key("enclave").unwrap();
        assert!(around.neighbors.contains(&enclave.id));
        assert!(enclave.neighbors.contains(&around.id));

        // Province properties may appear in any order: a hole before its
        // polygon still belongs to that ring.
        let map = Map::parse(
            r#"'(map
  (size 100 100)
  (province around (name "Around") (kind land)
    (hole 40 40 60 40 60 60 40 60)
    (polygon 0 0 100 0 100 100 0 100))
  (province enclave (name "Enclave") (kind land) (polygon 40 40 60 40 60 60 40 60)))"#,
        )
        .unwrap();
        let around = map.province_by_key("around").unwrap();
        let enclave = map.province_by_key("enclave").unwrap();
        assert_eq!(around.holes.len(), 1);
        assert_eq!(around.holes[0].outer, 0);
        assert!(around.neighbors.contains(&enclave.id));
        assert!(enclave.neighbors.contains(&around.id));
    }

    #[test]
    fn maps_each_hole_to_its_outer_ring() {
        let map = Map::parse(
            r#"'(map
  (size 100 100)
  (province a (name "A") (kind land)
    (polygon 0 0 40 0 40 40 0 40)
    (polygon 60 0 100 0 100 40 60 40)
    (hole 70 10 90 10 90 30 70 30)
    (hole 10 10 30 10 30 30 10 30)))"#,
        )
        .unwrap();
        let a = map.province_by_key("a").unwrap();
        assert_eq!(a.holes.len(), 2);
        assert_eq!(a.holes[0].outer, 1);
        assert_eq!(a.holes[1].outer, 0);

        // Two holes in the same outer ring both belong to it.
        let map = Map::parse(
            r#"'(map
  (size 100 100)
  (province a (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 10 10 20 10 20 20 10 20)
    (hole 60 40 70 40 70 50 60 50)))"#,
        )
        .unwrap();
        let a = map.province_by_key("a").unwrap();
        assert_eq!(a.holes.len(), 2);
        assert_eq!(a.holes[0].outer, 0);
        assert_eq!(a.holes[1].outer, 0);
    }

    #[test]
    fn rejects_bad_holes_with_line_numbers() {
        let cases: &[(&str, usize, &str)] = &[
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 40 0 40 40 0 40))
  (province b
    (name "B") (kind land)
    (polygon 50 0 100 0 100 50 50 50)
    (hole 60 60 70 60 70 70 60 70)))"#,
                9,
                "hole 1 is not inside any polygon",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 40 40 60 40 60 100 40 100)))"#,
                6,
                "hole 1 touches or crosses polygon 1",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 50 0 50 50 0 50)
    (hole 50 50 70 50 70 70)))"#,
                6,
                "hole 1 touches or crosses polygon 1",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 50 0 50 50 0 50)
    (hole 40 10 80 10 80 30 40 30)))"#,
                6,
                "hole 1 touches or crosses polygon 1",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 20 20 40 20 40 40 20 40)
    (hole 30 30 50 30 50 50 30 50)))"#,
                7,
                "hole 2 touches or crosses hole 1",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 20 20 40 20 40 40 20 40)
    (hole 40 40 60 40 60 60 40 60)))"#,
                7,
                "hole 2 touches or crosses hole 1",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 20 20 80 20 80 80 20 80)
    (hole 30 30 50 30 50 50 30 50)))"#,
                7,
                "holes cannot be nested",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 40 40 60 40 60 60 40 60)
    (hole 0 0 100 0 100 100 0 100)))"#,
                6,
                "hole 1 contains polygon 1",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 40 40 60 40 60 60 40 60)))"#,
                7,
                "hole 1 lies inside more than one polygon",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 10 10 20 20 30 30)))"#,
                6,
                "hole for province `a` has zero area",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 10 10 20 20)))"#,
                6,
                "hole needs x y pairs for at least 3 points",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land)
    (polygon 0 0 100 0 100 100 0 100)
    (hole 90 90 110 90 110 110 90 110)))"#,
                6,
                "outside",
            ),
        ];

        for (source, line, expected) in cases {
            let error = Map::parse(source).unwrap_err();
            assert_eq!(error.line, Some(*line), "for {source:?}: {error}");
            assert!(
                error.to_string().contains(expected),
                "for {source:?}: {error}"
            );
        }
    }

    #[test]
    fn drafts_with_holes_validate_through_the_rust_api() {
        let outer = vec![
            Point::new(0, 0),
            Point::new(100, 0),
            Point::new(100, 100),
            Point::new(0, 100),
        ];
        let hole = vec![
            Point::new(40, 40),
            Point::new(60, 40),
            Point::new(60, 60),
            Point::new(40, 60),
        ];
        let draft = || ProvinceDraft::new("a", "A", ProvinceKind::Land, vec![outer.clone()]);

        let map =
            Map::from_provinces("Holes", 100, 100, vec![draft().with_hole(hole.clone())]).unwrap();
        let a = map.province_by_key("a").unwrap();
        assert_eq!(a.holes.len(), 1);
        assert_eq!(a.holes[0].outer, 0);

        let error = Map::from_provinces(
            "Holes",
            100,
            100,
            vec![draft().with_hole(vec![Point::new(10, 10), Point::new(20, 20)])],
        )
        .unwrap_err();
        assert!(error.to_string().contains("province `a`"));
        assert!(error.to_string().contains("needs at least 3 points"));

        let error = Map::from_provinces(
            "Holes",
            100,
            100,
            vec![draft().with_hole(vec![
                Point::new(10, 10),
                Point::new(20, 20),
                Point::new(30, 30),
            ])],
        )
        .unwrap_err();
        assert!(
            error
                .to_string()
                .contains("province `a` hole 1 has zero area")
        );

        let error = Map::from_provinces(
            "Holes",
            100,
            100,
            vec![draft().with_hole(vec![
                Point::new(90, 90),
                Point::new(110, 90),
                Point::new(110, 110),
                Point::new(90, 110),
            ])],
        )
        .unwrap_err();
        assert!(error.to_string().contains("outside"));

        let error = Map::from_provinces(
            "Holes",
            100,
            100,
            vec![draft().with_hole(vec![
                Point::new(40, 40),
                Point::new(100, 40),
                Point::new(100, 60),
                Point::new(40, 60),
            ])],
        )
        .unwrap_err();
        assert!(error.to_string().contains("province `a`"));
        assert!(
            error
                .to_string()
                .contains("hole 1 touches or crosses polygon 1")
        );

        let error = Map::from_provinces(
            "Holes",
            100,
            100,
            vec![
                draft()
                    .with_hole(vec![
                        Point::new(20, 20),
                        Point::new(80, 20),
                        Point::new(80, 80),
                        Point::new(20, 80),
                    ])
                    .with_hole(vec![
                        Point::new(30, 30),
                        Point::new(60, 30),
                        Point::new(60, 60),
                        Point::new(30, 60),
                    ]),
            ],
        )
        .unwrap_err();
        assert!(error.to_string().contains("province `a`"));
        assert!(error.to_string().contains("holes cannot be nested"));
    }

    #[test]
    fn rejects_bad_map_and_province_forms_with_line_numbers() {
        let cases: &[(&str, Option<usize>, &str)] = &[
            ("", Some(1), "map file has no data"),
            ("42", Some(1), "must contain a (map ...) form"),
            (
                "(size 100 100)",
                Some(1),
                "must start with a `(map ...)` form",
            ),
            ("'(map)", None, "map needs a size form"),
            (
                r#"'(map
  (size 100 100)
  (colour red))"#,
                Some(3),
                "unknown map form `colour`",
            ),
            (
                r#"'(map
  (name "One")
  (name "Two")
  (size 100 100))"#,
                Some(3),
                "name may appear only once",
            ),
            (
                r#"'(map
  (size 100 100)
  (size 200 200)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "size may appear only once",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A") (kind land) (water yes)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(4),
                "unknown province property `water`",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (kind land)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "needs a name form",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "needs a kind form",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name 42)
    (kind land)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(4),
                "must be a string",
            ),
            (
                r#"'(map
  (size 0 100))"#,
                Some(2),
                "must be greater than zero",
            ),
        ];

        for (source, line, expected) in cases {
            let error = Map::parse(source).unwrap_err();
            assert_eq!(error.line, *line, "for {source:?}: {error}");
            assert!(
                error.to_string().contains(expected),
                "for {source:?}: {error}"
            );
        }
    }

    #[test]
    fn validates_keys() {
        assert!(is_valid_key("noord_holland-2"));
        assert!(!is_valid_key(""));
        assert!(!is_valid_key("two words"));
        assert!(!is_valid_key("café"));
        assert!(!is_valid_key(&"a".repeat(65)));
    }

    #[test]
    fn parses_localized_map_and_province_names() {
        let source = r#"
            '(map
               (name "The Netherlands")
               (language nl)
               (size 100 100)
               (names
                 (en "The Netherlands")
                 (nl "Nederland")
                 (fy "Nederlân"))
               (province friesland
                 (name "Friesland")
                 (kind land)
                 (own-language fy)
                 (names
                   (fy "Fryslân")
                   (nl "Friesland")
                   (en "Friesland"))
                 (polygon 0 0 50 0 50 100 0 100))
               (province noord_holland
                 (name "Noord-Holland")
                 (kind land)
                 (names
                   (en "North Holland")
                   (fy "Noard-Holland"))
                 (polygon 50 0 100 0 100 100 50 100)))
        "#;

        let map = Map::parse(source).unwrap();
        assert_eq!(map.primary_language(), Some("nl"));
        assert_eq!(map.name(), "The Netherlands");
        assert_eq!(map.name_for(&Viewer::default()), "The Netherlands");
        assert_eq!(map.name_for(&Viewer::new(["nl"])), "Nederland");
        assert_eq!(map.name_for(&Viewer::new(["NL_nl"])), "Nederland");
        assert_eq!(map.name_for(&Viewer::new(["fy", "en"])), "Nederlân");
        assert_eq!(map.name_for(&Viewer::new(["de"])), "Nederland");
        assert_eq!(map.name_in("en-GB"), Some("The Netherlands"));
        assert_eq!(map.name_in("bad tag"), None);
        assert_eq!(map.names().len(), 3);
        assert_eq!(map.names()[0].language, "en");

        let friesland = map.province_by_key("friesland").unwrap();
        assert_eq!(friesland.name, "Friesland");
        assert_eq!(friesland.own_languages, vec!["fy"]);
        assert_eq!(friesland.localized_name("FY"), Some("Fryslân"));
        assert_eq!(friesland.localized_name("nl-nl"), Some("Friesland"));
        assert_eq!(friesland.endonym(), "Fryslân");
        assert_eq!(friesland.exonym("nl"), Some("Friesland"));
        assert_eq!(friesland.exonym("nl-NL"), Some("Friesland"));
        assert_eq!(friesland.exonym("fy"), None);
        assert_eq!(friesland.exonym("fy-FY"), None);
        assert_eq!(
            map.province_name_for("friesland", &Viewer::new(["de"])),
            Some("Fryslân")
        );
        assert_eq!(
            map.province_name_for("friesland", &Viewer::default()),
            Some("Friesland")
        );

        let holland = map.province_by_key("noord_holland").unwrap();
        assert!(holland.own_languages.is_empty());
        assert_eq!(map.province_endonym("noord_holland"), Some("Noord-Holland"));
        assert_eq!(
            map.province_exonym("noord_holland", "en"),
            Some("North Holland")
        );
        assert_eq!(map.province_exonym("noord_holland", "nl"), None);
        assert_eq!(
            map.province_name_in("noord_holland", "en"),
            Some("North Holland")
        );
        assert_eq!(map.province_name_in("friesland", "fy"), Some("Fryslân"));
        assert_eq!(map.province_name_in("friesland", "bad tag"), None);
        assert_eq!(map.province_name_in("missing", "en"), None);
        assert_eq!(
            map.province_languages("friesland"),
            Some(vec!["fy", "nl", "en"])
        );
        assert_eq!(
            map.province_languages("noord_holland"),
            Some(vec!["en", "fy"])
        );
        assert!(map.province_languages("friesland").unwrap().contains(&"nl"));
    }

    #[test]
    fn supports_bilingual_own_languages() {
        let source = r#"'(map
            (size 100 100)
            (province brussels
              (name "Brussels")
              (kind land)
              (own-language nl)
              (own-language fr)
              (names
                (nl "Brussels Hoofdstedelijk Gewest")
                (fr "Région de Bruxelles-Capitale")
                (en "Brussels-Capital Region"))
              (polygon 0 0 50 0 50 50 0 50)))"#;

        let map = Map::parse(source).unwrap();
        let brussels = map.province_by_key("brussels").unwrap();
        assert_eq!(brussels.own_languages, vec!["nl", "fr"]);
        assert_eq!(
            map.province_endonym("brussels"),
            Some("Brussels Hoofdstedelijk Gewest")
        );
        assert_eq!(brussels.exonym("nl"), None);
        assert_eq!(brussels.exonym("fr"), None);
        assert_eq!(brussels.exonym("en"), Some("Brussels-Capital Region"));
        assert_eq!(
            map.province_languages("brussels"),
            Some(vec!["nl", "fr", "en"])
        );
    }

    #[test]
    fn a_viewer_using_the_map_primary_language_gets_default_names() {
        let source = r#"'(map
            (name "The Low Countries")
            (language en)
            (size 100 100)
            (names (nl "De Lage Landen"))
            (province noord_holland
              (name "North Holland")
              (kind land)
              (own-language nl)
              (names (nl "Noord-Holland"))
              (polygon 0 0 100 0 100 100 0 100)))"#;

        let map = Map::parse(source).unwrap();
        assert_eq!(map.name_for(&Viewer::new(["en"])), "The Low Countries");
        assert_eq!(map.name_for(&Viewer::new(["en-US"])), "The Low Countries");
        assert_eq!(map.name_for(&Viewer::new(["nl"])), "De Lage Landen");
        assert_eq!(
            map.province_name_for("noord_holland", &Viewer::new(["en"])),
            Some("North Holland")
        );
        assert_eq!(
            map.province_name_for("noord_holland", &Viewer::new(["nl"])),
            Some("Noord-Holland")
        );
        assert_eq!(
            map.province_name_in("noord_holland", "en-GB"),
            Some("North Holland")
        );
    }

    #[test]
    fn parses_province_data_divisions_and_history() {
        let source = r#"'(map
            (name "Data")
            (year 2024)
            (size 100 100)
            (province groningen
              (name "Groningen")
              (kind land)
              (own-language nl)
              (country netherlands)
              (culture dutch)
              (religion secular)
              (inhabitants 596000)
              (property terrain coastal)
              (division
                (kind municipality)
                (local-kind gemeente)
                (name "Groningen")
                (inhabitants 241000)
                (role provincial-capital))
              (division
                (kind city)
                (name "Delfzijl")
                (inhabitants 25000)
                (names (en "Delfzijl") (nl "Delfzijl")))
              (history
                (era (years -57 475)
                  (country rome)
                  (culture latin)
                  (religion roman-pagan)
                  (inhabitants 12000)
                  (division (kind civitas) (name "Civitas Tungrorum")))
                (era (years 476 1499)
                  (country frisia)
                  (culture frisian)
                  (religion catholic)
                  (inhabitants 20000)))
              (polygon 0 0 100 0 100 100 0 100)))"#;

        let map = Map::parse(source).unwrap();
        assert_eq!(map.year(), Some(2024));

        let data = map.province_data("groningen").unwrap();
        assert_eq!(data.country.as_deref(), Some("netherlands"));
        assert_eq!(data.culture.as_deref(), Some("dutch"));
        assert_eq!(data.religion.as_deref(), Some("secular"));
        assert_eq!(data.inhabitants, Some(596_000));
        assert_eq!(data.property("terrain"), Some("coastal"));
        assert_eq!(data.property("missing"), None);
        assert_eq!(data.divisions.len(), 2);
        assert_eq!(data.divisions[0].kind, "municipality");
        assert_eq!(data.divisions[0].local_kind.as_deref(), Some("gemeente"));
        assert_eq!(data.divisions[0].name, "Groningen");
        assert_eq!(data.divisions[0].inhabitants, Some(241_000));
        assert_eq!(
            data.divisions[0].role.as_deref(),
            Some("provincial-capital")
        );
        assert_eq!(data.divisions[1].localized_name("EN"), Some("Delfzijl"));
        assert_eq!(data.divisions[1].localized_name("de"), None);

        let roman = map.province_data_at("groningen", 100).unwrap();
        assert_eq!(roman.country.as_deref(), Some("rome"));
        assert_eq!(roman.culture.as_deref(), Some("latin"));
        assert_eq!(roman.religion.as_deref(), Some("roman-pagan"));
        assert_eq!(roman.inhabitants, Some(12_000));
        assert_eq!(roman.divisions[0].kind, "civitas");

        let medieval = map.province_data_at("groningen", 1000).unwrap();
        assert_eq!(medieval.country.as_deref(), Some("frisia"));
        assert_eq!(medieval.culture.as_deref(), Some("frisian"));
        assert_eq!(medieval.religion.as_deref(), Some("catholic"));

        // Era years are inclusive; outside every era the default data applies.
        assert_eq!(
            map.province_data_at("groningen", -57)
                .unwrap()
                .culture
                .as_deref(),
            Some("latin")
        );
        assert_eq!(
            map.province_data_at("groningen", 475)
                .unwrap()
                .country
                .as_deref(),
            Some("rome")
        );
        assert_eq!(
            map.province_data_at("groningen", 476)
                .unwrap()
                .country
                .as_deref(),
            Some("frisia")
        );
        assert_eq!(
            map.province_data_at("groningen", 1499)
                .unwrap()
                .religion
                .as_deref(),
            Some("catholic")
        );
        assert_eq!(
            map.province_data_at("groningen", 1500)
                .unwrap()
                .country
                .as_deref(),
            Some("netherlands")
        );
        assert_eq!(map.province_data("missing"), None);
        assert_eq!(map.province_data_at("missing", 100), None);

        let province = map.province_by_key("groningen").unwrap();
        assert_eq!(province.era_at(100).map(|era| era.from), Some(-57));
        assert_eq!(province.era_at(1500), None);
    }

    #[test]
    fn rejects_bad_province_data_with_line_numbers() {
        let cases: &[(&str, Option<usize>, &str)] = &[
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (country netherlands)
    (country belgium)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(7),
                "already has a country form",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (culture dutch)
    (culture belgian)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(7),
                "already has a culture form",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (religion catholic)
    (religion secular)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(7),
                "already has a religion form",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (inhabitants -5)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "must be zero or greater",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (inhabitants lots)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "must be a whole number",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (country "bad key")
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "invalid country key",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (property terrain coastal)
    (property terrain hills)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(7),
                "already has a property `terrain`",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (planet earth)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "unknown province property `planet`",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (division (name "X"))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "division needs a kind form",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (division (kind city))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "division needs a name form",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (division (kind city) (name "X") (mayor "Y"))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "unknown division property `mayor`",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (division (kind city) (name "X") (local-kind ""))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "local-kind cannot be empty",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (division (kind city) (name "X") (role "bad role"))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(6),
                "invalid division role key",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (history
      (era (years 100 200) (country rome))
      (era (years 200 300) (country belgium)))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(8),
                "historical eras overlap",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (history
      (era (years 200 100) (country rome)))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(7),
                "not ordered",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (history
      (era (years soon 300) (country rome)))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(7),
                "year must be a whole number",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (history
      (era (years 1 2) (planet earth)))
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(7),
                "unknown era data form `planet`",
            ),
            (
                r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (history)
    (history)
    (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(7),
                "history may appear only once per province",
            ),
            (
                r#"'(map
  (size 100 100)
  (year 1)
  (year 2)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(4),
                "year may appear only once",
            ),
            (
                r#"'(map
  (size 100 100)
  (year soon)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
                Some(3),
                "year must be a whole number",
            ),
        ];

        for (source, line, expected) in cases {
            let error = Map::parse(source).unwrap_err();
            assert_eq!(error.line, *line, "for {source:?}: {error}");
            assert!(
                error.to_string().contains(expected),
                "for {source:?}: {error}"
            );
        }
    }

    #[test]
    fn rejects_bad_language_forms_with_line_numbers() {
        let cases: &[(&str, Option<usize>, &str)] = &[
            (
                r#"'(map
   (language "bad tag")
   (size 100 100))"#,
                Some(2),
                "invalid language tag",
            ),
            (
                r#"'(map
   (language en)
   (language nl)
   (size 100 100))"#,
                Some(3),
                "language may appear only once",
            ),
            (
                r#"'(map
   (size 100 100)
   (names (en "En")
          (EN "Again")))"#,
                Some(4),
                "already has a name for language `en`",
            ),
            (
                r#"'(map
   (size 100 100)
   (province a
     (name "A")
     (kind land)
     (names (en "One")
            (en "Two"))
     (polygon 0 0 100 0 0 100)))"#,
                Some(7),
                "already has a name for language `en`",
            ),
            (
                r#"'(map
   (size 100 100)
   (province a
     (name "A")
     (kind land)
     (own-language en)
     (own-language "EN")
     (polygon 0 0 100 0 0 100)))"#,
                Some(7),
                "already declares own-language `en`",
            ),
            (
                r#"'(map
   (size 100 100)
   (province a
     (name "A")
     (kind land)
     (own-language "bad tag")
     (polygon 0 0 100 0 0 100)))"#,
                Some(6),
                "invalid language tag",
            ),
            (
                r#"'(map
   (size 100 100)
   (province a
     (name "A")
     (kind land)
     (names (en "One" "extra"))
     (polygon 0 0 100 0 0 100)))"#,
                Some(6),
                "needs a language and a name",
            ),
            (
                r#"'(map
   (size 100 100)
   (province a
     (name "A")
     (kind land)
     (names ("bad tag" "X"))
     (polygon 0 0 100 0 0 100)))"#,
                Some(6),
                "invalid language tag",
            ),
            (
                r#"'(map
   (size 100 100)
   (province a
     (name "A")
     (kind land)
     (names (en "One"))
     (names (nl "Twee"))
     (polygon 0 0 100 0 0 100)))"#,
                Some(7),
                "names may appear only once per province",
            ),
        ];

        for (source, line, expected) in cases {
            let error = Map::parse(source).unwrap_err();
            assert_eq!(error.line, *line, "for {source:?}: {error}");
            assert!(
                error.to_string().contains(expected),
                "for {source:?}: {error}"
            );
        }
    }

    #[test]
    fn builds_localized_maps_from_drafts() {
        let draft = square("a", 0, 0, 100, 100)
            .with_own_language("FY")
            .with_own_language("nl")
            .with_name("fy", "Fryslân")
            .with_name("EN", "Friesland");
        let map = Map::from_provinces_with_names(
            "Tiny",
            100,
            100,
            Some("NL"),
            vec![LocalizedName {
                language: "EN".to_owned(),
                name: "Tiny Land".to_owned(),
            }],
            vec![draft],
        )
        .unwrap();

        assert_eq!(map.primary_language(), Some("nl"));
        let province = map.province_by_key("a").unwrap();
        assert_eq!(province.own_languages, vec!["fy", "nl"]);
        assert_eq!(province.localized_name("en"), Some("Friesland"));
        assert_eq!(map.province_endonym("a"), Some("Fryslân"));
        assert_eq!(province.exonym("en"), Some("Friesland"));
        assert_eq!(map.province_name_in("a", "en-GB"), Some("Friesland"));
        let viewer = Viewer::new(["EN-us"]);
        assert_eq!(map.province_name_for("a", &viewer), Some("Friesland"));
        assert_eq!(map.name_for(&viewer), "Tiny Land");

        let duplicate = square("a", 0, 0, 100, 100)
            .with_name("en", "One")
            .with_name("EN", "Two");
        let error = Map::from_provinces("Tiny", 100, 100, vec![duplicate]).unwrap_err();
        assert!(error.to_string().contains("more than one name"), "{error}");

        let duplicate_own = square("a", 0, 0, 100, 100)
            .with_own_language("en")
            .with_own_language("EN");
        let error = Map::from_provinces("Tiny", 100, 100, vec![duplicate_own]).unwrap_err();
        assert!(error.to_string().contains("more than once"), "{error}");

        let bad = square("a", 0, 0, 100, 100).with_own_language("bad tag");
        let error = Map::from_provinces("Tiny", 100, 100, vec![bad]).unwrap_err();
        assert!(
            error.to_string().contains("invalid language tag"),
            "{error}"
        );
    }

    #[test]
    fn viewer_canonicalises_and_deduplicates_languages() {
        let viewer = Viewer::new(["NL_nl", "en", "nl-NL", "bad tag", "EN"]);
        assert_eq!(viewer.languages(), &["nl-nl", "en"]);
        assert!(Viewer::new(std::iter::empty::<&str>()).is_empty());
        assert!(Viewer::default().is_empty());
    }

    #[test]
    fn parses_five_thousand_provinces() {
        let columns = 100;
        let rows = 50;
        let mut drafts = Vec::with_capacity(columns * rows);

        for row in 0..rows {
            for column in 0..columns {
                drafts.push(square(
                    &format!("p{row:02}_{column:02}"),
                    (column * 16) as i32,
                    (row * 16) as i32,
                    ((column + 1) * 16) as i32,
                    ((row + 1) * 16) as i32,
                ));
            }
        }

        let map =
            Map::from_provinces("Grid", (columns * 16) as u32, (rows * 16) as u32, drafts).unwrap();
        assert_eq!(map.len(), 5_000);
        // An interior cell has exactly four edge neighbours.
        let interior = map.id_of("p25_50").unwrap();
        assert_eq!(map.province(interior).unwrap().neighbors.len(), 4);
    }
}
