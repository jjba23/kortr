// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! A small built-in pixel font for the window's selected-province label.
//!
//! The window keeps no font dependency, so text is drawn from a 5x7 pixel font
//! defined here.  Letters with diacritics are composed from their base letter
//! and a mark drawn in the two rows above or below the glyph, which covers the
//! Latin names on the demo map (Chișinău, Lüneburg, Fryslân, Střední Čechy) and
//! most of Latin-1 and Latin Extended-A; the few letters the font spells with
//! two ASCII letters (Æ, Œ, ß, Ĳ) expand instead.  Scripts outside Latin have
//! no glyphs, so [`drawable`] tells callers when to fall back to another name.

use super::paint::set_pixel;
use crate::campaign::Rgb;
use crate::render::Frame;

/// Width of one glyph in font dots.
pub const GLYPH_WIDTH: i32 = 5;
/// Height of the glyph body: rows 0 to 5 plus the descender row.
pub const GLYPH_HEIGHT: i32 = 7;
/// Rows reserved above a glyph for its accent mark.
const ACCENT_ROWS: i32 = 2;
/// Height of one line of text in font dots: accents above, the glyph, accents
/// below.
pub const LINE_HEIGHT: i32 = ACCENT_ROWS + GLYPH_HEIGHT + 2;
/// Blank columns between neighbouring glyphs, in font dots.
const LETTER_GAP: i32 = 1;

/// A mark composed onto a base letter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Accent {
    Grave,
    Acute,
    Circumflex,
    Tilde,
    Macron,
    Breve,
    DotAbove,
    Diaeresis,
    Ring,
    DoubleAcute,
    Caron,
    Cedilla,
    CommaBelow,
    Ogonek,
    DotBelow,
    Stroke,
}

/// The printable ASCII glyphs, 5 columns wide and 7 rows tall: rows 0 to 5
/// are the body and row 6 holds descenders.  Each row is a 5-bit mask with
/// the leftmost column in bit 4.
const GLYPHS: [(char, [u8; 7]); 95] = [
    (
        ' ',
        [
            0b00000, 0b00000, 0b00000, 0b00000, 0b00000, 0b00000, 0b00000,
        ],
    ),
    (
        '!',
        [
            0b00100, 0b00100, 0b00100, 0b00100, 0b00100, 0b00000, 0b00100,
        ],
    ),
    (
        '"',
        [
            0b01010, 0b01010, 0b00000, 0b00000, 0b00000, 0b00000, 0b00000,
        ],
    ),
    (
        '#',
        [
            0b01010, 0b01010, 0b11111, 0b01010, 0b11111, 0b01010, 0b01010,
        ],
    ),
    (
        '$',
        [
            0b00100, 0b01111, 0b10100, 0b01110, 0b00101, 0b11110, 0b00100,
        ],
    ),
    (
        '%',
        [
            0b11001, 0b11010, 0b00010, 0b00100, 0b01000, 0b01011, 0b10011,
        ],
    ),
    (
        '&',
        [
            0b01100, 0b10010, 0b10100, 0b01000, 0b10101, 0b10010, 0b01101,
        ],
    ),
    (
        '\'',
        [
            0b00100, 0b00100, 0b00000, 0b00000, 0b00000, 0b00000, 0b00000,
        ],
    ),
    (
        '(',
        [
            0b00010, 0b00100, 0b01000, 0b01000, 0b01000, 0b00100, 0b00010,
        ],
    ),
    (
        ')',
        [
            0b01000, 0b00100, 0b00010, 0b00010, 0b00010, 0b00100, 0b01000,
        ],
    ),
    (
        '*',
        [
            0b00000, 0b00100, 0b10101, 0b01110, 0b10101, 0b00100, 0b00000,
        ],
    ),
    (
        '+',
        [
            0b00000, 0b00100, 0b00100, 0b11111, 0b00100, 0b00100, 0b00000,
        ],
    ),
    (
        ',',
        [
            0b00000, 0b00000, 0b00000, 0b00000, 0b00000, 0b00100, 0b01000,
        ],
    ),
    (
        '-',
        [
            0b00000, 0b00000, 0b00000, 0b11111, 0b00000, 0b00000, 0b00000,
        ],
    ),
    (
        '.',
        [
            0b00000, 0b00000, 0b00000, 0b00000, 0b00000, 0b00100, 0b00100,
        ],
    ),
    (
        '/',
        [
            0b00001, 0b00001, 0b00010, 0b00100, 0b01000, 0b10000, 0b10000,
        ],
    ),
    (
        '0',
        [
            0b01110, 0b10001, 0b10011, 0b10101, 0b11001, 0b10001, 0b01110,
        ],
    ),
    (
        '1',
        [
            0b00100, 0b01100, 0b00100, 0b00100, 0b00100, 0b00100, 0b01110,
        ],
    ),
    (
        '2',
        [
            0b01110, 0b10001, 0b00001, 0b00010, 0b00100, 0b01000, 0b11111,
        ],
    ),
    (
        '3',
        [
            0b01110, 0b10001, 0b00001, 0b00110, 0b00001, 0b10001, 0b01110,
        ],
    ),
    (
        '4',
        [
            0b00010, 0b00110, 0b01010, 0b10010, 0b11111, 0b00010, 0b00010,
        ],
    ),
    (
        '5',
        [
            0b11111, 0b10000, 0b11110, 0b00001, 0b00001, 0b10001, 0b01110,
        ],
    ),
    (
        '6',
        [
            0b00110, 0b01000, 0b10000, 0b11110, 0b10001, 0b10001, 0b01110,
        ],
    ),
    (
        '7',
        [
            0b11111, 0b00001, 0b00010, 0b00100, 0b01000, 0b01000, 0b01000,
        ],
    ),
    (
        '8',
        [
            0b01110, 0b10001, 0b10001, 0b01110, 0b10001, 0b10001, 0b01110,
        ],
    ),
    (
        '9',
        [
            0b01110, 0b10001, 0b10001, 0b01111, 0b00001, 0b00010, 0b01100,
        ],
    ),
    (
        ':',
        [
            0b00000, 0b00100, 0b00100, 0b00000, 0b00100, 0b00100, 0b00000,
        ],
    ),
    (
        ';',
        [
            0b00000, 0b00100, 0b00100, 0b00000, 0b00100, 0b00100, 0b01000,
        ],
    ),
    (
        '<',
        [
            0b00010, 0b00100, 0b01000, 0b10000, 0b01000, 0b00100, 0b00010,
        ],
    ),
    (
        '=',
        [
            0b00000, 0b00000, 0b11111, 0b00000, 0b11111, 0b00000, 0b00000,
        ],
    ),
    (
        '>',
        [
            0b01000, 0b00100, 0b00010, 0b00001, 0b00010, 0b00100, 0b01000,
        ],
    ),
    (
        '?',
        [
            0b01110, 0b10001, 0b00001, 0b00010, 0b00100, 0b00000, 0b00100,
        ],
    ),
    (
        '@',
        [
            0b01110, 0b10001, 0b10111, 0b10101, 0b10111, 0b10000, 0b01110,
        ],
    ),
    (
        'A',
        [
            0b00100, 0b01010, 0b10001, 0b10001, 0b11111, 0b10001, 0b10001,
        ],
    ),
    (
        'B',
        [
            0b11110, 0b10001, 0b10001, 0b11110, 0b10001, 0b10001, 0b11110,
        ],
    ),
    (
        'C',
        [
            0b01110, 0b10001, 0b10000, 0b10000, 0b10000, 0b10001, 0b01110,
        ],
    ),
    (
        'D',
        [
            0b11110, 0b10001, 0b10001, 0b10001, 0b10001, 0b10001, 0b11110,
        ],
    ),
    (
        'E',
        [
            0b11111, 0b10000, 0b10000, 0b11110, 0b10000, 0b10000, 0b11111,
        ],
    ),
    (
        'F',
        [
            0b11111, 0b10000, 0b10000, 0b11110, 0b10000, 0b10000, 0b10000,
        ],
    ),
    (
        'G',
        [
            0b01110, 0b10001, 0b10000, 0b10111, 0b10001, 0b10001, 0b01110,
        ],
    ),
    (
        'H',
        [
            0b10001, 0b10001, 0b10001, 0b11111, 0b10001, 0b10001, 0b10001,
        ],
    ),
    (
        'I',
        [
            0b01110, 0b00100, 0b00100, 0b00100, 0b00100, 0b00100, 0b01110,
        ],
    ),
    (
        'J',
        [
            0b00111, 0b00010, 0b00010, 0b00010, 0b00010, 0b10010, 0b01100,
        ],
    ),
    (
        'K',
        [
            0b10001, 0b10010, 0b10100, 0b11000, 0b10100, 0b10010, 0b10001,
        ],
    ),
    (
        'L',
        [
            0b10000, 0b10000, 0b10000, 0b10000, 0b10000, 0b10000, 0b11111,
        ],
    ),
    (
        'M',
        [
            0b10001, 0b11011, 0b10101, 0b10101, 0b10001, 0b10001, 0b10001,
        ],
    ),
    (
        'N',
        [
            0b10001, 0b11001, 0b10101, 0b10011, 0b10001, 0b10001, 0b10001,
        ],
    ),
    (
        'O',
        [
            0b01110, 0b10001, 0b10001, 0b10001, 0b10001, 0b10001, 0b01110,
        ],
    ),
    (
        'P',
        [
            0b11110, 0b10001, 0b10001, 0b11110, 0b10000, 0b10000, 0b10000,
        ],
    ),
    (
        'Q',
        [
            0b01110, 0b10001, 0b10001, 0b10001, 0b10101, 0b10010, 0b01101,
        ],
    ),
    (
        'R',
        [
            0b11110, 0b10001, 0b10001, 0b11110, 0b10100, 0b10010, 0b10001,
        ],
    ),
    (
        'S',
        [
            0b01111, 0b10000, 0b10000, 0b01110, 0b00001, 0b00001, 0b11110,
        ],
    ),
    (
        'T',
        [
            0b11111, 0b00100, 0b00100, 0b00100, 0b00100, 0b00100, 0b00100,
        ],
    ),
    (
        'U',
        [
            0b10001, 0b10001, 0b10001, 0b10001, 0b10001, 0b10001, 0b01110,
        ],
    ),
    (
        'V',
        [
            0b10001, 0b10001, 0b10001, 0b10001, 0b10001, 0b01010, 0b00100,
        ],
    ),
    (
        'W',
        [
            0b10001, 0b10001, 0b10001, 0b10101, 0b10101, 0b11011, 0b10001,
        ],
    ),
    (
        'X',
        [
            0b10001, 0b10001, 0b01010, 0b00100, 0b01010, 0b10001, 0b10001,
        ],
    ),
    (
        'Y',
        [
            0b10001, 0b10001, 0b01010, 0b00100, 0b00100, 0b00100, 0b00100,
        ],
    ),
    (
        'Z',
        [
            0b11111, 0b00001, 0b00010, 0b00100, 0b01000, 0b10000, 0b11111,
        ],
    ),
    (
        '[',
        [
            0b01110, 0b01000, 0b01000, 0b01000, 0b01000, 0b01000, 0b01110,
        ],
    ),
    (
        '\\',
        [
            0b10000, 0b10000, 0b01000, 0b00100, 0b00010, 0b00001, 0b00001,
        ],
    ),
    (
        ']',
        [
            0b01110, 0b00010, 0b00010, 0b00010, 0b00010, 0b00010, 0b01110,
        ],
    ),
    (
        '^',
        [
            0b00100, 0b01010, 0b10001, 0b00000, 0b00000, 0b00000, 0b00000,
        ],
    ),
    (
        '_',
        [
            0b00000, 0b00000, 0b00000, 0b00000, 0b00000, 0b00000, 0b11111,
        ],
    ),
    (
        '`',
        [
            0b01000, 0b00100, 0b00000, 0b00000, 0b00000, 0b00000, 0b00000,
        ],
    ),
    (
        'a',
        [
            0b00000, 0b00000, 0b01110, 0b00001, 0b01111, 0b10001, 0b01111,
        ],
    ),
    (
        'b',
        [
            0b10000, 0b10000, 0b11110, 0b10001, 0b10001, 0b10001, 0b11110,
        ],
    ),
    (
        'c',
        [
            0b00000, 0b00000, 0b01110, 0b10000, 0b10000, 0b10000, 0b01110,
        ],
    ),
    (
        'd',
        [
            0b00001, 0b00001, 0b01111, 0b10001, 0b10001, 0b10001, 0b01111,
        ],
    ),
    (
        'e',
        [
            0b00000, 0b00000, 0b01110, 0b10001, 0b11111, 0b10000, 0b01110,
        ],
    ),
    (
        'f',
        [
            0b00110, 0b01000, 0b11100, 0b01000, 0b01000, 0b01000, 0b01000,
        ],
    ),
    (
        'g',
        [
            0b00000, 0b00000, 0b01111, 0b10001, 0b10001, 0b01111, 0b00001,
        ],
    ),
    (
        'h',
        [
            0b10000, 0b10000, 0b10110, 0b11001, 0b10001, 0b10001, 0b10001,
        ],
    ),
    (
        'i',
        [
            0b00100, 0b00000, 0b01100, 0b00100, 0b00100, 0b00100, 0b01110,
        ],
    ),
    (
        'j',
        [
            0b00010, 0b00000, 0b00010, 0b00010, 0b00010, 0b00010, 0b11100,
        ],
    ),
    (
        'k',
        [
            0b10000, 0b10000, 0b10010, 0b10100, 0b11000, 0b10100, 0b10010,
        ],
    ),
    (
        'l',
        [
            0b01100, 0b00100, 0b00100, 0b00100, 0b00100, 0b00100, 0b01110,
        ],
    ),
    (
        'm',
        [
            0b00000, 0b00000, 0b11010, 0b10101, 0b10101, 0b10101, 0b10101,
        ],
    ),
    (
        'n',
        [
            0b00000, 0b00000, 0b11110, 0b10001, 0b10001, 0b10001, 0b10001,
        ],
    ),
    (
        'o',
        [
            0b00000, 0b00000, 0b01110, 0b10001, 0b10001, 0b10001, 0b01110,
        ],
    ),
    (
        'p',
        [
            0b00000, 0b00000, 0b11110, 0b10001, 0b10001, 0b11110, 0b10000,
        ],
    ),
    (
        'q',
        [
            0b00000, 0b00000, 0b01111, 0b10001, 0b10001, 0b01111, 0b00001,
        ],
    ),
    (
        'r',
        [
            0b00000, 0b00000, 0b10110, 0b11001, 0b10000, 0b10000, 0b10000,
        ],
    ),
    (
        's',
        [
            0b00000, 0b00000, 0b01111, 0b10000, 0b01110, 0b00001, 0b11110,
        ],
    ),
    (
        't',
        [
            0b01000, 0b01000, 0b11100, 0b01000, 0b01000, 0b01000, 0b00110,
        ],
    ),
    (
        'u',
        [
            0b00000, 0b00000, 0b10001, 0b10001, 0b10001, 0b10001, 0b01111,
        ],
    ),
    (
        'v',
        [
            0b00000, 0b00000, 0b10001, 0b10001, 0b10001, 0b01010, 0b00100,
        ],
    ),
    (
        'w',
        [
            0b00000, 0b00000, 0b10001, 0b10001, 0b10101, 0b10101, 0b01010,
        ],
    ),
    (
        'x',
        [
            0b00000, 0b00000, 0b10001, 0b01010, 0b00100, 0b01010, 0b10001,
        ],
    ),
    (
        'y',
        [
            0b00000, 0b00000, 0b10001, 0b10001, 0b10001, 0b01111, 0b00001,
        ],
    ),
    (
        'z',
        [
            0b00000, 0b00000, 0b11111, 0b00010, 0b00100, 0b01000, 0b11111,
        ],
    ),
    (
        '{',
        [
            0b00011, 0b00100, 0b00100, 0b01000, 0b00100, 0b00100, 0b00011,
        ],
    ),
    (
        '|',
        [
            0b00100, 0b00100, 0b00100, 0b00100, 0b00100, 0b00100, 0b00100,
        ],
    ),
    (
        '}',
        [
            0b11000, 0b00100, 0b00100, 0b00010, 0b00100, 0b00100, 0b11000,
        ],
    ),
    (
        '~',
        [
            0b00000, 0b00000, 0b01101, 0b10010, 0b00000, 0b00000, 0b00000,
        ],
    ),
];

/// Marks drawn in the two rows above a glyph.
const ABOVE_ACCENTS: [(Accent, [u8; 2]); 11] = [
    (Accent::Acute, [0b00011, 0b00100]),
    (Accent::Grave, [0b11000, 0b00100]),
    (Accent::Circumflex, [0b00100, 0b01010]),
    (Accent::Diaeresis, [0b01010, 0b00000]),
    (Accent::Tilde, [0b01101, 0b10010]),
    (Accent::Caron, [0b01010, 0b00100]),
    (Accent::Ring, [0b01110, 0b01010]),
    (Accent::Macron, [0b11111, 0b00000]),
    (Accent::Breve, [0b10001, 0b01110]),
    (Accent::DotAbove, [0b00000, 0b00100]),
    (Accent::DoubleAcute, [0b01010, 0b10100]),
];

/// Marks drawn in the two rows below a glyph.
const BELOW_ACCENTS: [(Accent, [u8; 2]); 4] = [
    (Accent::Cedilla, [0b00100, 0b01100]),
    (Accent::CommaBelow, [0b00100, 0b01000]),
    (Accent::Ogonek, [0b00010, 0b00110]),
    (Accent::DotBelow, [0b00100, 0b00000]),
];

/// Letters with diacritics, as their base letter and the mark to draw.
const ACCENTED: [(char, char, Accent); 175] = [
    ('À', 'A', Accent::Grave),
    ('Á', 'A', Accent::Acute),
    ('Â', 'A', Accent::Circumflex),
    ('Ã', 'A', Accent::Tilde),
    ('Ä', 'A', Accent::Diaeresis),
    ('Å', 'A', Accent::Ring),
    ('Ç', 'C', Accent::Cedilla),
    ('È', 'E', Accent::Grave),
    ('É', 'E', Accent::Acute),
    ('Ê', 'E', Accent::Circumflex),
    ('Ë', 'E', Accent::Diaeresis),
    ('Ì', 'I', Accent::Grave),
    ('Í', 'I', Accent::Acute),
    ('Î', 'I', Accent::Circumflex),
    ('Ï', 'I', Accent::Diaeresis),
    ('Ñ', 'N', Accent::Tilde),
    ('Ò', 'O', Accent::Grave),
    ('Ó', 'O', Accent::Acute),
    ('Ô', 'O', Accent::Circumflex),
    ('Õ', 'O', Accent::Tilde),
    ('Ö', 'O', Accent::Diaeresis),
    ('Ø', 'O', Accent::Stroke),
    ('Ù', 'U', Accent::Grave),
    ('Ú', 'U', Accent::Acute),
    ('Û', 'U', Accent::Circumflex),
    ('Ü', 'U', Accent::Diaeresis),
    ('Ý', 'Y', Accent::Acute),
    ('à', 'a', Accent::Grave),
    ('á', 'a', Accent::Acute),
    ('â', 'a', Accent::Circumflex),
    ('ã', 'a', Accent::Tilde),
    ('ä', 'a', Accent::Diaeresis),
    ('å', 'a', Accent::Ring),
    ('ç', 'c', Accent::Cedilla),
    ('è', 'e', Accent::Grave),
    ('é', 'e', Accent::Acute),
    ('ê', 'e', Accent::Circumflex),
    ('ë', 'e', Accent::Diaeresis),
    ('ì', 'i', Accent::Grave),
    ('í', 'i', Accent::Acute),
    ('î', 'i', Accent::Circumflex),
    ('ï', 'i', Accent::Diaeresis),
    ('ñ', 'n', Accent::Tilde),
    ('ò', 'o', Accent::Grave),
    ('ó', 'o', Accent::Acute),
    ('ô', 'o', Accent::Circumflex),
    ('õ', 'o', Accent::Tilde),
    ('ö', 'o', Accent::Diaeresis),
    ('ø', 'o', Accent::Stroke),
    ('ù', 'u', Accent::Grave),
    ('ú', 'u', Accent::Acute),
    ('û', 'u', Accent::Circumflex),
    ('ü', 'u', Accent::Diaeresis),
    ('ý', 'y', Accent::Acute),
    ('ÿ', 'y', Accent::Diaeresis),
    ('Ā', 'A', Accent::Macron),
    ('ā', 'a', Accent::Macron),
    ('Ă', 'A', Accent::Breve),
    ('ă', 'a', Accent::Breve),
    ('Ą', 'A', Accent::Ogonek),
    ('ą', 'a', Accent::Ogonek),
    ('Ć', 'C', Accent::Acute),
    ('ć', 'c', Accent::Acute),
    ('Ĉ', 'C', Accent::Circumflex),
    ('ĉ', 'c', Accent::Circumflex),
    ('Ċ', 'C', Accent::DotAbove),
    ('ċ', 'c', Accent::DotAbove),
    ('Č', 'C', Accent::Caron),
    ('č', 'c', Accent::Caron),
    ('Ď', 'D', Accent::Caron),
    ('ď', 'd', Accent::Caron),
    ('Đ', 'D', Accent::Stroke),
    ('đ', 'd', Accent::Stroke),
    ('Ē', 'E', Accent::Macron),
    ('ē', 'e', Accent::Macron),
    ('Ĕ', 'E', Accent::Breve),
    ('ĕ', 'e', Accent::Breve),
    ('Ė', 'E', Accent::DotAbove),
    ('ė', 'e', Accent::DotAbove),
    ('Ę', 'E', Accent::Ogonek),
    ('ę', 'e', Accent::Ogonek),
    ('Ě', 'E', Accent::Caron),
    ('ě', 'e', Accent::Caron),
    ('Ĝ', 'G', Accent::Circumflex),
    ('ĝ', 'g', Accent::Circumflex),
    ('Ğ', 'G', Accent::Breve),
    ('ğ', 'g', Accent::Breve),
    ('Ġ', 'G', Accent::DotAbove),
    ('ġ', 'g', Accent::DotAbove),
    ('Ģ', 'G', Accent::Cedilla),
    ('ģ', 'g', Accent::Cedilla),
    ('Ĥ', 'H', Accent::Circumflex),
    ('ĥ', 'h', Accent::Circumflex),
    ('Ħ', 'H', Accent::Stroke),
    ('ħ', 'h', Accent::Stroke),
    ('Ĩ', 'I', Accent::Tilde),
    ('ĩ', 'i', Accent::Tilde),
    ('Ī', 'I', Accent::Macron),
    ('ī', 'i', Accent::Macron),
    ('Ĭ', 'I', Accent::Breve),
    ('ĭ', 'i', Accent::Breve),
    ('Į', 'I', Accent::Ogonek),
    ('į', 'i', Accent::Ogonek),
    ('İ', 'I', Accent::DotAbove),
    ('Ĵ', 'J', Accent::Circumflex),
    ('ĵ', 'j', Accent::Circumflex),
    ('Ķ', 'K', Accent::Cedilla),
    ('ķ', 'k', Accent::Cedilla),
    ('Ĺ', 'L', Accent::Acute),
    ('ĺ', 'l', Accent::Acute),
    ('Ļ', 'L', Accent::Cedilla),
    ('ļ', 'l', Accent::Cedilla),
    ('Ľ', 'L', Accent::Caron),
    ('ľ', 'l', Accent::Caron),
    ('Ł', 'L', Accent::Stroke),
    ('ł', 'l', Accent::Stroke),
    ('Ń', 'N', Accent::Acute),
    ('ń', 'n', Accent::Acute),
    ('Ņ', 'N', Accent::Cedilla),
    ('ņ', 'n', Accent::Cedilla),
    ('Ň', 'N', Accent::Caron),
    ('ň', 'n', Accent::Caron),
    ('Ō', 'O', Accent::Macron),
    ('ō', 'o', Accent::Macron),
    ('Ŏ', 'O', Accent::Breve),
    ('ŏ', 'o', Accent::Breve),
    ('Ő', 'O', Accent::DoubleAcute),
    ('ő', 'o', Accent::DoubleAcute),
    ('Ŕ', 'R', Accent::Acute),
    ('ŕ', 'r', Accent::Acute),
    ('Ŗ', 'R', Accent::Cedilla),
    ('ŗ', 'r', Accent::Cedilla),
    ('Ř', 'R', Accent::Caron),
    ('ř', 'r', Accent::Caron),
    ('Ś', 'S', Accent::Acute),
    ('ś', 's', Accent::Acute),
    ('Ŝ', 'S', Accent::Circumflex),
    ('ŝ', 's', Accent::Circumflex),
    ('Ş', 'S', Accent::Cedilla),
    ('ş', 's', Accent::Cedilla),
    ('Š', 'S', Accent::Caron),
    ('š', 's', Accent::Caron),
    ('Ţ', 'T', Accent::Cedilla),
    ('ţ', 't', Accent::Cedilla),
    ('Ť', 'T', Accent::Caron),
    ('ť', 't', Accent::Caron),
    ('Ŧ', 'T', Accent::Stroke),
    ('ŧ', 't', Accent::Stroke),
    ('Ũ', 'U', Accent::Tilde),
    ('ũ', 'u', Accent::Tilde),
    ('Ū', 'U', Accent::Macron),
    ('ū', 'u', Accent::Macron),
    ('Ŭ', 'U', Accent::Breve),
    ('ŭ', 'u', Accent::Breve),
    ('Ů', 'U', Accent::Ring),
    ('ů', 'u', Accent::Ring),
    ('Ű', 'U', Accent::DoubleAcute),
    ('ű', 'u', Accent::DoubleAcute),
    ('Ų', 'U', Accent::Ogonek),
    ('ų', 'u', Accent::Ogonek),
    ('Ŵ', 'W', Accent::Circumflex),
    ('ŵ', 'w', Accent::Circumflex),
    ('Ŷ', 'Y', Accent::Circumflex),
    ('ŷ', 'y', Accent::Circumflex),
    ('Ÿ', 'Y', Accent::Diaeresis),
    ('Ź', 'Z', Accent::Acute),
    ('ź', 'z', Accent::Acute),
    ('Ż', 'Z', Accent::DotAbove),
    ('ż', 'z', Accent::DotAbove),
    ('Ž', 'Z', Accent::Caron),
    ('ž', 'z', Accent::Caron),
    ('Ș', 'S', Accent::CommaBelow),
    ('ș', 's', Accent::CommaBelow),
    ('Ț', 'T', Accent::CommaBelow),
    ('ț', 't', Accent::CommaBelow),
];

/// Letters the font spells with two ASCII letters.
const LIGATURES: [(char, &str); 7] = [
    ('Æ', "AE"),
    ('ß', "ss"),
    ('æ', "ae"),
    ('Ĳ', "IJ"),
    ('ĳ', "ij"),
    ('Œ', "OE"),
    ('œ', "oe"),
];
/// One glyph to draw: a base letter and the mark composed on it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Cell {
    base: char,
    accent: Option<Accent>,
}

fn glyph(base: char) -> Option<[u8; 7]> {
    GLYPHS
        .binary_search_by_key(&base, |(candidate, _)| *candidate)
        .ok()
        .map(|index| GLYPHS[index].1)
}

fn accented(letter: char) -> Option<(char, Accent)> {
    ACCENTED
        .binary_search_by_key(&letter, |(candidate, _, _)| *candidate)
        .ok()
        .map(|index| {
            let (_, base, accent) = ACCENTED[index];
            (base, accent)
        })
}

fn ligature(letter: char) -> Option<&'static str> {
    LIGATURES
        .binary_search_by_key(&letter, |(candidate, _)| *candidate)
        .ok()
        .map(|index| LIGATURES[index].1)
}

fn glyph_row(row: i32, mask: u8) -> impl Iterator<Item = i32> {
    (0..GLYPH_WIDTH)
        .filter(move |column| mask & (1 << (GLYPH_WIDTH - 1 - column)) != 0)
        .inspect(move |_| {
            let _ = row;
        })
}

fn accent_rows(accent: Accent, above: bool) -> Option<[u8; 2]> {
    let table: &[(Accent, [u8; 2])] = if above {
        &ABOVE_ACCENTS
    } else {
        &BELOW_ACCENTS
    };
    table
        .iter()
        .find_map(|(candidate, rows)| (*candidate == accent).then_some(*rows))
}

fn cells(text: &str) -> Vec<Cell> {
    let mut out = Vec::new();
    for letter in text.chars() {
        if let Some(expanded) = ligature(letter) {
            for base in expanded.chars() {
                out.push(Cell { base, accent: None });
            }
        } else if let Some((base, accent)) = accented(letter) {
            out.push(Cell {
                base,
                accent: Some(accent),
            });
        } else if glyph(letter).is_some() {
            out.push(Cell {
                base: letter,
                accent: None,
            });
        }
    }
    out
}

/// Whether every character of `text` can be drawn: printable ASCII, a letter
/// with a composed accent, or a letter the font spells with ASCII letters.
pub fn drawable(text: &str) -> bool {
    !text.is_empty()
        && text.chars().all(|letter| {
            glyph(letter).is_some() || accented(letter).is_some() || ligature(letter).is_some()
        })
}

/// The width of `text` in pixels when drawn at `scale` dots per font pixel.
pub fn text_width(text: &str, scale: i32) -> i32 {
    let count = cells(text).len() as i32;
    if count == 0 {
        return 0;
    }
    (count * (GLYPH_WIDTH + LETTER_GAP) - LETTER_GAP) * scale
}

/// The height of one line of text in pixels at `scale`.
pub fn line_height(scale: i32) -> i32 {
    LINE_HEIGHT * scale
}

/// Draw `text` with its top-left corner at `(x, y)`, `scale` pixels per font
/// dot, blending `color` into `frame` at `alpha`.
pub fn draw_text(
    frame: &mut Frame,
    x: i32,
    y: i32,
    text: &str,
    scale: i32,
    color: Rgb,
    alpha: f32,
) {
    let scale = scale.max(1);
    for (index, cell) in cells(text).iter().enumerate() {
        let origin_x = x + index as i32 * (GLYPH_WIDTH + LETTER_GAP) * scale;
        let origin_y = y + ACCENT_ROWS * scale;
        if let Some(mask_rows) = glyph(cell.base) {
            for (row, mask) in mask_rows.iter().enumerate() {
                for column in glyph_row(row as i32, *mask) {
                    fill_dot(
                        frame,
                        origin_x + column * scale,
                        origin_y + row as i32 * scale,
                        scale,
                        color,
                        alpha,
                    );
                }
            }
        }
        if let Some(accent) = cell.accent {
            if let Some(rows) = accent_rows(accent, true) {
                for (row, mask) in rows.iter().enumerate() {
                    for column in glyph_row(row as i32, *mask) {
                        fill_dot(
                            frame,
                            origin_x + column * scale,
                            y + row as i32 * scale,
                            scale,
                            color,
                            alpha,
                        );
                    }
                }
            }
            if let Some(rows) = accent_rows(accent, false) {
                for (row, mask) in rows.iter().enumerate() {
                    for column in glyph_row(row as i32, *mask) {
                        fill_dot(
                            frame,
                            origin_x + column * scale,
                            origin_y + (GLYPH_HEIGHT + row as i32) * scale,
                            scale,
                            color,
                            alpha,
                        );
                    }
                }
            }
            if accent == Accent::Stroke {
                for step in 0..GLYPH_HEIGHT * 2 {
                    let column = (GLYPH_WIDTH * 2 - 1 - step).clamp(0, GLYPH_WIDTH * 2 - 1) / 2;
                    let row = (GLYPH_HEIGHT * 2 - 1 - step).clamp(0, GLYPH_HEIGHT * 2 - 1) / 2;
                    fill_dot(
                        frame,
                        origin_x + column * scale,
                        origin_y + row * scale,
                        scale,
                        color,
                        alpha,
                    );
                }
            }
        }
    }
}

fn fill_dot(frame: &mut Frame, x: i32, y: i32, scale: i32, color: Rgb, alpha: f32) {
    for dy in 0..scale {
        for dx in 0..scale {
            set_pixel(frame, x + dx, y + dy, color, alpha);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_printable_ascii_glyph_has_pixels() {
        for code in 0x21u32..=0x7E {
            let letter = char::from_u32(code).unwrap();
            let rows = glyph(letter).unwrap_or_else(|| panic!("missing glyph for {letter:?}"));
            assert!(
                rows.iter().any(|row| *row != 0),
                "glyph for {letter:?} is blank"
            );
            assert!(
                rows.iter().all(|row| *row < (1 << GLYPH_WIDTH)),
                "glyph for {letter:?} has a bit outside five columns"
            );
        }
        assert_eq!(glyph(' '), Some([0u8; 7]));
        assert_eq!(glyph('\u{f6}'), None);
    }

    #[test]
    fn accents_compose_and_other_scripts_do_not() {
        assert!(drawable("North Holland"));
        assert!(drawable("Chișinău Lüneburg Fryslân"));
        assert!(drawable("Střední Čechy Łódź"));
        assert!(drawable("Ærøskøbing Straße"));
        assert!(!drawable("Київ"));
        assert!(!drawable("Αθήνα"));
        assert!(!drawable(""));
        assert_eq!(accented('ș'), Some(('s', Accent::CommaBelow)));
        assert_eq!(accented('Ł'), Some(('L', Accent::Stroke)));
        assert_eq!(accented('ř'), Some(('r', Accent::Caron)));
        assert_eq!(ligature('ß'), Some("ss"));
        // Letters the font spells with two cells take two cells of width.
        assert_eq!(text_width("ß", 1), text_width("ss", 1));
        assert_eq!(text_width("ab", 1), GLYPH_WIDTH * 2 + LETTER_GAP);
    }

    #[test]
    fn drawing_paints_ink_and_accents_above_the_body() {
        let mut frame = Frame::solid(64, 32, Rgb::new(0, 0, 0));
        let ink = Rgb::new(200, 210, 220);
        draw_text(&mut frame, 4, 4, "e", 1, ink, 1.0);
        assert_eq!(frame.pixel(4, 4), Some(Rgb::new(0, 0, 0)));
        assert!(frame.pixels().contains(&ink));
        let mut plain = Frame::solid(64, 32, Rgb::new(0, 0, 0));
        draw_text(&mut plain, 4, 4, "e", 1, ink, 1.0);
        let mut acute = Frame::solid(64, 32, Rgb::new(0, 0, 0));
        draw_text(&mut acute, 4, 4, "é", 1, ink, 1.0);
        let count = |frame: &Frame| frame.pixels().iter().filter(|pixel| **pixel == ink).count();
        assert!(
            count(&acute) > count(&plain),
            "the acute accent should add pixels above the glyph"
        );
        // The accent sits in the rows above the body.
        assert!(
            acute
                .pixels()
                .iter()
                .zip(plain.pixels())
                .any(|(with, without)| with != without)
        );
    }
}
