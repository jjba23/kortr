// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! A small, deterministic Scheme/Lisp data reader for `map.scm`.
//!
//! `map.scm` is a pure Scheme datum, conventionally a quoted form:
//!
//! ```scheme
//! '(map
//!    (name "A Tiny Coast")
//!    (size 100 100)
//!    (province a (name "Alpha") (kind land)
//!      (polygon 0 0  100 0  100 100  0 100)))
//! ```
//!
//! This reader understands the data subset: lists, symbols, strings,
//! integers, a leading `'` quote, `;` line comments, nested `#| ... |#`
//! block comments and `#;` datum comments.  It does not evaluate code and
//! never calls Guile, so a map is data: reading is deterministic, fast and
//! independent of the Scheme runtime.  Every datum carries its 1-based line
//! number so map errors can point at the offending form.

use std::fmt;

/// The data a Scheme/Lisp datum can hold in a map file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SexpKind {
    Symbol(String),
    String(String),
    Integer(i64),
    List(Vec<Sexp>),
}

/// One datum and the 1-based line it starts on.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Sexp {
    pub line: usize,
    pub kind: SexpKind,
}

impl Sexp {
    /// The symbol text when this datum is a symbol.
    #[cfg(test)]
    pub fn symbol(&self) -> Option<&str> {
        match &self.kind {
            SexpKind::Symbol(text) => Some(text),
            _ => None,
        }
    }

    /// The text of a symbol or a string.  Keys, kinds and language tags may
    /// be written either way; display names must be strings.
    pub fn text(&self) -> Option<&str> {
        match &self.kind {
            SexpKind::Symbol(text) | SexpKind::String(text) => Some(text),
            _ => None,
        }
    }

    /// The contents when this datum is a string.
    pub fn string(&self) -> Option<&str> {
        match &self.kind {
            SexpKind::String(text) => Some(text),
            _ => None,
        }
    }

    /// The value when this datum is an integer.
    pub fn integer(&self) -> Option<i64> {
        match &self.kind {
            SexpKind::Integer(value) => Some(*value),
            _ => None,
        }
    }

    /// The elements when this datum is a list.
    pub fn list(&self) -> Option<&[Sexp]> {
        match &self.kind {
            SexpKind::List(items) => Some(items),
            _ => None,
        }
    }

    /// A short description for error messages.
    pub fn describe(&self) -> &'static str {
        match &self.kind {
            SexpKind::Symbol(_) => "symbol",
            SexpKind::String(_) => "string",
            SexpKind::Integer(_) => "integer",
            SexpKind::List(_) => "list",
        }
    }
}

/// A lexical or structural problem in a Scheme/Lisp map file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SexpError {
    /// 1-based line where the problem starts.
    pub line: usize,
    pub message: String,
}

impl SexpError {
    fn at(line: usize, message: impl Into<String>) -> Self {
        Self {
            line,
            message: message.into(),
        }
    }
}

impl fmt::Display for SexpError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "line {}: {}", self.line, self.message)
    }
}

impl std::error::Error for SexpError {}

/// Read one Scheme/Lisp datum from `source`, ignoring comments and whitespace.
///
/// A leading `'` is accepted and transparent: `'(map ...)` and `(map ...)`
/// produce the same datum.  Extra data after the first datum is an error.
pub fn parse(source: &str) -> Result<Sexp, SexpError> {
    let mut reader = Reader::new(source);
    reader.skip_trivia()?;
    if reader.peek().is_none() {
        return Err(SexpError::at(reader.line, "map file has no data"));
    }
    let datum = reader.read_datum()?;
    reader.skip_trivia()?;
    if let Some(character) = reader.peek() {
        return Err(SexpError::at(
            reader.line,
            format!("unexpected `{character}` after the map form"),
        ));
    }
    Ok(datum)
}

struct Reader {
    characters: Vec<char>,
    position: usize,
    line: usize,
}

impl Reader {
    fn new(source: &str) -> Self {
        Self {
            characters: source.chars().collect(),
            position: 0,
            line: 1,
        }
    }

    fn peek(&self) -> Option<char> {
        self.characters.get(self.position).copied()
    }

    fn peek_at(&self, offset: usize) -> Option<char> {
        self.characters.get(self.position + offset).copied()
    }

    fn advance(&mut self) -> Option<char> {
        let character = self.peek()?;
        self.position += 1;
        if character == '\n' {
            self.line += 1;
        }
        Some(character)
    }

    fn skip_trivia(&mut self) -> Result<(), SexpError> {
        loop {
            match self.peek() {
                Some(character) if character.is_whitespace() => {
                    self.advance();
                }
                Some(';') => {
                    while let Some(character) = self.peek() {
                        if character == '\n' {
                            break;
                        }
                        self.advance();
                    }
                }
                Some('#') if self.peek_at(1) == Some('|') => {
                    self.skip_block_comment()?;
                }
                Some('#') if self.peek_at(1) == Some(';') => {
                    let comment_line = self.line;
                    self.advance();
                    self.advance();
                    self.skip_trivia()?;
                    if self.peek().is_none() {
                        return Err(SexpError::at(
                            comment_line,
                            "datum comment `#;` has no datum to skip",
                        ));
                    }
                    let _ = self.read_datum()?;
                }
                _ => break,
            }
        }
        Ok(())
    }

    fn skip_block_comment(&mut self) -> Result<(), SexpError> {
        let start_line = self.line;
        self.advance(); // #
        self.advance(); // |
        let mut depth = 1usize;

        while let Some(character) = self.advance() {
            if character == '#' && self.peek() == Some('|') {
                self.advance();
                depth += 1;
            } else if character == '|' && self.peek() == Some('#') {
                self.advance();
                depth -= 1;
                if depth == 0 {
                    return Ok(());
                }
            }
        }

        Err(SexpError::at(start_line, "unterminated `#|` block comment"))
    }

    fn read_datum(&mut self) -> Result<Sexp, SexpError> {
        self.skip_trivia()?;
        let line = self.line;

        match self.peek() {
            None => Err(SexpError::at(line, "unexpected end of file")),
            Some('(') => self.read_list(),
            Some(')') => Err(SexpError::at(line, "unexpected `)`")),
            Some('\'') => {
                self.advance();
                self.skip_trivia()?;
                if self.peek().is_none() {
                    return Err(SexpError::at(line, "quote `'` has no datum"));
                }
                self.read_datum()
            }
            Some('"') => self.read_string(),
            Some('#') => Err(SexpError::at(
                line,
                "unexpected `#` (use `;` for comments or quote names)",
            )),
            Some(_) => self.read_atom(),
        }
    }

    fn read_list(&mut self) -> Result<Sexp, SexpError> {
        let line = self.line;
        self.advance(); // (
        let mut items = Vec::new();

        loop {
            self.skip_trivia()?;
            match self.peek() {
                None => {
                    return Err(SexpError::at(line, "unterminated list (missing `)`)"));
                }
                Some(')') => {
                    self.advance();
                    return Ok(Sexp {
                        line,
                        kind: SexpKind::List(items),
                    });
                }
                Some(_) => items.push(self.read_datum()?),
            }
        }
    }

    fn read_string(&mut self) -> Result<Sexp, SexpError> {
        let line = self.line;
        self.advance(); // opening quote
        let mut text = String::new();

        loop {
            match self.advance() {
                None => return Err(SexpError::at(line, "unterminated string")),
                Some('"') => {
                    return Ok(Sexp {
                        line,
                        kind: SexpKind::String(text),
                    });
                }
                Some('\\') => {
                    let escape_line = self.line;
                    match self.advance() {
                        Some('"') => text.push('"'),
                        Some('\\') => text.push('\\'),
                        Some('n') => text.push('\n'),
                        Some('t') => text.push('\t'),
                        Some('r') => text.push('\r'),
                        Some(other) => {
                            return Err(SexpError::at(
                                escape_line,
                                format!("unknown string escape `\\{other}`"),
                            ));
                        }
                        None => return Err(SexpError::at(line, "unterminated string")),
                    }
                }
                Some(character) => text.push(character),
            }
        }
    }

    fn read_atom(&mut self) -> Result<Sexp, SexpError> {
        let line = self.line;
        let mut text = String::new();

        while let Some(character) = self.peek() {
            if character.is_whitespace() || matches!(character, '(' | ')' | '"' | ';' | '\'' | '#')
            {
                break;
            }
            text.push(character);
            self.advance();
        }

        if text.is_empty() {
            return Err(SexpError::at(
                self.line,
                "expected a symbol, string or integer",
            ));
        }

        if let Ok(value) = text.parse::<i64>() {
            return Ok(Sexp {
                line,
                kind: SexpKind::Integer(value),
            });
        }

        Ok(Sexp {
            line,
            kind: SexpKind::Symbol(text),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_lists_symbols_strings_and_integers() {
        let datum = parse(r#"' (map (name "A \"quoted\" map") (size 100 -50) ok)"#).unwrap();
        let items = datum.list().unwrap();
        assert_eq!(items[0].symbol(), Some("map"));
        let name = items[1].list().unwrap();
        assert_eq!(name[0].symbol(), Some("name"));
        assert_eq!(name[1].string(), Some("A \"quoted\" map"));
        let size = items[2].list().unwrap();
        assert_eq!(size[1].integer(), Some(100));
        assert_eq!(size[2].integer(), Some(-50));
        assert_eq!(items[3].text(), Some("ok"));
        assert_eq!(datum.line, 1);
    }

    #[test]
    fn skips_scheme_comments_and_keeps_line_numbers() {
        let source = r#"
            ; a line comment
            #| a #| nested |# block comment |#
            (map ; trailing comment
              #; (ignored 1 2 3)
              (size 10 20))
        "#;
        let datum = parse(source).unwrap();
        let items = datum.list().unwrap();
        assert_eq!(items[0].symbol(), Some("map"));
        assert_eq!(items[1].list().unwrap()[0].symbol(), Some("size"));
        assert_eq!(items[1].line, 6);
    }

    #[test]
    fn handles_string_escapes_and_unicode() {
        let datum = parse(r#"(name "Fryslân \n \t \r \\ \"")"#).unwrap();
        let items = datum.list().unwrap();
        assert_eq!(items[1].string(), Some("Fryslân \n \t \r \\ \""));
    }

    #[test]
    fn reports_syntax_errors_with_line_numbers() {
        let cases: &[(&str, usize, &str)] = &[
            ("", 1, "map file has no data"),
            ("(map\n (size 1 2)", 1, "unterminated list"),
            ("(map \"oops)\n", 1, "unterminated string"),
            ("(map (name \"bad \\q\"))", 1, "unknown string escape"),
            ("(map))", 1, "unexpected `)`"),
            ("(map) (extra)", 1, "after the map form"),
            ("(map #t)", 1, "unexpected `#`"),
            ("#| never closed\n", 1, "unterminated `#|` block comment"),
            ("(map #;", 1, "has no datum to skip"),
            ("(map #;)", 1, "unexpected `)`"),
            ("'", 1, "has no datum"),
        ];

        for (source, line, expected) in cases {
            let error = parse(source).unwrap_err();
            assert_eq!(error.line, *line, "for {source:?}: {error}");
            assert!(error.message.contains(expected), "for {source:?}: {error}");
        }

        let error = parse("(map\n  (name \"ok\")\n  ))\n").unwrap_err();
        assert_eq!(error.line, 3, "{error}");
    }
}
