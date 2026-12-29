//! Escaping for the quoted strings and names of the text format.
//!
//! The textifier writes with [`quoted_string`] and [`quoted_name`], and the
//! parser reads with [`unquote_string`] and [`unquote_name`], so both sides of
//! the codec live here. The grammar accepts the same escapes as [`unescape`].

use std::fmt::{self, Write as _};

/// Escape sequences supported by the text format: `(code, decoded_char)`.
///
/// Quotes (`'` and `"`) are decoded in either quote style, while encoding
/// escapes only the enclosing quote plus the non-quote entries.
const ESCAPES: &[(char, char)] = &[
    ('\\', '\\'),
    ('\'', '\''),
    ('"', '"'),
    ('n', '\n'),
    ('r', '\r'),
    ('t', '\t'),
    ('0', '\0'),
];

/// Human-readable description of the characters valid after `\` in quoted
/// strings and names, used in grammar syntax errors.
pub(crate) fn escape_chars_description() -> String {
    let mut out = String::from("an escape character: ");
    for (i, &(code, _)) in ESCAPES.iter().enumerate() {
        if i > 0 {
            out.push_str(if i + 1 == ESCAPES.len() { " or " } else { ", " });
        }
        out.push(code);
    }
    out
}

fn escape_code(c: char, quote: char) -> Option<char> {
    if c == quote {
        return Some(quote);
    }
    if c == '\'' || c == '"' {
        return None;
    }
    ESCAPES
        .iter()
        .find(|&&(_, decoded)| decoded == c)
        .map(|&(code, _)| code)
}

fn decode_escape(code: char) -> Option<char> {
    ESCAPES
        .iter()
        .find(|&&(c, _)| c == code)
        .map(|&(_, decoded)| decoded)
}

/// Returned by [`unquote_string`] / [`unquote_name`] when input is malformed.
/// In normal parsing the Pest grammar rejects these first.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum EscapeError {
    MissingQuotes,
    Unknown(char),
    Incomplete,
}

/// Text to be written between quotes, escaped. See [`quoted_string`] and
/// [`quoted_name`].
#[derive(Debug, Clone, Copy)]
pub(crate) struct Quoted<'a> {
    text: &'a str,
    quote: char,
}

/// `s` as a string literal, in single quotes.
pub(crate) fn quoted_string(s: &str) -> Quoted<'_> {
    Quoted {
        text: s,
        quote: '\'',
    }
}

/// `s` as a quoted name, in double quotes.
pub(crate) fn quoted_name(s: &str) -> Quoted<'_> {
    Quoted {
        text: s,
        quote: '"',
    }
}

impl fmt::Display for Quoted<'_> {
    /// Only the enclosing quote, the backslash, newline, carriage return, tab
    /// and NUL are escaped. Everything else is kept as literal UTF-8.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // TODO: Non-NUL control characters (e.g. `\x1b` ESC, `\x7f` DEL) and
        // bidi overrides are written literally for now; if terminal-safe output
        // is needed later, `\u{...}` escapes can be added without breaking
        // existing input.
        f.write_char(self.quote)?;
        for c in self.text.chars() {
            match escape_code(c, self.quote) {
                Some(code) => {
                    f.write_char('\\')?;
                    f.write_char(code)?;
                }
                None => f.write_char(c)?,
            }
        }
        f.write_char(self.quote)
    }
}

/// Decode a single-quoted string literal (including its surrounding quotes).
///
/// Both `\'` and `\"` are accepted.
pub(crate) fn unquote_string(s: &str) -> Result<String, EscapeError> {
    unquote(s, '\'')
}

/// Decode a double-quoted name (including its surrounding quotes).
///
/// Both `\'` and `\"` are accepted.
pub(crate) fn unquote_name(s: &str) -> Result<String, EscapeError> {
    unquote(s, '"')
}

fn unquote(s: &str, quote: char) -> Result<String, EscapeError> {
    let inner = s
        .strip_prefix(quote)
        .and_then(|rest| rest.strip_suffix(quote))
        .ok_or(EscapeError::MissingQuotes)?;
    unescape(inner)
}

/// Decode the text found between a pair of quotes.
///
/// Both `\'` and `\"` are accepted, whichever quote surrounds the text.
fn unescape(s: &str) -> Result<String, EscapeError> {
    let mut result = String::with_capacity(s.len());
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        if c != '\\' {
            result.push(c);
            continue;
        }
        let Some(code) = chars.next() else {
            return Err(EscapeError::Incomplete);
        };
        let Some(decoded) = decode_escape(code) else {
            return Err(EscapeError::Unknown(code));
        };
        result.push(decoded);
    }
    Ok(result)
}

#[cfg(test)]
mod tests {
    use pest::Parser as _;

    use super::*;
    use crate::parser::{ExpressionParser, Rule};

    #[test]
    fn decodes_each_escape() {
        for (escaped, expected) in [
            (r"\\", "\\"),
            (r"\'", "'"),
            (r#"\""#, "\""),
            (r"\n", "\n"),
            (r"\r", "\r"),
            (r"\t", "\t"),
            (r"\0", "\0"),
            (r"\\0", r"\0"),
        ] {
            assert_eq!(unescape(escaped).as_deref(), Ok(expected), "{escaped}");
        }
    }

    #[test]
    fn rejects_other_escapes() {
        for (escaped, c) in [(r"\.", '.'), (r"\x41", 'x'), (r"\u{41}", 'u'), (r"\N", 'N')] {
            assert_eq!(unescape(escaped), Err(EscapeError::Unknown(c)), "{escaped}");
        }
        assert_eq!(unescape("a\\"), Err(EscapeError::Incomplete));
        assert_eq!(unquote_string("abc"), Err(EscapeError::MissingQuotes));
        assert_eq!(unquote_name("'abc'"), Err(EscapeError::MissingQuotes));
    }

    #[test]
    fn escapes_only_the_enclosing_quote() {
        assert_eq!(quoted_string(r#"'""#).to_string(), r#"'\'"'"#);
        assert_eq!(quoted_name(r#"'""#).to_string(), r#""'\"""#);
    }

    #[test]
    fn keeps_other_characters_literal() {
        let s = "é 👩\u{200d}💻 \u{301} \u{1} \u{1b} \u{7f} \u{2028}";
        assert_eq!(quoted_string(s).to_string(), format!("'{s}'"));
        assert_eq!(unescape(s).as_deref(), Ok(s));
    }

    #[test]
    fn unescaped_text_roundtrips() {
        for s in [
            "",
            "a\0b",
            "a\nb\rc\td",
            "path\\",
            r"\0",
            r"\n",
            r"\u{41}",
            "it's \"quoted\"",
            "👩\u{200d}💻",
            "\u{301}abc",
        ] {
            let written_string = quoted_string(s).to_string();
            assert_eq!(
                unquote_string(&written_string).as_deref(),
                Ok(s),
                "{written_string}"
            );
            let written_name = quoted_name(s).to_string();
            assert_eq!(
                unquote_name(&written_name).as_deref(),
                Ok(s),
                "{written_name}"
            );
        }
    }

    #[test]
    fn escaped_text_roundtrips() {
        for (written, quote, decode) in [
            (
                r"'it\'s'",
                quoted_string as fn(&str) -> Quoted<'_>,
                unquote_string as fn(&str) -> Result<String, EscapeError>,
            ),
            (r#""say \"hi\"""#, quoted_name, unquote_name),
            (r#"'a "b" \n \r \t \0 \\ é'"#, quoted_string, unquote_string),
            (r#""a 'b' \n \r \t \0 \\ é""#, quoted_name, unquote_name),
        ] {
            let text = decode(written).expect("known escapes");
            assert_eq!(quote(&text).to_string(), written);
        }
    }

    #[test]
    fn grammar_accepts_the_escapes_that_unescape_accepts() {
        for c in (0..=0x7f_u8).map(char::from).chain(['é']) {
            let inner = format!("\\{c}");
            for (rule, text) in [
                (Rule::string_literal, format!("'{inner}'")),
                (Rule::quoted_name, format!("\"{inner}\"")),
            ] {
                let parsed = ExpressionParser::parse(rule, &text).is_ok();
                assert_eq!(parsed, unescape(&inner).is_ok(), "{text}");
            }
        }
    }
}
