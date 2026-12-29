//! Escaping for the quoted strings and names of the text format.
//!
//! The textifier writes with [`quoted_string`] and [`quoted_name`], and the
//! parser reads with [`unescape`], so both sides of the codec live here. The
//! grammar accepts the same escapes as [`unescape`].

use std::fmt::{self, Write as _};

use thiserror::Error;

/// A backslash sequence that the text format does not define.
#[derive(Debug, Clone, PartialEq, Eq, Error)]
pub(crate) enum EscapeError {
    #[error(r#"unknown escape \{0}, expected one of \\, \', \", \n, \r, \t or \0"#)]
    Unknown(char),
    #[error("a backslash must be followed by the character it escapes")]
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
        f.write_char(self.quote)?;
        for c in self.text.chars() {
            match c {
                '\\' => f.write_str(r"\\")?,
                '\n' => f.write_str(r"\n")?,
                '\r' => f.write_str(r"\r")?,
                '\t' => f.write_str(r"\t")?,
                '\0' => f.write_str(r"\0")?,
                c if c == self.quote => {
                    f.write_char('\\')?;
                    f.write_char(c)?;
                }
                c => f.write_char(c)?,
            }
        }
        f.write_char(self.quote)
    }
}

/// Decode the text found between a pair of quotes.
///
/// Both `\'` and `\"` are accepted, whichever quote surrounds the text.
pub(crate) fn unescape(s: &str) -> Result<String, EscapeError> {
    let mut result = String::with_capacity(s.len());
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        if c != '\\' {
            result.push(c);
            continue;
        }
        result.push(match chars.next() {
            Some(c @ ('\\' | '\'' | '"')) => c,
            Some('n') => '\n',
            Some('r') => '\r',
            Some('t') => '\t',
            Some('0') => '\0',
            Some(other) => return Err(EscapeError::Unknown(other)),
            None => return Err(EscapeError::Incomplete),
        });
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
            for quoted in [quoted_string(s), quoted_name(s)] {
                let written = quoted.to_string();
                let inner = &written[1..written.len() - 1];
                assert_eq!(unescape(inner).as_deref(), Ok(s), "{written}");
            }
        }
    }

    #[test]
    fn escaped_text_roundtrips() {
        for (written, quote) in [
            (r"'it\'s'", quoted_string as fn(&str) -> Quoted<'_>),
            (r#""say \"hi\"""#, quoted_name),
            (r#"'a "b" \n \r \t \0 \\ é'"#, quoted_string),
            (r#""a 'b' \n \r \t \0 \\ é""#, quoted_name),
        ] {
            let text = unescape(&written[1..written.len() - 1]).expect("known escapes");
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
