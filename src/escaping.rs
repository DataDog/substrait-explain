//! Escaping for the quoted strings and names of the text format.
//!
//! The textifier writes with [`escape`] and the parser reads with [`unescape`],
//! so both sides of the codec live here.

use thiserror::Error;

/// A backslash sequence that the text format does not define.
#[derive(Debug, Clone, PartialEq, Eq, Error)]
pub(crate) enum EscapeError {
    #[error(r#"unknown escape \{0}, expected one of \\, \', \", \n, \r, \t or \0"#)]
    Unknown(char),
    #[error("a backslash must be followed by the character it escapes")]
    Incomplete,
}

/// Escape `s` for writing between a pair of `quote` characters.
///
/// Only `quote`, the backslash, newline, carriage return, tab and NUL are
/// escaped. Everything else is kept as literal UTF-8.
pub(crate) fn escape(s: &str, quote: char) -> String {
    let mut escaped = String::with_capacity(s.len());
    for c in s.chars() {
        match c {
            '\\' => escaped.push_str(r"\\"),
            '\n' => escaped.push_str(r"\n"),
            '\r' => escaped.push_str(r"\r"),
            '\t' => escaped.push_str(r"\t"),
            '\0' => escaped.push_str(r"\0"),
            c if c == quote => {
                escaped.push('\\');
                escaped.push(c);
            }
            c => escaped.push(c),
        }
    }
    escaped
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
    use super::*;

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
        assert_eq!(escape(r#"'""#, '\''), r#"\'""#);
        assert_eq!(escape(r#"'""#, '"'), r#"'\""#);
    }

    #[test]
    fn keeps_other_characters_literal() {
        let s = "é 👩\u{200d}💻 \u{301} \u{1} \u{1b} \u{7f} \u{2028}";
        assert_eq!(escape(s, '\''), s);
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
            for quote in ['\'', '"'] {
                let escaped = escape(s, quote);
                assert_eq!(unescape(&escaped).as_deref(), Ok(s), "{escaped}");
            }
        }
    }

    #[test]
    fn escaped_text_roundtrips() {
        for (escaped, quote) in [
            (r"it\'s", '\''),
            (r#"say \"hi\""#, '"'),
            (r#"a "b" \n \r \t \0 \\ é"#, '\''),
            (r"a 'b' \n \r \t \0 \\ é", '"'),
        ] {
            let unescaped = unescape(escaped).expect("known escapes");
            assert_eq!(escape(&unescaped, quote), escaped);
        }
    }
}
