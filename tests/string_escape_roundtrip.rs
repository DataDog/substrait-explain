//! Strings must survive protobuf -> text -> protobuf, whatever characters they hold.

use substrait::proto;
use substrait::proto::expression::RexType;
use substrait::proto::expression::literal::LiteralType;
use substrait::proto::{plan_rel, rel};
use substrait_explain::{Parser, format};

/// Strings that `str::escape_debug` writes with `\0` or `\u{...}` escapes, or that look like one
/// of the escapes without being one.
const TRICKY_STRINGS: &[(&str, &str)] = &[
    ("nul", "a\0b"),
    ("only a nul", "\0"),
    ("control character", "a\u{1}b\u{7f}c"),
    ("escape character", "\u{1b}[0m"),
    ("zero width joiner", "👩‍💻"),
    ("leading combining mark", "\u{301}abc"),
    ("backslash then 0", "\\0"),
    ("backslash then u", "\\u{41}"),
    ("backslash then n", "\\n"),
    ("trailing backslash", "path\\"),
    ("quotes", "it's \"quoted\""),
    ("whitespace escapes", "a\nb\tc\rd"),
    ("emoji", "😀"),
];

fn parse_plan() -> proto::Plan {
    Parser::parse("=== Plan\nRoot[result]\n  Project['x']\n    Read[data => a:i64]\n")
        .expect("template plan must parse")
}

fn root_mut(plan: &mut proto::Plan) -> &mut proto::RelRoot {
    match plan.relations[0].rel_type.as_mut() {
        Some(plan_rel::RelType::Root(root)) => root,
        other => panic!("expected a Root relation, got {other:?}"),
    }
}

fn literal_mut(plan: &mut proto::Plan) -> &mut proto::expression::Literal {
    let input = root_mut(plan).input.as_mut().expect("root input");
    let Some(rel::RelType::Project(project)) = input.rel_type.as_mut() else {
        panic!("expected a Project");
    };
    match project.expressions[0].rex_type.as_mut() {
        Some(RexType::Literal(literal)) => literal,
        other => panic!("expected a literal, got {other:?}"),
    }
}

fn text_of(plan: &proto::Plan) -> String {
    let (text, errors) = format(plan);
    assert!(errors.is_empty(), "formatting errors: {errors:?}");
    text
}

/// Format `plan`, parse the text, and require the same plan back (and the same text again).
fn assert_roundtrips(plan: &proto::Plan, what: &str) {
    let text = text_of(plan);
    let reparsed = Parser::parse(&text)
        .unwrap_or_else(|e| panic!("{what}: text did not parse: {e}\n---\n{text}"));
    assert_eq!(&reparsed, plan, "{what}: plan changed.\n---\n{text}");
    assert_eq!(text_of(&reparsed), text, "{what}: text is not stable");
}

#[test]
fn string_literals_roundtrip() {
    for (what, value) in TRICKY_STRINGS {
        let mut plan = parse_plan();
        literal_mut(&mut plan).literal_type = Some(LiteralType::String((*value).to_string()));
        assert_roundtrips(&plan, what);
    }
}

#[test]
fn quoted_names_roundtrip() {
    for (what, value) in TRICKY_STRINGS {
        let mut plan = parse_plan();
        root_mut(&mut plan).names = vec![(*value).to_string()];
        assert_roundtrips(&plan, what);
    }
}

#[test]
fn escapes_in_text_decode_to_the_characters_they_name() {
    for (text_form, expected) in [
        (r"'a\0b'", "a\0b"),
        (r"'\u{41}'", "A"),
        (r"'\u{0041}'", "A"),
        (r"'\u{1f600}'", "😀"),
        (r"'\u{10FFFF}'", "\u{10ffff}"),
        (r"'\\0'", "\\0"),
        (r"'\\u{41}'", "\\u{41}"),
        (r#"'\'\"'"#, "'\""),
    ] {
        let plan = Parser::parse(&format!(
            "=== Plan\nRoot[result]\n  Project[{text_form}]\n    Read[data => a:i64]\n"
        ))
        .unwrap_or_else(|e| panic!("{text_form} did not parse: {e}"));
        let mut plan = plan;
        match &literal_mut(&mut plan).literal_type {
            Some(LiteralType::String(s)) => assert_eq!(s, expected, "decoding {text_form}"),
            other => panic!("expected a string literal, got {other:?}"),
        }
    }
}

#[test]
fn malformed_unicode_escapes_are_parse_errors() {
    for text_form in [r"'\u{}'", r"'\u{zz}'", r"'\u{41'", r"'\u{1234567}'"] {
        let result = Parser::parse(&format!(
            "=== Plan\nRoot[result]\n  Project[{text_form}]\n    Read[data => a:i64]\n"
        ));
        assert!(result.is_err(), "{text_form} should not parse");
    }
}
