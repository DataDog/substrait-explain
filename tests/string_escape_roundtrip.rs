//! Strings must survive protobuf -> text -> protobuf, whatever characters they hold.

use substrait::proto;
use substrait::proto::expression::RexType;
use substrait::proto::expression::literal::LiteralType;
use substrait::proto::{plan_rel, rel};
use substrait_explain::{Parser, format};

/// Character-by-character cases live next to the codec in `src/escaping.rs`.
const TRICKY_STRINGS: &[(&str, &str)] = &[
    ("escaped characters", "a\0b\nc\rd\te\\f"),
    ("quotes", "it's \"quoted\""),
    ("literal characters", "👩\u{200d}💻 \u{301} \u{1b}[0m"),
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
fn unknown_escapes_are_parse_errors() {
    for text in [
        "=== Plan\nRoot[result]\n  Project['a\\.b']\n    Read[data => a:i64]\n",
        "=== Plan\nRoot[\"a\\.b\"]\n  Read[data => a:i64]\n",
        "=== Plan\nRoot[result]\n  Read[\"a\\.b\" => a:i64]\n",
    ] {
        let error = Parser::parse(text).expect_err(text).to_string();
        assert!(
            error.contains("expected an escape character"),
            "{text}: {error}"
        );
    }
}

#[test]
fn escaped_opposite_quotes_normalize_on_format() {
    let input =
        "=== Plan\nRoot[\"it\\'s\"]\n  Project['say \\\"hi\\\"']\n    Read[data => a:i64]\n";
    let expected = "=== Plan\nRoot[\"it's\"]\n  Project['say \"hi\"']\n    Read[data => a:i64]\n";
    let plan = Parser::parse(input).expect("opposite quotes are accepted");
    assert_eq!(text_of(&plan), expected);
}

#[test]
fn unescaped_newlines_in_quotes_are_parse_errors() {
    let multiline_unclosed = "\
=== Plan
Root[result]
  Read:Virtual[
    - ('hello
    - world')
    - => a:string]
";
    assert!(Parser::parse(multiline_unclosed).is_err());

    let raw_cr_in_string = "=== Plan\nRoot[result]\n  Project['a\rb']\n    Read[data => a:i64]\n";
    assert!(Parser::parse(raw_cr_in_string).is_err());

    let raw_cr_in_name = "=== Plan\nRoot[\"a\rb\"]\n  Read[data => a:i64]\n";
    assert!(Parser::parse(raw_cr_in_name).is_err());
}
