//! Test roundtrip functionality for literal parsing and formatting

mod common;

use common::roundtrip_plan;
use substrait::proto::expression::literal::LiteralType;
use substrait::proto::expression::{Literal, RexType};
use substrait::proto::{plan_rel, rel};
use substrait_explain::{Parser, format};

#[test]
fn test_float_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project[3.14, -2.5, 1]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_boolean_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project[true, false]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_mixed_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project[42, 3.14, true, 'hello']
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_negative_literals_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project[-42, -3.14, false]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_date_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project['2023-12-25':date]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_time_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project['14:30:45.000000':time]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_timestamp_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project['2023-01-01T12:00:00.000000':timestamp]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_interval_day_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project['-5d 3s':interval_day<0>, '5d 3s 100ns':interval_day<9>]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_nullable_integer_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project[78:i32?, 42:i64?]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_nullable_boolean_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project[true:boolean?, false:boolean?]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_nullable_float_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project[3.14:fp64?, 2.5:fp32?]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_null_literal_roundtrip() {
    let plan = r#"
=== Plan
Root[result]
  Project[null:i64?, null:string?, null:date?]
    Read[data => a:i64]
"#;
    roundtrip_plan(plan);
}

#[test]
fn test_bare_null_literal_requires_type() {
    let plan = r#"
=== Plan
Root[result]
  Project[null]
    Read[data => a:i64]
"#;

    let error = Parser::parse(plan).expect_err("bare null literal should fail");
    assert!(
        error
            .to_string()
            .contains("Null literals require an explicit type annotation"),
        "unexpected error: {error}"
    );
}

#[test]
fn test_if_then_expression_roundtrip() {
    let plan = r#"
=== Plan
Root[statusq]
  Fetch[limit=10, offset=0 => ]
    Project[if_then(true -> $0, false -> $1, _ -> $2)]
      Read[events.logs => status:string?]
"#;
    roundtrip_plan(plan);
}

fn fixed_char_plan(expression: &str) -> String {
    format!("=== Plan\nRoot[result]\n  Project[{expression}]\n    Read[items => id:i64]")
}

#[test]
fn fixed_char_literals_roundtrip() {
    for expression in [
        "'é!':fixedchar<2>",
        "'a':fixedchar?<1>",
        "'💡':fixedchar<1>",
        "'a ':fixedchar<2>",
        r"'a\'\\':fixedchar<3>",
        "null:fixedchar?<2>",
    ] {
        roundtrip_plan(&fixed_char_plan(expression));
    }
}

#[test]
fn fixed_char_literals_reject_mismatched_lengths() {
    for (expression, length) in [
        ("'a':fixedchar<2>", 2),
        ("'é!':fixedchar<3>", 3),
        ("'abc':fixedchar<2>", 2),
        ("'':fixedchar<1>", 1),
        ("'':fixedchar<-1>", -1),
    ] {
        let error = Parser::parse(&fixed_char_plan(expression)).expect_err(expression);
        assert!(
            error
                .to_string()
                .contains(&format!("expected {length} characters")),
            "{error}"
        );
    }
}

fn fixed_char_type_plan(length: &str) -> String {
    format!("=== Plan\nRoot[code]\n  Read[items => code:fixedchar<{length}>]")
}

#[test]
fn fixed_char_types_reject_lengths_outside_i32() {
    for length in ["2147483648", "-2147483649"] {
        let plan = fixed_char_type_plan(length);
        let error = Parser::parse(&plan).expect_err(length);
        assert!(
            error.to_string().contains("length must fit in an i32"),
            "{error}"
        );
    }
}

#[test]
fn fixed_char_type_roundtrips_at_maximum_length() {
    roundtrip_plan(&fixed_char_type_plan("2147483647"));
}

#[test]
fn fixed_char_types_preserve_non_positive_lengths() {
    for (input, length) in [
        (fixed_char_type_plan("0"), 0),
        (fixed_char_type_plan("-2147483648"), i32::MIN),
        (fixed_char_plan("null:fixedchar?<-1>"), -1),
    ] {
        let plan = Parser::parse(&input).unwrap();
        let (text, errors) = format(&plan);

        assert_eq!(text.trim(), input);
        let [error] = errors.as_slice() else {
            panic!("expected one formatting diagnostic, got {errors:?}");
        };
        assert!(
            error
                .to_string()
                .contains(&format!("length must be positive, got {length}")),
            "{error}"
        );
    }
}

#[test]
fn fixed_char_formatter_reports_empty_values() {
    let mut plan = Parser::parse(&fixed_char_plan("'é!':fixedchar<2>")).unwrap();
    let Some(plan_rel::RelType::Root(root)) = &mut plan.relations[0].rel_type else {
        panic!("expected Root");
    };
    let Some(rel::RelType::Project(project)) = &mut root.input.as_mut().unwrap().rel_type else {
        panic!("expected Project");
    };
    let Some(RexType::Literal(Literal {
        literal_type: Some(LiteralType::FixedChar(value)),
        ..
    })) = &mut project.expressions[0].rex_type
    else {
        panic!("expected fixed-character literal");
    };
    value.clear();

    let (_, errors) = format(&plan);
    let [error] = errors.as_slice() else {
        panic!("expected one formatting error, got {errors:?}");
    };
    assert!(
        error
            .to_string()
            .contains("expected at least one character"),
        "{error}"
    );
}
