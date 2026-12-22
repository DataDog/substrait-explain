//! Test roundtrip functionality for literal parsing and formatting

mod common;

use common::roundtrip_plan;
use substrait::proto::expression::literal::{Decimal, LiteralType};
use substrait::proto::expression::{Literal, RexType};
use substrait::proto::{Plan, plan_rel, rel};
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

fn decimal_plan(expression: &str) -> String {
    format!("=== Plan\nRoot[result]\n  Project[{expression}]\n    Read[items => id:i64]")
}

fn project_decimal(plan: &mut Plan) -> &mut Decimal {
    let Some(plan_rel::RelType::Root(root)) = &mut plan.relations[0].rel_type else {
        panic!("expected Root");
    };
    let Some(rel::RelType::Project(project)) = &mut root.input.as_mut().unwrap().rel_type else {
        panic!("expected Project");
    };
    let Some(RexType::Literal(Literal {
        literal_type: Some(LiteralType::Decimal(decimal)),
        ..
    })) = &mut project.expressions[0].rex_type
    else {
        panic!("expected decimal literal");
    };
    decimal
}

#[test]
fn decimal_literals_roundtrip() {
    for expression in [
        "'-0.01':decimal?<6, 2>",
        "'123':decimal<12, 0>",
        "'0.0':decimal<1, 1>",
        "'99999999999999999999999999999999999999':decimal<38, 0>",
        "'0.00000000000000000000000000000000000001':decimal<38, 38>",
        "null:decimal?<8, 2>",
    ] {
        roundtrip_plan(&decimal_plan(expression));
    }
}

#[test]
fn decimal_literal_preserves_protobuf_payload() {
    let mut plan = Parser::parse(&decimal_plan("'-12.3':decimal?<8, 3>")).unwrap();
    assert_eq!(
        *project_decimal(&mut plan),
        Decimal {
            value: (-12_300_i128).to_le_bytes().to_vec(),
            precision: 8,
            scale: 3,
        }
    );

    let (rendered, errors) = format(&plan);
    assert!(errors.is_empty(), "{errors:?}");
    assert_eq!(rendered.trim(), decimal_plan("'-12.300':decimal?<8, 3>"));
    assert_eq!(Parser::parse(&rendered).unwrap(), plan);
}

#[test]
fn decimal_literals_reject_unrepresentable_values() {
    for expression in [
        "'1.234':decimal<6, 2>",
        "'1.2.3':decimal<6, 2>",
        "'1e2147483647':decimal<38, 0>",
        "'170141183460469231731687303715884105728':decimal<38, 0>",
    ] {
        let error = Parser::parse(&decimal_plan(expression)).expect_err(expression);
        assert!(
            error.to_string().contains("representable at scale"),
            "{error}"
        );
    }
}

#[test]
fn decimal_values_roundtrip_with_diagnostics() {
    for (expression, diagnostic) in [
        (
            "'-170141183460469231731687303715884105728':decimal<38, 0>",
            "unscaled value has 39 digits",
        ),
        (
            "'1e2147483648':decimal<1, -2147483648>",
            "got precision 1 and scale -2147483648",
        ),
        (
            "'1e-2147483647':decimal<1, 2147483647>",
            "got precision 1 and scale 2147483647",
        ),
        ("null:decimal?<39, 2>", "got precision 39 and scale 2"),
    ] {
        let input = decimal_plan(expression);
        let plan = Parser::parse(&input).unwrap();
        let (text, errors) = format(&plan);
        assert_eq!(text.trim(), input);
        assert_eq!(Parser::parse(&text).unwrap(), plan);
        let [error] = errors.as_slice() else {
            panic!("expected one formatting diagnostic, got {errors:?}");
        };
        assert!(error.to_string().contains(diagnostic), "{error}");
    }
}

#[test]
fn decimal_formatter_reports_invalid_value_bytes() {
    let mut plan = Parser::parse(&decimal_plan("'1.23':decimal<8, 2>")).unwrap();
    project_decimal(&mut plan).value.truncate(15);

    let (_, errors) = format(&plan);
    let [error] = errors.as_slice() else {
        panic!("expected one formatting error, got {errors:?}");
    };
    assert!(
        error.to_string().contains("expected 16 value bytes"),
        "{error}"
    );
}
