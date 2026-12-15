//! Test roundtrip functionality for literal parsing and formatting

mod common;

use common::roundtrip_plan;
use substrait_explain::Parser;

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

fn list_plan(expression: &str) -> String {
    format!("=== Plan\nRoot[result]\n  Project[{expression}]\n    Read[items => id:i64]")
}

#[test]
fn list_literals_roundtrip() {
    for expression in ["[1, 2]", "[]", "[]:list?<string>"] {
        roundtrip_plan(&list_plan(expression));
    }
}

#[test]
fn nested_list_literals_roundtrip() {
    for expression in [
        "[[1], [2, 3], []:list<i64>]",
        "[[1:i64?, null:i64?], []:list<i64?>]",
        "[null:list?<i64>, [1]?, []:list?<i64>]",
    ] {
        roundtrip_plan(&list_plan(expression));
    }
}

#[test]
fn lists_with_nullable_elements_roundtrip() {
    for expression in ["[1:i64?, null:i64?]?", "[null:i64?, 1:i64?]"] {
        roundtrip_plan(&list_plan(expression));
    }
}

#[test]
fn list_literals_reject_mixed_element_types() {
    for expression in [
        "[1, 'x']",
        "[1:i32, 2]",
        "[1, 2:i64?]",
        "[1, null:i64?]",
        "[1:i64?, null:string?]",
        "[[1, 'x']]",
        "[[1], ['x']]",
        "[[1], []:list<i32>]",
        "[[1], [2]?]",
        "[[1], []]",
        "['1s':interval_day<0>, '2s':interval_day<3>]",
    ] {
        let error = Parser::parse(&list_plan(expression)).expect_err(expression);
        assert!(
            error
                .to_string()
                .contains("list elements must have the same Substrait type"),
            "{expression}: {error}"
        );
    }
}

#[test]
fn list_literals_report_invalid_element_ascriptions() {
    for expression in ["[1:string]", "[1, [2:date]]"] {
        let error = Parser::parse(&list_plan(expression)).expect_err(expression);
        assert!(
            error
                .to_string()
                .contains("Invalid type for integer literal"),
            "{error}"
        );
    }
}
