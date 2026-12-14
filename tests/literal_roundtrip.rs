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

#[cfg(feature = "cli")]
#[test]
fn user_defined_literals_preserve_known_and_opaque_payloads() {
    use substrait_explain::format;

    for (json, expected) in [
        (
            r#"{"userDefined":{"typeReference":42,"value":{"@type":"type.googleapis.com/substrait.Expression.Literal.List","values":[{"i64":"7"}]}},"nullable":true}"#,
            r#"\"i64\":\"7\""#,
        ),
        (
            r#"{"userDefined":{"typeReference":42,"typeParameters":[{"integer":"8"}],"value":{"typeUrl":"type.googleapis.com/example.Opaque","value":"AAEC"}},"typeVariationReference":7}"#,
            "AAEC",
        ),
        (
            r#"{"userDefined":{"typeReference":42,"struct":{"fields":[{"string":"quote\u0027"}]}}}"#,
            r"quote\'",
        ),
    ] {
        let input = format!(
            "=== Plan\nRoot[result]\n  Project[literal['{}']]\n    Read[items => id:i64]",
            json.replace('\\', "\\\\"),
        );
        let plan = Parser::parse(&input).unwrap();
        let (rendered, warnings) = format(&plan);
        assert!(warnings.is_empty(), "{warnings:?}");
        assert!(rendered.contains(expected), "{rendered}");
        assert_eq!(Parser::parse(&rendered).unwrap(), plan);
    }
}

#[test]
fn literal_json_rejects_non_user_defined_types() {
    let input = r#"
=== Plan
Root[result]
  Project[literal['{"i64":"7"}']]
    Read[items => id:i64]
"#;
    assert!(Parser::parse(input).is_err());
}

#[cfg(not(feature = "cli"))]
#[test]
fn user_defined_json_literal_diagnoses_a_missing_cli_feature() {
    let input = r#"
=== Plan
Root[result]
  Project[literal['{"userDefined":{"typeReference":42}}']]
    Read[items => id:i64]
"#;
    let error = Parser::parse(input).unwrap_err();
    assert!(
        error.to_string().contains("require the cli feature"),
        "{error}"
    );
}
