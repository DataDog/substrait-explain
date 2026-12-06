use substrait::proto::aggregate_function::AggregationInvocation;
use substrait::proto::expression::window_function::{Bound, BoundsType, bound};
use substrait::proto::expression::{RexType, WindowFunction};
use substrait::proto::{AggregationPhase, Plan, ProjectRel, plan_rel, rel};
use substrait_explain::{Parser, format};

mod common;

const EXTENSIONS: &str = "=== Extensions\nURNs:\n  @  3: extension:io.substrait:functions_aggregate_generic\nFunctions:\n  #  7 @  3: count:";

fn plan_text(expression: &str) -> String {
    format!(
        "{EXTENSIONS}\n\n=== Plan\nRoot[total]\n  Project[{expression}]\n    Read[events => id:i64]"
    )
}

fn project(plan: &Plan) -> &ProjectRel {
    let Some(plan_rel::RelType::Root(root)) = &plan.relations[0].rel_type else {
        panic!("Expected Root");
    };
    let Some(rel::RelType::Project(project)) = &root.input.as_ref().unwrap().rel_type else {
        panic!("Expected Project");
    };
    project
}

fn window(plan: &Plan) -> &WindowFunction {
    let Some(RexType::WindowFunction(window)) = &project(plan).expressions[0].rex_type else {
        panic!("Expected WindowFunction");
    };
    window
}

fn window_mut(plan: &mut Plan) -> &mut WindowFunction {
    let Some(plan_rel::RelType::Root(root)) = &mut plan.relations[0].rel_type else {
        panic!("Expected Root");
    };
    let Some(rel::RelType::Project(project)) = &mut root.input.as_mut().unwrap().rel_type else {
        panic!("Expected Project");
    };
    let Some(RexType::WindowFunction(window)) = &mut project.expressions[0].rex_type else {
        panic!("Expected WindowFunction");
    };
    window
}

fn bound(kind: bound::Kind) -> Bound {
    Bound { kind: Some(kind) }
}

#[test]
fn count_over_entire_input() {
    let text = r#"
=== Extensions
URNs:
  @  3: extension:io.substrait:functions_aggregate_generic
Functions:
  #  7 @  3: count:

=== Plan
Root[total]
  Project[count() over (phase=&InitialToResult):i64]
    Read[events => id:i64]
"#;
    common::roundtrip_plan(text);
    let parsed = Parser::parse(text).unwrap();
    let unbounded = Some(bound(bound::Kind::Unbounded(bound::Unbounded {})));
    assert_eq!(
        window(&parsed),
        &WindowFunction {
            function_reference: 7,
            output_type: Some(common::parse_type("i64")),
            phase: AggregationPhase::InitialToResult as i32,
            invocation: AggregationInvocation::All as i32,
            bounds_type: BoundsType::Rows as i32,
            lower_bound: unbounded,
            upper_bound: unbounded,
            ..Default::default()
        }
    );
}

#[test]
fn partitioned_running_total_roundtrip() {
    let text = r#"
=== Extensions
URNs:
  @  1: extension:io.substrait:functions_aggregate_generic
Functions:
  # 10 @  1: sum:i64

=== Plan
Root[category, running_total]
  Project[$0, sum($1) over (partition=[$0], order=[($2, &AscNullsLast)], rows=(_, &Current), phase=&InitialToResult):i64]
    Read[events => category:string, amount:i64, timestamp:i64]
"#;
    common::roundtrip_plan(text);
}

#[test]
fn range_frames_roundtrip_with_any_order_field_count() {
    for (order, expected_fields) in [
        ("", 0),
        ("order=[($0, &AscNullsFirst)], ", 1),
        ("order=[($0, &AscNullsFirst), ($0, &DescNullsLast)], ", 2),
    ] {
        for bounds in ["(_, _)", "(_, &Current)", "(-3, 2)"] {
            let text = plan_text(&format!(
                "count($0) over ({order}range={bounds}, phase=&InitialToResult):i64"
            ));
            let canonical = if bounds == "(_, _)" {
                plan_text(&format!(
                    "count($0) over ({order}phase=&InitialToResult):i64"
                ))
            } else {
                text.clone()
            };
            common::assert_roundtrip_canonical(&canonical, &text);
            let parsed = Parser::parse(&text).unwrap();
            assert_eq!(window(&parsed).bounds_type, BoundsType::Range as i32);
            assert_eq!(window(&parsed).sorts.len(), expected_fields);
        }
    }
}

#[test]
fn compact_bounds_decode_to_expected_proto_fields() {
    for (lower_text, upper_text, lower, upper) in [
        (
            "-3",
            "2",
            bound::Kind::Preceding(bound::Preceding { offset: 3 }),
            bound::Kind::Following(bound::Following { offset: 2 }),
        ),
        (
            "_",
            "&Current",
            bound::Kind::Unbounded(bound::Unbounded {}),
            bound::Kind::CurrentRow(bound::CurrentRow {}),
        ),
        (
            "&Current",
            "_",
            bound::Kind::CurrentRow(bound::CurrentRow {}),
            bound::Kind::Unbounded(bound::Unbounded {}),
        ),
        (
            "1",
            "-2",
            bound::Kind::Following(bound::Following { offset: 1 }),
            bound::Kind::Preceding(bound::Preceding { offset: 2 }),
        ),
        (
            "-9223372036854775807",
            "9223372036854775807",
            bound::Kind::Preceding(bound::Preceding { offset: i64::MAX }),
            bound::Kind::Following(bound::Following { offset: i64::MAX }),
        ),
    ] {
        for (frame, bounds_type) in [("rows", BoundsType::Rows), ("range", BoundsType::Range)] {
            let text = plan_text(&format!(
                "count($0, 1) over (partition=[$0, 42], order=[($0, &AscNullsFirst)], {frame}=({lower_text}, {upper_text}), phase=&IntermediateToResult, invocation=&Distinct):i64?"
            ));
            common::roundtrip_plan(&text);
            let parsed = Parser::parse(&text).unwrap();
            let actual = window(&parsed);
            assert_eq!(actual.lower_bound, Some(bound(lower)));
            assert_eq!(actual.upper_bound, Some(bound(upper)));
            assert_eq!(actual.bounds_type, bounds_type as i32);
            assert_eq!(actual.invocation, AggregationInvocation::Distinct as i32);
        }
    }
}

#[test]
fn phase_and_sort_direction_variants_roundtrip() {
    for phase in [
        "Unspecified",
        "InitialToIntermediate",
        "IntermediateToIntermediate",
        "InitialToResult",
        "IntermediateToResult",
    ] {
        for direction in [
            "AscNullsFirst",
            "AscNullsLast",
            "DescNullsFirst",
            "DescNullsLast",
        ] {
            common::roundtrip_plan(&plan_text(&format!(
                "count($0) over (order=[($0, &{direction})], phase=&{phase}):i64"
            )));
        }
    }
}

#[test]
fn defaults_absent_bounds_and_attribute_order() {
    let canonical = plan_text("count() over (phase=&Unspecified):i64");
    let without_frame =
        plan_text("count() over (phase=&Unspecified, invocation=&All, partition=[], order=[]):i64");
    common::assert_roundtrip_canonical(&canonical, &without_frame);
    common::assert_roundtrip_canonical(
        &canonical,
        &plan_text("count() over (rows=(_, _), phase=&Unspecified):i64"),
    );
    common::assert_roundtrip_canonical(
        &canonical,
        &plan_text("count() over (range=(_, _), phase=&Unspecified):i64"),
    );
    common::assert_roundtrip_canonical(
        &plan_text(
            "count() over (partition=[$0], order=[($0, &AscNullsFirst)], phase=&InitialToResult, invocation=&Distinct):i64",
        ),
        &plan_text(
            "count() over (partition=[$0], order=[($0, &AscNullsFirst)], rows=(_, _), phase=&InitialToResult, invocation=&Distinct):i64",
        ),
    );
    let parsed = Parser::parse(&without_frame).unwrap();
    let unbounded = Some(bound(bound::Kind::Unbounded(bound::Unbounded {})));
    assert_eq!(window(&parsed).bounds_type, BoundsType::Rows as i32);
    assert_eq!(window(&parsed).lower_bound, unbounded);
    assert_eq!(window(&parsed).upper_bound, unbounded);
    assert_eq!(
        window(&parsed).invocation,
        AggregationInvocation::All as i32
    );
    common::roundtrip_plan(&plan_text(
        "count() over (phase=&Unspecified, invocation=&Unspecified):i64",
    ));
    common::assert_roundtrip_canonical(
        &plan_text("count() over (rows=(_, &Current), phase=&InitialToResult):i64"),
        &plan_text("count() over (phase=&InitialToResult, rows=(_, &Current)):i64"),
    );
}

#[test]
fn whitespace_aliases_and_trailing_commas() {
    common::assert_roundtrip_canonical(
        &plan_text(
            "count() over (partition=[$0], order=[($0, &DescNullsFirst)], rows=(-3, &Current), phase=&InitialToResult):i64",
        ),
        &plan_text(
            "count()  over ( partition = [ $0 , ], order = [ ( $0 , &DescNullsFirst ) , ], rows = ( -3 , 0 ), phase = &InitialToResult, invocation = &All, ):i64",
        ),
    );
    common::assert_roundtrip_canonical(
        &plan_text("count() over (rows=(_, &Current), phase=&InitialToResult):i64"),
        &plan_text("count() over(rows=(&Unbounded, &CurrentRow),phase=&InitialToResult):i64"),
    );
    for expression in [
        "count()over(phase=&InitialToResult):i64",
        "count():i64 over (phase=&InitialToResult)",
        "count() over (partition=[$0,,], phase=&InitialToResult):i64",
        "count() over (rows=(-3, 2,), phase=&InitialToResult):i64",
    ] {
        assert!(
            Parser::parse(&plan_text(expression)).is_err(),
            "{expression}"
        );
    }
}

#[test]
fn valid_protobuf_frames_normalize_absent_bounds() {
    let template = Parser::parse(&plan_text(
        "count() over (order=[($0, &AscNullsFirst)], phase=&InitialToResult):i64",
    ))
    .unwrap();
    let unbounded = Some(bound(bound::Kind::Unbounded(bound::Unbounded {})));
    let bounds = [
        None,
        unbounded,
        Some(bound(bound::Kind::CurrentRow(bound::CurrentRow {}))),
        Some(bound(bound::Kind::Preceding(bound::Preceding {
            offset: 3,
        }))),
        Some(bound(bound::Kind::Following(bound::Following {
            offset: 2,
        }))),
    ];
    for bounds_type in [BoundsType::Rows, BoundsType::Range] {
        for lower in bounds {
            for upper in bounds {
                let mut original = template.clone();
                let source = window_mut(&mut original);
                source.bounds_type = bounds_type as i32;
                source.lower_bound = lower;
                source.upper_bound = upper;
                source.phase = AggregationPhase::Unspecified as i32;
                source.invocation = AggregationInvocation::Unspecified as i32;
                let mut expected = source.clone();
                expected.lower_bound = lower.or(unbounded);
                expected.upper_bound = upper.or(unbounded);
                if expected.lower_bound == unbounded && expected.upper_bound == unbounded {
                    expected.bounds_type = BoundsType::Rows as i32;
                }
                let (text, errors) = format(&original);
                assert!(errors.is_empty(), "{errors:?}");
                let reparsed = Parser::parse(&text).unwrap();
                assert_eq!(window(&reparsed), &expected, "{text}");
                assert_eq!(text, format(&reparsed).0);
            }
        }
    }
}

#[test]
fn unspecified_frames_only_allow_unbounded_endpoints() {
    let canonical = plan_text("count() over (phase=&InitialToResult):i64");
    let template = Parser::parse(&canonical).unwrap();
    let unbounded = Some(bound(bound::Kind::Unbounded(bound::Unbounded {})));
    let endpoints = [
        None,
        unbounded,
        Some(bound(bound::Kind::CurrentRow(bound::CurrentRow {}))),
        Some(bound(bound::Kind::Preceding(bound::Preceding {
            offset: 3,
        }))),
        Some(bound(bound::Kind::Following(bound::Following {
            offset: 2,
        }))),
    ];
    for (lower_index, lower) in endpoints.into_iter().enumerate() {
        for (upper_index, upper) in endpoints.into_iter().enumerate() {
            let mut original = template.clone();
            let source = window_mut(&mut original);
            source.bounds_type = BoundsType::Unspecified as i32;
            source.lower_bound = lower;
            source.upper_bound = upper;
            let (text, errors) = format(&original);
            if lower_index < 2 && upper_index < 2 {
                assert!(errors.is_empty(), "{errors:?}");
                assert_eq!(text.trim(), canonical);
                let reparsed = Parser::parse(&text).unwrap();
                assert_eq!(window(&reparsed), window(&template));
            } else {
                assert_eq!(errors.len(), 1, "{errors:?}");
                assert!(
                    errors[0].to_string().contains(
                        "Unspecified window bounds_type requires both bounds to be unbounded"
                    ),
                    "{errors:?}"
                );
            }
        }
    }
}

#[test]
fn nested_and_deeply_nested_calls_with_window_roundtrip() {
    common::roundtrip_plan(&plan_text(
        "count(count() over (phase=&InitialToResult):i64):i64, (count() over (phase=&Unspecified):i64)::?i64?",
    ));
    let mut expression = "count() over (phase=&InitialToResult):i64".to_owned();
    for _ in 0..20 {
        expression = format!("count({expression}):i64");
    }
    common::roundtrip_plan(&plan_text(&expression));
}

#[test]
fn invalid_window_input_reports_contextual_errors() {
    for (attributes, expected) in [
        ("phase=&All", "Unknown phase &All"),
        (
            "phase=&InitialToResult, invocation=&Rows",
            "Unknown invocation &Rows",
        ),
        (
            "phase=&InitialToResult, rows=(&Rows, _)",
            "Expected a signed offset",
        ),
        (
            "phase=&InitialToResult, rows=(9223372036854775808, _)",
            "number too large",
        ),
        (
            "phase=&InitialToResult, rows=(-9223372036854775809, _)",
            "number too small",
        ),
        (
            "phase=&InitialToResult, rows=(-9223372036854775808, &Current)",
            "Preceding offset exceeds i64::MAX",
        ),
        ("", "Missing required phase attribute"),
        ("rows=(_, _)", "Missing required phase attribute"),
        (
            "phase=&InitialToResult, rows=(_, _), rows=(_, _)",
            "Duplicate window attribute rows",
        ),
        (
            "phase=&InitialToResult, range=(_, _), range=(_, _)",
            "Duplicate window attribute range",
        ),
        (
            "phase=&InitialToResult, rows=(_, _), range=(_, _)",
            "Specify only one frame: rows or range",
        ),
    ] {
        let error = Parser::parse(&plan_text(&format!("count() over ({attributes}):i64")))
            .unwrap_err()
            .to_string();
        assert!(error.contains(expected), "{attributes}: {error}");
        assert!(error.contains("WindowFunction"), "{error}");
        assert!(!error.contains("FunctionExpression"), "{error}");
        assert!(!error.contains("window_phase"), "{error}");
    }
    for attribute in [
        "phase=&InitialToResult",
        "invocation=&All",
        "order=[]",
        "partition=[]",
    ] {
        let input = plan_text(&format!(
            "count() over (phase=&InitialToResult, {attribute}, {attribute}):i64"
        ));
        let error = Parser::parse(&input).unwrap_err().to_string();
        let name = attribute.split('=').next().unwrap();
        let expected = format!("Duplicate window attribute {name}");
        assert!(error.contains(&expected), "{error}");
    }
    for attributes in [
        "unknown=42",
        "phase=&InitialToResult, bounds_type=&Rows",
        "phase=&InitialToResult, lower_bound=&Unbounded",
        "phase=&InitialToResult, upper_bound=&Current",
        "phase=&InitialToResult, bounds=(_, _)",
        "phase=&InitialToResult, rows=(preceding(3), following(2))",
        "phase=&InitialToResult, order=[(missing():i64, &AscNullsLast)]",
    ] {
        assert!(Parser::parse(&plan_text(&format!("count() over ({attributes}):i64"))).is_err());
    }
}

#[test]
fn window_in_aggregate_output_is_not_a_measure() {
    let text = format!(
        "{EXTENSIONS}\n\n=== Plan\nRoot[total]\n  Aggregate[_ => count() over (phase=&InitialToResult):i64]\n    Read[events => id:i64]"
    );
    let error = Parser::parse(&text).unwrap_err().to_string();
    assert!(
        error.contains("output expression is not an aggregate measure"),
        "{error}"
    );
}

#[test]
fn window_in_aggregate_output_can_reference_a_grouping_expression() {
    let text = format!(
        "{EXTENSIONS}\n\n=== Plan\nRoot[total]\n  Aggregate[count() over (phase=&InitialToResult):i64 => count() over (phase=&InitialToResult):i64]\n    Read[events => id:i64]"
    );
    common::roundtrip_plan(&text);
}
