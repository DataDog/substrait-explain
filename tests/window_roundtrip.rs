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
  Project[count():i64 over (phase=&InitialToResult, invocation=&All, bounds_type=&Rows, lower_bound=&Unbounded, upper_bound=&Unbounded)]
    Read[events => id:i64]
"#;
    common::roundtrip_plan(text);
    let parsed = Parser::parse(text).unwrap();
    let unbounded = Some(Bound {
        kind: Some(bound::Kind::Unbounded(bound::Unbounded {})),
    });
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
  Project[$0, sum($1):i64 over (partitions=($0), sorts=(($2, &AscNullsLast)), phase=&InitialToResult, invocation=&All, bounds_type=&Rows, lower_bound=&Unbounded, upper_bound=&CurrentRow)]
    Read[events => category:string, amount:i64, timestamp:i64]
"#;
    common::roundtrip_plan(text);
}

#[test]
fn partitions_sorts_arguments_and_all_bounds_roundtrip() {
    for (bounds_type, lower, upper) in [
        ("Rows", "preceding(3)", "following(2)"),
        ("Range", "&Unbounded", "&CurrentRow"),
        ("Rows", "&CurrentRow", "&Unbounded"),
        ("Rows", "following(1)", "preceding(2)"),
        (
            "Rows",
            "preceding(9223372036854775807)",
            "following(-9223372036854775808)",
        ),
    ] {
        let text = plan_text(&format!(
            "count($0, 1):i64? over (partitions=($0, 42), sorts=(($0, &AscNullsFirst), ($0, &DescNullsLast)), phase=&IntermediateToResult, invocation=&Distinct, bounds_type=&{bounds_type}, lower_bound={lower}, upper_bound={upper})"
        ));
        common::roundtrip_plan(&text);
        let parsed = Parser::parse(&text).unwrap();
        let (formatted, errors) = format(&parsed);
        assert!(errors.is_empty(), "{errors:?}");
        assert_eq!(window(&parsed), window(&Parser::parse(&formatted).unwrap()));
    }
}

#[test]
fn phase_and_sort_direction_variants_roundtrip() {
    for phase in [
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
                "count($0):i64 over (sorts=(($0, &{direction})), phase=&{phase})"
            )));
        }
    }
}

#[test]
fn defaults_absent_bounds_and_attribute_order() {
    let canonical = plan_text("count():i64 over ()");
    common::assert_roundtrip_canonical(
        &canonical,
        &plan_text(
            "count():i64 over (phase=&Unspecified, invocation=&Unspecified, bounds_type=&Unspecified, partitions=(), sorts=())",
        ),
    );
    let plan = Parser::parse(&canonical).unwrap();
    assert_eq!(window(&plan).lower_bound, None);
    assert_eq!(window(&plan).upper_bound, None);
    common::assert_roundtrip_canonical(
        &plan_text("count():i64 over (phase=&InitialToResult, lower_bound=&CurrentRow)"),
        &plan_text("count():i64 over (lower_bound=&CurrentRow, phase=&InitialToResult)"),
    );
    common::roundtrip_plan(&plan_text("count():i64 over (upper_bound=&Unbounded)"));
}

#[test]
fn nested_window_expression_roundtrip() {
    common::roundtrip_plan(&plan_text(
        "count(count():i64 over ()):i64, (count():i64 over (lower_bound=&CurrentRow))::?i64?",
    ));
}

#[test]
fn deeply_nested_calls_with_window_roundtrip() {
    let mut expression = "count():i64 over ()".to_owned();
    for _ in 0..20 {
        expression = format!("count({expression}):i64");
    }
    common::roundtrip_plan(&plan_text(&expression));
}

#[test]
fn invalid_window_input_reports_errors() {
    for attributes in [
        "phase=&All",
        "invocation=&Rows",
        "bounds_type=&InitialToResult",
        "lower_bound=&Rows",
        "upper_bound=preceding(9223372036854775808)",
        "lower_bound=following(-9223372036854775809)",
        "phase=&All, phase=&All",
        "partitions=(), partitions=()",
        "unknown=42",
        "sorts=((missing():i64, &AscNullsLast))",
    ] {
        let input = plan_text(&format!("count():i64 over ({attributes})"));
        assert!(
            Parser::parse(&input).is_err(),
            "Expected error for {attributes}"
        );
    }
    for attribute in [
        "phase=&InitialToResult",
        "invocation=&All",
        "bounds_type=&Rows",
        "lower_bound=&Unbounded",
        "upper_bound=&CurrentRow",
        "sorts=()",
    ] {
        let input = plan_text(&format!("count():i64 over ({attribute}, {attribute})"));
        let error = Parser::parse(&input).unwrap_err();
        assert!(
            error.to_string().contains("Duplicate window attribute"),
            "{error}"
        );
    }
}
