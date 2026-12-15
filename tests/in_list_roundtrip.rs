use substrait::proto::expression::literal::LiteralType;
use substrait::proto::expression::{Literal, RexType, SingularOrList};
use substrait::proto::{Plan, plan_rel, rel};
use substrait_explain::{Parser, format};

mod common;

fn plan_text(expression: &str) -> String {
    format!(
        "=== Plan\nRoot[matched]\n  Project[{expression}]\n    Read[items => id:i64, other_id:i64]"
    )
}

fn in_list(plan: &mut Plan) -> &mut SingularOrList {
    let Some(plan_rel::RelType::Root(root)) = &mut plan.relations[0].rel_type else {
        panic!("expected Root");
    };
    let Some(rel::RelType::Project(project)) = &mut root.input.as_mut().unwrap().rel_type else {
        panic!("expected Project");
    };
    let Some(RexType::SingularOrList(in_list)) = &mut project.expressions[0].rex_type else {
        panic!("expected SingularOrList");
    };
    in_list
}

#[test]
fn roundtrips_empty_singleton_and_nested_options() {
    for expression in [
        "in_list($0, [])",
        "in_list($0, [10])",
        "in_list(in_list($0, [10, 20]), [false, in_list($0, [30])])",
    ] {
        common::roundtrip_plan(&plan_text(expression));
    }
}

#[test]
fn roundtrips_literal_value_with_literal_and_reference_options() {
    for expression in [
        "in_list(10, [10, 20])",
        "in_list(10, [$0, $1])",
        "in_list(10, [$0, 20])",
    ] {
        common::roundtrip_plan(&plan_text(expression));
    }
}

#[test]
fn preserves_option_order_and_duplicates() {
    let mut plan = Parser::parse(&plan_text("in_list($0, [20, 10, 20])")).unwrap();
    let predicate = in_list(&mut plan);
    assert!(matches!(
        predicate.value.as_ref().unwrap().rex_type,
        Some(RexType::Selection(_))
    ));
    let options = predicate
        .options
        .iter()
        .map(|option| match &option.rex_type {
            Some(RexType::Literal(Literal {
                literal_type: Some(LiteralType::I64(value)),
                ..
            })) => *value,
            other => panic!("expected i64 literal, got {other:?}"),
        })
        .collect::<Vec<_>>();
    assert_eq!(options, [20, 10, 20]);
    let (rendered, errors) = format(&plan);
    assert!(errors.is_empty(), "{errors:?}");
    assert_eq!(Parser::parse(&rendered).unwrap(), plan);
}

#[test]
fn missing_value_is_reported_without_losing_options() {
    let mut plan = Parser::parse(&plan_text("in_list($0, [10])")).unwrap();
    in_list(&mut plan).value = None;

    let (rendered, errors) = format(&plan);
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(rendered.contains(", [10])"), "{rendered}");
}
