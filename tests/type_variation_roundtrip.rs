use substrait::proto::r#type::Kind;
use substrait_explain::extensions::examples;
use substrait_explain::{Parser, format, format_with_registry};

mod common;

const EXTENSIONS: &str = "=== Extensions\nURNs:\n  @  1: extension:example:storage\n  @  2: extension:example:other_storage\nTypes:\n  #  7 @  1: custom\nType Variations:\n  #  2 @  1: encoded\n  #  3 @  2: encoded\n  #  4 @  1: packed";

#[test]
fn variations_roundtrip_in_schema_types() {
    common::roundtrip_plan(&format!(
        "{EXTENSIONS}\n\n=== Plan\nRoot[a, b, c]\n  Read[items => a:i64?[encoded#2], b:list[encoded#3]<i32[packed]>, c:custom[packed]<i64>]"
    ));
}

#[test]
fn extension_read_schema_roundtrips_with_a_variation() {
    let input = format!(
        "{EXTENSIONS}\n\n=== Plan\nRoot[id]\n  Read:Extension[id:i64[packed]]\n    + Ext:BlobStoreRead['items']"
    );
    let registry = examples::registry();
    let parse = |text: &str| {
        Parser::new()
            .with_extension_registry(registry.clone())
            .parse_plan(text)
            .unwrap()
    };
    let plan = parse(&input);
    let (rendered, warnings) = format_with_registry(&plan, &Default::default(), &registry);
    assert!(warnings.is_empty(), "{warnings:?}");
    assert_eq!(rendered.trim(), input);
    assert_eq!(parse(&rendered), plan);
}

#[test]
fn explicit_default_canonicalizes_to_no_variation() {
    common::assert_roundtrip_canonical(
        "=== Plan\nRoot[x]\n  Read[items => x:i64]",
        "=== Plan\nRoot[x]\n  Read[items => x:i64[0]]",
    );
    let Some(Kind::I64(ty)) = common::parse_type("i64[#0]").kind else {
        panic!("expected i64");
    };
    assert_eq!(ty.type_variation_reference, 0);
}

#[test]
fn missing_declaration_keeps_its_anchor_and_reports_a_warning() {
    let input = "=== Plan\nRoot[x]\n  Read[items => x:i64[#17]]";
    let plan = Parser::parse(input).unwrap();
    let (rendered, warnings) = format(&plan);
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert_eq!(rendered.trim(), input);
    assert_eq!(Parser::parse(&rendered).unwrap(), plan);
}

#[test]
fn out_of_range_variation_returns_a_parse_error() {
    assert!(Parser::parse("=== Plan\nRoot[x]\n  Read[items => x:i64[#4294967296]]").is_err());
}
