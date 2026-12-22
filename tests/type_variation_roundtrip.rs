use substrait_explain::extensions::examples;
use substrait_explain::{Parser, format_with_registry};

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
fn rejects_bare_variation_suffixes_and_out_of_range_anchors() {
    for suffix in ["[#2]", "[#0]", "[0]", "[packed#4294967296]"] {
        let input = format!("{EXTENSIONS}\n\n=== Plan\nRoot[x]\n  Read[items => x:i64{suffix}]");
        assert!(Parser::parse(&input).is_err(), "{suffix}");
    }
}
