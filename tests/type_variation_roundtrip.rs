use substrait_explain::extensions::examples;
use substrait_explain::{Parser, format_with_registry};

mod common;

const EXTENSIONS: &str = r#"=== Extensions
URNs:
  @  1: extension:example:storage
  @  2: extension:example:other_storage
Types:
  #  7 @  1: custom
Type Variations:
  #  2 @  1: encoded
  #  3 @  2: encoded
  #  4 @  1: packed"#;

#[test]
fn variations_roundtrip_in_schema_types() {
    common::roundtrip_plan(&format!(
        r#"{EXTENSIONS}

=== Plan
Root[a, b, c]
  Read[items => a:i64?[encoded#2], b:list[encoded#3]<i32[packed]>, c:custom[packed]<i64>]"#
    ));
}

#[test]
fn extension_read_schema_roundtrips_with_a_variation() {
    let input = format!(
        r#"{EXTENSIONS}

=== Plan
Root[id]
  Read:Extension[id:i64[packed]]
    + Ext:BlobStoreRead['items']"#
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
fn rejects_zero_variation_suffixes_and_out_of_range_anchors() {
    for suffix in ["[#0]", "[0]", "[packed#4294967296]"] {
        let input = format!(
            r#"{EXTENSIONS}

=== Plan
Root[x]
  Read[items => x:i64{suffix}]"#
        );
        assert!(Parser::parse(&input).is_err(), "{suffix}");
    }
}
