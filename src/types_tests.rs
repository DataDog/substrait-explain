use std::fmt::{Debug, Display};

use substrait::proto::expression::literal::{Decimal, LiteralType};
use substrait::proto::expression::{FieldReference, Literal, ScalarFunction};
use substrait::proto::{Expression, Type};

use crate::extensions::SimpleExtensions;
use crate::extensions::simple::ExtensionKind;
use crate::fixtures::TestContext;
use crate::parser::common::test_support::{Parse, ScopedParse};
use crate::textify::foundation::ErrorQueue;
use crate::textify::{OutputOptions, Textify};

/// Helper function to parse and check for errors, panicking if either fails
fn must_parse<T, E: Display>(result: Result<T, E>, input: &str) -> T {
    let errors = ErrorQueue::default();
    let t = match result {
        Ok(t) => t,
        Err(e) => {
            println!("Error parsing {input}:\n{e}");
            panic!("{}", e);
        }
    };
    errors.errs().expect("Failure while parsing");
    t
}

fn roundtrip_parse<T: Parse + Textify + Debug>(ctx: &TestContext, input: &str) {
    let t = must_parse(T::parse(input), input);

    let actual = ctx.textify_no_errors(&t);
    assert_eq!(actual, input);
}

fn assert_roundtrip<T: ScopedParse + Textify + Debug>(ctx: &TestContext, input: &str) {
    let t = must_parse(T::parse(&ctx.extensions, input), input);

    let actual = ctx.textify_no_errors(&t);
    assert_eq!(actual, input);
}

fn roundtrip_with_simple_output<T: ScopedParse + Textify + Debug>(
    extensions: SimpleExtensions,
    verbose: &str,
    simple: &str,
) {
    let ctx1 = TestContext {
        options: OutputOptions::verbose(),
        extensions,
        extension_registry: Default::default(),
    };

    let t = must_parse(T::parse(&ctx1.extensions, verbose), verbose);

    let actual = ctx1.textify_no_errors(&t);
    assert_eq!(
        actual, verbose,
        "Expected verbose output: {verbose}, Actual: {actual}"
    );

    let ctx2 = TestContext {
        options: OutputOptions::default(),
        extensions: ctx1.extensions,
        extension_registry: Default::default(),
    };

    let actual = ctx2.textify_no_errors(&t);
    assert_eq!(
        actual, simple,
        "Expected simple output: {simple}, Actual: {actual}"
    );
}

#[test]
fn test_types() {
    let options = OutputOptions::verbose();
    let mut extensions = SimpleExtensions::default();
    extensions
        .add_extension_urn("some_source".to_string(), 4)
        .unwrap();
    extensions
        .add_extension(ExtensionKind::Type, 4, 12, "MyType".to_string())
        .unwrap();

    let ctx = TestContext {
        options,
        extensions,
        extension_registry: Default::default(),
    };

    assert_roundtrip::<Type>(&ctx, "i32");
    assert_roundtrip::<Type>(&ctx, "i32?");

    // Test new simple types added in issue #20
    assert_roundtrip::<Type>(&ctx, "binary");
    assert_roundtrip::<Type>(&ctx, "binary?");
    assert_roundtrip::<Type>(&ctx, "timestamp");
    assert_roundtrip::<Type>(&ctx, "timestamp?");
    assert_roundtrip::<Type>(&ctx, "timestamp_tz");
    assert_roundtrip::<Type>(&ctx, "timestamp_tz?");
    assert_roundtrip::<Type>(&ctx, "date");
    assert_roundtrip::<Type>(&ctx, "date?");
    assert_roundtrip::<Type>(&ctx, "time");
    assert_roundtrip::<Type>(&ctx, "time?");
    assert_roundtrip::<Type>(&ctx, "interval_year");
    assert_roundtrip::<Type>(&ctx, "interval_year?");
    assert_roundtrip::<Type>(&ctx, "interval_day<9>");
    assert_roundtrip::<Type>(&ctx, "interval_day?<6>");
    assert_roundtrip::<Type>(&ctx, "interval_day?<0>");
    assert_roundtrip::<Type>(&ctx, "decimal?<8, 2>");
    assert_roundtrip::<Type>(&ctx, "uuid");
    assert_roundtrip::<Type>(&ctx, "uuid?");

    assert_roundtrip::<Type>(&ctx, "MyType#12");
    assert_roundtrip::<Type>(&ctx, "MyType#12?");
    assert_roundtrip::<Type>(&ctx, "MyType#12<i32>");
    assert_roundtrip::<Type>(&ctx, "MyType#12<i32?>");

    assert_roundtrip::<Type>(&ctx, "MyType#12<i32, string?>");
    assert_roundtrip::<Type>(&ctx, "MyType#12?<i32, string?>");

    assert_roundtrip::<Type>(&ctx, "precisiontimestamp<9>");
    assert_roundtrip::<Type>(&ctx, "precisiontimestamp?<9>");
    assert_roundtrip::<Type>(&ctx, "precisiontimestamptz<6>");
    assert_roundtrip::<Type>(&ctx, "precisiontimestamptz?<6>");
    assert_roundtrip::<Type>(&ctx, "precisiontime<3>");
    assert_roundtrip::<Type>(&ctx, "precisiontime?<3>");
}

#[test]
fn test_expression() {
    let options = OutputOptions::default();
    let mut extensions = SimpleExtensions::default();
    extensions
        .add_extension_urn("some_source".to_string(), 4)
        .unwrap();
    extensions
        .add_extension(ExtensionKind::Function, 4, 12, "foo".to_string())
        .unwrap();
    extensions
        .add_extension(ExtensionKind::Function, 4, 14, "bar".to_string())
        .unwrap();

    let ctx = TestContext {
        options,
        extensions,
        extension_registry: Default::default(),
    };

    assert_roundtrip::<Literal>(&ctx, "12");
    assert_roundtrip::<Literal>(&ctx, "12:i32");

    assert_roundtrip::<Literal>(
        &ctx,
        "'2023-01-01T12:00:00.123456789':precisiontimestamp<9>",
    );
    assert_roundtrip::<Literal>(
        &ctx,
        "'2023-01-01T12:00:00.123456789':precisiontimestamp?<9>",
    );
    assert_roundtrip::<Literal>(&ctx, "'2023-01-01T12:00:00.123':precisiontimestamptz<3>");
    assert_roundtrip::<Literal>(&ctx, "'2023-01-01T12:00:00.123':precisiontimestamptz?<3>");
    assert_roundtrip::<Literal>(&ctx, "'14:30:45.123456':precisiontime<6>");
    assert_roundtrip::<Literal>(&ctx, "'14:30:45.123456':precisiontime?<6>");

    // Precision 0 (seconds, no fractional part) for all three kinds.
    assert_roundtrip::<Literal>(&ctx, "'2023-01-01T12:00:00':precisiontimestamp<0>");
    assert_roundtrip::<Literal>(&ctx, "'2023-01-01T12:00:00':precisiontimestamptz<0>");
    assert_roundtrip::<Literal>(&ctx, "'14:30:45':precisiontime<0>");

    assert_roundtrip::<Literal>(&ctx, "'5d':interval_day<0>");
    assert_roundtrip::<Literal>(&ctx, "'5d':interval_day<9>");
    assert_roundtrip::<Literal>(&ctx, "'4d 5s':interval_day<6>");
    assert_roundtrip::<Literal>(&ctx, "'123456789ns':interval_day<9>");
    assert_roundtrip::<Literal>(&ctx, "'5d 3s 100ms':interval_day<3>");
    assert_roundtrip::<Literal>(&ctx, "'-5d 3s':interval_day<0>");
    assert_roundtrip::<Literal>(&ctx, "'0s':interval_day<0>");
    assert_roundtrip::<Literal>(&ctx, "'5d':interval_day?<6>");

    for input in [
        "'123':decimal<12, 0>",
        "'0.0':decimal<1, 1>",
        "'99999999999999999999999999999999999999':decimal<38, 0>",
        "'0.00000000000000000000000000000000000001':decimal<38, 38>",
    ] {
        assert_roundtrip::<Literal>(&ctx, input);
    }

    roundtrip_parse::<FieldReference>(&ctx, "$1");
    assert_roundtrip::<ScalarFunction>(&ctx, "foo():i64");
    assert_roundtrip::<Expression>(&ctx, "bar(12):i64");
    assert_roundtrip::<Expression>(&ctx, "foo(bar(12:i16, 18):i64, -4:i16):i64");
    assert_roundtrip::<Expression>(&ctx, "foo($2, bar($5, 18):i64, -4:i16):i64");
}

#[test]
fn decimal_literal_preserves_protobuf_payload() {
    let ctx = TestContext::new();
    let input = "'-12.3':decimal?<8, 3>";
    let literal = must_parse(Literal::parse(&ctx.extensions, input), input);
    assert_eq!(
        literal.literal_type,
        Some(LiteralType::Decimal(Decimal {
            value: (-12_300_i128).to_le_bytes().to_vec(),
            precision: 8,
            scale: 3,
        }))
    );

    let rendered = ctx.textify_no_errors(&literal);
    assert_eq!(rendered, "'-12.300':decimal?<8, 3>");
    assert_eq!(
        must_parse(Literal::parse(&ctx.extensions, &rendered), &rendered),
        literal
    );
}

#[test]
fn decimal_literals_reject_unrepresentable_values() {
    let ctx = TestContext::new();
    for input in [
        "'1.234':decimal<6, 2>",
        "'1.2.3':decimal<6, 2>",
        "'1e2147483647':decimal<38, 0>",
        "'170141183460469231731687303715884105728':decimal<38, 0>",
    ] {
        let error = Literal::parse(&ctx.extensions, input).expect_err(input);
        assert!(
            error.to_string().contains("representable at scale"),
            "{error}"
        );
    }
}

#[test]
fn decimal_values_roundtrip_with_diagnostics() {
    let ctx = TestContext::new();
    for (input, diagnostic) in [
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
        let literal = must_parse(Literal::parse(&ctx.extensions, input), input);
        let (text, errors) = ctx.textify(&literal);
        assert_eq!(text, input);
        assert_eq!(
            must_parse(Literal::parse(&ctx.extensions, &text), &text),
            literal
        );
        let [error] = errors.0.as_slice() else {
            panic!("expected one formatting diagnostic, got {errors:?}");
        };
        assert!(error.to_string().contains(diagnostic), "{error}");
    }
}

#[test]
fn decimal_formatter_reports_invalid_value_bytes() {
    let literal = Literal {
        literal_type: Some(LiteralType::Decimal(Decimal {
            value: vec![0; 15],
            precision: 8,
            scale: 2,
        })),
        nullable: false,
        type_variation_reference: 0,
    };
    let (_, errors) = TestContext::new().textify(&literal);
    let [error] = errors.0.as_slice() else {
        panic!("expected one formatting error, got {errors:?}");
    };
    assert!(
        error.to_string().contains("expected 16 value bytes"),
        "{error}"
    );
}

#[test]
fn test_verbose_and_simple_output() {
    let mut extensions = SimpleExtensions::default();
    extensions
        .add_extension_urn("some_source".to_string(), 4)
        .unwrap();
    extensions
        .add_extension(ExtensionKind::Function, 4, 12, "foo".to_string())
        .unwrap();
    extensions
        .add_extension(ExtensionKind::Function, 4, 14, "bar".to_string())
        .unwrap();

    roundtrip_with_simple_output::<ScalarFunction>(extensions.clone(), "foo#12():i64", "foo():i64");
    // Check type is always included in output
    roundtrip_with_simple_output::<ScalarFunction>(
        extensions.clone(),
        "foo#12(3:i32, 5:i64):i64",
        "foo(3:i32, 5):i64",
    );
    roundtrip_with_simple_output::<ScalarFunction>(
        extensions.clone(),
        "foo#12(bar#14(5:i64, $2):i64):i64",
        "foo(bar(5, $2):i64):i64",
    );
}
