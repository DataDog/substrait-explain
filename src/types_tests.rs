use std::fmt::{Debug, Display};

use pest::Parser as _;
use substrait::proto::expression::literal::LiteralType;
use substrait::proto::expression::{FieldReference, Literal, ScalarFunction};
use substrait::proto::r#type::{List, Nullability};
use substrait::proto::{Expression, Type};

use crate::extensions::SimpleExtensions;
use crate::extensions::simple::ExtensionKind;
use crate::fixtures::{TestContext, parse_type};
use crate::parser::common::test_support::{Parse, ScopedParse};
use crate::parser::{ExpressionParser, Rule};
use crate::textify::foundation::{ErrorQueue, FormatError, FormatErrorType};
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
    roundtrip_parse::<FieldReference>(&ctx, "$1");
    assert_roundtrip::<ScalarFunction>(&ctx, "foo():i64");
    assert_roundtrip::<Expression>(&ctx, "bar(12):i64");
    assert_roundtrip::<Expression>(&ctx, "foo(bar(12:i16, 18):i64, -4:i16):i64");
    assert_roundtrip::<Expression>(&ctx, "foo($2, bar($5, 18):i64, -4:i16):i64");
}

#[test]
fn list_literals_roundtrip() {
    let ctx = TestContext::new();
    for expression in [
        "[1, 2]",
        "[]:list?<string>",
        "[[1], [2, 3], []:list<i64>]",
        "[[1:i64?, null:i64?], []:list<i64?>]",
        "[null:list?<i64>, [1]?, []:list?<i64>]",
        "[1:i64?, null:i64?]?",
        "[null:i64?, 1:i64?]",
    ] {
        assert_roundtrip::<Literal>(&ctx, expression);
    }
}

#[test]
fn list_literals_preserve_mixed_element_types() {
    let ctx = TestContext::new();
    for expression in [
        "[1, null:i64?]",
        "[1:i64?, null:string?]",
        "[[1], ['x']]",
        "[[1], []:list<i32>]",
        "[[1], [2]?]",
    ] {
        assert_roundtrip::<Literal>(&ctx, expression);
    }
}

#[test]
fn malformed_list_literals_report_diagnostics_and_roundtrip() {
    let ctx = TestContext::new();
    let mixed = "List element 2 has a different scalar type from element 1";
    let empty = "Empty list literal has no element type";

    for (expression, expected_diagnostic) in [
        ("[1, 'x']", mixed),
        ("[1:i32, 2]", mixed),
        ("[1, 2:i64?]", mixed),
        ("[[1, 'x']]", mixed),
        ("['1s':interval_day<0>, '2s':interval_day<3>]", mixed),
        ("[]", empty),
        ("[[1], []]", empty),
    ] {
        let original = Literal::parse(&ctx.extensions, expression).unwrap();
        let (output, errors) = ctx.textify(&original);

        assert_eq!(output, expression);
        let [FormatError::Format(error)] = errors.0.as_slice() else {
            panic!(
                "{expression}: expected one formatter diagnostic, got {:?}",
                errors.0
            );
        };
        assert_eq!(error.error_type, FormatErrorType::InvalidValue);
        assert_eq!(error.lookup.as_deref(), Some("List"));
        assert_eq!(error.description, expected_diagnostic);
        assert_eq!(Literal::parse(&ctx.extensions, &output).unwrap(), original);
    }
}

#[test]
fn list_literal_rejects_unspecified_outer_nullability() {
    assert!(ExpressionParser::parse(Rule::project_relation, "Project[[1]⁉]").is_err());

    let ctx = TestContext::new();
    Literal::parse(&ctx.extensions, "[]:list⁉<i64>").unwrap();
}

#[test]
fn list_literals_report_invalid_element_ascriptions() {
    let ctx = TestContext::new();
    for expression in ["[1:string]", "[1, [2:date]]"] {
        let error = Literal::parse(&ctx.extensions, expression).expect_err(expression);
        assert!(
            error
                .to_string()
                .contains("Invalid type for integer literal"),
            "{error}"
        );
    }
}

#[test]
fn typed_empty_list_preserves_outer_nullability() {
    let ctx = TestContext::new();
    for (nullability, expected) in [
        (Nullability::Required, "[]?:list<i64>"),
        (Nullability::Nullable, "[]?:list?<i64>"),
    ] {
        let original = Literal {
            literal_type: Some(LiteralType::EmptyList(List {
                r#type: Some(Box::new(parse_type("i64"))),
                nullability: nullability as i32,
                type_variation_reference: 0,
            })),
            nullable: true,
            type_variation_reference: 0,
        };

        let (output, errors) = ctx.textify(&original);
        assert_eq!(output, expected);
        let [FormatError::Format(error)] = errors.0.as_slice() else {
            panic!(
                "{expected}: expected one formatter diagnostic, got {:?}",
                errors.0
            );
        };
        assert_eq!(error.error_type, FormatErrorType::InvalidValue);
        assert_eq!(error.lookup.as_deref(), Some("EmptyList.nullable"));
        assert_eq!(Literal::parse(&ctx.extensions, &output).unwrap(), original);
    }
}

#[test]
fn typed_empty_list_preserves_missing_element_type() {
    let ctx = TestContext::new();
    let original = Literal {
        literal_type: Some(LiteralType::EmptyList(List {
            r#type: None,
            nullability: Nullability::Required as i32,
            type_variation_reference: 0,
        })),
        nullable: false,
        type_variation_reference: 0,
    };

    let (output, errors) = ctx.textify(&original);
    assert_eq!(output, "[]:list<>");
    let [FormatError::Format(error)] = errors.0.as_slice() else {
        panic!("expected one formatter diagnostic, got {:?}", errors.0);
    };
    assert_eq!(error.error_type, FormatErrorType::InvalidValue);
    assert_eq!(error.lookup.as_deref(), Some("List.type"));
    assert_eq!(Literal::parse(&ctx.extensions, &output).unwrap(), original);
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
