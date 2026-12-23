use pest::iterators::Pair;
use substrait::proto::r#type::{Kind, Nullability, Parameter};
use substrait::proto::{self, Type};

use super::{ParsePair, Rule, RuleIter, ScopedParsePair, iter_pairs, unwrap_single_pair};
use crate::extensions::SimpleExtensions;
use crate::extensions::simple::{ExtensionKind, MissingReference};
use crate::parser::MessageParseError;

/// Given a name (plain or compound) and an optional anchor, resolve and
/// validate the extension anchor.
///
/// For `Function` kind, delegates to [`SimpleExtensions::resolve_function`]
/// which encapsulates the full base-name fallback logic.
///
/// For other kinds, performs a direct anchor/name validation.
pub(crate) fn get_and_validate_anchor(
    extensions: &SimpleExtensions,
    kind: ExtensionKind,
    anchor: Option<u32>,
    name: &str,
    span: pest::Span,
) -> Result<u32, MessageParseError> {
    if kind == ExtensionKind::Function {
        return extensions
            .resolve_function(name, anchor)
            .map(|r| r.anchor)
            .map_err(|e| {
                MessageParseError::lookup(kind.name(), e, span, "Error resolving function")
            });
    }
    // For non-function kinds, validate the anchor/name pair directly.
    match anchor {
        Some(a) => match extensions.find_by_anchor(kind, a) {
            Err(e) => Err(MessageParseError::lookup(
                kind.name(),
                e,
                span,
                "Error matching name to anchor",
            )),
            Ok((_, stored)) => {
                if stored.full() == name || stored.base() == name {
                    Ok(a)
                } else {
                    Err(MessageParseError::lookup(
                        kind.name(),
                        MissingReference::Mismatched(kind, name.to_string(), a),
                        span,
                        "Error matching name to anchor",
                    ))
                }
            }
        },
        None => extensions.find_by_name(kind, name).map_err(|e| {
            MessageParseError::lookup(kind.name(), e, span, "Error finding extension for name")
        }),
    }
}

impl ParsePair for Nullability {
    fn rule() -> Rule {
        Rule::nullability
    }

    fn message() -> &'static str {
        "Nullability"
    }

    fn parse_pair(pair: Pair<Rule>) -> Self {
        assert_eq!(pair.as_rule(), Rule::nullability);
        match pair.as_str() {
            "?" => Nullability::Nullable,
            "" => Nullability::Required,
            "⁉" => Nullability::Unspecified,
            _ => panic!("Invalid nullability: {}", pair.as_str()),
        }
    }
}

impl ScopedParsePair for Parameter {
    fn rule() -> Rule {
        Rule::parameter
    }

    fn message() -> &'static str {
        "Parameter"
    }

    fn parse_pair(
        extensions: &SimpleExtensions,
        pair: Pair<Rule>,
    ) -> Result<Self, MessageParseError> {
        assert_eq!(pair.as_rule(), Rule::parameter);
        let inner = unwrap_single_pair(pair);
        match inner.as_rule() {
            Rule::r#type => Ok(Parameter {
                parameter: Some(proto::r#type::parameter::Parameter::DataType(
                    Type::parse_pair(extensions, inner)?,
                )),
            }),
            _ => unimplemented!("{:?}", inner.as_rule()),
        }
    }
}

fn parse_type_variation(
    extensions: &SimpleExtensions,
    ty: &mut RuleIter<'_>,
) -> Result<u32, MessageParseError> {
    let Some(variation) = ty.try_pop(Rule::type_variation) else {
        return Ok(0);
    };
    let span = variation.as_span();
    let mut fields = iter_pairs(variation.into_inner());
    let name = fields.try_pop(Rule::identifier);
    let anchor = fields
        .try_pop(Rule::anchor)
        .map(|pair| unwrap_single_pair(pair).as_str().parse::<u32>())
        .transpose()
        .map_err(|error| MessageParseError::invalid("TypeVariation", span, error))?;
    fields.done();

    let Some(name) = name else {
        return anchor.filter(|&anchor| anchor != 0).ok_or_else(|| {
            MessageParseError::invalid(
                "TypeVariation",
                span,
                "omit the suffix for the system-preferred variation",
            )
        });
    };
    get_and_validate_anchor(
        extensions,
        ExtensionKind::TypeVariation,
        anchor,
        name.as_str(),
        span,
    )
}

fn parse_simple_type(
    extensions: &SimpleExtensions,
    pair: Pair<Rule>,
) -> Result<Type, MessageParseError> {
    assert_eq!(pair.as_rule(), Rule::simple_type);
    let mut iter = iter_pairs(pair.into_inner());
    let name = iter.pop(Rule::simple_type_name).as_str();
    let nullability = iter.parse_next::<Nullability>();
    let type_variation_reference = parse_type_variation(extensions, &mut iter)?;
    iter.done();

    let kind = match name {
        "boolean" => Kind::Bool(proto::r#type::Boolean {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "i64" => Kind::I64(proto::r#type::I64 {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "i32" => Kind::I32(proto::r#type::I32 {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "i16" => Kind::I16(proto::r#type::I16 {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "i8" => Kind::I8(proto::r#type::I8 {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "fp32" => Kind::Fp32(proto::r#type::Fp32 {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "fp64" => Kind::Fp64(proto::r#type::Fp64 {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "string" => Kind::String(proto::r#type::String {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "binary" => Kind::Binary(proto::r#type::Binary {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        #[allow(deprecated)]
        "timestamp" => Kind::Timestamp(proto::r#type::Timestamp {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        #[allow(deprecated)]
        "timestamp_tz" => Kind::TimestampTz(proto::r#type::TimestampTz {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "date" => Kind::Date(proto::r#type::Date {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        #[allow(deprecated)]
        "time" => Kind::Time(proto::r#type::Time {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "interval_year" => Kind::IntervalYear(proto::r#type::IntervalYear {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        "uuid" => Kind::Uuid(proto::r#type::Uuid {
            nullability: nullability.into(),
            type_variation_reference,
        }),
        _ => unreachable!("Type {} exists in parser but not implemented in code", name),
    };
    Ok(Type { kind: Some(kind) })
}

fn parse_compound_type(
    extensions: &SimpleExtensions,
    pair: Pair<Rule>,
) -> Result<Type, MessageParseError> {
    assert_eq!(pair.as_rule(), Rule::compound_type);
    let inner = unwrap_single_pair(pair);
    match inner.as_rule() {
        Rule::list_type => parse_list_type(extensions, inner),
        // Rule::map_type => parse_map_type(inner),
        // Rule::struct_type => parse_struct_type(inner),
        Rule::precision_timestamp_tz_type
        | Rule::precision_timestamp_type
        | Rule::precision_time_type => parse_precision_type(extensions, inner),
        Rule::interval_day_type => parse_interval_day_type(extensions, inner),
        _ => unimplemented!("{:?}", inner.as_rule()),
    }
}

/// Parse a sub-second precision type parameter.
///
/// Substrait allows any precision from 0 to 12 on a type, so this stays a plain
/// integer. Narrowing to a precision that a *value* can actually be written at
/// is [`crate::precision::SupportedPrecision`]'s job, and only literals need it.
fn parse_precision(
    precision_pair: Pair<Rule>,
    context: &'static str,
) -> Result<i32, MessageParseError> {
    let precision_span = precision_pair.as_span();
    let precision = precision_pair.as_str().parse::<i32>().ok();
    precision.filter(|p| (0..=12).contains(p)).ok_or_else(|| {
        MessageParseError::invalid(
            context,
            precision_span,
            format!(
                "precision must be between 0 and 12, got {}",
                precision_pair.as_str()
            ),
        )
    })
}

fn parse_precision_type(
    extensions: &SimpleExtensions,
    pair: Pair<Rule>,
) -> Result<Type, MessageParseError> {
    let rule = pair.as_rule();
    let mut iter = iter_pairs(pair.into_inner());
    let nullability = iter.parse_next::<Nullability>();
    let type_variation_reference = parse_type_variation(extensions, &mut iter)?;
    let precision_pair = iter.pop(Rule::integer);
    let precision = parse_precision(precision_pair, "precision time type")?;
    iter.done();
    let kind = match rule {
        Rule::precision_timestamp_type => {
            Kind::PrecisionTimestamp(proto::r#type::PrecisionTimestamp {
                precision,
                nullability: nullability.into(),
                type_variation_reference,
            })
        }
        Rule::precision_timestamp_tz_type => {
            Kind::PrecisionTimestampTz(proto::r#type::PrecisionTimestampTz {
                precision,
                nullability: nullability.into(),
                type_variation_reference,
            })
        }
        Rule::precision_time_type => Kind::PrecisionTime(proto::r#type::PrecisionTime {
            precision,
            nullability: nullability.into(),
            type_variation_reference,
        }),
        _ => unreachable!("parse_precision_type called with rule {:?}", rule),
    };
    Ok(Type { kind: Some(kind) })
}

fn parse_interval_day_type(
    extensions: &SimpleExtensions,
    pair: Pair<Rule>,
) -> Result<Type, MessageParseError> {
    assert_eq!(pair.as_rule(), Rule::interval_day_type);
    let mut iter = iter_pairs(pair.into_inner());
    let nullability = iter.parse_next::<Nullability>();
    let type_variation_reference = parse_type_variation(extensions, &mut iter)?;
    let precision_pair = iter.pop(Rule::integer);
    let precision = parse_precision(precision_pair, "interval day type")?;
    iter.done();
    Ok(Type {
        kind: Some(Kind::IntervalDay(proto::r#type::IntervalDay {
            nullability: nullability.into(),
            type_variation_reference,
            precision: Some(precision),
        })),
    })
}

fn parse_list_type(
    extensions: &SimpleExtensions,
    pair: Pair<Rule>,
) -> Result<Type, MessageParseError> {
    assert_eq!(pair.as_rule(), Rule::list_type);
    let mut iter = iter_pairs(pair.into_inner());
    let nullability = iter.parse_next::<Nullability>();
    let type_variation_reference = parse_type_variation(extensions, &mut iter)?;
    let inner = iter.parse_next_scoped::<Type>(extensions)?;
    iter.done();

    Ok(Type {
        kind: Some(Kind::List(Box::new(proto::r#type::List {
            nullability: nullability.into(),
            r#type: Some(Box::new(inner)),
            type_variation_reference,
        }))),
    })
}

fn parse_parameters(
    extensions: &SimpleExtensions,
    pair: Pair<Rule>,
) -> Result<Vec<Parameter>, MessageParseError> {
    assert_eq!(pair.as_rule(), Rule::parameters);
    let mut iter = iter_pairs(pair.into_inner());
    let mut params = Vec::new();
    while let Some(param) = iter.parse_if_next_scoped::<Parameter>(extensions) {
        params.push(param?);
    }
    iter.done();
    Ok(params)
}

fn parse_user_defined_type(
    extensions: &SimpleExtensions,
    pair: Pair<Rule>,
) -> Result<Type, MessageParseError> {
    let span = pair.as_span();
    assert_eq!(pair.as_rule(), Rule::user_defined_type);
    let mut iter = iter_pairs(pair.into_inner());
    // TODO: quoted names not yet supported — see grammar TODO at user_defined_type
    let name = iter.pop(Rule::identifier).as_str().to_string();
    let anchor = iter
        .try_pop(Rule::anchor)
        .map(|n| unwrap_single_pair(n).as_str().parse::<u32>().unwrap());

    // TODO: Handle urn_anchor; validate that it matches the anchor
    let _urn_anchor = iter
        .try_pop(Rule::urn_anchor)
        .map(|n| unwrap_single_pair(n).as_str().parse::<u32>().unwrap());

    let nullability = iter.parse_next::<Nullability>();
    let type_variation_reference = parse_type_variation(extensions, &mut iter)?;
    let parameters = match iter.try_pop(Rule::parameters) {
        Some(p) => parse_parameters(extensions, p)?,
        None => Vec::new(),
    };
    iter.done();

    let anchor = get_and_validate_anchor(extensions, ExtensionKind::Type, anchor, &name, span)?;

    Ok(Type {
        kind: Some(Kind::UserDefined(proto::r#type::UserDefined {
            type_reference: anchor,
            nullability: nullability.into(),
            type_parameters: parameters,
            type_variation_reference,
        })),
    })
}

impl ScopedParsePair for Type {
    fn rule() -> Rule {
        Rule::r#type
    }

    fn message() -> &'static str {
        "Type"
    }

    fn parse_pair(
        extensions: &SimpleExtensions,
        pair: Pair<Rule>,
    ) -> Result<Self, MessageParseError> {
        assert_eq!(pair.as_rule(), Rule::r#type);
        let inner = unwrap_single_pair(pair);
        match inner.as_rule() {
            Rule::simple_type => parse_simple_type(extensions, inner),
            Rule::compound_type => parse_compound_type(extensions, inner),
            Rule::user_defined_type => parse_user_defined_type(extensions, inner),
            _ => unreachable!(
                "Grammar guarantees type can only be simple_type, compound_type, or user_defined_type, got: {:?}",
                inner.as_rule()
            ),
        }
    }
}

#[cfg(test)]
mod tests {
    use pest::Parser;
    use substrait::proto::r#type::{I64, Kind, Nullability};

    use super::*;
    use crate::parser::ExpressionParser;

    #[test]
    fn test_parse_simple_type() {
        let mut pairs = ExpressionParser::parse(Rule::simple_type, "i64").unwrap();
        let pair = pairs.next().unwrap();
        assert_eq!(pairs.next(), None);
        let t = parse_simple_type(&SimpleExtensions::default(), pair).unwrap();
        assert_eq!(
            t,
            Type {
                kind: Some(Kind::I64(I64 {
                    nullability: Nullability::Required as i32,
                    type_variation_reference: 0,
                })),
            }
        );

        let mut pairs = ExpressionParser::parse(Rule::simple_type, "string?").unwrap();
        let pair = pairs.next().unwrap();
        assert_eq!(pairs.next(), None);
        let t = parse_simple_type(&SimpleExtensions::default(), pair).unwrap();
        assert_eq!(
            t,
            Type {
                kind: Some(Kind::String(proto::r#type::String {
                    nullability: Nullability::Nullable as i32,
                    type_variation_reference: 0,
                })),
            }
        );
    }

    #[test]
    fn test_parse_type() {
        let extensions = SimpleExtensions::default();
        let mut pairs = ExpressionParser::parse(Rule::r#type, "i64").unwrap();
        let pair = pairs.next().unwrap();
        assert_eq!(pairs.next(), None);
        let t = Type::parse_pair(&extensions, pair).unwrap();
        assert_eq!(
            t,
            Type {
                kind: Some(Kind::I64(I64 {
                    nullability: Nullability::Required as i32,
                    type_variation_reference: 0,
                }))
            }
        );
    }

    #[test]
    fn test_parse_list_type() {
        let extensions = SimpleExtensions::default();
        let mut pairs = ExpressionParser::parse(Rule::list_type, "list<i64>").unwrap();
        let pair = pairs.next().unwrap();
        assert_eq!(pairs.next(), None);
        let t = parse_list_type(&extensions, pair).unwrap();
        assert_eq!(
            t,
            Type {
                kind: Some(Kind::List(Box::new(proto::r#type::List {
                    nullability: Nullability::Required as i32,
                    r#type: Some(Box::new(Type {
                        kind: Some(Kind::I64(I64 {
                            nullability: Nullability::Required as i32,
                            type_variation_reference: 0,
                        }))
                    })),
                    type_variation_reference: 0,
                })))
            }
        );
    }

    #[test]
    fn test_parse_interval_day_type() {
        for (input, nullability, precision) in [
            ("interval_day<9>", Nullability::Required, 9),
            ("interval_day?<6>", Nullability::Nullable, 6),
        ] {
            let mut pairs = ExpressionParser::parse(Rule::interval_day_type, input).unwrap();
            let pair = pairs.next().unwrap();
            assert_eq!(pairs.next(), None);
            let t = parse_interval_day_type(&SimpleExtensions::default(), pair).unwrap();
            assert_eq!(
                t,
                Type {
                    kind: Some(Kind::IntervalDay(proto::r#type::IntervalDay {
                        nullability: nullability as i32,
                        type_variation_reference: 0,
                        precision: Some(precision),
                    })),
                },
                "input: {input}"
            );
        }
    }

    #[test]
    fn test_parse_interval_day_type_invalid_precision() {
        for input in ["interval_day<13>", "interval_day<-1>"] {
            let mut pairs = ExpressionParser::parse(Rule::interval_day_type, input).unwrap();
            let pair = pairs.next().unwrap();
            assert_eq!(pairs.next(), None);
            assert!(
                parse_interval_day_type(&SimpleExtensions::default(), pair).is_err(),
                "input: {input}"
            );
        }
    }

    #[test]
    fn test_parse_parameters() {
        let extensions = SimpleExtensions::default();
        let mut pairs = ExpressionParser::parse(Rule::parameters, "<i64?,string>").unwrap();
        let pair = pairs.next().unwrap();
        assert_eq!(pairs.next(), None);
        let t = parse_parameters(&extensions, pair).unwrap();
        assert_eq!(
            t,
            vec![
                Parameter {
                    parameter: Some(proto::r#type::parameter::Parameter::DataType(Type {
                        kind: Some(Kind::I64(proto::r#type::I64 {
                            nullability: Nullability::Nullable as i32,
                            type_variation_reference: 0,
                        })),
                    })),
                },
                Parameter {
                    parameter: Some(proto::r#type::parameter::Parameter::DataType(Type {
                        kind: Some(Kind::String(proto::r#type::String {
                            nullability: Nullability::Required as i32,
                            type_variation_reference: 0,
                        })),
                    })),
                },
            ]
        );
    }

    #[test]
    fn test_udts() {
        let mut extensions = SimpleExtensions::default();
        extensions
            .add_extension_urn("some_source".to_string(), 4)
            .unwrap();
        extensions
            .add_extension(ExtensionKind::Type, 4, 42, "udt".to_string())
            .unwrap();
        let mut pairs = ExpressionParser::parse(Rule::user_defined_type, "udt#42<i64?>").unwrap();
        let pair = pairs.next().unwrap();
        assert_eq!(pairs.next(), None);

        let t = parse_user_defined_type(&extensions, pair).unwrap();
        assert_eq!(
            t,
            Type {
                kind: Some(Kind::UserDefined(proto::r#type::UserDefined {
                    type_reference: 42,
                    type_variation_reference: 0,
                    nullability: Nullability::Required as i32,
                    type_parameters: vec![Parameter {
                        parameter: Some(proto::r#type::parameter::Parameter::DataType(Type {
                            kind: Some(Kind::I64(proto::r#type::I64 {
                                nullability: Nullability::Nullable as i32,
                                type_variation_reference: 0,
                            })),
                        })),
                    }],
                }))
            }
        );
    }

    #[test]
    fn test_udts_with_u_prefix() {
        // Extensions declared with "u!" prefix (e.g. "# 7 @ 4: u!json") normalize to
        // bare name at storage time. Both "u!json" and "json" in the plan resolve to the
        // same anchor.
        let mut extensions = SimpleExtensions::default();
        extensions
            .add_extension_urn("some_source".to_string(), 4)
            .unwrap();
        extensions
            .add_extension(ExtensionKind::Type, 4, 7, "u!json".to_string())
            .unwrap();

        // Plan uses u! prefix with explicit anchor
        let pair = ExpressionParser::parse(Rule::user_defined_type, "u!json#7")
            .unwrap()
            .next()
            .unwrap();
        let t = parse_user_defined_type(&extensions, pair).unwrap();
        assert_eq!(
            t,
            Type {
                kind: Some(Kind::UserDefined(proto::r#type::UserDefined {
                    type_reference: 7,
                    type_variation_reference: 0,
                    nullability: Nullability::Required as i32,
                    type_parameters: vec![],
                }))
            }
        );

        // Plan uses bare name — also resolves to the same anchor
        let pair = ExpressionParser::parse(Rule::user_defined_type, "json?")
            .unwrap()
            .next()
            .unwrap();
        let t = parse_user_defined_type(&extensions, pair).unwrap();
        assert_eq!(
            t,
            Type {
                kind: Some(Kind::UserDefined(proto::r#type::UserDefined {
                    type_reference: 7,
                    type_variation_reference: 0,
                    nullability: Nullability::Nullable as i32,
                    type_parameters: vec![],
                }))
            }
        );

        // Plan uses u! prefix with no anchor — anchor-free lookup must strip u! and find the type
        let pair = ExpressionParser::parse(Rule::user_defined_type, "u!json")
            .unwrap()
            .next()
            .unwrap();
        let t = parse_user_defined_type(&extensions, pair).unwrap();
        assert_eq!(
            t,
            Type {
                kind: Some(Kind::UserDefined(proto::r#type::UserDefined {
                    type_reference: 7,
                    type_variation_reference: 0,
                    nullability: Nullability::Required as i32,
                    type_parameters: vec![],
                }))
            }
        );
    }

    #[test]
    fn test_udt_u_prefix_matches_plain_registration() {
        // Extension registered without "u!" and plan uses "u!json" — must succeed.
        let mut extensions = SimpleExtensions::default();
        extensions.add_extension_urn("src".to_string(), 1).unwrap();
        extensions
            .add_extension(ExtensionKind::Type, 1, 3, "json".to_string())
            .unwrap();

        let pair = ExpressionParser::parse(Rule::user_defined_type, "u!json")
            .unwrap()
            .next()
            .unwrap();
        let t = parse_user_defined_type(&extensions, pair).unwrap();
        assert_eq!(
            t.kind,
            Some(Kind::UserDefined(proto::r#type::UserDefined {
                type_reference: 3,
                type_variation_reference: 0,
                nullability: Nullability::Required as i32,
                type_parameters: vec![],
            }))
        );
    }

    #[test]
    fn test_udt_plain_matches_u_prefix_registration() {
        // Extension registered with "u!" prefix and plan uses bare "json" — must succeed.
        let mut extensions = SimpleExtensions::default();
        extensions.add_extension_urn("src".to_string(), 1).unwrap();
        extensions
            .add_extension(ExtensionKind::Type, 1, 3, "u!json".to_string())
            .unwrap();

        let pair = ExpressionParser::parse(Rule::user_defined_type, "json")
            .unwrap()
            .next()
            .unwrap();
        let t = parse_user_defined_type(&extensions, pair).unwrap();
        assert_eq!(
            t.kind,
            Some(Kind::UserDefined(proto::r#type::UserDefined {
                type_reference: 3,
                type_variation_reference: 0,
                nullability: Nullability::Required as i32,
                type_parameters: vec![],
            }))
        );
    }
}
