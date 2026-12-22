//! The standard `serde`/pbjson JSON encoding used by Rust stores `google.protobuf.Any`
//! fields as `{"typeUrl": "...", "value": "<base64>"}`. Go's `protojson` library uses a
//! different encoding: `{"@type": "...", "field1": val, ...}` where the concrete message's
//! fields are inlined. `serde_json::from_str::<Plan>` fails on Go-produced JSON because it
//! only understands the `typeUrl/value` form.
//!
//! [`prost_reflect::DynamicMessage`] implements the full protobuf JSON mapping spec and
//! handles both forms, as long as the `DescriptorPool` contains the schema for every type
//! URL referenced in the JSON.
//!
//! This module exposes [`build_descriptor_pool`] (to construct
//! the pool, optionally merging in extra descriptor blobs for extension types) and
//! [`parse_json`] (to parse a JSON string into a [`Plan`] using the pool).
//!
//! # Example
//!
//! ```rust,ignore
//! use substrait_explain::json::{build_descriptor_pool, parse_json};
//!
//! static MY_EXT: &[u8] = include_bytes!("my_extensions.bin");
//! let pool = build_descriptor_pool(&[MY_EXT]).unwrap();
//!  // Works with both Go protojson and Rust pbjson encoding.
//! let plan = parse_json(json_str, &pool).unwrap();
//! ```

use std::collections::HashSet;
use std::sync::LazyLock;

use anyhow::Context;
use prost::Message;
use prost_reflect::{DescriptorPool, DynamicMessage, MessageDescriptor};
use prost_types::FileDescriptorSet;
use substrait::proto::expression::Literal;
use substrait::proto::{FILE_DESCRIPTOR_SET, Plan};

/// Build a [`DescriptorPool`] covering the Substrait core schema plus any extra
/// descriptor passed in.
pub fn build_descriptor_pool(extra_descriptors: &[&[u8]]) -> anyhow::Result<DescriptorPool> {
    let mut fds = FileDescriptorSet::decode(FILE_DESCRIPTOR_SET)
        .context("failed to decode substrait core descriptor")?;

    // Descriptor blobs compiled from proto files bundle their transitive dependencies,
    // therefore custom descriptors are likely to have repeat file names
    // such as: google/protobuf/timestamp.proto, google/protobuf/any.proto,
    // which are also present in substrait core protos.
    // DescriptorPool::decode treats duplicate filenames as a hard error.
    // Track filenames already in the set so we can skip duplicates.
    let mut seen: HashSet<String> = fds.file.iter().map(|f| f.name().to_owned()).collect();

    for blob in extra_descriptors {
        let extra =
            FileDescriptorSet::decode(*blob).context("failed to decode extra descriptor")?;
        for f in extra.file {
            if seen.insert(f.name().to_owned()) {
                fds.file.push(f);
            }
        }
    }

    DescriptorPool::decode(fds.encode_to_vec().as_slice())
        .context("failed to build descriptor pool")
}

/// - **Naive** (`{"typeUrl": "...", "value": "<base64>"}`): decoded via
///   `serde_json` and `pbjson`.
///   - This takes the protobuf fields of an `Any` (`type_url`, `value`) and
///     serializes them like it would any other field. This is the 'naive'
///     approach to JSON encoding protobufs; see
///     <https://github.com/influxdata/pbjson/issues/2>
/// - **Standard** (`{"@type": "...", "field": value, ...}`): decoded via
///   `prost-reflect`
///   - `Any` is a Well-Known Type in Protobuf, so in the standard, it has
///     special handling: the protobuf `type_url` should become the JSON `@type`
///     field, and other fields should be inlined. See
///     <https://protobuf.dev/reference/protobuf/google.protobuf/#any>.
///   - This requires the concrete type's schema to be present in `pool`.
///
/// The naive method is tried first (via `serde_json` + `pbjson`); we fall back
/// to `prost-reflect`, which requires descriptors but can decode
/// standards-correct JSON-encoded protobufs.
pub fn parse_json(json: &str, pool: &DescriptorPool) -> anyhow::Result<Plan> {
    // serde handles the parsing of rust pbjson
    if let Ok(plan) = serde_json::from_str::<Plan>(json) {
        return Ok(plan);
    }

    //  prost-reflect's JSON deserializer handles google.protobuf.Any specifically.
    //   DynamicMessage::deserialize implements the proto3 JSON mapping
    //   spec, which encode Any as: { "@type": "type.googleapis.com/pkg.Msg", "field1": val, ... }
    let plan_desc = pool
        .get_message_by_name("substrait.Plan")
        .context("substrait.Plan not found in descriptor pool")?;

    let dyn_msg =
        DynamicMessage::deserialize(plan_desc, &mut serde_json::Deserializer::from_str(json))
            .context("failed to parse JSON as substrait.Plan")?;

    Plan::decode(dyn_msg.encode_to_vec().as_slice())
        .context("failed to decode Plan from dynamic message bytes")
}

fn literal_descriptor() -> &'static MessageDescriptor {
    static DESCRIPTOR: LazyLock<MessageDescriptor> = LazyLock::new(|| {
        build_descriptor_pool(&[])
            .expect("embedded Substrait descriptors must be valid")
            .get_message_by_name("substrait.Expression.Literal")
            .expect("embedded Substrait schema must define Literal")
    });
    &DESCRIPTOR
}

pub(crate) fn parse_literal_json(json: &str) -> anyhow::Result<Literal> {
    if let Ok(literal) = serde_json::from_str(json) {
        return Ok(literal);
    }
    let mut deserializer = serde_json::Deserializer::from_str(json);
    let literal = DynamicMessage::deserialize(literal_descriptor().clone(), &mut deserializer)?;
    deserializer.end()?;
    Ok(literal.transcode_to()?)
}

pub(crate) fn render_literal_json(literal: &Literal) -> serde_json::Result<String> {
    // Expand known Any payloads only when doing so preserves their exact bytes.
    if let Ok(message) = DynamicMessage::decode(
        literal_descriptor().clone(),
        literal.encode_to_vec().as_slice(),
    ) && let Ok(json) = serde_json::to_string(&message)
        && parse_literal_json(&json).is_ok_and(|parsed| parsed == *literal)
    {
        return Ok(json);
    }
    serde_json::to_string(literal)
}
