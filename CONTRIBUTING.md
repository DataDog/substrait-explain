# Contributing to Substrait-Explain

Welcome! We are glad you are interested in contributing to Substrait-Explain. This guide explains the contribution workflow, review expectations, and development conventions for the repository.

## Contribution & Review Process

### Changes that leave syntax unchanged

Bug fixes that match what [`GRAMMAR.md`](GRAMMAR.md) already documents, refactors, tests, documentation updates, and non-syntax API or CLI changes can go straight to a Pull Request for maintainer review. For larger non-syntax features or non-trivial bug fixes, opening an issue first is recommended to align on scope and approach before coding.

### Changes to text-format syntax

A syntax change is anything that changes the text format documented in [`GRAMMAR.md`](GRAMMAR.md)—or defines behavior `GRAMMAR.md` does not yet cover—including what text the parser accepts, what that text means, or the canonical text the formatter writes (for example, new or changed relations, expressions, literals, types, escaping rules, or header/extension syntax). Making the implementation match what `GRAMMAR.md` already documents is a bug fix, not a syntax change.

Syntax changes must be discussed and agreed on in a GitHub Issue before a PR implementing them can be accepted:

1. **File the issue.** Anyone can open a **Feature Request** (or **Bug Report**) describing the missing Substrait feature or bug, linking the upstream Substrait spec or `.proto` definition and a reproducible example where applicable.
2. **Propose and agree on the syntax in the issue.** Before implementing a syntax change, propose the PEG syntax with text-format examples in the issue (in the issue description or a comment on an existing issue). For detailed grammar edits where inline diff review is helpful, you can also open a `GRAMMAR.md`-only draft PR linked to the issue and build the implementation on that branch once syntax is agreed. Maintainers will discuss and confirm the agreed syntax in a comment.
3. **Open a PR implementing the agreed syntax.** Link the issue and keep `GRAMMAR.md`, `src/parser/expression_grammar.pest`, the parser, the textifier, and round-trip tests in sync as applicable. Once syntax is agreed on in the issue, the implementation PR goes through normal maintainer review. If a PR introduces syntax changes that haven't been discussed yet, we'll pause PR review (or mark it as a draft) while we settle the syntax in an issue.

## Contributing to Code

### New Features

- **Features that add or change text-format syntax:** Start with a **Feature Request** issue and settle the syntax there first (see [Changes to text-format syntax](#changes-to-text-format-syntax)).
- **Non-syntax features (API, CLI, tooling):** We recommend opening a **Feature Request** issue first when scope or design needs discussion, so maintainers can help align the approach and avoid duplicate work.

### Bug Fixes

If you see an open issue labeled `bug` without an active owner, feel free to comment on the issue to let maintainers know you plan to work on it.

- Fixes that make the code match what `GRAMMAR.md` already documents can go directly to a PR.
- If fixing a bug requires changing text-format syntax (such as escaping or literal syntax), settle the syntax with maintainers in the bug's issue (open one if none exists) first.
- For other non-trivial bug fixes, we recommend discussing the approach in an issue first.

### Setting up your development environment

1. **Install Rust**: Install the latest stable version of Rust from [rustup.rs](https://rustup.rs/)
2. **Clone the repository**:
   ```bash
   git clone https://github.com/DataDog/substrait-explain.git
   cd substrait-explain
   ```
3. **Verify setup**: Run `cargo test` to ensure everything works
4. **Install pre-commit hooks**: Run `bash pre-commit.sh install` to automatically format and lint your code
   - This will run `cargo fmt` and `cargo clippy -- -D warnings` automatically on each commit
5. **Useful development commands**:
   ```bash
   just fmt                      # Format code
   just check                    # Run linting and checks
   just fix                      # Format code, auto-fix clippy errors
   just test                     # Run all tests and examples
   cargo test                    # Run Rust tests
   cargo test -- --nocapture     # Run tests with output
   cargo run --example basic_usage
   cargo doc --open              # View documentation
   ```

### Code Style

- Follow Rust conventions and idioms
- Use `cargo fmt` for formatting (enforced by pre-commit hooks)
- Run `cargo clippy` to catch common issues (enforced by pre-commit hooks)
- Add documentation for public APIs, and review them with `cargo doc --open`
- Include tests for new functionality
- **Import organization**: Prefer module-level imports over function-level `use` statements or long inline type references (e.g., `use substrait::proto::RelType;` at module level rather than `substrait::proto::RelType` inline)
- **Structure for local reasoning**: Prefer code that keeps invariants close to the data they describe. Use named intermediate types, trait implementations, or methods when they make parser/textifier behavior easier to understand from signatures and local context. Avoid helper functions whose signatures expose unrelated state or spread one concept across several modules.
- **Pattern matching depth**: Avoid deeply nested pattern matching (if-let chains, match arms). Prefer sequential operations with let-else patterns or early returns for clarity

  ```rust
  // Good: Sequential with let-else
  let Some(root) = plan.relations.first_mut() else {
      return Err("No relations");
  };
  let RelType::Filter(filter) = &root.rel_type else {
      return Err("Expected Filter");
  };

  // Bad: Deeply nested
  if let Some(root) = plan.relations.first_mut() {
      if let RelType::Filter(filter) = &root.rel_type {
          // ... more nesting
      }
  }
  ```

- **Unused parameters**: When refactoring changes behavior, remove parameters that are no longer used rather than prefixing with underscore

### Project-Specific Guidelines

See the overall [Design Philosophy documentation](DESIGN.md) for the project-level design principles and [`GRAMMAR.md`](GRAMMAR.md) for the user-facing syntax contract.

#### Substrait-Specific Development

This project implements Substrait protobuf plan parsing and formatting. See the [official Substrait documentation](https://substrait.io/) for the complete specification, including output mapping rules per relation type.

When implementing or documenting support for a Substrait feature, start from the upstream spec or protobuf definition. Link the relevant reference in the issue or PR, use upstream terminology where it exists, and describe `substrait-explain` text-format choices as representation choices rather than changes to Substrait itself.

##### Project-specific text format patterns

- **Enum textification**: All Substrait enums use `&` prefix in text format (e.g., `&Inner`, `&AscNullsFirst`)
- **Unknown enum handling**: For invalid/unknown enum values, use `Value::Missing(PlanError)` and fallback to reasonable default enum value (usually `UNSPECIFIED`) for processing
- **Readable defaults**: Prefer concise, human-readable text output when it does not lose information. Syntax should make the common case clear while still preserving enough detail to disambiguate Substrait/Protobuf specifics like anchors, signatures, types, and extension references when needed.

#### Error Handling Patterns

This project uses different error handling patterns depending on the context:

##### Pest Parser Context

Unwraps are safe where the grammar enforces the invariants. Always assert that the right rule was used to ensure the same invariants:

```rust
// Pest parse functions should assert the rule matches
fn parse_pair(pair: pest::iterators::Pair<Rule>) -> Self {
    assert_eq!(pair.as_rule(), Self::rule(), "Expected rule {:?}", Self::rule());
    // Now safe to unwrap based on grammar guarantees
    let inner = pair.into_inner().next().unwrap();
    // ... rest of parsing logic
}
```

_Note: Ideally, `pest_derive` would remove the need for unwraps by providing structural types that encode the invariants, ensuring at compile-time the grammar and code remain in sync; however, that functionality does not yet fully exist._

##### Other Parsing Context (e.g., lookups)

These can reasonably fail. For the parser, we error on bad input and attempt to provide good error messages:

```rust
// Handle parsing failures gracefully
let value = input.parse::<i32>().map_err(|_| "Invalid integer")?;
let first = chars.next().ok_or("Expected non-empty input")?;
```

_Note: When parsing with pest, use `pest::Span` and `pest::Error` types to provide clearer error messages about where in the input parsing failed. This helps users understand exactly what went wrong and where._

##### Formatting Context

When going from a Plan to text, our goal is to be lenient: track errors and return them, but also always provide "best-effort" output. Failures should be noted and pushed to an ErrorAccumulator, but processing should continue, with a `!{message}` block in the output:

```rust
// Use Scope::expect for graceful error handling in textification
write!(w, "{}", ctx.expect(relation.input.as_ref()));

// Avoid protobuf field unwraps - they can legitimately be None
let input = relation.input.as_ref().unwrap(); // RISKY

// Better: Use Scope::expect or Scope::failure
write!(w, "{}", ctx.expect(relation.input.as_ref()));
```

**Error accumulation patterns:**

- Use `ctx.expect(option)` to handle missing values with error accumulation
- Use `ctx.failure(error)` to record errors while continuing processing
- Return `PlanError` directly only for unrecoverable parsing failures

##### Test Context

Unwraps and asserts are fine in tests with known-good inputs:

```rust
// Acceptable in test code
let plan = Parser::parse(plan_text).unwrap();
assert!(result.is_ok());
```

##### General Best Practices

- Only use `unwrap`, `expect`, or equivalents when you have validated that the operation cannot fail (e.g., after assertions, in test code, or when grammar guarantees apply)
- Use `unwrap_or` for defaults over `unwrap` when a fallback value is appropriate
- Use `expect` with descriptive messages when unwrap is necessary but could fail
- Return `Result` types for operations that can legitimately fail
- Collect and continue for formatting errors, fail-fast for parsing errors

#### RuleIter Consumption Patterns

`RuleIter` enforces complete consumption via its `Drop` implementation. This can cause assertion failures if validation functions return early before calling `iter.done()`.

**Current workaround:** Extract all data first, then validate:

```rust
// Extract data without validation
let (limit_pair, offset_pair) = /* extract pairs */;
iter.done(); // Call before any early returns

// Then validate using functional patterns
let count_mode = limit_pair.map(|pair| CountMode::parse_pair(extensions, pair)).transpose()?;
```

_Note: The RuleIter interface could be improved to handle this pattern more naturally._

#### Documentation Formatting

##### Rustdoc Markdown Formatting

Since markdown files are included in Rustdoc, use `##` for actual `#` characters in code examples (especially important for Substrait extension syntax). Lines starting with `# ` are hidden in documentation but included for compilation. Run `cargo test --doc` to verify examples compile correctly.

```rust
// Correct: ## becomes # in Substrait syntax
## 10 @  1: add

// Incorrect: # becomes a markdown header
# 10 @  1: add
```

##### Grammar Documentation Best Practices

When working with [`GRAMMAR.md`](GRAMMAR.md):

- Use PEG format with `rule_name := definition` syntax
- Run `cargo test --doc` to verify all code examples compile
- Ensure all referenced identifiers are properly defined somewhere in the grammar
- Treat `GRAMMAR.md` as the user-facing text-format contract. For syntax changes, update the docs, Pest grammar, parser, textifier, and roundtrip tests together so accepted input and produced output stay aligned.
- Describe the user-facing grammar clearly rather than copying Pest syntax directly. Pest-specific details such as `~` for concatenation and `|` for choice belong in `src/parser/expression_grammar.pest`, not in the documentation grammar. The syntax described by `GRAMMAR.md` and the Pest grammar should match; however, naming and/or structuring (e.g. inlining rules) may differ so that `GRAMMAR.md` prioritizes user-facing documentation whereas the Pest grammar must also lead to code generation.

#### Testing Guidelines

**Roundtrip testing**: The most effective validation is parse→format→parse comparison. Parse text to protobuf, format back to text, and verify the output matches the input. See `tests/plan_roundtrip.rs` for examples.

When changing protobuf-to-text behavior, include tests for raw, malformed, older, or partially populated protobuf inputs when relevant. Textification should surface missing or unsupported fields through accumulated errors and `!{...}` output rather than panicking or silently producing text the parser cannot read.

**Assert on expected values, not just properties**: When testing structured output, prefer comparing against concrete expected values rather than only checking lengths or other surface-level properties. Use judgment for deeply nested structures where building a full expected value would be unwieldy — property-based checks are fine there. For example:

```rust
// Good: catches ordering, content, and structural bugs
assert_eq!(result, vec![0, 1, 2]);

// Weaker: only catches missing or extra entries
assert_eq!(result.len(), 3);
```

**TODO**: Add comprehensive edge case testing for invalid enum values, unknown relation types, malformed input, and boundary conditions to ensure graceful error handling.

### Pull Request Process

1. Fork the repository
2. Create a feature branch (`git checkout -b feature-name`)
3. Make your changes
4. Add tests for new functionality
5. Commit your changes with a clear message
   - Pre-commit hooks run formatting and clippy; run `just test` locally or rely on CI for tests and examples
6. Push to the branch (`git push origin feature-name`)
7. Open a Pull Request

**PR Guidelines:**

- Keep changes focused and atomic
- Make the PR title and description match the actual scope. If one diff implements multiple concepts, split it or call out the combined scope explicitly so reviewers can reason about it.
- Use [Conventional Commits](https://www.conventionalcommits.org/) syntax for PR titles, which are automatically compiled into our Changelog.
- Include tests for new functionality.
- Update documentation if needed.
- For public API changes, state whether the change preserves compatibility, intentionally breaks compatibility, or narrows an accidentally exposed internal surface.
- Ensure all CI checks pass
  - You may wish to leave it in 'Draft' form until you validate this
- Provide a clear description of what the PR does
- Link to any related issues (required when implementing text-format syntax changes agreed on in an issue)

### Releases

Releases are automated via [release-plz](https://release-plz.dev/). See
[RELEASING.md](RELEASING.md) for details. Contributors don't need to worry about
version bumping or changelog entries — just use
[conventional commit](https://www.conventionalcommits.org/) messages and the
release automation handles the rest.

## Contributing to Issues

### Feature Requests

Feature Requests should:

- Clearly state the missing feature at a user level.
  - If the feature is support for a particular Substrait feature, describe the Substrait feature in terms of Substrait itself (<https://substrait.io/>), not in terms of language-specific libraries.
- Give a reproducible example wherever possible / reasonable. This should include both the input and commands to reproduce, and the output / errors it produced.
  - For example, a Substrait feature would ideally include a JSON form of a plan with the feature in it, and show the output when running substrait-explain (e.g. the output of `substrait-explain convert ...`).
- (Optional) Possible solutions or proposed syntax, with a recommendation.
  - When proposing a syntax change to implement, share concrete plan examples and trade-offs so maintainers can discuss and confirm the syntax in a comment before a PR is opened.

Example issue: <https://github.com/DataDog/substrait-explain/issues/160>

### Contributing to reporting bugs

If you think you have found a bug in Substrait-Explain, feel free to report it. When creating issues, please include:

- A clear description of the problem
- Steps to reproduce the issue
- Expected vs actual behavior
- For Substrait plan parsing issues, include the plan text or protobuf
- Your Rust version (`rustc --version`)
- Any relevant error messages or stack traces

### Contributing to triaging issues

Triaging issues is a great way to contribute to an open source project. Some actions you can perform on open issues that will help address them sooner:

- **Trying to reproduce the issue**: If you can reproduce the issue following the steps the reporter provided, add a comment specifying that you could reproduce the issue.
- **Finding duplicates**: If there is a bug, there might be a chance that it was already reported in a different issue. If you find an already reported issue that is the same one as the one you are triaging, add a comment with "Duplicate of" followed by the issue number of the original one.
- **Asking the reporter for more information**: Sometimes the reporter of an issue doesn't include enough information to work on the fix, i.e. lack of steps to reproduce, not specifying the affected version, etc. If you find a bug that doesn't have enough information, add a comment tagging the reporter asking for the missing information.

## Questions or Need Help?

If you have questions or need help getting started, feel free to:

- Open an issue for discussion
- Ask questions in the issue tracker
- Check existing issues and pull requests for examples
- Review the [README.md](https://github.com/DataDog/substrait-explain/blob/main/README.md) for usage examples and documentation
