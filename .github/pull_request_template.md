<!--
     For Work In Progress Pull Requests, please use the Draft PR feature,
     see https://github.blog/2019-02-14-introducing-draft-pull-requests/ for further details.

     For a timely review/response, please avoid force-pushing additional
     commits if your PR already received reviews or comments.

     Before submitting a Pull Request, please ensure you've done the following:
     - 📖 Read the contributing guide: https://github.com/DataDog/substrait-explain/blob/main/CONTRIBUTING.md
     - 💬 Any change to the text-format syntax must be discussed and agreed on
       in a corresponding GitHub Issue before a PR can be accepted.
     - 👷‍♀️ Create small PRs.
     - ✅ Provide tests for your changes.
     - 📝 Use Conventional Commits for the PR title and descriptive commit messages.
     - 📗 Update any related documentation and include any relevant screenshots.
-->

## Description

Brief description of what this PR does and why it's needed.

## Type of Change

- [ ] Bug fix
- [ ] New feature
- [ ] Documentation update
- [ ] Example update
- [ ] Other (please describe)

## Syntax Changes

Check one:

- [ ] This PR does not change the text-format syntax
- [ ] All text-format syntax changes in this PR were discussed and agreed on in #(issue number)

## Testing

- [ ] Added tests for new functionality
- [ ] All existing tests pass
- [ ] Ran examples to verify behavior

## Checklist

- [ ] Code follows Rust conventions
- [ ] Documentation updated if needed
- [ ] If syntax changed: `GRAMMAR.md`, Pest grammar, parser, textifier, and round-trip tests are in sync as applicable, and `cargo test --doc` passes
- [ ] No breaking changes (or breaking changes documented)
- [ ] Pre-commit hooks pass

## Related Issues

Related: #(issue number) <!-- Use `Closes #(issue number)` if this PR fully resolves the issue -->
