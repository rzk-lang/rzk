# Typecheck fixtures

Both checkers run every fixture in `test/typecheck/cases/`. Pair `name.rzk` or
`name.rzk.md` with `name.expect.yaml`. For several modules, put `expect.yaml`
in their directory and list the files in checking order under `modules`.
A parse error always fails the test.

## Errors

In [`ill-not-pair-first-unit.rzk`](cases/ill-not-pair-first-unit.rzk), the
third line is `#check first unit : U`. The diagnostic covers `first unit`.

```yaml
status: error
error_tag: TypeErrorNotPair
range: {start: [3, 8], end: [3, 18]}
```

A position is a one-based `[line, column]` pair in the source. The end is
exclusive. Use the parser’s columns, including its tab stops. In a multi-module
fixture, include the file name in the range, e.g.
`{file: bad.rzk, start: [3, 8], end: [3, 15]}`.

By default (`api: strict`), the fixture checks the first error. With
`api: collect`, list every error in reporting order. The list also determines
the expected error count.

```yaml
status: error
api: collect
errors:
  - error_tag: TypeErrorUnify
    range: {start: [7, 6], end: [7, 7]}
  - error_tag: TypeErrorUnify
    range: {start: [13, 6], end: [13, 7]}
```

Each error can override `error_tag` or `range` for NbE with `nbe_error_tag` or
`nbe_range`. For example, in [`ill-rstt-dependent-cube`](cases/ill-rstt-dependent-cube.expect.yaml)
the classic checker reports the declaration and NbE reports the dependent
function type. The optional top-level `message_contains` list checks substrings
of the first classic error message.

## Warnings

Use `status: ok` when typechecking should succeed. Omit `warnings` when the
test is independent of warnings. Use `warnings: []` to require a warning-free
run, or list the expected warnings with their tags and ranges. Order is
immaterial, but repeated warnings count.

```yaml
status: ok
warnings:
  - tag: LargeInductiveTypeWarning
    range: {start: [9, 1], end: [9, 27]}
```

Set `nbe_warnings` to override `warnings` for NbE. Both fields also work in
fixtures that expect an error.

Use the optional `regression_for` list for issue or PR links and short names of
the rules the fixture exercises.
