# Setting up an Rzk project

List the source files in `rzk.yaml` in dependency order. For example, if the files in `proofs/` use definitions from `base.rzk`, put `base.rzk` first.

```yaml
include:
  - base.rzk
  - proofs/*.rzk
```

Rzk processes the patterns in order and sorts the files matching each pattern by path. Relative paths start in the directory containing the project file.

In that directory, run `rzk typecheck` or `rzk format --check`. To select a different project file or run from another directory, use `--rzk-yaml` without positional file arguments.

```sh
rzk typecheck --rzk-yaml=examples/rzk.yaml
rzk format --check --rzk-yaml=examples/rzk.yaml
```

See the [project template](https://github.com/rzk-lang/rzk-project-template) and [sHoTT](https://github.com/rzk-lang/sHoTT) for an example with generated documentation.
