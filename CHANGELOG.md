# Changelog

`monk` uses [PVP Versioning][1].
The changelog is available [on GitHub][2].

## Unreleased

* Replace generated Python support with native Fish and the compiled Rust
  `monk-runtime`, using a versioned byte protocol and typed operations. Add
  `--runtime` selection and `--managed` executable bundling.
* Extend arithmetic loops, byte ANSI quotes, comma brace products, bounded
  parameter modifiers, scalar append, owned shifts and fixed-arity conditions.
  Preserve zero-field source argument inheritance and loop failure facts.
* Add an explicit stable directory contract and sourceable caller-contract
  version 2 permissions for cwd, PWD, OLDPWD and directory-stack effects.
* Fold and batch proved arithmetic, intern helper implementations and remove
  unused state before admission. Expose structural materialization statistics;
  preserve child scripts structurally until rendering.
* Remove the `Monk.AST` re-export module; import `Language.Fish.DSL` instead.
* Index Fish DSL commands by grammar, check executable and variable names, and
  remove the `readWrite` redirect. See the migration guide.
* Split the package into private foundation, host, compiler and publication
  libraries, and replace the Python tooling with `monk-tool`.
* Replace the best-effort translator with one private semantic and admitted
  materialization pipeline. Unsupported inputs return diagnostics without
  executable output in both normal and strict mode.
* Replace Boolean-only configuration with translation policy, target profile,
  entry mode and a versioned sourceable caller contract. Named approximations
  require explicit selection. See the migration guide.
* Preserve source occurrence identity, expansion cardinality and evaluation
  regions; use bounded signed 64-bit arithmetic primitives, definite command
  dispatch, owned source return boundaries and isolated child execution.
* Make translation results, source graphs and output bundles opaque. Keep the
  structural Fish DSL public and the renderer private. Remove superseded
  semantic walkers and rewrites.
* Add typed runtime capabilities and output-phase failures. Retain every use's
  reason and source range when deduplicating requirements by program.
* Stage managed immutable output generations, pin references, serialize
  publishers, and atomically replace the entry with explicit recovery results.
* Preserve the eleven zero-diagnostic main counterexamples, add generated and
  focused differential regressions, and classify excluded syntax explicitly.
  The roadmap records known defects and unverified platforms.
* Bound package dependencies and make warnings-as-errors a development flag.
  Add pinned reference runtimes, compiler/runtime CI matrices, abstraction
  controls, parity manifests and unpacked-source build/install checks.

## 0.0.0.0

* Initially created.

[1]: https://pvp.haskell.org
[2]: https://github.com/eessmann/monk/releases
