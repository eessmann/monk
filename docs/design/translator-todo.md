# Translator roadmap

What the translator does today, what is known to be wrong, and what is still
unverified. The [semantic audit](translator-audit.md) defines the supported
envelope and the [architecture](architecture.md) names the owning modules.

## Implemented

| Area | Behavior and boundary |
| --- | --- |
| Build | Cargo builds the Rust 2024 runtime on pinned nightly 2026-09-23. Devenv runs Cargo and the Simple Cabal build. GHC 9.14.1 is the default compiler and GHC 9.12.2 the compatibility lane. |
| Semantic admission | One private semantic plan classifies exact behavior, named opt-in approximations and rejections. `Monk.Compiler.Admission` owns every whole-artifact decision. There is no Bash interpreter or legacy fallback. |
| Runtime ABI 2 | `bash53-i64`, ABI metadata generated from `protocol/abi2.tsv`, raw byte framing, original-stream capture, typed descriptor ownership, prepared launches and immutable provider capture. Haskell keeps the pure integer specification for folding and differential tests. |
| Selective supervision | Proven scalar, control and function programs use native Fish directly. A session owner handles user descriptors, child identities, pipelines, background lifetime and waiting when required. |
| Words and arithmetic | Quote-aware field cardinality, IFS and pathname expansion, lazy effects and pattern regions; signed-64 operator trees with ordered updates and context-specific errors. |
| Functions and sources | Definite finite dispatch, compatible dynamic local storage, invocation-time redirects, immutable acyclic sources and finite compile-time-parsed `eval`. |
| Input and arrays | Ordered opens, duplication and closure, scoped descriptors, here input, admitted `read` flags, dense indexed arrays and child snapshots. |
| Jobs and process substitution | Owned background PIDs and cached wait status; concurrent pipe endpoints with explicit leases. |
| Callbacks | Compiled standalone EXIT/ERR handlers with live scalar reads. |
| Directories | `cd`, `pwd`, `pushd` and `popd` under an explicit stable-directory contract. |
| Caller contract | Sourceable output owns return, status and argv boundaries and declares scalar, function and directory permissions. |
| Publication | Captured provider images, verified immutable generations, one atomic entry replacement and observed-entry recovery. |

An implemented form is not a promise about every operand or context. See the
[execution profile](execution-profile.md) and
[constructor policy](shellcheck-syntax-inventory.md) for the restrictions.

## Known defects

- The native fast path captures the runtime provider with NUL-delimited reads
  but does not report the `NulDelimitedCapture` Fish requirement.
- When the native helper itself fails during a numeric comparison, the failure
  is dropped: the comparison leaves status 2 without a diagnostic.

## Unverified

- The remote CI matrix. It has not passed since April 2026: Linux jobs fail or
  reach their time limit, and GitHub no longer supports the `macos-14` runner
  that the Darwin jobs request. Current evidence is local Apple Silicon only.
- Native execution of the x86_64 and aarch64 Linux musl release binaries. Cargo
  checks and Nix evaluation do not establish linking or process behavior there.
- Execution on the declared minimum operating-system versions. A Mach-O
  deployment target does not prove execution on that macOS version.
- Moving Fish versions. The `moving` lane is configured in CI; only the pinned
  Fish 4.6.0 has reviewed evidence.
- Performance against Babelfish, and aggregate translation and launch costs.
  Three arithmetic inputs of the original benchmark cohort are unavailable.
- Invalid-byte pathnames that the local Darwin filesystem refuses to create.
  Invalid-byte protocol tests run separately.

## Deliberate limits

Output programs need the native writer. With stdout initially closed, Bash
`printf x` diagnoses a write failure while Fish can return success silently, and
a readerless pipe requires real SIGPIPE termination. The standalone launcher
also records descriptor presence before Fish opens missing streams as
`/dev/null`. Silent scalar and control bodies need no primitive helper.

Exclusions such as sparse arrays, recursion, unknown dispatch and arbitrary
`eval` are listed in the [semantic audit](translator-audit.md). The
[SHLVL example](execution-profile.md#shell-identity-inspection) explains the
process-inspection exclusion.

## Closing an item

Close an item only with reproducible evidence for the relevant source, binary,
platform and contract. Report rejections, admitted mismatches, missing
prerequisites and unavailable executions separately. A rejection test proves
classification, not functionality. See the [testing guide](../testing.md).
