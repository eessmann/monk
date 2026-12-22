# Testing

Run everything through devenv so the compiler, Bash 5.3.9 and Fish 4.6.0 match
the pinned reference.

```bash
devenv shell -- monk-test
devenv shell -- monk-integration
```

`monk-test` runs the Cargo and Cabal suites. `monk-integration` also sets
`MONK_INTEGRATION=1`, which enables the Bash/Fish comparisons, and then runs the
native runtime suites and the public API boundary probes.

## Suites

| Suite | Covers |
| --- | --- |
| `monk-test` | Unit, property, golden, integration, admission and real-world tests (`test/`) |
| `publication-test` | Publication library, including fault recovery and leases |
| `compiler-support-test` | Integer specification and SHA-256 checks; also the provider for the `digest` runtime suite |
| `host-nonthreaded-test` | Host process runner without the threaded RTS |
| `monk-tool-test` | Verification and evidence tooling (`tooling-test/`) |
| `cargo test` | Runtime unit, CLI, lifecycle, semantic and downstream type tests (`runtime/`) |

`monk-tool runtime check --list` lists the native runtime suites.
`--all --runtime FILE --monk FILE` runs them, and `--suite NAME` runs one. The
`digest` suite uses `compiler-support-test` as its provider, so `--all` leaves it
out.

`monk-tool boundaries check` compiles the probes in `test/compile-fail/`. Each
negative probe must fail for the intended reason, and the positive probes must
compile.

## Fixtures

`test/fixtures/admission.tsv` records the reviewed classification of each
fixture: `exact` or `reject`, with the expected diagnostic prefix and the reason.
`scripts/generate-parity-manifest.sh MONK OUTPUT` checks a built `monk` against it.

New fixtures can describe how they run in `<stem>.fixture.json`:

```json
{"version":1,"args":["one argument","","three"],"mode":"exec","stdin":"input\n","recursive":false}
```

- The keys are `version`, `args`, `mode`, `platforms`, `stdin`, `prerequisites`
  and `recursive`. Unknown keys, versions and modes fail, as do NUL arguments.
- `mode` is `exec` or `source`, and defaults to `source`.
- Argument boundaries are exact, including empty arguments.
- A JSON sidecar cannot be combined with the older one-value sidecars (`.args`,
  `.mode`, `.platforms`, `.stdin`, `.prereqs`, `.recursive`), which still work.

## Reading results

A rejection test proves that an input is excluded, not that it works. Report
platform skips and missing prerequisites as gaps. The type and compile-fail
tests supplement the Bash comparisons; they do not replace them.
