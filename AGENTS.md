# AGENTS.md — borer

borer: efficient CBOR + JSON (de)serialization for Scala 3 (Scala 3.9.0, JVM / Scala.js / Scala Native).
Org `io.bullet`, MPL-2.0, version in `version.sbt` (currently `2.0.0-SNAPSHOT`). User docs: `site/` (Paradox).

## Layout

| Module | sbt ids (JVM / JS / Native) | What |
|---|---|---|
| `core/` | `core` / `coreJS` / `coreNative` | Everything: API, CBOR + JSON parsers/renderers, codecs, DOM, I/O |
| `derivation/` | `derivation` / `derivationJS` / `derivationNative` | Scala 3 macro derivation of codecs for case classes / ADTs / enums |
| `compat-cats/`, `compat-circe/`, `compat-scodec/` | `compat-cats`, `compat-catsJS`, … | Integration codecs (cross-built) |
| `compat-akka/`, `compat-pekko/` | JVM only | akka/pekko `ByteString` + HTTP (un)marshalling support |
| `benchmarks/` | JVM only | JMH benchmarks vs. circe/jackson/jsoniter/upickle, stored results, docs chart script. **Read `benchmarks/AGENTS.md` first** |
| `site/` | JVM only | Paradox docs (`src/main/paradox/*.md`); code snippets are tests in `site/src/test/.../site/*Spec.scala` |
| `project/` | build | `BenchmarkResultsPlugin`, `Analysis`, `JmhJsonModel` (the `benchmarkResults` command) |

Cross-projects are `CrossType.Pure`: shared code lives in `<module>/src/{main,test}`; platform-specific code
in hidden dirs `<module>/.jvm/src`, `.js/src`, `.native/src`. All packages are under `io.bullet.borer`
(compat modules: `io.bullet.borer.compat`, derivation: `io.bullet.borer.derivation`).

## Core architecture (`core/src/main/scala/io/bullet/borer/`)

- `Borer.scala` — entry points `Cbor` / `Json` (both `Target`s): `encode`, `decode`, `transEncode`,
  `writer`, `reader`, plus their `EncodingConfig` / `DecodingConfig`. Fluent setup DSLs in
  `EncodingSetup`, `DecodingSetup`, `TranscodingSetup`, `CommonApi`.
- `Receiver.scala` — the central streaming abstraction (one callback per data item, each with a `Pos`).
  **Its scaladoc defines the data-item stream contract (positions, synthetic `onBreak`s, tags); keep it intact.**
- Encoding: `Writer` → `cbor/CborTracker` | `json/JsonTracker` (structure validation) → optional receiver
  wrappers (e.g. `Logging`) → `cbor/CborRenderer` | `json/JsonRenderer` → `Output`.
- Decoding: `Input` → `cbor/CborParser` | `json/JsonParser` (or `json/DirectJsonParser` for `Array[Byte]`
  on JVM/Native, selected via the platform `json/DirectParser` objects) → receiver wrappers →
  `internal/Receptacle` (single-item buffer) → `Reader` (pull API used by `Decoder`s).
- `Encoder.scala`, `Decoder.scala`, `Codec.scala` — type classes + built-in instances. Also `Nullable`,
  `NullOptions`, `Default`, `StringNumbers` support, `ByteStringArrayCodecs`, union/literal types
  (`internal/UnionMacros`, `internal/LiteralMacros`).
- `Dom.scala` — DOM element tree; `DataItem.scala` — bitmask constants for item types; `Tag`, `SimpleValue`,
  `Float16`, `Utf8`, `Undefined`.
- `input/`, `output/` — `Input`/`Output` impls (byte array, `ByteBuffer`, file, `InputStream`, iterator).
  `ByteAccess` abstracts over byte container types (`Array[Byte]`, `ByteBuffer`, compat `ByteString`s, …).
- `encodings/` — Base16/32/64/ZBase32. `internal/` — ring buffers, `ElementDeque` (item buffering for
  transcoding / ADT lookahead), `BufferCache`, `Util`.
- `internal/DirectByteArrayAccess` is platform-specific (`.jvm` uses VarHandles, `.js`, `.native` variants).

Derivation (`derivation/src/main/scala/io/bullet/borer/derivation/`): `Deriver.scala` (quotes-based macro core,
`Derive`), `MapBasedCodecs`, `CompactMapBasedCodecs`, `ArrayBasedCodecs` (all `DerivationApi`),
`DerivationConfig`, `AdtEncodingStrategy`, `@key` annotation.

## Build & test (sbt 2.x)

sbt 2 runs as a **thin client with a background server** by default: chain commands in one `;`-separated arg,
run `sbt shutdown` when done, or use `sbt --server --no-server -batch ...` for one-shot runs.

```bash
sbt "core/testOnly io.bullet.borer.JsonStringRenderingSpec"   # single spec (JVM)
sbt "derivation/test"                                         # one module
sbt testJVM        # all JVM test modules (also testJS — needs node —, testNative)
sbt fmt            # scalafmt main + test sources
sbt check          # scalafmtCheckAll (what CI's lint job runs)
```

CI (`.github/workflows/ci.yml`): `check`, then `testJVM` / `testJS` / `testNative` on JDK 17, 21, 25.

## Conventions & gotchas

- Compiler flags include **`-Werror -Wunused:all -Xcheck-macros`**: any warning (unused import/param, …)
  fails the build. Target bytecode is Java 17.
- Formatting: `.scalafmt.conf` (scalafmt 3.x, max 120 cols, `runner.dialect = scala3`). Code mostly uses
  Scala 3 indentation syntax; the derivation macro files (`Deriver`, `*BasedCodecs`) use braces and are
  excluded from scalafmt — don't reformat them.
- Every source file needs the MPL license header ("2019-2026 Mathias Doenitz"); sbt-header
  (`AutomateHeaderPlugin`) adds it automatically on compile.
- Tests use **munit**; extend `BorerSuite` (core test sources, gives `==>` and `assertMatch`). Format-level
  specs extend `AbstractBorerSpec` / `AbstractCborSuiteSpec` / `AbstractJsonSuiteSpec` with `roundTrip`,
  `verifyEncoding`, `verifyDecoding`; byte-array/`ByteBuffer`/compat variants reuse them. Other modules depend
  on `core % "test->test"` to reuse these helpers.
- `core/src/test/resources/` holds the JSONTestSuite files (`y_`/`n_`/`i_` prefixes, run by the JVM-only
  `JsonTestSuite`) plus `large.json`.
- Performance matters a lot: hot paths (parsers, renderers, `Reader`, `Output`) are hand-optimized
  (`@switch`, `inline`, bulk writes, avoiding allocations). Keep changes allocation-free there and back
  perf claims with benchmarks (see `benchmarks/AGENTS.md`). The dedicated benchmark box is decommissioned: the stored
  results in `benchmarks/results/` are the reference, new local runs are only indicative same-machine A/B checks.
- Docs snippets: Paradox `@@snip [...]($test$/XSpec.scala) { #label }` pulls code between `// #label` markers in
  `site/src/test/...`; keep markers when editing those specs.
- `CHANGELOG` is only updated in "Prepare for x.y.z release" commits, so don't edit it for regular changes.
  Commit subjects are short imperative sentences ("Render CBOR … without allocating", "Fix …").
