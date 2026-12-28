# benchmarks — working with the JMH benchmark setup

Notes for agents (and humans) on borer's JMH benchmarks: running them, the stored results in `benchmarks/results/`
and how they were produced, interpreting them, and rendering the docs chart from them.

**The dedicated benchmark box has been decommissioned** (see "How the stored results were produced"), so the
stored results are the basis for all performance statements. Local runs are only good for smoke tests and rough
same-machine A/B checks.

## What's in the module

- `src/main/scala/io/bullet/borer/benchmarks/`
  - `AbstractBenchmarks.scala` — abstract bases `EncodingBenchmark`, `DecodingBenchmark`, `DomBenchmark`.
    **The fork JVM args live here** in `@Fork(jvmArgs = ...)` (2 GB fixed heap, ParallelGC, `AlwaysPreTouch`,
    `--add-opens java.base/java.lang` for Jackson Afterburner). `DomBenchmark` carries the `fileName` `@Param`
    over the 18 JSON files in `src/main/resources/`.
  - One file per library: `BorerBenchmarks`, `CirceDefinitions`, `JacksonDefinitions`,
    `JsoniterScalaDefinitions`, `UPickleDefinitions`, each with `*EncodingBenchmark`, `*DecodingBenchmark`,
    `*DomBenchmark` (no Dom for jsoniter-scala) and `*ModelBenchmark` classes. `Model.scala` holds the case
    class models for the 18 files.
  - CBOR benchmarks (borer vs. Jackson's CBOR module `jackson-dataformat-cbor`). For grouping and filtering
    (`run.sh`'s `LIBS`, `benchmarkResults`) each prefix counts as a separate library:
    - `BorerCbor*` (in `BorerBenchmarks`): Encoding / Decoding (the `BorerEncodingBenchmark` /
      `BorerDecodingBenchmark` methods with `Cbor` instead of `Json`, the CBOR inputs are encoded once at instance
      creation), Dom and Model (the models are decoded once from the JSON files and encoded once to CBOR in the
      setup, the benchmarks encode the model to / decode it from CBOR).
    - `BorerCborJacksonCompat*`: Encoding / Decoding (`Foo` methods only, in `BorerBenchmarks`) and Model (in
      `BorerCborJacksonCompat.scala`) with settings that make borer's CBOR as similar as possible to Jackson's:
      `compressFloatingPointValues = false` (all `Double`s as 64-bit values, borer's default writes 32/16-bit
      ones where lossless), `NullOptions` (`None` as `null`, `Some(x)` as `x`) and
      `encodeCaseClassMemberDefaultValues = true` (needed for `NullOptions` to have an effect, since all `Option`
      members in `Model.scala` default to `None` and would be omitted otherwise). The Model codecs are a copy of
      the 18-file match in `AbstractBorerModelBenchmark`, derived with these givens in scope (givens are resolved
      where the code is written, so the match can't be shared). **Keep both copies in sync.**
    - `JacksonCbor*` (`JacksonCborDefinitions`): Encoding / Decoding / Dom / Model with a `CBORMapper` set up like
      the JSON `mapper`. The model `TypeReference`s are shared with `JacksonModelBenchmark`
      (`JacksonCodecs.modelTypeRef`).
    - In Encoding / Decoding / Model each library decodes **its own** encoding. Both Dom benchmarks decode the
      **same** bytes (`CborSupport.domInput`: definite lengths, 64-bit doubles), and `BorerCborDomBenchmark`
      encodes without float compression, so Dom is the closest like-for-like comparison.
    - The setups check the round trips (Model: decoded model == original, Dom: re-encoded Dom == input, modulo
      lengths and text chunking) and fail the benchmark if they don't hold.
  - `CborComparison` (not a benchmark, `sbt "benchmarks/runMain io.bullet.borer.benchmarks.CborComparison"`):
    prints the CBOR sizes of the 18 models per library and whether each library can decode the other one's
    encoding. Jackson reads all of borer's encodings (both variants). Borer with default settings fails on 8 of
    Jackson's (`None` written as `null`), `BorerCborJacksonCompat` only on temp-anomaly (Jackson writes `Float`s
    as doubles). With default settings, Jackson's model encodings are up to ~37% larger than borer's (temp-anomaly,
    `Float`s as doubles) and ~28% (meteorites, `null`s). With the compat settings they're all within ~1.5%,
    except temp-anomaly. Remaining differences: chunked long strings and indefinite lengths (Jackson), `""` vs.
    `null` for `Nullable[String]` members (borer vs. Jackson), some `Seq[Double]` elements as integers (Jackson).
- `results/` — stored JMH JSON result files plus `*.meta.txt` sidecars (`2019-10-18_v1.1.0.json` is the old
  GraalVM EE / JDK 8 baseline).
- `gen_svg.py` — renders the docs' JSON decoding chart (`site/src/main/paradox/assets/images/benchmark-results.svg`)
  from stored results, see "Docs chart" below.
- `project/src/main/scala/` (build-level): `BenchmarkResultsPlugin` (adds the `benchmarkResults` command),
  `Analysis` (computes Borer-vs-X factors), `JmhJsonModel` (borer codecs for JMH's JSON output).

### Size of the benchmark matrix

78 benchmark methods; 30 of them (all `*Dom*` / `*Model*` methods) run once per JSON file:
30 × 18 + 48 = **588 benchmark runs** per full run (incl. 198 CBOR runs). Wall time ≈ 588 × (warmup +
measurement + ~0.5 s fork overhead). Measured fork overhead is ~0.5 s per run on a 2-vCPU EPYC box.

| JMH settings | per run | full run | CBOR only (198 runs) |
|---|---|---|---|
| `-f 1 -wi 0 -i 1 -r 100ms` (smoke test) | ~0.6 s | ~6 min | ~2 min |
| `-f 1 -wi 5 -w 1s -i 5 -r 2s` (quick, see warmup caveat below) | ~15.5 s | ~2.5 h | ~51 min |
| `-f 3 -wi 15 -w 2s -i 8 -r 2s` (solid overnight baseline) | ~140 s | ~23 h | ~7.7 h |
| `-f 2 -wi 10 -i 10` @ 10 s (scaladoc suggestion / 2019 style) | ~400 s | ~65 h | ~22 h |

Use regexes to restrict; groups that match exactly one family (no overlap, since `*ModelBenchmark` classes
extend `DomBenchmark` but aren't named like it):

```
io\.bullet\.borer\.benchmarks\.[A-Za-z]+ModelBenchmark\.     # 288 runs — `benchmarkResults` reads these
io\.bullet\.borer\.benchmarks\.[A-Za-z]+DomBenchmark\.       # 252 runs
io\.bullet\.borer\.benchmarks\.[A-Za-z]+DecodingBenchmark\.  # 24 runs
io\.bullet\.borer\.benchmarks\.[A-Za-z]+EncodingBenchmark\.  # 24 runs
```

Only the CBOR benchmarks (all families, 198 runs): `io\.bullet\.borer\.benchmarks\.[A-Za-z]+Cbor[A-Za-z]+Benchmark\.`
(or `LIBS='BorerCbor BorerCborJacksonCompat JacksonCbor'` with `run.sh`).

Single file: add `-p fileName=bitcoin.json`. List everything: `-l` (or `-lp` to include params).

## sbt 2 gotchas

The build uses **sbt 2.1.0**, whose launcher runs as a **thin client by default**:

- A background sbt server (~3 GB RSS) **keeps running after the command**. Kill it with `sbt shutdown`, or avoid
  it entirely with `sbt --server --no-server -batch ...` (in-process, exits when done). Never leave a server
  running on a benchmark box.
- In client mode, separate command-line args are joined, so `sbt "project benchmarks" benchmarkResults` fails
  (`Expected project ID`). Use one `;`-separated arg: `sbt "project benchmarks;benchmarkResults;project /"`.
- `benchmarks/Jmh/run` forks JMH with the **repo root** as working directory, so relative `-rff` / `-o` paths
  resolve against it: use `-rff benchmarks/results/<name>.json` (`-rff results/…` fails with "Can not touch the
  result file").
- `export benchmarks/Jmh/fullClasspath` prints **virtual file refs**, not paths, e.g.
  `${OUT}/jvm/scala-3.9.0/benchmarks/benchmarks_3-jmh.jar>sha256-…/3449542`, `${CSR_CACHE}/https/…`,
  `${SBT_BOOT}/scala-3.9.0/lib/scala-library.jar` (still true with `--no-server`). Resolve as
  `${OUT}` → `<repo>/target/out`, `${CSR_CACHE}` → `~/.cache/coursier/v1`, `${SBT_BOOT}` → `~/.sbt/boot`, strip
  everything from `>` on, and check that every entry exists.

## Running benchmarks

Quick local check (fine on a laptop, not for real numbers):

```bash
sbt "benchmarks/Jmh/run -f 1 -wi 1 -w 1s -i 1 -r 1s -p fileName=bitcoin.json BorerModelBenchmark"
sbt shutdown
```

For real runs, **build with sbt, then run JMH with plain `java`** so no sbt JVM is around during measurement:

```bash
sbt --server --no-server -batch "benchmarks/Jmh/compile" "export benchmarks/Jmh/fullClasspath" > build.log 2>&1
CP=$(sed 's/\x1b\[[0-9;]*[A-Za-z]//g' build.log | grep '^List(' | tail -1 \
  | sed 's/^List(//; s/)$//' | tr ',' '\n' | sed 's/^ *//; s/>.*//' \
  | sed "s#\${OUT}#$PWD/target/out#; s#\${CSR_CACHE}#$HOME/.cache/coursier/v1#; s#\${SBT_BOOT}#$HOME/.sbt/boot#" \
  | paste -sd:)
java -cp "$CP" org.openjdk.jmh.Main -l | grep -c '^io\.bullet'     # expect 78
java -cp "$CP" org.openjdk.jmh.Main -f 1 -t 1 -wi 5 -w 1s -i 5 -r 2s \
  -rf json -rff model.json -o model.log 'io\.bullet\.borer\.benchmarks\.[A-Za-z]+ModelBenchmark\.'
```

- **JMH writes the `-rf json` file only when the whole invocation finishes.** If a run is killed, all of its
  results are lost. Split long runs into several invocations (e.g. the four groups above, Model first) with
  separate JSON files, so a time cap or crash only costs the group that was running.
- JMH on JDK 26 prints `sun.misc.Unsafe::objectFieldOffset` deprecation warnings. They're harmless.
- `-XX:-UseBiasedLocking` (used in 2019) no longer exists on JDK 18+. Don't add it back.

## How the stored results were produced (box decommissioned)

**The remote compute box is gone.** It was decommissioned for cost reasons, so no new runs that are comparable
with the stored 2026 results can be made. Derive docs, charts and comparisons from the files in `results/`, and
don't propose new overnight or A/B runs on a dedicated box unless a new one is set up.

All 2026 results in `results/` come from the same box: Hetzner, Debian 13, 2 vCPU AMD EPYC-Milan
(= **1 physical core with SMT**), KVM, 7.6 GiB RAM, Temurin 26.0.2.1, JMH `-f 3 -t 1 -wi 15 -w 2s -i 8 -r 2s`
(the A/B and overnight runs). The environment was very stable across runs (a re-run of the same commit one day
later differed by ~2.5 % on average), so results from different runs of this period can be combined, e.g. borer
numbers from a borer-only run with the competitors' numbers from the last full run (that's what the docs chart does,
see `gen_svg.py` below).

The runs were done by [`remote/run.sh`](remote/run.sh), which is kept for reference and for a possible future box
(its header comment documents usage and overrides). In short, it:

- built a **fresh clone of an exact, committed sha** (code pushed to a bare repo on the box via SSH) with
  `sbt --server --no-server -batch …` and ran JMH with plain `java` (see "Running benchmarks" above), as a
  transient systemd unit with a hard time cap,
- quieted the box first (stopped `unattended-upgrades` / `apt-daily*`) and recorded `vmstat -t 5` (the `st` column
  = CPU steal from neighbours, the key noise indicator on shared VMs),
- ran one JMH group per family × library (`model-borer`, `model-borercbor`, `model-circe`, …, `encoding-upickle`),
  families in priority order **model → dom → decoding → encoding**, each with its own `-rf json` file, so an
  interrupted run only lost the group in progress,
- wrote a `meta.txt` with run id, full commit sha and subject, `version.sbt`, host / kernel / CPU, `java -version`,
  sbt version, exact JMH args, the group regexes and per-group exit code, duration and result count. These are the
  `*.meta.txt` sidecars in `results/`.

## Measurement pitfalls (lessons from the stored runs)

### Warmup: 5 × 1 s is not enough

In the first full run (`-wi 5 -w 1s -i 5 -r 2s`, 15 s per benchmark), some Borer Model benchmarks hit a
**late, one-time throughput jump of +55–85 %** (presumably a late JIT compilation of the large derived
codecs, made slower by having only 2 vCPUs for the benchmark thread, the JIT compiler threads and GC):

```
Borer encodeModel reddit-scala.json   1815 1953 1992 2003 1910 1907 1852 1950 | 3617 3614 3600 ...  (2 s iterations)
Borer encodeModel github-events.json  1609 1826 1860 1834 1946 1883 1836 1870 1913 | 2782 2889 ...
```

A jump *during* measurement shows up as a large `scoreError`. A jump *after* the run ends is invisible:
Borer `encodeModel` on `github-events.json` had an unremarkable 6 % error and still came out 85 % too slow.
So **a small error doesn't prove that warmup was long enough**. Use ≥ 30 s of warmup and several forks for
baselines, and look at the per-iteration numbers in `<group>.log` when something looks off. Jackson and
jsoniter-scala settle within ~2 s.

The overnight baseline (`results/2026-11-17_6b921a8.*`, `-f 3 -wi 15 -w 2s -i 8 -r 2s`, 14 h) confirmed
this. With 30 s of warmup, only 10 of 1068 forks still had a > 15 % step-up after 20 s (3 of them during
measurement). Many late events are temporary dips that recover (e.g. Borer `encodeModel` on
`temp-anomaly.json`: 106k → 79k → 106k ops/s), almost all in Borer Model benchmarks. Borer's large derived
codecs take long to settle in the JIT, which may be worth investigating for core work (e.g. with
`-XX:+PrintCompilation`).

### Forks land in different performance modes

The biggest remaining source of variance in the overnight baseline isn't drift within a fork but
**differences between forks**. In 38 of 356 results the fork means differ by > 10 %, while each fork is
stable in itself, e.g. uPickle `encodeModel` on `eu-lobby-country.json` with fork means 19.0k / 31.1k /
19.3k ops/s. Each JVM's JIT makes different compilation decisions (inlining, profile-dependent code
shapes). Longer warmup doesn't help here, only more forks do. The JMH score is the mean over all forks, and
`scoreError` (from all iterations of all forks) reflects the bimodality. To see the fork means, look at
`primaryMetric.rawData` (one array per fork) in the JSON. Use `-f 1` only for quick checks, never for
baselines or A/B comparisons.

## Storing results in `benchmarks/results/`

Should new results be produced again (e.g. on a new dedicated box), store **one merged JMH JSON array plus a
metadata sidecar** per run (`$RUN` being the run's output directory with one JSON file per group):

```bash
RUN=2026-11-17T0932Z_316abd8; NAME=2026-11-17_316abd8
python3 -c 'import json,sys; print(json.dumps([e for f in sys.argv[1:] for e in json.load(open(f))], indent=2))' \
  $RUN/*.json > benchmarks/results/$NAME.json
cp $RUN/meta.txt benchmarks/results/$NAME.meta.txt
```

- Name files `YYYY-MM-DD_<sha7>.json` (or `…_v<version>.json` for releases). The date prefix matters:
  `benchmarkResults` without an argument picks the file that sorts last by name. The sidecar **must not end
  in `.json`**: `benchmarkResults` treats `*.json` in `results/` as JMH result lists and would fail on it.
- JMH's JSON has no commit info. The sidecar `meta.txt` (full sha, JVM, box, JMH args) is what ties results
  to the project state. Don't drop it.
- `JmhJsonModel` decodes non-finite doubles rendered as strings (`"NaN"` from single-iteration runs), so
  smoke-run output parses too.

### `benchmarkResults`

```bash
sbt "project benchmarks;benchmarkResults;project /"                     # newest result file only
sbt "project benchmarks;benchmarkResults 2026-11-17_316abd8;project /"  # one file (`.json` optional)
sbt "project benchmarks;benchmarkResults 2026-11-*;project /"          # glob over file names
```

- It logs which files it analyses and fails with the list of available files if the pattern matches nothing.
  Patterns match file names only (no paths) and support tab completion in the sbt shell.
- Only `*ModelBenchmark` entries are evaluated, as factors per library over the 18 files, in up to three
  sections (each shown only if the base library has results): **JSON** (Borer vs. Circe, Jackson, JsoniterScala,
  UPickle), **CBOR** (BorerCbor vs. JacksonCbor) and **CBOR with Jackson-compatible settings**
  (BorerCborJacksonCompat vs. JacksonCbor).
- If a glob selects several files, their results are **combined**. For duplicate benchmark/param keys the file
  sorting last by name wins, so only select several files if they hold disjoint parts of one run (or if
  that's really what you want).
- If a library has no results in the selected files, it's skipped. A smoke-run file with only some
  benchmarks yields factors over fewer than 18 files.

## Interpreting numbers

- Results are only comparable **within the same box type, JVM and JMH settings**. All 2026 results in `results/`
  share these and can be compared with (and combined with) each other. Results from any other machine, incl. new
  local runs, can't. The 2019 baseline used GraalVM EE 19.2 / JDK 8, 4 threads, 4 forks, 10×10 s iterations, so
  its absolute numbers can't be compared with the 2026 runs either.
- To judge a core change without the box, run the **baseline commit and the changed commit back-to-back on the same
  machine** (A/B) with several forks, and treat the outcome as indicative only: a laptop or shared VM is noisier
  than the box was. Check JMH `scoreError` and the fork means before trusting small differences.
- On a 2-vCPU machine keep `-t 1` (single benchmark thread), so the second vCPU is left for JIT/GC.

## Docs chart

`gen_svg.py` renders the "JSON Decoding Performance" chart of `site/src/main/paradox/borer-core/JSON-performance.md`:
per competitor, the factor by which borer's `decodeModel` throughput exceeds the library's over the 18 files
(average = arithmetic mean of the per-file factors, like `benchmarkResults`, plus the min–max range).

```bash
python3 benchmarks/gen_svg.py      # defaults: borer from 2026-12-08_2ede96a-borer-only, others from 2026-11-17_6b921a8
python3 benchmarks/gen_svg.py --borer <results.json> --others <results.json> [--out <chart.svg>]
```

The library versions and borer's version shown in the chart are constants at the top of the script (`BORER_VERSION`,
`LIBS`): set them to the versions the results were **measured** with (check `build.sbt` at the commit in the
`.meta.txt` sidecar), not the current ones. Keep the setup section of `JSON-performance.md` in sync with them.
