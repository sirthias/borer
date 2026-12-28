Migrating from 1.x to 2.0
=========================

_borer_ 2.0 is a major release with a number of breaking changes.
Most applications that only use the high-level API (`Cbor` / `Json` entry points, built-in and derived codecs) need
no or only very few changes. Code that configures codec derivation, implements custom `Receiver`s, `Input`s or
`Output`s, or relies on the exact [JSON] encoding of a few types is more likely to be affected.

This page lists all changes that might require your attention.


Platform Requirements
---------------------

- _borer_ 2.0 is built with **Scala 3.9**. Since Scala 3 libraries can only be consumed by projects using the same or
  a newer Scala version, your project needs to use Scala 3.9 or later.
  (The latest _borer_ version supporting Scala 3.3 LTS is `1.19.0`.)
- The minimum JDK version is now **17** (up from 11).
- Scala.js and Scala Native are supported as before.


Codec Derivation
----------------

### `DerivationConfig` must be an `inline given`

The `DerivationConfig` is now a purely static construct, which is evaluated by the derivation macros at compile time.
Therefore it must be provided as an **`inline given`** with a statically known value.
A regular `given` (or `implicit val`) or a value only known at runtime results in a compile-time error.

```scala
// 1.x
implicit val myConfig: DerivationConfig = DerivationConfig(encodeCaseClassMemberDefaultValues = true)

// 2.0
inline given DerivationConfig = DerivationConfig(encodeCaseClassMemberDefaultValues = true)
// or, with one of the new builder methods
inline given DerivationConfig = DerivationConfig().withCaseClassMemberDefaultValueEncoding
```

### Flat ADT encoding is configured via `DerivationConfig`

`AdtEncodingStrategy` is now an internal implementation detail.
The flat ADT encoding is enabled via the `DerivationConfig` instead, which is now the single configuration API for
codec derivation:

```scala
// 1.x
given AdtEncodingStrategy = AdtEncodingStrategy.flat(typeMemberName = "_type")

// 2.0
inline given DerivationConfig = DerivationConfig().withFlatAdtEncoding(typeMemberName = "_type")
```

The `DerivationConfig` also has a few new settings (member and type ID naming, encoding of singleton enum cases).
See the @ref:[Derivation Configuration](../borer-derivation/config.md) chapter for all details.

Note that the `DerivationConfig` is now also respected by array-based ADT codecs.


Changes to the Encoding
-----------------------

The following changes affect the produced [CBOR] / [JSON] itself.
If you exchange data with applications still running _borer_ 1.x you should check whether they affect you.

`Char` in JSON
: A `Char` is now encoded as a [JSON] string holding exactly this one character (e.g. `"x"`) rather than as a
  number (its UTF-16 code unit). The decoder accepts both forms, but _borer_ 1.x cannot decode the new form.
  The [CBOR] encoding of `Char` is unchanged.
  See @ref:[JSON Specifics](../borer-core/JSON-specifics.md#chars) for details.

Non-string map keys in JSON
: Maps with numeric or boolean keys (e.g. `Map[Int, String]`) can now be encoded to [JSON], with the keys being
  written as strings, e.g. `{"1":"one"}`. Previously this failed with an exception.
  See @ref:[JSON Specifics](../borer-core/JSON-specifics.md#non-string-map-keys) for details.

Stricter `Byte` and `Short` decoding
: The range checks of the `Byte` and `Short` decoders were too lenient, so certain out-of-range integers (e.g. `128`
  for a `Byte`) were silently decoded as wrapped values. They are now properly rejected.


Validation
----------

The structure of the produced and consumed data item stream is now **always** validated, for [CBOR] as well as for
[JSON]. (Previously the validation was an optional stage, which wasn't applied to [JSON] encoding at all.)
As a consequence:

- Custom `Encoder`s producing structurally invalid [JSON] (e.g. an unclosed array, a missing map value or a map key
  that cannot be represented in [JSON]) now fail with an exception, where they previously might have produced broken
  output.
- [JSON] encoding is limited to 64 nesting levels, exactly like [JSON] decoding has always been.
- The `CborValidation` object is removed. The default receiver transformer is now `Receiver.nopTransformer`
  everywhere.
- `Cbor.TransDecodingConfig` no longer has the `maxArrayLength`, `maxMapLength` and `maxNestingLevels` parameters,
  since the data item stream is already validated on the encoding side of a transcoding run.
  (Use the respective parameters of `Cbor.TransEncodingConfig` instead.)


Low-Level API Changes
---------------------

`Receiver`
: Every callback method now carries an additional `pos: Receiver.Pos` parameter, which identifies the position of the
  data item within its enclosing container (`Root`, `ArrayElem`, `MapKey`, `MapValue` or `StreamChunk`).
  `onBreak()` is now `onBreak(kind: Receiver.BreakKind, pos: Receiver.Pos)` and is called for _every_ container,
  including definite-length and empty ones. There is also a new abstract method `onRawValue`.
  The exact contract is documented in the
  @github[`Receiver` scaladoc](/core/src/main/scala/io/bullet/borer/Receiver.scala).

`Logging.Logger`
: Has a new abstract method `onRawValue`, which custom loggers must implement.

`Writer`
: The constructor is no longer public, use `Cbor.writer(...)` or `Json.writer(...)` instead.
  The `receiver` member is removed, custom `Receiver` stages are injected via `withTransformerAdded` or the
  `receiverWrapper` parameter of `Cbor.writer` / `Json.writer`.

`Decoder.constructForMap`
: No longer takes the empty map as a parameter but relies on an implicitly available `Factory`, e.g.
  `Decoder.constructForMap[K, V, SortedMap[K, V]]` instead of
  `Decoder.constructForMap[K, V, SortedMap[K, V]](SortedMap.empty)`.

`Input` and `Output`
: Custom implementations can (but don't have to) override the new methods `Input.copyOfRange` (required for reading
  @ref:[raw bytes](../borer-core/custom-types.md#raw-bytes)) and `Output.writeBytes(bytes, offset, length)` (for
  more efficient bulk writes). See @ref:[Input, Output, ByteAccess](../borer-core/supporting-typeclasses.md) for
  details.


Other Behavior Changes
----------------------

`withContext`
: Custom context objects attached with `withContext` were stored but never made available to encoders and decoders.
  They now properly work (see @ref:[Custom Context Objects](../borer-core/custom-types.md#custom-context-objects)).
  Since `withContext` simply sets the `rawContext` member of the current config, a _subsequent_ `withConfig` call
  overrides the context.

Output buffer size
: The default `bufferSize` of `Cbor.EncodingConfig` and `Json.EncodingConfig` is raised from 1024 to 4096 bytes.
  Also, `Output.ToByteArray` now grows its chunks for large outputs, rather than allocating `bufferSize`-sized chunks
  only.

  [CBOR]: http://cbor.io/
  [JSON]: http://json.org/
