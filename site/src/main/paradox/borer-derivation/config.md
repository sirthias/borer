Derivation Configuration
========================

Certain aspects of codec derivation can be customized with an `io.bullet.borer.derivation.DerivationConfig`, which
the derivation macros pick up from the implicit scope at the derivation site:

@@snip [-]($test$/DerivationConfigSpec.scala) { #config-basic }

@@@ note

The `DerivationConfig` is a purely static construct, which is evaluated by the derivation macros at compile time.
Therefore, it must be provided as an **`inline given`** with a statically known value, i.e. built from literals
(or other statically known values like `inline val`s or `Naming` cases) and the `DerivationConfig` builder methods.
A regular `given` (or `implicit val`) or values only known at runtime trigger a compile-time error.

@@@

If no custom `DerivationConfig` is in scope the default one (`DerivationConfig()`) is used.


Settings
--------

| Setting                              | Builder method(s)                                    | Default     | Applies to                  |
|--------------------------------------|------------------------------------------------------|-------------|-----------------------------|
| `encodeCaseClassMemberDefaultValues` | `withCaseClassMemberDefaultValueEncoding`            | `false`     | map-based codecs            |
| `encodeEnumCasesAsObjects`           | `withEnumCasesAsObjectEncoding`                      | `false`     | map- and array-based codecs |
| `flatAdtEncoding`                    | `withFlatAdtEncoding(typeMemberName, maxBufferSize)` | `None`      | map-based codecs            |
| `memberNaming`                       | `withMemberNaming`, `withNaming`                     | `Unchanged` | map-based codecs            |
| `adtTypeIdNaming`                    | `withAdtTypeIdNaming`, `withNaming`                  | `Unchanged` | map- and array-based codecs |

("Map-based codecs" here means `MapBasedCodecs` as well as `CompactMapBasedCodecs`.)


### Encoding of Default Values

By default map-based codecs don't write case class members whose value equals the member's default value, since the
decoder will fill in the default value anyway if the member is missing.
With `encodeCaseClassMemberDefaultValues = true` such members are written like all others:

@@snip [-]($test$/DerivationConfigSpec.scala) { #default-value-encoding }

See also the @ref:[Default Values](map-based.md#default-values) section of the chapter on map-based codecs.


### Encoding of Singleton Enum Cases

By default singleton `enum` cases (i.e. cases without parameters) are encoded simply as their type ID, e.g. `"Earth"`.
With `encodeEnumCasesAsObjects = true` they are instead encoded like `case object`s, i.e. like any other ADT member
with an empty value, e.g. `{"Earth":{}}` (map-based, default ADT encoding), `{"_type":"Earth"}` (map-based, flat ADT
encoding) or `["Earth",[]]` (array-based).
Decoding always accepts both forms, independently of this setting.

See @ref:[Encoding of Singleton Enum Cases](map-based.md#encoding-of-singleton-enum-cases) for an example with
map-based codecs.


### Flat ADT Encoding

`withFlatAdtEncoding` switches map-based codecs from the default ADT encoding (single-entry maps) to an encoding,
which carries the type ID in a special map member (by default `_type`) of the sub-type's own encoding.
The `maxBufferSize` (default: 1 MiB, must be a power of two) limits the number of bytes that the decoder may buffer
when the type member doesn't appear as the first member of a map.

See @ref:[Alternative "Flat" Encoding of ADTs](map-based.md#alternative-encoding-of-adts) for an example and a
discussion of the pros and cons.


### Naming

`memberNaming` (for case class members) and `adtTypeIdNaming` (for @ref:[Type IDs](type-ids.md)) transform the
respective names in the encoding, e.g. from `camelCase` to `snake_case`. `withNaming` sets both at the same time.

The available transformations are the cases of the `DerivationConfig.Naming` enum:

| `Naming`       | Example                         |
|----------------|---------------------------------|
| `Unchanged`    | `fooBarHTTP` → `fooBarHTTP`     |
| `camelCase`    | `fooBarHTTP` → `fooBarHttp`     |
| `kebab-case`   | `fooBarHTTP` → `foo-bar-http`   |
| `PascalCase`   | `fooBarHTTP` → `FooBarHttp`     |
| `snake_case`   | `fooBarHTTP` → `foo_bar_http`   |
| `SNAKE_CASE`   | `fooBarHTTP` → `FOO_BAR_HTTP`   |

Names are split into words at `_`, `-` and case transitions, whereby acronyms are kept together as one word
(e.g. `HTTPServer` becomes `http_server` with `snake_case`) and digits stick to the preceding characters
(e.g. `v2Api` becomes `v2_api`). Leading underscores are preserved.

The naming only applies to members and sub-types without an explicit `@key` annotation.
It doesn't affect the `typeMemberName` of the flat ADT encoding, nor the keys of "real" `Map[K, V]` instances.
If a name transformation causes two members (or two sub-types of the same ADT) to share the same key the derivation
fails with a compile-time error.

See @ref:[Member Naming](map-based.md#member-naming) for an example with map-based codecs.
With array-based codecs only the `adtTypeIdNaming` is relevant, since members are identified by their position rather
than their name. Here is an example, which also shows `encodeEnumCasesAsObjects` in action:

@@snip [-]($test$/DerivationConfigSpec.scala) { #config-array-based }
