JSON Specifics
==============

Since the [CBOR] data item primitives are a super-set of what is available in [JSON], or, said differently, everything
in [JSON] has a counterpart in [CBOR], it's not hard for _borer_ to also support encoding to and decoding from [JSON].

From _borer_'s point of view [JSON] is simply a slightly different binary format that only supports a subset of the
[CBOR] data primitives. Like [CBOR] _borer_ encodes and decodes [JSON] in a *single pass*, UTF-8 encoding and
decoding to and from raw bytes on the fly.

All higher-level abstractions (i.e. `Writer`, `Reader`, `Encoder`, `Decoder`, `Codec`, etc.) are essentially agnostic
to the (de)serialization target format. Nevertheless, the `Writer` and `Reader` types do have a `target` member, which
enables custom logic to discriminate between the two variants, if required.<br>
Since the underlying [JSON] renderer will throw exceptions on attempts to write data primitives that are not supported
in [JSON] (like [CBOR] Tags, for example), this is sometimes necessary to efficiently support both formats.

For example, in order to write an empty array in the most efficient way to both [CBOR] and [JSON] using only the most
low-level data items one would use this approach:

@@snip [-]($test$/JsonSpecificsSpec.scala) { #writeEmptyArray }

But on a slightly higher level the `Writer` also gives you a way to write arrays (and maps) without having distinguish
between [CBOR] and [JSON] yourself:

@@snip [-]($test$/JsonSpecificsSpec.scala) { #writeArrayOpen-close }

As long as you rely on the somewhat higher-level parts of the `Reader` and `Writer` APIs or construct your
(de)serialization purely logic from _borer_'s built-in or (and/or @ref:[derived](../borer-derivation/index.md)) Encoders
and
Decoders, your application will support both [CBOR] and [JSON] at the same time without any special casing whatsoever.


Chars
-----

[CBOR] and [JSON] have no dedicated data item for single characters.
In [CBOR] _borer_ encodes a `Char` compactly as an integer (its UTF-16 code unit), in [JSON], however, as a string
holding exactly this one character, e.g. `'x'` becomes `"x"`.
(The only exception are lone UTF-16 surrogates, which cannot be represented in [JSON] strings and are therefore
encoded as integers in [JSON] as well.)

When decoding a `Char` _borer_ accepts both representations, an integer in the range of `Char` values as well as a
string with exactly one character, in [CBOR] as well as in [JSON].


Non-String Map Keys
-------------------

[JSON] only supports strings as map keys, while [CBOR] allows any data item to be used as a map key.
In order to still support maps with non-string scalar keys, like `Map[Int, T]`, _borer_ renders numbers
(integers, floating point values and big numbers) as well as booleans as [JSON] strings, if they appear as map keys,
holding exactly their regular [JSON] representation. (`Char` map keys are simply encoded like any other `Char`,
i.e. as single-character strings.)

@@snip [-]($test$/JsonSpecificsSpec.scala) { #non-string-map-keys }

When decoding, the `Reader` accepts such strings for numbers and booleans, but only in map key position and only if
they hold a valid [JSON] number (e.g. `"1"` or `"1.5e3"`) or exactly `"true"` or `"false"`.
This applies to the `read...` methods as well as to their `has...`, `tryRead...` and `...Compare` counterparts,
so that @ref:[map-based codecs](../borer-derivation/map-based.md) with numeric `@key` annotations
(on case class members or ADT sub-types) work with [JSON] as well.

`null` values, arrays and maps cannot be used as map keys in [JSON] and are rejected with an exception.


Validation and Nesting Limit
----------------------------

As with [CBOR], _borer_ validates the structure of all [JSON] it produces and consumes.
So, a custom `Encoder` that, for example, forgets to close an array or writes a map key without a value fails with an
exception rather than producing broken output.

The [JSON] parser as well as the [JSON] encoder support at most 64 nesting levels of arrays and objects.
Since both sides have the same limit every [JSON] document that _borer_ can decode can also be re-encoded (or
transcoded), and vice versa.


Base Encodings for Binary Data
------------------------------

One big drawback of [JSON] over [CBOR] is that [JSON] doesn't provide any "first-class" representation of binary data.
This is typically worked around by mapping binary data to a "Base Encoding", e.g. the ones defined by [RFC 4648].

In order to give your application an easy and flexible way to integrate with other systems _borer_ supports a number
of base encodings out of the box, specifically:

- [base16](https://tools.ietf.org/html/rfc4648#section-8)
- [base32](https://tools.ietf.org/html/rfc4648#section-6)
- [base32hex](https://tools.ietf.org/html/rfc4648#section-7)
- [base32crockford](https://en.wikipedia.org/wiki/Base32#Crockford's_Base32)
- [z-base32](http://philzimmermann.com/docs/human-oriented-base-32-encoding.txt)
- [base64]
- [base64url](https://tools.ietf.org/html/rfc4648#section-5)

The default [JSON] encoding for `Array[Byte]` is [base64].

In order to switch to a different base encoding in a particular scope define the a pair of implicits as in this example:

@@snip [-]($test$/JsonSpecificsSpec.scala) { #alternative-base-encoding }


JSON Pretty Printing
--------------------

Normally _borer_ will output JSON in the most compact form, with no whitespace padding anywhere.
However, you can enable "pretty" JSON rendering as shown here:

@@snip [-]($test$/JsonSpecificsSpec.scala) { #json-pretty-printing }


When (not) to use _borer_ for JSON
----------------------------------

Since _borer_ treats [JSON] as a binary format and reads/writes from/to raw bytes it isn't optimized for consuming or
producing Strings as input or output. (Strings have to first be UTF-8 encoded in order to be readable by _borer_.)<br>
So, if you need to frequently consume `String` input other [JSON] libraries will likely perform better.
Also, if you need to manipulate the [JSON] structures in any way between (de)serializing from/to the wire and from/to
your data model then _borer_ will not help you and a DOM/AST-based [JSON] solution (like [Circe]) will likely be the
better choice.

However, if all you need is an efficient way to convert raw network- or disk-bytes holding UTF-8 encoded [JSON] to and
from your data model types, with no (or few) dependencies and maybe even with the option to target [CBOR] with no
additional work required from your side, then _borer_ should be a good choice.


Comparison with other Scala JSON Libraries
------------------------------------------

(Additions, corrections, improvement suggestions very welcome, especially to this section!)

---

[Circe]
: AST/DOM- and type-class-based design

@@@ div { .pros }

- very mature
- allows for extensive DOM-manipulation
- many integration option already available
- compatible with [scala.js] and [Scala Native]

@@@

@@@ div { .cons }

- depends on `cats-core`
- type class derivation can be slow (at compile time)
- _borer_ decodes [JSON] more than twice as fast
- no [CBOR] support

@@@

---
    
[spray-json]
: AST/DOM- and type-class-based design

@@@ div { .pros }

- zero dependencies

@@@

@@@ div { .cons }

- pre-historic, clunky type class design
- essentially unmaintained
- no direct support for case classes w/ more than 22 members
- no type class derivation for ADTs
- _borer_ decodes [JSON] more than 3 times as fast
- not compatible with [scala.js] and [Scala Native]
- no [CBOR] support
- no updates since Dec 2021

@@@

---
    
[µPickle]
: pull-style, type class-based design

@@@ div { .pros }

- zero dependencies
- optional DOM
- also supports [MessagePack]
- compatible with [scala.js]

@@@

@@@ div { .cons }

- no support for case classes w/ more than 64 members
- no support for manual (no-macro) codec construction
- _borer_ decodes [JSON] more than 4 times as fast
- no [Scala Native] support
- no [CBOR] support

@@@

---
    
[Jackson Scala]
: Java implementation with a Scala add-on

@@@ div { .pros }

- very mature
- good performance

@@@

@@@ div { .cons }

- no type class-based API
- several non-Scala dependencies
- not compatible with [scala.js] and [Scala Native]
- _borer_ decodes [JSON] about 20% faster

@@@

---
        
[Jsoniter Scala]
: pull-style, type class-based design

@@@ div { .pros }

- zero dependencies
- very high performance (about 15% faster [JSON] decoding than _borer_)
- support out of the box for _all_ Scala collections and `java.time.*` classes
- highly configurable
- compatible with [scala.js] and [Scala Native]

@@@

@@@ div { .cons }

- very low-level core API
- entirely macro-based high-level API
- no pre-defined AST/DOM
- no [CBOR] support

@@@

---

[CBOR]: https://cbor.io/

[JSON]: https://json.org/

[RFC 4648]: https://tools.ietf.org/html/rfc4648

[base64]: https://tools.ietf.org/html/rfc4648#section-4

[Circe]: https://circe.github.io/circe/

[spray-json]: https://github.com/spray/spray-json/

[json-benchmark-files]: https://github.com/sirthias/borer/tree/master/benchmarks/src/main/resources

[Jackson Scala]: https://github.com/FasterXML/jackson-module-scala

[µPickle]: https://com-lihaoyi.github.io/upickle/

[Jsoniter Scala]: https://github.com/plokhotnyuk/jsoniter-scala

[MessagePack]: https://msgpack.org/

[scala.js]: https://www.scala-js.org/
