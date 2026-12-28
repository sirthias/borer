Debugging
========= 

With [CBOR] being a binary format debugging problems can sometimes be a bit more difficult than with text-based formats
like [JSON], which are immediately human-readable.

In order to help debug problems with encoding or decoding, independently of whether they are caused by your own
application code or invalid / unexpected input, you can easily switch on logging of the encoding or decoding process
with the `.withPrintLogging()` modifier.

For example, this snippet:

@@snip [-]($test$/LoggingSpec.scala) { #example } 

produces this logging output to the console:

```
    1| {
  1/2|     "foo"-> {
  1/1|         0-> 42
  1/2|     }
  2/2|     "bar"-> {
  1/1|         1-> [
  1/3|             "For"
  2/3|             "the"
  3/3|             "King!"
  1/1|         ]
  2/2|     }
    1| }
    2| END
```

which makes it very easy to see, what exactly the decoding input consists of.<br>
Also, in case of any exception the log will break off exactly at the point where the exception got thrown,
which is often a great help in locating the problem.

The numbers in the left gutter show the position of each data item within its enclosing array or map
(e.g. `2/3` for the second of three elements or map entries) and the `->` separates map keys from their values.

Logging works the same way for encoding, decoding and transcoding, for [CBOR] as well as [JSON].
`withPrintLogging` has a number of optional parameters for customizing the output, e.g. how many array elements,
map entries or characters of long strings are shown.
If you'd rather collect the log in a `java.lang.StringBuilder` than print it to the console use `withStringLogging`,
and with `withLogging` you can supply a completely custom
@github[`Logging.Logger`](/core/src/main/scala/io/bullet/borer/Logging.scala).


Custom Receiver Stages
----------------------

Logging is only one application of a more general mechanism: `withTransformerAdded` allows you to inject any custom
@github[`Receiver`](/core/src/main/scala/io/bullet/borer/Receiver.scala) stage into the encoding or decoding process,
which sees every single data item that is written or read, e.g. for collecting statistics, for monitoring or for
very specific validations.

On the encoding side such stages sit between _borer_'s internal structure validation and the renderer, on the
decoding side between the parser and the `Reader`. So they always see a structurally valid stream of data items, in
which every item carries its position (`Root`, `ArrayElem`, `MapKey`, `MapValue` or `StreamChunk`) and every array,
map or string stream (including definite-length and empty ones) is terminated by exactly one `onBreak` call.
The exact contract is documented in the scaladoc of the
@github[`Receiver`](/core/src/main/scala/io/bullet/borer/Receiver.scala) class.
A custom stage simply forwards all calls to the next `Receiver` downstream (possibly after inspecting them), the
@github[`Logging.Receiver`](/core/src/main/scala/io/bullet/borer/Logging.scala) can serve as a template.

  [CBOR]: http://cbor.io/
  [JSON]: http://json.org/