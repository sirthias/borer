/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.json

import io.bullet.borer.*
import io.bullet.borer.internal.{Renderer, Util}

/**
 * Encapsulates the basic JSON rendering logic.
 * Also performs inline UTF-8 encoding to raw bytes.
 *
 * Relies on the position context (`pos`) and break kinds of the incoming data items for deciding on separators,
 * quoting or rejecting non-string map keys and closing arrays and maps. The structural validity of the stream
 * (incl. the maximum nesting depth of 64 levels) is ensured upstream by the [[JsonTracker]].
 *
 * Since JSON only supports strings as map keys, scalar map keys (booleans, integers, OverLongs, floating point
 * values and number strings) are rendered as JSON strings holding their regular JSON representation,
 * e.g. the Int `42` as a map key becomes `"42"`. `null`, arrays and maps are rejected as map keys.
 *
 * This [[Receiver]] only renders data items that can be directly represented in JSON, specifically
 * - null
 * - Boolean
 * - Int
 * - Long
 * - PosOverLong
 * - NegOverLong
 * - Float
 * - Double
 * - String
 * - Indefinite-Length Array
 * - Indefinite-Length Map
 *
 * These data items are not supported and throw an exception upon reception:
 * - undefined
 * - Float16
 * - Byte String
 * - Byte String Stream
 * - Text Byte String
 * - Text Byte String Stream
 * - Definite-Length Array
 * - Definite-Length Map
 * - Tag
 * - Simple Value
 *
 * @see https://tools.ietf.org/html/rfc8259
 */
final private[borer] class JsonRenderer(var out: Output, indent: Int) extends Renderer:
  import Receiver.{BreakKind, Pos}

  private var sepRequired: Boolean =
    scala.compiletime.uninitialized // whether a separator is required before the next element
  private var currentIndent: Int =
    scala.compiletime.uninitialized // the number of space chars to indent with at the current level
  private var indentPending: Boolean =
    scala.compiletime.uninitialized // true if the next array or map element must be prefixed with an indent

  // reusable buffer for assembling the bytes of a string, integer or other scalar before writing them to `out` in bulk
  private val scratch = new Array[Byte](JsonRenderer.ScratchBufferSize)

  def onNull(pos: Pos): Unit =
    if (pos != Pos.MapKey) writeAsciiScalar("null", pos)
    else out.failCannotBeMapKey("null")

  def onUndefined(pos: Pos): Unit =
    out.failUnsupported("the `undefined` value")

  def onBoolean(value: Boolean, pos: Pos): Unit =
    writeAsciiScalar(if (value) "true" else "false", pos)

  def onInt(value: Int, pos: Pos): Unit =
    val end = integerEnd(pos)
    // for `Int.MinValue` the negation overflows to `Int.MinValue`, which, as an unsigned value, is the correct 2^31
    writeInteger(if (value < 0) putMinus(putIntDigits(-value, end)) else putIntDigits(value, end), pos)

  def onLong(value: Long, pos: Pos): Unit =
    val end = integerEnd(pos)
    // for `Long.MinValue` the negation overflows to `Long.MinValue`, which, as an unsigned value, is the correct 2^63
    writeInteger(if (value < 0) putMinus(putLongDigits(-value, end)) else putLongDigits(value, end), pos)

  def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit =
    val end   = integerEnd(pos)
    val start =
      if (negative)
        val v = value + 1 // the (unsigned) magnitude of the value `-1 - value`, overflows to 0 for 2^64
        if (v == 0) // 2^64 doesn't fit into an (unsigned) Long, so we render it as "1844674407370955161" + "6"
          scratch(end - 1) = '6'.toByte
          putMinus(putLongDigits(1844674407370955161L, end - 1))
        else putMinus(putLongDigits(v, end))
      else putLongDigits(value, end)
    writeInteger(start, pos)

  def onFloat16(value: Float, pos: Pos): Unit =
    out.failUnsupported("Float16 values")

  def onFloat(value: Float, pos: Pos): Unit =
    if (!value.isNaN)
      if (!value.isInfinity) writeAsciiScalar(Util.floatToString(value), pos)
      else out.failUnsupported("`Infinity` floating point values")
    else out.failUnsupported("`NaN` floating point values")

  def onDouble(value: Double, pos: Pos): Unit =
    if (!value.isNaN)
      if (!value.isInfinity) writeAsciiScalar(Util.doubleToString(value), pos)
      else out.failUnsupported("`Infinity` floating point values")
    else out.failUnsupported("`NaN` floating point values")

  def onNumberString(value: String, pos: Pos): Unit =
    writeAsciiScalar(value, pos)

  def onBytes[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
    out.failUnsupported("byte strings")

  def onBytesStart(pos: Pos): Unit =
    out.failUnsupported("byte string streams")

  def onString(value: String, pos: Pos): Unit =
    writeString(value.length, ix => value.charAt(ix), pos)

  def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit =
    writeString(length, ix => buffer(ix), pos)

  def onText[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
    out.failUnsupported("text byte strings")

  def onTextStart(pos: Pos): Unit =
    out.failUnsupported("text byte string streams")

  def onArrayHeader(length: Long, pos: Pos): Unit =
    out.failUnsupported("definite-length arrays")

  def onArrayStart(pos: Pos): Unit =
    if (pos != Pos.MapKey) writeContainerStart('[', pos)
    else out.failCannotBeMapKey("arrays")

  def onMapHeader(length: Long, pos: Pos): Unit =
    out.failUnsupported("definite-length maps")

  def onMapStart(pos: Pos): Unit =
    if (pos != Pos.MapKey) writeContainerStart('{', pos)
    else out.failCannotBeMapKey("maps")

  private def writeContainerStart(c: Char, pos: Pos): Unit =
    if (indent == 0) out = if (sepRequired) out.writeBytes(compactSep(pos), c.toByte) else out.writeAsByte(c)
    else
      val o = out.writeSep(pos)
      currentIndent += indent
      indentPending = true
      out = o.writeAsByte(c)
    sepRequired = false

  // we only ever receive ends of indefinite-length arrays and maps, since we don't support any other containers
  def onBreak(kind: BreakKind, pos: Pos): Unit =
    val c = if (kind == BreakKind.MapStart) '}' else ']'
    currentIndent -= indent
    val o =
      if (indent > 0 && !indentPending) out.writeNewlineAndIndent(withComma = false) else { indentPending = false; out }
    out = o.writeAsByte(c).count() // level-entering items are only counted when the level is exited, not when entered

  def onTag(value: Tag, pos: Pos): Unit         = out.failUnsupported("CBOR tags")
  def onSimpleValue(value: Int, pos: Pos): Unit = out.failUnsupported("CBOR Simple Values")

  def onRawValue[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
    out = out.writeSep(pos).writeBytes(value).count()

  def onEndOfInput(): Unit = ()

  /////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

  /**
   * Renders the given string, which must consist of ASCII chars not requiring any escaping (like `null`, a boolean
   * or a number string), as is or, for map keys, as a quoted JSON string.
   * The bytes are assembled (together with the separator, if `indent == 0`) in the `scratch` buffer, which is
   * flushed to `out` (in bulk) whenever it gets full.
   */
  private def writeAsciiScalar(value: String, pos: Pos): Unit =
    val buf = scratch
    var o   = out
    var n   = 0
    if (indent == 0) {
      if (sepRequired) {
        buf(0) = compactSep(pos)
        n = 1
      }
    } else o = o.writeSep(pos)
    if (pos == Pos.MapKey)
      buf(n) = '"'.toByte
      n += 1
    val len = value.length
    var ix  = 0
    while (ix < len)
      if (n == buf.length)
        o = o.writeBytes(buf, 0, n)
        n = 0
      val runEnd = ix + Math.min(len - ix, buf.length - n)
      while (ix < runEnd)
        buf(n) = value.charAt(ix).toByte
        n += 1
        ix += 1
    if (pos == Pos.MapKey)
      if (n == buf.length)
        o = o.writeBytes(buf, 0, n)
        n = 0
      buf(n) = '"'.toByte
      n += 1
    out = o.writeBytes(buf, 0, n).count()

  end writeAsciiScalar

  /**
   * Renders the `len` chars provided by `charAt` as a quoted JSON string, incl. escaping and re-encoding of the
   * characters (or surrogate pairs) from UTF-16 to UTF-8.
   * The bytes are assembled in the `scratch` buffer, which is flushed to `out` (in bulk) whenever it gets full.
   */
  private inline def writeString(len: Int, inline charAt: Int => Char, pos: Pos): Unit =
    val buf = scratch

    def write2ByteCodepoint(n: Int, c: Int): Int =
      buf(n) = (0xC0 | (c >> 6)).toByte
      buf(n + 1) = (0x80 | (c & 0x3F)).toByte
      n + 2

    def write3ByteCodepoint(n: Int, c: Int): Int =
      buf(n) = (0xE0 | (c >> 12)).toByte
      buf(n + 1) = (0x80 | ((c >> 6) & 0x3F)).toByte
      buf(n + 2) = (0x80 | (c & 0x3F)).toByte
      n + 3

    def writeSurrogates(o: Output, ix: Int, n: Int, c: Int): Unit =
      if (c < 0xDC00) // UTF-16 high surrogate (i.e. first of pair)
        if (ix + 1 < len)
          val codePoint = Character.toCodePoint(c.toChar, charAt(ix + 1))
          buf(n) = (0xF0 | (codePoint >> 18)).toByte
          buf(n + 1) = (0x80 | ((codePoint >> 12) & 0x3F)).toByte
          buf(n + 2) = (0x80 | ((codePoint >> 6) & 0x3F)).toByte
          buf(n + 3) = (0x80 | (codePoint & 0x3F)).toByte
        else o.writeBytes(buf, 0, n).failValidation("Truncated UTF-16 surrogate pair at end of string")
      else o.writeBytes(buf, 0, n).failInvalidSurrogatePair(ix)

    var o         = out
    val flushMark = buf.length - JsonRenderer.MaxBytesPerChar
    var n         = 0
    if (indent == 0) {
      if (sepRequired) {
        buf(0) = compactSep(pos)
        n = 1
      }
    } else o = o.writeSep(pos)
    buf(n) = '"'.toByte
    n += 1
    var ix = 0
    while (ix < len) {
      // ASCII fast path: copy chars not requiring any special treatment for as long as they fit into `buf`
      val runEnd = ix + Math.min(len - ix, buf.length - n)
      var c      = 0
      while (ix < runEnd && {
          c = charAt(ix).toInt; c >= 0x20 && c < 0x80 && c != '"' && c != '\\'
        }) {
        buf(n) = c.toByte
        n += 1
        ix += 1
      }
      if (ix < len) {
        if (n > flushMark) {
          o = o.writeBytes(buf, 0, n)
          n = 0
        }
        if (ix < runEnd) { // the char `c` at index `ix` requires special treatment
          n =
            if (c < 0x80) putEscaped(c.toChar, n)
            else if (c < 0x800) write2ByteCodepoint(n, c)
            else if (c < 0xD800 || c >= 0xE000) write3ByteCodepoint(n, c)
            else {
              writeSurrogates(o, ix, n, c)
              ix += 1
              n + 4
            }
          ix += 1
        }
      }
    }
    if (n == buf.length) {
      o = o.writeBytes(buf, 0, n)
      n = 0
    }
    buf(n) = '"'.toByte
    out = o.writeBytes(buf, 0, n + 1).count()

  // writes the escaped representation of the given char (a '"', '\\' or control char) into `scratch` at index `n`,
  // returns the index after the written bytes
  private def putEscaped(c: Char, n: Int): Int =
    val buf     = scratch
    val escaped =
      c match
        case '"'  => '"'
        case '\\' => '\\'
        case '\b' => 'b'
        case '\f' => 'f'
        case '\n' => 'n'
        case '\r' => 'r'
        case '\t' => 't'
        case _    => 'u'
    buf(n) = '\\'.toByte
    buf(n + 1) = escaped.toByte
    if (escaped == 'u')
      buf(n + 2) = '0'.toByte
      buf(n + 3) = '0'.toByte
      buf(n + 4) = lowerHexDigit(c.toInt >> 4).toByte
      buf(n + 5) = lowerHexDigit(c.toInt).toByte
      n + 6
    else n + 2

  /*
   * Integers are rendered backwards into `scratch`, ending at index `JsonRenderer.IntegerEnd`:
   * first the closing quote (for map keys), then the digits, the minus sign (if negative), the opening quote
   * (for map keys) and the separator (if `indent == 0`), so the result can be written to `out` with a single call.
   */

  // places the closing quote for map keys at the very end and returns the index at which the digits must end
  private def integerEnd(pos: Pos): Int =
    if (pos == Pos.MapKey)
      scratch(JsonRenderer.IntegerEnd - 1) = '"'.toByte
      JsonRenderer.IntegerEnd - 1
    else JsonRenderer.IntegerEnd

  // prepends the opening quote (for map keys) and the separator to the integer bytes starting at index `start`
  // and writes everything up to `JsonRenderer.IntegerEnd` to `out`
  private def writeInteger(start: Int, pos: Pos): Unit =
    val buf = scratch
    var n   = start
    var o   = out
    if (pos == Pos.MapKey)
      n -= 1
      buf(n) = '"'.toByte
    if (indent == 0) {
      if (sepRequired) {
        n -= 1
        buf(n) = compactSep(pos)
      }
    } else o = o.writeSep(pos)
    out = o.writeBytes(buf, n, JsonRenderer.IntegerEnd - n).count()

  private def putMinus(start: Int): Int =
    scratch(start - 1) = '-'.toByte
    start - 1

  // renders the decimal digits of the given value, interpreted as unsigned, into `scratch` ending before index `end`,
  // returns the index of the first digit
  private def putLongDigits(value: Long, end: Int): Int =
    var l = value
    var n = end
    while ((l >>> 32) != 0) // only perform (expensive) Long divisions until the value fits into an unsigned Int
      val q = (l >>> 1) / 50 // unsigned division by 100
      n = putDigitPair((l - q * 100).toInt, n)
      l = q
    putIntDigits(l.toInt, n)

  // renders the decimal digits of the given value, interpreted as unsigned, into `scratch` ending before index `end`,
  // returns the index of the first digit
  private def putIntDigits(value: Int, end: Int): Int =
    var i = value
    var n = end
    if (i < 0) // the unsigned value is >= 2^31
      val q = (i >>> 1) / 50 // unsigned division by 100
      n = putDigitPair(i - q * 100, n)
      i = q
    while (i >= 100)
      val q = i / 100
      n = putDigitPair(i - q * 100, n)
      i = q
    if (i < 10)
      scratch(n - 1) = ('0' + i).toByte
      n - 1
    else putDigitPair(i, n)

  // renders the two decimal digits of the given value (0 to 99) into `scratch` ending before index `end`
  private inline def putDigitPair(value: Int, end: Int): Int =
    val ix = value << 1
    scratch(end - 2) = JsonRenderer.DigitPairs(ix)
    scratch(end - 1) = JsonRenderer.DigitPairs(ix + 1)
    end - 2

  extension (out: Output)

    private inline def writeSep(pos: Pos): Output =
      if (sepRequired) {
        if (indent == 0) out.writeByte(compactSep(pos))
        else writeSepIndented(pos)
      } else if (indent > 0 && indentPending) writePendingIndent()
      else out

    private def writeSepIndented(pos: Pos): Output =
      if (pos != Pos.MapValue) out.writeNewlineAndIndent(withComma = true)
      else out.writeAsBytes(':', ' ')

    private def writePendingIndent(): Output =
      indentPending = false
      out.writeNewlineAndIndent(withComma = false)

    // writes a newline (preceded by a comma, if `withComma` is true) followed by `currentIndent` spaces
    private def writeNewlineAndIndent(withComma: Boolean): Output =
      val bytes     = JsonRenderer.CommaNewlineSpaces
      val maxSpaces = bytes.length - 2
      val offset    = if (withComma) 0 else 1
      var spaces    = Math.min(currentIndent, maxSpaces)
      var o: Output = out.writeBytes(bytes, offset, 2 - offset + spaces)
      var remaining = currentIndent - spaces
      while (remaining > 0)
        spaces = Math.min(remaining, maxSpaces)
        o = o.writeBytes(bytes, 2, spaces)
        remaining -= spaces
      o

    private inline def count(): Output =
      sepRequired = true
      out

    private def failUnsupported(what: String): Nothing =
      throw new Borer.Error.Unsupported(out, s"The JSON renderer doesn't support $what")

    private def failCannotBeMapKey(what: String): Nothing =
      throw new Borer.Error.ValidationFailure(out, s"JSON does not support $what as a map key")

    private def failInvalidSurrogatePair(ix: Int) =
      out.failValidation(s"Invalid UTF-16 surrogate pair at string index $ix")

    private def failValidation(msg: String): Nothing =
      throw new Borer.Error.ValidationFailure(out, msg)

  end extension

  // the separator to write before an element at the given position if `indent == 0`:
  // if (pos != Pos.MapValue) ',' else ':'
  private inline def compactSep(pos: Pos): Byte =
    (','.toInt + ((':'.toInt - ','.toInt) & (((pos ^ Pos.MapValue) - 1) >> 31))).toByte

  // fast branchless implementation returning the lower-case hex digit corresponding to the last 4 bits of the given Int
  private inline def lowerHexDigit(int: Int): Int =
    val i = int & 0x0F
    48 + i + (39 & ((9 - i) >> 31))

object JsonRenderer extends ((Output, Borer.EncodingConfig) => JsonRenderer):

  private val ScratchBufferSize = 256

  // the (exclusive) end index of the integer rendering region in the scratch buffer, which must hold at most:
  // separator (1) + quote (1) + minus (1) + digits of 2^64 (20) + quote (1)
  private inline val IntegerEnd = 24

  // the two ASCII digits of all numbers from 0 to 99, i.e. "00", "01", ..., "99"
  private val DigitPairs: Array[Byte] =
    Array.tabulate(200)(i => ('0' + (if (i % 2 == 0) i / 20 else i / 2 % 10)).toByte)

  // a comma and a newline followed by 128 spaces, used (in parts) for writing separators and indentation
  // when pretty printing, must never be modified
  private val CommaNewlineSpaces: Array[Byte] =
    Array.tabulate(130)(i => (if (i == 0) ',' else if (i == 1) '\n' else ' ').toByte)

  // the maximum number of bytes a single char (or surrogate pair) is rendered to, i.e. a `\u00XX` literal
  private inline val MaxBytesPerChar = 6

  def apply(out: Output, config: Borer.EncodingConfig) =
    new JsonRenderer(out, config.asInstanceOf[Json.EncodingConfig].indent)
