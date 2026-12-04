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

import scala.annotation.tailrec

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

  def onNull(pos: Pos): Unit =
    if (pos != Pos.MapKey)
      out = out.writeSep(pos).writeAsBytes('n', 'u', 'l', 'l').count()
    else out.failCannotBeMapKey("null")

  def onUndefined(pos: Pos): Unit =
    out.failUnsupported("the `undefined` value")

  def onBoolean(value: Boolean, pos: Pos): Unit =
    if (pos != Pos.MapKey) out = out.writeSep(pos).writeBoolean(value).count()
    else out = out.writeSep(pos).writeAsByte('"').writeBoolean(value).writeAsByte('"').count()

  def onInt(value: Int, pos: Pos): Unit =
    onLong(value.toLong, pos)

  def onLong(value: Long, pos: Pos): Unit =
    if (pos != Pos.MapKey) out = out.writeSep(pos).writeLongStr(value).count()
    else out = out.writeSep(pos).writeAsByte('"').writeLongStr(value).writeAsByte('"').count()

  def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit =
    if (pos != Pos.MapKey) out = out.writeSep(pos).writeOverLong(negative, value).count()
    else out = out.writeSep(pos).writeAsByte('"').writeOverLong(negative, value).writeAsByte('"').count()

  def onFloat16(value: Float, pos: Pos): Unit =
    out.failUnsupported("Float16 values")

  def onFloat(value: Float, pos: Pos): Unit =
    if (!value.isNaN)
      if (!value.isInfinity) writeNumberStr(Util.floatToString(value), pos)
      else out.failUnsupported("`Infinity` floating point values")
    else out.failUnsupported("`NaN` floating point values")

  def onDouble(value: Double, pos: Pos): Unit =
    if (!value.isNaN)
      if (!value.isInfinity) writeNumberStr(Util.doubleToString(value), pos)
      else out.failUnsupported("`Infinity` floating point values")
    else out.failUnsupported("`NaN` floating point values")

  def onNumberString(value: String, pos: Pos): Unit =
    writeNumberStr(value, pos)

  private def writeNumberStr(value: String, pos: Pos): Unit =
    if (pos != Pos.MapKey) out = out.writeSep(pos).writeStringAsAsciiBytes(value).count()
    else out = out.writeSep(pos).writeAsByte('"').writeStringAsAsciiBytes(value).writeAsByte('"').count()

  def onBytes[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
    out.failUnsupported("byte strings")

  def onBytesStart(pos: Pos): Unit =
    out.failUnsupported("byte string streams")

  def onString(value: String, pos: Pos): Unit =
    @tailrec def rec(out: Output, ix: Int): Output =
      if (ix < value.length)
        var index  = ix
        val newOut =
          value.charAt(ix) match
            case '"'            => out.writeEscaped('"')
            case '\\'           => out.writeEscaped('\\')
            case c if c >= 0x20 => // we re-encode the character (or surrogate pair) from UTF-16 to UTF-8 right here
              if (c > 0x7F)
                var codePoint = c.toInt
                (if (codePoint > 0x7FF) {
                   (if (0xD800 <= codePoint && codePoint < 0xE000) { // UTF-16 high surrogate (i.e. first of pair)
                      if (codePoint < 0xDC00) {
                        index += 1
                        if (index < value.length) {
                          codePoint = Character.toCodePoint(c, value.charAt(index))
                          out.writeBytes((0xF0 | (codePoint >> 18)).toByte, (0x80 | ((codePoint >> 12) & 0x3F)).toByte)
                        } else out.failValidation("Truncated UTF-16 surrogate pair at end of string")
                      } else out.failInvalidSurrogatePair(ix)
                    } else out.writeAsByte(0xE0 | (codePoint >> 12))) // 3-byte UTF-8 codepoint
                     .writeAsByte(0x80 | ((codePoint >> 6) & 0x3F))
                 } else out.writeAsByte(0xC0 | (codePoint >> 6))) // 2-byte UTF-8 codepoint
                  .writeAsByte(0x80 | (codePoint & 0x3F))
              else out.writeAsByte(c)

            case '\b' => out.writeEscaped('b')
            case '\f' => out.writeEscaped('f')
            case '\n' => out.writeEscaped('n')
            case '\r' => out.writeEscaped('r')
            case '\t' => out.writeEscaped('t')
            case c    => out.writeUnicodeLiteral(c)
        rec(newOut, index + 1)
      else out

    out = rec(out.writeSep(pos).writeAsByte('"'), 0).writeAsByte('"').count()

  def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit =
    @tailrec def rec(out: Output, ix: Int): Output =
      if (ix < length)
        var index  = ix
        val newOut =
          buffer(ix) match
            case '"'            => out.writeEscaped('"')
            case '\\'           => out.writeEscaped('\\')
            case c if c >= 0x20 => // we re-encode the character (or surrogate pair) from UTF-16 to UTF-8 right here
              if (c > 0x7F)
                var codePoint = c.toInt
                (if (codePoint > 0x7FF) {
                   (if (0xD800 <= codePoint && codePoint < 0xE000) { // UTF-16 high surrogate (i.e. first of pair)
                      if (codePoint < 0xDC00) {
                        index += 1
                        if (index < length) {
                          codePoint = Character.toCodePoint(c, buffer(index))
                          out.writeBytes((0xF0 | (codePoint >> 18)).toByte, (0x80 | ((codePoint >> 12) & 0x3F)).toByte)
                        } else out.failValidation("Truncated UTF-16 surrogate pair at end of string")
                      } else out.failInvalidSurrogatePair(ix)
                    } else out.writeAsByte(0xE0 | (codePoint >> 12))) // 3-byte UTF-8 codepoint
                     .writeAsByte(0x80 | ((codePoint >> 6) & 0x3F))
                 } else out.writeAsByte(0xC0 | (codePoint >> 6))) // 2-byte UTF-8 codepoint
                  .writeAsByte(0x80 | (codePoint & 0x3F))
              else out.writeAsByte(c)

            case '\b' => out.writeEscaped('b')
            case '\f' => out.writeEscaped('f')
            case '\n' => out.writeEscaped('n')
            case '\r' => out.writeEscaped('r')
            case '\t' => out.writeEscaped('t')
            case c    => out.writeUnicodeLiteral(c)
        rec(newOut, index + 1)
      else out

    out = rec(out.writeSep(pos).writeAsByte('"'), 0).writeAsByte('"').count()

  def onText[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
    out.failUnsupported("text byte strings")

  def onTextStart(pos: Pos): Unit =
    out.failUnsupported("text byte string streams")

  def onArrayHeader(length: Long, pos: Pos): Unit =
    out.failUnsupported("definite-length arrays")

  def onArrayStart(pos: Pos): Unit =
    if (pos != Pos.MapKey)
      val o = out.writeSep(pos)
      sepRequired = false
      currentIndent += indent
      out = if (currentIndent > 0) o.writeAndMarkIndentPending('[') else o.writeAsByte('[')
    else out.failCannotBeMapKey("arrays")

  def onMapHeader(length: Long, pos: Pos): Unit =
    out.failUnsupported("definite-length maps")

  def onMapStart(pos: Pos): Unit =
    if (pos != Pos.MapKey)
      val o = out.writeSep(pos)
      sepRequired = false
      currentIndent += indent
      out = if (currentIndent > 0) o.writeAndMarkIndentPending('{') else o.writeAsByte('{')
    else out.failCannotBeMapKey("maps")

  // we only ever receive ends of indefinite-length arrays and maps, since we don't support any other containers
  def onBreak(kind: BreakKind, pos: Pos): Unit =
    val c = if (kind == BreakKind.MapStart) '}' else ']'
    currentIndent -= indent
    val o = if (indent > 0 && !indentPending) out.writeAsByte('\n').writeIndent() else { indentPending = false; out }
    out = o.writeAsByte(c).count() // level-entering items are only counted when the level is exited, not when entered

  def onTag(value: Tag, pos: Pos): Unit         = out.failUnsupported("CBOR tags")
  def onSimpleValue(value: Int, pos: Pos): Unit = out.failUnsupported("CBOR Simple Values")

  def onRawValue[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
    out = out.writeSep(pos).writeBytes(value).count()

  def onEndOfInput(): Unit = ()

  extension (out: Output)

    private def writeEscaped(c: Char): Output = out.writeAsBytes('\\', c)

    private def writeUnicodeLiteral(c: Char): Output =
      out
        .writeAsBytes('\\', 'u', '0', '0')
        .writeBytes(lowerHexDigit(c.toInt >> 4).toByte, lowerHexDigit(c.toInt).toByte)

    private inline def writeSep(pos: Pos): Output =
      if (sepRequired) {
        if (indent == 0) {
          // if (pos != Pos.MapValue) ',' else ':'
          out.writeByte((','.toInt + ((':'.toInt - ','.toInt) & (((pos ^ Pos.MapValue) - 1) >> 31))).toByte)
        } else writeSepIndented(pos)
      } else if (indent > 0 && indentPending) writePendingIndent()
      else out

    private def writeSepIndented(pos: Pos): Output =
      if (pos != Pos.MapValue) {
        out.writeAsBytes(',', '\n').writeIndent()
      } else out.writeAsBytes(':', ' ')

    private def writeAndMarkIndentPending(c: Char): Output =
      indentPending = true
      out.writeAsByte(c)

    private def writePendingIndent(): Output =
      indentPending = false
      out.writeAsByte('\n').writeIndent()

    private def writeIndent(): Output =
      var o: Output = out
      var ci        = currentIndent
      while (ci >= 4) {
        o = o.writeAsBytes(' ', ' ', ' ', ' ')
        ci -= 4
      }
      if (ci >= 2) {
        o = o.writeAsBytes(' ', ' ')
        ci -= 2
      }
      if (ci > 0) o.writeAsByte(' ') else o

    private def writeBoolean(value: Boolean): Output =
      if (value) out.writeAsBytes('t', 'r', 'u', 'e')
      else out.writeAsByte('f').writeAsBytes('a', 'l', 's', 'e')

    private def writeOverLong(negative: Boolean, value: Long): Output =
      if (negative)
        val v = value + 1
        if (v == 0) out.writeStringAsAsciiBytes("-18446744073709551616")
        else out.writeAsByte('-').writeOverLong(v)
      else out.writeOverLong(value)

    private def writeOverLong(v: Long): Output =
      val q = (v >>> 1) / 5           // value / 10
      val r = v - (q << 3) - (q << 1) // value - 10*q
      out.writeLongStr(q).writeAsByte('0' + r.toInt)

    private inline def count(): Output =
      sepRequired = true
      out

    private def writeLongStr(value: Long): Output =
      if (value != 0)
        if (value != Long.MinValue)
          inline def div10(i: Int) = i * 52429 >>> 19 // 52429 * l / 524288 = l * 0.10000038146972656

          // for small numbers we can use the "fast-path"
          def phase2(i: Int): Output =
            val q      = div10(i)
            val r      = i - q * 10
            val newOut =
              if (q != 0) phase2(q)
              else if (value < 0) out.writeAsByte('-')
              else out
            newOut.writeAsByte('0' + r)

          // for large numbers we bite the bullet of performing one division every two digits
          def phase1(l: Long): Output =
            if (l > 65535L)
              val q  = l / 100
              val r  = (l - q * 100).toInt
              val rq = div10(r)
              phase1(q).writeBytes(('0' + rq).toByte, ('0' + r - rq * 10).toByte)
            else phase2(l.toInt)

          phase1(math.abs(value))
        else out.writeStringAsAsciiBytes("-9223372036854775808")
      else out.writeAsByte('0')

    private def failUnsupported(what: String): Nothing =
      throw new Borer.Error.Unsupported(out, s"The JSON renderer doesn't support $what")

    private def failCannotBeMapKey(what: String): Nothing =
      throw new Borer.Error.ValidationFailure(out, s"JSON does not support $what as a map key")

    private def failInvalidSurrogatePair(ix: Int) =
      out.failValidation(s"Invalid UTF-16 surrogate pair at string index $ix")

    private def failValidation(msg: String): Nothing =
      throw new Borer.Error.ValidationFailure(out, msg)

  end extension

  // fast branchless implementation returning the lower-case hex digit corresponding to the last 4 bits of the given Int
  private inline def lowerHexDigit(int: Int): Int =
    val i = int & 0x0F
    48 + i + (39 & ((9 - i) >> 31))

object JsonRenderer extends ((Output, Borer.EncodingConfig) => JsonRenderer):
  def apply(out: Output, config: Borer.EncodingConfig) =
    new JsonRenderer(out, config.asInstanceOf[Json.EncodingConfig].indent)
