/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.cbor

import io.bullet.borer.*
import io.bullet.borer.internal.{DirectByteArrayAccess, Renderer, Util}

import java.nio.charset.StandardCharsets.UTF_8
import scala.annotation.tailrec

/**
 * Encapsulates basic CBOR encoding logic.
 */
final private[borer] class CborRenderer(var out: Output) extends Renderer:
  import Receiver.{BreakKind, Pos}

  // reusable buffer for assembling 9-byte data item heads and (short) text strings before writing them to `out` in bulk
  private var _scratch: Array[Byte] = scala.compiletime.uninitialized

  def onNull(pos: Pos): Unit =
    out = out.writeAsByte(0xF6)

  def onUndefined(pos: Pos): Unit =
    out = out.writeAsByte(0xF7)

  def onBoolean(value: Boolean, pos: Pos): Unit =
    out = out.writeAsByte(if (value) 0xF5 else 0xF4)

  def onInt(value: Int, pos: Pos): Unit =
    onLong(value.toLong, pos)

  def onLong(value: Long, pos: Pos): Unit =
    out = if (value < 0) writeInteger(~value, 0x20) else writeInteger(value, 0x00)

  def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit =
    out = writeHead9(if (negative) 0x3B else 0x1B, value)

  def onFloat16(value: Float, pos: Pos): Unit =
    val bits = Float16.floatToShort(value)
    out = out.writeBytes(0xF9.toByte, (bits >> 8).toByte, bits.toByte)

  // Floats and Doubles are deliberately written with a single-byte write followed by `writeInt` or `writeLong`
  // (i.e. one or two 4-byte writes): in local runs encoding arrays of uncompressed values, assembling them in `scratch`
  // and writing them with a single bulk `writeBytes` call was slower (about 5% for Floats, 10-15% for Doubles)
  def onFloat(value: Float, pos: Pos): Unit =
    out = out.writeAsByte(0xFA).writeInt(java.lang.Float.floatToIntBits(value))

  def onDouble(value: Double, pos: Pos): Unit =
    out = out.writeAsByte(0xFB).writeLong(java.lang.Double.doubleToLongBits(value))

  def onNumberString(value: String, pos: Pos): Unit =
    throw new Borer.Error.InvalidInputData(out, s"The CBOR renderer doesn't support writing number strings")

  def onBytes[Bytes](value: Bytes, pos: Pos)(using byteAccess: ByteAccess[Bytes]): Unit =
    out = writeInteger(byteAccess.sizeOf(value), 0x40).writeBytes(value)

  def onBytesStart(pos: Pos): Unit =
    out = out.writeAsByte(0x5F)

  def onString(value: String, pos: Pos): Unit =
    val len       = value.length
    val byteCount =
      if (len > CborRenderer.MaxFastPathStringChars) -1
      else putUtf8(len, ix => value.charAt(ix), false)
    if (byteCount >= 0)
      out = writeTextFromScratch(byteCount)
    else
      onText(value.getBytes(UTF_8), pos)

  def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit =
    val byteCount =
      if (length > CborRenderer.MaxFastPathChars) -1
      else putUtf8(length, ix => buffer(ix), true)
    if (byteCount >= 0)
      out = writeTextFromScratch(byteCount)
    else {
      val chars =
        if (length == buffer.length) buffer
        else java.util.Arrays.copyOfRange(buffer, 0, length)
      onText(Utf8.encode(chars), pos)
    }

  /**
   * Encodes the `len` chars provided by `charAt` (with `len <= CborRenderer.MaxFastPathChars`) as UTF-8 into
   * `scratch`, starting at index `CborRenderer.TextStart`, i.e. right after the space reserved for the text string
   * head, and returns the number of bytes written or -1 if the bytes are not guaranteed to fit into `scratch`
   * (each char requires at most 3 bytes, a surrogate pair 4), in which case the caller must use the regular path.
   *
   * Unpaired surrogates are treated exactly like by the respective regular path:
   * - for Strings (`String.getBytes(UTF_8)`) every unpaired surrogate becomes a '?' and a high surrogate followed by
   *   something other than a low surrogate doesn't affect the encoding of the following char
   * - for char arrays (`Utf8.encode`) a low surrogate without a preceding high surrogate as well as a high surrogate
   *   at the very end throw, a high surrogate followed by any other char is combined with it into a 4-byte sequence
   */
  private inline def putUtf8(len: Int, inline charAt: Int => Char, inline fromCharArray: Boolean): Int =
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

    def writeSurrogates(ix: Int, n: Int, c: Int): Int =
      if (c < 0xDC00 && ix + 1 < len && (fromCharArray || Character.isLowSurrogate(charAt(ix + 1))))
        // UTF-16 high surrogate (i.e. first of pair) followed by a low surrogate (or, for char arrays, any char)
        val codePoint = Character.toCodePoint(c.toChar, charAt(ix + 1))
        buf(n) = (0xF0 | (codePoint >> 18)).toByte
        buf(n + 1) = (0x80 | ((codePoint >> 12) & 0x3F)).toByte
        buf(n + 2) = (0x80 | ((codePoint >> 6) & 0x3F)).toByte
        buf(n + 3) = (0x80 | (codePoint & 0x3F)).toByte
        4
      else
        // unpaired surrogate
        if (fromCharArray) sys.error {
          if (c >= 0xDC00) s"Invalid surrogate pair at index $ix"
          else "Truncated UTF-16 surrogate pair at end of char array"
        } else {
          buf(n) = '?'.toByte
          1
        }

    @tailrec def rec1(ix: Int, n: Int): Int =
      if (ix < len) {
        val c = charAt(ix).toInt
        val ix1 = ix + 1
        if (c < 0x80)
          buf(n) = c.toByte
          rec1(ix1, n + 1)
        else if (c < 0x800)
          rec1(ix1, write2ByteCodepoint(n, c))
        else if (c < 0xD800 || c >= 0xE000)
          rec1(ix1, write3ByteCodepoint(n, c))
        else {
          val d = writeSurrogates(ix, n, c)
          rec1(ix1 + (d >> 2), n + d)
        }
      } else n - CborRenderer.TextStart

    @tailrec def rec0(ix: Int, n: Int): Int =
      var c = 0
      if (ix < len && { c = charAt(ix).toInt; c < 0x80 }) {
        buf(n) = c.toByte
        rec0(ix + 1, n + 1)
      } else if (n + 3 * (len - ix) <= buf.length) {
        rec1(ix, n)
      } else -1

    rec0(0, CborRenderer.TextStart)

  // writes the head of a text string with the given number of UTF-8 bytes (which are already in `scratch`, starting at
  // index `CborRenderer.TextStart`) backwards directly in front of the bytes, so head and bytes can be written to
  // `out` with a single bulk write
  private def writeTextFromScratch(byteCount: Int): Output =
    val buf   = _scratch
    val start =
      if (byteCount <= 23)
        buf(1) = (0x60 + byteCount).toByte
        1
      else // `byteCount` is < 256, since `scratch` is not larger than that
        buf(0) = 0x78.toByte
        buf(1) = byteCount.toByte
        0
    out.writeBytes(buf, start, CborRenderer.TextStart + byteCount - start)

  def onText[Bytes](value: Bytes, pos: Pos)(using byteAccess: ByteAccess[Bytes]): Unit =
    out = writeInteger(byteAccess.sizeOf(value), 0x60).writeBytes(value)

  def onTextStart(pos: Pos): Unit =
    out = out.writeAsByte(0x7F)

  def onArrayHeader(length: Long, pos: Pos): Unit =
    out = writeInteger(Util.requireNonNegative(length, "length"), 0x80)

  def onArrayStart(pos: Pos): Unit =
    out = out.writeAsByte(0x9F)

  def onMapHeader(length: Long, pos: Pos): Unit =
    out = writeInteger(Util.requireNonNegative(length, "length"), 0xA0)

  def onMapStart(pos: Pos): Unit =
    out = out.writeAsByte(0xBF)

  // only indefinite-length containers are terminated with a BREAK byte, the ends of definite-length arrays and maps
  // are implicit in CBOR
  def onBreak(kind: BreakKind, pos: Pos): Unit =
    if (!BreakKind.isDefinite(kind)) out = out.writeAsByte(0xFF)

  def onTag(value: Tag, pos: Pos): Unit =
    out = writeInteger(value.code, 0xC0)

  def onSimpleValue(value: Int, pos: Pos): Unit =
    out = if (!SimpleValue.isLegal(value))
      val msg = s"$value must be in the range ${SimpleValue.legalRange}, but was $value"
      throw new Borer.Error.InvalidInputData(out, msg)
    else writeInteger(value.toLong, 0xE0)

  def onRawValue[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
    out = out.writeBytes(value)

  def onEndOfInput(): Unit = () // no actual action here

  /*
   * Writes the head of a data item with the given major type (already shifted into the upper three bits) and the
   * given (unsigned) argument with as few `Output` calls as possible:
   * heads of up to three bytes with a single (multi-byte) write, 5-byte heads with a single-byte and a 4-byte write
   * (in local runs of `BorerCborEncodingBenchmark.encodeInts` at least as fast as a bulk write from `scratch`,
   * mostly faster) and 9-byte heads with a single bulk write from `scratch`.
   */
  private def writeInteger(value: Long, majorType: Int): Output =
    if (value <= 23) out.writeAsByte(majorType + value.toInt)
    else if (value >> 8 == 0) out.writeBytes((0x18 + majorType).toByte, value.toByte)
    else if (value >> 16 == 0) out.writeBytes((0x19 + majorType).toByte, (value >> 8).toByte, value.toByte)
    else if (value >> 32 == 0) out.writeAsByte(0x1A + majorType).writeInt(value.toInt)
    else writeHead9(0x1B + majorType, value)

  // writes the given initial byte followed by the given 64-bit argument (in network byte order)
  private def writeHead9(initialByte: Int, value: Long): Output =
    val buf = scratch
    buf(0) = initialByte.toByte
    DirectByteArrayAccess.setOctaByteBigEndian(buf, 1, value)
    out.writeBytes(buf, 0, 9)

  private def scratch: Array[Byte] =
    if (_scratch ne null) _scratch else allocateScratch()

  private def allocateScratch(): Array[Byte] =
    _scratch = new Array[Byte](CborRenderer.ScratchBufferSize)
    _scratch

object CborRenderer extends ((Output, Borer.EncodingConfig) => CborRenderer):
  def apply(out: Output, config: Borer.EncodingConfig) = new CborRenderer(out)

  // the size of the scratch buffer, which must be able to hold a 9-byte head and must not exceed 257,
  // so that the UTF-8 bytes of the strings assembled in it never require a text string head longer than 2 bytes
  private inline val ScratchBufferSize = 256

  // the index in `scratch` at which the UTF-8 bytes of strings are assembled, the space before is reserved for the head
  private inline val TextStart = 2

  // the maximum length (in chars) of char arrays that are UTF-8 encoded directly into `scratch`,
  // longer ones are encoded into a new byte array with `Utf8.encode`
  private inline val MaxFastPathChars = ScratchBufferSize - TextStart

  // the maximum length (in chars) of Strings that are UTF-8 encoded directly into `scratch`, longer ones are encoded
  // into a new byte array with `String.getBytes(UTF_8)`, which (on the JVM) is vectorized for pure ASCII strings
  // and thereby faster than our char-by-char loop for all but short ones: in local runs encoding 500 random ASCII
  // strings the fast path was 75% faster for 4 chars and 30% faster for 16 chars, but 6% slower for 40 chars and
  // about 2x slower for 128 and 253 chars (non-ASCII Latin-1 strings were faster up to 84 chars, equal beyond).
  // 32 is a cutoff between the measured points, which still needs to be confirmed by a proper A/B benchmark run.
  private inline val MaxFastPathStringChars = 32
