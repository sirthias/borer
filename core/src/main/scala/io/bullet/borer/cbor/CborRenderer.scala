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

/**
 * Encapsulates basic CBOR encoding logic.
 */
final private[borer] class CborRenderer(var out: Output) extends Renderer:
  import Receiver.{BreakKind, Pos}

  // reusable buffer for assembling 9-byte data item heads before writing them to `out` in bulk
  private val scratch = new Array[Byte](CborRenderer.ScratchBufferSize)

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
    onText(value.getBytes(UTF_8), pos)

  def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit =
    onText(Utf8.encode(if (length == buffer.length) buffer else java.util.Arrays.copyOfRange(buffer, 0, length)), pos)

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

object CborRenderer extends ((Output, Borer.EncodingConfig) => CborRenderer):
  def apply(out: Output, config: Borer.EncodingConfig) = new CborRenderer(out)

  // the size of the scratch buffer, which must be able to hold a 9-byte head
  private inline val ScratchBufferSize = 16
