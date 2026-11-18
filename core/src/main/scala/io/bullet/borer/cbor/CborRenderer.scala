/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.cbor

import io.bullet.borer.*
import io.bullet.borer.internal.{Renderer, Util}

import java.nio.charset.StandardCharsets.UTF_8

/**
 * Encapsulates basic CBOR encoding logic.
 * Has no internal state and can therefore be a singleton object.
 */
final private[borer] class CborRenderer(var out: Output) extends Renderer:
  import Receiver.{BreakKind, Pos}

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
    out = out.writeAsByte(if (negative) 0x3B else 0x1B).writeLong(value)

  def onFloat16(value: Float, pos: Pos): Unit =
    out = out.writeAsByte(0xF9).writeShort(Float16.floatToShort(value).toShort)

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

  private def writeInteger(value: Long, majorType: Int): Output =
    var v = value
    (if (v > 23) {
       if (v >> 8 != 0) {
         (if (v >> 16 != 0) {
            (if (v >> 32 != 0) {
               out
                 .writeAsByte(0x1B + majorType)
                 .writeInt((v >> 32).toInt)
             } else out.writeAsByte(0x1A + majorType))
              .writeShort((v >> 16).toShort)
          } else out.writeAsByte(0x19 + majorType))
           .writeByte((v >> 8).toByte)
       } else out.writeAsByte(0x18 + majorType)
     } else {
       v += majorType; out
     }).writeByte(v.toByte)

object CborRenderer extends ((Output, Borer.EncodingConfig) => CborRenderer):
  def apply(out: Output, config: Borer.EncodingConfig) = new CborRenderer(out)
