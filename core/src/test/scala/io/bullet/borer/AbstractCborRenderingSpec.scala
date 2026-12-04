/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.io.{ByteArrayOutputStream, OutputStream}
import java.nio.ByteBuffer

import io.bullet.borer.cbor.CborRenderer

/**
 * Infrastructure for verifying that the [[CborRenderer]] produces the exact same bytes on all kinds of [[Output]]s,
 * incl. small buffer sizes and an immutable [[Output]] relying on the default implementations, as well as an
 * independent reference implementation of the CBOR data item head encoding to compute expected bytes with.
 */
abstract class AbstractCborRenderingSpec extends BorerSuite:

  final class ImmutableOutput(val bytes: Vector[Byte]) extends Output:
    type Self   = ImmutableOutput
    type Result = Array[Byte]

    def writeByte(byte: Byte)                          = new ImmutableOutput(bytes :+ byte)
    def writeBytes(a: Byte, b: Byte)                   = writeByte(a).writeByte(b)
    def writeBytes(a: Byte, b: Byte, c: Byte)          = writeByte(a).writeByte(b).writeByte(c)
    def writeBytes(a: Byte, b: Byte, c: Byte, d: Byte) = writeByte(a).writeByte(b).writeByte(c).writeByte(d)

    def writeBytes[Bytes](value: Bytes)(using ba: ByteAccess[Bytes]) =
      new ImmutableOutput(bytes ++ ba.toByteArray(value))

    def result() = bytes.toArray

    override def toString = s"ImmutableOutput index ${bytes.size}"

  object ImmutableOutputProvider extends Output.ToTypeProvider[Array[Byte]]:
    type Out = ImmutableOutput
    def apply(bufferSize: Int, allowBufferCaching: Boolean) = new ImmutableOutput(Vector.empty)

  // encodes the given value to all outputs (incl. small buffer sizes) and verifies that they all produce the same bytes
  def encode[T: Encoder](value: T, config: Cbor.EncodingConfig = Cbor.EncodingConfig.default): Array[Byte] =
    val config8  = config.copy(bufferSize = 8)
    val expected = Cbor.encode(value).withConfig(config).toByteArray
    Cbor.encode(value).withConfig(config8).toByteArray ==> expected
    ByteAccess.ForByteBuffer.toByteArray(Cbor.encode(value).withConfig(config8).toByteBuffer) ==> expected
    val baos = new ByteArrayOutputStream()
    Cbor.encode(value).withConfig(config).to[OutputStream](baos).result
    baos.toByteArray ==> expected
    Cbor.encode(value).withConfig(config).to[Array[Byte]](using ImmutableOutputProvider).result ==> expected
    expected

  // drives a `CborRenderer` directly (i.e. without the structural validation of the `CborTracker`, e.g. for headers
  // of containers that are too large to actually be written) on all outputs and verifies that they all produce the
  // same bytes
  def render(f: CborRenderer => Unit): Array[Byte] =
    def run(out: Output): Any =
      val renderer = new CborRenderer(out)
      f(renderer)
      renderer.onEndOfInput()
      renderer.out.result()
    val expected = run(new Output.ToByteArray(4096, allowBufferCaching = false)).asInstanceOf[Array[Byte]]
    run(new Output.ToByteArray(8, allowBufferCaching = false)).asInstanceOf[Array[Byte]] ==> expected
    ByteAccess.ForByteBuffer.toByteArray(
      run(new Output.ToByteBuffer(8, allowBufferCaching = false)).asInstanceOf[ByteBuffer]) ==> expected
    val baos = new ByteArrayOutputStream()
    run(new Output.ToOutputStream(baos))
    baos.toByteArray ==> expected
    run(new ImmutableOutput(Vector.empty)).asInstanceOf[Array[Byte]] ==> expected
    expected

  /**
   * Independent reference implementation of the (preferred, i.e. shortest) CBOR encoding of a data item head
   * (RFC 8949, section 3): the major type in the high 3 bits of the initial byte, followed by the argument either
   * directly in the low 5 bits (for arguments < 24) or as 1, 2, 4 or 8 big-endian bytes (additional info 24 to 27).
   * The argument is interpreted as an unsigned 64-bit value.
   */
  def head(majorType: Int, argument: Long): Array[Byte] =
    val initial                  = majorType << 5
    def fitsInto(byteCount: Int) = java.lang.Long.compareUnsigned(argument, 1L << (8 * byteCount)) < 0
    if (java.lang.Long.compareUnsigned(argument, 24) < 0) Array((initial | argument.toInt).toByte)
    else
      val (additionalInfo, byteCount) =
        if (fitsInto(1)) (24, 1)
        else if (fitsInto(2)) (25, 2)
        else if (fitsInto(4)) (26, 4)
        else (27, 8)
      ((initial | additionalInfo).toByte +: (byteCount - 1 to 0 by -1).map(i => (argument >>> (8 * i)).toByte)).toArray

  // reference CBOR encoding of an integer in the range [-2^64, 2^64 - 1] (major types 0 and 1)
  def integer(value: BigInt): Array[Byte] =
    require(value >= -BigInt(2).pow(64) && value < BigInt(2).pow(64))
    if (value >= 0) head(0, value.toLong) else head(1, (-1 - value).toLong)

  def hex(bytes: Array[Byte]): String = bytes.map(b => f"${b & 0xFF}%02X").mkString

  def bytes(hexString: String): Array[Byte] =
    hexString.grouped(2).map(Integer.parseInt(_, 16).toByte).toArray
