/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import io.bullet.borer.output.*

import scala.annotation.tailrec

/**
 * Abstraction over serialization output.
 *
 * The implementation can be either mutable or immutable.
 */
trait Output { outer =>
  type Self <: Output // { type Self <: outer.Self } // uncommenting this makes Scala 3 compiler get stuck in the typer
  type Result

  def writeByte(byte: Byte): Self
  def writeBytes(a: Byte, b: Byte): Self
  def writeBytes(a: Byte, b: Byte, c: Byte): Self
  def writeBytes(a: Byte, b: Byte, c: Byte, d: Byte): Self

  /**
   * Writes the given 16-bit value to the output using NETWORK BYTE order (i.e. BIG ENDIAN),
   * independently of the platform's endianess.
   */
  def writeShort(value: Short): Self =
    writeBytes((value >> 8).toByte, value.toByte)

  /**
   * Writes the given 32-bit value to the output using NETWORK BYTE order (i.e. BIG ENDIAN),
   * independently of the platform's endianess.
   */
  def writeInt(value: Int): Self =
    writeBytes((value >> 24).toByte, (value >> 16).toByte, (value >> 8).toByte, value.toByte)

  /**
   * Writes the given 64-bit value to the output using NETWORK BYTE order (i.e. BIG ENDIAN),
   * independently of the platform's endianess.
   */
  def writeLong(value: Long): Self =
    writeInt((value >> 32).toInt).writeInt(value.toInt).asInstanceOf[Self]

  def writeBytes[Bytes: ByteAccess](bytes: Bytes): Self

  /**
   * Writes the `length` bytes starting at index `offset` of the given array.
   *
   * The caller may reuse (and overwrite) the given array after this call returns,
   * so implementations must not hold on to it.
   *
   * The default implementation copies the given range into a new array and delegates to the generic
   * `writeBytes`. Implementations should override it with a more efficient variant where possible.
   */
  def writeBytes(bytes: Array[Byte], offset: Int, length: Int): Self =
    val copy = new Array[Byte](length)
    System.arraycopy(bytes, offset, copy, 0, length)
    writeBytes(copy)

  def result(): Result
}

object Output
    extends ToByteArrayOutput with ToByteBufferOutput with ToFileOutput with ToOutputStreamOutput with ToUnitOutput:

  // #provider
  /**
   * Responsible for providing an Output that produces instances of [[T]].
   */
  trait ToTypeProvider[T]:
    type Out <: Output { type Result = T }
    def apply(bufferSize: Int, allowBufferCaching: Boolean): Out

  /**
   * Responsible for providing an Output that outputs into the given value [[T]].
   */
  trait ToValueProvider[T]:
    type Out <: Output { type Result = T }
    def apply(value: T, bufferSize: Int, allowBufferCaching: Boolean): Out

  // #provider

  extension (underlying: Output)
    inline def writeAsByte(i: Int): underlying.Self = underlying.writeByte(i.toByte)

    inline def writeAsByte(c: Char): underlying.Self           = underlying.writeByte(c.toByte)
    inline def writeAsBytes(a: Char, b: Char): underlying.Self = underlying.writeBytes(a.toByte, b.toByte)

    inline def writeAsBytes(a: Char, b: Char, c: Char): underlying.Self =
      underlying.writeBytes(a.toByte, b.toByte, c.toByte)

    inline def writeAsBytes(a: Char, b: Char, c: Char, d: Char): underlying.Self =
      underlying.writeBytes(a.toByte, b.toByte, c.toByte, d.toByte)

    /**
     * Writes the lower 8 bits of all chars of the given string, one byte per char.
     *
     * Strings of up to 16 chars are written with (at most four) multi-byte writes, which is cheaper than allocating
     * a buffer. Longer strings are copied, in chunks of up to 256 bytes, into a local buffer that is written in bulk.
     */
    def writeStringAsAsciiBytes(s: String): underlying.Self =
      val len = s.length
      if (len > 16)
        val buf         = new Array[Byte](Math.min(len, 256))
        var out: Output = underlying
        var ix          = 0
        while (ix < len)
          val n = Math.min(len - ix, buf.length)
          var i = 0
          while (i < n)
            buf(i) = s.charAt(ix + i).toByte
            i += 1
          out = out.writeBytes(buf, 0, n)
          ix += n
        out.asInstanceOf[underlying.Self]
      else
        @tailrec def rec(out: Output, ix: Int): Output =
          len - ix match
            case 0 => out
            case 1 => out.writeAsByte(s.charAt(ix))
            case 2 => out.writeAsBytes(s.charAt(ix), s.charAt(ix + 1))
            case 3 => out.writeAsBytes(s.charAt(ix), s.charAt(ix + 1), s.charAt(ix + 2))
            case _ => rec(out.writeAsBytes(s.charAt(ix), s.charAt(ix + 1), s.charAt(ix + 2), s.charAt(ix + 3)), ix + 4)
        rec(underlying, 0).asInstanceOf[underlying.Self]
