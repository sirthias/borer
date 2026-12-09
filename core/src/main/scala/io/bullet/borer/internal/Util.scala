/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.internal

import scala.annotation.tailrec
import scala.deriving.Mirror
import scala.reflect.ClassTag
import scala.util.control.NonFatal
import java.lang.Long as JLong

private[borer] object Util:

  val isJS  = 1.0.toString == "1"
  val isJVM = !isJS

  // "platform-independent" toString for Doubles, appends a ".0" suffix on JS, if required
  def floatToString(value: Float): String = fixFloatingPointNumbersOnJS(java.lang.Float.toString(value))

  // "platform-independent" toString for Doubles, appends a ".0" suffix on JS, if required
  def doubleToString(value: Double): String = fixFloatingPointNumbersOnJS(java.lang.Double.toString(value))

  private def fixFloatingPointNumbersOnJS(s: String): String =
    // check, whether the string consists only of digits (except for the first char, which might be a minus sign)
    @tailrec def onlyDigits(ix: Int): Boolean = ix <= 0 || { val c = s(ix); '0' <= c && c <= '9' && onlyDigits(ix - 1) }
    if (isJS && onlyDigits(s.length - 1)) s + ".0" else s

  inline def requireNonNegative(value: Int, name: String): Int =
    requireNonNegative(value.toLong, name).toInt

  inline def requireNonNegative(value: Long, name: String): Long =
    if (value < 0) throw new IllegalArgumentException(s"$name must be >= 0, but was $value")
    else value

  inline def requirePositive(value: Int, name: String): Int =
    requirePositive(value.toLong, name).toInt

  inline def requirePositive(value: Long, name: String): Long =
    if (value <= 0) throw new IllegalArgumentException(s"$name must be > 0, but was $value")
    else value

  inline def requireRange(value: Int, min: Int, max: Int, name: String): Int =
    requireRange(value.toLong, min.toLong, max.toLong, name).toInt

  inline def requireRange(value: Long, min: Long, max: Long, name: String): Long =
    if (min <= value && value <= max) value
    else throw new IllegalArgumentException(s"$name must be in the range [$min, $max], but was $value")

  def isPowerOf2(i: Int): Boolean = Integer.lowestOneBit(i) == i

  private val _identityFunc   = (x: Any) => x
  def identityFunc[T]: T => T = _identityFunc.asInstanceOf[T => T]

  inline def isChar(x: Int): Boolean              = (x >> 16) == 0
  inline def isByte(x: Int): Boolean              = (x >> 7) == (x >> 31)
  inline def isShort(x: Int): Boolean             = (x >> 15) == (x >> 31)
  inline def isInt(x: Long): Boolean              = (x >> 31) == (x >> 63)
  inline def isUnsignedInt(uLong: Long): Boolean  = uLong >> 31 == 0
  inline def isUnsignedLong(uLong: Long): Boolean = uLong >= 0

  inline def typeName[T](using m: Mirror.Of[T]): String = valueOf[m.MirroredLabel]

  def emptyArray[T](using ct: ClassTag[T]): Array[T] =
    (ct.runtimeClass match {
      case java.lang.Byte.TYPE      => Array.emptyByteArray
      case java.lang.Short.TYPE     => Array.emptyShortArray
      case java.lang.Character.TYPE => Array.emptyCharArray
      case java.lang.Integer.TYPE   => Array.emptyIntArray
      case java.lang.Long.TYPE      => Array.emptyLongArray
      case java.lang.Float.TYPE     => Array.emptyFloatArray
      case java.lang.Double.TYPE    => Array.emptyDoubleArray
      case java.lang.Boolean.TYPE   => Array.emptyBooleanArray
      case _                        => java.lang.reflect.Array.newInstance(ct.runtimeClass, 0)
    }).asInstanceOf[Array[T]]

  def toBigEndianBytes(uLong: Long): Array[Byte] =
    val bytes = new Array[Byte](8)
    bytes(0) = (uLong >>> 56).toByte
    bytes(1) = (uLong >>> 48).toByte
    bytes(2) = (uLong >>> 40).toByte
    bytes(3) = (uLong >>> 32).toByte
    bytes(4) = (uLong >>> 24).toByte
    bytes(5) = (uLong >>> 16).toByte
    bytes(6) = (uLong >>> 8).toByte
    bytes(7) = uLong.toByte
    bytes

  def canBeRepresentedAsFloat16(value: Float): Boolean =
    val bits = java.lang.Float.floatToIntBits(value)
    // Float has 23 mantissa bits, Float16 has only 10
    // so the 13 lower bits of the mantissa must be zero
    (bits & ((1 << 13) - 1)) == 0 && { // are the 13 lower bits of the mantissa zero?
      val exp             = (bits << 1) >>> 24 // move out sign bit and get 8 bit exponent
      exp == 0 || exp == 0xFF || { // is exp a special value?
        val normalizedExp = exp - 127          // reverse exponent bias
        (normalizedExp >> 4) == (normalizedExp >> 31) // does normalizedExp fit into 5 bits?
      }
    }

  inline def canBeRepresentedAsFloat(value: Double): Boolean = value.isNaN || value.toFloat.toDouble == value

  def inPlaceNegate(bytes: Array[Byte]): Unit =
    @tailrec def rec(ix: Int): Unit =
      if (ix < bytes.length)
        bytes(ix) = (~bytes(ix).toInt).toByte; rec(ix + 1)
    rec(0)

  /**
   * Returns true if the given string is a number literal according to the JSON grammar (RFC 8259, section 6),
   * i.e. `-? (0 | [1-9][0-9]*) (\.[0-9]+)? ([eE][+-]?[0-9]+)?`, without any surrounding whitespace,
   * that has at most `maxMantissaDigits` digits before the exponent and an exponent with an absolute value of
   * at most `maxAbsExponent`.
   */
  def isJsonNumber(s: String, maxMantissaDigits: Int = Int.MaxValue, maxAbsExponent: Int = Int.MaxValue): Boolean =
    val len                    = s.length
    var ix                     = if (len > 0 && s.charAt(0) == '-') 1 else 0
    inline def isDigit(i: Int) = i < len && { val c = s.charAt(i); '0' <= c && c <= '9' }
    inline def isChar(c: Char) = ix < len && s.charAt(ix) == c
    def digits(): Int          = // consumes all digits at the current index and returns their count
      val start = ix
      while (isDigit(ix)) ix += 1
      ix - start
    def exponentOk(): Boolean = // consumes the exponent digits and checks their value
      var exp = 0L
      while (isDigit(ix) && exp <= maxAbsExponent)
        exp = exp * 10 + (s.charAt(ix) - '0')
        ix += 1
      exp <= maxAbsExponent

    var mantissaDigits = 1
    if (isChar('0')) ix += 1 // a leading zero must not be followed by more integer digits
    else mantissaDigits = digits()
    if (mantissaDigits > 0 && isChar('.'))
      ix += 1
      val fractionDigits = digits()
      mantissaDigits = if (fractionDigits > 0) mantissaDigits + fractionDigits else 0
    mantissaDigits > 0 && mantissaDigits <= maxMantissaDigits && {
      if (ix < len && (s.charAt(ix) | 0x20) == 'e')
        ix += 1
        if (isChar('+') || isChar('-')) ix += 1
        isDigit(ix) && exponentOk() && ix == len
      else ix == len
    }

  /**
   * Returns a positive number if the first `charsLen` characters of `chars` compare greater than `string`,
   * zero if equal, and a negative number if less.
   */
  def charsStringCompare(chars: Array[Char], charsLen: Int, string: String): Int =
    val limit                      = math.min(charsLen, string.length)
    @tailrec def rec(ix: Int): Int =
      if (ix < limit)
        val diff = chars(ix).toInt - string.charAt(ix).toInt
        if (diff != 0) diff else rec(ix + 1)
      else charsLen - string.length
    rec(0)

  /**
   * Returns a positive number if the first `aLen` characters of `a` compare greater than `b`,
   * zero if equal, and a negative number if less.
   */
  def charsCharsCompare(a: Array[Char], aLen: Int, b: Array[Char]): Int =
    val limit                      = math.min(aLen, b.length)
    @tailrec def rec(ix: Int): Int =
      if (ix < limit)
        val diff = a(ix).toInt - b(ix).toInt
        if (diff != 0) diff else rec(ix + 1)
      else aLen - b.length
    rec(0)

  /**
   * Renders the decimal digits of the given value backwards into `buf`, so that the last digit ends up at index
   * `endIx - 1`, and returns the index of the first (most significant) digit.
   * `value` is interpreted as an **unsigned** 64-bit value, so no minus sign is ever rendered and, for example,
   * `-1L` renders as "18446744073709551615". Zero renders as the single digit "0".
   *
   * Values below 10 are written as a single byte. All larger values are written as up to three 8-byte chunks with
   * leading zeros. So, depending on the magnitude of `value`, the 1, 8, 16 or 24 bytes before `endIx` are
   * overwritten, including some bytes before the returned start index. Callers must therefore only write anything
   * that precedes the digits (sign, quote, separator) *after* calling this method.
   *
   * `endIx` must be >= 24 and <= `buf.length`. This is NOT checked!
   *
   * Original SWAR logic by Paul Khuong:
   * https://pvk.ca/Blog/2017/12/22/appnexus-common-framework-its-out-also-how-to-print-integers-faster/
   */
  def renderLongDigits(value: Long, buf: Array[Byte], endIx: Int): Int =
    // turns `hi` and `lo` (both < 10000) into a little-endian word holding 8 digit values (0-9), most significant first
    def encodeTenThousands(hi: Long, lo: Long): Long =
      val merged   = hi | (lo << 32)
      val top      = ((merged * 10486L) >>> 20) & ((0x7FL << 32) | 0x7FL)
      val bot      = merged - 100L * top
      val hundreds = (bot << 16) + top
      val tens     = ((hundreds * 103L) >>> 10) & ((0xFL << 48) | (0xFL << 32) | (0xFL << 16) | 0xFL)
      tens + ((hundreds - 10L * tens) << 8)

    // encodes the given value (< 10^8) into 8 digits and writes them as ASCII into `buf` ending at index `end`
    def putChunk(value: Long, end: Int): Long =
      val hi     = value / 10000L
      val digits = encodeTenThousands(hi, value - hi * 10000L)
      DirectByteArrayAccess.setOctaByteLittleEndian(buf, end - 8, 0x3030303030303030L | digits)
      digits

    // the index of the first significant digit in the 8-digit chunk ending at `end`,
    // never more than `end - 1`, so that 0 is rendered as "0"
    def firstDigitIx(digits: Long, end: Int): Int =
      end - 8 + (JLong.numberOfTrailingZeros(digits | (1L << 56)) >> 3)

    if (JLong.compareUnsigned(value, 10L) < 0) // fast path for single-digit values
      buf(endIx - 1) = (0x30 + value).toByte
      endIx - 1
    else if (JLong.compareUnsigned(value, 100000000L) < 0) // at most 8 digits
      firstDigitIx(putChunk(value, endIx), endIx)
    else if (JLong.compareUnsigned(value, 10000000000000000L) < 0) // 9 to 16 digits
      val top = value / 100000000L
      putChunk(value - top * 100000000L, endIx)
      firstDigitIx(putChunk(top, endIx - 8), endIx - 8)
    else // 17 to 20 digits
      // unsigned division by 10^16 = 2^16 * 152587890625, top is in [1, 1844]
      val top       = (value >>> 16) / 152587890625L
      val remainder = value - top * 10000000000000000L // < 10^16, so a non-negative signed Long
      val middle    = remainder / 100000000L
      putChunk(remainder - middle * 100000000L, endIx)
      putChunk(middle, endIx - 8)
      firstDigitIx(putChunk(top, endIx - 16), endIx - 16)

  extension [T](underlying: Iterator[T])
    def prepend(element: T): Iterator[T] =
      new Iterator[T] {
        private var pending  = true
        def hasNext: Boolean = pending || underlying.hasNext

        def next(): T =
          if (pending)
            pending = false
            element
          else underlying.next()
      }

  extension (sc: StringContext)
    def hex(args: Any*): Array[Byte] =
      val hexString = sc.s(args*)
      try
        if ((hexString.length & 1) != 0) sys.error("string length is not even")
        hexString.grouped(2).map(Integer.parseInt(_, 16).toByte).toArray
      catch
        case NonFatal(e) =>
          throw new IllegalArgumentException(s"`$hexString` is not a valid hex string", e)
