/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.cbor

import java.lang.{Double => JDouble, Float => JFloat}

import io.bullet.borer.{Borer, _}
import io.bullet.borer.internal.{Parser, Util}

import scala.annotation.switch

/**
 * Encapsulates the basic CBOR decoding logic.
 *
 * Also performs the complete structural validation of the input (via a [[CborTracker]]), i.e. it
 * - ensures that BREAKs only appear where allowed,
 * - ensures that the input doesn't end in the middle of an array, map or byte/text string stream,
 * - restricts the data items allowed in byte/text string streams and as the targets of certain tags,
 * - enforces the configured maximum array/map lengths and nesting depth,
 *
 * computes the position context of all data items and emits the synthetic end events of definite-length
 * arrays and maps.
 */
final private[borer] class CborParser[Bytes: ByteAccess](val input: Input[Bytes], config: CborParser.Config)
    extends Parser[Bytes]:

  private var _valueIndex: Long = scala.compiletime.uninitialized

  // performs all structural validation, computes the `pos` of all data items and emits definite-length ends
  private val tracker =
    new CborTracker(null, config.maxArrayLength, config.maxMapLength, config.maxNestingLevels, this)

  def valueIndex: Long = _valueIndex

  /**
   * Reads the next data item from the input and sends it to the given [[Receiver]].
   * The given [[Receiver]] receives exactly one data-item call, followed by zero or more `onBreak` calls for
   * the definite-length arrays and maps completed by the data item.
   * The returned `Int` is the [[DataItem]] code for the data item the [[Receiver]] received.
   */
  def pull(receiver: Receiver): Int =
    tracker.target = receiver

    def decodePositiveInteger(uLong: Long): Int =
      if (Util.isUnsignedInt(uLong))
        tracker.onInt(uLong.toInt)
        DataItem.Int
      else if (Util.isUnsignedLong(uLong))
        tracker.onLong(uLong)
        DataItem.Long
      else
        tracker.onOverLong(negative = false, uLong)
        DataItem.OverLong

    def decodeNegativeInteger(uLong: Long): Int =
      if (Util.isUnsignedInt(uLong))
        tracker.onInt((~uLong).toInt)
        DataItem.Int
      else if (Util.isUnsignedLong(uLong))
        tracker.onLong(~uLong)
        DataItem.Long
      else
        tracker.onOverLong(negative = true, uLong)
        DataItem.OverLong

    def decodeByteString(uLong: Long, indefiniteLength: Boolean): Int =
      if (indefiniteLength)
        tracker.onBytesStart()
        DataItem.BytesStart
      else if (Util.isUnsignedLong(uLong))
        tracker.onBytes(input.readBytes(uLong, this))
        DataItem.Bytes
      else failOverflow("This decoder does not support byte strings with size >= 2^63")

    def decodeTextString(uLong: Long, indefiniteLength: Boolean): Int =
      if (indefiniteLength)
        tracker.onTextStart()
        DataItem.TextStart
      else if (Util.isUnsignedLong(uLong))
        tracker.onText(input.readBytes(uLong, this))
        DataItem.Text
      else failOverflow("This decoder does not support text strings with size >= 2^63")

    def decodeArray(uLong: Long, indefiniteLength: Boolean): Int =
      if (indefiniteLength)
        tracker.onArrayStart()
        DataItem.ArrayStart
      else if (Util.isUnsignedLong(uLong))
        tracker.onArrayHeader(uLong)
        DataItem.ArrayHeader
      else failOverflow("This decoder does not support arrays with size >= 2^63")

    def decodeMap(uLong: Long, indefiniteLength: Boolean): Int =
      if (indefiniteLength)
        tracker.onMapStart()
        DataItem.MapStart
      else if (Util.isUnsignedLong(uLong))
        tracker.onMapHeader(uLong)
        DataItem.MapHeader
      else failOverflow("This decoder does not support maps with size >= 2^63")

    def decodeTag(uLong: Long): Int =
      val tag =
        uLong match
          case 0     => Tag.DateTimeString
          case 1     => Tag.EpochDateTime
          case 2     => Tag.PositiveBigNum
          case 3     => Tag.NegativeBigNum
          case 4     => Tag.DecimalFraction
          case 5     => Tag.BigFloat
          case 21    => Tag.HintBase64url
          case 22    => Tag.HintBase64
          case 23    => Tag.HintBase16
          case 24    => Tag.EmbeddedCBOR
          case 32    => Tag.TextUri
          case 33    => Tag.TextBase64Url
          case 34    => Tag.TextBase64
          case 35    => Tag.TextRegex
          case 36    => Tag.TextMime
          case 55799 => Tag.MagicHeader
          case x     => Tag.Other(x)
      tracker.onTag(tag)
      DataItem.Tag

    def decodeExtra(info: Int, uLong: Long): Int =
      (info: @switch) match
        case 20 | 21 =>
          tracker.onBoolean(info == 21)
          DataItem.Boolean
        case 22 =>
          tracker.onNull()
          DataItem.Null
        case 23 =>
          tracker.onUndefined()
          DataItem.Undefined
        case 24 =>
          uLong.toInt match
            case x if SimpleValue.isLegal(x) => tracker.onSimpleValue(x)
            case x => failInvalidInput(s"Simple value must be in the range ${SimpleValue.legalRange}, but was $x")
          DataItem.SimpleValue
        case 25 =>
          tracker.onFloat16(Float16.shortToFloat(uLong.toInt))
          DataItem.Float16
        case 26 =>
          tracker.onFloat(JFloat.intBitsToFloat(uLong.toInt))
          DataItem.Float
        case 27 =>
          tracker.onDouble(JDouble.longBitsToDouble(uLong))
          DataItem.Double
        case 31 =>
          tracker.onBreak()
          DataItem.Break
        case x =>
          if (SimpleValue.isLegal(x))
            tracker.onSimpleValue(x)
            DataItem.SimpleValue
          else failUnsupported(s"CBOR major type 7 code $x is unsupported by this decoder")

    _valueIndex = -1
    val byte = input.readBytePadded(this)
    if (_valueIndex < 0)
      _valueIndex = input.cursor - 1
      val majorType = byte << 24 >>> 29
      val info      = byte & 0x1F
      val uLong     =
        (info: @switch) match
          case 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 | 15 | 16 | 17 | 18 | 19 | 20 | 21 | 22 |
              23 =>
            info.toLong
          case 24 => input.readBytePadded(this) & 0xFFL
          case 25 => input.readDoubleByteBigEndianPadded(this) & 0xFFFFL
          case 26 => input.readQuadByteBigEndianPadded(this) & 0xFFFFFFFFL
          case 27 => input.readOctaByteBigEndianPadded(this)
          case _  =>
            if (info == 31 && 2 <= majorType && majorType <= 5 || majorType == 7) 0L // handled specially
            else failInvalidInput(s"Additional info `$info` is invalid (major type `$majorType`)")

      (majorType: @switch) match
        case 0 => decodePositiveInteger(uLong)
        case 1 => decodeNegativeInteger(uLong)
        case 2 => decodeByteString(uLong, info == 31)
        case 3 => decodeTextString(uLong, info == 31)
        case 4 => decodeArray(uLong, info == 31)
        case 5 => decodeMap(uLong, info == 31)
        case 6 => decodeTag(uLong)
        case 7 => decodeExtra(info, uLong)
    else
      tracker.onEndOfInput()
      DataItem.EndOfInput

  def padByte(): Byte =
    if (_valueIndex < 0)
      _valueIndex = input.cursor // the index of the END-OF-INPUT "data item"
      0
    else failUnexpectedEOI("8-bit integer")

  def padDoubleByte(remaining: Int): Nothing        = failUnexpectedEOI("16-bit integer")
  def padQuadByte(remaining: Int): Nothing          = failUnexpectedEOI("32-bit integer")
  def padOctaByte(remaining: Int): Nothing          = failUnexpectedEOI("64-bit integer")
  def padBytes(rest: Bytes, missing: Long): Nothing = failUnexpectedEOI(s"at least $missing more bytes")

  private def failUnexpectedEOI(expected: String) = throw new Borer.Error.UnexpectedEndOfInput(lastPos, expected)
  private def failInvalidInput(msg: String)       = throw new Borer.Error.InvalidInputData(lastPos, msg)
  private def failOverflow(msg: String)           = throw new Borer.Error.Overflow(lastPos, msg)
  private def failUnsupported(msg: String)        = throw new Borer.Error.Unsupported(lastPos, msg)

  private[cbor] def lastPos = input.position(_valueIndex)

object CborParser:

  trait Config:
    def maxByteStringLength: Int
    def maxTextStringLength: Int

    /**
     * @return the maximum array length to accept
     */
    def maxArrayLength: Long

    /**
     * @return the maximum map length to accept
     */
    def maxMapLength: Long

    /**
     * @return the maximum number of nesting levels to accept
     */
    def maxNestingLevels: Int

  private val _creator: Parser.Creator[Any, CborParser.Config] =
    (input, byteAccess, config) => new CborParser(input, config)(using byteAccess)

  def creator[Bytes, Conf <: CborParser.Config]: Parser.Creator[Bytes, Conf] =
    _creator.asInstanceOf[Parser.Creator[Bytes, Conf]]
