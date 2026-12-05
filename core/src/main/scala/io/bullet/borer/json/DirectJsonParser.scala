/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.json

import io.bullet.borer.*
import io.bullet.borer.Receiver.{BreakKind, Pos}
import io.bullet.borer.internal.{CharArrayCache, Parser, Util}

import java.lang.Long as JLong
import java.nio.charset.StandardCharsets
import java.util
import scala.annotation.{switch, tailrec}

/**
 * Variant of the [[JsonParser]] that is specialized for parsing directly from byte arrays.
 * Shares the configuration and constants of the [[JsonParser]] companion object.
 * Also performs inline UTF-8 decoding from raw bytes.
 *
 * Only used on the JVM and Scala Native (see the platform-specific `DirectParser` objects).
 *
 * In contrast to the [[JsonParser]] this parser dispatches JSON strings in value position (i.e. not map keys)
 * that consist solely of ASCII characters without escapes as `String` data items, which are created directly
 * from the input bytes. All other strings (incl. all map keys) are dispatched as `Chars`.
 *
 * This [[Receiver]] only produces data items that can be directly represented in JSON, specifically
 * - null
 * - Boolean
 * - Int
 * - Long
 * - Float (if a decimal number can be (easily) represented as a float)
 * - Double (if a decimal number can be (easily) represented as a double)
 * - NumberString (if a decimal number cannot easily be represented as a float or double)
 * - String
 * - Indefinite-Length Array
 * - Indefinite-Length Map
 *
 * These data items are never produced:
 * - undefined
 * - Overlong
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
final private[borer] class DirectJsonParser(bytes: Array[Byte], val config: JsonParser.Config)
    extends Parser[Array[Byte]]:

  import JsonParser.*

  val input: Input.FromByteArray = new Input.FromByteArray(bytes)

  private val allowDoubleParsing = !config.readDecimalNumbersOnlyAsNumberStrings

  private var chars: Array[Char] =
    if (config.allowBufferCaching) CharArrayCache.acquire(config.initialCharbufferSize)
    else new Array[Char](config.initialCharbufferSize)

  private var state: Int        = EXPECT_VALUE
  private var cursorExtra: Int  = scala.compiletime.uninitialized
  private var auxLong: Long     = scala.compiletime.uninitialized
  private var _valueIndex: Long = scala.compiletime.uninitialized
  private var level: Int        = scala.compiletime.uninitialized // valid range: 0..64

  // keeps the type of each level as a bit map: 0 -> Array, 1 -> Map
  // the current level is always the LSB (bit 0)
  private var levelType: Long = scala.compiletime.uninitialized

  private var nextChar: Int = nextCharAfterWhitespace()

  def valueIndex: Long = _valueIndex - 1

  def release(): Unit =
    if (config.allowBufferCaching)
      CharArrayCache.release(chars)
      chars = null

  /**
   * Reads the next data item from the input and sends it to the given [[Receiver]].
   * The given [[Receiver]] receives exactly one call to one of its methods.
   * (JSON only has indefinite-length arrays and maps, so there are never any synthetic end events.)
   * The returned `Int` is the [[DataItem]] code for the value the [[Receiver]] received.
   */
  def pull(receiver: Receiver): Int =

    def appendChar(charCursor: Int, c: Char): Int =
      val newCursor = charCursor + 1
      ensureCharsLen(newCursor)
      chars(charCursor) = c
      newCursor

    def parseNull(pos: Pos): Int =
      val quad = input.readQuadByteBigEndianPadded(this)
      if ((quad >>> 8) == 0x00756C6C) // "ull"
        nextChar = nextCharAfterWhitespace(quad & 0xFF)
        receiver.onNull(pos)
        DataItem.Null
      else failSyntaxError(-5, "`null`")

    def parseFalse(pos: Pos): Int =
      if (input.readQuadByteBigEndianPadded(this) == 0x616C7365) // "alse"
        fetchNextChar()
        receiver.onBoolean(false, pos)
        DataItem.Boolean
      else failSyntaxError(-6, "`false`")

    def parseTrue(pos: Pos): Int =
      val quad = input.readQuadByteBigEndianPadded(this)
      if ((quad >>> 8) == 0x00727565) // "rue"
        nextChar = nextCharAfterWhitespace(quad & 0xFF)
        receiver.onBoolean(true, pos)
        DataItem.Boolean
      else failSyntaxError(-5, "`true`")

    def parseNumberStringExponentPart(len: Int, pos: Pos): Int =
      val c      = input.readBytePadded(this).toInt
      var newLen = len
      if (c != '-' && c != '+') unread(1) else newLen += 1
      newLen = parseInitialDigits(0L, newLen)
      if (newLen == len) failSyntaxError("DIGIT")
      val exp = -auxLong.toInt
      if (exp < 0 || config.maxNumberAbsExponent < exp) failNumberExponentTooLarge(newLen)
      val numberString = antePrecedingBytesAsAsciiString(newLen)
      nextChar = nextCharAfterWhitespace(nextChar)
      receiver.onNumberString(numberString, pos)
      DataItem.NumberString

    // produces the new number string length as a return value, in `nextChar` the first non-digit character (stopchar)
    // and in `auxLong` the negative (!) parsed value or > 0 if the parsed value cannot be represented in a Long.
    def parseInitialDigits(firstDigit: Long, len: Int): Int =
      // fetch 8 bytes (chars) at the same time with the first becoming the (left-most) MSB of the `octa` long
      val octa = input.readOctaByteBigEndianPadded(this)

      // bytes containing ['0'..'9'] become 0..9, all others become >= 10
      val digs = octa ^ 0x3030303030303030L

      // bytes containing ['0'..'9'] or [0xB0-0xB9] get their MSBit unset (< 0x80), all others have it set (>= 0x80)
      var mask = (digs & 0x7F7F7F7F7F7F7F7FL) + 0x7676767676767676L

      // bytes containing ['0'..'9'] become zero, all others 0x80
      mask = (octa | mask) & 0x8080808080808080L

      val nlz        = JLong.numberOfLeadingZeros(mask)
      val digitCount = nlz >> 3 // the number of actual digit chars before a non-digit character (stopchar) [0..8]

      // use the idling ALUs to pre-compute these values, which we are likely to need anyway
      val stopChar    = (octa << nlz >>> 56).toInt
      val newLen      = len + digitCount
      val unreadCount = 7 - digitCount

      inline def returnWith(value: Long): Int =
        unread(unreadCount)
        nextChar = stopChar
        auxLong = -value
        newLen

      digitCount match
        case 0 => returnWith(firstDigit)
        case 1 => returnWith(firstDigit * 10 + (digs >>> 56))
        case 2 => returnWith(longFrom4Digits((firstDigit << 32) | (digs >>> 56 << 16) | (digs << 8 >>> 56)))
        case 3 =>
          val m = (firstDigit << 48) | (digs >>> 56 << 32) | ((digs & 0x00FF000000000000L) >>> 32) | (digs << 16 >>> 56)
          returnWith(longFrom4Digits(m))
        case 4 => returnWith(longFrom8Digits((firstDigit << 32) | (digs >>> 32)))
        case 5 => returnWith(longFrom8Digits((firstDigit << 40) | (digs >>> 24)))
        case 6 => returnWith(longFrom8Digits((firstDigit << 48) | (digs >>> 16)))
        case 7 => returnWith(longFrom8Digits((firstDigit << 56) | (digs >>> 8)))
        case 8 =>
          parseSubsequentDigits(-longFrom8Digits((firstDigit << 56) | (digs >>> 8)) * 10 - (digs & 0xFFL), newLen)

    // produces the new number string length as a return value, in `nextChar` the first non-digit character (stopchar)
    // and in `auxLong` the negative (!) parsed value or > 0 if the parsed value cannot be represented in a Long.
    @tailrec def parseSubsequentDigits(value: Long, len: Int): Int =
      // fetch 8 bytes (chars) at the same time with the first becoming the (left-most) MSB of the `octa` long
      val octa = input.readOctaByteBigEndianPadded(this)

      // bytes containing ['0'..'9'] become 0..9, all others become >= 10
      val digs = octa ^ 0x3030303030303030L

      // bytes containing ['0'..'9'] or [0xB0-0xB9] get their MSBit unset (< 0x80), all others have it set (>= 0x80)
      var mask = (digs & 0x7F7F7F7F7F7F7F7FL) + 0x7676767676767676L

      // bytes containing ['0'..'9'] become zero, all others 0x80
      mask = (octa | mask) & 0x8080808080808080L

      val nlz        = JLong.numberOfLeadingZeros(mask)
      val digitCount = nlz >> 3 // the number of actual digit chars before a non-digit character (stopchar) [0..8]

      inline def v1 = value * 10 - (digs >>> 56)
      inline def v2 = value * 100 - (digs >>> 56) * 10 - (digs << 8 >>> 56)

      inline def v3 =
        value * 1000 - longFrom4Digits {
          (digs >>> 56 << 32) | ((digs & 0x00FF000000000000L) >>> 32) | (digs << 16 >>> 56)
        }

      inline def v4 =
        value * 10000 - longFrom4Digits {
          val a = (digs >>> 48 << 32) | (digs << 16 >>> 48) // 0x00000a0b00000c0d
          val b = a & 0x0000FF000000FF00L                   // 0x00000a0000000c00
          val x = (a ^ b) | (b << 8)                        // 0x000a000b000c000d
          x
        }
      inline def v5 = value * 100000 - longFrom8Digits(digs >>> 24)
      inline def v6 = value * 1000000 - longFrom8Digits(digs >>> 16)
      inline def v7 = value * 10000000 - longFrom8Digits(digs >>> 8)
      inline def v8 = value * 100000000 - longFrom8Digits(digs)

      // use the idling ALUs to pre-compute these values, which we are likely to need anyway
      val stopChar    = (octa << nlz >>> 56).toInt
      val newLen      = len + digitCount
      val unreadCount = 7 - digitCount

      inline def returnWith(value: Long): Int =
        unread(unreadCount)
        nextChar = stopChar
        auxLong = value
        newLen

      digitCount match
        case 0 => returnWith(value)
        case 1 => returnWith(if (0 >= value && value >= Long.MinValue / 10) v1 else 1)
        case 2 => returnWith(if (0 >= value && value >= Long.MinValue / 100) v2 else 1)
        case 3 => returnWith(if (0 >= value && value >= Long.MinValue / 1000) v3 else 1)
        case 4 => returnWith(if (0 >= value && value >= Long.MinValue / 10000) v4 else 1)
        case 5 => returnWith(if (0 >= value && value >= Long.MinValue / 100000) v5 else 1)
        case 6 => returnWith(if (0 >= value && value >= Long.MinValue / 1000000) v6 else 1)
        case 7 => returnWith(if (0 >= value && value >= Long.MinValue / 10000000) v7 else 1)
        case 8 => parseSubsequentDigits(if (0 >= value && value >= Long.MinValue / 100000000) v8 else 1, newLen)

    /*
     * Parses a JSON number and dispatches it to the [[Receiver]] either as
     * - Int
     * - Long
     * - Double
     * - or NumberString,
     *
     * whatever is the most efficient form that the number can be easily and losslessly represented in.
     * Since [[Int]] is just the smaller variant of [[Long]] the core task is finding out, without much overhead,
     * whether the number fits losslessly in a [[Long]] or a [[Double]].
     * If neither is possible the fallback is always the NumberString, which
     * transports the number in exactly the format that is present in the JSON source.
     *
     * A side-task is to determine whether the number violates the JSON spec and produce the
     * respective error if that should be the case.
     *
     * @param firstDigit the initial value to start parsing with (as the negative of the actual number)
     * @param strLen the number of already parsed characters belonging to the number string
     * @param negative true if the JSON number is negative
     * @param pos the position context of the number
     * @return DataItem code for the value the Receiver received
     */
    def parseNumber(firstDigit: Long, strLen: Int, negative: Boolean, pos: Pos): Int =
      def dispatchNumberString(len: Int) =
        receiver.onNumberString(antePrecedingBytesAsAsciiString(len), pos)
        DataItem.NumberString
      def dispatchDouble(d: Double) =
        receiver.onDouble(if (negative || d == 0.0) d else -d, pos)
        DataItem.Double
      def dispatchIntOrLong(len: Int, negValue: Long) =
        var long = negValue
        if (negative || negValue != Long.MinValue && { long = -negValue; true })
          if (Util.isInt(long))
            receiver.onInt(long.toInt, pos)
            DataItem.Int
          else
            receiver.onLong(long, pos)
            DataItem.Long
        else dispatchNumberString(len)
      def parseNumberStringExponentPartOrDispatchNumberString(len: Int, stopChar: Int) =
        if ((stopChar | 0x20) != 'e')
          val result = dispatchNumberString(len)
          nextChar = nextCharAfterWhitespace(stopChar)
          result
        else parseNumberStringExponentPart(len + 1, pos)

      var len               = strLen
      var stopChar          = 0
      var maxMantissaEndLen = len + config.maxNumberMantissaDigits - 1
      var negMantissa       =
        if (firstDigit == 0)
          stopChar = input.readBytePadded(this) & 0xFF
          if ((stopChar ^ 0x30) < 10)
            nextChar = stopChar
            failSyntaxError("'.', 'e' or 'E'")
          firstDigit
        else
          len = parseInitialDigits(firstDigit, len)
          stopChar = nextChar
          auxLong
      if (negMantissa <= 0) // otherwise the integral part (before the decimal point) doesn't fit into 63 bit
        var negFractionDigits = 0
        if (stopChar == '.')
          val len0 = len + 1
          maxMantissaEndLen += 1
          len = parseSubsequentDigits(negMantissa, len0)
          stopChar = nextChar
          negMantissa = auxLong
          negFractionDigits = len0 - len
          if (negFractionDigits == 0) failSyntaxError("DIGIT")
        if (len > maxMantissaEndLen) failNumberMantissaTooLong(-len)
        if (negMantissa <= 0) // otherwise the mantissa (value with the decimal point removed) doesn't fit into 63 bit
          var expNeg    = false
          var expDigits = 0
          val posExp    =
            if ((stopChar | 0x20) == 'e')
              val c = input.readBytePadded(this) & 0xFF
              expNeg = c == '-'
              val len0 = if (!expNeg && c != '+')
                unread(1)
                len + 1
              else len + 2
              len = parseInitialDigits(0L, len0)
              stopChar = nextChar
              expDigits = len - len0
              if (expDigits == 0) failSyntaxError("DIGIT")
              val e = -auxLong.toInt
              if (e < 0 || config.maxNumberAbsExponent < e) failNumberExponentTooLarge(-expDigits)
              e
            else 0
          val exp    = if (expNeg) negFractionDigits - posExp else negFractionDigits + posExp
          val result =
            if (exp != 0)
              if (exp > 0)
                if (exp < 19 && negMantissa > long10pow(exp << 1))
                  // the value is an integer that fits into a 63 bit Long
                  dispatchIntOrLong(len, negMantissa * long10pow((exp << 1) + 1))
                else if (allowDoubleParsing && negMantissa > -(1L << 53) && exp < 23)
                  // the value is an integer that can be represented losslessly by a Double
                  dispatchDouble(negMantissa * double10pow(exp))
                else dispatchNumberString(len)
              else if (allowDoubleParsing && negMantissa > -(1L << 53) && exp > -23)
                // the value is a decimal number that can be represented losslessly by a Double
                dispatchDouble(negMantissa.toDouble / double10pow(-exp))
              else dispatchNumberString(len)
            else dispatchIntOrLong(len, negMantissa) // normal, unscaled integer
          nextChar = nextCharAfterWhitespace(stopChar)
          result
        else parseNumberStringExponentPartOrDispatchNumberString(len, stopChar)
      else
        if (len > maxMantissaEndLen) failNumberMantissaTooLong(-len)
        if (stopChar == '.' && {
            len = parseInitialDigits(1L, len + 1); stopChar = nextChar; len > maxMantissaEndLen + 1
          })
          failNumberMantissaTooLong(-len)
        else parseNumberStringExponentPartOrDispatchNumberString(len, stopChar)

    def parseNegNumber(pos: Pos): Int =
      val c = input.readBytePadded(this) & 0xFF
      val x = c ^ 0x30L
      if (x > 9)
        nextChar = c
        failSyntaxError("DIGIT")
      else parseNumber(x, strLen = 2, negative = true, pos)

    def parseEscapeSeq(charCursor: Int): Int =
      var cc = charCursor
      val c  =
        (input.readBytePadded(this): @switch) match
          case '"'  => '"'
          case '/'  => '/'
          case '\\' => '\\'
          case 'b'  => '\b'
          case 'f'  => '\f'
          case 'n'  => '\n'
          case 't'  => '\t'
          case 'r'  =>
            if (input.readDoubleByteBigEndianPadded(this) == 0x5C6E) // are we immediately followed by a \n ?
              cc = appendChar(cc, '\r')
              '\n'
            else        // no, not a \r\n sequence
              unread(2) // unread our failed test for /n
              '\r'
          case 'u' =>
            inline def hd(c: Int): Int = HexDigits(c).toInt

            var q = input.readQuadByteBigEndianPadded(this)
            var x = (hd(q >>> 24) << 12) | (hd(q << 8 >>> 24) << 8) | (hd(q << 16 >>> 24) << 4) | hd(q & 0xFF)
            if (x < 0) failIllegalEscapeSeq(-4)

            // we immediately check whether there is another `u` sequence following and decode that as well if so
            if (input.readDoubleByteBigEndianPadded(this) == 0x5C75)
              q = input.readQuadByteBigEndianPadded(this)
              cc = appendChar(cc, x.toChar)
              x = (hd(q >>> 24) << 12) | (hd(q << 8 >>> 24) << 8) | (hd(q << 16 >>> 24) << 4) | hd(q & 0xFF)
              if (x < 0) failIllegalEscapeSeq(-4)
            else unread(2)
            x.toChar
          case _ => failIllegalEscapeSeq(-2)
      appendChar(cc, c)

    @tailrec def parseMultiByteUtf8Char(b1: Int, charCursor: Int): Int =
      val byteCount = Integer.numberOfLeadingZeros(~b1) - 25
      val quad      = input.readQuadByteBigEndianPadded(this)
      val b2        = quad >> 24
      var cc        = charCursor
      def fail()    = failIllegalUtf8(-5)
      val cp        = (byteCount | 0x80) ^ (b2 & 0xC0) match
        case 1 =>
          if ((b1 & 0x1E) == 0) fail()
          (b1 << 6) ^ b2 ^ 0xF80
        case 2 =>
          val b3 = quad << 8 >> 24
          val c  = (b1 << 12) ^ (b2 << 6) ^ b3 ^ 0xFFFE1F80
          if ((b1 == 0xE0 && (b2 & 0xE0) == 0x80) || (b3 & 0xC0) != 0x80 || ((c >> 11) == 0x1B)) fail()
          c
        case 3 =>
          val b3 = quad << 8 >> 24
          val b4 = quad << 16 >> 24
          val c  = (b1 << 18) ^ (b2 << 12) ^ (b3 << 6) ^ b4 ^ 0x381F80
          if ((b3 & 0xC0) != 0x80 || (b4 & 0xC0) != 0x80 || c < 0x010000 || c > 0x10FFFF) fail()
          cc = appendChar(charCursor, (0xD7C0 + (c >> 10)).toChar) // high surrogate
          0xDC00 + (c & 0x3FF)                                     // low surrogate
        case _ => fail()
      cc = appendChar(cc, cp.toChar)
      val unreadCount = 3 - byteCount

      // if the next byte is also an 8-bit character (which is not that unlikely) we decode that as well right away
      val nextByte = quad << (byteCount << 3) >> 24
      if (nextByte >= 0)        // no 8-bit character
        unread(unreadCount + 1) // "unread" also the nextByte
        cc
      else // nextByte is an 8-bit character, so recurse
        unread(unreadCount)
        parseMultiByteUtf8Char(nextByte, cc)

    // SWAR (SIMD Within A Register) implementation for fast parsing of JSON strings with minimal branching.
    // Returns the number of chars of the parsed string in `chars`. Dispatching to the receiver is left to the caller.
    @tailrec def parseUtf8String(charCursor: Int): Int =
      // fetch 8 bytes (chars) at the same time with the first becoming the (left-most) MSB of the `octa` long
      val octa = input.readOctaByteBigEndianPadded(this)

      // mask '"' characters: of all 7-bit chars only '"' gets its high-bit set
      val qMask = (octa ^ 0x5D5D5D5D5D5D5D5DL) + 0x0101010101010101L

      // mask '\' characters: of all 7-bit chars only '\' gets its high-bit set
      val bMask = (octa ^ 0x2323232323232323L) + 0x0101010101010101L

      // mask ctrl characters (0 - 0x1F): of all 7-bit chars only ctrl chars get their high-bit set
      val cMask = (octa | 0x1F1F1F1F1F1F1F1FL) - 0x2020202020202020L

      // the special chars '"', '\', 8-bit (> 127) and ctrl chars become 0x80, all normal chars zero
      val mask = (qMask | bMask | octa | cMask) & 0x8080808080808080L

      val nlz       = JLong.numberOfLeadingZeros(mask) // JVM intrinsic compiling to an LZCNT instr. on x86
      val charCount = nlz >> 3                         // the number of "good" normal chars before a special char [0..8]

      // in order to decrease instruction dependencies we always speculatively write all 8 chars to the char buffer,
      // independently of how many are actually "good" chars, this keeps CPU pipelines maximally busy
      ensureCharsLen(charCursor + 8)
      val x = octa & 0xFF00FF00FF00FF00L
      val y = octa & 0x00FF00FF00FF00FFL
      chars(charCursor + 0) = (octa >>> 56).toChar
      chars(charCursor + 1) = (y >>> 48).toChar
      chars(charCursor + 2) = (x >>> 40).toChar
      chars(charCursor + 3) = (y >>> 32).toChar
      chars(charCursor + 4) = (x >>> 24).toChar
      chars(charCursor + 5) = (y >>> 16).toChar
      chars(charCursor + 6) = (x >>> 8).toChar
      chars(charCursor + 7) = y.toChar

      val newCursor = charCursor + charCount
      if (nlz < 64) // do we have a special char anywhere?
        val stopChar0   = octa << nlz
        val stopChar    = (stopChar0 >>> 56).toInt // the first special char after `charCount` good chars
        val unreadCount = 6 - charCount
        if (stopChar == '"')
          val c = stopChar0 << 8 >>> 56 // the char after the '"' (or zero, if we haven't read it yet)
          nextChar = if (c <= 0x20) // c is whitespace or not yet read
            unread(unreadCount + 1) // move the cursor to the char after the '"'
            nextCharAfterWhitespace()
          else
            unread(unreadCount)
            c.toInt // we already have c and it isn't whitespace
          newCursor
        else if (stopChar == '\\')
          unread(unreadCount + 1) // move the cursor to the char after the backslash
          parseUtf8String(parseEscapeSeq(newCursor))
        else if (stopChar > 127)
          unread(unreadCount + 1) // move the cursor to the char after the first 8-bit char
          parseUtf8String(parseMultiByteUtf8Char(stopChar.toByte.toInt, newCursor))
        else // stopChar char is a ctrl char
          failSyntaxError(-2 - unreadCount, "JSON string character")
      else parseUtf8String(newCursor) // we have written 8 normal chars, so recurse

    // Parses a JSON string in value position (i.e. not a map key) and dispatches it to the receiver.
    // Fast path: As long as the string contains only "normal" ASCII chars (no escapes, no 8-bit chars) we merely scan
    // the input with the same SWAR logic as `parseUtf8String` but without writing anything to `chars`.
    // Upon reaching the terminating '"' we then create the String directly from the input bytes, which already have
    // exactly the layout of the resulting String's internal (LATIN1) representation.
    // If we hit an escape or 8-bit char we copy the ASCII prefix scanned so far into `chars` and continue with the
    // regular char-based logic.
    def parseStringValue(pos: Pos): Int =
      val start = input.cursor.toInt // the index of the first byte after the opening '"'

      def dispatchChars(len: Int): Int =
        receiver.onChars(chars, len, pos)
        DataItem.Chars

      // `len` is the number of (ASCII) chars of the string we have already scanned
      @tailrec def scan(len: Int): Int =
        // fetch 8 bytes (chars) at the same time with the first becoming the (left-most) MSB of the `octa` long
        val octa = input.readOctaByteBigEndianPadded(this)

        // see `parseUtf8String` for an explanation of the masking logic
        val qMask = (octa ^ 0x5D5D5D5D5D5D5D5DL) + 0x0101010101010101L
        val bMask = (octa ^ 0x2323232323232323L) + 0x0101010101010101L
        val cMask = (octa | 0x1F1F1F1F1F1F1F1FL) - 0x2020202020202020L
        val mask  = (qMask | bMask | octa | cMask) & 0x8080808080808080L
        val nlz   = JLong.numberOfLeadingZeros(mask)

        if (nlz < 64) // do we have a special char anywhere?
          val charCount   = nlz >> 3                 // the number of "good" normal chars before a special char [0..7]
          val strLen      = len + charCount
          val stopChar0   = octa << nlz
          val stopChar    = (stopChar0 >>> 56).toInt // the first special char after `charCount` good chars
          val unreadCount = 6 - charCount
          if (stopChar == '"')
            if (strLen > config.maxStringLength) failStringTooLong(-(len + 8)) // point to the string start
            val c = stopChar0 << 8 >>> 56 // the char after the '"' (or zero, if we haven't read it yet)
            nextChar = if (c <= 0x20) // c is whitespace or not yet read
              unread(unreadCount + 1) // move the cursor to the char after the '"'
              nextCharAfterWhitespace()
            else
              unread(unreadCount)
              c.toInt // we already have c and it isn't whitespace
            receiver.onString(new String(bytes, start, strLen, StandardCharsets.ISO_8859_1), pos)
            DataItem.String
          else if (stopChar == '\\')
            unread(unreadCount + 1) // move the cursor to the char after the backslash
            dispatchChars(parseUtf8String(parseEscapeSeq(copyAsciiPrefix(start, strLen))))
          else if (stopChar > 127)
            unread(unreadCount + 1) // move the cursor to the char after the first 8-bit char
            val charCursor = copyAsciiPrefix(start, strLen)
            dispatchChars(parseUtf8String(parseMultiByteUtf8Char(stopChar.toByte.toInt, charCursor)))
          else // stopChar char is a ctrl char
            failSyntaxError(-2 - unreadCount, "JSON string character")
        else scan(len + 8) // we have scanned 8 normal chars, so recurse

      scan(0)

    def pushMap(pos: Pos): Int =
      if (level < 64)
        levelType = (levelType << 1) | 1
        level += 1
        fetchNextChar()
        state = if (nextChar == '}') EXPECT_MAP_BREAK else EXPECT_MAP_KEY
        receiver.onMapStart(pos)
        DataItem.MapStart
      else failOverflow(0, "This JSON parser does not support more than 64 Array/Object nesting levels")

    def pushArray(pos: Pos): Int =
      if (level < 64)
        levelType <<= 1
        level += 1
        fetchNextChar()
        state = if (nextChar == ']') EXPECT_ARRAY_BREAK else EXPECT_ARRAY_VALUE
        receiver.onArrayStart(pos)
        DataItem.ArrayStart
      else failOverflow(0, "This JSON parser does not support more than 64 Array/Object nesting levels")

    def popLevel(): Int =
      val kind = BreakKind.ArrayStart | ((levelType.toInt & 1) << 1) // ArrayStart or MapStart
      level -= 1
      levelType >>>= 1
      fetchNextChar()
      // JSON arrays and maps can never be map keys, so their position can only be `Root`, `ArrayElem` or `MapValue`
      var pos = Pos.Root
      state = if (level > 0)
        val tpe = levelType.toInt & 1
        pos = Pos.ArrayElem | (tpe << 1) // ArrayElem or MapValue
        if (nextChar == ',')
          fetchNextChar()
          tpe
        else 2 | tpe
      else EXPECT_END_OF_INPUT
      receiver.onBreak(kind, pos)
      DataItem.Break

    // parses the next data item and dispatches it to the receiver,
    // returns the data item code,
    // consumes the subsequent character and leaves it in `nextChar`
    def parseValue(nextStateAfterComma: Int, nextStateNoComma: Int, pos: Pos): Int =
      val result = (TokenTable(nextChar): @switch) match
        case DQUOTE      => parseStringValue(pos)
        case MAP_START   => return pushMap(pos)
        case ARRAY_START => return pushArray(pos)
        case LOWER_N     => parseNull(pos)
        case LOWER_F     => parseFalse(pos)
        case LOWER_T     => parseTrue(pos)
        case MINUS       => parseNegNumber(pos)
        case DIGIT       => parseNumber(nextChar ^ 0x30L, 1, negative = false, pos)
        case _           => failSyntaxError("JSON value")

      state = if (nextChar == ',')
        fetchNextChar()
        nextStateAfterComma
      else nextStateNoComma
      result

    def parseMapKey(): Int =
      if (nextChar == '"')
        val len = parseUtf8String(0)
        receiver.onChars(chars, len, Pos.MapKey)
        if (nextChar == ':')
          fetchNextChar()
          state = EXPECT_MAP_VALUE
          DataItem.Chars
        else failSyntaxError("':'")
      else failSyntaxError("'\"'")

    def parseArrayBreak(): Int =
      if (nextChar == ']') popLevel()
      else failSyntaxError("',' or ']'")

    def parseMapBreak(): Int =
      if (nextChar == '}') popLevel()
      else failSyntaxError("',' or '}'")

    def parseEndOfInput(): Int =
      if (nextChar == EOI)
        receiver.onEndOfInput()
        DataItem.EndOfInput
      else failSyntaxError("end of input")

    _valueIndex = input.cursor + cursorExtra // account for padding (at the end of the input)
    (state: @switch) match
      case EXPECT_ARRAY_VALUE  => parseValue(EXPECT_ARRAY_VALUE, EXPECT_ARRAY_BREAK, Pos.ArrayElem)
      case EXPECT_MAP_KEY      => parseMapKey()
      case EXPECT_ARRAY_BREAK  => parseArrayBreak()
      case EXPECT_MAP_BREAK    => parseMapBreak()
      case EXPECT_MAP_VALUE    => parseValue(EXPECT_MAP_KEY, EXPECT_MAP_BREAK, Pos.MapValue)
      case EXPECT_VALUE        => parseValue(ILLEGAL_CHAR, EXPECT_END_OF_INPUT, Pos.Root)
      case EXPECT_END_OF_INPUT => parseEndOfInput()
      case _                   => failSyntaxError(-2, "End of Input")

  def padByte(): Byte =
    cursorExtra += 1
    -1

  def padDoubleByte(remaining: Int): Char =
    cursorExtra += 2 - remaining
    if (remaining < 1) '\uffff' else ((input.readByte() << 8) | 0xFF).toChar

  def padQuadByte(remaining: Int): Int =
    import input.{readByte as byte, readDoubleByteBigEndian as doub}
    cursorExtra += 4 - remaining
    // format: OFF
    remaining match
      case 0 =>                                            0xFFFFFFFF
      case 1 =>                         (byte()   << 24) | 0xFFFFFF
      case 2 => (doub() << 16)                           | 0xFFFF
      case 3 => (doub() << 16) | ((byte() & 0xFF) <<  8) | 0xFF
      case _ => throw new IllegalStateException
    // format: ON

  def padOctaByte(remaining: Int): Long =
    import input.{readByte as byte, readDoubleByteBigEndian as doub, readQuadByteBigEndian as quad}
    cursorExtra += 8 - remaining
    // format: OFF
    remaining match
      case 0 =>                                                                                 0XFFFFFFFFFFFFFFFFL
      case 1 =>                                                      (byte().toLong    << 56) | 0XFFFFFFFFFFFFFFL
      case 2 =>                         (doub().toLong      << 48)                            | 0XFFFFFFFFFFFFL
      case 3 =>                         (doub().toLong      << 48) | ((byte() & 0XFFL) << 40) | 0XFFFFFFFFFFL
      case 4 => (quad().toLong << 32) |                                                         0XFFFFFFFFL
      case 5 => (quad().toLong << 32) |                              ((byte() & 0XFFL) << 24) | 0XFFFFFFL
      case 6 => (quad().toLong << 32) | ((doub() & 0XFFFFL) << 16) |                            0XFFFFL
      case 7 => (quad().toLong << 32) | ((doub() & 0XFFFFL) << 16) | ((byte() & 0XFFL) <<  8) | 0XFFL
      case _ => throw new IllegalStateException
    // format: ON

  def padBytes(rest: Array[Byte], missing: Long) = throw new UnsupportedOperationException

  private inline def fetchNextChar(): Unit = nextChar = nextCharAfterWhitespace()

  private def nextCharAfterWhitespace(): Int = nextCharAfterWhitespace(input.readBytePadded(this) & 0xFF)

  private def nextCharAfterWhitespace(nextChar: Int): Int =
    @tailrec def skip8(): Int =
      // fetch 8 bytes (chars) at the same time with the first becoming the (left-most) MSByte of the `octa` long
      val octa = input.readOctaByteBigEndianPadded(this)

      // bytes containing [0..0x20] or [0x80-0xA0] get their MSBit unset (< 0x80), all others have it set (>= 0x80)
      var mask = (octa & 0x7F7F7F7F7F7F7F7FL) + 0x5F5F5F5F5F5F5F5FL

      // bytes containing [0..0x20] become zero, all others 0x80
      mask = (octa | mask) & 0x8080808080808080L

      val nlz = JLong.numberOfLeadingZeros(mask)
      if (nlz < 64)
        unread(7 - (nlz >> 3))
        (octa << nlz >>> 56).toInt // "return" the first non-whitespace char
      else skip8()

    def skip1(): Int =
      val c = input.readBytePadded(this) & 0xFF
      if (c <= 0x20) // 2nd char is also whitespace,
        skip8()      // so there are probably (lots) more coming
      else c

    if (nextChar <= 0x20)
      if (nextChar == '\n') skip8() // a newline is usually followed by indentation, so scan 8 chars at a time
      else skip1()
    else nextChar

  private inline def ensureCharsLen(len: Int): Unit =
    def grow(): Unit =
      if (len > config.maxStringLength) failStringTooLong(-len)
      val newLen = math.max(chars.length << 1, len)
      chars = util.Arrays.copyOf(chars, newLen)
    if (len > chars.length) grow()

  // copies the `len` ASCII chars of the input starting at index `start` into `chars` (widening them to 16 bit)
  // and returns `len`
  private def copyAsciiPrefix(start: Int, len: Int): Int =
    ensureCharsLen(len)
    val buf = chars
    var i   = 0
    while (i < len)
      buf(i) = bytes(start + i).toChar // we know that the byte is < 128, so we don't need to mask it with 0xFF
      i += 1
    len

  private inline def unread(count: Int): Unit =
    def unreadWithExtra(): Unit =
      val n = count - cursorExtra
      cursorExtra = if (n > 0)
        input.unread(n)
        0
      else -n

    if (cursorExtra > 0) unreadWithExtra() else input.unread(count)

  // SWAR (SIMD within a register) technique for fast parsing of 8 character digits into a Long,
  // basic logic (for little-endian byte order): https://johnnylee-sde.github.io/Fast-numeric-string-to-int/
  // input is 0x0a0b0c0d0e0f0g0h where `abcdefgh` are the digits to be converted into a Long value
  private def longFrom8Digits(oct: Long) =
    var x = oct * 266 // (x * 10) + (x << 8)
    x = (x >> 8) & 0x00FF00FF00FF00FFL
    x = x * 65636 // (x * 100) + (x << 16)
    x = (x >> 16) & 0x0000FFFF0000FFFFL
    x = x * 4294977296L // (x * 10000) + (x << 32)
    x >> 32

  // same as above but for 4 digits 0x000a000b000c000d where `abcd` are the digits to be converted into a Long value
  private inline def longFrom4Digits(x: Long) =
    ((x * 281517932938216L) // (x * 1000) + ((x * 100) << 16) + ((x * 10) << 32) + (x << 48)
      >> 48)

  private def antePrecedingBytesAsAsciiString(len: Int): String =
    unread(len + 1)
    val bytes = input.readBytes(len.toLong, this)
    input.readBytePadded(this) // skip
    new String(bytes, StandardCharsets.ISO_8859_1)

  private def failStringTooLong(offset: Int) =
    failOverflow(offset, s"JSON String longer than configured maximum of ${config.maxStringLength} characters")

  private def failNumberMantissaTooLong(offset: Int) =
    failOverflow(
      offset,
      s"JSON number mantissa longer than configured maximum of ${config.maxNumberMantissaDigits} digits")

  private def failNumberExponentTooLarge(offset: Int) =
    failOverflow(offset, s"absolute JSON number exponent larger than configured maximum ${config.maxNumberAbsExponent}")

  private def failOverflow(offset: Int, msg: String) =
    throw new Borer.Error.Overflow(pos(offset), msg)

  private def failIllegalUtf8(offset: Int) =
    throw new Borer.Error.InvalidInputData(pos(offset), "Illegal UTF-8 character encoding")

  private def failIllegalEscapeSeq(offset: Int) =
    throw new Borer.Error.InvalidInputData(pos(offset), "Illegal JSON escape sequence")

  private def failSyntaxError(offset: Int, expected: String) =
    throw new Borer.Error.InvalidInputData(pos(offset), s"Invalid JSON syntax, expected $expected")

  private def failSyntaxError(expected: String) =
    val actualChar =
      if (nextChar == EOI) "end of input"
      else if (Character.isISOControl(nextChar)) f"'\\u$nextChar%04x'"
      else s"'${nextChar.toChar}'"
    throw new Borer.Error.InvalidInputData(pos(-1), expected, actualChar)

  private def pos(offset: Int) = input.position(input.cursor + cursorExtra + offset.toLong)
