/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.cbor

import io.bullet.borer.*
import io.bullet.borer.Receiver.{BreakKind, Pos}

import scala.annotation.tailrec

/**
 * The CBOR structure tracker.
 *
 * Consumes a stream of position-less data items (as a [[Writer.Sink]]), performs structural validation of the stream,
 * computes the position context of each data item, emits synthetic end events for definite-length arrays and maps
 * and forwards everything to the `target` [[Receiver]].
 *
 * Specifically it
 * - ensures that BREAKs only appear where allowed,
 * - ensures that the input doesn't end in the middle of an array, map or byte/text string stream,
 * - restricts the data items allowed in byte/text string streams and as the targets of certain tags,
 * - enforces the configured maximum array/map lengths and nesting depth.
 *
 * Used on the encoding side (between the [[Writer]] and the [[Receiver]] chain) as well as by the [[CborParser]]
 * on the decoding side. In the latter case the `parser` is given, which allows for errors to carry the
 * input position of the offending data item.
 *
 * Throws [[Borer.Error]] exceptions upon detecting any problem with the input.
 */
final private[borer] class CborTracker(
    var target: Receiver,
    maxArrayLength: Long,
    maxMapLength: Long,
    maxNestingLevels: Int,
    parser: CborParser[?])
    extends Writer.Sink:

  import io.bullet.borer.DataItem as DI
  import CborTracker.*

  def this(target: Receiver, config: CborTracker.Config) =
    this(target, config.maxArrayLength, config.maxMapLength, config.maxNestingLevels, null)

  // for each level:
  // - definite-length level: the number of remaining elements (map: keys + values)
  // - indefinite-length level: the negative number of elements received so far
  private var levelRemaining = new Array[Long](4)

  // for each level the level mask:
  // - bits 0 - 23: the DataItem mask of the data items allowed on this level
  // - bits 24 - 26: the `Pos` of the elements on this level (if not a map level)
  // - bits 27 - 29: the `Pos` of the level's start item in its parent (also used for the end event)
  // - bit 30: MAP flag
  // - bit 31: UNBOUNDED flag
  private var levelMasks = new Array[Int](4)

  // for each level the `BreakKind` of the level's end event, or TAG for a tag pseudo level
  private var levelKinds = new Array[Byte](4)

  private var level: Int = -1
  private var mask: Int  = DEFAULT_MASK

  /**
   * The position of the next data item.
   */
  def pos: Pos =
    if (level >= 0)
      val m = mask
      if ((m & MAP) == 0) (m >>> ELEM_POS_SHIFT) & 7
      else Pos.MapKey + (levelRemaining(level).toInt & 1)
    else Pos.Root

  def onNull(): Unit =
    checkAllowed(DI.Null)
    target.onNull(pos)
    count()

  def onUndefined(): Unit =
    checkAllowed(DI.Undefined)
    target.onUndefined(pos)
    count()

  def onBoolean(value: Boolean): Unit =
    checkAllowed(DI.Boolean)
    target.onBoolean(value, pos)
    count()

  def onInt(value: Int): Unit =
    checkAllowed(DI.Int)
    target.onInt(value, pos)
    count()

  def onLong(value: Long): Unit =
    checkAllowed(DI.Long)
    target.onLong(value, pos)
    count()

  def onOverLong(negative: Boolean, value: Long): Unit =
    checkAllowed(DI.OverLong)
    target.onOverLong(negative, value, pos)
    count()

  def onFloat16(value: Float): Unit =
    checkAllowed(DI.Float16)
    target.onFloat16(value, pos)
    count()

  def onFloat(value: Float): Unit =
    checkAllowed(DI.Float)
    target.onFloat(value, pos)
    count()

  def onDouble(value: Double): Unit =
    checkAllowed(DI.Double)
    target.onDouble(value, pos)
    count()

  def onNumberString(value: String): Unit =
    checkAllowed(DI.NumberString)
    target.onNumberString(value, pos)
    count()

  def onBytes[Bytes: ByteAccess](value: Bytes): Unit =
    checkAllowed(DI.Bytes)
    target.onBytes(value, pos)
    count()

  def onBytesStart(): Unit =
    checkAllowed(DI.BytesStart)
    val p = pos
    enterLevel(0, DI.Bytes | DI.BytesStart | UNBOUNDED, Pos.StreamChunk, p, BreakKind.BytesStart)
    target.onBytesStart(p)

  def onString(value: String): Unit =
    checkAllowed(DI.String)
    target.onString(value, pos)
    count()

  def onChars(buffer: Array[Char], length: Int): Unit =
    checkAllowed(DI.Chars)
    target.onChars(buffer, length, pos)
    count()

  def onText[Bytes: ByteAccess](value: Bytes): Unit =
    checkAllowed(DI.Text)
    target.onText(value, pos)
    count()

  def onTextStart(): Unit =
    checkAllowed(DI.TextStart)
    val p = pos
    enterLevel(0, DI.String | DI.Chars | DI.Text | DI.TextStart | UNBOUNDED, Pos.StreamChunk, p, BreakKind.TextStart)
    target.onTextStart(p)

  def onArrayHeader(length: Long): Unit =
    checkAllowed(DI.ArrayHeader)
    if (length <= maxArrayLength)
      val p = pos
      if (length > 0)
        enterLevel(length, DEFAULT_MASK, Pos.ArrayElem, p, BreakKind.ArrayHeader)
        target.onArrayHeader(length, p)
      else
        target.onArrayHeader(length, p)
        target.onBreak(BreakKind.ArrayHeader, p)
        count()
    else failArrayTooLong(length)

  def onArrayStart(): Unit =
    checkAllowed(DI.ArrayStart)
    val p = pos
    enterLevel(0, DEFAULT_MASK | UNBOUNDED, Pos.ArrayElem, p, BreakKind.ArrayStart)
    target.onArrayStart(p)

  def onMapHeader(length: Long): Unit =
    checkAllowed(DI.MapHeader)
    if (length <= maxMapLength)
      val p = pos
      if (length > 0)
        enterLevel(length << 1, DEFAULT_MASK | MAP, 0, p, BreakKind.MapHeader)
        target.onMapHeader(length, p)
      else
        target.onMapHeader(length, p)
        target.onBreak(BreakKind.MapHeader, p)
        count()
    else failMapTooLong(length)

  def onMapStart(): Unit =
    checkAllowed(DI.MapStart)
    val p = pos
    enterLevel(0, DEFAULT_MASK | MAP | UNBOUNDED, 0, p, BreakKind.MapStart)
    target.onMapStart(p)

  def onBreak(): Unit =
    if (level >= 0 && (mask & UNBOUNDED) != 0 && ((mask & MAP) == 0 || isEvenNumberedElement))
      val kind     = levelKinds(level).toInt
      val startPos = (mask >>> START_POS_SHIFT) & 7
      exitLevel()
      target.onBreak(kind, startPos)
      count() // level-entering items are only counted when the level is exited, not when they are entered
    else failBreak()

  def onTag(value: Tag): Unit =
    checkAllowed(DI.Tag)
    val p = pos
    value match
      case Tag.EpochDateTime =>
        enterTagLevel(DI.Int | DI.Long | DI.Float16 | DI.Float | DI.Double | DI.NumberString, p)

      case Tag.PositiveBigNum | Tag.NegativeBigNum | Tag.EmbeddedCBOR =>
        enterTagLevel(DI.Bytes | DI.BytesStart, p)

      case Tag.DateTimeString | Tag.TextUri | Tag.TextBase64Url | Tag.TextBase64 | Tag.TextRegex | Tag.TextMime =>
        enterTagLevel(DI.String | DI.Chars | DI.Text, p)

      case Tag.DecimalFraction | Tag.BigFloat =>
        enterTagLevel(DI.ArrayHeader, p) // we don't fully verify compliance of the subsequent array content

      case Tag.HintBase64url | Tag.HintBase64 | Tag.HintBase16 | Tag.MagicHeader | Tag.Other(_) => // nothing to do
    target.onTag(value, p)

  def onSimpleValue(value: Int): Unit =
    checkAllowed(DI.SimpleValue)
    target.onSimpleValue(value, pos)
    count()

  // raw values are opaque to us, so we can only count them as one complete element
  // without being able to validate their contents
  def onRawValue[Bytes: ByteAccess](value: Bytes): Unit =
    target.onRawValue(value, pos)
    count()

  def onEndOfInput(): Unit =
    if (level >= 0) failUnexpectedEndOfInput()
    target.onEndOfInput()

  private inline def checkAllowed(dataItem: Int): Unit =
    if ((mask & dataItem) == 0) failNotAllowed(dataItem)

  private inline def isEvenNumberedElement: Boolean = (levelRemaining(level) & 1) == 0

  @tailrec private def count(): Unit =
    val l = level
    if (l >= 0)
      val remaining = levelRemaining(l) - 1
      if ((mask & UNBOUNDED) != 0)
        if ((mask & MAP) != 0)
          if (remaining < -maxMapLength) failOverflow("map", maxMapLength, remaining)
        else if (remaining < -maxArrayLength) failOverflow("array", maxArrayLength, remaining)
        levelRemaining(l) = remaining
      else if (remaining == 0)
        val kind     = levelKinds(l).toInt
        val startPos = (mask >>> START_POS_SHIFT) & 7
        exitLevel()
        if (kind != TAG) target.onBreak(kind, startPos) // tag pseudo levels don't produce end events
        count() // level-entering items are only counted when the level is exited, not when they are entered
      else levelRemaining(l) = remaining

  private def enterTagLevel(mask: Int, pos: Pos): Unit = enterLevel(1L, mask, pos, pos, TAG)

  private def enterLevel(remaining: Long, mask: Int, elemPos: Pos, startPos: Pos, kind: Int): Unit =
    val l = level + 1
    if (l <= maxNestingLevels)
      if (l == levelMasks.length) growLevelArrays()
      val m = mask | (elemPos << ELEM_POS_SHIFT) | (startPos << START_POS_SHIFT)
      level = l
      levelRemaining(l) = remaining
      levelMasks(l) = m
      levelKinds(l) = kind.toByte
      this.mask = m
    else failNestingOverflow()

  private def growLevelArrays(): Unit =
    val l2     = levelMasks.length << 1
    val newLen = if (l2 >= 0) l2 else Int.MaxValue // overflow protection
    levelRemaining = java.util.Arrays.copyOf(levelRemaining, newLen)
    levelMasks = java.util.Arrays.copyOf(levelMasks, newLen)
    levelKinds = java.util.Arrays.copyOf(levelKinds, newLen)

  private def exitLevel(): Unit =
    val l = level - 1
    level = l
    mask = if (l >= 0) levelMasks(l) else DEFAULT_MASK

  ////////////////////////// error paths //////////////////////////

  // the position to attach to errors, `null` on the encoding side (which is later filled in with the `Output`)
  private def errorIO: AnyRef = if (parser ne null) parser.lastPos else null

  private def failNotAllowed(dataItem: Int): Nothing =
    throw new Borer.Error.InvalidInputData(
      errorIO,
      DataItem.stringify(mask & DATA_ITEM_MASK),
      DataItem.stringify(dataItem))

  private def failArrayTooLong(length: Long): Nothing =
    val msg = s"Array length $length is greater than the configured maximum of $maxArrayLength"
    throw new Borer.Error.Unsupported(errorIO, msg)

  private def failMapTooLong(length: Long): Nothing =
    val msg = s"Map length $length is greater than the configured maximum of $maxMapLength"
    throw new Borer.Error.Unsupported(errorIO, msg)

  private def failOverflow(tpe: String, max: Long, remaining: Long): Nothing =
    val msg = s"Unbounded $tpe length ${-remaining} is greater than the configured maximum of $max"
    throw new Borer.Error.Overflow(errorIO, msg)

  private def failNestingOverflow(): Nothing =
    throw new Borer.Error.Overflow(errorIO, s"Exceeded $maxNestingLevels maximum array/map nesting levels")

  private def failBreak(): Nothing =
    if (level == 0)
      if ((mask & UNBOUNDED) != 0) failInvalid("map entry value data item", "BREAK")
      else
        val tpe = if ((mask & MAP) != 0) "map" else "array"
        failInvalid(s"${levelRemaining(level)} more data items of definite-length $tpe", "BREAK")
    else failInvalid("next data item on outermost CBOR structure level", "BREAK")

  private def failUnexpectedEndOfInput(): Nothing =
    def remaining = levelRemaining(level)
    val msg       =
      ((mask & MAP) != 0, (mask & UNBOUNDED) != 0, isEvenNumberedElement) match
        case (false, false, _)    => s"$remaining more data items of definite-length array"
        case (false, true, _)     => "next array data item or BREAK"
        case (true, false, false) => s"next map data value and ${remaining / 2} more entries of definite-length map"
        case (true, false, true)  => s"$remaining more data items of definite-length map"
        case (true, true, false)  => "next map data value"
        case (true, true, true)   => "next map entry or BREAK"
    throw new Borer.Error.UnexpectedEndOfInput(errorIO, msg)

  private def failInvalid(expected: String, actual: String): Nothing =
    throw new Borer.Error.InvalidInputData(errorIO, expected, actual)

private[borer] object CborTracker:

  /**
   * The structural limits enforced by the [[CborTracker]].
   */
  trait Config:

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

  object Config:
    val default: Config = Cbor.EncodingConfig.default

  // compile-time constants
  inline val DATA_ITEM_MASK  = 0x00FFFFFF
  inline val DEFAULT_MASK    = 0x00FFFFFF & ~DataItem.Break // == DataItem.AllButBreak
  inline val ELEM_POS_SHIFT  = 24
  inline val START_POS_SHIFT = 27
  inline val MAP             = 1 << 30
  inline val UNBOUNDED       = 1 << 31
  inline val TAG             = 7                            // the "kind" of a tag pseudo level
