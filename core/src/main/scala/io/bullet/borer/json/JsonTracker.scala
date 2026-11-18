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

/**
 * The JSON structure tracker.
 *
 * Consumes a stream of position-less data items (as a [[Writer.Sink]]), performs basic structural validation of the
 * stream, computes the position context of each data item, emits synthetic end events for definite-length arrays and
 * maps and forwards everything to the `target` [[Receiver]].
 *
 * Optimized for the regular JSON case, i.e. indefinite-length arrays and maps, whose state is held in bitmaps
 * (one bit per level, the current level is always the LSB). Definite-length arrays and maps as well as byte and
 * text string streams (which can only appear when transcoding) are "special" levels, which are tracked correctly
 * as well, but on a slower path.
 *
 * Supports at most 64 nesting levels, i.e. exactly as many as the [[JsonParser]] accepts.
 * (On the deepest level the bits of the root level are shifted out of the bitmaps, which is fine, since the
 * root level has no type and its element count is irrelevant.)
 */
final private[borer] class JsonTracker(target: Receiver) extends Writer.Sink:
  import JsonTracker.*

  private var level: Int = scala.compiletime.uninitialized // valid range: 0 - 64, 0 = root level

  // keeps the type of each level as a bit map: 0 -> Array (or stream), 1 -> Map
  private var levelType: Long = scala.compiletime.uninitialized

  // for each level: last bit of element count
  private var levelCount: Long = scala.compiletime.uninitialized

  // for each level: 1 if the level is a "special" one, i.e. definite-length or a byte/text string stream
  private var levelSpecial: Long = scala.compiletime.uninitialized

  // state of special levels, indexed by level, lazily allocated
  private var specialRemaining: Array[Long] = scala.compiletime.uninitialized // remaining elements, -1 for streams
  private var specialKind: Array[Byte]      = scala.compiletime.uninitialized // the `BreakKind` of the level

  /**
   * The position of the next data item.
   */
  private inline def pos: Pos =
    if (level > 0)
      if ((levelSpecial & 1) == 0)
        val t = levelType.toInt & 1
        // array: 1 (ArrayElem), map: 2 (MapKey) or 3 (MapValue)
        1 + t + (t & levelCount.toInt)
      else specialPos()
    else Pos.Root

  def onNull(): Unit =
    target.onNull(pos)
    count()

  def onUndefined(): Unit =
    target.onUndefined(pos)
    count()

  def onBoolean(value: Boolean): Unit =
    target.onBoolean(value, pos)
    count()

  def onInt(value: Int): Unit =
    target.onInt(value, pos)
    count()

  def onLong(value: Long): Unit =
    target.onLong(value, pos)
    count()

  def onOverLong(negative: Boolean, value: Long): Unit =
    target.onOverLong(negative, value, pos)
    count()

  def onFloat16(value: Float): Unit =
    target.onFloat16(value, pos)
    count()

  def onFloat(value: Float): Unit =
    target.onFloat(value, pos)
    count()

  def onDouble(value: Double): Unit =
    target.onDouble(value, pos)
    count()

  def onNumberString(value: String): Unit =
    target.onNumberString(value, pos)
    count()

  def onBytes[Bytes: ByteAccess](value: Bytes): Unit =
    target.onBytes(value, pos)
    count()

  def onBytesStart(): Unit =
    val p = pos
    enterSpecialLevel(isMap = false, -1, BreakKind.BytesStart)
    target.onBytesStart(p)

  def onString(value: String): Unit =
    target.onString(value, pos)
    count()

  def onChars(buffer: Array[Char], length: Int): Unit =
    target.onChars(buffer, length, pos)
    count()

  def onText[Bytes: ByteAccess](value: Bytes): Unit =
    target.onText(value, pos)
    count()

  def onTextStart(): Unit =
    val p = pos
    enterSpecialLevel(isMap = false, -1, BreakKind.TextStart)
    target.onTextStart(p)

  def onArrayHeader(length: Long): Unit =
    val p = pos
    if (length > 0)
      enterSpecialLevel(isMap = false, length, BreakKind.ArrayHeader)
      target.onArrayHeader(length, p)
    else
      target.onArrayHeader(length, p)
      target.onBreak(BreakKind.ArrayHeader, p)
      count()

  def onArrayStart(): Unit =
    val p = pos
    if (level < MaxLevel)
      level += 1
      levelType <<= 1
      levelCount <<= 1
      levelSpecial <<= 1
    else failNestingOverflow()
    target.onArrayStart(p)

  def onMapHeader(length: Long): Unit =
    val p = pos
    if (length > 0)
      if (length > Long.MaxValue / 2) failMapTooLong(length)
      enterSpecialLevel(isMap = true, length << 1, BreakKind.MapHeader)
      target.onMapHeader(length, p)
    else
      target.onMapHeader(length, p)
      target.onBreak(BreakKind.MapHeader, p)
      count()

  def onMapStart(): Unit =
    val p = pos
    if (level < MaxLevel)
      level += 1
      levelType = (levelType << 1) | 1
      levelCount <<= 1
      levelSpecial <<= 1
    else failNestingOverflow()
    target.onMapStart(p)

  def onBreak(): Unit =
    // fast path: we are in a regular indefinite-length array, or in an indefinite-length map after a map value
    if (level > 0 && ((levelSpecial | (levelType & levelCount)) & 1) == 0)
      val kind = 1 | ((levelType.toInt & 1) << 1) // ArrayStart or MapStart
      exitLevel()
      target.onBreak(kind, pos)
      count() // level-entering items are only counted when the level is exited, not when they are entered
    else specialBreak()

  def onTag(value: Tag): Unit =
    // tags carry the position of the item they tag and are not counted
    target.onTag(value, pos)

  def onSimpleValue(value: Int): Unit =
    target.onSimpleValue(value, pos)
    count()

  def onRawValue[Bytes: ByteAccess](value: Bytes): Unit =
    target.onRawValue(value, pos)
    count()

  def onEndOfInput(): Unit =
    if (level > 0) failUnexpectedEndOfInput()
    target.onEndOfInput()

  private inline def count(): Unit =
    levelCount ^= 1
    if ((levelSpecial & 1) != 0) countSpecial()

  private inline def exitLevel(): Unit =
    level -= 1
    levelType >>>= 1
    levelCount >>>= 1
    levelSpecial >>>= 1

  ////////////////////////// slow paths for special levels //////////////////////////

  private def specialPos(): Pos =
    specialKind(level) match
      case BreakKind.ArrayHeader => Pos.ArrayElem
      case BreakKind.MapHeader   => Pos.MapKey + (levelCount.toInt & 1)
      case _                     => Pos.StreamChunk

  private def enterSpecialLevel(isMap: Boolean, remaining: Long, kind: Int): Unit =
    if (level < MaxLevel)
      if (specialKind eq null)
        specialRemaining = new Array[Long](MaxLevel + 1)
        specialKind = new Array[Byte](MaxLevel + 1)
      level += 1
      levelType = (levelType << 1) | (if (isMap) 1 else 0)
      levelCount <<= 1
      levelSpecial = (levelSpecial << 1) | 1
      specialRemaining(level) = remaining
      specialKind(level) = kind.toByte
    else failNestingOverflow()

  // the current level is a special one and has just received an element
  private def countSpecial(): Unit =
    val remaining = specialRemaining(level)
    if (remaining > 0) // definite-length level (streams have -1)
      if (remaining == 1)
        val kind = specialKind(level).toInt
        exitLevel()
        target.onBreak(kind, pos)
        count() // level-entering items are only counted when the level is exited, not when they are entered
      else specialRemaining(level) = remaining - 1

  private def specialBreak(): Unit =
    if (level > 0)
      if ((levelSpecial & 1) != 0)
        val kind = specialKind(level).toInt
        if (BreakKind.isDefinite(kind))
          val tpe = if (kind == BreakKind.MapHeader) "map" else "array"
          failInvalid(s"${specialRemaining(level)} more data items of definite-length $tpe", "BREAK")
        exitLevel()
        target.onBreak(kind, pos)
        count()
      else failInvalid("map entry value data item", "BREAK")
    else failInvalid("next data item on outermost JSON structure level", "BREAK")

  private def failUnexpectedEndOfInput(): Nothing =
    val msg =
      if ((levelSpecial & 1) != 0)
        specialKind(level) match
          case BreakKind.ArrayHeader => s"${specialRemaining(level)} more data items of definite-length array"
          case BreakKind.MapHeader   => s"${specialRemaining(level)} more data items of definite-length map"
          case _                     => "next string chunk or BREAK"
      else if ((levelType & 1) == 0) "next array data item or BREAK"
      else if ((levelCount & 1) != 0) "next map data value"
      else "next map entry or BREAK"
    throw new Borer.Error.UnexpectedEndOfInput(null, msg)

  private def failNestingOverflow(): Nothing =
    throw new Borer.Error.Unsupported(
      null,
      "This JSON encoder does not support more than 64 Array/Object nesting levels")

  private def failMapTooLong(length: Long): Nothing =
    throw new Borer.Error.Unsupported(null, s"Map length $length is greater than the maximum of ${Long.MaxValue / 2}")

  private def failInvalid(expected: String, actual: String): Nothing =
    throw new Borer.Error.InvalidInputData(null, expected, actual)

private[borer] object JsonTracker:

  inline val MaxLevel = 64
