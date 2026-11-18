/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.internal

import io.bullet.borer._

import scala.annotation.tailrec

/**
 * A deque of data items, used for buffering (parts of) data item streams.
 *
 * Each element is stored as a header byte, holding the `DataItem.Shifts` code in its lower 5 bits and the
 * [[Receiver.Pos]] in its upper 3 bits, followed by the element's payload bytes (if any) in the `byteBuffer` and
 * the element's object payload (if any) in the `objBuffer`. BREAKs have a single payload byte: the
 * [[Receiver.BreakKind]] (or `NoKind` if appended via the position-less `appendSink`).
 *
 * Elements can be added via the position-carrying `appendReceiver` and `prependReceiver` as well as via the
 * position-less `appendSink` (which stores all elements with `Pos.Root` and BREAKs with `NoKind`).
 */
final private[borer] class ElementDeque(val maxBufferSize: Int, val next: ElementDeque = null):
  import io.bullet.borer.DataItem.{Shifts => DIS}
  import ElementDeque.*
  import Receiver.{BreakKind, Pos}

  private val byteBuffer = new ResizableByteRingBuffer(16, math.max(16, maxBufferSize))
  private val objBuffer  = new ResizableRingBuffer[AnyRef](16, math.max(16, maxBufferSize))

  val prependReceiver: Receiver =
    new Receiver {
      def onNull(pos: Pos): Unit                    = ret(byteBuffer.prepend1(hdr(DIS.Null, pos)))
      def onUndefined(pos: Pos): Unit               = ret(byteBuffer.prepend1(hdr(DIS.Undefined, pos)))
      def onBoolean(value: Boolean, pos: Pos): Unit = ret(byteBuffer.prepend2(hdr(DIS.Boolean, pos), bool(value)))
      def onInt(value: Int, pos: Pos): Unit         = ret(byteBuffer.prepend5(hdr(DIS.Int, pos), value))
      def onLong(value: Long, pos: Pos): Unit       = ret(byteBuffer.prepend9(hdr(DIS.Long, pos), value))

      def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit =
        ret(byteBuffer.prepend9(bool(negative), value) && byteBuffer.prepend1(hdr(DIS.OverLong, pos)))

      def onFloat16(value: Float, pos: Pos): Unit =
        ret(byteBuffer.prepend5(hdr(DIS.Float16, pos), java.lang.Float.floatToIntBits(value)))
      def onFloat(value: Float, pos: Pos): Unit =
        ret(byteBuffer.prepend5(hdr(DIS.Float, pos), java.lang.Float.floatToIntBits(value)))
      def onDouble(value: Double, pos: Pos): Unit =
        ret(byteBuffer.prepend9(hdr(DIS.Double, pos), java.lang.Double.doubleToLongBits(value)))
      def onNumberString(value: String, pos: Pos): Unit =
        ret(byteBuffer.prepend1(hdr(DIS.NumberString, pos)) && objBuffer.prepend(value))

      def onBytes[Bytes](value: Bytes, pos: Pos)(using ba: ByteAccess[Bytes]): Unit =
        ret(
          byteBuffer.prepend1(hdr(DIS.Bytes, pos)) && objBuffer.prepend(ba) && objBuffer.prepend(
            value.asInstanceOf[AnyRef]))

      def onBytesStart(pos: Pos): Unit            = ret(byteBuffer.prepend1(hdr(DIS.BytesStart, pos)))
      def onString(value: String, pos: Pos): Unit =
        ret(byteBuffer.prepend1(hdr(DIS.String, pos)) && objBuffer.prepend(value))

      def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit =
        ret(byteBuffer.prepend1(hdr(DIS.String, pos)) && objBuffer.prepend(new String(buffer, 0, length)))

      def onText[Bytes](value: Bytes, pos: Pos)(using ba: ByteAccess[Bytes]): Unit =
        ret(
          byteBuffer.prepend1(hdr(DIS.Text, pos)) && objBuffer.prepend(ba) && objBuffer.prepend(
            value.asInstanceOf[AnyRef]))

      def onTextStart(pos: Pos): Unit                 = ret(byteBuffer.prepend1(hdr(DIS.TextStart, pos)))
      def onArrayHeader(length: Long, pos: Pos): Unit =
        ret(byteBuffer.prepend9(hdr(DIS.ArrayHeader, pos), length))
      def onArrayStart(pos: Pos): Unit              = ret(byteBuffer.prepend1(hdr(DIS.ArrayStart, pos)))
      def onMapHeader(length: Long, pos: Pos): Unit = ret(byteBuffer.prepend9(hdr(DIS.MapHeader, pos), length))
      def onMapStart(pos: Pos): Unit                = ret(byteBuffer.prepend1(hdr(DIS.MapStart, pos)))
      def onBreak(kind: BreakKind, pos: Pos): Unit  = ret(byteBuffer.prepend2(hdr(DIS.Break, pos), kind.toByte))
      def onTag(value: Tag, pos: Pos): Unit = ret(byteBuffer.prepend1(hdr(DIS.Tag, pos)) && objBuffer.prepend(value))
      def onSimpleValue(value: Int, pos: Pos): Unit = ret(byteBuffer.prepend5(hdr(DIS.SimpleValue, pos), value))
      def onEndOfInput(): Unit                      = ret(byteBuffer.prepend1(DIS.EndOfInput.toByte))

      def onRawValue[Bytes](value: Bytes, pos: Pos)(using ba: ByteAccess[Bytes]): Unit =
        ret(
          byteBuffer.prepend1(hdr(RawValue, pos)) && objBuffer.prepend(ba) && objBuffer.prepend(
            value.asInstanceOf[AnyRef]))
    }

  val appendReceiver: Receiver =
    new Receiver {
      def onNull(pos: Pos): Unit                    = ret(byteBuffer.append1(hdr(DIS.Null, pos)))
      def onUndefined(pos: Pos): Unit               = ret(byteBuffer.append1(hdr(DIS.Undefined, pos)))
      def onBoolean(value: Boolean, pos: Pos): Unit = ret(byteBuffer.append2(hdr(DIS.Boolean, pos), bool(value)))
      def onInt(value: Int, pos: Pos): Unit         = ret(byteBuffer.append5(hdr(DIS.Int, pos), value))
      def onLong(value: Long, pos: Pos): Unit       = ret(byteBuffer.append9(hdr(DIS.Long, pos), value))

      def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit =
        ret(byteBuffer.append1(hdr(DIS.OverLong, pos)) && byteBuffer.append9(bool(negative), value))

      def onFloat16(value: Float, pos: Pos): Unit =
        ret(byteBuffer.append5(hdr(DIS.Float16, pos), java.lang.Float.floatToIntBits(value)))
      def onFloat(value: Float, pos: Pos): Unit =
        ret(byteBuffer.append5(hdr(DIS.Float, pos), java.lang.Float.floatToIntBits(value)))
      def onDouble(value: Double, pos: Pos): Unit =
        ret(byteBuffer.append9(hdr(DIS.Double, pos), java.lang.Double.doubleToLongBits(value)))
      def onNumberString(value: String, pos: Pos): Unit =
        ret(byteBuffer.append1(hdr(DIS.NumberString, pos)) && objBuffer.append(value))

      def onBytes[Bytes](value: Bytes, pos: Pos)(using ba: ByteAccess[Bytes]): Unit =
        ret(
          byteBuffer.append1(hdr(DIS.Bytes, pos)) && objBuffer.append(value.asInstanceOf[AnyRef]) && objBuffer.append(
            ba))

      def onBytesStart(pos: Pos): Unit            = ret(byteBuffer.append1(hdr(DIS.BytesStart, pos)))
      def onString(value: String, pos: Pos): Unit =
        ret(byteBuffer.append1(hdr(DIS.String, pos)) && objBuffer.append(value))

      def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit =
        ret(byteBuffer.append1(hdr(DIS.String, pos)) && objBuffer.append(new String(buffer, 0, length)))

      def onText[Bytes](value: Bytes, pos: Pos)(using ba: ByteAccess[Bytes]): Unit =
        ret(
          byteBuffer.append1(hdr(DIS.Text, pos)) && objBuffer.append(value.asInstanceOf[AnyRef]) && objBuffer.append(
            ba))

      def onTextStart(pos: Pos): Unit                 = ret(byteBuffer.append1(hdr(DIS.TextStart, pos)))
      def onArrayHeader(length: Long, pos: Pos): Unit =
        ret(byteBuffer.append9(hdr(DIS.ArrayHeader, pos), length))
      def onArrayStart(pos: Pos): Unit              = ret(byteBuffer.append1(hdr(DIS.ArrayStart, pos)))
      def onMapHeader(length: Long, pos: Pos): Unit = ret(byteBuffer.append9(hdr(DIS.MapHeader, pos), length))
      def onMapStart(pos: Pos): Unit                = ret(byteBuffer.append1(hdr(DIS.MapStart, pos)))
      def onBreak(kind: BreakKind, pos: Pos): Unit  = ret(byteBuffer.append2(hdr(DIS.Break, pos), kind.toByte))
      def onTag(value: Tag, pos: Pos): Unit = ret(byteBuffer.append1(hdr(DIS.Tag, pos)) && objBuffer.append(value))
      def onSimpleValue(value: Int, pos: Pos): Unit = ret(byteBuffer.append5(hdr(DIS.SimpleValue, pos), value))
      def onEndOfInput(): Unit                      = ret(byteBuffer.append1(DIS.EndOfInput.toByte))

      def onRawValue[Bytes](value: Bytes, pos: Pos)(using ba: ByteAccess[Bytes]): Unit =
        ret(
          byteBuffer.append1(hdr(RawValue, pos)) && objBuffer.append(value.asInstanceOf[AnyRef]) && objBuffer.append(
            ba))
    }

  /**
   * Position-less append path, used for buffering data items upstream of the structure tracker
   * (e.g. by `Encoder.ConcatEncoder`). Elements are stored with `Pos.Root` and BREAKs with `NoKind`.
   * Deques filled via this sink must only be pulled into [[Writer.Sink]]s.
   */
  val appendSink: Writer.Sink =
    new Writer.Sink {
      private val r                                         = appendReceiver
      def onNull(): Unit                                    = r.onNull(Pos.Root)
      def onUndefined(): Unit                               = r.onUndefined(Pos.Root)
      def onBoolean(value: Boolean): Unit                   = r.onBoolean(value, Pos.Root)
      def onInt(value: Int): Unit                           = r.onInt(value, Pos.Root)
      def onLong(value: Long): Unit                         = r.onLong(value, Pos.Root)
      def onOverLong(negative: Boolean, value: Long): Unit  = r.onOverLong(negative, value, Pos.Root)
      def onFloat16(value: Float): Unit                     = r.onFloat16(value, Pos.Root)
      def onFloat(value: Float): Unit                       = r.onFloat(value, Pos.Root)
      def onDouble(value: Double): Unit                     = r.onDouble(value, Pos.Root)
      def onNumberString(value: String): Unit               = r.onNumberString(value, Pos.Root)
      def onBytes[Bytes: ByteAccess](value: Bytes): Unit    = r.onBytes(value, Pos.Root)
      def onBytesStart(): Unit                              = r.onBytesStart(Pos.Root)
      def onString(value: String): Unit                     = r.onString(value, Pos.Root)
      def onChars(buffer: Array[Char], length: Int): Unit   = r.onChars(buffer, length, Pos.Root)
      def onText[Bytes: ByteAccess](value: Bytes): Unit     = r.onText(value, Pos.Root)
      def onTextStart(): Unit                               = r.onTextStart(Pos.Root)
      def onArrayHeader(length: Long): Unit                 = r.onArrayHeader(length, Pos.Root)
      def onArrayStart(): Unit                              = r.onArrayStart(Pos.Root)
      def onMapHeader(length: Long): Unit                   = r.onMapHeader(length, Pos.Root)
      def onMapStart(): Unit                                = r.onMapStart(Pos.Root)
      def onBreak(): Unit                                   = r.onBreak(NoKind, Pos.Root)
      def onTag(value: Tag): Unit                           = r.onTag(value, Pos.Root)
      def onSimpleValue(value: Int): Unit                   = r.onSimpleValue(value, Pos.Root)
      def onRawValue[Bytes: ByteAccess](value: Bytes): Unit = r.onRawValue(value, Pos.Root)
      def onEndOfInput(): Unit                              = r.onEndOfInput()
    }

  inline def isEmpty: Boolean  = byteBuffer.isEmpty
  inline def nonEmpty: Boolean = byteBuffer.nonEmpty

  inline def clear(): Unit =
    byteBuffer.clear()
    objBuffer.clear()

  /**
   * True if the next element is the end event of a definite-length array or map.
   */
  def nextIsDefiniteEnd: Boolean =
    byteBuffer.count >= 2 && (byteBuffer.unsafePeekByte(0) & 0x1F) == DIS.Break &&
      BreakKind.isDefinite(byteBuffer.unsafePeekByte(1).toInt)

  /**
   * Pulls the next element (which must be present!) into the given [[Receiver]], with its stored position context.
   * Returns the [[DataItem]] code of the element.
   */
  def pull(receiver: Receiver): Int =
    val header = byteBuffer.unsafeReadByte() & 0xFF
    val shift  = header & 0x1F
    val pos    = header >>> 5
    shift match
      case DIS.Null      => receiver.onNull(pos)
      case DIS.Undefined => receiver.onUndefined(pos)
      case DIS.Boolean   => receiver.onBoolean(byteBuffer.unsafeReadByte() != 0, pos)
      case DIS.Int       => receiver.onInt(byteBuffer.unsafeReadQuadByte(), pos)
      case DIS.Long      => receiver.onLong(byteBuffer.unsafeReadOctaByte(), pos)

      case DIS.OverLong =>
        receiver.onOverLong(byteBuffer.unsafeReadByte() != 0, byteBuffer.unsafeReadOctaByte(), pos)

      case DIS.Float16 => receiver.onFloat16(java.lang.Float.intBitsToFloat(byteBuffer.unsafeReadQuadByte()), pos)
      case DIS.Float   => receiver.onFloat(java.lang.Float.intBitsToFloat(byteBuffer.unsafeReadQuadByte()), pos)
      case DIS.Double  => receiver.onDouble(java.lang.Double.longBitsToDouble(byteBuffer.unsafeReadOctaByte()), pos)
      case DIS.NumberString => receiver.onNumberString(objBuffer.unsafeRead().asInstanceOf[String], pos)

      case DIS.Bytes =>
        receiver.onBytes[AnyRef](objBuffer.unsafeRead(), pos)(
          using objBuffer.unsafeRead().asInstanceOf[ByteAccess[AnyRef]])

      case DIS.BytesStart => receiver.onBytesStart(pos)
      case DIS.String     => receiver.onString(objBuffer.unsafeRead().asInstanceOf[String], pos)

      case DIS.Text =>
        receiver.onText[AnyRef](objBuffer.unsafeRead(), pos)(
          using objBuffer.unsafeRead().asInstanceOf[ByteAccess[AnyRef]])

      case DIS.TextStart   => receiver.onTextStart(pos)
      case DIS.ArrayHeader => receiver.onArrayHeader(byteBuffer.unsafeReadOctaByte(), pos)
      case DIS.ArrayStart  => receiver.onArrayStart(pos)
      case DIS.MapHeader   => receiver.onMapHeader(byteBuffer.unsafeReadOctaByte(), pos)
      case DIS.MapStart    => receiver.onMapStart(pos)
      case DIS.Break       => receiver.onBreak(byteBuffer.unsafeReadByte().toInt, pos)
      case DIS.Tag         => receiver.onTag(objBuffer.unsafeRead().asInstanceOf[Tag], pos)
      case DIS.SimpleValue => receiver.onSimpleValue(byteBuffer.unsafeReadQuadByte(), pos)
      case DIS.EndOfInput  => receiver.onEndOfInput()

      case RawValue =>
        receiver.onRawValue[AnyRef](objBuffer.unsafeRead(), pos)(
          using objBuffer.unsafeRead().asInstanceOf[ByteAccess[AnyRef]])
    1 << shift

  /**
   * Pulls the next element (which must be present!) into the given [[Writer.Sink]], ignoring the stored position
   * context and break kind.
   * Returns the [[DataItem]] code of the element.
   */
  def pull(sink: Writer.Sink): Int =
    val shift = byteBuffer.unsafeReadByte() & 0x1F
    shift match
      case DIS.Null      => sink.onNull()
      case DIS.Undefined => sink.onUndefined()
      case DIS.Boolean   => sink.onBoolean(byteBuffer.unsafeReadByte() != 0)
      case DIS.Int       => sink.onInt(byteBuffer.unsafeReadQuadByte())
      case DIS.Long      => sink.onLong(byteBuffer.unsafeReadOctaByte())

      case DIS.OverLong =>
        sink.onOverLong(byteBuffer.unsafeReadByte() != 0, byteBuffer.unsafeReadOctaByte())

      case DIS.Float16      => sink.onFloat16(java.lang.Float.intBitsToFloat(byteBuffer.unsafeReadQuadByte()))
      case DIS.Float        => sink.onFloat(java.lang.Float.intBitsToFloat(byteBuffer.unsafeReadQuadByte()))
      case DIS.Double       => sink.onDouble(java.lang.Double.longBitsToDouble(byteBuffer.unsafeReadOctaByte()))
      case DIS.NumberString => sink.onNumberString(objBuffer.unsafeRead().asInstanceOf[String])

      case DIS.Bytes =>
        sink.onBytes[AnyRef](objBuffer.unsafeRead())(using objBuffer.unsafeRead().asInstanceOf[ByteAccess[AnyRef]])

      case DIS.BytesStart => sink.onBytesStart()
      case DIS.String     => sink.onString(objBuffer.unsafeRead().asInstanceOf[String])

      case DIS.Text =>
        sink.onText[AnyRef](objBuffer.unsafeRead())(using objBuffer.unsafeRead().asInstanceOf[ByteAccess[AnyRef]])

      case DIS.TextStart   => sink.onTextStart()
      case DIS.ArrayHeader => sink.onArrayHeader(byteBuffer.unsafeReadOctaByte())
      case DIS.ArrayStart  => sink.onArrayStart()
      case DIS.MapHeader   => sink.onMapHeader(byteBuffer.unsafeReadOctaByte())
      case DIS.MapStart    => sink.onMapStart()
      case DIS.Break       =>
        byteBuffer.unsafeReadByte() // skip the break kind
        sink.onBreak()
      case DIS.Tag         => sink.onTag(objBuffer.unsafeRead().asInstanceOf[Tag])
      case DIS.SimpleValue => sink.onSimpleValue(byteBuffer.unsafeReadQuadByte())
      case DIS.EndOfInput  => sink.onEndOfInput()

      case RawValue =>
        sink.onRawValue[AnyRef](objBuffer.unsafeRead())(using objBuffer.unsafeRead().asInstanceOf[ByteAccess[AnyRef]])
    1 << shift

  def pullAll(sink: Writer.Sink): Unit = while (nonEmpty) pull(sink)

  def dataItemValueFromEnd(offset: Int): AnyRef = objBuffer.peekFromEnd(offset)

  /**
   * Pulls one complete element from the given [[Reader]] and appends it to this deque.
   * Tags are treated as a prefix of the element they are tagging, i.e. are pulled together with it.
   * Returns the first data item of the element (which is a [[DataItem.Tag]] if the element is tagged).
   */
  def appendElementFrom(r: Reader): Int =

    // pulls one complete element (incl. leading tags) and returns its first data item
    def pullElement(level: Int): Int =
      @tailrec def pullTagged(dataItem: Int): Unit =
        if (dataItem == DataItem.Tag) pullTagged(r.receiveInto(appendReceiver))
        else if ((dataItem & DataItem.Complex) != 0) pullComplex(dataItem, level)

      val first = r.receiveInto(appendReceiver)
      pullTagged(first)
      first

    // for simplicity we go for stack-based recursion here
    // if this ever becomes a problem we can upgrade to more costly heap-based recursion instead
    def pullComplex(dataItem: Int, level: Int): Unit =

      @tailrec def pullN(remaining: Long): Unit =
        if (remaining > 0)
          pullElement(level + 1)
          pullN(remaining - 1)

      @tailrec def pullUntilBreak(): Unit =
        if (pullElement(level + 1) != DataItem.Break) pullUntilBreak()

      if (level < 100)
        dataItem match
          case DataItem.ArrayHeader => pullN(byteBuffer.peekLastOctaByte())

          case DataItem.MapHeader =>
            val elemsToPull = byteBuffer.peekLastOctaByte() << 1
            if (elemsToPull >= 0) pullN(elemsToPull)
            else sys.error("Maps with more than 2^62 elements are not supported")

          case _ => pullUntilBreak()
      else sys.error("Structures with more than 100 nesting levels are not supported") // TODO: make configurable

    pullElement(0)

  def dropLastStringDataItem(): Unit =
    byteBuffer.dropLast(1)
    objBuffer.dropLast(1)

  def dropLastTextDataItem(): Unit =
    byteBuffer.dropLast(1)
    objBuffer.dropLast(2)

  def dropLastBreakDataItem(): Unit = byteBuffer.dropLast(2) // header byte + break kind

  private def ret(result: Boolean): Boolean = if (result) true else throw new ElementDeque.Overflow

private[borer] object ElementDeque:

  // internal marker for raw values, which are not a regular `DataItem`
  final private val RawValue = 24 // == DataItem.Shifts.EndOfInput + 1

  // the break kind stored for BREAKs appended via the position-less `appendSink`
  final private val NoKind = -1

  // the element header byte: DataItem shift in the lower 5 bits, `Receiver.Pos` in the upper 3 bits
  private inline def hdr(shift: Int, pos: Receiver.Pos): Byte = (shift | (pos << 5)).toByte

  private inline def bool(value: Boolean): Byte = if (value) 1 else 0

  class Overflow extends RuntimeException
