/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import io.bullet.borer.internal.Util

import scala.annotation.tailrec
import scala.collection.LinearSeq

/**
 * Stateful, mutable abstraction for writing a stream of CBOR or JSON data to the given [[Output]].
 *
 * Internally all data items are first fed into a structure tracker, which validates the structure of the stream,
 * computes the position context of each data item (see [[Receiver]]) and then forwards everything to the chain
 * of [[Receiver]] transformers and finally the renderer.
 */
final class Writer private[borer] (
    val output: Output,   // CAUTION: `null` in case of transcoding!
    tracker: Writer.Sink, // the structure tracker, which is called directly if no interceptor is installed
    val target: Target,
    val config: Writer.Config):

  // the currently installed interceptor (see `currentSink` / `installSink`), `null` if none
  private var sink: Writer.Sink = scala.compiletime.uninitialized

  inline def writingJson: Boolean = target eq Json
  inline def writingCbor: Boolean = target eq Cbor

  inline def ~(value: Boolean): this.type = writeBoolean(value)
  inline def ~(value: Char): this.type    = writeChar(value)
  inline def ~(value: Byte): this.type    = writeByte(value)
  inline def ~(value: Short): this.type   = writeShort(value)
  inline def ~(value: Int): this.type     = writeInt(value)
  inline def ~(value: Long): this.type    = writeLong(value)
  inline def ~(value: Float): this.type   = writeFloat(value)
  inline def ~(value: Double): this.type  = writeDouble(value)
  inline def ~(value: String): this.type  = writeString(value)

  inline def ~[T: Encoder](value: T): this.type = write(value)

  // All `writeXXX` methods call the tracker directly if no interceptor is installed, otherwise the interceptor.
  // (We spell this pattern out explicitly in every method in order to get the leanest possible bytecode.)

  def writeNull(): this.type =
    val s = sink
    if (s eq null) tracker.onNull() else s.onNull()
    this

  def writeUndefined(): this.type =
    val s = sink
    if (s eq null) tracker.onUndefined() else s.onUndefined()
    this

  def writeBoolean(value: Boolean): this.type =
    val s = sink
    if (s eq null) tracker.onBoolean(value) else s.onBoolean(value)
    this

  /**
   * Writes the given [[Char]] as an Int (in CBOR) or as a single-character String (in JSON).
   * Since JSON strings cannot hold lone UTF-16 surrogates these are written as Ints in JSON as well.
   */
  def writeChar(value: Char): this.type =
    if (writingJson && !Character.isSurrogate(value)) writeString(String.valueOf(value))
    else writeInt(value.toInt)

  def writeByte(value: Byte): this.type   = writeInt(value.toInt)
  def writeShort(value: Short): this.type = writeInt(value.toInt)
  def writeInt(value: Int): this.type     =
    val s = sink
    if (s eq null) tracker.onInt(value) else s.onInt(value)
    this

  def writeLong(value: Long): this.type =
    val s = sink
    if (s eq null) tracker.onLong(value) else s.onLong(value)
    this

  def writeOverLong(negative: Boolean, value: Long): this.type =
    val s = sink
    if (s eq null) tracker.onOverLong(negative, value) else s.onOverLong(negative, value)
    this

  def writeFloat16(value: Float): this.type =
    val s = sink
    if (s eq null) tracker.onFloat16(value) else s.onFloat16(value)
    this

  def writeFloat(value: Float): this.type =
    val s = sink
    if (config.compressFloatingPointValues && Util.canBeRepresentedAsFloat16(value))
      if (s eq null) tracker.onFloat16(value) else s.onFloat16(value)
    else if (s eq null) tracker.onFloat(value)
    else s.onFloat(value)
    this

  def writeDouble(value: Double): this.type =
    if (config.compressFloatingPointValues && Util.canBeRepresentedAsFloat(value)) writeFloat(value.toFloat)
    else
      val s = sink
      if (s eq null) tracker.onDouble(value) else s.onDouble(value)
      this

  def writeNumberString(value: String): this.type =
    val s = sink
    if (s eq null) tracker.onNumberString(value) else s.onNumberString(value)
    this

  def writeString(value: String): this.type =
    val s = sink
    if (s eq null) tracker.onString(value) else s.onString(value)
    this

  def writeChars(value: Array[Char]): this.type =
    val s = sink
    if (s eq null) tracker.onChars(value, value.length) else s.onChars(value, value.length)
    this

  def writeBytes[Bytes: ByteAccess](value: Bytes): this.type =
    val s = sink
    if (s eq null) tracker.onBytes(value) else s.onBytes(value)
    this

  def writeText[Bytes: ByteAccess](value: Bytes): this.type =
    val s = sink
    if (s eq null) tracker.onText(value) else s.onText(value)
    this

  def writeTag(value: Tag): this.type =
    val s = sink
    if (s eq null) tracker.onTag(value) else s.onTag(value)
    this

  def writeSimpleValue(value: Int): this.type =
    val s = sink
    if (s eq null) tracker.onSimpleValue(value) else s.onSimpleValue(value)
    this

  def writeBytesStart(): this.type =
    val s = sink
    if (s eq null) tracker.onBytesStart() else s.onBytesStart()
    this

  def writeTextStart(): this.type =
    val s = sink
    if (s eq null) tracker.onTextStart() else s.onTextStart()
    this

  def writeArrayHeader(length: Int): this.type  = writeArrayHeader(length.toLong)
  def writeArrayHeader(length: Long): this.type =
    val s = sink
    if (s eq null) tracker.onArrayHeader(length) else s.onArrayHeader(length)
    this

  def writeArrayStart(): this.type =
    val s = sink
    if (s eq null) tracker.onArrayStart() else s.onArrayStart()
    this

  def writeMapHeader(length: Int): this.type  = writeMapHeader(length.toLong)
  def writeMapHeader(length: Long): this.type =
    val s = sink
    if (s eq null) tracker.onMapHeader(length) else s.onMapHeader(length)
    this

  def writeMapStart(): this.type =
    val s = sink
    if (s eq null) tracker.onMapStart() else s.onMapStart()
    this

  def writeBreak(): this.type =
    val s = sink
    if (s eq null) tracker.onBreak() else s.onBreak()
    this

  def writeEndOfInput(): this.type =
    val s = sink
    if (s eq null) tracker.onEndOfInput() else s.onEndOfInput()
    this

  /**
   * Writes the given bytes, which must be the complete, already encoded representation of exactly one element
   * in the format of this [[Writer]] (i.e. CBOR or JSON), as is to the output.
   * Structurally the given bytes count as a single element, e.g. as one array element or one map key or value,
   * but their contents are NOT validated, so passing anything else than exactly one properly encoded element
   * results in broken output!
   *
   * The main use case for this is the re-encoding of values with exactly the same bytes as they were originally
   * decoded from (see `Reader.readWithRawBytes`), e.g. because the bytes are hashed or signed.
   *
   * NOTE: When transcoding the given bytes are decoded and forwarded as individual data items.
   */
  def writeValueAsRawBytes[Bytes](value: Bytes)(using ba: ByteAccess[Bytes]): this.type =
    if (ba.isEmpty(value))
      throw new Borer.Error.InvalidInputData(output, "Raw value bytes must not be empty")
    if (output ne null)
      val s = sink
      if (s eq null) tracker.onRawValue(value) else s.onRawValue(value)
    else transcodeRawValue(ba.toByteArray(value))
    this

  def write[T](value: T)(using encoder: Encoder[T]): this.type =
    encoder.write(this, value).asInstanceOf[this.type]

  def writeEmptyArray(): this.type = writeArrayOpen(0).writeArrayClose()

  def writeToArray[T: Encoder](x: T): this.type =
    writeArrayOpen(1).write(x).writeArrayClose()

  def writeToArray[A: Encoder, B: Encoder](a: A, b: B): this.type =
    writeArrayOpen(2).write(a).write(b).writeArrayClose()

  def writeToArray[A: Encoder, B: Encoder, C: Encoder](a: A, b: B, c: C): this.type =
    writeArrayOpen(3).write(a).write(b).write(c).writeArrayClose()

  def writeEmptyMap(): this.type = if (writingJson) writeMapStart().writeBreak() else writeMapHeader(0)

  def writeIndexedSeq[T: Encoder](x: IndexedSeq[T]): this.type =
    @tailrec def rec(ix: Int): Unit =
      if (ix < x.size)
        write(x(ix))
        rec(ix + 1)
    writeArrayOpen(x.size)
    rec(0)
    writeArrayClose()

  def writeLinearSeq[T: Encoder](x: LinearSeq[T]): this.type =
    @tailrec def rec(x: LinearSeq[T]): Unit =
      if (x.nonEmpty)
        write(x.head)
        rec(x.tail)
    if (writingJson || x.nonEmpty)
      writeArrayStart()
      rec(x)
      writeBreak()
    else writeEmptyArray()

  def writeIterableOnce[T: Encoder](iterableOnce: IterableOnce[T]): this.type =
    val size = iterableOnce.knownSize
    if (size > 0)
      writeArrayOpen(size)
      val iterator = iterableOnce.iterator
      while (iterator.hasNext) write(iterator.next())
      writeArrayClose()
    else if (size < 0) writeIterator(iterableOnce.iterator)
    else writeEmptyArray()

  def writeIterator[T: Encoder](iterator: Iterator[T]): this.type =
    if (iterator.hasNext)
      writeArrayStart()
      while (iterator.hasNext) write(iterator.next())
      writeBreak()
    else writeEmptyArray()

  def writeBytesIterator[Bytes: ByteAccess](iterator: Iterator[Bytes]): this.type =
    writeBytesStart()
    while (iterator.hasNext) writeBytes(iterator.next())
    writeBreak()

  def writeStringIterator(iterator: Iterator[String]): this.type =
    writeTextStart()
    while (iterator.hasNext) writeString(iterator.next())
    writeBreak()

  def writeMap[A: Encoder, B: Encoder](x: Map[A, B]): this.type =
    if (x.nonEmpty)
      val iterator             = x.iterator
      def writeEntries(): Unit =
        while (iterator.hasNext)
          val (k, v) = iterator.next()
          write(k).write(v)
      if (writingJson)
        writeMapStart()
        writeEntries()
        writeBreak()
      else
        writeMapHeader(x.size)
        writeEntries()
        this
    else writeEmptyMap()

  def writeMapMember[A: Encoder, B: Encoder](key: A, value: B): this.type =
    write(key).write(value)

  def writeArrayOpen(size: Int): this.type =
    if (target eq Json) writeArrayStart() else writeArrayHeader(size)

  def writeArrayClose(): this.type =
    if (target eq Json) writeBreak() else this

  def writeMapOpen(size: Int): this.type =
    if (target eq Json) writeMapStart() else writeMapHeader(size)

  def writeMapClose(): this.type =
    if (target eq Json) writeBreak() else this

  /**
   * The head of the current sink chain, i.e. the currently installed interceptor, or the structure tracker,
   * if no interceptor is installed.
   * Interceptors save the current head (with this method), install themselves (with `installSink`), forward into
   * the saved head and restore it (with `installSink`) when done.
   */
  private[borer] def currentSink: Writer.Sink =
    val s = sink
    if (s eq null) tracker else s

  /**
   * Installs the given [[Writer.Sink]] as the head of the sink chain.
   * Installing the structure tracker itself (as returned by `currentSink` if no interceptor is installed)
   * removes all interceptors and re-enables the direct fast path.
   */
  private[borer] def installSink(s: Writer.Sink): Unit =
    sink = if (s eq tracker) null else s

  // when transcoding we have no actual output to write the raw bytes to,
  // so we decode them and forward the resulting data items instead
  private def transcodeRawValue(bytes: Array[Byte]): Unit =
    import io.bullet.borer.DataItem as DI
    val r: Reader = if (writingJson) Json.reader(bytes) else Cbor.reader(bytes)

    def copyElement(level: Int): Unit =
      @tailrec def copyN(remaining: Long): Unit =
        if (remaining > 0)
          copyElement(level + 1)
          copyN(remaining - 1)

      @tailrec def copyUntilBreak(): Unit =
        if (r.hasBreak) r.receiveInto(currentSink)
        else
          copyElement(level + 1)
          copyUntilBreak()

      if (level < 100)
        r.dataItem() match
          case DI.ArrayHeader =>
            val len = r.readArrayHeader()
            currentSink.onArrayHeader(len)
            copyN(len)
          case DI.MapHeader =>
            val len = r.readMapHeader()
            currentSink.onMapHeader(len)
            copyN(len << 1)
          case DI.ArrayStart | DI.MapStart | DI.BytesStart | DI.TextStart =>
            r.receiveInto(currentSink)
            copyUntilBreak()
          case DI.Tag =>
            r.receiveInto(currentSink)
            copyElement(level) // a tag is only a prefix to the actual element
          case DI.EndOfInput => r.unexpectedDataItem(expected = "raw value element")
          case _             => r.receiveInto(currentSink)
      else r.overflow("Raw values more than 100 levels deep cannot be transcoded")

    copyElement(0)
    r.readEndOfInput()

object Writer:

  trait Config extends CommonConfig:
    def compressFloatingPointValues: Boolean

  /**
   * The internal, position-less interface consuming the data items written by a [[Writer]].
   * Implemented by the structure trackers (which compute the position context and forward to the [[Receiver]]
   * chain) and by the internal interceptors (e.g. `Encoder.ConcatEncoder` or the flat ADT encoding), which sit
   * upstream of the tracker and are installed via `Writer.installSink`.
   */
  abstract private[borer] class Sink:
    def onNull(): Unit
    def onUndefined(): Unit
    def onBoolean(value: Boolean): Unit
    def onInt(value: Int): Unit
    def onLong(value: Long): Unit
    def onOverLong(negative: Boolean, value: Long): Unit
    def onFloat16(value: Float): Unit
    def onFloat(value: Float): Unit
    def onDouble(value: Double): Unit
    def onNumberString(value: String): Unit
    def onBytes[Bytes: ByteAccess](value: Bytes): Unit
    def onBytesStart(): Unit
    def onString(value: String): Unit
    def onChars(buffer: Array[Char], length: Int): Unit
    def onText[Bytes: ByteAccess](value: Bytes): Unit
    def onTextStart(): Unit
    def onArrayHeader(length: Long): Unit
    def onArrayStart(): Unit
    def onMapHeader(length: Long): Unit
    def onMapStart(): Unit
    def onBreak(): Unit
    def onTag(value: Tag): Unit
    def onSimpleValue(value: Int): Unit
    def onRawValue[Bytes: ByteAccess](value: Bytes): Unit
    def onEndOfInput(): Unit

  private[borer] object Sink:

    /**
     * Creates the structure tracker for the given target, which forwards to the given [[Receiver]].
     */
    def tracker(target: Target, receiver: Receiver, config: Writer.Config): Sink =
      if (target eq Json) new json.JsonTracker(receiver)
      else
        config match
          case c: cbor.CborTracker.Config => new cbor.CborTracker(receiver, c)
          case _                          => new cbor.CborTracker(receiver, cbor.CborTracker.Config.default)

    abstract class WithDefault extends Sink:
      def onNull(): Unit                                   = default("`null`")
      def onUndefined(): Unit                              = default("`undefined`")
      def onBoolean(value: Boolean): Unit                  = default(s"the Boolean `$value`")
      def onInt(value: Int): Unit                          = default(s"the Int `$value`")
      def onLong(value: Long): Unit                        = default(s"the Long `$value`")
      def onOverLong(negative: Boolean, value: Long): Unit = default(s"the OverLong `$value`")
      def onFloat16(value: Float): Unit                    = default(s"the Float16 `$value`")
      def onFloat(value: Float): Unit                      = default(s"the Float `$value`")
      def onDouble(value: Double): Unit                    = default(s"the Double `$value`")
      def onNumberString(value: String): Unit              = default(s"the NumberString `$value`")

      def onBytes[Bytes: ByteAccess](value: Bytes): Unit =
        default(s"a `Bytes` value of length ${summon[ByteAccess[Bytes]].sizeOf(value)}")
      def onBytesStart(): Unit = default("`BytesStart`")

      def onString(value: String): Unit =
        default(s"the String `${if (value.length > 20) value.take(20) + "..." else value}`")
      def onChars(buffer: Array[Char], length: Int): Unit = default(s"Chars with length $length")

      def onText[Bytes: ByteAccess](value: Bytes): Unit =
        default(s"a `Text` value of length ${summon[ByteAccess[Bytes]].sizeOf(value)}")
      def onTextStart(): Unit               = default("`TextStart`")
      def onArrayHeader(length: Long): Unit = default(s"`ArrayHeader($length)")
      def onArrayStart(): Unit              = default("`ArrayStart`")
      def onMapHeader(length: Long): Unit   = default(s"`MapHeader($length)")
      def onMapStart(): Unit                = default("`MapStart`")
      def onBreak(): Unit                   = default("`Break`")
      def onTag(value: Tag): Unit           = default(s"`$value`")
      def onSimpleValue(value: Int): Unit   = default(s"`SimpleValue($value)")

      def onRawValue[Bytes: ByteAccess](value: Bytes): Unit =
        default(s"a raw value of length ${summon[ByteAccess[Bytes]].sizeOf(value)}")
      def onEndOfInput(): Unit = default("`End Of Input`")

      protected def default(tpe: String): Unit

  /**
   * Simple encapsulation of encoding logic in a stand-alone object.
   */
  final case class Script(encode: Writer => Writer)

  object Script:
    val Undefined  = Script(_.writeUndefined())
    val BytesStart = Script(_.writeBytesStart())
    val TextStart  = Script(_.writeTextStart())
    val ArrayStart = Script(_.writeArrayStart())
    val MapStart   = Script(_.writeMapStart())
    val Break      = Script(_.writeBreak())

    given Encoder[Script] = Encoder((w, x) => x.encode(w))
