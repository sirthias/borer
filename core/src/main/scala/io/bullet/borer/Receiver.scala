/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

/**
 * The common interface of all types that consume a stream of CBOR or JSON data items.
 * (On the reading as well as the writing side.)
 *
 * On the decoding side the parser pushes the data items into a chain of [[Receiver]]s, which ends at the internal
 * buffer feeding the [[Reader]]. On the encoding side the [[Writer]] pushes the data items through an internal
 * structure tracker, then through the chain of [[Receiver]]s and finally into the renderer.
 *
 * Every producer of data items guarantees the following contract:
 *
 *  1. `pos` is always '''correct''' (not best effort). It is the position of the item within its directly enclosing
 *     container: [[Receiver.Pos.Root]] (top level; multiple root items, i.e. CBOR sequences, are all `Root`),
 *     [[Receiver.Pos.ArrayElem]], [[Receiver.Pos.MapKey]], [[Receiver.Pos.MapValue]] or
 *     [[Receiver.Pos.StreamChunk]] (chunks of indefinite-length byte or text strings).
 *  1. Start items (`onArrayHeader`, `onArrayStart`, `onMapHeader`, `onMapStart`, `onBytesStart`, `onTextStart`)
 *     carry the container's own position in its parent.
 *  1. Every container gets exactly one `onBreak`, including definite-length ones and including empty ones
 *     (an `ArrayHeader(0)` / `MapHeader(0)` is immediately followed by `onBreak(ArrayHeader|MapHeader, samePos)`).
 *     The `kind` identifies the container type (see [[Receiver.BreakKind]]). The `pos` of an `onBreak` has
 *     ''outer'' semantics, i.e. it is identical to the `pos` of the matching start item.
 *     End events of definite-length containers are synthetic. They are emitted right after the element that
 *     completes the container, cascading through several levels if needed. For example, `[[[1]]]` with definite
 *     lengths produces three `onBreak(ArrayHeader, ...)` calls after the `1`, with the positions `ArrayElem`,
 *     `ArrayElem` and `Root`.
 *  1. Tags carry the position of the item they tag. The tagged item has that same position.
 *     Tags are not counted as elements and never produce end events.
 *  1. A raw value (`onRawValue`) counts as exactly one complete element at its `pos`.
 *  1. `onEndOfInput()` has no position.
 *  1. Stages that rewrite the stream downstream of a source must keep this contract intact.
 */
abstract class Receiver:
  import Receiver.{BreakKind, Pos}

  def onNull(pos: Pos): Unit
  def onUndefined(pos: Pos): Unit
  def onBoolean(value: Boolean, pos: Pos): Unit

  def onInt(value: Int, pos: Pos): Unit
  def onLong(value: Long, pos: Pos): Unit
  def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit

  def onFloat16(value: Float, pos: Pos): Unit
  def onFloat(value: Float, pos: Pos): Unit
  def onDouble(value: Double, pos: Pos): Unit
  def onNumberString(value: String, pos: Pos): Unit

  def onBytes[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit
  def onBytesStart(pos: Pos): Unit

  def onString(value: String, pos: Pos): Unit
  def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit
  def onText[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit
  def onTextStart(pos: Pos): Unit

  def onArrayHeader(length: Long, pos: Pos): Unit
  def onArrayStart(pos: Pos): Unit

  def onMapHeader(length: Long, pos: Pos): Unit
  def onMapStart(pos: Pos): Unit

  /**
   * Signals the end of a container (array, map or byte/text string stream).
   * Every container receives exactly one `onBreak`, also definite-length ones (synthetic end event).
   *
   * @param kind the type of the container that is ending, see [[Receiver.BreakKind]]
   * @param pos the position of the container in its parent, i.e. the same `pos` as the one of the start item
   */
  def onBreak(kind: BreakKind, pos: Pos): Unit

  def onTag(value: Tag, pos: Pos): Unit

  def onSimpleValue(value: Int, pos: Pos): Unit

  /**
   * Receives a single, complete and already encoded (CBOR or JSON) element as raw bytes,
   * which are to be written to the output as is, i.e. without any further processing or validation.
   * Structurally a raw value counts as exactly one complete element at the given `pos`.
   */
  def onRawValue[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit

  def onEndOfInput(): Unit

object Receiver:

  /**
   * The position of a data item within its directly enclosing container.
   * A plain `Int` alias (rather than an opaque type) on purpose: zero overhead and usable with `@switch`.
   */
  type Pos = Int

  object Pos:
    inline val Root        = 0 // top-level item (all items of a CBOR sequence are root items)
    inline val ArrayElem   = 1 // element of an array
    inline val MapKey      = 2 // key of a map entry
    inline val MapValue    = 3 // value of a map entry
    inline val StreamChunk = 4 // chunk of an indefinite-length byte or text string

    /**
     * A human-readable name for the given position, e.g. for logging or debugging.
     */
    def show(pos: Pos): String =
      pos match
        case Root        => "Root"
        case ArrayElem   => "ArrayElem"
        case MapKey      => "MapKey"
        case MapValue    => "MapValue"
        case StreamChunk => "StreamChunk"
        case x           => s"Pos($x)"

  /**
   * The type of container whose end is signalled by an `onBreak`.
   * Named after the start item of the container.
   */
  type BreakKind = Int

  object BreakKind:
    inline val ArrayHeader = 0 // end of a definite-length array (synthetic, no BREAK byte in CBOR)
    inline val ArrayStart  = 1 // end of an indefinite-length array
    inline val MapHeader   = 2 // end of a definite-length map (synthetic, no BREAK byte in CBOR)
    inline val MapStart    = 3 // end of an indefinite-length map
    inline val BytesStart  = 4 // end of an indefinite-length byte string
    inline val TextStart   = 5 // end of an indefinite-length text string

    /**
     * True if the given kind signals the end of a definite-length array or map (i.e. a synthetic end event).
     */
    inline def isDefinite(kind: BreakKind): Boolean = (kind & ~2) == 0

    /**
     * A human-readable name for the given break kind, e.g. for logging or debugging.
     */
    def show(kind: BreakKind): String =
      kind match
        case ArrayHeader => "ArrayHeader"
        case ArrayStart  => "ArrayStart"
        case MapHeader   => "MapHeader"
        case MapStart    => "MapStart"
        case BytesStart  => "BytesStart"
        case TextStart   => "TextStart"
        case x           => s"BreakKind($x)"

  type Transformer[Config] = (Receiver, Config) => Receiver
  private val _nopTransformer: Transformer[Any] = (receiver, _) => receiver

  def nopTransformer[Config]: Transformer[Config] = _nopTransformer.asInstanceOf[Transformer[Config]]

  abstract class WithDefault extends Receiver:
    def onNull(pos: Pos): Unit                                     = default("`null`")
    def onUndefined(pos: Pos): Unit                                = default("`undefined`")
    def onBoolean(value: Boolean, pos: Pos): Unit                  = default(s"the Boolean `$value`")
    def onInt(value: Int, pos: Pos): Unit                          = default(s"the Int `$value`")
    def onLong(value: Long, pos: Pos): Unit                        = default(s"the Long `$value`")
    def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit = default(s"the OverLong `$value`")
    def onFloat16(value: Float, pos: Pos): Unit                    = default(s"the Float16 `$value`")
    def onFloat(value: Float, pos: Pos): Unit                      = default(s"the Float `$value`")
    def onDouble(value: Double, pos: Pos): Unit                    = default(s"the Double `$value`")
    def onNumberString(value: String, pos: Pos): Unit              = default(s"the NumberString `$value`")

    def onBytes[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
      default(s"a `Bytes` value of length ${summon[ByteAccess[Bytes]].sizeOf(value)}")
    def onBytesStart(pos: Pos): Unit = default("`BytesStart`")

    def onString(value: String, pos: Pos): Unit =
      default(s"the String `${if (value.length > 20) value.take(20) + "..." else value}`")
    def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit = default(s"Chars with length $length")

    def onText[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
      default(s"a `Text` value of length ${summon[ByteAccess[Bytes]].sizeOf(value)}")
    def onTextStart(pos: Pos): Unit                 = default("`TextStart`")
    def onArrayHeader(length: Long, pos: Pos): Unit = default(s"`ArrayHeader($length)")
    def onArrayStart(pos: Pos): Unit                = default("`ArrayStart`")
    def onMapHeader(length: Long, pos: Pos): Unit   = default(s"`MapHeader($length)")
    def onMapStart(pos: Pos): Unit                  = default("`MapStart`")
    def onBreak(kind: BreakKind, pos: Pos): Unit    = default("`Break`")
    def onTag(value: Tag, pos: Pos): Unit           = default(s"`$value`")
    def onSimpleValue(value: Int, pos: Pos): Unit   = default(s"`SimpleValue($value)")

    def onRawValue[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
      default(s"a raw value of length ${summon[ByteAccess[Bytes]].sizeOf(value)}")
    def onEndOfInput(): Unit = default("`End Of Input`")

    protected def default(tpe: String): Unit
