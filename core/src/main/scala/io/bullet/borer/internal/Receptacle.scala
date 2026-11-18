/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.internal

import io.bullet.borer._

/**
 * A [[Receiver]] which simply buffers all incoming data in fields of the appropriate type,
 * for easy querying from the outside.
 *
 * Also stores the position context of the current data item and, for BREAKs, the [[Receiver.BreakKind]].
 * End events of definite-length arrays and maps are ignored, i.e. they never overwrite the current data item.
 */
final private[borer] class Receptacle extends Receiver with java.lang.Cloneable:
  import Receiver.{BreakKind, Pos}

  private var _bool: Boolean  = scala.compiletime.uninitialized
  private var _int: Int       = scala.compiletime.uninitialized
  private var _long: Long     = scala.compiletime.uninitialized
  private var _float: Float   = scala.compiletime.uninitialized
  private var _double: Double = scala.compiletime.uninitialized
  private var _obj: Any       = scala.compiletime.uninitialized
  private var _pos: Pos       = scala.compiletime.uninitialized

  private var _byteAccess: ByteAccess[Any] = scala.compiletime.uninitialized

  inline def boolValue: Boolean        = _bool
  inline def intValue: Int             = _int
  inline def longValue: Long           = _long
  inline def floatValue: Float         = _float
  inline def doubleValue: Double       = _double
  inline def stringValue: String       = _obj.asInstanceOf[String]
  inline def charBufValue: Array[Char] = _obj.asInstanceOf[Array[Char]]
  inline def tagValue: Tag             = _obj.asInstanceOf[Tag]
  inline def breakKind: BreakKind      = _int
  inline def pos: Pos                  = _pos

  inline def getBytes[Bytes](using byteAccess: ByteAccess[Bytes]): Bytes =
    byteAccess.convert(_obj)(using _byteAccess)

  def onNull(pos: Pos): Unit = _pos = pos

  def onUndefined(pos: Pos): Unit = _pos = pos

  def onBoolean(value: Boolean, pos: Pos): Unit =
    _bool = value
    _pos = pos

  def onInt(value: Int, pos: Pos): Unit =
    _int = value
    _pos = pos

  def onLong(value: Long, pos: Pos): Unit =
    _long = value
    _pos = pos

  def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit =
    _bool = negative
    _long = value
    _pos = pos

  def onFloat16(value: Float, pos: Pos): Unit =
    _float = value
    _pos = pos

  def onFloat(value: Float, pos: Pos): Unit =
    _float = value
    _pos = pos

  def onDouble(value: Double, pos: Pos): Unit =
    _double = value
    _pos = pos

  def onNumberString(value: String, pos: Pos): Unit =
    _obj = value
    _pos = pos

  def onBytes[Bytes](value: Bytes, pos: Pos)(using byteAccess: ByteAccess[Bytes]): Unit =
    _obj = value
    _byteAccess = byteAccess.asInstanceOf[ByteAccess[Any]]
    _pos = pos

  def onBytesStart(pos: Pos): Unit = _pos = pos

  def onString(value: String, pos: Pos): Unit =
    _obj = value
    _pos = pos

  def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit =
    _obj = buffer
    _int = length
    _pos = pos

  def onText[Bytes](value: Bytes, pos: Pos)(using byteAccess: ByteAccess[Bytes]): Unit =
    _obj = value
    _byteAccess = byteAccess.asInstanceOf[ByteAccess[Any]]
    _pos = pos

  def onTextStart(pos: Pos): Unit = _pos = pos

  def onArrayHeader(length: Long, pos: Pos): Unit =
    _long = length
    _pos = pos

  def onArrayStart(pos: Pos): Unit = _pos = pos

  def onMapHeader(length: Long, pos: Pos): Unit =
    _long = length
    _pos = pos

  def onMapStart(pos: Pos): Unit = _pos = pos

  // end events of definite-length containers are ignored, they must not overwrite the current data item
  def onBreak(kind: BreakKind, pos: Pos): Unit =
    if (!BreakKind.isDefinite(kind))
      _int = kind
      _pos = pos

  def onTag(value: Tag, pos: Pos): Unit =
    _obj = value
    _pos = pos

  def onSimpleValue(value: Int, pos: Pos): Unit =
    _int = value
    _pos = pos

  // parsers never produce raw values, so this can only be reached when reading from a stash containing
  // raw values produced by a `Writer`, which is not supported
  def onRawValue[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
    throw new Borer.Error.Unsupported(null, "Raw values cannot be read as individual data items")

  def onEndOfInput(): Unit = ()

  /**
   * Replaces the current data item with the given `Chars` value, keeping the current `pos`.
   */
  def setChars(buffer: Array[Char]): Unit =
    _obj = buffer
    _int = buffer.length

  /**
   * Replaces the current data item with the given `Bytes` or `Text` value, keeping the current `pos`.
   */
  def setBytes[Bytes](value: Bytes)(using byteAccess: ByteAccess[Bytes]): Unit =
    _obj = value
    _byteAccess = byteAccess.asInstanceOf[ByteAccess[Any]]

  /**
   * Pushes the current data item into the given [[Receiver]], with its stored position context.
   */
  def pushInto(receiver: Receiver, dataItem: Int): Unit = pushInto(receiver, dataItem, _pos)

  /**
   * Pushes the current data item into the given [[Receiver]], with the given position context.
   */
  def pushInto(receiver: Receiver, dataItem: Int, pos: Pos): Unit =
    Integer.numberOfTrailingZeros(dataItem) match
      case DataItem.Shifts.Null         => receiver.onNull(pos)
      case DataItem.Shifts.Undefined    => receiver.onUndefined(pos)
      case DataItem.Shifts.Boolean      => receiver.onBoolean(_bool, pos)
      case DataItem.Shifts.Int          => receiver.onInt(_int, pos)
      case DataItem.Shifts.Long         => receiver.onLong(_long, pos)
      case DataItem.Shifts.OverLong     => receiver.onOverLong(_bool, _long, pos)
      case DataItem.Shifts.Float16      => receiver.onFloat16(_float, pos)
      case DataItem.Shifts.Float        => receiver.onFloat(_float, pos)
      case DataItem.Shifts.Double       => receiver.onDouble(_double, pos)
      case DataItem.Shifts.NumberString => receiver.onNumberString(_obj.asInstanceOf[String], pos)
      case DataItem.Shifts.String       => receiver.onString(_obj.asInstanceOf[String], pos)
      case DataItem.Shifts.Chars        => receiver.onChars(_obj.asInstanceOf[Array[Char]], _int, pos)
      case DataItem.Shifts.Text         => receiver.onText[Any](_obj, pos)(using _byteAccess)
      case DataItem.Shifts.TextStart    => receiver.onTextStart(pos)
      case DataItem.Shifts.Bytes        => receiver.onBytes[Any](_obj, pos)(using _byteAccess)
      case DataItem.Shifts.BytesStart   => receiver.onBytesStart(pos)
      case DataItem.Shifts.ArrayHeader  => receiver.onArrayHeader(_long, pos)
      case DataItem.Shifts.ArrayStart   => receiver.onArrayStart(pos)
      case DataItem.Shifts.MapHeader    => receiver.onMapHeader(_long, pos)
      case DataItem.Shifts.MapStart     => receiver.onMapStart(pos)
      case DataItem.Shifts.Break        => receiver.onBreak(_int, pos)
      case DataItem.Shifts.Tag          => receiver.onTag(_obj.asInstanceOf[Tag], pos)
      case DataItem.Shifts.SimpleValue  => receiver.onSimpleValue(_int, pos)
      case DataItem.Shifts.EndOfInput   => receiver.onEndOfInput()

  /**
   * Pushes the current data item into the given (position-less) [[Writer.Sink]].
   */
  def pushInto(sink: Writer.Sink, dataItem: Int): Unit =
    Integer.numberOfTrailingZeros(dataItem) match
      case DataItem.Shifts.Null         => sink.onNull()
      case DataItem.Shifts.Undefined    => sink.onUndefined()
      case DataItem.Shifts.Boolean      => sink.onBoolean(_bool)
      case DataItem.Shifts.Int          => sink.onInt(_int)
      case DataItem.Shifts.Long         => sink.onLong(_long)
      case DataItem.Shifts.OverLong     => sink.onOverLong(_bool, _long)
      case DataItem.Shifts.Float16      => sink.onFloat16(_float)
      case DataItem.Shifts.Float        => sink.onFloat(_float)
      case DataItem.Shifts.Double       => sink.onDouble(_double)
      case DataItem.Shifts.NumberString => sink.onNumberString(_obj.asInstanceOf[String])
      case DataItem.Shifts.String       => sink.onString(_obj.asInstanceOf[String])
      case DataItem.Shifts.Chars        => sink.onChars(_obj.asInstanceOf[Array[Char]], _int)
      case DataItem.Shifts.Text         => sink.onText[Any](_obj)(using _byteAccess)
      case DataItem.Shifts.TextStart    => sink.onTextStart()
      case DataItem.Shifts.Bytes        => sink.onBytes[Any](_obj)(using _byteAccess)
      case DataItem.Shifts.BytesStart   => sink.onBytesStart()
      case DataItem.Shifts.ArrayHeader  => sink.onArrayHeader(_long)
      case DataItem.Shifts.ArrayStart   => sink.onArrayStart()
      case DataItem.Shifts.MapHeader    => sink.onMapHeader(_long)
      case DataItem.Shifts.MapStart     => sink.onMapStart()
      case DataItem.Shifts.Break        => sink.onBreak()
      case DataItem.Shifts.Tag          => sink.onTag(_obj.asInstanceOf[Tag])
      case DataItem.Shifts.SimpleValue  => sink.onSimpleValue(_int)
      case DataItem.Shifts.EndOfInput   => sink.onEndOfInput()
