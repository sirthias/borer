/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.derivation

import java.nio.charset.StandardCharsets

import io.bullet.borer
import io.bullet.borer.*
import io.bullet.borer.internal.{ElementDeque, Util}

import scala.annotation.tailrec
import scala.quoted.*

/**
 * Internal abstraction over the different ways of encoding ADTs with the map-based codecs.
 * Selected via the respective settings in [[DerivationConfig]].
 */
sealed abstract private[derivation] class AdtEncodingStrategy:
  def writeAdtEnvelopeOpen(w: Writer, typeName: String): w.type
  def writeAdtEnvelopeClose(w: Writer, typeName: String): w.type

  def readAdtEnvelopeOpen(r: Reader, typeName: String): Boolean
  def readAdtEnvelopeClose(r: Reader, openResult: Boolean, typeName: String): Unit

private[derivation] object AdtEncodingStrategy:

  /**
   * Constructs the expression creating the [[AdtEncodingStrategy]] for the given (static) configuration.
   */
  def expr(flatAdtEncoding: Option[DerivationConfig.FlatAdtEncoding])(using Quotes): Expr[AdtEncodingStrategy] =
    flatAdtEncoding match
      case Some(x) => '{ flat(${ Expr(x.typeMemberName) }, ${ Expr(x.maxBufferSize) }) }
      case None    => '{ Default }

  /**
   * Default and recommended ADT encoding strategy.
   * Encodes the ADT super type as a single-element map with the only member consisting of the type ID as key
   * and the instance encoding as the value.
   *
   * Example:
   *
   * A `Dog` instance from this ADT:
   *
   * {{{
   *   sealed trait Animal
   *   case class Dog(age: Int, name: String)                      extends Animal
   *   case class Cat(weight: Double, color: String, home: String) extends Animal
   *   case class Mouse(tail: Boolean)                             extends Animal
   * }}}
   *
   * would be encoded as such, for example:
   *
   * {{{
   *   {
   *     "Dog" :  {
   *       "age": 2,
   *       "name": "Lolle"
   *      }
   *   }
   * }}}
   */
  object Default extends AdtEncodingStrategy:

    def writeAdtEnvelopeOpen(w: Writer, typeName: String): w.type =
      if (w.writingJson) w.writeMapStart()
      else w.writeMapHeader(1)

    def writeAdtEnvelopeClose(w: Writer, typeName: String): w.type =
      if (w.writingJson) w.writeBreak() else w

    def readAdtEnvelopeOpen(r: Reader, typeName: String): Boolean =
      def fail() = r.unexpectedDataItem(s"Single-entry Map for decoding an instance of type `$typeName`")
      if (r.tryReadMapStart())
        true
      else if (r.tryReadMapHeader(1))
        false
      else fail()

    def readAdtEnvelopeClose(r: Reader, openResult: Boolean, typeName: String): Unit =
      def fail() =
        r.unexpectedDataItem(
          s"Single-entry Map for decoding an instance of type `$typeName`",
          "at least one extra element")
      if (openResult && !r.tryReadBreak()) fail()

  /**
   * Alternative ADT encoding strategy, which writes the type ID as an extra map member.
   * The extra member will be the first member in the encoding.
   * (But can be anywhere during decoding. The earlier the type member appears in the encoding map the better
   * the decoding performance and the lesser the caching memory requirements will be.)
   *
   * Requires that all ADT sub types encode to a map.
   * Less efficient (with regard to encoding/decoding process as well as encoded size) than the default strategy.
   *
   * Example:
   *
   * A `Dog` instance from this ADT:
   *
   * {{{
   *   sealed trait Animal
   *   case class Dog(age: Int, name: String)                      extends Animal
   *   case class Cat(weight: Double, color: String, home: String) extends Animal
   *   case class Mouse(tail: Boolean)                             extends Animal
   * }}}
   *
   * would be encoded as such, for example:
   *
   * {{{
   *   {
   *     "_type": "Dog",
   *     "age": 2,
   *     "name": "Lolle"
   *   }
   * }}}
   */
  def flat(typeMemberName: String, maxBufferSize: Int): AdtEncodingStrategy =
    new AdtEncodingStrategy:
      if (!Util.isPowerOf2(maxBufferSize))
        throw new IllegalArgumentException(s"maxBufferSize must be a power of 2 but was $maxBufferSize")

      private lazy val typeMemberNameBytes = typeMemberName.getBytes(StandardCharsets.UTF_8)

      def writeAdtEnvelopeOpen(w: Writer, typeName: String): w.type =
        val originalSink = w.currentSink
        w.installSink(new Writer.Sink.WithDefault {
          private var longTypeId: Long     = scala.compiletime.uninitialized
          private var stringTypeId: String = scala.compiletime.uninitialized
          private var state: Int           =
            scala.compiletime.uninitialized // 0 = initial, 1 = int type ID, 2 = long type ID, 3 = string type ID

          override def onInt(value: Int): Unit =
            if (state == 0)
              longTypeId = value.toLong
              state = 1
            else default(s"the Int `$value`")

          override def onLong(value: Long): Unit =
            if (state == 0)
              longTypeId = value
              state = 2
            else default(s"the Long `$value`")

          override def onString(value: String): Unit =
            if (state == 0)
              stringTypeId = value
              state = 3
            else default("a String")

          override def onMapHeader(length: Long): Unit =
            w.installSink(originalSink)
            w.writeMapHeader(length + 1)
            writeTypeIdMember()

          override def onMapStart(): Unit =
            w.installSink(originalSink)
            w.writeMapStart()
            writeTypeIdMember()

          private def writeTypeIdMember(): Unit =
            w.writeString(typeMemberName)
            state match
              case 0 => throw new IllegalStateException // a `Map` type ID ?
              case 1 => w.writeInt(longTypeId.toInt)
              case 2 => w.writeLong(longTypeId)
              case 3 => w.writeString(stringTypeId)
          protected def default(t: String): Unit =
            throw new Borer.Error.Unsupported(
              w.output,
              s"Flat ADT encoding requires all sub-types of `$typeName` be serialized as a Map but here it was $t")
        })
        w

      def writeAdtEnvelopeClose(w: Writer, typeName: String): w.type = w

      def readAdtEnvelopeOpen(r: Reader, typeName: String): Boolean =
        def failNoMap() =
          r.unexpectedDataItem(s"Map for decoding an instance of type `$typeName`")
        def failNoTypeId() =
          r.unexpectedDataItem(s"Type-ID member `$typeMemberName` for decoding an instance of type `$typeName`")

        def lastTextDataItemMatchesTypeMemberName(stash: ElementDeque) =
          val byteAccess = stash.dataItemValueFromEnd(-1).asInstanceOf[ByteAccess[AnyRef]]
          val bytes      = stash.dataItemValueFromEnd(-2)
          java.util.Arrays.equals(byteAccess.toByteArray(bytes), typeMemberNameBytes)

        val stash = new ElementDeque(maxBufferSize, r.stash)

        // the position of the ADT value, i.e. of the original map
        // (also the position of the artificial elements we inject at the beginning of the stash)
        val pos = r.dataItemPos

        @tailrec def rec(remaining: Long, mapSize: Long): Boolean =
          if (remaining != 0)
            def finish(): Boolean =
              // We have just read (and dropped) the typeMemberName element, the next element coming in from the parser
              // is the actual type id. Before letting the user code consume the stash we inject the artifical elements
              // making up the "regular" ADT envelope at the _beginning_ of the stash, in reverse order.
              val unsized = mapSize < 0
              // the start of ADT value
              if (unsized) stash.prependReceiver.onMapStart(pos)
              else stash.prependReceiver.onMapHeader(mapSize - 1, pos)
              r.receiveInto(stash.prependReceiver, pos) // the type id
              r.stash = stash // inject all our stashed elements before the next element from the parser
              unsized

            // read and stash the next map entry key
            stash.appendElementFrom(r) match
              case DataItem.String | DataItem.Chars if stash.dataItemValueFromEnd(-1) == typeMemberName =>
                stash.dropLastStringDataItem()
                finish()

              case DataItem.Text if lastTextDataItemMatchesTypeMemberName(stash) =>
                stash.dropLastTextDataItem()
                finish()

              case DataItem.Break | DataItem.EndOfInput => failNoTypeId()

              case _ => // the map entry is not the type id,
                stash.appendElementFrom(r) // so read and stash the map entry value
                rec(remaining - 1, mapSize) // and recurse
          else failNoTypeId()

        if (r.tryReadMapStart()) rec(-1, -1)
        else if (r.hasMapHeader)
          val mapSize = r.readMapHeader()
          rec(mapSize, mapSize)
        else failNoMap()

      end readAdtEnvelopeOpen

      def readAdtEnvelopeClose(r: Reader, openResult: Boolean, typeName: String): Unit = ()
