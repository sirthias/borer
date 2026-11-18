/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.internal

import io.bullet.borer.{ByteAccess, DataItem, Input, Receiver}

/**
 * Common parent type of [[io.bullet.borer.cbor.CborParser]] and [[io.bullet.borer.json.JsonParser]]
 */
abstract private[borer] class Parser[Bytes] extends Input.PaddingProvider[Bytes]:

  /**
   * The [[Input]] the parser is parsing from.
   */
  def input: Input[Bytes]

  /**
   * The index of the first byte of the value that was produced by the last call to `pull`.
   */
  def valueIndex: Long

  /**
   * Sends the next data item to the given [[Receiver]].
   *
   * One call produces exactly one data-item call on the given [[Receiver]] (with the correct position context),
   * followed by zero or more `onBreak` calls for the definite-length arrays and maps that are completed by this
   * data item (cascading outwards, if several levels are completed at once).
   * An indefinite-length BREAK is a data item itself (`DataItem.Break`), which can also be followed by
   * cascaded definite-length ends.
   *
   * The returned `Int` is the [[io.bullet.borer.DataItem]] code of the data item the [[Receiver]] received.
   */
  def pull(receiver: Receiver): Int

private[borer] object Parser:

  type Creator[Bytes, Config] = (Input[Bytes], ByteAccess[Bytes], Config) => Parser[Bytes]

  final class DequeParser(deque: ElementDeque) extends Parser[Array[Byte]]:
    val input      = Input.FromByteArrayProvider(Array.emptyByteArray)
    def valueIndex = 0

    def pull(receiver: Receiver): Int =
      if (deque.nonEmpty)
        val result = deque.pull(receiver)
        // honor the `pull` contract: the end events of definite-length containers completed by this element
        // are delivered with this element
        while (deque.nextIsDefiniteEnd) deque.pull(receiver)
        result
      else
        receiver.onEndOfInput()
        DataItem.EndOfInput

    def padByte()                                  = ???
    def padDoubleByte(remaining: Int)              = ???
    def padQuadByte(remaining: Int)                = ???
    def padOctaByte(remaining: Int)                = ???
    def padBytes(rest: Array[Byte], missing: Long) = ???
