/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import scala.collection.immutable.{HashMap, ListMap, TreeMap}

abstract class AbstractBorerSpec extends BorerSuite with TestUtils:

  def encode[T: Encoder](value: T): String

  def decode[T: Decoder](encoded: String): T

  final def roundTrip[T: Encoder: Decoder](encoded: String, decodedValue: T)(using munit.Location): Unit =
    roundTrip(encoded, decodedValue, decodedValue)

  final def roundTrip[A: Decoder, B: Encoder](encoded: String, decodedValue: A, encodedValue: B)(
      using munit.Location): Unit =
    verifyEncoding(encodedValue, encoded)
    verifyDecoding(encoded, decodedValue)

  final def verifyEncoding[T: Encoder](value: T, expectedEncoding: String)(using munit.Location): Unit =
    val encoded = encode(value)
    if (encoded != expectedEncoding)
      fail(s"`$value` encodes to `$encoded` rather than `$expectedEncoding`")

  final def verifyDecoding[T: Decoder](encoded: String, expectedValue: T)(using munit.Location): Unit =
    val decoded = decode(encoded)
    if (!equals(decoded, expectedValue))
      fail(s"`$encoded` decodes to `${escape(decoded)}` rather than `${escape(expectedValue)}`")

  /**
   * Verifies that `encoded` decodes to a `Map`, `HashMap`, `ListMap` and `TreeMap` holding the `expectedEntries`.
   * The `expectedEntries` must be given in the order expected for the `ListMap`,
   * the `TreeMap` is decoded with a reverse ordering to verify that the given `Ordering` is used.
   */
  final def verifyMapDecodings(encoded: String, expectedEntries: (String, Int)*)(using munit.Location): Unit =
    val expectedMap = expectedEntries.toMap
    assertEquals(expectedMap.size, expectedEntries.size, "duplicate keys in `expectedEntries`")

    val map: Map[String, Int] = decode[Map[String, Int]](encoded)
    assertEquals(map, expectedMap)

    val hashMap: HashMap[String, Int] = decode[HashMap[String, Int]](encoded)
    assertEquals(hashMap, HashMap.from(expectedMap))

    val listMap: ListMap[String, Int] = decode[ListMap[String, Int]](encoded)
    assertEquals(listMap.toList, expectedEntries.toList)

    val reverseOrdering               = Ordering.String.reverse
    given Ordering[String]            = reverseOrdering
    val treeMap: TreeMap[String, Int] = decode[TreeMap[String, Int]](encoded)
    assert(treeMap.ordering eq reverseOrdering)
    assertEquals(treeMap.toList, expectedEntries.sortBy(_._1)(using reverseOrdering).toList)

  final def equals[T](a: T, b: T): Boolean =
    (a, b) match
      case (Float16(x), Float16(y)) if x.isNaN      => y.isNaN
      case (x: Float, y: Float) if x.isNaN          => y.isNaN
      case (x: Double, y: Double) if x.isNaN        => y.isNaN
      case (TaggedValue(tx, x), TaggedValue(ty, y)) => tx == ty && equals(x, y)
      case (x: Array[_], y: Array[_])               => equals(x.toSeq, y.toSeq)
      case (x: Seq[_], y: Seq[_])                   => x.size == y.size && x.zip(y).forall(t => equals(t._1, t._2))
      case _                                        => a == b
