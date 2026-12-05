/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.derivation

import java.nio.charset.StandardCharsets

import io.bullet.borer.*

/**
 * Verifies that map-based codecs with numeric (`Long`) member keys and type ids work with JSON,
 * where these become string map keys (issue #315).
 */
class JsonNumericKeysSpec extends AbstractBorerSpec {
  import MapBasedCodecs.*

  def encode[T: Encoder](value: T): String = Json.encode(value).toUtf8String

  def decode[T: Decoder](encoded: String): T =
    Json.decode(encoded.getBytes(StandardCharsets.UTF_8)).to[T].value

  case class Numeric(@key(1) a: Int, @key(-2) b: String, @key(300) c: Boolean = false) derives Codec

  // the String keys "!" and "0x" sort before the JSON representations of the numeric keys,
  // which tests the binary search over mixed key types
  case class Mixed(@key(1) a: Int, @key("!") b: Int, @key("0x") c: Int, d: Int, @key(42) e: Int) derives Codec

  sealed trait Animal derives Codec.All
  @key(7) case class Dog(age: Int)      extends Animal
  @key("!") case class Cat(age: Int)    extends Animal
  @key("0x") case class Mouse(age: Int) extends Animal
  case class Fish(age: Int)             extends Animal
  @key(-1) case class Yak(age: Int)     extends Animal
  @key(1234) case class Bird(age: Int)  extends Animal

  test("case class with numeric member keys") {
    roundTrip("""{"1":42,"-2":"foo","300":true}""", Numeric(42, "foo", true))
    roundTrip("""{"1":42,"-2":"foo"}""", Numeric(42, "foo"))                       // default values are not written
    verifyDecoding("""{"300":true,"-2":"foo","1":42}""", Numeric(42, "foo", true)) // out of order
    verifyDecoding("""{"1":42,"-2":"foo"}""", Numeric(42, "foo"))                  // default value
    verifyDecoding("""{"1":42,"x":0,"-2":"foo","2":0}""", Numeric(42, "foo"))      // extra members
  }

  test("case class with mixed member keys") {
    roundTrip("""{"1":1,"!":2,"0x":3,"d":4,"42":5}""", Mixed(1, 2, 3, 4, 5))
    verifyDecoding("""{"42":5,"d":4,"0x":3,"!":2,"1":1}""", Mixed(1, 2, 3, 4, 5)) // out of order
  }

  test("ADT with mixed type ids") {
    val animals = List[Animal](Dog(1), Cat(2), Mouse(3), Fish(4), Yak(5), Bird(6))
    roundTrip(
      """[{"7":{"age":1}},{"!":{"age":2}},{"0x":{"age":3}},{"Fish":{"age":4}},{"-1":{"age":5}},{"1234":{"age":6}}]""",
      animals)
  }

  test("unknown numeric type id") {
    intercept[Borer.Error.InvalidInputData[?]](decode[Animal]("""{"8":{"age":1}}""")).getMessage ==>
    "Expected type id key for subtype of `Animal` but got String (input position 1)"
  }
}
