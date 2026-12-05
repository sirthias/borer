/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.nio.charset.StandardCharsets.UTF_8

class LiteralTypesSpec extends BorerSuite:

  def json[T: Encoder](value: T): String = Json.encode(value).toUtf8String

  def fromJson[T: Decoder](s: String): Either[Borer.Error[Input.Position], T] =
    Json.decode(s.getBytes(UTF_8)).to[T].valueEither

  def jsonError[T: Decoder](s: String): String =
    fromJson[T](s) match
      case Left(e)  => e.getMessage
      case Right(x) => fail(s"Unexpectedly decoded `$x`")

  def cborRoundTrip[T: Encoder: Decoder](value: T): T =
    Cbor.decode(Cbor.encode(value).toByteArray).to[T].value

  def fromCbor[T: Decoder, V: Encoder](value: V): Either[Borer.Error[Input.Position], T] =
    Cbor.decode(Cbor.encode(value).toByteArray).to[T].valueEither

  test("Int literal") {
    json[42](42) ==> "42"
    json[-1](-1) ==> "-1"
    fromJson[42]("42") ==> Right(42)
    fromJson[-1]("-1") ==> Right(-1)
    cborRoundTrip[42](42) ==> 42
  }

  test("Long literal") {
    json[12345678901L](12345678901L) ==> "12345678901"
    json[1L](1L) ==> "1"
    fromJson[12345678901L]("12345678901") ==> Right(12345678901L)
    fromJson[1L]("1") ==> Right(1L)
    cborRoundTrip[12345678901L](12345678901L) ==> 12345678901L
  }

  test("Float literal") {
    json[1.5f](1.5f) ==> "1.5"
    fromJson[1.5f]("1.5") ==> Right(1.5f)
    cborRoundTrip[1.5f](1.5f) ==> 1.5f
  }

  test("Double literal") {
    json[2.25](2.25) ==> "2.25"
    fromJson[2.25]("2.25") ==> Right(2.25)
    fromJson[2.0]("2") ==> Right(2.0)
    cborRoundTrip[2.25](2.25) ==> 2.25
  }

  test("Char literal") {
    json['x']('x') ==> "\"x\""
    fromJson['x']("\"x\"") ==> Right('x')
    fromJson['x']("120") ==> Right('x') // the previous JSON encoding (as an Int)
    cborRoundTrip['x']('x') ==> 'x'
  }

  test("Boolean literal") {
    json[true](true) ==> "true"
    json[false](false) ==> "false"
    fromJson[true]("true") ==> Right(true)
    fromJson[false]("false") ==> Right(false)
    cborRoundTrip[true](true) ==> true
  }

  test("String literal") {
    json["foo"]("foo") ==> "\"foo\""
    json[""]("") ==> "\"\""
    fromJson["foo"]("\"foo\"") ==> Right("foo")
    fromJson[""]("\"\"") ==> Right("")
    cborRoundTrip["foo"]("foo") ==> "foo"
  }

  test("singleton type of a `final val` with literal type") {
    json[LiteralTypesSpec.answer.type](LiteralTypesSpec.answer) ==> "42"
    fromJson[LiteralTypesSpec.answer.type]("42") ==> Right(42)
    jsonError[LiteralTypesSpec.answer.type]("43") ==> "Expected literal 42 but got 43 (input position 0)"
  }

  test("decoding mismatches") {
    jsonError[1]("2") ==> "Expected literal 1 but got 2 (input position 0)"
    jsonError[1L]("2") ==> "Expected literal 1 but got 2 (input position 0)"
    jsonError[1.5f]("2.5") ==> "Expected literal 1.5 but got 2.5 (input position 0)"
    jsonError[2.25]("2.5") ==> "Expected literal 2.25 but got 2.5 (input position 0)"
    jsonError['x']("121") ==> "Expected literal 'x' but got 'y' (input position 0)"
    jsonError[true]("false") ==> "Expected literal true but got false (input position 0)"
    jsonError["foo"]("\"bar\"") ==> "Expected literal \"foo\" but got \"bar\" (input position 0)"
    jsonError[List[1]]("[1, 1, 3]") ==> "Expected literal 1 but got 3 (input position 7)"
  }

  test("decoding values of the wrong base type") {
    // these fail in the decoder of the base type, with its regular error message
    jsonError[1]("\"1\"") ==> "Expected Int but got String (input position 0)"
    jsonError["1"]("1") ==> "Expected String or Text-Bytes but got Int (input position 0)"
    jsonError[1]("1.0") ==> "Expected Int but got Double (input position 0)"
  }

  test("Float and Double equality semantics") {
    // NaN matches NaN
    cborRoundTrip[LiteralTypesSpec.nan.type](LiteralTypesSpec.nan).isNaN ==> true
    fromCbor[LiteralTypesSpec.nan.type, Double](1.5).left.map(_.getMessage) ==> Left(
      "Expected literal NaN but got 1.5 (input position 0)")

    // 0.0 and -0.0 are different literal types and don't match each other
    // (no checking of the error messages here, since Scala.js renders `-0.0` as "0")
    assert(cborRoundTrip[-0.0](-0.0).equals(-0.0))
    assert(cborRoundTrip[0.0f](0.0f).equals(0.0f))
    assert(fromCbor[-0.0, Double](0.0).isLeft)
    assert(fromCbor[0.0, Double](-0.0).isLeft)
    assert(fromCbor[-0.0f, Float](0.0f).isLeft)
  }

  test("union of String and Int literal") {
    json[String | 1](1) ==> "1"
    json[String | 1]("foo") ==> "\"foo\""
    fromJson[String | 1]("1") ==> Right(1)
    fromJson[String | 1]("\"foo\"") ==> Right("foo")
    fromJson[String | 1]("2").left.map(_.getMessage) ==> Left(
      "Could not decode any member type of union: " +
        "[1] Expected String or Text-Bytes but got Int, " +
        "[2] Expected literal 1 but got 2 (input position 0)")
    cborRoundTrip[String | 1](1) ==> 1
  }

  test("union of String literals") {
    type U = "a" | "b" | "c"
    json[U]("a") ==> "\"a\""
    json[U]("c") ==> "\"c\""
    fromJson[U]("\"a\"") ==> Right("a")
    fromJson[U]("\"b\"") ==> Right("b")
    fromJson[U]("\"c\"") ==> Right("c")
    fromJson[U]("\"d\"").left.map(_.getMessage) ==> Left(
      "Could not decode any member type of union: " +
        "[1] Expected literal \"a\" but got \"d\", " +
        "[2] Expected literal \"b\" but got \"d\", " +
        "[3] Expected literal \"c\" but got \"d\" (input position 0)")
    cborRoundTrip[U]("b") ==> "b"
  }

  test("union of Int literals") {
    json[1 | 2](1) ==> "1"
    json[1 | 2](2) ==> "2"
    fromJson[1 | 2]("1") ==> Right(1)
    fromJson[1 | 2]("2") ==> Right(2)
    fromJson[2 | 1]("1") ==> Right(1)
    fromJson[2 | 1]("2") ==> Right(2)
    fromJson[1 | 2]("3").left.map(_.getMessage) ==> Left(
      "Could not decode any member type of union: " +
        "[1] Expected literal 1 but got 3, " +
        "[2] Expected literal 2 but got 3 (input position 0)")
    cborRoundTrip[1 | 2](2) ==> 2
  }

  test("literal types in nested positions") {
    json[Option[1]](Some(1)) ==> "[1]"
    json[Option[1]](None) ==> "[]"
    fromJson[Option[1]]("[1]") ==> Right(Some(1))
    fromJson[Option[1]]("[]") ==> Right(None)
    jsonError[Option[1]]("[2]") ==> "Expected literal 1 but got 2 (input position 1)"

    json[List["a"]](List("a", "a")) ==> """["a","a"]"""
    fromJson[List["a"]]("""["a","a"]""") ==> Right(List("a", "a"))
    jsonError[List["a"]]("""["a","b"]""") ==> "Expected literal \"a\" but got \"b\" (input position 5)"

    json[(1, String)]((1, "x")) ==> """[1,"x"]"""
    fromJson[(1, String)]("""[1,"x"]""") ==> Right((1, "x"))
    jsonError[(1, String)]("""[2,"x"]""") ==> "Expected literal 1 but got 2 (input position 1)"

    cborRoundTrip[(1, String)]((1, "x")) ==> ((1, "x"))
  }

  test("literal types use the given codecs of their base types") {
    locally {
      import Encoder.StringNumbers.given
      json[1](1) ==> "\"1\""
    }
    locally {
      import Decoder.StringNumbers.given
      fromJson[1]("\"1\"") ==> Right(1)
      jsonError[1]("\"2\"") ==> "Expected literal 1 but got 2 (input position 0)"
    }
  }

  test("literal type encoders are the encoders of their base types") {
    assert(Encoder.of[1] eq Encoder.forInt)
    assert(Encoder.of[1L] eq Encoder.forLong)
    assert(Encoder.of["a"] eq Encoder.forString)
  }

  test("non-literal types are unaffected") {
    // these must still resolve to the regular, non-literal instances
    assert(Encoder.of[Int] eq Encoder.forInt)
    assert(Decoder.of[Int] eq Decoder.forInt)
    assert(Encoder.of[Long] eq Encoder.forLong)
    assert(Decoder.of[Long] eq Decoder.forLong)
    assert(Encoder.of[Boolean] eq Encoder.forBoolean)
    assert(Decoder.of[Boolean] eq Decoder.forBoolean)
    assert(Encoder.of[String] eq Encoder.forString)
    assert(Decoder.of[String] eq Decoder.forString)
    assert(Encoder.of[Null] eq Encoder.forNull)
    assert(Decoder.of[Null] eq Decoder.forNull)
  }

  test("non-literal singleton types are not supported") {
    inline def check(inline code: String, tpe: String)(using munit.Location) =
      assert(compileErrors(code).contains(s"No given instance of type $tpe was found"))

    check(
      "Encoder.of[LiteralTypesSpec.variable.type]",
      "io.bullet.borer.Encoder[(io.bullet.borer.LiteralTypesSpec.variable : Int)]")
    check(
      "Decoder.of[LiteralTypesSpec.variable.type]",
      "io.bullet.borer.Decoder[(io.bullet.borer.LiteralTypesSpec.variable : Int)]")
    check(
      "Encoder.of[LiteralTypesSpec.CaseObject.type]",
      "io.bullet.borer.Encoder[io.bullet.borer.LiteralTypesSpec.CaseObject.type]")
    check(
      "Decoder.of[LiteralTypesSpec.CaseObject.type]",
      "io.bullet.borer.Decoder[io.bullet.borer.LiteralTypesSpec.CaseObject.type]")
  }

object LiteralTypesSpec:
  final val answer = 42
  final val nan    = Double.NaN
  val variable     = 42
  case object CaseObject
