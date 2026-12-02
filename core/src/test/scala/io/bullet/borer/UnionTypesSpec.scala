/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.nio.charset.StandardCharsets.UTF_8

class UnionTypesSpec extends BorerSuite:

  final case class Foo(int: Int, string: String)
  final case class Bar(bool: Boolean)

  given Codec[Foo] = Codec.forProduct[Foo]
  given Codec[Bar] = Codec.forProduct[Bar]

  def json[T: Encoder](value: T): String = Json.encode(value).toUtf8String

  def fromJson[T: Decoder](s: String): Either[Borer.Error[Input.Position], T] =
    Json.decode(s.getBytes(UTF_8)).to[T].valueEither

  def cborRoundTrip[T: Encoder: Decoder](value: T): T =
    Cbor.decode(Cbor.encode(value).toByteArray).to[T].value

  test("simple binary union (JSON)") {
    json[Int | String](42) ==> "42"
    json[Int | String]("foo") ==> "\"foo\""

    fromJson[Int | String]("42") ==> Right(42)
    fromJson[Int | String]("\"foo\"") ==> Right("foo")
    fromJson[String | Int]("42") ==> Right(42)
  }

  test("simple binary union (CBOR)") {
    cborRoundTrip[Int | String](42) ==> 42
    cborRoundTrip[Int | String]("foo") ==> "foo"
  }

  test("first matching member type wins") {
    fromJson[Dom.Element | Int]("42") ==> Right(Dom.IntElem(42))
    fromJson[Int | Dom.Element]("42") ==> Right(42)
    fromJson[Int | Long]("12345678901") ==> Right(12345678901L)
  }

  test("union of case classes") {
    json[Foo | Bar](Foo(1, "x")) ==> """[1,"x"]"""
    json[Foo | Bar](Bar(true)) ==> "true" // single-member case classes are encoded unwrapped

    fromJson[Foo | Bar]("""[1,"x"]""") ==> Right(Foo(1, "x"))
    fromJson[Foo | Bar]("true") ==> Right(Bar(true))
  }

  test("union with more than two members") {
    type U = Int | String | Boolean | Foo
    json[U](1) ==> "1"
    json[U]("a") ==> "\"a\""
    json[U](false) ==> "false"
    json[U](Foo(1, "x")) ==> """[1,"x"]"""

    fromJson[U]("1") ==> Right(1)
    fromJson[U]("\"a\"") ==> Right("a")
    fromJson[U]("false") ==> Right(false)
    fromJson[U]("""[1,"x"]""") ==> Right(Foo(1, "x"))

    cborRoundTrip[U](Foo(1, "x")) ==> Foo(1, "x")
  }

  test("union with Null") {
    json[Int | Null](null) ==> "null"
    json[Int | Null](1) ==> "1"
    fromJson[Int | Null]("null") ==> Right(null)
    fromJson[Int | Null]("1") ==> Right(1)
  }

  test("union in nested position") {
    json[List[Int | String]](List(1, "a", 2)) ==> """[1,"a",2]"""
    fromJson[List[Int | String]]("""[1,"a",2]""") ==> Right(List(1, "a", 2))
    fromJson[Map[String, Int | Boolean]]("""{"a":1,"b":true}""") ==> Right(Map("a" -> 1, "b" -> true))
  }

  test("decoding failure") {
    fromJson[Int | Boolean]("[1, 2]").left.map(_.getMessage) ==> Left(
      "Could not decode any member type of union: " +
        "[1] Expected Int but got Start of unbounded Array, " +
        "[2] Expected Bool but got Start of unbounded Array (input position 0)")

    fromJson[List[Int | String | Boolean]]("[1, null]").left.map(_.getMessage) ==> Left(
      "Could not decode any member type of union: " +
        "[1] Expected Int but got Null, " +
        "[2] Expected String or Text-Bytes but got Null, " +
        "[3] Expected Bool but got Null (input position 4)")
  }

  test("non-union types are unaffected") {
    // these must still resolve to the regular, non-union instances
    assert(Encoder.of[Int] eq Encoder.forInt)
    assert(Decoder.of[Int] eq Decoder.forInt)
    assert(Encoder.of[String] eq Encoder.forString)
    assert(Decoder.of[String] eq Decoder.forString)
  }

  test("only one member type needs to be checkable at runtime") {
    json[Int | List[Int]](List(1, 2)) ==> "[1,2]"
    json[List[Int] | Int](List(1, 2)) ==> "[1,2]"
    json[List[Int] | Int](42) ==> "42"
  }

  test("failing implicit searches are regular compile errors") {
    inline def check(inline code: String, tpe: String)(using munit.Location) =
      assert(compileErrors(code).contains(s"No given instance of type $tpe was found"))

    check(
      "Encoder.of[Int | UnionTypesSpec.NoCodec]",
      "io.bullet.borer.Encoder[Int | io.bullet.borer.UnionTypesSpec.NoCodec]")
    check(
      "Decoder.of[Int | UnionTypesSpec.NoCodec]",
      "io.bullet.borer.Decoder[Int | io.bullet.borer.UnionTypesSpec.NoCodec]")
    check("Encoder.of[List[Int] | Option[Int]]", "io.bullet.borer.Encoder[List[Int] | Option[Int]]") // not checkable
    check("Encoder.of[UnionTypesSpec.NoCodec]", "io.bullet.borer.Encoder[io.bullet.borer.UnionTypesSpec.NoCodec]")
    check("Decoder.of[UnionTypesSpec.NoCodec]", "io.bullet.borer.Decoder[io.bullet.borer.UnionTypesSpec.NoCodec]")
  }

object UnionTypesSpec:
  final class NoCodec
