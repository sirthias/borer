/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.io.{ByteArrayOutputStream, OutputStream}
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8

import io.bullet.borer.json.JsonRenderer

import scala.collection.immutable.ListMap

/**
 * Exercises the bulk string rendering of the [[JsonRenderer]] (and the bulk `writeBytes` of the [[Output]]s it
 * relies on) with strings whose lengths and special characters straddle the renderer's scratch buffer and the
 * outputs' chunk boundaries.
 */
class JsonStringRenderingSpec extends BorerSuite:

  // chars (or surrogate pairs) requiring all the different kinds of treatment by the renderer
  val specials: Seq[String] =
    "\"\\\b\f\n\r\t\u0000\u001f\u007f\u00fc\u07ff\u0800\u6c34\uffff".map(_.toString) ++
      Seq("\ud800\udc00", "\ud83d\ude00", "\udbff\udfff") // surrogate pairs

  val prefixLengths = (0 to 12) ++ (240 to 270) ++ (500 to 520)

  val testStrings: Seq[String] =
    val singleSpecial =
      for {
        prefixLen <- prefixLengths
        special   <- specials
      } yield ("x" * prefixLen) + special + "yz"
    val repeated         = (specials :+ "a").map(_ * 300)
    val mixed            = Seq(specials.mkString * 40, specials.mkString("abc", "de", "f") * 30)
    val pureAsciiLengths = ((0 to 20) ++ (250 to 260) ++ (505 to 515) ++ (1020 to 1030)).map("a" * _)
    singleSpecial ++ repeated ++ mixed ++ pureAsciiLengths

  // reference implementation of the expected JSON string rendering
  def jsonString(s: String): String =
    val sb = new java.lang.StringBuilder("\"")
    s.foreach {
      case '"'           => sb.append("\\\"")
      case '\\'          => sb.append("\\\\")
      case '\b'          => sb.append("\\b")
      case '\f'          => sb.append("\\f")
      case '\n'          => sb.append("\\n")
      case '\r'          => sb.append("\\r")
      case '\t'          => sb.append("\\t")
      case c if c < 0x20 => sb.append("\\u00").append(lowerHex(c >> 4)).append(lowerHex(c & 0xF))
      case c             => sb.append(c)
    }
    sb.append('"').toString

  def lowerHex(i: Int): Char = "0123456789abcdef".charAt(i)

  final class ImmutableOutput(val bytes: Vector[Byte]) extends Output:
    type Self   = ImmutableOutput
    type Result = Array[Byte]

    def writeByte(byte: Byte)                          = new ImmutableOutput(bytes :+ byte)
    def writeBytes(a: Byte, b: Byte)                   = writeByte(a).writeByte(b)
    def writeBytes(a: Byte, b: Byte, c: Byte)          = writeByte(a).writeByte(b).writeByte(c)
    def writeBytes(a: Byte, b: Byte, c: Byte, d: Byte) = writeByte(a).writeByte(b).writeByte(c).writeByte(d)

    def writeBytes[Bytes](value: Bytes)(using ba: ByteAccess[Bytes]) =
      new ImmutableOutput(bytes ++ ba.toByteArray(value))

    def result() = bytes.toArray

    override def toString = s"ImmutableOutput index ${bytes.size}"

  object ImmutableOutputProvider extends Output.ToTypeProvider[Array[Byte]]:
    type Out = ImmutableOutput
    def apply(bufferSize: Int, allowBufferCaching: Boolean) = new ImmutableOutput(Vector.empty)

  // encodes the given value to all outputs (incl. small buffer sizes) and verifies that they all produce the same bytes
  def encode[T: Encoder](value: T, indent: Int = 0): String =
    val config   = Json.EncodingConfig(indent = indent)
    val config8  = Json.EncodingConfig(indent = indent, bufferSize = 8)
    val expected = Json.encode(value).withConfig(config).toByteArray
    Json.encode(value).withConfig(config8).toByteArray ==> expected
    ByteAccess.ForByteBuffer.toByteArray(Json.encode(value).withConfig(config8).toByteBuffer) ==> expected
    val baos = new ByteArrayOutputStream()
    Json.encode(value).withConfig(config).to[OutputStream](baos).result
    baos.toByteArray ==> expected
    Json.encode(value).withConfig(config).to[Array[Byte]](using ImmutableOutputProvider).result ==> expected
    new String(expected, UTF_8)

  def encodeChars(chars: Array[Char]): String = encode(Writer.Script(_.writeChars(chars)))

  test("Strings at root level") {
    for (s <- testStrings)
      val expected = jsonString(s)
      encode(s) ==> expected
      encodeChars(s.toCharArray) ==> expected
  }

  test("Strings as array elements, map keys and map values") {
    for (Seq(a, b) <- testStrings.sliding(2))
      encode(List(a, b)) ==> s"[${jsonString(a)},${jsonString(b)}]"
      encode(ListMap(a -> b, b -> a)) ==> s"{${jsonString(a)}:${jsonString(b)},${jsonString(b)}:${jsonString(a)}}"
      encode(Writer.Script(_.writeMapStart().writeChars(a.toCharArray).writeChars(b.toCharArray).writeBreak())) ==>
      s"{${jsonString(a)}:${jsonString(b)}}"
  }

  test("Strings with pretty rendering") {
    for (Seq(a, b) <- testStrings.sliding(2).take(200))
      encode(List(a, b), indent = 2) ==> s"[\n  ${jsonString(a)},\n  ${jsonString(b)}\n]"
      encode(ListMap(a -> List(b)), indent = 2) ==> s"{\n  ${jsonString(a)}: [\n    ${jsonString(b)}\n  ]\n}"
  }

  test("Chars beyond the given length are ignored") {
    val buffer = (("x" * 300) + "\ud800\udc00" + "\u0001\"").toCharArray
    for (length <- 0 until buffer.length if !Character.isHighSurrogate(buffer(math.max(length - 1, 0))))
      val out      = new Output.ToByteArray(bufferSize = 8, allowBufferCaching = false)
      val renderer = JsonRenderer(out, Json.EncodingConfig.default)
      renderer.onChars(buffer, length, Receiver.Pos.Root)
      new String(renderer.out.asInstanceOf[Output.ToByteArray].result(), UTF_8) ==>
      jsonString(new String(buffer, 0, length))
  }

  test("Invalid surrogate pairs") {
    def fail[T: Encoder](value: T) = intercept[Borer.Error.ValidationFailure[?]](Json.encode(value).toByteArray)

    for (prefixLen <- prefixLengths)
      val prefix = "x" * prefixLen
      val lone   = prefix + "\udc00" + "abc"
      fail(lone).getMessage ==>
      s"Invalid UTF-16 surrogate pair at string index $prefixLen (Output.ToByteArray index ${prefixLen + 1})"
      fail(Writer.Script(_.writeChars(lone.toCharArray))).getMessage ==>
      s"Invalid UTF-16 surrogate pair at string index $prefixLen (Output.ToByteArray index ${prefixLen + 1})"
      fail(List("ab", lone)).getMessage ==>
      s"Invalid UTF-16 surrogate pair at string index $prefixLen (Output.ToByteArray index ${prefixLen + 7})"

      val truncated = prefix + "\ud800"
      fail(truncated).getMessage ==>
      s"Truncated UTF-16 surrogate pair at end of string (Output.ToByteArray index ${prefixLen + 1})"
      fail(Writer.Script(_.writeChars(truncated.toCharArray))).getMessage ==>
      s"Truncated UTF-16 surrogate pair at end of string (Output.ToByteArray index ${prefixLen + 1})"
  }

  test("Output.writeBytes(Array[Byte], Int, Int)") {
    val bytes = Array.tabulate[Byte](40)(_.toByte)

    def verify(newOutput: () => Output, result: Output => Array[Byte]): Unit =
      for {
        offset <- 0 to 5
        length <- 0 to 20
      } {
        val out = newOutput().writeByte(-1).writeBytes(bytes, offset, length).writeByte(-2).writeBytes(bytes, 0, 9)
        result(out) ==> ((-1).toByte +: bytes.slice(offset, offset + length)) ++ ((-2).toByte +: bytes.take(9))
      }

    verify(
      () => new Output.ToByteArray(bufferSize = 8, allowBufferCaching = false),
      _.result().asInstanceOf[Array[Byte]])
    verify(
      () => new Output.ToByteBuffer(bufferSize = 8, allowBufferCaching = false),
      out => ByteAccess.ForByteBuffer.toByteArray(out.result().asInstanceOf[ByteBuffer]))
    verify(
      () => new Output.ToOutputStream(new ByteArrayOutputStream()),
      _.result().asInstanceOf[ByteArrayOutputStream].toByteArray)
    verify(() => new ImmutableOutput(Vector.empty), _.result().asInstanceOf[Array[Byte]]) // default implementation

    intercept[IndexOutOfBoundsException] {
      new Output.ToByteArray(bufferSize = 8, allowBufferCaching = false).writeBytes(bytes, 35, 10)
    }
    intercept[IndexOutOfBoundsException] {
      new Output.ToByteBuffer(bufferSize = 8, allowBufferCaching = false).writeBytes(bytes, 35, 10)
    }
  }
