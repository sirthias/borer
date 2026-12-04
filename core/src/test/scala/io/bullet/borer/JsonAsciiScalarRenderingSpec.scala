/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer

import io.bullet.borer.internal.Util

import scala.collection.immutable.ListMap

/**
 * Exercises the bulk rendering of ASCII scalars (`null`, booleans, floating point values and number strings) and of
 * the pretty printing indentation by the [[io.bullet.borer.json.JsonRenderer]], as well as
 * `Output.writeStringAsAsciiBytes`, with lengths straddling the renderer's scratch buffer and the outputs' chunks.
 */
class JsonAsciiScalarRenderingSpec extends AbstractJsonRenderingSpec:

  val numberStringLengths = (1 to 20) ++ (240 to 270) ++ (500 to 520) ++ (1020 to 1030)

  // number strings with digits varying by position, so that misplaced chunks are detected
  val numberStrings: Seq[String] =
    numberStringLengths.map(len => "-" + (1 until len).map(i => ('0' + i % 10).toChar).mkString)

  def verify(values: Seq[(Writer => Writer, String)]): Unit =
    for (Seq((a, x), (b, y)) <- (values :+ values.head).sliding(2))
      encode(Writer.Script(a)) ==> x
      encode(Writer.Script(w => b(a(w.writeArrayStart())).writeBreak())) ==> s"[$x,$y]"
      encode(Writer.Script(w => b(a(w.writeMapStart().writeString("k")).writeString("l")).writeBreak())) ==>
      s"""{"k":$x,"l":$y}"""
      // the preceding string fills up the scratch buffer completely
      encode(Writer.Script(w => b(a(w.writeArrayStart().writeString("a" * 254))).writeBreak())) ==>
      s"""["${"a" * 254}",$x,$y]"""
      encode(Writer.Script(w => b(a(w.writeArrayStart())).writeBreak()), indent = 2) ==> s"[\n  $x,\n  $y\n]"
      encode(
        Writer.Script(w => b(w.writeMapStart().writeString("k")).writeBreak()),
        indent = 2) ==> s"{\n  \"k\": $y\n}"

  def verifyMapKeys(values: Seq[(Writer => Writer, String)]): Unit =
    for (Seq((a, x), (b, y)) <- (values :+ values.head).sliding(2))
      encode(Writer.Script(w => a(b(b(a(w.writeMapStart())))).writeBreak())) ==> s"""{"$x":$y,"$y":$x}"""
      encode(Writer.Script(w => b(a(w.writeMapStart())).writeBreak()), indent = 2) ==> s"{\n  \"$x\": $y\n}"

  test("Number strings") {
    val values = numberStrings.map(s => ((w: Writer) => w.writeNumberString(s)) -> s)
    verify(values)
    verifyMapKeys(values)
  }

  test("Floating point values") {
    val doubles =
      Seq(0.0, -0.0, 1.0, -1.5, 0.1, 1e10, 1.2345678901234567e-300, Double.MaxValue, Double.MinPositiveValue)
    val floats = Seq(0.0f, -0.0f, 1.0f, -1.5f, 0.1f, 1e10f, Float.MaxValue, Float.MinPositiveValue)
    val values =
      doubles.map(d => ((w: Writer) => w.writeDouble(d)) -> Util.doubleToString(d)) ++
        floats.map(f => ((w: Writer) => w.writeFloat(f)) -> Util.floatToString(f))
    verify(values)
    verifyMapKeys(values)
  }

  test("Null and booleans") {
    val booleans = Seq(true, false).map(b => ((w: Writer) => w.writeBoolean(b)) -> b.toString)
    verify((((w: Writer) => w.writeNull()) -> "null") +: booleans)
    verifyMapKeys(booleans)
    encode(ListMap(true -> List(false, true), false -> List(true, false))) ==>
    """{"true":[false,true],"false":[true,false]}"""
  }

  test("Deeply nested pretty printing") {
    def nested(depth: Int): Writer.Script =
      Writer.Script { w =>
        for (_ <- 1 to depth) w.writeArrayStart().writeNull().writeMapStart().writeString("k")
        w.writeInt(42)
        for (_ <- 1 to depth) w.writeBreak().writeBreak()
        w
      }
    def expected(depth: Int, indent: Int): String =
      def spaces(level: Int) = " " * (level * indent)
      val sb                 = new java.lang.StringBuilder
      for (level <- 0 until depth)
        sb.append("[\n").append(spaces(2 * level + 1)).append("null,\n").append(spaces(2 * level + 1))
        sb.append("{\n").append(spaces(2 * level + 2)).append("\"k\": ")
      sb.append("42")
      for (level <- (0 until depth).reverse)
        sb.append('\n').append(spaces(2 * level + 1)).append("}\n").append(spaces(2 * level)).append(']')
      sb.toString

    for {
      indent <- Seq(1, 2, 3, 4, 63, 64, 65, 127, 128, 129, 130, 300)
      depth  <- Seq(1, 2, 16) if depth * indent <= 4000
    } encode(nested(depth), indent) ==> expected(depth, indent)
  }

  test("Output.writeStringAsAsciiBytes") {
    val lengths = (0 to 40) ++ (250 to 260) ++ (510 to 515)
    // chars beyond the ASCII range are written as their lower 8 bits
    def string(len: Int) =
      (0 until len).map(i => if (i % 7 == 6) (0x1F00 + i % 256).toChar else ('a' + i % 26).toChar).mkString

    def verify(newOutput: () => Output, result: Output => Array[Byte]): Unit =
      for (len <- lengths)
        val s   = string(len)
        val out = newOutput().writeByte(-1).writeStringAsAsciiBytes(s).writeByte(-2).writeStringAsAsciiBytes("xyz")
        result(out) ==> ((-1).toByte +: s.map(_.toByte).toArray) ++ Array[Byte](-2, 'x', 'y', 'z')

    verify(
      () => new Output.ToByteArray(bufferSize = 8, allowBufferCaching = false),
      _.result().asInstanceOf[Array[Byte]])
    verify(
      () => new Output.ToByteBuffer(bufferSize = 8, allowBufferCaching = false),
      out => ByteAccess.ForByteBuffer.toByteArray(out.result().asInstanceOf[ByteBuffer]))
    verify(
      () => new Output.ToOutputStream(new ByteArrayOutputStream()),
      _.result().asInstanceOf[ByteArrayOutputStream].toByteArray)
    verify(() => new ImmutableOutput(Vector.empty), _.result().asInstanceOf[Array[Byte]])
  }
