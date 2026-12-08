/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import scala.collection.immutable.ListMap

/**
 * Exercises the integer rendering of the [[io.bullet.borer.json.JsonRenderer]] (Ints, Longs and OverLongs) with
 * values around all digit count, Int and Long boundaries, in all positions (incl. map keys) and with pretty printing.
 */
class JsonIntegerRenderingSpec extends AbstractJsonRenderingSpec:

  val powersOfTen: Seq[Long] = (0 to 18).map(BigInt(10).pow(_).toLong)

  val longs: Seq[Long] =
    val positives =
      powersOfTen.flatMap(p => Seq(p - 1, p, p + 1)) ++
        Seq[Long](2, 9, 11, 42, 98, 99, 100, 101, 65535, 65536, 0xFFFFFFFFL, 0x100000000L, 0x100000001L) ++
        Seq(Int.MaxValue.toLong, Int.MaxValue.toLong + 1, Long.MaxValue / 10, Long.MaxValue - 1, Long.MaxValue)
    val random  = new scala.util.Random(42)
    val randoms = (1 to 63).flatMap(bits => Seq.fill(5)(random.nextLong() >>> (64 - bits)))
    val all     = (positives ++ randoms).distinct
    (all ++ all.map(-_) ++ Seq(Int.MinValue.toLong, Int.MinValue.toLong - 1, Long.MinValue)).distinct

  val ints: Seq[Int] = longs.filter(l => l.toInt == l).map(_.toInt)

  // integers from the OverLong ranges [-2^64, -2^63 - 1] and [2^63, 2^64 - 1]
  val overLongs: Seq[BigInt] =
    val twoPow63  = BigInt(2).pow(63)
    val twoPow64  = BigInt(2).pow(64)
    val tenPow19  = BigInt(10).pow(19)
    val random    = new scala.util.Random(42)
    val positives =
      Seq(twoPow63, twoPow63 + 1, tenPow19 - 1, tenPow19, tenPow19 + 1, twoPow64 - 2, twoPow64 - 1) ++
        Seq.fill(20)(twoPow63 + BigInt(63, random))
    positives ++ positives.map(-_ - 1) ++ Seq(-tenPow19, -twoPow64 + 1, -twoPow64)

  def verify[T: Encoder](values: Seq[T], render: T => String): Unit =
    for (Seq(a, b) <- (values :+ values.head).sliding(2))
      val (x, y) = (render(a), render(b))
      encode(a) ==> x
      encode(List(a, b)) ==> s"[$x,$y]"
      encode(ListMap(a -> b, b -> a)) ==> s"""{"$x":$y,"$y":$x}"""
      encode(ListMap("k" -> a, "l" -> b)) ==> s"""{"k":$x,"l":$y}"""
      encode(List(a, b), indent = 2) ==> s"[\n  $x,\n  $y\n]"
      encode(ListMap(a -> List(b), b -> List(a)), indent = 2) ==>
      s"""{\n  "$x": [\n    $y\n  ],\n  "$y": [\n    $x\n  ]\n}"""

  test("Ints") {
    verify[Int](ints, _.toString)
    for (i <- ints)
      val s = i.toString
      encode(Writer.Script(_.writeArrayStart().writeString("a").writeInt(i).writeLong(i).writeBreak())) ==>
      s"""["a",$s,$s]"""
  }

  test("Longs") {
    verify[Long](longs, _.toString)
  }

  test("OverLongs") {
    for (x <- overLongs) x.bitLength ==> 64 // make sure we are really testing OverLongs
    verify[BigInt](overLongs, _.toString)
    encode(Writer.Script(_.writeOverLong(negative = false, -1))) ==> "18446744073709551615"
    encode(Writer.Script(_.writeOverLong(negative = true, -1))) ==> "-18446744073709551616"
    encode(Writer.Script(_.writeOverLong(negative = true, Long.MinValue))) ==> "-9223372036854775809"
  }

  test("Integers after long strings") {
    for {
      len   <- Seq(0, 1, 100, 250, 255, 256, 257, 300)
      value <- Seq(0L, -1L, Int.MinValue.toLong, Long.MinValue, Long.MaxValue)
    } {
      val s      = "x" * len
      val script = Writer.Script(
        _.writeArrayStart().writeString(s).writeLong(value).writeString(s).writeInt(value.toInt).writeBreak())
      encode(script) ==> s"""["$s",$value,"$s",${value.toInt}]"""
      encode(ListMap(value -> s, value + 1 -> s)) ==> s"""{"$value":"$s","${value + 1}":"$s"}"""
    }
  }
