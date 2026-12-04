/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.lang.Double.{doubleToLongBits, longBitsToDouble}
import java.nio.charset.StandardCharsets.UTF_8
import java.lang.Float.{floatToIntBits, intBitsToFloat}

/**
 * Exercises the rendering of floating point values by the [[io.bullet.borer.cbor.CborRenderer]] (Float16, Float and
 * Double, incl. NaN, infinities, -0.0 and subnormals), with and without the floating point compression of the
 * [[Writer]] (`Cbor.EncodingConfig.compressFloatingPointValues`), at the root level as well as after other content.
 */
class CborFloatRenderingSpec extends AbstractCborRenderingSpec:

  val compressed   = Cbor.EncodingConfig.default
  val uncompressed = Cbor.EncodingConfig(compressFloatingPointValues = false)

  /**
   * Reference: the bits of the Float16 that represents the given value exactly (computed arithmetically rather than
   * by bit-twiddling), if there is one. NaNs map to the canonical Float16 NaN (as produced by the renderer, which
   * uses `floatToIntBits` and thereby drops NaN payloads).
   */
  def exactFloat16Bits(f: Float): Option[Int] =
    val sign = if (f < 0 || f == 0 && 1 / f < 0) 0x8000 else 0
    if (f.isNaN) Some(0x7E00)
    else if (f.isInfinite) Some(sign | 0x7C00)
    else if (f == 0) Some(sign)
    else
      val a = math.abs(f.toDouble)
      val e = Math.getExponent(a)
      if (e > 15) None
      else if (e >= -14) // normal Float16: (1 + m / 1024) * 2^e
        val m = (a / Math.scalb(1.0, e) - 1) * 1024
        if (m == m.floor) Some(sign | (e + 15) << 10 | m.toInt) else None
      else // subnormal Float16: k * 2^-24
        val k = Math.scalb(a, 24)
        if (k == k.floor) Some(sign | k.toInt) else None

  def bigEndian(value: Long, byteCount: Int): Array[Byte] =
    (byteCount - 1 to 0 by -1).map(i => (value >>> (8 * i)).toByte).toArray

  def float16(bits: Int): Array[Byte] = 0xF9.toByte +: bigEndian(bits.toLong, 2)
  def float32(f: Float): Array[Byte]  = 0xFA.toByte +: bigEndian(floatToIntBits(f).toLong, 4)
  def float64(d: Double): Array[Byte] = 0xFB.toByte +: bigEndian(doubleToLongBits(d), 8)

  // the `Writer` compresses a Float to a Float16 if it is exactly representable as one, except for the Float16
  // subnormals below 2^-16
  def expectedFloat(f: Float, compress: Boolean): Array[Byte] =
    exactFloat16Bits(f) match
      case Some(bits) if compress && (f.isNaN || f == 0 || math.abs(f) >= Math.scalb(1f, -16)) => float16(bits)
      case _                                                                                   => float32(f)

  def expectedDouble(d: Double, compress: Boolean): Array[Byte] =
    if (compress && (d.isNaN || d.toFloat.toDouble == d)) expectedFloat(d.toFloat, compress) else float64(d)

  // values that are exactly representable as Float16, with their Float16 bits
  val float16Values: Seq[(Float, Int)] =
    val normals =
      for {
        e <- -14 to 15
        m <- Seq(0, 1, 2, 3, 341, 511, 512, 1022, 1023)
      } yield Math.scalb(1f + m / 1024f, e) -> ((e + 15) << 10 | m)
    val subnormals = Seq(1, 2, 3, 255, 256, 511, 512, 1022, 1023).map(k => Math.scalb(k.toFloat, -24) -> k)
    val positives  = (0f -> 0) +: (normals ++ subnormals :+ (Float.PositiveInfinity -> 0x7C00))
    positives ++ positives.map((f, bits) => -f -> (bits | 0x8000)) ++
    Seq(Float.NaN -> 0x7E00, -Float.NaN -> 0x7E00, intBitsToFloat(0x7F800001) -> 0x7E00)

  // values that are NOT exactly representable as Float16
  // (Note: this deliberately excludes the Float subnormals and the Floats with exponents -15 and -16 whose lower 13
  // mantissa bits are zero but that are not exactly representable as Float16 subnormals, since
  // `Util.canBeRepresentedAsFloat16` currently considers them representable, so that the `Writer`'s compression
  // rounds them.)
  val nonFloat16Floats: Seq[Float] =
    val positives = Seq(
      0.1f,
      1.1f,
      1f + Math.scalb(1f, -11),
      Math.scalb(1f, -25),
      Math.scalb(1f, -24) * 1.5f,
      65520f,
      65536f,
      1e10f,
      16777215f,
      Math.PI.toFloat,
      Float.MaxValue,
      Float.MinPositiveValue,
      java.lang.Float.MIN_NORMAL)
    positives ++ positives.map(-_)

  val floats: Seq[Float] = float16Values.map(_._1) ++ nonFloat16Floats

  val doubles: Seq[Double] =
    val positives = Seq(
      0.1,
      1.1,
      1.0 + Math.ulp(1.0),
      Math.PI,
      1e300,
      Math.scalb(1.0, 128),
      Math.scalb(1.0, -150),
      Double.MaxValue,
      Double.MinPositiveValue,
      java.lang.Double.MIN_NORMAL)
    floats.map(_.toDouble) ++ positives ++ positives.map(-_) ++
    Seq(Double.NaN, longBitsToDouble(0x7FF0000000000001L), longBitsToDouble(0xFFF8000000000001L))

  test("reference Float16 bits") {
    // a few hand-written examples, for making sure that the reference is correct
    exactFloat16Bits(1f) ==> Some(0x3C00)
    exactFloat16Bits(-2f) ==> Some(0xC000)
    exactFloat16Bits(0.5f) ==> Some(0x3800)
    exactFloat16Bits(65504f) ==> Some(0x7BFF)
    exactFloat16Bits(Math.scalb(1f, -14)) ==> Some(0x0400)
    exactFloat16Bits(Math.scalb(1f, -24)) ==> Some(0x0001)
    exactFloat16Bits(Math.scalb(1023f, -24)) ==> Some(0x03FF)
    exactFloat16Bits(0.333251953125f) ==> Some(0x3555)
    exactFloat16Bits(-0f) ==> Some(0x8000)
    exactFloat16Bits(Float.NegativeInfinity) ==> Some(0xFC00)
    exactFloat16Bits(65520f) ==> None
    exactFloat16Bits(1f + Math.scalb(1f, -11)) ==> None
    exactFloat16Bits(Math.scalb(1f, -25)) ==> None
    for ((f, bits) <- float16Values) exactFloat16Bits(f) ==> Some(bits)
    for (f <- nonFloat16Floats) exactFloat16Bits(f) ==> None
    hex(float32(1.5f)) ==> "FA3FC00000"
    hex(float64(1.1)) ==> "FB3FF199999999999A"
  }

  test("Float16") {
    for {
      config    <- Seq(compressed, uncompressed)
      (f, bits) <- float16Values
    } {
      encode(Writer.Script(_.writeFloat16(f)), config) ==> float16(bits)
      encode(Float16(f), config) ==> float16(bits)
    }
    // values that are too large or too small for a Float16
    encode(Writer.Script(_.writeFloat16(1e6f))) ==> float16(0x7C00)
    encode(Writer.Script(_.writeFloat16(-65536f))) ==> float16(0xFC00)
    encode(Writer.Script(_.writeFloat16(1e-10f))) ==> float16(0x0000)
    encode(Writer.Script(_.writeFloat16(-1e-10f))) ==> float16(0x8000)
  }

  test("Float") {
    for {
      (config, compress) <- Seq(compressed -> true, uncompressed -> false)
      f                  <- floats
    } {
      val expected = expectedFloat(f, compress)
      encode(f, config) ==> expected
      encode(Writer.Script(_.writeFloat(f)), config) ==> expected
    }
    hex(encode(1.5f)) ==> "F93E00"
    hex(encode(Math.scalb(1f, -16))) ==> "F90100"
    hex(encode(Math.scalb(255f, -24))) ==> "FA377F0000" // a Float16 subnormal below 2^-16 isn't compressed
    hex(encode(1.5f, uncompressed)) ==> "FA3FC00000"
    hex(encode(0.1f)) ==> "FA3DCCCCCD"
  }

  test("Double") {
    for {
      (config, compress) <- Seq(compressed -> true, uncompressed -> false)
      d                  <- doubles
    } {
      val expected = expectedDouble(d, compress)
      encode(d, config) ==> expected
      encode(Writer.Script(_.writeDouble(d)), config) ==> expected
    }
    hex(encode(-0.0)) ==> "F98000"
    hex(encode(-0.0, uncompressed)) ==> "FB8000000000000000"
    hex(encode(Double.NaN)) ==> "F97E00"
    hex(encode(longBitsToDouble(0x7FF0000000000001L), uncompressed)) ==> "FB7FF8000000000000"
    hex(encode(1.1)) ==> "FB3FF199999999999A"
    hex(encode(Double.PositiveInfinity, uncompressed)) ==> "FB7FF0000000000000"
  }

  test("Floating point values after other content") {
    for {
      (config, compress) <- Seq(compressed -> true, uncompressed -> false)
      len                <- Seq(0, 1, 23, 24, 255, 256)
      (f, d)             <- floats.zip(doubles.reverse)
    } {
      val s      = "x" * len
      val str    = head(3, len) ++ s.getBytes(UTF_8)
      val script = Writer.Script(
        _.writeArrayStart().writeString(s).writeFloat(f).writeDouble(d).writeInt(len).writeFloat16(0.5f).writeBreak())
      encode(script, config) ==> Array(0x9F.toByte) ++ str ++ expectedFloat(f, compress) ++
      expectedDouble(d, compress) ++ integer(len) ++ float16(0x3800) :+ 0xFF.toByte
      encode(Writer.Script(_.writeMapHeader(2).writeDouble(d).writeString(s).writeString(s).writeFloat(f)), config) ==>
      head(5, 2) ++ expectedDouble(d, compress) ++ str ++ str ++ expectedFloat(f, compress)
    }
  }
