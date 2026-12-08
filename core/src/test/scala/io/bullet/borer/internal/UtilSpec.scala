/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.internal

import io.bullet.borer.Float16
import io.bullet.borer.BorerSuite

class UtilSpec extends BorerSuite:

  test("canBeRepresentedAsFloat16") {
    val floats = Seq(
      Float.NaN,
      Float.NegativeInfinity,
      Float.PositiveInfinity,
      Float.MinPositiveValue,
      Float.MinValue,
      Float.MaxValue,
      0.0f,
      -0.0f,
      1.0f,
      -1.0f,
      1.6f,
      -1.6f,
      10.0f,
      -10.0f,
      100.0f,
      -100.0f,
      1000.0f,
      -1000.0f,
      10000.0f,
      -10000.0f,
      100000.0f,
      -100000.0f,
      1000000.0f,
      -1000000.0f
    )

    val (yes, no) = floats.partition(Util.canBeRepresentedAsFloat16)

    def roundTrips(f: Float) =
      val roundTripped = Float16.shortToFloat(Float16.floatToShort(f))
      f == roundTripped || f.isNaN && roundTripped.isNaN

    yes.forall(roundTrips) ==> true
    !no.exists(roundTrips) ==> true
  }

  //////////////////////////////// renderLongDigits ////////////////////////////////

  private val Sentinel = 'x'.toByte

  // Renders `value` into a sentinel-filled buffer ending at `endIx` and verifies that
  // - the returned start index is `endIx` minus the number of decimal digits of `value` (interpreted as unsigned),
  // - `buf(start until endIx)` holds exactly these digits,
  // - no byte outside of the 1/8/16/24 byte window before `endIx` was touched.
  private def verifyRenderLongDigits(value: Long, endIx: Int)(using munit.Location): Unit =
    val expected = java.lang.Long.toUnsignedString(value)
    val window   =
      if (java.lang.Long.compareUnsigned(value, 10L) < 0) 1
      else if (java.lang.Long.compareUnsigned(value, 100000000L) < 0) 8
      else if (java.lang.Long.compareUnsigned(value, 10000000000000000L) < 0) 16
      else 24
    val buf   = Array.fill[Byte](endIx + 8)(Sentinel)
    val start = Util.renderLongDigits(value, buf, endIx)
    val clue  = s"value $expected with endIx $endIx"
    assertEquals(start, endIx - expected.length, clue)
    assertEquals(new String(buf, start, endIx - start, "ASCII"), expected, clue)
    assert((0 until endIx - window).forall(buf(_) == Sentinel), s"$clue: bytes before window overwritten")
    assert((endIx until buf.length).forall(buf(_) == Sentinel), s"$clue: bytes after `endIx` overwritten")

  private def verifyAll(values: Long*)(using munit.Location): Unit =
    for {
      endIx <- Seq(24, 27)
      value <- values
    } verifyRenderLongDigits(value, endIx)

  private def u(s: String): Long = java.lang.Long.parseUnsignedLong(s)

  // 10^0 to 10^19 (computed with wrap-around, so 10^19 is the correct *unsigned* value)
  private val powersOfTen = Iterator.iterate(1L)(_ * 10).take(20).toSeq

  test("renderLongDigits: zero") {
    verifyAll(0L)
  }

  test("renderLongDigits: single-digit fast path and its boundary") {
    verifyAll((0L to 10L)*)
  }

  test("renderLongDigits: all digit counts from 1 to 20 (lower and upper bounds)") {
    verifyAll(powersOfTen*)                 // smallest value with k digits
    verifyAll(powersOfTen.tail.map(_ - 1)*) // largest value with k digits
    verifyAll(-1L)                          // 2^64 - 1, the largest value with 20 digits
  }

  test("renderLongDigits: every digit in every SWAR lane, chunk order") {
    // d * 11111111 puts digit d into all 8 lanes of a chunk (digit 0 is covered by the tests below)
    verifyAll((1 to 9).map(_ * 11111111L)*)
    // distinct digits in every chunk, so that swapped or misplaced chunks are detected
    verifyAll(1234567890123456L, u("12345678901234567890"))
  }

  test("renderLongDigits: zero digits inside a chunk and all-zero chunks") {
    verifyAll(
      10203L,                   // inner zeros, single chunk
      100000000L,               // bottom chunk all zeros
      100000001L,               // bottom chunk with leading zeros
      1000000010000000L,        // both chunks with zeros
      10000000000000001L,       // middle chunk all zeros
      100000000000000000L,      // middle and bottom chunks all zeros
      u("10000000000000000000") // 10^19, all zeros below the leading digit, >= 2^63
    )
  }

  test("renderLongDigits: values >= 2^63 are interpreted as unsigned") {
    verifyAll(Long.MaxValue, Long.MinValue, u("18446744073709551614"))
  }
