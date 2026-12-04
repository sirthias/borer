/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.nio.charset.StandardCharsets.UTF_8

import io.bullet.borer.Receiver.Pos

import scala.collection.immutable.ListMap

/**
 * Exercises the string rendering of the [[io.bullet.borer.cbor.CborRenderer]] (`String`s and `Array[Char]`s) with
 * ASCII, 2-, 3- and 4-byte UTF-8 characters and strings whose lengths and special characters straddle the CBOR head
 * size boundaries (and the boundaries of buffers that UTF-8 encodings may be assembled in), at the root level as well
 * as after other content. Also documents the current treatment of unpaired surrogates.
 */
class CborStringRenderingSpec extends AbstractCborRenderingSpec:

  // chars (or surrogate pairs) of all UTF-8 encoding lengths
  val specials: Seq[String] =
    "a\u0000\u007f\u0080\u00fc\u07ff\u0800\u6c34\ue000\uffff".map(_.toString) ++
      Seq("\ud800\udc00", "\ud83d\ude00", "\udbff\udfff") // surrogate pairs

  val lengths: Seq[Int] = Seq(0, 1, 23, 24, 84, 85, 86, 255, 256, 257, 65535, 65536)

  // for keeping the test run time in check, the long strings only use one special of each UTF-8 encoding length
  def specialsFor(len: Int): Seq[String] =
    if (len < 1000) specials else Seq("a", "\u00fc", "\u6c34", "\ud83d\ude00")

  val testStrings: Seq[String] =
    val pureAscii = lengths.map("a" * _)
    val repeated  = for {
      len     <- lengths
      special <- specialsFor(len)
    } yield special * len
    val prefixLengths = lengths.flatMap(len => (len - 4).max(0) to len).distinct
    val singleSpecial =
      for {
        prefixLen <- prefixLengths
        special   <- specialsFor(prefixLen)
      } yield ("x" * prefixLen) + special + "yz"
    val mixed = Seq(specials.mkString * 300, specials.mkString("abc", "de", "f") * 3000)
    (pureAscii ++ repeated ++ singleSpecial ++ mixed).distinct

  // reference implementation of the expected CBOR text string encoding
  def textString(s: String): Array[Byte] =
    val utf8 = s.getBytes(UTF_8)
    head(3, utf8.length) ++ utf8

  def encodeChars(chars: Array[Char]): Array[Byte] = encode(Writer.Script(_.writeChars(chars)))

  test("Strings at root level") {
    for (s <- testStrings)
      val expected = textString(s)
      encode(s) ==> expected
      encodeChars(s.toCharArray) ==> expected
      // char buffers that are longer than the actual string
      render(_.onChars((s + "garbage\u00fc").toCharArray, s.length, Pos.Root)) ==> expected
  }

  // the long strings are only combined with short ones and only verified with a subset of the checks below,
  // to keep the test run time in check (esp. on Scala Native)
  val (shortStrings, longStrings) = testStrings.partition(_.length <= 1000)

  def verifyAfterOtherContent(a: String, b: String, allChecks: Boolean): Unit =
    val (x, y) = (textString(a), textString(b))
    encode(Vector(a, b)) ==> head(4, 2) ++ x ++ y
    encode(Writer.Script(_.writeMapStart().writeChars(a.toCharArray).writeChars(b.toCharArray).writeBreak())) ==>
    Array(0xBF.toByte) ++ x ++ y :+ 0xFF.toByte
    if (allChecks)
      encode(ListMap(a -> b, b -> a)) ==> head(5, 2) ++ x ++ y ++ y ++ x
      encode(Writer.Script(_.writeArrayHeader(3).writeInt(a.length).writeString(a).writeChars(b.toCharArray))) ==>
      head(4, 3) ++ integer(a.length) ++ x ++ y
      encode(Writer.Script(_.writeTextStart().writeString(a).writeChars(b.toCharArray).writeBreak())) ==>
      Array(0x7F.toByte) ++ x ++ y :+ 0xFF.toByte

  test("Short strings as array elements, map keys and map values") {
    for (Seq(a, b) <- shortStrings.sliding(2)) verifyAfterOtherContent(a, b, allChecks = true)
  }

  test("Long strings as array elements, map keys and map values") {
    for ((a, b) <- longStrings.zip(shortStrings)) verifyAfterOtherContent(a, b, allChecks = false)
  }

  test("Unpaired surrogates in Strings") {
    // `String.getBytes(UTF_8)` replaces each unpaired surrogate with a '?'
    hex(encode("\ud800")) ==> "613F"
    hex(encode("\udc00")) ==> "613F"
    hex(encode("a\ud800b")) ==> "63613F62"
    hex(encode("a\udc00b")) ==> "63613F62"
    hex(encode("\ud800\ud800")) ==> "623F3F"
    hex(encode("\udc00\ud800")) ==> "623F3F"
    hex(encode("\ud83d\ude00\ude00")) ==> "65F09F98803F"
    encode(("x" * 23) + "\ud83d") ==> head(3, 24) ++ ("x" * 23 + "?").getBytes(UTF_8)
    encode(("x" * 255) + "\udc00" + "\u00fc") ==> head(3, 258) ++ ("x" * 255 + "?\u00fc").getBytes(UTF_8)
  }

  test("Unpaired surrogates in char arrays") {
    def failure(s: String): String =
      intercept[Borer.Error.General[?]](
        Cbor.encode(Writer.Script(_.writeChars(s.toCharArray))).toByteArray).getCause.getMessage

    // unpaired low surrogates and high surrogates at the very end are rejected by `Utf8.encode`
    failure("\udc00") ==> "Invalid surrogate pair at index 0"
    failure("ab\udc00c") ==> "Invalid surrogate pair at index 2"
    failure("\ud83d\ude00\ude00") ==> "Invalid surrogate pair at index 2"
    failure("\ud800") ==> "Truncated UTF-16 surrogate pair at end of char array"
    failure(("x" * 300) + "\ud800") ==> "Truncated UTF-16 surrogate pair at end of char array"

    // a high surrogate followed by anything other than a low surrogate is combined with the following char into a
    // (bogus) 4-byte sequence, i.e. `Character.toCodePoint(high, next)` is UTF-8 encoded as if it were a supplementary
    // code point. Since `Character.toCodePoint` doesn't validate its arguments the result is platform-dependent
    // (e.g. `F08291A1` for "\ud800a" on the JVM, but `F09081A1` on Scala.js).
    def bogus(high: Char, next: Char): String =
      val cp = Character.toCodePoint(high, next)
      hex(
        Array(0xF0 | (cp >> 18), 0x80 | ((cp >> 12) & 0x3F), 0x80 | ((cp >> 6) & 0x3F), 0x80 | (cp & 0x3F))
          .map(_.toByte))
    hex(encodeChars("\ud800a".toCharArray)) ==> "64" + bogus('\ud800', 'a')
    hex(encodeChars("\ud800\ud800".toCharArray)) ==> "64" + bogus('\ud800', '\ud800')
    hex(encodeChars("x\ud800\u00fcy".toCharArray)) ==> "66" + "78" + bogus('\ud800', '\u00fc') + "79"
  }

  /*
   * Strings of up to `CborRenderer.MaxFastPathStringChars` (currently 32) and char arrays of up to
   * `CborRenderer.MaxFastPathChars` chars (currently 254) are UTF-8 encoded directly
   * into the renderer's scratch buffer (if their bytes are guaranteed to fit), longer ones via `String.getBytes` or
   * `Utf8.encode`. The following tests verify that both paths produce identical results for all lengths around (and
   * well below) that limit, with random mixes of all kinds of chars, incl. unpaired surrogates.
   */

  val maxRandomLength = 300

  // the building blocks of the random strings: chars of all UTF-8 encoding lengths, surrogate pairs and unpaired
  // surrogates (single as well as in pairs of the wrong order)
  val randomParts: Vector[String] =
    Vector(
      "a",
      "z",
      "\u0000",
      "\u007f",
      "\u0080",
      "\u00fc",
      "\u07ff",
      "\u0800",
      "\u6c34",
      "\ud7ff",
      "\ue000",
      "\uffff",
      "\ud800\udc00",
      "\ud83d\ude00",
      "\udbff\udfff",
      "\ud800",
      "\udbff",
      "\udc00",
      "\udfff",
      "\udc00\ud800")

  // `Utf8.encode` rejects (unpaired) low surrogates, so char arrays without them are needed for testing successful
  // encodings of longer char arrays
  val randomPartsWithoutLowSurrogates: Vector[String] = randomParts.filterNot(s => Character.isLowSurrogate(s.head))

  def randomStrings(len: Int, parts: Vector[String], random: scala.util.Random): Seq[String] =
    def build(part: () => String): String =
      val sb = new java.lang.StringBuilder
      while (sb.length < len) sb.append(part())
      sb.substring(0, len) // may cut a surrogate pair in half, which is fine, since it yields another unpaired one
    def anyPart()    = parts(random.nextInt(parts.size))
    def mostlyAscii  = () => if (random.nextInt(20) == 0) anyPart() else ('a' + random.nextInt(26)).toChar.toString
    def mostly3Bytes = () => if (random.nextInt(4) == 0) anyPart() else "\u6c34"
    Seq(build(() => anyPart()), build(() => anyPart()), build(mostlyAscii), build(mostlyAscii), build(mostly3Bytes))

  // strings consisting of an ASCII prefix followed by 3-byte chars, whose (worst-case) UTF-8 sizes straddle the
  // capacity of the scratch buffer
  def boundaryStrings(len: Int): Seq[String] =
    (-3 to 3).map(_ + (254 - len) / 2).filter(k => 0 <= k && k <= len).map(k => ("a" * (len - k)) + ("\u6c34" * k))

  val randomTestStrings: Seq[String] =
    val random = new scala.util.Random(271828)
    (0 to maxRandomLength).flatMap(len => randomStrings(len, randomParts, random) ++ boundaryStrings(len))

  test("Random Strings around the fast path limit") {
    for (s <- randomTestStrings) encode(s) ==> textString(s) // compares against `String.getBytes(UTF_8)`
    for (Seq(a, b) <- randomTestStrings.sliding(2))
      encode(Vector(a, b)) ==> head(4, 2) ++ textString(a) ++ textString(b)
  }

  test("Random char arrays around the fast path limit") {
    def failure(chars: Array[Char]): String =
      intercept[Borer.Error.General[?]](Cbor.encode(Writer.Script(_.writeChars(chars))).toByteArray).getCause.getMessage

    val random      = new scala.util.Random(314159)
    val testStrings = randomTestStrings ++
      (0 to maxRandomLength).flatMap(randomStrings(_, randomPartsWithoutLowSurrogates, random))
    var successCount = 0
    for (s <- testStrings)
      val chars = s.toCharArray
      // char buffers that are longer than the actual string, starting with a low surrogate, which must not be paired
      // with a high surrogate at the very end of the string
      val longerChars = (s + "\udc00garbage").toCharArray
      scala.util.Try(Utf8.encode(chars)) match
        case scala.util.Success(utf8) =>
          val expected = head(3, utf8.length) ++ utf8
          successCount += 1
          encodeChars(chars) ==> expected
          render(_.onChars(longerChars, chars.length, Pos.Root)) ==> expected
        case scala.util.Failure(e) =>
          failure(chars) ==> e.getMessage
          intercept[RuntimeException](
            render(_.onChars(longerChars, chars.length, Pos.Root))).getMessage ==> e.getMessage
    // make sure that both, successful and failing encodings, are sufficiently covered
    assert(successCount > testStrings.size / 4 && successCount < testStrings.size * 3 / 4)
  }
