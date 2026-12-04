/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import io.bullet.borer.internal.ByteArrayCache

import scala.collection.immutable.ListMap
import scala.collection.mutable

/**
 * Exercises the chunking of [[Output.ToByteArray]] (growing chunk sizes, capped at 256 KiB, and the buffer caching)
 * with small buffer sizes and writes straddling chunk boundaries.
 */
class ToByteArrayOutputSpec extends BorerSuite:

  // applies `count` random writes (of all kinds) to a `ToByteArray` and verifies the result against a reference
  def verifyRandomWrites(bufferSize: Int, count: Int, maxBulkLength: Int, seed: Long): Unit =
    val random                     = new scala.util.Random(seed)
    val out                        = new Output.ToByteArray(bufferSize, allowBufferCaching = false)
    val expected                   = new mutable.ArrayBuilder.ofByte
    def bytes(n: Int): Array[Byte] = Array.fill(n)(random.nextInt().toByte)
    def b(): Byte                  = random.nextInt().toByte
    for (_ <- 1 to count)
      random.nextInt(9) match
        case 0 =>
          val x = b()
          out.writeByte(x)
          expected += x
        case 1 =>
          val (x, y) = (b(), b())
          out.writeBytes(x, y)
          expected += x += y
        case 2 =>
          val (x, y, z) = (b(), b(), b())
          out.writeBytes(x, y, z)
          expected += x += y += z
        case 3 =>
          val (w, x, y, z) = (b(), b(), b(), b())
          out.writeBytes(w, x, y, z)
          expected += w += x += y += z
        case 4 =>
          val x = random.nextInt()
          out.writeInt(x)
          expected ++= Array((x >> 24).toByte, (x >> 16).toByte, (x >> 8).toByte, x.toByte)
        case 5 =>
          val x = random.nextLong()
          out.writeLong(x)
          expected ++= (56 to 0 by -8).map(s => (x >> s).toByte)
        case 6 =>
          val array = bytes(random.nextInt(maxBulkLength + 1))
          out.writeBytes(array)
          expected ++= array
        case _ =>
          val array  = bytes(random.nextInt(maxBulkLength + 1))
          val offset = random.nextInt(array.length + 1)
          val length = random.nextInt(array.length - offset + 1)
          out.writeBytes(array, offset, length)
          expected ++= array.slice(offset, offset + length)
      out.size ==> expected.length.toLong
    out.result() ==> expected.result()

  test("Random writes with small buffer sizes") {
    for (bufferSize <- Seq(8, 9, 16, 17, 100))
      verifyRandomWrites(bufferSize, count = 3000, maxBulkLength = 40, seed = bufferSize.toLong)
      verifyRandomWrites(bufferSize, count = 300, maxBulkLength = 2000, seed = bufferSize.toLong)
  }

  test("Outputs beyond the maximum chunk size") {
    // with bufferSize 8 the chunks reach their maximum size of 256 KiB after ~512 KiB
    verifyRandomWrites(bufferSize = 8, count = 100, maxBulkLength = 40000, seed = 1)
    // a bufferSize larger than the maximum chunk size is used for all chunks
    verifyRandomWrites(bufferSize = 300 * 1024, count = 100, maxBulkLength = 40000, seed = 2)
  }

  test("Bulk writes spanning many chunks at once") {
    val array = Array.tabulate[Byte](1500000)(i => (i * 31 + (i >> 8)).toByte)
    for (bufferSize <- Seq(8, 16, 1024))
      val out = new Output.ToByteArray(bufferSize, allowBufferCaching = false)
      out.writeByte(array(0)).writeBytes(array, 1, array.length - 2).writeByte(array(array.length - 1))
      out.size ==> array.length.toLong
      out.result() ==> array
  }

  test("Reuse after `result()`") {
    val out = new Output.ToByteArray(bufferSize = 8, allowBufferCaching = false)
    out.result() ==> Array.emptyByteArray
    val first = Array.tabulate[Byte](100)(_.toByte)
    out.writeBytes(first, 0, first.length).result() ==> first
    out.size ==> 0L
    out.writeBytes(1.toByte, 2.toByte, 3.toByte).result() ==> Array[Byte](1, 2, 3)
  }

  test("Release of the root chunk buffer to the cache") {
    // a buffer size no other test uses, so other suites running in parallel cannot hand us a buffer of this size
    val bufferSize = 4099
    val bytes      = Array.tabulate[Byte](10 * bufferSize + 17)(i => (i % 251 + 1).toByte)

    // other suites running in parallel may grab the (single-slot) cache in between, so we retry a few times
    val releasedRootBuffer = Iterator.range(0, 20).exists { _ =>
      val out    = new Output.ToByteArray(bufferSize, allowBufferCaching = true)
      val result = out.writeBytes(bytes, 0, bytes.length).result()
      result ==> bytes
      val cached = ByteArrayCache.acquire(bufferSize)
      cached.length ==> bufferSize
      assert(cached ne result)
      val isRoot = cached.sameElements(bytes.take(bufferSize))
      java.util.Arrays.fill(cached, 0.toByte)
      result ==> bytes // the result is never backed by a cached buffer
      isRoot
    }
    assert(releasedRootBuffer)

    // a single-chunk result must not be backed by the cached buffer either
    val out    = new Output.ToByteArray(bufferSize, allowBufferCaching = true)
    val result = out.writeBytes(bytes, 0, bufferSize).result()
    val cached = ByteArrayCache.acquire(bufferSize)
    assert(cached ne result)
    java.util.Arrays.fill(cached, 0.toByte)
    result ==> bytes.take(bufferSize)
  }

  val strings: Vector[String] =
    val random = new scala.util.Random(7)
    val parts  = Vector("a", "xyz", "\"", "\\", "\n", "\u0001", "ä", "€", "\ud83d\ude00", "0123456789")
    Vector.tabulate(3000) { i =>
      val sb = new java.lang.StringBuilder
      while (sb.length < i % 300) sb.append(parts(random.nextInt(parts.size)))
      sb.toString
    }

  val records: Vector[(Int, Long, String, Double, Boolean)] =
    strings.zipWithIndex.map { (s, i) =>
      (i * (if (i % 2 == 0) 1 else -1), i.toLong * 1234567891L, s, i / 7.0, i % 3 == 0)
    }

  val index: ListMap[String, Vector[Int]] =
    ListMap.from(strings.take(100).zipWithIndex.map((s, i) => s"$i$s" -> Vector.range(0, i)))

  test("JSON encoding spanning many chunks") {
    val value = (records, index)
    for (indent <- Seq(0, 2))
      val expected =
        Json.encode(value).withConfig(Json.EncodingConfig(bufferSize = 1 << 20, indent = indent)).toByteArray
      assert(expected.length > 600 * 1024)
      for (bufferSize <- Seq(8, 16, 4096))
        val config = Json.EncodingConfig(bufferSize = bufferSize, indent = indent)
        Json.encode(value).withConfig(config).toByteArray ==> expected
        ByteAccess.ForByteBuffer.toByteArray(Json.encode(value).withConfig(config).toByteBuffer) ==> expected
      Json
        .decode(expected)
        .to[((Vector[(Int, Long, String, Double, Boolean)], ListMap[String, Vector[Int]]))]
        .value ==> value
  }

  test("CBOR encoding spanning many chunks") {
    val blobs    = Vector.tabulate(300)(i => Array.tabulate[Byte](i * 7)(j => (i + j).toByte))
    val value    = (records, index, blobs)
    val expected =
      Cbor.encode(value).withConfig(Cbor.EncodingConfig(bufferSize = 1 << 20)).toByteArray
    assert(expected.length > 600 * 1024)
    for (bufferSize <- Seq(8, 16, 4096))
      val config = Cbor.EncodingConfig(bufferSize = bufferSize)
      Cbor.encode(value).withConfig(config).toByteArray ==> expected
      ByteAccess.ForByteBuffer.toByteArray(Cbor.encode(value).withConfig(config).toByteBuffer) ==> expected
  }

  test("ByteBuffer writes within and across chunk boundaries") {
    val random = new scala.util.Random(42)
    for (bufferSize <- Seq(8, 9, 16, 100))
      val out      = new Output.ToByteArray(bufferSize, allowBufferCaching = false)
      val expected = new mutable.ArrayBuilder.ofByte
      for (_ <- 1 to 500)
        val array = Array.fill(random.nextInt(60))(random.nextInt().toByte)
        // a buffer whose position and limit don't span its whole backing array
        val bb = java.nio.ByteBuffer.allocate(array.length + 6)
        bb.position(3)
        bb.put(array)
        bb.flip().position(3)
        out.writeBytes(bb)
        bb.position() ==> 3 // the written value must not be modified
        bb.remaining() ==> array.length
        expected ++= array
        out.size ==> expected.length.toLong
      out.result() ==> expected.result()
  }
