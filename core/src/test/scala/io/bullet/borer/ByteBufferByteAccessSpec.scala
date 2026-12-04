/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.nio.ByteBuffer

class ByteBufferByteAccessSpec extends BorerSuite:

  val ba = ByteAccess.ForByteBuffer

  // a buffer holding bytes 1..n whose position and limit don't span its whole backing array
  def source(n: Int): ByteBuffer =
    val bb = ByteBuffer.allocate(n + 6)
    bb.position(3)
    bb.put(Array.tabulate[Byte](n)(i => (i + 1).toByte))
    bb.flip().position(3)
    bb

  def bytesOf(bb: ByteBuffer): Array[Byte] = ba.toByteArray(bb)

  test("copyToByteArray") {
    for {
      n          <- 0 to 12
      arraySize  <- 0 to 12
      startIndex <- 0 to arraySize
    } {
      val src   = source(n)
      val array = new Array[Byte](arraySize)
      val rest  = ba.copyToByteArray(src, array, startIndex)
      val k     = math.min(n, arraySize - startIndex)
      array.slice(startIndex, startIndex + k).toSeq ==> Seq.tabulate[Byte](k)(i => (i + 1).toByte)
      bytesOf(rest).toSeq ==> Seq.tabulate[Byte](n - k)(i => (k + i + 1).toByte)
      bytesOf(src).toSeq ==> Seq.tabulate[Byte](n)(i => (i + 1).toByte) // source is unchanged
    }
  }

  test("copyToByteBuffer") {
    for {
      n         <- 0 to 12
      remaining <- 0 to 12
    } {
      val src = source(n)
      val dst = ByteBuffer.allocate(remaining + 2)
      dst.position(2)
      val rest = ba.copyToByteBuffer(src, dst)
      val k    = math.min(n, remaining)
      dst.position() ==> 2 + k
      dst.array.slice(2, 2 + k).toSeq ==> Seq.tabulate[Byte](k)(i => (i + 1).toByte)
      bytesOf(rest).toSeq ==> Seq.tabulate[Byte](n - k)(i => (k + i + 1).toByte)
      bytesOf(src).toSeq ==> Seq.tabulate[Byte](n)(i => (i + 1).toByte) // source is unchanged
    }
  }

  test("ByteBuffer writes to Output.ToByteBuffer within and across chunk boundaries") {
    val random = new scala.util.Random(42)
    for (bufferSize <- Seq(8, 9, 16, 100))
      val out      = new Output.ToByteBuffer(bufferSize, allowBufferCaching = false)
      val expected = new scala.collection.mutable.ArrayBuilder.ofByte
      for (_ <- 1 to 500)
        val n  = random.nextInt(60)
        val bb = source(n)
        out.writeBytes(bb)
        expected ++= bytesOf(bb)
        out.size ==> expected.length.toLong
      bytesOf(out.result()) ==> expected.result()
  }
