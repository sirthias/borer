/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.output

import io.bullet.borer.{Borer, ByteAccess, Output}
import io.bullet.borer.Output.ToTypeProvider
import io.bullet.borer.internal.ByteArrayCache

import scala.annotation.tailrec

trait ToByteArrayOutput:

  /**
   * The size that the chunks of a [[ToByteArray]] output grow to (unless `bufferSize` is even larger, in which case
   * all chunks have `bufferSize` bytes).
   *
   * Doubling the chunk size keeps the number of chunk allocations logarithmic in the output size until this cap is
   * reached. Beyond it the per-chunk overhead is negligible compared to copying the chunk contents, while the cap
   * bounds the unused tail of the last chunk and keeps chunks below the large-object threshold of G1
   * (half of the minimum region size of 1 MiB), so they never become humongous allocations.
   */
  final private val MaxChunkSize = 256 * 1024

  given ToByteArrayProvider: ToTypeProvider[Array[Byte]] with
    type Out = ToByteArray
    def apply(bufferSize: Int, allowBufferCaching: Boolean) = new ToByteArray(bufferSize, allowBufferCaching)

  /**
   * Default, mutable implementation for serializing to plain byte arrays.
   *
   * Bytes are written into a linked list of chunks, which are copied into the result array in `result()`.
   * The first chunk has `bufferSize` bytes (and is taken from a buffer cache if `allowBufferCaching` is true),
   * every subsequent chunk has twice the size of the previous one, up to 256 KiB.
   */
  final class ToByteArray(bufferSize: Int, allowBufferCaching: Boolean) extends Output:

    // empty until the first byte is written, so the hot paths only need to check against `currentChunkBuffer.length`
    private var currentChunkBuffer: Array[Byte] = Array.emptyByteArray
    private var currentChunkBufferCursor: Int   = 0
    private var rootChunk: ArrayChunk           = scala.compiletime.uninitialized
    private var currentChunk: ArrayChunk        = scala.compiletime.uninitialized
    private var filledChunksSize: Long          = 0L

    type Self   = ToByteArray
    type Result = Array[Byte]

    inline def size: Long = filledChunksSize + currentChunkBufferCursor.toLong

    def writeByte(byte: Byte): this.type =
      if (currentChunkBufferCursor == currentChunkBuffer.length) nextChunk()
      val cursor = currentChunkBufferCursor
      currentChunkBuffer(cursor) = byte
      currentChunkBufferCursor = cursor + 1
      this

    def writeBytes(a: Byte, b: Byte): this.type =
      val buffer = currentChunkBuffer
      val cursor = currentChunkBufferCursor
      if (cursor < buffer.length - 1)
        buffer(cursor) = a
        buffer(cursor + 1) = b
        currentChunkBufferCursor = cursor + 2
        this
      else writeByte(a).writeByte(b)

    def writeBytes(a: Byte, b: Byte, c: Byte): this.type =
      val buffer = currentChunkBuffer
      val cursor = currentChunkBufferCursor
      if (cursor < buffer.length - 2)
        buffer(cursor) = a
        buffer(cursor + 1) = b
        buffer(cursor + 2) = c
        currentChunkBufferCursor = cursor + 3
        this
      else writeByte(a).writeByte(b).writeByte(c)

    def writeBytes(a: Byte, b: Byte, c: Byte, d: Byte): this.type =
      val buffer = currentChunkBuffer
      val cursor = currentChunkBufferCursor
      if (cursor < buffer.length - 3)
        buffer(cursor) = a
        buffer(cursor + 1) = b
        buffer(cursor + 2) = c
        buffer(cursor + 3) = d
        currentChunkBufferCursor = cursor + 4
        this
      else writeByte(a).writeByte(b).writeByte(c).writeByte(d)

    def writeBytes[Bytes](bytes: Bytes)(using byteAccess: ByteAccess[Bytes]): this.type =
      @tailrec def rec(rest: Bytes): this.type =
        val remaining = currentChunkBuffer.length - currentChunkBufferCursor
        val len       = byteAccess.sizeOf(rest)
        val newRest   = byteAccess.copyToByteArray(rest, currentChunkBuffer, currentChunkBufferCursor)
        if (len > remaining)
          nextChunk()
          rec(newRest)
        else
          currentChunkBufferCursor += len.toInt
          if (currentChunkBufferCursor < 0) throw new Borer.Error.Overflow(this, f"Output size exceed 2^31 bytes")
          this
      if (rootChunk eq null) nextChunk()
      rec(bytes)

    override def writeBytes(bytes: Array[Byte], offset: Int, length: Int): this.type =
      val buffer = currentChunkBuffer
      val cursor = currentChunkBufferCursor
      if (length <= buffer.length - cursor)
        System.arraycopy(bytes, offset, buffer, cursor, length)
        currentChunkBufferCursor = cursor + length
        this
      else writeBytesAcrossChunks(bytes, offset, length)

    private def writeBytesAcrossChunks(bytes: Array[Byte], offset: Int, length: Int): this.type =
      if (offset < 0 || length < 0 || offset > bytes.length - length)
        throw new IndexOutOfBoundsException(s"Illegal range [$offset, ${offset.toLong + length}) of byte array")
      var off = offset
      var len = length
      while (len > 0)
        if (currentChunkBufferCursor == currentChunkBuffer.length) nextChunk()
        val cursor = currentChunkBufferCursor
        val n      = math.min(len, currentChunkBuffer.length - cursor)
        System.arraycopy(bytes, off, currentChunkBuffer, cursor, n)
        currentChunkBufferCursor = cursor + n
        off += n
        len -= n
      this

    def result(): Array[Byte] =
      val longSize = size
      val intSize  = longSize.toInt
      if (intSize != longSize)
        throw new Borer.Error.Overflow(this, f"Output size of $longSize%,d bytes too large for byte array")
      val array = new Array[Byte](intSize)

      @tailrec def rec(chunk: ArrayChunk, cursor: Int): Array[Byte] =
        if (chunk ne null)
          val len = if (chunk.next eq null) currentChunkBufferCursor else chunk.buffer.length
          System.arraycopy(chunk.buffer, 0, array, cursor, len)
          rec(chunk.next, cursor + len)
        else
          // only the root chunk buffer has the size that `ByteArrayCache.acquire(bufferSize)` can reuse
          if (allowBufferCaching && (rootChunk ne null)) ByteArrayCache.release(rootChunk.buffer)
          currentChunkBuffer = Array.emptyByteArray
          currentChunkBufferCursor = 0
          rootChunk = null
          currentChunk = null
          filledChunksSize = 0L
          array

      rec(rootChunk, 0)

    // the current chunk buffer is full (or not yet allocated): make a new, empty one the current chunk buffer
    private def nextChunk(): Unit =
      if (rootChunk eq null)
        currentChunkBuffer =
          if (allowBufferCaching) ByteArrayCache.acquire(bufferSize) else new Array[Byte](bufferSize)
        rootChunk = new ArrayChunk(currentChunkBuffer, next = null)
        currentChunk = rootChunk
      else
        val filledSize = currentChunkBuffer.length
        val newSize    = if (filledSize < MaxChunkSize) math.min(filledSize << 1, MaxChunkSize) else filledSize
        currentChunkBuffer = new Array[Byte](newSize)
        val newChunk = new ArrayChunk(currentChunkBuffer, next = null)
        currentChunk.next = newChunk
        currentChunk = newChunk
        filledChunksSize += filledSize.toLong
      currentChunkBufferCursor = 0

    override def toString = s"Output.ToByteArray index $size"

  final private class ArrayChunk(val buffer: Array[Byte], var next: ArrayChunk)
