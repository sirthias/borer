/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.io.{ByteArrayOutputStream, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8

/**
 * Infrastructure for verifying that the [[io.bullet.borer.json.JsonRenderer]] produces the exact same bytes on all
 * kinds of [[Output]]s, incl. small buffer sizes and an immutable [[Output]] relying on the default implementations.
 */
abstract class AbstractJsonRenderingSpec extends BorerSuite:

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
