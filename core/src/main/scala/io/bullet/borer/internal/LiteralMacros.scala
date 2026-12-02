/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.internal

import io.bullet.borer.{Decoder, Encoder}

import scala.quoted.*

/**
 * Macros backing the `given` [[Encoder]] and [[Decoder]] instances for Scala 3 literal types (like `1` or `"foo"`).
 *
 * The respective givens are bounded by `T <: Singleton`, so these macros are only expanded for singleton types.
 * They only accept constant types though (not, for example, the singleton type `v.type` of a non-final `val`),
 * so they first look for a `ConstantType` and fail otherwise, which disqualifies the `given`.
 */
private[borer] object LiteralMacros:

  def encoder[T: Type](using Quotes): Expr[Encoder[T]] =
    baseType(constant[T]) match
      case '[b] => '{ ${ summonOrAbort[Encoder[b], T] }.asInstanceOf[Encoder[T]] }

  def decoder[T: Type](using Quotes): Expr[Decoder[T]] =
    import quotes.reflect.*
    val c = constant[T]
    baseType(c) match
      case '[b] =>
        val value = Literal(c).asExprOf[b]
        '{ Decoder.forLiteral[b]($value)(using ${ summonOrAbort[Decoder[b], T] }).asInstanceOf[Decoder[T]] }

  // the constant behind `T`, which is either a literal type (like `1`) or the type of a `final val` with constant type
  private def constant[T: Type](using Quotes): quotes.reflect.Constant =
    import quotes.reflect.*
    TypeRepr.of[T].widenTermRefByName.dealias match
      case ConstantType(c) if isSupported(c.value) => c
      case _ => report.errorAndAbort(s"`${Type.show[T]}` is not a supported literal type")

  // excludes `null`, `()` and `classOf[...]` constants
  // (Byte and Short constants don't exist as literal types, `final val b = 1.toByte` is not constant-folded)
  private def isSupported(value: Any): Boolean =
    value match
      case _: (Boolean | Char | Int | Long | Float | Double | String) => true
      case _                                                          => false

  // the type of the literal's value, e.g. `Int` for `1`
  private def baseType(using Quotes)(c: quotes.reflect.Constant): Type[?] =
    import quotes.reflect.*
    ConstantType(c).widen.asType

  private def summonOrAbort[X: Type, T: Type](using Quotes): Expr[X] =
    import quotes.reflect.*
    Expr.summon[X].getOrElse {
      report.errorAndAbort(s"Could not find a given `${Type.show[X]}` for literal type `${Type.show[T]}`")
    }
