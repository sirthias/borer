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
import scala.reflect.Typeable

/**
 * Macros backing the `given` [[Encoder]] and [[Decoder]] instances for Scala 3 union types.
 *
 * The compiler cannot infer `A` and `B` when matching a type like `Int | String` against `A | B`,
 * so we split the union explicitly and delegate to [[Encoder.forUnion]] / [[Decoder.forUnion]].
 * Unions with more than two members are nested binary unions, which are handled through recursive implicit search.
 */
private[borer] object UnionMacros:

  // the compiler doesn't synthesize a `Typeable[Null]`, so we provide our own
  val nullTypeable: Typeable[Null] =
    new Typeable[Null]:
      def unapply(x: Any): Option[x.type & Null] = if (x == null) Some(x.asInstanceOf[x.type & Null]) else None

  def encoder[T: Type](using Quotes): Expr[Encoder[T]] =
    import quotes.reflect.*
    (split[T]: @unchecked) match
      case ('[a], '[b]) =>
        def build[X: Type, Y: Type](tx: Expr[Typeable[X]]) =
          '{
            Encoder
              .forUnion[X, Y](using ${ summonOrAbort[Encoder[X], T] }, $tx, ${ summonOrAbort[Encoder[Y], T] })
              .asInstanceOf[Encoder[T]]
          }
        // prefer checking the left member first, fall back to the right one if the left isn't `Typeable`
        typeable[a].map(build[a, b]).orElse(typeable[b].map(build[b, a])).getOrElse {
          report.errorAndAbort(
            s"Cannot encode union type `${Type.show[T]}`, since neither `${Type.show[a]}` nor `${Type.show[b]}` " +
              "can be checked at runtime (no `Typeable` available)")
        }

  def decoder[T: Type](using Quotes): Expr[Decoder[T]] =
    (split[T]: @unchecked) match
      case ('[a], '[b]) =>
        '{
          Decoder
            .forUnion[a, b](using ${ summonOrAbort[Decoder[a], T] }, ${ summonOrAbort[Decoder[b], T] })
            .asInstanceOf[Decoder[T]]
        }

  private def split[T: Type](using Quotes): (Type[?], Type[?]) =
    import quotes.reflect.*
    TypeRepr.of[T].dealias match
      case OrType(l, r) => (l.asType, r.asType)
      case _            => report.errorAndAbort(s"`${Type.show[T]}` is not a union type")

  // Only returns a `Typeable` if the type can be fully checked at runtime.
  // (The compiler would otherwise happily synthesize unchecked `Typeable` instances, e.g. for `List[Int]`.)
  private def typeable[X: Type](using Quotes): Option[Expr[Typeable[X]]] =
    import quotes.reflect.*
    def checkable(tpe: TypeRepr): Boolean =
      tpe.dealias match
        case AppliedType(tycon, List(arg)) if tycon =:= TypeRepr.of[Array] => checkable(arg)
        case AppliedType(_, args)                                          =>
          args.forall { case _: TypeBounds => true; case _ => false } // only wildcards are fine
        case OrType(l, r)  => checkable(l) && checkable(r)
        case AndType(l, r) => checkable(l) && checkable(r)
        case _             => true
    val tpe = TypeRepr.of[X]
    if (tpe =:= TypeRepr.of[Null]) Some('{ nullTypeable.asInstanceOf[Typeable[X]] })
    else if (checkable(tpe)) Expr.summon[Typeable[X]]
    else None

  private def summonOrAbort[X: Type, T: Type](using Quotes): Expr[X] =
    import quotes.reflect.*
    Expr.summon[X].getOrElse {
      report.errorAndAbort(s"Could not find a given `${Type.show[X]}` for a member of union type `${Type.show[T]}`")
    }
