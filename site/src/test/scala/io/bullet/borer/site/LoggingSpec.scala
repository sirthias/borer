/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.site

import io.bullet.borer.BorerSuite

class LoggingSpec extends BorerSuite {

  // only compiled, not actually run
  def logging(): Map[String, Either[Int, Vector[String]]] = {
    // #example
    import io.bullet.borer.Cbor
    import io.bullet.borer.Codec.ForEither.default

    val value = Map(
      "foo" -> Left(42),
      "bar" -> Right(Vector("For", "the", "King!"))
    )
    val encoded = Cbor.encode(value).toByteArray
    val decoded =
      Cbor
        .decode(encoded)
        .withPrintLogging() // just insert this line to enable logging
        .to[Map[String, Either[Int, Vector[String]]]]
        .value
    // #example
    decoded
  }

  // verifies the logging output shown in the docs (`withPrintLogging` uses the same rendering as `withStringLogging`)
  test("Logging output") {
    import io.bullet.borer.Cbor
    import io.bullet.borer.Codec.ForEither.default

    val value = Map(
      "foo" -> Left(42),
      "bar" -> Right(Vector("For", "the", "King!"))
    )
    val encoded = Cbor.encode(value).toByteArray
    val log     = new java.lang.StringBuilder
    Cbor
      .decode(encoded)
      .withStringLogging(log, lineSep = "\n")
      .to[Map[String, Either[Int, Vector[String]]]]
      .value ==> value
    log.toString ==>
    """    1| {
      |  1/2|     "foo"-> {
      |  1/1|         0-> 42
      |  1/2|     }
      |  2/2|     "bar"-> {
      |  1/1|         1-> [
      |  1/3|             "For"
      |  2/3|             "the"
      |  3/3|             "King!"
      |  1/1|         ]
      |  2/2|     }
      |    1| }
      |    2| END
      |""".stripMargin
  }
}
