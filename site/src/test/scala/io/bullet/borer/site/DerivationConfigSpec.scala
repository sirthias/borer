/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.site

import io.bullet.borer.BorerSuite

class DerivationConfigSpec extends BorerSuite {

  test("Basic config") {
    // #config-basic
    import io.bullet.borer.{Codec, Json}
    import io.bullet.borer.derivation.DerivationConfig
    import io.bullet.borer.derivation.DerivationConfig.Naming
    import io.bullet.borer.derivation.MapBasedCodecs.*

    // must be an `inline given` with a statically known value
    inline given DerivationConfig =
      DerivationConfig().withCaseClassMemberDefaultValueEncoding
        .withNaming(Naming.snake_case) // for members as well as type IDs

    case class Dog(age: Int, petName: String = "<unknown>")

    given Codec[Dog] = deriveCodec

    // the default value is written even though it equals the default
    Json.encode(Dog(age = 4)).toUtf8String ==> """{"age":4,"pet_name":"<unknown>"}"""
    // #config-basic
  }

  test("Default value encoding") {
    // #default-value-encoding
    import io.bullet.borer.{Codec, Json}
    import io.bullet.borer.derivation.DerivationConfig
    import io.bullet.borer.derivation.MapBasedCodecs.*

    case class Dog(age: Int, name: String = "<unknown>")

    {
      // by default members whose value equals their default value are omitted
      given Codec[Dog] = deriveCodec
      Json.encode(Dog(age = 4)).toUtf8String ==> """{"age":4}"""
    }

    {
      // with this config they are written like all other members
      inline given DerivationConfig = DerivationConfig().withCaseClassMemberDefaultValueEncoding
      given Codec[Dog]              = deriveCodec
      Json.encode(Dog(age = 4)).toUtf8String ==> """{"age":4,"name":"<unknown>"}"""
    }
    // #default-value-encoding
  }

  test("Array-based config") {
    // #config-array-based
    import io.bullet.borer.{Codec, Json}
    import io.bullet.borer.derivation.DerivationConfig
    import io.bullet.borer.derivation.DerivationConfig.Naming
    import io.bullet.borer.derivation.ArrayBasedCodecs.*

    enum Signal:
      case GreenLight, RedLight
      case Blinking(color: String)

    inline given DerivationConfig =
      DerivationConfig()
        .withAdtTypeIdNaming(Naming.`kebab-case`)
        .withEnumCasesAsObjectEncoding

    given Codec[Signal] = deriveAllCodecs

    Json.encode(Signal.RedLight: Signal).toUtf8String ==> """["red-light",[]]"""
    Json.encode(Signal.Blinking("yellow"): Signal).toUtf8String ==> """["blinking","yellow"]"""
    // #config-array-based
  }
}
