/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.benchmarks

import io.bullet.borer.*
import io.bullet.borer.NullOptions.given
import io.bullet.borer.derivation.DerivationConfig
import io.bullet.borer.derivation.MapBasedCodecs.*

/**
 * borer CBOR benchmarks with settings that make borer's encoding as similar as possible to the one of Jackson's CBOR
 * module (with its default settings), so that both libraries do (nearly) the same work:
 *
 * - `compressFloatingPointValues = false`: all `Double`s are written as 64-bit values, like Jackson does, not as
 *   32- or 16-bit values where this is lossless (borer's default)
 * - `NullOptions`: `None` is written as `null` and `Some(x)` as `x`, like Jackson does, instead of as an empty or
 *   single-element array (borer's default)
 * - `encodeCaseClassMemberDefaultValues = true`: members with a default value are written even if they have it.
 *   All members with a default value in `Model.scala` are `Option`s with `= None`, which borer omits by default,
 *   while Jackson writes them as `null`.
 *
 * Remaining differences (see `CborComparison`): Jackson writes `Float`s as doubles, chunked long text strings and
 * indefinite-length maps and arrays, borer encodes the `null`s of `Nullable[String]` members as `""` (since
 * `Nullable[String]` decodes `null` to the default `""`), and Jackson writes some `Seq[Double]` elements as
 * integers (boxed `Integer`s from its Scala module).
 */
object BorerCborJacksonCompat:

  val encodingConfig: Cbor.EncodingConfig = Cbor.EncodingConfig(bufferSize = 16384, compressFloatingPointValues = false)

  inline given DerivationConfig = DerivationConfig(encodeCaseClassMemberDefaultValues = true)

  // the same codecs as in `AbstractBorerModelBenchmark`, but derived with the `NullOptions` and the
  // `DerivationConfig` givens above in scope
  // format: OFF
  def modelCodec(fileName: String): Codec[Product] =
    val c = fileName match
      case "australia-abc.json" =>
        given Codec[Australia.Geometry] = deriveCodec[Australia.Geometry]
        given Codec[Australia.Properties] = deriveCodec[Australia.Properties]
        given Codec[Australia.Properties1] = deriveCodec[Australia.Properties1]
        given Codec[Australia.Features] = deriveCodec[Australia.Features]
        given Codec[Australia.Crs] = deriveCodec[Australia.Crs]
        deriveCodec[Australia.RootInterface]

      case "bitcoin.json" =>
        given Codec[Bitcoin.SpendingOutpoints] = deriveCodec[Bitcoin.SpendingOutpoints]
        given Codec[Bitcoin.PrevOut] = deriveCodec[Bitcoin.PrevOut]
        given Codec[Bitcoin.Inputs] = deriveCodec[Bitcoin.Inputs]
        given Codec[Bitcoin.Out] = deriveCodec[Bitcoin.Out]
        given Codec[Bitcoin.Txs] = deriveCodec[Bitcoin.Txs]
        deriveCodec[Bitcoin.RootInterface]

      case "doj-blog.json" =>
        given Codec[DojBlog.ResponseInfo] = deriveCodec[DojBlog.ResponseInfo]
        given Codec[DojBlog.Resultset] = deriveCodec[DojBlog.Resultset]
        given Codec[DojBlog.Metadata] = deriveCodec[DojBlog.Metadata]
        given Codec[DojBlog.Component] = deriveCodec[DojBlog.Component]
        given Codec[DojBlog.Results] = deriveCodec[DojBlog.Results]
        deriveCodec[DojBlog.RootInterface]

      case "eu-lobby-country.json" =>
        given Codec[EuLobbyCountry.Facets] = deriveCodec[EuLobbyCountry.Facets]
        given Codec[EuLobbyCountry.Results] = deriveCodec[EuLobbyCountry.Results]
        deriveCodec[EuLobbyCountry.RootInterface]

      case "eu-lobby-financial.json" =>
        given Codec[EuLobbyFinancial.Facets] = deriveCodec[EuLobbyFinancial.Facets]
        given Codec[EuLobbyFinancial.CustomIncomes] = deriveCodec[EuLobbyFinancial.CustomIncomes]
        given Codec[EuLobbyFinancial.Results] = deriveCodec[EuLobbyFinancial.Results]
        deriveCodec[EuLobbyFinancial.RootInterface]

      case "eu-lobby-repr.json" =>
        given Codec[EuLobbyRepr.Facets] = deriveCodec[EuLobbyRepr.Facets]
        given Codec[EuLobbyRepr.Results] = deriveCodec[EuLobbyRepr.Results]
        deriveCodec[EuLobbyRepr.RootInterface]

      case "github-events.json" =>
        import GithubEvents.*
        given Codec[Actor] = deriveCodec[Actor]
        given Codec[Author] = deriveCodec[Author]
        given Codec[Self] = deriveCodec[Self]
        given Codec[Owner] = deriveCodec[Owner]
        given Codec[Org] = deriveCodec[Org]
        given Codec[Links] = deriveCodec[Links]
        given Codec[Links1] = deriveCodec[Links1]
        given Codec[Labels] = deriveCodec[Labels]
        given Codec[License] = deriveCodec[License]
        given Codec[Repo] = deriveCodec[Repo]
        given Codec[Repo1] = deriveCodec[Repo1]
        given Codec[Comment] = deriveCodec[Comment]
        given Codec[Comment1] = deriveCodec[Comment1]
        given Codec[Commits] = deriveCodec[Commits]
        given Codec[CreateEvent] = deriveCodec[CreateEvent]
        given Codec[Forkee] = deriveCodec[Forkee]
        given Codec[ForkEvent[Forkee]] = deriveCodec[ForkEvent[Forkee]]
        given Codec[Head[Repo1]] = deriveCodec[Head[Repo1]]
        given Codec[PullRequest] = deriveCodec[PullRequest]
        given Codec[PullRequest1[Head[Repo1]]] = deriveCodec[PullRequest1[Head[Repo1]]]
        given Codec[PullRequest2[Head[Repo1]]] = deriveCodec[PullRequest2[Head[Repo1]]]
        given Codec[PullRequestEvent[Head[Repo1]]] = deriveCodec[PullRequestEvent[Head[Repo1]]]
        given Codec[PullRequestReviewCommentEvent[Head[Repo1]]] = deriveCodec[PullRequestReviewCommentEvent[Head[Repo1]]]
        given Codec[Issue] = deriveCodec[Issue]
        given Codec[Issue1] = deriveCodec[Issue1]
        given Codec[IssueCommentEvent] = deriveCodec[IssueCommentEvent]
        given Codec[IssuesEvent] = deriveCodec[IssuesEvent]
        given Codec[PushEvent] = deriveCodec[PushEvent]
        given Codec[WatchEvent] = deriveCodec[WatchEvent]
        given Codec[RootInterface[Head[Repo1], Forkee]] = deriveCodec[RootInterface[Head[Repo1], Forkee]]
        Codec.of[List[RootInterface[Head[Repo1], Forkee]]]

      case "github-gists.json" =>
        given Codec[GithubGists.Owner] = deriveCodec[GithubGists.Owner]
        given Codec[GithubGists.FileData] = deriveCodec[GithubGists.FileData]
        given Codec[GithubGists.RootInterface] = deriveCodec[GithubGists.RootInterface]
        Codec.of[List[GithubGists.RootInterface]]

      case "json-generator.json" =>
        given Codec[JsonGenerator.Friends] = deriveCodec[JsonGenerator.Friends]
        given Codec[JsonGenerator.Name] = deriveCodec[JsonGenerator.Name]
        given Codec[JsonGenerator.RootInterface] = deriveCodec[JsonGenerator.RootInterface]
        Codec.of[List[JsonGenerator.RootInterface]]

      case "meteorites.json" =>
        given Codec[Meteorites.Geolocation] = deriveCodec[Meteorites.Geolocation]
        given Codec[Meteorites.RootInterface] = deriveCodec[Meteorites.RootInterface]
        Codec.of[List[Meteorites.RootInterface]]

      case "movies.json" =>
        given Codec[Movies.RootInterface] = deriveCodec[Movies.RootInterface]
        Codec.of[List[Movies.RootInterface]]

      case "reddit-scala.json" =>
        given Codec[Reddit.Oembed] = deriveCodec[Reddit.Oembed]
        given Codec[Reddit.SecureMedia] = deriveCodec[Reddit.SecureMedia]
        given Codec[Reddit.MediaEmbed] = deriveCodec[Reddit.MediaEmbed]
        given Codec[Reddit.Gildings] = deriveCodec[Reddit.Gildings]
        given Codec[Reddit.Data] = deriveCodec[Reddit.Data]
        given Codec[Reddit.Child[Reddit.Data]] = deriveCodec[Reddit.Child[Reddit.Data]]
        given Codec[Reddit.Data0[Reddit.Data]] = deriveCodec[Reddit.Data0[Reddit.Data]]
        deriveCodec[Reddit.RootInterface[Reddit.Data]]

      case "rick-morty.json" =>
        given Codec[RickMorty.Rating] = deriveCodec[RickMorty.Rating]
        given Codec[RickMorty.Schedule] = deriveCodec[RickMorty.Schedule]
        given Codec[RickMorty.Country] = deriveCodec[RickMorty.Country]
        given Codec[RickMorty.Network] = deriveCodec[RickMorty.Network]
        given Codec[RickMorty.Image] = deriveCodec[RickMorty.Image]
        given Codec[RickMorty.Externals] = deriveCodec[RickMorty.Externals]
        given Codec[RickMorty.Self] = deriveCodec[RickMorty.Self]
        given Codec[RickMorty.Links] = deriveCodec[RickMorty.Links]
        given Codec[RickMorty.Links1] = deriveCodec[RickMorty.Links1]
        given Codec[RickMorty.Episodes] = deriveCodec[RickMorty.Episodes]
        given Codec[RickMorty.Embedded] = deriveCodec[RickMorty.Embedded]
        deriveCodec[RickMorty.RootInterface]

      case "temp-anomaly.json" =>
        given Codec[TempAnomaly.Description] = deriveCodec[TempAnomaly.Description]
        deriveCodec[TempAnomaly.RootInterface]

      case "thai-cinemas.json" =>
        given Codec[ThaiCinemas.Group] = deriveCodec[ThaiCinemas.Group]
        given Codec[ThaiCinemas.Results] = deriveCodec[ThaiCinemas.Results]
        deriveCodec[ThaiCinemas.RootInterface]

      case "turkish.json" =>
        given Codec[Turkish.Event] = deriveCodec[Turkish.Event]
        given Codec[Turkish.Result] = deriveCodec[Turkish.Result]
        deriveCodec[Turkish.RootInterface]

      case "twitter_api_compact_response.json" | "twitter_api_response.json" =>
        given Codec[TwitterApiResponse.Urls] = deriveCodec[TwitterApiResponse.Urls]
        given Codec[TwitterApiResponse.Url] = deriveCodec[TwitterApiResponse.Url]
        given Codec[TwitterApiResponse.UserMentions] = deriveCodec[TwitterApiResponse.UserMentions]
        given Codec[TwitterApiResponse.Entities] = deriveCodec[TwitterApiResponse.Entities]
        given Codec[TwitterApiResponse.Entities1] = deriveCodec[TwitterApiResponse.Entities1]
        given Codec[TwitterApiResponse.User] = deriveCodec[TwitterApiResponse.User]
        given Codec[TwitterApiResponse.RetweetedStatus] = deriveCodec[TwitterApiResponse.RetweetedStatus]
        given Codec[TwitterApiResponse.RootInterface] = deriveCodec[TwitterApiResponse.RootInterface]
        Codec.of[List[TwitterApiResponse.RootInterface]]

    c.asInstanceOf[Codec[Product]]
  // format: ON

// `BorerCborModelBenchmark` with the Jackson-compatible settings (see `BorerCborJacksonCompat`)
class BorerCborJacksonCompatModelBenchmark
    extends AbstractBorerCborModelBenchmark(BorerCborJacksonCompat.encodingConfig):

  override protected lazy val cborCodec: Codec[Product] = BorerCborJacksonCompat.modelCodec(fileName)
