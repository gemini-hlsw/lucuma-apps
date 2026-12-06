// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.web.server.http4s

import cats.effect.Async
import fs2.compression.Compression
import lucuma.graphql.routes.GraphQLRoutes
import org.http4s.HttpRoutes
import org.http4s.dsl.Http4sDsl
import org.http4s.server.middleware.GZip
import org.http4s.server.websocket.WebSocketBuilder2

class GraphQlRoutes[F[_]: {Async, Compression}](
  graphQLRoutes: GraphQLRoutes[F]
) extends Http4sDsl[F] {

  def service(wsb: WebSocketBuilder2[F]): HttpRoutes[F] =
    GZip(graphQLRoutes.routes(wsb))

}
