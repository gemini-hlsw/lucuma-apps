// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.web.server.config

import cats.effect.Resource
import cats.effect.Sync
import cats.syntax.all.*
import com.typesafe.config.ConfigFactory
import com.typesafe.config.ConfigObject
import com.typesafe.config.ConfigRenderOptions
import com.typesafe.config.ConfigValueFactory
import lucuma.core.enums.Site
import observe.model.config.SubsystemControlModes
import pureconfig.ConfigWriter
import pureconfig.module.catseffect.saveConfigToStreamF

import java.io.OutputStream
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import java.nio.file.attribute.PosixFilePermissions
import java.time.Instant
import scala.jdk.CollectionConverters.*
import scala.util.Try

/**
 * The `subsystems.conf` file that overrides the `observe-engine.subsystem-control-modes`
 * configuration. It is read at startup (see `WebServerLauncher`) and written by the Observe UI.
 */
object SubsystemControlModesFile:
  private val ConfigPath: String = "observe-engine.subsystem-control-modes"

  private val RenderOptions: ConfigRenderOptions =
    ConfigRenderOptions.defaults.setOriginComments(false).setComments(false).setJson(false)

  /** Location of the file, `<base>/conf/local/subsystems.conf`. */
  def path(base: Path): Path =
    base.resolve("conf").resolve("local").resolve("subsystems.conf")

  private def header(timestamp: Instant, user: String): String =
    s"""# Written by Observe on $timestamp by $user.
       |# Edit through the Observe UI (Subsystems dialog).
       |# Reserved for subsystem control modes. Instrument settings, such as their URLs, go in
       |# site.conf instead: this file is rewritten on every save from the UI.
       |""".stripMargin

  /**
   * Writes the modes of the subsystems of `site`, all of them explicitly, simulated ones included.
   * Other keys already in the file survive; the other site's subsystems are not written and fall
   * back to `base.conf`. The file is replaced atomically.
   */
  def write[F[_]: Sync](
    path:   Path,
    site:   Site,
    config: SubsystemControlModes,
    user:   String
  ): F[Unit] =
    val dir: Path = Option(path.getParent).getOrElse(Path.of("."))

    val root: F[ConfigObject] =
      Sync[F].blocking:
        val written: ConfigObject  =
          ConfigWriter[SubsystemControlModes].to(config) match
            case o: ConfigObject => o
            case other           => throw new IllegalStateException(s"Unexpected config value $other")
        val siteKeys: List[String] = SubsystemControlModes.fieldsFor(site).map(_.configKey)
        val filtered: ConfigObject =
          ConfigValueFactory.fromMap(
            siteKeys.map(k => k -> written.get(k).unwrapped).toMap.asJava
          )
        val base                   =
          if Files.exists(path) then ConfigFactory.parseFile(path.toFile) else ConfigFactory.empty
        base.withValue(ConfigPath, filtered).root

    val tmpFile: Resource[F, Path] =
      Resource.make(
        Sync[F].blocking:
          Files.createDirectories(dir)
          Files.createTempFile(dir, "subsystems", ".conf.tmp")
      )(tmp => Sync[F].blocking(Files.deleteIfExists(tmp)).void)

    def output(tmp: Path): Resource[F, OutputStream] =
      Resource.fromAutoCloseable(Sync[F].blocking(Files.newOutputStream(tmp)))

    tmpFile.use: tmp =>
      for
        rendered  <- root
        timestamp <- Sync[F].realTimeInstant
        _         <- output(tmp).use: os =>
                       Sync[F].blocking(
                         os.write(header(timestamp, user).getBytes(StandardCharsets.UTF_8))
                       ) >> saveConfigToStreamF(rendered, os, RenderOptions)
        _         <- Sync[F].blocking:
                       Try(
                         Files.setPosixFilePermissions(tmp, PosixFilePermissions.fromString("rw-r--r--"))
                       )
                       Files.move(
                         tmp,
                         path,
                         StandardCopyOption.ATOMIC_MOVE,
                         StandardCopyOption.REPLACE_EXISTING
                       )
      yield ()
