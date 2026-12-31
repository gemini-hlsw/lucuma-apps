import Dependencies.*
import Versions.*
import _root_.cats.effect.kernel.syntax.resource
import com.github.sbt.git.SbtGit.GitKeys.*
import org.scalajs.jsenv.nodejs.NodeJSEnv
import org.scalajs.linker.interface.ModuleSplitStyle
import org.typelevel.sbt.gha.PermissionValue
import org.typelevel.sbt.gha.Permissions
import sbt.Keys.*
import sbt.nio.file.FileTreeView

import scala.sys.process.*

import NativePackagerHelper.*

name := "lucuma-apps"

ThisBuild / githubWorkflowPublishTargetBranches := Seq(
  RefPredicate.StartsWith(Ref.Tag("v")),
  RefPredicate.Equals(Ref.Branch("main"))
)

ThisBuild / description        := "Lucuma Apps"
Global / onChangedBuildSource  := ReloadOnSourceChanges
ThisBuild / turbo              := true
ThisBuild / scalaVersion       := "3.10.1"
ThisBuild / crossScalaVersions := Seq("3.10.1")
ThisBuild / scalacOptions ++= Seq("-language:implicitConversions", "-explain-cyclic")
// Order/Hash derivation for large enums (e.g. ObservingModeSummary) exceeds the default of 32
ThisBuild / scalacOptions ++= Seq("-Xmax-inlines", "64")
ThisBuild / scalacOptions ++= Seq(
  // ScalablyTyped macros introduce deprecated methods, this silences those warnings
  "-Wconf:msg=linkingInfo in package scala.scalajs.runtime is deprecated:s"
)

ThisBuild / lucumaCssExts += "svg"

ThisBuild / resolvers := List(Resolver.mavenLocal)

// Gemini repository
ThisBuild / resolvers += "Gemini Repository".at(
  "https://github.com/gemini-hlsw/maven-repo/raw/master/releases"
)

// GitHub Packages needs a token even for public packages
ThisBuild / resolvers += "GitHub Packages".at("https://maven.pkg.github.com/gemini-hlsw/_")
ThisBuild / credentials ++= sys.env
  .get("GITHUB_TOKEN")
  .map(Credentials("GitHub Package Registry", "maven.pkg.github.com", "_", _))

ThisBuild / evictionErrorLevel := Level.Info

ThisBuild / githubWorkflowArtifactUpload := false // Necessary when disabling coverage.

// Required jobs for branch protection: Tests, plus building and linking Explore.
ThisBuild / lucumaRequiredCheckJobs := Seq("build", "explore-deploy")

// Files that cannot break a Scala or Scala.js test in this repo. The plugin ships only docs and
// editor config; everything repo-specific belongs here. Checked before `lucumaAffectedAlwaysPaths`,
// so an entry here always wins -- drop one to make those files trigger a full test run again.
ThisBuild / lucumaAffectedIgnorePaths ++= Seq(
  // bots: these change how PRs are handled, not what the code does
  ".mergify.yml",
  ".scala-steward.conf",
  ".github/renovate.json",
  // formatters and linters: the `lint` job and the CI check steps run regardless
  ".scalafmt.conf",
  ".scalafmt-common.conf",
  ".scalafix.conf",
  ".scalafix-common.conf",
  "**.prettierrc*",
  ".prettierignore",
  ".stylelintignore",
  "stylelint.config.mjs",
  // deployment concerns, not build inputs
  ".sopsrc",
  "**hasura/**",
  // bundler config: shapes the app build, never a test
  "**vite.config.*"
)

// Uncomment for local gmp testing
// ThisBuild / resolvers += "Local Maven Repository" at "file://"+Path.userHome.absolutePath+"/.m2/repository"

enablePlugins(GitBranchPrompt)

// Build JS module for deployment, only used for observe web client
val buildJsModule = taskKey[File]("Build JS module for deployment")

lazy val esModule = Seq(
  scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.ESModule) },
  Compile / fastLinkJS / scalaJSLinkerConfig ~= { _.withSourceMap(true) },
  Compile / fullLinkJS / scalaJSLinkerConfig ~= { _.withSourceMap(false) },
  // Small modules in dev keep each file (and its inline source map, as served by Vite)
  // small enough for browser devtools; a single FewestModules bundle reaches ~100MB
  // and crashes them (esp. Firefox) when the console is open.
  Compile / fastLinkJS / scalaJSLinkerConfig ~= (_.withModuleSplitStyle(
    ModuleSplitStyle.SmallModulesFor(List("explore", "observe", "lucuma"))
  )),
  Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withModuleSplitStyle(
    ModuleSplitStyle.FewestModules
  ))
)

//////////////
// Projects
//////////////

lazy val root = tlCrossRootProject.aggregate(
  schemas_model,
  schemas_testkit,
  schemas_tests,
  schemas_lib,
  schemas_navigate,
  ui_lib,
  ui_testkit,
  ui_tests,
  ui_css,
  ui_demo,
  explore_model,
  explore_modelTests,
  explore_common,
  explore_app,
  explore_workers,
  observe_web_server,
  observe_web_client,
  observe_server,
  observe_model,
  observe_ui_model,
  navigate_epics,
  navigate_stateengine,
  navigate_server,
  navigate_web_server,
  navigate_model
)

// BEGIN SCHEMAS

// For publishing packages to NPM
lazy val createNpmProject = taskKey[Unit]("Create NPM project, package.json and files")
lazy val npmPublish       = taskKey[Unit]("Run npm publish")

lazy val schemas_model =
  crossProject(JVMPlatform, JSPlatform)
    .crossType(CrossType.Pure)
    .in(file("schemas/model"))
    .settings(
      name := "lucuma-schemas-model",
      libraryDependencies ++=
        Circe.value ++
          CirceRefined.value ++
          Kittens.value ++
          LucumaCore.value ++
          LucumaOdbSchema.value ++
          LucumaItcClient.value ++
          LucumaRefined.value
    )

lazy val schemas_testkit =
  crossProject(JVMPlatform, JSPlatform)
    .crossType(CrossType.Pure)
    .in(file("schemas/testkit"))
    .dependsOn(schemas_model)
    .settings(
      name := "lucuma-schemas-testkit",
      libraryDependencies ++= LucumaCore.value ++ LucumaCoreTestkit.value ++ LucumaItcTestKit.value
    )

lazy val schemas_tests =
  crossProject(JVMPlatform, JSPlatform)
    .crossType(CrossType.Full)
    .in(file("schemas/tests"))
    .dependsOn(schemas_testkit)
    .settings(
      libraryDependencies ++=
        In(Test)(
          MUnit.value ++
            Discipline.value
        )
    )

lazy val schemas_lib =
  crossProject(JVMPlatform, JSPlatform)
    .crossType(CrossType.Pure)
    .in(file("schemas/lib"))
    .dependsOn(schemas_model)
    .enablePlugins(CluePlugin)
    .settings(
      name                          := "lucuma-schemas",
      libraryDependencies ++=
        CatsEffect.value ++
          In(Test)(
            Fs2Io.value ++
              MUnit.value ++
              MUnitCatsEffect.value
          ),
      Compile / clueSourceDirectory := (ThisBuild / baseDirectory).value / "schemas" / "lib" / "src" / "clue",
      // Include schema files in jar.
      Compile / unmanagedResourceDirectories += (Compile / clueSourceDirectory).value / "resources",
      // Publishes the GraphQL schemas of the apps in this repo, for clients outside of it.
      createNpmProject              := {
        val npmDir  = target.value / "npm"
        val rootDir = (ThisBuild / baseDirectory).value

        // Export name -> schema file. Add an entry here to publish another schema.
        val schemaFiles: List[(String, File)] = List(
          "navigate" -> rootDir / "navigate/web/server/src/main/resources/navigate.graphql"
        )

        val semVerWithPrerelease: String = // Just keep X.Y.Z from the latest tag
          gitDescribedVersion.value.getOrElse("0.0.0").takeWhile(c => c != '+' && c != '-') +
            "-" + version.value

        val schemaExports: String =
          schemaFiles
            .map { case (name, file) => s""""./$name": "./${file.getName}",""" }
            .mkString("\n    ")

        IO.write(
          npmDir / "package.json",
          s"""|{
             |  "name": "@gemini-hlsw/lucuma-apps-schemas",
             |  "version": "$semVerWithPrerelease",
             |  "type": "module",
             |  "license": "${licenses.value.head._1}",
             |  "exports": {
             |    "./package.json": "./package.json",
             |    $schemaExports
             |    "./*": "./*"
             |  },
             |  "repository": {
             |    "type": "git",
             |    "url": "git+https://github.com/gemini-hlsw/lucuma-apps.git"
             |  }
             |}
             |""".stripMargin
        )

        // Imports from the ODB schema point to the ODB schema npm package instead
        schemaFiles.foreach { case (_, file) =>
          IO.write(
            npmDir / file.getName,
            IO.read(file)
              .replace(
                "from \"lucuma/schemas/ObservationDB.graphql\"",
                "from \"@gemini-hlsw/lucuma-odb-schemas/odb\""
              )
          )
        }

        streams.value.log.info(s"Created NPM project in ${npmDir}")
      },
      npmPublish                    := npmPublishForDir("npm").value
    )
    .jsSettings(
      Test / scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))
    )

// Navigate's schema and the types shared by Navigate and its clients
lazy val schemas_navigate =
  crossProject(JVMPlatform, JSPlatform)
    .crossType(CrossType.Pure)
    .in(file("schemas/navigate"))
    .dependsOn(schemas_lib)
    .enablePlugins(CluePlugin)
    .settings(
      name                          := "lucuma-schemas-navigate",
      Compile / clueSourceDirectory := (ThisBuild / baseDirectory).value / "schemas" / "navigate" / "src" / "clue",
      // Include schema files in jar.
      Compile / unmanagedResourceDirectories += (Compile / clueSourceDirectory).value / "resources"
    )

// BEGIN UI

lazy val ui_lib =
  project
    .in(file("ui/lib"))
    .dependsOn(schemas_lib.js)
    .enablePlugins(ScalaJSPlugin)
    .settings(
      name := "lucuma-ui",
      libraryDependencies ++=
        Cats.value ++
          CatsTime.value ++
          Clue.value ++
          Kittens.value ++
          Mouse.value ++
          ScalaJsReact.value ++
          LucumaCore.value ++
          LucumaAgs.value ++
          LucumaReact.value ++
          LucumaPrimeStyles.value ++
          Monocle.value ++
          Crystal.value ++
          PPrint.value ++
          Fs2Dom.value ++
          Fs2Io.value ++
          Http4sCore.value ++
          Http4sCirce.value ++
          Http4sDom.value ++
          Http4sOtel4sClient.value ++
          Otel4s.value ++
          Otel4sSdk.value ++
          Otel4sSemconv.value ++
          Log4Cats.value ++
          CatsRetry.value ++
          Circe.value ++
          LucumaSsoFrontendClient.value
    )

lazy val ui_testkit =
  project
    .in(file("ui/testkit"))
    .dependsOn(ui_lib, schemas_testkit.js)
    .enablePlugins(ScalaJSPlugin)
    .settings(
      name := "lucuma-ui-testkit",
      libraryDependencies ++=
        LucumaCoreTestkit.value
    )

lazy val ui_tests =
  project
    .in(file("ui/tests"))
    .dependsOn(ui_testkit)
    .enablePlugins(ScalaJSPlugin)
    .settings(
      // Inputmask needs a DOM, so the tests run with jsdom installed as the Node globals.
      Test / jsEnv := new NodeJSEnv(
        NodeJSEnv
          .Config()
          .withArgs(
            List("--require", (baseDirectory.value / "src/test/js/jsdom-globals.cjs").toString)
          )
      ),
      libraryDependencies ++=
        In(Test)(
          LucumaCoreTestkit.value ++
            CatsEffectTestkit.value ++
            MUnitCatsEffect.value ++
            MUnit.value ++
            Discipline.value ++
            Log4CatsLogLevel.value
        )
    )
    .settings(commonModuleTest: _*)

lazy val ui_css = project
  .in(file("ui/css"))
  .dependsOn(ui_lib)
  .enablePlugins(LucumaCssPlugin)
  .settings(
    createNpmProject := {
      val _      = (Compile / lucumaCss).value
      val cssDir = target.value / "lucuma-css"
      IO.write(
        cssDir / "package.json",
        s"""|{
          |  "name": "@gemini-hlsw/lucuma-ui-css",
          |  "version": "${gitDescribedVersion.value.getOrElse("0.0.0")}",
          |  "license": "${licenses.value.head._1}",
          |  "repository": {
          |    "type": "git",
          |    "url": "git+https://github.com/gemini-hlsw/lucuma-ui.git"
          |  }
          |}
          |""".stripMargin
      )
      streams.value.log.info(s"Created NPM project in ${cssDir}")
    },
    npmPublish       := npmPublishForDir("lucuma-css").value
  )

lazy val ui_demo =
  project
    .in(file("ui/demo"))
    .enablePlugins(ScalaJSPlugin, LucumaCssPlugin)
    .dependsOn(ui_lib, ui_css)
    .settings(
      Compile / scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.ESModule) },
      Compile / fastLinkJS / scalaJSLinkerConfig ~= (_.withModuleSplitStyle(
        ModuleSplitStyle.FewestModules
      )),
      libraryDependencies ++=
        ScalaJsReact.value ++
          Log4CatsLogLevel.value ++
          LucumaReact.value,
      Keys.test := {}
    )

// BEGIN EXPLORE

lazy val exploreCommonSettings = lucumaGlobalSettings ++ Seq(
  scalacOptions ~= (_.filterNot(Set("-Vtype-diffs")))
)

lazy val exploreCommonLibSettings = Seq(
  libraryDependencies ++=
    Cats.value ++
      CatsEffect.value ++
      CatsRetry.value ++
      Circe.value ++
      Clue.value ++
      Crystal.value ++
      Fs2.value ++
      Http4sCore.value ++
      Kittens.value ++
      LucumaCore.value ++
      LucumaHorizons.value ++
      LucumaOdbSchema.value ++
      LucumaAgs.value ++
      LucumaItcClient.value ++
      Monocle.value ++
      Mouse.value ++
      Boopickle.value ++
      In(Test)(
        MUnit.value ++
          MUnitScalaCheck.value ++
          Discipline.value ++
          CatsTimeTestkit.value ++
          CatsEffectTestkit.value ++
          MUnitCatsEffect.value ++
          MonocleLaw.value
      ),
  // temporary? fix for upgrading to Scala 3.7
  libraryDependencies += "org.scala-lang" %% "scala3-library" % scalaVersion.value,
  testFrameworks += new TestFramework("munit.Framework")
)

lazy val exploreTestkitLibSettings = Seq(
  libraryDependencies ++= Discipline.value ++
    MonocleLaw.value ++
    CatsTimeTestkit.value ++
    CatsEffectTestkit.value ++
    LucumaCoreTestkit.value ++
    LucumaCatalogTestkit.value
)

lazy val exploreCommonJvmSettings = Seq(
  libraryDependencies ++=
    Fs2Io.value
)

lazy val exploreCommonJsLibSettings =
  exploreCommonLibSettings ++ Seq(
    libraryDependencies ++=
      ClueScalaJs.value ++
        Http4sDom.value ++
        Fs2Dom.value ++
        Log4Cats.value ++
        Log4CatsLogLevel.value ++
        ScalaCollectionContrib.value ++
        ScalaJsReact.value ++
        ScalaJSDom.value ++
        In(Test)(ScalaJsReactTest.value),
    dependencyOverrides ++= ScalaJsReact.value
  )

lazy val commonModuleTest = Seq(
  Test / scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) }
)

lazy val explore_model = project
  .in(file("explore/model"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(schemas_lib.js, ui_lib)
  .settings(exploreCommonSettings: _*)
  .settings(exploreCommonLibSettings: _*)
  .settings(exploreCommonJsLibSettings: _*)

lazy val explore_modelTestkit = project
  .in(file("explore/model-testkit"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(explore_model, schemas_testkit.js)
  .settings(exploreCommonSettings: _*)
  .settings(exploreCommonLibSettings: _*)
  .settings(exploreTestkitLibSettings: _*)
  .settings(commonModuleTest: _*)

lazy val explore_modelTests = project
  .in(file("explore/model-tests"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(explore_modelTestkit, ui_testkit % Test)
  .settings(exploreCommonSettings: _*)
  .settings(exploreCommonLibSettings: _*)
  .settings(commonModuleTest: _*)
  .settings(
    // The InputCodec laws run Inputmask, which needs a DOM: jsdom is installed as the Node globals.
    Test / jsEnv := new NodeJSEnv(
      NodeJSEnv
        .Config()
        .withArgs(
          List(
            "--require",
            ((ThisBuild / baseDirectory).value / "ui/tests/src/test/js/jsdom-globals.cjs").toString
          )
        )
    )
  )

lazy val explore_common = project
  .in(file("explore/common"))
  .dependsOn(
    explore_model,
    ui_lib,
    schemas_lib.js,
    explore_modelTestkit % Test,
    ui_testkit           % Test
  )
  .enablePlugins(ScalaJSPlugin, BuildInfoPlugin)
  .settings(exploreCommonSettings: _*)
  .settings(exploreCommonJsLibSettings: _*)
  .settings(commonModuleTest: _*)
  .settings(
    libraryDependencies ++=
      LucumaSsoFrontendClient.value ++
        LucumaCatalog.value ++
        LucumaReact.value ++
        Otel4s.value ++
        Otel4sSdk.value ++
        Otel4sSemconv.value ++
        ClueOtel4s.value ++
        Http4sOtel4sClient.value,
    buildInfoKeys    := Seq[BuildInfoKey](
      scalaVersion,
      sbtVersion,
      git.gitHeadCommit,
      "buildDateTime" -> System.currentTimeMillis()
    ),
    buildInfoPackage := "explore"
  )

lazy val explore_workers = project
  .in(file("explore/workers"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(explore_model, explore_common)
  .settings(exploreCommonSettings: _*)
  .settings(exploreCommonJsLibSettings: _*)
  .settings(exploreCommonLibSettings: _*)
  .settings(esModule: _*)
  .settings(
    // The workers bundle is imported once per worker (6 of them, uncached in dev),
    // so in dev keep it a single module: with SmallModulesFor each worker would
    // fetch ~3k modules on page load and Chrome runs out of network resources.
    // Keep the source map: without it, Vite generates its own identity map with
    // the full source embedded, nearly tripling the served size.
    Compile / fastLinkJS / scalaJSLinkerConfig ~= (_.withModuleSplitStyle(
      ModuleSplitStyle.FewestModules
    )),
    libraryDependencies ++= LucumaCatalog.value ++
      Http4sDom.value ++
      Log4Cats.value,
    Test / scalaJSLinkerConfig ~= {
      import org.scalajs.linker.interface.OutputPatterns
      _.withOutputPatterns(OutputPatterns.fromJSFile("%s.mjs"))
    }
  )

lazy val explore_app: Project = project
  .in(file("explore/app"))
  .dependsOn(explore_model, explore_common, explore_modelTestkit % Test)
  .enablePlugins(ScalaJSPlugin, LucumaCssPlugin, CluePlugin)
  .settings(exploreCommonSettings: _*)
  .settings(exploreCommonJsLibSettings: _*)
  .settings(esModule: _*)
  .settings(commonModuleTest: _*)
  .settings(
    libraryDependencies ++=
      GeminiLocales.value ++
        LucumaReact.value,
    // Node can't load the asset imports that Vite resolves, so tests stub them
    Test / jsEnv         := new NodeJSEnv(
      NodeJSEnv
        .Config()
        .withArgs(List("--require", (baseDirectory.value / "src/test/js/stub-assets.cjs").toString))
    ),
    // Build workers when you build explore
    Compile / fastLinkJS := (Compile / fastLinkJS)
      .dependsOn(explore_workers / Compile / fastLinkJS)
      .value,
    Compile / fullLinkJS := (Compile / fullLinkJS)
      .dependsOn(explore_workers / Compile / fullLinkJS)
      .value,
    buildJsModule        := {
      val jsFiles = (Compile / fullLinkJSOutput).value
      if (sys.env.getOrElse("POST_STAGE_CLEAN", "false").equals("true")) {
        println("Cleaning up...")
        // Remove coursier cache
        val coursierCacheDir = csrCacheDirectory.value
        sbt.IO.delete(coursierCacheDir)
      }
      jsFiles
    }
  )

// BEGIN OBSERVE

lazy val observeCommonSettings = Seq(
  Compile / packageDoc / mappings := Seq(),
  Compile / doc / sources         := Seq.empty,
  testFrameworks += new TestFramework("munit.Framework")
)

val checkOtelVersion = taskKey[Unit](
  "Fail if Versions.openTelemetry has drifted from what otel4s-oteljava declares."
)

lazy val observe_web_server = project
  .in(file("observe/web/server"))
  .dependsOn(observe_server)
  .dependsOn(observe_model.jvm % "compile->compile;test->test")
  .enablePlugins(BuildInfoPlugin)
  .settings(observeCommonSettings: _*)
  .settings(
    libraryDependencies ++=
      UnboundId.value ++
        LucumaSsoBackendClient.value ++
        JwtCore.value ++
        JwtCirce.value ++
        Http4sServer.value ++
        Log4CatsNoop.value ++
        Http4sJdkClient.value ++
        Http4sServer.value ++
        Otel4sOtelJava.value ++
        Http4sOtel4sServer.value ++
        LucumaCommonMiddleware.value ++
        LucumaOdbOtel.value ++
        PureConfig.value ++
        Logback.value ++
        JuliSlf4j.value,
    checkOtelVersion    := {
      val _ = update.value
      OtelCheck.declaredOtelVersion(
        csrCacheDirectory.value,
        otel4s,
        scalaBinaryVersion.value
      ) match {
        case Some(v) if v != openTelemetry =>
          sys.error(
            s"Versions.openTelemetry is $openTelemetry but otel4s-oteljava $otel4s " +
              s"declares $v. Set both to $v and move the io.opentelemetry pin in .scala-steward.conf."
          )
        case Some(_)                       => ()
        case None                          =>
          streams.value.log.warn("Could not read the otel4s-oteljava pom; skipping version check.")
      }
    },
    Compile / compile   := (Compile / compile).dependsOn(checkOtelVersion).value,
    // Supports launching the server in the background
    reStart / mainClass := Some("observe.web.server.http4s.WebServerLauncher")
  )
  .settings(
    buildInfoUsePackageAsPath := true,
    buildInfoKeys ++= Seq[BuildInfoKey](name, version, buildInfoBuildNumber),
    buildInfoOptions += BuildInfoOption.BuildTime,
    buildInfoObject           := "OcsBuildInfo",
    buildInfoPackage          := "observe.web.server"
  )

lazy val observe_ui_model = project
  .in(file("observe/web/client-model"))
  .dependsOn(ui_lib, schemas_lib.js, observe_model.js, ui_testkit % Test)
  .enablePlugins(ScalaJSPlugin)
  .settings(lucumaGlobalSettings: _*)
  .settings(
    libraryDependencies ++=
      Crystal.value ++
        LucumaCore.value ++
        Circe.value ++
        In(Test)(
          MUnit.value ++
            Discipline.value ++
            CrystalTestkit.value
        )
  )

lazy val observe_web_client = project
  .in(file("observe/web/client"))
  .dependsOn(ui_lib, schemas_lib.js, observe_model.js, observe_ui_model)
  .enablePlugins(ScalaJSPlugin, LucumaCssPlugin, CluePlugin, BuildInfoPlugin, NoPublishPlugin)
  .settings(lucumaGlobalSettings: _*)
  .settings(esModule: _*)
  .settings(
    Test / test      := {},
    libraryDependencies ++=
      Kittens.value ++
        Clue.value ++
        ClueScalaJs.value ++
        ClueOtel4s.value ++
        Fs2.value ++
        Http4sClient.value ++
        Http4sDom.value ++
        Crystal.value ++
        ScalaJsReact.value ++
        Cats.value ++
        CatsEffect.value ++
        LucumaReact.value ++
        Monocle.value ++
        LucumaCore.value ++
        Otel4s.value ++
        Log4CatsLogLevel.value,
    scalacOptions ~= (_.filterNot(Set("-Vtype-diffs"))),
    buildInfoKeys    := Seq[BuildInfoKey](
      scalaVersion,
      sbtVersion,
      git.gitHeadCommit,
      "buildDateTime" -> System.currentTimeMillis()
    ),
    buildInfoPackage := "observe.ui",
    Test / scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) }
  )
  .settings(
    buildJsModule / fileInputs += (Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value.toGlob,
    buildJsModule := {
      if ((Process("pnpm" :: "build" :: Nil, baseDirectory.value) !) != 0)
        throw new Exception("Error building web client")
      else
        baseDirectory.value / "deploy" // Must match directory declared in vite.config.mts
    },
    buildJsModule := buildJsModule.dependsOn(Compile / fullLinkJS).value
  )

lazy val observe_server = project
  .in(file("observe/server"))
  .dependsOn(schemas_lib.jvm, schemas_navigate.jvm)
  .dependsOn(observe_model.jvm % "compile->compile;test->test")
  .enablePlugins(BuildInfoPlugin, CluePlugin)
  .settings(observeCommonSettings: _*)
  .settings(
    libraryDependencies ++=
      Http4sCirce.value ++
        Http4sXml.value ++
        Log4Cats.value ++
        PPrint.value ++
        Clue.value ++
        ClueHttp4s.value ++
        ClueOtel4s.value ++
        CatsParse.value ++
        Acm.value ++
        GiapiScala.value ++
        Coulomb.value ++
        Http4sServer.value ++
        Http4sJdkClient.value ++
        PureConfig.value ++
        Monocle.value ++
        Circe.value ++
        CatsEffect.value ++
        LucumaCore.value ++
        Otel4s.value ++
        In(Test)(
          MUnit.value ++
            Log4CatsNoop.value ++
            LucumaCoreTestkit.value
        ),
    headerSources / excludeFilter := HiddenFileFilter || (file(
      "observe/server"
    ) / "src/main/scala/pureconfig/module/http4s/package.scala").getName
  )
  .settings(
    buildInfoUsePackageAsPath := true,
    buildInfoKeys ++= Seq[BuildInfoKey](name, version),
    buildInfoObject           := "OcsBuildInfo",
    buildInfoPackage          := "observe.server"
  )
  .settings(
    unmanagedSources / excludeFilter := (unmanagedSources / excludeFilter).value
      || (Compile / sourceDirectory).value + "/scala/observe/server/flamingos2/*"
      || (Compile / sourceDirectory).value + "/scala/observe/server/ghost/*"
      || (Compile / sourceDirectory).value + "/scala/observe/server/gnirs/*"
      || (Compile / sourceDirectory).value + "/scala/observe/server/gpi/*"
      || (Compile / sourceDirectory).value + "/scala/observe/server/gsaoi/*"
      || (Compile / sourceDirectory).value + "/scala/observe/server/nifs/*"
      || (Compile / sourceDirectory).value + "/scala/observe/server/niri/*"
  )

// Unfortunately crossProject doesn't seem to work properly at the module/build.sbt level
// We have to define the project properties at this level
lazy val observe_model = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("observe/model"))
  .settings(
    libraryDependencies ++=
      Mouse.value ++
        CatsTime.value ++
        Http4sCore.value ++
        Http4sCirce.value ++
        Http4sLaws.value ++
        LucumaOdbSchema.value ++
        Coulomb.value ++
        Monocle.value ++
        LucumaCore.value ++
        Circe.value ++
        In(Test)(
          MUnit.value ++
            CoulombTestkit.value ++
            Discipline.value ++
            CatsEffectLaws.value ++
            CatsEffectTestkit.value
        )
  )
  .jvmSettings(observeCommonSettings)
  .jsSettings(
    // And add a custom one
    libraryDependencies ++=
      JavaTimeJs.value
      // In(Test)(LucumaUITestkit.value),
  )

/**
 * Mappings common to applications, including configurations and web application.
 */
lazy val observeDeployedAppMappings = Seq(
  Universal / mappings ++= {
    val clientDir: File                         = (observe_web_client / buildJsModule).value
    val clientMappings: Seq[(File, String)]     =
      directory(clientDir).flatMap(path =>
        // Don't include environment confs, if present.
        if (path._2.endsWith(".conf.json")) None
        else Some(path._1 -> ("app/" + path._1.relativeTo(clientDir).get.getPath))
      )
    val siteConfigDir: File                     = (ThisProject / baseDirectory).value / "conf"
    val siteConfigMappings: Seq[(File, String)] = directory(siteConfigDir).map(path =>
      path._1 -> ("conf/" + path._1.relativeTo(siteConfigDir).get.getPath)
    )
    clientMappings ++ siteConfigMappings
  }
)

/**
 * Settings for Observe in Linux
 */
lazy val observeLinux = Seq(
  // User/Group for execution
  Linux / daemonUser     := "software",
  Linux / daemonGroup    := "software",
  Universal / maintainer := "Software Group <software@gemini.edu>",
  // This lets us build RPMs from snapshot versions
  Linux / name           := "Observe Server",
  Linux / version        :=
    (ThisBuild / version).value.replace("-SNAPSHOT", "").replace("-", "_").replace(" ", "")
)

/**
 * Project for the observe server app for development
 */
lazy val observe_deploy = project
  .in(file("observe/deploy"))
  .dependsOn(observe_web_server)
  .enablePlugins(LucumaDockerPlugin, JavaServerAppPackaging)
  .settings(observeDeployedAppMappings: _*)
  .settings(observeCommonSettings: _*)
  .settings(
    description          := "Observe Server",
    Docker / packageName := "gpp-obs",
    // Main class for launching
    Compile / mainClass  := Some("observe.web.server.http4s.WebServerLauncher"),
    dockerExposedPorts ++= Seq(9090, 9091), // Must match deployed app.conf web-server.port
    // Name of the launch script
    executableScriptName     := "observe-server",
    // Specify a different name for the config file
    bashScriptConfigLocation := Some("${app_home}/../conf/launcher.args"),
    bashScriptExtraDefines += """addJava "-Dlogback.configurationFile=${app_home}/../conf/$SITE/logback.xml""""
  )

// BEGIN NAVIGATE

lazy val navigateCommonSettings = Seq(
  // Workaround for https://github.com/sbt/sbt/issues/4109
  initialCommands += "jline.TerminalFactory.get.init\n",
  Compile / doc / scalacOptions ++= Seq(
    "-groups",
    "-sourcepath",
    (LocalRootProject / baseDirectory).value.getAbsolutePath,
    "-skip-packages",
    "scalaz",
    "-doc-title",
    "Gem",
    "-doc-version",
    version.value
  ),
  // Common libraries
  libraryDependencies ++= In(Test)(CatsTestkitScalaTest.value),
  // Don't build javadoc when we're packaging the docker image.
  Compile / packageDoc / mappings := Seq(),
  Compile / doc / sources         := Seq.empty,

  // We don't care to see updates about the scala language itself
  dependencyUpdatesFilter -= moduleFilter(name = "scala-library"),
  dependencyUpdatesFilter -= moduleFilter(name = "scala-reflect"),
  // Don't worry about stale deps pulled in by scala-js
  dependencyUpdatesFilter -= moduleFilter(organization = "org.eclipse.jetty"),
  // Don't worry about old ocs related dependencies
  dependencyUpdatesFilter -= moduleFilter(organization = "dom4j"),
  dependencyUpdatesFilter -= moduleFilter(organization = "net.sf.opencsv"),
  dependencyUpdatesFilter -= moduleFilter(organization = "commons-httpclient"),
  Test / testOptions += Tests.Argument(
    TestFrameworks.ScalaTest,
    "-l",
    "gem.test.Tags.RequiresNetwork"
  ), // by default, ignore network tests
  // Don't worry about monocle versions that start with the same prefix.
  dependencyUpdatesFilter -= moduleFilter(
    organization = "com.github.julien-truffaut",
    revision = sbt.io.GlobFilter(Versions.monocle.replace("-cats", "*"))
  ),
  testFrameworks += new TestFramework("munit.Framework")
)

lazy val navigate_epics = project
  .in(file("navigate/epics"))
  .settings(
    name                     := "navigate-epics",
    libraryDependencies ++=
      Cats.value ++
        CatsEffect.value ++
        Mouse.value ++
        Fs2.value ++
        EpicsCa.value ++
        LucumaCore.value ++
        In(Test)(
          MUnit.value ++
            MUnitCatsEffect.value ++
            LucumaCoreTestkit.value ++
            EpicsJca.value ++
            CatsLaws.value ++
            Discipline.value
        ),
    Test / parallelExecution := false
  )

lazy val navigate_stateengine = project
  .in(file("navigate/stateengine"))
  .settings(
    name := "navigate-stateengine",
    libraryDependencies ++=
      Cats.value ++
        CatsEffect.value ++
        Mouse.value ++
        Fs2.value ++
        In(Test)(
          MUnit.value ++
            MUnitCatsEffect.value ++
            CatsLaws.value
        )
  )

lazy val navigate_web_server = project
  .in(file("navigate/web/server"))
  .dependsOn(
    schemas_lib.jvm,
    navigate_server,
    navigate_model % "compile->compile;test->test"
  )
  .enablePlugins(BuildInfoPlugin, GitBranchPrompt)
  .settings(navigateCommonSettings: _*)
  .settings(
    name                := "navigate_web_server",
    libraryDependencies ++=
      Log4CatsNoop.value ++
        CatsEffect.value ++
        Log4Cats.value ++
        Http4sCirce.value ++
        Http4sJdkClient.value ++
        Http4sServer.value ++
        PureConfig.value ++
        JuliSlf4j.value ++
        Log4s.value ++
        Logback.value ++
        LucumaHorizons.value ++
        LucumaOdbBinding.value ++
        LucumaCommonMiddleware.value ++
        Grackle.value ++
        In(Test)(
          MUnit.value ++
            MUnitCatsEffect.value
        ),
    // Supports launching the server in the background
    reStart / mainClass := Some("navigate.web.server.http4s.WebServerLauncher"),
    // Don't include configuration files in the JAR. We want them outside, so they are editable.
    Compile / packageBin / mappings ~= {
      _.filterNot(f => f._1.getName.endsWith("logback.xml"))
    }
  )
  .settings(
    buildInfoUsePackageAsPath := true,
    buildInfoKeys ++= Seq[BuildInfoKey](name, version, buildInfoBuildNumber),
    buildInfoOptions += BuildInfoOption.BuildTime,
    buildInfoObject           := "OcsBuildInfo",
    buildInfoPackage          := "navigate.web.server"
  )

lazy val navigate_model = project
  .in(file("navigate/model"))
  .dependsOn(schemas_navigate.jvm)
  .enablePlugins(GitBranchPrompt)
  .settings(
    libraryDependencies ++=
      Mouse.value ++
        Http4sCore.value ++
        CatsTime.value ++
        Monocle.value ++
        LucumaCore.value ++
        Circe.value ++
        In(Test)(MUnit.value ++ Discipline.value)
  )

lazy val navigate_server = project
  .in(file("navigate/server"))
  .dependsOn(
    schemas_lib.jvm,
    navigate_epics,
    navigate_stateengine,
    navigate_model % "compile->compile;test->test"
  )
  .enablePlugins(CluePlugin)
  .settings(navigateCommonSettings: _*)
  .settings(
    libraryDependencies ++=
      CatsEffect.value ++
        Fs2.value ++
        Log4Cats.value ++
        Http4sCirce.value ++
        Clue.value ++
        ClueHttp4s.value ++
        LucumaSsoBackendClient.value ++
        LucumaCore.value ++
        LucumaHorizons.value ++
        Http4sClient.value ++
        In(Test)(
          MUnit.value ++
            MUnitCatsEffect.value ++
            CatsEffectTestkit.value ++
            LucumaCoreTestkit.value
        )
  )

lazy val navigateDeployedAppMappings = Seq(
  // Copy the resource directory, with customized configuration files, but first remove existing mappings.
  Universal / mappings ++= { // maps =>
    val siteConfigDir: File                     = (ThisProject / baseDirectory).value / "conf"
    val siteConfigMappings: Seq[(File, String)] = directory(siteConfigDir).map(path =>
      path._1 -> ("conf/" + path._1.relativeTo(siteConfigDir).get.getPath)
    )
    siteConfigMappings
  }
)

/**
 * Project for the navigate server app for development
 */
lazy val navigate_deploy = project
  .in(file("navigate/deploy"))
  .dependsOn(navigate_web_server)
  .enablePlugins(LucumaDockerPlugin, JavaServerAppPackaging)
  .settings(
    description              := "Navigate server",
    Docker / packageName     := "gpp-nav-server",
    // Main class for launching
    Compile / mainClass      := Some("navigate.web.server.http4s.WebServerLauncher"),
    // Name of the launch script
    executableScriptName     := "navigate-server",
    // Specify a different name for the config file
    bashScriptConfigLocation := Some("${app_home}/../conf/launcher.args"),
    bashScriptExtraDefines += """addJava "-Dlogback.configurationFile=${app_home}/../conf/$SITE/logback.xml"""",
    // Additional launch options, -J params will be added as jvm parameters
    Universal / javaOptions ++= Seq("-J-Xmx1024m", "-J-Xms256m")
  )
  .settings(navigateDeployedAppMappings: _*)
  .settings(navigateCommonSettings: _*)

// BEGIN ALIASES

def prettierCmd(fix: Boolean): String =
  s"pnpm exec prettier ${if (fix) "--write" else "--check"} ."

val cssDirs: List[String] = List(
  "explore/common/src/main/webapp/sass",
  "observe/web/client/src/main/webapp/styles",
  "ui/lib/src/main/resources/lucuma-css"
)

def styleLintCmds(fix: Boolean): List[String] = {
  val stylelintFixFlag = if (fix) "--fix " else ""
  cssDirs.map(dir => s"pnpm exec stylelint $stylelintFixFlag$dir")
}

def allLintCmds(fix: Boolean): List[String] =
  styleLintCmds(fix) :+ prettierCmd(fix)

def runCmds(cmds: List[String]): Unit =
  cmds.map(cmd => Process(s"echo <$cmd>") #&& Process(cmd)).reduceLeft(_ #&& _) ! match {
    case 0 => ()
    case n => throw new Exception(s"Lint failed, exit code $n")
  }

val lintCheck: TaskKey[Unit] = taskKey[Unit]("Lint style files")
lintCheck := runCmds(allLintCmds(fix = false))

val lintFix: TaskKey[Unit] = taskKey[Unit]("Fix style files")
lintFix := runCmds(allLintCmds(fix = true))

addCommandAlias(
  "fixImports",
  "; scalafix OrganizeImports; Test/scalafix OrganizeImports"
)

addCommandAlias(
  "fixAll",
  "; prePR; lintFix"
)

// Custom commands to facilitate web development
val startNavigateAllCommands = List(
  "navigate_web_server/reStart"
)
val stopNavigateAllCommands  = List(
  "navigate_web_server/reStop"
)

addCommandAlias("startNavigateAll", startNavigateAllCommands.mkString(";", ";", ""))
addCommandAlias("stopNavigateAll", stopNavigateAllCommands.mkString(";", ";", ""))

// BEGIN GITHUB ACTIONS

val pushCond: String                 = "github.event_name == 'push'"
val prCond: String                   = "github.event_name == 'pull_request'"
val mainCond: String                 = "github.ref == 'refs/heads/main'"
val notMainCond: String              = "github.ref != 'refs/heads/main'"
val geminiRepoCond: String           = "startsWith(github.repository, 'gemini')"
val isMergedCond: String             = "github.event.pull_request.merged == true"
def allConds(conds: String*): String = conds.mkString("(", " && ", ")")
def anyConds(conds: String*): String = conds.mkString("(", " || ", ")")

val herokuToken   = "HEROKU_API_KEY" -> "${{ secrets.HEROKU_API_KEY }}"
// Makes sbt-lucuma skip flaky-tagged MUnit tests on Scala.js, where MUnit can't read env vars.
val munitFlakyOk  = "MUNIT_FLAKY_OK" -> "${{ vars.MUNIT_FLAKY_OK }}"
// S3 bucket and CloudFront distribution serving explore-dev-cf.gemini.edu
val awsExploreDev = Map(
  "AWS_EXPLORE_DEV_BUCKET"        -> "${{ vars.AWS_EXPLORE_DEV_BUCKET }}",
  "AWS_EXPLORE_DEV_CLOUDFRONT_ID" -> "${{ vars.AWS_EXPLORE_DEV_CLOUDFRONT_ID }}"
)

ThisBuild / githubWorkflowGeneratedUploadSteps := Seq.empty
ThisBuild / githubWorkflowSbtCommand           := "sbt -v -J-Xmx6g -J-Xss8m"
ThisBuild / githubWorkflowEnv += herokuToken
ThisBuild / githubWorkflowEnv += munitFlakyOk
ThisBuild / githubWorkflowEnv ++= awsExploreDev

// id-token: write is needed for npm trusted publishing.
// contents: write (from defaultPermissive) is needed for dependency submission.
ThisBuild / githubWorkflowPermissions := Some(
  Permissions.Specify.defaultPermissive
    .withIdToken(PermissionValue.Write)
)

lazy val setupPnpmAndNode = List(
  WorkflowStep.Use(
    UseRef.Public("pnpm", "action-setup", "v6"),
    name = Some("Setup pnpm")
  ),
  WorkflowStep.Use(
    UseRef.Public("actions", "setup-node", "v6"),
    name = Some("Setup Node.js"),
    params = Map(
      "node-version" -> "24",
      "registry-url" -> "https://registry.npmjs.org",
      "cache"        -> "pnpm"
    )
  ),
  WorkflowStep.Run(
    List(
      """pnpm config set "//npm.fontawesome.com/:_authToken" "${{ secrets.FONTAWESOME_NPM_AUTH_TOKEN }}""""
    ),
    name = Some("Configure FontAwesome registry auth")
  )
)

// `pnpm fetch` pre-populates the store for all subprojects.
lazy val setupNodePnpmInstall =
  setupPnpmAndNode ++ List(
    WorkflowStep.Run(
      List("pnpm fetch"),
      name = Some("Populate pnpm store")
    ),
    WorkflowStep.Run(
      List("pnpm ci --offline"),
      name = Some("pnpm install")
    )
  )

lazy val dockerHubLogin =
  WorkflowStep.Run(
    List(
      "echo ${{ secrets.DOCKER_HUB_TOKEN }} | docker login --username nlsoftware --password-stdin"
    ),
    name = Some("Login to Docker Hub")
  )

lazy val sbtDockerPublishObserve =
  WorkflowStep.Sbt(
    List("clean", "observe_deploy/docker:publish"),
    name = Some("Build and Publish Observe Docker image")
  )

lazy val sbtDockerPublishNavigate =
  WorkflowStep.Sbt(
    List("clean", "navigate_deploy/docker:publish"),
    name = Some("Build and Publish Navigate Docker image")
  )

lazy val herokuRelease =
  WorkflowStep.Run(
    List(
      "pnpm install -g heroku",
      "heroku container:login",
      "docker tag noirlab/gpp-obs registry.heroku.com/${{ vars.HEROKU_APP_NAME_GN || 'observe-dev-gn' }}/web",
      "docker push registry.heroku.com/${{ vars.HEROKU_APP_NAME_GN || 'observe-dev-gn' }}/web",
      "heroku container:release web -a ${{ vars.HEROKU_APP_NAME_GN || 'observe-dev-gn' }} -v",
      "docker tag noirlab/gpp-obs registry.heroku.com/${{ vars.HEROKU_APP_NAME_GS || 'observe-dev-gs' }}/web",
      "docker push registry.heroku.com/${{ vars.HEROKU_APP_NAME_GS || 'observe-dev-gs' }}/web",
      "heroku container:release web -a ${{ vars.HEROKU_APP_NAME_GS || 'observe-dev-gs' }} -v"
    ),
    name = Some("Deploy and release app in Heroku")
  )

lazy val exploreSbtLink =
  WorkflowStep.Sbt(List("explore_app/buildJsModule"), name = Some("Link Explore"))

lazy val exploreNpmBuild = WorkflowStep.Run(
  List("pnpm explore build"),
  name = Some("Build Explore"),
  env = Map("NODE_OPTIONS" -> "--max-old-space-size=8192")
)

// https://frontside.com/blog/2020-05-26-github-actions-pull_request/#how-does-pull_request-affect-actionscheckout
lazy val overrideCiCommit = WorkflowStep.Run(
  List("""echo "CI_COMMIT_SHA=${{ github.event.pull_request.head.sha}}" >> $GITHUB_ENV"""),
  name = Some("override CI_COMMIT_SHA"),
  cond = Some(prCond)
)

lazy val exploreBundlemon = WorkflowStep.Use(
  UseRef.Public("lironer", "bundlemon-action", "v1"),
  name = Some("Run BundleMon"),
  params = Map(
    "bundlemon-args" -> s"""--config explore/.bundlemonrc.json --subProject "Explore""""
  )
)

// Deploys the Explore build to the S3 bucket and CloudFront distribution serving explore-dev.gemini.edu.
lazy val awsDeployDev = List(
  WorkflowStep.Use(
    UseRef.Public("aws-actions", "configure-aws-credentials", "v5"),
    name = Some("Configure AWS credentials"),
    cond = Some(mainCond),
    params = Map(
      "role-to-assume" -> "arn:aws:iam::463572454758:role/GeminiExploreGHOIDC",
      "aws-region"     -> "us-west-2"
    )
  ),
  WorkflowStep.Run(
    List(
      """./explore/deploy-aws.sh "$AWS_EXPLORE_DEV_BUCKET" "$AWS_EXPLORE_DEV_CLOUDFRONT_ID""""
    ),
    name = Some("Deploy dev app to AWS"),
    cond = Some(mainCond)
  )
)

lazy val recordExploreDeploymentMetadata = WorkflowStep.Run(
  List(
    "# Create a deployment record with commit SHA for tracking",
    """echo "Recording deployment: ${{ github.sha }} to Explore dev"""",
    """curl -X POST https://api.github.com/repos/${{ github.repository }}/deployments -H "Authorization: Bearer ${{ secrets.GITHUB_TOKEN }}" -H "Accept: application/vnd.github+json" -d '{ "ref": "${{ github.sha }}", "environment": "development", "description": "Explore deployment to dev", "auto_merge": false, "required_contexts": [], "task": "deploy:Explore" }' """
  ),
  name = Some("Record Explore deployment SHA"),
  cond = Some(mainCond)
)

lazy val recordObserveDeploymentMetadata = WorkflowStep.Run(
  List(
    "# Create a deployment record with commit SHA and docker tag for tracking",
    "# The image also carries the Heroku registry tags, so pick the noirlab one that is not 'latest'",
    """DOCKER_TAG=$(docker image inspect noirlab/gpp-obs:latest --format '{{join .RepoTags " "}}' | tr ' ' '\n' | grep '^noirlab/gpp-obs:' | grep -v ':latest$' | sed 's|.*:||' | head -1)""",
    """if [ -z "$DOCKER_TAG" ]; then echo "Could not determine the docker tag of noirlab/gpp-obs"; exit 1; fi""",
    """echo "Recording deployment: ${{ github.sha }} (image tag $DOCKER_TAG) to observe-dev"""",
    """curl -X POST https://api.github.com/repos/${{ github.repository }}/deployments -H "Authorization: Bearer ${{ secrets.GITHUB_TOKEN }}" -H "Accept: application/vnd.github+json" -d '{ "ref": "${{ github.sha }}", "environment": "development", "description": "Observe deployment to dev", "auto_merge": false, "required_contexts": [], "task": "deploy:Observe", "payload": { "docker_tag": "'"$DOCKER_TAG"'" } }' """
  ),
  name = Some("Record Observe deployment SHA")
)

ThisBuild / githubWorkflowBuildPreamble ++= setupNodePnpmInstall

// scalafix drops -Werror, so a compile after it recompiles everything. Run it last.
ThisBuild / githubWorkflowBuild ~= { steps =>
  val (scalafix, rest) = steps.partition(_.name.contains("Check scalafix lints"))
  rest ++ scalafix
}

// Explore is only built and deployed when the diff can actually reach it. `explore_app` sits at
// the bottom of the graph, so this also fires for ui_lib, schemas_lib and everything upstream.
ThisBuild / githubWorkflowAddedJobs += lucumaAffectedJob(
  WorkflowJob(
    "explore-deploy",
    "Build and deploy Explore",
    githubWorkflowJobSetup.value.toList :::
      setupNodePnpmInstall :::
      exploreSbtLink ::
      exploreNpmBuild ::
      overrideCiCommit ::
      exploreBundlemon ::
      awsDeployDev ::: List(recordExploreDeploymentMetadata),
    // Only 1 scalaVersion, so no need for matrix
    sbtStepPreamble = Nil,
    scalas = Nil,
    javas = githubWorkflowJavaVersions.value.toList.take(1),
    cond = Some(allConds(anyConds(mainCond, prCond), geminiRepoCond))
  ),
  explore_app,
  // reached only via `fastLinkJS`; can't be a dependsOn without merging the bundles
  explore_workers
)

// Only publish an image the merge could actually have changed.
ThisBuild / githubWorkflowAddedJobs += lucumaAffectedJob(
  WorkflowJob(
    "observe-deploy",
    "Build and publish Observe Docker image / Deploy to Heroku",
    githubWorkflowJobSetup.value.toList :::
      setupNodePnpmInstall :::
      dockerHubLogin ::
      sbtDockerPublishObserve ::
      herokuRelease ::
      recordObserveDeploymentMetadata ::
      Nil,
    scalas = List(scalaVersion.value),
    javas = githubWorkflowJavaVersions.value.toList.take(1),
    cond = Some(allConds(mainCond, geminiRepoCond))
  ),
  observe_deploy,
  // reached only via `buildJsModule`; can't be a dependsOn, it's Scala.js and this is JVM
  observe_web_client
)

ThisBuild / githubWorkflowAddedJobs += lucumaAffectedJob(
  WorkflowJob(
    "navigate-deploy",
    "Build and publish Navigate Docker image",
    githubWorkflowJobSetup.value.toList :::
      dockerHubLogin ::
      sbtDockerPublishNavigate ::
      Nil,
    scalas = List(scalaVersion.value),
    javas = githubWorkflowJavaVersions.value.toList.take(1),
    cond = Some(allConds(mainCond, geminiRepoCond))
  ),
  navigate_deploy
)

lazy val lintAllStep = WorkflowStep.Run(
  allLintCmds(fix = false),
  name = Some("Run linters")
)

ThisBuild / githubWorkflowAddedJobs +=
  WorkflowJob(
    "lint",
    "Run linters",
    githubWorkflowJobSetup.value.toList :::
      setupNodePnpmInstall :::
      lintAllStep ::
      Nil,
    scalas = List(scalaVersion.value),
    javas = githubWorkflowJavaVersions.value.toList.take(1),
    cond = Some(allConds(anyConds(mainCond, prCond), geminiRepoCond))
  )

// sbt-typelevel-ci hardcodes Java 11 (both the job's `javas` matrix and the baked-in
// `matrix.java == 'temurin@11'` cond on its Setup Java step) for its auto-added
// "validate-steward" job, but the scala-steward binary that coursier/setup-action
// installs is now built for a newer JVM (class file version 61 = Java 17), so that job
// fails with UnsupportedClassVersionError. Rebuild the job on Java 17 until the plugin
// catches up.
ThisBuild / githubWorkflowAddedJobs ~= { jobs =>
  jobs.map { job =>
    if (job.id == "validate-steward")
      WorkflowJob(
        "validate-steward",
        "Validate Steward Config",
        WorkflowStep.Checkout ::
          WorkflowStep.SetupJava(List(JavaSpec.temurin("17")), false) :::
          WorkflowStep.Use(
            UseRef.Public("coursier", "setup-action", "v1"),
            Map("apps" -> "scala-steward")
          ) ::
          WorkflowStep.Run(List("scala-steward validate-repo-config .scala-steward.conf")) :: Nil,
        scalas = List.empty,
        javas = List(JavaSpec.temurin("17"))
      )
    else job
  }
}

ThisBuild / githubWorkflowPublishPreamble ++= setupPnpmAndNode

ThisBuild / githubWorkflowPublish := Seq(
  WorkflowStep.Sbt(
    List("ui_css/npmPublish"),
    name = Some("NPM Publish"),
    cond = Some("startsWith(github.ref, 'refs/tags/v')")
  )
)

def npmPublishForDir(dir: String) = Def.task {
  val publishDir = target.value / dir

  val _ = createNpmProject.value
  Process(List("npm", "publish", "--tag", "latest"), publishDir).!!
  streams.value.log.info(s"Published NPM package from ${publishDir}")
}

// sbt-typelevel still emits `status-success`, which Mergify retires on 2027-02-24.
ThisBuild / mergifySuccessConditions ~= (_.map {
  case org.typelevel.sbt.mergify.MergifyCondition.Custom(c) =>
    org.typelevel.sbt.mergify.MergifyCondition.Custom(
      c.replace("status-success=", "check-success=")
    )
  case other                                                => other
})

ThisBuild / mergifyLabelPaths :=
  Map(
    "schemas"  -> baseDirectory.value / "schemas",
    "ui"       -> baseDirectory.value / "ui",
    "explore"  -> baseDirectory.value / "explore",
    "navigate" -> baseDirectory.value / "navigate",
    "observe"  -> baseDirectory.value / "observe"
  )

// Regenerates the stitched Navigate schema used by Navigate's clients, and the Clue code from it.
// Clue only regenerates code when the queries change, hence the `clueClean`.
addCommandAlias(
  "navigateSchemaGenerate",
  "navigate_web_server/Test/runMain navigate.web.server.http4s.RenderNavigateSchema; schemas_navigateJVM/clueClean; schemas_navigateJS/clueClean"
)
// Checks that the stitched Navigate schema is up to date with navigate.graphql
addCommandAlias("navigateSchemaCheck", "navigate_web_server/testOnly *NavigateSchemaSuite")
