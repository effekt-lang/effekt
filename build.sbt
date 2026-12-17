import sbtcrossproject.CrossProject

import scala.sys.process.Process
import benchmarks._
import EffektVersion.effektVersion

// additional targets that can be used in sbt
lazy val deploy = taskKey[Unit]("Builds the jar and moves it to the bin folder")
lazy val generateLicenses = taskKey[Unit]("Analyses dependencies and downloads all licenses")
lazy val updateVersions = taskKey[Unit]("Update version in package.json and pom.xml")
lazy val install = taskKey[Unit]("Installs the current version locally")
lazy val assembleJS = taskKey[Unit]("Assemble the JS file in out/effekt.js")
lazy val assembleBinary = taskKey[Unit]("Assembles the effekt binary in bin/effekt")
lazy val generateDocumentation = taskKey[Unit]("Generates some documentation.")
lazy val bumpMinorVersion = taskKey[Unit]("Bumps the minor version number (used in CI).")
// custom test tasks for CI
lazy val testBackendJS = taskKey[Unit]("Run JavaScript backend tests")
lazy val testBackendChezCallCC = taskKey[Unit]("Run Chez-CallCC backend tests")
lazy val testBackendChezCPS = taskKey[Unit]("Run Chez-CPS backend tests")
lazy val testBackendChezMonadic = taskKey[Unit]("Run Chez-Monadic backend tests")
lazy val testBackendLLVM = taskKey[Unit]("Run LLVM backend tests")
lazy val testWindowsSmoke = taskKey[Unit]("Run the JavaScript backend tests checked on Windows")
lazy val testRemaining = taskKey[Unit]("Run all non-backend tests (internal tests) on effektJVM")
lazy val debugCompiler = settingKey[Boolean]("Enable compiler debugging")

lazy val noPublishSettings = Seq(
  publish := {},
  publishLocal := {},
)

lazy val commonSettings = Seq(
  scalaVersion := "3.9.0",
  semanticdbEnabled := true,
  scalacOptions ++= Seq(
    "-encoding", "utf8",
    "-deprecation",
    "-unchecked",
    // "-Xlint",
    // "-Xcheck-macros",
    "-Werror",
    // deriving `util.Docs` for enums with many cases (e.g. `source.Term`) exceeds the default of 32
    "-Xmax-inlines:64",
    // we can use scalafix's organize imports once the next Scala version is out.
    // https://github.com/scalacenter/scalafix/pull/1800
    // "-Wunused:imports",
    "-feature",
    "-language:existentials",
    "-language:higherKinds",
    "-language:implicitConversions",
  ),
  libraryDependencies ++= Seq(
    "org.scala-lang.modules" %%% "scala-xml" % "2.5.0"
  )
)

enablePlugins(ScalaJSPlugin)

lazy val replDependencies = Seq(
  "jline" % "jline" % "2.14.6",
  "org.rogach" %% "scallop" % "6.0.0",
)

lazy val lspDependencies = Seq(
  "org.eclipse.lsp4j" % "org.eclipse.lsp4j" % "1.0.0"
)

lazy val testingDependencies = Seq(
  "org.scala-sbt" %% "io" % "1.6.0" % Test,
  "org.scalameta" %% "munit" % "1.3.6" % Test
)

lazy val kiama: CrossProject = crossProject(JSPlatform, JVMPlatform).in(file("kiama"))
  .settings(commonSettings)
  .settings(noPublishSettings)
  .settings(
    name := "kiama"
  )
  .jvmSettings(
    libraryDependencies ++= (replDependencies ++ lspDependencies ++ testingDependencies),
    testFrameworks += new TestFramework("utest.runner.Framework")
  )

lazy val root = project.in(file("effekt"))
  .aggregate(effekt.js, effekt.jvm)
  .settings(noPublishSettings)
  .settings(Seq(
    Compile / run := (effekt.jvm / Compile / run).evaluated
  ))

lazy val effekt: CrossProject = crossProject(JSPlatform, JVMPlatform).in(file("effekt"))
  .settings(
    name := "effekt",
    version := effektVersion,
    debugCompiler := sys.props.get("debug").contains("true"),
    Compile / sourceGenerators += versionGenerator.taskValue
  )
  .settings(commonSettings)
  .dependsOn(kiama)
  // .enablePlugins(NativeImagePlugin)
  .jvmSettings(
    libraryDependencies ++= (replDependencies ++ lspDependencies ++ testingDependencies),

    // Test configuration
    // ------------------
    Test / parallelExecution := true,

    Test / watchTriggers += baseDirectory.value.toGlob / "libraries" / "**" / "*.effekt",

    // show duration of the tests
    Test / testOptions += Tests.Argument(TestFrameworks.MUnit, "-oD"),

    // disable tests for assembly to speed up build
    assembly / test := {},


    // Options to compile Effekt with native-image
    // -------------------------------------------
    //    nativeImageOptions ++= Seq(
    //      "--no-fallback",
    //      "--initialize-at-build-time",
    //      "--report-unsupported-elements-at-runtime",
    //      "-H:+ReportExceptionStackTraces",
    //      "-H:IncludeResourceBundles=jline.console.completer.CandidateListCompletionHandler",
    //      "-H:ReflectionConfigurationFiles=../../native-image/reflect-config.json",
    //      "-H:DynamicProxyConfigurationFiles=../../native-image/dynamic-proxies.json"
    //    ),


    // Assembling one big jar-file and packaging it
    // --------------------------------------------
    assembly / mainClass := Some("effekt.Main"),

    // Without this overwrite, sbt shows both Server and Main as main classes, but we do not use Server as an entrypoint.
    Compile / discoveredMainClasses := Seq("effekt.Main"),

    assembly / assemblyJarName := "effekt.jar",

    // there is a conflict between the two transitive dependencies "gson:2.11.0"
    // and "error_prone_annotations:2.27.0", so we need the merge strategy here for `sbt install`
    assembly / assemblyMergeStrategy := {
      case PathList("META-INF", "versions", "9", "module-info.class") => MergeStrategy.first
      case x =>
        val oldStrategy = (assembly / assemblyMergeStrategy).value
        oldStrategy(x)
    },

    // we use the lib folder as resource directory to include it in the JAR
    Compile / unmanagedResourceDirectories += (ThisBuild / baseDirectory).value / "libraries",

    Compile / unmanagedResourceDirectories += (ThisBuild / baseDirectory).value / "licenses",

    // cli flag so sbt doesn't crash when effekt does
    addCommandAlias("run", "runMain effekt.Main --no-exit-on-error"),

    addCommandAlias("debug", ";set debugCompiler := true ;compile"),
    addCommandAlias("release", ";set debugCompiler := false ;compile"),

    assembleBinary := {
      val jarfile = assembly.value

      // prepend shebang to make jar file executable
      val binary = (ThisBuild / baseDirectory).value / "bin" / "effekt"
      IO.delete(binary)

      // On Windows, the -S flag to env is not supported.
      // Hence we conditionally change the shebang based on the OS.
      // See https://github.com/effekt-lang/effekt/issues/16
      val osName = System.getProperty("os.name").toLowerCase
      val shebang =
        if (osName.contains("win"))
          "#! /usr/bin/env java -Xss32m -jar\n"
        else
          "#! /usr/bin/env -S java -Xss32m -jar\n"

      IO.write(binary, shebang)
      IO.append(binary, IO.readBytes(jarfile))
    },

    deploy := {
      generateLicenses.value
      updateVersions.value
      assembleBinary.value
    },

    install := {
      assembleBinary.value

      Process(s"${npm.value} pack").!!
      Process(s"${npm.value} install -g effekt-lang-effekt-${effektVersion}.tgz").!!
    },

    generateLicenses := {
      Process(s"${mvn.value} license:download-licenses license:add-third-party").!!

      val kiamaFolder = (ThisBuild / baseDirectory).value / "kiama"
      val licenseFolder = (ThisBuild / baseDirectory).value / "licenses"
      IO.copyFile(kiamaFolder / "LICENSE", licenseFolder / "kiama-license.txt")
      IO.copyFile(kiamaFolder / "README.md", licenseFolder / "kiama-readme.txt")
    },

    updateVersions := {
      Process(s"${npm.value} version ${effektVersion} --no-git-tag-version --allow-same-version").!!
      Process(s"${mvn.value} versions:set -DnewVersion=${effektVersion} -DgenerateBackupPoms=false").!!
    },

    bumpMinorVersion := {
      val versionPattern = """(\d+)\.(\d+)\.(\d+)""".r
      val newVersion = effektVersion match {
        case versionPattern(major, minor, patch) =>
          s"$major.${minor.toInt + 1}.0"
        case _ =>
          sys.error(s"Invalid version format: $effektVersion")
      }

      val versionFile = (ThisBuild / baseDirectory).value / "project" / "EffektVersion.scala"
      IO.write(versionFile,
        s"""// Don't change this file without changing the CI too!
           |import sbt.*
           |import sbt.Keys.*
           |object EffektVersion { lazy val effektVersion = "$newVersion" }
           |""".stripMargin)

      println(newVersion)
    },

    testBackendJS := {
      (Test / testOnly).toTask(
        " effekt.JavaScriptTests effekt.StdlibJavaScriptTests"
      ).value
    },

    testBackendChezCallCC := {
      (Test / testOnly).toTask(
        " effekt.ChezSchemeCallCCTests effekt.StdlibChezSchemeCallCCTests"
      ).value
    },

    testBackendChezCPS := {
      (Test / testOnly).toTask(
        " effekt.ChezSchemeCPSTests effekt.StdlibChezSchemeCPSTests"
      ).value
    },

    testBackendChezMonadic := {
      (Test / testOnly).toTask(
        " effekt.ChezSchemeMonadicTests effekt.StdlibChezSchemeMonadicTests"
      ).value
    },

    testBackendLLVM := {
      (Test / testOnly).toTask(
        " effekt.LLVMTests effekt.LLVMNoValgrindTests effekt.StdlibLLVMTests"
      ).value
    },

    testWindowsSmoke := Def.sequential(
      // Note: MUnit can apply only one `--tests` filter per run
      (Test / testOnly).toTask(""" effekt.JavaScriptTests -- --tests=.*examples[\\/]*casestudies.*"""),
      (Test / testOnly).toTask(""" effekt.JavaScriptTests -- --tests=.*examples[\\/]*neg[\\/]*coverage.*""")
    ).value,

    testRemaining := Def.taskDyn {
      val log = streams.value.log

      val allTests = (Test / definedTestNames).value.toSet

      // Explicit list of tests run separately (union of all testBackend targets)
      val separatedTests = Set(
        "effekt.JavaScriptTests",
        "effekt.StdlibJavaScriptTests",
        "effekt.ChezSchemeMonadicTests",
        "effekt.ChezSchemeCallCCTests",
        "effekt.ChezSchemeCPSTests",
        "effekt.StdlibChezSchemeMonadicTests",
        "effekt.StdlibChezSchemeCallCCTests",
        "effekt.StdlibChezSchemeCPSTests",
        "effekt.LLVMTests",
        "effekt.LLVMNoValgrindTests",
        "effekt.StdlibLLVMTests"
      )

      val remaining = allTests -- separatedTests

      if (remaining.isEmpty) {
        log.info("No remaining tests")
        Def.task { () }
      } else {
        log.info(s"Running ${remaining.size} internal test(s):")
        remaining.toSeq.sorted.foreach(t => log.info(s"  - $t"))
        (Test / testOnly).toTask(s" ${remaining.mkString(" ")}")
      }
    }.value,


    generateDocumentation := TreeDocs.replacer.value,
    Compile / sourceGenerators += TreeDocs.generator.taskValue,

    collectBenchmarks := benchmarks.collect.value,
    buildBenchmarks   := benchmarks.build.value,
    bench             := benchmarks.measure.value
  )
  .jsSettings(

    assembleJS := {
      (Compile / clean).value
      (Compile / compile).value
      val jsFile = (Compile / fullOptJS).value.data
      val outputFile = (ThisBuild / baseDirectory).value / "out" / "effekt.js"
      IO.copyFile(jsFile, outputFile)
    },

    scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) },

    libraryDependencies += "com.lihaoyi" %%% "utest" % "0.9.5" % "test",

    testFrameworks += new TestFramework("utest.runner.Framework"),

    // include all resource files in the virtual file system
    Compile / sourceGenerators += stdLibGenerator.taskValue
  )


lazy val platform = Def.task {
  val platformString = System.getProperty("os.name").toLowerCase
  if (platformString.contains("win")) "windows"
  else if (platformString.contains("mac")) "macos"
  else if (platformString.contains("linux")) "linux"
  else sys error s"Unknown platform ${platformString}"
}

lazy val npm = Def.task {
  if (platform.value == "windows") "npm.cmd" else "npm"
}

lazy val mvn = Def.task {
  if (platform.value == "windows") "mvn.cmd" else "mvn"
}

lazy val versionGenerator = Def.task {
  val sourceDir = (Compile / sourceManaged).value
  val sourceFile = sourceDir / "effekt" / "util" / "Version.scala"
  val debug = debugCompiler.value

  IO.write(sourceFile,
    s"""package effekt.util
       |
       |object Version {
       |  val effektVersion = \"${effektVersion}\"
       |  inline val DEBUG = $debug
       |}
       |""".stripMargin)

  Seq(sourceFile)
}

/**
 * This generator is used by the JS version of our compiler to bundle the
 * Effekt standard into the JS files and make them available in the virtual fs.
 */
lazy val stdLibGenerator = Def.task {

  val baseDir = (ThisBuild / baseDirectory).value / "libraries"
  val resources = baseDir.glob("common" || "js") ** "*.*"

  val sourceDir = (Compile / sourceManaged).value
  val sourceFile = sourceDir / "Resources.scala"

  if (!sourceFile.exists() || sourceFile.lastModified() < baseDir.lastModified()) {

    val virtuals = resources.get.map { file =>
      val filename = file.relativeTo(baseDir).get
      val content = IO.read(file).replace("$", "$$").replace("\"\"\"", "!!!MULTILINEMARKER!!!")
      s"""loadIntoFile(raw\"\"\"$filename\"\"\", raw\"\"\"$content\"\"\")"""
    }

    val scalaCode =
      s"""
package effekt.util
import effekt.util.paths._

object Resources {

  def loadIntoFile(filename: String, contents: String): Unit =
    file(filename).write(contents.replace("!!!MULTILINEMARKER!!!", "\\"\\"\\""))

  def load() = {
${virtuals.mkString("\n\n")}
  }
}
"""

    IO.write(sourceFile, scalaCode)
  }

  Seq(sourceFile)
}
