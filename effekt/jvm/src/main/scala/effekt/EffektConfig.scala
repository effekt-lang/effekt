package effekt

import java.io.File
import effekt.util.paths.file
import kiama.util.REPLConfig
import org.rogach.scallop.{ ScallopOption, fileConverter, fileListConverter, longConverter, stringConverter, stringListConverter }

class EffektConfig(args: Seq[String]) extends REPLConfig(args.takeWhile(_ != "--")) {
  // Print version information on `--version` and `--help`
  version(s"Effekt ${effekt.util.Version.effektVersion}")

  // Common
  // ------
  private val common = group("Common Options")

  val compile: ScallopOption[Boolean] = toggle(
    "compile",
    descrYes = "Compile the Effekt program to the backend specific representation",
    default = Some(false),
    prefix = "no-",
    group = common
  )

  val build: ScallopOption[Boolean] = toggle(
    "build",
    descrYes = "Compile the Effekt program and build a backend specific executable",
    default = Some(false),
    group = common
  )

  val outputPath: ScallopOption[File] = opt[File](
    "out",
    descr = "Path to write generated files to (defaults to ./out)",
    default = Some(new File("./out")),
    required = false,
    group = common
  )

  val includePath: ScallopOption[List[File]] = opt[List[File]](
    "includes",
    descr = "Path to consider for includes (can be set multiple times)",
    default = Some(List(new File("."))),
    noshort = true,
    group = common
  )

  val stdlibPath: ScallopOption[File] = opt[File](
    "lib",
    descr = "Path to the standard library to be used",
    required = false,
    group = common
  )

  val backend: ScallopOption[Backend[?]] = choice(
    choices = List("js", "js-web", "chez-callcc", "chez-cps", "chez-monadic", "llvm"),
    name = "backend",
    descr = "The backend that should be used",
    default = Some("js"),
    noshort = true,
    group = common
  ).map(Backend.backend)

  def runArgs(): Seq[String] = args.dropWhile(_ != "--").drop(1)

  // Advanced
  // --------
  private val advanced = group("Advanced Options")

  val llvmVersion: ScallopOption[String] = opt[String](
    "llvm-version",
    descr = "the llvm version that should be used to compile the generated programs (only necessary if backend is llvm, defaults to 18)",
    default = Some(sys.env.getOrElse("EFFEKT_LLVM_VERSION", "18")),
    noshort = true,
    group = advanced
  )

  val clangTarget: ScallopOption[String] = opt[String](
    "clang-target",
    descr = "Target triple to compile for with clang, for example for cross-compilation",
    noshort = true,
    group = advanced
  )

  val clangFlags: ScallopOption[List[String]] = opt[List[String]](
    "clang-flags",
    descr = "Additional argument for clang, for example --clang-flags=-lfoo to link a library found in LIBRARY_PATH or by --clang-flags=-L<dir> (can be set multiple times)",
    noshort = true,
    group = advanced
  )

  /** The target attributes of generated LLVM functions: those that clang gives C functions (see [[LLVMRunner.targetAttributes]]). */
  def llvmTargetAttributes(): List[(String, String)] = LLVMRunner.targetAttributes(this)

  /** The integer registers that carry a `tailcc` function's arguments on the target (see [[LLVMRunner.Target.argumentRegisters]]). */
  def llvmArgumentRegisters(): Int =
    clangTarget.toOption.map(LLVMRunner.Target(_)).getOrElse(LLVMRunner.defaultTarget).argumentRegisters

  val native: ScallopOption[Boolean] = toggle(
    "native",
    descrYes = "Optimize the executable for the native CPU. May break executable on other Devices. Only works for the LLVM backend",
    default = Some(false),
    group = advanced
  )

  val preludePath: ScallopOption[List[String]] = opt[List[String]](
    "prelude",
    descr = "Modules to be automatically imported in every file",
    default = None,
    noshort = true,
    group = advanced
  )

  val exitOnError: ScallopOption[Boolean] = toggle(
    "exit-on-error",
    descrYes = "Exit with non-zero exit code on error",
    default = Some(!repl() && !server()),
    noshort = true,
    prefix = "no-",
    group = advanced
  )

  val optimize: ScallopOption[Boolean] = toggle(
    "optimize",
    descrYes = "Run optimizations (in particular the inliner) when compiling programs",
    default = Some(true),
    short = 'O',
    prefix = "no-",
    group = advanced
  )

  val maxInlineSize: ScallopOption[Long] = opt(
    "max-inline-size",
    descr = "Maximum size (number of core tree-nodes) of a function considered by the inliner",
    default = Some(50L),
    noshort = true,
    group = advanced
  )
  val maxOnceInlineSize: ScallopOption[Long] = opt(
    "max-once-inline-size",
    descr = "Maximum size (number of core tree-nodes) of a function inlined for being used once; -1 for no limit",
    default = Some(5000L),
    noshort = true,
    group = advanced
  )
  val maxCarryingInlineSize: ScallopOption[Long] = opt(
    "max-carrying-inline-size",
    descr = "Maximum size (number of core tree-nodes) of a function inlined for carrying an operation to its handler",
    default = Some(100L),
    noshort = true,
    group = advanced
  )

  advanced.append(server)


  // Debugging
  // ---------
  private val debugging = group("Compiler Development")

  val showPrelude: ScallopOption[Boolean] = toggle(
    "show-prelude",
    descrYes = "Print modules to be automatically imported in every file",
    default = Some(false),
    noshort = true,
    prefix = "no-",
    group = debugging
  )

  val showIR: ScallopOption[Option[Stage]] = choice(
    choices = List("none", "core", "cps", "machine", "target"),
    name = "ir-show",
    descr = "The intermediate presentation that should be printed.",
    default = Some("none"),
    noshort = true,
    group = debugging
  ).map(s => Stage.values.find(_.toString.toLowerCase == s))

  debugging.append(showIR)

  val writeIRs: ScallopOption[Boolean] = toggle(
    "ir-write-all",
    descrYes = "Write all IRs to files in the output directory",
    default = Some(false),
    noshort = true,
    prefix = "no-",
    group = debugging
  )

  val showDocumentation: ScallopOption[Boolean] = toggle(
    "show-documentation",
    descrYes = "Show all documented statements as a JSON",
    default = Some(false),
    noshort = true,
    prefix = "no-",
    group = debugging
  )

  val writeDocumentation: ScallopOption[Boolean] = toggle(
    "write-documentation",
    descrYes = "Write all documented statements to a JSON in the output directory",
    default = Some(false),
    noshort = true,
    prefix = "no-",
    group = debugging
  )

  val time: ScallopOption[String] = choice(
    choices = Seq("text", "json"),
    name = "time",
    descr = "Measure the time spent in each compilation phase",
    required = false,
    group = debugging
  )

  lazy val valgrind = toggle(
    "valgrind",
    descrYes = "Execute files using valgrind",
    descrNo = "Don't execute files using valgrind",
    default = Some(false),
    noshort = true,
    prefix = "no-",
    group = debugging
  )

  /**
   * Tries to find the path to the standard library. Proceeds in the following
   * order:
   * 1) specified as part of the settings arg `lib`?
   * 2) specified in an environment variable `EFFEKT_LIB`
   * 3) relative to the current working directory
   * 4) relative to to the executed JAR file (effekt.jar)
   */
  def findStdLib: util.paths.File = {

    def backendStdLibPath(path: util.paths.File) =
      backend().runner.standardLibraryPath(path)

    // 1) in config?
    if (stdlibPath.isDefined) {
      return stdlibPath()
    }

    // 2) in PATH
    if (System.getenv.containsKey("EFFEKT_LIB")) {
      return System.getenv("EFFEKT_LIB")
    }

    // 3) in PWD
    val pwd = file(".")
    val localLib = backendStdLibPath(pwd)

    if ((localLib / "effekt.effekt").exists) {
      return localLib
    }

    // 4) next to Jar
    val jarPath = try {
      file(getClass.getProtectionDomain.getCodeSource.getLocation.toURI).parent
    } catch {
      case e: Throwable =>
        sys.error("Cannot find path to standard library")
    }

    val jarLib = backendStdLibPath(jarPath / "..")
    if ((jarLib / "effekt.effekt").exists) {
      return jarLib
    }

    sys.error("Cannot find path to standard library")
  }

  lazy val libPath: File = findStdLib.canonicalPath.toFile

  /** For a module: the directory it is found in and how it's named by the diagnostics. */
  case class IncludeRoot(dir: File, shown: String)

  def includes(): List[IncludeRoot] = {
    // the standard library's directories are named as `/libraries/`
    val libraries = libPath.toPath.getParent
    def library(dir: File) =
      IncludeRoot(dir, "/libraries/" + libraries.relativize(dir.toPath.normalize).toString.replace('\\', '/'))

    (libPath :: backend().runner.includes(libPath).map(_.toFile)).map(library) ++
      includePath().map { dir => IncludeRoot(dir, dir.toString) }
  }

  def prelude(): List[String] = preludePath.getOrElse(backend().runner.prelude)

  def requiresCompilation(): Boolean = !server()

  def interpret(): Boolean = !server() && !compile() && !build()

  def repl(): Boolean = filenames().isEmpty && !server() && !compile()

  def documenter(): Boolean = showDocumentation() || writeDocumentation()

  def timed(): Boolean = time.isSupplied && !server()

  validateFilesIsDirectory(includePath)

  // force some other configs manually to initialize them when compiling with native-image
  server; output; filenames
}
