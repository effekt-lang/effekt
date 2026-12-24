package effekt

import effekt.context.Context
import effekt.util.messages.FatalPhaseError
import effekt.util.paths.{File, file}
import effekt.util.{getOrElseAborting, escape, OS, os}
import kiama.util.IO

/**
 * Ensure that when an executable is written, no process starts.
 * This is to get rid of the 'Text file busy.' flaky errors when testing.
 */
object Processes {
  import scala.sys.process.{BasicIO, Process, ProcessBuilder, ProcessIO}

  private val lock = new Object

  def writeExecutable(path: String, content: String): Unit =
    lock.synchronized { IO.createFile(path, content, executable = true) }

  def start(process: ProcessBuilder, io: ProcessIO): Process =
    lock.synchronized { process.run(io) }

  /** Like `process.!!`: the result is the stdout, throwing on nonzero exit */
  def output(process: ProcessBuilder): String = {
    val buffer = new StringBuffer
    val exitCode = start(process, BasicIO(false, buffer, None)).exitValue()
    if (exitCode == 0) buffer.toString else scala.sys.error(s"Nonzero exit value: $exitCode")
  }
}

/**
 * Interface used by [[Driver]] and [[EffektTests]] to run a compiled program.
 *
 * @tparam Executable the executable, as produced by [[BackendCompiler.compile]].
 */
trait Runner[Executable] {

  import scala.sys.process.*

  /**
   * Path to the standard library.
   *
   * @param root is the path of the Effekt compiler installation
   */
  def standardLibraryPath(root: File): File

  /**
   * File extension of generated files (e.g. "js", or "sml")
   */
  def extension: String

  /**
   * Additional includes the specific backend requires.
   *
   * @param stdlibPath is the path to the standard library
   */
  def includes(stdlibPath: File): List[File] = Nil

  /**
   * Modules this backend loads by default.
   *
   * Invariants:
   * - All imports of prelude modules have to be in the prelude as well.
   * - The order matters and should correspond to the topological ordering with respect to the imports, that is,
   * if module A depends on module B, then B should come before A.
   * - Furthermore, each module mentioned here must import the `effekt` module as its first import.
   */
  def prelude: List[String] = List("effekt", "option", "partial", "stream", "control", "list", "result", "exception", "array", "char", "bytearray", "stringbuffer", "string", "ref")

  /**
   * Creates a OS-specific script file that will execute the command when executed,
   * forwarding command line arguments.
   * `$SCRIPT_DIR` refers to the directory the script is in.
   *
   * @return the actual name of the generated script (might be `!= name`)
   */
  def createScript(name: String, command: String*): String = os match {
    case OS.POSIX =>
      val computeScriptDir =
        """# Determine the directory of the script
          |SCRIPT_DIR=$(dirname "$(realpath "$0")")
          |""".stripMargin
      Processes.writeExecutable(name, s"#!/bin/sh\n${computeScriptDir}\n${command.mkString(" ")} \"$$@\"")
      name
    case OS.Windows =>
      val computeScriptDir =
        """setlocal enabledelayedexpansion
          |
          |:: Get the directory of the batch file
          |set "SCRIPT_DIR=%~dp0"
          |
          |:: Remove trailing backslash
          |set "SCRIPT_DIR=%SCRIPT_DIR:~0,-1%"
          |""".stripMargin
      val batName = name + ".bat"
      // replace UNIX-style variables in command: $SCRIPT_DIR  -->  %SCRIPT_DIR%
      val cmd = command.mkString(" ").replaceAll("\\$([A-Za-z_][A-Za-z0-9_]*)", "%$1%")
      IO.createFile(batName, s"@echo off\r\n${computeScriptDir}\r\n${cmd} %*")
      batName
  }

  /**
   * Should check whether everything is installed for this backend
   * to run. Should return Right(()) if everything is ok and
   * Left(explanation) if something is missing.
   */
  def checkSetup(): Either[String, Unit]

  /**
   * Builds a given executable and returns the resulting path to the executable.
   */
  def build(executable: Executable)(using Context): Option[String]

  /**
   * Runs the executable (e.g. the main file) by calling the build function.
   */
  def eval(executable: Executable)(using C: Context): Unit = build(executable).foreach { execFile =>
    val valgrindArgs = Seq("--leak-check=full", "--undef-value-errors=no", "--quiet", "--log-file=valgrind.log", "--error-exitcode=1")
    val process = if (C.config.valgrind())
      Process("valgrind", valgrindArgs ++ (execFile +: Context.config.runArgs()))
    else
      Process(execFile, Context.config.runArgs())

    // Check if the output is a stdout one. TODO use a different method for tests and remove the default case
    val exitCode = C.config.output() match {
      case _: kiama.util.OutputEmitter =>
        Processes.start(process, BasicIO.standard(connectInput = true)).exitValue() // we are not capturing the output, so forward directly
      case outs =>
        Processes.start(process, BasicIO(true, new ProcessLogger {

          override def out(s: => String): Unit = {
            outs.emitln(s)
          }

          override def err(s: => String): Unit = System.err.println(s)

          override def buffer[T](f: => T): T = f

        })).exitValue()
    }

    if (exitCode != 0) {
      C.error(s"Process exited with non-zero exit code ${exitCode}.")
      if (C.config.valgrind()) C.error(s"Valgrind log:\n" ++ scala.io.Source.fromFile("valgrind.log").mkString)
    }
  }

  def canRunExecutable(command: String*): Boolean =
    try {
      Processes.start(Process(command), ProcessIO(out => (), in => (), err => ())).exitValue() == 0
    } catch { case _ => false }

  /**
   * Helper function to run an executable
   */
  def exec(command: String*)(using C: Context): Unit = try {
    C.config.output().emit(Processes.output(Process(command)))
  } catch {
    case FatalPhaseError(e) => C.report(e)
  }

  /**
   * Try running a handful of names for a system executable; returns the first successful name,
   * if any.
   */
  def discoverExecutable(progs0: List[String], args: Seq[String]): Option[String] = {
    def go(progs: List[String]): Option[String] = progs match {
      case prog :: progs =>
        try { Processes.output(Process(prog +: args)); Some(prog) }
        catch case ioe => go(progs)
      case _ => None
    }
    go(progs0)
  }
}

object JSNodeRunner extends Runner[String] {
  import scala.sys.process.Process

  val extension = "js"

  def standardLibraryPath(root: File): File = root / "libraries" / "common"

  override def includes(path: File): List[File] = List(path / ".." / "js")

  def checkSetup(): Either[String, Unit] =
    if canRunExecutable("node", "--version") then Right(())
    else Left("Cannot find nodejs. This is required to use the JavaScript backend.")

  /**
   * Creates an executable `.js` file besides the given `.js` file ([[path]])
   * and then returns the absolute path of the created executable.
   */
  def build(path: String)(using C: Context): Option[String] =
    val out = C.config.outputPath().getAbsolutePath
    val jsFilePath = (out / path).canonicalPath.escape
    val jsFileName = path.unixPath.split("/").last
    // create "executable" using shebang besides the .js file
    val jsScript = s"require('./${jsFileName}').main()"

    // Create a package.json that declares that the generated JavaScript files are CommonJS modules (rather than ES modules).
    // This is needed in case the user has set the global default to ES modules, for instance with a default ~/package.json file.
    // See https://github.com/effekt-lang/effekt/issues/834 for more details
    val packageJson = """{ "type": "commonjs" }"""
    val packageJsonFilePath = (out / "package.json").canonicalPath.escape
    IO.createFile(packageJsonFilePath, packageJson)

    os match {
      case OS.POSIX =>
        val shebang = "#!/usr/bin/env node"
        val jsScriptFilePath = jsFilePath.stripSuffix(s".$extension")
        Processes.writeExecutable(jsScriptFilePath, s"$shebang\n$jsScript")
        Some(jsScriptFilePath)

      case OS.Windows =>
        val jsMainFilePath = jsFilePath.stripSuffix(s".$extension") + "__main.js"
        val jsMainFileName = jsFileName.stripSuffix(s".$extension") + "__main.js"
        val exePath = jsFilePath.stripSuffix(s".$extension")
        IO.createFile(jsMainFilePath, jsScript)
        Some(createScript(exePath, "node", "$SCRIPT_DIR/" + jsMainFileName))
    }
}
object JSWebRunner extends Runner[String] {

  val extension = "js"

  def standardLibraryPath(root: File): File = root / "libraries" / "common"

  override def includes(path: File): List[File] = List(path / ".." / "js")

  def checkSetup(): Either[String, Unit] =
    Left("Running js-web code directly is not supported. Use `--compile` to generate a js file / `--build` to generate a html file.")

  /**
   * Creates an openable `.html` file besides the given `.js` file ([[path]])
   * and then errors out, printing it's path.
   */
  def build(path: String)(using C: Context): Option[String] =
    val out = C.config.outputPath().getAbsolutePath
    val jsFilePath = (out / path).unixPath
    val jsFileName = path.unixPath.split("/").last
    val htmlFilePath = jsFilePath.stripSuffix(s".$extension") + ".html"
    val mainName = "$" + jsFileName.stripSuffix(".js") + ".main"
    val htmlContent =
      s"""<!DOCTYPE html>
         |<html>
         |  <body>
         |    <script type="text/javascript" src="${jsFileName}"></script>
         |    <script type="text/javascript">
         |      window.onload=${mainName};
         |    </script>
         |    <div id="app"></div>
         |  </body>
         |</html>
         |""".stripMargin
    IO.createFile(htmlFilePath, htmlContent, false)

    C.info(s"Open file://${htmlFilePath} in your browser or include ${jsFilePath}.")
    None
}

trait ChezRunner extends Runner[String] {
  val extension = "ss"

  def standardLibraryPath(root: File): File = root / "libraries" / "common"

  def checkSetup(): Either[String, Unit] =
    if canRunExecutable("scheme", "--help") then Right(())
    else Left("Cannot find scheme. This is required to use the ChezScheme backend.")

  /**
   * Optimization level for Chez Scheme.
   *
   * Level 3: Maximum optimization, _disables runtime type checks_ in Chez!
   * Level 0: No optimization, all runtime checks enabled (better for debugging)
   */
  def optimizeLevel(using C: Context): Int =
    if C.config.optimize() && !C.config.debug() then 3 else 0

  /**
   * Creates an executable bash script besides the given `. ss` file ([[path]])
   * and returns the resulting absolute path.
   */
  def build(path: String)(using C: Context): Option[String] =
    val out = C.config.outputPath().getAbsolutePath
    val schemeFilePath = (out / path).canonicalPath.escape
    val exeScriptPath = schemeFilePath.stripSuffix(s".$extension")
    val schemeFileName = ("./" + (path.unixPath.split('/').last)).escape
    Some(createScript(exeScriptPath,
      "scheme",
      "--optimize-level", optimizeLevel.toString,
      "--script", "$SCRIPT_DIR/" + schemeFileName))
}

object ChezCPSRunner extends ChezRunner {
  override def includes(path: File): List[File] = List(
    path / ".." / "chez" / "common",
    path / ".." / "chez" / "cps"
  )
}

object ChezMonadicRunner extends ChezRunner {
  override def includes(path: File): List[File] = List(
    path / ".." / "chez" / "common",
    path / ".." / "chez" / "monadic")
}

object ChezCallCCRunner extends ChezRunner {
  override def includes(path: File): List[File] = List(
    path / ".." / "chez" / "common",
    path / ".." / "chez" / "callcc")
}

object LLVMRunner extends Runner[String] {

  val extension = "ll"

  def standardLibraryPath(root: File): File = root / "libraries" / "common"

  override def includes(path: File): List[File] = List(path / ".." / "llvm")

  lazy val clangCmd = discoverExecutable(List("clang-23", "clang-21", "clang-20", "clang-19", "clang-18", "clang"), List("--version"))

  case class Target(triple: String) {
    val arch: String = triple.takeWhile(_ != '-')
    def isAArch64: Boolean = arch == "aarch64" || arch == "arm64"
    def isX86_64: Boolean = arch == "x86_64" || arch == "amd64"
    def isDarwin: Boolean = triple.contains("-darwin") || triple.contains("-macos")
    def isWindows: Boolean = triple.contains("-windows") || triple.contains("-mingw")
    def architecture: generator.llvm.Architecture =
      if (isX86_64) generator.llvm.Architecture.X86_64 else generator.llvm.Architecture.AArch64
  }

  lazy val defaultTarget: Target = Target(clangCmd.flatMap { clang =>
    try Some(Processes.output(scala.sys.process.Process(Seq(clang, "-print-target-triple"))).trim) catch { case _: Exception => None }
  }.getOrElse(""))

  def target(using C: Context): Target = target(C.config)

  def target(config: EffektConfig): Target = config.clangTarget.toOption.map(Target(_)).getOrElse(defaultTarget)

  lazy val lldCmd = discoverExecutable(List("ld64.lld"), List("--version"))
  lazy val elfLldCmd = discoverExecutable(List("ld.lld"), List("--version"))

  private val targetAttributesCache = scala.collection.concurrent.TrieMap.empty[(Option[String], Boolean), List[(String, String)]]

  /**
   * The CPU and features (`"target-cpu"`, `"target-features"`) that clang gives a C function when it
   * compiles for the target and CPU of [[build]]. Generated functions carry them too: LLVM inlines a
   * function only into one whose CPU features include its own, so otherwise no C function, such as
   * one that an extern calls, is inlined into generated code.
   *
   * Empty if clang cannot be run.
   */
  def targetAttributes(config: EffektConfig): List[(String, String)] = {
    val target = config.clangTarget.toOption
    val native = config.native()
    targetAttributesCache.getOrElseUpdate((target, native), clangCmd.toList.flatMap { clang =>
      val cmd = Seq(clang, "-S", "-emit-llvm", "-x", "c", "-", "-o", "-") ++
        target.map(t => s"--target=$t") ++ (if (native) Seq("-march=native") else Nil)
      val probe = new java.io.ByteArrayInputStream("void effekt_target_probe(void) {}\n".getBytes("UTF-8"))
      val ir = try Processes.output(scala.sys.process.Process(cmd) #< probe) catch { case _: Exception => "" }
      List("target-cpu", "target-features").flatMap { key =>
        s""""$key"="([^"]*)"""".r.findFirstMatchIn(ir).map(m => key -> m.group(1))
      }
    })
  }

  def checkSetup(): Either[String, Unit] =
    clangCmd.getOrElseAborting { return Left("Cannot find clang. This is required to use the LLVM backend.") }
    Right(())

  def runtimeArgs(using C: Context): Seq[String] = Seq("-lm") ++ libuvArgs

  def libuvArgs(using C: Context): Seq[String] =
    val OS = System.getProperty("os.name").toLowerCase
    val prefix = OS match {
      case os if os.contains("mac")   => Some("/opt/homebrew")
      case os if os.contains("linux") => Some("/usr/local")
      case os => None
    }
    if (prefix.isEmpty) C.warning(s"Cannot find libuv on ${OS}; please use --clang-flags=-L<dir> and --clang-flags=-I<dir> to point clang to it.")
    prefix.toSeq.flatMap { p => Seq(s"-L${p}/lib", s"-I${p}/include") } :+ "-luv"

  def useLTO(using C: Context): Boolean =
    !C.config.debug() && !C.config.valgrind() && C.config.optimize()

  /**
   * LLVM's x86_64 shrink-wrapping does not account for the return-address adjustment of guaranteed tail calls:
   * a `tailcc` function with one tail call that must move its return address (the callee takes more stack arguments)
   * and one that need not can leave the stack pointer unbalanced on the second path. Sigh.
   */
  def disableShrinkWrapping(using C: Context): Seq[String] =
    val option = "-enable-shrink-wrap=false"
    // under LTO, code is generated by the linker, and clang does not forward `-mllvm` to it, so we have to do it ourselves...
    val linkerOpts = if (!useLTO) {
      Seq()
    } else if (target.isDarwin) {
      Seq(s"-Wl,-mllvm,${option}")
    } else if (target.isWindows) {
      Seq() // shrink-wrapping is already off
    } else {
      Seq(s"-Wl,-plugin-opt=${option}")
    }
    Seq("-mllvm", option) ++ linkerOpts

  // x20 and x21 hold the stack and its stack pointer (see `effektcc` and its intrinsics); on x86-64, r14 and r15 do
  def reserveCalleeSavedRegisters(using C: Context): Seq[String] =
    val option =
      if (target.isAArch64) "-reserve-regs-for-regalloc=X20,X21"
      else if (target.isX86_64) "-x86-reserve-effekt-stack"
      else return Seq()
    if (!useLTO) {
      Seq("-mllvm", option)
    } else if (target.isDarwin) {
      // under LTO, code is generated by the linker (see `disableShrinkWrapping`)
      Seq("-Xlinker", "-mllvm", "-Xlinker", option)
    } else {
      Seq("-Xlinker", s"-plugin-opt=$option")
    }

  /**
   * As of #1524, the sharer/eraser of a return address are stored right before its code (`frameDescriptor` in the LLVM Transformer).
   * However, the `ld64` in nixpkgs used by default splits them for functions it deems cold, and thus miscompiles them.
   * Therefore, we use LLD on MacOS.
   */
  def linkWithLLD(using C: Context): Seq[String] = {
    // under LTO, the linker generates the code, so it has to be the one built with `effektcc`
    if (target.isX86_64 && !target.isDarwin && useLTO) elfLldCmd match {
      case Some(_) => return Seq("-fuse-ld=lld")
      case None =>
        C.warning("Cannot find LLD (ld.lld)! Linking with clang's default linker, which needs a plugin from the LLVM with `effektcc`.")
        return Seq()
    }
    if (!target.isDarwin) return Seq()

    lldCmd match {
      case Some(_) if useLTO && target.isAArch64 =>
        // when using LTO, pass the `cpu` flag, otherwise LLD generates code for a generic CPU...
        val cpu = if (C.config.native()) "native" else "apple-m1" // M1 is the lowest possible bound
        Seq("-fuse-ld=lld", "-Xlinker", "-mllvm", "-Xlinker", s"-mcpu=$cpu")
      case Some(_) => Seq("-fuse-ld=lld")
      case None =>
        C.warning("Cannot find LLD (ld64.lld)! Linking with clang's default linker, which may cause a crash at run time. Please install LLD.")
        Seq()
    }
  }

  /**
   * Compile the LLVM source file (`<...>.ll`) to an executable
   *
   * Requires LLVM and GCC to be installed on the machine.
   * Assumes [[path]] has the format "SOMEPATH.ll".
   */
  override def build(path: String)(using C: Context): Option[String] =

    val out = C.config.outputPath()
    val basePath = (out / path.stripSuffix(".ll")).unixPath
    val llPath  = basePath + ".ll"
    val bcPath  = basePath + ".bc"
    def missing(cmd: String) = C.abort(s"Cannot find ${cmd}. This is required to use the LLVM backend.")
    val clang = clangCmd.getOrElse(missing("clang"))

    val clangMainFile = (C.config.libPath / ".." / "llvm" / "main.c").unixPath
    val clangAsmFile = (C.config.libPath / ".." / "llvm" / "rts.S").unixPath
    val executableFile = basePath

    var clangArgs = Seq(clang, llPath, clangMainFile, clangAsmFile, "-Wno-override-module", "-o", executableFile)
      ++ C.config.clangTarget.toOption.map(t => s"--target=$t")

    if (C.config.native()) {
      clangArgs ++= Seq("-march=native")
    }

    if (C.config.debug()) {
      clangArgs ++= Seq("-g", "-Wall", "-Wextra", "-Werror")
    }

    if (C.config.valgrind()) {
      clangArgs ++= Seq("-Og", "-g")
    } else if (C.config.debug()) {
      // these can only be used without valgrind
      clangArgs ++= Seq("-fsanitize=address,undefined", "-fstack-protector-all")
    }

    if (target.isX86_64 && (target.isWindows || target.isDarwin)) {
      C.abort(s"The LLVM backend does not support ${target.triple}: on x86-64 it supports Linux only.")
    }
    if (target.triple.isEmpty) C.warning("Cannot determine clang's target triple: using no target-specific options.")
    clangArgs ++= disableShrinkWrapping
    clangArgs ++= reserveCalleeSavedRegisters
    clangArgs ++= linkWithLLD

    if (useLTO) {
      clangArgs ++= Seq("-O3", "-flto=full")
    }

    // note: `--clang-flags` go last: a library must come after objects using it
    clangArgs ++= runtimeArgs ++ C.config.clangFlags.getOrElse(Nil)

    exec(clangArgs*)

    Some(executableFile)
}
