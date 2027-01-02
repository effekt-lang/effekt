package effekt

import java.io.File
import sbt.io.IO

/** Tests that compare their output with a file, or update that file. Suites can run in parallel. */
trait CheckFileTests extends munit.FunSuite {

  // Use `EFFEKT_UPDATE_CHECKFILES=1 sbt testBackendJS` to update check files instead of failing (then review with `git diff`)
  def updateCheckFiles = sys.env.get("EFFEKT_UPDATE_CHECKFILES").nonEmpty

  /** The `mode` tells several outputs for the same file apart. */
  def assertCheckFile(checkfile: File, mode: String, obtained: String, expected: Option[String])(using munit.Location): Unit =
    if (updateCheckFiles) {
      CheckFiles.update(checkfile, getClass.getSimpleName, mode, obtained, expected).foreach { conflict => fail(conflict) }
    } else {
      assertNoDiff(obtained, expected.getOrElse { fail(s"Missing checkfile ${checkfile.getPath}") })
    }

  override def afterAll(): Unit =
    if (updateCheckFiles) CheckFiles.write(getClass.getSimpleName)
}

object CheckFiles {
  enum Kind { case Added, Updated }

  private case class Change(suite: String, kind: Kind, checkfile: File, content: String)

  private val written = java.util.concurrent.ConcurrentHashMap[File, (String, String)]()
  private val changes = java.util.concurrent.ConcurrentLinkedQueue[Change]()

  private def same(obtained: String, expected: String): Boolean = 
    munit.diff.Diff(obtained, expected).isEmpty

  /** Records `checkfile` unless it already says `obtained`, `write` writes it. Returns a conflict, if it occurred. */
  def update(checkfile: File, suite: String, mode: String, obtained: String, expected: Option[String]): Option[String] = {
    val writer = s"${suite} (${mode})"
    val content = obtained.replaceAll("\u001B\\[[;\\d]*m", "")
    val first = written.putIfAbsent(checkfile.getCanonicalFile, (writer, content))
    if (first != null && !same(content, first._2)) {
      Some(s"${writer} and ${first._1} disagree on ${checkfile.getPath}; it keeps the output of ${first._1}")
    } else {
      if (!expected.exists { e => same(content, e) }) {
        // keep the file's own ending, so that the diff shows only what the test compares
        val toWrite = expected.fold(content) { e => if (e.endsWith("\n")) content else content.replaceAll("\n+\\z", "") }
        changes.add(Change(suite, if (expected.isEmpty) Kind.Added else Kind.Updated, checkfile, toWrite))
      }
      None
    }
  }

  /** Note: we write the checkfiles only for a suite that ran to its end (and was not interrupted). */
  def write(suite: String): Unit =
    changedBy(suite).foreach { (kind, checkfile, content) =>
      IO.write(checkfile, content)
      println(s"${kind.toString.toLowerCase}: ${checkfile.getPath}")
    }

  private def changedBy(suite: String): List[(Kind, File, String)] = {
    import scala.jdk.CollectionConverters.*
    changes.asScala.toList.collect { case Change(`suite`, kind, checkfile, content) => (kind, checkfile, content) }.distinct.sortBy { (_, f, _) => f.getPath }
  }
}
