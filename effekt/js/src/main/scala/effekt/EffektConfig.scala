package effekt

import java.io.File

import kiama.util.{ Emitter, OutputEmitter }

trait EffektConfig {

  def output(): Emitter = new OutputEmitter

  def includes(): List[String] = List(
    "common",
    "js",
    ".")

  def backend(): Backend = Backend()

  def outputPath(): String = "out"

  def prelude(): List[String] = List(
    "effekt",
    "option",
    "partial",
    "stream",
    "control",
    "list",
    "result",
    "exception",
    "array",
    "char",
    "bytearray",
    "stringbuffer",
    "string",
    "ref"
  )

  def optimize() = true

  def maxInlineSize() = 50L
  def maxOnceInlineSize() = 5000L
  def maxCarryingInlineSize() = 100L

  def timed() = false

  def debug() = false

  /** The target attributes of generated LLVM functions: none, as no LLVM is built here. */
  def llvmTargetAttributes(): List[(String, String)] = Nil

  /** The integer registers that carry a `tailcc` function's arguments: unknown, as no LLVM is built here. */
  def llvmArgumentRegisters(): Int = 0
}
