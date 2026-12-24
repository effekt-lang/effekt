package effekt
package generator
package llvm

/**
 * What the generated code depends on in the architecture it is for.
 *
 * @param featureFlag       the flag of the includes with the runtime's part for this architecture (see rts.ll)
 * @param intrinsics        the prefix of the names of the intrinsics that access Effekt's stack in LLVM
 * @param registerArguments how many integer words and how many floating-point values `effektcc` passes in registers,
 *                          if the generated code has to pass the others itself (see `splitArguments` in the
 *                          Transformer); none if LLVM does (see `effekt_more_arguments` in rts.S)
 * @param returnedWords     how many words `%Return` has
 */
enum Architecture(
  val featureFlag: String,
  val intrinsics: String,
  val registerArguments: Option[(Int, Int)],
  val returnedWords: Int
) {
  case AArch64 extends Architecture("llvmAArch64", "llvm.aarch64.effekt.", Some((22, 32)), 20)
  case X86_64 extends Architecture("llvmX86", "llvm.x86.effekt.", None, 12)
}
