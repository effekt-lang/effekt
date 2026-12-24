package effekt
package generator
package llvm

/**
 * What the generated code depends on in the architecture it is for.
 *
 * @param featureFlag       the flag of the includes with the runtime's part for this architecture (see rts.ll)
 * @param intrinsics        the prefix of the names of the intrinsics that access Effekt's stack in LLVM
 * @param integerArguments  how many integer words `effektcc` passes in registers
 * @param floatArguments    how many floating-point values `effektcc` passes in registers
 * @param returnedWords     how many words `%Return` has
 */
enum Architecture(
  val featureFlag: String,
  val intrinsics: String,
  val integerArguments: Int,
  val floatArguments: Int,
  val returnedWords: Int
) {
  case AArch64 extends Architecture("llvmAArch64", "llvm.aarch64.effekt.", 22, 32, 20)
  case X86_64 extends Architecture("llvmX86", "llvm.x86.effekt.", 11, 16, 12)
}
