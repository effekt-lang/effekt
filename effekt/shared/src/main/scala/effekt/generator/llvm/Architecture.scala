package effekt
package generator
package llvm

/**
 * What the generated code depends on in the architecture it is for.
 *
 * @param returnedWords how many words `%Return` has
 */
enum Architecture(val returnedWords: Int) {
  case AArch64 extends Architecture(20)
  case X86_64 extends Architecture(12)
}
