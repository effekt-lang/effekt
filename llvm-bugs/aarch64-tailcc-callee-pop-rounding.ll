; AArch64: a `tailcc` callee pops its stack-argument area rounded up to 16 bytes, but the caller of a
; non-tail call reserves only the unrounded area and may put a spill slot in the rest.
;
;   clang -O2 -Wno-override-module -mllvm -reserve-regs-for-regalloc=X20,X21,X22,X23,X24,X25,X26,X27,X28 \
;     aarch64-tailcc-callee-pop-rounding.ll -o t && ./t
;   => sum = 0             (expected: sum = 3; the same at -O1 and -O3)
;
; @f takes 9 arguments, so 1 goes on the stack (8 bytes); it owns and pops 16. Its tail call to @g, which
; takes 2 stack arguments, writes both 8-byte slots. In @caller, %x stays in x19 and %y is spilled:
;
;   stp xzr, x1, [sp]      ; the stack argument at [sp], and %y spilled at [sp, #8], inside @f's 16 bytes
;   bl  _f                 ; @f's tail call writes -1 to [sp, #8]
;   sub sp, sp, #16
;   ...
;   ldr x8, [sp, #8]       ; reloads -1 as %y: 1 + (-1) + 0 = 0
;
; Reserving x20-x28 (as Effekt does) only forces the spill; without it, %y sits in a callee-saved register.
; Seen with LLVM 21.1.7 (Homebrew), arm64-apple-macosx, and in LTO builds linked by LLD 23.

; g: 10 arguments, 2 on the stack; stores the second one where it can be seen
@sink = global i64 0

define tailcc i64 @g(i64 %a0, i64 %a1, i64 %a2, i64 %a3, i64 %a4, i64 %a5, i64 %a6, i64 %a7, i64 %a8, i64 %a9) noinline {
  store volatile i64 %a9, ptr @sink
  ret i64 0
}

; f: 9 arguments, 1 on the stack
define tailcc i64 @f(i64 %a0, i64 %a1, i64 %a2, i64 %a3, i64 %a4, i64 %a5, i64 %a6, i64 %a7, i64 %a8) noinline {
  %r = musttail call tailcc i64 @g(i64 %a0, i64 %a1, i64 %a2, i64 %a3, i64 %a4, i64 %a5, i64 %a6, i64 %a7, i64 %a8, i64 -1)
  ret i64 %r
}

define tailcc i64 @caller(i64 %x, i64 %y) noinline {
  %r = call tailcc i64 @f(i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0)
  %s = add i64 %x, %y
  %t = add i64 %s, %r
  ret i64 %t
}

declare i32 @printf(ptr, ...)
@fmt = private constant [11 x i8] c"sum = %ld\0A\00"

define i32 @main() {
  %s = call tailcc i64 @caller(i64 1, i64 2)
  call i32 (ptr, ...) @printf(ptr @fmt, i64 %s)
  ret i32 0
}
