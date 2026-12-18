; AArch64: after a call to a `tailcc` function that pops its stack arguments,
; the caller reads a spilled value from the wrong place.
;
;   clang -O0 -Wno-override-module aarch64-tailcc-callee-pop-spill.ll -o t && ./t
;   => sum = <garbage>     (expected: sum = 1; -O1 and -O2 print 1)
;
; @g takes 9 arguments, so one goes on the stack, and as a `tailcc` function it
; pops that 16-byte argument area itself. The code for @f is
;
;   sub sp, sp, #32
;   ...
;   str x8, [sp, #8]       ; spill %v0: inside the 16 bytes @g owns and pops
;   str x8, [sp]           ; the stack argument
;   bl  _g
;   ldr x8, [sp, #8]       ; reload before sp is readjusted: reads 16 bytes too high
;   sub sp, sp, #16
;
; So the spill slot overlaps the callee's argument area, and the reload comes before the
; readjustment. In a larger program the same reload-before-readjustment appears at -O1
; under full LTO.
; Seen with LLVM 21.1.7 (Homebrew), arm64-apple-macosx.

define tailcc i64 @g(i64 %a0, i64 %a1, i64 %a2, i64 %a3, i64 %a4, i64 %a5, i64 %a6, i64 %a7, i64 %a8) noinline {
  ret i64 0
}

define i64 @f(ptr %p) noinline {
  %q0 = getelementptr i64, ptr %p, i64 0
  %v0 = load i64, ptr %q0
  %r = call tailcc i64 @g(i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7, i64 8, i64 9)
  %s0 = add i64 %r, %v0
  ret i64 %s0
}

declare i32 @printf(ptr, ...)
@fmt = private constant [11 x i8] c"sum = %ld\0A\00"

define i32 @main() {
  %a = alloca [1 x i64]
  %e0 = getelementptr i64, ptr %a, i64 0
  store i64 1, ptr %e0
  %s = call i64 @f(ptr %a)
  call i32 (ptr, ...) @printf(ptr @fmt, i64 %s)
  ret i32 0
}
