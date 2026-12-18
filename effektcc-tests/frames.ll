; effektcc frames on Effekt's stack: x20 = StackValue at the top of the allocation, x21 = stack pointer.
%StackValue = type { i64, ptr, ptr, ptr, ptr }   ; rc, sp, limit (allocation start), prompt, rest

declare ptr @llvm.aarch64.effekt.get.stack()
declare void @llvm.aarch64.effekt.set.stack(ptr)
declare ptr @llvm.aarch64.effekt.get.sp()
declare void @llvm.aarch64.effekt.set.sp(ptr)
declare ptr @malloc(i64)
declare void @free(ptr)
declare ptr @memcpy(ptr, ptr, i64)
declare i32 @printf(ptr, ...)
declare i64 @llvm.ctlz.i64(i64, i1)

@grows = global i64 0
@one = global i64 1

; preserves every register but x16, x17; frame size in x16; the caller's return address is in x17
module asm ".globl _effekt_grow_stack"
module asm ".p2align 2"
module asm "_effekt_grow_stack:"
module asm "  stp x29, x30, [sp, #-16]!"
module asm "  mov x29, sp"
module asm "  stp x0, x1, [sp, #-16]!"
module asm "  stp x2, x3, [sp, #-16]!"
module asm "  stp x4, x5, [sp, #-16]!"
module asm "  stp x6, x7, [sp, #-16]!"
module asm "  stp x8, x9, [sp, #-16]!"
module asm "  stp x10, x11, [sp, #-16]!"
module asm "  stp x12, x13, [sp, #-16]!"
module asm "  stp x14, x15, [sp, #-16]!"
module asm "  stp x16, x17, [sp, #-16]!"
module asm "  stp d0, d1, [sp, #-16]!"
module asm "  stp d2, d3, [sp, #-16]!"
module asm "  stp d4, d5, [sp, #-16]!"
module asm "  stp d6, d7, [sp, #-16]!"
module asm "  mov x0, x20"
module asm "  mov x1, x21"
module asm "  mov x2, x16"
module asm "  bl _effektGrowStack"
module asm "  mov x20, x0"
module asm "  mov x21, x1"
module asm "  ldp d6, d7, [sp], #16"
module asm "  ldp d4, d5, [sp], #16"
module asm "  ldp d2, d3, [sp], #16"
module asm "  ldp d0, d1, [sp], #16"
module asm "  ldp x16, x17, [sp], #16"
module asm "  ldp x14, x15, [sp], #16"
module asm "  ldp x12, x13, [sp], #16"
module asm "  ldp x10, x11, [sp], #16"
module asm "  ldp x8, x9, [sp], #16"
module asm "  ldp x6, x7, [sp], #16"
module asm "  ldp x4, x5, [sp], #16"
module asm "  ldp x2, x3, [sp], #16"
module asm "  ldp x0, x1, [sp], #16"
module asm "  ldp x29, x30, [sp], #16"
module asm "  ret"

; moves the used part (frames and StackValue) to the top of an allocation of twice the needed size
define { ptr, ptr } @effektGrowStack(ptr %stack, ptr %sp, i64 %n) noinline {
  %g = load i64, ptr @grows
  %g1 = add i64 %g, 1
  store i64 %g1, ptr @grows
  %end = getelementptr %StackValue, ptr %stack, i64 1
  %e = ptrtoint ptr %end to i64
  %s = ptrtoint ptr %sp to i64
  %used = sub i64 %e, %s
  %need = add i64 %used, %n
  %lz = call i64 @llvm.ctlz.i64(i64 %need, i1 false)
  %bits = sub i64 64, %lz
  %cap = shl i64 1, %bits
  %new = call ptr @malloc(i64 %cap)
  %newEnd = getelementptr i8, ptr %new, i64 %cap
  %negUsed = sub i64 0, %used
  %newSp = getelementptr i8, ptr %newEnd, i64 %negUsed
  call ptr @memcpy(ptr %newSp, ptr %sp, i64 %used)
  %newStack = getelementptr %StackValue, ptr %newEnd, i64 -1
  %limitPtr = getelementptr %StackValue, ptr %stack, i64 0, i32 2
  %old = load ptr, ptr %limitPtr
  call void @free(ptr %old)
  %newLimitPtr = getelementptr %StackValue, ptr %newStack, i64 0, i32 2
  store ptr %new, ptr %newLimitPtr
  %r0 = insertvalue { ptr, ptr } undef, ptr %newStack, 0
  %r1 = insertvalue { ptr, ptr } %r0, ptr %newSp, 1
  ret { ptr, ptr } %r1
}

; non-tail recursion: n is live across the call
define effektcc i64 @sum(i64 %n) {
  %z = icmp eq i64 %n, 0
  br i1 %z, label %base, label %rec
base:
  ret i64 0
rec:
  %m = sub i64 %n, 1
  %r = call effektcc i64 @sum(i64 %m)
  %one = load volatile i64, ptr @one
  %n1 = mul i64 %n, %one
  %t = add i64 %r, %n1
  ret i64 %t
}

define effektcc i64 @fib(i64 %n) {
  %small = icmp ult i64 %n, 2
  br i1 %small, label %base, label %rec
base:
  ret i64 %n
rec:
  %a = sub i64 %n, 1
  %b = sub i64 %n, 2
  %x = call effektcc i64 @fib(i64 %a)
  %y = call effektcc i64 @fib(i64 %b)
  %r = add i64 %x, %y
  ret i64 %r
}

; many values live across a call, and a C call in between
define void @show(i64 %x) noinline {
  ret void
}
define effektcc double @mixed(i64 %n, double %d, i64 %a, i64 %b, i64 %c) {
  %z = icmp eq i64 %n, 0
  br i1 %z, label %base, label %rec
base:
  ret double %d
rec:
  call void @show(i64 %a)
  %m = sub i64 %n, 1
  %d2 = fmul double %d, 1.0
  %r = call effektcc double @mixed(i64 %m, double %d2, i64 %b, i64 %c, i64 %a)
  %s = add i64 %a, %b
  %s2 = add i64 %s, %c
  %f = sitofp i64 %s2 to double
  %t = fadd double %r, %f
  %t2 = fadd double %t, %d
  ret double %t2
}

; guaranteed tail calls between frames
define effektcc i64 @even(i64 %n, i64 %acc) {
  %z = icmp eq i64 %n, 0
  br i1 %z, label %done, label %next
done:
  %r = call effektcc i64 @sum(i64 %acc)
  ret i64 %r
next:
  %m = sub i64 %n, 1
  %a = add i64 %acc, 1
  %t = musttail call effektcc i64 @odd(i64 %m, i64 %a)
  ret i64 %t
}
define effektcc i64 @odd(i64 %n, i64 %acc) {
  %m = sub i64 %n, 1
  %x = call effektcc i64 @fib(i64 3)
  %a = add i64 %acc, %x
  %t = musttail call effektcc i64 @even(i64 %m, i64 %a)
  ret i64 %t
}

@fmt = private constant [64 x i8] c"sum %lld fib %lld mixed %.1f even %lld grows %lld sp %d\0A\00\00\00\00\00\00\00\00"

define i32 @main() {
  %sp0 = call ptr @llvm.stacksave.p0()
  %savedStack = call ptr @llvm.aarch64.effekt.get.stack()
  %savedSp = call ptr @llvm.aarch64.effekt.get.sp()
  %alloc = call ptr @malloc(i64 128)
  %end = getelementptr i8, ptr %alloc, i64 128
  %stack = getelementptr %StackValue, ptr %end, i64 -1
  %limitPtr = getelementptr %StackValue, ptr %stack, i64 0, i32 2
  store ptr %alloc, ptr %limitPtr
  call void @llvm.aarch64.effekt.set.stack(ptr %stack)
  call void @llvm.aarch64.effekt.set.sp(ptr %stack)
  %s = call effektcc i64 @sum(i64 1000000)
  %f = call effektcc i64 @fib(i64 25)
  %m = call effektcc double @mixed(i64 100000, double 0.5, i64 1, i64 2, i64 3)
  %e = call effektcc i64 @even(i64 1000, i64 0)
  %stackAfter = call ptr @llvm.aarch64.effekt.get.stack()
  %spAfter = call ptr @llvm.aarch64.effekt.get.sp()
  %balanced = icmp eq ptr %stackAfter, %spAfter
  call void @llvm.aarch64.effekt.set.stack(ptr %savedStack)
  call void @llvm.aarch64.effekt.set.sp(ptr %savedSp)
  %sp1 = call ptr @llvm.stacksave.p0()
  %same = icmp eq ptr %sp0, %sp1
  %ok = and i1 %same, %balanced
  %okInt = zext i1 %ok to i32
  %g = load i64, ptr @grows
  call i32 (ptr, ...) @printf(ptr @fmt, i64 %s, i64 %f, double %m, i64 %e, i64 %g, i32 %okInt)
  ret i32 0
}
declare ptr @llvm.stacksave.p0()
