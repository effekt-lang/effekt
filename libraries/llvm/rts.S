// The runtime's routines in assembly, for AArch64 (Mach-O and ELF) and x86-64 (ELF). The protocols they take part
// in (switching stacks, entering Effekt code from C) are described in rts.ll.

#ifdef __APPLE__
#define SYMBOL(name) _##name
#define LOCAL(name) L##name
#else
#define SYMBOL(name) name
#define LOCAL(name) .L##name
#endif

#if defined(__aarch64__)

.text

// effekt_switch(stack, function, ...): see "Switching stacks" in rts.ll
.globl SYMBOL(effekt_switch)
.p2align 2
SYMBOL(effekt_switch):
  str x21, [x20, #8]
  mov x16, x20
  mov x20, x22
  ldr x21, [x22, #8]
  mov x22, x16
  br x23

// abort: effekt_abort_switch(stack, mark, left, function, ...) makes `stack` the current stack with
// stack pointer `mark`, without saving the stack pointer of the stack it leaves, and goes on with
// function(stack, mark, left, function, ...). `left` is the stack it leaves if `abort` erased it, else null:
// the function frees it (see `abort`).
.globl SYMBOL(effekt_abort_switch)
.p2align 2
SYMBOL(effekt_abort_switch):
  mov x20, x22
  mov x21, x23
  br x25

// the return address at the bottom of a stack
.p2align 2
  .quad SYMBOL(effekt_frame_bottom) - SYMBOL(effekt_stack_bottom)
  .quad SYMBOL(effekt_frame_bottom) - SYMBOL(effekt_stack_bottom)
.globl SYMBOL(effekt_stack_bottom)
SYMBOL(effekt_stack_bottom):
  brk #1

// try: effekt_try(body, ...) pushes the return address `effekt_try_return`, the frame of an abortive
// reset, and goes on with body(body, ...). The body returns through it, and so does an abort, which sets
// the stack pointer to it after erasing the frames above it (see `abort`): it returns to after the call of
// effekt_try. Its frame is empty: it only drops the slot of its own return address, where a return leaves
// the stack pointer. An abort replaces its return address by `effekt_try_stop`, which returns the same way
// and whose eraser returns, so the erasing stops there. The caller's limit check leaves room for its return
// address (see AArch64EffektFrames.cpp).
.globl SYMBOL(effekt_try)
.p2align 2
SYMBOL(effekt_try):
  adr x16, LOCAL(effekt_try_return)
  str x16, [x21, #-8]!
  br x22

.p2align 3
  .quad SYMBOL(effekt_frame_try_share) - LOCAL(effekt_try_return)
  .quad SYMBOL(effekt_frame_try_erase) - LOCAL(effekt_try_return)
LOCAL(effekt_try_return):
  ldr x16, [x21, #8]!
  br x16

.p2align 2
SYMBOL(effekt_frame_try_share):
  ldr x1, [x0], #8
  ldur x2, [x1, #-16]
  add x1, x1, x2
  br x1

.p2align 2
SYMBOL(effekt_frame_try_erase):
  ldr x1, [x0], #8
  ldur x2, [x1, #-8]
  add x1, x1, x2
  br x1

.p2align 3
  .quad SYMBOL(effekt_frame_try_share) - SYMBOL(effekt_try_stop)
  .quad SYMBOL(effekt_frame_bottom) - SYMBOL(effekt_try_stop)
.globl SYMBOL(effekt_try_stop)
SYMBOL(effekt_try_stop):
  ldr x16, [x21, #8]!
  br x16

// effekt_enter(stack, function, ...): C enters Effekt code, see "Entering Effekt code from C, and leaving it" in
// rts.ll. Effekt code leaves sp alone, so effekt_exit finds what is saved here at sp.
.globl SYMBOL(effekt_enter)
.p2align 2
SYMBOL(effekt_enter):
  stp x29, x30, [sp, #-160]!
  stp x19, x20, [sp, #16]
  stp x21, x22, [sp, #32]
  stp x23, x24, [sp, #48]
  stp x25, x26, [sp, #64]
  stp x27, x28, [sp, #80]
  stp d8, d9, [sp, #96]
  stp d10, d11, [sp, #112]
  stp d12, d13, [sp, #128]
  stp d14, d15, [sp, #144]
  mov x20, x0
  ldr x21, [x0, #8]
  mov x22, xzr
  mov x23, x1
  mov x24, x2
  mov x25, x3
  mov x26, x4
  mov x27, x5
  br x23

// effekt_exit: returns from the innermost effekt_enter
.globl SYMBOL(effekt_exit)
.p2align 2
SYMBOL(effekt_exit):
  ldp x19, x20, [sp, #16]
  ldp x21, x22, [sp, #32]
  ldp x23, x24, [sp, #48]
  ldp x25, x26, [sp, #64]
  ldp x27, x28, [sp, #80]
  ldp d8, d9, [sp, #96]
  ldp d10, d11, [sp, #112]
  ldp d12, d13, [sp, #128]
  ldp d14, d15, [sp, #144]
  ldp x29, x30, [sp], #160
  ret

// the return address at the bottom of a fresh stack entered from C
.p2align 2
  .quad SYMBOL(effekt_frame_bottom) - SYMBOL(effekt_stack_exit)
  .quad SYMBOL(effekt_frame_bottom) - SYMBOL(effekt_stack_exit)
.globl SYMBOL(effekt_stack_exit)
SYMBOL(effekt_stack_exit):
  b SYMBOL(effekt_finish)

#elif defined(__x86_64__)

// The current stack is in r14, its stack pointer is r15; rsp stays on the C stack. effektcc passes arguments in
// rbx, rbp, r12, r13, rdi, rsi, ... (see X86EffektFrames.cpp and CC_X86_64_Effekt in LLVM). At the entry of a
// function, r15 points to its return address, right below an address divisible by 16.

// Right before a return address: the offsets from it to the sharer and the eraser of the frame
.macro FRAME sharer, eraser
  .quad \sharer - 771f
  .quad \eraser - 771f
771:
.endm

.intel_syntax noprefix

// Calls and returns are jumps. A function that calls has a slot for the return address at the low end of its
// frame, so that they do not move r15.
.macro CALL target, sharer, eraser
  lea r11, [rip + 771f]
  mov [r15], r11
  jmp \target
  FRAME \sharer, \eraser
.endm
.macro RETURN
  mov r11, [r15]
  jmp r11
.endm

.text

// effekt_switch(stack, function, ...): see "Switching stacks" in rts.ll
.globl effekt_switch
.p2align 4
effekt_switch:
  mov [r14 + 8], r15
  mov r11, r14
  mov r14, rbx
  mov r15, [rbx + 8]
  mov rbx, r11
  jmp rbp

// abort: effekt_abort_switch(stack, mark, left, function, ...), see the one for AArch64 above
.globl effekt_abort_switch
.p2align 4
effekt_abort_switch:
  mov r14, rbx
  mov r15, rbp
  jmp r13

// the return address at the bottom of a stack
.globl effekt_stack_bottom
.p2align 4
  FRAME .Lframe_bottom, .Lframe_bottom
effekt_stack_bottom:
  ud2

// the sharer and the eraser at the bottom of a stack, which return
.Lframe_bottom:
  ret

// try: effekt_try(body, ...), see the one for AArch64 above. It calls the body, with a frame of 16 bytes: the
// slot and the alignment (see ReturnAddresses in X86EffektFrames.cpp). The return address of this call is the mark.
.globl effekt_try
.p2align 4
effekt_try:
  sub r15, 16
  CALL rbx, .Lframe_try_share, .Lframe_try_erase
  add r15, 16
  RETURN

.Lframe_try_share:
  mov rax, [rdi + 8]
  add rdi, 16
  add rax, [rax - 16]
  jmp rax
.Lframe_try_erase:
  mov rax, [rdi + 8]
  add rdi, 16
  add rax, [rax - 8]
  jmp rax

.globl effekt_try_stop
.p2align 4
  FRAME .Lframe_try_share, .Lframe_bottom
effekt_try_stop:
  add r15, 16
  RETURN

// effekt_enter(stack, function, ...): C enters Effekt code, see the one for AArch64 above. The C stack that C functions
// called from Effekt code run on starts below what is saved here; the one before is saved too, for C code that
// was itself called from Effekt code.
.globl effekt_enter
.p2align 4
effekt_enter:
  push rbx
  push rbp
  push r12
  push r13
  push r14
  push r15
  push qword ptr [rip + effekt_c_stack]
  mov [rip + effekt_c_stack], rsp
  mov r14, rdi
  xor ebx, ebx
  mov rbp, rsi
  mov r12, rdx
  mov r13, rcx
  mov rdi, r8
  mov rsi, r9
  mov r15, [r14 + 8]
  jmp rbp

// effekt_exit: returns from the innermost effekt_enter
.globl effekt_exit
.p2align 4
effekt_exit:
  mov rsp, [rip + effekt_c_stack]
  pop qword ptr [rip + effekt_c_stack]
  pop r15
  pop r14
  pop r13
  pop r12
  pop rbp
  pop rbx
  ret

// the return address at the bottom of a fresh stack entered from C; effekt_finish does not return
.globl effekt_stack_exit
.p2align 4
  FRAME .Lframe_bottom, .Lframe_bottom
effekt_stack_exit:
  jmp effekt_finish

// the stack pointer for C functions called from Effekt code, divisible by 16
.bss
.p2align 3
.globl effekt_c_stack
.hidden effekt_c_stack
effekt_c_stack:
  .quad 0

#else
#error "effektcc is implemented for AArch64 and x86-64"
#endif

// the arguments of a call that do not fit in registers (written and read by code from LLVM, see
// getEffektMoreArgument in TargetLowering.cpp)
#ifdef __APPLE__
.zerofill __DATA, __bss, SYMBOL(effekt_more_arguments), 512, 6
.private_extern SYMBOL(effekt_more_arguments)
#else
.bss
.p2align 6
.hidden SYMBOL(effekt_more_arguments)
SYMBOL(effekt_more_arguments):
  .zero 64 * 8
#endif
.globl SYMBOL(effekt_more_arguments)

#ifndef __APPLE__
.section .note.GNU-stack, "", %progbits
#endif
