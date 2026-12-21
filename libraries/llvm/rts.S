// The runtime's routines in assembly (AArch64), for Mach-O (macOS) and ELF. The protocols they take part in
// (switching stacks, entering Effekt code from C) are described in rts.ll.

#ifdef __APPLE__
#define SYMBOL(name) _##name
#define LOCAL(name) L##name
#define PAGE(name) SYMBOL(name)@PAGE
#define PAGEOFF(name) SYMBOL(name)@PAGEOFF
#else
#define SYMBOL(name) name
#define LOCAL(name) .L##name
#define PAGE(name) name
#define PAGEOFF(name) :lo12:name
#endif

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
// effekt_try. Its frame is empty. An abort replaces its return address by `effekt_try_stop`, which returns
// the same way and whose eraser returns, so the erasing stops there. The caller's limit check leaves room
// for its return address (see AArch64EffektFrames.cpp).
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
  ldr x16, [x21], #8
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
  ldr x16, [x21], #8
  br x16

// effekt_exit: leaves to the innermost return address into C on the entry stack `effekt_entry` (see
// "Entering Effekt code from C, and leaving it" in rts.ll)
.globl SYMBOL(effekt_exit)
.p2align 2
SYMBOL(effekt_exit):
  adrp x20, PAGE(effekt_entry)
  add x20, x20, PAGEOFF(effekt_entry)
  ldr x21, [x20, #8]
  ldr x16, [x21], #8
  br x16

// the return address at the bottom of a fresh stack entered from C
.p2align 2
  .quad SYMBOL(effekt_frame_bottom) - SYMBOL(effekt_stack_exit)
  .quad SYMBOL(effekt_frame_bottom) - SYMBOL(effekt_stack_exit)
.globl SYMBOL(effekt_stack_exit)
SYMBOL(effekt_stack_exit):
  b SYMBOL(effekt_finish)
