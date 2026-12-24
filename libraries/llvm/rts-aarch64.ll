; The parts of the run-time system that depend on the architecture, for AArch64 (see rts.ll)

; Where the return address at the bottom of a stack is
define private ptr @stackBottom(%Stack %stack) alwaysinline {
    %bottom = getelementptr i8, %Stack %stack, i64 -8
    ret ptr %bottom
}

define private effektcc %Return @topLevel(%Pos %val)
    prefix [2 x i64] [i64 sub (i64 ptrtoint (ptr @topLevelSharer to i64), i64 ptrtoint (ptr @topLevel to i64)),
                      i64 sub (i64 ptrtoint (ptr @topLevelEraser to i64), i64 ptrtoint (ptr @topLevel to i64))] {
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    call %Stack @finishStack(%Stack %stack)
    ret %Return undef
}

define private void @topLevelSharer(%Environment %environment) {
    unreachable ; should never be called
}

define private void @topLevelEraser(%Environment %environment) {
    unreachable ; should never be called
}

; Entering Effekt code from C, and leaving it (see rts.ll)
;
; It calls effekt_switch natively from the entry stack `@effekt_entry`, which holds the return
; addresses into C. Effekt code leaves to the innermost of them through `effekt_exit`: when a fresh
; stack is finished, or when an async extern has handed its stack on.


@effekt_entry_memory = global [4096 x ptr] zeroinitializer
@effekt_entry = global %StackValue { %ReferenceCount 0, %StackPointer getelementptr (i8, ptr @effekt_entry_memory, i64 32768), %Limit @effekt_entry_memory, %Prompt null, %Stack null }

; makes the entry stack current, giving the current stack and stack pointer of the C code
define private { ptr, ptr } @enterFromC() alwaysinline {
    %savedStack = call ptr @llvm.aarch64.effekt.get.stack()
    %savedStackPointer = call ptr @llvm.aarch64.effekt.get.sp()
    %entryStackPointer_pointer = getelementptr %StackValue, ptr @effekt_entry, i64 0, i32 1
    %entryStackPointer = load %StackPointer, ptr %entryStackPointer_pointer
    call void @llvm.aarch64.effekt.set.stack(%Stack @effekt_entry)
    call void @llvm.aarch64.effekt.set.sp(%StackPointer %entryStackPointer)
    %saved.0 = insertvalue { ptr, ptr } undef, ptr %savedStack, 0
    %saved = insertvalue { ptr, ptr } %saved.0, ptr %savedStackPointer, 1
    ret { ptr, ptr } %saved
}

; after Effekt code has left: keeps the entry stack's pointer and restores the C code's
define private void @leaveToC({ ptr, ptr } %saved) alwaysinline {
    %entryStackPointer = call ptr @llvm.aarch64.effekt.get.sp()
    %entryStackPointer_pointer = getelementptr %StackValue, ptr @effekt_entry, i64 0, i32 1
    store %StackPointer %entryStackPointer, ptr %entryStackPointer_pointer
    %savedStack = extractvalue { ptr, ptr } %saved, 0
    %savedStackPointer = extractvalue { ptr, ptr } %saved, 1
    call void @llvm.aarch64.effekt.set.stack(ptr %savedStack)
    call void @llvm.aarch64.effekt.set.sp(ptr %savedStackPointer)
    ret void
}

define ccc void @runTopLevel(ptr %entry) noinline {
    %stack = call %Stack @withEmptyStack()
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredTopLevel, ptr %entry)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define ccc void @resume_Int(%Stack %stack, %Int %argument) noinline {
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredResume_Int, %Int %argument)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define ccc void @resume_Pos(%Stack %stack, %Pos %argument) noinline {
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredResume_Pos, %Pos %argument)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define ccc void @run(%Neg %function) noinline {
    %stack = call %Stack @withEmptyStack()
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredRun, %Neg %function)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define ccc void @run_Int(%Neg %function, %Int %argument) noinline {
    %stack = call %Stack @withEmptyStack()
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredRun_Int, %Neg %function, %Int %argument)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define ccc void @run_Pos(%Neg %function, %Pos %argument) noinline {
    %stack = call %Stack @withEmptyStack()
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredRun_Pos, %Neg %function, %Pos %argument)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}
