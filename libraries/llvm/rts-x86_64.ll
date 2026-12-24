; The parts of the run-time system that depend on the architecture, for x86-64 (see rts.ll)

; Where the return address at the bottom of a stack is. An Effekt function is entered like a C function, with
; its return address right below an address divisible by 16. A StackValue takes 40 bytes at the end of a slot,
; which is aligned to 64 bytes, so there are 8 bytes between them.
define private ptr @stackBottom(%Stack %stack) alwaysinline {
    %bottom = getelementptr i8, %Stack %stack, i64 -16
    ret ptr %bottom
}

; Entering Effekt code from C, and leaving it (see rts.ll)
;
; Effekt code uses the registers that C expects to be preserved, so C enters it through a routine in assembly
; (see rts.S): effekt_enter(stack, function, ...) saves them on the C stack, makes `stack` the current stack and
; goes on with function(null, function, ...), with up to four more words of arguments. It returns when Effekt
; code leaves through `effekt_exit`.
declare ccc void @effekt_enter()

define ccc void @runTopLevel(ptr %entry) noinline {
    %stack = call %Stack @withEmptyStack()
    call void @effekt_enter(%Stack %stack, ptr @enteredTopLevel, ptr %entry)
    ret void
}

define ccc void @resume_Int(%Stack %stack, %Int %argument) noinline {
    call void @effekt_enter(%Stack %stack, ptr @enteredResume_Int, %Int %argument)
    ret void
}

define ccc void @resume_Pos(%Stack %stack, %Pos %argument) noinline {
    call void @effekt_enter(%Stack %stack, ptr @enteredResume_Pos, %Pos %argument)
    ret void
}

define ccc void @run(%Neg %function) noinline {
    %stack = call %Stack @withEmptyStack()
    call void @effekt_enter(%Stack %stack, ptr @enteredRun, %Neg %function)
    ret void
}

define ccc void @run_Int(%Neg %function, %Int %argument) noinline {
    %stack = call %Stack @withEmptyStack()
    call void @effekt_enter(%Stack %stack, ptr @enteredRun_Int, %Neg %function, %Int %argument)
    ret void
}

define ccc void @run_Pos(%Neg %function, %Pos %argument) noinline {
    %stack = call %Stack @withEmptyStack()
    call void @effekt_enter(%Stack %stack, ptr @enteredRun_Pos, %Neg %function, %Pos %argument)
    ret void
}
