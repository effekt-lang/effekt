; Run-Time System

; Basic types

%Environment = type ptr

; Reference counts
%ReferenceCount = type i64

; Code to share (bump rc) an environment
%Sharer = type ptr

; Code to drop an environment, an object's eraser receives the whole value that points to it
%Eraser = type ptr

; Every heap object starts with a header
%Header = type {%ReferenceCount, %Eraser}

; A heap object is a pointer to a header followed by payload.
;
;   +--[ Header ]--------------+-------------+
;   | ReferenceCount  | Eraser | Payload ... |
;   +-----------------+--------+-------------+
%Object = type ptr

; C-visible managed objects point at the payload, not at the header.
%CObject = type ptr


; A frame is the frame of an Effekt function, laid out by LLVM, with the return address into its
; function below it:
;
;         frame (on the stack)                 return point (in code)
;   +-----------------------------+          +-------------------------+
;   | values, spills ...          |          | sharer offset           |---> Sharer
;   +-----------------------------+          | eraser offset           |---> Eraser
;   | ReturnAddress  -------------+--------> | code ...                |
;   +-----------------------------+          +-------------------------+
;
; A call pushes the return address and jumps; a return pops it and jumps to it. The sharer and
; eraser of a return point share or erase the objects its frame holds (from the "deopt" bundle of
; the call); LLVM emits them and stores their offsets right before the return point.

; A stack pointer points to the top-most frame followed by all other frames.
;
; For example
;
;     +--------------------+
;     | StackValue         |
;     +--------------------+ <- Stack
;     | ... next frame ... |
;     +--------------------+
;     |    x               |
;     |    y               |
;     |    z               |
;     | ReturnAddress      |
;     +--------------------+ <- StackPointer
;     :                    :
;     :                    :
;     +--------------------+ <- Limit (the start of the allocation)
;
; A stack grows downward, from its StackValue at the top of its allocation towards its limit.
%StackPointer = type ptr
%Limit = type %StackPointer
%ReturnAddress = type ptr
%FrameHeader = type { %ReturnAddress }

; Unique address for each handler.
%Prompt = type ptr

; A Continuation capturing a list of stacks.
; This points to the last element in a cyclic linked list of StackValues
%Resumption = type ptr

; The "meta" stack (a stack of stacks) -- a pointer to a %StackValue
%Stack = type ptr

; Lives in a stable address
%PromptValue = type { %ReferenceCount, %Stack }

; This is used for two purposes:
;   - a refied first-class list of stacks (cyclic linked-list)
;   - as part of an intrusive linked-list of stacks (meta stack)
%StackValue = type { %ReferenceCount, %StackPointer, %Limit, %Prompt, %Stack }

; What an Effekt function returns: up to twenty words of results, in registers (x0 first, see
; RetCC_AArch64_Effekt in LLVM); the words a function does not return are poison. Guaranteed tail
; calls pass on what the callee returns, so a function only returns at the end of a chain of tail
; calls, to whoever called the first one natively. The current stack and its stack pointer are in
; x20 and x21 (see the intrinsics below).
%Return = type { i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64, ptr }

declare ptr @llvm.aarch64.effekt.get.stack()
declare ptr @llvm.addressofreturnaddress.p0()
declare void @llvm.aarch64.effekt.set.stack(ptr)
declare ptr @llvm.aarch64.effekt.get.sp()
declare void @llvm.aarch64.effekt.set.sp(ptr)



; Positive data types consist of a (type-local) tag and a heap object
%Pos = type {i64, %Object}

; Negative types (codata) consist of a vtable and a heap object
%Neg = type {ptr, %Object}

; Reference to a mutable variable (prompt, offset)
%Reference = type { %Prompt, i64 }

; Where a shift goes: a prompt and an offset. The offset is 0 for an ordinary reset, whose prompt names
; the stack it created. An abortive reset runs on the current stack and has no stack of its own: its
; offset is where its frame is on the stack its prompt names, as the distance below its StackValue.
%Delimiter = type { %Prompt, i64 }

; Builtin Types

%Int = type i64
%Double = type double
%Byte = type i8
%Bool = type i1
%Char = type i64

; Foreign imports

declare noalias noundef ptr @malloc(i64 noundef zeroext)
declare void @free(ptr allocptr noundef nocapture)
declare noalias noundef ptr @realloc(ptr allocptr nocapture, i64 noundef zeroext)
declare noalias noundef ptr @calloc(i64 noundef zeroext, i64 noundef zeroext)
declare ptr @memcpy(ptr, ptr, i64 zeroext)
declare i64 @llvm.ctlz.i64 (i64 , i1)
declare i64 @llvm.cttz.i64 (i64 , i1)
declare i64 @llvm.fshr.i64(i64, i64, i64)
declare double @llvm.sqrt.f64(double)
declare double @llvm.round.f64(double)
declare double @llvm.ceil.f64(double)
declare double @llvm.floor.f64(double)
declare double @llvm.cos.f64(double)
declare double @llvm.sin.f64(double)
declare double @llvm.log.f64(double)
declare double @llvm.exp.f64(double)
declare double @llvm.pow.f64(double, double)
declare double @log1p(double)
; Intrinsic versions of the following two only added in LLVM 19
declare double @atan(double)
declare double @tan(double)
declare void @exit(i32 signext)
declare void @llvm.assume(i1)


; Prompts

define private %Prompt @currentPrompt(%Stack %stack, %StackPointer %stackPointer) {
    %prompt_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 3
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    ret %Prompt %prompt
}

define private noalias %Prompt @freshPrompt() {
    %promptSize = ptrtoint ptr getelementptr (%PromptValue, ptr null, i64 1) to i64
    %prompt = call %Prompt @malloc(i64 %promptSize)
    store %PromptValue zeroinitializer, %Prompt %prompt, !alias.scope !13, !noalias !23
    ret %Prompt %prompt
}

; Garbage collection
;
; Objects whose fields take at most 48 bytes live in 64-byte slots, taken from an arena that main.c maps
; (with a guard page after it) and stores the start of in @effekt_slot_bump. A slot goes onto the free list
; when its object dies (its eraser erases the fields first) or when its fields were moved out (a consumer of
; a unique object), and is taken from there before the arena's unused rest. Larger objects, and those
; allocated from C (effekt_alloc), are allocated with malloc.

@effekt_slot_bump = external global ptr
@effekt_slot_free = private global ptr null

define private noalias ptr @acquireSlot() {
entry:
    %free = load ptr, ptr @effekt_slot_free
    %hasFree = icmp ne ptr %free, null
    br i1 %hasFree, label %reuseFree, label %bump

reuseFree:
    %freeNext = load ptr, ptr %free
    store ptr %freeNext, ptr @effekt_slot_free
    ret ptr %free

bump:
    %fresh = load ptr, ptr @effekt_slot_bump
    %nextBump = getelementptr i8, ptr %fresh, i64 64
    store ptr %nextBump, ptr @effekt_slot_bump
    ret ptr %fresh
}

; A slot whose object died or whose fields were moved out
define void @releaseSlot(%Object %object) alwaysinline {
    %head = load ptr, ptr @effekt_slot_free
    store ptr %head, ptr %object
    store ptr %object, ptr @effekt_slot_free
    ret void
}

; An object whose fields take at most 48 bytes, in a slot
define private noalias %Object @newSlotObject(%Eraser %eraser) alwaysinline {
    %object = call ptr @acquireSlot()
    call void @initializeObject(%Object %object, %Eraser %eraser)
    ret %Object %object
}

define private noalias %Object @newObject(%Eraser %eraser, i64 %environmentSize) alwaysinline {
    %headerSize = ptrtoint ptr getelementptr (%Header, ptr null, i64 1) to i64
    %size = add i64 %environmentSize, %headerSize
    %object = call ptr @malloc(i64 %size)
    call void @initializeObject(%Object %object, %Eraser %eraser)
    ret %Object %object
}

define private void @initializeObject(%Object %object, %Eraser %eraser) alwaysinline {
    %objectReferenceCount = getelementptr %Header, ptr %object, i64 0, i32 0
    %objectEraser = getelementptr %Header, ptr %object, i64 0, i32 1
    ; if malloc happens to give us memory that was used for storing an eraser before,
    ; we need to make sure that it is no longer considered invariant by llvm
    %objectEraser_laundered = call ptr @llvm.launder.invariant.group(ptr %objectEraser)
    store %ReferenceCount 0, ptr %objectReferenceCount, !alias.scope !14, !noalias !24
    store %Eraser %eraser, ptr %objectEraser_laundered, !alias.scope !14, !noalias !24, !invariant.group !60
    ret void
}

define private %Environment @objectEnvironment(%Object %object) alwaysinline {
    ; Environment is stored right after header
    %environment = getelementptr %Header, ptr %object, i64 1
    ret %Environment %environment
}

define private void @shareObject(%Object %object) alwaysinline {
    %isNull = icmp eq %Object %object, null
    br i1 %isNull, label %done, label %next

    next:
    %objectReferenceCount = getelementptr %Header, ptr %object, i64 0, i32 0
    %referenceCount = load %ReferenceCount, ptr %objectReferenceCount, !alias.scope !14, !noalias !24, !range !41
    %referenceCount.1 = add %ReferenceCount %referenceCount, 1
    store %ReferenceCount %referenceCount.1, ptr %objectReferenceCount, !alias.scope !14, !noalias !24
    br label %done

    done:
    ret void
}

define void @sharePositive(%Pos %val) alwaysinline {
    %object = extractvalue %Pos %val, 1
    tail call void @shareObject(%Object %object)
    ret void
}

define void @shareNegative(%Neg %val) alwaysinline {
    %object = extractvalue %Neg %val, 1
    tail call void @shareObject(%Object %object)
    ret void
}

define void @erasePositive(%Pos %value) alwaysinline {
    %object = extractvalue %Pos %value, 1
    %isNull = icmp eq %Object %object, null
    br i1 %isNull, label %done, label %next

    next:
    %objectReferenceCount = getelementptr %Header, ptr %object, i64 0, i32 0
    %referenceCount = load %ReferenceCount, ptr %objectReferenceCount, !alias.scope !14, !noalias !24, !range !41
    switch %ReferenceCount %referenceCount, label %decr [%ReferenceCount 0, label %free]

    decr:
    %referenceCount.1 = sub %ReferenceCount %referenceCount, 1
    store %ReferenceCount %referenceCount.1, ptr %objectReferenceCount, !alias.scope !14, !noalias !24
    ret void

    free:
    %objectEraser = getelementptr %Header, ptr %object, i64 0, i32 1
    %eraser = load %Eraser, ptr %objectEraser, !alias.scope !14, !noalias !24, !invariant.group !60
    musttail call void %eraser(%Pos %value)
    ret void

    done:
    ret void
}

define void @eraseNegative(%Neg %value) alwaysinline {
    %vtable = extractvalue %Neg %value, 0
    %object = extractvalue %Neg %value, 1
    %tag = ptrtoint ptr %vtable to i64
    %boxed.1 = insertvalue %Pos undef, i64 %tag, 0
    %boxed = insertvalue %Pos %boxed.1, %Object %object, 1
    tail call void @erasePositive(%Pos %boxed)
    ret void
}

; Sharing and erasing by representation, for type splices: `call void @"share.${T}"(${T} %value)`

define void @"share.i64"(i64 %value) alwaysinline {
    ret void
}

define void @"erase.i64"(i64 %value) alwaysinline {
    ret void
}

define void @"share.i32"(i32 %value) alwaysinline {
    ret void
}

define void @"erase.i32"(i32 %value) alwaysinline {
    ret void
}

define void @"share.i16"(i16 %value) alwaysinline {
    ret void
}

define void @"erase.i16"(i16 %value) alwaysinline {
    ret void
}

define void @"share.i8"(i8 %value) alwaysinline {
    ret void
}

define void @"erase.i8"(i8 %value) alwaysinline {
    ret void
}

define void @"share.i1"(i1 %value) alwaysinline {
    ret void
}

define void @"erase.i1"(i1 %value) alwaysinline {
    ret void
}

define void @"share.double"(double %value) alwaysinline {
    ret void
}

define void @"erase.double"(double %value) alwaysinline {
    ret void
}

define void @"share.%Pos"(%Pos %value) alwaysinline {
    tail call void @sharePositive(%Pos %value)
    ret void
}

define void @"erase.%Pos"(%Pos %value) alwaysinline {
    tail call void @erasePositive(%Pos %value)
    ret void
}

define void @"share.%Neg"(%Neg %value) alwaysinline {
    tail call void @shareNegative(%Neg %value)
    ret void
}

define void @"erase.%Neg"(%Neg %value) alwaysinline {
    tail call void @eraseNegative(%Neg %value)
    ret void
}

; Eraser of an object whose fields need no erasing
define void @freeObject(%Pos %value) {
    %object = extractvalue %Pos %value, 1
    call void @free(ptr %object)
    ret void
}

; Make sure the given bytearray is unique (if rc=0 then keep it, otherwise copy it because it's shared).
; Note that we do the check here as opposed to in C since LTO does not inline C functions on `%Pos` on MacOS.
define %Pos @uniqueByteArray(%Pos %array) alwaysinline {
    %object = extractvalue %Pos %array, 1
    %isNull = icmp eq %Object %object, null
    br i1 %isNull, label %done, label %next

    next:
    %objectReferenceCount = getelementptr %Header, ptr %object, i64 0, i32 0
    %referenceCount = load %ReferenceCount, ptr %objectReferenceCount, !alias.scope !14, !noalias !24, !range !41
    switch %ReferenceCount %referenceCount, label %copy [%ReferenceCount 0, label %done]

    copy:
    %copied = call %Pos @c_bytearray_copy_shared(%Pos %array)
    ret %Pos %copied

    done:
    ret %Pos %array
}


; User-facing C-helpers for GC

define noalias %CObject @effekt_alloc(%Eraser %eraser, i64 %size) {
    %object = call %Object @newObject(%Eraser %eraser, i64 %size)
    %environment = call %Environment @objectEnvironment(%Object %object)
    ret %CObject %environment
}

define void @effekt_share(%CObject %object) {
    %isNull = icmp eq %CObject %object, null
    br i1 %isNull, label %done, label %next

    next:
    %header = getelementptr %Header, ptr %object, i64 -1
    call void @shareObject(%Object %header)
    br label %done

    done:
    ret void
}

define void @effekt_erase(%CObject %object) {
    %isNull = icmp eq %CObject %object, null
    br i1 %isNull, label %done, label %next

    next:
    %header = getelementptr %Header, ptr %object, i64 -1
    %value = insertvalue %Pos zeroinitializer, %Object %header, 1
    call void @erasePositive(%Pos %value)
    br label %done

    done:
    ret void
}


; Arena management

define private %Stack @getStack(%Prompt %prompt) {
    %stack_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    %stack = load %Stack, ptr %stack_pointer, !alias.scope !13, !noalias !23
    ret %Stack %stack
}

define private ptr @getVarPointer(%Reference %reference) {
    %prompt = extractvalue %Reference %reference, 0
    %offset = extractvalue %Reference %reference, 1

    %targetStack = call %Stack @getStack(%Prompt %prompt)
    %negatedOffset = sub i64 0, %offset
    %varPointer = getelementptr i8, %Stack %targetStack, i64 %negatedOffset
    ret ptr %varPointer
}

; A reference to the variable at the given address, as its distance below the stack's StackValue
define private %Reference @newReference(%StackPointer %stackPointer) alwaysinline {
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    %intStack = ptrtoint %StackPointer %stackPointer to i64
    %intBase = ptrtoint %Stack %stack to i64

    %offset = sub i64 %intBase, %intStack

    %prompt = call %Prompt @currentPrompt(%Stack %stack, %StackPointer %stackPointer)

    %reference..1 = insertvalue %Reference undef, %Prompt %prompt, 0
    %reference = insertvalue %Reference %reference..1, i64 %offset, 1

    ret %Reference %reference
}

; Stack management
;
; The stack pointer field of a stack is only meaningful while it is not the current stack:
; the stack pointer of the current stack is passed as a value next to it.
; Operations that switch stacks save it into the stack they leave and restore it from the stack they enter.

define private %Stack @saveStackPointer(%Stack %stack, %StackPointer %stackPointer) alwaysinline {
    %stackPointer_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    store %StackPointer %stackPointer, ptr %stackPointer_pointer, !alias.scope !11, !noalias !21
    ret %Stack %stack
}

define private %StackPointer @restoreStackPointer(%Stack %stack) alwaysinline {
    %stackPointer_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    %stackPointer = load %StackPointer, ptr %stackPointer_pointer, !alias.scope !11, !noalias !21
    ret %StackPointer %stackPointer
}

define private {%Stack, %StackPointer} @checkLimit(%Stack %stack, %StackPointer %stackPointer, i64 %n) alwaysinline {
    %limit_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 2

    %limit = load %Limit, ptr %limit_pointer, !alias.scope !11, !noalias !21
    %negatedN = sub i64 0, %n
    %nextStackPointer = getelementptr i8, %StackPointer %stackPointer, i64 %negatedN
    %isInside = icmp uge %StackPointer %nextStackPointer, %limit
    br i1 %isInside, label %done, label %realloc

done:
    %stackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %stack, 0
    %stackAndPointer = insertvalue {%Stack, %StackPointer} %stackAndPointer.0, %StackPointer %stackPointer, 1
    ret {%Stack, %StackPointer} %stackAndPointer

realloc:
    ; the used part: the frames and the StackValue above them
    %end = getelementptr %StackValue, %Stack %stack, i64 1
    %intStackPointer = ptrtoint %StackPointer %stackPointer to i64
    %intEnd = ptrtoint ptr %end to i64

    %size = sub i64 %intEnd, %intStackPointer
    %nextSize = add i64 %size, %n
    %newSize = call i64 @nextPowerOfTwo(i64 %nextSize)

    %newStack = call preserve_mostcc ptr @growStack(%Stack %stack, i64 %size, i64 %newSize)
    %newEnd = getelementptr %StackValue, %Stack %newStack, i64 1
    %negatedSize = sub i64 0, %size
    %newStackPointer = getelementptr i8, ptr %newEnd, i64 %negatedSize

    %prompt_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 3
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %promptStack = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    store %Stack %newStack, ptr %promptStack, !alias.scope !13, !noalias !23

    %newStackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %newStack, 0
    %newStackAndPointer = insertvalue {%Stack, %StackPointer} %newStackAndPointer.0, %StackPointer %newStackPointer, 1
    ret {%Stack, %StackPointer} %newStackAndPointer
}

define private i64 @nextPowerOfTwo(i64 %x) {
    %leadingZeros = call i64 @llvm.ctlz.i64(i64 %x, i1 false)
    %numBits = sub i64 64, %leadingZeros
    %result = shl i64 1, %numBits
    ret i64 %result
}

; Small stack allocator
;
; A stack is small if its capacity (from its limit to the end of its StackValue) is at most 64kB. Free
; small stacks are kept for reuse in one list per capacity, linked through their first word, and are
; never returned to the system allocator. Large stacks use the system allocator.

; Indexed by log_2(capacity): only 2^7 (a fresh stack) up to 2^16 (the largest small stack) are used,
; keeping entries 0 to 6 empty (cheaper than subtracting 7 every time).
@freeSmallStacks = private global [17 x ptr] zeroinitializer

define private i1 @isSmallStack(i64 %capacity) alwaysinline {
    %isSmall = icmp ule i64 %capacity, 65536 ; 2^16, the last entry of @freeSmallStacks
    ret i1 %isSmall
}

define private ptr @freeSmallStackList(i64 %capacity) alwaysinline {
    ; log_2(capacity) via trailing zeros: 7 for a fresh stack, and at most 16
    %class = call i64 @llvm.cttz.i64(i64 %capacity, i1 true)
    %list = getelementptr [17 x ptr], ptr @freeSmallStacks, i64 0, i64 %class
    ret ptr %list
}

define private ptr @acquireStack(i64 %capacity) alwaysinline {
entry:
    %isSmall = call i1 @isSmallStack(i64 %capacity)
    br i1 %isSmall, label %small, label %allocate

small:
    %list = call ptr @freeSmallStackList(i64 %capacity)
    %head = load ptr, ptr %list
    %isEmpty = icmp eq ptr %head, null
    br i1 %isEmpty, label %allocate, label %reuse

reuse:
    %next = load ptr, ptr %head
    store ptr %next, ptr %list
    ret ptr %head

allocate:
    %stack = call noalias ptr @malloc(i64 %capacity)
    ret ptr %stack
}

define private void @releaseStack(%Stack %stack, i64 %capacity) alwaysinline {
entry:
    %isSmall = call i1 @isSmallStack(i64 %capacity)
    br i1 %isSmall, label %small, label %large

small:
    %list = call ptr @freeSmallStackList(i64 %capacity)
    %head = load ptr, ptr %list
    store ptr %head, ptr %stack
    store ptr %stack, ptr %list
    ret void

large:
    call void @free(ptr %stack)
    ret void
}

; The start of a stack's allocation
define private ptr @stackAllocation(%Stack %stack) alwaysinline {
    %limit_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 2
    %limit = load %Limit, ptr %limit_pointer, !alias.scope !11, !noalias !21
    ret ptr %limit
}

define private i64 @stackCapacity(%Stack %stack) alwaysinline {
    %limit = call ptr @stackAllocation(%Stack %stack)
    %end = getelementptr %StackValue, %Stack %stack, i64 1
    %intLimit = ptrtoint %Limit %limit to i64
    %intEnd = ptrtoint ptr %end to i64
    %capacity = sub i64 %intEnd, %intLimit
    ret i64 %capacity
}

; The StackValue of a stack whose allocation of the given capacity starts at the given address
define private %Stack @stackAt(ptr %allocation, i64 %capacity) alwaysinline {
    %end = getelementptr i8, ptr %allocation, i64 %capacity
    %stack = getelementptr %StackValue, ptr %end, i64 -1
    ret %Stack %stack
}

; The used part of a stack (its frames and its StackValue, `used` bytes) moves to the top of a new
; allocation of the new capacity, and the old allocation is released. Returns the new stack, with its
; limit set.
; preserves most registers, so that a function that may grow its stack need not save them around the call
define private preserve_mostcc ptr @growStack(%Stack %stack, i64 %used, i64 %newCapacity) noinline cold {
    %capacity = call i64 @stackCapacity(%Stack %stack)
    %allocation = call ptr @stackAllocation(%Stack %stack)
    %newAllocation = call ptr @acquireStack(i64 %newCapacity)
    %newStack = call %Stack @stackAt(ptr %newAllocation, i64 %newCapacity)

    %end = getelementptr %StackValue, %Stack %stack, i64 1
    %newEnd = getelementptr %StackValue, %Stack %newStack, i64 1
    %negatedUsed = sub i64 0, %used
    %source = getelementptr i8, ptr %end, i64 %negatedUsed
    %target = getelementptr i8, ptr %newEnd, i64 %negatedUsed
    %copied = call ptr @memcpy(ptr %target, ptr %source, i64 %used)
    call void @releaseStack(ptr %allocation, i64 %capacity)

    %newLimit_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 2
    store %Limit %newAllocation, ptr %newLimit_pointer, !alias.scope !11, !noalias !21
    ret ptr %newStack
}

; Growing the stack for a frame of an Effekt function
;
; The prologue of an Effekt function checks that its frame fits above the limit. If it does not, it saves
; the registers live there that C does not preserve, calls `effektGrowStack` with the stack (x20), the
; stack pointer (x21) and the frame size, and takes the new stack and stack pointer from its result
; (see AArch64EffektFrames.cpp).

@llvm.used = appending global [7 x ptr] [ptr @effektGrowStack, ptr @effekt_frame_bottom, ptr @effekt_finish,
    ptr @effekt_frame_share_object, ptr @effekt_frame_erase_object,
    ptr @effekt_frame_share_resumption, ptr @effekt_frame_erase_resumption], section "llvm.metadata"

define { %Stack, %StackPointer } @effektGrowStack(%Stack %stack, %StackPointer %stackPointer, i64 %n) noinline {
    %grown = call {%Stack, %StackPointer} @checkLimit(%Stack %stack, %StackPointer %stackPointer, i64 %n)
    ret { %Stack, %StackPointer } %grown
}



; Switching stacks
;
; An Effekt function prepares a switch with one of the functions below, then tail calls
; effekt_switch(stack, function, ...): it saves the stack pointer (x21) in the current stack, makes
; `stack` the current stack, and goes on with function(previous stack, function, ...), with the other
; arguments in their registers.
;
; reset: resetPrepare gives a fresh stack above the current one, whose return address is the bottom of
;   the stack, and its prompt. Its bottom frame never returns, but leaves through the stack below.
; underflow: switches to the stack below; the function it goes on with frees the previous one.
; shift: shiftPrepare gives the resumption up to the prompt and the stack below it.
; resume: resumePrepare puts the resumption on top of the current stack and gives its top stack.

module asm ".globl _effekt_switch"
module asm ".p2align 2"
module asm "_effekt_switch:"
module asm "  str x21, [x20, #8]"
module asm "  mov x16, x20"
module asm "  mov x20, x22"
module asm "  ldr x21, [x22, #8]"
module asm "  mov x22, x16"
module asm "  br x23"

; abort: effekt_abort_switch(stack, mark, left, function, ...) makes `stack` the current stack with
; stack pointer `mark`, without saving the stack pointer of the stack it leaves, and goes on with
; function(stack, mark, left, function, ...). `left` is the stack it leaves if `abort` erased it, else null:
; the function frees it (see `abort`).
module asm ".globl _effekt_abort_switch"
module asm ".p2align 2"
module asm "_effekt_abort_switch:"
module asm "  mov x20, x22"
module asm "  mov x21, x23"
module asm "  br x25"

; the return address at the bottom of a stack
module asm ".p2align 2"
module asm "  .quad _effekt_frame_bottom - _effekt_stack_bottom"
module asm "  .quad _effekt_frame_bottom - _effekt_stack_bottom"
module asm ".globl _effekt_stack_bottom"
module asm "_effekt_stack_bottom:"
module asm "  brk #1"

; try: effekt_try(body, ...) pushes the return address `Leffekt_try_return`, the frame of an abortive
; reset, and goes on with body(body, ...). The body returns through it, and so does an abort, which sets
; the stack pointer to it after erasing the frames above it (see `abort`): it returns to after the call of
; effekt_try. Its frame is empty. An abort replaces its return address by `effekt_try_stop`, which returns
; the same way and whose eraser returns, so the erasing stops there. The caller's limit check leaves room
; for its return address (see AArch64EffektFrames.cpp).
module asm ".globl _effekt_try"
module asm ".p2align 2"
module asm "_effekt_try:"
module asm "  adr x16, Leffekt_try_return"
module asm "  str x16, [x21, #-8]!"
module asm "  br x22"

module asm ".p2align 3"
module asm "  .quad _effekt_frame_try_share - Leffekt_try_return"
module asm "  .quad _effekt_frame_try_erase - Leffekt_try_return"
module asm "Leffekt_try_return:"
module asm "  ldr x16, [x21], #8"
module asm "  br x16"

module asm ".p2align 2"
module asm "_effekt_frame_try_share:"
module asm "  ldr x1, [x0], #8"
module asm "  ldur x2, [x1, #-16]"
module asm "  add x1, x1, x2"
module asm "  br x1"

module asm ".p2align 2"
module asm "_effekt_frame_try_erase:"
module asm "  ldr x1, [x0], #8"
module asm "  ldur x2, [x1, #-8]"
module asm "  add x1, x1, x2"
module asm "  br x1"

module asm ".p2align 3"
module asm "  .quad _effekt_frame_try_share - _effekt_try_stop"
module asm "  .quad _effekt_frame_bottom - _effekt_try_stop"
module asm ".globl _effekt_try_stop"
module asm "_effekt_try_stop:"
module asm "  ldr x16, [x21], #8"
module asm "  br x16"

declare effektcc %Return @effekt_switch()
declare effektcc %Return @effekt_abort_switch()
declare effektcc %Return @effekt_try()
@effekt_stack_bottom = external global i8
@effekt_try_stop = external global i8

define private { %Stack, %Delimiter } @resetPrepare() alwaysinline {
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    %fresh = call %Stack @freshStack(%Stack %stack)
    %prompt_pointer = getelementptr %StackValue, %Stack %fresh, i64 0, i32 3
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %delimiter = insertvalue %Delimiter zeroinitializer, %Prompt %prompt, 0
    %result.0 = insertvalue { %Stack, %Delimiter } undef, %Stack %fresh, 0
    %result = insertvalue { %Stack, %Delimiter } %result.0, %Delimiter %delimiter, 1
    ret { %Stack, %Delimiter } %result
}

define private %Stack @stackRest() alwaysinline {
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    %rest_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 4
    %rest = load %Stack, ptr %rest_pointer, !alias.scope !11, !noalias !21
    ret %Stack %rest
}

define private { %Resumption, %Stack } @shiftPrepare(%Delimiter %delimiter) alwaysinline {
    %prompt = extractvalue %Delimiter %delimiter, 0
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    %resumption_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    %resumption = load %Stack, ptr %resumption_pointer, !alias.scope !13, !noalias !23
    %next_pointer = getelementptr %StackValue, %Stack %resumption, i64 0, i32 4
    %next = load %Stack, ptr %next_pointer, !alias.scope !11, !noalias !21
    store %Stack %stack, ptr %next_pointer, !alias.scope !11, !noalias !21
    %result.0 = insertvalue { %Resumption, %Stack } undef, %Resumption %resumption, 0
    %result = insertvalue { %Resumption, %Stack } %result.0, %Stack %next, 1
    ret { %Resumption, %Stack } %result
}

define private %Stack @resumePrepare(%Resumption %resumption) alwaysinline {
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    %uniqueResumption = call %Resumption @uniqueStack(%Resumption %resumption)
    %rest_pointer = getelementptr %StackValue, %Resumption %uniqueResumption, i64 0, i32 4
    %start = load %Stack, ptr %rest_pointer, !alias.scope !11, !noalias !21
    call void @revalidate(%Stack %start)
    store %Stack %stack, ptr %rest_pointer, !alias.scope !11, !noalias !21
    ret %Stack %start
}

; Meta-stack management

define private %Stack @freshStack(%Stack %rest) {

    %prompt = call %Prompt @freshPrompt()

    %size = shl i64 1, 7 ; the smallest stack capacity, the first used entry of @freeSmallStacks
    %limit = call ptr @acquireStack(i64 %size)
    %stack = call %Stack @stackAt(ptr %limit, i64 %size)
    ; the bottom of the stack: the return address `effekt_stack_bottom`
    %stackPointer = getelementptr i8, %Stack %stack, i64 -8
    store ptr @effekt_stack_bottom, ptr %stackPointer, !alias.scope !12, !noalias !22

    %stack.0 = insertvalue %StackValue zeroinitializer, %StackPointer %stackPointer, 1
    %stack.1 = insertvalue %StackValue %stack.0, %Limit %limit, 2
    %stack.2 = insertvalue %StackValue %stack.1, %Prompt %prompt, 3
    %stack.3 = insertvalue %StackValue %stack.2, %Stack %rest, 4

    store %StackValue %stack.3, %Stack %stack, !alias.scope !11, !noalias !21, !invariant.group !60

    %promptStack = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    store %Stack %stack, ptr %promptStack, !alias.scope !13, !noalias !23

    ret %Stack %stack
}

define private {%Stack, %StackPointer} @reset(%Stack %stack, %StackPointer %stackPointer) {
    %saved = call %Stack @saveStackPointer(%Stack %stack, %StackPointer %stackPointer)
    %fresh = call %Stack @freshStack(%Stack %saved)
    %restored = call %StackPointer @restoreStackPointer(%Stack %fresh)
    %stackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %fresh, 0
    %stackAndPointer = insertvalue {%Stack, %StackPointer} %stackAndPointer.0, %StackPointer %restored, 1
    ret {%Stack, %StackPointer} %stackAndPointer
}

define private void @revalidate(%Stack %stack) {
    %prompt_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 3
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %stack_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    %promptStack = load %Stack, ptr %stack_pointer, !alias.scope !13, !noalias !23
    %isThis = icmp eq %Stack %promptStack, %stack
    br i1 %isThis, label %done, label %continue

done:
    ret void

continue:
    %isOccupied = icmp ne %Stack %promptStack, null
    br i1 %isOccupied, label %displace, label %update

displace:
    call void @invalidate(%Stack %promptStack, %Stack %promptStack)
    br label %update

update:
    store %Stack %stack, ptr %stack_pointer, !alias.scope !13, !noalias !23

    %next_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 4
    %next = load %Stack, ptr %next_pointer, !alias.scope !11, !noalias !21
    tail call void @revalidate(%Stack %next)
    ret void
}

; This panics if we invalidate the meta stack
define private void @invalidate(%Stack %stack, %Stack %end) {
    %prompt_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 3
    %next_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 4
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %stack_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    store %Stack null, ptr %stack_pointer, !alias.scope !13, !noalias !23

    %next = load %Stack, ptr %next_pointer, !alias.scope !11, !noalias !21

    %isNull = icmp eq %Stack %next, null
    br i1 %isNull, label %error, label %check

error:
    call void @duplicated_prompt()
    unreachable

check:
    %isEnd = icmp eq %Stack %next, %end
    br i1 %isEnd, label %done, label %continue

done:
    ret void

continue:
    tail call void @invalidate(%Stack %next, %Stack %end)
    ret void
}

define private {%Resumption, {%Stack, %StackPointer}} @shift(%Stack %stack, %StackPointer %stackPointer, %Prompt %prompt) {
    %saved = call %Stack @saveStackPointer(%Stack %stack, %StackPointer %stackPointer)
    %resumpion_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    %resumption = load %Stack, ptr %resumpion_pointer, !alias.scope !13, !noalias !23
    %next_pointer = getelementptr %StackValue, %Stack %resumption, i64 0, i32 4
    %next = load %Stack, ptr %next_pointer, !alias.scope !11, !noalias !21

    store %Stack %saved, ptr %next_pointer, !alias.scope !11, !noalias !21

    %restored = call %StackPointer @restoreStackPointer(%Stack %next)
    %stackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %next, 0
    %stackAndPointer = insertvalue {%Stack, %StackPointer} %stackAndPointer.0, %StackPointer %restored, 1
    %result.0 = insertvalue {%Resumption, {%Stack, %StackPointer}} undef, %Resumption %resumption, 0
    %result = insertvalue {%Resumption, {%Stack, %StackPointer}} %result.0, {%Stack, %StackPointer} %stackAndPointer, 1
    ret {%Resumption, {%Stack, %StackPointer}} %result
}

define private void @erasePrompt(%Prompt %prompt) alwaysinline {
    %referenceCount_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 0
    %referenceCount = load %ReferenceCount, ptr %referenceCount_pointer, !alias.scope !13, !noalias !23, !range !41
    switch %ReferenceCount %referenceCount, label %decrement [%ReferenceCount 0, label %free]

decrement:
    %newReferenceCount = sub %ReferenceCount %referenceCount, 1
    store %ReferenceCount %newReferenceCount, ptr %referenceCount_pointer, !alias.scope !13, !noalias !23
    ret void

free:
    call void @free(%Prompt %prompt)
    ret void
}

define private void @sharePrompt(%Prompt %prompt) alwaysinline {
    %referenceCount_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 0
    %referenceCount = load %ReferenceCount, ptr %referenceCount_pointer, !alias.scope !13, !noalias !23, !range !41
    %newReferenceCount = add %ReferenceCount %referenceCount, 1
    store %ReferenceCount %newReferenceCount, ptr %referenceCount_pointer, !alias.scope !13, !noalias !23
    ret void
}

define private %Stack @finishStack(%Stack %stack) {
    %stackPrompt = getelementptr %StackValue, %Stack %stack, i64 0, i32 3
    %stackRest = getelementptr %StackValue, %Stack %stack, i64 0, i32 4

    %prompt = load %Prompt, ptr %stackPrompt, !alias.scope !11, !noalias !21
    %rest = load %Stack, ptr %stackRest, !alias.scope !11, !noalias !21

    %promptStack_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    store %Stack null, ptr %promptStack_pointer, !alias.scope !13, !noalias !23

    call void @erasePrompt(%Prompt %prompt)
    %capacity = call i64 @stackCapacity(%Stack %stack)
    %allocation = call ptr @stackAllocation(%Stack %stack)
    call void @releaseStack(ptr %allocation, i64 %capacity)

    ret %Stack %rest
}

define private %Stack @copyStack(%Stack %stack) alwaysinline {
    %stackPointer_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    %limit_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 2

    %stackPointer = load %StackPointer, ptr %stackPointer_pointer, !alias.scope !11, !noalias !21, !invariant.load !60
    %limit = load %Limit, ptr %limit_pointer, !alias.scope !11, !noalias !21

    ; the used part: the frames and the StackValue above them
    %end = getelementptr %StackValue, %Stack %stack, i64 1
    %intStackPointer = ptrtoint %StackPointer %stackPointer to i64
    %intEnd = ptrtoint ptr %end to i64
    %intLimit = ptrtoint %Limit %limit to i64
    %used = sub i64 %intEnd, %intStackPointer
    %size = sub i64 %intEnd, %intLimit

    %newLimit = call ptr @acquireStack(i64 %size)
    %newStack = call %Stack @stackAt(ptr %newLimit, i64 %size)
    %newEnd = getelementptr %StackValue, %Stack %newStack, i64 1
    %negatedUsed = sub i64 0, %used
    %newStackPointer = getelementptr i8, ptr %newEnd, i64 %negatedUsed

    %copied = call ptr @memcpy(ptr %newStackPointer, ptr %stackPointer, i64 %used)

    %newStackPointer_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 1
    %newLimit_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 2

    store %StackPointer %newStackPointer, ptr %newStackPointer_pointer, !alias.scope !11, !noalias !21, !invariant.group !60
    store %Limit %newLimit, ptr %newLimit_pointer, !alias.scope !11, !noalias !21

    call void @shareFrames(%Stack %newStack)

    %prompt_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 3
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    call void @sharePrompt(%Prompt %prompt)

    %referenceCount_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 0
    store i64 0, ptr %referenceCount_pointer, !alias.scope !11, !noalias !21

    ret %Stack %newStack
}


define private %Resumption @uniqueStack(%Resumption %resumption) alwaysinline {

entry:
    %referenceCount_pointer = getelementptr %StackValue, %Resumption %resumption, i64 0, i32 0
    %referenceCount = load %ReferenceCount, ptr %referenceCount_pointer, !alias.scope !11, !noalias !21, !range !41
    switch %ReferenceCount %referenceCount, label %copy [%ReferenceCount 0, label %done]

done:
    ret %Resumption %resumption

copy:
    %newOldReferenceCount = sub %ReferenceCount %referenceCount, 1
    store %ReferenceCount %newOldReferenceCount, ptr %referenceCount_pointer, !alias.scope !11, !noalias !21

    %firstCopy = call %Stack @copyStack(%Stack %resumption)

    %stack_pointer = getelementptr %StackValue, %Resumption %resumption, i64 0, i32 4
    %stack = load %Stack, ptr %stack_pointer, !alias.scope !11, !noalias !21

    br label %check

check:
    %current = phi %Stack [%stack, %copy], [%next, %loop]
    %previousCopy = phi %Stack [%firstCopy, %copy], [%newCopy, %loop]

    %rest_pointer = getelementptr %StackValue, %Stack %previousCopy, i64 0, i32 4

    %isEnd = icmp eq %Stack %current, %resumption
    br i1 %isEnd, label %stop, label %loop

loop:

    %newCopy = call %Stack @copyStack(%Stack %current)

    store %Stack %newCopy, ptr %rest_pointer, !alias.scope !11, !noalias !21

    %next_pointer = getelementptr %StackValue, %Stack %current, i64 0, i32 4
    %next = load %Stack, ptr %next_pointer, !alias.scope !11, !noalias !21

    br label %check

stop:
    store %Stack %firstCopy, ptr %rest_pointer, !alias.scope !11, !noalias !21
    ret %Stack %firstCopy
}

define void @shareResumption(%Resumption %resumption) alwaysinline {
    %referenceCount_pointer = getelementptr %StackValue, %Resumption %resumption, i64 0, i32 0
    %referenceCount = load %ReferenceCount, ptr %referenceCount_pointer, !alias.scope !11, !noalias !21, !range !41
    %referenceCount.1 = add %ReferenceCount %referenceCount, 1
    store %ReferenceCount %referenceCount.1, ptr %referenceCount_pointer, !alias.scope !11, !noalias !21
    ret void
}

define void @eraseResumption(%Resumption %resumption) alwaysinline {
    %referenceCount_pointer = getelementptr %StackValue, %Resumption %resumption, i64 0, i32 0
    %referenceCount = load %ReferenceCount, ptr %referenceCount_pointer, !alias.scope !11, !noalias !21, !range !41
    switch %ReferenceCount %referenceCount, label %decr [%ReferenceCount 0, label %free]

    decr:
    %referenceCount.1 = sub %ReferenceCount %referenceCount, 1
    store %ReferenceCount %referenceCount.1, ptr %referenceCount_pointer, !alias.scope !11, !noalias !21
    ret void

    free:
    %stack_pointer = getelementptr %StackValue, %Resumption %resumption, i64 0, i32 4
    %stack = load %Stack, ptr %stack_pointer, !alias.scope !11, !noalias !21
    store %Stack null, ptr %stack_pointer, !alias.scope !11, !noalias !21
    call void @eraseStack(%Stack %stack)
    ret void
}

define void @eraseStack(%Stack %stack) alwaysinline {
    %stackPointer_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    %prompt_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 3
    %rest_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 4

    %stackPointer = load %StackPointer, ptr %stackPointer_pointer, !alias.scope !11, !noalias !21
    %prompt = load %Stack, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %rest = load %Stack, ptr %rest_pointer, !alias.scope !11, !noalias !21

    %promptStack_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    %promptStack = load %Stack, ptr %promptStack_pointer, !alias.scope !13, !noalias !23
    %isThisStack = icmp eq %Stack %promptStack, %stack
    br i1 %isThisStack, label %clearPrompt, label %free

clearPrompt:
    store %Stack null, ptr %promptStack_pointer, !alias.scope !13, !noalias !23
    br label %free

free:
    call void @eraseFrames(%Stack %stack)
    call void @erasePrompt(%Prompt %prompt)
    %capacity = call i64 @stackCapacity(%Stack %stack)
    %allocation = call ptr @stackAllocation(%Stack %stack)
    call void @releaseStack(ptr %allocation, i64 %capacity)

    %isNull = icmp eq %Stack %rest, null
    br i1 %isNull, label %done, label %next

next:
    call void @eraseStack(%Stack %rest)
    ret void

done:
    ret void
}

; The frames of a stack, from its stack pointer up to its StackValue. A frame is the return address of
; a call and, right above it, the frame of the caller. Right before the code the call returns to are the
; offsets from it to the sharer and the eraser of that frame (written by LLVM, see AArch64EffektFrames.cpp):
; they receive the start of the frame and tail call those of the next frame. The bottom of a stack returns
; to `effekt_stack_bottom`, whose sharer and eraser return.
define private ptr @frameDescriptorEntry(%StackPointer %header, i64 %index) alwaysinline {
    %returnAddress = load %ReturnAddress, ptr %header, !alias.scope !12, !noalias !22
    %offsetPointer = getelementptr i64, ptr %returnAddress, i64 %index
    %offset = load i64, ptr %offsetPointer, align 1
    %entry = getelementptr i8, ptr %returnAddress, i64 %offset
    ret ptr %entry
}

define private void @walkFrames(%Stack %stack, i64 %index) alwaysinline {
    %stackPointer_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    %stackPointer = load %StackPointer, ptr %stackPointer_pointer, !alias.scope !11, !noalias !21
    %routine = call ptr @frameDescriptorEntry(%StackPointer %stackPointer, i64 %index)
    %payload = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 1
    call void %routine(ptr %payload)
    ret void
}

define private void @shareFrames(%Stack %stack) {
    call void @walkFrames(%Stack %stack, i64 -2)
    ret void
}

define private void @eraseFrames(%Stack %stack) {
    %stackPointer_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    %stackPointer = load %StackPointer, ptr %stackPointer_pointer, !alias.scope !11, !noalias !21
    call void @eraseFramesFrom(%StackPointer %stackPointer)
    ret void
}

; Erases the frames from the given stack pointer up to the bottom of the stack, or up to a frame whose
; return address is `effekt_try_stop` (see `abort`)
define private void @eraseFramesFrom(%StackPointer %stackPointer) alwaysinline {
    %eraser = call ptr @frameDescriptorEntry(%StackPointer %stackPointer, i64 -1)
    %frame = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 1
    call void %eraser(ptr %frame)
    ret void
}

; The delimiter of an abortive reset whose body has its return address, `Leffekt_try_return`, at `returnAddress`
define private %Delimiter @mark(ptr %returnAddress) alwaysinline {
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    %prompt = call %Prompt @currentPrompt(%Stack %stack, %StackPointer %returnAddress)
    %intStack = ptrtoint %Stack %stack to i64
    %intReturnAddress = ptrtoint ptr %returnAddress to i64
    %offset = sub i64 %intStack, %intReturnAddress
    %delimiter.0 = insertvalue %Delimiter undef, %Prompt %prompt, 0
    %delimiter = insertvalue %Delimiter %delimiter.0, i64 %offset, 1
    ret %Delimiter %delimiter
}

; Aborts to the abortive reset of the delimiter, from a function whose return address is at
; `returnAddress`: erases the frames above it, of this stack and of the stacks up to the one of the
; reset, and of that stack up to the frame of the reset, whose return address it replaces by
; `effekt_try_stop` to stop the erasing there. Gives that stack, the return address of the
; call of the body of the reset (its mark), and the current stack if it erased it: its memory is freed
; after the switch, as the function that aborts may still use its frame.
define private { %Stack, %StackPointer, %Stack } @abort(ptr %returnAddress, %Delimiter %delimiter) {
entry:
    %prompt = extractvalue %Delimiter %delimiter, 0
    %offset = extractvalue %Delimiter %delimiter, 1
    %target = call %Stack @getStack(%Prompt %prompt)
    %current = call %Stack @llvm.aarch64.effekt.get.stack()
    %isCurrent = icmp eq %Stack %current, %target
    br i1 %isCurrent, label %found, label %eraseCurrent

eraseCurrent:
    call void @eraseStackFrom(%Stack %current, %StackPointer %returnAddress)
    %below = call %Stack @stackRestOf(%Stack %current)
    br label %loop

loop:
    %stack = phi %Stack [ %below, %eraseCurrent ], [ %rest, %next ]
    %isTarget = icmp eq %Stack %stack, %target
    br i1 %isTarget, label %foundBelow, label %next

next:
    %rest = call %Stack @stackRestOf(%Stack %stack)
    %stackPointer_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    %stackPointer = load %StackPointer, ptr %stackPointer_pointer, !alias.scope !11, !noalias !21
    call void @eraseStackFrom(%Stack %stack, %StackPointer %stackPointer)
    %capacity = call i64 @stackCapacity(%Stack %stack)
    %allocation = call ptr @stackAllocation(%Stack %stack)
    call void @releaseStack(ptr %allocation, i64 %capacity)
    br label %loop

foundBelow:
    %targetStackPointer_pointer = getelementptr %StackValue, %Stack %target, i64 0, i32 1
    %targetStackPointer = load %StackPointer, ptr %targetStackPointer_pointer, !alias.scope !11, !noalias !21
    br label %found

found:
    %from = phi %StackPointer [ %returnAddress, %entry ], [ %targetStackPointer, %foundBelow ]
    %left = phi %Stack [ null, %entry ], [ %current, %foundBelow ]
    %negatedOffset = sub i64 0, %offset
    %mark = getelementptr i8, %Stack %target, i64 %negatedOffset
    store ptr @effekt_try_stop, ptr %mark, !alias.scope !12, !noalias !22
    call void @eraseFramesFrom(%StackPointer %from)
    %result.0 = insertvalue { %Stack, %StackPointer, %Stack } undef, %Stack %target, 0
    %result.1 = insertvalue { %Stack, %StackPointer, %Stack } %result.0, %StackPointer %mark, 1
    %result = insertvalue { %Stack, %StackPointer, %Stack } %result.1, %Stack %left, 2
    ret { %Stack, %StackPointer, %Stack } %result
}

define private %Stack @stackRestOf(%Stack %stack) alwaysinline {
    %rest_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 4
    %rest = load %Stack, ptr %rest_pointer, !alias.scope !11, !noalias !21
    ret %Stack %rest
}

; Erases the frames of a stack from the given stack pointer, and its prompt
define private void @eraseStackFrom(%Stack %stack, %StackPointer %stackPointer) alwaysinline {
    %prompt_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 3
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %promptStack_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    %promptStack = load %Stack, ptr %promptStack_pointer, !alias.scope !13, !noalias !23
    %isThisStack = icmp eq %Stack %promptStack, %stack
    br i1 %isThisStack, label %clearPrompt, label %erase

clearPrompt:
    store %Stack null, ptr %promptStack_pointer, !alias.scope !13, !noalias !23
    br label %erase

erase:
    call void @eraseFramesFrom(%StackPointer %stackPointer)
    call void @erasePrompt(%Prompt %prompt)
    ret void
}

; Frees the stack that an abort left, if it erased it
define private void @freeLeft(%Stack %left) alwaysinline {
    %isNull = icmp eq %Stack %left, null
    br i1 %isNull, label %done, label %free

free:
    %capacity = call i64 @stackCapacity(%Stack %left)
    %allocation = call ptr @stackAllocation(%Stack %left)
    call void @releaseStack(ptr %allocation, i64 %capacity)
    br label %done

done:
    ret void
}

; What the sharers and erasers of frames call
define void @effekt_frame_bottom(ptr %frame) {
    ret void
}

define void @effekt_frame_share_object(%Object %object) {
    call void @shareObject(%Object %object)
    ret void
}

define void @effekt_frame_erase_object(%Object %object) {
    %positive = insertvalue %Pos zeroinitializer, %Object %object, 1
    call void @erasePositive(%Pos %positive)
    ret void
}

define void @effekt_frame_share_resumption(%Resumption %resumption) {
    call void @shareResumption(%Resumption %resumption)
    ret void
}

define void @effekt_frame_erase_resumption(%Resumption %resumption) {
    call void @eraseResumption(%Resumption %resumption)
    ret void
}

; Frees the stack whose bottom frame ends at the given address, right below its StackValue
define private void @freeStack(%StackPointer %stackPointer) alwaysinline {
    %capacity = call i64 @stackCapacity(%Stack %stackPointer)
    %allocation = call ptr @stackAllocation(%Stack %stackPointer)
    call void @releaseStack(ptr %allocation, i64 %capacity)
    ret void
}

; RTS initialization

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

; Arguments beyond the registers: the caller stores them here right before the call, the callee
; loads them on entry (see `splitArguments` in the generator).
@effekt_arguments = global [64 x i64] zeroinitializer

; Entering Effekt code from C, and leaving it
;
; C enters Effekt code only through the functions below. Each runs a stack: a fresh one, whose bottom
; return address `effekt_stack_exit` finishes it, or a suspended one, which an async extern was given.
; It calls effekt_switch natively from the entry stack `@effekt_entry`, which holds the return
; addresses into C. Effekt code leaves to the innermost of them through `effekt_exit`: when a fresh
; stack is finished, or when an async extern has handed its stack on.

@effekt_entry_memory = global [4096 x ptr] zeroinitializer
@effekt_entry = global %StackValue { %ReferenceCount 0, %StackPointer getelementptr (i8, ptr @effekt_entry_memory, i64 32768), %Limit @effekt_entry_memory, %Prompt null, %Stack null }

module asm ".globl _effekt_exit"
module asm ".p2align 2"
module asm "_effekt_exit:"
module asm "  adrp x20, _effekt_entry@PAGE"
module asm "  add x20, x20, _effekt_entry@PAGEOFF"
module asm "  ldr x21, [x20, #8]"
module asm "  ldr x16, [x21], #8"
module asm "  br x16"

; the return address at the bottom of a fresh stack entered from C
module asm ".p2align 2"
module asm "  .quad _effekt_frame_bottom - _effekt_stack_exit"
module asm "  .quad _effekt_frame_bottom - _effekt_stack_exit"
module asm ".globl _effekt_stack_exit"
module asm "_effekt_stack_exit:"
module asm "  b _effekt_finish"

declare effektcc %Return @effekt_exit()
@effekt_stack_exit = external global i8

define effektcc %Return @effekt_finish() {
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    call %Stack @finishStack(%Stack %stack)
    %left = musttail call effektcc %Return @effekt_exit()
    ret %Return %left
}

define private %Stack @withEmptyStack() {
    %stack = call %Stack @freshStack(%Stack null)
    %bottom = call %StackPointer @restoreStackPointer(%Stack %stack)
    store ptr @effekt_stack_exit, ptr %bottom, !alias.scope !12, !noalias !22
    ret %Stack %stack
}

; the current stack, its stack pointer saved in it, for an async extern to hand on
define private %Stack @handOverStack() alwaysinline {
    %stack = call %Stack @llvm.aarch64.effekt.get.stack()
    %stackPointer = call %StackPointer @llvm.aarch64.effekt.get.sp()
    %saved = call %Stack @saveStackPointer(%Stack %stack, %StackPointer %stackPointer)
    ret %Stack %saved
}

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

define private effektcc %Return @enteredTopLevel(%Stack %previous, ptr %self, ptr %entry) {
    %returned = musttail call effektcc %Return %entry()
    ret %Return %returned
}

define ccc void @resume_Int(%Stack %stack, %Int %argument) noinline {
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredResume_Int, %Int %argument)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define private effektcc %Return @enteredResume_Int(%Stack %previous, ptr %self, %Int %argument) {
    %returned = insertvalue %Return poison, %Int %argument, 0
    ret %Return %returned
}

define ccc void @resume_Pos(%Stack %stack, %Pos %argument) noinline {
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredResume_Pos, %Pos %argument)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define private effektcc %Return @enteredResume_Pos(%Stack %previous, ptr %self, %Pos %argument) {
    %tag = extractvalue %Pos %argument, 0
    %object = extractvalue %Pos %argument, 1
    %returned.0 = insertvalue %Return poison, i64 %tag, 0
    %returned = insertvalue %Return %returned.0, ptr %object, 1
    ret %Return %returned
}

define ccc void @run(%Neg %function) noinline {
    %stack = call %Stack @withEmptyStack()
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredRun, %Neg %function)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define private effektcc %Return @enteredRun(%Stack %previous, ptr %self, %Neg %function) {
    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointer = load ptr, ptr %arrayPointer, !alias.scope !15, !noalias !25
    %returned = musttail call effektcc %Return %functionPointer(%Object %object)
    ret %Return %returned
}

define ccc void @run_Int(%Neg %function, %Int %argument) noinline {
    %stack = call %Stack @withEmptyStack()
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredRun_Int, %Neg %function, %Int %argument)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define private effektcc %Return @enteredRun_Int(%Stack %previous, ptr %self, %Neg %function, %Int %argument) {
    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointer = load ptr, ptr %arrayPointer, !alias.scope !15, !noalias !25
    %returned = musttail call effektcc %Return %functionPointer(%Object %object, %Int %argument)
    ret %Return %returned
}

define ccc void @run_Pos(%Neg %function, %Pos %argument) noinline {
    %stack = call %Stack @withEmptyStack()
    %saved = call { ptr, ptr } @enterFromC()
    call effektcc %Return @effekt_switch(%Stack %stack, ptr @enteredRun_Pos, %Neg %function, %Pos %argument)
    call void @leaveToC({ ptr, ptr } %saved)
    ret void
}

define private effektcc %Return @enteredRun_Pos(%Stack %previous, ptr %self, %Neg %function, %Pos %argument) {
    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointer = load ptr, ptr %arrayPointer, !alias.scope !15, !noalias !25
    %returned = musttail call effektcc %Return %functionPointer(%Object %object, %Pos %argument)
    ret %Return %returned
}


define ccc %Pos @coerceNegPos(%Neg %neg) {
    %arrayPointer = extractvalue %Neg %neg, 0
    %object = extractvalue %Neg %neg, 1
    %tagValue = ptrtoint ptr %arrayPointer to i64
    %boxed1 = insertvalue %Pos undef, i64 %tagValue, 0
    %boxed2 = insertvalue %Pos %boxed1, ptr %object, 1
    ret %Pos %boxed2
}

define ccc %Neg @coercePosNeg(%Pos %pos) {
    %tagValue = extractvalue %Pos %pos, 0
    %object = extractvalue %Pos %pos, 1
    %arrayPointer = inttoptr i64 %tagValue to ptr
    %unboxed1 = insertvalue %Neg undef, ptr %arrayPointer, 0
    %unboxed2 = insertvalue %Neg %unboxed1, ptr %object, 1
    ret %Neg %unboxed2
}

define ccc %Pos @coerceIntPos(%Int %input) {
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %input, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc %Int @coercePosInt(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    ret %Int %unboxed
}

define ccc %Pos @coerceBytePos(%Byte %input) {
    %extended = sext i8 %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %extended, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc %Byte @coercePosByte(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %truncated = trunc i64 %unboxed to i8
    ret i8 %truncated
}

define ccc %Pos @coerceBoolPos(%Bool %input) {
    %extended = zext i1 %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %extended, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc %Bool @coercePosBool(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %truncated = trunc i64 %unboxed to i1
    ret i1 %truncated
}

define ccc %Pos @coerceI8Pos(i8 %input) {
    %extended = sext i8 %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %extended, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc i8 @coercePosI8(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %truncated = trunc i64 %unboxed to i8
    ret i8 %truncated
}

define ccc %Pos @coerceU8Pos(i8 %input) {
    %extended = zext i8 %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %extended, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc i8 @coercePosU8(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %truncated = trunc i64 %unboxed to i8
    ret i8 %truncated
}

define ccc %Pos @coerceI16Pos(i16 %input) {
    %extended = sext i16 %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %extended, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc i16 @coercePosI16(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %truncated = trunc i64 %unboxed to i16
    ret i16 %truncated
}

define ccc %Pos @coerceU16Pos(i16 %input) {
    %extended = zext i16 %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %extended, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc i16 @coercePosU16(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %truncated = trunc i64 %unboxed to i16
    ret i16 %truncated
}

define ccc %Pos @coerceI32Pos(i32 %input) {
    %extended = sext i32 %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %extended, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc i32 @coercePosI32(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %truncated = trunc i64 %unboxed to i32
    ret i32 %truncated
}

define ccc %Pos @coerceU32Pos(i32 %input) {
    %extended = zext i32 %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %extended, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc i32 @coercePosU32(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %truncated = trunc i64 %unboxed to i32
    ret i32 %truncated
}

define ccc %Pos @coerceDoublePos(%Double %input) {
    %number = bitcast double %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %number, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc %Double @coercePosDouble(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %d = bitcast i64 %unboxed to double
    ret %Double %d
}

define ccc %Pos @coerceFloatPos(float %input) {
    %ext    = fpext float %input to double
    %number = bitcast double %ext to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %number, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc float @coercePosFloat(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %d = bitcast i64 %unboxed to double
    %trunc = fptrunc double %d to float
    ret float %trunc
}

define ccc %Pos @coercePtrPos(ptr %input) {
    %number = ptrtoint ptr %input to i64
    %boxed1 = insertvalue %Pos zeroinitializer, i64 %number, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object null, 1
    ret %Pos %boxed2
}

define ccc ptr @coercePosPtr(%Pos %input) {
    %unboxed = extractvalue %Pos %input, 0
    %d = inttoptr i64 %unboxed to ptr
    ret ptr %d
}

define ccc %Pos @coerceObjPos(%CObject %input) {
    entry:
    %isNull = icmp eq %CObject %input, null
    br i1 %isNull, label %done, label %next

    next:
    %header = getelementptr %Header, ptr %input, i64 -1
    br label %done

    done:
    %object = phi %Object [ null, %entry ], [ %header, %next ]
    %boxed1 = insertvalue %Pos zeroinitializer, i64 0, 0
    %boxed2 = insertvalue %Pos %boxed1, %Object %object, 1
    ret %Pos %boxed2
}

define ccc %CObject @coercePosObj(%Pos %input) {
    entry:
    %object = extractvalue %Pos %input, 1
    %isNull = icmp eq %Object %object, null
    br i1 %isNull, label %done, label %next

    next:
    %environment = call %Environment @objectEnvironment(%Object %object)
    br label %done

    done:
    %result = phi %CObject [ null, %entry ], [ %environment, %next ]
    ret %CObject %result
}

; Scope domains
!0 = !{!"types"}

; Scopes
!1 = !{!"stackBase", !0}
!2 = !{!"stackPointer", !0}
!3 = !{!"prompt", !0}
!4 = !{!"object", !0}
!5 = !{!"vtable", !0}
!6 = !{!"arguments", !0}
!7 = !{!"element", !0}

; Scope lists
!11 = !{!1} ; stackBase
!12 = !{!2} ; stackPointer
!13 = !{!3} ; prompt
!14 = !{!4} ; object
!15 = !{!5} ; vtable
!16 = !{!6} ; arguments
!17 = !{!7} ; element (of an array)

!21 = !{    !2, !3, !4, !5, !6, !7} ; not stackBase
!22 = !{!1,     !3, !4, !5, !6, !7} ; not stackPointer
!23 = !{!1, !2,     !4, !5, !6, !7} ; not prompt
!24 = !{!1, !2, !3,     !5, !6, !7} ; not object
!25 = !{!1, !2, !3, !4,     !6, !7} ; not vtable
!26 = !{!1, !2, !3, !4, !5,     !7} ; not arguments
!27 = !{!1, !2, !3, !4, !5, !6    } ; not element
!28 = !{!1, !2, !3, !4, !5, !6, !7} ; none of the above

; Ranges
!41 = !{i64 0, i64 9223372036854775807} ; positive i64

; Empty node shared by !invariant.group and !invariant.load
!60 = !{}
