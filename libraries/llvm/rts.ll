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
; A call stores the return address in a slot that the caller's frame has at its low end and jumps; a
; return jumps to it. Neither moves the stack pointer. The sharer and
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

; What an Effekt function returns, %Return, is defined by the generator: as many words of results as the
; architecture returns in registers (twenty on AArch64, x0 first, and twelve on x86-64, rax first, see
; RetCC_AArch64_Effekt and RetCC_X86_64_Effekt in LLVM); the words a function does not return are poison. Guaranteed tail
; calls pass on what the callee returns, so a function only returns at the end of a chain of tail
; calls, to whoever called the first one natively. The current stack and its stack pointer are in
; registers: x20 and x21 on AArch64, r14 and r15 on x86-64.

declare ptr @llvm.effekt.get.stack()
declare ptr @llvm.addressofreturnaddress.p0()
declare void @llvm.effekt.set.stack(ptr)
declare ptr @llvm.effekt.get.sp()
declare void @llvm.effekt.set.sp(ptr)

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
%Unit = type {}
%Char = type i64

; Foreign imports

declare noalias noundef ptr @malloc(i64 noundef zeroext)
declare void @free(ptr allocptr noundef nocapture)
declare noalias noundef ptr @realloc(ptr allocptr nocapture, i64 noundef zeroext)
declare noalias noundef ptr @calloc(i64 noundef zeroext, i64 noundef zeroext)
declare ptr @memcpy(ptr, ptr, i64 zeroext)
declare i64 @llvm.ctlz.i64 (i64 , i1)
declare i64 @llvm.cttz.i64 (i64 , i1)
declare i64 @llvm.umax.i64 (i64, i64)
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
    %prompt = call %Prompt @acquireStackSlot(i64 6) ; a 64-byte slot
    store %PromptValue zeroinitializer, %Prompt %prompt, !alias.scope !13, !noalias !23
    ret %Prompt %prompt
}

; Garbage collection
;
; Stacks and prompts live in slots of 64 bytes and of 512 bytes times a power of four (2K, 8K, ...), from an area that
; main.c maps (with a guard page after it). The area holds where its unused rest starts and a free list for each class
; of slot, where a slot's class is log_2 of its size. A slot goes onto its free list when the stack or prompt in it
; dies, and is taken from there before the area's unused rest. For objects, see "Small object allocator" below.

%Arena = type { ptr, [64 x ptr] }
@effekt_stacks = external global %Arena

define private noalias ptr @acquireStackSlot(i64 %class) alwaysinline {
entry:
    %list = getelementptr %Arena, ptr @effekt_stacks, i64 0, i32 1, i64 %class
    %free = load ptr, ptr %list
    %hasFree = icmp ne ptr %free, null
    br i1 %hasFree, label %reuseFree, label %bump

reuseFree:
    %freeNext = load ptr, ptr %free
    store ptr %freeNext, ptr %list
    ret ptr %free

bump:
    %fresh = load ptr, ptr @effekt_stacks
    %size = shl i64 1, %class
    %nextBump = getelementptr i8, ptr %fresh, i64 %size
    store ptr %nextBump, ptr @effekt_stacks
    ret ptr %fresh
}

define private void @releaseStackSlot(ptr %slot, i64 %class) alwaysinline {
    %list = getelementptr %Arena, ptr @effekt_stacks, i64 0, i32 1, i64 %class
    %head = load ptr, ptr %list
    store ptr %head, ptr %slot
    store ptr %slot, ptr %list
    ret void
}

define private noalias %Object @newObject(%Eraser %eraser, i64 %environmentSize) alwaysinline {
    %headerSize = ptrtoint ptr getelementptr (%Header, ptr null, i64 1) to i64
    %size = add i64 %environmentSize, %headerSize
    %object = call ptr @malloc(i64 %size)
    call void @initializeObject(%Object %object, %Eraser %eraser)
    ret %Object %object
}

; An object in a slot of the given size (see below)
define private noalias %Object @newSlotObject(%Eraser %eraser, i64 %slotSize) alwaysinline {
    %slot = call ptr @acquireSlot(i64 %slotSize)
    ; the slot may have held an object with another eraser: this object must not be
    ; the same pointer for LLVM, which considers the eraser at a pointer invariant
    %object = call ptr @llvm.launder.invariant.group(ptr %slot)
    call void @initializeObject(%Object %object, %Eraser %eraser)
    ret %Object %object
}

define private void @initializeObject(%Object %object, %Eraser %eraser) alwaysinline {
    %objectReferenceCount = getelementptr %Header, ptr %object, i64 0, i32 0
    %objectEraser = getelementptr %Header, ptr %object, i64 0, i32 1
    store %ReferenceCount 0, ptr %objectReferenceCount, !alias.scope !14, !noalias !24
    store %Eraser %eraser, ptr %objectEraser, !alias.scope !14, !noalias !24, !invariant.group !60
    ret void
}

; Small object allocator
;
; Objects of at most 128 bytes that the generator allocates live in slots, whose sizes are multiples of 16 bytes.
; When an object dies, its slot goes onto the free list for its size, linked through the first word, and the next
; object of that size reuses it. If there is none, a new slot is cut off the current chunk of memory, and when that
; is used up, off the next one. Slots are never returned to the system allocator. All other objects, such as those
; that C allocates with `effekt_alloc`, use the system allocator.

; Indexed by size / 16
@freeSlots = private global [9 x ptr] zeroinitializer

; The unused rest of the current chunk
@chunk = private global ptr null
@chunkEnd = private global ptr null

define private ptr @freeSlotList(i64 %size) alwaysinline {
    %index = lshr exact i64 %size, 4
    %list = getelementptr [9 x ptr], ptr @freeSlots, i64 0, i64 %index
    ret ptr %list
}

define private ptr @acquireSlot(i64 %size) alwaysinline {
entry:
    %list = call ptr @freeSlotList(i64 %size)
    %head = load ptr, ptr %list
    %isEmpty = icmp eq ptr %head, null
    br i1 %isEmpty, label %cut, label %reuse

reuse:
    %next = load ptr, ptr %head, !alias.scope !14, !noalias !24
    store ptr %next, ptr %list
    ret ptr %head

cut:
    %slot = load ptr, ptr @chunk
    %rest = getelementptr i8, ptr %slot, i64 %size
    %end = load ptr, ptr @chunkEnd
    %fits = icmp ule ptr %rest, %end
    br i1 %fits, label %take, label %fetch

take:
    store ptr %rest, ptr @chunk
    ret ptr %slot

fetch:
    call void @fetchChunk()
    %first = load ptr, ptr @chunk
    %firstRest = getelementptr i8, ptr %first, i64 %size
    store ptr %firstRest, ptr @chunk
    ret ptr %first
}

define private void @releaseSlot(%Object %object, i64 %size) alwaysinline {
    %list = call ptr @freeSlotList(i64 %size)
    %head = load ptr, ptr %list
    store ptr %head, ptr %object, !alias.scope !14, !noalias !24
    store ptr %object, ptr %list
    ret void
}

define private void @fetchChunk() noinline cold {
entry:
    %chunk = call ptr @malloc(i64 1048576) ; 1 MiB
    %isNull = icmp eq ptr %chunk, null
    br i1 %isNull, label %fail, label %use

use:
    %end = getelementptr i8, ptr %chunk, i64 1048576
    store ptr %chunk, ptr @chunk
    store ptr %end, ptr @chunkEnd
    ret void

fail:
    call void @out_of_memory()
    unreachable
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

define void @"share.%Unit"(%Unit %value) alwaysinline {
    ret void
}

define void @"erase.%Unit"(%Unit %value) alwaysinline {
    ret void
}

define void @"share.double"(double %value) alwaysinline {
    ret void
}

define void @"erase.double"(double %value) alwaysinline {
    ret void
}

define void @"share.float"(float %value) alwaysinline {
    ret void
}

define void @"erase.float"(float %value) alwaysinline {
    ret void
}

define void @"share.ptr"(ptr %value) alwaysinline {
    ret void
}

define void @"erase.ptr"(ptr %value) alwaysinline {
    ret void
}

define void @"share.%CObject"(%CObject %value) alwaysinline {
    tail call void @effekt_share(%CObject %value)
    ret void
}

define void @"erase.%CObject"(%CObject %value) alwaysinline {
    tail call void @effekt_erase(%CObject %value)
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
    %stack = call %Stack @llvm.effekt.get.stack()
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
    %newSize = call i64 @grownStackCapacity(i64 %nextSize)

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

; Stack allocator
;
; A stack lives in a slot of 512 bytes times a power of four, from the arena of stacks; its capacity (from its limit to the end of its
; StackValue) is the slot's size.

; The capacity of a stack whose used part grows to more than %size bytes
define private i64 @grownStackCapacity(i64 %size) alwaysinline {
    %leadingZeros = call i64 @llvm.ctlz.i64(i64 %size, i1 false)
    %bits = sub i64 64, %leadingZeros ; 2^bits > size
    %odd = or i64 %bits, 1
    %class = call i64 @llvm.umax.i64(i64 %odd, i64 9)
    %capacity = shl i64 1, %class
    ret i64 %capacity
}

define private ptr @acquireStack(i64 %capacity) alwaysinline {
    %class = call i64 @llvm.cttz.i64(i64 %capacity, i1 true)
    %stack = call ptr @acquireStackSlot(i64 %class)
    ret ptr %stack
}

define private void @releaseStack(ptr %allocation, i64 %capacity) alwaysinline {
    %class = call i64 @llvm.cttz.i64(i64 %capacity, i1 true)
    call void @releaseStackSlot(ptr %allocation, i64 %class)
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

; The routines here are called by code that the backend emits (the prologue, and the sharers and erasers of
; frames), which LTO does not see: llvm.used keeps them.
@llvm.used = appending global [9 x ptr] [ptr @effektGrowStack, ptr @effekt_frame_bottom, ptr @effekt_finish,
    ptr @effekt_frame_share_object, ptr @effekt_frame_erase_object,
    ptr @effekt_frame_share_resumption, ptr @effekt_frame_erase_resumption,
    ptr @effekt_share, ptr @effekt_erase], section "llvm.metadata"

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
;
; effekt_switch and the other routines in assembly are in rts.S.

declare effektcc %Return @effekt_switch()
declare effektcc %Return @effekt_abort_switch()
declare effektcc %Return @effekt_try()
@effekt_stack_bottom = external global i8
@effekt_try_stop = external global i8

define private { %Stack, %Delimiter } @resetPrepare() alwaysinline {
    %stack = call %Stack @llvm.effekt.get.stack()
    %fresh = call %Stack @freshStack(%Stack %stack)
    %prompt_pointer = getelementptr %StackValue, %Stack %fresh, i64 0, i32 3
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %delimiter = insertvalue %Delimiter zeroinitializer, %Prompt %prompt, 0
    %result.0 = insertvalue { %Stack, %Delimiter } undef, %Stack %fresh, 0
    %result = insertvalue { %Stack, %Delimiter } %result.0, %Delimiter %delimiter, 1
    ret { %Stack, %Delimiter } %result
}

define private %Stack @stackRest() alwaysinline {
    %stack = call %Stack @llvm.effekt.get.stack()
    %rest_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 4
    %rest = load %Stack, ptr %rest_pointer, !alias.scope !11, !noalias !21
    ret %Stack %rest
}

define private { %Resumption, %Stack } @shiftPrepare(%Delimiter %delimiter) alwaysinline {
    %prompt = extractvalue %Delimiter %delimiter, 0
    %stack = call %Stack @llvm.effekt.get.stack()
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
    %stack = call %Stack @llvm.effekt.get.stack()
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

    %size = shl i64 1, 9 ; the smallest stack capacity: a 512-byte slot
    %limit = call ptr @acquireStack(i64 %size)
    %stack = call %Stack @stackAt(ptr %limit, i64 %size)
    ; the bottom of the stack: the return address `effekt_stack_bottom`. An Effekt function is entered with its
    ; return address right below an address divisible by 16, as x86-64 needs. A StackValue takes 40 bytes at the
    ; end of a slot, which is aligned to 64 bytes, so there are 8 bytes between them.
    %stackPointer = getelementptr i8, %Stack %stack, i64 -16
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
    call void @releaseStackSlot(ptr %prompt, i64 6)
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
    %stack = call %Stack @llvm.effekt.get.stack()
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
    %current = call %Stack @llvm.effekt.get.stack()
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

; Results beyond the registers: the callee stores them here right before it returns, the caller loads them right
; after the call (see `returnValues` in the generator). LLVM passes the arguments beyond the registers in
; `effekt_more_arguments` (see rts.S).
@effekt_arguments = global [64 x i64] zeroinitializer

; Entering Effekt code from C, and leaving it
;
; C enters Effekt code only through the functions below. Each runs a stack: a fresh one, whose bottom
; return address `effekt_stack_exit` finishes it, or a suspended one, which an async extern was given.
; Effekt code uses the registers that C expects to be preserved, so C enters it through a routine in assembly
; (see rts.S): effekt_enter(stack, function, ...) saves them on the C stack, makes `stack` the current stack and
; goes on with function(null, function, ...), with up to four more words of arguments. It returns when Effekt
; code leaves through `effekt_exit`: when a fresh stack is finished, or when an async extern has handed its
; stack on.

declare ccc void @effekt_enter()
declare effektcc %Return @effekt_exit()
@effekt_stack_exit = external global i8

define effektcc %Return @effekt_finish() {
    %stack = call %Stack @llvm.effekt.get.stack()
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

; the current stack, for an async extern to hand on, with the stack pointer at which it resumes saved in it:
; the address of the wrapper's return address, which the wrapper takes (`llvm.addressofreturnaddress`), so
; that resuming returns to the wrapper's caller whatever frame the wrapper has
define private %Stack @handOverStack(%StackPointer %stackPointer) alwaysinline {
    %stack = call %Stack @llvm.effekt.get.stack()
    %saved = call %Stack @saveStackPointer(%Stack %stack, %StackPointer %stackPointer)
    ret %Stack %saved
}

define private effektcc %Return @enteredTopLevel(%Stack %previous, ptr %self, ptr %entry) {
    %returned = musttail call effektcc %Return %entry()
    ret %Return %returned
}

define private effektcc %Return @enteredResume_Int(%Stack %previous, ptr %self, %Int %argument) {
    %returned = insertvalue %Return poison, %Int %argument, 0
    ret %Return %returned
}

define private effektcc %Return @enteredResume_Unit(%Stack %previous, ptr %self) {
    ret %Return poison
}

define private effektcc %Return @enteredResume_Pos(%Stack %previous, ptr %self, %Pos %argument) {
    %tag = extractvalue %Pos %argument, 0
    %object = extractvalue %Pos %argument, 1
    %returned.0 = insertvalue %Return poison, i64 %tag, 0
    %returned = insertvalue %Return %returned.0, ptr %object, 1
    ret %Return %returned
}

define private effektcc %Return @enteredRun(%Stack %previous, ptr %self, %Neg %function) {
    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointer = load ptr, ptr %arrayPointer, !alias.scope !15, !noalias !25
    %returned = musttail call effektcc %Return %functionPointer(%Object %object)
    ret %Return %returned
}

define private effektcc %Return @enteredRun_Int(%Stack %previous, ptr %self, %Neg %function, %Int %argument) {
    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointer = load ptr, ptr %arrayPointer, !alias.scope !15, !noalias !25
    %returned = musttail call effektcc %Return %functionPointer(%Object %object, %Int %argument)
    ret %Return %returned
}

define private effektcc %Return @enteredRun_Pos(%Stack %previous, ptr %self, %Neg %function, %Pos %argument) {
    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointer = load ptr, ptr %arrayPointer, !alias.scope !15, !noalias !25
    %returned = musttail call effektcc %Return %functionPointer(%Object %object, %Pos %argument)
    ret %Return %returned
}

define ccc void @runTopLevel(ptr %entry) noinline {
    %stack = call %Stack @withEmptyStack()
    call void @effekt_enter(%Stack %stack, ptr @enteredTopLevel, ptr %entry)
    ret void
}

define ccc void @resume_Int(%Stack %stack, %Int %argument) noinline {
    call void @effekt_enter(%Stack %stack, ptr @enteredResume_Int, %Int %argument)
    ret void
}

define ccc void @resume_Unit(%Stack %stack) noinline {
    call void @effekt_enter(%Stack %stack, ptr @enteredResume_Unit)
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

define ccc %Pos @coerceUnitPos(%Unit %input) {
    ret %Pos zeroinitializer
}

define ccc %Unit @coercePosUnit(%Pos %input) {
    ret %Unit zeroinitializer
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
