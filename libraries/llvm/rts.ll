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


; A Frame has the following layout
;
;         frame (on the stack)                 return address (in code)
;   +-------[ FrameHeader ]-------+          +-------------------------+
;   | ReturnAddress  -------------+--\       | sharer offset           |---> Sharer
;   +-----------------------------+   \      | eraser offset           |---> Eraser
;   | Payload ...                 |    \---> | code ...                |
;   +-----------------------------+          +-------------------------+
;
; A sharer / eraser of a frame are stored before its return address (as LLVM prefix data).

; A stack pointer points to the top-most frame followed by all other frames.
;
; For example
;
;     +--------------------+   <- Limit
;     :                    :
;     :                    :   <- StackPointer
;     +--------------------+
;     | FrameHeader        |
;     |    z               |
;     |    y               |
;     |    x               |
;     +--------------------+
;     | ... next frame ... |
;     +--------------------+
;     :        ...         :
;     +--------------------+ <- Base
%StackPointer = type ptr
%Base = type %StackPointer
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

; Delimits a computation: the prompt of a stack and an offset in it.
; Offset 0 delimits at the bottom of the prompt's own stack (reset); any other offset marks a position
; inside the stack (abortive reset), where an abort returns to.
%Delimiter = type { %Prompt, i64 }

; This is used for two purposes:
;   - a refied first-class list of stacks (cyclic linked-list)
;   - as part of an intrusive linked-list of stacks (meta stack)
%StackValue = type { %ReferenceCount, %StackPointer, %Limit, %Prompt, %Stack }



; Positive data types consist of a (type-local) tag and a heap object
%Pos = type {i64, %Object}

; Negative types (codata) consist of a vtable and a heap object
%Neg = type {ptr, %Object}

; Reference to a mutable variable (prompt, offset)
%Reference = type { %Prompt, i64 }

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

define private %Delimiter @currentDelimiter(%Stack %stack, %StackPointer %stackPointer) alwaysinline {
    %prompt = call %Prompt @currentPrompt(%Stack %stack, %StackPointer %stackPointer)
    %delimiter = insertvalue %Delimiter { %Prompt undef, i64 0 }, %Prompt %prompt, 0
    ret %Delimiter %delimiter
}

; The current position of the current stack, never 0 since the stack starts after its header
define private %Delimiter @mark(%Stack %stack, %StackPointer %stackPointer) alwaysinline {
    %intStackPointer = ptrtoint %StackPointer %stackPointer to i64
    %intBase = ptrtoint %Stack %stack to i64
    %offset = sub i64 %intStackPointer, %intBase
    %prompt = call %Prompt @currentPrompt(%Stack %stack, %StackPointer %stackPointer)
    %delimiter.0 = insertvalue %Delimiter undef, %Prompt %prompt, 0
    %delimiter = insertvalue %Delimiter %delimiter.0, i64 %offset, 1
    ret %Delimiter %delimiter
}

define private noalias %Prompt @freshPrompt() {
    %promptSize = ptrtoint ptr getelementptr (%PromptValue, ptr null, i64 1) to i64
    %prompt = call %Prompt @malloc(i64 %promptSize)
    store %PromptValue zeroinitializer, %Prompt %prompt, !alias.scope !13, !noalias !23
    ret %Prompt %prompt
}

; Garbage collection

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

define private ptr @getVarPointer(%Stack %stack, %StackPointer %stackPointer, %Reference %reference) {
    %prompt = extractvalue %Reference %reference, 0
    %offset = extractvalue %Reference %reference, 1

    %targetStack = call %Stack @getStack(%Prompt %prompt)
    %varPointer = getelementptr i8, %Base %targetStack, i64 %offset
    ret ptr %varPointer
}

define private %Reference @newReference(%Stack %stack, %StackPointer %stackPointer) alwaysinline {
    %intStack = ptrtoint %StackPointer %stackPointer to i64
    %intBase = ptrtoint %Stack %stack to i64

    %offset = sub i64 %intStack, %intBase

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
    %nextStackPointer = getelementptr i8, %StackPointer %stackPointer, i64 %n
    %isInside = icmp ule %StackPointer %nextStackPointer, %limit
    br i1 %isInside, label %done, label %realloc

done:
    %stackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %stack, 0
    %stackAndPointer = insertvalue {%Stack, %StackPointer} %stackAndPointer.0, %StackPointer %stackPointer, 1
    ret {%Stack, %StackPointer} %stackAndPointer

realloc:
    %intStackPointer = ptrtoint %StackPointer %stackPointer to i64
    %intBase = ptrtoint %Stack %stack to i64

    %size = sub i64 %intStackPointer, %intBase
    %nextSize = add i64 %size, %n
    %newSize = call i64 @nextPowerOfTwo(i64 %nextSize)

    %newStack = call ptr @growStack(%Stack %stack, i64 %size, i64 %newSize)
    %newLimit = getelementptr i8, %Base %newStack, i64 %newSize
    %newStackPointer = getelementptr i8, %Base %newStack, i64 %size

    %newLimit_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 2
    store %Limit %newLimit, ptr %newLimit_pointer, !alias.scope !11, !noalias !21

    %prompt_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 3
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %promptStack = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    store %Stack %newStack, ptr %promptStack, !alias.scope !13, !noalias !23

    %newStackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %newStack, 0
    %newStackAndPointer = insertvalue {%Stack, %StackPointer} %newStackAndPointer.0, %StackPointer %newStackPointer, 1
    ret {%Stack, %StackPointer} %newStackAndPointer
}

define private %StackPointer @stackAllocate(%StackPointer %stackPointer, i64 %n) alwaysinline {
    %nextStackPointer = getelementptr i8, %StackPointer %stackPointer, i64 %n
    ret %StackPointer %nextStackPointer
}

define private %StackPointer @stackDeallocate(%Stack %stack, %StackPointer %stackPointer, i64 %n) {
    %limit_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 2
    %limit = load %Limit, ptr %limit_pointer, !alias.scope !11, !noalias !21
    %isInside = icmp ule %StackPointer %stackPointer, %limit
    call void @llvm.assume(i1 %isInside)

    %o = sub i64 0, %n
    %newStackPointer = getelementptr i8, %StackPointer %stackPointer, i64 %o

    ret %StackPointer %newStackPointer
}

define private i64 @nextPowerOfTwo(i64 %x) {
    %leadingZeros = call i64 @llvm.ctlz.i64(i64 %x, i1 false)
    %numBits = sub i64 64, %leadingZeros
    %result = shl i64 1, %numBits
    ret i64 %result
}

define private void @assumeFrameHeaderWasPopped(%Stack %stack, %StackPointer %stackPointer) alwaysinline {
    %oldStackPointer = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 1

    %limit_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 2
    %limit = load %Limit, ptr %limit_pointer, !alias.scope !11, !noalias !21
    %isInside = icmp ule %StackPointer %oldStackPointer, %limit
    call void @llvm.assume(i1 %isInside)
    ret void
}

; Small stack allocator
;
; A stack is small if its capacity (`limit - base`) is at most 64kB. Free small stacks are kept for reuse
; in one list per capacity, linked through their first word, and are never returned to the system
; allocator. Large stacks use the system allocator, whose `realloc` can grow them without copying.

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

define private i64 @stackCapacity(%Stack %stack) alwaysinline {
    %limit_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 2
    %limit = load %Limit, ptr %limit_pointer, !alias.scope !11, !noalias !21
    %intLimit = ptrtoint %Limit %limit to i64
    %intBase = ptrtoint %Stack %stack to i64
    %capacity = sub i64 %intLimit, %intBase
    ret i64 %capacity
}

; A small stack's used part moves into a new stack of the new capacity and the old one is released.
; A large stack is `realloc`ed.
define private ptr @growStack(%Stack %stack, i64 %used, i64 %newCapacity) noinline {
entry:
    %capacity = call i64 @stackCapacity(%Stack %stack)
    %isSmall = call i1 @isSmallStack(i64 %capacity)
    br i1 %isSmall, label %small, label %large

large:
    %reallocated = call ptr @realloc(ptr %stack, i64 %newCapacity)
    ret ptr %reallocated

small:
    %newStack = call ptr @acquireStack(i64 %newCapacity)
    %copied = call ptr @memcpy(ptr %newStack, ptr %stack, i64 %used)
    call void @releaseStack(ptr %stack, i64 %capacity)
    ret ptr %newStack
}

; Meta-stack management

define private %Stack @freshStack(%Stack %rest) {

    %prompt = call %Prompt @freshPrompt()

    %size = shl i64 1, 7 ; the smallest stack capacity, the first used entry of @freeSmallStacks
    %stack = call ptr @acquireStack(i64 %size)
    %stackPointer = getelementptr %StackValue, %Stack %stack, i64 1
    %limit = getelementptr i8, ptr %stack, i64 %size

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

define private {%Stack, %StackPointer} @resume(%Stack %stack, %StackPointer %stackPointer, %Resumption %resumption) {
    %oldStack = call %Stack @saveStackPointer(%Stack %stack, %StackPointer %stackPointer)
    %uniqueResumption = call %Resumption @uniqueStack(%Resumption %resumption)
    %rest_pointer = getelementptr %StackValue, %Resumption %uniqueResumption, i64 0, i32 4
    %start = load %Stack, ptr %rest_pointer, !alias.scope !11, !noalias !21
    call void @revalidate(%Stack %start)

    store %Stack %oldStack, ptr %rest_pointer, !alias.scope !11, !noalias !21

    %restored = call %StackPointer @restoreStackPointer(%Stack %start)
    %stackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %start, 0
    %stackAndPointer = insertvalue {%Stack, %StackPointer} %stackAndPointer.0, %StackPointer %restored, 1
    ret {%Stack, %StackPointer} %stackAndPointer
}

define private {%Resumption, {%Stack, %StackPointer}} @shift(%Stack %stack, %StackPointer %stackPointer, %Delimiter %delimiter) {
    %prompt = extractvalue %Delimiter %delimiter, 0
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

; A shift whose continuation is not used. At a stack's own prompt, it shifts and erases the continuation.
; At a mark, it aborts: it erases the stacks above the marked stack and the frames above the mark.
define private {%Stack, %StackPointer} @shiftAndErase(%Stack %stack, %StackPointer %stackPointer, %Delimiter %delimiter) {
    %offset = extractvalue %Delimiter %delimiter, 1
    %isStack = icmp eq i64 %offset, 0
    br i1 %isStack, label %shift, label %abort

shift:
    %pair = call {%Resumption, {%Stack, %StackPointer}} @shift(%Stack %stack, %StackPointer %stackPointer, %Delimiter %delimiter)
    %resumption = extractvalue {%Resumption, {%Stack, %StackPointer}} %pair, 0
    call void @eraseResumption(%Resumption %resumption)
    %stackAndPointer = extractvalue {%Resumption, {%Stack, %StackPointer}} %pair, 1
    ret {%Stack, %StackPointer} %stackAndPointer

abort:
    %prompt = extractvalue %Delimiter %delimiter, 0
    %marked = call %Stack @getStack(%Prompt %prompt)
    %aborted = call {%Stack, %StackPointer} @abort(%Stack %stack, %StackPointer %stackPointer, %Stack %marked, i64 %offset)
    ret {%Stack, %StackPointer} %aborted
}

define private {%Stack, %StackPointer} @abort(%Stack %stack, %StackPointer %stackPointer, %Stack %marked, i64 %offset) {
entry:
    %isMarked = icmp eq %Stack %stack, %marked
    br i1 %isMarked, label %found, label %drop

drop:
    %prompt_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 3
    %rest_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 4
    %prompt = load %Prompt, ptr %prompt_pointer, !alias.scope !11, !noalias !21
    %rest = load %Stack, ptr %rest_pointer, !alias.scope !11, !noalias !21

    %promptStack_pointer = getelementptr %PromptValue, %Prompt %prompt, i64 0, i32 1
    %promptStack = load %Stack, ptr %promptStack_pointer, !alias.scope !13, !noalias !23
    %isThisStack = icmp eq %Stack %promptStack, %stack
    br i1 %isThisStack, label %clearPrompt, label %free

clearPrompt:
    store %Stack null, ptr %promptStack_pointer, !alias.scope !13, !noalias !23
    br label %free

free:
    call void @eraseFrames(%StackPointer %stackPointer)
    call void @erasePrompt(%Prompt %prompt)
    %restStackPointer = call %StackPointer @restoreStackPointer(%Stack %rest)
    %aborted = tail call {%Stack, %StackPointer} @abort(%Stack %rest, %StackPointer %restStackPointer, %Stack %marked, i64 %offset)
    ret {%Stack, %StackPointer} %aborted

found:
    ; the frame below the mark stops the erasing, for which its return address is replaced meanwhile
    %mark = getelementptr i8, %Stack %stack, i64 %offset
    %below = getelementptr %FrameHeader, %StackPointer %mark, i64 -1
    %returnAddress = load %ReturnAddress, ptr %below, !alias.scope !12, !noalias !22
    store %ReturnAddress @stopErasing, ptr %below, !alias.scope !12, !noalias !22
    call void @eraseFrames(%StackPointer %stackPointer)
    store %ReturnAddress %returnAddress, ptr %below, !alias.scope !12, !noalias !22
    %stackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %stack, 0
    %stackAndPointer = insertvalue {%Stack, %StackPointer} %stackAndPointer.0, %StackPointer %mark, 1
    ret {%Stack, %StackPointer} %stackAndPointer
}

; The return address of a frame at which the erasing stops: it is its own eraser
define private void @stopErasing(%StackPointer %stackPointer) prefix [2 x i64] [i64 0, i64 0] {
    ret void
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
    call void @releaseStack(ptr %stack, i64 %capacity)

    ret %Stack %rest
}

define private {%Stack, %StackPointer} @underflowStack(%Stack %stack, %StackPointer %stackPointer) {
    %rest = call %Stack @finishStack(%Stack %stack)
    %restored = call %StackPointer @restoreStackPointer(%Stack %rest)
    %stackAndPointer.0 = insertvalue {%Stack, %StackPointer} undef, %Stack %rest, 0
    %stackAndPointer = insertvalue {%Stack, %StackPointer} %stackAndPointer.0, %StackPointer %restored, 1
    ret {%Stack, %StackPointer} %stackAndPointer
}

define private void @nop(%Stack %stack) {
    ret void
}

define private %Stack @copyStack(%Stack %stack) alwaysinline {
    %stackPointer_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    %limit_pointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 2

    %stackPointer = load %StackPointer, ptr %stackPointer_pointer, !alias.scope !11, !noalias !21, !invariant.load !60
    %limit = load %Limit, ptr %limit_pointer, !alias.scope !11, !noalias !21

    %intStackPointer = ptrtoint %StackPointer %stackPointer to i64
    %intBase = ptrtoint %Stack %stack to i64
    %intLimit = ptrtoint %Limit %limit to i64
    %used = sub i64 %intStackPointer, %intBase
    %size = sub i64 %intLimit, %intBase

    %newStack = call ptr @acquireStack(i64 %size)
    %newStackPointer = getelementptr i8, %Stack %newStack, i64 %used
    %newLimit = getelementptr i8, %Stack %newStack, i64 %size

    %copied = call ptr @memcpy(ptr %newStack, ptr %stack, i64 %used)

    %newStackPointer_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 1
    %newLimit_pointer = getelementptr %StackValue, %Stack %newStack, i64 0, i32 2

    store %StackPointer %newStackPointer, ptr %newStackPointer_pointer, !alias.scope !11, !noalias !21, !invariant.group !60
    store %Limit %newLimit, ptr %newLimit_pointer, !alias.scope !11, !noalias !21

    call void @shareFrames(%StackPointer %newStackPointer)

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
    call void @eraseFrames(%StackPointer %stackPointer)
    call void @erasePrompt(%Prompt %prompt)

    %isNull = icmp eq %Stack %rest, null
    br i1 %isNull, label %done, label %next

next:
    call void @eraseStack(%Stack %rest)
    ret void

done:
    ret void
}

; The frame's sharer (index -2) or eraser (index -1) are an offset stored before its return address's code
define private ptr @frameDescriptorEntry(%StackPointer %header, i64 %index) alwaysinline {
    %returnAddressPointer = getelementptr %FrameHeader, %StackPointer %header, i64 0, i32 0
    %returnAddress = load %ReturnAddress, ptr %returnAddressPointer, !alias.scope !12, !noalias !22
    %offsetPointer = getelementptr i64, ptr %returnAddress, i64 %index
    %offset = load i64, ptr %offsetPointer, align 1
    %entry = getelementptr i8, ptr %returnAddress, i64 %offset
    ret ptr %entry
}

define private void @shareFrames(%StackPointer %stackPointer) alwaysinline {
    %newStackPointer = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 -1
    %sharer = call %Sharer @frameDescriptorEntry(%StackPointer %newStackPointer, i64 -2)
    tail call void %sharer(%StackPointer %newStackPointer)
    ret void
}

define private void @eraseFrames(%StackPointer %stackPointer) alwaysinline {
    %newStackPointer = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 -1
    %eraser = call %Eraser @frameDescriptorEntry(%StackPointer %newStackPointer, i64 -1)
    tail call void %eraser(%StackPointer %newStackPointer)
    ret void
}

define private void @freeStack(%StackPointer %stackPointer) alwaysinline {
    %base = getelementptr %StackValue, %StackPointer %stackPointer, i64 -1
    %capacity = call i64 @stackCapacity(%Stack %base)
    call void @releaseStack(ptr %base, i64 %capacity)
    ret void
}

; RTS initialization

define private tailcc void @topLevel(%Stack %stack, %StackPointer %stackPointer, %Unit %val) "no_callee_saved_registers"
    prefix [2 x i64] [i64 sub (i64 ptrtoint (ptr @topLevelSharer to i64), i64 ptrtoint (ptr @topLevel to i64)),
                      i64 sub (i64 ptrtoint (ptr @topLevelEraser to i64), i64 ptrtoint (ptr @topLevel to i64))] {
    call %Stack @finishStack(%Stack %stack)
    ret void
}

define private void @topLevelSharer(%Environment %environment) {
    unreachable ; should never be called
}

define private void @topLevelEraser(%Environment %environment) {
    ; a suspended task was dropped, for example together with the signal it waits for
    call void @freeStack(%StackPointer %environment)
    ret void
}

define private %Stack @withEmptyStack() {
    %stack = call %Stack @freshStack(%Stack null)

    %stackStackPointer = getelementptr %StackValue, %Stack %stack, i64 0, i32 1
    %stackPointer = load %StackPointer, ptr %stackStackPointer, !alias.scope !11, !noalias !21

    %returnAddressPointer = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 0, i32 0

    store %ReturnAddress @topLevel, ptr %returnAddressPointer, !alias.scope !12, !noalias !22

    %stackPointer_2 = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 1
    store %StackPointer %stackPointer_2, ptr %stackStackPointer, !alias.scope !11, !noalias !21

    ret %Stack %stack
}

; `return_Pos` returns a value to an Effekt stack from Effekt code as a tail call.
; Unlike `resume_Pos` below, it leaves no C native frame behind (like `$effekt.run` on JS)

define private tailcc void @return_Pos(%Stack %stack, %Pos %argument) "no_callee_saved_registers" {
    %startStackPointer = call %StackPointer @restoreStackPointer(%Stack %stack)
    %stackPointer = call %StackPointer @stackDeallocate(%Stack %stack, %StackPointer %startStackPointer, i64 8) ; |%FrameHeader|
    %returnAddressPointer = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 0, i32 0
    %returnAddress = load %ReturnAddress, ptr %returnAddressPointer, !alias.scope !12, !noalias !22
    musttail call tailcc void %returnAddress(%Stack %stack, %StackPointer %stackPointer, %Pos %argument) "no_callee_saved_registers"
    ret void
}

; Entry points: C enters Effekt code only through these functions:

define ccc void @runTopLevel(ptr %entry) noinline {
    %stack = call %Stack @withEmptyStack()
    %stackPointer = call %StackPointer @restoreStackPointer(%Stack %stack)
    tail call tailcc void %entry(%Stack %stack, %StackPointer %stackPointer) "no_callee_saved_registers"
    ret void
}

define ccc void @resume_Int(%Stack %stack, %Int %argument) noinline {
    %startStackPointer = call %StackPointer @restoreStackPointer(%Stack %stack)
    %stackPointer = call %StackPointer @stackDeallocate(%Stack %stack, %StackPointer %startStackPointer, i64 8) ; |%FrameHeader|
    %returnAddressPointer = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 0, i32 0
    %returnAddress = load %ReturnAddress, ptr %returnAddressPointer, !alias.scope !12, !noalias !22
    tail call tailcc void %returnAddress(%Stack %stack, %StackPointer %stackPointer, %Int %argument) "no_callee_saved_registers"
    ret void
}

define ccc void @resume_Unit(%Stack %stack) noinline {
    %startStackPointer = call %StackPointer @restoreStackPointer(%Stack %stack)
    %stackPointer = call %StackPointer @stackDeallocate(%Stack %stack, %StackPointer %startStackPointer, i64 8) ; |%FrameHeader|
    %returnAddressPointer = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 0, i32 0
    %returnAddress = load %ReturnAddress, ptr %returnAddressPointer, !alias.scope !12, !noalias !22
    tail call tailcc void %returnAddress(%Stack %stack, %StackPointer %stackPointer, %Unit zeroinitializer) "no_callee_saved_registers"
    ret void
}

define ccc void @resume_Pos(%Stack %stack, %Pos %argument) noinline {
    %startStackPointer = call %StackPointer @restoreStackPointer(%Stack %stack)
    %stackPointer = call %StackPointer @stackDeallocate(%Stack %stack, %StackPointer %startStackPointer, i64 8) ; |%FrameHeader|
    %returnAddressPointer = getelementptr %FrameHeader, %StackPointer %stackPointer, i64 0, i32 0
    %returnAddress = load %ReturnAddress, ptr %returnAddressPointer, !alias.scope !12, !noalias !22
    tail call tailcc void %returnAddress(%Stack %stack, %StackPointer %stackPointer, %Pos %argument) "no_callee_saved_registers"
    ret void
}

define ccc void @run(%Neg %function) noinline {
    %stack = call %Stack @withEmptyStack()
    %stackPointer = call %StackPointer @restoreStackPointer(%Stack %stack)

    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointerPointer = getelementptr ptr, ptr %arrayPointer, i64 0
    %functionPointer = load ptr, ptr %functionPointerPointer, !alias.scope !15, !noalias !25

    tail call tailcc %Pos %functionPointer(%Stack %stack, %StackPointer %stackPointer, %Object %object) "no_callee_saved_registers"
    ret void
}

define ccc void @run_Int(%Neg %function, %Int %argument) noinline {
    %stack = call %Stack @withEmptyStack()
    %stackPointer = call %StackPointer @restoreStackPointer(%Stack %stack)

    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointerPointer = getelementptr ptr, ptr %arrayPointer, i64 0
    %functionPointer = load ptr, ptr %functionPointerPointer, !alias.scope !15, !noalias !25

    tail call tailcc %Pos %functionPointer(%Stack %stack, %StackPointer %stackPointer, %Object %object, %Int %argument) "no_callee_saved_registers"
    ret void
}

define ccc void @run_Pos(%Neg %function, %Pos %argument) noinline {
    %stack = call %Stack @withEmptyStack()
    %stackPointer = call %StackPointer @restoreStackPointer(%Stack %stack)

    %arrayPointer = extractvalue %Neg %function, 0
    %object = extractvalue %Neg %function, 1
    %functionPointerPointer = getelementptr ptr, ptr %arrayPointer, i64 0
    %functionPointer = load ptr, ptr %functionPointerPointer, !alias.scope !15, !noalias !25

    tail call tailcc %Pos %functionPointer(%Stack %stack, %StackPointer %stackPointer, %Object %object, %Pos %argument) "no_callee_saved_registers"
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
!6 = !{!"element", !0}

; Scope lists
!11 = !{!1} ; stackBase
!12 = !{!2} ; stackPointer
!13 = !{!3} ; prompt
!14 = !{!4} ; object
!15 = !{!5} ; vtable
!16 = !{!6} ; element (of an array)

!21 = !{    !2, !3, !4, !5, !6} ; not stackBase
!22 = !{!1,     !3, !4, !5, !6} ; not stackPointer
!23 = !{!1, !2,     !4, !5, !6} ; not prompt
!24 = !{!1, !2, !3,     !5, !6} ; not object
!25 = !{!1, !2, !3, !4,     !6} ; not vtable
!26 = !{!1, !2, !3, !4, !5    } ; not element
!27 = !{!1, !2, !3, !4, !5, !6} ; none of the above

; Ranges
!41 = !{i64 0, i64 9223372036854775807} ; positive i64

; Empty node shared by !invariant.group and !invariant.load
!60 = !{}
