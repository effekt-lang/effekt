; GVN replaces a load in @b by the load in @a, a value of another function.
;
;   opt -passes=gvn -disable-output gvn-invariant-group-constant-address.ll
;   => Referring to an instruction in another function!
;      LLVM ERROR: Broken module found, compilation aborted!
;
; Both loads carry !invariant.group and load from the same constant expression
; (an `inttoptr`, or a constant `getelementptr` into a global). With a plain global
; as the address, or without the store in @b, GVN leaves the module intact.
; In a full -O3 pipeline the broken module makes ADCE crash instead.
; Seen with LLVM 21.1.7 (Homebrew).

define ptr @a() {
  %f = load ptr, ptr inttoptr (i64 8 to ptr), align 8, !invariant.group !0
  ret ptr %f
}

define ptr @b(ptr %p) {
  store i64 0, ptr %p, align 8
  %f = load ptr, ptr inttoptr (i64 8 to ptr), align 8, !invariant.group !0
  ret ptr %f
}

!0 = !{}
