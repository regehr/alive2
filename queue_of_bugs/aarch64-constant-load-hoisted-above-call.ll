; A load from a constant global is moved above a call that may not return.
; If %i is out of bounds and @g exits, the source never does the load, but the
; target does it first, and can fault.
;
; llc -mtriple=aarch64 emits "ldrb w9, [x9, x0]" before "bl g".
;
; SelectionDAGBuilder::visitLoad chains a load of constant memory to the entry
; node ("Do not serialize (non-volatile) loads of constant memory with
; anything") without checking that the pointer is dereferenceable. Whether the
; load really moves is up to the scheduler; riscv64 keeps it after the call.
;
; Already reported: https://github.com/llvm/llvm-project/issues/257047
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu <this file>
; which reports "Source is more defined than target"
;
; found in ConstraintElimination/implied-by-bounded-memory-access.ll,
; load_global_may_noreturn_dom_bb

@c = constant [5 x i8] c"test\00"

declare void @g(i1)

define i8 @f(i64 %i) {
  %p = getelementptr i8, ptr @c, i64 %i
  %b = icmp ult i64 %i, 5
  call void @g(i1 %b)
  %v = load i8, ptr %p
  %r = select i1 %b, i8 %v, i8 0
  ret i8 %r
}
