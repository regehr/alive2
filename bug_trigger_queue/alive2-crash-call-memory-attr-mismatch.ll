; alive-tv crashes when the source and target call the same function but
; only the source's call has memory(none)
;
; libstdc++ stl_vector.h:1282: std::vector<smt::expr>::operator[]:
;   Assertion '__n < this->size()' failed.
;
;   IR::Memory::setState(IR::Memory::CallState const&,
;                        IR::SMTMemoryAccess const&, ...)
;   IR::State::addFnCall(...)
;   IR::FnCall::toSMT(IR::State&) const
;   ...
;   tools::TransformVerify::exec() const
;
; This looks like calls to one function being matched up by name: the
; source call's saved state has no memory components (memory(none)), and
; the target's call, which may access memory, indexes into it. The expected
; answer is a normal verdict (the target may write memory that the source
; can't touch), not a crash.
;
; backend-tv hits this with self-recursive functions. In test3_fib, for
; example, the source has "declare i64 @test3_fib(i64) nofree memory(none)"
; but the lifted target has a plain "declare i64 @test3_fib(i64)".
;
; reproduce with
;   build/alive-tv alive2-crash-call-memory-attr-mismatch.ll
;
; found by the logs-aarch64 run: Transforms/TailCallElim/accum_recursion.ll
; test3_fib and Transforms/Inline/2009-01-13-RecursiveInlineCrash.ll perimeter
; (backend-tv, same assertion in Memory::setState)

declare void @g()

define void @src() {
  call void @g() memory(none)
  ret void
}

define void @tgt() {
  call void @g()
  ret void
}
