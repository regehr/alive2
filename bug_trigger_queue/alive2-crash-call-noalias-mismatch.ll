; alive-tv crashes when the target's calls to a function return noalias but
; the source's calls to the same function don't
;
; alive-tv: smt/exprs.cpp:249: void smt::FunctionExpr::add(const expr &,
;   expr &&): Assertion `fn.emplace(key, std::move(val)).second' failed.
;
;   smt::FunctionExpr::add(smt::expr const&, smt::expr&&)
;   IR::Memory::mkLocalDisjAddrAxioms(...)
;   IR::Memory::mkFnRet(char const*, std::vector<IR::PtrInput> const&, bool,
;                       IR::Memory::FnRetData const*)
;   IR::State::addFnCall(...)::{lambda}
;   IR::State::addFnCall(...)
;   IR::FnCall::toSMT(IR::State&) const
;
; This takes two calls. With a single call (in each function) alive-tv
; reports "ERROR: Invalid expr" instead, which is probably the same bug and
; another source of "Invalid expr" results in logs-aarch64. With noalias on
; both sides, or on neither, there's no problem.
;
; backend-tv gets here through self-recursive functions. The lifted target
; is a definition of the very function it calls, so the O3 run on the
; target lets FunctionAttrs infer noalias from the lifted body and put it on
; the recursive call sites (and replace their arguments with undef). That
; part is a backend-tv problem in its own right: the lifted body is not the
; callee's real body. For
;   define ptr @srec(ptr %a) {
;     %c1 = call ptr @srec(ptr %a)
;     %c2 = call ptr @srec(ptr %c1)
;     ret ptr %c2
;   }
; backend-tv prints the target as "declare ptr @srec(nofree ptr) noalias"
; with calls "@srec(nofree ptr undef) noalias", and then hits this assertion.
;
; reproduce with
;   build/alive-tv alive2-crash-call-noalias-mismatch.ll
;
; found by the logs-aarch64 run: Transforms/Attributor/nocapture-2.ll srec16

declare ptr @g()

define void @src() {
  call ptr @g()
  call ptr @g()
  ret void
}

define void @tgt() {
  call noalias ptr @g()
  call noalias ptr @g()
  ret void
}
