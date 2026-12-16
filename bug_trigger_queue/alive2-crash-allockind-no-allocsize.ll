; alive-tv crashes printing the counterexample memory when the source calls
; a function marked allockind("alloc") without allocsize
;
; alive-tv: smt/expr.cpp:95: Z3_ast smt::expr::ast() const:
;   Assertion `isValid()' failed.
;
;   smt::expr::expr(smt::expr const&)
;   smt::Model::eval(smt::expr const&, bool) const
;   IR::Memory::print(std::ostream&, smt::Model const&) const::$_0::operator()
;   IR::Memory::print(std::ostream&, smt::Model const&) const
;   error(...)                                  tools/transform.cpp
;   check_refinement(...)                       tools/transform.cpp
;
; The transformation is wrong (0 vs 1), and the crash comes while printing
; the memory state. The block that @customalloc returns apparently has an
; invalid (unset) size expr, because there is no allocsize to take it from.
;   - without allockind("alloc"): "Source and target don't have the same
;     return domain" (no crash)
;   - with allocsize(0) added: "Value mismatch" (no crash)
;
; When nothing needs printing, the same invalid expr gives
; "ERROR: Invalid expr" instead, e.g. if both functions return
; @customalloc's result and the target's call drops allockind.
; That is probably behind the ~25 "Invalid expr" results in logs-aarch64
; (strdup/strndup, customalloc in DeadStoreElimination, ...).
;
; reproduce with
;   build/alive-tv alive2-crash-allockind-no-allocsize.ll
;
; found by the logs-aarch64 run: Transforms/InstCombine/malloc-free-mismatched.ll
; no_family and Transforms/InstCombine/malloc-free.ll indirect_alloc_cmp
; (backend-tv, same assertion and stack)

declare ptr @customalloc(i64) allockind("alloc")

define i32 @src() {
  %p = call ptr @customalloc(i64 64)
  ret i32 0
}

define i32 @tgt() {
  ret i32 1
}
