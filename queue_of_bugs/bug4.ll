; Bug 4 (not a bid bug): Alive2 lets a call that can only access inaccessible
; memory (@ia) free a heap block, including the block of a pointer argument.
; So moving @r, which reads memory, but not inaccessible memory, before @ia
; fails: in src, @r runs after a possible free of %a's block; in tgt, before
; it. The %a argument is unused; just having it in scope is enough (with an
; i64 argument, or no argument, this verifies).
; Expected: correct. Actual: "Source is more defined than target".
declare void @ia() memory(inaccessiblemem: readwrite) willreturn nounwind
declare void @r() memory(read, inaccessiblemem: none) willreturn nounwind

define void @src(ptr %a) {
  call void @ia()
  call void @r()
  ret void
}

define void @tgt(ptr %a) {
  call void @r()
  call void @ia()
  ret void
}
