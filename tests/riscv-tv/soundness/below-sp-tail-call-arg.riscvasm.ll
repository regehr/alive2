; CHECK: 1 incorrect transformations
; XFAIL: Transformation seems to be correct!
;
; The callee gets a pointer to a slot below sp, where its own frame goes. The
; lifter treats the slot as still live. GAPS.md 5.B (a callee's view of local
; memory isn't compared) may also have to be fixed for this to be rejected.
declare void @g(ptr)
define void @test() {
  %p = alloca i64
  store i64 42, ptr %p
  call void @g(ptr %p)
  ret void
}
