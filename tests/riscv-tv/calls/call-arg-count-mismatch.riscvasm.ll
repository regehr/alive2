; ERROR: the source call site passes 1 argument(s) but the callee the assembly names takes 2
; the indirect source call may have become the direct call to g, whose
; declaration has more parameters than the call site passes
declare void @g(i64, i64)
define void @test(ptr %p) {
  call void %p(i64 1)
  ret void
}
