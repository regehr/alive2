; CHECK: 1 incorrect transformations
; vxsat is unspecified on entry and sticky, so without clearing it first it
; need not read back as whether any lane of a saturating
; add overflowed
define i64 @test(<vscale x 4 x i32> %a, <vscale x 4 x i32> %b) {
  %s = call {<vscale x 4 x i32>, <vscale x 4 x i1>} @llvm.sadd.with.overflow.nxv4i32(<vscale x 4 x i32> %a, <vscale x 4 x i32> %b)
  %o = extractvalue {<vscale x 4 x i32>, <vscale x 4 x i1>} %s, 1
  %any = call i1 @llvm.vector.reduce.or.nxv4i1(<vscale x 4 x i1> %o)
  %r = zext i1 %any to i64
  ret i64 %r
}
