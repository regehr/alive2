; vsmul saturates only for INT_MIN * INT_MIN, whatever vxrm is, and sets
; vxsat when it does
define i64 @test(<vscale x 4 x i16> %a, <vscale x 4 x i16> %b) {
  %am = icmp eq <vscale x 4 x i16> %a, splat (i16 -32768)
  %bm = icmp eq <vscale x 4 x i16> %b, splat (i16 -32768)
  %both = and <vscale x 4 x i1> %am, %bm
  %any = call i1 @llvm.vector.reduce.or.nxv4i1(<vscale x 4 x i1> %both)
  %r = zext i1 %any to i64
  ret i64 %r
}
