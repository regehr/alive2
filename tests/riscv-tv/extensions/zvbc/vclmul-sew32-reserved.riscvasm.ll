; CHECK: ERROR: vclmul and vclmulh are reserved for SEW other than 64
; vclmul with SEW = 32 is a reserved encoding
define void @test(ptr %d, ptr %a, ptr %b) {
  ret void
}
