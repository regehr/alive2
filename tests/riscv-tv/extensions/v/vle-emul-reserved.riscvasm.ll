; ERROR: vector memory access with EMUL out of range, which is reserved
; EEW = 64 with SEW = 8 and LMUL = 8 would need EMUL = 64
define void @test(ptr %p, i64 %n) {
  ret void
}
