; ERROR: vtype 32 is not a setting that RVA23U64 is required to support
; the reserved vtype reaches the vadd, which is lifted before the vsetvli
define void @test(ptr %p, i64 %n) {
  ret void
}
