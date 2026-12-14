; ERROR: vsetvli zero, zero, ... follows an unsupported vtype
; the reserved vtype reaches the vsetvli zero, zero, which is lifted before
; the vsetvli that sets it
define void @test(ptr %p, i64 %n) {
  ret void
}
