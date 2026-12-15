; ERROR: the lifter models VLEN = 64 (64 * vscale), but the subtarget has 128 <= VLEN <= 65536
; TEST-ARGS: -single-vscale=1
define void @test() {
  ret void
}
