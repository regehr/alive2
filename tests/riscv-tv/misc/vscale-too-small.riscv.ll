; ERROR: RVA23U64 needs 128 <= VLEN <= 65536
; TEST-ARGS: -single-vscale=1
define void @test() {
  ret void
}
