; RVA23U64 has no vector bfloat (Zvfbfmin), and llc aborts on these even
; when they only appear inside a struct
; CHECK: ERROR: vectors of bfloat need Zvfbfmin, which RVA23U64 does not include
define void @test(ptr %p, ptr %q) {
  %x = load {<vscale x 4 x bfloat>, <vscale x 4 x bfloat>}, ptr %p
  store {<vscale x 4 x bfloat>, <vscale x 4 x bfloat>} %x, ptr %q
  ret void
}
