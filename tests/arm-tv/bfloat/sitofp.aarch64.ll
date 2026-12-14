; llc converts exactly to double, narrows to float with fcvtxn (round to
; odd), then rounds to bfloat with integer ops, so it rounds correctly only
; if fcvtxn is lifted as round to odd

define bfloat @f(i32 %a) {
  %r = sitofp i32 %a to bfloat
  ret bfloat %r
}
