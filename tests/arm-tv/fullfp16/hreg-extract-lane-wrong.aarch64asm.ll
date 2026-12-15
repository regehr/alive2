; CHECK: 1 incorrect transformations
; mov h0, v0.h[2] reads lane 2, not lane 3
define half @f(<8 x half> %v) "target-features"="+fullfp16" {
  %r = extractelement <8 x half> %v, i64 3
  ret half %r
}
