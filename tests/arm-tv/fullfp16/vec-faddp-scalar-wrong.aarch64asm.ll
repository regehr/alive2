; CHECK: 1 incorrect transformations
; adds lanes 0 and 1 of the whole vector, but the source adds lanes 1 and 2
define half @f(<4 x half> %x) "target-features"="+fullfp16" {
  %a = extractelement <4 x half> %x, i64 1
  %b = extractelement <4 x half> %x, i64 2
  %r = fadd half %a, %b
  ret half %r
}
