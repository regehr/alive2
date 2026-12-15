define half @f(<4 x half> %x) "target-features"="+fullfp16" {
  %a = extractelement <4 x half> %x, i64 0
  %b = extractelement <4 x half> %x, i64 1
  %r = fadd half %a, %b
  ret half %r
}
