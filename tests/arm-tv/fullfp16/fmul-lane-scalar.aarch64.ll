define half @f(<8 x half> %x, half %y) "target-features"="+fullfp16" {
  %e = extractelement <8 x half> %x, i32 6
  %r = fmul half %e, %y
  ret half %r
}
