define half @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = extractelement <4 x half> %a, i64 0
  ret half %r
}
