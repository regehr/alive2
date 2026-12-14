define half @f(<4 x half> %a) {
  %r = extractelement <4 x half> %a, i32 1
  ret half %r
}
