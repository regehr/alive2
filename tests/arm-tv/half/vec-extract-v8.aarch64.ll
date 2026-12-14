define half @f(<8 x half> %a) {
  %r = extractelement <8 x half> %a, i32 1
  ret half %r
}
