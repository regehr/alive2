define half @f(half %a) {
  %r = fneg half %a
  ret half %r
}
