define half @f(i1 %c, half %a, half %b) {
  %r = select i1 %c, half %a, half %b
  ret half %r
}
