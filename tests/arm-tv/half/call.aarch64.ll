declare half @g(half, half)
define half @f(half %a, half %b) {
  %r = call half @g(half %b, half %a)
  ret half %r
}
