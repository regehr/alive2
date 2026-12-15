define half @f(ptr %p) {
  %r = load half, ptr %p
  ret half %r
}
