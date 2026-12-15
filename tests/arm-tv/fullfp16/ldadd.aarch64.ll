define half @f(ptr %p) "target-features"="+fullfp16" {
  %r = load half, ptr %p
  %s = fadd half %r, 0xH3C00
  ret half %s
}
