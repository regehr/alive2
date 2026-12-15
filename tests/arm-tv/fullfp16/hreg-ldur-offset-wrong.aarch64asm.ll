; CHECK: 1 incorrect transformations
; ldur h0, [x0, #-4] reads 1 byte too low
define half @f(ptr %p) "target-features"="+fullfp16" {
  %q = getelementptr i8, ptr %p, i64 -3
  %r = load half, ptr %q
  ret half %r
}
