; CHECK: 1 incorrect transformations
; a load must keep the bits: converting to single and back quiets a
; signaling NaN, and Alive2 sees the payload change
define half @f(ptr %p) "target-features"="+fullfp16" {
  %r = load half, ptr %p
  ret half %r
}
