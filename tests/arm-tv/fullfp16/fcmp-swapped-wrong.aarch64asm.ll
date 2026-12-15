; CHECK: 1 incorrect transformations
define i1 @f(half %x, half %y) "target-features"="+fullfp16" {
  %r = fcmp olt half %x, %y
  ret i1 %r
}
