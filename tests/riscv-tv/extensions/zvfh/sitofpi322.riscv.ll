define <2 x half> @f(<2 x i32> %a) "target-features"="+zvfh" {
  %r = sitofp <2 x i32> %a to <2 x half>
  ret <2 x half> %r
}
