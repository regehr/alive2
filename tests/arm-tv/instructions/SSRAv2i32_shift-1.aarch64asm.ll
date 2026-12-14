; ssra adds the arithmetically shifted source to the destination
define <2 x i32> @f(<2 x i32> %d, <2 x i32> %a) {
  %s = ashr <2 x i32> %a, splat (i32 5)
  %r = add <2 x i32> %d, %s
  ret <2 x i32> %r
}
