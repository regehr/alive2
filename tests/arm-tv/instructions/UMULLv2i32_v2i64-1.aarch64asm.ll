; umull computes the widened product
define <2 x i64> @f(<2 x i32> %a, <2 x i32> %b) {
  %x = zext <2 x i32> %a to <2 x i64>
  %y = zext <2 x i32> %b to <2 x i64>
  %m = mul <2 x i64> %x, %y
  %r = add <2 x i64> %m, zeroinitializer
  ret <2 x i64> %r
}
