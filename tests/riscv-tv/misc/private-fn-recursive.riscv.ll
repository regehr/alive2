; The function's own assembly symbol is .Lf, so that's what it calls

define private i32 @f(i32 %x) {
  %c = icmp eq i32 %x, 0
  br i1 %c, label %a, label %b
a:
  ret i32 1
b:
  %y = sub i32 %x, 1
  %r = call i32 @f(i32 %y)
  %s = mul i32 %r, %r
  ret i32 %s
}
