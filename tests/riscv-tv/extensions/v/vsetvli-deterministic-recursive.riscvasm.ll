; the lifter gives the function an extra argument that holds the choices of
; vl; a recursive call must not notice
define i64 @f(i64 %n) {
  %r = call i64 @f(i64 %n)
  ret i64 %r
}
