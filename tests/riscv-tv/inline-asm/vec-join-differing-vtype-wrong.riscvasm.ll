; CHECK: 1 incorrect transformations
;
; the element width of the vmv.v.i depends on the path taken inside the asm
define i64 @f(i64 %n, i64 %c) {
  %r = call i64 asm "beqz $1, 1f\0Avsetvli t0, zero, e32, m1, ta, ma\0Aj 2f\0A1: vsetvli t0, zero, e16, m1, ta, ma\0A2: vmv.v.i v8, 1\0Avsetvli t0, zero, e64, m1, ta, ma\0Avmv.x.s $0, v8", "=&r,r,~{x5},~{v8},~{vl},~{vtype}"(i64 %c)
  ret i64 %r
}
