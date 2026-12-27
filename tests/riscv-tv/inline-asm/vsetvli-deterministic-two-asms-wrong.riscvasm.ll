; CHECK: 1 incorrect transformations
;
; separate asm statements choose the same vl, so this always returns 0
define i64 @f() {
  %a = call i64 asm "vsetivli $0, 5, e32, m1, ta, ma", "=r,~{vl},~{vtype}"()
  %b = call i64 asm "vsetivli $0, 5, e32, m1, ta, ma", "=r,~{vl},~{vtype}"()
  %r = sub i64 %a, %b
  ret i64 %r
}
