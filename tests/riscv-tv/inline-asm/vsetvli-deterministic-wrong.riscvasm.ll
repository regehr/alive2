; CHECK: 1 incorrect transformations
;
; vset{i}vli picks the same vl for the same AVL and VLMAX, so this asm
; always returns 0, although with VLMAX = 4 and AVL = 5, vl may be 3 or 4
define i64 @f() {
  %r = call i64 asm sideeffect "vsetivli $0, 5, e32, m1, ta, ma\0Avsetivli t0, 5, e32, m1, ta, ma\0Asub $0, $0, t0", "=r,~{x5},~{vl},~{vtype}"()
  ret i64 %r
}
