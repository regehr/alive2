; CHECK: 1 incorrect transformations
; XFAIL: Transformation seems to be correct!
;
; vset{i}vli picks the same vl for the same AVL and VLMAX, so this asm
; always returns 0 on real hardware. With VLMAX = 4 and AVL = 5, the
; lifter lets each vsetivli pick 3 or 4 independently, so in the source
; the asm may return 1, which wrongly approves the target
define i64 @f() {
  %r = call i64 asm sideeffect "vsetivli $0, 5, e32, m1, ta, ma\0Avsetivli t0, 5, e32, m1, ta, ma\0Asub $0, $0, t0", "=r,~{x5},~{vl},~{vtype}"()
  ret i64 %r
}
