; CHECK: 1 incorrect transformations
;
; like push-layout-1, but expects s1 in the lowest slot, where cm.push
; puts ra
define i64 @f(i64 %a) {
  ret i64 %a
}
