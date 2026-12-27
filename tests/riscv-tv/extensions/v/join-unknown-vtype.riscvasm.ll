; CHECK: ERROR: the vtype for this vector instruction is not statically known
;
; one path has no vset{i}vli, so vtype is whatever the caller left there
define void @f(ptr %d, i64 %c) {
  %z = icmp eq i64 %c, 0
  br i1 %z, label %b, label %a
a:
  store <4 x i32> splat (i32 1), ptr %d, align 1
  ret void
b:
  store <4 x i32> splat (i32 1), ptr %d, align 1
  ret void
}
