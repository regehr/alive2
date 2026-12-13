; sbcs clears C exactly when a - b - borrow_in borrows
define i1 @f(i32 %a, i32 %b, i32 %c, i32 %d) {
  %borrow = icmp ult i32 %c, %d
  %bz = zext i1 %borrow to i33
  %a33 = zext i32 %a to i33
  %b33 = zext i32 %b to i33
  %rhs = add i33 %b33, %bz
  %r = icmp ult i33 %a33, %rhs
  ret i1 %r
}
