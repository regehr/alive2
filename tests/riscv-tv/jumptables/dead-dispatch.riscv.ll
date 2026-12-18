; a jump table dispatch in dead code: llc drops the branch to it, but not
; the code itself. it must not be taken for an indirect tail call
define i64 @f(i64 %x, i64 %y) {
entry:
  %c = or i1 false, true
  br i1 %c, label %done, label %dead

dead:
  switch i64 %y, label %done [
    i64 0, label %a
    i64 1, label %b
    i64 2, label %c2
    i64 3, label %d
    i64 4, label %e
  ]

a:
  ret i64 1
b:
  ret i64 20
c2:
  ret i64 300
d:
  ret i64 4000
e:
  ret i64 50000
done:
  ret i64 %x
}
