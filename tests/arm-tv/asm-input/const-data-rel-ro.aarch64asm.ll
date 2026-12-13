; CHECK: 1 correct
;
; a constant in .data.rel.ro is read-only too; it used to be lifted as a
; writable global, which Alive2 rejects

@k = constant i64 5, align 8

define i64 @f() {
  %v = load i64, ptr @k
  ret i64 %v
}
