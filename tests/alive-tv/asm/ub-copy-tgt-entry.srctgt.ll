; TEST-ARGS: -tgt-is-asm -smt-verbose
; CHECK: Transformation seems to be correct!
; CHECK-NOT: SMT query (UB inference)

@g = global [8 x i8] zeroinitializer

define i8 @src(i64 %i, i1 %c) {
entry:
  br i1 %c, label %a, label %b
a:
  br label %m
b:
  br label %m
m:
  %p = getelementptr inbounds i8, ptr @g, i64 %i
  %v = load i8, ptr %p
  ret i8 %v
}

define i8 @tgt(i64 %i, i1 %c) {
  %p = getelementptr i8, ptr @g, i64 %i
  %v = load i8, ptr %p
  ret i8 %v
}
