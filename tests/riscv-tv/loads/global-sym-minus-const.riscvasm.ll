; CHECK: 1 correct transformations

; The table holds g-8; the lifted constant must keep the operator.
@g = external global [32 x i8]
define ptr @test() { ret ptr getelementptr (i8, ptr @g, i64 -8) }
