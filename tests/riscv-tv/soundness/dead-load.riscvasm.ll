; CHECK: 1 incorrect transformations
;
; For p=null the source returns 42, but the target load must fault, even with rd=x0.
define i64 @test(ptr %p) { ret i64 42 }
