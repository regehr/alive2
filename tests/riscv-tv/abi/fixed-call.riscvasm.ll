; CHECK: 1 correct transformations
; %a arrives in v8, which is where @consume takes it
declare void @consume(<4 x i32>)
define void @test(<4 x i32> %a) {
  call void @consume(<4 x i32> %a)
  ret void
}
