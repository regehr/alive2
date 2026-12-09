; CHECK: 1 correct transformations
; %a arrives in v8, which is where @consume takes it
declare void @consume(<vscale x 2 x i32>)
define void @test(<vscale x 2 x i32> %a) {
  call void @consume(<vscale x 2 x i32> %a)
  ret void
}
