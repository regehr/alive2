; ERROR: Unsupported function argument: a <vscale x 4 x i32> would be passed at UNSUPPORTED
define i32 @f(<vscale x 4 x i32> %v, i32 %a) { ret i32 %a }
