; CHECK: 1 correct transformations
;
; p is 3 bytes of 0xab, 2000 zero bytes, and a 9, which the lifter keeps
; as runs rather than byte by byte. 0xab + 0 + 9 = 180
define i64 @test() { ret i64 180 }
