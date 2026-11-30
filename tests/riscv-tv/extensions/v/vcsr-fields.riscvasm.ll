; vcsr holds vxrm in bits 2:1 and vxsat in bit 0: writing 7 sets vxrm = 3
; and vxsat = 1, clearing bit 0 of vxrm leaves 2, and vcsr then reads 5
define i64 @test() {
  ret i64 5
}
