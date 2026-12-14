; the source already uses the names of the ABI check helpers, so the
; lifter has to pick others
declare void @__backend_tv_abi_i8()
declare void @__backend_tv_abi_i16()
declare void @__backend_tv_abi_i32()
declare void @__backend_tv_abi_i1()
declare void @g(i8 signext)
define void @f(i8 %x) {
  call void @g(i8 signext %x)
  call void @__backend_tv_abi_i8()
  call void @__backend_tv_abi_i16()
  call void @__backend_tv_abi_i32()
  call void @__backend_tv_abi_i1()
  ret void
}
