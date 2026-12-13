; z, and an immediate 0 printed with w, both print as wzr
define i32 @f(i32 %a) {
  %x = call i32 asm "add ${0:w}, ${1:w}, ${2:w}", "=r,r,z"(i32 %a, i32 0)
  %y = call i32 asm "add ${0:w}, ${1:w}, ${2:w}", "=r,r,I"(i32 %x, i32 0)
  ret i32 %y
}
