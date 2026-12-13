; a pc-relative load, as -mcmodel=medium code does it: auipc gives the
; high part, and the load's %pcrel_lo names the auipc's label
@g = global [4 x i32] [i32 1, i32 2, i32 3, i32 4]
define i32 @f() {
  %p = getelementptr i8, ptr @g, i64 8
  %v = load i32, ptr %p, align 4
  ret i32 %v
}
