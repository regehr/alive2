declare noundef <2 x i8> @g(<2 x i8>, i64) memory(none) speculatable willreturn

define <2 x i8> @src(<2 x i8> %x, i64 %n, i1 %c) {
  br i1 %c, label %t, label %e
t:
  %a = call <2 x i8> @g(<2 x i8> %x, i64 %n)
  ret <2 x i8> %a
e:
  ret <2 x i8> zeroinitializer
}

define <2 x i8> @tgt(<2 x i8> %x, i64 %n, i1 %c) {
  %a = call <2 x i8> @g(<2 x i8> %x, i64 %n)
  %r = select i1 %c, <2 x i8> %a, <2 x i8> zeroinitializer
  ret <2 x i8> %r
}
