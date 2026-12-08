; ERROR: Value mismatch

define <2 x i8> @src() {
  %x = freeze i1 poison
  %r = select i1 %x, <2 x i8> <i8 0, i8 poison>, <2 x i8> <i8 1, i8 0>
  ret <2 x i8> %r
}

define <2 x i8> @tgt() {
  ret <2 x i8> <i8 1, i8 poison>
}
