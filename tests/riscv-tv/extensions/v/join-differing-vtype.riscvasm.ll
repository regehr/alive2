; the element width of the vmv.v.i depends on the path taken
define i64 @f(i64 %d, i64 %c) {
  %z = icmp eq i64 %c, 0
  %r = select i1 %z, i64 281479271743489, i64 4294967297
  ret i64 %r
}
