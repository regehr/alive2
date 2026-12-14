; st1 of one lane, with post-indexing by an immediate
define void @f(<16 x i8> %v, ptr %p) {
  %x = extractelement <16 x i8> %v, i64 5
  store i8 %x, ptr %p
  ret void
}
