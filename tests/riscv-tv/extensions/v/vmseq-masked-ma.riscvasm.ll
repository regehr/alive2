; a masked compare, with mask agnostic inactive elements
define <16 x i1> @test(<16 x i1> %m, <16 x i8> %a, <16 x i8> %b) {
  %c = icmp eq <16 x i8> %a, %b
  %r = and <16 x i1> %c, %m
  ret <16 x i1> %r
}
