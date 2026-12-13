; ERROR: vector floating-point instruction with an element width of 8 bits, which names no FP format
define <8 x i8> @test(<8 x i8> %a, <8 x i8> %b) { ret <8 x i8> %a }
