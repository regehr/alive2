; ERROR: widening reduction with SEW = 64, which is reserved
define <2 x double> @test(<2 x double> %a, <2 x double> %b) { ret <2 x double> %a }
