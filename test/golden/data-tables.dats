val g_font = arrayref_make_arrpsz($arrpsz{int}(
  0x00, 0x00, 0x00, 0x00, 0x00,  // 0
  0x7F, 0x41, 0x41, 0x41, 0x7F,  // 1
  // bolum
  0x01, 0x02, 0x03, 0x04, 0x05  // 2
))
val m = $arrpsz{float}(
  1.0, 0.0, 0.0,
  0.0, 1.0, 0.0,
  0.0, 0.0, 1.0)
val long = $arrpsz{int}(100000, 200000, 300000, 400000, 500000, 600000, 700000, 800000, 900000, 1000000, 1100000, 1200000, 1300000, ~1, ~2)
val ctors = $arrpsz{Sector}(Sec0(), Sec1(), Sec2(), Sec3(), Sec4(), Sec5(), Sec0(), Sec1(), Sec2(), Sec3(), Sec4(), Sec5())
val names = $arrpsz{string}("a rather long name", "another long name", "and a third long name", "and the fourth one here")
val g_slider_tab = arrayref_make_arrpsz($arrpsz{SliderId}(SliderSize(), SliderOpaque(), SliderSharp(), SliderGrain(), SliderPigment()))
