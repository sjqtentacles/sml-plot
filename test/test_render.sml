(* test_render.sml -- end-to-end rendering: dimensions, determinism, and
   robustness on degenerate inputs.  The pixel maths is covered numerically by
   the other suites; here we only assert the image envelope and that rendering
   is a pure, repeatable function. *)

structure RenderTests =
struct
  open Support
  structure H = Harness

  val axes = { xlabel = "x", ylabel = "y", grid = true }

  val sampleChart : P.chart =
    { width = 320, height = 240
    , series = [ P.Line [(0.0, 0.0), (1.0, 2.0), (2.0, 1.0), (3.0, 3.0)]
               , P.Scatter [(0.5, 1.0), (2.5, 2.5)] ]
    , title = "demo"
    , axes = axes
    , legend = true }

  fun dim (img : I.image) = (#width img, #height img)

  (* exact-colour pixel accounting for the additive area/pie series *)
  fun b i = Word8.fromInt i
  fun rgb (r, g, bl) : I.rgba8 = { r = b r, g = b g, b = b bl, a = 0w255 }
  (* first two entries of the series palette in plot.sml *)
  val cyan  = rgb (120, 210, 235)
  val amber = rgb (240, 190, 96)

  fun eqPx (p : I.rgba8, q : I.rgba8) =
    #r p = #r q andalso #g p = #g q andalso #b p = #b q andalso #a p = #a q

  fun countColor (img : I.image) c =
    let
      val w = #width img and h = #height img
      fun loop (x, y, acc) =
        if y >= h then acc
        else if x >= w then loop (0, y + 1, acc)
        else loop (x + 1, y, if eqPx (I.getPixel img (x, y), c) then acc + 1 else acc)
    in loop (0, 0, 0) end

  val noAxes = { xlabel = "", ylabel = "", grid = false }

  fun run () =
    let
      val () = H.section "render dimensions"
      val img = P.render sampleChart
      val () = H.checkInt "width matches spec"  (320, #width img)
      val () = H.checkInt "height matches spec" (240, #height img)
      val () = H.checkInt "data length is 4*w*h"
                 (4 * 320 * 240, Word8Vector.length (#data img))

      val () = H.section "render determinism"
      val img2 = P.render sampleChart
      val () = H.check "two renders are byte-identical" (#data img = #data img2)

      val () = H.section "render robustness"
      val empty = P.render
        { width = 200, height = 120, series = [], title = ""
        , axes = { xlabel = "", ylabel = "", grid = false }, legend = false }
      val () = H.checkInt "empty series still sized" (200 * 120, pixels empty)

      val bars = P.render
        { width = 260, height = 180
        , series = [ P.Bar [("a", 3.0), ("b", 7.0), ("c", 1.0)]
                   , P.Hist [1.0, 1.5, 2.0, 2.2, 2.9, 3.1, 3.3, 9.0] ]
        , title = "bars+hist", axes = axes, legend = true }
      val () = H.checkInt "bar+hist chart sized" (260 * 180, pixels bars)

      val tiny = P.render
        { width = 0, height = ~5, series = [], title = "x"
        , axes = axes, legend = false }
      val () = H.check "non-positive size clamps to >=1x1"
                 (#width tiny >= 1 andalso #height tiny >= 1)

      val () = H.section "render area series"
      val areaPts = [(0.0, 1.0), (1.0, 3.0), (2.0, 2.0), (3.0, 4.0)]
      val areaSpec : P.chart =
        { width = 200, height = 150, series = [P.Area areaPts]
        , title = "", axes = noAxes, legend = false }
      val areaImg = P.render areaSpec
      val lineImg = P.render
        { width = 200, height = 150, series = [P.Line areaPts]
        , title = "", axes = noAxes, legend = false }
      val aCount = countColor areaImg cyan
      val lCount = countColor lineImg cyan
      val () = H.check "area fills coloured pixels" (aCount > 0)
      val () = H.check "area covers more than the bare line (filled to baseline)"
                 (aCount > lCount)
      val () = H.check "area render is byte-identical on repeat"
                 (#data areaImg = #data (P.render areaSpec))

      val () = H.section "render pie series"
      val pieSpec : P.chart =
        { width = 200, height = 200, series = [P.Pie [("a", 1.0), ("b", 1.0)]]
        , title = "", axes = noAxes, legend = false }
      val pieImg = P.render pieSpec
      val s0 = countColor pieImg cyan
      val s1 = countColor pieImg amber
      val () = H.check "pie first slice present" (s0 > 0)
      val () = H.check "pie second slice present" (s1 > 0)
      val () = H.check "two equal slices have ~equal area"
                 (Int.abs (s0 - s1) <= Int.max (s0, s1) div 8)
      val () = H.check "pie render is byte-identical on repeat"
                 (#data pieImg = #data (P.render pieSpec))
      val oneImg = P.render
        { width = 200, height = 200, series = [P.Pie [("only", 1.0)]]
        , title = "", axes = noAxes, legend = false }
      val () = H.check "single full-turn slice fills its colour"
                 (countColor oneImg cyan > 0)
      val () = H.check "single slice draws no second colour"
                 (countColor oneImg amber = 0)

      (* --- layout details, read back from the pixels.  With no title the
         panel spans y = 18 .. height - 42 and x = 54 .. width - 16. --- *)
      val nan = 0.0 / 0.0
      val muted = rgb (150, 160, 185)          (* ticks and tick labels *)
      fun chart (w, h, series) : P.chart =
        { width = w, height = h, series = series, title = "", axes = noAxes
        , legend = false }
      fun withLegend ({ width, height, series, title, axes, ... } : P.chart) : P.chart =
        { width = width, height = height, series = series, title = title
        , axes = axes, legend = true }
      fun draw spec = P.render (chart spec)
      fun same (a, b : I.image) = #data (draw a) = #data b
      (* does colour c occur in x0 <= x < x1, y0 <= y < y1? *)
      fun count (img : I.image) c (x0, y0, x1, y1) =
        let
          fun loop (x, y, n) =
            if y >= y1 then n
            else if x >= x1 then loop (x0, y + 1, n)
            else loop (x + 1, y, if eqPx (I.getPixel img (x, y), c) then n + 1 else n)
        in loop (x0, y0, 0) end
      fun has img c box = count img c box > 0
      (* the x range covered by colour c in the whole image *)
      fun xSpan (img : I.image) c =
        let
          val cols = List.filter (fn x => has img c (x, 0, x + 1, #height img))
                       (List.tabulate (#width img, fn x => x))
        in if List.null cols then (~1, ~1) else (hd cols, List.last cols) end
      fun total name f =
        H.check name ((ignore (f ()); true) handle _ => false)

      val () = H.section "render non-finite values"
      val broken = P.Line [(0.0, 1.0), (1.0, 2.0), (2.0, nan), (3.0, 2.0), (4.0, 1.0)]
      val brokenImg = draw (320, 240, [broken])
      (* x = 0..4 is drawn over 54..304, so the gap is 116.5 .. 241.5 *)
      val () = H.check "line has both parts"
                 (has brokenImg cyan (54, 0, 117, 240)
                  andalso has brokenImg cyan (242, 0, 305, 240))
      val () = H.check "line is broken at NaN" (not (has brokenImg cyan (118, 0, 241, 240)))
      val areaGap = draw (320, 240, [P.Area [(0.0, 1.0), (1.0, 2.0), (2.0, Real.posInf)
                                            , (3.0, 2.0), (4.0, 1.0)]])
      val () = H.check "area is broken at infinity"
                 (has areaGap cyan (54, 0, 117, 240)
                  andalso not (has areaGap cyan (118, 0, 241, 240)))
      val () = H.check "scatter skips non-finite points"
                 (same ((200, 150, [P.Scatter [(0.0, 0.0), (nan, 1.0), (1.0, Real.posInf), (2.0, 1.0)]])
                       , draw (200, 150, [P.Scatter [(0.0, 0.0), (2.0, 1.0)]])))
      val () = H.check "hist skips non-finite samples"
                 (same ((200, 150, [P.Hist [1.0, nan, 2.0, Real.negInf, 4.0]])
                       , draw (200, 150, [P.Hist [1.0, 2.0, 4.0]])))
      val barGap = draw (200, 150, [P.Bar [("a", 1.0), ("b", nan)]])
      val () = H.check "bar with a NaN value is not drawn"
                 (has barGap cyan (54, 0, 119, 150) andalso not (has barGap cyan (119, 0, 200, 150)))
      val () = H.check "pie wedge with a NaN value is not drawn"
                 (same ((200, 200, [P.Pie [("a", 1.0), ("b", nan)]])
                       , draw (200, 200, [P.Pie [("a", 1.0)]])))
      val () = total "nothing finite at all" (fn () =>
                 draw (200, 150, [ P.Line [(nan, nan)], P.Scatter [(nan, 0.0)], P.Area [(0.0, nan)]
                                 , P.Hist [nan], P.Bar [("a", nan)], P.Pie [("p", nan)] ]))

      val () = H.section "render huge values"
      val () = H.check "3e9 draws the same line as 3"
                 (countColor (draw (320, 240, [P.Line [(0.0, 0.0), (1.0, 3E9)]])) cyan
                  = countColor (draw (320, 240, [P.Line [(0.0, 0.0), (1.0, 3.0)]])) cyan)
      val () = H.check "flat 1e17 histogram fills the panel"
                 (countColor (draw (200, 150, [P.Hist [1E17]])) cyan > 5000)
      val () = H.check "range that overflows is drawn corner to corner"
                 (xSpan (draw (200, 150, [P.Line [(~1E308, ~1E308), (1E308, 1E308)]])) cyan
                  = (54, 184))
      val () = total "histogram range that overflows" (fn () =>
                 draw (200, 150, [P.Hist [~1.7E308, 1.7E308, 0.0]]))
      (* one unit of x is billions of pixels, or infinitely many, here *)
      val () = List.app (fn (name, d) =>
                 H.check ("x range of " ^ name ^ " is drawn corner to corner")
                   (xSpan (draw (200, 150, [P.Line [(0.0, 0.0), (d, 1.0)]])) cyan = (54, 184)
                    handle _ => false))
                 [("1e-9", 1E~9), ("1e-308", 1E~308)]
      val () = H.check "pie total that overflows"
                 (same ((200, 200, [P.Pie [("a", 1.5E308), ("b", 1.5E308)]])
                       , draw (200, 200, [P.Pie [("a", 1.0), ("b", 1.0)]])))

      val () = H.section "render tick labels"
      (* Glyph pixels of each y tick label, as rows of bits; ticks are found by
         their marks just left of the axis.  mL is the left margin. *)
      fun yLabels (img : I.image, mL) =
        let
          val marks = List.filter (fn y => eqPx (I.getPixel img (mL - 3, y), muted))
                        (List.tabulate (#height img, fn y => y))
          fun bits y = List.tabulate ((mL - 5) * 7, fn i =>
            eqPx (I.getPixel img (i mod (mL - 5), y - 3 + i div (mL - 5)), muted))
        in map bits marks end
      fun distinct [] = true
        | distinct (x :: xs) = not (List.exists (fn y => y = x) xs) andalso distinct xs
      val tinyLabels = yLabels (draw (320, 240, [P.Line [(0.0, 0.0), (1.0, 4E~7)]]), 54)
      val () = H.checkInt "4e-7 axis has five y ticks" (5, length tinyLabels)
      val () = H.check "4e-7 axis has five different labels" (distinct tinyLabels)
      fun leftFree name pts =
        H.check name (not (has (draw (320, 240, [P.Line pts])) muted (0, 0, 2, 240)))
      val () = leftFree "-0.000005 is not cut off" [(0.0, ~5E~6), (1.0, 0.0)]
      val () = leftFree "500000000 is not cut off" [(0.0, 0.0), (1.0, 5E8)]
      val () = leftFree "1234567.8 is not cut off" [(0.0, 1234567.0), (1.0, 1234568.0)]
      val wide = P.render { width = 320, height = 240, title = "", legend = false
                          , series = [P.Line [(0.0, ~5E~6), (1.0, 0.0)]]
                          , axes = { xlabel = "", ylabel = "|", grid = false } }
      val () = H.check "a wide label stays clear of the y label"
                 (not (has wide muted (12, 0, 14, 240)))
      (* x tick marks are the muted pixels 3 below the axis, right of
         the lowest y label *)
      fun xTicks (img : I.image) =
        let val y = #height img - 42 + 3
        in count img muted (50, y, #width img, y + 1) end
      val () = H.checkInt "narrow chart has fewer x ticks"
                 (4, xTicks (draw (200, 160, [P.Line [(0.0, 0.0), (50000.0, 1.0)]])))
      val () = H.checkInt "wide chart keeps its x ticks"
                 (6, xTicks (draw (400, 160, [P.Line [(0.0, 0.0), (50000.0, 1.0)]])))
      val () = H.checkInt "low chart has fewer y ticks"
                 (3, length (yLabels (draw (200, 90, [P.Line [(0.0, 0.0), (1.0, 1.0)]]), 54)))

      val () = H.section "render bars"
      val abc = [("a", 3.0), ("b", 7.0), ("c", 1.0)]
      val barImg = draw (260, 180, [P.Bar abc])
      val (bx0, bx1) = xSpan barImg cyan
      val () = H.check "bars stay inside the panel" (bx0 > 54 andalso bx1 < 244)
      val () = H.checkInt "one x tick per bar" (3, xTicks barImg)
      fun labelBand img = has img muted (40, 180 - 42 + 6, 260, 180)
      val () = H.check "bar labels are drawn" (labelBand barImg)
      val () = H.check "no numbers under bars"
                 (not (labelBand (draw (260, 180, [P.Bar (map (fn (_, v) => ("", v)) abc)]))))
      val () = H.check "a long bar label is cut to its slot"
                 (same ((260, 180, [P.Bar [("abcdefghijklmnopqrstuvwxyz", 1.0), ("b", 1.0)]])
                       , draw (260, 180, [P.Bar [("abcdefghijklmno", 1.0), ("b", 1.0)]])))
      val two = draw (260, 180, [ P.Bar [("a", 1.0), ("b", 2.0)]
                                , P.Bar [("a", 3.0), ("b", 4.0)] ])
      (* slots a and b are 95 px wide each, split at their middles 101 and 196 *)
      val () = H.check "first bar series is the left half of each slot"
                 (has two cyan (54, 0, 101, 180) andalso has two cyan (150, 0, 196, 180)
                  andalso not (has two cyan (103, 0, 149, 180)))
      val () = H.check "second bar series is the right half of each slot"
                 (has two amber (103, 0, 149, 180) andalso has two amber (198, 0, 244, 180)
                  andalso not (has two amber (54, 0, 101, 180)))

      val () = H.section "render pie labels"
      fun pie labels = P.render (withLegend (chart (320, 240, [P.Pie labels])))
      val () = H.check "wedge labels are drawn"
                 (#data (pie [("apples", 3.0), ("pears", 1.0)])
                  <> #data (pie [("grapes", 3.0), ("pears", 1.0)]))
      (* the panel is 250 px wide and the first wedge fills the top half too *)
      val longLbl = pie [(CharVector.tabulate (60, fn _ => #"m"), 1.0), ("b", 3.0)]
      val () = H.check "a long wedge label leaves the left half of the panel to the pie"
                 (count longLbl (rgb (224, 230, 242)) (54, 18, 179, 198) = 0
                  andalso countColor longLbl amber > 5000)
      val () = H.check "a long wedge label is cut before its percentage"
                 (#data longLbl = #data (pie [(CharVector.tabulate (40, fn _ => #"m"), 1.0), ("b", 3.0)])
                  andalso #data longLbl
                          <> #data (pie [(CharVector.tabulate (60, fn _ => #"m"), 2.0), ("b", 6.1)]))
      val seven = draw (200, 200, [P.Pie (List.tabulate (7, fn _ => ("", 1.0)))])
      val c0 = countColor seven cyan and c1 = countColor seven amber
      val () = H.check "first and last of seven wedges differ in colour"
                 (Int.abs (c0 - c1) < c1 div 4)
      val () = H.checkInt "a chart of pies only has no ticks or numbers"
                 (0, countColor pieImg muted)
      val () = H.check "a pie beside another series keeps the axes"
                 (countColor (draw (200, 200, [P.Pie [("a", 1.0)], P.Line [(0.0, 0.0), (1.0, 1.0)]])) muted > 0)

      val () = H.section "render one-point line"
      val dot = draw (200, 150, [P.Line [(1.0, 2.0)]])
      val () = H.check "a line of one point is visible" (countColor dot cyan > 0)
      val () = H.check "an isolated point between breaks is visible"
                 (countColor (draw (200, 150, [P.Line [(0.0, nan), (1.0, 2.0), (2.0, nan)]])) cyan > 0)
    in () end
end
