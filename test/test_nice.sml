(* test_nice.sml -- "nice number" tick selection (Heckbert). *)

structure NiceTests =
struct
  open Support
  structure H = Harness

  fun run () =
    let
      val () = H.section "niceNum"
      val () = checkReal "non-positive -> 0"        (0.0,  P.niceNum (0.0, true))
      val () = checkReal "1 ceil -> 1"              (1.0,  P.niceNum (1.0, false))
      val () = checkReal "7 ceil -> 10"             (10.0, P.niceNum (7.0, false))
      val () = checkReal "6 round -> 5"             (5.0,  P.niceNum (6.0, true))
      val () = checkReal "2.5 round -> 2"           (2.0,  P.niceNum (2.5, true))
      val () = checkReal "50 ceil -> 50"            (50.0, P.niceNum (50.0, false))
      val () = checkReal "0.0123 ceil -> 0.02"      (0.02, P.niceNum (0.0123, false))
      val () = checkReal "3000 round -> 5000"       (5000.0, P.niceNum (3000.0, true))

      val () = H.section "niceAxis"
      val a = P.niceAxis (0.0, 100.0, 5)
      val () = checkReal "axis lo"   (0.0,   #lo a)
      val () = checkReal "axis hi"   (100.0, #hi a)
      val () = checkReal "axis step" (20.0,  #step a)

      val b = P.niceAxis (2.0, 11.0, 5)
      val () = checkReal "padded axis lo"   (2.0,  #lo b)
      val () = checkReal "padded axis hi"   (12.0, #hi b)
      val () = checkReal "padded axis step" (2.0,  #step b)

      val () = H.section "niceNum / niceAxis at the limits"
      val nan = 0.0 / 0.0
      val () = H.check "1e25 ceil -> 1e25" (approx (1E25, P.niceNum (1E25, false)))
      val () = H.check "2e25 ceil -> 2e25" (approx (2E25, P.niceNum (2E25, false)))
      val () = checkReal "1.001 ceil -> 2"           (2.0,  P.niceNum (1.001, false))
      val () = checkReal "infinity -> 0"             (0.0,  P.niceNum (Real.posInf, false))
      val () = checkReal "NaN -> 0"                  (0.0,  P.niceNum (nan, true))
      val () = H.check "1.7e308 ceil is finite and no smaller"
                 (let val x = P.niceNum (1.7E308, false)
                  in Real.isFinite x andalso x >= 1.7E308 end)
      fun axis name ((elo, ehi, estep), { lo, hi, step }) =
        ( checkReal (name ^ " lo") (elo, lo)
        ; checkReal (name ^ " hi") (ehi, hi)
        ; checkReal (name ^ " step") (estep, step) )
      val () = axis "0.3..0.7 starts on its tick" ((0.3, 0.7, 0.1), P.niceAxis (0.3, 0.7, 5))
      val () = axis "0.29..0.71 rounds outward" ((0.2, 0.8, 0.1), P.niceAxis (0.29, 0.71, 5))
      val () = axis "NaN bound -> axis of 0..1" ((0.0, 1.0, 0.2), P.niceAxis (nan, 5.0, 5))
      val () = axis "infinite bound -> axis of 0..1"
                 ((0.0, 1.0, 0.2), P.niceAxis (0.0, Real.posInf, 5))
      (* values this large are not printed: yes/no checks only *)
      val h = P.niceAxis (~1E308, 1E308, 5)
      val () = H.check "range that overflows keeps its bounds"
                 (approx (#lo h, ~1E308) andalso approx (#hi h, 1E308)
                  andalso approx (#step h, 1E308))
      val () = H.check "range that overflows has three ticks"
                 (ListPair.all approx (P.ticks (~1E308, 1E308, 5), [~1E308, 0.0, 1E308])
                  andalso length (P.ticks (~1E308, 1E308, 5)) = 3)
      val f = P.niceAxis (1E17, 1E17, 5)
      val () = H.check "flat 1e17 gives a non-empty axis" (#lo f < #hi f)

      val () = H.section "ticks"
      val () = checkRealList "0..100 by 20"
                 ([0.0, 20.0, 40.0, 60.0, 80.0, 100.0], P.ticks (0.0, 100.0, 5))
      val () = checkRealList "2..12 by 2"
                 ([2.0, 4.0, 6.0, 8.0, 10.0, 12.0], P.ticks (2.0, 11.0, 5))
    in () end
end
