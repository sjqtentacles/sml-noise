(* test_continuity.sml -- finite-difference continuity guard.

   A tiny step in input must produce a small change in output. This catches
   lattice indexing / permutation-wrap bugs that would otherwise show up as
   discontinuous jumps at cell boundaries. *)

structure ContinuityTests =
struct
  structure N = Noise
  open Support

  fun run () =
    let
      val h = 1.0E~4
      (* maximum allowed change for a step of size h: Perlin's gradient is
         bounded, so |df| <= L*h for a modest Lipschitz constant L. *)
      val bound = 0.05

      fun maxDelta f =
        let
          val acc = ref 0.0
          fun loop (i, j) =
            if i >= 30 then ()
            else if j >= 30 then loop (i+1, 0)
            else
              let
                val x = Real.fromInt i * 0.33 + 0.07
                val y = Real.fromInt j * 0.33 + 0.07
                val v0 = f (x, y)
                val dx = Real.abs (f (x + h, y) - v0)
                val dy = Real.abs (f (x, y + h) - v0)
                val m = Real.max (dx, dy)
              in
                (if m > !acc then acc := m else ()); loop (i, j+1)
              end
        in
          loop (0, 0); !acc
        end

      val _ = Harness.section "perlin2 continuity"
      val () = Harness.check "perlin2 small step -> small change"
                 (maxDelta (N.perlin2 ctx) < bound)

      val _ = Harness.section "value2 continuity"
      val () = Harness.check "value2 small step -> small change"
                 (maxDelta (N.value2 ctx) < bound)

      val _ = Harness.section "simplex2 continuity"
      val () = Harness.check "simplex2 small step -> small change"
                 (maxDelta (N.simplex2 ctx) < bound)

      val _ = Harness.section "simplex range sanity"
      val sv = sampleGrid (N.simplex2 ctx) (40, 0.37)
      val () = Harness.check "simplex2 within [-1.1,1.1]"
                 (List.all (fn v => v >= ~1.1 andalso v <= 1.1) sv)
      val sv3 = sampleGrid (fn (x,y) => N.simplex3 ctx (x,y,0.4)) (25, 0.41)
      val () = Harness.check "simplex3 within [-1.1,1.1]"
                 (List.all (fn v => v >= ~1.1 andalso v <= 1.1) sv3)

      val _ = Harness.section "simplex3 across a simplex face"
      val () = checkNear "simplex3 is continuous at (2/3, 1/6, 1/6)" 1.0E~5
                 (N.simplex3 ctx (0.666666, 0.1666665, 0.1666665),
                  N.simplex3 ctx (0.666667, 0.16666675, 0.16666675))
      (* fine walk along a line that crosses many faces *)
      fun walk (n, prev, m) =
        if n > 100000 then m
        else
          let
            val t = Real.fromInt n * 0.0001
            val v = N.simplex3 ctx (t, 0.3 * t + 0.1, 0.7 - 0.6 * t)
          in walk (n + 1, v, Real.max (m, Real.abs (v - prev))) end
      val () = Harness.check "simplex3 small steps -> small changes"
                 (walk (1, N.simplex3 ctx (0.0, 0.1, 0.7), 0.0) < 0.001)
      val sv3' = sampleGrid (fn (x,y) => N.simplex3 ctx (x, y, x - 0.4 * y)) (60, 0.173)
      val () = Harness.check "simplex3 within [-1,1] and uses the range"
                 (List.all (fn v => Real.abs v <= 1.0) sv3'
                  andalso List.exists (fn v => Real.abs v > 0.6) sv3')

      val _ = Harness.section "simplex3 away from the faces is unchanged"
      (* values of the first release, at points that only the four corners of
         their own simplex reach *)
      val () = List.app
                 (fn (p, v) => checkNear "simplex3 pinned value" 1.0E~9 (v, N.simplex3 ctx p))
                 [ ((0.1, 0.2, 0.3), 0.286852992),
                   ((1.3, 2.7, 0.5), ~0.957268224),
                   ((~3.6, 4.1, 7.9), ~0.443615733333),
                   ((12.25, ~8.5, 3.75), ~0.475596875),
                   ((100.9, 50.2, ~70.4), 0.209911936) ]
    in
      ()
    end
end
