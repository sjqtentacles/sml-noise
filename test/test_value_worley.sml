(* test_value_worley.sml -- value noise and Worley/cellular noise *)

structure ValueWorleyTests =
struct
  structure N = Noise
  open Support

  fun run () =
    let
      val _ = Harness.section "value noise range [0,1]"
      val v2 = sampleGrid (N.value2 ctx) (40, 0.37)
      val () = Harness.check "value2 in [0,1]"
                 (List.all (fn v => v >= 0.0 andalso v <= 1.0) v2)
      val v3 = sampleGrid (fn (x,y) => N.value3 ctx (x, y, 0.3)) (30, 0.41)
      val () = Harness.check "value3 in [0,1]"
                 (List.all (fn v => v >= 0.0 andalso v <= 1.0) v3)
      (* lattice points equal the stored lattice value (exactly reproducible) *)
      val () = Harness.check "value2 reproducible"
                 (close (N.value2 ctx (2.5, 3.5),
                         N.value2 (N.fromSeed 0w20240621) (2.5, 3.5)))

      val _ = Harness.section "Worley F1 <= F2, nonneg"
      val pts = [(0.3,0.7),(1.5,2.5),(3.14,2.71),(~1.2,4.4),(10.5,~3.3)]
      val () = Harness.check "worley F1 <= F2"
                 (List.all (fn p => let val (f1,f2) = N.worley2 ctx p in f1 <= f2 end) pts)
      val () = Harness.check "worley distances nonnegative"
                 (List.all (fn p => let val (f1,f2) = N.worley2 ctx p
                                    in f1 >= 0.0 andalso f2 >= 0.0 end) pts)

      val _ = Harness.section "Worley F1 = 0 at a feature point"
      (* sampling exactly at a cell's feature point gives F1 ~ 0 *)
      val (fx, fy) =
        let
          (* reconstruct cell (0,0)'s feature point the same way the impl does
             by sampling very close and trusting monotonic distance; instead we
             just check that the minimum over a fine scan near a cell is ~0 *)
          val best = ref 1.0E30
          fun scan (i, j) =
            if i > 100 then ()
            else if j > 100 then scan (i+1, 0)
            else let val x = Real.fromInt i / 100.0
                     val y = Real.fromInt j / 100.0
                     val (f1, _) = N.worley2 ctx (x, y)
                 in (if f1 < !best then best := f1 else ()); scan (i, j+1) end
        in scan (0,0); (!best, 0.0) end
      val () = Harness.check "worley F1 reaches ~0 near its feature point"
                 (fx < 0.02)

      val _ = Harness.section "Worley F1 grows away from feature point"
      (* take a point, then a point shifted far; min distance shouldn't be
         systematically tiny everywhere -> at least some F1 is sizeable *)
      val f1s = List.map (fn p => #1 (N.worley2 ctx p)) pts
      val () = Harness.check "worley has some sizeable F1"
                 (List.exists (fn d => d > 0.1) f1s)

      val _ = Harness.section "value/worley: coordinates beyond the int range"
      val two31 = 2147483648.0
      val () = checkClose "value2 at 2^31"
                 (N.value2 ctx (0.25, 0.5), N.value2 ctx (two31 + 0.25, ~two31 + 0.5))
      val () = checkClose "value2 in the last cell below 2^31"
                 (N.value2 ctx (255.25, 0.5), N.value2 ctx (two31 - 0.75, 0.5))
      val () = checkClose "value3 at 2^31"
                 (N.value3 ctx (0.25, 0.5, 0.75),
                  N.value3 ctx (two31 + 0.25, ~two31 + 0.5, two31 + 0.75))
      val (a1, a2) = N.worley2 ctx (0.25, 0.5)
      val (b1, b2) = N.worley2 ctx (two31 + 0.25, ~two31 + 0.5)
      val () = checkClose "worley2 F1 at 2^31" (a1, b1)
      val () = checkClose "worley2 F2 at 2^31" (a2, b2)
      val nan = Real.posInf - Real.posInf
      val () = Harness.check "value2/value3 give NaN for NaN"
                 (Real.isNan (N.value2 ctx (nan, 0.5))
                  andalso Real.isNan (N.value3 ctx (0.5, 0.5, nan)))
      val () = Harness.check "worley2 gives NaN for non-finite input"
                 (List.all (fn p => let val (f1, f2) = N.worley2 ctx p
                                    in Real.isNan f1 andalso Real.isNan f2 end)
                    [(nan, 0.5), (0.5, nan), (Real.posInf, 0.5), (0.5, Real.negInf)])

      val _ = Harness.section "Worley against a brute-force search"
      (* rebuild the two hash tables from the seed: x offsets come from the
         first shuffle, y offsets from the next one *)
      val base = List.tabulate (256, fn i => i)
      val (s1, g) = Prng.SplitMix64.shuffle base (Prng.SplitMix64.seed 0w20240621)
      val (s2, _) = Prng.SplitMix64.shuffle base g
      val xs = Vector.fromList s1 and ys = Vector.fromList s2
      fun hash t (i, j) =
        Vector.sub (t, (i + Vector.sub (t, j mod 256)) mod 256)
      fun feature (i, j) =
        (Real.fromInt i + Real.fromInt (hash xs (i, j)) / 256.0,
         Real.fromInt j + Real.fromInt (hash ys (i, j)) / 256.0)
      fun brute (x, y) =
        let
          val cx = Real.floor x and cy = Real.floor y
          fun go (i, j, (f1, f2)) =
            if i > 3 then (f1, f2)
            else if j > 3 then go (i + 1, ~3, (f1, f2))
            else
              let
                val (fx, fy) = feature (cx + i, cy + j)
                val d = Math.sqrt ((fx - x) * (fx - x) + (fy - y) * (fy - y))
              in
                go (i, j + 1, if d < f1 then (d, f1)
                              else if d < f2 then (f1, d) else (f1, f2))
              end
        in go (~3, ~3, (1.0E30, 1.0E30)) end
      fun agrees p =
        let val (f1, f2) = N.worley2 ctx p and (e1, e2) = brute p
        in close (f1, e1) andalso close (f2, e2) end
      (* samples just inside the four corners of every cell of a 64x64 block,
         where a point two cells away is most likely to matter *)
      fun corners (i, j) =
        let
          val x = Real.fromInt (i - 32) and y = Real.fromInt (j - 32)
        in [(x+0.01,y+0.01), (x+0.99,y+0.01), (x+0.01,y+0.99), (x+0.99,y+0.99)] end
      fun every f = List.all (fn i => List.all (fn j => f (i, j)) (List.tabulate (64, fn j => j)))
                      (List.tabulate (64, fn i => i))
      val () = Harness.check "worley2 = brute force near cell corners"
                 (every (List.all agrees o corners))
      val () = Harness.check "worley2 = brute force on a grid"
                 (every (fn (i, j) => agrees (Real.fromInt i * 0.37 - 5.0,
                                              Real.fromInt j * 0.41 - 7.0)))

      val _ = Harness.section "Worley offsets are uncorrelated along the diagonal"
      val () = Harness.check "worley2 is 0 at the feature points"
                 (every (fn c => #1 (N.worley2 ctx (feature c)) <= 1E~9))
      (* y offset of (i,j) = x offset of (i+1,j+1): about 16 of the 4096 pairs
         agree by chance *)
      val same = ref 0
      val _ = every (fn (i, j) =>
                ( if hash ys (i, j) = hash xs (i + 1, j + 1) then same := !same + 1 else ()
                ; true ))
      val () = Harness.check "y offsets are not the diagonal neighbour's x" (!same < 64)
    in
      ()
    end
end
