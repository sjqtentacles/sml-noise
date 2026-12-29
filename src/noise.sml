(* noise.sml

   Implementation of NOISE. The permutation table is a Fisher-Yates shuffle of
   0..255 (doubled to 512 to avoid index wrapping), seeded via sml-prng. This
   pins determinism: same seed -> same table -> same noise, on both compilers. *)

structure Noise :> NOISE =
struct
  structure V2 = Glm.Vec2
  structure R = Prng.SplitMix64

  (* Both tables have length 512. [jitter] is a second, independent shuffle
     used only for the y offset of the Worley feature points. *)
  type t = { perm : int vector, jitter : int vector }

  fun fromSeed seed =
    let
      val base = List.tabulate (256, fn i => i)
      fun double xs = Vector.fromList (xs @ xs)   (* doubled to 512 *)
      val (shuffled, g) = R.shuffle base (R.seed seed)
      val (shuffled', _) = R.shuffle base g
    in
      { perm = double shuffled, jitter = double shuffled' }
    end

  fun perm ({perm, ...} : t) i = Vector.sub (perm, Int.mod (i, 512))
  fun jitter ({jitter, ...} : t) i = Vector.sub (jitter, Int.mod (i, 512))
  (* mask an integer lattice coordinate into [0,255] without negative mod *)
  fun wrap255 i = Int.mod (Int.mod (i, 256) + 256, 256)

  fun fade t = t * t * t * (t * (t * 6.0 - 15.0) + 10.0)
  fun lerp (a, b, t) = a + t * (b - a)
  fun ffloor x = Real.realFloor x
  (* Lattice cell of a coordinate, reduced mod 256 while still a real: the
     cell itself need not fit in [int]. Dividing by 256 is exact, so this is the
     true residue. A non-finite coordinate gets cell 0; its in-cell offset is
     NaN, which carries through to the result. *)
  fun cellOf f =
    if Real.isFinite f then Real.floor (f - 256.0 * ffloor (f / 256.0)) else 0
  fun cell x = cellOf (ffloor x)

  (* ---- gradients ---- *)
  (* 2D: 8 directions on the unit-ish circle (Perlin's improved set). *)
  fun grad2 (h, x, y) =
    case Int.mod (h, 8) of
        0 => x + y
      | 1 => x - y
      | 2 => ~x + y
      | 3 => ~x - y
      | 4 => x
      | 5 => ~x
      | 6 => y
      | _ => ~y

  (* 3D: Perlin's 12 edge gradients. *)
  fun grad3 (h, x, y, z) =
    case Int.mod (h, 12) of
        0 => x + y    | 1 => ~x + y   | 2 => x - y    | 3 => ~x - y
      | 4 => x + z    | 5 => ~x + z   | 6 => x - z    | 7 => ~x - z
      | 8 => y + z    | 9 => ~y + z   | 10 => y - z   | _ => ~y - z

  fun perlin2 (ctx : t) (x, y) =
    let
      val xi = cell x
      val yi = cell y
      val xf = x - ffloor x
      val yf = y - ffloor y
      val u = fade xf
      val v = fade yf
      val p = perm ctx
      val aa = p (p xi + yi)
      val ab = p (p xi + yi + 1)
      val ba = p (p (xi + 1) + yi)
      val bb = p (p (xi + 1) + yi + 1)
      val x1 = lerp (grad2 (aa, xf, yf), grad2 (ba, xf - 1.0, yf), u)
      val x2 = lerp (grad2 (ab, xf, yf - 1.0), grad2 (bb, xf - 1.0, yf - 1.0), u)
    in
      lerp (x1, x2, v)
    end

  fun perlin3 (ctx : t) (x, y, z) =
    let
      val xi = cell x
      val yi = cell y
      val zi = cell z
      val xf = x - ffloor x
      val yf = y - ffloor y
      val zf = z - ffloor z
      val u = fade xf
      val v = fade yf
      val w = fade zf
      val p = perm ctx
      val aaa = p (p (p xi + yi) + zi)
      val aba = p (p (p xi + yi + 1) + zi)
      val aab = p (p (p xi + yi) + zi + 1)
      val abb = p (p (p xi + yi + 1) + zi + 1)
      val baa = p (p (p (xi+1) + yi) + zi)
      val bba = p (p (p (xi+1) + yi + 1) + zi)
      val bab = p (p (p (xi+1) + yi) + zi + 1)
      val bbb = p (p (p (xi+1) + yi + 1) + zi + 1)
      val x1 = lerp (grad3 (aaa, xf, yf, zf), grad3 (baa, xf-1.0, yf, zf), u)
      val x2 = lerp (grad3 (aba, xf, yf-1.0, zf), grad3 (bba, xf-1.0, yf-1.0, zf), u)
      val y1 = lerp (x1, x2, v)
      val x3 = lerp (grad3 (aab, xf, yf, zf-1.0), grad3 (bab, xf-1.0, yf, zf-1.0), u)
      val x4 = lerp (grad3 (abb, xf, yf-1.0, zf-1.0), grad3 (bbb, xf-1.0, yf-1.0, zf-1.0), u)
      val y2 = lerp (x3, x4, v)
    in
      lerp (y1, y2, w)
    end

  (* ---- value noise (smoothstep over lattice values in [0,1]) ---- *)
  fun latticeVal (ctx : t) (i, j) =
    Real.fromInt (perm ctx (perm ctx (wrap255 i) + wrap255 j)) / 255.0
  fun lattice3Val (ctx : t) (i, j, k) =
    Real.fromInt
      (perm ctx (perm ctx (perm ctx (wrap255 i) + wrap255 j) + wrap255 k)) / 255.0

  fun value2 (ctx : t) (x, y) =
    let
      val xi = cell x and yi = cell y
      val xf = x - ffloor x and yf = y - ffloor y
      val u = fade xf and v = fade yf
      val v00 = latticeVal ctx (xi, yi)
      val v10 = latticeVal ctx (xi+1, yi)
      val v01 = latticeVal ctx (xi, yi+1)
      val v11 = latticeVal ctx (xi+1, yi+1)
    in
      lerp (lerp (v00, v10, u), lerp (v01, v11, u), v)
    end

  fun value3 (ctx : t) (x, y, z) =
    let
      val xi = cell x and yi = cell y and zi = cell z
      val xf = x - ffloor x and yf = y - ffloor y and zf = z - ffloor z
      val u = fade xf and v = fade yf and w = fade zf
      fun lv (i,j,k) = lattice3Val ctx (i,j,k)
      val c000 = lv (xi,yi,zi)     val c100 = lv (xi+1,yi,zi)
      val c010 = lv (xi,yi+1,zi)   val c110 = lv (xi+1,yi+1,zi)
      val c001 = lv (xi,yi,zi+1)   val c101 = lv (xi+1,yi,zi+1)
      val c011 = lv (xi,yi+1,zi+1) val c111 = lv (xi+1,yi+1,zi+1)
      val x00 = lerp (c000, c100, u)  val x10 = lerp (c010, c110, u)
      val x01 = lerp (c001, c101, u)  val x11 = lerp (c011, c111, u)
      val y0 = lerp (x00, x10, v)     val y1 = lerp (x01, x11, v)
    in
      lerp (y0, y1, w)
    end

  (* ---- simplex 2D/3D (Perlin's simplex, gradient sum) ---- *)
  val f2 = 0.5 * (Math.sqrt 3.0 - 1.0)
  val g2 = (3.0 - Math.sqrt 3.0) / 6.0

  fun simplex2 (ctx : t) (xin, yin) =
    let
      val s = (xin + yin) * f2
      val i = ffloor (xin + s)
      val j = ffloor (yin + s)
      val tt = (i + j) * g2
      val x0 = xin - (i - tt)
      val y0 = yin - (j - tt)
      val (i1, j1) = if x0 > y0 then (1, 0) else (0, 1)
      val x1 = x0 - Real.fromInt i1 + g2
      val y1 = y0 - Real.fromInt j1 + g2
      val x2 = x0 - 1.0 + 2.0 * g2
      val y2 = y0 - 1.0 + 2.0 * g2
      val ii = cellOf i and jj = cellOf j
      val p = perm ctx
      val gi0 = p (ii + p jj)
      val gi1 = p (ii + i1 + p (jj + j1))
      val gi2 = p (ii + 1 + p (jj + 1))
      fun corner (x, y, gi) =
        let val tcoef = 0.5 - x*x - y*y
        in if tcoef < 0.0 then 0.0
           else let val t4 = tcoef*tcoef*tcoef*tcoef
                in t4 * grad2 (gi, x, y) end
        end
    in
      70.0 * (corner (x0,y0,gi0) + corner (x1,y1,gi1) + corner (x2,y2,gi2))
    end

  val f3 = 1.0 / 3.0
  val g3 = 1.0 / 6.0

  (* The kernel's squared radius, 0.6, is more than the squared distance 0.5 from
     a vertex to the opposite face of its simplex, so a vertex of a neighbouring
     simplex can reach the sample too. Leaving it out makes the field jump at the
     face. These are all the vertices, as offsets from the cell, that can be
     within that radius of a point in the cell. *)
  val near3 =
    [ (0,0,0), (1,0,0), (0,1,0), (0,0,1), (1,1,0), (1,0,1), (0,1,1), (1,1,1),
      (~1,0,0), (0,~1,0), (0,0,~1), (2,1,1), (1,2,1), (1,1,2) ]

  fun simplex3 (ctx : t) (xin, yin, zin) =
    let
      val s = (xin + yin + zin) * f3
      val i = ffloor (xin + s) and j = ffloor (yin + s) and k = ffloor (zin + s)
      val tt = (i + j + k) * g3
      val x0 = xin - (i - tt)
      val y0 = yin - (j - tt)
      val z0 = zin - (k - tt)
      val (i1,j1,k1, i2,j2,k2) =
        if x0 >= y0 then
          if y0 >= z0 then (1,0,0, 1,1,0)
          else if x0 >= z0 then (1,0,0, 1,0,1)
          else (0,0,1, 1,0,1)
        else
          if y0 < z0 then (0,0,1, 0,1,1)
          else if x0 < z0 then (0,1,0, 0,1,1)
          else (0,1,0, 1,1,0)
      val ii = cellOf i and jj = cellOf j and kk = cellOf k
      val p = perm ctx
      (* contribution of the lattice vertex at offset (a,b,c) from the cell *)
      fun corner (a, b, c) =
        let
          val t = Real.fromInt (a + b + c) * g3
          val x = x0 - Real.fromInt a + t
          val y = y0 - Real.fromInt b + t
          val z = z0 - Real.fromInt c + t
          val tcoef = 0.6 - x*x - y*y - z*z
        in if tcoef < 0.0 then 0.0
           else let val t4 = tcoef*tcoef*tcoef*tcoef
                in t4 * grad3 (p (ii + a + p (jj + b + p (kk + c))), x, y, z) end
        end
      val own = [(0,0,0), (i1,j1,k1), (i2,j2,k2), (1,1,1)]
      fun other v = not (List.exists (fn w => w = v) own)
      fun add (v, sum) = sum + corner v
    in
      32.0 * List.foldl add (List.foldl add 0.0 own) (List.filter other near3)
    end

  (* ---- Worley / cellular (F1, F2), one feature point per cell ---- *)
  (* Offset of a cell's feature point from the cell's corner, in [0,1)^2. The
     two components are hashed through independent tables. *)
  fun featureOffset (ctx : t) (cx, cy) =
    let
      val ii = wrap255 cx and jj = wrap255 cy
      val hx = perm ctx (ii + perm ctx jj)
      val hy = jitter ctx (ii + jitter ctx jj)
    in
      (Real.fromInt hx / 256.0, Real.fromInt hy / 256.0)
    end

  (* Distances are measured relative to the corner of the sample's own cell. *)
  fun worley2 (ctx : t) (x, y) =
    let
      val xi = cell x and yi = cell y
      val xf = x - ffloor x and yf = y - ffloor y
      val here = V2.v (xf, yf)
      fun consider (i, j, (f1, f2)) =
        let
          val (fx, fy) = featureOffset ctx (xi + i, yi + j)
          val d = V2.dist (V2.v (Real.fromInt i + fx, Real.fromInt j + fy), here)
        in
          if d < f1 then (d, f1)
          else if d < f2 then (f1, d)
          else (f1, f2)
        end
      (* the cells of the square ring at distance r, row by row *)
      fun ring (r, i, j, best) =
        if i > r then best
        else if j > r then ring (r, i + 1, ~r, best)
        else
          let
            val best' = consider (i, j, best)
            val step = if Int.abs i = r orelse r = 0 then 1 else 2 * r
          in ring (r, i, j + step, best') end
      (* Every point outside rings 0..r is at least r + edge away. *)
      val edge = Real.min (Real.min (xf, 1.0 - xf), Real.min (yf, 1.0 - yf))
      fun search (r, best) =
        let val best' as (_, f2) = ring (r, ~r, ~r, best)
        in
          if f2 <= Real.fromInt r + edge then best' else search (r + 1, best')
        end
      val sum = xf + yf
    in
      if Real.isNan sum then (sum, sum)     (* a non-finite coordinate *)
      else search (0, (1.0E30, 1.0E30))
    end

  (* ---- fbm / turbulence ---- *)
  type fbmParams = { octaves : int, lacunarity : real, gain : real }

  fun accumulate transform ({octaves, lacunarity, gain} : fbmParams) basis (x, y) =
    let
      fun loop (0, _, _, acc) = acc
        | loop (n, freq, amp, acc) =
            let val s = transform (basis (x * freq, y * freq))
            in loop (n - 1, freq * lacunarity, amp * gain, acc + amp * s) end
    in
      if octaves <= 0 then 0.0
      else loop (octaves, 1.0, 1.0, 0.0)
    end

  fun fbm2 params basis xy = accumulate (fn s => s) params basis xy
  fun turbulence2 params basis xy = accumulate Real.abs params basis xy
end
