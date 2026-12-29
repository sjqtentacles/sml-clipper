structure Clipper :> CLIPPER =
struct
  type point = real * real

  datatype orientation = CW | CCW | Degenerate

  fun nth (xs, i) = List.nth (xs, i)

  (* Tolerances are lengths proportional to the size of the input, so that
     results do not change when a polygon is scaled. `slack rel pts` is `rel`
     times the larger side of the bounding box, plus a term covering the
     rounding of coordinates that lie far from the origin. *)
  fun extent [] = 0.0
    | extent ((x0,y0) :: rest) =
        let
          val (a,b,c,d) =
            List.foldl (fn ((x,y),(a,b,c,d)) =>
                          (Real.min (a,x), Real.min (b,y),
                           Real.max (c,x), Real.max (d,y)))
                       (x0,y0,x0,y0) rest
        in Real.max (c - a, d - b) end

  fun rounding pts =
    1.0E~15 * List.foldl (fn ((x,y),m) =>
                            Real.max (m, Real.max (Real.abs x, Real.abs y)))
                         0.0 pts

  fun slack rel pts = rel * extent pts + rounding pts

  (* Half-width of the band that counts as "on the boundary": 1e-9 of the
     extent up to extent 1, then 1e-9 until 1e-12 of the extent is more. A
     plain 1e-9 of the extent would be a whole unit for a polygon 1e9 wide. *)
  fun boundarySlack pts =
    let val w = extent pts
    in Real.min (1.0E~9 * w, Real.max (1.0E~9, 1.0E~12 * w)) + rounding pts end

  (* The same as a threshold for areas and cross products. *)
  fun areaSlack pts = extent pts * slack 1.0E~12 pts

  (* 2-D cross product of (b-a) x (c-a). *)
  fun cross ((ax,ay),(bx,by),(cx,cy)) =
    (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)

  (* ---- polygon measures ---- *)

  (* Shoelace sum taken relative to the first vertex, so a small polygon far
     from the origin does not lose its area to rounding. *)
  fun signedArea pts =
    let
      val n = List.length pts
      fun loop i acc =
        if i >= n then acc / 2.0
        else loop (i + 1)
                  (acc + cross (hd pts, nth (pts, i), nth (pts, (i + 1) mod n)))
    in if n < 3 then 0.0 else loop 0 0.0 end

  fun area pts = Real.abs (signedArea pts)

  fun dist ((x1,y1),(x2,y2)) =
    Math.sqrt ((x2-x1)*(x2-x1) + (y2-y1)*(y2-y1))

  fun perimeter pts =
    let
      val n = List.length pts
      fun loop i acc =
        if i >= n then acc
        else loop (i + 1) (acc + dist (nth (pts, i), nth (pts, (i + 1) mod n)))
    in if n < 2 then 0.0 else loop 0 0.0 end

  fun centroid pts =
    let
      val n = List.length pts
      val a = signedArea pts
    in
      if n = 0 then (0.0, 0.0)
      else if Real.abs a <= areaSlack pts then
        (* degenerate (zero area): fall back to vertex average *)
        let val (sx, sy) =
              List.foldl (fn ((x,y),(ax,ay)) => (ax+x, ay+y)) (0.0,0.0) pts
        in (sx / real n, sy / real n) end
      else
        let
          val (x0,y0) = hd pts
          fun rel i = let val (x,y) = nth (pts, i) in (x - x0, y - y0) end
          fun loop i (cx, cy) =
            if i >= n then (cx, cy)
            else
              let val (x1,y1) = rel i
                  val (x2,y2) = rel ((i + 1) mod n)
                  val f = x1 * y2 - x2 * y1
              in loop (i + 1) (cx + (x1 + x2) * f, cy + (y1 + y2) * f) end
          val (cx, cy) = loop 0 (0.0, 0.0)
          val sixA = 6.0 * a
        in (x0 + cx / sixA, y0 + cy / sixA) end
    end

  fun boundingBox pts =
    case pts of
        [] => {min = (0.0,0.0), max = (0.0,0.0)}
      | (x0,y0) :: rest =>
          let
            val (minx,miny,maxx,maxy) =
              List.foldl (fn ((x,y),(a,b,c,d)) =>
                            (Real.min(a,x), Real.min(b,y),
                             Real.max(c,x), Real.max(d,y)))
                         (x0,y0,x0,y0) rest
          in {min = (minx,miny), max = (maxx,maxy)} end

  fun orientationOf pts =
    let val a = signedArea pts
    in if Real.abs a <= areaSlack pts then Degenerate
       else if a > 0.0 then CCW else CW
    end

  fun isConvex pts =
    let
      val n = List.length pts
    in
      if n < 3 then false
      else
        let
          (* All cross products of consecutive edge turns must share one sign. *)
          val still = slack 1.0E~12 pts
          (* A turn is collinear when moving a vertex by `still` could undo it.
             The bound uses the two edges, not the whole polygon, so a dent with
             short edges in a large polygon is still seen. *)
          fun turn i =
            let
              val a = nth (pts, i)
              val b = nth (pts, (i+1) mod n)
              val c = nth (pts, (i+2) mod n)
              val t = cross (a, b, c)
            in
              if Real.abs t <= still * (dist (a, b) + dist (b, c)) then 0.0 else t
            end
          (* `sign` is still 0 at the end when every turn was collinear. *)
          fun loop i sign =
            if i >= n then sign <> 0
            else
              let val c = turn i
              in
                if Real.== (c, 0.0) then loop (i+1) sign
                else
                  let val s = if c > 0.0 then 1 else ~1
                  in case sign of
                         0 => loop (i+1) s
                       | _ => if s = sign then loop (i+1) sign else false
                  end
              end
          (* A ring that winds once goes out and back once along each axis; one
             that winds several times (a star) turns one way throughout but
             reverses more often. *)
          fun reversals coord =
            let
              fun step i =
                let val d = coord (nth (pts, (i+1) mod n)) - coord (nth (pts, i))
                in if Real.abs d <= still then 0 else if d > 0.0 then 1 else ~1 end
              val steps = List.filter (fn s => s <> 0) (List.tabulate (n, step))
              fun count (_, [], k) = k
                | count (prev, s :: rest, k) =
                    count (s, rest, if s = prev then k else k + 1)
            in
              case steps of [] => 0 | _ => count (List.last steps, steps, 0)
            end
        in
          loop 0 0
          andalso reversals (fn (x,_) => x) <= 2
          andalso reversals (fn (_,y) => y) <= 2
        end
    end

  (* ---- point queries ---- *)

  (* Is p within distance `tol` of the segment (up to its bounding box)? *)
  fun onSegment tol (a as (ax,ay), b as (bx,by)) (p as (px,py)) =
    Real.abs (cross (a, b, p)) <= tol * dist (a, b)
    andalso px >= Real.min(ax,bx) - tol andalso px <= Real.max(ax,bx) + tol
    andalso py >= Real.min(ay,by) - tol andalso py <= Real.max(ay,by) + tol

  fun onBoundary pts p =
    let
      val n = List.length pts
      val tol = boundarySlack pts
      fun loop i =
        if i >= n then false
        else if onSegment tol (nth (pts, i), nth (pts, (i+1) mod n)) p then true
        else loop (i + 1)
    in if n < 2 then false else loop 0 end

  fun pointInPolygon pts (px,py) =
    let
      val n = List.length pts
    in
      if n < 3 then false
      else if onBoundary pts (px,py) then true
      else
        let
          fun loop i inside =
            if i >= n then inside
            else
              let
                val (xi,yi) = nth (pts, i)
                val (xj,yj) = nth (pts, (i + n - 1) mod n)
                val crosses =
                  ((yi > py) <> (yj > py))
                  andalso (px < (xj - xi) * (py - yi) / (yj - yi) + xi)
              in loop (i + 1) (if crosses then not inside else inside) end
        in loop 0 false end
    end

  (* ---- segment intersection (total) ---- *)

  fun segmentIntersect ((ax,ay),(bx,by)) ((cx,cy),(dx,dy)) =
    let
      val r = (bx - ax, by - ay)
      val s = (dx - cx, dy - cy)
      val (rx,ry) = r
      val (sx,sy) = s
      val denom = rx * sy - ry * sx
    in
      (* parallel or collinear: the sine of the angle between them is ~0 *)
      if Real.abs denom
         <= 1.0E~12 * dist ((ax,ay),(bx,by)) * dist ((cx,cy),(dx,dy)) then NONE
      else
        let
          val t = ((cx - ax) * sy - (cy - ay) * sx) / denom
          val u = ((cx - ax) * ry - (cy - ay) * rx) / denom
        in
          if t >= ~1.0E~9 andalso t <= 1.0 + 1.0E~9
             andalso u >= ~1.0E~9 andalso u <= 1.0 + 1.0E~9
          then SOME (ax + t * rx, ay + t * ry)
          else NONE
        end
    end

  (* ---- convex hull (Andrew's monotone chain) ---- *)

  fun convexHull pts =
    let
      (* lexicographic sort by x then y, Basis-only insertion sort. The
         comparison is exact: with a tolerance it would not be transitive. *)
      fun leqPt ((x1,y1),(x2,y2)) =
        x1 < x2 orelse (Real.== (x1, x2) andalso y1 <= y2)
      fun insert (x, []) = [x]
        | insert (x, y :: ys) = if leqPt (x, y) then x :: y :: ys else y :: insert (x, ys)
      val sorted = List.foldr insert [] pts
      (* dedupe identical consecutive points *)
      fun dedupe [] = []
        | dedupe [x] = [x]
        | dedupe ((x as (x1,y1)) :: (y as (x2,y2)) :: rest) =
            if Real.== (x1, x2) andalso Real.== (y1, y2)
            then dedupe (y :: rest)
            else x :: dedupe (y :: rest)
      val ps = dedupe sorted
      val n = List.length ps
    in
      if n <= 2 then ps
      else
        let
          (* Build a monotone chain; keep right turns out. We accumulate the
             hull as a reversed list and pop while the last turn is not a strict
             left turn, or the last point is within rounding of the segment
             between its neighbours. *)
          val tol = slack 1.0E~14 ps
          fun build points =
            List.foldl
              (fn (p, hull) =>
                 let
                   fun trim (h as a :: b :: rest) =
                         if cross (b, a, p) <= 0.0 orelse onSegment tol (b, p) a
                         then trim (b :: rest) else h
                     | trim h = h
                 in p :: trim hull end)
              [] points
          val lower = build ps               (* reversed lower hull *)
          val upper = build (List.rev ps)     (* reversed upper hull *)
          (* Each chain has its last point duplicated at the join; drop the
             first element of each reversed list (the endpoints) before joining. *)
          fun dropLast [] = []
            | dropLast [_] = []
            | dropLast (x :: xs) = x :: dropLast xs
          val lowerHull = List.rev lower      (* leftmost -> rightmost *)
          val upperHull = List.rev upper      (* rightmost -> leftmost *)
        in
          dropLast lowerHull @ dropLast upperHull
        end
    end

  (* ---- Sutherland-Hodgman convex intersect ---- *)

  fun inside (px, py) (ax, ay) (bx, by) =
    (bx - ax) * (py - ay) - (by - ay) * (px - ax) >= 0.0

  fun clipLineIntersect (sx, sy) (ex, ey) (ax, ay) (bx, by) =
    let
      val dx1 = ex - sx  val dy1 = ey - sy
      val dx2 = bx - ax  val dy2 = by - ay
      val denom = dx1 * dy2 - dy1 * dx2
    in
      if Real.== (denom, 0.0) then (ex, ey)   (* degenerate; keep endpoint *)
      else
        (* s and e lie on opposite sides, so t is in [0,1] up to rounding *)
        let val t = Real.max (0.0, Real.min (1.0,
                      ((ax - sx) * dy2 - (ay - sy) * dx2) / denom))
        in (sx + t * dx1, sy + t * dy1) end
    end

  fun clipByEdge polygon a b =
    let val n = List.length polygon in
      if n = 0 then []
      else
        let
          fun process (s, e, acc) =
            let val eIn = inside e a b
                val sIn = inside s a b
            in
              if eIn then
                if sIn then e :: acc
                else e :: clipLineIntersect s e a b :: acc
              else
                if sIn then clipLineIntersect s e a b :: acc
                else acc
            end
          fun loop i acc =
            if i >= n then acc
            else
              let val s = nth (polygon, (i + n - 1) mod n)
                  val e = nth (polygon, i)
              in loop (i + 1) (process (s, e, acc)) end
        in List.rev (loop 0 []) end
    end

  fun intersect subject clip =
    let
      (* `inside` keeps the left of each edge, so clip against a CCW ring; a
         clip polygon without area has no interior to keep. *)
      val clip = case orientationOf clip of
                     CCW => clip
                   | CW => List.rev clip
                   | Degenerate => []
      val m = List.length clip
      fun edges i = (nth (clip, i), nth (clip, (i + 1) mod m))
      fun go poly i =
        if i >= m then poly
        else let val (a, b) = edges i in go (clipByEdge poly a b) (i + 1) end
    in if m = 0 then [] else go subject 0 end

  fun union a b = convexHull (a @ b)
end
