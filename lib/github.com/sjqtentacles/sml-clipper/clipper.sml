structure Clipper :> CLIPPER =
struct
  type point = real * real

  (* Is point p on the inside (left) of directed edge a -> b?
     Uses the 2-D cross product: (b-a) x (p-a) >= 0. *)
  fun inside (px, py) (ax, ay) (bx, by) =
    (bx - ax) * (py - ay) - (by - ay) * (px - ax) >= 0.0

  (* Parametric intersection of segment s->e with the infinite line through a->b.
     Returns the intersection point. *)
  fun lineIntersect (sx, sy) (ex, ey) (ax, ay) (bx, by) =
    let
      val dx1 = ex - sx  val dy1 = ey - sy
      val dx2 = bx - ax  val dy2 = by - ay
      val denom = dx1 * dy2 - dy1 * dx2
    in
      if Real.abs denom < 1E~12 then
        (* Parallel; return midpoint (degenerate case) *)
        ((sx + ex) / 2.0, (sy + ey) / 2.0)
      else
        let val t = ((ax - sx) * dy2 - (ay - sy) * dx2) / denom
        in (sx + t * dx1, sy + t * dy1) end
    end

  (* Sutherland–Hodgman: clip `subject` polygon against one directed edge a->b.
     Points on the inside-half-plane (left of a->b) are kept. *)
  fun clipByEdge polygon a b =
    let
      val n = List.length polygon
    in
      if n = 0 then []
      else
        let
          fun process (s, e, acc) =
            let
              val eIn = inside e a b
              val sIn = inside s a b
            in
              if eIn then
                if sIn then e :: acc
                else e :: lineIntersect s e a b :: acc
              else
                if sIn then lineIntersect s e a b :: acc
                else acc
            end

          fun loop i acc =
            if i >= n then acc
            else
              let
                val s = List.nth (polygon, (i + n - 1) mod n)
                val e = List.nth (polygon, i)
              in
                loop (i + 1) (process (s, e, acc))
              end
        in
          List.rev (loop 0 [])
        end
    end

  (* Clip `subject` polygon against all edges of `clip` polygon
     (Sutherland–Hodgman algorithm). *)
  fun intersect subject clip =
    let
      val m = List.length clip
      fun edges i =
        (List.nth (clip, i), List.nth (clip, (i + 1) mod m))
      fun go poly i =
        if i >= m then poly
        else
          let val (a, b) = edges i
          in go (clipByEdge poly a b) (i + 1) end
    in
      if m = 0 then []
      else go subject 0
    end

  (* Polygon union: simple concatenation (not a true boolean union). *)
  fun union a b = a @ b
end
