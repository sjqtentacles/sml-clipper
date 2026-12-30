structure Tests = struct open Harness structure C = Clipper

fun run () = let
  val a = [(0.0,0.0), (2.0,0.0), (2.0,2.0), (0.0,2.0)]
  val b = [(1.0,1.0), (3.0,1.0), (3.0,3.0), (1.0,3.0)]

  (* ---- intersect (Sutherland-Hodgman) ---- *)
  val () = section "Sutherland-Hodgman: overlapping squares"
  val isect = C.intersect a b
  val () = checkInt "4 intersection vertices" (4, List.length isect)
  val () = checkRealTol 1E~6 "intersection area = 1" (1.0, C.area isect)

  val () = section "Fully contained polygon"
  val inner = [(0.5,0.5),(1.0,0.5),(1.0,1.0),(0.5,1.0)]
  val contained = C.intersect inner a
  val () = checkInt "same vertex count" (List.length inner, List.length contained)

  val () = section "Disjoint polygons"
  val far = [(5.0,5.0),(7.0,5.0),(7.0,7.0),(5.0,7.0)]
  val () = checkInt "empty intersection" (0, List.length (C.intersect a far))

  (* ---- signedArea / area / orientation ---- *)
  val () = section "signedArea / orientation"
  (* a is CCW with area 4 *)
  val () = checkRealTol 1E~9 "CCW signed area positive" (4.0, C.signedArea a)
  val () = checkRealTol 1E~9 "area" (4.0, C.area a)
  val () = checkBool "a is CCW"
             (true, case C.orientationOf a of C.CCW => true | _ => false)
  val aCW = List.rev a
  val () = checkRealTol 1E~9 "CW signed area negative" (~4.0, C.signedArea aCW)
  val () = checkBool "reversed is CW"
             (true, case C.orientationOf aCW of C.CW => true | _ => false)
  val () = checkBool "degenerate orientation"
             (true, case C.orientationOf [(0.0,0.0),(1.0,1.0)] of C.Degenerate => true | _ => false)

  (* ---- perimeter / centroid / boundingBox ---- *)
  val () = section "perimeter / centroid / boundingBox"
  val () = checkRealTol 1E~9 "square perimeter" (8.0, C.perimeter a)
  val (cx,cy) = C.centroid a
  val () = checkRealTol 1E~9 "centroid x" (1.0, cx)
  val () = checkRealTol 1E~9 "centroid y" (1.0, cy)
  val {min=(mnx,mny), max=(mxx,mxy)} = C.boundingBox b
  val () = checkRealTol 1E~9 "bbox minx" (1.0, mnx)
  val () = checkRealTol 1E~9 "bbox miny" (1.0, mny)
  val () = checkRealTol 1E~9 "bbox maxx" (3.0, mxx)
  val () = checkRealTol 1E~9 "bbox maxy" (3.0, mxy)

  (* ---- isConvex ---- *)
  val () = section "isConvex"
  val () = checkBool "square is convex" (true, C.isConvex a)
  (* an arrowhead (concave) quad *)
  val concave = [(0.0,0.0),(2.0,0.0),(1.0,1.0),(2.0,2.0),(0.0,2.0)]
  val () = checkBool "arrow is concave" (false, C.isConvex concave)

  (* ---- pointInPolygon / onBoundary ---- *)
  val () = section "pointInPolygon / onBoundary"
  val () = checkBool "center inside" (true, C.pointInPolygon a (1.0,1.0))
  val () = checkBool "outside" (false, C.pointInPolygon a (3.0,3.0))
  val () = checkBool "far outside" (false, C.pointInPolygon a (~1.0,0.5))
  val () = checkBool "vertex on boundary counts inside" (true, C.pointInPolygon a (0.0,0.0))
  val () = checkBool "edge midpoint on boundary" (true, C.onBoundary a (1.0,0.0))
  val () = checkBool "interior not on boundary" (false, C.onBoundary a (1.0,1.0))

  (* ---- segmentIntersect (total) ---- *)
  val () = section "segmentIntersect"
  val cross = C.segmentIntersect ((0.0,0.0),(2.0,2.0)) ((0.0,2.0),(2.0,0.0))
  val () = checkBool "crossing yields SOME"
             (true, case cross of SOME _ => true | NONE => false)
  val (ix,iy) = valOf cross
  val () = checkRealTol 1E~9 "cross x" (1.0, ix)
  val () = checkRealTol 1E~9 "cross y" (1.0, iy)
  val () = checkBool "parallel yields NONE"
             (true, case C.segmentIntersect ((0.0,0.0),(2.0,0.0)) ((0.0,1.0),(2.0,1.0)) of NONE => true | _ => false)
  val () = checkBool "non-crossing within segments NONE"
             (true, case C.segmentIntersect ((0.0,0.0),(1.0,0.0)) ((5.0,5.0),(6.0,6.0)) of NONE => true | _ => false)

  (* ---- convexHull ---- *)
  val () = section "convexHull"
  (* points including an interior point (1,1); hull is the unit square *)
  val cloud = [(0.0,0.0),(2.0,0.0),(2.0,2.0),(0.0,2.0),(1.0,1.0),(1.0,0.5)]
  val hull = C.convexHull cloud
  val () = checkInt "hull has 4 vertices" (4, List.length hull)
  val () = checkRealTol 1E~9 "hull area = 4" (4.0, C.area hull)
  val () = checkBool "hull is convex" (true, C.isConvex hull)

  (* ---- union (convex) ---- *)
  val () = section "convex union"
  (* two adjacent unit squares forming a 2x1 rectangle -> hull area 2 *)
  val sq1 = [(0.0,0.0),(1.0,0.0),(1.0,1.0),(0.0,1.0)]
  val sq2 = [(1.0,0.0),(2.0,0.0),(2.0,1.0),(1.0,1.0)]
  val u = C.union sq1 sq2
  val () = checkRealTol 1E~9 "union area = 2" (2.0, C.area u)
  val () = checkBool "union is convex" (true, C.isConvex u)
  (* union of identical squares is just that square *)
  val u2 = C.union sq1 sq1
  val () = checkRealTol 1E~9 "self-union area = 1" (1.0, C.area u2)
  val () = checkInt "self-union 4 verts" (4, List.length u2)

  (* ---- regressions ---- *)
  val () = section "intersect: winding and degenerate clips"
  val cw = C.intersect a (List.rev b)
  val () = checkInt "clockwise clip: 4 vertices" (4, List.length cw)
  val () = checkRealTol 1E~9 "clockwise clip: area 1, CCW" (1.0, C.signedArea cw)
  val () = checkInt "one-vertex clip is empty" (0, List.length (C.intersect a [(5.0,5.0)]))
  val () = checkInt "two-vertex clip is empty"
             (0, List.length (C.intersect a [(0.0,1.0),(2.0,1.0)]))
  val () = checkInt "repeated-point clip is empty"
             (0, List.length (C.intersect a [(5.0,5.0),(5.0,5.0),(5.0,5.0)]))

  val () = section "convexHull: input order"
  val steep = [(0.0,2.0),(1.0,3.0),(1.2E~12,0.0),(6E~13,1.0)]
  val () = checkRealTol 1E~9 "near-vertical points" (1.0, C.area (C.convexHull steep))
  val () = checkRealTol 1E~9 "near-vertical points, reversed"
             (1.0, C.area (C.convexHull (List.rev steep)))
  val () = checkInt "decimal collinear points stay dropped"
             (3, List.length (C.convexHull
                   [(0.1,0.3),(0.2,0.6),(0.3,0.9),(0.7,2.1),(0.0,5.0)]))

  val () = section "scale independence"
  fun at k = List.map (fn (x,y) => (k * x, k * y))
  val tri = [(0.0,0.0),(1.0,0.0),(0.0,1.0)]
  fun scaled (name, k) =
    let
      val t = at k tri
      val d = (k * 0.5, k * 0.5)
      fun near (SOME (x,y)) = Real.abs (x / k - 0.5) < 1E~9 andalso Real.abs (y / k - 0.5) < 1E~9
        | near NONE = false
      val (gx, _) = C.centroid t
    in
      checkInt (name ^ ": hull keeps 3 vertices") (3, List.length (C.convexHull t));
      checkBool (name ^ ": orientation CCW") (true, C.orientationOf t = C.CCW);
      checkRealTol 1E~9 (name ^ ": centroid") (1.0 / 3.0, gx / k);
      checkBool (name ^ ": triangle is convex") (true, C.isConvex t);
      checkBool (name ^ ": arrow is concave") (false, C.isConvex (at k concave));
      checkBool (name ^ ": point past hypotenuse outside")
        (false, C.pointInPolygon t (k * 0.9, k * 0.9));
      checkBool (name ^ ": hypotenuse midpoint on boundary") (true, C.onBoundary t d);
      checkBool (name ^ ": diagonals cross at the middle")
        (true, near (C.segmentIntersect ((0.0,0.0),(k,k)) ((0.0,k),(k,0.0))));
      checkRealTol 1E~9 (name ^ ": intersection area")
        (1.0, C.area (C.intersect (at k a) (at k b)) / k / k)
    end
  val () = scaled ("1e-7", 1E~7)
  val () = scaled ("1", 1.0)
  val () = scaled ("1e7", 1E7)
  val () = checkBool "nearly parallel decimals yield NONE"
             (true, not (isSome (C.segmentIntersect ((0.0,0.0),(0.1,0.3)) ((0.0,0.0),(0.2,0.6)))))
  val () = checkBool "zero area far from the origin is Degenerate"
             (true, C.orientationOf [(1000.1,1000.3),(1000.2,1000.6),(1000.3,1000.9)]
                    = C.Degenerate)

  val () = section "isConvex: stars and flat rings"
  fun ring step n =
    List.tabulate (n, fn i =>
      let val t = 2.0 * Math.pi * real (i * step) / real n
      in (Math.cos t, Math.sin t) end)
  val () = checkBool "regular pentagon" (true, C.isConvex (ring 1 5))
  val () = checkBool "pentagon, clockwise" (true, C.isConvex (List.rev (ring 1 5)))
  val () = checkBool "pentagram" (false, C.isConvex (ring 2 5))
  val () = checkBool "{7/3} star" (false, C.isConvex (ring 3 7))
  val () = checkBool "square with edge midpoints" (true, C.isConvex
             [(0.0,0.0),(1.0,0.0),(2.0,0.0),(2.0,1.0),(2.0,2.0),(0.0,2.0),(0.0,1.0)])
  val () = checkBool "edge that doubles back" (false, C.isConvex
             [(0.0,0.0),(4.0,0.0),(4.0,3.0),(4.0,2.0),(4.0,4.0),(0.0,4.0)])
  val () = checkBool "collinear points" (false, C.isConvex [(0.0,0.0),(1.0,0.0),(2.0,0.0)])
  val () = section "large polygons keep a narrow boundary"
  fun square k = [(0.0,0.0),(k,0.0),(k,k),(0.0,k)]
  val () = checkBool "one unit outside a 2^30 square"
             (false, C.pointInPolygon (square 1073741824.0) (1073741825.0,5E8))
  val () = checkBool "corner of a 2^30 square"
             (true, C.pointInPolygon (square 1073741824.0) (1073741824.0,1073741824.0))
  val () = checkBool "half a millimetre outside a 1000 km square"
             (false, C.onBoundary (square 1E6) (1000000.0005,5E5))
  val () = checkBool "edge midpoint, projected metres" (true, C.onBoundary
             [(5000000.0,5000000.0),(5000100.1,5000033.3),(5000000.0,5000200.0)]
             (5000050.05,5000016.65))
  fun dent h = [(0.0,0.0),(1E6,0.0),(1E6,1E6),(5E5,5E5),(5E5-h,5E5-2.0*h),(5E5-3.0*h,5E5-3.0*h)]
  val () = checkBool "short dent in a large polygon" (false, C.isConvex (dent 0.5))
  val () = checkBool "short dent, clockwise" (false, C.isConvex (List.rev (dent 0.01)))
  val () = checkBool "point on a long slanted edge" (true, C.isConvex
             [(0.0,0.0),(1E6,0.0),(1E6,3E5),(1E5,3E4),(0.1,0.03)])

in Harness.run () end end
