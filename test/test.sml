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

in Harness.run () end end
