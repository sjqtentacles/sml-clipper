structure Tests = struct open Harness structure C = Clipper

(* Shoelace formula for polygon area *)
fun polyArea pts =
  let
    val n = List.length pts
    fun area i acc =
      if i >= n then Real.abs acc / 2.0
      else
        let val (x1, y1) = List.nth (pts, i)
            val (x2, y2) = List.nth (pts, (i + 1) mod n)
        in area (i + 1) (acc + x1 * y2 - x2 * y1) end
  in area 0 0.0 end

fun run () = let
  (* Square a: (0,0)-(2,2), square b: (1,1)-(3,3).
     Intersection is the unit square (1,1)-(2,2): 4 vertices, area = 1.0 *)
  val a = [(0.0,0.0), (2.0,0.0), (2.0,2.0), (0.0,2.0)]
  val b = [(1.0,1.0), (3.0,1.0), (3.0,3.0), (1.0,3.0)]
  val isect = C.intersect a b
  val () = section "Sutherland-Hodgman: overlapping squares"
  val () = checkInt      "4 intersection vertices" (4, List.length isect)
  val () = checkRealTol 1E~6 "intersection area = 1" (1.0, polyArea isect)

  (* Fully contained: a entirely inside b => result is a itself *)
  val inner = [(0.5,0.5),(1.0,0.5),(1.0,1.0),(0.5,1.0)]
  val outer = [(0.0,0.0),(2.0,0.0),(2.0,2.0),(0.0,2.0)]
  val contained = C.intersect inner outer
  val () = section "Fully contained polygon"
  val () = checkInt "same vertex count" (List.length inner, List.length contained)

  (* No overlap: disjoint squares => empty result *)
  val far = [(5.0,5.0),(7.0,5.0),(7.0,7.0),(5.0,7.0)]
  val disjoint = C.intersect a far
  val () = section "Disjoint polygons"
  val () = checkInt "empty intersection" (0, List.length disjoint)
in Harness.run () end end
