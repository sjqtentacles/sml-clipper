(* demo.sml - polygon measures, point queries, convex hull, and convex
   Boolean ops over literal 2D polygons. Deterministic: all reals are
   formatted with a fixed digit count via Real.fmt (never Real.toString),
   and negative zero is normalized before formatting. *)

structure Clip = Clipper

fun fz x = if Real.== (x, 0.0) then 0.0 else x
fun fmt x = Real.fmt (StringCvt.FIX (SOME 4)) (fz x)
fun fmtPt (x, y) = "(" ^ fmt x ^ ", " ^ fmt y ^ ")"
fun fmtPts pts = "[" ^ String.concatWith ", " (List.map fmtPt pts) ^ "]"

val pentagon : Clip.point list =
  [(0.0, 0.0), (4.0, 0.0), (6.0, 2.0), (3.0, 5.0), (~1.0, 3.0)]

val () = print "Convex pentagon [(0,0),(4,0),(6,2),(3,5),(-1,3)]:\n"
val () = print ("  signedArea    = " ^ fmt (Clip.signedArea pentagon) ^ "\n")
val () = print ("  area          = " ^ fmt (Clip.area pentagon) ^ "\n")
val () = print ("  perimeter     = " ^ fmt (Clip.perimeter pentagon) ^ "\n")
val () = print ("  centroid      = " ^ fmtPt (Clip.centroid pentagon) ^ "\n")
val bb = Clip.boundingBox pentagon
val () = print ("  boundingBox   = {min=" ^ fmtPt (#min bb) ^ ", max="
                ^ fmtPt (#max bb) ^ "}\n")
val () = print ("  orientationOf = "
                ^ (case Clip.orientationOf pentagon of
                       Clip.CW => "CW"
                     | Clip.CCW => "CCW"
                     | Clip.Degenerate => "Degenerate")
                ^ "\n")
val () = print ("  isConvex      = "
                ^ Bool.toString (Clip.isConvex pentagon) ^ "\n")

val () = print "\nPoint queries:\n"
val () = print ("  pointInPolygon (3,2)   = "
                ^ Bool.toString (Clip.pointInPolygon pentagon (3.0, 2.0)) ^ "\n")
val () = print ("  pointInPolygon (10,10) = "
                ^ Bool.toString (Clip.pointInPolygon pentagon (10.0, 10.0)) ^ "\n")

val () = print "\nconvexHull of the pentagon vertices plus 3 interior points:\n"
val cloud : Clip.point list =
  [(0.0, 0.0), (4.0, 0.0), (6.0, 2.0), (3.0, 5.0), (~1.0, 3.0),
   (2.0, 2.0), (1.0, 1.0), (3.0, 1.0)]
val () = print ("  hull = " ^ fmtPts (Clip.convexHull cloud) ^ "\n")

val () = print "\nOverlapping squares [0,4]x[0,4] and [2,6]x[2,6]:\n"
val squareA : Clip.point list =
  [(0.0, 0.0), (4.0, 0.0), (4.0, 4.0), (0.0, 4.0)]
val squareB : Clip.point list =
  [(2.0, 2.0), (6.0, 2.0), (6.0, 6.0), (2.0, 6.0)]
val () = print ("  intersect = " ^ fmtPts (Clip.intersect squareA squareB) ^ "\n")
val () = print ("  union     = " ^ fmtPts (Clip.union squareA squareB) ^ "\n")
