(* clipper.sig — 2D polygon geometry + convex Boolean operations.

   Polygons are vertex lists (`point list`), implicitly closed (the last vertex
   connects back to the first). Convex `intersect` uses Sutherland-Hodgman;
   `convexHull` and the convex `union` use Andrew's monotone chain. *)

signature CLIPPER =
sig
  type point = real * real

  datatype orientation = CW | CCW | Degenerate

  (* ---- polygon measures ---- *)
  val signedArea : point list -> real     (* +CCW, -CW, shoelace *)
  val area       : point list -> real     (* |signedArea| *)
  val perimeter  : point list -> real
  val centroid   : point list -> point     (* area-weighted centroid *)
  val boundingBox : point list -> {min:point, max:point}
  val orientationOf : point list -> orientation
  val isConvex   : point list -> bool

  (* ---- point queries ---- *)
  val pointInPolygon : point list -> point -> bool   (* ray-crossing; boundary counts as inside *)
  val onBoundary     : point list -> point -> bool

  (* ---- segment intersection (total) ---- *)
  (* Intersection of two finite segments; NONE if parallel/collinear or no
     crossing within both segments. *)
  val segmentIntersect : (point * point) -> (point * point) -> point option

  (* ---- convex hull ---- *)
  val convexHull : point list -> point list   (* CCW, no collinear interior pts *)

  (* ---- Boolean operations ---- *)
  (* Convex clip: clip `subject` against the convex polygon `clip`, given in
     either winding order. Empty when `clip` has no area. *)
  val intersect : point list -> point list -> point list

  (* Convex union: the convex hull of all vertices of both polygons. Exact when
     the union is itself convex (e.g. overlapping/adjacent convex polygons);
     an over-approximation otherwise. See README. *)
  val union : point list -> point list -> point list
end
