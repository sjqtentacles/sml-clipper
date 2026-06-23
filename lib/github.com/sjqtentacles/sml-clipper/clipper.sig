signature CLIPPER =
sig
  type point = real * real
  val intersect : point list -> point list -> point list
  val union : point list -> point list -> point list
end
