# sml-clipper

[![CI](https://github.com/sjqtentacles/sml-clipper/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-clipper/actions/workflows/ci.yml)

2D polygon Boolean operations for Standard ML using the **Sutherland-Hodgman**
algorithm. Computes the intersection (clip) of two convex polygons.

## API sketch

```sml
(* Two overlapping unit squares *)
val squareA = [(0.0,0.0),(2.0,0.0),(2.0,2.0),(0.0,2.0)]
val squareB = [(1.0,1.0),(3.0,1.0),(3.0,3.0),(1.0,3.0)]

(* Intersection polygon *)
val isect : Clipper.point list = Clipper.intersect squareA squareB
(* [(1.0,1.0),(2.0,1.0),(2.0,2.0),(1.0,2.0)]  — a unit square, area = 1.0 *)

(* Union (simple concatenation — not a geometric union) *)
val u : Clipper.point list = Clipper.union squareA squareB
```

## Algorithm

`intersect subject clip` clips `subject` against each edge of `clip` in
sequence (Sutherland-Hodgman). For each edge of `clip`, points of `subject`
that lie outside the half-plane are removed and edge-crossing intersection
points are inserted.

## Types

```sml
type point = real * real
```

## Known limitations

- **Convex clip polygon only**: Sutherland-Hodgman requires the *clip* polygon
  to be convex. The *subject* polygon may be non-convex, but the result may
  be incorrect for concave subjects (the algorithm may produce a polygon with
  self-intersections).
- **`union` is a stub**: `Clipper.union` returns the concatenation of the two
  vertex lists — it is not a true geometric union. Use `intersect` only for
  correctness-critical code.
- **No difference / XOR**: only intersection and the stub union are implemented.
- Degenerate inputs (empty polygons, collinear edges) are handled gracefully
  (returns `[]` or the original polygon) but not validated.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-clipper
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-clipper/clipper.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-clipper/
  clipper.sig     CLIPPER signature
  clipper.sml     Sutherland-Hodgman intersect + stub union
  clipper.mlb
test/
  test.sml        overlapping squares vertex-count and area tests
```

## License

MIT. See [LICENSE](LICENSE).
