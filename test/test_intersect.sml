(* test_intersect.sml -- ray/AABB/sphere/triangle hits and AABB overlap. *)

structure IntersectTests =
struct
  structure S = Scene
  open Support

  val down = { origin = v3 (0.0, 0.0, 0.0), dir = v3 (0.0, 0.0, ~1.0) }
  val away = { origin = v3 (0.0, 0.0, 0.0), dir = v3 (0.0, 0.0, 1.0) }

  fun run () =
    let
      val _ = Harness.section "ray / AABB"
      val box = { min = v3 (~1.0,~1.0,~5.0), max = v3 (1.0,1.0,~3.0) }
      val () = checkHit "head-on hit at the near face" 3.0 (S.rayAabb (down, box))
      val () = checkNone "ray pointing away misses" (S.rayAabb (away, box))
      val () = checkHit "origin inside box -> t=0" 0.0
                 (S.rayAabb ({ origin = v3 (0.0,0.0,~4.0), dir = v3 (0.0,0.0,~1.0) }, box))
      (* ray parallel to a slab (x) but inside its extent still hits *)
      val () = checkSome "ray parallel to a slab does not divide-by-zero"
                 (S.rayAabb ({ origin = v3 (0.0, 0.0, 0.0), dir = v3 (0.0, 0.0, ~1.0) }, box))

      val _ = Harness.section "ray / sphere"
      val sph = { center = v3 (0.0,0.0,~5.0), radius = 1.0 }
      val () = checkHit "head-on hit at the near surface" 4.0 (S.raySphere (down, sph))
      val () = checkNone "ray pointing away misses" (S.raySphere (away, sph))
      val () = checkHit "origin inside sphere -> t=0" 0.0
                 (S.raySphere ({ origin = v3 (0.0,0.0,~5.0), dir = v3 (0.0,0.0,~1.0) }, sph))
      (* tangent ray grazes the sphere: just touches at x = radius *)
      val () = checkSome "tangent ray (grazing) reports a hit"
                 (S.raySphere ({ origin = v3 (1.0, 0.0, 0.0), dir = v3 (0.0, 0.0, ~1.0) }, sph))

      val _ = Harness.section "ray / triangle"
      val tri = (v3 (~1.0,~1.0,~5.0), v3 (1.0,~1.0,~5.0), v3 (0.0,1.0,~5.0))
      val () = checkHit "head-on hit through the centroid" 5.0 (S.rayTriangle (down, tri))
      val () = checkNone "ray pointing away misses" (S.rayTriangle (away, tri))
      val () = checkNone "ray outside the triangle misses"
                 (S.rayTriangle ({ origin = v3 (10.0,10.0,0.0), dir = v3 (0.0,0.0,~1.0) }, tri))
      val degenerate = (v3 (0.0,0.0,~5.0), v3 (0.0,0.0,~5.0), v3 (0.0,0.0,~5.0))
      val () = checkNone "degenerate (zero-area) triangle never hits"
                 (S.rayTriangle (down, degenerate))

      val _ = Harness.section "small, large and unnormalised input"
      fun hitRel name expected r =
        Harness.check name
          (case r of
             SOME t => Real.abs (t - expected) <= 1e~9 * expected
           | NONE => false)
      fun z d = { origin = v3 (0.0, 0.0, 0.0), dir = v3 (0.0, 0.0, d) }
      fun sized k =
        ({ origin = v3 (0.2*k, 0.2*k, 0.0), dir = v3 (0.0, 0.0, ~1.0) },
         (v3 (0.0,0.0,~5.0), v3 (k,0.0,~5.0), v3 (0.0,k,~5.0)))
      val () = List.app (fn (name, k) =>
                 hitRel ("triangle with edges of " ^ name) 5.0 (S.rayTriangle (sized k)))
                 [("1e-5", 1e~5), ("1e-40", 1e~40), ("1e5", 1e5), ("1e40", 1e40)]
      val () = List.app (fn (name, k) =>
                 ( hitRel ("dir of length " ^ name ^ " hits the triangle") (5.0 / k)
                     (S.rayTriangle (z (~k), tri))
                 ; hitRel ("dir of length " ^ name ^ " hits the sphere") (4.0 / k)
                     (S.raySphere (z (~k), sph))
                 ; hitRel ("dir of length " ^ name ^ " hits the box") (3.0 / k)
                     (S.rayAabb (z (~k), box)) ))
                 [("1e-5", 1e~5), ("1e-10", 1e~10), ("1e-200", 1e~200),
                  ("1e10", 1e10), ("1e200", 1e200)]
      val () = checkNone "slow ray away from the box misses" (S.rayAabb (z 1e~10, box))
      val () = checkNone "slow ray away from the sphere misses" (S.raySphere (z 1e~10, sph))
      val () = checkNone "large collinear triangle never hits"
                 (S.rayTriangle ({ origin = v3 (1e5,1e5,0.0), dir = v3 (0.0,0.0,~1.0) },
                    (v3 (0.0,0.0,~5.0), v3 (1e5,1e5,~5.0), v3 (3e5,3e5,~5.0))))
      val () = hitRel "sliver 1e6 long and 1e-7 wide" 5.0
                 (S.rayTriangle ({ origin = v3 (5e5,3e~8,0.0), dir = v3 (0.0,0.0,~1.0) },
                    (v3 (0.0,0.0,~5.0), v3 (1e6,0.0,~5.0), v3 (1e6,1e~7,~5.0))))
      val () = checkNone "ray in a plane parallel to the triangle misses"
                 (S.rayTriangle ({ origin = v3 (0.0,0.0,~4.0), dir = v3 (1.0,0.0,0.0) }, tri))

      val _ = Harness.section "zero-length dir"
      fun still p = { origin = v3 p, dir = v3 (0.0, 0.0, 0.0) }
      val () = checkHit "inside the box -> t=0" 0.0 (S.rayAabb (still (0.0,0.0,~4.0), box))
      val () = checkHit "inside the sphere -> t=0" 0.0 (S.raySphere (still (0.0,0.0,~5.5), sph))
      val () = checkNone "outside the box" (S.rayAabb (still (0.0,0.0,0.0), box))
      val () = checkNone "outside the sphere" (S.raySphere (still (0.0,0.0,0.0), sph))
      val () = checkNone "triangle" (S.rayTriangle (still (0.0,0.0,0.0), tri))

      val _ = Harness.section "distant spheres"
      fun far (x, zc, r) =
        S.raySphere ({ origin = v3 (x,0.0,0.0), dir = v3 (0.0,0.0,~1.0) },
                     { center = v3 (0.0,0.0,zc), radius = r })
      val () = checkNone "ray 5 units off the center, radius 1" (far (5.0, ~1e9, 1.0))
      val () = Harness.check "small radius is not lost"
                 (case far (0.0, ~1e6, 1e~3) of
                    SOME t => Real.abs (t - 999999.999) < 1e~8
                  | NONE => false)
      val () = checkHit "origin on the surface, pointing away" 0.0 (far (0.0, 1.0, 1.0))
      val () = checkHit "off-center hit" 3.2
                 (S.raySphere ({ origin = v3 (0.6,0.0,0.0), dir = v3 (0.0,0.0,~2.5) },
                               { center = v3 (0.0,0.0,~8.8), radius = 1.0 }))

      val _ = Harness.section "NaN input"
      val nan = Real.posInf - Real.posInf
      val nanX = { origin = v3 (nan,0.0,0.0), dir = v3 (0.0,0.0,~1.0) }
      val nanZ = { origin = v3 (0.0,0.0,nan), dir = v3 (0.0,0.0,~1.0) }
      val nanD = { origin = v3 (0.0,0.0,0.0), dir = v3 (nan,0.0,~1.0) }
      val () = List.app (fn (name, r) =>
                 ( checkNone (name ^ ": sphere") (S.raySphere (r, sph))
                 ; checkNone (name ^ ": box") (S.rayAabb (r, box))
                 ; checkNone (name ^ ": triangle") (S.rayTriangle (r, tri)) ))
                 [("origin x", nanX), ("origin z", nanZ), ("dir x", nanD)]
      val () = checkNone "radius" (S.raySphere (down, { center = v3 (0.0,0.0,~5.0), radius = nan }))

      val _ = Harness.section "AABB / AABB"
      val a = { min = v3 (0.0,0.0,0.0), max = v3 (2.0,2.0,2.0) }
      val () = Harness.check "overlapping" (S.aabbAabb (a, { min = v3 (1.0,1.0,1.0), max = v3 (3.0,3.0,3.0) }))
      val () = Harness.check "touching counts as overlap"
                 (S.aabbAabb (a, { min = v3 (2.0,0.0,0.0), max = v3 (4.0,2.0,2.0) }))
      val () = Harness.check "disjoint"
                 (not (S.aabbAabb (a, { min = v3 (3.0,3.0,3.0), max = v3 (4.0,4.0,4.0) })))
    in () end
end
