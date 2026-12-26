# The directions the label placer measures are worked out with arithmetic
# that every platform rounds the same way, so that, given the same nodes,
# edges, and label boxes, the placement does not depend on the platform's
# math library. (The label boxes come from the graphics device's font
# metrics, which can differ, and the overlap sums use long double precision
# where R has it.) A math library's cosine, sine, and
# arctangent may each be a unit in the last place off, and differently on
# each platform: the cosine and sine of macOS are, for three of the 36 ray
# angles.

# The 36 ray angles, as `seq(0, 2 * pi, length.out = 37)[-37]` gives them,
# with the cosine and sine of each worked out to 90 digits by
# fixtures/make-label-ray-directions.py: the correctly rounded double, and
# the rest of the exact value, rounded.
ray_reference <- data.frame(
  angle = c(
    0x0p+0,
    0x1.657184ae74487p-3,
    0x1.657184ae74487p-2,
    0x1.0c152382d7365p-1,
    0x1.657184ae74487p-1,
    0x1.becde5da115a9p-1,
    0x1.0c152382d7365p+0,
    0x1.38c35418a5bf6p+0,
    0x1.657184ae74487p+0,
    0x1.921fb54442d18p+0,
    0x1.becde5da115a9p+0,
    0x1.eb7c166fdfe3ap+0,
    0x1.0c152382d7365p+1,
    0x1.226c3bcdbe7aep+1,
    0x1.38c35418a5bf6p+1,
    0x1.4f1a6c638d03fp+1,
    0x1.657184ae74487p+1,
    0x1.7bc89cf95b8cfp+1,
    0x1.921fb54442d18p+1,
    0x1.a876cd8f2a16p+1,
    0x1.becde5da115a9p+1,
    0x1.d524fe24f89f1p+1,
    0x1.eb7c166fdfe3ap+1,
    0x1.00e9975d63941p+2,
    0x1.0c152382d7365p+2,
    0x1.1740afa84ad89p+2,
    0x1.226c3bcdbe7aep+2,
    0x1.2d97c7f3321d2p+2,
    0x1.38c35418a5bf6p+2,
    0x1.43eee03e1961ap+2,
    0x1.4f1a6c638d03fp+2,
    0x1.5a45f88900a63p+2,
    0x1.657184ae74487p+2,
    0x1.709d10d3e7eabp+2,
    0x1.7bc89cf95b8cfp+2,
    0x1.86f4291ecf2f4p+2
  ),
  cos = c(
    0x1.0000000000000p+0,
    0x1.f838b8c811c17p-1,
    0x1.e11f642522d1cp-1,
    0x1.bb67ae8584cabp-1,
    0x1.8836fa2cf5039p-1,
    0x1.491b7523c161dp-1,
    0x1.0000000000001p-1,
    0x1.5e3a8748a0bf7p-2,
    0x1.63a1a7e0b738cp-3,
    0x1.1a62633145c07p-54,
    -0x1.63a1a7e0b7388p-3,
    -0x1.5e3a8748a0bf5p-2,
    -0x1.ffffffffffffcp-2,
    -0x1.491b7523c161dp-1,
    -0x1.8836fa2cf5038p-1,
    -0x1.bb67ae8584cabp-1,
    -0x1.e11f642522d1bp-1,
    -0x1.f838b8c811c17p-1,
    -0x1.0000000000000p+0,
    -0x1.f838b8c811c18p-1,
    -0x1.e11f642522d1cp-1,
    -0x1.bb67ae8584cacp-1,
    -0x1.8836fa2cf5039p-1,
    -0x1.491b7523c161ep-1,
    -0x1.0000000000004p-1,
    -0x1.5e3a8748a0c01p-2,
    -0x1.63a1a7e0b7389p-3,
    -0x1.a79394c9e8a0ap-53,
    0x1.63a1a7e0b737cp-3,
    0x1.5e3a8748a0bebp-2,
    0x1.0000000000001p-1,
    0x1.491b7523c161cp-1,
    0x1.8836fa2cf5037p-1,
    0x1.bb67ae8584ca8p-1,
    0x1.e11f642522d19p-1,
    0x1.f838b8c811c17p-1
  ),
  cos_rest = c(
    0x0.0p+0,
    0x1.7804d1faae9efp-55,
    -0x1.561245b5a6b42p-55,
    -0x1.286b2c8ee1f70p-55,
    0x1.b3184975b3894p-55,
    -0x1.70aff9ff1e224p-56,
    -0x1.aae55de707abbp-57,
    0x1.147f7c8625fefp-62,
    0x1.c5adffc07d50ap-57,
    -0x1.f1976b7ed8fbcp-110,
    -0x1.90af6abe7a245p-59,
    0x1.1a0fd44763ffep-58,
    -0x1.aae55de707ab5p-56,
    0x1.0930a1d9bb874p-55,
    -0x1.2b4fa42f3b97ep-57,
    0x1.5d2ff2f16d77ep-55,
    -0x1.e1f58e10cc671p-57,
    0x1.b86ad66003a03p-56,
    0x1.377ce858a5d48p-107,
    0x1.1952b5a59d82bp-56,
    0x1.05b8ec7042831p-56,
    0x1.e74ccc58aced1p-56,
    -0x1.f6eed55092a54p-55,
    -0x1.b95c908e71731p-55,
    0x1.aae55de707ac2p-55,
    0x1.9ee1ccb7c8b5fp-56,
    0x1.716d9ebefffcap-59,
    -0x1.456737b06ea19p-107,
    -0x1.01c3adc4b8accp-58,
    0x1.5cafd598084b4p-56,
    -0x1.21851c5cfce9bp-55,
    -0x1.a9dcec3748125p-57,
    0x1.74c672e96d063p-55,
    0x1.b82d1ab01c185p-57,
    0x1.7d40333fda47bp-55,
    0x1.26e984438a531p-55
  ),
  sin = c(
    0x0.0p+0,
    0x1.63a1a7e0b7389p-3,
    0x1.5e3a8748a0bf5p-2,
    0x1.fffffffffffffp-2,
    0x1.491b7523c161cp-1,
    0x1.8836fa2cf5039p-1,
    0x1.bb67ae8584caap-1,
    0x1.e11f642522d1bp-1,
    0x1.f838b8c811c17p-1,
    0x1.0000000000000p+0,
    0x1.f838b8c811c17p-1,
    0x1.e11f642522d1cp-1,
    0x1.bb67ae8584cabp-1,
    0x1.8836fa2cf5039p-1,
    0x1.491b7523c161ep-1,
    0x1.fffffffffffffp-2,
    0x1.5e3a8748a0bf8p-2,
    0x1.63a1a7e0b7396p-3,
    0x1.1a62633145c07p-53,
    -0x1.63a1a7e0b737ep-3,
    -0x1.5e3a8748a0bf4p-2,
    -0x1.ffffffffffffbp-2,
    -0x1.491b7523c161cp-1,
    -0x1.8836fa2cf5038p-1,
    -0x1.bb67ae8584ca8p-1,
    -0x1.e11f642522d1ap-1,
    -0x1.f838b8c811c17p-1,
    -0x1.0000000000000p+0,
    -0x1.f838b8c811c18p-1,
    -0x1.e11f642522d1dp-1,
    -0x1.bb67ae8584caap-1,
    -0x1.8836fa2cf503ap-1,
    -0x1.491b7523c161fp-1,
    -0x1.0000000000004p-1,
    -0x1.5e3a8748a0c02p-2,
    -0x1.63a1a7e0b738bp-3
  ),
  sin_rest = c(
    0x0.0p+0,
    0x1.247b7ba7ea69fp-57,
    0x1.ca83c25da2893p-60,
    0x1.aae55de707ab8p-58,
    0x1.9704b66665b04p-55,
    0x1.204639920a65fp-57,
    -0x1.0b363f009ede0p-57,
    0x1.39a6ed151e030p-55,
    0x1.d2fcd9af4d20fp-56,
    -0x1.377ce858a5d48p-109,
    0x1.ada2cd2588df3p-55,
    -0x1.4405ffc90c2aap-55,
    0x1.f1f736a263c93p-55,
    0x1.17d0347ec36afp-56,
    0x1.17287e8cc6913p-60,
    0x1.21851c5cfce9bp-56,
    0x1.4de7bba08b1f6p-59,
    0x1.f9fa9eca08cb5p-57,
    -0x1.f1976b7ed8fbdp-109,
    -0x1.7ef9dd30986c9p-60,
    0x1.afbbba4f472ffp-58,
    -0x1.d8b01e6a60967p-56,
    -0x1.462c118c393a1p-55,
    0x1.2032d2056209fp-55,
    -0x1.886da9dd4cc6cp-55,
    0x1.c196432f3acecp-55,
    -0x1.88fbb46a7b7a7p-55,
    0x1.5e6c8563ba8f1p-106,
    0x1.54b9555eecd1cp-58,
    -0x1.b737307b4ca36p-55,
    -0x1.35dfe8277a51fp-58,
    0x1.3c14df3c78d60p-56,
    0x1.2c0045af069ccp-56,
    -0x1.f1aa0eba5ef0bp-58,
    0x1.7976d335cfea4p-56,
    -0x1.5196ab62bd928p-59
  )
)

test_that("the ray directions are the correctly rounded cosines and sines", {
  rays <- label_ray_directions(36L)
  expect_identical(rays$angle, ray_reference$angle)
  expect_identical(rays$angle, seq(0, 2 * pi, length.out = 37)[-37])
  expect_identical(rays$x, ray_reference$cos)
  expect_identical(rays$y, ray_reference$sin)
  # each double is the exact value correctly rounded: the rest of the exact
  # value is within half a unit in the last place of it, so adding the rest
  # back rounds to the same double
  expect_identical(
    ray_reference$cos + ray_reference$cos_rest,
    ray_reference$cos
  )
  expect_identical(
    ray_reference$sin + ray_reference$sin_rest,
    ray_reference$sin
  )
})

test_that("rays other than the default 36 take the math library's directions", {
  for (n in c(1L, 8L, 24L, 37L)) {
    rays <- label_ray_directions(n)
    angle <- seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]
    expect_identical(rays$angle, angle)
    expect_identical(rays$x, cos(angle))
    expect_identical(rays$y, sin(angle))
  }
})

test_that("the pseudo-angle orders directions as their angles do", {
  # east, north, west and south, and the zero vector, which atan2() puts at 0
  expect_identical(
    label_pseudo_angle(c(0, 1, 0, -1, 0, -0), c(1, 0, -1, 0, 0, -1)),
    c(0, 1, 2, -1, 0, 2)
  )
  # the half-way directions
  expect_identical(
    label_pseudo_angle(c(1, 1, -1, -1), c(1, -1, -1, 1)),
    c(0.5, 1.5, -1.5, -0.5)
  )
  withr::with_seed(3, {
    dx <- stats::rnorm(5000) * 10^stats::runif(5000, -3, 3)
    dy <- stats::rnorm(5000) * 10^stats::runif(5000, -3, 3)
  })
  dx[1:200] <- 0
  dy[201:400] <- 0
  p <- label_pseudo_angle(dy, dx)
  a <- atan2(dy, dx)
  expect_true(all(p > -2 & p <= 2))
  expect_identical(sign(p), sign(a))
  # increasing in the angle, wherever two angles are told apart by more than
  # rounding
  o <- order(a)
  far <- diff(a[o]) > 1e-12
  expect_true(all(diff(p[o])[far] > 0))
  # and it never moves faster than the angle, so a slack in it covers at
  # least as much angle
  expect_true(all(diff(p[o])[far] <= diff(a[o])[far] + 1e-14))
})

test_that("grid candidates are named after the sector they lie in", {
  withr::with_seed(4, {
    dx <- stats::rnorm(4000, 0, 20)
    dy <- stats::rnorm(4000, 0, 20)
  })
  cand <- grid_label_candidates(dx + 50, dy + 40, 50, 40, 10, 4, 1)
  angle <- atan2(dy, dx)
  compass <- c("e", "ne", "n", "nw", "w", "sw", "s", "se")
  expected <- compass[round(angle / (pi / 4)) %% 8 + 1]
  # away from the sector boundaries, where atan2() can be told apart from
  # them
  clear <- abs(angle / (pi / 4) - round(angle / (pi / 4))) < 0.5 - 1e-9
  expect_identical(cand$anchor[clear], expected[clear])
  # every direction lies in exactly one sector
  expect_identical(
    grid_label_candidates(
      c(60, 50, 40, 50),
      c(40, 50, 40, 30),
      50,
      40,
      10,
      4,
      1
    )$anchor,
    c("e", "n", "w", "s")
  )
})
