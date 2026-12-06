package histos.resolve

import histos.suite.HistosSpec

import coursier.cache.CachePolicy

import zio.test.*

object RecheckSpec extends HistosSpec:
  def spec = suite("toolchain pack resolve")(
    test("a changing snapshot is checked again") {
      val cache = CoursierResolve.files("/tmp/histos-recheck", CoursierResolve.CacheUse.Recheck)
      assertTrue(
        cache.ttl.isEmpty,
        cache.cachePolicies == Seq(CachePolicy.UpdateChanging),
      )
    },
    test("a retained resolve keeps a cached snapshot") {
      val cache = CoursierResolve.files("/tmp/histos-recheck", CoursierResolve.CacheUse.Locked)
      assertTrue(
        cache.cachePolicies == Seq(CachePolicy.LocalOnly, CachePolicy.FetchMissing)
      )
    },
    test("a snapshot solve rechecks and a release keeps the mode") {
      assertTrue(
        CoursierResolve.solveUse(CacheMode.Retain, List("0.16.0-SNAPSHOT")) == CoursierResolve.CacheUse.Recheck,
        CoursierResolve.solveUse(CacheMode.Revalidate, List("1.0.0", "0.16.0-SNAPSHOT")) ==
          CoursierResolve.CacheUse.Recheck,
        CoursierResolve.solveUse(CacheMode.Offline, List("0.16.0-SNAPSHOT")) == CoursierResolve.CacheUse.Offline,
        CoursierResolve.solveUse(CacheMode.Retain, List("1.2.3")) == CoursierResolve.CacheUse.Locked,
        CoursierResolve.solveUse(CacheMode.Revalidate, List("1.2.3")) == CoursierResolve.CacheUse.Solve,
        CoursierResolve.solveUse(CacheMode.Recheck, Nil) == CoursierResolve.CacheUse.Recheck,
      )
    },
  )
