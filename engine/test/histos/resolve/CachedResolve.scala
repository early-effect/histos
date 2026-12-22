package histos.resolve

import zio.ULayer

/** Resolve from the host Coursier cache. A missing coordinate fails. Nothing is downloaded. */
object CachedResolve:
  val layer: ULayer[Resolve] =
    Resolve.offline(coursier.cache.CacheDefaults.location.toPath)
