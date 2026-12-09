package scala.tools.nsc
package classpath

import java.io.Closeable
import java.net.{URL, URLClassLoader}
import java.nio.file.{Files, Path}
import java.nio.file.attribute.FileTime

import org.junit.Assert._
import org.junit.Test

class FileBasedCacheTest {
  private final class Value extends Closeable {
    @volatile var closed = 0
    def close(): Unit = closed += 1
  }

  // Longer than the default of scalac.filebasedcache.defer.close.ms
  private val pastDeferredClose = 2500L

  private def withFile[A](body: Path => A): A = {
    val f = Files.createTempFile("FileBasedCacheTest", ".jar")
    try body(f) finally Files.deleteIfExists(f)
  }
  private def touch(f: Path): Unit =
    Files.setLastModifiedTime(f, FileTime.fromMillis(Files.getLastModifiedTime(f).toMillis + 5000))

  @Test def sharedWhileReferencedThenClosedAndEvicted(): Unit = withFile { f =>
    val cache = new FileBasedCache[Unit, Value]
    val (compiler1, compiler2) = (new CloseableRegistry, new CloseableRegistry)
    def get(r: CloseableRegistry) = cache.getOrCreate((), f :: Nil, () => new Value, r, checkStamps = true)

    val v = get(compiler1)
    assertSame(v, get(compiler2))
    compiler1.close()
    compiler1.close()
    Thread.sleep(pastDeferredClose)
    assertEquals("still referenced by compiler2", 0, v.closed)

    compiler2.close()
    assertEquals("close is deferred", 0, v.closed)
    val compiler3 = new CloseableRegistry
    assertSame("reused within the deferral", v, get(compiler3))
    Thread.sleep(pastDeferredClose)
    assertEquals("the deferred close was cancelled", 0, v.closed)

    compiler3.close()
    Thread.sleep(pastDeferredClose)
    assertEquals(1, v.closed)
    assertNotSame("evicted", v, get(new CloseableRegistry))
  }

  @Test def staleValueIsClosedByItsLastUserAndDoesNotEvictItsReplacement(): Unit = withFile { f =>
    val cache = new FileBasedCache[Unit, Value]
    val (compiler1, compiler2) = (new CloseableRegistry, new CloseableRegistry)
    def get(r: CloseableRegistry) = cache.getOrCreate((), f :: Nil, () => new Value, r, checkStamps = true)

    val stale = get(compiler1)
    touch(f)
    val fresh = get(compiler2)
    assertNotSame(stale, fresh)
    assertEquals("still referenced by compiler1", 0, stale.closed)

    compiler1.close()
    assertEquals("a stale value cannot be reused, so its close is not deferred", 1, stale.closed)
    Thread.sleep(pastDeferredClose)
    assertEquals(1, stale.closed)
    assertEquals(0, fresh.closed)
    assertSame(fresh, get(new CloseableRegistry))
  }

  @Test def clearClosesUnreferencedValues(): Unit = withFile { f =>
    val cache = new FileBasedCache[String, Value]
    val (compiler1, compiler2) = (new CloseableRegistry, new CloseableRegistry)
    val unreferenced = cache.getOrCreate("a", f :: Nil, () => new Value, compiler1, checkStamps = true)
    val referenced   = cache.getOrCreate("b", f :: Nil, () => new Value, compiler2, checkStamps = true)
    compiler1.close()
    cache.clear()
    assertEquals(1, unreferenced.closed)
    assertEquals(0, referenced.closed)
    compiler2.close()
    assertEquals(1, referenced.closed)
  }

  @Test def aCompilerThatDoesNotCheckStampsSharesTheValueOfOneThatDoes(): Unit = withFile { f =>
    val cache = new FileBasedCache[Unit, Value]
    val registry = new CloseableRegistry
    def get(checkStamps: Boolean) = cache.getOrCreate((), f :: Nil, () => new Value, registry, checkStamps)
    try {
      val v = get(checkStamps = true)
      assertSame(v, get(checkStamps = false))
      assertSame(v, get(checkStamps = true))
      assertEquals(0, v.closed)
    } finally registry.close()
  }

  @Test def aClassPathThatIsNotOfFilesIsNotCached(): Unit = {
    val cache = new FileBasedCache[Unit, Value]
    // As `VirtualDirectoryClassPath.asURLs` has it.
    val virtual = new URL("file://_VIRTUAL_/out")
    for (checkStamps <- List(true, false))
      assertTrue(cache.checkCacheability(virtual :: Nil, checkStamps, disableCache = false).isLeft)
  }

  @Test def theThreadThatClosesInheritsNoClassLoaderAndEndsWhenIdle(): Unit = withFile { f =>
    def closer = { import scala.jdk.CollectionConverters._; Thread.getAllStackTraces.keySet.asScala.find(_.getName == "scalac-filebasedcache-close") }
    val cache = new FileBasedCache[Unit, Value]
    val registry = new CloseableRegistry
    val value = cache.getOrCreate((), f :: Nil, () => new Value, registry, checkStamps = true)
    val thread = Thread.currentThread
    val saved = thread.getContextClassLoader
    thread.setContextClassLoader(new URLClassLoader(Array(), saved))
    try registry.close() finally thread.setContextClassLoader(saved)
    assertEquals(Some(null), closer.map(_.getContextClassLoader))
    Thread.sleep(pastDeferredClose)
    assertEquals(1, value.closed)
    Thread.sleep(pastDeferredClose)
    assertEquals(None, closer)
  }
}
