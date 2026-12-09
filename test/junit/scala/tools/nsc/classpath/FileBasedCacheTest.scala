package scala.tools.nsc
package classpath

import java.io.Closeable
import java.net.{URL, URLClassLoader}
import java.nio.file.{Files, Path}
import java.nio.file.attribute.FileTime
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger

import org.junit.Assert._
import org.junit.Test

import scala.jdk.CollectionConverters._

class FileBasedCacheTest {
  private final class Value extends Closeable {
    val closes = new AtomicInteger
    def closed: Int = closes.get
    def close(): Unit = closes.incrementAndGet()
  }

  private val deferCloseMs = 100
  private val pastDeferredClose = 5L * deferCloseMs

  private def withFile[A](body: Path => A): A = {
    val f = Files.createTempFile("FileBasedCacheTest", ".jar")
    try body(f) finally Files.deleteIfExists(f)
  }
  private def touch(f: Path): Unit =
    Files.setLastModifiedTime(f, FileTime.fromMillis(Files.getLastModifiedTime(f).toMillis + 5000))

  @Test def sharedWhileReferencedThenClosedAndEvicted(): Unit = withFile { f =>
    val cache = new FileBasedCache[Unit, Value](deferCloseMs)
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

  @Test def withoutDeferralAnUnreferencedValueIsClosedAndEvictedAtOnce(): Unit = withFile { f =>
    val cache = new FileBasedCache[Unit, Value](0)
    def get(r: CloseableRegistry) = cache.getOrCreate((), f :: Nil, () => new Value, r, checkStamps = true)
    val (compiler1, compiler2) = (new CloseableRegistry, new CloseableRegistry)

    val v = get(compiler1)
    assertSame(v, get(compiler2))
    compiler1.close()
    assertEquals("still referenced by compiler2", 0, v.closed)
    compiler2.close()
    assertEquals(1, v.closed)

    val compiler3 = new CloseableRegistry
    val next = get(compiler3)
    assertNotSame("a closed value is not handed out", v, next)
    compiler3.close()
    assertEquals(1, v.closed)
    assertEquals(1, next.closed)
  }

  @Test def staleValueIsClosedByItsLastUserAndDoesNotEvictItsReplacement(): Unit = withFile { f =>
    val cache = new FileBasedCache[Unit, Value](deferCloseMs)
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

  @Test def anUnreferencedStaleValueIsClosedWhenItIsReplaced(): Unit = withFile { f =>
    val cache = new FileBasedCache[Unit, Value](deferCloseMs)
    def get(r: CloseableRegistry) = cache.getOrCreate((), f :: Nil, () => new Value, r, checkStamps = true)
    val compiler1 = new CloseableRegistry
    val stale = get(compiler1)
    compiler1.close()
    touch(f)
    val fresh = get(new CloseableRegistry)
    assertNotSame(stale, fresh)
    assertEquals(1, stale.closed)
    Thread.sleep(pastDeferredClose)
    assertEquals("the deferred close finds it already closed", 1, stale.closed)
    assertEquals(0, fresh.closed)
  }

  @Test def clearClosesUnreferencedValues(): Unit = withFile { f =>
    val cache = new FileBasedCache[String, Value](deferCloseMs)
    val (compiler1, compiler2) = (new CloseableRegistry, new CloseableRegistry)
    val unreferenced = cache.getOrCreate("a", f :: Nil, () => new Value, compiler1, checkStamps = true)
    val referenced   = cache.getOrCreate("b", f :: Nil, () => new Value, compiler2, checkStamps = true)
    compiler1.close()
    cache.clear()
    assertEquals(1, unreferenced.closed)
    assertEquals(0, referenced.closed)
    compiler2.close()
    assertEquals(1, referenced.closed)
    Thread.sleep(pastDeferredClose)
    assertEquals(1, unreferenced.closed)
  }

  @Test def sharedByCompilersOnSeveralThreads(): Unit = withFile { f =>
    val cache = new FileBasedCache[Unit, Value](0)
    val created = new ConcurrentLinkedQueue[Value]
    val failures = new ConcurrentLinkedQueue[Throwable]
    val threads = List.fill(8)(new Thread(() =>
      try for (_ <- 1 to 500) {
        val compiler = new CloseableRegistry
        val v = cache.getOrCreate((), f :: Nil, () => { val v = new Value; created.add(v); v }, compiler, checkStamps = true)
        if (v.closed != 0) throw new AssertionError("a closed value was handed out")
        compiler.close()
      } catch { case t: Throwable => failures.add(t) }))
    threads.foreach(_.start())
    threads.foreach(_.join())
    assertEquals(Nil, failures.asScala.toList)
    assertEquals("each value is closed once", Set(1), created.asScala.map(_.closed).toSet)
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
    def closer = Thread.getAllStackTraces.keySet.asScala.find(_.getName == "scalac-filebasedcache-close")
    val cache = new FileBasedCache[Unit, Value](deferCloseMs)
    val registry = new CloseableRegistry
    val value = cache.getOrCreate((), f :: Nil, () => new Value, registry, checkStamps = true)
    val thread = Thread.currentThread
    val saved = thread.getContextClassLoader
    thread.setContextClassLoader(new URLClassLoader(Array(), saved))
    try registry.close() finally thread.setContextClassLoader(saved)
    assertEquals(Some(null), closer.map(_.getContextClassLoader))
    Thread.sleep(pastDeferredClose)
    assertEquals(1, value.closed)
    // The thread is shared by every cache in the JVM, and stays for a time that the default deferral sets.
    val deadline = System.nanoTime + 20L * 1000 * 1000 * 1000
    while (closer.nonEmpty && System.nanoTime < deadline) Thread.sleep(100)
    assertEquals(None, closer)
  }
}
