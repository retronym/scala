package scala.tools.nsc

import java.io.{Closeable, IOException}
import java.net.URLClassLoader
import java.nio.file.{Files, Path}
import java.nio.file.attribute.FileTime
import java.util.concurrent.CountDownLatch

import scala.collection.mutable.ListBuffer

import org.junit.Assert._
import org.junit.Test

class DefaultCacheManagerTest {
  private final class Value extends Closeable {
    @volatile var closed = 0
    def close(): Unit = closed += 1
  }

  private val deferCloseMillis = 200L
  private val pastDeferredClose = 1000L
  private val Kind = "test"

  private def withFile[A](body: Path => A): A = {
    val f = Files.createTempFile("DefaultCacheManagerTest", ".jar")
    try body(f) finally Files.deleteIfExists(f)
  }
  private def touch(f: Path): Unit =
    Files.setLastModifiedTime(f, FileTime.fromMillis(Files.getLastModifiedTime(f).toMillis + 5000))

  private implicit class Ops(manager: DefaultCacheManager) {
    def get(f: Path, key: String = "") = manager.acquire[Value](Kind, key, new DiskFile(f) :: Nil, () => new Value)
  }

  @Test def sharedWhileLeasedThenClosedAndEvicted(): Unit = withFile { f =>
    val manager = new DefaultCacheManager(deferCloseMillis)
    val lease1 = manager.get(f)
    val lease2 = manager.get(f)
    val v = lease1.value
    assertSame(v, lease2.value)
    lease1.close()
    lease1.close()
    Thread.sleep(pastDeferredClose)
    assertEquals("still leased", 0, v.closed)

    lease2.close()
    assertEquals("close is deferred", 0, v.closed)
    val lease3 = manager.get(f)
    assertSame("reused within the deferral", v, lease3.value)
    Thread.sleep(pastDeferredClose)
    assertEquals("the deferred close was cancelled", 0, v.closed)

    lease3.close()
    Thread.sleep(pastDeferredClose)
    assertEquals(1, v.closed)
    assertEquals(0, manager.size)
    assertNotSame("evicted", v, manager.get(f).value)
  }

  @Test def staleValueIsClosedByItsLastUserAndDoesNotEvictItsReplacement(): Unit = withFile { f =>
    val manager = new DefaultCacheManager(deferCloseMillis)
    val staleLease = manager.get(f)
    val stale = staleLease.value
    touch(f)
    val fresh = manager.get(f).value
    assertNotSame(stale, fresh)
    assertEquals("still leased", 0, stale.closed)

    staleLease.close()
    assertEquals("a stale value cannot be reused, so its close is not deferred", 1, stale.closed)
    assertEquals(0, fresh.closed)
    assertSame(fresh, manager.get(f).value)
  }

  @Test def kindAndKeyDistinguishValuesForTheSameFile(): Unit = withFile { f =>
    val manager = new DefaultCacheManager(deferCloseMillis)
    val release17 = manager.get(f, "17").value
    assertNotSame(release17, manager.get(f, "21").value)
    assertSame(release17, manager.get(f, "17").value)
    assertNotSame(release17, manager.acquire[Value]("other", "17", new DiskFile(f) :: Nil, () => new Value).value)
  }

  @Test def keptUntilTheToolReleasesIt(): Unit = withFile { f =>
    val manager = new DefaultCacheManager(deferCloseMillis = -1)
    val lease = manager.get(f)
    val v = lease.value
    lease.close()
    Thread.sleep(pastDeferredClose)
    assertEquals(0, v.closed)
    assertSame(v, manager.get(f).value) // leased again, and so survives releaseUnused
    manager.releaseUnused()
    assertEquals(0, v.closed)
  }

  @Test def releaseUnusedSparesLeasedValues(): Unit = withFile { f =>
    val manager = new DefaultCacheManager(deferCloseMillis = -1)
    val leased = manager.get(f, "leased")
    val unusedLease = manager.get(f, "unused")
    unusedLease.close()
    manager.releaseUnused()
    assertEquals(1, unusedLease.value.closed)
    assertEquals(0, leased.value.closed)
    assertSame(leased.value, manager.get(f, "leased").value)
  }

  @Test def invalidateClosesUnusedValuesAndStopsSharingLeasedOnes(): Unit = withFile { f =>
    withFile { other =>
      val manager = new DefaultCacheManager(deferCloseMillis = -1, checkStamps = false)
      val leased = manager.get(f, "leased")
      val unusedLease = manager.get(f, "unused")
      unusedLease.close()
      val unrelated = manager.get(other)

      manager.invalidate(f)
      assertEquals(1, unusedLease.value.closed)
      assertEquals("closing it is left to its last user", 0, leased.value.closed)
      assertNotSame(leased.value, manager.get(f, "leased").value)
      assertSame(unrelated.value, manager.get(other).value)
      leased.close()
      assertEquals(1, leased.value.closed)
    }
  }

  @Test def withoutStampsAChangedFileIsNotNoticed(): Unit = withFile { f =>
    val manager = new DefaultCacheManager(deferCloseMillis, checkStamps = false)
    val v = manager.get(f).value
    touch(f)
    assertSame(v, manager.get(f).value)
  }

  @Test def theThreadThatClosesInheritsNoClassLoaderAndEndsWhenIdle(): Unit = withFile { f =>
    def closers = { import scala.jdk.CollectionConverters._; Thread.getAllStackTraces.keySet.asScala.filter(_.getName == "scalac-cache-close").toList }
    val manager = new DefaultCacheManager(deferCloseMillis)
    val lease = manager.get(f)
    val value = lease.value
    val thread = Thread.currentThread
    val saved = thread.getContextClassLoader
    thread.setContextClassLoader(new URLClassLoader(Array(), saved))
    try lease.close() finally thread.setContextClassLoader(saved)
    assertTrue(closers.nonEmpty)
    assertEquals(Nil, closers.filter(_.getContextClassLoader != null))
    Thread.sleep(pastDeferredClose)
    assertEquals(1, value.closed)
    // A manager that has nothing left to close keeps no thread, so it does not hold a JVM or a class loader.
    val deadline = System.nanoTime + 15000L * 1000 * 1000
    while (closers.nonEmpty && System.nanoTime < deadline) Thread.sleep(200)
    assertEquals(Nil, closers)
  }

  @Test def failedCreationIsNotCached(): Unit = withFile { f =>
    val manager = new DefaultCacheManager(deferCloseMillis)
    def failing() = manager.acquire[Value](Kind, "", new DiskFile(f) :: Nil, () => throw new IOException("unreadable"))
    try { failing(); fail() } catch { case _: IOException => }
    assertEquals(0, manager.size)
    assertEquals(0, manager.get(f).value.closed)
  }

  @Test def valuesForDifferentFilesAreCreatedConcurrently(): Unit = withFile { f =>
    withFile { other =>
      val manager = new DefaultCacheManager(deferCloseMillis)
      val bothCreating = new CountDownLatch(2)
      def slow(file: Path) = new Thread(() =>
        manager.acquire[Value](Kind, "", new DiskFile(file) :: Nil, () => {
          bothCreating.countDown()
          assertTrue("the other value is created at the same time", bothCreating.await(10, java.util.concurrent.TimeUnit.SECONDS))
          new Value
        }))
      val threads = List(slow(f), slow(other))
      threads.foreach(_.start())
      threads.foreach(_.join())
      assertEquals(2, manager.size)
    }
  }

  @Test def globalLeasesItsClasspathFromItsManager(): Unit = {
    val acquired = ListBuffer.empty[String]
    val manager = new DefaultCacheManager(deferCloseMillis = -1) {
      override def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[InputFile], create: () => V): CacheManager.Lease[V] = {
        acquired += kind
        super.acquire(kind, key, inputs, create)
      }
    }
    val settings = new Settings
    settings.usejavacp.value = true
    def compiler() = new Global(settings) { override def cacheManager: CacheManager = manager }

    val global1 = compiler()
    global1.classPath
    assertTrue(acquired.toString, acquired.contains(CacheManager.ClasspathJar))
    val shared = manager.size
    assertTrue(shared > 0)

    val global2 = compiler()
    global2.classPath
    assertEquals("the second compiler reuses what the first one leased", shared, manager.size)
    global1.close()
    manager.releaseUnused()
    assertEquals("still leased by the second compiler", shared, manager.size)
    global2.close()
    manager.releaseUnused()
    assertEquals(0, manager.size)
  }
}
