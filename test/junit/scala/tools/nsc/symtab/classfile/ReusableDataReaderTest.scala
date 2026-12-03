package scala.tools.nsc.symtab.classfile

import org.junit.Assert._
import org.junit.Test

import scala.reflect.io.VirtualFile

class ReusableDataReaderTest {
  private def fileOfUnknownSize(length: Int): VirtualFile = {
    val file = new VirtualFile("Big.class") { override def sizeOption: Option[Int] = None }
    val out = file.output
    try out.write(Array.tabulate[Byte](length)(_.toByte)) finally out.close()
    file
  }

  @Test(timeout = 20000)
  def readsAFileOfUnknownSizeThatOutgrowsTheBuffer(): Unit =
    for (length <- List(100, 32768, 32769, 100000)) {
      val reader = new ReusableDataReader().reset(fileOfUnknownSize(length))
      val bytes = reader.nextBytes(length)
      assertEquals(length, bytes.length)
      assertEquals((length - 1).toByte, bytes(length - 1))
    }
}
