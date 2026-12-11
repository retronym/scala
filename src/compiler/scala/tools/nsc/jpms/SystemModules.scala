/*
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */

package scala.tools.nsc.jpms

import java.lang.module.{InvalidModuleDescriptorException, ModuleDescriptor, ModuleFinder}
import java.net.URI
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, FileSystem, FileSystems, Path, Paths}

import scala.jdk.CollectionConverters._
import scala.reflect.io.PlainNioFile
import scala.tools.nsc.{CacheManager, CloseableRegistry, DiskFile}
import scala.tools.nsc.classpath.CacheKey
import scala.tools.nsc.io.AbstractFile
import scala.util.Using

/** The system modules when they are not those of the running JDK: for `-release` and `-system`. */
private[nsc] object SystemModules {
  /** The modules of the JDK at `javaHome`, as `-system` names it, read from its `jrt:` file system. */
  def ofJdk(javaHome: String, registry: CloseableRegistry): ModuleFinder =
    registry.acquire[Leased](CacheManager.SystemModules, CacheKey(("system", javaHome)), new DiskFile(Paths.get(javaHome, "lib", "modules")) :: Nil)(new Leased(readJdk(javaHome))).finder

  private def readJdk(javaHome: String): ModuleFinder = {
    val fs = FileSystems.newFileSystem(URI.create("jrt:/"), Map("java.home" -> javaHome).asJava)
    try {
      val modules = Using.resource(Files.list(fs.getPath("/modules")))(_.iterator.asScala.toList).flatMap { dir =>
        val moduleInfo = dir.resolve("module-info.class")
        if (Files.isRegularFile(moduleInfo)) Using.resource(Files.newInputStream(moduleInfo))(in => List(ModuleDescriptor.read(in)))
        else Nil
      }
      FixedModuleFinder.newModuleFinder(modules.asJava)
    } finally fs.close()
  }

  // The descriptors of the modules of a JDK or of a release. Reading them walks an image or `ct.sym`, so they are
  // leased from the cache manager. They are data: the file system they were read from is closed by then.
  private final class Leased(val finder: ModuleFinder) extends AutoCloseable { def close(): Unit = () }

  /** The modules of Java SE `release` (9 or later), as the running JDK's `ct.sym` describes them (JEP 247).
   *
   *  `ct.sym` has a directory per set of releases that share a version of a file, named by the releases' codes
   *  (`9`, `A` for 10, `B` for 11, ...). Below that is a directory per module, holding its `module-info.sig` and
   *  its packages' `.sig` files. A module's packages for a release may be spread over several of these.
   */
  def ofRelease(release: Int, registry: CloseableRegistry): ModuleFinder = {
    val ctSym = Paths.get(System.getProperty("java.home"), "lib", "ct.sym")
    registry.acquire[Leased](CacheManager.SystemModules, CacheKey(("release", release)), new DiskFile(ctSym) :: Nil)(new Leased(readRelease(ctSym, release))).finder
  }

  private def readRelease(ctSym: Path, release: Int): ModuleFinder = {
    val fs = FileSystems.newFileSystem(ctSym, null: ClassLoader)
    try readRelease(fs, release) finally fs.close()
  }

  private def readRelease(fs: FileSystem, release: Int): ModuleFinder = {
    val code = if (release < 10) release.toString else ('A' + (release - 10)).toChar.toString
    val roots = Files.list(fs.getRootDirectories.iterator.next).iterator.asScala.toList.filter { root =>
      val name = root.getFileName.toString.stripSuffix("/")
      !name.contains("-") && name.contains(code)
    }
    val moduleDirs: Map[String, List[Path]] =
      roots.flatMap(root => Files.list(root).iterator.asScala.filter(Files.isDirectory(_)).toList)
        .groupBy(_.getFileName.toString.stripSuffix("/"))
    val modules = moduleDirs.toList.flatMap { case (_, dirs) =>
      dirs.map(_.resolve("module-info.sig")).find(Files.isRegularFile(_)).map { moduleInfo =>
        val packages = dirs.flatMap { dir =>
          Files.walk(dir).iterator.asScala.filter(p => Files.isRegularFile(p) && p.getFileName.toString.endsWith(".sig") && p.getParent != dir)
            .map(p => dir.relativize(p.getParent).toString.stripSuffix("/").replace('/', '.'))
        }.toSet
        val bytes = Files.readAllBytes(moduleInfo)
        def read(bytes: Array[Byte]) = ModuleDescriptor.read(ByteBuffer.wrap(bytes), () => (packages ++ packagesNamedIn(bytes)).asJava)
        // JDK 21's `ct.sym` names the main class of jdk.httpserver, for Java SE 18 to 20, through a constant that is not a class.
        try read(bytes) catch { case _: InvalidModuleDescriptorException => read(withoutMainClass(bytes)) }
      }
    }
    val names = modules.map(_.name).toSet
    FixedModuleFinder.newModuleFinder(modules.map(forCompilation(_, names)).asJava)
  }

  /** `ct.sym` leaves out JDK-internal modules, such as `jdk.internal.jvmstat`, which some of its modules require, and
   *  the packages of service types and providers outside the API. Neither matters for compiling against the release,
   *  but resolution rejects them. So drop dependences on missing modules, and the `uses` and `provides`, which only
   *  matter for service binding at run time.
   */
  private def forCompilation(d: ModuleDescriptor, observable: Set[String]): ModuleDescriptor = {
    val b = ModuleDescriptor.newModule(d.name, d.modifiers)
    d.requires.asScala.filter(r => observable(r.name)).foreach(b.requires)
    d.exports.asScala.foreach(b.exports)
    d.opens.asScala.foreach(b.opens)
    b.packages(d.packages)
    d.rawVersion.ifPresent(v => b.version(v))
    d.mainClass.ifPresent(c => b.mainClass(c))
    b.build()
  }

  // Renames the `ModuleMainClass` attribute, so that it is skipped as an unknown one.
  private def withoutMainClass(moduleInfo: Array[Byte]): Array[Byte] = {
    val name = "ModuleMainClass".getBytes(StandardCharsets.UTF_8)
    val result = moduleInfo.clone()
    val at = result.indexOfSlice(name)
    if (at >= 0) result(at + name.length - 1) = '_'
    result
  }

  /** The packages a `module-info` class file names. `ct.sym` only has `.sig` files for API packages, but a module's
   *  qualified exports, opens and service providers may be in others, and the descriptor is only valid if its
   *  packages include them.
   */
  private def packagesNamedIn(moduleInfo: Array[Byte]): Set[String] = {
    import scala.tools.asm.{ClassReader, ClassVisitor, ModuleVisitor, Opcodes}
    val result = Set.newBuilder[String]
    def pkg(internalName: String) = internalName.replace('/', '.')
    def pkgOfClass(internalName: String) = internalName.lastIndexOf('/') match { case -1 => "" case i => pkg(internalName.substring(0, i)) }
    new ClassReader(moduleInfo).accept(new ClassVisitor(Opcodes.ASM9) {
      override def visitModule(name: String, access: Int, version: String): ModuleVisitor = new ModuleVisitor(Opcodes.ASM9) {
        override def visitPackage(packaze: String): Unit = result += pkg(packaze)
        override def visitExport(packaze: String, access: Int, modules: String*): Unit = result += pkg(packaze)
        override def visitOpen(packaze: String, access: Int, modules: String*): Unit = result += pkg(packaze)
        override def visitProvide(service: String, providers: String*): Unit = providers.foreach(p => result += pkgOfClass(p))
      }
    }, 0)
    result.result()
  }

  /** The module of a class in the system image or `ct.sym`, from its path: `/modules/<module>/...` in a `jrt:`
   *  file system, `/<release codes>/<module>/...` in `ct.sym`.
   */
  def moduleOf(file: AbstractFile): String = file match {
    case f: PlainNioFile if f.nioPath.getNameCount > 2 => f.nioPath.getName(1).toString.stripSuffix("/")
    case _                                             => ""
  }
}
