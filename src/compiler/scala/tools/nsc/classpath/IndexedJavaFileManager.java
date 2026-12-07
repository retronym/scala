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

package scala.tools.nsc.classpath;

import java.io.*;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import javax.lang.model.element.Modifier;
import javax.lang.model.element.NestingKind;
import javax.tools.*;
import javax.tools.JavaFileObject.Kind;

/** javac's file manager, with the class path served from JAR indexes.
 *
 *  Everything but listing and reading the class path is forwarded. A JAR on the class path is not opened until one
 *  of its files is read, and then only at the offset its index recorded.
 */
public final class IndexedJavaFileManager extends ForwardingJavaFileManager<StandardJavaFileManager> {
  private final List<Object> classPath = new ArrayList<>(); // JarIndex or Path (a directory, or a JAR without an index)
  private final List<Path> unindexed = new ArrayList<>();

  public IndexedJavaFileManager(StandardJavaFileManager delegate, List<Path> entries, Path cacheDir, Map<Path, JarIndex> shared) throws IOException {
    super(delegate);
    for (Path entry : entries) {
      JarIndex index = null;
      if (Files.isRegularFile(entry)) {
        index = shared == null ? null : shared.get(entry);
        if (index == null) {
          index = JarIndex.open(entry, cacheDir, false);
          if (index != null && (index.flags & JarIndex.MULTI_RELEASE) != 0) index = null;
          if (index != null && shared != null) shared.put(entry, index);
        }
      }
      if (index != null) classPath.add(index);
      else if (Files.isDirectory(entry)) classPath.add(entry);
      else unindexed.add(entry);
    }
    // What the index does not cover is left to javac, after the indexed entries.
    delegate.setLocationFromPaths(StandardLocation.CLASS_PATH, unindexed);
  }

  @Override public Iterable<JavaFileObject> list(Location location, String packageName, Set<Kind> kinds, boolean recurse) throws IOException {
    if (location != StandardLocation.CLASS_PATH) return super.list(location, packageName, kinds, recurse);
    List<JavaFileObject> result = new ArrayList<>();
    for (Object entry : classPath) {
      if (entry instanceof JarIndex index) {
        int pkg = index.packageIndex(packageName);
        if (pkg >= 0) list(index, pkg, kinds, recurse, result);
      } else list((Path) entry, packageName, kinds, recurse, result);
    }
    if (!unindexed.isEmpty()) super.list(location, packageName, kinds, recurse).forEach(result::add);
    return result;
  }

  private void list(JarIndex index, int pkg, Set<Kind> kinds, boolean recurse, List<JavaFileObject> result) {
    int first = index.firstEntry(pkg), n = index.entryCount(pkg);
    String pkgName = index.packageName(pkg);
    for (int e = first; e < first + n; e++) {
      Kind kind = kindOf(index.kind(e));
      if (kinds.contains(kind)) result.add(new Entry(index, e, pkgName, index.entryName(e), kind));
    }
    if (recurse) for (int sub : index.subpackages(pkg)) list(index, sub, kinds, true, result);
  }

  private void list(Path dir, String packageName, Set<Kind> kinds, boolean recurse, List<JavaFileObject> result) throws IOException {
    Path p = packageName.isEmpty() ? dir : dir.resolve(packageName.replace('.', '/'));
    if (!Files.isDirectory(p)) return;
    try (DirectoryStream<Path> stream = Files.newDirectoryStream(p)) {
      for (Path f : stream) {
        String name = f.getFileName().toString();
        if (Files.isDirectory(f)) {
          if (recurse) list(dir, packageName.isEmpty() ? name : packageName + "." + name, kinds, true, result);
        } else {
          Kind kind = name.endsWith(".class") ? Kind.CLASS : name.endsWith(".java") ? Kind.SOURCE : name.endsWith(".html") ? Kind.HTML : Kind.OTHER;
          if (kinds.contains(kind)) result.add(new Entry(f, packageName, name, kind));
        }
      }
    }
  }

  private static Kind kindOf(byte k) {
    return switch (k) {
      case JarIndex.OTHER, JarIndex.TASTY_FILE -> Kind.OTHER;
      case JarIndex.JAVA_SOURCE -> Kind.SOURCE;
      default -> Kind.CLASS;
    };
  }

  @Override public String inferBinaryName(Location location, JavaFileObject file) {
    if (file instanceof Entry e) return e.binaryName();
    return super.inferBinaryName(location, file);
  }

  @Override public boolean isSameFile(FileObject a, FileObject b) {
    if (a instanceof Entry || b instanceof Entry) return a.equals(b);
    return super.isSameFile(a, b);
  }

  @Override public boolean hasLocation(Location location) {
    return location == StandardLocation.CLASS_PATH || super.hasLocation(location);
  }

  @Override public boolean contains(Location location, FileObject file) throws IOException {
    if (file instanceof Entry) return location == StandardLocation.CLASS_PATH;
    return super.contains(location, file);
  }

  @Override public JavaFileObject getJavaFileForInput(Location location, String className, Kind kind) throws IOException {
    if (location != StandardLocation.CLASS_PATH) return super.getJavaFileForInput(location, className, kind);
    int dot = className.lastIndexOf('.');
    String pkgName = dot < 0 ? "" : className.substring(0, dot);
    String fileName = className.substring(dot + 1) + kind.extension;
    for (Object entry : classPath) {
      if (entry instanceof JarIndex index) {
        int pkg = index.packageIndex(pkgName);
        int e = pkg < 0 ? -1 : index.findEntry(pkg, fileName);
        if (e >= 0) return new Entry(index, e, pkgName, fileName, kind);
      } else {
        Path f = ((Path) entry).resolve(className.replace('.', '/') + kind.extension);
        if (Files.isRegularFile(f)) return new Entry(f, pkgName, fileName, kind);
      }
    }
    return unindexed.isEmpty() ? null : super.getJavaFileForInput(location, className, kind);
  }

  @Override public void close() throws IOException {
    super.close();
  }

  /** A file of the class path: an entry of an indexed JAR, or a file of a directory. */
  static final class Entry implements JavaFileObject {
    private final JarIndex index;
    private final int entry;
    private final Path path;
    private final String pkg, fileName;
    private final Kind kind;

    Entry(JarIndex index, int entry, String pkg, String fileName, Kind kind) {
      this.index = index; this.entry = entry; this.path = null; this.pkg = pkg; this.fileName = fileName; this.kind = kind;
    }
    Entry(Path path, String pkg, String fileName, Kind kind) {
      this.index = null; this.entry = -1; this.path = path; this.pkg = pkg; this.fileName = fileName; this.kind = kind;
    }

    String binaryName() {
      String simple = fileName.substring(0, fileName.length() - kind.extension.length());
      return pkg.isEmpty() ? simple : pkg + "." + simple;
    }

    @Override public Kind getKind() { return kind; }
    @Override public boolean isNameCompatible(String simpleName, Kind k) { return k == kind && fileName.equals(simpleName + k.extension); }
    @Override public NestingKind getNestingKind() { return null; }
    @Override public Modifier getAccessLevel() { return null; }
    @Override public URI toUri() {
      if (path != null) return path.toUri();
      String inner = pkg.isEmpty() ? fileName : pkg.replace('.', '/') + "/" + fileName;
      return URI.create("jar:" + index.jar.toUri() + "!/" + inner);
    }
    @Override public String getName() { return path != null ? path.toString() : index.jar + "(" + fileName + ")"; }
    @Override public InputStream openInputStream() throws IOException {
      return path != null ? Files.newInputStream(path) : new ByteArrayInputStream(index.read(entry));
    }
    @Override public OutputStream openOutputStream() { throw new UnsupportedOperationException(); }
    @Override public Reader openReader(boolean ignoreEncodingErrors) throws IOException { return new StringReader(getCharContent(ignoreEncodingErrors).toString()); }
    @Override public CharSequence getCharContent(boolean ignoreEncodingErrors) throws IOException {
      return new String(path != null ? Files.readAllBytes(path) : index.read(entry), StandardCharsets.UTF_8);
    }
    @Override public Writer openWriter() { throw new UnsupportedOperationException(); }
    @Override public long getLastModified() { return 0; }
    @Override public boolean delete() { return false; }
    @Override public boolean equals(Object o) {
      return o instanceof Entry e && e.index == index && e.entry == entry && Objects.equals(e.path, path);
    }
    @Override public int hashCode() { return path != null ? path.hashCode() : System.identityHashCode(index) * 31 + entry; }
    @Override public String toString() { return getName(); }
  }
}
