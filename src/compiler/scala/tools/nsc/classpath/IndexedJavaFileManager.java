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

/** javac's file manager, with the JARs of the class path and of the module path served from JAR indexes.
 *
 *  Everything but listing and reading those JARs is forwarded. A JAR is not opened until one of its files is read,
 *  and then only at the offset its index recorded. What a JAR is called as a module is javac's answer, recorded in
 *  the index when it was written.
 *
 *  Entries that have no index are read by javac's file manager. Results from both are merged in the order of the
 *  class path and of the module path, since the first entry with a class, or with a module of a given name, wins.
 */
public final class IndexedJavaFileManager extends ForwardingJavaFileManager<StandardJavaFileManager> {
  private final List<Object> classPath = new ArrayList<>(); // JarIndex, Path (a directory) or Forwarded
  private final List<Path> unindexed = new ArrayList<>();
  private final Map<String, Path> unindexedByUri = new HashMap<>();
  private final List<ModuleLocation> modules = new ArrayList<>();
  private final List<Path> forwardedModulePath = new ArrayList<>();
  private final List<Integer> forwardedModulePathPositions = new ArrayList<>();
  private final List<JarIndex> owned = new ArrayList<>();
  private final Path cacheDir;
  private boolean forwardModulePath;
  // Whether this file manager was given the class path. If not, the class path is javac's.
  private final boolean classPathIndexed;

  public IndexedJavaFileManager(StandardJavaFileManager delegate, List<Path> entries, Path cacheDir, Map<Path, JarIndex> shared) throws IOException {
    super(delegate);
    this.cacheDir = cacheDir;
    classPathIndexed = entries != null;
    if (entries == null) return;
    Set<Path> seen = new HashSet<>();
    for (Path entry : entries) addClassPathEntry(entry, shared, seen, true);
    delegate.setLocationFromPaths(StandardLocation.CLASS_PATH, unindexed);
  }

  /** Adds an entry of the class path and, after it, the entries that its manifest lists, as javac does. An entry
   *  is added once, where it is first met.
   *
   *  @param given whether the entry is one that the class path was given with: one that a manifest lists is left
   *               out if it does not exist
   */
  private void addClassPathEntry(Path entry, Map<Path, JarIndex> shared, Set<Path> seen, boolean given) throws IOException {
    if (!seen.add(entry.toAbsolutePath().normalize())) return;
    List<Path> listed = List.of();
    JarIndex index = null;
    if (Files.isRegularFile(entry)) {
      index = shared == null ? null : shared.get(entry);
      if (index == null) {
        index = JarIndex.open(entry, cacheDir, false);
        if (index != null) {
          listed = index.classPath();
          if ((index.flags & JarIndex.MULTI_RELEASE) != 0) { index.close(); index = null; }
          else if (shared != null) shared.put(entry, index);
          else owned.add(index);
        }
      } else listed = index.classPath();
    }
    if (index != null) classPath.add(index);
    else if (Files.isDirectory(entry)) classPath.add(entry);
    else if (given || Files.exists(entry)) {
      classPath.add(new Forwarded(entry));
      unindexed.add(entry);
      unindexedByUri.put(entry.toUri().normalize().toString(), entry);
    }
    for (Path next : listed) addClassPathEntry(next, shared, seen, false);
  }

  /** A class path entry that javac's file manager reads. */
  private record Forwarded(Path path) {}

  /** The class path entry that a file of javac's file manager came from, or null if it can't be told. */
  private Path entryOf(FileObject file) {
    String uri = file.toUri().normalize().toString();
    int bang = uri.startsWith("jar:") ? uri.indexOf("!/") : -1;
    return bang < 0 ? null : unindexedByUri.get(uri.substring(4, bang));
  }

  private java.util.function.Function<Path, JarIndex> moduleIndexes;

  /** A file manager that serves only the module path from indexes.
   *
   *  @param moduleIndexes the index of a module path JAR, or null if the JAR is not read through one. The indexes
   *                       are the caller's to close.
   */
  public IndexedJavaFileManager(StandardJavaFileManager delegate, java.util.function.Function<Path, JarIndex> moduleIndexes) throws IOException {
    this(delegate, null, null, null);
    this.moduleIndexes = moduleIndexes;
  }

  /** What javac calls a JAR as a module, or null if javac has no name for it. */
  public static String javacModuleName(Path jar) {
    try (StandardJavaFileManager fm = ToolProvider.getSystemJavaCompiler().getStandardFileManager(null, null, null)) {
      fm.setLocationFromPaths(StandardLocation.MODULE_PATH, List.of(jar));
      for (Set<Location> locations : fm.listLocationsForModules(StandardLocation.MODULE_PATH))
        for (Location location : locations) return fm.inferModuleName(location);
      return null;
    } catch (IOException | RuntimeException e) {
      return null;
    }
  }

  /** The module path. A JAR that has an index and a module name is served from the index, and javac reads the
   *  other entries.
   */
  public void setModulePath(List<Path> entries) throws IOException {
    for (int position = 0; position < entries.size(); position++) {
      Path entry = entries.get(position);
      JarIndex index;
      if (!Files.isRegularFile(entry)) index = null;
      else if (moduleIndexes != null) index = moduleIndexes.apply(entry);
      else {
        index = JarIndex.open(entry, cacheDir, false, IndexedJavaFileManager::javacModuleName);
        if (index != null && ((index.flags & JarIndex.MULTI_RELEASE) != 0 || index.moduleName() == null)) { index.close(); index = null; }
        if (index != null) owned.add(index);
      }
      if (index == null) { forwardedModulePath.add(entry); forwardedModulePathPositions.add(position); }
      else modules.add(new ModuleLocation(index, index.moduleName(), position));
    }
    forwardModulePath = !forwardedModulePath.isEmpty();
    if (forwardModulePath) fileManager.setLocationFromPaths(StandardLocation.MODULE_PATH, forwardedModulePath);
  }

  /** The position on the module path of the entry that javac's file manager read a module from. */
  private int position(Location forwarded) {
    try {
      for (Path path : fileManager.getLocationAsPaths(forwarded))
        for (int i = 0; i < forwardedModulePath.size(); i++)
          if (path.startsWith(forwardedModulePath.get(i))) return forwardedModulePathPositions.get(i);
    } catch (RuntimeException e) {
      // not a location with paths
    }
    return Integer.MAX_VALUE;
  }

  /** A JAR of the module path. */
  static final class ModuleLocation implements Location {
    final JarIndex index;
    final String name;
    final int position;
    ModuleLocation(JarIndex index, String name, int position) { this.index = index; this.name = name; this.position = position; }
    @Override public String getName() { return "MODULE_PATH[" + name + "]"; }
    @Override public boolean isOutputLocation() { return false; }
    @Override public String toString() { return getName(); }
  }

  @Override public Iterable<Set<Location>> listLocationsForModules(Location location) throws IOException {
    if (location != StandardLocation.MODULE_PATH || modules.isEmpty()) return super.listLocationsForModules(location);
    if (!forwardModulePath) {
      List<Set<Location>> result = new ArrayList<>();
      for (ModuleLocation m : modules) result.add(Set.of(m));
      return result;
    }
    TreeMap<Integer, List<Set<Location>>> byPosition = new TreeMap<>();
    for (ModuleLocation m : modules) byPosition.computeIfAbsent(m.position, k -> new ArrayList<>()).add(Set.of(m));
    for (Set<Location> forwarded : super.listLocationsForModules(location)) {
      int position = forwarded.isEmpty() ? Integer.MAX_VALUE : position(forwarded.iterator().next());
      byPosition.computeIfAbsent(position, k -> new ArrayList<>()).add(forwarded);
    }
    List<Set<Location>> result = new ArrayList<>();
    byPosition.values().forEach(result::addAll);
    return result;
  }

  @Override public String inferModuleName(Location location) throws IOException {
    if (location instanceof ModuleLocation m) return m.name;
    return super.inferModuleName(location);
  }

  @Override public Location getLocationForModule(Location location, String moduleName) throws IOException {
    if (location == StandardLocation.MODULE_PATH && !modules.isEmpty()) {
      ModuleLocation indexed = null;
      for (ModuleLocation m : modules) if (m.name.equals(moduleName)) { indexed = m; break; }
      Location forwarded = forwardModulePath ? super.getLocationForModule(location, moduleName) : null;
      if (indexed == null) return forwarded;
      return forwarded != null && position(forwarded) < indexed.position ? forwarded : indexed;
    }
    return super.getLocationForModule(location, moduleName);
  }

  @Override public Location getLocationForModule(Location location, JavaFileObject file) throws IOException {
    if (file instanceof Entry e) {
      if (location == StandardLocation.MODULE_PATH) for (ModuleLocation m : modules) if (m.index == e.index) return m;
      return null;
    }
    return super.getLocationForModule(location, file);
  }

  @Override public Iterable<JavaFileObject> list(Location location, String packageName, Set<Kind> kinds, boolean recurse) throws IOException {
    if (location instanceof ModuleLocation m) {
      List<JavaFileObject> result = new ArrayList<>();
      int pkg = m.index.packageIndex(packageName);
      if (pkg >= 0) list(m.index, pkg, kinds, recurse, result);
      return result;
    }
    if (location != StandardLocation.CLASS_PATH || !classPathIndexed) return super.list(location, packageName, kinds, recurse);
    List<JavaFileObject> result = new ArrayList<>(), unplaced = new ArrayList<>();
    Map<Path, List<JavaFileObject>> forwarded = new HashMap<>();
    if (!unindexed.isEmpty())
      for (JavaFileObject file : super.list(location, packageName, kinds, recurse)) {
        Path entry = entryOf(file);
        if (entry == null) unplaced.add(file);
        else forwarded.computeIfAbsent(entry, k -> new ArrayList<>()).add(file);
      }
    for (Object entry : classPath) {
      if (entry instanceof JarIndex index) {
        int pkg = index.packageIndex(packageName);
        if (pkg >= 0) list(index, pkg, kinds, recurse, result);
      } else if (entry instanceof Forwarded f) {
        List<JavaFileObject> files = forwarded.get(f.path());
        if (files != null) result.addAll(files);
      } else list((Path) entry, packageName, kinds, recurse, result);
    }
    result.addAll(unplaced);
    return result;
  }

  private void list(JarIndex index, int pkg, Set<Kind> kinds, boolean recurse, List<JavaFileObject> result) {
    int first = index.firstEntry(pkg), n = index.entryCount(pkg);
    // javac asks for dotted names: the one of this package is put together when one of its files is listed.
    String pkgName = null;
    for (int e = first; e < first + n; e++) {
      Kind kind = kindOf(index.kind(e));
      if (kinds.contains(kind)) {
        if (pkgName == null) pkgName = index.packageName(pkg);
        result.add(new Entry(index, e, pkgName, null, kind));
      }
    }
    if (recurse) for (int sub = index.firstSubpackage(pkg), end = sub + index.subpackageCount(pkg); sub < end; sub++) list(index, sub, kinds, true, result);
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
    return (location == StandardLocation.CLASS_PATH && classPathIndexed) || location instanceof ModuleLocation
        || (location == StandardLocation.MODULE_PATH && !modules.isEmpty()) || super.hasLocation(location);
  }

  @Override public boolean contains(Location location, FileObject file) throws IOException {
    if (file instanceof Entry e) return location instanceof ModuleLocation m ? m.index == e.index : location == StandardLocation.CLASS_PATH;
    if (location instanceof ModuleLocation) return false;
    return super.contains(location, file);
  }

  @Override public JavaFileObject getJavaFileForInput(Location location, String className, Kind kind) throws IOException {
    int dot = className.lastIndexOf('.');
    String pkgName = dot < 0 ? "" : className.substring(0, dot);
    String fileName = className.substring(dot + 1) + kind.extension;
    if (location instanceof ModuleLocation m) {
      int pkg = m.index.packageIndex(pkgName);
      int e = pkg < 0 ? -1 : m.index.findEntry(pkg, fileName);
      return e < 0 ? null : new Entry(m.index, e, pkgName, fileName, kind);
    }
    if (location != StandardLocation.CLASS_PATH || !classPathIndexed) return super.getJavaFileForInput(location, className, kind);
    // javac's file manager returns the file of the first of its entries that has the class.
    JavaFileObject forwarded = unindexed.isEmpty() ? null : super.getJavaFileForInput(location, className, kind);
    Path forwardedEntry = forwarded == null ? null : entryOf(forwarded);
    for (Object entry : classPath) {
      if (entry instanceof JarIndex index) {
        int pkg = index.packageIndex(pkgName);
        int e = pkg < 0 ? -1 : index.findEntry(pkg, fileName);
        if (e >= 0) return new Entry(index, e, pkgName, fileName, kind);
      } else if (entry instanceof Forwarded f) {
        if (f.path().equals(forwardedEntry)) return forwarded;
      } else {
        Path f = ((Path) entry).resolve(className.replace('.', '/') + kind.extension);
        if (Files.isRegularFile(f)) return new Entry(f, pkgName, fileName, kind);
      }
    }
    return forwarded;
  }

  @Override public void close() throws IOException {
    for (JarIndex index : owned) index.close();
    super.close();
  }

  /** A file of the class path: an entry of an indexed JAR, or a file of a directory. */
  static final class Entry implements JavaFileObject {
    private final JarIndex index;
    private final int entry;
    private final Path path;
    private final String pkg;
    private String fileName; // of an entry of an index: put together when asked for
    private final Kind kind;

    Entry(JarIndex index, int entry, String pkg, String fileName, Kind kind) {
      this.index = index; this.entry = entry; this.path = null; this.pkg = pkg; this.fileName = fileName; this.kind = kind;
    }
    Entry(Path path, String pkg, String fileName, Kind kind) {
      this.index = null; this.entry = -1; this.path = path; this.pkg = pkg; this.fileName = fileName; this.kind = kind;
    }

    private String fileName() {
      if (fileName == null) fileName = index.fileName(entry);
      return fileName;
    }

    String binaryName() {
      String simple;
      // The index has the name of a class or of a source file without its extension.
      if (fileName == null && (kind == Kind.CLASS || kind == Kind.SOURCE)) simple = index.entryName(entry);
      else simple = fileName().substring(0, fileName().length() - kind.extension.length());
      return pkg.isEmpty() ? simple : pkg + "." + simple;
    }

    @Override public Kind getKind() { return kind; }
    @Override public boolean isNameCompatible(String simpleName, Kind k) { return k == kind && fileName().equals(simpleName + k.extension); }
    @Override public NestingKind getNestingKind() { return null; }
    @Override public Modifier getAccessLevel() { return null; }
    @Override public URI toUri() {
      if (path != null) return path.toUri();
      String inner = pkg.isEmpty() ? fileName() : pkg.replace('.', '/') + "/" + fileName();
      return URI.create("jar:" + index.jar.toUri() + "!/" + inner);
    }
    @Override public String getName() { return path != null ? path.toString() : index.jar + "(" + fileName() + ")"; }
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
