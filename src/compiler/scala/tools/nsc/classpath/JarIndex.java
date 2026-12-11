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

import java.io.IOException;
import java.net.URI;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.nio.file.attribute.BasicFileAttributes;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.*;
import java.util.jar.Attributes;
import java.util.jar.Manifest;
import java.util.zip.DataFormatException;
import java.util.zip.Inflater;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;

/** Written for Java 8. Zinc has a copy (retronym/zinc PR 108) that reads and writes the same files, so that one directory serves scalac and javac.
 *
 *  A sidecar index of a JAR: its package tree and, for each file, where its bytes are and what kind of class it is.
 *
 *  The index is one memory-mapped file of fixed-width tables and a pool of names. Opening it decodes nothing, and
 *  a lookup by name compares the name with the mapped bytes. It is valid for a JAR of the size and modification
 *  time recorded in its header.
 *
 *  Names are stored in components. A package has its last component only; its subpackages are a range of the
 *  package table sorted by name, and a table keyed by the hash of the dotted name finds it without a walk from the
 *  root. A class, TASTy or Java source file has its name without the extension, which its kind implies, so
 *  `Foo.class` and `Foo.tasty` are neighbours with one name.
 */
public final class JarIndex implements AutoCloseable {
  static final int MAGIC = 0x58494A53, VERSION = 4, HEADER = 68, PKG_REC = 24, ENT_REC = 24, SLOT = 8;
  public static final int MULTI_RELEASE = 1;
  /** The index records what javac calls the JAR as a module, or that javac has no name for it. */
  public static final int MODULE_NAMED = 2;
  /** The JAR has a `.tasty` file. */
  public static final int HAS_TASTY = 4;
  /** Every package name is ASCII, so a name that the table of hashes lacks is not a package of the JAR. An index written before this flag lacks it. */
  public static final int ASCII_PACKAGES = 8;

  public static final byte OTHER = 0, JAVA_CLASS = 1, SCALA2_PICKLE = 2, SCALA_MARKER = 3, TASTY_CLASS = 4, JAVA_SOURCE = 5, TASTY_FILE = 6, CLASS_UNSCANNED = 7, SIG_FILE = 8;

  /** The root package. */
  public static final int ROOT = 0;

  // What a file name ends with decides which of the entries of one name it is.
  private static final int ANY_OTHER = 0, ANY_CLASS = 1, ANY_SOURCE = 2, ANY_TASTY = 3, ANY_SIG = 4;

  public final Path jar;
  private final ByteBuffer buf;
  private final int nPackages, nEntries, offPackages, offEntries, offStrings, moduleRef, offSlots, slotMask, offClassPath, classPathLength;
  public final int flags;
  private FileChannel channel;

  private JarIndex(Path jar, ByteBuffer buf) {
    this.jar = jar;
    this.buf = buf;
    flags = buf.getInt(24);
    nPackages = buf.getInt(28);
    nEntries = buf.getInt(32);
    offPackages = buf.getInt(36);
    offEntries = buf.getInt(40);
    offStrings = buf.getInt(44);
    moduleRef = buf.getInt(48);
    offSlots = buf.getInt(52);
    slotMask = buf.getInt(56) - 1;
    offClassPath = buf.getInt(60);
    classPathLength = buf.getInt(64);
  }

  // ---- packages

  /** The name of the JAR as a module, if the index records one. */
  public String moduleName() { return moduleRef < 0 ? null : string(moduleRef); }

  /** The entries that the manifest of the JAR adds to a class path after the JAR, from its `Class-Path`: relative
   *  URLs against the JAR, and `file:` URLs. They may not exist.
   */
  public List<Path> classPath() {
    if (classPathLength == 0) return Collections.emptyList();
    byte[] bytes = new byte[classPathLength];
    for (int i = 0; i < bytes.length; i++) bytes[i] = buf.get(offClassPath + i);
    List<Path> result = new ArrayList<>();
    URI base = jar.toAbsolutePath().toUri();
    for (StringTokenizer tokens = new StringTokenizer(new String(bytes, StandardCharsets.UTF_8)); tokens.hasMoreTokens(); ) {
      try {
        URI uri = base.resolve(tokens.nextToken());
        if ("file".equalsIgnoreCase(uri.getScheme())) result.add(Paths.get(uri));
      } catch (RuntimeException e) {
        // not a URL of a file: left out, as javac does
      }
    }
    return result;
  }

  public int packageCount() { return nPackages; }
  public int entryCount() { return nEntries; }

  public int parent(int pkg) { return buf.getInt(offPackages + pkg * PKG_REC + 4); }
  /** The subpackages of a package are `subpackageCount` packages from this one, sorted by name. */
  public int firstSubpackage(int pkg) { return buf.getInt(offPackages + pkg * PKG_REC + 8); }
  public int subpackageCount(int pkg) { return buf.getInt(offPackages + pkg * PKG_REC + 12); }
  public int firstEntry(int pkg) { return buf.getInt(offPackages + pkg * PKG_REC + 16); }
  public int entryCount(int pkg) { return buf.getInt(offPackages + pkg * PKG_REC + 20); }

  /** The last component of the name of a package. */
  public String packageSimpleName(int pkg) { return string(buf.getInt(offPackages + pkg * PKG_REC)); }

  /** The dotted name of a package, put together from its components. */
  public String packageName(int pkg) {
    if (pkg == ROOT) return "";
    int parent = parent(pkg);
    if (parent == ROOT) return packageSimpleName(pkg);
    int length = -1;
    for (int p = pkg; p != ROOT; p = parent(p)) length += 1 + packageNameLength(p);
    byte[] bytes = new byte[length];
    for (int p = pkg, end = length; p != ROOT; p = parent(p)) {
      int len = packageNameLength(p);
      packageNameBytes(p, bytes, end - len);
      end -= len + 1;
      if (end >= 0) bytes[end] = '.';
    }
    return new String(bytes, StandardCharsets.UTF_8);
  }

  /** The index of a package given its dotted name, or -1. */
  public int packageIndex(String dotted) { return packageIndex(dotted, 0, dotted.length()); }

  /** The index of the package whose dotted name is `s[from, to)`, or -1.
   *
   *  An ASCII name is found through the table of the index that is keyed by `String.hashCode` of the dotted name,
   *  and then compared with the components of the package, last to first. Any other name is found a component at
   *  a time from the root.
   */
  public int packageIndex(String s, int from, int to) {
    int h = 0;
    if (from == 0 && to == s.length()) {
      h = s.hashCode(); // which a String keeps
      // A class path asks every JAR for each package, and most JARs lack it: answered from the hash alone.
      if ((flags & ASCII_PACKAGES) != 0) return packageOfHash(h, s, from, to);
    }
    for (int i = from; i < to; i++) {
      char c = s.charAt(i);
      if (c >= 0x80) {
        byte[] key = s.substring(from, to).getBytes(StandardCharsets.UTF_8);
        return packageIndex(key);
      }
      if (from != 0 || to != s.length()) h = 31 * h + c;
    }
    return packageOfHash(h, s, from, to);
  }

  private int packageOfHash(int h, String s, int from, int to) {
    for (int i = (h ^ (h >>> 16)) & slotMask; ; i = (i + 1) & slotMask) {
      int slot = offSlots + i * SLOT, pkg = buf.getInt(slot + 4);
      if (pkg < 0) return -1;
      if (buf.getInt(slot) == h && isNamed(pkg, s, from, to)) return pkg;
    }
  }

  private boolean isNamed(int pkg, String s, int from, int to) {
    int end = to;
    while (pkg != ROOT) {
      int at = offStrings + buf.getInt(offPackages + pkg * PKG_REC), len = buf.getShort(at) & 0xffff;
      int start = end - len;
      if (start < from) return false;
      for (int i = 0; i < len; i++) if (buf.get(at + 2 + i) != s.charAt(start + i)) return false;
      pkg = parent(pkg);
      if (pkg == ROOT) return start == from;
      if (start == from || s.charAt(start - 1) != '.') return false;
      end = start - 1;
    }
    return from == to;
  }

  // A package found from the root, a component at a time.
  private int packageIndex(byte[] key) {
    int pkg = ROOT, from = 0, to = key.length;
    while (from < to && pkg >= 0) {
      int dot = from;
      while (dot < to && key[dot] != '.') dot++;
      int first = firstSubpackage(pkg);
      pkg = search(offPackages, PKG_REC, first, first + subpackageCount(pkg) - 1, null, key, from, dot);
      from = dot + 1;
    }
    // A name that ends with a dot is not the name of a package.
    return from == to && to > 0 ? -1 : pkg;
  }

  /** The subpackage of a package whose last component is `s[from, to)`, or -1. */
  public int subpackage(int pkg, String s, int from, int to) {
    int first = firstSubpackage(pkg), last = first + subpackageCount(pkg) - 1;
    for (int i = from; i < to; i++)
      if (s.charAt(i) >= 0x80) {
        byte[] key = s.substring(from, to).getBytes(StandardCharsets.UTF_8);
        return search(offPackages, PKG_REC, first, last, null, key, 0, key.length);
      }
    return search(offPackages, PKG_REC, first, last, s, null, from, to);
  }

  // ---- names as bytes: a compiler can make its own name from them without a String in between

  /** The length in UTF-8 of the last component of the name of a package. */
  public int packageNameLength(int pkg) { return length(buf.getInt(offPackages + pkg * PKG_REC)); }
  /** Copies the last component of the name of a package, as UTF-8. */
  public void packageNameBytes(int pkg, byte[] dst, int at) { copy(buf.getInt(offPackages + pkg * PKG_REC), dst, at); }
  /** The length in UTF-8 of `entryName`. */
  public int entryNameLength(int entry) { return length(buf.getInt(offEntries + entry * ENT_REC)); }
  /** Copies `entryName`, as UTF-8. */
  public void entryNameBytes(int entry, byte[] dst, int at) { copy(buf.getInt(offEntries + entry * ENT_REC), dst, at); }

  // ---- entries

  /** The name of an entry in its package: of a class, TASTy or Java source file without the extension, and of any
   *  other file as it is.
   */
  public String entryName(int entry) { return string(buf.getInt(offEntries + entry * ENT_REC)); }
  /** The file name of an entry, without its package. */
  public String fileName(int entry) {
    String extension = extension(kind(entry));
    return extension.isEmpty() ? entryName(entry) : entryName(entry) + extension;
  }
  public byte kind(int entry) { return (byte) (buf.getInt(offEntries + entry * ENT_REC + 20) >>> 8); }
  public int size(int entry) { return buf.getInt(offEntries + entry * ENT_REC + 16); }

  /** What the file name of an entry of this kind ends with, that `entryName` leaves out. */
  public static String extension(byte kind) {
    switch (kind) {
      case OTHER: return "";
      case JAVA_SOURCE: return ".java";
      case TASTY_FILE: return ".tasty";
      case SIG_FILE: return ".sig";
      default: return ".class";
    }
  }

  private static int extensionOf(byte kind) {
    switch (kind) {
      case OTHER: return ANY_OTHER;
      case JAVA_SOURCE: return ANY_SOURCE;
      case TASTY_FILE: return ANY_TASTY;
      case SIG_FILE: return ANY_SIG;
      default: return ANY_CLASS;
    }
  }

  /** Whether an entry is a class file. */
  public boolean isClass(int entry) { return extensionOf(kind(entry)) == ANY_CLASS; }

  /** Whether a class file of a package has a TASTy file beside it: one of the same name, or for the class of a
   *  standalone object, `Foo$`, that of `Foo`.
   */
  public boolean hasTastySibling(int pkg, int entry) {
    if ((flags & HAS_TASTY) == 0) return false;
    int first = firstEntry(pkg), last = first + entryCount(pkg) - 1;
    int ref = buf.getInt(offEntries + entry * ENT_REC);
    // Entries of one name are neighbours and share the name.
    for (int e = entry - 1; e >= first && buf.getInt(offEntries + e * ENT_REC) == ref; e--) if (kind(e) == TASTY_FILE) return true;
    for (int e = entry + 1; e <= last && buf.getInt(offEntries + e * ENT_REC) == ref; e++) if (kind(e) == TASTY_FILE) return true;
    int at = offStrings + ref, len = buf.getShort(at) & 0xffff;
    if (len < 2 || buf.get(at + 1 + len) != '$' || is(at, len, "Null$") || is(at, len, "Nothing$")) return false;
    // `Foo` sorts before `Foo$`, with only longer names that start with `Foo` between them.
    for (int e = entry - 1; e >= first; e--) {
      int other = offStrings + buf.getInt(offEntries + e * ENT_REC), otherLen = buf.getShort(other) & 0xffff;
      if (otherLen < len - 1) return false;
      for (int i = 0; i < len - 1; i++) if (buf.get(other + 2 + i) != buf.get(at + 2 + i)) return false;
      if (otherLen == len - 1 && kind(e) == TASTY_FILE) return true;
    }
    return false;
  }

  private boolean is(int at, int len, String name) {
    if (len != name.length()) return false;
    for (int i = 0; i < len; i++) if (buf.get(at + 2 + i) != name.charAt(i)) return false;
    return true;
  }

  /** The entry of a package with the given file name, or -1. */
  public int findEntry(int pkg, String fileName) {
    int length = fileName.length();
    if (fileName.endsWith(".class")) return find(pkg, fileName, 0, length - 6, ANY_CLASS);
    if (fileName.endsWith(".tasty")) return find(pkg, fileName, 0, length - 6, ANY_TASTY);
    if (fileName.endsWith(".java")) return find(pkg, fileName, 0, length - 5, ANY_SOURCE);
    if (fileName.endsWith(".sig")) return find(pkg, fileName, 0, length - 4, ANY_SIG);
    return find(pkg, fileName, 0, length, ANY_OTHER);
  }

  /** The class file of a package whose name without `.class` is `s[from, to)`, or -1. */
  public int findClass(int pkg, String s, int from, int to) { return find(pkg, s, from, to, ANY_CLASS); }

  private int find(int pkg, String s, int from, int to, int extension) {
    int first = firstEntry(pkg), last = first + entryCount(pkg) - 1, found;
    boolean ascii = true;
    for (int i = from; i < to && ascii; i++) ascii = s.charAt(i) < 0x80;
    if (ascii) found = search(offEntries, ENT_REC, first, last, s, null, from, to);
    else {
      byte[] key = s.substring(from, to).getBytes(StandardCharsets.UTF_8);
      found = search(offEntries, ENT_REC, first, last, null, key, 0, key.length);
    }
    if (found < 0) return -1;
    int ref = buf.getInt(offEntries + found * ENT_REC);
    for (int e = found; e >= first && buf.getInt(offEntries + e * ENT_REC) == ref; e--) if (extensionOf(kind(e)) == extension) return e;
    for (int e = found + 1; e <= last && buf.getInt(offEntries + e * ENT_REC) == ref; e++) if (extensionOf(kind(e)) == extension) return e;
    return -1;
  }

  /** A record of a table whose name is the key, among records `lo` to `hi`, which are sorted by name; or -1.
   *  The key is `s[from, to)` if it is ASCII, and otherwise its UTF-8 bytes `b[from, to)`.
   */
  private int search(int table, int rec, int lo, int hi, String s, byte[] b, int from, int to) {
    int keyLen = to - from;
    while (lo <= hi) {
      int mid = (lo + hi) >>> 1;
      int at = offStrings + buf.getInt(table + mid * rec);
      int len = buf.getShort(at) & 0xffff;
      int n = Math.min(len, keyLen), c = 0;
      if (s != null) for (int i = 0; i < n && c == 0; i++) c = (buf.get(at + 2 + i) & 0xff) - s.charAt(from + i);
      else for (int i = 0; i < n && c == 0; i++) c = (buf.get(at + 2 + i) & 0xff) - (b[from + i] & 0xff);
      if (c == 0) c = len - keyLen;
      if (c == 0) return mid;
      if (c < 0) lo = mid + 1; else hi = mid - 1;
    }
    return -1;
  }

  /** The content of an entry, read from the JAR at the offset the index recorded. */
  public byte[] read(int entry) throws IOException {
    int rec = offEntries + entry * ENT_REC;
    long loc = buf.getLong(rec + 4);
    int csize = buf.getInt(rec + 12), size = buf.getInt(rec + 16), method = buf.getInt(rec + 20) & 0xff;
    FileChannel ch = channel();
    ByteBuffer header = ByteBuffer.allocate(30).order(ByteOrder.LITTLE_ENDIAN);
    readFully(ch, header, loc);
    if (header.getInt(0) != 0x04034b50) throw new IOException("stale index for " + jar);
    long data = loc + 30 + (header.getShort(26) & 0xffff) + (header.getShort(28) & 0xffff);
    byte[] raw = new byte[csize];
    readFully(ch, ByteBuffer.wrap(raw), data);
    if (method == 0) return raw;
    Inflater inflater = new Inflater(true);
    try {
      inflater.setInput(raw);
      byte[] out = new byte[size];
      int n = 0;
      while (n < size) {
        int r = inflater.inflate(out, n, size - n);
        if (r == 0 && (inflater.finished() || inflater.needsInput())) break;
        n += r;
      }
      if (n != size) throw new IOException("short entry in " + jar);
      return out;
    } catch (DataFormatException e) {
      throw new IOException(e);
    } finally {
      inflater.end();
    }
  }

  private synchronized FileChannel channel() throws IOException {
    if (channel == null) channel = FileChannel.open(jar, StandardOpenOption.READ);
    return channel;
  }

  private static void readFully(FileChannel ch, ByteBuffer b, long pos) throws IOException {
    while (b.hasRemaining()) {
      int n = ch.read(b, pos + b.position());
      if (n < 0) throw new IOException("unexpected end of file");
    }
  }

  /** Whether every package of this JAR is in a slot under `String.hashCode` of its dotted name, so that a table of the
   *  packages of many JARs can be made from the slots without a name being decoded.
   */
  public boolean hasPackageHashes() { return (flags & ASCII_PACKAGES) != 0; }
  public int slotCount() { return slotMask + 1; }
  /** The package of a slot, or -1 for an empty one. */
  public int slotPackage(int slot) { return buf.getInt(offSlots + slot * SLOT + 4); }
  public int slotHash(int slot) { return buf.getInt(offSlots + slot * SLOT); }

  /** Another reader of the same index, which opens and closes the JAR for itself. */
  public JarIndex duplicate() { return new JarIndex(jar, buf); }

  /** The modification time of the JAR that this is the index of. */
  public long jarLastModified() { return buf.getLong(16); }

  @Override public synchronized void close() throws IOException {
    if (channel != null) { channel.close(); channel = null; }
  }

  private String string(int ref) {
    int at = offStrings + ref;
    byte[] bytes = new byte[buf.getShort(at) & 0xffff];
    for (int i = 0; i < bytes.length; i++) bytes[i] = buf.get(at + 2 + i);
    return new String(bytes, StandardCharsets.UTF_8);
  }

  private int length(int ref) { return buf.getShort(offStrings + ref) & 0xffff; }

  private void copy(int ref, byte[] dst, int at) {
    int from = offStrings + ref;
    int len = buf.getShort(from) & 0xffff;
    for (int i = 0; i < len; i++) dst[at + i] = buf.get(from + 2 + i);
  }

  // ---- opening and writing

  /** The index of a JAR, read from the cache directory if one is there for the JAR as it is now, and written there
   *  otherwise. Null if the JAR cannot be indexed (zip64).
   */
  public static JarIndex open(Path jar, Path cacheDir, boolean scanKinds) throws IOException {
    return open(jar, cacheDir, scanKinds, null);
  }

  /** As `open`, for a caller that has just read the attributes of the JAR. */
  public static JarIndex open(Path jar, Path cacheDir, boolean scanKinds, BasicFileAttributes known) throws IOException {
    BasicFileAttributes attrs = known != null ? known : Files.readAttributes(jar, BasicFileAttributes.class);
    Path file = cacheDir.resolve(key(jar) + ".sjix");
    ByteBuffer b = map(file);
    JarIndex found = b == null ? null : of(jar, b, attrs);
    if (found != null) return found;
    byte[] bytes = build(jar, attrs, scanKinds);
    if (bytes == null) return null;
    Files.createDirectories(cacheDir);
    Path tmp = Files.createTempFile(cacheDir, "sjix", ".tmp");
    Files.write(tmp, bytes);
    Files.move(tmp, file, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
    return new JarIndex(jar, map(file));
  }

  /** The index in a buffer, or null if it is not one of the JAR with these attributes. Without attributes, the
   *  caller knows by other means what the index is of.
   */
  static JarIndex of(Path jar, ByteBuffer b, BasicFileAttributes attrs) {
    if (b.capacity() >= HEADER && b.getInt(0) == MAGIC && b.getInt(4) == VERSION
        && (attrs == null || (b.getLong(8) == attrs.size() && b.getLong(16) == attrs.lastModifiedTime().toMillis())))
      return new JarIndex(jar, b);
    return null;
  }

  /** The file, or null if there is none. */
  private static ByteBuffer map(Path file) throws IOException {
    try (FileChannel ch = FileChannel.open(file, StandardOpenOption.READ)) {
      return ch.map(FileChannel.MapMode.READ_ONLY, 0, ch.size()).order(ByteOrder.LITTLE_ENDIAN);
    } catch (NoSuchFileException e) {
      return null;
    }
  }

  private static final char[] HEX = "0123456789abcdef".toCharArray();

  private static String key(Path jar) {
    try {
      byte[] d = MessageDigest.getInstance("SHA-1").digest(jar.toAbsolutePath().toString().getBytes(StandardCharsets.UTF_8));
      char[] hex = new char[24];
      for (int i = 0; i < 12; i++) { hex[2 * i] = HEX[(d[i] >> 4) & 0xf]; hex[2 * i + 1] = HEX[d[i] & 0xf]; }
      return new String(hex);
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException(e);
    }
  }

  private static final class Entry {
    final byte[] name; final long loc; final int csize, size, method; final byte kind;
    Entry(byte[] name, long loc, int csize, int size, int method, byte kind) {
      this.name = name; this.loc = loc; this.csize = csize; this.size = size; this.method = method; this.kind = kind;
    }
  }

  private static int compareUnsigned(byte[] a, byte[] b) {
    int n = Math.min(a.length, b.length);
    for (int i = 0; i < n; i++) {
      int c = (a[i] & 0xff) - (b[i] & 0xff);
      if (c != 0) return c;
    }
    return a.length - b.length;
  }

  static byte[] build(Path jar, BasicFileAttributes attrs, boolean scanKinds) throws IOException {
    try (FileChannel ch = FileChannel.open(jar, StandardOpenOption.READ)) {
      long fileSize = ch.size();
      int tailLen = (int) Math.min(fileSize, 65557);
      ByteBuffer tail = ByteBuffer.allocate(tailLen).order(ByteOrder.LITTLE_ENDIAN);
      readFully(ch, tail, fileSize - tailLen);
      int eocd = -1;
      for (int i = tailLen - 22; i >= 0; i--) if (tail.getInt(i) == 0x06054b50) { eocd = i; break; }
      if (eocd < 0) return null;
      int total = tail.getShort(eocd + 10) & 0xffff;
      long cenSize = tail.getInt(eocd + 12) & 0xffffffffL, cenOff = tail.getInt(eocd + 16) & 0xffffffffL;
      if (total == 0xffff || cenSize == 0xffffffffL || cenOff == 0xffffffffL) return null;
      ByteBuffer cen = ByteBuffer.allocate((int) cenSize).order(ByteOrder.LITTLE_ENDIAN);
      readFully(ch, cen, cenOff);

      TreeMap<String, List<Entry>> packages = new TreeMap<>();
      packages.put("", new ArrayList<>());
      int flags = 0;
      String classPath = null;
      for (int p = 0; p + 46 <= cenSize && cen.getInt(p) == 0x02014b50; ) {
        int method = cen.getShort(p + 10) & 0xffff;
        long csize = cen.getInt(p + 20) & 0xffffffffL, size = cen.getInt(p + 24) & 0xffffffffL, loc = cen.getInt(p + 42) & 0xffffffffL;
        int nameLen = cen.getShort(p + 28) & 0xffff, extraLen = cen.getShort(p + 30) & 0xffff, commentLen = cen.getShort(p + 32) & 0xffff;
        if (csize == 0xffffffffL || size == 0xffffffffL || loc == 0xffffffffL || size > Integer.MAX_VALUE) return null;
        String name = new String(cen.array(), p + 46, nameLen, StandardCharsets.UTF_8);
        if (!name.endsWith("/")) {
          if (name.startsWith("META-INF/versions/")) flags |= MULTI_RELEASE;
          if (name.equalsIgnoreCase("META-INF/MANIFEST.MF") && classPath == null)
            classPath = new Manifest(new ByteArrayInputStream(content(ch, loc, (int) csize, (int) size, method)))
                .getMainAttributes().getValue(Attributes.Name.CLASS_PATH);
          int slash = name.lastIndexOf('/');
          String pkg = slash < 0 ? "" : name.substring(0, slash).replace('/', '.');
          String simple = name.substring(slash + 1);
          byte kind = OTHER;
          if (simple.endsWith(".class")) kind = scanKinds ? classKind(ch, loc, (int) csize, (int) size, method) : CLASS_UNSCANNED;
          else if (simple.endsWith(".java")) kind = JAVA_SOURCE;
          else if (simple.endsWith(".tasty")) { kind = TASTY_FILE; flags |= HAS_TASTY; }
          else if (simple.endsWith(".sig")) kind = SIG_FILE;
          String stored = simple.substring(0, simple.length() - extension(kind).length());
          packages.computeIfAbsent(pkg, k -> new ArrayList<>())
              .add(new Entry(stored.getBytes(StandardCharsets.UTF_8), loc, (int) csize, (int) size, method, kind));
        }
        p += 46 + nameLen + extraLen + commentLen;
      }
      for (String pkg : new ArrayList<>(packages.keySet()))
        for (int dot = pkg.lastIndexOf('.'); dot > 0; dot = pkg.lastIndexOf('.', dot - 1))
          packages.putIfAbsent(pkg.substring(0, dot), new ArrayList<>());

      // Packages breadth first, so that the subpackages of a package are a range, sorted by their last component.
      Map<String, List<String>> subpackages = new HashMap<>();
      for (String pkg : packages.keySet())
        if (!pkg.isEmpty()) {
          int dot = pkg.lastIndexOf('.');
          subpackages.computeIfAbsent(dot < 0 ? "" : pkg.substring(0, dot), k -> new ArrayList<>()).add(pkg);
        }
      Comparator<String> byLastComponent = (a, b) -> compareUnsigned(
          a.substring(a.lastIndexOf('.') + 1).getBytes(StandardCharsets.UTF_8), b.substring(b.lastIndexOf('.') + 1).getBytes(StandardCharsets.UTF_8));
      List<String> names = new ArrayList<>(packages.size());
      int[] parents = new int[packages.size()], firstSubpackage = new int[packages.size()], subpackageCount = new int[packages.size()];
      names.add("");
      parents[0] = -1;
      for (int i = 0; i < names.size(); i++) {
        List<String> subs = subpackages.getOrDefault(names.get(i), Collections.emptyList());
        if (subs.size() > 1) subs.sort(byLastComponent);
        firstSubpackage[i] = names.size();
        subpackageCount[i] = subs.size();
        for (String sub : subs) { parents[names.size()] = i; names.add(sub); }
      }
      int nEntries = 0;
      for (List<Entry> es : packages.values()) {
        es.sort((a, b) -> { int c = compareUnsigned(a.name, b.name); return c != 0 ? c : a.kind - b.kind; });
        nEntries += es.size();
      }

      ByteArrayOutputStream strings = new ByteArrayOutputStream();
      Map<String, Integer> interned = new HashMap<>();
      int moduleRef = -1;
      // After the string pool, since it can be longer than a string of the pool.
      byte[] classPathBytes = classPath == null ? new byte[0] : classPath.getBytes(StandardCharsets.UTF_8);
      int slots = Integer.highestOneBit(Math.max(1, names.size() * 2 - 1)) * 2;
      int offPackages = HEADER, offEntries = offPackages + names.size() * PKG_REC, offSlots = offEntries + nEntries * ENT_REC, offStrings = offSlots + slots * SLOT;
      ByteBuffer tables = ByteBuffer.allocate(offStrings).order(ByteOrder.LITTLE_ENDIAN);
      boolean ascii = true;
      for (String name : names) for (int i = 0; ascii && i < name.length(); i++) ascii = name.charAt(i) < 0x80;
      if (ascii) flags |= ASCII_PACKAGES;
      tables.putInt(MAGIC).putInt(VERSION).putLong(attrs.size()).putLong(attrs.lastModifiedTime().toMillis())
          .putInt(flags).putInt(names.size()).putInt(nEntries).putInt(offPackages).putInt(offEntries).putInt(offStrings).putInt(moduleRef).putInt(offSlots).putInt(slots).putInt(0).putInt(classPathBytes.length);
      int entry = 0;
      for (int i = 0; i < names.size(); i++) {
        String pkg = names.get(i);
        List<Entry> es = packages.get(pkg);
        byte[] last = pkg.substring(pkg.lastIndexOf('.') + 1).getBytes(StandardCharsets.UTF_8);
        tables.putInt(intern(strings, interned, last)).putInt(parents[i]).putInt(firstSubpackage[i]).putInt(subpackageCount[i]).putInt(entry).putInt(es.size());
        entry += es.size();
      }
      for (String pkg : names)
        for (Entry e : packages.get(pkg))
          tables.putInt(intern(strings, interned, e.name)).putLong(e.loc).putInt(e.csize).putInt(e.size).putInt((e.kind & 0xff) << 8 | e.method);
      // Packages by the hash of their dotted names: open addressing, with the next slot on a collision.
      for (int i = 0; i < slots; i++) tables.putInt(0).putInt(-1);
      for (int i = 0; i < names.size(); i++) {
        int h = names.get(i).hashCode(), slot = (h ^ (h >>> 16)) & (slots - 1);
        while (tables.getInt(offSlots + slot * SLOT + 4) >= 0) slot = (slot + 1) & (slots - 1);
        tables.putInt(offSlots + slot * SLOT, h).putInt(offSlots + slot * SLOT + 4, i);
      }
      tables.putInt(60, offStrings + strings.size());
      byte[] out = Arrays.copyOf(tables.array(), offStrings + strings.size() + classPathBytes.length);
      System.arraycopy(strings.toByteArray(), 0, out, offStrings, strings.size());
      System.arraycopy(classPathBytes, 0, out, offStrings + strings.size(), classPathBytes.length);
      return out;
    }
  }

  // A name is stored once: entries of one name are told to be so by their reference to it.
  private static int intern(ByteArrayOutputStream strings, Map<String, Integer> interned, byte[] s) {
    Integer known = interned.putIfAbsent(new String(s, StandardCharsets.ISO_8859_1), strings.size());
    if (known != null) return known;
    int ref = strings.size();
    strings.write(s.length & 0xff);
    strings.write(s.length >>> 8);
    strings.write(s, 0, s.length);
    return ref;
  }

  /** The content of an entry of the JAR being indexed. */
  private static byte[] content(FileChannel ch, long loc, int csize, int size, int method) throws IOException {
    ByteBuffer header = ByteBuffer.allocate(30).order(ByteOrder.LITTLE_ENDIAN);
    readFully(ch, header, loc);
    long data = loc + 30 + (header.getShort(26) & 0xffff) + (header.getShort(28) & 0xffff);
    byte[] raw = new byte[csize];
    readFully(ch, ByteBuffer.wrap(raw), data);
    if (method == 0) return raw;
    Inflater inflater = new Inflater(true);
    try {
      inflater.setInput(raw);
      byte[] out = new byte[size];
      int n = 0;
      while (n < size) { int r = inflater.inflate(out, n, size - n); if (r == 0) break; n += r; }
      return out;
    } catch (DataFormatException e) {
      throw new IOException(e);
    } finally {
      inflater.end();
    }
  }

  /** What a class file is to a Scala compiler, from the attribute names in its constant pool. */
  private static byte classKind(FileChannel ch, long loc, int csize, int size, int method) throws IOException {
    ByteBuffer header = ByteBuffer.allocate(30).order(ByteOrder.LITTLE_ENDIAN);
    readFully(ch, header, loc);
    long data = loc + 30 + (header.getShort(26) & 0xffff) + (header.getShort(28) & 0xffff);
    byte[] raw = new byte[csize];
    readFully(ch, ByteBuffer.wrap(raw), data);
    byte[] b = raw;
    if (method != 0) {
      Inflater inflater = new Inflater(true);
      try {
        inflater.setInput(raw);
        b = new byte[size];
        int n = 0;
        while (n < size) { int r = inflater.inflate(b, n, size - n); if (r == 0) break; n += r; }
      } catch (DataFormatException e) {
        return JAVA_CLASS;
      } finally {
        inflater.end();
      }
    }
    boolean scala = false, sig = false, tasty = false;
    try {
      int count = (b[8] & 0xff) << 8 | (b[9] & 0xff);
      int p = 10;
      for (int i = 1; i < count; i++) {
        switch (b[p]) {
          case 1: {
            int len = (b[p + 1] & 0xff) << 8 | (b[p + 2] & 0xff);
            if (len == 5 && b[p + 3] == 'S' && b[p + 4] == 'c' && b[p + 5] == 'a' && b[p + 6] == 'l' && b[p + 7] == 'a') scala = true;
            else if (len == 5 && b[p + 3] == 'T' && b[p + 4] == 'A' && b[p + 5] == 'S' && b[p + 6] == 'T' && b[p + 7] == 'Y') tasty = true;
            else if (len == 8 && b[p + 3] == 'S' && b[p + 4] == 'c' && b[p + 5] == 'a' && b[p + 6] == 'l' && b[p + 7] == 'a' && b[p + 8] == 'S' && b[p + 9] == 'i' && b[p + 10] == 'g') sig = true;
            p += 3 + len;
            break;
          }
          case 3: case 4: case 9: case 10: case 11: case 12: case 17: case 18: p += 5; break;
          case 5: case 6: p += 9; i++; break;
          case 7: case 8: case 16: case 19: case 20: p += 3; break;
          case 15: p += 4; break;
          default: return JAVA_CLASS;
        }
      }
    } catch (ArrayIndexOutOfBoundsException e) {
      return JAVA_CLASS;
    }
    return tasty ? TASTY_CLASS : sig ? SCALA2_PICKLE : scala ? SCALA_MARKER : JAVA_CLASS;
  }
}
