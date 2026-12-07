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
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.nio.file.attribute.BasicFileAttributes;
import java.security.MessageDigest;
import java.util.*;
import java.util.zip.Inflater;

/** A sidecar index of a JAR: its package tree and, for each file, where its bytes are and what kind of class it is.
 *
 *  The index is one memory-mapped file of fixed-width tables, so opening it reads the package names and nothing else.
 *  It is valid for a JAR of the size and modification time recorded in its header.
 */
public final class JarIndex implements AutoCloseable {
  static final int MAGIC = 0x58494A53, VERSION = 2, HEADER = 52, PKG_REC = 16, ENT_REC = 24;
  public static final int MULTI_RELEASE = 1;
  /** The index records what javac calls the JAR as a module, or that javac has no name for it. */
  public static final int MODULE_NAMED = 2;

  public static final byte OTHER = 0, JAVA_CLASS = 1, SCALA2_PICKLE = 2, SCALA_MARKER = 3, TASTY_CLASS = 4, JAVA_SOURCE = 5, TASTY_FILE = 6, CLASS_UNSCANNED = 7;

  public final Path jar;
  private final ByteBuffer buf;
  private final int nPackages, nEntries, offPackages, offEntries, offStrings, moduleRef;
  public final int flags;
  private final String[] packageNames;
  private final Map<String, Integer> packageIndex;
  private volatile int[][] children;
  private final byte[] hasTasty; // per package: 0 not looked at, 1 no, 2 yes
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
    hasTasty = new byte[nPackages];
    packageNames = new String[nPackages];
    packageIndex = new HashMap<>(nPackages * 2);
    for (int i = 0; i < nPackages; i++) {
      packageNames[i] = string(buf.getInt(offPackages + i * PKG_REC));
      packageIndex.put(packageNames[i], i);
    }
  }

  // ---- reading

  /** The name of the JAR as a module, if the index records one. */
  public String moduleName() { return moduleRef < 0 ? null : string(moduleRef); }

  public int packageCount() { return nPackages; }
  public int entryCount() { return nEntries; }
  public String packageName(int pkg) { return packageNames[pkg]; }

  /** The index of a package given its dotted name, or -1. */
  public int packageIndex(String dotted) {
    Integer i = packageIndex.get(dotted);
    return i == null ? -1 : i;
  }

  public int[] subpackages(int pkg) {
    int[][] c = children;
    if (c == null) {
      int[] counts = new int[nPackages];
      for (int i = 0; i < nPackages; i++) { int p = parent(i); if (p >= 0) counts[p]++; }
      c = new int[nPackages][];
      for (int i = 0; i < nPackages; i++) c[i] = new int[counts[i]];
      Arrays.fill(counts, 0);
      for (int i = 0; i < nPackages; i++) { int p = parent(i); if (p >= 0) c[p][counts[p]++] = i; }
      children = c;
    }
    return c[pkg];
  }

  public int parent(int pkg) { return buf.getInt(offPackages + pkg * PKG_REC + 12); }
  public int firstEntry(int pkg) { return buf.getInt(offPackages + pkg * PKG_REC + 4); }
  public int entryCount(int pkg) { return buf.getInt(offPackages + pkg * PKG_REC + 8); }

  /** The file name of an entry, without its package. */
  public String entryName(int entry) { return string(buf.getInt(offEntries + entry * ENT_REC)); }
  public byte kind(int entry) { return (byte) (buf.getInt(offEntries + entry * ENT_REC + 20) >>> 8); }
  public int size(int entry) { return buf.getInt(offEntries + entry * ENT_REC + 16); }

  /** Whether an entry is a class file. */
  public boolean isClass(int entry) {
    byte k = kind(entry);
    return k != OTHER && k != JAVA_SOURCE && k != TASTY_FILE;
  }

  /** Whether a package has a `.tasty` file. */
  public boolean hasTasty(int pkg) {
    byte known = hasTasty[pkg];
    if (known == 0) {
      known = 1;
      int first = firstEntry(pkg), n = entryCount(pkg);
      for (int e = first; e < first + n && known == 1; e++) if (kind(e) == TASTY_FILE) known = 2;
      hasTasty[pkg] = known;
    }
    return known == 2;
  }

  /** The entry of a package with the given file name, or -1. */
  public int findEntry(int pkg, String fileName) { return findEntry(pkg, fileName, ""); }

  /** The entry of a package whose file name is `base` followed by `extension`, or -1. */
  public int findEntry(int pkg, String base, String extension) {
    int baseLen = base.length(), keyLen = baseLen + extension.length();
    // An ASCII name is compared with the bytes of the index as it is, without encoding it.
    for (int i = 0; i < keyLen; i++)
      if ((i < baseLen ? base.charAt(i) : extension.charAt(i - baseLen)) >= 0x80)
        return findEntry(pkg, (base + extension).getBytes(StandardCharsets.UTF_8));
    int lo = firstEntry(pkg), hi = lo + entryCount(pkg) - 1;
    while (lo <= hi) {
      int mid = (lo + hi) >>> 1;
      int at = offStrings + buf.getInt(offEntries + mid * ENT_REC);
      int len = buf.getShort(at) & 0xffff;
      int n = Math.min(len, keyLen), c = 0;
      for (int i = 0; i < n && c == 0; i++)
        c = (buf.get(at + 2 + i) & 0xff) - (i < baseLen ? base.charAt(i) : extension.charAt(i - baseLen));
      if (c == 0) c = len - keyLen;
      if (c == 0) return mid;
      if (c < 0) lo = mid + 1; else hi = mid - 1;
    }
    return -1;
  }

  private int findEntry(int pkg, byte[] key) {
    int lo = firstEntry(pkg), hi = lo + entryCount(pkg) - 1;
    while (lo <= hi) {
      int mid = (lo + hi) >>> 1;
      int c = compare(buf.getInt(offEntries + mid * ENT_REC), key);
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
    } catch (java.util.zip.DataFormatException e) {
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

  @Override public synchronized void close() throws IOException {
    if (channel != null) { channel.close(); channel = null; }
  }

  private String string(int ref) {
    int at = offStrings + ref;
    int len = buf.getShort(at) & 0xffff;
    byte[] bytes = new byte[len];
    buf.get(at + 2, bytes);
    return new String(bytes, StandardCharsets.UTF_8);
  }

  private int compare(int ref, byte[] key) {
    int at = offStrings + ref;
    int len = buf.getShort(at) & 0xffff;
    int n = Math.min(len, key.length);
    for (int i = 0; i < n; i++) {
      int c = (buf.get(at + 2 + i) & 0xff) - (key[i] & 0xff);
      if (c != 0) return c;
    }
    return len - key.length;
  }

  // ---- opening and writing

  /** The index of a JAR, read from the cache directory if one is there for the JAR as it is now, and written there
   *  otherwise. Null if the JAR cannot be indexed (zip64).
   */
  public static JarIndex open(Path jar, Path cacheDir, boolean scanKinds) throws IOException {
    return open(jar, cacheDir, scanKinds, null);
  }

  /** As `open`, for a JAR of the module path.
   *
   *  @param moduleNamer what the JAR is called as a module, or null if it cannot be one. It is asked when the index
   *                     is written, and the index records the answer.
   */
  public static JarIndex open(Path jar, Path cacheDir, boolean scanKinds, java.util.function.Function<Path, String> moduleNamer) throws IOException {
    BasicFileAttributes attrs = Files.readAttributes(jar, BasicFileAttributes.class);
    Path file = cacheDir.resolve(key(jar) + ".sjix");
    if (Files.exists(file)) {
      ByteBuffer b = map(file);
      if (b.capacity() >= HEADER && b.getInt(0) == MAGIC && b.getInt(4) == VERSION
          && b.getLong(8) == attrs.size() && b.getLong(16) == attrs.lastModifiedTime().toMillis()
          && (moduleNamer == null || (b.getInt(24) & MODULE_NAMED) != 0))
        return new JarIndex(jar, b);
    }
    byte[] bytes = build(jar, attrs, scanKinds, moduleNamer);
    if (bytes == null) return null;
    Files.createDirectories(cacheDir);
    Path tmp = Files.createTempFile(cacheDir, "sjix", ".tmp");
    Files.write(tmp, bytes);
    Files.move(tmp, file, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
    return new JarIndex(jar, map(file));
  }

  private static ByteBuffer map(Path file) throws IOException {
    try (FileChannel ch = FileChannel.open(file, StandardOpenOption.READ)) {
      return ch.map(FileChannel.MapMode.READ_ONLY, 0, ch.size()).order(ByteOrder.LITTLE_ENDIAN);
    }
  }

  private static String key(Path jar) {
    try {
      byte[] d = MessageDigest.getInstance("SHA-1").digest(jar.toAbsolutePath().toString().getBytes(StandardCharsets.UTF_8));
      return HexFormat.of().formatHex(d, 0, 12);
    } catch (java.security.NoSuchAlgorithmException e) {
      throw new IllegalStateException(e);
    }
  }

  private record Entry(byte[] name, long loc, int csize, int size, int method, byte kind) {}

  private static byte[] build(Path jar, BasicFileAttributes attrs, boolean scanKinds, java.util.function.Function<Path, String> moduleNamer) throws IOException {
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
      for (int p = 0; p + 46 <= cenSize && cen.getInt(p) == 0x02014b50; ) {
        int method = cen.getShort(p + 10) & 0xffff;
        long csize = cen.getInt(p + 20) & 0xffffffffL, size = cen.getInt(p + 24) & 0xffffffffL, loc = cen.getInt(p + 42) & 0xffffffffL;
        int nameLen = cen.getShort(p + 28) & 0xffff, extraLen = cen.getShort(p + 30) & 0xffff, commentLen = cen.getShort(p + 32) & 0xffff;
        if (csize == 0xffffffffL || size == 0xffffffffL || loc == 0xffffffffL || size > Integer.MAX_VALUE) return null;
        String name = new String(cen.array(), p + 46, nameLen, StandardCharsets.UTF_8);
        if (!name.endsWith("/")) {
          if (name.startsWith("META-INF/versions/")) flags |= MULTI_RELEASE;
          int slash = name.lastIndexOf('/');
          String pkg = slash < 0 ? "" : name.substring(0, slash).replace('/', '.');
          String simple = name.substring(slash + 1);
          byte kind = OTHER;
          if (simple.endsWith(".class")) kind = scanKinds ? classKind(ch, loc, (int) csize, (int) size, method) : CLASS_UNSCANNED;
          else if (simple.endsWith(".java")) kind = JAVA_SOURCE;
          else if (simple.endsWith(".tasty")) kind = TASTY_FILE;
          packages.computeIfAbsent(pkg, k -> new ArrayList<>())
              .add(new Entry(simple.getBytes(StandardCharsets.UTF_8), loc, (int) csize, (int) size, method, kind));
        }
        p += 46 + nameLen + extraLen + commentLen;
      }
      for (String pkg : new ArrayList<>(packages.keySet()))
        for (int dot = pkg.lastIndexOf('.'); dot > 0; dot = pkg.lastIndexOf('.', dot - 1))
          packages.putIfAbsent(pkg.substring(0, dot), new ArrayList<>());

      List<String> names = new ArrayList<>(packages.keySet());
      Map<String, Integer> indexOf = new HashMap<>();
      for (int i = 0; i < names.size(); i++) indexOf.put(names.get(i), i);
      int nEntries = 0;
      for (List<Entry> es : packages.values()) { es.sort((a, b) -> Arrays.compareUnsigned(a.name, b.name)); nEntries += es.size(); }

      java.io.ByteArrayOutputStream strings = new java.io.ByteArrayOutputStream();
      int moduleRef = -1;
      if (moduleNamer != null) {
        flags |= MODULE_NAMED;
        String moduleName = moduleNamer.apply(jar);
        if (moduleName != null) moduleRef = intern(strings, moduleName.getBytes(StandardCharsets.UTF_8));
      }
      int offPackages = HEADER, offEntries = offPackages + names.size() * PKG_REC, offStrings = offEntries + nEntries * ENT_REC;
      ByteBuffer tables = ByteBuffer.allocate(offStrings).order(ByteOrder.LITTLE_ENDIAN);
      tables.putInt(MAGIC).putInt(VERSION).putLong(attrs.size()).putLong(attrs.lastModifiedTime().toMillis())
          .putInt(flags).putInt(names.size()).putInt(nEntries).putInt(offPackages).putInt(offEntries).putInt(offStrings).putInt(moduleRef);
      int entry = 0;
      for (String pkg : names) {
        List<Entry> es = packages.get(pkg);
        int dot = pkg.lastIndexOf('.');
        int parent = pkg.isEmpty() ? -1 : indexOf.get(dot < 0 ? "" : pkg.substring(0, dot));
        tables.putInt(intern(strings, pkg.getBytes(StandardCharsets.UTF_8))).putInt(entry).putInt(es.size()).putInt(parent);
        entry += es.size();
      }
      for (String pkg : names)
        for (Entry e : packages.get(pkg))
          tables.putInt(intern(strings, e.name)).putLong(e.loc).putInt(e.csize).putInt(e.size).putInt((e.kind & 0xff) << 8 | e.method);
      byte[] out = Arrays.copyOf(tables.array(), offStrings + strings.size());
      System.arraycopy(strings.toByteArray(), 0, out, offStrings, strings.size());
      return out;
    }
  }

  private static int intern(java.io.ByteArrayOutputStream strings, byte[] s) {
    int ref = strings.size();
    strings.write(s.length & 0xff);
    strings.write(s.length >>> 8);
    strings.write(s, 0, s.length);
    return ref;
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
      } catch (java.util.zip.DataFormatException e) {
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
          case 1 -> {
            int len = (b[p + 1] & 0xff) << 8 | (b[p + 2] & 0xff);
            if (len == 5 && b[p + 3] == 'S' && b[p + 4] == 'c' && b[p + 5] == 'a' && b[p + 6] == 'l' && b[p + 7] == 'a') scala = true;
            else if (len == 5 && b[p + 3] == 'T' && b[p + 4] == 'A' && b[p + 5] == 'S' && b[p + 6] == 'T' && b[p + 7] == 'Y') tasty = true;
            else if (len == 8 && b[p + 3] == 'S' && b[p + 4] == 'c' && b[p + 5] == 'a' && b[p + 6] == 'l' && b[p + 7] == 'a' && b[p + 8] == 'S' && b[p + 9] == 'i' && b[p + 10] == 'g') sig = true;
            p += 3 + len;
          }
          case 3, 4, 9, 10, 11, 12, 17, 18 -> p += 5;
          case 5, 6 -> { p += 9; i++; }
          case 7, 8, 16, 19, 20 -> p += 3;
          case 15 -> p += 4;
          default -> { return JAVA_CLASS; }
        }
      }
    } catch (ArrayIndexOutOfBoundsException e) {
      return JAVA_CLASS;
    }
    return tasty ? TASTY_CLASS : sig ? SCALA2_PICKLE : scala ? SCALA_MARKER : JAVA_CLASS;
  }
}
