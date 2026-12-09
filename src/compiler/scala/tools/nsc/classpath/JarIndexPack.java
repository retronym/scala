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
import java.nio.channels.FileLock;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.nio.file.attribute.BasicFileAttributes;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HashMap;

/** The indexes of the JARs of a class path in one file, so that a compiler that starts cold opens and maps one file
 *  rather than one per JAR.
 *
 *  The file only grows. An index is added after the indexes that are there, and the index of a JAR that has changed
 *  is added again; the last one for a JAR is the one that is read. A record is `length, 0, key (16 bytes)` and the
 *  index, padded to 8 bytes. Its length is written after its content, so a record with a length is whole, and a reader
 *  stops at the first record without one.
 *
 *  Limits of this version: the file is mapped as one buffer, so it holds at most 2 GB of indexes, and nothing removes
 *  the indexes of JARs that are gone.
 */
public final class JarIndexPack implements AutoCloseable {
  private static final int MAGIC = 0x4b504a53; // "SJPK"
  private static final int FILE_HEADER = 8, RECORD_HEADER = 24;

  private static final class Key {
    final long a, b;
    Key(long a, long b) { this.a = a; this.b = b; }
    @Override public boolean equals(Object o) { return o instanceof Key && ((Key) o).a == a && ((Key) o).b == b; }
    @Override public int hashCode() { return (int) (a ^ (a >>> 32)); }
  }

  private final Path file;
  private ByteBuffer buf;
  // Where the records read so far end.
  private int end = FILE_HEADER;
  // Position and length of the last index of each JAR.
  private final HashMap<Key, long[]> indexes = new HashMap<>();

  private JarIndexPack(Path file) { this.file = file; }

  /** The pack of a directory of indexes. */
  public static JarIndexPack open(Path directory) throws IOException {
    JarIndexPack pack = new JarIndexPack(directory.resolve("indexes-" + JarIndex.VERSION + ".sjpk"));
    try (FileChannel ch = FileChannel.open(pack.file, StandardOpenOption.READ)) {
      pack.read(ch);
    } catch (NoSuchFileException e) {
      // Written when the first index is added.
    }
    return pack;
  }

  /** The index of a JAR, which is read from the pack if the one there is of the JAR as it is now, and added otherwise.
   *  Null if the JAR cannot be indexed (zip64).
   */
  public JarIndex index(Path jar) throws IOException { return index(jar, (BasicFileAttributes) null); }

  /** As `index(jar)`, for a caller that has just read the attributes of the JAR. */
  public JarIndex index(Path jar, BasicFileAttributes known) throws IOException {
    BasicFileAttributes attrs = known != null ? known : Files.readAttributes(jar, BasicFileAttributes.class);
    return index(jar, key(jar.toAbsolutePath().toString()), attrs);
  }

  /** The index of a JAR whose content is known by a version, such as a hash of it: read from the pack if there is one
   *  for that version, without a look at the JAR, and added otherwise.
   */
  public JarIndex index(Path jar, String version) throws IOException {
    return index(jar, key(jar.toAbsolutePath().toString() + '\0' + version), null);
  }

  // Without attributes, the key says what the index is of.
  private JarIndex index(Path jar, Key key, BasicFileAttributes attrs) throws IOException {
    JarIndex found = lookup(jar, key, attrs);
    if (found != null) return found;
    if (attrs == null) attrs = Files.readAttributes(jar, BasicFileAttributes.class);
    byte[] bytes = JarIndex.build(jar, attrs, false);
    if (bytes == null) return null;
    Files.createDirectories(file.getParent());
    synchronized (this) {
      try (FileChannel ch = FileChannel.open(file, StandardOpenOption.CREATE, StandardOpenOption.READ, StandardOpenOption.WRITE); FileLock lock = ch.lock()) {
        // Another process may have added indexes, this one among them.
        if (buf == null || ch.size() > buf.capacity()) {
          read(ch);
          found = lookup(jar, key, attrs);
          if (found != null) return found;
        }
        if (ch.size() < FILE_HEADER)
          ch.write((ByteBuffer) ByteBuffer.allocate(FILE_HEADER).order(ByteOrder.LITTLE_ENDIAN).putInt(MAGIC).putInt(JarIndex.VERSION).flip(), 0);
        int padded = (bytes.length + 7) & ~7;
        // Ends with the header of the record that is not there yet, which may otherwise be what an interrupted writer left.
        ByteBuffer record = ByteBuffer.allocate(RECORD_HEADER + padded + RECORD_HEADER).order(ByteOrder.LITTLE_ENDIAN);
        record.putInt(0).putInt(0).putLong(key.a).putLong(key.b).put(bytes).position(0);
        ch.write(record, end);
        ch.write((ByteBuffer) ByteBuffer.allocate(4).order(ByteOrder.LITTLE_ENDIAN).putInt(bytes.length).flip(), end);
      }
    }
    // Read from memory: the file is mapped again when an index is looked for and not found.
    return JarIndex.of(jar, ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN), attrs);
  }

  private synchronized JarIndex lookup(Path jar, Key key, BasicFileAttributes attrs) {
    long[] at = indexes.get(key);
    if (at == null) return null;
    ByteBuffer whole = buf.duplicate();
    whole.position((int) at[0]).limit((int) (at[0] + at[1]));
    return JarIndex.of(jar, whole.slice().order(ByteOrder.LITTLE_ENDIAN), attrs);
  }

  // Maps the file as it is now and reads the records added since it was last read.
  private synchronized void read(FileChannel ch) throws IOException {
    long size = ch.size();
    if (size > Integer.MAX_VALUE) throw new IOException(file + " is too large to map");
    if (size < FILE_HEADER) return;
    ByteBuffer b = ch.map(FileChannel.MapMode.READ_ONLY, 0, size).order(ByteOrder.LITTLE_ENDIAN);
    if (b.getInt(0) != MAGIC || b.getInt(4) != JarIndex.VERSION) throw new IOException(file + " is not a pack of JAR indexes of this version");
    buf = b;
    while (end + RECORD_HEADER <= size) {
      int length = b.getInt(end);
      if (length <= 0 || (long) end + RECORD_HEADER + length > size) break;
      indexes.put(new Key(b.getLong(end + 8), b.getLong(end + 16)), new long[] { end + RECORD_HEADER, length });
      end += RECORD_HEADER + ((length + 7) & ~7);
    }
  }

  private static Key key(String of) {
    try {
      ByteBuffer d = ByteBuffer.wrap(MessageDigest.getInstance("SHA-1").digest(of.getBytes(StandardCharsets.UTF_8)));
      return new Key(d.getLong(0), d.getLong(8));
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException(e);
    }
  }

  /** Nothing to release: a mapping lasts until the buffer is collected. */
  @Override public void close() { }
}
