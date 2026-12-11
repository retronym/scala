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

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.Closeable;
import java.io.IOException;
import java.io.InputStream;
import java.net.MalformedURLException;
import java.net.URL;
import java.net.URLClassLoader;
import java.security.CodeSource;
import java.security.SecureClassLoader;
import java.security.cert.Certificate;
import java.util.*;

/** Loads classes and resources from a class path through the indexes of its JARs.
 *
 *  A `URLClassLoader` opens the JARs of its class path in order until it finds what it is asked for, and all of them
 *  for what none has. Over thousands of JARs that is most of the cost of expanding a macro. An index says whether its
 *  JAR has a file, so a JAR is opened only to read one.
 *
 *  An entry is a `JarIndex`, which this loader closes, or the `URL` of an entry that has no index.
 */
public final class IndexedClassLoader extends SecureClassLoader implements Closeable {
  private final Object[] classPath;
  // For the entries that have no index, each on its own so that the order of the class path holds.
  private final Map<Object, URLClassLoader> unindexed = new HashMap<>();

  public IndexedClassLoader(Object[] classPath, ClassLoader parent) {
    super(parent);
    this.classPath = classPath;
  }

  private synchronized URLClassLoader unindexed(Object entry) {
    URLClassLoader l = unindexed.get(entry);
    if (l == null) {
      l = new URLClassLoader(new URL[] { (URL) entry }, null);
      unindexed.put(entry, l);
    }
    return l;
  }

  // The entry of an index for a resource name, or -1.
  private static int find(JarIndex index, String name) {
    int slash = name.lastIndexOf('/');
    int pkg = slash < 0 ? JarIndex.ROOT : index.packageIndex(name.substring(0, slash).replace('/', '.'));
    return pkg < 0 ? -1 : index.findEntry(pkg, name.substring(slash + 1));
  }

  private static URL url(JarIndex index, String name) {
    try {
      return new URL("jar:" + index.jar.toUri() + "!/" + name);
    } catch (MalformedURLException e) {
      throw new IllegalArgumentException(e);
    }
  }

  // The bytes of the first entry of the class path that has the file, and where they came from, or null.
  private Object[] read(String file) throws IOException {
    for (Object entry : classPath) {
      if (entry instanceof JarIndex) {
        JarIndex index = (JarIndex) entry;
        int e = find(index, file);
        if (e >= 0) return new Object[] { index.read(e), index.jar.toUri().toURL() };
      } else {
        URLClassLoader l = unindexed(entry);
        try (InputStream in = l.getResourceAsStream(file)) {
          if (in != null) {
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            byte[] buffer = new byte[8192];
            for (int n = in.read(buffer); n >= 0; n = in.read(buffer)) out.write(buffer, 0, n);
            return new Object[] { out.toByteArray(), entry };
          }
        }
      }
    }
    return null;
  }

  @Override protected Class<?> findClass(String name) throws ClassNotFoundException {
    Object[] found;
    try {
      found = read(name.replace('.', '/') + ".class");
    } catch (IOException e) {
      throw new ClassNotFoundException(name, e);
    }
    if (found == null) throw new ClassNotFoundException(name);
    byte[] bytes = (byte[]) found[0];
    int dot = name.lastIndexOf('.');
    if (dot > 0 && getPackage(name.substring(0, dot)) == null)
      try { definePackage(name.substring(0, dot), null, null, null, null, null, null, null); } catch (IllegalArgumentException raced) { /* defined meanwhile */ }
    return defineClass(name, bytes, 0, bytes.length, new CodeSource((URL) found[1], (Certificate[]) null));
  }

  @Override protected URL findResource(String name) {
    for (Object entry : classPath) {
      URL found = entry instanceof JarIndex ? (find((JarIndex) entry, name) >= 0 ? url((JarIndex) entry, name) : null) : unindexed(entry).findResource(name);
      if (found != null) return found;
    }
    return null;
  }

  @Override protected Enumeration<URL> findResources(String name) throws IOException {
    List<URL> found = new ArrayList<>();
    for (Object entry : classPath) {
      if (entry instanceof JarIndex) {
        if (find((JarIndex) entry, name) >= 0) found.add(url((JarIndex) entry, name));
      } else found.addAll(Collections.list(unindexed(entry).findResources(name)));
    }
    return Collections.enumeration(found);
  }

  /** Read through the index, where a `jar:` URL would leave the JAR open in the cache of the JDK. */
  @Override public InputStream getResourceAsStream(String name) {
    ClassLoader parent = getParent();
    InputStream fromParent = parent == null ? ClassLoader.getSystemResourceAsStream(name) : parent.getResourceAsStream(name);
    if (fromParent != null) return fromParent;
    try {
      Object[] found = read(name);
      return found == null ? null : new ByteArrayInputStream((byte[]) found[0]);
    } catch (IOException e) {
      return null;
    }
  }

  @Override public synchronized void close() throws IOException {
    for (Object entry : classPath) if (entry instanceof JarIndex) ((JarIndex) entry).close();
    for (URLClassLoader l : unindexed.values()) l.close();
    unindexed.clear();
  }

  static { ClassLoader.registerAsParallelCapable(); }
}
