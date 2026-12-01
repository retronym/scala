package scala.tools.nsc.doc.html

import java.nio.file.{Files, Path}

import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import org.junit.Assert._
import org.junit.Test

import scala.jdk.CollectionConverters._
import scala.tools.nsc.ScalaDoc
import scala.tools.nsc.doc.base.HtmlSanitizer._

class HtmlSanitizerTest {
  private def kept(tag: String) = sanitize(tag).map(_.html)

  @Test def keepsAllowedTagsRewritten(): Unit = {
    assertEquals(Some("""<a href="../b.html?x=1&amp;y=2#f">"""), kept("""<a href='../b.html?x=1&y=2#f'>"""))
    assertEquals(Some("""<img src="https://example.com/a.png" alt="kept">"""), kept("""<img src='https://example.com/a.png' alt=kept>"""))
    assertEquals(Some("""<span class="badge badge-red">"""), kept("""<span class="badge badge-red">"""))
    assertEquals(Some("""<td style="padding:4px 8px" colspan="2">"""), kept("""<td style="padding:4px 8px" COLSPAN=2>"""))
    assertEquals(Some("""<b title="a &quot;b&quot; &lt;c&gt;">"""), kept("""<b title='a "b" <c>'>"""))
    assertEquals(Some("<br>"), kept("<br/>"))
    assertEquals(Some("</b>"), kept("</b >"))
    assertEquals(Some("&lt;"), kept("&lt;"))
  }

  @Test def showsOtherTagsAsText(): Unit = List(
    "<B>", "<A href='x'>", "</br>", "<b/onclick=x>", "<b onclick=x>", """<b title="a"title="b">""",
    "<b title>", """<b title="x" title="y">""", "</b title=x>", "<script>", "<div>",
    """<a href="javascript:x">""", """<a href="jav&#x61;script:x">""", """<a href="jav&#97script:x">""",
    """<a href="java&Tab;script:x">""", """<a href="javascript&colon;x">""", """<a href=" &#14;javascript:x">""",
    """<a href="data:text/html,x">""", """<a href="jar:https://x!/">""", """<a href="x.html" target="_top">""",
    """<span class="diagram-container full-screen">""", """<span style="position:fixed">""",
    """<span style="color:red;position:fixed">""", """<span style="color:red&#59;position&#58;fixed">""",
    """<span style="background-color:url(x)">""", """<span style="color:red\3b position:fixed">""",
    """<span style="width:expression(x)">""", """<span style="color:red !important">""",
  ).foreach(tag => assertEquals(tag, None, kept(tag)))

  @Test def urls(): Unit = {
    List("https://x", "HTTP://x", "mailto:a@b", "../a.html", "a.html?x=a:b", "#frag", "//host/p", "", " https://x ")
      .foreach(u => assertTrue(u, isSafeUrl(u)))
    List("javascript:x", "JavaScript:x", " javascript:x", "\u0001javascript:x", "java\tscript:x", "java\nscript:x",
      "vbscript:x", "data:text/html,x", "jar:x", "a:b/c", "\u0000:x")
      .foreach(u => assertFalse(u, isSafeUrl(u)))
  }

  // Generated pages, read back by a browser-grade parser

  /** HTML in doc comments that may run script, load content, or escape the comment. */
  private val payloads = List(
    "<script>alert(1)</script>",
    "<img src=x onerror=alert(1)>",
    """<img src="x"/onerror=alert(1)>""",
    "<img src=x/onerror=alert(1)>",
    """<img src="x"onerror=alert(1)>""",
    "<svg onload=alert(1)>",
    """<a href="javascript:alert(1)">x</a>""",
    """<a href="jav&#x61;script:alert(1)">x</a>""",
    """<a href="jav&#97script:alert(1)">x</a>""",
    """<a href="java&Tab;script:alert(1)">x</a>""",
    "<a href=\"java\tscript:alert(1)\">x</a>",
    """<a href=" &#14; javascript:alert(1)">x</a>""",
    """<a href="javascript&colon;alert(1)">x</a>""",
    "<a href='javascript:alert(1)'>x</a>",
    "<a href=javascript:alert(1)>x</a>",
    """<a HREF="JaVaScRiPt:alert(1)">x</a>""",
    """<a href="data:text/html,<script>alert(1)</script>">x</a>""",
    """<a href="vbscript:msgbox(1)">x</a>""",
    """<a href="https://example.com" onclick="alert(1)">x</a>""",
    """<a href="https://example.com" style="position:fixed">x</a>""",
    """<a href="x.html" target="_top">x</a>""",
    """<b title=">"><img src=x onerror=alert(1)>""",
    """<b title='"><img src=x onerror=alert(1)>'>t</b>""",
    """<span style="background-image:url(javascript:alert(1))">x</span>""",
    """<span style="width:expression(alert(1))">x</span>""",
    """<span style="color:red;position:fixed">x</span>""",
    """<span style="color:red&#59;position&#58;fixed">x</span>""",
    """<span style="color:red\3b position\3a fixed">x</span>""",
    """<span class="diagram-container full-screen">x</span>""",
    """<table class="diagram-container full-screen"><tr><td>x</td></tr></table>""",
    "<b><i>unclosed",
    "</b></td></tr></table></div></li></ol></span>",
    """<iframe src="https://example.com"></iframe>""",
    """<form action="javascript:alert(1)"><input type=submit></form>""",
    """<object data="javascript:alert(1)"></object>""",
    "<!--><img src=x onerror=alert(1)>-->",
    "<b <img src=x onerror=alert(1)>>",
    "<<b>img src=x onerror=alert(1)>",
    "\u000E<img src=x onerror=alert(1)>\u000E",
    "<pre><img src=x onerror=alert(1)></pre>",
    "<code><script>alert(1)</script></code>",
    "<math><mtext><table><mglyph><style><img src=x onerror=alert(1)>",
    """<noscript><p title="</noscript><img src=x onerror=alert(1)>">""",
    "<textarea><img src=x onerror=alert(1)></textarea>",
    "'<a b=' x' onmouseover=alert(1) c='",
    """"<a b=" x" onmouseover=alert(1) c="""",
    "[[javascript:alert(1)]]",
    "[[javascript:alert(1) t]]",
    "[[data:text/html,x]]",
    "[[jar:https://x!/ t]]",
  )

  /** Ways a payload can sit in a comment. `@param` and `}}}` cut a comment into separately parsed parts. */
  private val contexts: List[String => String] = List(
    p => p,
    p => s"<b>$p</b>",
    p => s"<b><i>$p</i></b>",
    p => s"`$p`",
    p => s"{@code $p}",
    p => s"{{{\n * $p\n * }}}",
    p => s"<pre>\n * $p\n * </pre>",
    p => s"""<b title="\n * @param x "$p""",
    p => s"""{{{\n * <b title="}}}"$p""",
    p => s"""<span title="$p">t</span>""",
    p => s"""<a href="$p">t</a>""",
    p => s"""<span style="$p">t</span>""",
    p => s"[[$p]]",
    p => s" - $p\n * - item",
  )

  private def scaladoc(source: String): Path = {
    val dir = Files.createTempDirectory("html-sanitizer")
    val file = dir.resolve("V.scala")
    Files.writeString(file, source)
    val out = Files.createDirectories(dir.resolve("doc"))
    assertTrue(new ScalaDoc().process(Array("-usejavacp", "-d", out.toString, file.toString)))
    out
  }

  /** Classes Scaladoc itself puts inside comments, and those a comment may use. */
  private val commentClasses = Set("lit", "kw", "cmt", "num", "std", "ano", "extype", "extmbr", "badge", "badge-red",
    "doctbl", "doctbl-left", "doctbl-center", "doctbl-right")

  private val unsafeElements = Set("script", "style", "iframe", "frame", "object", "embed", "form", "input",
    "textarea", "button", "select", "svg", "math", "link", "meta", "base", "template", "noscript", "video", "audio")

  private val urlAttrs = List("href", "src", "action", "formaction", "data", "background", "poster", "xlink:href")
  private val Scheme = """([a-zA-Z][a-zA-Z0-9+.-]*):.*""".r

  /** What makes the element `e`, inside a comment, unsafe. */
  private def problems(e: Element): List[String] = {
    val urls = urlAttrs.filter(e.hasAttr).map(a => a -> e.attr(a).trim.filterNot("\t\n\r".contains(_))).collect {
      case (a, url @ Scheme(s)) if !Set("http", "https", "ftp", "mailto")(s.toLowerCase) => s"$a=$url"
    }
    val style = e.attr("style").toLowerCase
    (if (unsafeElements(e.normalName)) List(s"element ${e.normalName}") else Nil) ++
      urls ++
      e.classNames.asScala.filterNot(commentClasses).map(c => s"class $c") ++
      List("position", "url", "expression", "@import", "behavior", "binding", "\\").filter(style.contains).map(s => s"style $s")
  }

  @Test def generatedPagesKeepPayloadsInert(): Unit = {
    val cases = for (c <- contexts; p <- payloads) yield c(p.replace("*/", "* /"))
    val members = cases.zipWithIndex.map { case (comment, i) =>
      s"""  /** Summary $i.
         |   *
         |   * $comment
         |   *
         |   * END$i
         |   */
         |  def m$i(x: Int) = x
         |""".stripMargin
    }
    val out = scaladoc(members.mkString("package v\nobject V {\n", "\n", "}\n"))
    val page: Document = Jsoup.parse(out.resolve("v/V$.html").toFile, "UTF-8")

    def where(e: Element) = Option(e.closest("li[name]")).map(_.attr("name")).getOrElse("?")
    val handlers = for {
      e <- page.getAllElements.asScala.toList
      a <- e.attributes.asScala if a.getKey.toLowerCase.startsWith("on")
    } yield s"${where(e)}: ${a.getKey} in ${e.outerHtml.take(200)}"
    val unsafe = for {
      e <- page.select(".cmt").asScala.toList.flatMap(_.getAllElements.asScala.drop(1))
      p <- problems(e)
    } yield s"${where(e)}: $p in ${e.outerHtml.take(200)}"
    // A comment's HTML must not end its container: its last line still belongs to its member.
    val escaped = cases.indices.toList.collect {
      case i if !page.select(s"""li[name="v.V#m$i"] .fullcomment .cmt""").text.contains(s"END$i") => s"v.V#m$i: escapes its member"
    }
    val all = (handlers ++ unsafe ++ escaped).distinct
    def source(found: String) = """v\.V#m(\d+)""".r.findFirstMatchIn(found).fold("")(m => s"\n    from: ${cases(m.group(1).toInt)}")
    assertTrue(all.map(f => f + source(f)).mkString(s"${all.size} problems:\n  ", "\n  ", ""), all.isEmpty)
  }

  @Test def generatedPagesKeepAllowedHtml(): Unit = {
    val out = scaladoc(
      """package v
        |object V {
        |  /** <a href="https://example.com/?x=1&y=2">abs</a> <a href="../b.html#f">rel</a> [[https://example.com/w wiki]]
        |    * <img src="https://example.com/a.png" alt="img"> <span class="badge badge-red">badge</span>
        |    * <table style="width:50%"><tr><td style="padding:4px 8px;background-color:#f00;color:#fff">cell</td></tr></table>
        |    * <b><i>bold italic</i></b> a&nbsp;b
        |    */
        |  def m = 1
        |}
        |""".stripMargin)
    val cmt = Jsoup.parse(out.resolve("v/V$.html").toFile, "UTF-8").select("""li[name="v.V#m"]""") // a table ends the comment's paragraph
    def one(css: String) = assertEquals(css, 1, cmt.select(css).size)
    one("""a[href="https://example.com/?x=1&y=2"]""")
    one("""a[href="../b.html#f"]""")
    one("""a[href="https://example.com/w"]""")
    one("""img[src="https://example.com/a.png"][alt=img]""")
    one("span.badge.badge-red")
    one("""table[style="width:50%"] td[style]""")
    one("b > i")
    assertTrue(cmt.html, cmt.html.contains("a&nbsp;b"))
  }
}
