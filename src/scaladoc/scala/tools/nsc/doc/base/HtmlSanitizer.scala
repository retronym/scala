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

package scala.tools.nsc
package doc
package base

import scala.util.matching.Regex

/** Decides which HTML in doc comments is copied into the generated pages.
  *
  * A tag is kept only if its element and each of its attributes are in [[HtmlSanitizer.Policy]], and each value
  * passes the check for its attribute. A kept tag is written out again from the parsed name and checked values,
  * so the browser reads exactly what was checked. Everything else is shown as text.
  */
private[doc] object HtmlSanitizer {

  /** The check an attribute value must pass. */
  sealed abstract class Value
  /** Any text. */
  case object AnyText extends Value
  /** A relative URL, or one whose scheme is in [[UrlSchemes]]. */
  case object Url extends Value
  /** A non-negative number of pixels or a percentage, as in `width="50%"`. */
  case object Length extends Value
  /** One of the given keywords, or for `multi`, a space-separated list of them. */
  final case class OneOf(keywords: Set[String], multi: Boolean = false) extends Value
  /** CSS declarations, each with a property in `properties` and a value passing its check. */
  final case class Css(properties: Map[String, CssValue]) extends Value

  /** The check a CSS property value must pass. */
  sealed abstract class CssValue(val pattern: Regex)
  case object CssColor   extends CssValue("""#\p{XDigit}{3,8}|[a-zA-Z]+""".r)
  case object CssLengths extends CssValue("""(?:(?:\d+(?:\.\d+)?(?:px|em|rem|ex|ch|pt|%)?|auto)\s*){1,4}""".r)
  case object CssWords   extends CssValue("""[a-zA-Z-]+(?:\s+[a-zA-Z-]+)*""".r)
  case object CssBorder  extends CssValue("""[\w#.%-]+(?:\s+[\w#.%-]+)*""".r)
  case object CssFonts   extends CssValue("""[\w -]+(?:,[\w -]+)*""".r)

  val UrlSchemes = Set("http", "https", "ftp", "mailto")

  private val style = Css(Map(
    "color"            -> CssColor,
    "background-color" -> CssColor,
    "border"           -> CssBorder,
    "border-collapse"  -> CssWords,
    "width"            -> CssLengths,
    "height"           -> CssLengths,
    "padding"          -> CssLengths,
    "text-align"       -> CssWords,
    "vertical-align"   -> CssWords,
    "white-space"      -> CssWords,
    "text-decoration"  -> CssWords,
    "font-family"      -> CssFonts,
    "font-size"        -> CssLengths,
    "font-style"       -> CssWords,
    "font-weight"      -> CssWords,
  ))

  /** Classes styled for use in doc comments. Others could pull in Scaladoc's layout or script. */
  private val classes = OneOf(Set("badge", "badge-red"), multi = true)

  private val align  = OneOf(Set("left", "center", "right", "justify"))
  private val valign = OneOf(Set("top", "middle", "bottom", "baseline"))
  private val cell   = Map("align" -> align, "valign" -> valign, "width" -> Length, "height" -> Length)

  private val global: Map[String, Value] = Map("title" -> AnyText, "class" -> classes, "style" -> style)

  /** The elements that may be kept, and the attributes each may carry in addition to `global`. */
  val Policy: Map[String, Map[String, Value]] = Map[String, Map[String, Value]](
    "a"          -> Map("href" -> Url, "target" -> OneOf(Set("_blank"))),
    "area"       -> Map("href" -> Url, "alt" -> AnyText),
    "img"        -> Map("src" -> Url, "alt" -> AnyText, "width" -> Length, "height" -> Length, "border" -> Length, "align" -> align),
    "table"      -> Map("width" -> Length, "border" -> Length, "align" -> align),
    "caption"    -> Map("align" -> align),
    "col"        -> cell,
    "colgroup"   -> cell,
    "thead"      -> cell,
    "tbody"      -> cell,
    "tfoot"      -> cell,
    "tr"         -> cell,
    "td"         -> (cell ++ Map("colspan" -> Length, "rowspan" -> Length)),
    "th"         -> (cell ++ Map("colspan" -> Length, "rowspan" -> Length)),
  ).++(List(
    "abbr", "acronym", "address", "b", "bdo", "big", "blockquote", "br", "cite", "code", "dd", "del", "dfn", "em",
    "hr", "i", "ins", "kbd", "label", "legend", "pre", "q", "samp", "small", "span", "strong", "sub", "sup", "tt", "var",
  ).map(_ -> Map.empty[String, Value])).map { case (name, attrs) => name -> (global ++ attrs) }

  /** Elements without content or end tag. */
  val VoidElements = Set("area", "br", "col", "hr", "img")

  /** A piece of HTML that may be kept, written out again. */
  sealed abstract class Token { def html: String }
  final case class Entity(html: String) extends Token
  final case class Open(name: String, html: String) extends Token { def isVoid = VoidElements(name) }
  final case class Close(name: String) extends Token { def html = s"</$name>" }

  private val entity = raw"&(?:[a-zA-Z]\w*|#\d+|#[xX]\p{XDigit}+);"
  private val unquoted = raw"""[^\s"'=<>`]+"""
  private val attribute = raw"""([^\s"'<>/=]+)(?:\s*=\s*("[^"]*"|'[^']*'|$unquoted))?"""

  /** Where the comment may contain a tag to keep. Lower case only, so that `List<A>` is not a link. */
  val Candidate: Regex = {
    val names = Policy.keys.toList.sortBy(-_.length).mkString("|")
    raw"""$entity|</?(?:$names)(?=[\s/>])(?:"[^"]*"|'[^']*'|[^"'<>])*>""".r
  }

  private val EntityToken = entity.r
  private val OpenTag     = raw"""<([a-z][a-z0-9]*)((?:\s+$attribute)*)\s*/?>""".r
  private val CloseTag    = raw"""</([a-z][a-z0-9]*)\s*>""".r
  private val Attribute   = attribute.r

  /** The tag or entity `s` as it may be written into the page, or `None` if it must be shown as text. */
  def sanitize(s: String): Option[Token] = s match {
    case EntityToken() => Some(Entity(s))
    case CloseTag(name) if Policy.contains(name) && !VoidElements(name) => Some(Close(name))
    case OpenTag(name, attrs, _*) if Policy.contains(name) =>
      val allowed = Policy(name)
      val checked = Attribute.findAllMatchIn(attrs).map { m =>
        val attr = m.group(1).toLowerCase
        for {
          raw   <- Option(m.group(2))
          check <- allowed.get(attr)
          value <- checkValue(check, unquote(raw))
        } yield (attr, value)
      }.toList
      val names = checked.flatten.map(_._1)
      if (checked.exists(_.isEmpty) || names.distinct.size != names.size) None
      else {
        val attrHtml = checked.flatten.map { case (a, v) => s""" $a="$v"""" }.mkString
        Some(Open(name, s"<$name$attrHtml>"))
      }
    case _ => None
  }

  private def unquote(v: String) =
    if (v.length >= 2 && (v.head == '"' || v.head == '\'') && v.last == v.head) v.substring(1, v.length - 1) else v

  /** The attribute value to write between double quotes, or `None` if `raw` fails `check`. */
  private def checkValue(check: Value, raw: String): Option[String] = check match {
    // The browser decodes this text itself, and no character reference can end a quoted attribute.
    case AnyText => Some(raw.replace("\"", "&quot;").replace("<", "&lt;").replace(">", "&gt;"))
    case _ =>
      decode(raw).flatMap { v =>
        val ok = check match {
          case Url                => isSafeUrl(v)
          case Length             => v.matches("""\d+%?""")
          case OneOf(kws, multi)  => if (multi) v.trim.split("\\s+").forall(kws) else kws(v)
          case Css(properties)    => checkCss(properties, v)
          case AnyText            => true
        }
        if (ok) Some(escapeAttr(v)) else None
      }
  }

  private def escapeAttr(v: String) =
    v.replace("&", "&amp;").replace("\"", "&quot;").replace("<", "&lt;").replace(">", "&gt;")

  private val CharRef = """&(?:#(\d+)|#[xX](\p{XDigit}+)|(amp|lt|gt|quot|apos));?""".r
  private val named   = Map("amp" -> "&", "lt" -> "<", "gt" -> ">", "quot" -> "\"", "apos" -> "'")

  /** Decodes the character references a browser would decode in `v`. `None` if `v` has one this does not know. */
  private def decode(v: String): Option[String] = {
    val decoded = CharRef.replaceAllIn(v, m => Regex.quoteReplacement(
      if (m.group(3) != null) named(m.group(3))
      else {
        val cp = if (m.group(1) != null) BigInt(m.group(1)) else BigInt(m.group(2), 16)
        if (cp > 0 && cp <= Character.MAX_CODE_POINT) new String(Character.toChars(cp.toInt)) else "�"
      }))
    // An unknown named reference could decode to a character that changes a scheme or a CSS declaration.
    if (raw"&[a-zA-Z]\w*;".r.findFirstIn(CharRef.replaceAllIn(v, "")).isDefined) None else Some(decoded)
  }

  private val Scheme = """([a-zA-Z][a-zA-Z0-9+.-]*):.*""".r

  /** Whether following `url` cannot run script: it is relative, or its scheme is in [[UrlSchemes]].
    * Like a browser, this ignores surrounding spaces and controls, and tabs and newlines anywhere. */
  def isSafeUrl(url: String): Boolean = {
    val normalized = url.dropWhile(_ <= ' ').reverse.dropWhile(_ <= ' ').reverse.filterNot("\t\n\r".contains(_))
    normalized match {
      case Scheme(scheme) => UrlSchemes(scheme.toLowerCase)
      case _              => !normalized.takeWhile(c => !"/?#".contains(c)).exists(c => c == ':' || c < ' ')
    }
  }

  private def checkCss(properties: Map[String, CssValue], v: String): Boolean =
    !v.exists("""\()"'<>&/*@!""".contains(_)) &&
      v.split(';').iterator.map(_.trim).filter(_.nonEmpty).forall { decl =>
        decl.split(':') match {
          case Array(p, value) => properties.get(p.trim.toLowerCase).exists(_.pattern.matches(value.trim))
          case _               => false
        }
      }
}
