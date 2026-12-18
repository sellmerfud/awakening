//  _          _                _       _   _
// | |    __ _| |__  _   _ _ __(_)_ __ | |_| |__
// | |   / _` | '_ \| | | | '__| | '_ \| __| '_ \
// | |__| (_| | |_) | |_| | |  | | | | | |_| | | |
// |_____\__,_|_.__/ \__, |_|  |_|_| |_|\__|_| |_|
//                   |___/
//     _                _              _
//    / \__      ____ _| | _____ _ __ (_)_ __   __ _
//   / _ \ \ /\ / / _` | |/ / _ \ '_ \| | '_ \ / _` |
//  / ___ \ V  V / (_| |   <  __/ | | | | | | | (_| |
// /_/   \_\_/\_/ \__,_|_|\_\___|_| |_|_|_| |_|\__, |
//                                             |___/
// An scala implementation of the solo AI for the game
// Labyrinth: The Awakening, 2010 - ?, designed by Trevor Bender and
// published by GMT Games.
//
// Copyright (c) 2010-2017 Curt Sellmer
//
// Permission is hereby granted, free of charge, to any person obtaining
// a copy of this software and associated documentation files (the
// "Software"), to deal in the Software without restriction, including
// without limitation the rights to use, copy, modify, merge, publish,
// distribute, sublicense, and/or sell copies of the Software, and to
// permit persons to whom the Software is furnished to do so, subject to
// the following conditions:
//
// The above copyright notice and this permission notice shall be
// included in all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
// EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
// MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
// NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE
// LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION
// OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION
// WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

package awakening

import java.io.{ BufferedReader, InputStreamReader }
import java.nio.charset.StandardCharsets
import scala.collection.mutable

// Support for translating the text displayed by the program.
//
// The English text in the source code is used as the key for each message
// (in the style of GNU gettext).  When a language other than English is
// selected, the message is looked up in the file  /i18n/<language>.po
// found on the class path (src/main/resources/i18n/<language>.po).
// Any message without a translation is displayed in English.
//
// In the source code, wrap any text shown to the user with the `tr`
// interpolator instead of `s`:
//
//    log(tr"Backlash applied to a plot in $target")
//
// The values of interpolated expressions are replaced by numbered
// placeholders {0}, {1}, ... to form the key, so the entry in the .po file
// for the example above is:
//
//    msgid "Backlash applied to a plot in {0}"
//    msgstr "Backlash applicato a un complotto in {0}"
//
// The translation may place the placeholders in any order.
object I18n {

  case class Language(code: String, name: String)

  val English = Language("en", "English")
  val Italian = Language("it", "Italiano")
  val AllLanguages = List(English, Italian)
  val LanguageCodes = AllLanguages.map(_.code)

  private var current: Language = English
  private var translations: Map[String, String] = Map.empty

  def language: Language = current
  def isEnglish: Boolean = current == English
  def isValidLanguage(code: String): Boolean = LanguageCodes.contains(code.trim.toLowerCase)

  // Select the language used to display messages.
  // Returns false if the code is not a supported language.
  def setLanguage(code: String): Boolean = {
    AllLanguages.find(_.code == code.trim.toLowerCase) match {
      case Some(lang) =>
        current = lang
        translations = if (lang == English) Map.empty else loadTranslations(lang.code)
        true
      case None =>
        false
    }
  }

  // Translate a message that contains no placeholders.
  def tr(text: String): String = translations.getOrElse(text, text)

  // Translate a message, substituting the given arguments for its placeholders.
  def trf(key: String, args: Any*): String = substitute(tr(key), args)

  // Translate a noun with the correct singular or plural form.
  // The English plural is used as the key for the plural form.
  def trPlural(num: Int, singular: String, plural: String): String =
    if (num.abs == 1) tr(singular) else tr(plural)

  // Implementation of the `tr` string interpolator.
  // The key is formed by replacing each interpolated value with {0}, {1}, ...
  def interpolate(sc: StringContext, args: Seq[Any]): String = {
    val parts = sc.parts.map(StringContext.processEscapes)
    val key = new StringBuilder(parts.head)
    for ((part, i) <- parts.tail.zipWithIndex)
      key.append(s"{$i}").append(part)
    substitute(tr(key.toString), args)
  }

  private def substitute(template: String, args: Seq[Any]): String =
    if (args.isEmpty)
      template
    else {
      val result = new StringBuilder
      var i = 0
      while (i < template.length) {
        val c = template.charAt(i)
        if (c == '{') {
          val close = template.indexOf('}', i)
          val index = if (close > i + 1) template.substring(i + 1, close).toIntOption else None
          index match {
            case Some(n) if n >= 0 && n < args.size =>
              result.append(String.valueOf(args(n)))
              i = close + 1
            case _ =>
              result.append(c)
              i += 1
          }
        }
        else {
          result.append(c)
          i += 1
        }
      }
      result.toString
    }

  // Load the translations from a .po file.
  // Only the msgid/msgstr pairs are used.  Comments, msgctxt and
  // plural forms are not supported.  Entries with an empty msgstr are ignored.
  private def loadTranslations(code: String): Map[String, String] = {
    Option(getClass.getResourceAsStream(s"/i18n/$code.po")) match {
      case None =>
        System.err.println(s"Translation file for language '$code' not found")
        Map.empty
      case Some(stream) =>
        val reader = new BufferedReader(new InputStreamReader(stream, StandardCharsets.UTF_8))
        try parsePo(Iterator.continually(reader.readLine()).takeWhile(_ != null).toList)
        finally reader.close()
    }
  }

  private[awakening] def parsePo(lines: List[String]): Map[String, String] = {
    val result = mutable.Map.empty[String, String]
    var msgid: Option[StringBuilder] = None
    var msgstr: Option[StringBuilder] = None
    var inMsgstr = false

    def flush(): Unit = {
      for (id <- msgid; str <- msgstr if id.nonEmpty && str.nonEmpty)
        result(id.toString) = str.toString
      msgid = None
      msgstr = None
      inMsgstr = false
    }

    def quoted(s: String): String = {
      val t = s.trim
      if (t.length >= 2 && t.head == '"' && t.last == '"')
        unescape(t.substring(1, t.length - 1))
      else
        ""
    }

    for (rawLine <- lines) {
      val line = rawLine.trim
      if (line.startsWith("msgid ")) {
        flush()
        msgid = Some(new StringBuilder(quoted(line.drop(6))))
      }
      else if (line.startsWith("msgstr ")) {
        msgstr = Some(new StringBuilder(quoted(line.drop(7))))
        inMsgstr = true
      }
      else if (line.startsWith("\"")) {
        if (inMsgstr) msgstr.foreach(_.append(quoted(line)))
        else msgid.foreach(_.append(quoted(line)))
      }
      else if (line.isEmpty)
        flush()
    }
    flush()
    result.toMap
  }

  private def unescape(s: String): String = {
    val sb = new StringBuilder
    var i = 0
    while (i < s.length) {
      val c = s.charAt(i)
      if (c == '\\' && i + 1 < s.length) {
        s.charAt(i + 1) match {
          case 'n'  => sb.append('\n')
          case 't'  => sb.append('\t')
          case '"'  => sb.append('"')
          case '\\' => sb.append('\\')
          case other => sb.append('\\').append(other)
        }
        i += 2
      }
      else {
        sb.append(c)
        i += 1
      }
    }
    sb.toString
  }
}
