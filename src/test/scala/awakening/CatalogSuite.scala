package awakening

import java.io.{ BufferedReader, InputStreamReader }
import java.nio.charset.StandardCharsets

// Checks every translation catalog packaged with the program.
// A mistake here would garble the output in that language, so these
// tests catch it before the catalog is released.
class CatalogSuite extends munit.FunSuite {

  private val Placeholder = """\{\d+\}""".r

  private def catalog(code: String): Map[String, String] = {
    val stream = getClass.getResourceAsStream(s"/i18n/$code.po")
    assert(stream != null, s"/i18n/$code.po is missing from the class path")
    val reader = new BufferedReader(new InputStreamReader(stream, StandardCharsets.UTF_8))
    try I18n.parsePo(Iterator.continually(reader.readLine()).takeWhile(_ != null).toList)
    finally reader.close()
  }

  private def placeholders(s: String) = Placeholder.findAllIn(s).toList.sorted
  private def leadingNewlines(s: String) = s.takeWhile(_ == '\n').length
  private def trailingNewlines(s: String) = s.reverse.takeWhile(_ == '\n').length

  for (lang <- I18n.AllLanguages if lang != I18n.English) {
    lazy val entries = catalog(lang.code)

    test(s"${lang.code}: the catalog is packaged and not empty") {
      assert(entries.nonEmpty)
    }

    test(s"${lang.code}: translations use the same placeholders as the English text") {
      val bad = entries.collect {
        case (id, str) if placeholders(id) != placeholders(str) => s"$id  =>  $str"
      }
      assert(bad.isEmpty, bad.mkString("Placeholder mismatch:\n", "\n", ""))
    }

    test(s"${lang.code}: translations keep the leading and trailing line breaks") {
      val bad = entries.collect {
        case (id, str) if leadingNewlines(id) != leadingNewlines(str) ||
                          trailingNewlines(id) != trailingNewlines(str) => s"${id.trim}"
      }
      assert(bad.isEmpty, bad.mkString("Line break mismatch:\n", "\n", ""))
    }

    test(s"${lang.code}: multi-line help text keeps its margin characters") {
      // Help blocks are written as tr"""|...""".stripMargin, so every line of the
      // translation must start with '|' as well.
      val bad = entries.collect {
        case (id, str) if id.startsWith("|") && id.count(_ == '|') != str.count(_ == '|') => id.linesIterator.next()
      }
      assert(bad.isEmpty, bad.mkString("Margin mismatch:\n", "\n", ""))
    }

    test(s"${lang.code}: setLanguage loads the catalog") {
      try {
        assert(I18n.setLanguage(lang.code))
        val (id, str) = entries.head
        assertEquals(I18n.tr(id), str)
      }
      finally I18n.setLanguage("en")
    }
  }
}
