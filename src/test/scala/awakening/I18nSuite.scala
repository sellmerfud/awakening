package awakening

// Unit tests for the translation functions in I18n.
class I18nSuite extends munit.FunSuite {

  override def afterEach(context: AfterEach): Unit = I18n.setLanguage("en")

  test("English is the default language and returns the text unchanged") {
    assert(I18n.isEnglish)
    assertEquals(I18n.tr("Place a cell"), "Place a cell")
  }

  test("setLanguage accepts known codes, ignoring case and spaces") {
    assert(I18n.setLanguage(" IT "))
    assertEquals(I18n.language, I18n.Italian)
    assert(!I18n.isEnglish)
    assert(I18n.setLanguage("en"))
    assert(I18n.isEnglish)
  }

  test("setLanguage rejects unknown codes and keeps the current language") {
    I18n.setLanguage("it")
    assert(!I18n.setLanguage("xx"))
    assertEquals(I18n.language, I18n.Italian)
  }

  test("isValidLanguage") {
    assert(I18n.isValidLanguage("en"))
    assert(I18n.isValidLanguage("It"))
    assert(!I18n.isValidLanguage("fr"))
    assert(!I18n.isValidLanguage(""))
  }

  test("a message without a translation is shown in English") {
    I18n.setLanguage("it")
    assertEquals(I18n.tr("This message is not in the catalog"), "This message is not in the catalog")
  }

  test("tr translates a known message") {
    I18n.setLanguage("it")
    assertEquals(I18n.tr("cell"), "cellula")
  }

  test("the interpolator builds the key with numbered placeholders") {
    I18n.setLanguage("it")
    val n = 3
    val where = "Iraq"
    // "{0} cells on map" -> "{0} cellule sulla mappa"
    assertEquals(I18n.interpolate(StringContext("", " cells on map"), Seq(n)), "3 cellule sulla mappa")
    // Unknown key: the English text is rebuilt with the values in place.
    assertEquals(I18n.interpolate(StringContext("Unknown ", " in ", "!"), Seq(n, where)), "Unknown 3 in Iraq!")
  }

  test("the interpolator processes escapes like the s interpolator") {
    assertEquals(I18n.interpolate(StringContext("""a\tb\n""", ""), Seq(1)), "a\tb\n1")
  }

  test("trf substitutes placeholders, in any order") {
    assertEquals(I18n.trf("{1} before {0}", "a", "b"), "b before a")
    assertEquals(I18n.trf("{0} and {0}", "x"), "x and x")
  }

  test("braces that are not valid placeholders are left alone") {
    assertEquals(I18n.trf("{x} {5} {} {0}", "v"), "{x} {5} {} v")
  }

  test("values inserted for placeholders are not substituted again") {
    assertEquals(I18n.trf("{0} {1}", "{1}", "b"), "{1} b")
  }

  test("trPlural picks the singular only for 1 and -1") {
    I18n.setLanguage("it")
    assertEquals(I18n.trPlural(1, "cell", "cells"), "cellula")
    assertEquals(I18n.trPlural(-1, "cell", "cells"), "cellula")
    assertEquals(I18n.trPlural(0, "cell", "cells"), "cellule")
    assertEquals(I18n.trPlural(2, "cell", "cells"), "cellule")
  }

  test("parsePo reads simple, multi-line and escaped entries") {
    val po = List(
      "# a comment",
      "msgid \"\"",
      "msgstr \"\"",
      "\"Content-Type: text/plain; charset=UTF-8\\n\"",
      "",
      "#: some/File.scala",
      "msgid \"Hello {0}\"",
      "msgstr \"Ciao {0}\"",
      "",
      "msgid \"\"",
      "\"Line one\\n\"",
      "\"Line two\"",
      "msgstr \"\"",
      "\"Riga uno\\n\"",
      "\"Riga due\"",
      "",
      "msgid \"Say \\\"yes\\\"\\tnow\\\\\"",
      "msgstr \"Di' \\\"sì\\\"\\tora\\\\\"",
      "",
      "msgid \"Untranslated\"",
      "msgstr \"\"",
    )
    val map = I18n.parsePo(po)
    assertEquals(map.get("Hello {0}"), Some("Ciao {0}"))
    assertEquals(map.get("Line one\nLine two"), Some("Riga uno\nRiga due"))
    assertEquals(map.get("Say \"yes\"\tnow\\"), Some("Di' \"sì\"\tora\\"))
    // The header (empty msgid) and empty translations are ignored.
    assert(!map.contains(""))
    assert(!map.contains("Untranslated"))
    assertEquals(map.size, 3)
  }

  test("parsePo handles an entry at the end of the file without a blank line") {
    assertEquals(I18n.parsePo(List("msgid \"a\"", "msgstr \"b\"")), Map("a" -> "b"))
  }
}
