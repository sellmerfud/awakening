package awakening

import java.io.{ ByteArrayOutputStream, StringReader }
import LabyrinthAwakening._

// Tests for the text helpers in LabyrinthAwakening that are affected by the
// selected language.
class TranslatedHelpersSuite extends munit.FunSuite {

  override def afterEach(context: AfterEach): Unit = I18n.setLanguage("en")

  private def italian[T](body: => T): T = {
    I18n.setLanguage("it")
    body
  }

  // Answer a yes/no question with the given input, hiding the prompt.
  private def answer(input: String): Boolean =
    Console.withOut(new ByteArrayOutputStream) {
      Console.withIn(new StringReader(input)) {
        askYorN("Question? ")
      }
    }

  test("the tr interpolator works like s in English") {
    val n = 2
    val country = "Iraq"
    assertEquals(tr"$n cells in $country", "2 cells in Iraq")
  }

  test("the tr interpolator translates in Italian") {
    italian {
      assertEquals(tr"${3} cells on map", "3 cellule sulla mappa")
    }
  }

  test("N_ returns its argument unchanged") {
    italian {
      assertEquals(N_("Standard rules"), "Standard rules")
      assertEquals(tr(N_("Standard rules")), "Regole standard")
    }
  }

  test("amountOf and pluralize choose the right form") {
    assertEquals(amountOf(1, "cell"), "1 cell")
    assertEquals(amountOf(2, "cell"), "2 cells")
    assertEquals(amountOf(0, "militia", Some("militia")), "0 militia")
    italian {
      assertEquals(amountOf(1, "cell"), "1 cellula")
      assertEquals(amountOf(4, "cell"), "4 cellule")
      assertEquals(pluralize(2, "cell"), "cellule")
    }
  }

  test("lists are joined with translated conjunctions") {
    assertEquals(andList(Seq("A", "B", "C")), "A, B, and C")
    assertEquals(orList(Seq("A", "B")), "A or B")
    italian {
      assertEquals(andList(Seq("A", "B")), "A e B")
      assertEquals(andList(Seq("A", "B", "C")), "A, B e C")
      assertEquals(orList(Seq("A", "B")), "A o B")
      assertEquals(andList(Seq()), "")
      assertEquals(andList(Seq("A")), "A")
    }
  }

  test("ordinals") {
    assertEquals(ordinal(1), "1st")
    assertEquals(ordinal(2), "2nd")
    assertEquals(ordinal(3), "3rd")
    assertEquals(ordinal(4), "4th")
    assertEquals(ordinal(11), "11th")
    italian {
      assertEquals(ordinal(1), "1°")
      assertEquals(ordinal(12), "12°")
    }
  }

  test("yes/no values and dice") {
    assertEquals(yesOrNo(true), "yes")
    assertEquals(diceString(1), "1 die")
    assertEquals(diceString(2), "2 dice")
    italian {
      assertEquals(yesOrNo(true), "sì")
      assertEquals(yesOrNo(false), "no")
      assertEquals(diceString(1), "1 dado")
      assertEquals(diceString(3), "3 dadi")
    }
  }

  test("askYorN accepts y/yes/n/no in English") {
    assert(answer("y\n"))
    assert(answer("YES\n"))
    assert(!answer("n\n"))
    assert(!answer(" no \n"))
  }

  test("askYorN does not accept Italian answers in English") {
    // 's' is rejected, so the question is asked again and answered by 'n'.
    assert(!answer("s\nn\n"))
  }

  test("askYorN accepts s/si/sì and the English answers in Italian") {
    italian {
      assert(answer("s\n"))
      assert(answer("si\n"))
      assert(answer("Sì\n"))
      assert(answer("y\n"))
      assert(!answer("n\n"))
    }
  }

  test("the language given on the command line is found before parsing the other options") {
    assertEquals(initialLanguage(Seq("--language=it")), Some("it"))
    assertEquals(initialLanguage(Seq("--scenario=Awakening", "--language", "IT")), Some("it"))
    assertEquals(initialLanguage(Seq("--language=en", "--help")), Some("en"))
    assertEquals(initialLanguage(Seq("--language=xx")), None)
  }

  test("piece type names are translated when displayed, saved names stay in English") {
    assertEquals(SleeperCells.toString, "Sleeper Cells")
    italian {
      assertEquals(SleeperCells.toString, "cellule dormienti")
      assertEquals(USTroops.toString, "truppe US")
      assertEquals(SleeperCells.name, "Sleeper Cell")
      assertEquals(PieceType("Sleeper Cell"), SleeperCells)
    }
  }

  test("Bot difficulty names stay in English, descriptions are translated") {
    italian {
      assertEquals(Muddled.name, "Muddled")
      assert(Muddled.toString.contains("Regole standard"), Muddled.toString)
    }
  }
}
