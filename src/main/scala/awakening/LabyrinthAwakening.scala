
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
// Copyright (c) 2017 Curt Sellmer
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

import java.io.{ IOException, BufferedReader, InputStreamReader }
import scala.util.Random.{shuffle, nextInt}
import scala.annotation.tailrec
import scala.util.Properties.lineSeparator
import scala.collection.immutable.ListMap
import scala.collection.mutable.ListBuffer
import scala.io.StdIn.readLine
import scenarios._
import FUtil.Pathname

object LabyrinthAwakening {

  // Translation of the text displayed to the user. (See I18n.scala)
  // Use tr"..." in place of s"..." for any text that is displayed.
  implicit class TrInterpolator(val sc: StringContext) extends AnyVal {
    def tr(args: Any*): String = I18n.interpolate(sc, args)
  }
  def tr(text: String): String = I18n.tr(text)
  // Marks text for translation without translating it.  Use for text that
  // is created before the language is selected or saved in the game file;
  // translate it with tr() when it is displayed.
  def N_(text: String): String = text

  lazy val SOFTWARE_VERSION: String = {
    def classLoader: ClassLoader =
      Thread.currentThread.getContextClassLoader match {
        case null => this.getClass.getClassLoader match {
          case null => ClassLoader.getSystemClassLoader
          case cl => cl
        }
        case cl => cl
      }

    val version = Option(classLoader.getResourceAsStream("version")) match {
      case None           => "Missing"
      case Some(resource) =>
        try {
          val reader = new BufferedReader(new InputStreamReader(resource))
          val version = reader.readLine.trim
          reader.close
          version
        }
        catch {
          case e: IOException => "Error"
        }
    }

    // For the florian version we append the commit if the commit_xxxxxxxxxx file exists.
    // Cannot use Pathname.glob() because it does not work on Windows
    val commitFile = Pathname.userDir.file
      .list
      .toSeq
      .find { name => name.startsWith("commit_") }

    commitFile match {
      case None => version
      case Some(commit) => s"$version - $commit"
    }
  }


  implicit class ThrowableWrapper(exception: Throwable) {
    def stackTrace: String = {
      val w = new java.io.StringWriter
      exception.printStackTrace(new java.io.PrintWriter(w))
      w.toString
    }
  }

  def dieRoll = nextInt(6) + 1

  // Prompt for a die roll value if so configured or just generate a random roll otherwise.
  def getDieRoll(prompt: String = tr"Enter die roll: ", role: Option[Role] = None, allowAbort: Boolean = true): Int = {
    if (game.manualDieRolls || (game.humanAutoRoll == false && role == Some(game.humanRole)))
      askOneOf(prompt, 1 to 6, allowAbort = allowAbort).map(_.toInt).get
    else
      dieRoll
  }

  val INTEGER = """(\d+)""".r

  // Zero or Positive numbers
  def isInteger(str: String) = str match {
    case INTEGER(str) => true
    case _ => false
  }

  object Manifest {
    val Troops = 15
    val Militia = 15
    val Cells = 15
    val ExtraCells = 5
    val Advisors = 3
    val awakening = 15
    val reaction = 15
  }

  val MaxPrestige = 12
  val MaxFunding = 9

  sealed trait GameMode {
    val name: String
    val orderValue: Int
    val cardRange: Range
    override def toString() = name
  }
  case object LabyrinthMode  extends GameMode {
    val orderValue = 1
    override val name = "Labyrinth"
    val cardRange: Range = Range.inclusive(1, 120)
  }

  case object AwakeningMode  extends GameMode {
    val orderValue = 2
    override val name = "Awakening"
    val cardRange: Range = Range.inclusive(121, 240)
  }

  case object ForeverWarMode extends GameMode {
    val orderValue = 3
    override val name = "Forever War"
    val cardRange: Range = Range.inclusive(241, 360)
  }

  object GameMode {
    val ALL = List(LabyrinthMode, AwakeningMode, ForeverWarMode)
    implicit val GameModeOrdering: Ordering[GameMode] =
      Ordering.by { m: GameMode => m.orderValue }

    def apply(name: String): GameMode = name.toLowerCase match {
      case "labyrinth"   => LabyrinthMode
      case "awakening"   => AwakeningMode
      case "forever war" => ForeverWarMode
      case _ => throw new IllegalArgumentException(s"Invalid game mode name: $name")
    }

    def next(current: GameMode) = ALL
      .dropWhile(_ != current)
      .drop(1)
      .headOption
  }



  sealed trait CardAssociation {
    def assocString: String
  }
  case object Unassociated extends CardAssociation {
    override def toString() = "Unassociated"
    override def assocString = toString()
  }

  sealed trait Role extends CardAssociation {
    val name: String
    override def toString() = name
    def opponent: Role = this match {
      case US => Jihadist
      case Jihadist => US
    }
  }

  case object US extends Role {
    override val name = "US"
    override def assocString = "US-Associated"
  }

  case object Jihadist extends Role {
    override val name = "Jihadist"
    override def assocString = "Jihadist-Associated"
  }

  object Role {
    def apply(name: String): Role = name.toLowerCase match {
      case "us"       => US
      case "jihadist" => Jihadist
      case _ => throw new IllegalArgumentException(s"Invalid role name: $name")
    }
  }

  // The description is translated when displayed.
  case class BotDifficulty(val order: Int, name: String, description: String) {
    override def toString() = f"$name%-10s - ${tr(description)}"
    val key = name.toLowerCase
  }

  def isBot(role: Role) = (role == game.botRole)
  def isHuman(role: Role) = (role == game.humanRole)

  // US
  val OffGuard  = BotDifficulty(1, "Off Guard", N_("Standard rules"))
  val Competent = BotDifficulty(2, "Competent", N_("Alert affects two plots in the same country"))
  val Adept     = BotDifficulty(3, "Adept"    , N_("Disrupt at two or more troops awards +2 prestige"))
  val Vigilant  = BotDifficulty(4, "Vigilant" , N_("No auto recruit in Regime Change or Civil War countries"))
  val Ruthless  = BotDifficulty(5, "Ruthless" , N_("US associated events trigger on first plot"))
  val NoMercy   = BotDifficulty(6, "NoMercy"  , N_("Ignore DRM penalty on War of Ideas"))

  // Jihadist
  val Muddled    = BotDifficulty(1, "Muddled"   , N_("Standard rules"))
  val Coherent   = BotDifficulty(2, "Coherent"  , N_("Ignore DRM penalty during Minor Jihad"))
  val Attractive = BotDifficulty(3, "Attractive", N_("Each successful plot places two available plot markers"))
  val Potent     = BotDifficulty(4, "Potent"    , N_("Each successful recruit places two available cells"))
  val Infectious = BotDifficulty(5, "Infectious", N_("US must play all cards"))
  val Virulent   = BotDifficulty(6, "Virulent"  , N_("Ignore all DRM penalties"))

  object BotDifficulty {
    implicit val BotDifficultyOrdering: Ordering[BotDifficulty] =
      Ordering.by { x: BotDifficulty => x.order }

    def apply(name: String): BotDifficulty = name.toLowerCase match {
      case OffGuard.key   => OffGuard
      case Competent.key  => Competent
      case Adept.key      => Adept
      case Vigilant.key   => Vigilant
      case Ruthless.key   => Ruthless
      case NoMercy.key    => NoMercy
      case Muddled.key    => Muddled
      case Coherent.key   => Coherent
      case Attractive.key => Attractive
      case Potent.key     => Potent
      case Infectious.key => Infectious
      case Virulent.key   => Virulent
      case _ => throw new IllegalArgumentException(s"Invalid BotDifficulty name: $name")
    }
  }

  sealed abstract class EnhBotDifficulty(val name: String) {
    override def toString() = name
  }

  case object EnhBotEasiest extends EnhBotDifficulty("Easiest")
  case object EnhBotEasier extends EnhBotDifficulty("Easier")
  case object EnhBotNormal extends EnhBotDifficulty("Normal")

  object EnhBotDifficulty {
    lazy val All = List(EnhBotEasiest, EnhBotEasier, EnhBotNormal)

    def fromStringOpt(name: String): Option[EnhBotDifficulty] = All.find(_.name.toLowerCase == name.toLowerCase())

    def fromString(name: String): EnhBotDifficulty =
      fromStringOpt(name).getOrElse {
        throw new IllegalArgumentException(s"Invalid Enhance Bot difficulty: $name")
      }
  }

  def enhBotEasiest()   = game.botEnhancements && game.enhBotDifficulty == EnhBotEasiest
  def enhBotEasier() = game.botEnhancements && game.enhBotDifficulty == EnhBotEasier
  def enhBotNormal()   = game.botEnhancements && game.enhBotDifficulty == EnhBotNormal

  trait Plot {
    val number: Int        // Dice rolled against governance in muslim countries
    val opsToPlace: Int    // Min number of ops needed to place this plot.
    val name: String
    override def toString() = name
  }

  // Order so that the most dangerous come first: WMD, 3, 2, 1
  implicit val PlotOrdering: Ordering[Plot] = new Ordering[Plot] {
    def compare(x: Plot, y: Plot) = (x, y) match {
      case (PlotWMD, PlotWMD) =>  0
      case (PlotWMD, _)       => -1
      case (_, PlotWMD)       =>  1
      case (x, y)             =>  y.number - x.number
    }
  }
  case object PlotWMD extends Plot {
    val number     = 3
    val opsToPlace = 1
    val name = "Plot WMD"
  }
  class NumberedPlot(val number: Int) extends Plot {
    val opsToPlace = number
    val name: String = s"Plot $number"
  }
  case object Plot1 extends NumberedPlot(1)
  case object Plot2 extends NumberedPlot(2)
  case object Plot3 extends NumberedPlot(3)

  object Plot {
    def apply(name: String): Plot = name match {
      case "Plot WMD" => PlotWMD
      case "Plot 1" => Plot1
      case "Plot 2" => Plot2
      case "Plot 3" => Plot3
      case x        => throw new IllegalArgumentException(s"Invalid plot name: $x")
    }
  }

  case class PlotOnMap(plot: Plot, backlashed: Boolean = false) {
    override def toString() = if (backlashed) tr"${plot.name} (backlashed)" else plot.name
  }
  implicit val PlotOnMapOrdering: Ordering[PlotOnMap] =
    Ordering.by { x: PlotOnMap => x.plot }
  val NoRegimeChange    = "None"
  val GreenRegimeChange = "Green"
  val TanRegimeChange   = "Tan"

  // Troop commitment
  val LowIntensity = "Low Intensity"
  val War          = "War"
  val Overstretch  = "Overstretch"
  val USCardDraw = Map(LowIntensity -> 9, War -> 8, Overstretch -> 7)

  // Prestige Level
  val Low      = "Low"
  val Medium   = "Medium"
  val High     = "High"
  val VeryHigh = "Very High"

  def getPrestigeLevel(prestigeValue: Int) =
    prestigeValue match {
      case x if x <  4 => Low
      case x if x <  7 => Medium
      case x if x < 10 => High
      case _           => VeryHigh
    }



  // Funding level
  val Tight    = "Tight"
  val Moderate = "Moderate"
  val Ample    = "Ample"
  val JihadistCardDraw = Map(Tight -> 7, Moderate -> 8, Ample -> 9)

  // Country Types
  val NonMuslim = "Non-Muslim"
  val Sunni     = "Sunni"
  val ShiaMix   = "Shia-Mix"

  val PostureUntested = "Untested"
  val Soft            = "Soft"
  val Hard            = "Hard"
  val Even            = "Even"  // for display only

  def oppositePosture(p: String): String = {
    if (p != Hard && p != Soft)
      throw new IllegalArgumentException(s"oppositePosture($p)")
    if (p == Hard) Soft else Hard
  }

  // Returns the current GWOT
  // posture (Soft, Even, Hard)
  // value 0, 1, 2, 3
  def getGwot(hardSoftDelta: Int): (String, Int) = {
    val posture = hardSoftDelta match {
      case 0 => Even
      case d if d < 0 => Soft
      case _ => Hard
    }
    (posture, hardSoftDelta.abs min 3)
  }

  // Return true if setting/flipping a country to opposite
  // of US posture would move the GWOT marker.
  def postureChangeWouldMoveGwot: Boolean = {
    val newDelta = if (game.usPosture == Hard)
      game.hardSoftDelta - 1
    else
      game.hardSoftDelta + 1
    getGwot(game.hardSoftDelta) != getGwot(newDelta)
  }

  val GovernanceUntested = 0
  val Good               = 1
  val Fair               = 2
  val Poor               = 3
  val IslamistRule       = 4

  val govToString = Map(
    GovernanceUntested -> "Untested",
    Good               -> "Good",
    Fair               -> "Fair",
    Poor               -> "Poor",
    IslamistRule       -> tr"Islamist Rule")

  val govFromString = Map(
   "Untested"      -> GovernanceUntested,
   "Good"          -> Good,
   "Fair"          -> Fair,
   "Poor"          -> Poor,
   "Islamist Rule" -> IslamistRule)

  val Ally      = "Ally"
  val Neutral   = "Neutral"
  val Adversary = "Adversary"

  val Canada            = "Canada"
  val UnitedStates      = "United States"
  val UnitedKingdom     = "United Kingdom"
  val Serbia            = "Serbia"
  val Israel            = "Israel"
  val India             = "India"
  val Scandinavia       = "Scandinavia"
  val EasternEurope     = "Eastern Europe"
  val Benelux           = "Benelux"
  val Germany           = "Germany"
  val France            = "France"
  val Italy             = "Italy"
  val Spain             = "Spain"
  val Russia            = "Russia"
  val Caucasus          = "Caucasus"
  val China             = "China"
  val KenyaTanzania     = "Kenya/Tanzania"
  val Thailand          = "Thailand"
  val Philippines       = "Philippines"
  val Morocco           = "Morocco"
  val AlgeriaTunisia    = "Algeria/Tunisia"
  val Libya             = "Libya"
  val Egypt             = "Egypt"
  val Sudan             = "Sudan"
  val Somalia           = "Somalia"
  val Jordan            = "Jordan"
  val Syria             = "Syria"
  val CentralAsia       = "Central Asia"
  val IndonesiaMalaysia = "Indonesia/Malaysia"
  val Turkey            = "Turkey"
  val Lebanon           = "Lebanon"
  val Yemen             = "Yemen"
  val Iraq              = "Iraq"
  val SaudiArabia       = "Saudi Arabia"
  val GulfStates        = "Gulf States"
  val Pakistan          = "Pakistan"
  val Afghanistan       = "Afghanistan"
  val Iran              = "Iran"
  val Mali              = "Mali"
  val Nigeria           = "Nigeria"

  val DefaultCanada            = NonMuslimCountry(Canada)
  val DefaultUnitedStates      = NonMuslimCountry(UnitedStates)
  val DefaultUnitedKingdom     = NonMuslimCountry(UnitedKingdom, recruitOverride = 2)
  val DefaultSerbia            = NonMuslimCountry(Serbia)
  val DefaultIsrael            = NonMuslimCountry(Israel, postureValue = Hard)
  val DefaultIndia             = NonMuslimCountry(India)
  val DefaultScandinavia       = NonMuslimCountry(Scandinavia)
  val DefaultEasternEurope     = NonMuslimCountry(EasternEurope)
  val DefaultBenelux           = NonMuslimCountry(Benelux)
  val DefaultGermany           = NonMuslimCountry(Germany)
  val DefaultItaly             = NonMuslimCountry(Italy)
  val DefaultFrance            = NonMuslimCountry(France, recruitOverride = 2)
  val DefaultSpain             = NonMuslimCountry(Spain, recruitOverride = 2)
  val DefaultRussia            = NonMuslimCountry(Russia, governance = Fair)
  val DefaultCaucasus          = NonMuslimCountry(Caucasus, governance = Fair)
  val DefaultChina             = NonMuslimCountry(China, governance = Fair)
  val DefaultKenyaTanzania     = NonMuslimCountry(KenyaTanzania, governance = Fair)
  val DefaultThailand          = NonMuslimCountry(Thailand, governance = Fair)
  val DefaultPhilippines       = NonMuslimCountry(Philippines, governance = Fair, recruitOverride = 3)
  val DefaultIran              = NonMuslimCountry(Iran, governance = Fair, iranSpecialCase = true)
  val DefaultNigeria           = NonMuslimCountry(Nigeria, governance = Poor, recruitOverride = 3)

  val DefaultMuslimIran        = MuslimCountry(Iran, isSunni = false, printedResources = 2, oilExporter = true,
                                                governance = Fair, alignment = Adversary)
  val DefaultMuslimNigeria     = MuslimCountry(Nigeria, isSunni = true, printedResources = 2, oilExporter = true,
                                               governance = Poor, alignment = Neutral)

  val DefaultMorocco           = MuslimCountry(Morocco, printedResources = 2)
  val DefaultAlgeriaTunisia    = MuslimCountry(AlgeriaTunisia, printedResources = 2, oilExporter = true)
  val DefaultLibya             = MuslimCountry(Libya, printedResources = 1, oilExporter = true)
  val DefaultEgypt             = MuslimCountry(Egypt, printedResources = 3)
  val DefaultSudan             = MuslimCountry(Sudan, printedResources = 1, oilExporter = true)
  val DefaultSomalia           = MuslimCountry(Somalia, printedResources = 1)
  val DefaultJordan            = MuslimCountry(Jordan, printedResources = 1)
  val DefaultSyria             = MuslimCountry(Syria, printedResources = 2)
  val DefaultCentralAsia       = MuslimCountry(CentralAsia, printedResources = 2)
  val DefaultTurkey            = MuslimCountry(Turkey, isSunni = false, printedResources = 2)
  val DefaultLebanon           = MuslimCountry(Lebanon, isSunni = false, printedResources = 1)
  val DefaultYemen             = MuslimCountry(Yemen, isSunni = false, printedResources = 1)
  val DefaultIraq              = MuslimCountry(Iraq, isSunni = false, printedResources = 3, oilExporter = true)
  val DefaultSaudiArabia       = MuslimCountry(SaudiArabia, isSunni = false, printedResources = 3, oilExporter = true)
  val DefaultGulfStates        = MuslimCountry(GulfStates, isSunni = false, printedResources = 3, oilExporter = true)
  val DefaultPakistan          = MuslimCountry(Pakistan, isSunni = false, printedResources = 2, wmdCache = 3)
  val DefaultAfghanistan       = MuslimCountry(Afghanistan, isSunni = false, printedResources = 1)
  val DefaultIndonesiaMalaysia = MuslimCountry(IndonesiaMalaysia, printedResources = 3, oilExporter = true)
  val DefaultMali              = MuslimCountry(Mali, printedResources = 1)

  val LabyrinthDefaultCountries: List[Country] = List(
    DefaultCanada,
    DefaultUnitedStates,
    DefaultUnitedKingdom,
    DefaultSerbia,
    DefaultIsrael,
    DefaultIndia,
    DefaultScandinavia,
    DefaultEasternEurope,
    DefaultBenelux,
    DefaultGermany,
    DefaultItaly,
    DefaultFrance,
    DefaultSpain,
    DefaultRussia,
    DefaultCaucasus,
    DefaultChina,
    DefaultKenyaTanzania,
    DefaultThailand,
    DefaultPhilippines,
    DefaultIran,
    DefaultMorocco,
    DefaultAlgeriaTunisia,
    DefaultLibya,
    DefaultEgypt,
    DefaultSudan,
    DefaultSomalia,
    DefaultJordan,
    DefaultSyria,
    DefaultCentralAsia,
    DefaultTurkey,
    DefaultLebanon,
    DefaultYemen,
    DefaultIraq,
    DefaultSaudiArabia,
    DefaultGulfStates,
    DefaultPakistan,
    DefaultAfghanistan,
    DefaultIndonesiaMalaysia
  )

  val ExpansionDefaultCountries  = DefaultNigeria :: DefaultMali :: LabyrinthDefaultCountries

  val CountryAbbreviations = Map("US" -> UnitedStates, "UK" -> UnitedKingdom)

  val African       = Morocco::AlgeriaTunisia::Libya::Egypt::Sudan::Somalia::KenyaTanzania::
                      Mali::Nigeria::Nil
  val Schengen      = Scandinavia :: Benelux :: Germany :: EasternEurope ::
                      France :: Italy :: Spain :: Nil
  val SchengenLinks = Canada :: UnitedStates :: UnitedKingdom :: Morocco ::
                      AlgeriaTunisia :: Libya :: Serbia :: Turkey :: Lebanon ::
                      Russia :: Nil

  // A country key and a list of adjacent country keys.
  val adjacencyMap: Map[String, List[String]] = Map(
   Canada            -> (UnitedStates :: UnitedKingdom :: Schengen),
   UnitedStates      -> (Canada :: UnitedKingdom :: Philippines :: Schengen),
   UnitedKingdom     -> (Canada :: UnitedStates :: Schengen),
   Serbia            -> (Russia :: Turkey :: Schengen),
   Israel            -> (Egypt :: Jordan :: Lebanon :: Nil),
   India             -> (Pakistan :: IndonesiaMalaysia :: Nil),
   Scandinavia       -> (Schengen ::: SchengenLinks).filterNot(_ == Scandinavia),
   EasternEurope     -> (Schengen ::: SchengenLinks).filterNot(_ == EasternEurope),
   Benelux           -> (Schengen ::: SchengenLinks).filterNot(_ == Benelux),
   Germany           -> (Schengen ::: SchengenLinks).filterNot(_ == Germany),
   France            -> (Schengen ::: SchengenLinks).filterNot(_ == France),
   Italy             -> (Schengen ::: SchengenLinks).filterNot(_ == Italy),
   Spain             -> (Schengen ::: SchengenLinks).filterNot(_ == Spain),
   Russia            -> (Serbia :: Turkey :: Caucasus :: CentralAsia :: Schengen),
   Caucasus          -> (Turkey :: Russia :: CentralAsia :: Iran :: Nil),
   China             -> (CentralAsia:: Thailand :: Nil),
   KenyaTanzania     -> (Sudan :: Somalia :: Nigeria :: Nil),
   Thailand          -> (China :: IndonesiaMalaysia :: Philippines :: Nil),
   Philippines       -> (UnitedStates :: IndonesiaMalaysia :: Thailand :: Nil),
   Morocco           -> (AlgeriaTunisia :: Mali :: Schengen),
   AlgeriaTunisia    -> (Morocco :: Libya :: Mali :: Schengen),
   Libya             -> (AlgeriaTunisia :: Egypt :: Sudan :: Schengen),
   Egypt             -> (Israel :: Libya :: Sudan :: Nil),
   Sudan             -> (Libya :: Egypt :: Somalia :: KenyaTanzania :: Nigeria :: Nil),
   Somalia           -> (Yemen :: Sudan :: KenyaTanzania :: Nil),
   Jordan            -> (Israel :: Syria :: Iraq :: SaudiArabia :: Nil),
   Syria             -> (Iraq :: Lebanon :: Jordan :: Turkey :: Nil),
   CentralAsia       -> (Russia :: Caucasus :: Iran :: Afghanistan :: China :: Nil),
   IndonesiaMalaysia -> (Pakistan :: India :: Thailand :: Philippines :: Nil),
   Turkey            -> (Serbia :: Russia :: Caucasus :: Syria :: Iran :: Iraq :: Schengen),
   Lebanon           -> (Syria :: Israel :: Schengen),
   Yemen             -> (SaudiArabia :: Somalia :: Nil),
   Iraq              -> (GulfStates :: SaudiArabia :: Iran :: Turkey :: Syria :: Jordan :: Nil),
   SaudiArabia       -> (Jordan :: Iraq :: GulfStates :: Yemen :: Nil),
   GulfStates        -> (SaudiArabia :: Iraq :: Iran :: Pakistan :: Nil),
   Pakistan          -> (GulfStates :: Iran :: Afghanistan :: IndonesiaMalaysia :: India :: Nil),
   Afghanistan       -> (Pakistan :: Iran :: CentralAsia :: Nil),
   Iran              -> (Afghanistan :: Pakistan :: GulfStates :: Iraq :: Turkey :: Caucasus :: CentralAsia :: Nil),
   Mali              -> (Morocco :: AlgeriaTunisia :: Nigeria :: Nil),
   Nigeria           -> (Mali :: Sudan :: KenyaTanzania :: Nil)
  )

  val qatariCrisisAdjacencyMap: Map[String, List[String]] = Map(
    Iran         -> (Afghanistan :: Pakistan :: GulfStates :: SaudiArabia:: Yemen :: Iraq ::
                     Turkey :: Caucasus :: CentralAsia :: Nil),
    Yemen        -> (SaudiArabia :: Somalia :: GulfStates :: Iran :: Nil),
    SaudiArabia  -> (Jordan :: Iraq :: GulfStates :: Yemen :: Iran :: Nil),
    GulfStates   -> (SaudiArabia :: Iraq :: Iran :: Pakistan :: Yemen :: Nil)
  )

  def getAdjacent(name: String): List[String] = {
    val patriotAct = (game getCountry UnitedStates).hasMarker(PatriotAct)
    // We must filter against countries in the game, so we don't try
    // to access Mali, Nigeria during a Labyrinth scenario!
    val adjFilter = (adjName: String) => {
      game.hasCountry(_.name == adjName) &&
      (patriotAct == false ||
        ((name, adjName) match {
          case (UnitedStates, other) => other == Canada
          case (other, UnitedStates) => other == Canada
          case _                     => true
        })
      )
    }
    //  If QatariCrisis in play then SaudiArabia, GulfStates, Yemen, Iran are all
    //  considered adjacent
    val names = if (globalEventInPlay(QatariCrisis) && qatariCrisisAdjacencyMap.contains(name))
      qatariCrisisAdjacencyMap(name)
    else
      adjacencyMap(name)
    names.filter(adjFilter)
  }
  def areAdjacent(name1: String, name2: String) = getAdjacent(name1) contains name2

  // Shortest distance between countries
  def distance(source: String, target: String): Int = {
    def measure(current: String, visited: Set[String]): Option[Int] = {
      if (current == target)
        Some(0)
      else {
        getAdjacent(current).filterNot(visited) match {
          case Nil       => None
          case adjacents =>
            val paths = adjacents.map(a => measure(a, visited ++ adjacents)).flatten.sorted
            paths match {
              case Nil => None
              case x :: _ => Some(1 + x)
            }
        }
      }
    }
    measure(source, Set.empty).get
  }

  //  Return a list of countries with at least 1 cell that are closest to the
  //  target country
  def closestWithCells(target: String, allowSadr: Boolean = false): List[String] = {
    val isCandidate = (c: Country) =>
      c.name != target &&
      (if (allowSadr) c.totalCells > 0 else c.pieces.totalCells > 0)
    val candidates = countryNames(game.countries.filter(isCandidate))
    val ordered = (candidates.map(name => (name, distance(name, target))))
      .sortWith((a, b) => a._2 < b._2)
    if (ordered.isEmpty)
      Nil
    else
      ordered
        .takeWhile(_._2 == ordered.head._2)
        .map(_._1)
  }

  val PersionGulfExporterNames = SaudiArabia::GulfStates::Iraq::Iran::Nil

  //  When Travel Ban is in effect, no travel to the US from these
  //  countries.
  def isTravelBanCountry(name: String) = {
    if (globalEventInPlay(TravelBan)) {
      val alwaysBanned = Set(Iran, Iraq, Libya, Somalia, Sudan, Syria, Yemen)

      if (alwaysBanned contains name)
        true
      else if (game isNonMuslim name)
        false
      else {
        val m = game.getMuslim(name)
        m.civilWar || m.inRegimeChange || m.isIslamistRule
      }
    }
    else
      false
  }

  def persianGulfExporters = {
    val names = if (isIranSpecialCase)
      PersionGulfExporterNames.filterNot(_ == Iran)
    else
      PersionGulfExporterNames
    game.getMuslims(names)
  }

  def nonPersianGulfExporters =
    game.muslims.filter(m => m.oilExporter && !PersionGulfExporterNames.contains(m.name))

  def isPersionGulflExporter(name: String) = countryNames(persianGulfExporters) contains name
  def isNonPersionGulflExporter(name: String) = countryNames(nonPersianGulfExporters) contains name

  def plotsToStrings(plots: List[Plot], visible: Boolean = true): List[String] =
    (plots.size, visible) match {
      case (0, _)     => List(tr"none")
      case (n, false) => List(amountOf(n, "hidden plot"))
      case (_, true)  => plots.sorted.map(_.name)
    }

  def plotsDisplay(plots: List[Plot], visible: Boolean = true): String = (plots.size, visible) match {
    case (0, _)     => "none"
    case (n, false) => amountOf(n, "hidden plot")
    case (_, true)  => plots.sorted.map(_.name).mkString(", ")
  }

  def mapPlotsDisplay(plots: List[PlotOnMap], visible: Boolean = true): String = {
    val lashed = plots count (_.backlashed)
    (plots.size, visible) match {
      case (0, _)                   => "none"
      case (n, false) if lashed > 0 => tr"${amountOf(n, "hidden plot")}, $lashed backlashed"
      case (n, false)               => amountOf(n, "hidden plot")
      case (_, true)                => plots.sorted.map(_.toString).mkString(", ")
    }
  }

  // Used to describe event markers that represent troops.
  // prestigeLoss: if true, the marker's presence during a plot will cause loss of prestige
  case class TroopsMarker(marker: CountryMarker, num: Int, canDeploy: Boolean, prestigeLoss: Boolean) {
    val name = marker.name
  }
  // When removing troop markers, the Bot will choose the first one
  // based on the following sort order.
  // - markers represent smaller numbers of troops come first
  // - markers that suffer prestige loss come first??
  implicit val TroopsMarkerOrdering: Ordering[TroopsMarker] = new Ordering[TroopsMarker] {
    def compare(x: TroopsMarker, y: TroopsMarker) =
      if (x.num == y.num)
        y.prestigeLoss compare x.prestigeLoss // reversed
      else
        x.num compare y.num
  }

  sealed trait EventMarker {
    val name: String
  }

  implicit val EventMarkerOrdering: Ordering[EventMarker] =
    Ordering.by { m: EventMarker => m.name }

  case class GlobalMarker(name: String) extends EventMarker {
    override def toString() = name
  }

  implicit val GlobalMarkerOrdering: Ordering[GlobalMarker] =
    Ordering.by { m: GlobalMarker => m.name }

  case class CountryMarker(name: String) extends EventMarker {
    override def toString() = name
  }

  implicit val CountryMarkerOrdering: Ordering[CountryMarker] =
      Ordering.by { m: CountryMarker => m.name }

  // Global Markers
  val Abbas                     = GlobalMarker("Abbas")
  val AnbarAwakening            = GlobalMarker("Anbar Awakening")
  val SaddamCaptured            = GlobalMarker("Saddam Captured")
  val Wiretapping               = GlobalMarker("Wiretapping")
  val EnhancedMeasures          = GlobalMarker("Enhanced Measures")
  val Renditions                = GlobalMarker("Renditions")
  val LeakWiretapping           = GlobalMarker("Leak-Wiretapping")
  val LeakEnhancedMeasures      = GlobalMarker("Leak-Enhanced Measures")
  val LeakRenditions            = GlobalMarker("Leak-Renditions")
  val VieiraDeMelloSlain        = GlobalMarker("Vieira de Mello Slain")
  val AlAnbar                   = GlobalMarker("Al-Anbar")
  val MaerskAlabama             = GlobalMarker("Maersk Alabama")
  val Fracking                  = GlobalMarker("Fracking")
  val BloodyThursday            = GlobalMarker("Bloody Thursday")
  val Censorship                = GlobalMarker("Censorship")
  val Pirates1                  = GlobalMarker("Pirates1") // From the base game
  val Pirates2                  = GlobalMarker("Pirates2")  // From the awakening expansion
  val Sequestration             = GlobalMarker("Sequestration")
  val Smartphones               = GlobalMarker("Smartphones")
  val ThreeCupsOfTea            = GlobalMarker("3 Cups of Tea")
  val TrumpTweetsON             = GlobalMarker("Trump Tweets ON")
  val TrumpTweetsOFF            = GlobalMarker("Trump Tweets OFF")
  val Euroscepticism            = GlobalMarker("Populism/Euroscepticism")
  val EarlyExit                 = GlobalMarker("Early Exit")
  val QatariCrisis              = GlobalMarker("Qatari Crisis")
  val SouthChinaSeaCrisis       = GlobalMarker("South China Sea Crisis")
  val USNKSummit                = GlobalMarker("US/NK Summit") // Blocks play of Korean Crisis from Awakening Cards
  val GulenMovement             = GlobalMarker("Gulen Movement")
  val TravelBan                 = GlobalMarker("Travel Ban")
  val AlBaghdadi                = GlobalMarker("al-Baghdadi")
  val PoliticalIslamismUS       = GlobalMarker("Political Islamism-US")
  val PoliticalIslamismJihadist = GlobalMarker("Political Islamism-Jihadist")
  val USChinaTradeWar           = GlobalMarker("US China Trade War")


  // Country Markers
  val Sadr                     = CountryMarker("Sadr")
  val CTR                      = CountryMarker("CTR")
  val MoroTalks                = CountryMarker("Moro Talks")
  val NEST                     = CountryMarker("NEST")
  val BenazirBhutto            = CountryMarker("Benazir Bhutto")
  val Indo_PakistaniTalks      = CountryMarker("Indo-Pakistani Talks")
  val IraqiWMD                 = CountryMarker("Iraqi WMD")
  val LibyanDeal               = CountryMarker("Libyan Deal")
  val LibyanWMD                = CountryMarker("Libyan WMD")
  val PatriotAct               = CountryMarker("Patriot Act")
  val AbuSayyaf                = CountryMarker("Abu Sayyaf")
  val BhuttoShot               = CountryMarker("Bhutto Shot")
  val FATA                     = CountryMarker("FATA")
  val Advisors                 = CountryMarker("Advisors")
  val UNSCR_1973               = CountryMarker("UNSCR 1973")
  val NATO                     = CountryMarker("NATO")
  val NATO2                    = CountryMarker("NATO-2") // NATO marker from Awakening.  In campaign game, both NATO markers can be in play
  val TradeEmbargoUS           = CountryMarker("Trade Embargo-US")
  val TradeEmbargoJihadist     = CountryMarker("Trade Embargo-Jihadist")
  val TrainingCamps            = CountryMarker("Training Camps")
  val OperationServal          = CountryMarker("Operation Serval")
  val TehranBeirutLandCorridor = CountryMarker("Tehran-Beirut Land Corridor")
  val BREXIT                   = CountryMarker("BREXIT")

  //  Map Markers to their Card Associations.
  //  This is needed by the "Bowling Green Massacre" event so
  //  we can determine which role the marker is associated with for
  //  the Bot decision

  val GlobalMarkers: Map[GlobalMarker, CardAssociation] = Map(
    Abbas -> US, AnbarAwakening -> US, SaddamCaptured -> US, Wiretapping -> US, EnhancedMeasures -> US,
    Renditions -> US, VieiraDeMelloSlain -> Jihadist, AlAnbar -> Jihadist, MaerskAlabama -> US,
    Fracking -> US, BloodyThursday -> Jihadist, Censorship -> Jihadist, Pirates1 -> Jihadist,
    Pirates2 -> Jihadist, Sequestration -> Jihadist,  Smartphones -> US, ThreeCupsOfTea -> Jihadist,
    LeakWiretapping -> Jihadist,
    LeakEnhancedMeasures -> Jihadist, LeakRenditions -> Jihadist, TrumpTweetsON -> US,
    TrumpTweetsOFF -> Unassociated, Euroscepticism -> US, EarlyExit -> Jihadist,
    QatariCrisis -> Jihadist, SouthChinaSeaCrisis -> Jihadist, USNKSummit -> US,
    GulenMovement -> Unassociated, TravelBan -> US, AlBaghdadi -> Jihadist, PoliticalIslamismUS -> US,
    PoliticalIslamismJihadist -> Jihadist, USChinaTradeWar -> Unassociated
  )

  val CountryMarkers: Map[CountryMarker, CardAssociation] = Map(
    Sadr -> Jihadist, CTR -> US, MoroTalks -> US, NEST -> US, BenazirBhutto -> US,
    Indo_PakistaniTalks -> US, IraqiWMD -> US, LibyanDeal -> US, LibyanWMD -> US, PatriotAct -> US,
    AbuSayyaf -> Jihadist, BhuttoShot -> Jihadist, FATA -> Jihadist, Advisors -> US, UNSCR_1973 -> US,
    NATO -> US, NATO2 -> US, TrainingCamps -> Jihadist, OperationServal -> US,
    TehranBeirutLandCorridor -> Jihadist, BREXIT -> US,
    TradeEmbargoUS -> US, TradeEmbargoJihadist -> Jihadist
  )


  // Lapsing Event card numbers
  val Biometrics          = 2
  val TheDoorOfItjihad    = 47
  val GTMO                = 114
  val OilPriceSpike1      = 117
  val OilPriceSpike2      = 118
  val Ferguson            = 166
  val IslamicMaghreb      = 169
  val ArabWinter          = 173
  val KoreanCrisis        = 179
  val USConsulateAttacked = 199
  val EbolaScare          = 204
  val OilPriceSpike3      = 236
  val Truce               = 239
  val ExpandedROE         = 271
  val FullyResourcedCOIN  = 273
  val SiegeofMosul        = 278
  val StraitofHormuz      = 289
  val PublicDebate        = 306 // Not playable in solo game
  val USBorderCrisis      = 337
  val EUBolstersIranDeal  = 340
  val FakeNews            = 355
  val OPECProductionCut   = 356


  val LapsingCards = List(
    Biometrics, TheDoorOfItjihad, GTMO, OilPriceSpike1, OilPriceSpike2, Ferguson,
    IslamicMaghreb, ArabWinter, KoreanCrisis, USConsulateAttacked, EbolaScare, OilPriceSpike3,
    FullyResourcedCOIN, SiegeofMosul, StraitofHormuz, PublicDebate, USBorderCrisis,
    EUBolstersIranDeal, FakeNews, OPECProductionCut
  )

  val OilSpikeCards = Set(OilPriceSpike1, OilPriceSpike2, OilPriceSpike3)

  // From page 4 of Forever War manual.
  val PersonalityCards = Set(110, 111, 112, 115, 116, 215, 216, 219, 225, 237, 328, 329, 338, 342, 352)

  type CardEvent            = (Role, Boolean) => Unit
  type EventConditions      = (Role, Boolean) => Boolean
  type EventAlertsPlot      = (String, Plot) => Boolean   // Country Name, Plot
  type EventRemovesLastCell = () => Boolean
  val AlwaysPlayable: EventConditions =  (_, _) => true
  val NeverPlayable: EventConditions =  (_, _) => false
  val DoesNotAlertPlot: EventAlertsPlot = (_, _) => false
  val CannotNotRemoveLastCell: EventRemovesLastCell = () => false

  sealed trait CardRemoval
  case object NoRemove       extends CardRemoval
  case object Remove         extends CardRemoval
  case object USRemove       extends CardRemoval
  case object JihadistRemove extends CardRemoval

  sealed trait CardLapsing
  case object NoLapsing       extends CardLapsing
  case object Lapsing         extends CardLapsing
  case object USLapsing       extends CardLapsing
  case object JihadistLapsing extends CardLapsing

  val AutoTrigger   = true
  val NoAutoTrigger = false

  trait PriorityItem {
    def itemDesc: String
  }

  class Card(
    val number: Int,
    val cardName: String,
    val association: CardAssociation,
    val printedOps: Int,
    val remove: CardRemoval,
    val lapsing: CardLapsing,
    val autoTrigger: Boolean = false) extends PriorityItem {

    def itemDesc = numAndName
    // Used by the US Bot to determine if the executing the event would alert a plot
    // in the given country
    def eventAlertsPlot(countryName: String, plot: Plot): Boolean = false

    // Used by the US Bot to determine if the executing the event would remove
    // the last cell on the map resulting in victory.
    def eventRemovesLastCell(): Boolean = false

    // When the Enhanced Jihadist Bot is in play and the
    // difficulty level is Easy or Medium US associated events
    // will trigger during the Jihadsit turn.  But we do not
    // want to trigger a US associated event if it would result
    // in an immediated US victory.
    // This function can be overridden by cards to police this.
    def eventWouldResultInVictoryFor(role: Role): Boolean = false

    // Returns true if the printed conditions of the event are satisfied
    def eventConditionsMet(role: Role): Boolean = false

    // Returns true if the Bot associated with the given role will execute the event
    // on its turn.  This implements the special Bot instructions for the event.
    // When the event is triggered as part of the Human players turn, this is NOT used.
    def botWillPlayEvent(role: Role): Boolean = true

    // Carry out the event for the given role.
    // forTrigger will be true if the event was triggered during the human player's turn
    // and it associated with the Bot player.
    def executeEvent(role: Role): Unit = ()

    def ops: Int = printedOps

    def numAndName = tr"#$number $cardName"

    override def toString() = tr"${numAndName} (${opsString(ops)})"

    def eventIsPlayable(role: Role): Boolean =
      (association == Unassociated || association == role) && eventConditionsMet(role)

    def eventWillTrigger(opponentRole: Role): Boolean = {
      association  == opponentRole &&
      (opponentRole == game.botRole || enhBotEasiest() || enhBotEasier()) &&
      eventConditionsMet(opponentRole)
    }

    def markLapsingAfterExecutingEvent(role: Role) = (lapsing, role) match {
      case (Lapsing, _)                => true
      case (USLapsing, US)             => true
      case (JihadistLapsing, Jihadist) => true
      case _                           => false
    }

    def removeAfterExecutingEvent(role: Role) = (remove, role) match {
      case (Remove, _)                => true
      case (USRemove, US)             => true
      case (JihadistRemove, Jihadist) => true
      case _                          => false
    }
  }

    // Sort by card number
  implicit val CardOrdering: Ordering[Card] = new Ordering[Card] {
    def compare(x: Card, y: Card) = x.number compare y.number
  }

  sealed trait TurnAction {
    def name: String  // Used for quantifying type in save game files
  }
  sealed trait CardPlay extends TurnAction {
    val role: Role
    def numCards: Int
  }

  // Some events allow the play of an additional card.
  // In come cases this card counts as the second card of the
  // action phase.  In other cases this card is an "additional"
  // card played during the action phase and does not count as
  // one of the two cards that make up an action phase.
  sealed trait AddedCard
  case class SecondCard(num: Int) extends AddedCard
  case class AdditionalCard(num: Int) extends AddedCard

  // Used to keep track of cards played during the current turn
  // for display purposes only.  This is stored in the game state.
  // Some cards allow the play of a second card (#48 Adam Gadahn, #53 Madrassas)
  case class PlayedCard(role: Role, cardNum: Int, addedCard: Option[AddedCard]) extends CardPlay {
    override def name = "PlayedCard"

    override def numCards = addedCard match {
      case Some(SecondCard(_)) => 2
      case _ => 1
    }

    override def toString() = {
        addedCard match {
        case None => tr"$role plays ${cardNumAndName(cardNum)}"
        case Some(SecondCard(num)) => tr"$role plays ${cardNumAndName(cardNum)} and ${cardNumAndName(num)}"
        case Some(AdditionalCard(num)) => tr"$role plays ${cardNumAndName(cardNum)} with addtional ${cardNumAndName(num)}"
      }
    }
  }

  case class PlayedReassement(card1: Int, card2: Int) extends CardPlay {
    val role = US
    override def name = "PlayedReassessment"
    override def numCards = 2
    override def toString() = tr"$role plays ${cardNumAndName(card1)} and ${cardNumAndName(card2)} for reassessment"
  }

  case class USDiscardedLastCard(cardNumber: Int) extends TurnAction {
    val role = US
    override def name = "USDiscardedLastCard"
    override def toString() = tr"$US discards last card ${cardNumAndName(cardNumber)}"
  }

  case class VoluntaryCadreRemoval(num: Int) extends TurnAction {
    override def name = "VoluntaryCadreRemoval"
    override def toString() = tr"Jihadist removes ${amountOf(num, "cadre")}"
  }

  case class EndOfActionPhase(role: Role, phaseNum: Int, numPlots: Int) extends TurnAction {
    override def name = "EndOfActionPhase"
    override def toString() = {
      val suffix = role match {
        case US => tr", ${amountOf(numPlots, "unblocked plot")} resolved"
        case _ => ""
      }
      tr"End of ${ordinal(phaseNum)} $role action phase$suffix"
    }
  }

  case class AdjustmentMade(desc: String) extends TurnAction {
    override def name = "AdjustmentMade"
    override def toString() = tr"Adjustment: $desc"
  }

  object deck {
    import awakening.cards._
    private def entry(card: Card) = (card.number -> card)

    val deckMap: Map[Int, Card] = Map(
      entry(Card_001), entry(Card_002), entry(Card_003), entry(Card_004), entry(Card_005),
      entry(Card_006), entry(Card_007), entry(Card_008), entry(Card_009), entry(Card_010),
      entry(Card_011), entry(Card_012), entry(Card_013), entry(Card_014), entry(Card_015),
      entry(Card_016), entry(Card_017), entry(Card_018), entry(Card_019), entry(Card_020),
      entry(Card_021), entry(Card_022), entry(Card_023), entry(Card_024), entry(Card_025),
      entry(Card_026), entry(Card_027), entry(Card_028), entry(Card_029), entry(Card_030),
      entry(Card_031), entry(Card_032), entry(Card_033), entry(Card_034), entry(Card_035),
      entry(Card_036), entry(Card_037), entry(Card_038), entry(Card_039), entry(Card_040),
      entry(Card_041), entry(Card_042), entry(Card_043), entry(Card_044), entry(Card_045),
      entry(Card_046), entry(Card_047), entry(Card_048), entry(Card_049), entry(Card_050),
      entry(Card_051), entry(Card_052), entry(Card_053), entry(Card_054), entry(Card_055),
      entry(Card_056), entry(Card_057), entry(Card_058), entry(Card_059), entry(Card_060),
      entry(Card_061), entry(Card_062), entry(Card_063), entry(Card_064), entry(Card_065),
      entry(Card_066), entry(Card_067), entry(Card_068), entry(Card_069), entry(Card_070),
      entry(Card_071), entry(Card_072), entry(Card_073), entry(Card_074), entry(Card_075),
      entry(Card_076), entry(Card_077), entry(Card_078), entry(Card_079), entry(Card_080),
      entry(Card_081), entry(Card_082), entry(Card_083), entry(Card_084), entry(Card_085),
      entry(Card_086), entry(Card_087), entry(Card_088), entry(Card_089), entry(Card_090),
      entry(Card_091), entry(Card_092), entry(Card_093), entry(Card_094), entry(Card_095),
      entry(Card_096), entry(Card_097), entry(Card_098), entry(Card_099), entry(Card_100),
      entry(Card_101), entry(Card_102), entry(Card_103), entry(Card_104), entry(Card_105),
      entry(Card_106), entry(Card_107), entry(Card_108), entry(Card_109), entry(Card_110),
      entry(Card_111), entry(Card_112), entry(Card_113), entry(Card_114), entry(Card_115),
      entry(Card_116), entry(Card_117), entry(Card_118), entry(Card_119), entry(Card_120),
      entry(Card_121), entry(Card_122), entry(Card_123), entry(Card_124), entry(Card_125),
      entry(Card_126), entry(Card_127), entry(Card_128), entry(Card_129), entry(Card_130),
      entry(Card_131), entry(Card_132), entry(Card_133), entry(Card_134), entry(Card_135),
      entry(Card_136), entry(Card_137), entry(Card_138), entry(Card_139), entry(Card_140),
      entry(Card_141), entry(Card_142), entry(Card_143), entry(Card_144), entry(Card_145),
      entry(Card_146), entry(Card_147), entry(Card_148), entry(Card_149), entry(Card_150),
      entry(Card_151), entry(Card_152), entry(Card_153), entry(Card_154), entry(Card_155),
      entry(Card_156), entry(Card_157), entry(Card_158), entry(Card_159), entry(Card_160),
      entry(Card_161), entry(Card_162), entry(Card_163), entry(Card_164), entry(Card_165),
      entry(Card_166), entry(Card_167), entry(Card_168), entry(Card_169), entry(Card_170),
      entry(Card_171), entry(Card_172), entry(Card_173), entry(Card_174), entry(Card_175),
      entry(Card_176), entry(Card_177), entry(Card_178), entry(Card_179), entry(Card_180),
      entry(Card_181), entry(Card_182), entry(Card_183), entry(Card_184), entry(Card_185),
      entry(Card_186), entry(Card_187), entry(Card_188), entry(Card_189), entry(Card_190),
      entry(Card_191), entry(Card_192), entry(Card_193), entry(Card_194), entry(Card_195),
      entry(Card_196), entry(Card_197), entry(Card_198), entry(Card_199), entry(Card_200),
      entry(Card_201), entry(Card_202), entry(Card_203), entry(Card_204), entry(Card_205),
      entry(Card_206), entry(Card_207), entry(Card_208), entry(Card_209), entry(Card_210),
      entry(Card_211), entry(Card_212), entry(Card_213), entry(Card_214), entry(Card_215),
      entry(Card_216), entry(Card_217), entry(Card_218), entry(Card_219), entry(Card_220),
      entry(Card_221), entry(Card_222), entry(Card_223), entry(Card_224), entry(Card_225),
      entry(Card_226), entry(Card_227), entry(Card_228), entry(Card_229), entry(Card_230),
      entry(Card_231), entry(Card_232), entry(Card_233), entry(Card_234), entry(Card_235),
      entry(Card_236), entry(Card_237), entry(Card_238), entry(Card_239), entry(Card_240),
      entry(Card_241), entry(Card_242), entry(Card_243), entry(Card_244), entry(Card_245),
      entry(Card_246), entry(Card_247), entry(Card_248), entry(Card_249), entry(Card_250),
      entry(Card_251), entry(Card_252), entry(Card_253), entry(Card_254), entry(Card_255),
      entry(Card_256), entry(Card_257), entry(Card_258), entry(Card_259), entry(Card_260),
      entry(Card_261), entry(Card_262), entry(Card_263), entry(Card_264), entry(Card_265),
      entry(Card_266), entry(Card_267), entry(Card_268), entry(Card_269), entry(Card_270),
      entry(Card_271), entry(Card_272), entry(Card_273), entry(Card_274), entry(Card_275),
      entry(Card_276), entry(Card_277), entry(Card_278), entry(Card_279), entry(Card_280),
      entry(Card_281), entry(Card_282), entry(Card_283), entry(Card_284), entry(Card_285),
      entry(Card_286), entry(Card_287), entry(Card_288), entry(Card_289), entry(Card_290),
      entry(Card_291), entry(Card_292), entry(Card_293), entry(Card_294), entry(Card_295),
      entry(Card_296), entry(Card_297), entry(Card_298), entry(Card_299), entry(Card_300),
      entry(Card_301), entry(Card_302), entry(Card_303), entry(Card_304), entry(Card_305),
      entry(Card_306), entry(Card_307), entry(Card_308), entry(Card_309), entry(Card_310),
      entry(Card_311), entry(Card_312), entry(Card_313), entry(Card_314), entry(Card_315),
      entry(Card_316), entry(Card_317), entry(Card_318), entry(Card_319), entry(Card_320),
      entry(Card_321), entry(Card_322), entry(Card_323), entry(Card_324), entry(Card_325),
      entry(Card_326), entry(Card_327), entry(Card_328), entry(Card_329), entry(Card_330),
      entry(Card_331), entry(Card_332), entry(Card_333), entry(Card_334), entry(Card_335),
      entry(Card_336), entry(Card_337), entry(Card_338), entry(Card_339), entry(Card_340),
      entry(Card_341), entry(Card_342), entry(Card_343), entry(Card_344), entry(Card_345),
      entry(Card_346), entry(Card_347), entry(Card_348), entry(Card_349), entry(Card_350),
      entry(Card_351), entry(Card_352), entry(Card_353), entry(Card_354), entry(Card_355),
      entry(Card_356), entry(Card_357), entry(Card_358), entry(Card_359), entry(Card_360),
    )
    def isValidCardNumber(num: Int): Boolean = deckMap.contains(num)
    def apply(num: Int): Card      = deckMap(num)  // Allows deck(4) to get a specific card
    def cards: List[Card]          = deckMap.valuesIterator.toList.sorted
    def lapsing: List[Card]        = cards.filter(_.lapsing != NoLapsing)
    def removable: List[Card]      = cards.filter(_.remove != NoRemove)

  }

  def cardNumAndName(number: Int): String = {
    deck(number).numAndName
  }
  def cardNumsAndNames(xs: List[Int]): String = xs.sorted.map(cardNumAndName).mkString(", ")

  // Add a Played Card to the list of plays
  def addPlayedCard(role: Role, cardNum: Int): Unit ={
    game = game.copy(turnActions = PlayedCard(role, cardNum, None) :: game.turnActions)
  }

  // Add a second card to the most recent Played Card
  // in the list of plays.  The will be done by events
  // and the card counts as the 2nd card of the action phase
  def addSecondCardToPlayedCard(cardNum: Int): Unit = {
    val newActions = game.turnActions match {
      case PlayedCard(role, firstCard, None) :: others =>
        PlayedCard(role, firstCard, Some(SecondCard(cardNum))) :: others
      case PlayedCard(role, firstCard, Some(_)) :: others =>
        throw new IllegalStateException("Cannot add second card. Current PlayedCard already has an added card.")
      case _ =>
        throw new IllegalStateException("Cannot add second card here.")
    }
    game = game.copy(turnActions = newActions)
  }

  // Add an additional card to the most recent Played Card
  // in the list of plays.  The will be done by events
  // and the card does not count one of the cards oof the
  // current action phase
  def addAdditionalCardToPlayedCard(cardNum: Int): Unit = {
    val newActions = game.turnActions match {
      case PlayedCard(role, firstCard, None) :: others =>
        PlayedCard(role, firstCard, Some(AdditionalCard(cardNum))) :: others
      case PlayedCard(role, firstCard, Some(_)) :: others =>
        throw new IllegalStateException("Cannot add additional card. Current PlayedCard already has an added card.")
      case _ =>
        throw new IllegalStateException("Cannot add additional card here.")
    }
    game = game.copy(turnActions = newActions)
  }

  sealed abstract class PieceType(val name: String) {
    def singular        = name
    def plural          = s"${name}s"

    override def toString() = I18n.tr(plural)
  }

  object PieceType {
    def apply(name: String): PieceType = AllPieceTypes find (_.name == name) getOrElse {
      throw new IllegalArgumentException(s"Invalid name for PieceType: $name")
    }
  }

  case object USTroops extends PieceType("US Troop")
  case object Militia extends PieceType("Militia") {
    override def plural = singular
  }
  case object SleeperCells extends PieceType("Sleeper Cell")
  case object ActiveCells extends PieceType("Active Cell")

  val USPieces        = List(USTroops, Militia)
  val JihadistPieces  = List(SleeperCells, ActiveCells)
  val Cells           = List(SleeperCells, ActiveCells)
  val FlippablePieces = List(SleeperCells, ActiveCells)
  val AllPieceTypes   = USPieces ::: JihadistPieces

  val rolePieces: Map[Role, List[PieceType]] = Map(
    US       -> USPieces,
    Jihadist -> JihadistPieces,
  )

  def owner(pieceType: PieceType): Role = pieceType match {
    case t if USPieces contains t   => US
    case _                          => Jihadist
  }

  def getFlippedPieceType(pieceType: PieceType): PieceType = {
    pieceType match {
      case SleeperCells => ActiveCells
      case ActiveCells => SleeperCells
      case _ => throw new IllegalArgumentException(s"getFlippedPieceType called with $pieceType")
    }
  }

  def amtPiece(num: Int, pieceType: PieceType) =
    amountOf(num, pieceType.singular, Some(pieceType.plural))

  // Class to keep track of the pieces in a particular country
  case class Pieces(
    usTroops: Int     = 0,
    militia: Int      = 0,
    sleeperCells: Int = 0,
    activeCells: Int  = 0,
  ) {
    val totalTroops = usTroops
    val totalCells = sleeperCells + activeCells
    val troopsAndMilitia = usTroops + militia

    def totalOf(pieceType: PieceType): Int = pieceType match {
      case USTroops     => usTroops
      case Militia      => militia
      case SleeperCells => sleeperCells
      case ActiveCells  => activeCells
    }

    def totalOf(pieceTypes: Iterable[PieceType]): Int = pieceTypes
      .foldLeft(0) { (num, piece) => num + totalOf(piece) }

    def totalForRole(role: Role) = totalOf(rolePieces(role))
    def total = totalOf(AllPieceTypes)
    def isEmpty = (total == 0)
    def nonEmpty = !isEmpty
    def descriptions = AllPieceTypes
      .filter(totalOf(_) > 0)
      .map(t => amtPiece(totalOf(t), t))

    override def toString() =
      if (isEmpty) tr"none"
      else descriptions.mkString(", ")

    // Return true of this Pieces instance contains at least all of the specified pieces.
    def contains(query: Pieces): Boolean = AllPieceTypes
      .forall(t => totalOf(t) >= query.totalOf(t))

    // Return true if this Pieces instance has at least one of the given piece type
    def has(pt: PieceType): Boolean = totalOf(pt) > 0

    // Return true if this Pieces instance has at least one of any of the given piece types
    def has(pts: Iterable[PieceType]): Boolean = totalOf(pts) > 0

    def set(num: Int, pieceType: PieceType): Pieces = pieceType match {
      case USTroops     => copy(usTroops = num)
      case Militia      => copy(militia = num)
      case SleeperCells => copy(sleeperCells = num)
      case ActiveCells  => copy(activeCells = num)
    }

    def add(num: Int, pieceType: PieceType): Pieces = pieceType match {
      case USTroops     => copy(usTroops = usTroops + num)
      case Militia      => copy(militia = militia + num)
      case SleeperCells => copy(sleeperCells = sleeperCells + num)
      case ActiveCells  => copy(activeCells = activeCells + num)
    }

    def remove(num: Int, pieceType: PieceType): Pieces = pieceType match {
      case USTroops     => copy(usTroops = (usTroops - num) max 0)
      case Militia      => copy(militia = (militia - num) max 0)
      case SleeperCells => copy(sleeperCells = (sleeperCells - num) max 0)
      case ActiveCells  => copy(activeCells = (activeCells - num) max 0)
    }

    def only(pieceTypes: Iterable[PieceType]): Pieces = pieceTypes
      .foldLeft(Pieces()) { (pieces, t) => pieces.add(totalOf(t), t) }

    def only(pieceType: PieceType): Pieces = Pieces()
      .add(totalOf(pieceType), pieceType)

    def except(pieceTypes: Iterable[PieceType]): Pieces = pieceTypes
      .foldLeft(this) { (pieces, t) => pieces.set(0, t) }

    def except(pieceType: PieceType): Pieces = except(Seq(pieceType))

    def + (added: Pieces): Pieces = Pieces(
      usTroops     = usTroops + added.usTroops,
      militia      = militia + added.militia,
      sleeperCells = sleeperCells + added.sleeperCells,
      activeCells  = activeCells + added.activeCells,
    )

    def - (removed: Pieces): Pieces = Pieces(
      usTroops     = (usTroops - removed.usTroops) max 0,
      militia      = (militia - removed.militia) max 0,
      sleeperCells = (sleeperCells - removed.sleeperCells) max 0,
      activeCells  = (activeCells - removed.activeCells) max 0,
    )

    def getTypes: List[PieceType] = AllPieceTypes.filter(has)

    // Convert to a list where each the piece type of each piece occupies
    // and entry in the list.
    def explode(order: List[PieceType] = AllPieceTypes): List[PieceType] =
      order
        .flatMap { pieceType => List.fill(totalOf(pieceType))(pieceType) }
  }

  object Pieces {
    def fromTypes(collection: Iterable[PieceType]) =
      collection
        .foldLeft(Pieces()) {
          (pieces, t) => pieces.add(1, t)
        }
  }

  sealed trait Country extends PriorityItem {
    val name: String
    val governance: Int
    val pieces: Pieces
    val cadres: Int
    val plots: List[PlotOnMap]
    val markers: List[CountryMarker]
    val wmdCache: Int        // Number of WMD plots cached
    val truce: Boolean

    def itemDesc = name
    def isMuslim: Boolean
    def isNonMuslim: Boolean = !isMuslim

    def isUntested: Boolean
    def isTested = !isUntested
    def isGood         = governance == Good
    def isFair         = governance == Fair
    def isPoor         = governance == Poor
    def isIslamistRule = governance == IslamistRule

    def hasMarker(marker: CountryMarker) = markers.contains(marker)
    def countMarker(marker: CountryMarker) = markers.count(_ == marker)

    def cellPieces = pieces.totalCells
    def hasSadr    = hasMarker(Sadr)
    def totalCells = cellPieces + (if (hasSadr) 1 else 0)
    def hasCadre   = cadres > 0
    def troopsMarkers: List[TroopsMarker] = markers collect {
      case NATO            => TroopsMarker(NATO,            2, canDeploy = true,  prestigeLoss = true)
      case NATO2           => TroopsMarker(NATO2,           2, canDeploy = true,  prestigeLoss = true)
      case UNSCR_1973      => TroopsMarker(UNSCR_1973,      1, canDeploy = false, prestigeLoss = false)
      case OperationServal => TroopsMarker(OperationServal, 1, canDeploy = false,  prestigeLoss = true)
    }

    def markerTroops: Int = troopsMarkers.foldLeft(0) { (total, tm) => total + tm.num }
    def deployableMarkerTroops = troopsMarkers
      .filter(_.canDeploy)
      .foldLeft(0) { (total, tm) => total + tm.num }
    def markerTroopsThatAffectPrestige: Int = troopsMarkers
      .foldLeft(0) { (total, tm) => total + (if (tm.prestigeLoss) tm.num else 0) }
    def totalTroops = pieces.totalTroops + markerTroops
    def totalDeployableTroops = if (isHuman(US))
      pieces.usTroops + deployableMarkerTroops
    else
      pieces.usTroops  // Bot never deploys marker troops
    def totalTroopsThatAffectPrestige = pieces.usTroops + markerTroopsThatAffectPrestige
    def numAdvisors = countMarker(Advisors)

    def canDeployTo(ops: Int): Boolean
    def maxDeployFrom: Int
    def canDeployFrom(ops: Int) = !truce && maxDeployFrom > 0

    def hasPlots = plots.nonEmpty
    def warOfIdeasOK(ops: Int, ignoreRegimeChange: Boolean = false): Boolean
    def recruitOK(madrassas: Boolean): Boolean =
      !truce &&
      (hasCadre || totalCells > 0 || (madrassas && (isPoor || isIslamistRule)))
    def autoRecruit: Boolean
    def recruitSucceeds(die: Int): Boolean
    def canTakeMilitia: Boolean
    def disruptAffectsPrestige: Boolean

    def hasAdjacent(test: Country => Boolean): Boolean =
      game.getCountries(getAdjacent(name)).exists(test)
  }

  case class NonMuslimCountry(
    name: String,
    governance: Int              = Good,
    pieces: Pieces               = Pieces(),
    cadres: Int                  = 0,
    plots: List[PlotOnMap]       = Nil,
    markers: List[CountryMarker] = Nil,
    postureValue: String         = PostureUntested,
    recruitOverride: Int         = 0,
    wmdCache: Int                = 0,  // Number of WMD plots cached
    iranSpecialCase: Boolean     = false
  ) extends Country {

    override val truce: Boolean = false  // Never Truce in Non-Muslim country
    override def isMuslim: Boolean = false

    override def isUntested = posture == PostureUntested &&
                              !(Set(UnitedStates, Israel, Iran) contains name)
    def posture = if (name == UnitedStates) game.usPosture else postureValue
    def isSchengen = Schengen contains name
    def isHard = posture == Hard
    def isSoft = posture == Soft
    def isOppositeUsPosture = isTested && posture != game.usPosture
    def canRemovePosture = isTested && !(iranSpecialCase || name == UnitedStates || name == Israel)
    override def warOfIdeasOK(ops: Int, ignoreRegimeChange: Boolean = false) =
      ops >= governance &&
      !(iranSpecialCase || name == UnitedStates || name == Israel || (isSchengen && lapsingEventInPlay(EUBolstersIranDeal)))

    def recruitNumber = if (name == UnitedKingdom && hasMarker(BREXIT))
      1
    else if (recruitOverride != 0)
      recruitOverride
    else
      governance

    def autoRecruit = false
    def recruitSucceeds(die: Int) = die <= recruitNumber
    def addMarkers(toAdd: CountryMarker*): NonMuslimCountry = this.copy(markers = markers ++ toAdd)
    def removeMarkers(toRemove: CountryMarker*): NonMuslimCountry = {
      var updatedMarkers = markers
      for (marker <- toRemove)
        updatedMarkers.indexOf(marker) match {
          case -1 =>
          case x  => updatedMarkers = updatedMarkers.patch(x, Seq.empty, 1)
        }

      this.copy(markers = updatedMarkers)
    }

    // US posture is stored in the GameState
    def canChangePosture = !(iranSpecialCase || name == UnitedStates || name == Israel)
    def canTakeMilitia = false

    // Normally troops cannot deploy to a non-Muslim country.
    // The exception is the Abu Sayyaf event in the Philippines.
    def canDeployTo(ops: Int) =
      !truce  &&
      ops >= governance &&
      name == Philippines &&
      hasMarker(AbuSayyaf)
    def maxDeployFrom = totalDeployableTroops
    def disruptAffectsPrestige = totalTroopsThatAffectPrestige > 1

    def addPieces(newPieces: Pieces): NonMuslimCountry = copy(pieces = pieces + newPieces)
    def removePieces(removedPieces: Pieces): NonMuslimCountry = copy(pieces = pieces - removedPieces)
    def setPieces(newPieces: Pieces): NonMuslimCountry = copy(pieces = newPieces)

  }

  case class MuslimCountry(
    name: String,
    governance: Int              = GovernanceUntested,
    pieces: Pieces               = Pieces(),
    cadres: Int                  = 0,
    plots: List[PlotOnMap]       = Nil,
    markers: List[CountryMarker] = Nil,
    isSunni: Boolean             = true,
    printedResources: Int        = 0,
    alignment: String            = Neutral,
    oilExporter: Boolean         = false,
    aidMarkers: Int              = 0,
    regimeChange: String         = NoRegimeChange,
    besiegedRegime: Boolean      = false,
    civilWar: Boolean            = false,
    awakening: Int               = 0,  // number of awakening markers
    reaction: Int                = 0,  // number of reaction markers
    wmdCache: Int                = 0,  // Number of WMD plots cached
    truce: Boolean               = false,
  ) extends Country {

    override def isMuslim: Boolean = true

    override def isUntested = governance == GovernanceUntested
    def isAlly      = !isUntested && alignment == Ally
    def isNeutral   = !isUntested && alignment == Neutral
    def isAdversary = !isUntested && alignment == Adversary

    def canExportOil = oilExporter && !hasMarker(TradeEmbargoJihadist)
    def resourceValue = {
      val corridorPlus = if (name == Iran && hasMarker(TehranBeirutLandCorridor)) 1 else 0
      val opecCutMinus = if (canExportOil && game.eventIsLapsing(OPECProductionCut)) 1 else 0
      val spikePlus    = if (canExportOil) (game.oilPriceSpikes) else 0
      val hormuzPlus   = if (game.eventIsLapsing(StraitofHormuz) && isNonPersionGulflExporter(name)) 1 else 0
      val hormuzMinus  = if (game.eventIsLapsing(StraitofHormuz) && isPersionGulflExporter(name)) 1 else 0
      printedResources + corridorPlus + spikePlus + hormuzPlus - hormuzMinus - opecCutMinus
    }

    def isShiaMix = !isSunni
    def inRegimeChange = regimeChange != NoRegimeChange

    def awakeningDelta = awakening - reaction
    def reactionDelta = reaction - awakening

    def addPieces(newPieces: Pieces): MuslimCountry = copy(pieces = pieces + newPieces)
    def removePieces(removedPieces: Pieces): MuslimCountry = copy(pieces = pieces - removedPieces)
    def setPieces(newPieces: Pieces): MuslimCountry = copy(pieces = newPieces)

    // If a muslim country is untest, then it is valid a WoI target.
    override def warOfIdeasOK(ops: Int, ignoreRegimeChange: Boolean = false) =
      !isIslamistRule  &&
      (isUntested      || ops >= governance)  &&
      !(isAdversary    || (isGood && isAlly)) &&
      (!inRegimeChange || ignoreRegimeChange || (totalTroopsAndMilitia - totalCells) >= 5)

    def autoRecruit = {
      val vigilant = game.usResolve(Vigilant)
      isIslamistRule || hasMarker(TrainingCamps) || (!vigilant && (civilWar || inRegimeChange))
    }
    def recruitSucceeds(die: Int) = autoRecruit || die <= governance


    def canTakeMilitia = !(isGood || isIslamistRule)
    def totalTroopsAndMilitia = totalTroops + pieces.militia // Used to calculate hit for attrition
    def disruptAffectsPrestige = totalTroopsAndMilitia > 1 && totalTroopsThatAffectPrestige > 0


    def canTakeAwakeningOrReactionMarker = !(isGood || isIslamistRule || civilWar || underTruce(name))
    def canTakeBesiegedRegimeMarker = !besiegedRegime  // At most one besiegedRegime marker per country
    def canTakeAidMarker = true  // All Muslim countries can take an Aid marker by event
    def caliphateCandidate = civilWar || isIslamistRule || inRegimeChange

    def canDeployTo(ops: Int) =
      !truce &&
      isAlly &&
      !isIslamistRule &&
      ops >= governance

    // To deploy troops out of a regime change country, we must leave behind
    // at least five more troops than cells.  Those troops that are left
    // behind may include marker troops (eg NATO), but marker troops are NOT included
    // in those that can leave.
    // `totalTroops` includes marker troops that cannot move
    def maxDeployFrom = if (inRegimeChange)
      totalDeployableTroops min ((totalTroops - (totalCells + 5)) max 0)
    else
      totalDeployableTroops

    def jihadDRM = -reactionDelta
    def jihadOK = !truce && !isIslamistRule && totalCells > 0 && !(name == Pakistan && hasMarker(BenazirBhutto))
    def majorJihadOK(ops: Int) =
      !truce &&
      !(name == Pakistan && hasMarker(BenazirBhutto)) &&
      totalCells - totalTroopsAndMilitia >= 5 && (
        (isPoor && (ops  > 1 || besiegedRegime)) ||
        (isFair && (ops >= 3 || (ops == 2 && besiegedRegime)))
      )

    def addMarkers(toAdd: CountryMarker*): MuslimCountry = this.copy(markers = markers ++ toAdd)
    def removeMarkers(toRemove: CountryMarker*): MuslimCountry = {
      var updatedMarkers = markers
      for (marker <- toRemove)
        updatedMarkers.indexOf(marker) match {
          case -1 =>
          case x  => updatedMarkers = updatedMarkers.patch(x, Seq.empty, 1)
        }

      this.copy(markers = updatedMarkers)
    }
  }

  val LabyrinthScenario  = 1
  val AwakeningScenario  = 2
  val ForeverWarScenario = 3
  val CampaignScenario   = 4

  trait Scenario {
    val name: String
    val startingMode: GameMode
    val prestige: Int
    val usPosture: String
    val funding: Int
    val availablePlots: List[Plot]     // 1, 2, 3, 4 == WMD
    val removedPlots: List[Plot]
    val countries: List[Country]
    val markersInPlay: List[GlobalMarker]
    val cardsRemoved: List[Int]
    val offMapTroops: Int
    val notes: Seq[String] = Seq.empty
    val allowsCampaign: Boolean
    val caliphateCapital: Option[String] = None

    // Override this if the scenario requires any special setup such
    // as the Jihadist player choosing countries in which to place cells.
    val additionalSetup: () => Unit = () => ()
  }

  // There is a limit of 22 construction arguments for case classes
  // To work around this in the GameState, we will combine a couple of parameters
  case class ExtraCells(available: Int, onMap: Int)
  case class ExtraCellInfo(capacity:Int, available: Int, onMap: Int)
  case class Reserves(us: Int, jihadist: Int)
  case class CardsInHand(us: Int, jihadist: Int)

  // Keeps track of the which countries were the target of
  // -operations
  // -events
  // -improved or tested
  //
  // Some events depend on this.
  case class PhaseTargets(
    ops:                          Set[String] = Set.empty,
    disrupted:                    Set[String] = Set.empty,
    testedOrImprovedToFairOrGood: Set[String] = Set.empty,
    event:                        Set[String] = Set.empty
  ) {
    def wasOpsTarget(name: String)        = ops(name)
    def wasEventTarget(name: String)      = event(name)
    def wasOpsOrEventTarget(name: String) = wasOpsTarget(name) || wasEventTarget(name)
    def wasTestedOrImprovedToFairOrGood(name: String) = testedOrImprovedToFairOrGood(name)
  }

  case class PlotTarget(name: String, isMuslim: Boolean)

  // Keeps track of Plots that are available, resolved, remove from play
  // And also records which countries had plots resolved in the most recent
  // resolve plots phase.
  case class PlotData(
    availablePlots: List[Plot]       = Nil,
    resolvedPlots: List[Plot]        = Nil,
    removedPlots: List[Plot]         = Nil,
    resolvedTargets: Set[PlotTarget] = Set.empty,
    resolvedInGreenOnBlue: Boolean   = false // See Forever War card #301
  ) {
    def numAvailWMD = availablePlots.count(_ == PlotWMD)
    def numRemovedWMD = removedPlots.size
  }

  sealed trait Color {
    val name: String
    val sequence: String
  }

  object Color {
    lazy val all = List(Red, Blue, Cyan, Magenta, Yellow, Green)

    def fromName(name: String): Color = {
      all.find(c => c.name.toLowerCase == name.toLowerCase).getOrElse {
        throw new IllegalArgumentException(s"Invalid color name: $name")
      }
    }

    case object Red extends Color { val name: String = "Red"; val sequence: String = Console.RED; }
    case object Blue extends Color { val name: String = "Blue"; val sequence: String = Console.BLUE; }
    case object Cyan extends Color { val name: String = "Cyan"; val sequence: String = Console.CYAN; }
    // case object Magenta extends Color { val name: String = "Magenta"; val sequence: String = Console.MAGENTA; }
    case object Magenta extends Color { val name: String = "Magenta"; val sequence: String = "\u001B[95m"; }
    case object Yellow extends Color { val name: String = "Yellow"; val sequence: String = Console.YELLOW; }
    case object Green extends Color { val name: String = "Green"; val sequence: String = Console.GREEN; }

    val GameMarker: Option[Color] = Some(Blue)
    val MapMarker: Option[Color] = Some(Yellow)
    val MapPieces: Option[Color] = Some(Magenta)
    val FlipPieces: Option[Color] = Some(Cyan)
    val Event: Option[Color] = Some(Red)
    val Info: Option[Color] = Some(Yellow)
    val Other: Option[Color] = Some(Green)
    val Debug: Option[Color] = Some(Green)
  }

  case class LogEntry(text: String, color: Option[Color])

  // For the lapsing and first plot card, it is possible for'
  // the physical card to be removed by either an event such
  // as Oil Price Spike, or by the draw pile being empty when
  // and event has a side draw a card. (when this happens all
  // lapsing/first plot cards are added to the discard pile before
  // it is reshuffled)
  // When one of these cards is removed during a turn, the
  // Lapsing event is still in effect even though the card
  // has been discarded, and no card can be put in the
  // first plot box.
  // We use this class to keep track of this.

  case class LapsingEntry(cardNumber: Int, discarded: Boolean = false) {
    def display = {
      val suffix = if (cardNumber == Truce)
        game.countries
          .find(_.truce)
          .map(c => s"[${c.name}]")
          .getOrElse("")
      else
        ""
      s"${cardNumAndName(cardNumber)}$suffix"
    }
    override def toString() = (cardNumber, discarded) match {
      case (0, true) => "(marker)" // Zero card number for 1st Plot box marker
      case (n, true) => tr"$display (marker)"
      case _ => display
    }
  }

  implicit val LapsingEventOrdering: Ordering[LapsingEntry] =
    Ordering.by { e: LapsingEntry => e.cardNumber }

  case class SummaryEntry(text: String, color: Option[Color])

  class Summary {
    private val _entries = new ListBuffer[SummaryEntry]

    def entries = _entries.toList

    def add(text: String, color: Option[Color] = None): Unit =
      _entries += SummaryEntry(text, color)

    def addSeq(list: Seq[String]): Unit =
      list.foreach(text => this.add(text, None))
  }

  // Orders caliphate members such that those closest to the
  // capital come first.  By definition the capital will always
  // be the first in the list.
  val CaliphateOrdering: Ordering[String] = new Ordering[String] {
    def compare(x: String, y: String) = {
      val capital = game.caliphateCapital.get
      distance(capital, x) - distance(capital, y)
    }
  }


  // A game segment containing the save point number for the segment,
  // and a summary of the segment.
  case class GameSegment(saveNumber: Int, endOfTurn: Boolean, summary: Seq[String])

  case class GameState(
    scenarioName: String,
    scenarioNotes: Seq[String],
    startingMode: GameMode,  // Labyrinth, Awakening, Forever War
    gameLength: Int,   // Max number of "decks" in game
    deckNumber: Int,  // 1 to gameLength
    campaign: Boolean,
    currentMode: GameMode,  // May switch when playing a campaign game
    humanRole: Role,
    humanAutoRoll: Boolean,
    botDifficulties: List[BotDifficulty],
    turn: Int,
    prestige: Int,
    usPosture: String,
    funding: Int,
    countries: List[Country],
    markers: List[GlobalMarker],
    plotData: PlotData,
    offMapTroops: Int                    = 0,
    reserves: Reserves                   = Reserves(0, 0),
    cardsInUse: Range                    = Range.inclusive(0, 0),  // Range of cards in use (although some may have been removed)
    cardsInHand: CardsInHand             = CardsInHand(0, 0),
    turnActions: List[TurnAction]        = Nil,      // Cards plays/plot resolutions/adjustments etc. (most recent first).
    firstPlotEntry: Option[LapsingEntry] = None,     // Card number
    eventsLapsing: List[LapsingEntry]    = Nil,         // Card numbers currently lapsing
    cardsDiscarded: List[Int]            = Nil,
    cardsRemoved: List[Int]              = Nil,         // Card numbers removed from the game.
    targetsThisPhase: PhaseTargets       = PhaseTargets(),
    targetsLastPhase: PhaseTargets       = PhaseTargets(),
    caliphateCapital: Option[String]     = None,
    ignoreVictory: Boolean               = false,
    botLogging: Boolean                  = false,
    botEnhancements: Boolean             = false, // Use enhancements to official Awakening bot algorithms
    enhBotDifficulty: EnhBotDifficulty   = EnhBotNormal,
    manualDieRolls: Boolean              = false,  // Overrides humanAutoRoll
    history: Vector[GameSegment]         = Vector.empty,
    description: String                  = "",
    showColor: Boolean                   = true,
    log: Vector[LogEntry]                = Vector.empty, // Log of the current game segment
    saveName: String                     = "") {         // The name is not saved to disk it is set when the game is loaded

    def useExpansionRules   = currentMode == AwakeningMode || currentMode == ForeverWarMode
    def scenarioNameDisplay = if (campaign) tr"$scenarioName -- Campaign" else scenarioName

    def botRole = if (humanRole == US) Jihadist else US

    def usResolve(name: BotDifficulty) = botRole == US && (botDifficulties contains name)
    def jihadistIdeology(name: BotDifficulty) = botRole == Jihadist && (botDifficulties contains name)

    // This includes lapsing events whose card is still in the lapsing box
    def cardsLapsing() = eventsLapsing.filterNot(_.discarded).map(_.cardNumber)
    def cardDiscarded(num: Int) = cardsDiscarded.contains(num)
    def cardRemoved(num: Int) = cardsRemoved.contains(num)
    def eventIsLapsing(num: Int) = eventsLapsing.exists(_.cardNumber == num)

    def firstPlotCard(): Option[Int] = firstPlotEntry.filterNot(_.discarded).map(_.cardNumber)
    def isFirstPlot(num: Int) = firstPlotEntry.exists(_.cardNumber == num)
    def muslims: List[MuslimCountry] = countries.collect {
      case m: MuslimCountry => m
    }

    def nonMuslims: List[NonMuslimCountry] = countries.collect {
      case n: NonMuslimCountry => n
    }

    def availablePlots      = plotData.availablePlots
    def resolvedPlots       = plotData.resolvedPlots
    def removedPlots        = plotData.removedPlots
    def resolvedPlotTargets = plotData.resolvedTargets

    def totalAdvisorsOnMap = muslims.map(_.numAdvisors).sum
    def advisorsAvailable = (Manifest.Advisors - totalAdvisorsOnMap ) max 0

    def totalAwakeningMarkersOnMap = muslims.map(_.awakening).sum
    def totalReactionMarkersOnMap = muslims.map(_.awakening).sum

    // The methods assume a valid name and will throw an exception if an invalid name is used!
    def getCountry(name: String) = {
      if (currentMode == LabyrinthMode && !game.campaign && (name == Nigeria || name == Mali))
        throw new IllegalArgumentException(s"getCountry() '$name' is not available in Labyrinth mode")
      countries.find(_.name == name).get
    }
    def getMuslim(name: String)    = muslims.find(_.name == name).get
    def getNonMuslim(name: String) = nonMuslims.find(_.name == name).get


    def getCountries(names: List[String]):  List[Country] = names.map(getCountry)
    def getMuslims(names: List[String]):    List[MuslimCountry] = names.map(getMuslim)
    def getNonMuslims(names: List[String]): List[NonMuslimCountry] = names.map(getNonMuslim)

    def hasCountry(test: (Country) => Boolean) = countries.exists(test)
    def hasMuslim(test: (MuslimCountry) => Boolean) = muslims.exists(test)
    def hasNonMuslim(test: (NonMuslimCountry) => Boolean) = nonMuslims.exists(test)

    def isMuslim(name: String) = hasMuslim(_.name == name)
    def isNonMuslim(name: String) = hasNonMuslim(_.name == name)

    def adjacentCountries(name: String) = getCountries(getAdjacent(name))
    def adjacentMuslims(name: String) = getMuslims(getAdjacent(name).filter(isMuslim))
    def adjacentNonMuslims(name: String)  = getNonMuslims(getAdjacent(name).filter(isNonMuslim))
    def adjacentCountriesWithCells(name: String) = getCountries(getAdjacent(name)).filter(_.pieces.totalCells > 0)

    def adjacentToGoodAlly(name: String) = game.adjacentMuslims(name).exists(m => m.isGood && m.isAlly)
    def adjacentToIslamistRule(name: String) = game.adjacentMuslims(name).exists(_.isIslamistRule)
    def adjacentToCivilWar(name: String) = game.adjacentMuslims(name).exists(_.civilWar)

    // Return true if the given country is adjacent to at least on Sunni Muslim Country
    def adjacentToSunni(name: String) = adjacentMuslims(name).exists(_.isSunni)
    // Return true if the given country is adjacent to at least on Shi Mix Muslim Country
    def adjacentToShiaMix(name: String) = adjacentMuslims(name).exists(_.isShiaMix)

    def caliphateDeclared = caliphateCapital.nonEmpty

    // Return a list of countries comprising the daisy chain of caliphate candidates
    // that are adjacent to the given country.
    def caliphateDaisyChain(name: String): List[String] = {
      def adjacentCandidates(x: MuslimCountry) = adjacentMuslims(x.name).filter(_.caliphateCandidate)
      @tailrec def tryNext(candidates: List[MuslimCountry], chain: List[String]): List[String] = {
        candidates match {
          case Nil                                 => chain
          case x :: xs  if (chain contains x.name) => tryNext(xs, chain)
          case x :: xs                             => tryNext(xs ::: adjacentCandidates(x), x.name :: chain)
        }
      }

      // Nigeria can switch from Muslim to nonMuslim so we
      // much be sure it is Muslim before calling getMuslim()
      if (isMuslim(name)) {
        val m = getMuslim(name)
        if (m.caliphateCandidate)
          tryNext(List(m), Nil)
        else
          Nil
      }
      else
        Nil
    }

    def allCaliphateMembers: List[String] = {
      caliphateCapital match {
        case None =>
          Nil
        case Some(capital) =>
          caliphateDaisyChain(capital).sorted(CaliphateOrdering)
      }
    }

    def isCaliphateCapital(name: String) = Some(name) == caliphateCapital

    def isCaliphateMember(name: String) = allCaliphateMembers.contains(name)

    def updateCountry(changed: Country): GameState =
      this.copy(countries = changed :: countries.filterNot(_.name == changed.name))

    def updateCountries(changed: List[Country]): GameState = {
      val updates = changed.map(c => (c.name -> c)).toMap
      this.copy(countries = countries.map(c => updates.getOrElse(c.name, c)))
    }

    def addMarker(marker: GlobalMarker): GameState = this.copy(markers = marker :: markers)
    def removeMarker(marker: GlobalMarker): GameState = this.copy(markers = markers.filterNot(_ == marker))

    // List of countries that are valid targets for War of Ideas
    def woiTargets: List[Country] = countries.filter {
      case n: NonMuslimCountry => !(n.name == UnitedStates || n.name == Israel)
      case m: MuslimCountry    => m.isUntested || m.isNeutral || (m.isAlly && !m.isGood)
    }


    def prestigeModifier = prestige match {
      case x if x <  4 => -1
      case x if x <  7 =>  0
      case x if x < 10 =>  1
      case _           =>  2
    }

    // Hard Non-Muslims - Soft Non-Muslims
    def hardSoftDelta = game.nonMuslims.filterNot(_.name == UnitedStates).foldLeft(0) {
      case (v, c) if c.isHard => v + 1
      case (v, c) if c.isSoft => v - 1
      case (v, _) => v // Untested
    }

    // Returns the current GWOT
    // posture (Soft, Even, Hard)
    // value 0, 1, 2, 3
    def gwot: (String, Int) = getGwot(hardSoftDelta)

    def worldPosture = gwot._1

    // 0, 1, 2, 3
    def gwotPenalty: Int = {
      gwot match {
        case (posture, value)  if posture != usPosture => value
        case _ => 0
      }
    }

    def troopCommitment = troopsAvailable match {
      case x if x <  5 => Overstretch
      case x if x < 10 => War
      case _           => LowIntensity
    }

    def prestigeLevel = getPrestigeLevel(prestige)

    def fundingLevel = funding match {
      case x if x < 4 => Tight
      case x if x < 7 => Moderate
      case _          => Ample
    }

    def troopsCubesOnMap   = countries.foldLeft(0) { (a, c) => a + c.pieces.usTroops }
    def totalTroopsOnMap   = countries.foldLeft(0) { (a, c) => a + c.totalTroops }
    def militiaOnMap  = muslims.foldLeft(0) { (a, m) => a + m.pieces.militia }

    def troopsAvailable  = Manifest.Troops - offMapTroops - troopsCubesOnMap
    def militiaAvailable = Manifest.Militia - militiaOnMap

    // Extra cells are only usable when funding is at 9 or by event or civil war attrition.
    // If some of those cells are on the map and the training camp/al-Baghdadai is removed, those
    // extra cells remain on the map until eliminated.
    // Training camp cells are always the last to be placed on the map and the first
    // to be removed.

    def trainingCamp = muslims.find(_.hasMarker(TrainingCamps)).map(_.name)
    def isTrainingCamp(name: String) = trainingCamp == Some(name)

    def extraCellCapacity   = {
      if (markers.contains(AlBaghdadi)) {
        if (caliphateDeclared) 5 else 3
      }
      else if (trainingCamp.nonEmpty) {
        if (isCaliphateMember(trainingCamp.get)) 5 else 3
      }
      else
        0
    }

    def totalCellCapacity   = Manifest.Cells + extraCellCapacity
    def cellsOnMap          = countries.foldLeft(0) { (a, c) => a + c.pieces.totalCells }
    // totalCellsOnMap includes Sadr
    def totalCellsOnMap     = countries.foldLeft(0) { (a, c) => a + c.totalCells }

    // If "extra" cells were place on the map, then subsequently the
    // event granting the extra cells was cancelled, then there may be
    // excess "extra" cell still in play.  These remain until removed
    // and are alwasy the first to be removed.
    def excessExtraCellsOnMap = (cellsOnMap - totalCellCapacity) max 0

    // Cells available regardless of funding. For use by events.
    // Includes any extra cells for (Training Camps/al-Baghdadi)
    def cellsAvailable = (totalCellCapacity - cellsOnMap) max 0
    def extraCellsAvailable = extraCellCapacity min cellsAvailable
    def cellsOnTrack        = cellsAvailable - extraCellsAvailable

    // Number of cells available for recruit operations.
    def cellsToRecruit = {
      if (funding == MaxFunding)
        cellsAvailable
      else
        fundingLevel match {
          case Tight    => (cellsOnTrack - 10) max 0
          case Moderate => (cellsOnTrack -  5) max 0
          case _        => cellsOnTrack
        }
    }
    def sleeperCellsOnMap = countries.foldLeft(0) { (sum, c) => sum + c.pieces.sleeperCells }

    def numGoodOrFair    = muslims count (c => c.isGood || c.isFair)
    def numPoorOrIslamic = muslims count (c => c.isPoor || c.isIslamistRule)
    def numIslamistRule  = muslims count (c => c.isIslamistRule)
    def oilPriceSpikes   = eventsLapsing.count(e => OilSpikeCards(e.cardNumber))
    def goodResources =
      muslims.filter(_.isGood).map(_.resourceValue).sum
    def islamistResources =
      muslims.filter(_.isIslamistRule).map(_.resourceValue).sum + (if (caliphateDeclared) 1 else 0)
    // Return true if any two Islamist Rule countries are adjacent.
    def islamistAdjacency: Boolean =
      muslims.filter(_.isIslamistRule).combinations(2).exists (xs => areAdjacent(xs.head.name, xs.last.name))

    // Remember, troops can ALWAYS deploy to the track with a 1 op card.
    def deployPossible(ops: Int): Boolean = deployTargets(ops).nonEmpty

    // Returns Some(deployFrom, deployTo), or None
    // Remember, troops can ALWAYS deploy to the track with a 1 op card.
    // But if that is the only valid destination, then do not include "track" in the
    // list of sources.
    def deployTargets(ops: Int): Option[(List[String], List[String])] = {
      val fromCountries = countryNames(countries.filter(_.canDeployFrom(ops)))
      val toCountries   = countryNames(countries.filter(_.canDeployTo(ops)))
      (fromCountries, toCountries) match {
        case (Nil, Nil )                        => None
        case (Nil, to  ) if troopsAvailable > 0 => Some("track"::Nil, to)
        case (Nil, to  )                        => None
        case (from, Nil)                        => Some(from, "track"::Nil)
        case (from, to ) if troopsAvailable > 0 => Some("track"::from, "track"::to)
        case (from, to )                        => Some(from, "track"::to)
      }
    }

    def regimeChangeSourcesFor(target: String): List[String] = {
      val sources = countryNames(
        countries.filter(c => c.name != target && c.maxDeployFrom > 5)
      )
      if (troopsAvailable > 5)
        "track" :: sources
      else
        sources
    }

    def regimeChangeTargets: List[String] = {
      val haveSource     = (target: String) => regimeChangeSourcesFor(target).nonEmpty
      val iranStrict     = game.currentMode == ForeverWarMode || game.campaign
      val (world, value) = gwot

      def isAllowed(m: MuslimCountry) = if (m.name == Iran && iranStrict)
        (game.prestigeLevel == High || game.prestigeLevel == VeryHigh) && world == Hard && value == 3
      else
        true

      val targets = countryNames(
        muslims.filter { m =>
          !m.truce && (
            (m.isIslamistRule && isAllowed(m))         ||
            (m.name == Iraq  && m.hasMarker(IraqiWMD)) ||
            (m.name == Libya && m.hasMarker(LibyanWMD))
          )
        }
      )
      // Only a valid target if there is a source of troops available
      targets.filter(haveSource)
    }

    def regimeChangePossible(ops: Int) = {
      ops >= 3 && usPosture == Hard && regimeChangeTargets.nonEmpty
    }

    def withdrawFromTargets: List[String] = countryNames(
      muslims.filter(m => !m.truce && m.inRegimeChange && m.pieces.usTroops > 0)
    )

    def withdrawToTargets: List[String] =
      "track" :: countryNames(countries.filter(c => !c.truce && c.canDeployTo(3)))

    def withdrawPossible(ops: Int) =
        ops >= 3 && usPosture == Soft && withdrawFromTargets.nonEmpty

    // Returns the losses that would occur if this country is the
    // target of a disrupt operation.
    // Some(Either(cells, ())) or None
    def disruptLosses(name: String): Option[Either[Int, Unit]] = {
      val c = getCountry(name)
      // AlAnbar in Iraq/Syria affects max 1 cell and no cadre
      val alAnbar = globalEventInPlay(AlAnbar) && (c.name == Iraq || c.name == Syria)
      val numLosses = c match {
        case _ if alAnbar  => 1
        case m: MuslimCountry =>
          if ((m.totalTroopsAndMilitia) > 1 && (m.totalTroops > 0 || m.hasMarker(Advisors))) 2 else 1
        case n: NonMuslimCountry =>
          // Note only Philippines can have troops if AbuSayyaf marker is there
          if (n.isHard || n.totalTroops > 1) 2 else 1
      }
      if (c.pieces.totalCells > 0)
        Some(Left(numLosses min c.pieces.totalCells))
      else if (c.hasCadre && !alAnbar)
        Some(Right(()))
      else
        None
    }

    def disruptMuslimTargets(ops: Int): List[String] = countryNames(muslims.filter { m =>
      val hasTarget = if (globalEventInPlay(AlAnbar) && (m.name == Iraq || m.name == Syria))
        m.pieces.totalCells > 0
      else
        (m.hasCadre || m.pieces.totalCells > 0)
      val fataCheck = m.name != Pakistan || countryEventNotInPlay(Pakistan, FATA) || m.inRegimeChange
      val opsCheck  = ops >= (m.governance min Poor) // Treat IslamicRule same as Poor for ops value
      !m.truce && !m.isIslamistRule && hasTarget && fataCheck && opsCheck && (m.isAlly || (m.totalTroopsAndMilitia) > 1)
    })

    def disruptNonMuslimTargets(ops: Int): List[String] = countryNames(nonMuslims.filter { n =>
      !n.iranSpecialCase  &&
      ops >= n.governance &&
      (n.hasCadre || n.pieces.totalCells > 0)
    })

    def disruptTargets(ops: Int): List[String] =
      disruptMuslimTargets(ops).filter(!underTruce(_)) ::: disruptNonMuslimTargets(ops)

    def alertPossible(ops: Int) = ops >= 3 && alertTargets.nonEmpty

    def alertTargets: List[String] = countryNames(countries.filter(c => !c.truce && c.hasPlots))

    def warOfIdeasMuslimTargets(ops: Int): List[String] =
      countryNames(muslims.filter(_.warOfIdeasOK(ops)))

    def warOfIdeasNonMuslimTargets(ops: Int): List[String] =
      countryNames(nonMuslims.filter(_.warOfIdeasOK(ops)))

    def warOfIdeasTargets(ops: Int): List[String] =
      warOfIdeasMuslimTargets(ops).filter(!underTruce(_)) ::: warOfIdeasNonMuslimTargets(ops)


    def recruitTargets(madrassas: Boolean): List[String] =
      countryNames(countries.filter(c => !c.truce && c.recruitOK(madrassas)))

    def recruitPossible = lapsingEventNotInPlay(GTMO) &&
                          cellsToRecruit > 0 &&
                          recruitTargets(madrassas = false).nonEmpty

    def jihadTargets: List[String] = countryNames(muslims.filter(m => !m.truce && m.jihadOK))
    def jihadPossible = jihadTargets.nonEmpty

    def majorJihadTargets(ops: Int) = countryNames(muslims.filter(_.majorJihadOK(ops)))
    def majorJihadPossible(ops: Int) = majorJihadTargets(ops).nonEmpty

    def plotTargets: List[String] = {
      val muslimTargets = muslims.filter(m => !m.truce && !m.isIslamistRule && m.totalCells > 0)
      val nonMuslimTargets = nonMuslims.filter(_.totalCells > 0)
      countryNames(muslimTargets ::: nonMuslimTargets)
    }
    def plotsAvailableWith(ops: Int) = availablePlots.filter(_.opsToPlace <= ops)
    def plotPossible(ops: Int) = plotsAvailableWith(ops).nonEmpty && plotTargets.nonEmpty

    def travelSources = game.countries
      .filter(c => !c.truce && c.pieces.totalCells > 0)

    // --- Summaries --------------------------------------
    def actionSummary: Summary = {
      val summary = new Summary
      summary.add(tr"Actions this turn", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      if (turnActions.isEmpty)
        summary.add(tr"none")
      else {
        summary.addSeq(turnActions.reverse.map(_.toString))
      }
      summary
    }

    def scenarioSummary: Summary = {
      val summary = new Summary
      summary.add(tr"Scenario: ${scenarioNameDisplay}", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      summary.add(tr"Game name   : ${saveName}")
      summary.add(tr"Game length : ${amountOf(game.gameLength, "deck")}")
      summary.add(separator())
      summary.add(tr"The Bot is playing the $botRole")
      summary.add((if (botRole == US) tr"US Resolve" else tr"Jihadist Ideology"))

      for (difficulty <- botDifficulties)
        summary.add(tr"  $difficulty")

      if (scenarioNotes.nonEmpty) {
        summary.add(tr"")
        summary.add(tr"Scenario Notes:")
        summary.add(separator())
        summary.addSeq(scenarioNotes.map(tr))
      }

      summary.add(tr"")
      summary.add(tr"Options:")
      summary.add(separator())
      summary.add(tr"Use Bot enhancements   : ${yesOrNo(botEnhancements)}")
      summary.add(tr"Enhanced Bot difficulty: $enhBotDifficulty")
      if (manualDieRolls)
        summary.add(tr"Manual die rolls       : ${yesOrNo(manualDieRolls)}")
      else
        summary.add(tr"Human auto roll        : ${yesOrNo(humanAutoRoll)}")
      summary.add(tr"Bot logging            : ${yesOrNo(botLogging)}")
      summary.add(tr"Ignore instant vicory  : ${yesOrNo(ignoreVictory)}")
      summary.add(tr"Software version       : ${versionString}")
      summary.add(tr"Configuration file     : ${configPath.map(_.toString).getOrElse("None")}")
      summary
    }

    def scoringSummary: Summary = {
      val summary = new Summary
      val adjacency = humanRole match {
        case Jihadist => if (islamistAdjacency) tr"with adjacency" else tr"without adjacency"
        case US       => tr"adjacency not necessary"
      }
      summary.add(tr"Current Score", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      summary.add(tr"Good/Fair Countries   : ${f"$numGoodOrFair%2d"} | Good Resources   : ${f"$goodResources%2d"}")
      summary.add(tr"Poor/Islamic Countries: ${f"$numPoorOrIslamic%2d"} | Islamic Resources: ${f"$islamistResources%2d"}  ($adjacency)")
      summary
    }

    def worldPostureDisplay = {
      val (worldPosture, level) = gwot
      val levelDisp = if (worldPosture == Even) "" else level.toString
      tr"$worldPosture $levelDisp"
    }

    def statusSummary: Summary = {
      val activePlotCountries = countries.filter(_.hasPlots)
      val countriessWithCells = game.countries
        .filter(_.pieces.totalCells > 0)
        .sortBy(_.name)
        .map(c => s"${c.name}:${c.pieces.totalCells}")
      val summary = new Summary
      summary.add(tr"Status", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      summary.add(tr"Game mode       : $currentMode")
      summary.add(tr"Deck            : ${ordinal(deckNumber)} of $gameLength  (${amountOf(numCardsInDrawPile(), "card")} remaining)")
      summary.add(separator())
      summary.add(tr"US posture      : $usPosture | World posture     : ${worldPostureDisplay}  (GWOT penalty $gwotPenalty)")
      summary.add(tr"US prestige     : ${f"$prestige%2d"}   | Jihadist funding  : ${f"$funding%2d"}")
      summary.add(tr"US reserves     : ${f"${reserves.us}%2d"}   | Jihadist reserves : ${f"${reserves.jihadist}%2d"}")
      summary.add(tr"US cards        : ${f"${cardsInHand.us}%2d"}   | Jihadist cards    : ${f"${cardsInHand.jihadist}%2d"}")
      summary.add(separator())
      if (useExpansionRules) {
        summary.add(tr"Troops on track : ${f"$troopsAvailable%2d"}   | Troop commitment: $troopCommitment")
        summary.add(tr"Militia on track: ${f"$militiaAvailable%2d"}   | Troops off map    : ${f"$offMapTroops%2d"}")
      }
      else
        summary.add(tr"Troops on track : ${f"$troopsAvailable%2d"}   | Troop commitment  : $troopCommitment")
      summary.add(separator())
      summary.add(tr"Cells on track  : ${f"$cellsOnTrack%2d"}   |")
      summary.add(tr"Cells to recruit: ${f"${cellsToRecruit}%2d"}   | Funding level     : ${fundingLevel}")
      summary.add(separator())
      summary.addSeq(wrap(tr"Cells on map    : ", countriessWithCells, maxWidth = 74))
      if (useExpansionRules) {
        val albaghdadi = (globalEventInPlay(AlBaghdadi), caliphateDeclared) match {
          case (true, true) => Some(tr"$AlBaghdadi with Caliphate")
          case (true, false) => Some(tr"$AlBaghdadi without Caliphate")
          case (false, _) => None
        }
        val camp = trainingCamp.map(name => tr"$TrainingCamps in $name")
        val events = albaghdadi.toList ::: camp.toList
        val eventDisplay = events match {
          case Nil => tr" (none)     |"
          case xs  => xs.mkString(" (", ", ", ")")
        }
        summary.add(separator())
        summary.add(tr"Extra cells$eventDisplay")
        val extraOnMap = (cellsOnMap - Manifest.Cells) max 0
        summary.add(tr"Available       : ${f"${extraCellsAvailable}%2d"}   | Capacity          : ${f"${extraCellCapacity}%2d"}")
        summary.add(tr"On map          : ${f"${extraOnMap}%2d"}   |")
      }
      summary.add(separator())
      summary.addSeq(wrap(tr"Available plots : ", plotsToStrings(availablePlots, humanRole == Jihadist)))
      if (useExpansionRules)
        summary.addSeq(wrap( tr"Resolved plots  : ", plotsToStrings(resolvedPlots)))
      summary.addSeq(wrap( tr"Removed plots   : ", plotsToStrings(removedPlots)))
      if (activePlotCountries.isEmpty)
        summary.add(tr"Active plots    : none")
      else {
        summary.add(tr"Active plots")
        val fmt = tr"  %%-%ds : %%s".format(longestString(activePlotCountries.map(_.name)))
        for (c <- activePlotCountries) {
          val visible = humanRole == Jihadist || (c.name == UnitedStates && c.hasMarker(NEST))
          summary.add(fmt.format(c.name, mapPlotsDisplay(c.plots, visible)))
        }
      }
      val countryMarkerNames = for (c <- countries; m <- c.markers)
        yield (tr"${m.name} (${c.name})")
      summary.addSeq(wrap(tr"Event markers   : ", markers.map(_.name) ::: countryMarkerNames))
      summary.addSeq(wrap(tr"Lapsing         : ", eventsLapsing.sorted))
      summary.add(tr"1st plot        : ${firstPlotEntry.map(_.toString).getOrElse(tr"none")}")
      summary
    }

    // If show all is false, then some attributes will not be displayed
    // if they have value of zero.
    def countrySummary(name: String): Summary = {
      val summary = new Summary
      val items = new ListBuffer[String]
      def item(str: String): Unit =
        items += str
      def numItem(num: Int, label: String, pluralLabel: Option[String] = None): Unit = {
        if (num > 0)
          items += amountOf(num, label, pluralLabel)
      }
      def addItems(): Unit = if (items.nonEmpty)
        summary.add(tr"${items.mkString(", ")}")

      getCountry(name) match {
        case n: NonMuslimCountry =>
          val specialCase = if (n.iranSpecialCase) tr", Special Case" else ""
          summary.add(tr"")
          summary.add(tr"$name - Non-Muslim$specialCase")
          summary.add(separator(length = 54))
          summary.add(tr"${govToString(n.governance)}, ${n.posture}, Recruit ${n.recruitNumber}")
          if (n.pieces.nonEmpty)
            summary.add(n.pieces.toString)
          if (n.cadres > 0)
            summary.add(amountOf(n.cadres, "Cadre"))
          if (n.hasPlots) {
            val visible = humanRole == Jihadist || (name == UnitedStates && n.hasMarker(NEST))
            summary.add(tr"Plots: ${mapPlotsDisplay(n.plots, visible)}")
          }
          if (n.markers.size > 0)
            summary.add(tr"Markers: ${markersString(n.markers)}")
          if (n.wmdCache > 0)
            summary.add(tr"WMD cache: ${amountOf(n.wmdCache, "WMD plot")}")


        case m: MuslimCountry =>
          val nameItems = new ListBuffer[String]
          val descItems = new ListBuffer[String]
          if (m.isUntested)
            descItems += "Untested"
          else
            descItems += tr"${govToString(m.governance)} ${m.alignment}"
          if (m.resourceValue == m.printedResources)
            descItems += amountOf(m.resourceValue, "resource")
          else
            descItems += tr"${amountOf(m.resourceValue, "resource")} (${m.printedResources})"
          if (m.oilExporter && !m.hasMarker(TradeEmbargoJihadist))
            descItems += tr"Oil exporter"

          if (m.autoRecruit)
            descItems += "Auto-Recruit"

          if (m.inRegimeChange)
            descItems += tr"Regime Change (${m.regimeChange})"
          if (m.civilWar)
             descItems += tr"Civil War"

          val muslimType = if (m.isShiaMix) "Shia-Mix" else "Sunni"
          nameItems += name
          nameItems += "-"
          nameItems += tr"Muslim, $muslimType"
          if (isCaliphateCapital(name))
            nameItems += tr"(Caliphate capital)"
          else if (isCaliphateMember(name))
            nameItems += tr"(Caliphate member)"
          if (m.truce)
            nameItems += " ** TRUCE **"
          summary.add(tr"")
          summary.add(nameItems.mkString(" "))
          summary.add(separator(length = 54))
          summary.add(descItems.mkString(", "))
          if (m.pieces.nonEmpty)
            summary.add(m.pieces.toString)
          if (m.cadres > 0)
            summary.add(amountOf(m.cadres, "Cadre"))

          items.clear()
          numItem(m.aidMarkers, "Aid marker")
          numItem(m.awakening, "Awakening marker")
          numItem(m.reaction, "Reaction marker")
          if (m.besiegedRegime)
            item(tr"Besieged regime")
          addItems()

          if (m.hasPlots)
            summary.add(tr"Plots: ${mapPlotsDisplay(m.plots, humanRole == Jihadist)}")
          if (m.markers.size > 0)
            summary.add(tr"Markers: ${markersString(m.markers)}")
          if (m.wmdCache > 0)
            summary.add(tr"WMD cache: ${amountOf(m.wmdCache, "WMD plot")}")
      }
      summary
    }

    def targetSummary: Summary = {
      val summary = new Summary
      val thisPhase = List(
        ("Ops", targetsThisPhase.ops),
        ("Event", targetsThisPhase.event),
        ("Disrupted", targetsThisPhase.disrupted),
        (tr"To fair/good", targetsThisPhase.testedOrImprovedToFairOrGood),
      )
      val lastPhase = List(
        ("Ops", targetsLastPhase.ops),
        ("Event", targetsLastPhase.event),
        ("Disrupted", targetsLastPhase.disrupted),
        (tr"To fair/good", targetsLastPhase.testedOrImprovedToFairOrGood),
      )
      def addEntries(entries: List[(String, Set[String])]): Unit = {
        val width = longestString(entries.map(_._1))
        for ((name, targets) <- entries)
          summary.addSeq(wrap(tr"${padLeft(name, width)}: ", targets.toSeq.sorted))
      }

      summary.add(tr"\nTargets this action phase", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      addEntries(thisPhase)
      summary.add(tr"\nTargets last action phase", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      addEntries(lastPhase)

      summary
    }


    def deckSummary: Summary = {
      val summary = new Summary
      summary.add(tr"Cards in the draw pile (or in player/bot hand)", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      summary.addSeq(wrapInColumns(tr"", cardsInDrawPileOrHands().map(deck(_).numAndName), maxWidth = 120))
      summary
    }

    def discardedCardsSummary: Summary = {
      val summary = new Summary
      summary.add(tr"Cards in the discard pile", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      summary.addSeq(wrapInColumns(tr"", cardsDiscarded.sorted.map(deck(_).numAndName), maxWidth = 120))
      summary
    }

    def removedCardsSummary: Summary = {
      val summary = new Summary
      summary.add(tr"Cards removed from the game", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      summary.addSeq(wrapInColumns(tr"", cardsRemoved.map(deck(_).numAndName), maxWidth = 120))
      summary
    }

    def caliphateSummary: Summary = {
      val summary = new Summary
      summary.add(tr"Caliphate", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      game.allCaliphateMembers match {
        case Nil =>
          summary.add(tr"There is no Caliphate declared")

        case capital::others =>
          summary.add(tr"${capital}  (Capital)")
          for (member <- others)
            summary.add(member)
      }
      summary
    }

    def civilWarSummary: Summary = {
      val summary = new Summary
      summary.add(tr"Civil Wars", Color.Info)
      summary.add(separator(char = '='), Color.Info)
      val civilWars = muslims.filter(_.civilWar)
      if (civilWars.isEmpty)
        summary.add(tr"There are no countries in civil war")
      else
        summary.add(civilWars.map(_.name).mkString(", "))
      summary
    }
  }

  def initialGameState(
    saveName: String,
    scenario: Scenario,
    gameLength: Int,
    campaign: Boolean,
    humanRole: Role,
    humanAutoRoll: Boolean,
    botDifficulties: List[BotDifficulty],
    showColor: Boolean,
    enhancedBot: Boolean,
    enhBotDifficulty: EnhBotDifficulty) =
  {

    var countries = if (scenario.startingMode == LabyrinthMode && !campaign)
      LabyrinthDefaultCountries
    else
      ExpansionDefaultCountries

    // Apply scenario overrides to countries.
    for (c <- scenario.countries)
      countries = c :: countries.filterNot(_.name == c.name)

    GameState(
      scenario.name,
      scenario.notes,
      scenario.startingMode,
      gameLength,
      1,      // deck number alwasy starts at 1
      campaign,
      scenario.startingMode,  // current game mode
      humanRole,
      humanAutoRoll,
      botDifficulties,
      0,      // Turn number, zero indicates start of game.
      scenario.prestige,
      scenario.usPosture,
      scenario.funding,
      countries,
      scenario.markersInPlay.sorted,
      PlotData(availablePlots = scenario.availablePlots.sorted, removedPlots = scenario.removedPlots),
      caliphateCapital = scenario.caliphateCapital,
      cardsInUse = scenario.startingMode.cardRange,
      cardsRemoved = scenario.cardsRemoved,
      showColor = showColor,
      botEnhancements = enhancedBot,
      enhBotDifficulty = enhBotDifficulty,
      offMapTroops = scenario.offMapTroops,
      saveName = saveName)
  }


  // Global variables
  var game = initialGameState(
    "no-name",
    Awakening,
    1,
    false,
    US,
    true,
    Muddled :: Nil,
    true,
    false,
    EnhBotNormal
  )

  // For display purposes only
  var configPath: Option[Pathname] = None

  // Some events ask the user a question to determine if the event is
  // playable.  Sometimes we must test the event multiple times, such
  // as if the event is triggered after the user has taken an operation.
  // To avoid bothering the user twice with the same question, we simply
  // cache the answer the first time it is asked.
  // The cached answer is cleared each time a new card is played.
  var cachedEventPlayableAnswer: Option[Boolean] = None

  // Note that the question parameter is call by name so that
  // the user will not be prompted unless the cache is empty.
  def cacheQuestion(question: => Boolean): Boolean = {
    if (cachedEventPlayableAnswer.isEmpty)
      cachedEventPlayableAnswer = Some(question)
    cachedEventPlayableAnswer.get
  }

  def cacheYesOrNo(prompt: String) = cacheQuestion(askYorN(prompt))

  // The singular and plural forms are translated.  (See I18n.trPlural)
  def pluralize(num: Int, name: String, plural: Option[String] = None) =
    I18n.trPlural(num, name, plural.getOrElse(s"${name}s"))
  // If num is 1 use the name as is
  // otherwise either use the plural if given or add an 's' to the name.
  def amountOf(num: Int, name: String, plural: Option[String] = None) =
    tr"$num ${pluralize(num, name, plural)}"

  def opsString(num: Int) = amountOf(num, "Op")

  def yesOrNo(value: Boolean) = if (value) tr"yes" else tr"no"

  def diceString(num: Int) = if (num == 1) tr"1 die" else tr"$num dice"

  // Returns comma separated string with last choice separated by "and"
  //    List("apples")                      => "apples"
  //    List("apples", "oranges")           => "apples and oranges"
  //    List("apples", "oranges", "grapes") => "apples, oranges and grapes"
  def andList(x: Seq[Any]) = x match {
    case Seq()     => ""
    case Seq(a)    => a.toString
    case Seq(a, b) => tr"${a.toString} and ${b.toString}"
    case _         => x.dropRight(1).mkString(", ") + tr", and " + x.last.toString
  }

  // Returns comma separated string with last choice separated by "or"
  //    List("apples")                      => "apples"
  //    List("apples", "oranges")           => "apples or oranges"
  //    List("apples", "oranges", "grapes") => "apples, oranges or grapes"
  def orList(x: Seq[Any]) = x match {
    case Seq()     => ""
    case Seq(a)    => a.toString
    case Seq(a, b) => tr"${a.toString} or ${b.toString}"
    case _         => x.dropRight(1).mkString(", ") + tr", or " + x.last.toString
  }

  case class MatchOneError(msg: String, ambiguous: Seq[String])
  // Find a match for the given string in the list of options.
  // Any unique prefix of the given options will succeed.
  def matchOneCL(input: String, options: Seq[String], abbreviations: Map[String, String] = Map.empty): Either[MatchOneError, String] = {
    val trimmed = input.trim
    // Filter out any abbreviations that do not have a match with one of the options.
    val abbr = abbreviations.filter { case (_, name) => options.contains(name) }
    if (trimmed.isEmpty)
      Left(MatchOneError(tr"Input is empty.", Seq.empty))
    else {
      val lowerInput = trimmed.toLowerCase
      val allOptions = (options ++ abbr.keys).distinct
      val paired = allOptions.map(name => name -> name.toLowerCase)
      val normalized = allOptions.map(_.toLowerCase)
      val normalizedAbbreviations = for ((a, v) <- abbr) yield (a.toLowerCase, v)
      val matches = paired.filter{ case (_, lower) => lower.startsWith(lowerInput) }
      // val matches = normalized.distinct.filter(_ startsWith trimmed.toLowerCase)
      matches match {
        case Seq() =>
          Left(MatchOneError(tr"\"$trimmed\" is not valid.", Seq.empty))

        case Seq((value, _))  =>
          abbr.get(value) match {
            case Some(abbrValue) => Right(abbrValue)
            case None            => Right(value)
          }

        case many if many.exists(v => v._2 == lowerInput) =>
          // We got more than one match, but one of the matches is
          // an exact match (which happens to be a prefix of another entry)
          normalizedAbbreviations.get(lowerInput) match {
            case Some(abbrValue) => Right(abbrValue)
            case None            => Right(options(normalized.indexOf(lowerInput)))
          }

        case ambiguous =>
          Left(MatchOneError(tr"\"$trimmed\" is ambiguous.", ambiguous.map(_._1)))
      }
    }
  }

  // Find a match for the given string in the list of options.
  // Any unique prefix of the given options will succeed.
  def matchOne(
    input: String,
    options: Seq[String],
    abbreviations: Map[String, String] = Map.empty,
    allowAbort: Boolean = false): Option[String] = {
    val trimmed = input.trim
    // Filter out any abbreviations that do not have a match with one of the options.
    val abbr = abbreviations.filter { case (_, name) => options contains name }
    // When showing the list of options to the user, we want to group
    // all abbreviations with the word that they represent.
    val displayList = {
      var associations = Map.empty[String, Set[String]].withDefaultValue(Set.empty)
      for ((a, o) <- abbr)
        associations += o -> (associations(o) + a)
      options.map {
        case o if associations(o).nonEmpty => o + associations(o).toList.sorted.mkString(" (", ",", ")")
        case o => o
      }
    }
    if (trimmed.isEmpty)
      None
    else if (trimmed == "?") {
      println(tr"Enter one of:\n${orList(displayList)}")
      None
    }
    else {
      val lowerInput = trimmed.toLowerCase
      val allOptions = (options ++ abbr.keys).distinct
      val paired = allOptions.map(name => name -> name.toLowerCase)
      val normalized = allOptions.map(_.toLowerCase)
      val normalizedAbbreviations = for ((a, v) <- abbr) yield (a.toLowerCase, v)
      val matches = paired.filter{ case (_, lower) => lower.startsWith(lowerInput) }
      // val matches = normalized.distinct.filter(_ startsWith trimmed.toLowerCase)
      matches match {
        case Seq() =>
          println(tr"'$trimmed' is not valid. Must be one of:\n${orList(displayList)}")
          None
        case Seq((value, _))  =>
          abbr.get(value) match {
            case Some(abbrValue) => Some(abbrValue)
            case None            => Some(value)
          }

        case many if many.exists(v => v._2 == lowerInput) =>
          // We got more than one match, but one of the matches is
          // an exact match (which happens to be a prefix of another entry)
          normalizedAbbreviations.get(lowerInput) match {
            case Some(abbrValue) => Some(abbrValue)
            case None            => Some(options(normalized.indexOf(lowerInput)))
          }

        case ambiguous =>
          val choices = ambiguous.toList
            .map { case (value, _) =>
              abbr.get(value) match {
                case Some(v) => v
                case None    => value
              }
            }
            .sorted
            .distinct
            .map(x => Some(x) -> x)
          val prompt = tr"'$trimmed' is ambiguous.  Choose one:"
          askMenu(prompt, choices :+ (None -> tr"None of the above"), allowAbort = allowAbort).head

          // println(s"'$input' is ambiguous. (${orList(ambiguous)})")
          // None
      }
    }
  }

  def askOneOf(prompt: String,
               options: Seq[Any],
               initial: Option[String] = None,
               allowNone: Boolean = false,
               allowAbort: Boolean = true,
               abbr: Map[String, String] = Map.empty): Option[String] = {
    val choices = if (allowAbort) options ++ List(AbortCard) else options
    def testResponse(response: Option[String]): Option[String] = {
      response flatMap (s => matchOne(s.trim, choices.map(_.toString), abbr)) match {
        case None =>
          readLine(prompt) match {
            case null | "" if allowNone => None
            case null | ""              => testResponse(None)
            case input                  => testResponse(Some(input))
          }
        case Some(AbortCard) if allowAbort =>
          if (askYorN(tr"Really abort? (y/n) ")) throw AbortAction else testResponse(None)
        case s => s
      }
    }
    testResponse(initial)
  }

  def askYorN(prompt: String): Boolean = {
    def testResponse(r: String): Option[Boolean] = {
      if (r == null)
        None
      else
        r.trim.toLowerCase match {
          case "n" | "no"  => Some(false)
          case "y" | "yes" => Some(true)
          // Italian
          case "s" | "si" | "sì" if !I18n.isEnglish => Some(true)
          case _           => None
        }
    }

    testResponse(readLine(prompt)) match {
      case Some(result) => result
      case None         => askYorN(prompt)
    }
  }

  def askExitAfterWin(): Boolean = {
    val choices = List(
      false -> tr"Continue with the game ignoring instant victory conditions.",
      true  -> tr"Exit the game."
    )
    askMenu(tr"Choose one:", choices).head
  }

  def askInt(prompt: String, low: Int, high: Int, default: Option[Int] = None, allowAbort: Boolean = true): Int = {
    assert(low <= high, "askInt() low cannot be greater than high")
    if (low == high)
      low
    else {
      val choices = (low to high).toList
      default match {
        case Some(d) =>
          val p = if (choices.size > 6)
            tr"%s (%d - %d) Default = %d: ".format(prompt, choices.head, choices.last, d)
          else
            tr"%s (%s) Default = %d: ".format(prompt, orList(choices), d)
          askOneOf(p, choices, allowNone = true, allowAbort = allowAbort).map(_.toInt) match {
            case None    => d
            case Some(x) => x
          }
        case None =>
          val p = if (choices.size > 6)
            "%s (%d - %d): ".format(prompt, choices.head, choices.last)
          else
            "%s (%s): ".format(prompt, orList(choices))
          (askOneOf(p, choices, None, allowAbort = allowAbort).map(_.toInt)).get
      }
    }
  }

  def askCountry(prompt: String, candidates: List[String], allowAbort: Boolean = true): String = {
    assert(candidates.nonEmpty, s"askCountry(): list of candidates cannot be empty")
    // If only one candidate then don't bother to ask
    if (candidates.size == 1) {
      println(tr"$prompt ${candidates.head}")
      candidates.head
    }
    else
      askOneOf(prompt, candidates, allowAbort = allowAbort, abbr = CountryAbbreviations).get
  }

  // Ask the user to select multiple countries from the given candidates.
  def askCountries(num: Int, candidates: List[String], allowDuplicates: Boolean = false): List[String] = {
    def nextCountry(n: Int, targets: List[String]): List[String] = {
      if (n <= num && targets.nonEmpty) {
        val name = askCountry(tr"Select ${ordinal(n)} country: ", targets)
        val newTargets = if (allowDuplicates) targets else (targets.filterNot(_ == name))
        name :: nextCountry(n + 1, newTargets)
      }
      else
        Nil
    }
    nextCountry(1, candidates)
  }

  // Used when the user must select 1 or more plots in a country
  def askMapPlots(plots: List[PlotOnMap], num: Int, allowAbort: Boolean = true): List[PlotOnMap] = {
    val maxPlots  = num min plots.size
    val entries   = plots.sorted.zipWithIndex.map { case (p, i) => i.toString -> p }
    val choices   = plots.sorted.zipWithIndex.map { case (p, i) => i.toString -> p.toString }
    val plotMap   = Map(entries:_*)
    askMenu(tr"Choose ${amountOf(maxPlots, "plot")}:", choices, maxPlots, allowAbort = allowAbort).map(plotMap)
  }

  // Used when the user must select 1 or more available plots to place in a country.
  def askPlots(plots: List[Plot], num: Int, allowAbort: Boolean = true): List[Plot] =
    if (plots.isEmpty || num == 0)
      Nil
    else if (plots.size == num)
      plots
    else {
      val maxPlots  = num min plots.size
      val entries   = plots.sorted.zipWithIndex.map { case (p, i) => i.toString -> p }
      val choices   = plots.sorted.zipWithIndex.map { case (p, i) => i.toString -> p.toString }
      val plotMap   = Map(entries:_*)
      askMenu(tr"Choose ${amountOf(maxPlots, "plot")}:", choices, maxPlots, allowAbort = allowAbort).map(plotMap)
    }

  // Ask the user to select a number of available plots
  def askAvailablePlots(num: Int, ops: Int): List[Plot] = {
    askPlots(game.availablePlots.filter(p => ops >= p.opsToPlace), num)
  }

  // Return true for Awakening Marker, false for Reaction Marker
  def askPlaceAwakeningOrReactionMarker: Boolean = {
    val choices = List(true -> tr"Place awakening marker", false -> tr"Place reaction marker")
    askMenu(tr"Choose one:", choices).head
  }

  // Returns (actives, sleepers)
  def askCellsNotSadr(countryName: String, numCells: Int, sleeperFocus: Boolean): Pieces = {
    val c = game.getCountry(countryName)
    val cellsPresent = c.pieces.only(Cells)
    val maxCells = numCells min cellsPresent.total

    val (actives, sleepers) = if (maxCells == cellsPresent.total)
      (c.pieces.activeCells, c.pieces.sleeperCells)
    else if (c.pieces.activeCells == 0)
      (0, maxCells)
    else if (c.pieces.sleeperCells == 0)
      (maxCells, 0)
    else {
      println(tr"\n$countryName has ${andList(cellsPresent.descriptions)}")

      if (maxCells == 1) {
        val choices = List((1, 0) -> tr("Active"), (0, 1) -> tr("Sleeper"))
        askMenu(tr"Which cell:", choices).head
      }
      else {
        if (sleeperFocus) {
          val smax     = maxCells min cellsPresent.sleeperCells
          val smin     = (maxCells - cellsPresent.activeCells) max 0
          val prompt   = tr"\nHow many sleeper cells? "
          val sleepers = askInt(prompt, smin, smax, Some(smax))
          (maxCells - sleepers, sleepers)
        }
        else {
          val amax    = maxCells min cellsPresent.activeCells
          val amin     = (maxCells - cellsPresent.sleeperCells) max 0
          val prompt  = tr"\nHow many active cells? "
          val actives = askInt(prompt, amin, amax, Some(amax))
          (actives, maxCells - actives)
        }
      }
    }
    Pieces(activeCells = actives, sleeperCells = sleepers)
  }

  // Returns (actives, sleepers, sadr)
  def askCells(countryName: String, numCells: Int, sleeperFocus: Boolean): (Pieces, Boolean) = {
    val c = game.getCountry(countryName)
    if (!c.hasSadr)
      (askCellsNotSadr(countryName, numCells, sleeperFocus), false)
    else {
      val cellsPresent = c.pieces.only(Cells)
      val totalCells = cellsPresent.total + 1 // +1 for Sadr
      val maxCells   = numCells min totalCells

      if (maxCells == totalCells)
        (cellsPresent, true)  // Remove the lot
      else {
        println(tr"\n$countryName has ${andList(cellsPresent.descriptions)}. And Sadr is present.")
        val sadr = askYorN(tr"\nDo you want to select Sadr? (y/n) ")

        val (actives, sleepers) = if (maxCells == 1 && sadr)
          (0, 0)
        else if (maxCells == 1) // Not selecting Sadr
          askMenu(tr"Which cell:", List((1, 0) -> tr("Active"), (0, 1) -> tr("Sleeper"))).head
        else {
          val adjustedMax = if (sadr) maxCells - 1 else maxCells
          if (adjustedMax == cellsPresent.total)
            (cellsPresent.activeCells, cellsPresent.sleeperCells)
          else if (cellsPresent.activeCells  == 0)
            (0, adjustedMax)
          else if (cellsPresent.sleeperCells == 0)
            (adjustedMax, 0)
          else if (sleeperFocus) {
            val smax     = adjustedMax min cellsPresent.sleeperCells
            val smin     = (adjustedMax - cellsPresent.activeCells) max 0
            val prompt   = tr"\nHow many sleeper cells? "
            val sleepers = askInt(prompt, smin, smax, Some(smax))
            (maxCells - sleepers , sleepers)
          }
          else {
            val amax    = adjustedMax min cellsPresent.activeCells
            val amin     = (adjustedMax - cellsPresent.sleeperCells) max 0
            val prompt  = tr"\nHow many active cells? "
            val actives = askInt(prompt, amin, amax, Some(amax))
            (actives, maxCells - actives)
          }
        }
        (Pieces(activeCells = actives, sleeperCells = sleepers), sadr)
      }
    }
  }

  sealed trait TroopOrMilitia
  case object TroopCube extends TroopOrMilitia
  case object MilitiaCube extends TroopOrMilitia
  case class TroopMarker(name: String) extends TroopOrMilitia  {
    override def toString() = name
  }

  // Returns "troop-cube", "militia-cube", or the name of a troop marker
  def askTroopOrMilitia(prompt: String, target: String): TroopOrMilitia = {
    val c = game.getCountry(target)
    val militia = if (game.isMuslim(target))
      game.getMuslim(target).pieces.militia
    else
      0

    assert(c.totalTroops + militia > 0, s"askTroopOrMilitia($target) called but no units present")

    if (c.pieces.usTroops == 0 && c.troopsMarkers.isEmpty)
      MilitiaCube
    else if (militia == 0 && c.troopsMarkers.isEmpty)
      TroopCube
    else {
      val choices = List(
        choice(c.pieces.usTroops > 0, TroopCube,   tr"Troop cube (${c.pieces.usTroops} present)"),
        choice(militia > 0,  MilitiaCube, tr"Militia cube (${militia} present)")
      ).flatten ++ (c.troopsMarkers.sorted.map(x => TroopMarker(x.name) -> x.name))
      askMenu(tr"Choose one:", choices).head
    }
  }

  def askPosture(country: String): String =
    askSimpleMenu(tr"Select the posture of $country: ", List(Soft, Hard))


  sealed trait CardDrawSource {
    def name: String
    def contains(cardNum: Int): Boolean
    override def toString() = name
  }

  case object FromDiscard extends CardDrawSource {
    override def name = tr"Discard pile"
    override def contains(cardNum: Int) = game.cardsDiscarded.contains(cardNum)
  }

  case object FromLapsing extends CardDrawSource {
    override def name = tr"Lapsing box"
    override def contains(cardNum: Int) = game.cardsLapsing().contains(cardNum)
  }

  case object From1stPlot extends CardDrawSource {
    override def name = tr"First Plot box"
    override def contains(cardNum: Int) = game.isFirstPlot(cardNum)
  }

  // Used for adjustments
  case object FromRemoved extends CardDrawSource {
    override def name = tr"Removed pile"
    override def contains(cardNum: Int) = game.cardsRemoved.contains(cardNum)
  }

// We do keep track of the specific cards in the deck
  // or in players hands.  To draw from either of these
  // the card cannot be anywhere else.
  case object FromDrawPile extends CardDrawSource {
    override
    def name = tr"Draw pile"

    override
    def contains(cardNum: Int): Boolean = {
      val accountedFor = List(FromDiscard, FromLapsing, From1stPlot, FromRemoved)

      game.cardsInUse.contains(cardNum) && !accountedFor.exists(_.contains(cardNum))
    }
  }

  case class FromRole(role: Role) extends CardDrawSource {
    override def name = if (isHuman(role))
      tr"$role Player hand"
      else
      tr"$role Bot hand"

    // Currently we do not track specific cards in the player/bot
    // hand.  We treat them the same is any card that is not currently
    // discarded/removed/lapsing/first-plot
    override def contains(cardNum: Int) = FromDrawPile.contains(cardNum)
  }

  def cardFoundIn(sources: List[CardDrawSource], cardNum: Int) =
    sources.exists(_.contains(cardNum))

  def cardLocation(cardNum: Int): Option[CardDrawSource] = {
    val sources = List(
      FromDiscard, FromLapsing, From1stPlot, FromRemoved, FromDrawPile
    )
    sources.find(_.contains(cardNum))
  }

  def cardsInSource(source: CardDrawSource): List[Int] = {
    source match {
      case FromDrawPile|FromRole(_) => cardsInDrawPileOrHands()
      case FromDiscard => game.cardsDiscarded
      case FromLapsing => game.cardsLapsing()
      case FromRemoved => game.cardsRemoved
      case From1stPlot => game.firstPlotCard().toList
    }
  }

  // The cards that are being used in the current action phase
  def cardsInPlay(ignoreAdditional: Boolean): List[Int] = {
    game.turnActions match {
      case PlayedCard(role, firstCard, None) :: _ =>
        List(firstCard)
      case PlayedCard(role, firstCard, Some(SecondCard(secondCard))) :: _ =>
        List(firstCard, secondCard)
      case PlayedReassement(firstCard, secondCard) :: _ =>
        List(firstCard, secondCard)
      case PlayedCard(role, firstCard, Some(AdditionalCard(_))) :: _  if ignoreAdditional =>
        List(firstCard)
      case PlayedCard(role, firstCard, Some(AdditionalCard(additionalCard))) :: _ =>
        List(firstCard, additionalCard)
      case _ =>
        Nil  // For other actions there are no cards in play
    }
  }

  // Cards not in Discard, Lapsing, 1stPlot, Removed
  // This includes cards potentially in player hands
  def cardsInDrawPileOrHands(): List[Int] = {
    val notInDrawPile =
      game.cardsDiscarded.toSet ++
      game.cardsLapsing().toSet ++
      game.firstPlotCard().toSet ++
      game.cardsRemoved.toSet ++
      cardsInPlay(ignoreAdditional = false).toSet

    game.cardsInUse
      .toSet
      .diff(notInDrawPile)
      .toList
      .sorted
  }

  def isCardinDrawPileOrHands(cardNum: Int): Boolean =
    cardsInDrawPileOrHands().contains(cardNum)


  // The number of cards currently in the deck.
  def numCardsInDrawPile(): Int =
    cardsInDrawPileOrHands().size - game.cardsInHand.us - game.cardsInHand.jihadist

  // Ask the use for a card number
  def askCardNumber(
    sources: List[CardDrawSource],
    prompt: String,
    initial: Option[String] = None,
    allowNone: Boolean = true,
    only: Set[Int] = Set.empty,
    except: Set[Int] = Set.empty,
    opsRequired: Set[Int] = Set.empty,
    assocRequired: Set[CardAssociation] = Set.empty,
    allowAbort: Boolean = true,
    ): Option[Int] = {

    def opsOk(cardNum: Int) = opsRequired.isEmpty || opsRequired(deck(cardNum).printedOps)

    def opsList = orList(opsRequired.toList.sorted)

    def assocOk(cardNum: Int) = assocRequired.isEmpty || assocRequired(deck(cardNum).association)

    def assocList = orList(assocRequired.toList.map(_.assocString))

    def onlyOk(cardNum: Int) = only.isEmpty || only(cardNum)

    def exceptOk(cardNum: Int) = except.isEmpty || !except(cardNum)

    def cardList(cardNums: Set[Int]) = orList(cardNums
      .toList
      .sorted
      .map(cardNumAndName))

    def validCardNumber(num: Int) = {
      var isValid = false
      def display = s"[${cardNumAndName(num)}]"

      if (!deck.isValidCardNumber(num))
        println(tr"$num is not a valid card number for any of the scenario decks.")
      else if (!game.cardsInUse.contains(num) && game.campaign)
        println(tr"$display is not a valid card for the current campaign scenario.")
      else if (!game.cardsInUse.contains(num))
        println(tr"$display is not a valid card for the current scenario.")
      else if (!cardFoundIn(sources, num)) {
        println(tr"$display is not in the ${orList(sources.map(_.name))}")
        cardLocation(num).foreach { location =>
          println(tr"It is in the ${location.name}")
        }
      }
      else if (!onlyOk(num)) {
        println(tr"${cardNumAndName(num)} is not allowed.")
        println(tr"Select one of ${cardList(only)}")
      }
      else if (!exceptOk(num)) {
        println(tr"${cardNumAndName(num)} cannot be drawn.")
        println(tr"Select a card other than ${cardList(except)}")
      }
      else if (!opsOk(num))
        println(tr"${cardNumAndName(num)} is not a $opsList Ops card.")
      else if (!assocOk(num))
        println(tr"${cardNumAndName(num)} is not $assocList.")
      else
        isValid = true

      isValid
    }

    val ABORT = raw"(?i)(?:a|ab|abo|abor|abort)".r
    // Test the reponse and prompt again if necessary
    def testResponse(response: Option[String]): Option[Int] = {
      response match {
        case None =>
          readLine(prompt) match {
            case null | "" if allowNone => None
            case null | "" => testResponse(None)
            case ABORT() if allowAbort =>
              if (askYorN(tr"Really abort? (y/n) "))
                throw AbortAction
              else
                testResponse(None)
            case input => testResponse(Some(input))
          }

        case Some(INTEGER(input)) =>
          val num = input.toInt
          if (validCardNumber(num))
            Some(num)
          else
            testResponse(None)

          case Some(input) =>
            println(tr"$input is not a valid card number.")
            testResponse(None)
      }
    }

    // If we have any only set, then show a
    // menu with only those cards.
    val onlyList = if (only.nonEmpty)
      sources
        .flatMap(cardsInSource)
        .filter(n => onlyOk(n) && exceptOk(n) && opsOk(n) && assocOk(n))
    else
      Nil

    if (initial.isEmpty && onlyList.nonEmpty) {
      val cardChoices = onlyList.map(n => Some(n) -> cardNumAndName(n))
      val menuChoices = if (allowNone)
        cardChoices :+ (None -> tr("None"))
      else
        cardChoices
      askMenu(prompt, menuChoices).head
    }
    else
      testResponse(initial)
  }

  // At the end of a game the US wins if it has more than twice as many
  // Resources at Good governance than the Jihadist has Resources at
  // Islamist Rule.  Otherwise, the Jihadist wins.
  // Any country with a Green regime change marker is counted as
  // Islamist Rule.
  //
  def logEndGameScoring(): Unit = {
    case class ScoreEntry(name: String, resources: Int, empty: Boolean = false) {
      override def toString() = if (empty)
        " " * 26
      else
        f"$name%-18s      $resources%2d"
    }
    val emptyEntry = ScoreEntry("", -1, true)

    val jihadistBonus = new ListBuffer[ScoreEntry]
    val goodMuslims = game.muslims.filter(m => m.isGood && m.regimeChange != GreenRegimeChange)
    val irMuslims = game.muslims.filter(m => m.isIslamistRule || m.regimeChange == GreenRegimeChange)
    val anyGreenRC = game.hasMuslim(_.regimeChange == GreenRegimeChange)
    if (game.caliphateDeclared)
      jihadistBonus += ScoreEntry("Caliphate Capital", 1)
    // The  Trump Takes command scenario starts with one WMD plot removed.
    // If any other WMD was used/alerted then there will be at least 2 removed
    if (game.scenarioName == TrumpTakesCommand.name && game.plotData.numRemovedWMD == 1)
      jihadistBonus += ScoreEntry("No WMD used", 1)

    val noEntries = List(ScoreEntry("None", 0))
    val goodResources = goodMuslims.map(c => ScoreEntry(c.name, c.resourceValue))
    val goodEntries = if (goodResources.nonEmpty) goodResources else noEntries
    val irResources = irMuslims.map(c => ScoreEntry(c.name, c.resourceValue)):::jihadistBonus.toList
    val irEntries = if (irResources.nonEmpty) irResources else noEntries
    val usScore = goodResources.map(_.resources).sum
    val jihadistScore = irResources.map(_.resources).sum
    // The US must have more than twice the points of the Jihadist
    // Also in solo games the HUMAN US must have a minimum of good resources
    // base on the length of the game:
    //   1 deck : at least  6 Good resources
    //   2 decks: at least  9 Good resources
    //   3 decks: at least 12 Good resources
    val usMinimum = 3 + (game.gameLength * 3)
    val usHasMinimum = isBot(US) || usScore >= usMinimum
    val usHasMoreThanTwice = usScore > jihadistScore * 2
    val winner = if (usHasMinimum && usHasMoreThanTwice) US else Jihadist
    val scoreEntries = goodEntries.zipAll(irEntries, emptyEntry, emptyEntry)
    val header  = tr"Good Resources              Islamist Rule Resources"
    val header2 = tr"                            (Plus green regime change)"
    val divider = "--------------------------  --------------------------"
    log()
    log(tr"Game Over after exhausting the final deck", Color.Info)
    log(separator(char = '='), Color.Info)
    log(tr"$winner victory!")
    log()
    log(header)
    if (anyGreenRC)
      log(header2)
    log(divider)
    for ((us, jihadist) <- scoreEntries)
      log(tr"$us  $jihadist")
    log(divider)
    log(tr"${ScoreEntry("", usScore)}  ${ScoreEntry("", jihadistScore)}")
    log()
    if (winner == US) {
      if (isHuman(US))
        log(tr"Good resources are at least $usMinimum.")
      log(tr"Good resources are more than twice Islamist Rule resources.")
    }
    else {
      if (!usHasMinimum)
        log(tr"Good resources less than $usMinimum.")
      if (!usHasMoreThanTwice)
        log(tr"Good resources are not more than twice Islamist Rule resources.")
    }
    pause()
  }

  // This is used when playing a campaign scenario.
  // When the Awakening cards are added we must:
  // Change Syria to Shia-Mix
  // Add WMD cache to Syria(2) and Iran (1)
  // update the currentMode
  // Test Algeria and add an awakening marker
  // (if possible, otherwise a random muslim country - From Forever War rules)
  def addAwakeningCards(): Unit = {
    val syria         = game.getMuslim(Syria)
    val iran          = game.getNonMuslim(Iran)
    val algeria       = game.getMuslim(AlgeriaTunisia)
    @tailrec def randomAwakeTarget(): String = {
        randomMuslimCountry match {
          case m if m.canTakeAwakeningOrReactionMarker => m.name
          case _ => randomAwakeTarget()
        }
    }

    game = game
      .updateCountry(syria.copy(isSunni = false))
      .copy(
        currentMode = AwakeningMode,
        deckNumber = game.deckNumber + 1,
        cardsInUse = Range.inclusive(game.cardsInUse.head, AwakeningMode.cardRange.last)
      )

    log()
    if (numCardsInDrawPile() == 0)
      log(tr"Shuffle the Awakening cards to form a new draw pile.", Color.Info)
    else {
      log(tr"Shuffle the Awakening cards and place them beneath the existing draw pile.", Color.Info)
      if (game.botEnhancements)
        log(tr"\nAfter drawing cards for the Enhanced Bot, shuffle the Bot's hand.", Color.Info)
    }
    log(tr"\nThe Awakening expansion rules are now in effect.", Color.Info)
    if (!game.botEnhancements)
      log(tr"The Bot will now use the Awakening priorities.", Color.Info)
    // If Syria is under Islamist rule then the WMD cache should be added to the available plots.
    log()
    if (syria.isIslamistRule) {
      log(tr"Syria is now a Shia-Mix country, place the Syria country mat on the board.", Color.Info)
      log(tr"Because Syria is under Islamist Rule, add the two WMD plots", Color.Info)
      log(tr"from the Syria cache to the available plots box.", Color.Info)
      addRemovedWMDToAvailable(2)
    }
    else {
      log(tr"Syria is now a Shia-Mix country, place the Syria country mat on the board.", Color.Info)
      addRemovedWMDToCache(Syria, 2)
    }
    log()
    // Add WMD to Iran cache
    log(tr"Place the Iran country mat on the board.", Color.Info)
    addRemovedWMDToCache(Iran, 1)

    log(tr"\nPlace the 'Off Map Forces' mat on the boaard", Color.Info)
    log()
    //  Place an awakening marker in Algeria/Tunisia if possible
    //  otherwise in a random muslim country
    val awakeningTarget = if (algeria.canTakeAwakeningOrReactionMarker)
      AlgeriaTunisia
    else {
      log(tr"$AlgeriaTunisia cannot take an awakening marker.", Color.Info)
      log(tr"An awakening marker will be added to a random Muslim country.", Color.Info)
      randomAwakeTarget()
    }

    testCountry(awakeningTarget)
    addAwakeningMarker(awakeningTarget)
  }

  // This is used when playing a campaign scenario.
  // When the Forever War cards are added we must:
  // update the currentMode
  // This mainly affects restrictions on Regime Change in Iran.
  // See rule 15.2.2.1 in the Forever War Rulebook
  def addForeverWarCards(): Unit = {
    game = game
      .copy(
        currentMode = ForeverWarMode,
        deckNumber = game.deckNumber + 1,
        cardsInUse = Range.inclusive(game.cardsInUse.head, ForeverWarMode.cardRange.last)
      )
    log()
    if (numCardsInDrawPile() == 0)
      log(tr"Shuffle the Forever War cards to form a new draw pile.", Color.Info)
    else {
      log(tr"Shuffle the Forever War cards and place them beneath the existing draw pile.", Color.Info)
      if (game.botEnhancements)
        log(tr"\nAfter drawing cards for the Enhanced Bot, shuffle the Bot's hand.", Color.Info)
    }

    if (!game.botEnhancements)
      log(tr"\nThe Bot will now use the Forever War priorities.", Color.Info)
  }

  // This function is called when a card must be drawn from the
  // draw pile and the draw pile is empty.
  // There are several outcomes given this situation depending
  // on the type of game that is being played.
  //
  // Campaign game (2, 3 decks)
  // ---------------------------------------------------------------------
  // If we just exhausted the final deck, the the game ends immediately
  // otherwise, any lapsing cards and any first plot card are discared
  // and replaced with markers (the lapsing event are still in effect),
  // then the new deck associated with the next expansion is added to
  // the draw pile and the game continues.  All rules associated with
  // the next expansion are now in effect.
  //
  // Single scenario game (1, 2, or 3 decks)
  // ---------------------------------------------------------------------
  // If we just exhausted the final deck, then the game ends immediately
  // otherwise, any lapsing cards and any first plot card are discared
  // and replaced with markers (the lapsing event are still in effect),
  // then the discards are suffled and added to the draw pile and the game
  // continues.

  def handleEmptyDrawPile(atEndOfTurn: Boolean): Unit = {

    if (game.deckNumber == game.gameLength) {
      // The game ends immediately.
      // Lapsing cards are not discarded.
      logEndGameScoring()

      // If this was not a 3 deck game, then give the user a
      // chance to extend the game.
      val choices = Range.inclusive(game.gameLength + 1, 3).toList
        .map(len => Some(len) -> tr"Extend game to $len decks") :+ (None, tr"Quit game")
      askMenu(tr"\nChoose one:", choices).head match {
        case Some(len) =>
          log(tr"\nGame length extended from ${game.gameLength} to $len decks.", Color.Info)
          game = game.copy(gameLength = len)
        case None =>
          saveGameState(Some(tr"Game Over"), true)
          throw QuitGame
      }
    }

    // Lapsing events, and any 1st Plot card are discarded
    // and replace with markers to so show that the events
    // are still in effect until the end of turn, and
    // no card may be placed in the 1st plot box.
    removeLapsingAnd1stPLot()

    if (game.campaign) {
      GameMode.next(game.currentMode) match {
        case Some(AwakeningMode) => addAwakeningCards()
        case Some(ForeverWarMode) => addForeverWarCards()
        case _ =>
      }
    }
    else {
      // Single scenario game
      if (numCardsInDrawPile() == 0)
        log(tr"\nShuffle the discard pile to form a new draw pile.", Color.Info)
      else
        log(tr"\nShuffle the discard pile and place it beneath the existing draw pile.", Color.Info)
      log(tr"This begins the ${ordinal(game.deckNumber)} deck of ${game.gameLength}.", Color.Info)
      log(tr"Move the deck marker one space to the right.", Color.Info)
      game = game.copy(
        deckNumber = game.deckNumber + 1,
        cardsDiscarded = Nil
      )
    }
  }

  // These cards require special handling in some of the
  // card draw/discard function.
  val CriticalMiddle   = 200
  val AvengerCard      = 242


  // Process a card drawn by the given role from the given source.
  // The card is removed from the source and the hand size of the role
  // is increased (unless the card is `Avenger` in which case the event is
  // triggered and the card is placed in the discard  pile.)
  // Returns true if the card was taken into hand.
  def processCardDrawn(role: Role, cardNum: Int, source: CardDrawSource, triggerAvenger: Boolean = true): Boolean = {
    log(tr"\n$role draws ${cardNumAndName(cardNum)} from the $source", Color.Info)
    source match {
      case FromDrawPile =>
        // We don't keep track of cards in the deck

      case FromDiscard =>
        game = game.copy(cardsDiscarded = game.cardsDiscarded.filterNot(_ == cardNum))

      case FromLapsing =>
        log(tr"Mark the event as still lapsing.", Color.Info)
        val newLapsing = game.eventsLapsing.map {
          case LapsingEntry(`cardNum`, _) => LapsingEntry(cardNum, discarded = true)
          case other => other
        }
        game = game.copy(eventsLapsing = newLapsing)

      case From1stPlot =>
        log(tr"Place an inuse marker in the first plot box.", Color.Info)
        // Card number of zero used for 1st Plot marker
        game = game.copy(firstPlotEntry = Some(LapsingEntry(0, discarded = true)))

      case FromRemoved =>
        game = game.copy(cardsRemoved = game.cardsRemoved.filterNot(_ == cardNum))

      case FromRole(from) =>
        decreaseCardsInHand(from, 1)

      case other =>
        throw new IllegalStateException(s"processCardDrawn() cannot use this source: ${other.name}")
    }

    // Avenger event triggers and is placed in the
    // discard pile.  Otherwise the player that drew the
    // card adds it to their hand
    if (cardNum == AvengerCard && triggerAvenger) {
      avengerCardDrawn()
      false
    }
    else {
      increaseCardsInHand(role, 1)
      true
    }
  }

  // This function is used to draw 1 or more cards from one or
  // more sources: draw pile, discard pile, removed pile, lapsing box(es),
  // 1st plot box, US hand, Jihadist hand
  //
  // This function is a bit of a Swiss Army knife and takes a  lot of
  // arguments.  Most calles will probably want to call one of the simpler
  // functions that make use of this one.
  //
  // This function validates that the card number entered is valid for the
  // current scenario and that it exists on of the given sources.
  // There are parameters to limit it to card with a given number of Ops,
  // and/or a given association.
  //
  // For each card draw, the card is removed from the source, and the
  // number of cards in hand for the given role is increased.
  //
  // -- This function will handle triggering the Avenger event if it is drawn.
  // -- If the only source is the Draw Pile and there are not enough cards in
  //    the draw pile to satisfy the request then this function will
  ///   call handleEmptyDrawPile()
  // Cards returned as Left(Int) have been discarded  (Avenger)
  def askCardsDrawnFull(
    role: Role,                      // Role that is drawing cards
    totalNum: Int,                   // The number of cards to draw
    sources: List[CardDrawSource],   // One or more sources from which to draw
    lessOk: Boolean = false,         // true if < that numCards is allowed, including zero
    optPrompt: Option[String] = None, // Override the default prompt
    triggerAvenger: Boolean = true,
    only: Set[Int] = Set.empty,
    except: Set[Int] = Set.empty,
    opsRequired: Set[Int] = Set.empty,
    assocRequired: Set[CardAssociation] = Set.empty,
  ): List[Either[Int, Int]] = {
    val blankIfNone = if (lessOk) tr" (blank if none)" else ""

    def prompt(num: Int) = optPrompt
      .getOrElse {
        if (totalNum > 1)
          tr"\nWhat is the # of the ${ordinal(num)} card that was drawn$blankIfNone: "
        else
          tr"\nWhat is the # of the card that was drawn$blankIfNone: "
      }


    def nextDraw(num: Int): List[Either[Int, Int]] =
      if (num <= totalNum) {
        // If only source is the draw pile and the draw pile is empty...
        if (sources == List(FromDrawPile) && numCardsInDrawPile() == 0) {
          log(tr"\nThe draw pile is empty and a card must be drawn.", Color.Info)
          handleEmptyDrawPile(atEndOfTurn = false)
        }

        val optCardNum = askCardNumber(
          sources,
          prompt(num),
          allowNone = lessOk,
          only = only,
          except = except,
          opsRequired = opsRequired,
          assocRequired = assocRequired)

        optCardNum match {
          case None =>
            return Nil

          case Some(cardNum) =>
            val source = sources.find(_.contains(cardNum)).get
            // If card was taken into hand (not Avenger) then add it as Right(num)
            // Otherwise Left(num)
            if (processCardDrawn(role, cardNum, source, triggerAvenger))
              Right(cardNum)::nextDraw(num + 1)
            else
              Left(cardNum)::nextDraw(num + 1)
        }
      }
      else
        Nil

    nextDraw(1)
  }

  // Ask for 1 required card drawn from the Draw pile
  // Will return None if Avenger was drawn triggered and discarded
  def askCardDrawnFromDrawPile(role: Role, optPrompt: Option[String] = None): Option[Int] =
    askCardsDrawnFull(role, 1, List(FromDrawPile), optPrompt = optPrompt).head.toOption

  // Ask for `n` required cards drawb from the Draw pile
  def askMultipleCardsDrawnFromDrawPile(role: Role, num: Int, optPrompt: Option[String] = None): List[Int] =
    askCardsDrawnFull(role, num, List(FromDrawPile), optPrompt = optPrompt)
      .flatMap(_.toSeq)

  // Ask for 1 required card drawn from the Opponents hand
  // Will return None if Avenger was drawn triggered and discarded
  def askCardDrawnFromOpponent(role: Role, optPrompt: Option[String] = None, except: Set[Int] = Set.empty): Option[Int] = {
    askCardsDrawnFull( role, 1, List(FromRole(role.opponent)), optPrompt = optPrompt, except = except).head.toOption
  }


  // Ask for 1 required card drawn from the Discard pile
  // Will return None if Avenger was drawn triggered and discarded
  def askCardDrawnFromRemovedPile(role: Role, optPrompt: Option[String] = None, only: Set[Int] = Set.empty): Option[Int] =
    askCardsDrawnFull(role, 1, List(FromRemoved), optPrompt = optPrompt, only = only).head.toOption

  // Ask for 1 required card drawn from the Discard pile
  // Will return None if Avenger was drawn triggered and discarded
  def askCardDrawnFromDiscardPile(role: Role, optPrompt: Option[String] = None, only: Set[Int] = Set.empty): Option[Int] =
    askCardsDrawnFull(role, 1, List(FromDiscard), optPrompt = optPrompt, only = only).head.toOption

  // Events such as Oil Price Spike, OPEC Production Cut, and Peace Dividend
  // allow the player to draw a card from either the discard pile or from a
  // "box" (Lapsing or 1st Plot)
  // This method manages that process.
  // The caller should display a message about which cards should be prohibited.
  def askCardDrawnFromDiscardOrBox(role: Role, prohibited: Set[Int]): List[Int] = {
    val sources = new ListBuffer[CardDrawSource]()
    if (game.cardsDiscarded.nonEmpty)
      sources += FromDiscard
    if (game.cardsLapsing().nonEmpty)
      sources += FromLapsing
    if (game.firstPlotCard().nonEmpty)
      sources += From1stPlot

    if (sources.isEmpty)
      Nil
    else {
      displayLine(tr"\nSelect a card from the ${orList(sources.map(_.name).toList)} and add it to your hand.")
      askCardsDrawnFull(role, 1, sources.toList, except = prohibited)
        .flatMap(_.toSeq)
    }
  }

  def processDiscardedCard(role: Role, cardNum: Int, triggerRole: Option[Role] = None): Unit = {
    val card = deck(cardNum)
    val eventName = card.cardName

    decreaseCardsInHand(role, 1)
    log(tr"\n$role discards ${cardNumAndName(cardNum)}", Color.Event)
    if (cardNum == AvengerCard)
      avengerCardDrawn(discarded = true)
    else if (card.autoTrigger) {
      log(tr"\"$eventName\" is being discarded, so the event triggers", Color.Event)
      log(separator())
      card.executeEvent(US)  // Role does not matter
    }
    else if (triggerRole.exists(role => card.eventWillTrigger(role))) {
      log(tr"\nThe \"$eventName\" event is triggered.", Color.Event)
      performCardEvent(card, Jihadist, triggered = true)
    }
    else if (triggerRole.nonEmpty)
      log(tr"\nThe \"$eventName\" event does not trigger.", Color.Event)
    // Finally, place the card in the discard pile
    // unless it has been removed from the game or placed in the lapsing box
    // after it's event triggered
    if (!game.cardsRemoved.contains(cardNum) && !game.cardsLapsing().contains(cardNum))
      addCardToDiscardPile(cardNum)
  }

  // Return card number that was discarded, or None.
  def askCardBeingDiscarded(
    role: Role,
    optPrompt: Option[String] = None,
    triggerRole: Option[Role] = None,
    opsRequired: Set[Int] = Set.empty,
    assocRequired: Set[CardAssociation] = Set.empty,
    only: Set[Int] = Set.empty,
    allowNone: Boolean = false): Option[Int] = {
    val blankIfNone = if (allowNone) tr" (blank if none)" else ""
    val prompt = optPrompt.getOrElse(tr"What # of the card being discarded$blankIfNone: ")

    val optCardNum = askCardNumber(
      FromRole(role)::Nil,
      prompt,
      allowNone = allowNone,
      opsRequired = opsRequired,
      assocRequired = assocRequired,
      only = only)

    // If we got a card, then remove it from hand and add
    // it to the discard pile processing events as necessary
    optCardNum
      .foreach { cardNum =>
        processDiscardedCard(role, cardNum, triggerRole)
      }
    optCardNum
  }

  // Convience method for discarding by number of cards
  def askCardsDiscarded(
    role: Role,
    numCards: Int,
     lessOk: Boolean = false,
     triggerRole: Option[Role] = None,
     only: Set[Int] = Set.empty,
  ): List[Int] = {
    val blankIfNone = if (lessOk)
       tr" (blank if none)"
    else
      ""
    def nextCard(currentNum: Int): List[Int] = {
      if (currentNum <= numCards) {
        val prompt = (numCards, only.nonEmpty) match {
          case (1, true) =>
            tr"\nWhat is the $role card being discarded: "
          case (_, true) =>
            tr"\nWhat is the ${ordinal(currentNum)} $role card being discarded: "
          case (1, false) =>
            tr"\nWhat is the # of the $role card being discarded$blankIfNone: "
          case (_, false) =>
            tr"\nWhat is the # of the ${ordinal(currentNum)} $role card being discarded$blankIfNone: "
        }
        askCardBeingDiscarded(
          role,
          Some(prompt),
          only = only,
          triggerRole = triggerRole,
          allowNone = lessOk
        ) match {
          case None =>
            Nil
          case Some(cardNum) =>
            cardNum :: nextCard(currentNum + 1)
        }
      }
      Nil
    }

    nextCard(1)
  }

  // Convience method for discarding by total number of Ops
  def askCardsDiscardedByOps(role: Role, totalOps: Int, triggerRole: Option[Role] = None) = {

    def nextCard(currentNum: Int, accumulatedOps: Int): Unit = {
      if (accumulatedOps < totalOps && hasCardInHand(role)) {
        val prompt =
          tr"\nWhat is the # of the ${ordinal(currentNum)} $role card being discarded: (blank if none) "

        displayLine(tr"\n${amountOf(accumulatedOps, "Op")} of $totalOps have been accounted for.", Color.Info)
        askCardBeingDiscarded(role, Some(prompt), triggerRole) match {
          case None =>
          case Some(cardNum) =>
            nextCard(currentNum + 1, accumulatedOps + deck(cardNum).printedOps)
        }
      }
    }

    nextCard(1, 0)
  }

  // The Avenger card has a Special clause that its event
  // triggers whenever it is randomly drawn or discared.
  def avengerCardDrawn(discarded: Boolean = false): Unit = {
    val card = deck(AvengerCard)
    val name = card.cardName
    val action = if (discarded)
      tr"is being discarded"
    else
      tr"was drawn"

    log()
    log(tr"""${card.numAndName} $action, so the event triggers""", Color.Event)
    log(separator())
    card.executeEvent(US)
  }

  // Convenience method for creating choices for the askMenu() function.
  def choice[T](condition: Boolean, value: T, desc: String): Option[(T, String)] =
    if (condition) Some(value -> desc) else None

  def choice[T](condition: Boolean, value: T): Option[T] = if (condition) Some(value) else None

  def choice[T](condition: Boolean, value: T, desc: String, detail: Seq[String]): Option[(T, (String, Seq[String]))] =
    if (condition) Some(value -> (desc, detail)) else None

  def choice[T](condition: Boolean, value: T, char: Char, desc: String): Option[(T, Char, String)] =
    if (condition) Some((value, char, desc)) else None

  // Present a numbered menu of choices
  // Allow the user to choose 1 or more choices and return
  // a list of keys to the chosen items.
  // Caller should println() a brief description of what is being chosen.
  // items is a list of items.
  def askSimpleMenu[T](prompt: String, items: List[T], allowAbort: Boolean = true): T =
    askMenu(prompt, items.map(x => x -> x.toString), allowAbort = allowAbort).head

  // Present a numbered menu of choices
  // Allow the user to choose 1 or more choices and return
  // a list of keys to the chosen items.
  // Caller should println() a brief description of what is being chosen.
  // items is a list of (key -> display) for each item in the menu.
  def askMenu[T](
    prompt: String,
    items: List[(T, String)],
    numChoices: Int = 1,
    repeatsOK: Boolean = false,
    allowAbort: Boolean = true): List[T] = {
    def nextChoice(num: Int, itemsRemaining: ListMap[T, String]): List[T] = {
      if (itemsRemaining.isEmpty || num > numChoices)
        Nil
      else if (itemsRemaining.size == 1)
        itemsRemaining.keys.head :: Nil
      else {
        val indexMap = (itemsRemaining.keys.zipWithIndex.map(_.swap)).toMap
        val choicePrompt = if (numChoices > 1)
          tr"${ordinal(num)} Selection: "
        else
          tr"Selection: "
        if (items.size > 1 &&  prompt != "") {
          println()
          println(prompt)
          println(separator())
        }
        for ((key, i) <- itemsRemaining.keysIterator.zipWithIndex)
          println(tr"${i+1}: ${itemsRemaining(key)}")
        println(separator())
        val choice = askOneOf(choicePrompt, 1 to itemsRemaining.size, allowAbort = allowAbort).get.toInt
        val index  = choice - 1
        val key    = indexMap(index)
        val remain = if (repeatsOK) itemsRemaining else itemsRemaining - key
        indexMap(index) :: nextChoice(num + 1, remain)
      }
    }
    nextChoice(1, ListMap(items:_*))
  }

    // Present a numbered menu of choices
  // Allow the user to choose 1 or more choices and return
  // a list of keys to the chosen items.
  // Caller should println() a brief description of what is being chosen.
  // items is a list of (key -> display) for each item in the menu.
  def askMenuWithWrap[T](
    menuPrompt: String = "",
    items: List[(T, (String, Seq[String]))],
    delim: String = ", ",
    sameLine: Boolean = true,
    allowAbort: Boolean = true): T = {

    assert(items.nonEmpty, "askMenuWithWrap() called with empty items list")
    if (items.size == 1)
      items.head._1
    else {
      val itemMap = ListMap(items:_*)

      val numWidth = itemMap.size.toString.size
      println()
      println(menuPrompt)
      println(separator(char = '='))

      val indexMap = itemMap.keys.zipWithIndex.map(_.swap).toMap

      for ((key, i) <- itemMap.keysIterator.zipWithIndex) {
        val number = String.format(s"%${numWidth}d: ", i+1)
        val (name, detail) = itemMap(key)
        if (sameLine) {
          val prefix = tr"${number}${name} "
          wrap(prefix, detail, delim = delim, showNone = false).foreach(println)
        }
        else {
          val offset = " " * (numWidth + 2)
          println(tr"${number}${name}")
          if (detail.nonEmpty)
            wrap(offset, detail, delim = delim, showNone = false).foreach(println)
        }
      }
      println(separator())
      val choice = askOneOf(tr"Selection: ", 1 to itemMap.size, allowAbort = allowAbort).get.toInt
      indexMap(choice - 1) // convert back to zero based
    }
  }

  // Present a list of choices where each choice is associated with
  // a singgle characters.  When the user enters the characters
  // the corresponding item is returned.  If there are other
  // characters on the line entered they are returned in as and optional
  // argument.
  //
  // If the `numericItem` parameter is not None, then entering
  // a number instead of one of the letters will return the
  // associated item with the numeric value as he argument.
  //
  // Each item tupel contains:
  // T      - the item value returned
  // Char   - the characters used to select the item
  // String - the text displayed for the item
  //
  def argMenu[T](prompt: String, items: List[(T, Char, String)], numericItem: Option[T] = None, allowNone: Boolean = true): Option[(T, Option[String])] = {
    if (items.isEmpty)
      throw new IllegalArgumentException("argMenu() passed an empty item list")
    val itemMap = items.map(i => i._2 -> i._1).toMap
    val validOptions = orList(items.map(_._2))

    val NUMBER = raw"(\d+)".r
    val VALID = raw"([^\s]+)(?:\s(.*))?".r
    def getInput(): Option[(T, Option[String])] = {
      val input = readLine(prompt) match {
        case null => ""
        case i    => i.trim
      }
      input match {
        case "" if allowNone =>
          None
        case "" =>
          getInput()

        case NUMBER(num) if numericItem.nonEmpty =>
          Some((numericItem.get, Some(num)))

        case VALID(action, param) if itemMap.contains(action(0)) =>
          Some((itemMap(action(0)), Option(param).map(_.trim)))

        case _ =>
          println(tr"Not valid. Enter one of: $validOptions")
          getInput()
      }
    }

    for ((_, char, display) <- items)
        println(tr"$char: $display")
      println(separator(54))
    getInput()
  }


  // Name of country and number of items in that country.
  case class MapItem(country: String, num: Int)
  // This method is used when a number of items such as troops, sleeper cells, etc.
  // must be selected from the map.
  // targets     - a list MapItem instances where items can be selected.
  // numItems    - the number that must be selected
  // name        - should be the singular name of the item being selected (troop, sleeper cell)
  // Returns the list if MapItems with the results.
  // Before calling this, the caller should print a line to the terminal describing
  // what is being selected.
  def askMapItems(targets: List[MapItem], numItems: Int, name: String): List[MapItem] = {
    targets match {
      case _  if numItems == 0 => Nil  // The required number have been selected
      case target :: Nil       => MapItem(target.country, numItems) :: Nil // Last country remaining
      case _ =>
        val maxLen = longestString(targets.map(_.country))
        val fmt = "%%-%ds  (%%s)".format(maxLen)
        def disp(t: MapItem) = {fmt.format(t.country, amountOf(t.num, name))}
        val choices = targets.map(t => t.country -> disp(t))
        println()
        val country = askMenu(tr"${amountOf(numItems, name)} remaining, choose country", choices).head
        val limit   = targets.find(_.country == country).get.num min numItems
        val num     = askInt(tr"How many", 1, limit)
        val newTargets = targets.map { t =>
          if (t.country == country)
            t.copy(num = t.num - num)
          else
            t
        }.filterNot (_.num == 0)
        MapItem(country, num) :: askMapItems(newTargets, numItems - num, name)
    }
  }

  // This is used when the user is asked to select a number of cells from multiple
  // locations: country names or "track".
  case class CellsItem(name: String, cells: Pieces)

  def askCellsFromAnywhere(num: Int, trackOK: Boolean, names: List[String], sleeperFocus: Boolean): List[CellsItem] = {
    if (num == 0)
      Nil
    else {
      def nextChoice(numRemaining: Int, sources: List[CellsItem]): List[CellsItem] = {
        if (numRemaining == 0 || sources.isEmpty)
          Nil
        else {
          val len = longestString(sources.map(_.name))
          val fmttrk = tr"%%-%ds  (contains %%d cells)".format(len)
          val fmt    = tr"%%-%ds  (contains %%d active and %%d sleeper)".format(len)
          def disp(i: CellsItem) = if (i.name == "track")
            fmttrk.format(i.name, i.cells.sleeperCells)
          else
            fmt.format(i.name, i.cells.activeCells, i.cells.sleeperCells)
          if (numRemaining != num)
            println()
          val firstSrc = sources.head
          val (src, selected) = if (sources.size == 1 && firstSrc.cells.sleeperCells == 0)
            (firstSrc, Pieces(activeCells = firstSrc.cells.activeCells min numRemaining))
          else if (sources.size == 1 && firstSrc.cells.activeCells == 0)
            (firstSrc, Pieces(sleeperCells = firstSrc.cells.sleeperCells min numRemaining))
          else {
              val src = if (sources.size == 1)
                firstSrc
              else {
                val choices = sources.map(i => i.name -> disp(i))
                val name = askMenu(tr"${amountOf(numRemaining, "cell")} remaining, choose from:", choices).head
                sources.find (_.name == name).get
              }
              val name = src.name
              val mx = numRemaining min src.cells.total
              val n = askInt(tr"Choose how many cells from $name", 1, mx, Some(mx))
              val cells = if (name == "track")
                Pieces(sleeperCells = n)
              else
                askCellsNotSadr(name, n, sleeperFocus)
              (src, cells)
          }

          val newSources = if (src.cells.total == selected.total)
            sources.filterNot(_.name == src.name)
          else
            sources.map { x =>
              if (x.name == src.name)
                x.copy(cells = x.cells - selected)
              else
                x
            }
          CellsItem(src.name, selected) :: nextChoice(numRemaining - selected.total, newSources)
        }
      }

      // First create a CellsItem for all potential sources that have cells.
      val trackSrc = if (trackOK && game.cellsAvailable > 0)
        List(CellsItem("track", Pieces(sleeperCells = game.cellsAvailable)))
      else
        Nil
      val countrySrcs = game.getCountries(names)
        .filter(_.totalCells > 0)
        .map(c => CellsItem(c.name, c.pieces.only(Cells)))
      nextChoice(num, trackSrc ::: countrySrcs)
    }
  }

  def moveCellsToTarget(target: String, items: List[CellsItem]): Unit = {
    items foreach {
      case CellsItem("track", cells) =>
        addSleeperCellsToCountry(target, cells.sleeperCells)

      case CellsItem(name, cells)     =>
        moveCellsBetweenCountries(name, target, cells.activeCells, true, forTravel = false)
        moveCellsBetweenCountries(name, target, cells.sleeperCells, false, forTravel = false)
    }
  }

  //  cells: (Pieces, Sadr)
  case class CellsToRemove(countryName: String, cells: Pieces, sadr: Boolean)

  def askToRemoveCells(maxCells: Int, upto: Boolean, countryNames: List[String], sleeperFocus: Boolean): Vector[CellsToRemove] = {

    @tailrec def askNext(numToRemove: Int, choices: List[(String, String)], removed: Vector[CellsToRemove]): Vector[CellsToRemove] = {
      val totalRemaining = choices.foldLeft(0) {
        case (total, (name, _)) => total + game.getCountry(name).totalCells
      }

      if (numToRemove == 0 || choices.isEmpty)
        removed
      else if (!upto && totalRemaining <= numToRemove) {
        val remainder = for {
          (name, _) <- choices.toVector
          c = game.getCountry(name)
        } yield CellsToRemove(name, c.pieces.only(Cells), c.hasSadr)

        removed :++ remainder
      }
      else {

        val name = askMenu(tr"Remove cells from which country:", choices).head
        val c    = game.getCountry(name)
        val others = totalRemaining - c.totalCells
        val minNum = if (upto) 0 else (numToRemove - others) max 0 min c.totalCells
        val maxNum = c.totalCells min numToRemove
        val num = askInt(tr"\nRemove how many cells from $name", minNum, maxNum)
        val (cells, sadr) = askCells(name, num, sleeperFocus)
        askNext(
          numToRemove - num,
          choices.filterNot(_._1 == name),
          removed :+ CellsToRemove(name, cells, sadr)
        )
      }
    }

    val countries = game.getCountries(countryNames)
      .filter(_.totalCells > 0)
      .sortBy(_.name)

    val totalCells = countries
      .foldLeft(0) { (total, country) => total + country.totalCells }

    val choices = for {
      name <- countryNames
      c = game.getCountry(name)
      if c.totalCells > 0
    } yield {
      val b = new ListBuffer[String]
      if (c.pieces.sleeperCells > 0)
        b += amountOf(c.pieces.sleeperCells, "sleeper")
      if (c.pieces.activeCells > 0)
        b += amountOf(c.pieces.activeCells, "active")
      if (c.hasSadr)
        b += "Sadr"
      name -> tr"$name ${b.toList.mkString("(", ", ", ")")}"
    }
    askNext(maxCells min totalCells, choices, Vector.empty)
  }

  // Use the random Muslim table.
  val randomMuslimTable = Vector(
    Vector(Morocco,        Syria,       ""),
    Vector(AlgeriaTunisia, Jordan,      IndonesiaMalaysia),
    Vector(Libya,          Turkey,      Lebanon),
    Vector(Egypt,          SaudiArabia, Iraq),
    Vector(Sudan,          GulfStates,  Afghanistan),
    Vector(Somalia,        Yemen,       Pakistan))

  def randomMuslimCountry: MuslimCountry = {
    // Secondary, Muslim table
    // Iran and Nigeria may not yet have become Muslim countries.
    // If they are selected and non Muslim, then we simply roll again.
    def secondaryRandomMuslimCountry: MuslimCountry = {
      val iranIsMuslim    = game.isMuslim(Iran)
      val nigeriaIsMuslim = game.isMuslim(Nigeria)
      @tailrec def rollOnTable: MuslimCountry = {
        dieRoll match {
          case 1 | 2                    => game.getMuslim(CentralAsia)
          case 3 if iranIsMuslim        => game.getMuslim(Iran)
          case 4                        => game.getMuslim(Mali)
          case 5 | 6 if nigeriaIsMuslim => game.getMuslim(Nigeria)
          case _                        => rollOnTable
        }
      }
      rollOnTable
    }

    if (game.manualDieRolls) {
      val candidates = countryNames(game.muslims)
      game.getMuslim(askCountry(tr"Select \"Random Muslim\" country: ", candidates, allowAbort = false))
    }
    else {
      val row = dieRoll - 1        // tan die
      val col = (dieRoll - 1) / 2  // black die
      if (row == 0 && col == 2)
        secondaryRandomMuslimCountry
      else
        game.getMuslim(randomMuslimTable(row)(col))
    }
  }


  def randomShiaMixList: List[MuslimCountry] = {
    val candidates = List(Syria, SaudiArabia, Turkey, Iraq, GulfStates, Yemen, Pakistan, Lebanon, Afghanistan)
    val targets = if (game.isMuslim(Iran))
      Iran :: candidates
    else
      candidates
    game.getMuslims(candidates)
  }

  def randomShiaMixCountry: MuslimCountry = if (game.manualDieRolls) {
    val candidates = countryNames(randomShiaMixList)
    game.getMuslim(askCountry(tr"Select \"Random Shia Mix\" country: ", candidates, allowAbort = false))
  }
  else {
    val muslimKey = List(dieRoll, dieRoll, dieRoll).sum match {
      case 3 | 4 | 5 | 6                 => Syria
      case 7 if game.isMuslim(Iran)      => Iran
      case 7                             => Syria
      case 8                             => SaudiArabia
      case 9                             => Turkey
      case 10                            => Iraq
      case 11                            => GulfStates
      case 12                            => Yemen
      case 13                            => Pakistan
      case 14                            => Lebanon
      case _  /* 15 | 16 | 17 | 18 */    => Afghanistan
    }
    game.getMuslim(muslimKey)
  }

  def randomSchengenCountry: NonMuslimCountry = {
    dieRoll match {
      case 1 => game.getNonMuslim(Scandinavia)
      case 2 => game.getNonMuslim(Benelux)
      case 3 => game.getNonMuslim(Germany)
      case 4 => game.getNonMuslim(France)
      case 5 => game.getNonMuslim(Spain)
      case _ => game.getNonMuslim(Italy)
    }
  }

  def addOpsTarget(name: String): Unit = {
    if (name != "track") {
      val targets = game.targetsThisPhase
      game = game.copy(targetsThisPhase = targets.copy(ops = targets.ops + name))
    }
  }

  def addDisruptedTarget(name: String): Unit = {
    val targets = game.targetsThisPhase
    game = game.copy(targetsThisPhase = targets.copy(disrupted = targets.disrupted + name))
  }

  def addTestedOrImprovedToFairOrGood(name: String): Unit = {
    val targets = game.targetsThisPhase
    game = game.copy(targetsThisPhase = targets.copy(
      testedOrImprovedToFairOrGood = targets.testedOrImprovedToFairOrGood + name))
  }

  def addEventTarget(names: String*): Unit = {
    val targets = game.targetsThisPhase
    game = game.copy(targetsThisPhase = targets.copy(event = targets.event ++ names))
  }

  // If the country is untested, test it and return true
  // otherwise return false.
  def testCountry(name: String): Boolean = {
    val country = game.getCountry(name)
    if (country.isUntested) {
      country match {
        case m: MuslimCountry    =>
          val die = getDieRoll(tr"Enter test die roll for $name: ")
          val newGov = if (die < 5)
            Poor
          else
            Fair
          if (newGov == Fair)
            addTestedOrImprovedToFairOrGood(name)
          game = game.updateCountry(m.copy(governance = newGov, alignment = Neutral))
          log(tr"${m.name} tested: Set to ${govToString(newGov)} Neutral", Color.MapPieces)

        case n: NonMuslimCountry =>
          val die = getDieRoll(tr"Enter test die roll for $name: ")
          val newPosture = if (die < 5)
            Soft
          else
            Hard
          game = game.updateCountry(n.copy(postureValue = newPosture))
          log(tr"${n.name} tested: Set posture to $newPosture", Color.MapPieces)
          logWorldPosture()
      }
      true
    }
    else
      false
  }

  // This is used by some events.
  def rollGovernance(name: String): Unit = {
    val m = game getMuslim name
    val die = getDieRoll(tr"Enter governance die roll for $name: ")
    log(tr"Governance die roll: $die")
    val newGov = if (die < 5) Poor else Fair
    game = game.updateCountry(m.copy(governance = newGov))
    log(tr"Set the governance of $name to ${govToString(newGov)}", Color.MapPieces)
  }

  // The default drm when rolling US posture is +1
  def rollUSPosture(drms: List[(Int, String)] = Nil): Unit = {
    val die = getDieRoll(tr"Enter US posture die roll: ")
    val allDrms = (1, tr"Rolling US Posture") :: drms
    val modifiedDie = die + allDrms.map(_._1).sum
    val newPosture = if (modifiedDie < 5)
      Soft
    else
      Hard
    log(tr"Roll United States posture")
    log(tr"Die roll: $die")
    for ((drm, desc) <- allDrms)
      log(f"$drm%+d  $desc")
    if (allDrms.nonEmpty)
      log(tr"Modified roll: $modifiedDie")

    setUSPosture(newPosture)
  }

  def setUSPosture(newPosture: String): Unit = {
    if (game.usPosture == newPosture)
      log(tr"US posture remains $newPosture", Color.MapMarker)
    else {
      game = game.copy(usPosture = newPosture)
      log(tr"Set US posture to $newPosture", Color.MapMarker)
    }
  }

  def rollCountryPosture(name: String, drm: Int = 0, logWorld: Boolean = true): Unit = {
    assert(name != UnitedStates, "rollCountryPosture() called for United States.  Use RollUSPosture()")
    val n = game.getNonMuslim(name)
    val die = getDieRoll(tr"Enter posture die roll for $name: ")
    val modifiedDie = die + drm
    log(tr"\nRoll posture of $name")
    log(tr"Die roll: $die")
    if (drm != 0) {
      log(f"$drm%+d drm")
      log(tr"Modified roll: $modifiedDie")
    }
    val newPosture = if (modifiedDie < 5) Soft else Hard
    if (n.posture == newPosture)
      log(tr"The posture of $name remains $newPosture", Color.MapPieces)
    else {
      game = game.updateCountry(n.copy(postureValue = newPosture))
      log(tr"Set the posture of $name to $newPosture", Color.MapPieces)
      if (logWorld)
        logWorldPosture()
    }
  }


  def modifyWoiRoll(die: Int, m: MuslimCountry, ignoreGwotPenalty: Boolean = false, silent: Boolean = false): Int = {
    def logNotZero(value: Int, msg: String): Unit =
      if (!silent && value != 0) log(f"$value%+2d $msg")
    val prestigeMod      = game.prestigeModifier
    val shiftToGoodMod   = if (m.isAlly && m.isFair) -1 else 0
    val gwotMod          = if (ignoreGwotPenalty) 0 else -game.gwotPenalty
    val aidMod           = m.aidMarkers
    val adjToGoodAllyMod = if (game.adjacentToGoodAlly(m.name)) 1 else 0
    val awakeningMod     = m.awakening
    val reactionMod      = -m.reaction
    logNotZero(prestigeMod,      "Prestige")
    logNotZero(shiftToGoodMod,   tr"Shift to Good governance")
    logNotZero(gwotMod,          tr"GWOT penalty")
    logNotZero(aidMod,           "Aid")
    logNotZero(adjToGoodAllyMod, tr"Adjacent to Good Ally")
    logNotZero(awakeningMod,     "Awakening")
    logNotZero(reactionMod,      "Reaction")

    val bonus   = aidMod + adjToGoodAllyMod + awakeningMod + (if (prestigeMod > 0) prestigeMod else 0)
    val penalty = shiftToGoodMod + gwotMod + reactionMod + (if (prestigeMod < 0) prestigeMod else 0)

    val drm = if (game.usResolve(NoMercy)) {
      if (!silent && penalty < 0)
        log(tr"$US Bot with NoMercy resolve ignores DRM penalty")
      bonus
    }
    else
      bonus + penalty

    val modRoll = die + drm
    if (!silent && (bonus > 0 || penalty < 0))
      log(tr"Modified roll: $modRoll")
    modRoll
  }

  def modifyJihadRoll(die: Int, m: MuslimCountry, major: Boolean, silent: Boolean = false): Int = {
    def logNotZero(value: Int, msg: String): Unit =
      if (!silent && value != 0) log(f"$value%+2d $msg")

    val awakeningMod = m.awakening
    val reactionMod  = -m.reaction
    val drm          =  awakeningMod + reactionMod
    logNotZero(awakeningMod,   "Awakening")
    logNotZero(reactionMod,    "Reaction")

    val finalDrm = if (game.jihadistIdeology(Virulent)) {
      if (!silent && drm > 0)
        log(tr"$Jihadist Bot with Virulent Ideology ignores DRM penalty for Jihad")
      0
    }
    else if (game.jihadistIdeology(Coherent) && !major) {
      if (!silent && drm > 0)
        log(tr"$Jihadist Bot with Coherent Ideology ignores DRM penalty for Minor Jihad")
      0
    }
    else
      drm
    val modRoll = die + finalDrm
    if (!silent && (awakeningMod != 0 || reactionMod != 0))
      log(tr"Modified roll: $modRoll")
    modRoll
  }

  // Return true if no caliphate exists and the given country is a caliphate candidate.
  def canDeclareCaliphate(capital: String): Boolean  =
    game.useExpansionRules  &&
    !game.caliphateDeclared &&
    game.isMuslim(capital)  &&
    game.getMuslim(capital).caliphateCandidate

  def askDeclareCaliphate(capital: String): Boolean =
    askYorN(tr"Do you wish to declare a Caliphate with $capital as the Capital? (y/n) ")


  // Throws an exception if a Caliphate already exists
  def declareCaliphate(name: String): Unit = {
    val side = if (isHuman(Jihadist)) tr"Player" else "Bot"
    val prevGameState = game
    assert(!game.caliphateDeclared, "declareCaliphate() called and a Caliphate Capital already on the map")
    assert(game.isMuslim(name), s"setCaliphateCapital() called on non-muslim country: $name")
    assert(game.getMuslim(name).caliphateCandidate, s"setCaliphateCapital() called on invalid country: $name")

    log(tr"\nJihadist $side declares $name as the Caliphate Capital.", Color.Event)
    log(separator(), Color.Event)

    game = game.copy(caliphateCapital = Some(name))
    for (memberName <- game.allCaliphateMembers) {
      if (memberName == name)
        log(tr"Place Caliphate capital marker in $memberName", Color.MapPieces)
      else
        log(tr"Place Caliphate member marker in $memberName", Color.MapPieces)

      val member = game.getMuslim(memberName)
      flipAllSleepersCells(memberName)
    }

    logExtraCellCapacityChange(prevGameState)
    increaseFunding(2)
    logSummary(game.caliphateSummary)
  }

  // Used to detect nested calls to evaluateCaliphateChanges()
  var evaluatingCaliphateChanges = false

  // This function is used to evaluate when some code has changed the game
  // state in a way that changes the makeup of the `existing` Caliphate.
  // Do not use this function to determine if a new Calipate should be established.
  // This function will determine if the members of the existing caliphate have changed,
  // including the displacement of the caliphate capital which may disolve the caliphate
  // altogether.
  //
  // Calls to this function may be nested.  Only the outermost call of the function will
  // evalauate the caliphate changes.
  def evaluateCaliphateChanges(code: => Unit): Unit = {
    if (evaluatingCaliphateChanges)
      code
    else
      try {
        val prevGame = game

        evaluatingCaliphateChanges = true
        code  // Run the code

        val prevCaliphate = prevGame.allCaliphateMembers.toSet
        val newCaliphate = game.allCaliphateMembers.toSet

        // Determine if the caliphate has been changed by the preceeding code.
        prevGame.caliphateCapital match {
          case Some(previousCapital) if !game.isMuslim(previousCapital) || !game.getMuslim(previousCapital).caliphateCandidate =>
            // The previous capital has been displaced
            // The previous Caliphate capital has been displaced.
            // Attempt to move it to adjacent caliphate country.
            val candidates = game.adjacentMuslims(previousCapital)
              .filter(_.caliphateCandidate)
              .map(_.name)

            log(tr"\nThe Caliphate capital in $previousCapital has been displaced!", Color.Info)
            log(separator(), Color.Info)
            log(tr"Remove the Caliphate capital marker from $previousCapital", Color.MapPieces)

            if (candidates.size == 0) {
              log(tr"There are no adjacent countries that can become the new Caliphate capital.", Color.Info)
              log(tr"\nDisplacing the Caliphate capital affects funding and prestige.", Color.Info)
              game = game.copy(caliphateCapital = None)
              decreaseFunding(2)
              increasePrestige(2)
              pause()
            }
            else {
              // If Jihadist is human, ask them to pick the new capital.
              // If Jihadist is a bot, the country that connects to the
              // largest number of daisy chained caliphate members.
              // Then pick one at random among any ties.
              val newCapitalName = if (candidates.size == 1)
                candidates.head
              else if (isHuman(Jihadist))
                askSimpleMenu(tr"Choose the new Caliphate capital:", candidates.sorted)
              else
                JihadistBot.pickNewCaliphateCapital(previousCapital)

              // Replace member marker with capital marker in new Capital.
              log(tr"Remove Caliphate member marker from $newCapitalName", Color.MapPieces)
              log(tr"Place the Caliphate capital marker in $newCapitalName", Color.MapPieces)
              game = game.copy(caliphateCapital = Some(newCapitalName))

              // Get new caliphate now that we have updated the capital
              val newCaliphate = game.allCaliphateMembers.toSet
              // We've already handled the previous and new captial markers
              // so remove them from the lists
              val removedMembers = (prevCaliphate -- newCaliphate)
                .toSeq
                .filter(name => name != previousCapital && name != newCapitalName)
                .sorted(CaliphateOrdering)
              val newMembers = (newCaliphate -- prevCaliphate)
                .toSeq
                .filter(name => name != previousCapital && name != newCapitalName)
                .sorted(CaliphateOrdering)

              // Check to see if any of the caliphate members are no longer eligible, or
              // if any new countries are now eligible and log messages accordingly
              for (member <- removedMembers)
                log(tr"Remove the Caliphate member marker from $member", Color.MapPieces)

              for (member <- newMembers) {
                log(tr"Place a Caliphate member marker in $member", Color.MapPieces)
                flipAllSleepersCells(member)
              }

              log(tr"\nDisplacing the Caliphate capital affects funding and prestige.", Color.Info)
              decreaseFunding(1)
              increasePrestige(1)
              logExtraCellCapacityChange(prevGame)
              logSummary(game.caliphateSummary)
              pause()
            }

          case Some(prevCapital) if prevCaliphate != newCaliphate =>
            val removedMembers = (prevCaliphate -- newCaliphate)
              .toSeq
              .sorted(CaliphateOrdering)
            val newMembers = (newCaliphate -- prevCaliphate)
              .toSeq
              .sorted(CaliphateOrdering)

            // Check to see if any of the caliphate members are no longer eligible, or
            // if any new countries are now eligible and log messages accordingly
            log()
            for (member <- removedMembers)
              log(tr"Remove the Caliphate member marker from $member", Color.MapPieces)

            log()
            for (member <- newMembers) {
              log(tr"Place a Caliphate member marker in $member", Color.MapPieces)
              flipAllSleepersCells(member)
            }

            logExtraCellCapacityChange(prevGame)
            logSummary(game.caliphateSummary)
            pause()

          case _ =>
            // There was not caliphate or there were no changes to the caliphate members
        }
      }
      finally {
        evaluatingCaliphateChanges = false
      }
  }

  // Select a random county to take an awakening or reaction marker
  def randomConvergenceTarget: MuslimCountry = {
    @tailrec def getTarget(): MuslimCountry = {
      val rmc = randomMuslimCountry
      if (rmc.canTakeAwakeningOrReactionMarker)
        rmc
      else {
        val candidates = game.adjacentMuslims(rmc.name)
          .filter(_.canTakeAwakeningOrReactionMarker)
        candidates match {
          case Nil   => getTarget()  // Try again
          case valid => shuffle(valid).head
        }
      }
    }
    getTarget()
  }

  // Convergence
  def performConvergence(forCountry: String, awakening: Boolean): Unit = {

    if (game.useExpansionRules) {
      if (lapsingEventInPlay(ArabWinter))
        log(tr"No convergence performed because \"Arab Winter\" is in effect", Color.Info)
      else {
        val target = randomConvergenceTarget.name
        log(tr"\nConvergence for ${forCountry} takes place in ${target}")
        log(separator())
        testCountry(target)
        if (awakening)
          addAwakeningMarker(target)
        else
          addReactionMarker(target)
      }
    }
  }

  // Format the given sequence of strings in a comma separated list
  // such that we do not exceed the given maxWith.
  def wrap[T](prefix: String, values: Seq[T], maxWidth: Int = 100, showNone: Boolean = true, delim: String = ", "): Seq[String] = {
    val stringValues = values.map(_.toString)
    val b = new ListBuffer[String]
    val s = new StringBuilder(prefix)
    var first = true
    if (stringValues.isEmpty) {
      if (showNone)
        s.append(tr"none")
    }
    else {
      val margin = " " * prefix.length
      s.append(stringValues.head)
      for (v <- stringValues.tail) {
        s.append(delim)
        if (s.length + v.length < maxWidth)
          s.append(v)
        else {
          b += s.toString
          s.clear()
          s.append(margin).append(v)
        }
      }
    }
    b += s.toString
    b.toList
  }

  def wrapInColumns[T](
    prefix: String,
    values: Seq[T],
    maxWidth: Int = 100,
    separator: String = " | ",
    showNone: Boolean = true
  ): Seq[String] = {
    def getColWidths(numCols: Int, strings: Seq[String]): List[Int] = {
      val extra = strings.size % numCols
      val padded = if (extra == 0)
        strings
      else
        strings :++ Seq.fill(numCols - extra)("")
      padded
        .grouped(numCols)
        .toList
        .transpose
        .foldLeft(List.empty[Int]) { (widths, entries) => longestString(entries) :: widths}
        .reverse
    }

    def findNumCols(numCols: Int, strings: Seq[String]): (Int, List[Int]) = {
      val colWidths = getColWidths(numCols, strings)
      if (numCols == 1 || colWidths.sum + ((numCols - 1) * separator.length) + prefix.length <= maxWidth)
        (numCols, colWidths)
      else
        findNumCols(numCols - 1, strings)
    }

    if (values.isEmpty) {
      if (showNone)
        Seq(tr"none")
      else
        Seq.empty
    }
    else {
      val b = new ListBuffer[String]
      val strings = values.map(_.toString)
      val (numCols, colWidths) = findNumCols(8 min strings.length, strings)
      val rows = strings.grouped(numCols)
      val margin = " " * prefix.length
      var first = true

      for (row <- rows) {
        val cols = for ((colText, width) <- row.zip(colWidths))
          yield padLeft(colText, width)
        if (first)
          b += prefix + cols.mkString(separator)
        else
          b += margin + cols.mkString(separator)
        first = false
      }
      b.toList
    }
  }

  //  Return true  if the user enters skip.
  //  This allows the caller to discontinue calling pause.
  def pause(optPrompt: Option[String] = None): Boolean = {
    val prompt = optPrompt.getOrElse(tr"Press Enter to continue")
    val (color, reset) = if (game.showColor)
      (Console.GREEN, Console.RESET)
    else
      ("", "")

    readLine(s"\n${color}>>>>> [$prompt] ${reset}") == "skip"
  }

  def displayLine(text: String = "", color: Option[Color] = None): Unit = {
    color match {
      case Some(color) if game == null || game.showColor =>
        println(tr"${color.sequence}${text}${Console.RESET}")
      case _ =>
        println(text)
    }
  }

  // Print the line to the console and save it in the game's history.
  def log(line: String = "", color: Option[Color] = None, echo: Boolean = true): Unit = {
      if (echo)
        displayLine(line, color)
      game = game.copy(log = game.log :+ LogEntry(line, color))
  }

  def debug(line: String, color: Option[Color] = None): Unit =
    log(tr"DEBUG: $line", color.orElse(Color.Debug))

  def logAdjustment(name: String): Unit = {
    log(tr"\n$name adjusted.", Color.Info)
  }

  def inspect[T](name: String, value: T): T = {
    debug(s"$name == ${value.toString}")
    value
  }

  def logAdjustment(name: String, oldValue: Any, newValue: Any): Unit = {
    def normalize(value: Any) = value match {
      case None                       => "none"
      case Some(x)                    => x.toString.trim
      case true                       => "yes"
      case false                      => "no"
      case s: Seq[_] if s.isEmpty     => "none"
      case s: Seq[_]                  => s.map(_.toString).mkString(", ")
      case x if x.toString.trim == "" => "none"
      case x                          => x.toString.trim
    }
    log(tr"\n$name adjusted from [${normalize(oldValue)}] to [${normalize(newValue)}]", Color.Info)
  }

  def logAdjustment(countryName: String, attributeName: String, oldValue: Any, newValue: Any): Unit =
    logAdjustment(tr"$countryName: $attributeName", oldValue, newValue)

  def logCardPlay(player: Role, card: Card, opsOnly: Boolean = false, allowOpponentTrigger: Boolean = true): Unit = {
    val opponent = player.opponent
    val fakeNews = if (lapsingEventInPlay(FakeNews))
     tr""", but will be cancelled by "Fake News""""
    else
      ""

    log()
    log(separator(char = '='), Color.Other)
    log(tr"$player plays $card", Color.Other)

    if (card.autoTrigger)
      log(tr"The ${card.association} event will automatically trigger", Color.Info)
    else if ((card.association == player || card.association == Unassociated) && !opsOnly) {
      if (player == Jihadist && lapsingEventInPlay(TheDoorOfItjihad))
        log(tr"The ${card.association} event is NOT playable [The door of Itjihad was closed]", Color.Info)
      else if (card.eventIsPlayable(player))
        log(tr"The ${card.association} event is playable$fakeNews", Color.Info)
      else
        log(tr"The ${card.association} event is NOT playable", Color.Info)
    }
    else if (card.association == opponent && allowOpponentTrigger) {
      if (card.eventWillTrigger(opponent))
        log(tr"The $opponent event conditions are currently satisfied$fakeNews.", Color.Info)
      else
        log(tr"The $opponent event conditions are NOT currently satisfied.", Color.Info)
    }
  }

  def separator(length: Int = 72, char: Char = '-'): String = char.toString * length

  def markersString(markers: List[EventMarker]): String = if (markers.isEmpty)
    "none"
  else
    markers
      .map {
        case GlobalMarker(name) => name
        case CountryMarker(name) => name
      }
      .mkString(", ")

  // Return a sorted list of the names of the given countries
  def countryNames(candidates: List[Country]) = candidates
    .map(_.name)
    .sorted
    .distinct

  // Get ordinal number.
  def ordinal(i: Int): String = i match {
    case x if x != 11 && x % 10 == 1 => tr"${x}st"
    case x if x != 12 && x % 10 == 2 => tr"${x}nd"
    case x if x != 13 && x % 10 == 3 => tr"${x}rd"
    case x => tr"${x}th"
  }

  def longestString(strings: Seq[String]): Int =
    if (strings.isEmpty)
      0
    else
      strings.map(_.length).max

  def padLeft(s: String, width: Int) = s + (" " * (width - s.length))

  // Sorts a list column wise.  Returns a list of rows where
  // each row is a string with the items of that row lined up
  // with a minimum of two spaces separating the columns.
  def columnFormat(list: List[String], numCols: Int): Seq[String] = {
    val numRows = (list.size + numCols - 1) / numCols
    def colsInRow(row: Int) = {
      val mod = list.size % numCols
      if (mod == 0 || row < numRows - 1) numCols else mod
    }
    val rows      = Array.fill(numRows)(new ListBuffer[String])
    val colWidths = Array.fill(numCols)(0)
    var (row, col) = (0, 0)
    for (entry <- list.sorted) {
      rows(row) += entry
      colWidths(col) = colWidths(col) max entry.length
      if (row + 1 == numRows || col >= colsInRow(row + 1) ) {
        row = 0; col += 1
      }
      else
        row += 1
    }

    rows.toIndexedSeq.map { entries =>
      val paddedCols = entries.toList.zipWithIndex.map {
        case (entry, col) => padLeft(entry, colWidths(col))
      }
      paddedCols.mkString("  ")
    }
  }


  def logWorldPosture(): Unit = {
    log(tr"World Posture is ${game.worldPostureDisplay}  (GWOT penalty ${game.gwotPenalty})", Color.Info)
  }


  def printSummary(summary: Summary): Unit = {
    println()
    for (SummaryEntry(text, color) <- summary.entries)
      displayLine(text, color)
  }

  def logSummary(summary: Summary): Unit = {
    log()
    for (SummaryEntry(text, color) <- summary.entries)
      log(text, color)
  }

  def printHistorySegment(saveNumber: Int, lastSaveNumber: Int, pauseAfter: Boolean, optWriter: Option[java.io.Writer] = None): Unit = {
    var pauseNext = pauseAfter
    if (saveNumber <= lastSaveNumber) {
      val prompt   = if (saveNumber == lastSaveNumber)
        tr"Press Enter to continue"
      else
        tr"Press Enter to continue (or 'skip' to skip these prompts)"
      val header   = tr">>> History of save point $saveNumber <<<\n"
      val entries = loadSavedLog(game.saveName, saveNumber)

      optWriter match {
        case None =>
          displayLine(separator(char = '='), Some(Color.Green))
          displayLine(header, Some(Color.Green))
          for (LogEntry(line, color) <- entries)
            displayLine(line, color)
            if (pauseAfter)
              pauseNext = !pause(Some(prompt)) // Keep pausing unless user enters skip

        case Some(stream) =>
          stream.write(separator() + lineSeparator)
          stream.write(header + lineSeparator)
          for (LogEntry(line, _) <- entries)
            stream.write(line + lineSeparator)
      }
      printHistorySegment(saveNumber + 1, lastSaveNumber, pauseNext, optWriter)
    }
  }

  def entireGameHistory(): Unit = {
        printHistorySegment(0, game.history.size - 1, false)
  }

  // Display some or all of the game log.
  // usage:
  // history            - Shows the log starting from the most recent save point (Same as history -1)
  // history -n         - Shows the log starting from the nth most recent save point
  // history n          - Shows the log starting from the nth save point
  // history n num      - Shows num log entries starting from the nth save point
  // history -n num     - Shows num log entries starting from the nth most recent save point
  // history all        - Shows the entire log (Same as history 0)
  // You may add >file to the end of any history command to write the history to disk.""".stripMargin
  def historyCommand(param: Option[String]): Unit = {

    param.map(_.trim) match {
      case Some(param) if param != "" =>
        historyCommandLine(param)
      case _ =>
        historyMenu()
    }
  }

  // cmdline:  one or more arguments separated by spaces
  def historyCommandLine(cmdline: String): Unit = {
    case class HistoryError(msg: String) extends Exception
    try {
      def redirect(tokens: List[String]): Option[Pathname] = {
        tokens match {
          case Nil => None
          case x::_  if !(x startsWith ">") => None
          case ">":: Nil => throw HistoryError("No filename specified after '>'")
          case ">"::file::_ => Some(Pathname(file))
          case file::_ => Some(Pathname(file.drop(1)))
        }
      }

      val lastAction = mostRecentSaveNumber(game.saveName).get
      val maxIndex = game.history.size - 1
      val NUM      = """(-?\d+)""".r
      val HELP     = """(?:\?|(?:--)?(?i:help)|-h)""".r
      val WORD     = """([a-z]+)""".r
      val tokens   = cmdline
        .split("\\s+")
        .toList
        .map(_.toLowerCase)
        .dropWhile(_ == "")

      def indexVal(str: String): Int = str.toInt match {
        case x if x < 0 => (game.history.size + x) max 0
        case x          => x min maxIndex
      }

      val (startIndex, count, redirect_path) = tokens match {
        case HELP()::_ =>
          (-1, -1, None)
        case NUM(x)::NUM(y)::xs =>
          (indexVal(x), y.toInt, redirect(xs))
        case NUM(x)::xs =>
          (indexVal(x), 0, redirect(xs))
        case WORD(w)::xs if "last".startsWith(w) =>
          (lastAction, lastAction, redirect(xs))
        case WORD(w)::xs if "turn".startsWith(w) =>
          (findFirstSavePointOfTurn(game.turn).get, lastAction, redirect(xs))
        case WORD(w)::xs if "prev".startsWith(w) && game.turn > 1 =>
          (findFirstSavePointOfTurn(game.turn - 1).get, findFirstSavePointOfTurn(game.turn).get, redirect(xs))
        case WORD(w)::xs if "all".startsWith(w) =>
          (0, 0, redirect(xs))
        case Nil =>
          // Should not get here, but need to avoid compiler match not exhaustive warning
          (maxIndex, 0, None)
        case p::_ =>
          throw HistoryError(tr"Invalid input: $cmdline\nType h ? for help.")
      }
      val endIndex = count match {
        case -1         => -1
        case c if c < 1 => maxIndex
        case c          => (startIndex + (c - 1)) min maxIndex
      }

      if (count == -1) {
        val help = tr"""|
          |History command help
          |-----------------------------------------------------------------------------
          |If you enter the 'history' command with no arguments you will see a menu.
          |
          |You can bypass the menu by following the command with arguments.
          |h last   -- Show the history of the last action
          |h turn   -- Show the history of the current turn
          |h prev   -- Show the history of the previous turn
          |h all    -- Show the entire history (same as h 0)
          |h help   -- Show this help message
          |
          |To show the history of a specific save point or range of save points you can
          |follow the h command with a starting point and an optional number of entries.
          |Save point numbers start a zero.
          |h -1     -- Show history of the most recent save point
          |h -n     -- Show all history starting with the nth most recent save point
          |h -n num -- Show history of num save points starting with the nth most recent
          |h n      -- Show all history starting with the nth save point
          |h n num  -- Show history of num save points starting with the nth save point
          |
          |Finally, any of the above commands can be followed by a redirect argument
          |to save the requested history in a file instead of printing it to the screen.
          |h all >/tmp/game_history
          |-----------------------------------------------------------------------------
          """.stripMargin
        displayLine(help)
      }
      else
        redirect_path match {
          case None =>
            printHistorySegment(startIndex, endIndex, true, None)

          case Some(path) if (path.isDirectory) =>
              throw new HistoryError(tr"Cannot redirect to a directory ($path)!")
          case Some(path) =>
            path.writer { stream =>
              printHistorySegment(startIndex, endIndex, false, Some(stream))
            }
            println(tr"\nHistory was written to file: $path")
        }
    }
    catch {
      case e: IOException => println(tr"IOException: ${e.getMessage}")
      case HistoryError(msg) => println(msg)
    }
  }

    // Turn 1 starts a save point 1
  // For the later turns we must find the save point containing the
  // log entry for the end of the previous turn.
  def findFirstSavePointOfTurn(turnNumber: Int): Option[Int] = {
    import scala.util.matching.Regex
    val lastAction = mostRecentSaveNumber(game.saveName).get
    val endOfTurnRE = new Regex(s"^End of turn ${turnNumber - 1}$$")

    def findGameSegment(saveNumber: Int): Option[Int] = {
      if (saveNumber > lastAction)
        None
      else {
        val found = loadSavedLog(game.saveName, saveNumber)
          .exists(entry => endOfTurnRE.matches(entry.text))

        if (found)
          Some(saveNumber + 1)
        else
          findGameSegment(saveNumber + 1)
      }
    }

    if (turnNumber == 1)
      return Some(1)
    else
      findGameSegment(1)
  }


  def historyMenu(): Unit = {
    sealed trait MenuChoice
    case object Last extends MenuChoice
    case object Current extends MenuChoice
    case object Prev extends MenuChoice
    case object Turn extends MenuChoice
    case object All extends MenuChoice
    case object Done extends MenuChoice

    val lastAction = mostRecentSaveNumber(game.saveName).get
    val choices = List(
      choice(true, Last, tr"Last action"),
      choice(true, Current, tr"Current turn actions"),
      choice(game.turn > 1, Prev, tr"Previous turn actions"),
      choice(game.turn > 1, Turn, tr"Choosen turn actions"),
      choice(true, All, tr"Entire history"),
      choice(true, Done, "Finished"),
    ).flatten

    askMenu(tr"Show history of:", choices).head match {
      case Last =>
        printHistorySegment(lastAction, lastAction, false)

      case Current =>
        findFirstSavePointOfTurn(game.turn) match {
          case Some(start) if start == game.history.size =>
            displayLine(tr"\nNo actions yet in the current turn.", Color.Event)
          case Some(start) =>
            printHistorySegment(start, lastAction, true)
          case None =>
            displayLine(tr"\nCould not determine save point.", Color.Event)
        }

      case Prev =>
        (findFirstSavePointOfTurn(game.turn - 1), findFirstSavePointOfTurn(game.turn)) match {
          case (Some(start), Some(next)) =>
            printHistorySegment(start, next - 1, true)
          case _ =>
            displayLine(tr"\nCould not determine save point.", Color.Event)
        }

      case Turn =>
        val turn = askInt(tr"Show history of which turn", 1, game.turn)
        findFirstSavePointOfTurn(turn) match {
          case Some(start) if start == game.history.size =>
            displayLine(tr"\nNo actions yet in the current turn.", Color.Event)
          case Some(start) if turn == game.turn =>
            printHistorySegment(start, lastAction, true)
          case Some(start) =>
            findFirstSavePointOfTurn(turn + 1) match {
              case Some(next) =>
                printHistorySegment(start, next - 1, true)
              case None =>
                displayLine(tr"\nCould not determine save point.", Color.Event)
            }
          case None =>
            displayLine(tr"\nCould not determine save point.", Color.Event)
        }

      case All =>
        printHistorySegment(0, lastAction, true)
      case Done =>
    }
  }


  // We assume that the current working directory
  // set as the installed directory and thus the game directory
  // is in ./games.  The script used to invoke the program will
  // ensure that is the case.
  val gamesDir = Pathname("./games")


  // Save a brief description of the game.
  // The descriptions are used when showing current games
  def saveGameDescription(name: String, desc: String): Unit = {
    val path = gamesDir/name/"description"
    path.writeFile(desc)
  }

  def loadGameDescription(name: String): String = {
    val path = gamesDir/name/"description"
    if (path.exists)
      path.readFile().trim
    else
      ""
  }

  def getSaveName(saveNumber: Int) = f"save-$saveNumber%03d"

  def getLogName(saveNumber: Int)  = f"log-$saveNumber%03d"

  def getSaveFileNumber(filename: Pathname): Option[Int] = {
    val SAVE_FILE = """(?:save|log)-(\d+)""".r
    filename.basename.toString match {
      case SAVE_FILE(n) => Some(n.toInt)
      case _            => None
    }
  }

  def saveGameState(desc: Option[String] = None, endOfTurn: Boolean = false): Unit = {
    val saveNumber  = game.history.size
    val save_path   = gamesDir/game.saveName/getSaveName(saveNumber)
    val log_path    = gamesDir/game.saveName/getLogName(saveNumber)
    val segmentDesc = desc.orElse(game.turnActions.headOption.map(_.toString))getOrElse("")
    val cardsThisPhase = numCardsPlayedInCurrentPhase()

    val scName = if (game.campaign)
      tr"${game.scenarioName} campaign"
    else
      game.scenarioName
    val gameDesc    = Seq(
      tr"scenario: $scName",
      tr"playing ${game.humanRole}",
      if (endOfTurn) "" else tr"turn ${game.turn}",
      segmentDesc,
    ).filterNot(_.isEmpty).mkString(", ")
    val segment = GameSegment(saveNumber, endOfTurn, Seq(segmentDesc).filterNot(_.isEmpty))

    // Make sure that the game directory exists
    save_path.dirname.mkpath()
    SavedGame.saveLog(log_path, game.log)
    game = game.copy(
      description = gameDesc,
      history = game.history :+ segment,
      log = Vector.empty,
    )
    SavedGame.save(save_path, game)
    saveGameDescription(game.saveName, gameDesc)
  }

  def loadGameState(name: String, saveNumber: Int): GameState = {
    val save_path = gamesDir/name/getSaveName(saveNumber)
    SavedGame.load(save_path).copy(
      saveName = name,         // Set the game name, it could change if the directory was renamed
      log = Vector.empty)  // Start with an empty log for the current save point
  }

  // Given a directory for a saved game finds the most recent save file.
  def mostRecentSaveNumber(name: String): Option[Int] = {
    import Pathname.glob
    val dir = gamesDir/name
    if (dir.isDirectory) {
      val entries = glob(dir/"save-*") flatMap { child =>
        getSaveFileNumber(child)
      }
      entries.sortBy(num => -num).headOption
    }
    else
      None
  }

  def loadMostRecent(name: String): GameState = {
    val saveNumber = mostRecentSaveNumber(name) getOrElse {
      throw new IllegalStateException(s"No saved file found for game '$name'")
    }
    loadGameState(name, saveNumber)
  }
    // Return the list of saved games
  def savedGames(): List[String] =
    gamesDir
      .children(withDirectory = false)
      .toList
      .map(_.toString)
      .filter(name => mostRecentSaveNumber(name).nonEmpty)

  def loadSavedLog(name: String, saveNumber: Int): Vector[LogEntry] = {

    val log_path = gamesDir/name/getLogName(saveNumber)
    if (log_path.exists) {
      SavedGame.loadLog(log_path)
    }
    else
      Vector.empty
  }

  sealed trait GameFile
  case class TurnFile(num: Int) extends GameFile
  case class PlayFile(num: Int) extends GameFile



  val VALID_NAME = """([-A-Za-z0-9_ ]+)""".r

  // Ask the user for a name for their new game.
  def askGameName(prompt: String): Option[String] = {
    def getName(): Option[String] = {
      readLine(prompt) match {
        case null => None
        case x if x.trim.length == 0 => None
        case VALID_NAME(name) if name.length > 55 =>
          println(tr"Game names must 55 characters or less")
          getName()

        case VALID_NAME(name) =>
          if ((gamesDir/name).exists) {
            displayLine(tr"\nA game called '$name' already exists.", Color.Info)
            if (askYorN(tr"Do you want to overwrite the existing game? (y/n) ")) {
              (gamesDir/name).rmtree()
              Some(name)
            }
            else
              getName()
          }
          else
            Some(name)
        case name =>
          println(tr"Game names must consist of one or more letters, numbers, spaces, dashes or underscores")
          getName()
      }
    }
    getName()
  }

  // Returns (savePoint, pageNum)
  // `savePoint` the saveNumber of turn to roll back to.
  // `pageNum` is the current page that was show when the user made a
  // selection.  It is used so that this funciton call be called again
  // if necessary showing the same page for consistency.
  def askSavePoint(prompt: String, startPage: Int): Option[(Int, Int)] = {
    try {
      val pages = game.history.drop(1).reverse.sliding(25, 25).toList
      val firstPage = 0
      val lastPage  = pages.size -1
      val PAGE_UP   = -1
      val PAGE_DOWN = -2
      val CANCEL    = -3

      def showPage(pageNum: Int): Option[(Int, Int)] = {
        val width = longestString(pages(pageNum).map(_.saveNumber.toString))
        val fmt = s"%${width}d"
        val saveChoices: List[(Int, (String, Seq[String]))] = pages(pageNum)
          .toList
          .filterNot(_.endOfTurn)   // Don't allow rollback to end of turn
          .map {
            case GameSegment(saveNumber, endOfTurn, summary) =>
              saveNumber -> (tr"[Save point $fmt]".format(saveNumber), summary)
          }
        val otherChoices: List[(Int, (String, Seq[String]))] = List(
          choice(pageNum > firstPage, PAGE_UP,   tr"Page up, show newer save points ", Seq.empty),
          choice(pageNum < lastPage,  PAGE_DOWN, tr"Page down, show older save points ", Seq.empty),
          choice(true,                CANCEL,    "Cancel", Seq.empty)
        ).flatten

        val current = game.history.last
        // displayLine("\nRollback to the beginning of a previous save point.", Color.Info)
        displayLine(tr"The save points are displayed with the most recent first.", Color.Info)

        askMenuWithWrap(prompt, saveChoices:::otherChoices) match {
          case CANCEL      => None
          case PAGE_UP     => showPage(pageNum - 1)
          case PAGE_DOWN   => showPage(pageNum + 1)
          case saveNumber => Some(saveNumber, pageNum)
        }
      }

      if (game.history.size > 1)
        showPage(startPage)
      else {
        println(tr"\nThere are no previous save points")
        None
      }
    }
    catch {
      case AbortAction => None
    }
  }

  // Allows the user to roll back to the beginning of any turn.
  def rollback(): Unit = {
    val prompt = tr"Roll back to replay starting at which save point:"

    def promptUser(startPage: Int): Option[Int] = {
      displayLine(tr"\nRollback to the beginning of a selected save point.", Color.Info)
      askSavePoint(prompt, 0) match {
        case Some((saveNumber, pageNum)) =>
          if (askYorN(tr"Are you sure you want to rollback to this save point? (y/n) "))
            Some(saveNumber)
          else
            promptUser(pageNum)
        case None =>
          None
      }
    }

    promptUser(0)
      .foreach { saveNumber =>
        val target = saveNumber - 1  // We actually load the previous savePoint
        val oldGameState = game
        val segment = game.history.find(_.saveNumber == saveNumber).get
        displayLine(tr"\nRolling back to start of [Save point ${segment.saveNumber}] ${segment.summary.head}", Color.Info)
        game = loadGameState(game.saveName, target)
        saveGameDescription(game.saveName, game.description)  // Update the description file
        // Remove all safe files that succeed this one.
        // We are exploring anew
        removeSaveFiles(game.saveName, target + 1)
        removeLogFiles(game.saveName, target + 1)
        displayGameStateDifferences(oldGameState, game)
      }
  }

  // Allow the user to select a save point.
  // Then they can use the show command to explore the
  // game state at that save point.
  def inspect(): Unit = {
    // Pronpt for what to show while inspecting a seleted save point
    def inspectPrompt(segment: GameSegment): Unit = {
      displayLine(tr"\nInspecting prior to [Save point ${segment.saveNumber}] ${segment.summary.head}", Color.Info)
      displayLine(separator(), Color.Info)
      readLine(tr"Inspect (blank to cancel): ") match {
        case null | "" =>
        case input =>
          showCommand(Some(input))
          inspectPrompt(segment)
      }
    }

    def nextInspect(startPage: Int): Unit = {
      val prompt = tr"Inspect which save point:"
      displayLine(tr"\nInspect the game at the start of a selected save point.", Color.Info)
      askSavePoint(prompt, startPage) match {
        case Some((saveNumber, pageNum)) =>
          val segment = game.history.find(_.saveNumber == saveNumber).get
          val target = saveNumber  - 1
          val oldGameState = game
          game = loadGameState(game.saveName, target)
          inspectPrompt(segment)
          game = oldGameState
          nextInspect(pageNum)
        case None =>
      }
    }

    nextInspect(0)
  }

  // Remove turn files starting with the given save file number and all
  // those that follow that number.
  def removeSaveFiles(name: String, num: Int): Unit = {
    import Pathname.glob
    for {
      path    <- glob(gamesDir/name/"save-*")
      saveNum <- getSaveFileNumber(path)
              if saveNum >= num
    } path.delete()
  }

  def removeLogFiles(name: String, num: Int): Unit = {
    import Pathname.glob
    for {
      path    <- glob(gamesDir/name/"log-*")
      saveNum <- getSaveFileNumber(path)
              if saveNum >= num
    } path.delete()
  }



  // Display a list of what needs to be done to get the game board into
  // the proper state when going from one state to another.
  def displayGameStateDifferences(from: GameState, to: GameState): Unit = {
    var headerShown = false
    val b = new ListBuffer[String]
    def showHeader(): Unit = if (!headerShown) {
      headerShown = true
      println()
      println(tr"The following changes should be made to the game board")
      println(separator())
    }

    def show(oldValue: Any, newValue: Any, msg: String) =
      if (oldValue != newValue) b += msg

    show(from.botDifficulties, to.botDifficulties,
        tr"Set the bot difficulties to %s".format(to.botDifficulties.map(_.name).mkString(", ")))
    show(from.goodResources, to.goodResources, tr"Set Good Resources to ${to.goodResources}")
    show(from.islamistResources, to.islamistResources, tr"Set Islamic Resources to ${to.islamistResources}")
    show(from.numGoodOrFair, to.numGoodOrFair, tr"Set Good/Fair Countries to ${to.numGoodOrFair}")
    show(from.numPoorOrIslamic, to.numPoorOrIslamic, tr"Set Poor/Islamic Countries to ${to.numPoorOrIslamic}")
    show(from.prestige, to.prestige, tr"Set prestige to ${to.prestige}")
    show(from.usPosture, to.usPosture, tr"Set US posture to ${to.usPosture}")
    show(from.gwot, to.gwot, tr"Set World posture to ${to.worldPostureDisplay}")
    show(from.reserves.us, to.reserves.us, tr"Set US reserves to ${to.reserves.us}")
    show(from.reserves.jihadist, to.reserves.jihadist, tr"Set Jihadist reserves to ${to.reserves.jihadist}")
    show(from.troopsAvailable, to.troopsAvailable,
          tr"Set troops on the track to ${to.troopsAvailable} (${to.troopCommitment})")
    show(from.offMapTroops, to.offMapTroops, tr"Set troops in off-map box to ${to.offMapTroops}")
    show(from.militiaAvailable, to.militiaAvailable, tr"Set available militia to ${to.militiaAvailable}")
    show(from.funding, to.funding, tr"Set jihadist funding to ${to.funding} (${to.fundingLevel})")
    show(from.cellsOnTrack, to.cellsOnTrack, tr"Set cells on the funding track to ${to.cellsOnTrack}")
    show(from.extraCellsAvailable, to.extraCellsAvailable, tr"Set cells in \"extra cells\" area to ${to.extraCellsAvailable}")
    show(from.resolvedPlots.sorted, to.resolvedPlots.sorted,
          tr"Set resolvedPlots plots to ${plotsDisplay(to.resolvedPlots)}")
    show(from.availablePlots.sorted, to.availablePlots.sorted,
          tr"Set available plots to ${plotsDisplay(to.availablePlots, to.humanRole == Jihadist)}")
    show(from.markers.sorted,  to.markers.sorted,
            tr"Set global event markers to: ${markersString(to.markers)}" )
    (from.firstPlotEntry, to.firstPlotEntry) match {
      case (x, y) if x == y =>  // No change
      case (_, Some(event)) =>
        b += tr"Place $event int the first plot box"
      case (_, None) =>
        b += tr"There should be no first plot card or marker"
    }
    if (from.eventsLapsing.sorted != to.eventsLapsing.sorted) {
      b += tr"The following events are lapsing:"
      if (to.eventsLapsing.isEmpty)
        b += tr"  None"
      to.eventsLapsing
        .sorted
        .foreach(event => b += tr"  $event")
    }
    val (fromDiscard, toDiscard) = (from.cardsDiscarded.toSet, to.cardsDiscarded.toSet)
    val noLongerDiscarded = fromDiscard -- toDiscard
    val newlyDiscarded = toDiscard -- fromDiscard
    val (fromRemoved, toRemoved) = (from.cardsRemoved.toSet, to.cardsRemoved.toSet)
    val noLongerRemoved = fromRemoved -- toRemoved
    val newlyRemoved = toRemoved -- fromRemoved
    if (noLongerDiscarded.nonEmpty) {
      b += tr"The following cards should be retrieved from the Discard pile:"
      noLongerDiscarded
        .toSeq
        .sorted
        .foreach(c => b += tr"  ${cardNumAndName(c)}")
    }

    if (noLongerRemoved.nonEmpty) {
      b += tr"The following cards should be retrieved from the Removed pile:"
      noLongerRemoved
        .toSeq
        .sorted
        .foreach(c => b += tr"  ${cardNumAndName(c)}")
    }

    if (newlyDiscarded.nonEmpty) {
      b += tr"The following cards should be added to the Discard pile:"
      newlyDiscarded
        .toSeq
        .sorted
        .foreach(c => b += tr"  ${cardNumAndName(c)}")
    }
    if (newlyRemoved.nonEmpty) {
      b += tr"The following cards should be added to the Removed pile:"
      newlyRemoved
        .toSeq
        .sorted
        .foreach(c => b += tr"  ${cardNumAndName(c)}")
    }

    if (b.nonEmpty) {
      showHeader()
      b.foreach(println)
    }

    def showChange(value: Any, desc: String) = value match {
      case true =>  b += tr"Add $desc"
      case false => b += tr"Remove $desc"
      case x     => b += tr"Set $desc to $x"
    }
    def showC[T](f: Country, optTo: Option[Country], value: (Country) => T, desc: String) = {
      optTo foreach { t =>
        val newValue = value(t)
        if (value(f) != newValue) showChange(newValue, desc)
      }
    }
    def showM[T](f: MuslimCountry, optTo: Option[MuslimCountry], value: (MuslimCountry) => T, desc: String) = {
      optTo foreach { t =>
        val newValue = value(t)
        if (value(f) != newValue) showChange(newValue, desc)
      }
    }
    def showN[T](f: NonMuslimCountry, optTo: Option[NonMuslimCountry], value: (NonMuslimCountry) => T, desc: String) = {
      optTo foreach { t =>
        val newValue = value(t)
        if (value(f) != newValue) showChange(newValue, desc)
      }
    }

    for (fromM <- from.muslims) {
      b.clear()
      // Iran and Nigeria can be flipped to non-Muslim side.
      val toM = if (to isMuslim fromM.name) Some(to getMuslim fromM.name) else None
      val toN = if (to isNonMuslim fromM.name) Some(to getNonMuslim fromM.name) else None

      if (toN.nonEmpty)
        b += tr"Flip the country mat to the non-Muslim side"
      showC(fromM, toM orElse toN, m => govToString(m.governance), "governance")
      showM(fromM, toM, _.alignment, "alignment")
      showC(fromM, toM orElse toN, _.pieces.sleeperCells, tr"sleeper cells")
      showC(fromM, toM orElse toN, _.pieces.activeCells, tr"active cells")
      showC(fromM, toM orElse toN, _.cadres, tr"cadre markers")
      showC(fromM, toM orElse toN, _.pieces.usTroops, "troops")
      showM(fromM, toM, _.pieces.militia, "militia")

      showM(fromM, toM, _.aidMarkers, tr"aid markers")
      showM(fromM, toM, _.awakening, tr"awakening markers")
      showM(fromM, toM, _.reaction, tr"reaction markers")
      showM(fromM, toM, _.besiegedRegime, tr"besieged regime marker")
      showM(fromM, toM, _.regimeChange, tr"Regime Change")

      toM foreach { t =>
        val fromCap = from.isCaliphateCapital(fromM.name)
        val toCap = to.isCaliphateCapital(t.name)
        val fromMem = from.isCaliphateMember(fromM.name)
        val toMem   = to.isCaliphateMember(t.name)

        if (fromCap != toCap)
          b += (if (toCap) tr"Add Caliphate Capital marker" else tr"Remove Caliphate Capital marker")
        if (fromMem != toMem)
          b += (if (toMem) tr"Add Caliphate member marker" else tr"Remove Caliphate member marker")
      }
      showC(fromM, toM orElse toN, _.wmdCache, tr"WMD cache")
      (toM orElse toN) foreach { t =>
        val newVal = t.plots.sorted
        if (fromM.plots.sorted != newVal)
          b += tr"Plots: ${mapPlotsDisplay(newVal, to.humanRole == Jihadist)}"
      }
      (toM orElse toN) foreach { t =>
        val newVal = t.markers.sorted
        if (fromM.markers.sorted != newVal)
          b += tr"Event markers: ${markersString(newVal)}"
      }

      if (b.nonEmpty) {
        showHeader()
        b.prepend(tr"\n${fromM.name} changes:\n${separator()}")
        b foreach println
      }
    }

    for (fromN <- from.nonMuslims) {
      b.clear()
      // Iran and Nigeria can be flipped to Muslim side.
      val toM = if (to isMuslim fromN.name) Some(to getMuslim fromN.name) else None
      val toN = if (to isNonMuslim fromN.name) Some(to getNonMuslim fromN.name) else None

      showN(fromN, toN, _.posture, "posture")
      showC(fromN, toN orElse toM, _.pieces.sleeperCells, tr"sleeper cells")
      showC(fromN, toN orElse toM, _.pieces.activeCells, tr"active cells")
      showC(fromN, toN orElse toM, _.cadres, tr"cadre marker")
      showC(fromN, toN orElse toM, _.pieces.usTroops, "troops")
      showC(fromN, toN orElse toM, _.wmdCache, tr"WMD cache")
      (toN orElse toM) foreach { t =>
        val newVal = t.plots.sorted
        if (fromN.plots.sorted != newVal) {
          val visible = to.humanRole == Jihadist ||
                      (t.name == UnitedStates && t.hasMarker(NEST))
          b += tr"Set plots to ${mapPlotsDisplay(newVal, visible)}"
        }
      }
      (toN orElse toM) foreach { t =>
        val newVal = t.markers.sorted
        if (fromN.markers.sorted != newVal)
          b += tr"Set markers to ${markersString(newVal)}"
      }
      if (b.nonEmpty) {
        showHeader()
        b.prepend(tr"\n${fromN.name} changes:\n${separator()}")
        b foreach println
      }
    }
  }

  def addToReserves(role: Role, ops: Int): Unit = {
    role match {
      case US =>
        val opsAdded = ops min (2 - game.reserves.us)
        if (opsAdded > 0) {
          game = game.copy(reserves = game.reserves.copy(us = game.reserves.us + opsAdded))
          log(
            tr"$US adds ${opsString(opsAdded)} to reserves.  Reserves now ${opsString(game.reserves.us)}",
            Color.MapMarker)
        }
      case Jihadist =>
        val opsAdded = ops min (2 - game.reserves.jihadist)
        if (opsAdded > 0) {
          game = game.copy(reserves = game.reserves.copy(jihadist = game.reserves.jihadist + opsAdded))
          log(
            tr"$Jihadist adds ${opsString(opsAdded)} to reserves.  Reserves now ${opsString(game.reserves.jihadist)}",
            Color.MapMarker)
        }
    }
  }

  def subtractFromReserves(role: Role, ops: Int): Unit = {
    role match {
      case US if game.reserves.us > 0  && ops > 0 =>
        val newReserves = (game.reserves.us - ops) max 0
        val opsRemoved = game.reserves.us - newReserves
        game = game.copy(reserves = game.reserves.copy(us = newReserves))
        log(
          tr"$US subtracts ${opsString(opsRemoved)} from reserves.  Reserves now ${opsString(newReserves)}",
          Color.MapMarker)
      case Jihadist if game.reserves.jihadist > 0 && ops > 0 =>
        val newReserves = (game.reserves.jihadist - ops) max 0
        val opsRemoved = game.reserves.jihadist - newReserves
        game = game.copy(reserves = game.reserves.copy(jihadist = newReserves))
        log(
          tr"$Jihadist subtracts ${opsString(opsRemoved)} from reserves.  Reserves now ${opsString(newReserves)}",
          Color.MapMarker)
      case _ =>
    }
  }

  def clearReserves(role: Role): Unit = {
    if (role == US && game.reserves.us > 0) {
      game = game.copy(reserves = game.reserves.copy(us = 0))
      log(tr"$role reserves set to zero", Color.MapMarker)
      pause()
    }
    else if (role == Jihadist && game.reserves.jihadist > 0) {
      game = game.copy(reserves = game.reserves.copy(jihadist = 0))
      log(tr"$role reserves set to zero", Color.MapMarker)
      pause()
    }
  }

  def increaseCardsInHand(role: Role, num: Int): Unit = {
    val newCardsInHand = role match {
      case US => game.cardsInHand.copy(us = game.cardsInHand.us + num)
      case Jihadist => game.cardsInHand.copy(jihadist = game.cardsInHand.jihadist + num)
    }
    game = game.copy(cardsInHand = newCardsInHand)
  }

  def decreaseCardsInHand(role: Role, num: Int): Unit = {
    val newCardsInHand = role match {
      case US => game.cardsInHand.copy(us = game.cardsInHand.us - (num min game.cardsInHand.us))
      case Jihadist => game.cardsInHand.copy(jihadist = game.cardsInHand.jihadist - (num min game.cardsInHand.jihadist))
    }
    game = game.copy(cardsInHand = newCardsInHand)
  }

  def numCardsInHand(role: Role) = role match {
    case US => game.cardsInHand.us
    case Jihadist => game.cardsInHand.jihadist
  }

  def hasCardInHand(role: Role) = numCardsInHand(role) > 0

  def polarization(): Unit = {
    val candidates = game.muslims.filter(m => m.awakeningDelta.abs > 1)
    log()
    log(tr"Polarization")
    log(separator())
    if (candidates.isEmpty) {
      log(tr"No countries affected", Color.Info)
      pause()
    }
    else
      evaluateCaliphateChanges {  // This could displace the caliphate captial
        // Work with names, because the underlying state of the countries will
        // undergo multiple changes, thus we will need to get the current copy of
        // the country from the game each time we use it.
        val names = candidates.map(_.name)
        case class Converger(name: String, awakening: Boolean)
        implicit val ConvererOrdering = new Ordering[Converger] {
          def compare(x: Converger, y: Converger) = {
            // Awakening first, then order by name
            if (x.awakening == y.awakening) x.name compare y.name else -(x.awakening compare y.awakening)
          }
        }

        // Keep track of countries that cause convergence and do the convergence at the
        // end so it does not affect the polarization in progress.
        var convergers = List.empty[Converger]
        for (name <- names; m = game.getMuslim(name)) {
          m.awakeningDelta match {
            case _ if m.truce  =>
              log(tr"\nPolarization skipped in $name because it is under TRUCE.", Color.Info)
            case 2 =>
              addAwakeningMarker(name)
            case -2 =>
              addReactionMarker(name)
            case x if x > 2 =>
              log()
              if (m.isAlly) {
                improveGovernance(name, 1, canShiftToGood = true, convergenceOK = false)
                if (game.getMuslim(name).isGood)
                  convergers = Converger(name, awakening = true) :: convergers
              }
              else
                shiftAlignmentLeft(name)

            case _ => // x < -2
              log()
              if (m.isAdversary) {
                worsenGovernance(name, levels = 1, canShiftToIR = true, convergenceOK = false)
                if (game.getMuslim(name).isIslamistRule)
                  convergers = Converger(name, awakening = false) :: convergers
              }
              else
                shiftAlignmentRight(name)
          }
          pause()
        }

        // Now perform convergence for each country that became Good or Islamist Rule.
        if (convergers.nonEmpty) {
          log()
          for (Converger(name, awakening) <- convergers.sorted)
            performConvergence(forCountry = name, awakening)
          pause()
        }
      }
  }


  // Process the US civil war losses.
  // If the US is human then prompt for pieces to remove.
  // Return the number of unresolved hits
  def usCivilWarLosses(m: MuslimCountry, hits: Int, hamaOffensive: Boolean = false): Int = {
    if (hits == 0 || m.totalTroopsAndMilitia == 0)
      hits
    else {
      val maxAbsorb     = m.pieces.usTroops + m.pieces.militia + m.troopsMarkers.map(_.num).sum
      val multiplier    = if (hamaOffensive) 2 else 1
      val losses        = hits * multiplier
      val unfulfilled   = (losses - maxAbsorb) max 0
      val hitsRemaining =  (unfulfilled + multiplier - 1) / multiplier

      log()
      log(tr"$US must absorb ${amountOf(losses, "loss", Some("losses"))}")
      if (hamaOffensive)
        log(tr"$multiplier losses per hit [Hama Offensive]", Color.Info)

      val (markersLost, troopsLost, militiaLost) = if (isHuman(US)) {
        // If there are any markers representing troops or
        // if there is a mix of multiple type of cubes that can take losses (troops and militia),
        // and the hits are not sufficient to eliminate all forces present,
        // then allow the user to choose which units absorb the losses.
        val mixedCubes = m.pieces.usTroops > 0 && m.pieces.militia > 0
        if (losses >= m.totalTroopsAndMilitia)
           (m.troopsMarkers.map(tm => CountryMarker(tm.name)), m.pieces.usTroops, m.pieces.militia)
        else if (!mixedCubes && m.troopsMarkers.isEmpty) {
          if (m.pieces.usTroops > 0)
            (Nil, m.pieces.usTroops min losses, 0)
          else
            (Nil, 0, m.pieces.militia min losses)
        }
        else {
          var (troopsLost, militiaLost, markersLost) = (0, 0, List.empty[CountryMarker])

          def nextHit(lossesRemaining: Int, markers: List[TroopsMarker], troops: Int, militia: Int): Unit = {
            if (lossesRemaining > 0 && (markers.nonEmpty || troops > 0 || militia > 0)) {
              val choices = List(
                choice(troops > 0,  TroopCube,  tr"Troop cube"),
                choice(militia > 0, MilitiaCube,tr"Militia cube")
              ).flatten ++
                (markers.sorted.map(m => TroopMarker(m.name) -> tr"${m.name}  (absorbs ${amountOf(m.num, "loss", Some("losses"))})"))
              println(tr"$US must take ${amountOf(lossesRemaining, "more loss", Some("more losses"))}")
              askMenu(tr"Which unit will take the next loss:", choices).head match {
                case TroopCube   =>
                  troopsLost  += 1; nextHit(lossesRemaining - 1, markers, troops - 1, militia)
                case MilitiaCube =>
                  militiaLost += 1; nextHit(lossesRemaining - 1, markers, troops, militia - 1)
                case TroopMarker(name) =>
                  val marker = markers.find(_.name == name).get
                  val lossesAbsorbed = marker.num
                  markersLost = CountryMarker(name) :: markersLost
                  nextHit(lossesRemaining - lossesAbsorbed, markers.filterNot(_.name == name), troops, militia)
              }
            }
          }

          nextHit(losses, m.troopsMarkers, m.pieces.usTroops, m.pieces.militia)
          (markersLost, troopsLost, militiaLost)
        }
      }
      else {
        // Calculate the losses for the bot.
        // [Rule 13.3.7] The bot removes troops cubes first.
        // Then militia, then troops markers
        val markers = new ListBuffer[CountryMarker]
        var lossesRemaining = losses
        val troopsLost = lossesRemaining min m.pieces.usTroops
        lossesRemaining -= troopsLost
        val militiaLost = lossesRemaining min m.pieces.militia
        lossesRemaining -= militiaLost


        for (TroopsMarker(marker, num, _, _) <- m.troopsMarkers.sorted) {
          if (lossesRemaining > 0) {
            lossesRemaining = lossesRemaining - num
            markers.append(marker)
          }
        }

        (markers.toList, troopsLost, militiaLost)
      }

      removeEventMarkersFromCountry(m.name, markersLost:_*)
      moveTroops(m.name, "track", troopsLost)
      removeMilitiaFromCountry(m.name, militiaLost)
      hitsRemaining
    }
  }

  // Process the Jihadist civil war losses.
  // If the Jihadist is human then prompt for pieces to remove.
  // Return the number of unresolved hits
  def jihadistCivilWarLosses(m: MuslimCountry, hits: Int): Int = {
    if (hits == 0 || m.totalCells == 0)
      hits
    else {
      // Remove two cells per hit if any troops present or if "Advisors" marker present.
      val troopsOrAdvisors = m.totalTroops > 0 || m.hasMarker(Advisors)
      val expandedROE = lapsingEventInPlay(ExpandedROE)
      val multiplier    = (if (troopsOrAdvisors) 2 else 1) +
                          (if (expandedROE) 1 else 0)
      val losses        = hits * multiplier
      val unfulfilled   = (losses - m.totalCells) max 0
      val hitsRemaining =  (unfulfilled + multiplier - 1) / multiplier
      val desc = List(
        if (troopsOrAdvisors) Some("Troops/Advisors") else None,
        if (expandedROE) Some(tr"Expanded ROE") else None,
      ).flatten.mkString(", ")
      log()
      log(tr"$Jihadist must absorb ${amountOf(losses, "loss", Some("losses"))}")
      if (multiplier > 1)
        log(tr"$multiplier losses per hit [$desc]", Color.Info)

      val (cellsLost, sadr) = if (m.totalCells <= losses)
        (m.pieces.only(Cells), m.hasSadr)
      else if (isHuman(Jihadist))
        askCells(m.name, losses, sleeperFocus = false)
      else
        JihadistBot.chooseCellsToRemove(m.name, losses)

      removeCellsFromCountry(m.name, cellsLost, sadr, addCadre = true)
      hitsRemaining
    }
  }

  //  Perform Civil War attrition in the named country
  //
  //  Note:
  //  There is a special case here for Nigeria.
  //  Whenever Nigeria is an Ally and contains no cells, it converts
  //  to a Non-Muslim country.  If this happens, it will end the civil war.
  //  We must check for this after removing cell AND after any shift to Ally
  //  due to unfulfilled hits on the Jihadist.

  def civilWarAttrition(name: String, hamaOffensive: Boolean): Unit = {
    assert(game.getMuslim(name).civilWar, s"civilWarAttrition() called on non-Civil War country: $name")

    if (underTruce(name))
      log(tr"\nNo attrition in $name because it is under TRUCE.", Color.Info)
    else {
      val siegeOfMosul = lapsingEventInPlay(SiegeofMosul)
      val hamaOffensiveDisplay = if (hamaOffensive)
        tr" (Hama Offensive)"
      else
        ""
      // Get the fresh instance of the Muslim country
      val m = game.getMuslim(name)
      // If Siege of Mosul in play then cells are halved and (troops + militia)
      // are doubled
      val usPresence = List(
        if (m.pieces.militia > 0) Some(tr"${m.pieces.militia} militia") else None,
        if (m.numAdvisors > 0) Some(amountOf(m.numAdvisors, "Advisors marker")) else None,
        if (m.pieces.usTroops > 0) Some(amountOf(m.pieces.usTroops, "troop")) else None,
      ).flatten ::: m.troopsMarkers
      val jihadistPresence = List(
          if (m.pieces.totalCells > 0) Some(amountOf(m.pieces.totalCells, "cell")) else None,
          if (m.hasSadr) Some(tr"Sadr marker") else None,
      ).flatten
      val totalCells = if (siegeOfMosul) m.totalCells / 2 else m.totalCells
      val totalTroopsAndMilitia = if (siegeOfMosul) m.totalTroopsAndMilitia * 2 else m.totalTroopsAndMilitia
      val usPresenceString = usPresence match {
        case Nil => "none"
        case _ => usPresence.mkString(", ") + (
                    if (siegeOfMosul)
                      tr" [doubled] = $totalTroopsAndMilitia"
                    else
                      tr" = $totalTroopsAndMilitia"
                  )
      }
      val jihadistPresenceString = jihadistPresence match {
        case Nil => "none"
        case _ => jihadistPresence.mkString(", ") + (
                    if (siegeOfMosul)
                      tr" [halved] = $totalCells"
                    else
                      tr" = $totalCells"
                  )
      }

      log()
      log(tr"Attrition: $name$hamaOffensiveDisplay")
      log(separator())
      if (siegeOfMosul) {
        log(tr"Siege of Mosul is in effect: cells are halved, troops/militia are doubled", Color.Info)
      }
      log(tr"US presence: $usPresenceString")
      log(tr"Jihadist presence: $jihadistPresenceString")


      val jihadDie = getDieRoll(tr"Enter Jihadist attrition die roll for $name: ")
      val usDie = getDieRoll(tr"Enter US attrition die roll for $name: ")
      val jihadHits = totalCells / 6 + (if (jihadDie <= totalCells % 6) 1 else 0)
      val usHits    = totalTroopsAndMilitia / 6 + (if (usDie <= totalTroopsAndMilitia % 6) 1 else 0)

      if (totalCells > 0 || totalTroopsAndMilitia > 0) {
        if (totalTroopsAndMilitia > 0 && totalTroopsAndMilitia % 6 != 0)
          log(tr"\nUS die roll : $usDie")
        else if (totalTroopsAndMilitia > 0)
          log(tr"\nUS die roll : not necessary")

        if (totalCells > 0 && totalCells % 6 != 0)
          log(tr"Jihadist die roll: $jihadDie")
        else if (totalCells > 0)
          log(tr"Jihadist die roll: not necessary")

        log(tr"The US inflicts ${amountOf(usHits, "hit")} on the Jihadist")
        log(tr"\nThe Jihadist inflicts ${amountOf(jihadHits, "hit")} on the US")

        if (jihadHits + usHits > 0) {
          val unfulfilledJihadHits = usCivilWarLosses(m, jihadHits, hamaOffensive)
          val unfulfilledUSHits    = jihadistCivilWarLosses(m, usHits)

          //  Make sure the country (ie. Nigeria) is still a Non Muslim country
          if (game.isMuslim(name)) {
            val delta = unfulfilledJihadHits - unfulfilledUSHits
            if (delta == 0) {
              if (unfulfilledJihadHits != 0)
                log(tr"\nBoth sides have ${amountOf(unfulfilledJihadHits, "unfulfilled hit")}.  No further effects.")
            }
            else {
              log()
              if (unfulfilledJihadHits > 0)
                log(tr"${amountOf(unfulfilledJihadHits, "unfulfilled Jihadist hit")} against the US")
              if (unfulfilledUSHits > 0)
                log(tr"${amountOf(unfulfilledUSHits, "unfulfilled US hit")} against the Jihadist")
              if (delta > 0) {
                val (shifts, newAlign) = (delta, m.alignment) match {
                  case (_, Adversary) => (0, Adversary)
                  case (1, Ally)      => (1, Neutral)
                  case (_, Neutral)   => (1, Adversary)
                  case _              => (2, Adversary)
                }


                if (shifts > 0)
                  setAlignment(m.name, newAlign)

                val steps = delta - shifts
                if (steps > 0)
                  worsenGovernance(m.name, levels = steps, canShiftToIR = true)
              }
              else {
                // Shift toward Ally/Improve governance
                val (shifts, newAlign) = (-delta, m.alignment) match {
                  case (_, Ally)      => (0, Ally)
                  case (1, Adversary) => (1, Neutral)
                  case (_, Neutral)   => (1, Ally)
                  case _              => (2, Ally)
                }

                if (shifts > 0)
                  setAlignment(m.name, newAlign)

                //  Make sure the country (ie. Nigeria) is still a Non Muslim country
                //  It may have just shifted to Ally with no cells present!
                if (game.isMuslim(name)) {
                  val steps = -delta - shifts
                  if (steps > 0)
                    improveGovernance(m.name, steps, canShiftToGood = true)
                }
              }
            }
          }
        }
      }
    }
    pause()
  }

  def endTurnCivilWarAttrition(): Unit = {
    def civilWars = game.muslims.filter(_.civilWar)
    log()
    log(tr"Civil War Attrition")
    log(separator())
    if (civilWars.isEmpty) {
      log(tr"No countries in civil war")
      pause()
    }
    else {
      evaluateCaliphateChanges {  // This could affect the caliphate
        val totalAdvisors = civilWars.map(_.numAdvisors).sum
        // Add militia for any Advisors present
        if (civilWars.exists(_.numAdvisors > 0)) {
          log(tr"\nAdvisors")
          log(separator())
          if (game.militiaAvailable == 0) {
            log(tr"There are no available militia")
            pause()
          }
          else if (game.militiaAvailable >= totalAdvisors) {
            for (m <- civilWars; num = m.numAdvisors; if num > 0)
              addMilitiaToCountry(m.name, num)
            pause()
          }
          else {
            //  There are not enough available militia for all Advisors so
            //  ask where to place them.
            if (isHuman(US)) {
              var advisorMap: Map[String, Int] = civilWars
                .filter(_.numAdvisors > 0)
                .map(m => (m.name, m.numAdvisors)).toMap
              def nextMilita(numLeft: Int): Unit = if (numLeft > 0) {
                val unfulfilled = advisorMap.values.sum
                val target      = askCountry(tr"Place militia in which country: ", advisorMap.keys.toList.sorted)
                val numAdvisors = advisorMap(target)
                val maxNum      = numAdvisors min numLeft
                val num         = askInt(tr"Place how many militia in $target", 1, maxNum)
                addMilitiaToCountry(target, num)
                if (num == numAdvisors)
                  advisorMap -= target
                else
                  advisorMap += (target -> (numAdvisors - num))
                nextMilita(numLeft - num)

              }
              println(tr"\nThere are more Advisors markers than available militia")
              nextMilita(game.militiaAvailable)

            }
            else {
              def nextMilita(numLeft: Int, candidates: List[String]): Unit = if (numLeft > 0) {
                val target = USBot.deployToPriority(candidates).get
                val m = game.getMuslim(target)
                val num = m.numAdvisors min game.militiaAvailable
                addMilitiaToCountry(target, num)
                nextMilita(numLeft - num, candidates.filterNot(_ == target))
              }
              nextMilita(game.militiaAvailable, countryNames(civilWars.filter(_.numAdvisors > 0)))
              pause()
            }

          }

        }

        for (name <- civilWars.map(_.name))
          civilWarAttrition(name, hamaOffensive = false)
      }
    }
  }

  def performWarOfIdeas(name: String, ops: Int, ignoreGwotPenalty: Boolean = false): Unit = {
    game.getCountry(name) match {
      case m: MuslimCountry =>
        assert(!m.isAdversary, "Cannot do War of Ideas in Adversary country")
        assert(!(m.isGood && m.isAlly), "Cannot do War of Ideas in muslim Good Ally")
        addOpsTarget(name)
        log()
        testCountry(name)
        val tested = game.getMuslim(name)
        // It is possible that after testing the country, the player does not have enough Ops
        // to continue.  If the player has not already used their reserves, they may do so now.
        // The Bot will never do this.
        val usReserves = game.reserves.us
        val addReserves = if (ops < tested.governance && isHuman(US) && ops + usReserves >= tested.governance) {
          displayLine(tr"\n${opsString(ops)} is not enough to complete the War of Ideas in $name.", Color.Info)
          askYorN(tr"\nWould you like to expend your reserves of ${opsString(usReserves)}? (y/n) ")
        }
        else
          false

        val totalOps = if (addReserves) {
          log(tr"\n$US player expends their reserves of ${opsString(usReserves)}", Color.Info)
          game = game.copy(reserves = game.reserves.copy(us = 0))
          ops + usReserves
        }
        else
          ops

        if (totalOps < tested.governance) {
          log(tr"Not enough Ops to complete War of Ideas in $name")
        }
        else {
          log(tr"$US performs War of Ideas in $name")
          log(separator())
          val die = getDieRoll(tr"Enter WoI die roll for $name: ", Some(US))
          log(tr"Die roll: $die")
          val modRoll = modifyWoiRoll(die, tested, ignoreGwotPenalty)
          if (modRoll <= 4) {
            log(tr"Failure")
            log(tr"$name remains ${govToString(tested.governance)} ${tested.alignment}", Color.MapPieces)
            if (modRoll == 4 && tested.aidMarkers == 0)
              addAidMarker(name)
          }
          else if (tested.isNeutral) {
            log(tr"Success")
            setAlignment(name, Ally)
          }
          else {
            log(tr"Success")
            improveGovernance(name, 1, canShiftToGood = true)
          }
        }

      case n: NonMuslimCountry if n.iranSpecialCase => println(tr"Cannot do War of Ideas in Iran")
      case n: NonMuslimCountry =>
        log()
        log(tr"$US performs War of Ideas in $name")
        log(separator())
        val die = getDieRoll(tr"Enter WoI die roll for $name: ", Some(US))
        val newPosture = if (die > 4) Hard else Soft
        game = game.updateCountry(n.copy(postureValue = newPosture))
        log(tr"Die roll: $die")
        if (newPosture == n.posture)
          log(tr"Posture of $name remains $newPosture", Color.MapPieces)
        else
          log(tr"Change posture of $name from ${n.posture} to $newPosture", Color.MapPieces)
        if (newPosture == game.usPosture) {
          log(tr"Increase US prestige by 1 (New posture matches US posture)")
          increasePrestige(1)
        }
        logWorldPosture()
    }
  }

  // • Deploy at least six troops into the country.
  // • Place a green Regime Change marker on them (4.8.2).
  // • Roll its Governance on the Country Tests table.
  // • Shift its Alignment to Ally.
  // • Shift any Sleeper cells there to Active (4.7.4.1).
  // • Roll Prestige
  def performRegimeChange(source: String, dest: String, numTroops: Int): Unit = {
    evaluateCaliphateChanges {
      log()
      moveTroops(source, dest, numTroops)
      val m = game.getMuslim(dest)
      val die = getDieRoll(tr"Enter governance die roll for $dest: ", Some(US))
      log(tr"Governance die roll: $die")
      val newGov = if (die < 5) Poor else Fair
      addOpsTarget(dest)
      val updatedPieces = m.pieces
        .add(m.pieces.sleeperCells, ActiveCells)
        .set(0, SleeperCells)

      game = game.updateCountry(m.copy(
        governance   = newGov,
        alignment    = Ally,
        regimeChange = GreenRegimeChange,
        pieces       = updatedPieces
      ))

      if (newGov == Fair)
        addTestedOrImprovedToFairOrGood(dest)
      log(tr"Place a green regime change marker in $dest", Color.MapPieces)
      log(tr"Set governance of ${m.name} ${govToString(newGov)}", Color.MapPieces)
      log(tr"Set alignment of ${m.name} Ally", Color.MapPieces)
      rollPrestige()
      endCivilWar(dest)  // Can't have civil war in regime change performed due to event, etc.
      if (dest == Iraq)
        removeEventMarkersFromCountry(Iraq, IraqiWMD)
      if (dest == Libya)
        removeEventMarkersFromCountry(Libya, LibyanWMD)
    }

    logSummary(game.scoringSummary)
  }

  // • Deploy any number troops out of the Regime Change country (regardless of cells present).
  // • Remove any Aid markers there.
  // • Place a Besieged Regime marker there (if there is not one already).
  // • Roll Prestige.
  def performWithdraw(source: String, dest: String, numTroops: Int): Unit = {
    log()
    addOpsTarget(dest)
    moveTroops(source, dest, numTroops)
    val m = game.getMuslim(source)
    if (m.aidMarkers > 0)
      log(if (m.aidMarkers > 1) tr"Remove aid markers from ${m.name}" else tr"Remove aid marker from ${m.name}", Color.MapPieces)
    if (!m.besiegedRegime)
      log(tr"Add besieged regime marker to ${m.name}", Color.MapPieces)
    game = game.updateCountry(m.copy(aidMarkers = 0,besiegedRegime = true))
    rollPrestige()
  }

  def performDisrupt(target: String): Unit = {
    val AlAnbarTargets = Set(Iraq, Syria)
    val bumpPrestige = game.getCountry(target).disruptAffectsPrestige
    testCountry(target)  // It is possible that the country was reverted to untested by an event.
    addOpsTarget(target)
    addDisruptedTarget(target)
    if (globalEventInPlay(AlAnbar) && AlAnbarTargets(target))
      log(tr"Disrupt removes only 1 cell [$AlAnbar]", Color.Event)

    game.disruptLosses(target) match {
      case Some(Left(numCells)) =>
        val cells = if (isHuman(US))
          askCellsNotSadr(target, numCells, sleeperFocus = false)
        else
          USBot.chooseCellsToDisrupt(target, numCells)
        flipSleeperCells(target, cells.sleeperCells)
        removeCellsFromCountry(target, cells.only(ActiveCells), false, addCadre = true)
      case Some(Right(_)) =>
        removeCadresFromCountry(target, 1)
      case None =>
        throw new IllegalStateException(s"performDisrupt(): $target has no cells or cadre")
    }
    if (bumpPrestige && game.usResolve(Adept)) {
      log(tr"$US Bot with Adept resolve disrupt increases prestige by 2")
      increasePrestige(2)
    }
    else if (bumpPrestige)
      increasePrestige(1)
  }

  def performAlert(countryName: String, plotOnMap: PlotOnMap): Unit = {
    addOpsTarget(countryName)
    testCountry(countryName)  // It is possible that the country was reverted to untested by an event.
    val c = game.getCountry(countryName)
    assert(c.plots contains plotOnMap, s"performAlert(): $countryName does not contain $plotOnMap")

    val plot = plotOnMap.plot
    val prestigeDelta = if (plot == PlotWMD) 1 else 0
    val i = c.plots.indexOf(plotOnMap)
    val remaining = c.plots.take(i) ::: c.plots.drop(i + 1)
    val updated = c match {
      case m: MuslimCountry    => game = game.updateCountry(m.copy(plots = remaining))
      case n: NonMuslimCountry => game = game.updateCountry(n.copy(plots = remaining))
    }
    if (plot == PlotWMD) {
      val updatedPlots = game.plotData.copy(removedPlots = plot :: game.removedPlots)
      game = game.copy(plotData = updatedPlots)
      log(tr"$plot alerted in $countryName, remove it from the game.", Color.MapPieces)
      if (game.useExpansionRules) {
        log(tr"Increase prestige 1 (alerting WMD plot)")
        increasePrestige(1)
      }
    }
    else if (game.useExpansionRules) {
      val updatedPlots = game.plotData.copy(resolvedPlots = plot :: game.resolvedPlots)
      game = game.copy(plotData = updatedPlots)
      log(tr"$plot alerted in $countryName, move it to the resolved plots box.", Color.MapPieces)
    }
    else {
      val updatedPlots = game.plotData.copy(availablePlots = plot :: game.availablePlots)
      game = game.copy(plotData = updatedPlots)
      log(tr"$plot alerted in $countryName, move it to the available plots box.", Color.MapPieces)
    }
  }


  case class TravelAttempt(from: String, to: String, active: Boolean)

  // Return a list of (Destination, success)
  def performTravels(attempts: List[TravelAttempt]): List[(String, Boolean)] = {
    def handleResult(success: Boolean, from: String, to: String, active: Boolean): Boolean = {
      if (success) {
        // We may have had to roll for adjacent travel or travel within a Schengen country
        // if Islamic Maghreb event is in play
        if (from == to) {
          if (active)
            hideActiveCells(to, 1)
          else
            log(tr"Travelling a sleeper cell within the same country has no further effect", Color.MapPieces)
        }
        else
          moveCellsBetweenCountries(from, to, 1, active, forTravel = true)
      }
      else if (active)
        removeCellsFromCountry(from, Pieces(activeCells = 1), false, addCadre = false)
      else
        removeCellsFromCountry(from, Pieces(sleeperCells = 1), false, addCadre = false)
      success
    }

    attempts match {
      case Nil => Nil
      case TravelAttempt(from, to, active) :: remaining =>
        log()
        log(tr"Attempt travel from $from to $to")
        log(separator())
        testCountry(to)
        addOpsTarget(to)
        val success = if (travelIsAutomatic(from, to)) {
          val qatari = if (globalEventInPlay(QatariCrisis) &&
                           !game.getCountry(to).isIslamistRule && // Would be automatic anyway
                           qatariCrisisAdjacencyMap.contains(from) &&
                           qatariCrisisAdjacencyMap.contains(to))

             tr" [$QatariCrisis]"
          else
            ""

          log(tr"Travel from $from to $to succeeds automatically$qatari")
          handleResult(true, from, to, active)
        }
        else {
          val die = getDieRoll(tr"Enter travel die roll: ", Some(Jihadist))
          log(tr"Die roll: $die")
          val modRoll = if (game.isTrainingCamp(from)) {
            log(tr"-1 Travelling from Training Camps")
            log(tr"Modified roll: ${die - 1}")
            die - 1
          }
          else
            die
          val success = modRoll <= game.getCountry(to).governance
          log(if (success) tr"Success" else tr"Failure")
          handleResult(success, from, to, active)
        }
        (to, success) :: performTravels(remaining)
    }
  }


  case class PlotAttempt(name: String, active: Boolean)

  // NOTE: The ops parameter is used to determine which type of Plots
  //       are available for selection.
  // BUT : The Bot ignores this and simply selects at random
  //       among all available plots.
  // Returns the number of attempts actually made as it is possible
  // that we run out of available plots.
  def performPlots(ops: Int, attempts: List[PlotAttempt]): Int = {
    attempts match {
      case Nil => 0
      case _ if game.availablePlots.isEmpty =>
        log(tr"There are no more available plots")
        0
      case PlotAttempt(name, active) :: remaining =>
        log()
        log(tr"Plot attempt in $name")
        log(separator())
        testCountry(name)  // It is possible that the country was reverted to untested by an event.
        if (active)
          log(tr"Using an already active cell")
        else
          flipSleeperCells(name, 1)
        val die = getDieRoll(tr"Enter plot die roll: ", Some(Jihadist))
        log(tr"Die roll: $die")
        val success = die <= game.getCountry(name).governance
        log(if (success) tr"Success" else tr"Failure")

        if (success) {
          // Ask the user which plot to place.  The Bot takes a random plot regardless of ops spent.
          val plots = if (isHuman(Jihadist))
            askAvailablePlots(1, ops)
          else if (game.jihadistIdeology(Attractive)) {
            log(tr"$Jihadist Bot with Attractive Ideology places two plots")
            JihadistBot.selectPlotMarkers(name, 2, game.availablePlots)
          }
          else
            JihadistBot.selectPlotMarkers(name, 1, game.availablePlots)

          for (plot <- plots)
            addAvailablePlotToCountry(name, plot)
        }

        1 + performPlots(ops, remaining)
    }
  }

  def showPlots(plots: Vector[Plot]): Unit = {
    @tailrec def showNext(list: List[Plot], index: Int): Unit = list match {
      case Nil =>
      case plot :: rest =>
        println(tr"$index) ${plot.name}")
        showNext(rest, index + 1)
    }
    showNext(plots.toList, 1)
  }

  // Some event allow Jihad rolls even when there are no cells present, ignoring failed rolls.
  // In these cases, all of the cells in the JihadTarget may not actually be present in the
  // country and a treated as phantom cells.
  case class JihadTarget(
    name: String,
    major: Boolean,
    cells: Pieces,
    sadr: Boolean,
    phantoms: Int = 0,
    ignoreFailures: Boolean = false)

  // Perform Jihads on the given targets.
  // Return a List of (name, successes, success with Sadr) to indicate the number of success achieved in
  // each target.
  def performJihads(targets: List[JihadTarget]): List[(String, Int, Boolean)] = {
    targets match {
      case Nil => Nil
      case JihadTarget(name, major, cells, sadr, phantoms, ignoreFailures)::remaining =>
        val m = game.getMuslim(name)
        val jihad = if (major) tr"Major Jihad" else "Jihad"
        assert(!m.isIslamistRule, s"Cannot perform $jihad in Islamist Rule country")
        assert(!(major && m.isGood), s"Cannot perform $jihad in country with Good governance")
        val numAttempts = cells.total + phantoms + (if (sadr) 1 else 0)
        log()
        log(tr"Conduct $jihad in $name")
        log(separator())
        testCountry(name)  // It is possible that the country was reverted to untested by an event.
        if (major) {
          val failureMsg = if (ignoreFailures)
            tr", ignoring failures"
          else
            ""
          log(tr"Rolling ${diceString(numAttempts)}$failureMsg")
          flipAllSleepersCells(name)
        }
        else {
          val disp = new ListBuffer[String]
          if (cells.has(ActiveCells))
            disp += amtPiece(cells.activeCells, ActiveCells)
          if (cells.has(SleeperCells))
            disp += amtPiece(cells.sleeperCells, SleeperCells)
          if (sadr)
            disp += "Sadr"

          val usingMsg = if (disp.nonEmpty)
            tr", using ${disp.mkString(", ")}"
          else
            ""
          val failureMsg = if (ignoreFailures)
            tr", ignoring failures"
          else
            ""
          log(tr"Rolling ${diceString(numAttempts)}$usingMsg$failureMsg")
          if (cells.sleeperCells > 0)
            flipSleeperCells(name, cells.sleeperCells)
        }

        def nextAttempt(num: Int): Int = num match {
          case n if n <= numAttempts =>
            val ord = if (numAttempts == 1) "" else s"${ordinal(num)} "
            val die = getDieRoll(tr"Enter ${ord}Jihad die roll: ", Some(Jihadist))
            log(tr"\n${ord}Die roll: $die")
            val modRoll = modifyJihadRoll(die, m, major)
            val result  = modRoll <= m.governance
            log(if (result) tr"Success" else tr"Failure")
            (if (result) 1 else 0) + nextAttempt(num + 1)
          case _ => 0  // No more attempts
        }
        val successes = nextAttempt(1)
        val failures  = numAttempts - successes
        val sadrSuccess = sadr && successes > 0  // Sadr is last to fail!
        val sadrFailure = sadr && failures == numAttempts
        val majorSuccess = major && (
          (m.isPoor && (successes  > 1 || (successes == 1 && m.besiegedRegime))) ||
          (m.isFair && (successes == 3 || (successes == 2 && m.besiegedRegime)))
        )
        log()
        if (major)
          log(tr"Major Jihad ${if (majorSuccess) tr"succeeds" else tr"fails"}")
        // Remove one active cell for each failure
        if (!ignoreFailures) {
          val actives = Pieces(activeCells = if (sadrFailure) failures -1 else failures)
          removeCellsFromCountry(name, actives, sadrFailure, addCadre = false)
        }
        // Remove 1 aid marker for each successful die roll
        removeAidMarker(name, successes min m.aidMarkers)
        worsenGovernance(name, levels = successes, canShiftToIR = majorSuccess)
        // A major jihad failure rolling 3 dice in a country that was
        // already at Poor governance before the operation began will
        // add a besieged regime marker and shift alignment toward ally
        if (major && !majorSuccess && m.governance == Poor && numAttempts == 3) {
          addBesiegedRegimeMarker(name)
          shiftAlignmentLeft(name)
        }
        (name, successes, sadrSuccess) :: performJihads(remaining)
    }
  }


  def performCardEvent(card: Card, role: Role, triggered: Boolean = false): Boolean = {
    if (!card.autoTrigger && lapsingEventInPlay(FakeNews)) {
      log(tr"\n%s event \"%s\" is cancelled by \"Fake News\"".format(card.association, card.cardName), Color.Event)
      removeLapsingEvent(FakeNews)
      false  // Event was cancelled
    }
    else if (!card.autoTrigger && triggered && !card.eventConditionsMet(role)) {
      log(tr"\n%s event \"%s\" does not trigger. The event conditions are not satisfied. ".format(card.association, card.cardName))
      false
    }
    else {
      if (card.autoTrigger)
        log(tr"\n%s automatic event \"%s\" triggers".format(card.association, card.cardName))
      else if (triggered)
        log(tr"\n%s event \"%s\" triggers".format(card.association, card.cardName))
      else
        log(tr"\n%s executes the \"%s\" event".format(role, card.cardName))
      log(separator())
      card.executeEvent(role)

      if (card.markLapsingAfterExecutingEvent(role)) {
        val OilPriceSpikeCards = Set(117, 118, 236)
        putCardInLapsingBox(card.number)
        if (OilPriceSpikeCards(card.number))
          checkAutomaticVictory(Some(role))
      }
      else if (card.removeAfterExecutingEvent(role))
        removeCardFromGame(card.number)
      true
    }
  }

  var _ignoreDiscardAtEndOfTurn = false
  // Used by Boko Haram event
  def setIgnoreDiscardAtEndOfTurn(value: Boolean): Unit = {
    _ignoreDiscardAtEndOfTurn = value
  }

  def ignoreDiscardAtEndOfTurn() = _ignoreDiscardAtEndOfTurn

  def addCardToDiscardPile(cardNumber: Int): Unit = {
    if (cardNumber == CriticalMiddle) {
      log(tr"\nIMPORTANT!", Color.Event)
      log(tr"Place the \"Critical Middle\" card in the approximate middle of the draw pile.", Color.Event)
    }
    else {
      log(tr"\nPut %s in the discard pile".format(deck(cardNumber).numAndName), Color.Event)
      game = game.copy(cardsDiscarded = cardNumber :: game.cardsDiscarded)
    }
  }

  def removeCardFromGame(cardNumber: Int): Unit = {
    log(tr"\nRemove %s from the game".format(deck(cardNumber).numAndName), Color.Event)
    game = game.copy(cardsRemoved = cardNumber :: game.cardsRemoved)
  }

  def putCardInLapsingBox(cardNumber: Int): Unit = {
    log(tr"\nPut %s in the lapsing box".format(deck(cardNumber).numAndName), Color.Event)
    game = game.copy(eventsLapsing = LapsingEntry(cardNumber) :: game.eventsLapsing)
  }

  def cardDrawnFromFirstPlotBox(cardNumber: Int): Unit = {
    log(tr"\n%s drawn from the 1st Plot box".format(deck(cardNumber).numAndName), Color.Event)
    log(tr"Place an inuse marker in the first plot box.", Color.Event)
    // Card number of zero used for 1st Plot marker
    game = game.copy(firstPlotEntry = Some(LapsingEntry(0, discarded = true)))
  }

  // Prestige roll used
  //   After regime change, withdraw, unblocked plot in the US, or by event.
  def rollPrestige(): Unit = {
    log(tr"\nRoll Prestige...", Color.Info)
    log(separator(), Color.Info)
    val dirDie = getDieRoll(tr"Enter die roll for prestige change direction: ")
    val shiftDice   = List(
      getDieRoll(tr"Enter 1st die roll for prestige change value: "),
      getDieRoll(tr"Enter 2nd die roll for prestige change value: ")
    )
    val shiftAmount = shiftDice.min
    val drm = if (game.gwotPenalty > 0) -1 else 0
    val increase = (dirDie + drm >= 5)

    log(tr"Direction roll: $dirDie")
    if (game.gwotPenalty > 0) {
      log(tr"-1: GWOT penalty is not zero")
      log(tr"Modified roll: ${dirDie - 1}")
    }
    log(tr"Rolls for shift amount: ${shiftDice.head} and ${shiftDice.last} (lowest value is used)")
    if (increase)
      increasePrestige(shiftAmount)
    else
      decreasePrestige(shiftAmount)
  }

  // Note: The caller is responsible for handling convergence and the possible
  //       displacement of the caliphate capital.
  def improveGovernance(name: String, levels: Int, canShiftToGood: Boolean, convergenceOK: Boolean = true): Unit = {
    if (levels > 0) {
      val m = game.getMuslim(name)
      assert(!m.isGood, s"improveGovernance() called on Good country - $name")
      val minGov = if (canShiftToGood) Good else Fair
      val newGov = (m.governance - levels) max minGov
      val delta  = m.governance - newGov
      if (delta == 0)
        log(tr"The governance of $name remains ${govToString(m.governance)}", Color.MapPieces)
      else {
        if (newGov == Good) {
          // Note: "Training Camps" marker is handle specially.
          log(tr"Improve governance of $name to ${govToString(newGov)}", Color.MapPieces)
          if (m.besiegedRegime) log(tr"Remove besieged regime marker from $name", Color.MapPieces)
          if (m.aidMarkers > 0) log(tr"Remove ${amountOf(m.aidMarkers, "aid marker")} from $name", Color.MapPieces)
          if (m.awakening > 0 ) log(tr"Remove ${amountOf(m.awakening, "awakening marker")} from $name", Color.MapPieces)
          if (m.reaction > 0  ) log(tr"Remove ${amountOf(m.reaction, "reaction marker")} from $name", Color.MapPieces)
          if (m.pieces.militia > 0   ) log(tr"Remove ${m.pieces.militia} militia from $name", Color.MapPieces)

          evaluateCaliphateChanges {
            val improved = m.copy(
              governance = Good,
              awakening = 0,
              reaction = 0,
              aidMarkers = 0,
              pieces = m.pieces.set(0, Militia),
              besiegedRegime = false)
            game = game.updateCountry(improved)
            removeTrainingCamp_?(name)
            endRegimeChange(name)
            endCivilWar(name)
          }
          if (convergenceOK)
            performConvergence(forCountry = name, awakening = true)
        }
        else {
          log(tr"Improve the governance of $name to ${govToString(newGov)}", Color.MapPieces)
          if (m.awakening > 0)
            log(tr"Remove ${amountOf(delta min m.awakening, "awakening marker")} from $name", Color.MapPieces)
          val improved = m.copy(
              governance = newGov,
              awakening  = (m.awakening - delta) max 0 // Remove one awakening for each level actually improved
          )
          evaluateCaliphateChanges {
            game = game.updateCountry(improved)
          }
        }

        if (newGov == Good || newGov == Fair)
          addTestedOrImprovedToFairOrGood(name)

        if (newGov == Good) {
          logSummary(game.scoringSummary)
          log()
          checkAutomaticVictory() // Will Exit game if auto victory has been achieved
        }
      }
    }
  }

  // Degrade the governance of the given country and log the results.
  // Note: The caller is responsible for handling convergence!
  def worsenGovernance(name: String, levels: Int, canShiftToIR: Boolean, convergenceOK: Boolean = true): Unit = {
    if (levels > 0) {
      val m = game.getMuslim(name)
      assert(!m.isIslamistRule, s"worsenGovernance() called on Islamist Rule country - $name")
      val maxGov = if (canShiftToIR) IslamistRule else Poor
      val newGov = (m.governance + levels) min maxGov
      val delta  = newGov - m.governance
      if (delta == 0)
        log(tr"The governance of $name remains ${govToString(m.governance)}", Color.MapPieces)
      else {
        if (newGov == IslamistRule) {
          log(tr"Set governance of $name to ${govToString(newGov)}", Color.MapPieces)
          increaseFunding(m.resourceValue)
          if (m.totalTroopsThatAffectPrestige > 0) {
            log(tr"Set US prestige to 1 (troops present)", Color.MapMarker)
            game = game.copy(prestige = 1)
          }
          // Always remove aid when degraded to IR
          if (m.besiegedRegime) log(tr"Remove besieged regime marker from $name", Color.MapPieces)
          if (m.aidMarkers > 0) log(tr"Remove ${amountOf(m.aidMarkers, "aid marker")} from $name", Color.MapPieces)
          if (m.awakening > 0 ) log(tr"Remove ${amountOf(m.awakening, "awakening marker")} from $name", Color.MapPieces)
          if (m.reaction > 0  ) log(tr"Remove ${amountOf(m.reaction, "reaction marker")} from $name", Color.MapPieces)
          if (m.pieces.militia > 0   ) log(tr"Remove ${m.pieces.militia} militia from $name", Color.MapPieces)
          // When a country becomes IR, any plots in the country remain
          val degraded = m.copy(
            governance = IslamistRule,
            alignment = Adversary,
            awakening = 0,
            reaction = 0,
            aidMarkers = 0,
            pieces = m.pieces.set(0, Militia),
            besiegedRegime = false)
          evaluateCaliphateChanges {
            game = game.updateCountry(degraded)
            endRegimeChange(name)
            endCivilWar(name)
          }
          moveWMDCacheToAvailable(name, m.wmdCache)
          removeAllAdvisorsFromCountry(name) // Country becomes Adversary
          if (convergenceOK)
            performConvergence(forCountry = name, awakening = false)
          checkAutomaticVictory() // Will Exit game if auto victory has been achieved
          logSummary(game.scoringSummary)
          log()
        }
        else {
          log(tr"Degrade the governance of $name to ${govToString(newGov)}", Color.MapPieces)
          if (m.reaction > 0)
            log(tr"Remove ${amountOf(delta min m.reaction, "reaction marker")} from $name", Color.MapPieces)
          // Remove One reaction for each level actually degraded
          val degraded = m.copy(governance = newGov, reaction = (m.reaction - delta)  max 0)
          evaluateCaliphateChanges {
            game = game.updateCountry(degraded)
          }
        }
      }
    }
  }

  def setGovernance(name: String, gov: Int, alignment: Option[String] = None): Unit = {
    val m = game getMuslim name
    if (m.isUntested) {
      val align = alignment getOrElse Neutral
      game = game.updateCountry(m.copy(governance = gov, alignment = align))
      log(tr"Set $name to ${govToString(gov)} $align", Color.MapPieces)
    }
    else {
      // Use the improveGovernance/degradeGovernance functions to make sure
      // all the details are covered such as ending civil war, etc.
      val govDelta = m.governance - gov
      if (govDelta > 0)
        improveGovernance(name, govDelta, canShiftToGood = true)
      else if (govDelta < 0)
        worsenGovernance(name, -govDelta, canShiftToIR = true)

      alignment foreach { align => setAlignment(name, align) }
    }
  }

  def setAlignment(name: String, newAlign: String): Unit = {
    var m = game.getMuslim(name)
    if (m.isUntested || m.alignment != newAlign) {
      log(tr"Set the alignment of $name to $newAlign", Color.MapPieces)
      game = game.updateCountry(m.copy(alignment = newAlign))
      if (name == Iran && newAlign != Adversary && (game.getCountry(Iran).hasMarker(TradeEmbargoJihadist))) {
        removeEventMarkersFromCountry(Iran, TradeEmbargoJihadist)
        log(tr"Iran may resume oil exports", Color.Event)
      }
      else if (name == Iran && newAlign != Adversary && (game.getCountry(Iran).hasMarker(TradeEmbargoUS))) {
        removeEventMarkersFromCountry(Iran, TradeEmbargoUS)
      }

      //  Setting a country to Ally could disrupt the Tehran Beirut Land Corridor
      checkTehranBeirutLandCorridor()

      if (newAlign == Adversary)
        removeAllAdvisorsFromCountry(name)

      if (name == Nigeria)
        makeNigeriaNonMuslim_?() // rule 11.3.3.3
    }
  }

  def shiftAlignmentLeft(name: String): Unit = {
    var m = game.getMuslim(name)
    m.alignment match {
      case Adversary => setAlignment(name, Neutral)
      case Neutral   => setAlignment(name, Ally)
      case _         => log(tr"The alignment of $name remains ${m.alignment}", Color.MapPieces)
    }
  }

  def shiftAlignmentRight(name: String): Unit = {
    var m = game.getMuslim(name)
    m.alignment match {
      case Ally    => setAlignment(name, Neutral)
      case Neutral => setAlignment(name, Adversary)
      case _       => log(tr"The alignment of $name remains ${m.alignment}", Color.MapPieces)
    }
  }

  // Remove all markers from the country (except any wmd cache)
  // and make it untested.
  def setCountryToUntested(name: String): Unit = {
    log(tr"Revert $name to an untested country", Color.Event)
    log(separator())
    if (game isMuslim name) {
      val m = game.getMuslim(name)
      removeCellsFromCountry(name, m.pieces.only(Cells), true, addCadre = false)
      removeCadresFromCountry(name, 1)
      moveTroops(name, "track", m.pieces.usTroops)
      removeMilitiaFromCountry(name, m.pieces.militia)
      for (p <- m.plots)
        removePlotFromCountry(name, p, toAvailable = true)
      removeEventMarkersFromCountry(name, m.markers:_*)
      removeBesiegedRegimeMarker(name)
      removeAidMarker(name, m.aidMarkers)
      removeAwakeningMarker(name, m.awakening)
      removeReactionMarker(name, m.reaction)
      evaluateCaliphateChanges {
        endRegimeChange(name)
        endCivilWar(name)
        game = game.updateCountry(game.getMuslim(name).copy(governance = GovernanceUntested))
        log(tr"Remove the ${govToString(m.governance)} governance marker from $name", Color.MapPieces)
      }
    }
    else {
      val n = game.getNonMuslim(name)
      removeCellsFromCountry(name, n.pieces.only(Cells), true, addCadre = false)
      removeCadresFromCountry(name, 1)
      moveTroops(name, "track", n.pieces.usTroops)
      for (p <- n.plots)
        removePlotFromCountry(name, p, toAvailable = true)
      removeEventMarkersFromCountry(name, n.markers:_*)
      game = game.updateCountry(game.getNonMuslim(name).copy(postureValue = PostureUntested))
      log(tr"Remove the ${n.posture} posture marker from $name", Color.MapPieces)
      logWorldPosture()
    }
  }

  def setCountryPosture(name: String, newPosture: String): Unit = {
    val n = game.getNonMuslim(name)
    assert(n.canChangePosture, s"Cannot set posture in $name")
    if (n.posture == newPosture)
      log(tr"The posture of $name remains $newPosture", Color.MapPieces)
    else {
      game = game.updateCountry(n.copy(postureValue = newPosture))
      log(tr"Set posture of $name to $newPosture", Color.MapPieces)
      logWorldPosture()
    }
  }

  def isIranSpecialCase = game.getCountry(Iran) match {
    case n: NonMuslimCountry if n.iranSpecialCase => true
    case _ => false
  }

  def flipIranToShiaMixMuslim(): Unit = {
    // See Event Instructions table
    log(tr"\nFlip Iran country mat to its Shia-Mix Muslim side", Color.Event)
    log(tr"Set Iran to Fair Adversary", Color.MapPieces)
    val iran = game.getNonMuslim(Iran)
    game = game.updateCountry(DefaultMuslimIran.copy(
      pieces       = iran.pieces,
      cadres       = iran.cadres,
      plots        = iran.plots,
      markers      = iran.markers,
      wmdCache     = iran.wmdCache
    ))
  }

  //  Used to enforce the Tehran Beirut Corridor
  //  event. Card #319
  def tehranBeirutLandCorridorSatisfied = {
    val tehranBeirutCandidate = (name: String) => name match {
      case Iran if isIranSpecialCase => true
      case _ =>
        val m = game.getMuslim(name)
        !(m.isUntested || m.isAlly || m.civilWar)
    }

    List(Iran, Syria, Lebanon).forall(tehranBeirutCandidate) &&
    List(Iraq, Turkey).exists(tehranBeirutCandidate)
  }

  //  Check to see if the Tehran Beirut Land Corridor has been disrupted.
  def checkTehranBeirutLandCorridor(): Unit = {
    if (countryEventInPlay(Iran, TehranBeirutLandCorridor) && !tehranBeirutLandCorridorSatisfied) {
      log(tr"The $TehranBeirutLandCorridor has been disrupted.", Color.Event)
      log(tr"Iran is now a 2 Resource country again.", Color.Event)
      removeEventMarkersFromCountry(Iran, TehranBeirutLandCorridor)
    }
  }

  def countryEventInPlay(countryName: String, marker: CountryMarker) =
    game.getCountry(countryName).hasMarker(marker)

  def countryEventNotInPlay(countryName: String, marker: CountryMarker) =
    !(countryEventInPlay(countryName, marker))

  def countryEventInPlayAnywhere(marker: CountryMarker) =
    game.countries.exists(c => countryEventInPlay(c.name, marker))

  def globalEventInPlay(marker: GlobalMarker) = game.markers.contains(marker)
  def globalEventNotInPlay(marker: GlobalMarker) = !globalEventInPlay(marker)

  def lapsingEventInPlay(cardNum: Int)    = game.eventIsLapsing(cardNum)
  def lapsingEventNotInPlay(cardNum: Int) = !lapsingEventInPlay(cardNum)

  def addGlobalEventMarker(marker: GlobalMarker): Unit = {
    if (globalEventNotInPlay(marker)) {
      game = game.addMarker(marker)
      log(tr"""Place "$marker" marker in the Events In Play box""", Color.MapMarker)
    }
  }

  def removeGlobalEventMarker(marker: GlobalMarker): Unit = {
    if (globalEventInPlay(marker)) {
      val priorGameState = game
      game = game.removeMarker(marker)

      // Handle any board state changes caused by the
      // marker removal
      if (marker == SouthChinaSeaCrisis) {
        // Move troops from out of play to track when
        // South China Seas Crisis marker is removed.
        log(tr"\nSouth China Seas Crisis ends", Color.Event)
        moveOfMapTroopsToTrack(2)
      }
      else if (marker == Sequestration) {
        log(tr"Sequestration ends", Color.Event)
        moveOfMapTroopsToTrack(3)
      }

      log(tr"""Remove "$marker" marker from the Events In Play box""", Color.MapMarker)
      logExtraCellCapacityChange(priorGameState)
    }
  }

  def trumpTweetsON: Boolean = globalEventInPlay(TrumpTweetsON)

  def setTrumpTweetsON(): Unit = if (!trumpTweetsON) {
    if (globalEventInPlay(TrumpTweetsOFF)) {
      game = game.removeMarker(TrumpTweetsOFF).addMarker(TrumpTweetsON)
      log(tr"""Flip the "Trump Tweets" marker to ON""", Color.FlipPieces)
    }
    else
      addGlobalEventMarker(TrumpTweetsON)
  }

  def setTrumpTweetsOFF(): Unit = if (trumpTweetsON) {
    game = game.removeMarker(TrumpTweetsON).addMarker(TrumpTweetsOFF)
    log(tr"""Flip the "Trump Tweets" marker to OFF""", Color.FlipPieces)
  }

  def addEventMarkersToCountry(countryName: String, markers: CountryMarker*): Unit = {
    for (marker <- markers) {
      val c = game.getCountry(countryName)
      if (!(c.hasMarker(marker))) {
        log(tr"""Place "$marker" marker in $countryName""", Color.MapMarker)
        c match {
          case m: MuslimCountry    => game = game.updateCountry(m.addMarkers(marker))
          case n: NonMuslimCountry => game = game.updateCountry(n.addMarkers(marker))
        }
      }
    }
  }


  def removeEventMarkersFromCountry(countryName: String, markers: CountryMarker*): Unit = {
    for (marker <- markers) {
      val c = game.getCountry(countryName)
      if (c.hasMarker(marker)) {
        log(tr"""Remove "$marker" marker from $countryName""", Color.MapMarker)
        c match {
          case m: MuslimCountry    => game = game.updateCountry(m.removeMarkers(marker))
          case n: NonMuslimCountry => game = game.updateCountry(n.removeMarkers(marker))
        }
      }
    }
  }

  def removeCountryEventMarkerAnywhere(marker: CountryMarker): Unit = {
     game.countries
      .filter(c => countryEventInPlay(c.name, marker))
      .foreach(c => removeEventMarkersFromCountry(c.name, marker))
  }

  // A country can have more than one Advisors counter
  // so we cannot call addEventMarkersToCountry() as it
  // only adds a marker if it is not already present.
  def addAdvisorsToCountry(countryName: String): Unit = if (game.isMuslim(countryName)) {
    val m = game.getMuslim(countryName)
    log(tr"""Place "$Advisors" marker in $countryName""", Color.MapPieces)
    game = game.updateCountry(m.addMarkers(Advisors))
  }

  def removeAllAdvisorsFromCountry(countryName: String): Unit = {
    if (game.isMuslim(countryName)) {
      var m = game.getMuslim(countryName)
      val advisors = List.fill(m.numAdvisors)(Advisors)
      removeEventMarkersFromCountry(countryName, advisors:_*)
    }
  }

  // Set up the extra cells for Training Camps/al-Baghdadi
  // It is caller's responsibility to avoid calling this
  // if the when the other event (Training Camp/al-Baghdadi) is still in play.
  def playExtraCellsEvent(event: EventMarker, targetCountry: String = ""): Unit = {

    val priorGameState = game
    //  Place the appropriate event marker on the board
    if (event == TrainingCamps) {
      game.trainingCamp match {
        case Some(existing) if existing == targetCountry =>
          log(tr"Training Camps marker remains in $targetCountry")
        case Some(existing) =>
          removeEventMarkersFromCountry(existing, TrainingCamps)
          addEventMarkersToCountry(targetCountry, TrainingCamps)
        case None =>
          addEventMarkersToCountry(targetCountry, TrainingCamps)
      }
    }
    else if (event == AlBaghdadi) {
      addGlobalEventMarker(AlBaghdadi)
    }
    else
      throw new IllegalArgumentException(s"placeExtraCells() invalid event: $event")

    logExtraCellCapacityChange(priorGameState)
  }

  // This is called whenever something happens that can change
  // the capacity for extra cells.
  //    Caliphate declared/displaced
  //    Training Camps and AlBaghdadi events no longer in play
  def logExtraCellCapacityChange(priorGameState: GameState): Unit = {
    if (game.extraCellCapacity != priorGameState.extraCellCapacity) {
      val alBaghdadi = (game.markers contains AlBaghdadi)
      val msg = game.extraCellCapacity match {
        case 0                => tr"There is no longer an event in play that grants extra cells"
        case 5 if alBaghdadi  => tr"$AlBaghdadi is in play and a Caliphate has been declared"
        case 5                => tr"$TrainingCamps is in a Caliphate country"
        case 3 if alBaghdadi  => tr"$AlBaghdadi is in play and no Caliphate has been declared"
        case 3                => tr"$TrainingCamps is in play in a non-Caliphate country"
        case x => throw new IllegalStateException(s"Invalid training camp capacity: $x")
      }

      log(msg, Color.Info)
      log(tr"The \"extra cells\" area now has a capacity of ${amountOf(game.extraCellCapacity, "cell")}", Color.Info)

      val delta = game.extraCellsAvailable - priorGameState.extraCellsAvailable
      if (delta > 0)
        log(tr"Add ${amountOf(delta, "out of play cell")} to the right of the Ample Funding Box", Color.MapPieces)
      else if (delta < 0)
        log(
          tr"Remove the ${amountOf(delta.abs, "cell")} from the \"extra cells\" area to out of play",
          Color.MapPieces)
    }
  }

  // Check to see if the given country has the "Training Camps".
  // If it does, but no longer meets the requirements for housing
  // the "Training Camps", the remove it and log all necessary
  // changes to the game.
  def removeTrainingCamp_?(name: String): Unit = {
    if (game.isTrainingCamp(name)) {
      val m = game.getMuslim(name)
      if (m.isGood || (m.totalCells == 0 && !m.hasCadre)) {
        val priorGameState = game
        removeEventMarkersFromCountry(name, TrainingCamps)
        logExtraCellCapacityChange(priorGameState)
      }
    }
  }


  def startCivilWar(name: String): Unit = {
    val orig = game getMuslim name
    if (!orig.civilWar) {
      evaluateCaliphateChanges {
        testCountry(name)
        log(tr"Add civil war marker to $name", Color.MapPieces)
        if (orig.isGood)
          worsenGovernance(name, levels = 1, canShiftToIR = true)
        else if (orig.isIslamistRule)
          improveGovernance(name, 1, canShiftToGood = true)
        val m = game.getMuslim(name)
        game = game.updateCountry(m.copy(civilWar = true, regimeChange = NoRegimeChange))
        if (m.inRegimeChange)
          log(tr"Remove regime change marker from $name", Color.MapPieces)
        if (m.awakening > 0) {
          game.militiaAvailable match {
            case 0 =>
              log(tr"There are no militia available to replace awakening markers", Color.Info)
            case 1 =>
              log(tr"There is only 1 militia available to replace an awakening marker", Color.Info)
            case n if n < m.reaction =>
              log(tr"There are only $n militia available to replace awakening markers.", Color.Info)
            case _ =>
              log(tr"${amountOf(m.awakening, "awakening marker")} replaced by militia", Color.Info)
          }
          removeAwakeningMarker(name, m.awakening)
          addMilitiaToCountry(name, m.awakening min game.militiaAvailable)
        }
        if (m.reaction > 0) {
          game.cellsAvailable match {
            case 0 =>
              log(tr"There are no cells available to replace reaction markers", Color.Info)
            case 1 =>
              log(tr"There is only 1 cells available to replace a reaction marker", Color.Info)
            case n if n < m.reaction =>
              log(tr"There are only $n cells available to replace reaction markers.", Color.Info)
            case _ =>
              log(tr"${amountOf(m.reaction, "reaction marker")} replaced by cells", Color.Info)
            }
          removeReactionMarker(name, m.reaction)
          addSleeperCellsToCountry(name, m.reaction min game.cellsAvailable)
        }

        //  This civil war may disrupt the Tehran Beirut Land Corridor
        checkTehranBeirutLandCorridor()
      }
    }
  }

  def endCivilWar(name: String): Unit = {
    evaluateCaliphateChanges {
      val m = game.getMuslim(name)
      if (m.civilWar) {
        game = game.updateCountry(m.copy(civilWar = false))
        log(tr"Remove civil war marker from $name", Color.MapPieces)
        removeMilitiaFromCountry(name, m.pieces.militia)
        removeEventMarkersFromCountry(name, UNSCR_1973)
        removeAllAdvisorsFromCountry(name)
      }
    }
  }

  def endRegimeChange(name: String): Unit = {
    val m = game.getMuslim(name)
    if (m.inRegimeChange) {
      game = game.updateCountry(m.copy(regimeChange = NoRegimeChange))
      log(tr"Remove regime change marker from $name", Color.MapPieces)
    }
  }

  // Source/dest may be "track" or a muslim country.
  // The source cannot be the same as the dest or an exception is thrown.
  // There must be enough troops available in the source or an exception is thrown
  // It is OK to specify zero troops, in which case nothing happens.
  def moveTroops(source: String, dest: String, num: Int): Unit = {
    if (num > 0) {
      assert(source != dest, "The source and destination for moveTroops() cannot be the same.")
      val movers = Pieces(usTroops = num)
      val startingCommitment = game.troopCommitment
      def disp(name: String) = if (name == "track") tr"the troops track" else name
      log(tr"Move ${amountOf(num, "troop")} from ${disp(source)} to ${disp(dest)}", Color.MapPieces)
      if (source == "track")
        assert(game.troopsAvailable >= num, "moveTroop(): Not enough troops available on track")
      else {
        val c = game.getCountry(source)
        assert(c.pieces.usTroops >= num, s"moveTroop(): Not enough troops available in $source")
        c match {
          case m: MuslimCountry    =>
            game = game.updateCountry(m.removePieces(movers))
          case n: NonMuslimCountry =>
            game = game.updateCountry(n.removePieces(movers))
        }
      }
      if (dest != "track") {
        game.getCountry(dest) match {
          case m: MuslimCountry    =>
            game = game.updateCountry(m.addPieces(movers))
          case n: NonMuslimCountry =>
            game = game.updateCountry(n.addPieces(movers))
        }
        removeAllAdvisorsFromCountry(dest)
      }
      if (game.troopCommitment != startingCommitment)
        log(tr"Move the troop commitment marker from ${startingCommitment} to ${game.troopCommitment}", Color.MapMarker)
    }
  }

  def removeAllTroopsMarkers(name: String): Unit = {
    val markers = game.getMuslim(name).troopsMarkers.map(tm => CountryMarker(tm.name))
    removeEventMarkersFromCountry(name: String, markers:_*)
  }

  //  Move all troops cubes in the country to the track
  //  and remove all troops markers
  def removeAllTroopsFromCountry(name: String): Unit = {
    val c = game.getCountry(name)
    moveTroops(name, "track", c.pieces.usTroops)
    removeAllTroopsMarkers(name)
  }

  def maxTroopsToOffMap: Int =
    game.troopsAvailable +
    game.countries
      .filter(!_.truce)
      .map(_.pieces.usTroops)
      .sum

  // Test for the unlikely case that all troops are currently in
  // a country under truce.
  def canPutTroopsInOffMapBox: Boolean = maxTroopsToOffMap > 0

  def putTroopsInOffMapBox(source: String, num: Int): Unit = {
    if (num > 0) {
      val startingCommitment = game.troopCommitment
      def disp(name: String) = if (name == "track") tr"the troops track" else name

      log(tr"Move ${amountOf(num, "troop")} from ${disp(source)} to the off-map box", Color.MapPieces)
      // Note: No need to "remove" them from the track as the number on the track is
      // calculated based on those on the map and in the off map box.
      if (source == "track")
        assert(game.troopsAvailable >= num, "putTroopsInOffMapBox(): Not enough troops available on track")
      else {
        val m = game.getMuslim(source)
        assert(m.pieces.usTroops >= num, s"putTroopsInOffMapBox(): Not enough troops available in $source")
        game  = game.updateCountry(m.copy(pieces = m.pieces.remove(num, USTroops)))
      }
      game = game.copy(offMapTroops = game.offMapTroops + num)

      if (game.troopCommitment != startingCommitment)
        log(tr"Move the troop commitment marker from ${startingCommitment} to ${game.troopCommitment}", Color.MapMarker)
    }
  }

  def moveOfMapTroopsToTrack(num: Int): Unit = {
    if (num > 0) {
      assert(game.offMapTroops >= num, "moveOfMapTroopsToTrack() num too high")
      val startingCommitment = game.troopCommitment

      log(tr"Move ${amountOf(num, "troop")} from the off-map box to the troops track", Color.MapPieces)
      // Note: No need to "add" them from the track as the number on the track is
      // calculated based on those on the map and in the off-map box.
      game = game.copy(offMapTroops = game.offMapTroops - num)

      if (game.troopCommitment != startingCommitment)
        log(tr"Move the troop commitment marker from ${startingCommitment} to ${game.troopCommitment}", Color.MapMarker)
    }
  }

  // Must be enough available militia on track or an exception is thrown.
  def addMilitiaToCountry(name: String, num: Int): Unit = {
    if (num > 0) {
      assert(game.militiaAvailable >= num, "addMilitiaToCountry(): Not enough militia available on track")
      val m = game.getMuslim(name)
      game = game.updateCountry(m.addPieces(Pieces(militia = num)))
      log(tr"Add $num militia to $name from the track", Color.MapPieces)
    }
  }

  // Must be enough militia in country or an exception is thrown.
  def removeMilitiaFromCountry(name: String, num: Int): Unit = {
    if (num > 0) {
      val m = game.getMuslim(name)
      assert(m.pieces.militia >= num, s"removeMilitiaFromCountry(): Not enough militia in $name")
      game = game.updateCountry(m.copy(pieces = m.pieces.remove(num, Militia)))
      log(tr"Remove $num militia from $name to the track", Color.MapPieces)
    }
  }

  def addActiveCellsToCountry(name: String, num: Int, logPrefix: String = "") =
    addCellsToCountry(name, true, num, logPrefix)

  def addSleeperCellsToCountry(name: String, num: Int, logPrefix: String = "") =
    addCellsToCountry(name, false, num, logPrefix)

  // Move cells from the track (or training camp) to a country on the map.
  // Caller should ensure there are enough available cells to satisfy the move.
  // otherwise the function will throw an exception!
  def addCellsToCountry(name: String, active: Boolean, num: Int, logPrefix: String = ""): Unit = {
    if (num > 0) {
      val isActive  = active || game.isCaliphateMember(name)
      val cellsToAdd = if (isActive)
        Pieces(activeCells = num)
      else
        Pieces(sleeperCells = num)
      val available = game.cellsAvailable
      val hasCadre  = game.getCountry(name).hasCadre

      assert(available >= num, s"not enough available cells have: $available, need $num")

      val fromTrack = num min game.cellsOnTrack  // Take as many as possible from the track first
      val fromCamp  = num - fromTrack            // Any left over come from the camp
      testCountry(name)
      val updated = game.getCountry(name) match {
        case m: MuslimCountry    => m.addPieces(cellsToAdd)
        case n: NonMuslimCountry => n.addPieces(cellsToAdd)
      }
      game = game.updateCountry(updated)

      if (hasCadre)
        removeCadresFromCountry(name, 1)
      if (fromTrack > 0)
        log(
          tr"%sAdd %s to %s from the funding track".format(logPrefix, cellsToAdd, name),
          Color.MapPieces)
      if (fromCamp > 0)
        log(
          tr"%sAdd %s to %s from the \"extra cells\" available area".format(logPrefix, cellsToAdd, name),
          Color.MapPieces)
    }
  }

  // Remove cells from the a country.
  // The removed cells will moved to:
  // 1. Out of play if there are cells on the map that came from the training camp and
  //    the training camp is currently at capacity.  This can happen if the training camp
  //    was previously in play then subsequently removed from play. (Or was in a Caliphate
  //    Country that is no longer part of the Caliphate)
  // 2. The training camp if it is in play and not a full capacity
  // 3. The funding track.  This is a calculated value, so in effect the cell are simply
  //    removed from the country and no further fields are updated.
  // Caller should ensure there are enough cells of the requested type to satisfy
  // the removal, otherwise the function will throw an exception!
  // Removing zero is OK and will not do anything.
  def removeCellsFromCountry(
    name: String,
    cells: Pieces,
    sadr: Boolean,
    addCadre: Boolean,
    logPrefix: String = ""): Unit = {
    val cellPieces = cells.only(Cells)
    val c = game.getCountry(name)
    if (cellPieces.nonEmpty || sadr) {
      assert(c.pieces.contains(cellPieces), s"removeCellsFromCountry() - cannot remove all of: $cellPieces from $name")

      val cadreAdded =
        addCadre &&
        c.cadres == 0 &&
        c.pieces.totalCells == cellPieces.totalCells &&
        (sadr || !c.hasMarker(Sadr))

      for (cellType <- cellPieces.getTypes) {
        val cellsRemoved = cellPieces.only(cellType)
        val num          = cellsRemoved.total
        val toOutOfPlay  = num min game.excessExtraCellsOnMap
        val toExtra      = (num - toOutOfPlay) min (game.extraCellCapacity - game.extraCellsAvailable)
        val toTrack      = (num - toOutOfPlay - toExtra)
        val updated      = game.getCountry(name) match {
          case m: MuslimCountry    => m.removePieces(cellsRemoved)
          case n: NonMuslimCountry => n.removePieces(cellsRemoved)
        }

        game = game.updateCountry(updated)
        if (toOutOfPlay > 0)
          log(
            tr"%sRemove %s from %s to out of play".format(logPrefix, amtPiece(toOutOfPlay, cellType), name),
            Color.MapPieces)
        if (toExtra > 0)
          log(
            tr"%sRemove %s from %s to the \"extra cells\" area".format(logPrefix, amtPiece(toExtra, cellType), name),
            Color.MapPieces)
        if (toTrack > 0)
          log(
            tr"%sRemove %s from %s to the funding track".format(logPrefix, amtPiece(toTrack, cellType), name),
            Color.MapPieces)
      }

      if (sadr)
        removeEventMarkersFromCountry(name, Sadr)
      if (cadreAdded)
        addCadreToCountry(name)
      removeTrainingCamp_?(name)
      if (name == Nigeria)
        makeNigeriaNonMuslim_?() // rule 11.3.3.3
    }
  }


  def moveCellsBetweenCountries(
    fromName: String,
    toName: String,
    num: Int,
    active: Boolean,
    forTravel: Boolean): Unit = {
    if (num > 0) {
      testCountry(toName)
      val (from, to) = (game.getCountry(fromName), game.getCountry(toName))
      val makeActive =
        game.isCaliphateMember(toName) ||
        (forTravel && toName == UnitedStates && globalEventInPlay(TravelBan))
      val movers = if (active)
        Pieces(activeCells = num)
      else
        Pieces(sleeperCells = num)
      val arrivers = if (makeActive)
        Pieces(activeCells = num)
      else
        Pieces(sleeperCells = num)

      assert(from.pieces.contains(movers), s"moveCellsBetweenCountries(): $fromName does not contain: $movers")

      if (fromName == toName)
        log(if (num == 1) tr"$movers in $fromName travels in place and becomes $arrivers"
            else tr"$movers in $fromName travel in place and become $arrivers", Color.MapPieces)
      else
        log(tr"Move $movers from $fromName to $toName as $arrivers", Color.MapPieces)

      from match {
        case m: MuslimCountry =>
          game = game.updateCountry(m.removePieces(movers))
        case n: NonMuslimCountry =>
          game = game.updateCountry(n.removePieces(movers))
      }

      to match {
        case m: MuslimCountry =>
          game = game.updateCountry(m.addPieces(arrivers))
        case n: NonMuslimCountry =>
          game = game.updateCountry(n.addPieces(arrivers))
      }

      removeTrainingCamp_?(fromName)
      if (fromName == Nigeria)
        makeNigeriaNonMuslim_?() // rule 11.3.3.3
    }
  }


  def flipSleeperCells(name: String, num: Int): Unit = {
    if (num > 0) {
      val c = game.getCountry(name)
      assert(c.pieces.sleeperCells >= num, s"Cannot flip $num sleepers cells in $name, only ${c.pieces.sleeperCells} present")
      log(tr"Flip ${amtPiece(num, SleeperCells)} in $name to active", Color.FlipPieces)
      val updated = c match {
        case m: MuslimCountry =>
          m.removePieces(Pieces(sleeperCells = num)).addPieces(Pieces(activeCells = num))
        case n: NonMuslimCountry =>
          n.removePieces(Pieces(sleeperCells = num)).addPieces(Pieces(activeCells = num))
      }
       game = game.updateCountry(updated)
    }
  }

  def flipAllSleepersCells(name: String): Unit = {
    val c = game.getCountry(name)
    val num = c.pieces.sleeperCells
    if (num > 0) {
      log(tr"Flip all sleeper cells in $name to active", Color.FlipPieces)
      val updated = c match {
        case m: MuslimCountry => 
          m.removePieces(Pieces(sleeperCells = num)).addPieces(Pieces(activeCells = num))
        case n: NonMuslimCountry => 
          n.removePieces(Pieces(sleeperCells = num)).addPieces(Pieces(activeCells = num))

      }
      game = game.updateCountry(updated)
    }
  }

  def hideActiveCells(name: String, num: Int): Unit = {
    if (num > 0) {
      val c = game.getCountry(name)
      assert(c.pieces.activeCells >= num, s"Cannot hide $num active cells in $name, only ${c.pieces.activeCells} present")
      log(tr"Flip ${amtPiece(num, ActiveCells)} in $name to hidden", Color.FlipPieces)
      val updated = c match {
        case m: MuslimCountry =>
          m.addPieces(Pieces(sleeperCells = num)).removePieces(Pieces(activeCells = num))
        case n: NonMuslimCountry =>
          n.addPieces(Pieces(sleeperCells = num)).removePieces(Pieces(activeCells = num))
      }
      game = game.updateCountry(updated)
    }
  }

  def addCadreToCountry(name: String): Unit = {
    testCountry(name)
    val c = game.getCountry(name)
    log(tr"Add cadre marker to $name.", Color.MapPieces)
    c match {
      case m: MuslimCountry =>
        game = game.updateCountry(m.copy(cadres = m.cadres + 1))
      case n: NonMuslimCountry =>
        game = game.updateCountry(n.copy(cadres = n.cadres + 1))
    }
  }


  def removeCadresFromCountry(name: String, num: Int): Unit = {
    val c = game.getCountry(name)
    val numToRemove = num min c.cadres
    if (numToRemove > 0) {
      log(tr"Remove ${amountOf(numToRemove, "cadre marker")} from $name.", Color.MapPieces)
      c match {
        case m: MuslimCountry    =>
          game = game.updateCountry(m.copy(cadres = m.cadres - numToRemove))
          removeTrainingCamp_?(name)
        case n: NonMuslimCountry =>
          game = game.updateCountry(n.copy(cadres = n.cadres - numToRemove))
      }
    }
  }

  def addBesiegedRegimeMarker(name: String): Unit = {
    val m = game.getMuslim(name)
    if (m.besiegedRegime)
      log(tr"$name already has a besieged regime marker")
    else {
      log(tr"Add a besieged regime marker to $name", Color.MapPieces)
      game = game.updateCountry(m.copy(besiegedRegime = true))
    }
  }

  def removeBesiegedRegimeMarker(name: String): Unit = {
    val m = game.getMuslim(name)
    if (m.besiegedRegime) {
      log(tr"Remove besieged regime marker from $name", Color.MapPieces)
      game = game.updateCountry(m.copy(besiegedRegime = false))
    }
  }

  def addAidMarker(target: String, num: Int = 1): Unit = {
    if (num > 0) {
      val m = game.getMuslim(target)
      if (m.canTakeAidMarker) {
        game = game.updateCountry(m.copy(aidMarkers = m.aidMarkers + num))
        log(tr"Add ${amountOf(num, "aid marker")} to $target", Color.MapPieces)
      }
      else
        log(tr"$target cannot take an aid marker")
    }
  }

  def removeAidMarker(target: String, num: Int = 1): Unit = {
    if (num > 0) {
      val m = game.getMuslim(target)
      assert(m.aidMarkers >= num, "removeAidMarker() not enough markers")
      game = game.updateCountry(m.copy(aidMarkers = m.aidMarkers - num))
      log(tr"Remove ${amountOf(num, "aid marker")} from $target", Color.MapPieces)
    }
  }

  def addAwakeningMarker(target: String, num: Int = 1): Unit = {
    if (num > 0) {
      val numAvail = Manifest.awakening - game.totalAwakeningMarkersOnMap
      val numToAdd = num min numAvail
      game.getCountry(target) match {
        case m: MuslimCountry =>
          if (lapsingEventInPlay(ArabWinter))
            log(tr"\nAwakening markers cannot be placed in $target because \"Arab Winter\" is in effect", Color.Event)
          else if (m.canTakeAwakeningOrReactionMarker && numAvail > 0) {
            testCountry(target)
            // Need a fresh copy after testing the country.
            val fresh = game.getMuslim(target)
            game = game.updateCountry(fresh.copy(awakening = fresh.awakening + numToAdd))
            if (numToAdd < num)
              if (numToAdd == 1)
                log(tr"There is only 1 available awakening marker", Color.Info)
              else
                log(tr"There are only ${amountOf(numToAdd, "available awakening marker")}", Color.Info)
            log(tr"Add ${amountOf(numToAdd, "awakening marker")} to $target", Color.MapPieces)
          }
          else {
            val reason = if (underTruce(target))
              tr"it is under TRUCE"
            else if (m.isGood)
              tr"it has Good governance"
            else if (m.civilWar)
              tr"it is in Civil War"
            else if (numAvail == 0)
              tr"there are no available Awakening markers"
            else
              tr"it is under Islamist Rule"
            log(tr"\n$target cannot take an awakening marker because $reason.", Color.Event)
          }
        case _ =>
            log(tr"$target cannot take an awakening marker because it is Non-Muslim.", Color.Event)
      }
    }
  }

  def removeAwakeningMarker(target: String, num: Int = 1): Unit = {
    if (num > 0) {
      val m = game.getMuslim(target)
      assert(m.awakening >= num, "removeAwakeningMarker() not enough markers")
      game = game.updateCountry(m.copy(awakening = m.awakening - num))
      log(tr"Remove ${amountOf(num, "awakening marker")} from $target", Color.MapPieces)
    }
  }

  def addReactionMarker(target: String, num: Int = 1): Unit = {
    if (num > 0) {
      val numAvail = Manifest.reaction - game.totalReactionMarkersOnMap
      val numToAdd = num min numAvail
      game.getCountry(target) match {
        case m: MuslimCountry =>
          if (lapsingEventInPlay(ArabWinter))
            log(tr"\nReaction markers cannot be placed in $target because \"Arab Winter\" is in effect", Color.Event)
          else if (m.canTakeAwakeningOrReactionMarker && numAvail > 0) {
            testCountry(target)
            // Need a fresh copy after testing the country.
            val fresh = game.getMuslim(target)
            game = game.updateCountry(fresh.copy(reaction = fresh.reaction + numToAdd))
            if (numToAdd < num)
              if (numToAdd == 1)
                log(tr"There is only 1 available reaction marker", Color.Info)
              else
                log(tr"There are only ${amountOf(numToAdd, "available reaction marker")}", Color.Info)

            log(tr"Add ${amountOf(numToAdd, "reaction marker")} to $target", Color.MapPieces)
          }
          else {
            val reason = if (underTruce(target))
              tr"it is under TRUCE"
            else if (m.isGood)
              tr"it has Good governance"
            else if (m.civilWar)
              tr"it is in Civil War"
            else if (numAvail == 0)
              tr"there are no available Reaction markers"
            else
              tr"it is under Islamist Rule"
            log(tr"\n$target cannot take a reaction marker because $reason.", Color.Event)
          }

        case _ =>
            log(tr"$target cannot take a reaction marker because it is Non-Muslim.", Color.Event)
      }
    }
  }

  def removeReactionMarker(target: String, num: Int = 1): Unit = {
    if (num > 0) {
      val m = game.getMuslim(target)
      assert(m.reaction >= num, "removeReactionMarker() not enough markers")
      game = game.updateCountry(m.copy(reaction = m.reaction - num))
      log(tr"Remove ${amountOf(num, "reaction marker")} from $target", Color.MapPieces)
    }
  }

  def moveWMDCacheToAvailable(name: String, num: Int): Unit = {
    if (num > 0) {
      val c = game.getCountry(name)
      assert(c.wmdCache >= num, s"moveWMDCacheToAvailable(): not enough WMD in $name")
      val  newCache = c.wmdCache - num;
      c match {
        case m: MuslimCountry    => game = game.updateCountry(m.copy(wmdCache = newCache))
        case n: NonMuslimCountry => game = game.updateCountry(n.copy(wmdCache = newCache))
      }
      log(tr"Move ${amountOf(num, "unavailable WMD Plot")} from $name to the available plots box", Color.MapPieces)
      val updatedPlots = game.plotData.copy(availablePlots = List.fill(num)(PlotWMD) ::: game.availablePlots)
      game = game.copy(plotData = updatedPlots)
    }
  }

  def addAvailableWMDToCache(name: String, num: Int): Unit = {
    if (num > 0) {
      assert(num <= game.plotData.numAvailWMD, s"addAvailableWMDToCache($name, $num): not enough available WMD")
      val c = game.getCountry(name)

      // Sorting the plot ensures the PlotWMDs come first.
      game = game.copy(
        plotData = game.plotData.copy(removedPlots = game.plotData.availablePlots.sorted.drop(num))
      )

      c match {
        case m: MuslimCountry    => game = game.updateCountry(m.copy(wmdCache = m.wmdCache + num))
        case n: NonMuslimCountry => game = game.updateCountry(n.copy(wmdCache = n.wmdCache + num))
      }
      log(tr"Add ${amountOf(num, "out of play WMD plot")} to the cache in $name", Color.MapPieces)
    }
  }

  def removeCachedWMD(name: String, num: Int, bumpPrestige: Boolean = true): Unit = {
    if (num > 0) {
      val c = game.getCountry(name)
      assert(c.wmdCache >= num, s"removeCachedWMD($name, $num): not enough WMD in $name")
      c match {
        case m: MuslimCountry    => game = game.updateCountry(m.copy(wmdCache = m.wmdCache - num))
        case n: NonMuslimCountry => game = game.updateCountry(n.copy(wmdCache = n.wmdCache - num))
      }
      game = game.copy(
        plotData = game.plotData.copy(removedPlots = List.fill(num)(PlotWMD) ::: game.removedPlots)
      )
      log(tr"Remove ${amountOf(num, "WMD plot")} from the cache in $name", Color.MapPieces)
      if (bumpPrestige) {
        log(tr"Increase prestige for removing WMD plots")
        increasePrestige(num)
      }
    }
  }

  def removePlacedWMD(name: String, num: Int, bumpPrestige: Boolean = true): Unit = {
    if (num > 0) {
      val c = game.getCountry(name)
      val wmd = c.plots.count(_.plot == PlotWMD)
      assert(wmd >= num, s"removePlacedWMD($name, $num): not enough WMD in $name")
      log(tr"Remove ${amountOf(num, "placed WMD plot")} from $name", Color.MapPieces)

      c match {
        case m: MuslimCountry    => game = game.updateCountry(m.copy(plots = m.plots.sorted.drop(num)))
        case n: NonMuslimCountry => game = game.updateCountry(n.copy(plots = n.plots.sorted.drop(num)))
      }
      game = game.copy(
        plotData = game.plotData.copy(removedPlots = List.fill(num)(PlotWMD) ::: game.removedPlots)
      )

      if (bumpPrestige) {
        log(tr"Increase prestige for removing WMD plots")
        increasePrestige(num)
      }
    }
  }

  def addRemovedWMDToCache(name: String, num: Int): Unit = {
    if (num > 0) {
      assert(game.plotData.numRemovedWMD >= num, s"addRemovedWMDToCache($name, $num): not enough removed WMD")
      val c = game.getCountry(name)
      game = game.copy(
        plotData = game.plotData.copy(removedPlots = game.plotData.removedPlots.drop(num))
      )
      c match {
        case m: MuslimCountry    => game = game.updateCountry(m.copy(wmdCache = m.wmdCache + num))
        case n: NonMuslimCountry => game = game.updateCountry(n.copy(wmdCache = n.wmdCache + num))
      }
      log(tr"Add ${amountOf(num, "out of play WMD plot")} to the cache in $name", Color.MapPieces)
    }
  }

  def addRemovedWMDToAvailable(num: Int): Unit = {
    if (num > 0) {
      assert(game.plotData.numRemovedWMD >= num, s"addRemovedWMDToAvailable($num): not enough removed WMD")
      game = game.copy(
        plotData = game.plotData.copy(
          removedPlots = game.plotData.removedPlots.drop(num),
          availablePlots = List.fill(num)(PlotWMD) ::: game.plotData.availablePlots
        )
      )
      log(tr"Add ${amountOf(num, "out of play WMD plot")} to the available box", Color.MapPieces)
    }
  }

  def removeAvailableWMD(num: Int, bumpPrestige: Boolean = true): Unit = {
    if (num > 0) {
      assert(game.plotData.numAvailWMD >= num, s"removeAvailableWMD($num): not enough WMD plots available")
      val updatedPlots = game.plotData.copy(
        availablePlots = game.availablePlots.sorted.drop(num),
        removedPlots   = List.fill(num)(PlotWMD) ::: game.removedPlots
      )
      game = game.copy(plotData = updatedPlots)
      log(tr"Remove ${amountOf(num, "WMD plot")} from the available plots box", Color.MapPieces)
      if (bumpPrestige) {
        log(tr"Increase prestige for removing WMD plots")
        increasePrestige(num)
      }
    }
  }

  def increaseFunding(amount: Int): Unit = {
    if (amount > 0) {
      val newValue = (game.funding + amount) min MaxFunding
      val prefix = if (newValue == game.funding) tr"remains" else tr"now"
      game = game.copy(funding = newValue)
      log(tr"+$amount to funding ($prefix $newValue)", Color.MapMarker)
    }
  }

  def decreaseFunding(amount: Int): Unit = {
    if (amount > 0) {
      val newValue = (game.funding - amount) max 1
      val prefix = if (newValue == game.funding) tr"remains" else tr"now"
      game = game.copy(funding = newValue)
      log(tr"-$amount to funding ($prefix $newValue)", Color.MapMarker)
    }
  }

  def increasePrestige(amount: Int): Unit = {
    if (amount > 0) {
      val newValue = (game.prestige + amount) min MaxPrestige
      val prefix = if (newValue == game.prestige) tr"remains" else tr"now"
      game = game.copy(prestige = newValue)
      log(tr"+$amount to prestige ($prefix $newValue)", Color.MapMarker)
    }
  }

  def decreasePrestige(amount: Int): Unit = {
    if (amount > 0) {
      val newValue = (game.prestige - amount) max 1
      val prefix = if (newValue == game.prestige) tr"remains" else tr"now"
      game = game.copy(prestige = newValue)
      log(tr"-$amount to prestige ($prefix $newValue)", Color.MapMarker)
    }
  }

  def makeNigeriaNonMuslim_?(): Unit = evaluateCaliphateChanges {
    if (game.isMuslim(Nigeria) &&
        game.getMuslim(Nigeria).isAlly &&
        game.getMuslim(Nigeria).totalCells == 0) {
      log(tr"Nigeria is an Ally with no cells, so it becomes a non-Muslim country")
      endCivilWar(Nigeria)
      endRegimeChange(Nigeria)
      val m = game.getMuslim(Nigeria)
      removeCadresFromCountry(Nigeria, m.cadres)
      if (m.pieces.militia > 0)
        removeMilitiaFromCountry(Nigeria, m.pieces.militia)
      if (m.pieces.usTroops > 0)
        moveTroops(Nigeria, "track", m.pieces.usTroops)
      if (m.aidMarkers > 0)
        removeAidMarker(Nigeria, m.aidMarkers)
      if (m.awakening > 0)
        removeAwakeningMarker(Nigeria, m.awakening)
      if (m.reaction > 0)
        removeReactionMarker(Nigeria, m.reaction)
      for (plotOnMap <- m.plots)
        removePlotFromCountry(Nigeria, plotOnMap, toAvailable = true)
      for (marker <- m.markers)
        removeEventMarkersFromCountry(Nigeria, m.markers: _*)
      log(tr"Flip Nigeria over to its non-Muslim side", Color.Event)
      if (m.governance != Poor)
        log(tr"Place a ${govToString(m.governance)} governance marker in Nigeria", Color.MapPieces)

      game = game.updateCountry(DefaultNigeria.copy(governance = m.governance))
    }
  }

  // Returns the number of unblock plots that are resolved
  def resolvePlots(): Int = {
    case class Unblocked(name: String, isMuslim: Boolean, mapPlot: PlotOnMap)

    // Order plots so that backlashed plots are resolved first
    // This will ensure that beneficial plots do not increase
    // funding while already at nine before backlashed plots
    // decrease funding.
    implicit val UnblockedOrdering: Ordering[Unblocked] = new Ordering[Unblocked] {
      def compare(x: Unblocked, y: Unblocked) = {
        if (x.mapPlot.backlashed && !y.mapPlot.backlashed)
          -1
        else if (!x.mapPlot.backlashed && y.mapPlot.backlashed)
          1
        else
          x.name.compare(y.name)
      }
    }

    def adjustFundingByDelta(delta: Int): Unit =
      if (delta > 0)
        increaseFunding(delta)
      else
        decreaseFunding(delta.abs)

    val unblocked = for (c <- game.countries.filter(_.hasPlots); p <- c.plots)
      yield Unblocked(c.name, c.isMuslim, p)
    val greenOnBlue = game.muslims.exists { m =>
      m.hasPlots &&
      (m.inRegimeChange || m.civilWar) &&
      (m.totalTroops > 0 || m.numAdvisors > 0)
    }
    var wmdsInCivilWars = Set.empty[String]
    var wmdInUS = unblocked
      .exists(ub => ub.name == UnitedStates && ub.mapPlot.plot == PlotWMD)

    if (wmdInUS && !game.ignoreVictory) {
      // If there is a WMD in the United States resolve it first as it will end the game.
      log(separator())
      log(tr"An unblocked WMD plot was resolved in the United States", Color.Info)
      log(tr"Game Over - Jihadist automatic victory!", Color.Info)

      if (askExitAfterWin()) {
        saveGameState(Some(tr"Game Over - Jihadist automatic victory!"))
        throw QuitGame
      }
      else {
        log(tr"Ignoring instant victory conditions.", Color.Info)
        game = game.copy(ignoreVictory = true)
      }
    }

    log()
    log(separator(char='='), Color.Info)
    log(tr"Resolve plots", Color.Info)
    if (unblocked.isEmpty) {
      log()
      log(tr"There are no unblocked plots on the map", Color.Info)
    }
    else {
      for (Unblocked(name, _, mapPlot) <- unblocked.sorted) {
        val country = game.getCountry(name)
        log(separator())
        log(tr"Unblocked $mapPlot in $name", Color.Info)
        if (name == Israel)
          removeGlobalEventMarker(Abbas)
        if (name == India)
          removeEventMarkersFromCountry(Pakistan, Indo_PakistaniTalks)


        country match {
          //------------------------------------------------------------------
          case m: MuslimCountry =>
            // Funding
            if (mapPlot.plot == PlotWMD && mapPlot.backlashed) {
              game = game.copy(funding = 1)
              log(tr"Set funding to 1 (WMD Plot that was backlashed)", Color.MapMarker)
            }
            else if (m.isGood) {
              val delta = if (mapPlot.backlashed) -2 else 2
              log(if (delta > 0) tr"Increase funding by ${delta.abs} (Muslim country at Good governance)"
                  else tr"Decrease funding by ${delta.abs} (Muslim country at Good governance)")
              adjustFundingByDelta(delta)
            }
            else {
              val delta = if (mapPlot.backlashed) -1 else 1
              log(if (delta > 0) tr"Increase funding by ${delta.abs} (Muslim country at worse than Good governance)"
                  else tr"Decrease funding by ${delta.abs} (Muslim country at worse than Good governance)")
              adjustFundingByDelta(delta)
            }
            // Prestige
            if (m.totalTroopsThatAffectPrestige > 0 && mapPlot.plot == PlotWMD) {
              game = game.copy(prestige = 1)
              log(tr"Set prestige to 1 (Troops present with WMD)", Color.MapMarker)
            }
            else if (m.totalTroopsThatAffectPrestige > 0) {
              log(tr"Decrease prestige by -1 (Troops present)")
              decreasePrestige(1)
            }
            // Sequestration
            if (mapPlot.plot == PlotWMD && globalEventInPlay(Sequestration)) {
              log(tr"\nWMD plot resolved while Sequestration in effect", Color.Event)
              removeGlobalEventMarker(Sequestration)
            }

            // rule 11.2.6    (WMD in Civil War)
            if (mapPlot.plot == PlotWMD && m.civilWar && wmdsInCivilWars.contains(m.name)) {
              // If second WMD in the same civil war.  Shift immediately to Islamist Rule.
              worsenGovernance(m.name, levels = 3, canShiftToIR = true) // 3 levels guarantees shift to IR
            }
            else {
              if (mapPlot.plot == PlotWMD && m.civilWar) {
                // First WMD in civil war, remove a militia.
                wmdsInCivilWars += m.name
                if (m.pieces.militia > 0) {
                  log(tr"A WMD plot in a civil war country removes a militia", Color.Event)
                  removeMilitiaFromCountry(m.name, 1)
                }
              }

              // No roll for governance if the country is Islamist Rule,
              // but one Aid marker is removed for each plot roll that
              // would have been made.
              if (m.isIslamistRule && m.aidMarkers > 0)
                removeAidMarker(name, mapPlot.plot.number min m.aidMarkers)
              else if (m.isGood || m.isFair || m.aidMarkers > 0) {
                // Rare for a plot to exist in an IR country.  Jihadist would have to
                // place the plot with one card, then do Major Jihad with the second
                def isSuccess(die: Int) = m.isIslamistRule || die <= m.governance
                // roll plot dice
                val dice = List.fill(mapPlot.plot.number)(getDieRoll(tr"Enter die roll plot placement: "))
                val successes = dice.count(isSuccess)
                val diceStr = dice.map(d => if (isSuccess(d)) tr"$d (success)" else tr"$d (failure)")
                log(tr"Dice rolls to degrade governance: ${diceStr.mkString(", ")}")
                // Remove 1 aid marker for each successful die roll
                removeAidMarker(name, successes min m.aidMarkers)
                if (!m.isIslamistRule)
                  worsenGovernance(name, levels = successes, canShiftToIR = false)
              }
            }

          //------------------------------------------------------------------
          case n: NonMuslimCountry =>

            if (name == UnitedStates && mapPlot.plot == PlotWMD) {
              // Special case where the user has opted to continue playing after a Win
              // we will treat this as any other plot resolved in the US.
              log(separator())
              log(tr"An unblocked WMD plot was resolved in the United States", Color.Info)
              log(tr"This results in a Jihadist automatic victory!", Color.Info)
              log(tr"But since you have opted to continue playing after Victory has been achieved", Color.Info)
              log(tr"the plot will be treated as a normal WMD plot resolved in a NonMuslim country.\n", Color.Info)
            }

            // Funding
            if (n.iranSpecialCase) {
              log(tr"Increase funding by 1 (Iran at Fair governance)")
              increaseFunding(1)
            }
            else if (name == UnitedStates) {
              game = game.copy(funding = MaxFunding)
              log(tr"Set funding to $MaxFunding.  (Plot in the United States)", Color.MapMarker)
            }
            else if (mapPlot.plot == PlotWMD) {
              game = game.copy(funding = MaxFunding)
              log(tr"Set funding to $MaxFunding.  (WMD plot in a non-Muslim country)", Color.MapMarker)
            }
            else if (n.isGood) {
              val delta = mapPlot.plot.number * 2
              log(tr"Increase funding by $delta (Plot number times 2, non-Muslim Good country)")
              increaseFunding(delta)
            }
            else {
              val delta = mapPlot.plot.number
              log(tr"Increase funding by $delta (Plot number, non-Muslim country)")
              increaseFunding(delta)
            }

            // Posture
            if (name == UnitedStates)
              rollUSPosture()
            else if (n.name == Nigeria && mapPlot.plot != Plot1) {
              // rule 11.3.3.3  (Nigeria)
              game = game.updateCountry(DefaultMuslimNigeria.copy(
                pieces       = n.pieces,
                cadres       = n.cadres,
                plots        = n.plots,
                markers      = n.markers,
                wmdCache     = n.wmdCache,
              ))
              log(tr"Flip Nigeria over to its Muslim side", Color.Event)
              log(tr"Nigeria is now a Poor Neutral Muslim country", Color.Event)
              logWorldPosture()
            }
            else if (n.canChangePosture) {
              rollCountryPosture(n.name)
              if (n.isSchengen)
                if (isBot(Jihadist)) {
                  val omit = Set(n.name)
                  val s1 = JihadistBot.posturePriority(Schengen.filterNot(_ == n.name)).get
                  val s2 = JihadistBot.posturePriority(Schengen.filterNot(x => x == n.name || x == s1)).get
                  log(tr"Jihadist selects two other Schengen countries: $s1 and $s2")
                  rollCountryPosture(s1)
                  rollCountryPosture(s2)
                }
                else {
                  println(tr"Select two other Schengen countries for posture rolls")
                  val s1 = askCountry(tr"First Schengen country: ", Schengen, allowAbort = false)
                  val s2 = askCountry(tr"Second Schengen country: ", Schengen.filterNot(_ == s1), allowAbort = false)
                  log(tr"Jihadist selects two other Schengen countries: $s1 and $s2")
                  rollCountryPosture(s1)
                  rollCountryPosture(s2)
                }
            }

            // Sequestration
            if (mapPlot.plot == PlotWMD && globalEventInPlay(Sequestration)) {
              log(tr"\nWMD plot resolved while Sequestration in effect", Color.Event)
              removeGlobalEventMarker(Sequestration)
            }
            // Prestige
            if (name == UnitedStates)
              rollPrestige()
        } // match
        log() // blank line before next one
      } // for
      // Move all of the plots to the resolved plots box.

      val wmdCount   = game.countries.foldLeft(0) { (num, c) => num + (c.plots count (_.plot == PlotWMD)) }
      val otherCount = game.countries.foldLeft(0) { (num, c) => num + (c.plots count (_.plot != PlotWMD)) }
      if (wmdCount > 0)
        displayLine(tr"Remove the ${amountOf(wmdCount, "resolved WMD plot")} from the game", Color.MapPieces)

      if (otherCount > 0)
        if (game.useExpansionRules)
          displayLine(
            tr"Put the ${amountOf(otherCount, "resolved non-WMD plot")} in the resolved plots box",
            Color.MapPieces)
        else
          displayLine(
            tr"Put the ${amountOf(otherCount, "resolved non-WMD plot")} in the available plots box",
            Color.MapPieces)

      (game.countries.filter(_.hasPlots)) foreach {
        case m: MuslimCountry =>
          val (removed, resolved) = m.plots
            .map(_.plot)
            .partition(_ == PlotWMD)
          val updatedPlots = if (game.useExpansionRules)
            game.plotData.copy(
              resolvedPlots = resolved ::: game.resolvedPlots,
              removedPlots  = removed  ::: game.removedPlots)
          else
            game.plotData.copy(
              availablePlots = resolved ::: game.availablePlots,
              removedPlots  = removed   ::: game.removedPlots)

          game = game.updateCountry(m.copy(plots = Nil)).copy(plotData = updatedPlots)
        case n: NonMuslimCountry =>
          val (removed, resolved) = n.plots
            .map(_.plot)
            .partition (_ == PlotWMD)
          val updatedPlots = if (game.useExpansionRules)
            game.plotData.copy(
              resolvedPlots = resolved ::: game.resolvedPlots,
              removedPlots  = removed  ::: game.removedPlots)
          else
            game.plotData.copy(
              availablePlots = resolved ::: game.availablePlots,
              removedPlots  = removed   ::: game.removedPlots)
          game = game.updateCountry(n.copy(plots = Nil)).copy(plotData = updatedPlots)
      }
      pause()
    }
    val targets = unblocked.map(u => PlotTarget(u.name, u.isMuslim)).toSet
    game = game.copy(
      plotData = game.plotData.copy(
        resolvedTargets       = targets,
        resolvedInGreenOnBlue = greenOnBlue
      )
    )
    return unblocked.size
  }

  // Pirates from the base game
  def pirates1ConditionsInEffect: Boolean = List(Somalia, Yemen)
    .map(game.getMuslim)
    .exists(_.isIslamistRule)

  // Pirates from the awakening expansion
  def pirates2ConditionsInEffect: Boolean = List(Somalia, Yemen)
    .map(game.getMuslim)
    .exists(m => (m.isPoor && m.isAdversary) || m.isIslamistRule)


  // Calculate and display the number of cards
  // each side will draw for the turn.
  def drawCardsForTurn(): Unit = {
    val jihadistCards = new ListBuffer[(String, Int)]()
    val usCards = new ListBuffer[(String, Int)]()

    jihadistCards.append((tr"Funding level is ${game.fundingLevel}", JihadistCardDraw(game.fundingLevel)))

    usCards.append((tr"Troop commitment is ${game.troopCommitment}", USCardDraw(game.troopCommitment)))

    // The number of cards drawn by the US player
    // can be affected by several events.
    if (lapsingEventInPlay(FullyResourcedCOIN))
      usCards.append((deck(FullyResourcedCOIN).cardName, 2))

    if (globalEventInPlay(USChinaTradeWar)) {
      val modifier = game.worldPosture match {
        case Even => 0
        case world if world == game.usPosture => 1
        case _ => -1
      }
      usCards.append((USChinaTradeWar.name, modifier))
    }

    val jihadistNum = jihadistCards.map(_._2).sum
    val usNum = usCards.map(_._2).sum
    val totalCards = jihadistNum + usNum

    log()
    log(tr"Draw Cards", Color.Info)
    log(separator(char = '='), Color.Info)

    // Check to see if we have reached the end of the current draw pile
    if (numCardsInDrawPile() < totalCards) {
      log(tr"There are not enough cards in the draw pile to fill both hands.", Color.Info)
      handleEmptyDrawPile(atEndOfTurn = true)
      log()
    }

    // for ((role, cardDraw) <- List((Jihadist, jihadistCards, US, usCards)))
    log(Jihadist.toString)
    log(separator(length = 40))
    for ((name, amt) <- jihadistCards)
      log(f"$amt%2d - $name")
    log()
    log(US.toString)
    log(separator(length = 40))
    for ((name, amt) <- usCards)
      log(f"$amt%2d - $name")

    log(tr"\nDraw cards alternately into the $Jihadist and $US hands", Color.Info)
    log(tr"drawing $jihadistNum cards and $usNum cards respectively.", Color.Info)

    increaseCardsInHand(Jihadist, jihadistNum)
    increaseCardsInHand(US, usNum)
    pause()
  }

  def removeLapsingAnd1stPLot(): Unit = {
    var needPause = false
    game.firstPlotEntry foreach {
      case LapsingEntry(num, discarded) =>
        needPause = true
        log(tr"\nFirst Plot")
        log(separator())
        if (discarded) {
          log(tr"Remove first plot marker", Color.Event)
          game = game.copy(firstPlotEntry = None)
        }
        else  {
          log(tr"Discard ${cardNumAndName(num)}", Color.Event)
          game = game.copy(firstPlotEntry = None, cardsDiscarded = num :: game.cardsDiscarded)
        }
    }

    if (game.eventsLapsing.nonEmpty) {
      needPause = true
      val truceRemoved = game.eventsLapsing.exists(_.cardNumber == Truce)
      log()
      log(tr"Lapsing Events")
      log(separator())
      removeLapsingEvents(game.eventsLapsing.map(_.cardNumber), endOfTurn = true)
      if (truceRemoved)
        game.countries
          .find(_.truce)
          .foreach(muslim => removeTruceMarker(muslim.name))
    }
    if (needPause)
      pause()
  }

  def placeTruceMarker(muslimName: String): Unit = {
    val muslim = game.getMuslim(muslimName)

    game = game.updateCountry(muslim.copy(truce = true))
    log(tr"\nPlace Truce marker in ${muslim.name}", Color.Event)
  }

  def removeTruceMarker(muslimName: String): Unit = {
    val muslim = game.getMuslim(muslimName)

    game = game.updateCountry(muslim.copy(truce = false))
    log(tr"\nRemove Truce marker from ${muslim.name}", Color.Event)
  }

  def underTruce(name: String) = game.getCountry(name).truce
  def isMuslim(name: String) = game.getCountry(name).isMuslim
  def isNonMuslim(name: String) = game.getCountry(name).isNonMuslim

  // Note that the end of turn sequence is different depending on whether
  // or not the Awakening expansion rules are in effect.
  def endTurn(): Unit = {
    def returnUsedPlotsToAvailable(): Unit = {
      if (game.resolvedPlots.nonEmpty) {
        val num = game.resolvedPlots.size
        val updatedPlots = game.plotData.copy(
          resolvedPlots  = Nil,
          availablePlots = game.availablePlots ::: game.resolvedPlots)
        game = game.copy(plotData = updatedPlots)
        log()
        log(tr"Return ${amountOf(num, "resolved plot")} to the available plots box", Color.MapPieces)
        pause()
      }
    }

    def flipGreenRegimeChangeMarkers(): Unit = {
      var needPause = false
      for (rc <- game.muslims if rc.regimeChange == GreenRegimeChange) {
        game = game.updateCountry(rc.copy(regimeChange = TanRegimeChange))
        log(tr"\nFlip green regime change marker in ${rc.name} to its tan side", Color.FlipPieces)
        needPause = true
      }
      if (needPause)
        pause()
    }

    // Check active Gobal events that affect off map troops
    // Troops affected by Lapsing events will have already been
    // taken care of when the Lapsing event were removed.
    def returnOffMapTroopsToTrack(): Unit = {
      var needPause = false
      // If Sequestration troops are off map and there is a 3 Resource country at IslamistRule
      // then return the troops to available.
      if (globalEventInPlay(Sequestration)) {
        game.muslims
          .find(m => m.resourceValue >= 3 && m.isIslamistRule)
          .map(_.name)
          .foreach { name =>
            log(tr"\nThere is a 3 Resource Muslim country at Islamist Rule ($name)", Color.Event)
            removeGlobalEventMarker(Sequestration)
            needPause = true
          }
      }

      if (globalEventInPlay(SouthChinaSeaCrisis) && game.usPosture == game.getNonMuslim(China).posture) {
        log(tr"\nChina and the US have the same Posture", Color.Event)
        removeGlobalEventMarker(SouthChinaSeaCrisis)
        needPause = true
      }
      if (needPause)
        pause()
    }

    val labyrinthOrder = !game.useExpansionRules
    val awakeningOrder = game.useExpansionRules

    log()
    log(s"End of turn ${game.turn}", Color.Info)  // Not translated: used to find the start of a turn in the history
    log(separator(char='='), Color.Info)

    if ((globalEventInPlay(Pirates1) && pirates1ConditionsInEffect) ||
        (globalEventInPlay(Pirates2) && pirates2ConditionsInEffect)) {
      log(tr"No funding drop because Pirates is in effect")
    }
    else {
      log(tr"Jihadist funding drops by 1")
      decreaseFunding(1)
    }
    if (globalEventInPlay(Fracking)) {
      log(tr"Jihadist funding drops by 1 because Fracking is in effect")
      decreaseFunding(1)
    }
    if (game.numIslamistRule > 0) {
      log(tr"US prestige drops by 1 (At least 1 country is under Islamist Rule)")
      decreasePrestige(1)
    }
    else
      log(tr"US prestige stays at ${game.prestige} (No countries under Islamist Rule)", Color.MapMarker)

    val (worldPosture, level) = game.gwot
    if (game.usPosture == worldPosture && level == 3) {
      log(tr"World posture is $worldPosture $level and US posture is ${game.usPosture}")
      log(tr"US prestige increases by 1")
      increasePrestige(1)
    }

    if (game.useExpansionRules) {
      // Awakening Rule End of Turn order
      clearReserves(game.humanRole)  // The Bot's reserves are not cleared
      returnUsedPlotsToAvailable()
      polarization()
      endTurnCivilWarAttrition()
      // Polarization/Attrition could affect the score
      // Will Exit game if auto victory has been achieved
      checkAutomaticVictory()
      drawCardsForTurn()
      removeLapsingAnd1stPLot()
      returnOffMapTroopsToTrack()
      flipGreenRegimeChangeMarkers()
    }
    else {
      // Labyrinth rule end of turn order
      removeLapsingAnd1stPLot()
      clearReserves(game.humanRole)  // The Bot's reserves are not cleared
      drawCardsForTurn()
      flipGreenRegimeChangeMarkers()
    }

    // Reset history list of plays. They are not stored in turn files.
    val turnNum = game.turn
    game = game.copy(turnActions = Nil)
    game = game.copy(turn = game.turn + 1)
    saveGameState(Some(s"End of turn $turnNum"), endOfTurn = true)
  }

  // Take troops from available if possible, otherwise we must
  // ask the user where to take them from.
  def selectTroopsToPutOffMap(numRequested: Int): List[MapItem] = {
    val numToRemove = numRequested min maxTroopsToOffMap
    val numFromTrack = numToRemove min game.troopsAvailable
    val numFromMap   = numToRemove - numFromTrack
    val items = new ListBuffer[MapItem]()

    if (numFromTrack > 0)
      items += MapItem("track", numFromTrack)

    if (numFromMap > 0) {
      val candidates = game.countries
        .filter(m => !m.truce && m.pieces.usTroops > 0)
        .map(c => MapItem(c.name, c.pieces.usTroops))
        .sortBy(_.country)

      if (numFromTrack == 0)
        println(tr"\nThere are no troops on the troop track to remove to out of play")
      else
        println(tr"\n${amountOf(numFromTrack, "troop")} will be removed from the troops track to out of play")

      println(tr"\nSelect ${amountOf(numFromMap, "troop")} from the map to remove to the out of play box")
      items ++= askMapItems(candidates, numFromMap, "troop")
    }

    items.toList
  }


  def returnOffMapTroopsForLapsingCard(lapsingCard: Int): Unit = {
    lapsingCard match {
      case EbolaScare =>
        log(tr"\nEbola Scare ends", Color.Event)
        moveOfMapTroopsToTrack(1)
      case KoreanCrisis =>
        log(tr"\nKorean Crisis ends", Color.Event)
        moveOfMapTroopsToTrack(2)
      case USBorderCrisis =>
        log(tr"\nUS Border Crisis ends", Color.Event)
        moveOfMapTroopsToTrack(1)
      case _ =>
    }
  }


  //  If a Lapsing card that removed troops to the off map box is removed by an event
  //  (eg. 353 Bowling Green Massacre) then the troops should  be moved back to the
  //  troops track.
  //  When called by the end of turn code, this should be false because the timing of the
  //  removal affects the US card draw and so the troop restoration must be deferred until
  // after the card draw.
  def removeLapsingEvents(targets: List[Int], endOfTurn: Boolean = false): Unit = {
    val candidates = game.eventsLapsing
      .filter(e => targets.contains(e.cardNumber))
    val (remove, discards) = candidates
      .partition(e => deck(e.cardNumber).remove != NoRemove)

    def eventNames(events: List[LapsingEntry]) = events
      .sorted
      .map(e => cardNumAndName(e.cardNumber))

    if (remove.nonEmpty)
      wrap(tr"Remove lapsing cards from the game: ", remove)
        .foreach(line => log(line, Color.Event))

    if (discards.nonEmpty) {
      val (markers, cards) = discards.partition(_.discarded)
      if (cards.nonEmpty)
        wrap(tr"Discard lapsing cards: ", cards)
          .foreach(line => log(line, Color.Event))

      if (markers.nonEmpty)
        wrap(tr"Remove lapsing markers: ", markers)
          .foreach(line => log(line, Color.Event))
    }

    for (cardNum <- targets)
      cardNum match {
        case TheDoorOfItjihad if !endOfTurn =>
          if (isHuman(Jihadist))
            log(tr"\nThe $Jihadist player no longer plays cards at random.", Color.Event)
          else
            log(tr"\nThe $Jihadist Bot may again play Non-US associated events.", Color.Event)

        case Truce =>
          // Find and remove the Truce marker from the map
          game.countries
            .find(_.truce)
            .foreach(muslim => removeTruceMarker(muslim.name))

        case _ =>
          returnOffMapTroopsForLapsingCard(cardNum)
      }

    val candidateSet = candidates.map(_.cardNumber).toSet
    val toDiscarded = discards.filterNot(_.discarded).map(_.cardNumber)
    val toRemoved = remove.map(_.cardNumber)
    game = game.copy(
      eventsLapsing = game.eventsLapsing.filterNot(e => candidateSet(e.cardNumber)),
      cardsDiscarded = toDiscarded ::: game.cardsDiscarded,
      cardsRemoved = toRemoved ::: game.cardsRemoved
    )
  }

  // Remove a single lapsing event
  def removeLapsingEvent(target: Int): Unit =
    removeLapsingEvents(target::Nil)


  val scenarios = ListMap[String, Scenario](
    "LetsRoll"            -> LetsRoll,
    "YouCanCallMeAl"      -> YouCanCallMeAl,
    "Anaconda"            -> Anaconda,
    "MissionAccomplished" -> MissionAccomplished,
    "Awakening"           -> Awakening,
    "MittsTurn"           -> MittsTurn,
    "StatusOfForces"      -> StatusOfForces,
    "IslamicStateOfIraq"  -> IslamicStateOfIraq,
    "FallOfISIL"          -> FallOfISIL,
    "TrumpTakesCommand"   -> TrumpTakesCommand,
    "HillaryWins"         -> HillaryWins,
    // Commented out because the Surge scenario would require a lot of
    // special case code to ignore Civil War, Militia, etc.
    // "Surge"               -> Surge,
  )

  def askScenarioName(): Option[String] = {
    val gameChoices = List(
      Some(LabyrinthMode)  -> tr"Labyrinth: The War on Terror, 2001 - ?",
      Some(AwakeningMode)  -> tr"Labyrinth The Awakening, 2010 - ?",
      Some(ForeverWarMode) -> tr"Labyrinth The Forever War, 2015 - ?",
      None                 -> tr("Cancel")
    )

    askMenu(tr"Play a scenario from which game:", gameChoices, allowAbort = false).head.flatMap { mode =>
      val scenarioChoices = scenarios.toList
        .filter(_._2.startingMode == mode)
        .map { case (key, scenario) => Some(key) -> scenario.name }
      val choices = scenarioChoices :+ (None -> tr("Cancel"))

      askMenu(tr"Choose a scenario:", choices, allowAbort = false).head
    }
  }
  // Case sensitive
  def isValidScenario(name: String) = scenarios contains name

  // Returns (gameLength, campaign)
  def askGameStyle(scenario: Scenario): Option[(Int, Boolean)] = {
    val singleChoices: List[(Option[(Int, Boolean)], String)] = List(
      Some(1 -> false) -> tr"Single scenario (1 deck)",
      Some(2 -> false) -> tr"Single scenario (2 decks)",
      Some(3 -> false) -> tr"Single scenario (3 decks)",
    )
    val campLengths = (scenario.allowsCampaign, scenario.startingMode) match {
      case (true, LabyrinthMode) => List(2, 3)
      case (true, AwakeningMode) => List(2)
      case _ => Nil
    }
    val campChoices: List[(Option[(Int, Boolean)], String)] = campLengths
      .map { len =>
        val startIdx = GameMode.ALL
          .indexOf(scenario.startingMode)
        val modes = GameMode.ALL
          .drop(startIdx)
          .take(len)
          .map(_.toString)
          .mkString("/")
        Some(len -> true) -> tr"Campaign game   ($len decks, $modes)"
      }

    val choices = singleChoices:::campChoices:::(None, tr("Cancel"))::Nil

    askMenu(tr"Choose game style:", choices, allowAbort = false).head
  }

  // ask which side the user wishes to play
  def askHumanSide(): Option[Role] = {
    val choices = List(
      Some(US)       -> tr"Play as US",
      Some(Jihadist) -> tr"Play as Jihadist",
      None           -> tr("Cancel"))
    askMenu(tr"Choose a side:", choices, allowAbort = false).head
  }

  // ask which side the user wishes to play
  def askEnhBotDifficulty(bot: Role): EnhBotDifficulty = {
    val human = bot.opponent
    val easyDesc = Seq(
      tr"$human associated events are triggered during the $bot turn when the",
      tr"event conditions are met.  When an event triggers, the # of Ops",
      tr"on the $human associated card are added to $bot reserves.")
    val mediumDesc = Seq(
      tr"When $bot reserves = 0 $human associated events are triggered during the $bot turn",
      tr"when the event conditions are met.  When an event triggers, the # of Ops",
      tr"on the $human associated card are added to $bot reserves.",
      tr"When $bot reserves > 0 $human associated events are NOT triggered during the $bot turn.",
      tr"Instead the # of Ops on the $human associated card are subtracted from $bot reserves.")
    val hardDesc = Seq(
      tr"$human associated events are never triggered during the $bot turn.")
    val choices = List(
      EnhBotNormal   -> ("Normal", hardDesc),
      EnhBotEasier -> ("Easier", mediumDesc),
      EnhBotEasiest   -> ("Easiest", easyDesc),
    )
    askMenuWithWrap(tr"\nSelect enhanced $bot Bot difficulty level:", choices, delim = "  ", sameLine = false, allowAbort = false)
  }


  def programMainMenu(params: UserParams): Unit = {

    def gameChoices(): List[(Option[String], (String, Seq[String]))] = {
      val choices = savedGames()
        .toList
        .map { name =>
          val summary = loadGameDescription(name)
            .split(",")
            .toSeq
            .map(_.trim)
            .dropWhile(_ == "")
          Some(name) -> (name, summary)
        }
      choices :+ (None -> (tr("Cancel"), Seq.empty))
    }
    val games = savedGames()
    sealed trait MenuChoice
    case object New extends MenuChoice
    case object Resume extends MenuChoice
    case object Delete extends MenuChoice
    case object Exit extends MenuChoice

    val choices = List(
      choice(true, New, tr"Start a new game"),
      choice(games.nonEmpty, Resume, tr"Resume a saved game"),
      choice(games.nonEmpty, Delete, tr"Delete a saved game"),
      choice(true, Exit, tr"Exit the program"),
    ).flatten

    askMenu(tr"Game Menu", choices, allowAbort = false).head match {
      case New =>
        startNewGame(params)
        programMainMenu(params)

      case Resume =>
        askMenuWithWrap(tr"Resume which game:", gameChoices(), sameLine = false, allowAbort = false)
          .foreach { name =>
            game = loadMostRecent(name)
            printSummary(game.actionSummary)
            playGame()
          }
        programMainMenu(params)

      case Delete =>
        askMenuWithWrap(tr"Delete which game:", gameChoices(), sameLine = false, allowAbort = false)
          .foreach { name =>
            if (askYorN(tr"\nReally delete game [$name]? (y/n) "))
              (gamesDir/name).rmtree()
          }
        programMainMenu(params)

      case Exit =>
        throw ExitProgram(0)
    }
  }

  def askEnhancedBot(): Option[Boolean] = {
    val choices = List(
      Some(false) -> tr"Standard Awakening Jihadist Bot",
      Some(true)  -> tr"Enhanced Jihadist Bot",
      None        -> tr("Cancel")
    )
    askMenu(tr"\nChoose Bot opponent:", choices).head
  }

  // Prompt user for needed info and begin a new game.
  def startNewGame(params: UserParams): Unit = {
    case object CancelNewGame  extends Exception
    try {
      val scenarioName = params.scenarioName
            .orElse(askScenarioName())
            .getOrElse(throw CancelNewGame)
      val scenario = scenarios(scenarioName)
      val (gameLength, campaign) = askGameStyle(scenario)
        .getOrElse(throw CancelNewGame)
      val humanRole = params.side
        .orElse(askHumanSide())
        .getOrElse(throw CancelNewGame)

      val enhancedBot = if (humanRole == US)
        params.enhancedBot
          .orElse(askEnhancedBot())
          .getOrElse(throw CancelNewGame)
      else
        false  // No enhanced US Bot so don't bother asking

      if (enhancedBot) {
        log(tr"\nNote:", Color.Info)
        log(separator(), Color.Info)
        log(tr"The victory conditions when playing against the Enhanced Jihadist Bot")
        log(tr"are identical to those when playing against the Standard Jihadist Bot.")
      }
      val difficulties = (humanRole, enhancedBot) match {
        case (US, true) =>
          List(Muddled)
        case (Jihadist, true) =>
          List(OffGuard)
        case (US, false) =>
          params.jihadistBotDifficulties
            .getOrElse(askDifficulties(Jihadist))
        case (Jihadist, false) =>
          params.usBotDifficulties
            .getOrElse(askDifficulties(US))
      }

      val enhBotDifficulty = (humanRole, enhancedBot) match {
        case (US, true) =>
          params.enhBotDifficulty
            .getOrElse(askEnhBotDifficulty(Jihadist))
        case (Jihadist, true) =>
          params.enhBotDifficulty
            .getOrElse(askEnhBotDifficulty(US))
        case (_, false) =>
          EnhBotNormal
      }

      val humanAutoRoll = params.autoDice
        .getOrElse(!askYorN(tr"\nDo you wish to roll your own dice? (y/n) "))

      val saveName = askGameName(tr"\nEnter a name for your new game (blank to cancel): ")
        .getOrElse(throw CancelNewGame)

      val showColor = params.showColor
        .getOrElse(true)

      game = initialGameState(
        saveName,
        scenario,
        gameLength,
        campaign,
        humanRole,
        humanAutoRoll,
        difficulties,
        showColor,
        enhancedBot,
        enhBotDifficulty)

      logSummary(game.scenarioSummary)
      printSummary(game.scoringSummary)

      if (campaign && scenario.startingMode == LabyrinthMode) {
        log(tr"\nNote:", Color.Info)
        log(separator(), Color.Info)
        log(tr"In a campaign game, both Mali and Nigeria begin the game as active countries.")
        log(tr"Place their respective country mats on the board in the lapsing boxes")
        log(tr"as instructed in rules 11.3.3.2 and 11.3.3.3")
      }

      if (scenario.cardsRemoved.nonEmpty) {
        log()
        log(tr"The following cards are removed for this scenario")
        log(separator())
        scenario
          .cardsRemoved
          .map(deck(_).toString)
          .foreach(log(_))
      }

      scenario.additionalSetup()

      game = game.copy(turn = 1)
      drawCardsForTurn()  // Display and save card draw for first turn
      saveGameState(Some(tr"Beginning of game"))
      playGame()
    }
    catch {
      case CancelNewGame =>
    }
  }

  val AbortCard = "abort card"
  case class ExitProgram(code: Int) extends Exception
  case object QuitGame    extends Exception
  case object AbortAction extends Exception
  case object CancelledByFerguson extends Exception

  def versionString = tr"Labyrinth Awakening: Bot Software (version $SOFTWARE_VERSION)"
  def displayVersion() = displayLine(tr"\n$versionString", Color.Info)

  // def doWarOfIdeas(country: Country)
  def main(args: Array[String]): Unit = {
    try {

      gamesDir.mkpath()  // Make sure the /games directory exists
      displayVersion()

      initialLanguage(args.toIndexedSeq) foreach I18n.setLanguage
      var cmdLineParams = parseCommandLine(args.toIndexedSeq)
      var configParams  = loadParamsFile(UserParams(), cmdLineParams.showConfigLoc)
      val finalParams   = configParams.overrideWith(cmdLineParams)
      finalParams.language foreach I18n.setLanguage
      if (cmdLineParams.showConfigLoc)
        throw ExitProgram(0)

      if (finalParams.listGames) {
        // List the saved games to the console and exit
        val saved = savedGames()
        if (saved.isEmpty)
          println(tr"You do not have any saved games")
        else {
          val fmt = tr"%%-%ds - %%s".format(longestString(saved))
          for (s <- saved)
            println(fmt.format(s, loadGameDescription(s)))
        }
      }
      else if (finalParams.resumeName.nonEmpty) {
        game = loadMostRecent(finalParams.resumeName.get)
        printSummary(game.actionSummary)
        playGame()
      }
      else if (finalParams.deleteName.nonEmpty) {
        (gamesDir/finalParams.deleteName.get).rmtree()
      }
      else if (finalParams.historyName.nonEmpty) {
        game = loadMostRecent(finalParams.historyName.get)
        entireGameHistory()
      }
      else
        programMainMenu(finalParams)
    }
    catch {
      case ExitProgram(code) =>
        // Ignoring the code as calling System.exit() from within
        // sbt causes sbt to exit and is a pain when testing.
        // System.exit(code)

      case t: Throwable =>
        System.err.println(t.stackTrace)
        pause(Some(tr"Press Enter to exit the program..."))
    }
  }

  def parseCommandLine(args: Seq[String]): UserParams = {
    import org.sellmerfud.optparse._
    def diffHelp(diffs: Seq[BotDifficulty]): Seq[String] = {
      val maxLen = longestString(diffs.map(_.name))
      val fmt = tr"%%-%ds - %%s".format(maxLen)
      diffs.map(d => fmt.format(d.name, tr(d.description)))
    }
    case class JihadDiff(diff: BotDifficulty)
    case class USDiff(diff: BotDifficulty)
    try {
      new OptionParser[UserParams] {
        addArgumentParser[JihadDiff] { arg =>
          if (isValidIdeology(arg))
            JihadDiff(BotDifficulty(arg))
          else
            throw new InvalidArgumentException(tr"  Invalid Jihadist ideology value '$arg'")
        }
        addArgumentParser[USDiff] { arg =>
          if (isValidUsResolve(arg))
            USDiff(BotDifficulty(arg))
          else
            throw new InvalidArgumentException(tr"  Invalid US resolve value '$arg'")
        }
        banner = tr"usage: awakening [options]"
        this.separator("")
        this.separator("Options:")
        val saved = savedGames()

        reqd[String]("-g", "--game=name", tr"Resume a game in progress") { 
          case (v, c) if saved.isEmpty =>
            throw new InvalidArgumentException(tr"  You do not have any saved games")
          case (v, c) =>
            c.copy(resumeName = Some(v))
        }

        flag("-l", "--list", tr"Display a list of saved games") {
          (c) => c.copy(listGames = true)
        }

        reqd[String]("", "--history=name", tr"Display game history") {
          case (v, c) if (saved.isEmpty) =>
            throw new InvalidArgumentException(tr"  You do not have any saved games")
          case (v, c) =>
            c.copy(historyName = Some(v))
        }

        reqd[String]("", "--delete=name", tr"Delete a game in progress") {
          case (v, c) if (saved.isEmpty) =>
            throw new InvalidArgumentException(tr"  You do not have any saved games")
          case (v, c) =>
            c.copy(deleteName = Some(v))
        }

        val scenarioHelp = tr"Select a scenario" +: scenarios.keys.toSeq
        reqd[String]("", "--scenario=name", scenarios.keys.toSeq, scenarioHelp: _*) {
          (v, c) => c.copy(scenarioName = Some(v))
        }

        reqd[String]("", "--side=us|jihadist", Seq("us","jihadist"), tr"Select a side to play") {
          (v, c) => c.copy(side = Some(if (v == "us") US else Jihadist))
        }

        reqd[Int]("", "--level=n", Seq.range(1, 7), tr"Select difficulty level (1 - 6)") {
          (v, c) => c.copy(level = Some(v))
        }

        reqd[String]("", "--dice=auto|human", Seq("auto", "human"), tr"How to roll the human player's dice",
                                                             tr"auto  - the program rolls them automatically",
                                                             tr"human - you enter your dice rolls manually") {
          (v, c) => c.copy(autoDice = Some(v == "auto"))
        }

        list[JihadDiff]("", "--ideology=x,y,z",
                       (tr"Comma separated list of Jihadist ideology values" +: diffHelp(AllJihadistLevels)): _*) {
          (v, c) =>
            val values = v.map { case JihadDiff(diff) => diff }.sorted.distinct
            c.copy(ideology = values)
        }

        list[USDiff]("", "--us-resolve=x,y,z",
                     (tr"Comma separated list of US resolve values" +: diffHelp(AllUSLevels)): _*) {
          (v, c) =>
            val values = v.map { case USDiff(diff) => diff }.sorted.distinct
            c.copy(usResolve = values)
        }
        val enhBotDiffValues = EnhBotDifficulty.All.map(d => d.name -> d).toMap
        reqd[EnhBotDifficulty]("", "--enh-bot-difficulty", enhBotDiffValues, tr"Enhanced Bot difficulty level") {
          (v, c) => c.copy(enhBotDifficulty = Some(v))
        }
        reqd[String]("", "--language=" + I18n.LanguageCodes.mkString("|"), I18n.LanguageCodes,
                     (tr"Select the language used by the program" +:
                      I18n.AllLanguages.map(l => s"${l.code} - ${l.name}")): _*) {
          (v, c) => c.copy(language = Some(v))
        }
        bool("", "--color", tr"Show colored log messages") {
          (v, c) => c.copy(showColor = Some(v))
        }
        bool("", "--enhanced-bot", tr"Use enhanced Bot (Jihadist Bot only)") {
          (v, c) => c.copy(enhancedBot = Some(v))
        }
        flag("-s", "--show-config-loc", tr"Display the location of the configuration file and exit.") {
          (c) =>
            c.copy(showConfigLoc = true)
        }
        flag("-v", "--version", tr"Display program version and exit") {
          (c) =>
            // The version is displayed when the program runs
            // So we just exit
            throw ExitProgram(0)
        }
      }.parse(args, UserParams())
    }
    catch {
      case e: OptionParserException =>
        println(e.getMessage)
        throw ExitProgram(1) }
  }


  case class UserParams(
    val resumeName: Option[String] = None,
    val deleteName: Option[String] = None,
    val listGames: Boolean = false,
    val historyName: Option[String] = None,
    val scenarioName: Option[String] = None,
    val campaign: Option[Boolean] = None,
    val gameLength: Option[Int] = None,
    val side: Option[Role] = None,
    val level: Option[Int] = None,
    val autoDice: Option[Boolean] = None,
    val ideology: List[BotDifficulty] = Nil,
    val usResolve: List[BotDifficulty] = Nil,
    val enhBotDifficulty: Option[EnhBotDifficulty] = None,
    val showColor: Option[Boolean] = None,
    val enhancedBot: Option[Boolean] = None,
    val showConfigLoc: Boolean = false,
    val language: Option[String] = None,
  ) {

    def jihadistBotDifficulties: Option[List[BotDifficulty]] = ideology match {
      case Nil => level.map(AllJihadistLevels.take(_))
      case xs  => Some(xs)
    }

    def usBotDifficulties: Option[List[BotDifficulty]] = usResolve match {
      case Nil => level.map(AllUSLevels.take(_))
      case xs  => Some(xs)
    }

    // Combine two params such that values in the
    def overrideWith(other: UserParams): UserParams = {
      UserParams(
        other.resumeName.orElse(resumeName),
        other.deleteName.orElse(deleteName),
        other.listGames || listGames,
        other.historyName.orElse(historyName),
        other.scenarioName.orElse(scenarioName),
        other.campaign.orElse(campaign),
        other.gameLength.orElse(gameLength),
        other.side.orElse(side),
        other.level.orElse(level),
        other.autoDice.orElse(autoDice),
        if (other.ideology.nonEmpty) other.ideology else ideology,
        if (other.usResolve.nonEmpty) other.usResolve else usResolve,
        other.enhBotDifficulty.orElse(enhBotDifficulty),
        other.showColor.orElse(showColor),
        other.enhancedBot.orElse(enhancedBot),
        language = other.language.orElse(language),
      )
    }
  }

  // Return the first config file that exists in the list of locations
  // where we look for it.
  def findConfigFile(): Option[Pathname] = {
    import scala.util.Properties.userHome
    val xdg_config = sys.env.get("XDG_CONFIG_HOME")
      .map(s => Pathname(s))
      .getOrElse(Pathname(userHome)  / ".config")
    List(
      Pathname(".") / "test_config",
      Pathname(".") / "awakening_config",
      Pathname(userHome) / "awakening_config",
      Pathname(userHome) / ".awakening_config",
      xdg_config / "awakening" / "awakening_config")
      .find(path => path.exists && path.isReadable)
  }

  // Determine the language to use before the command line is parsed
  // so that the help text and any error messages are translated.
  // A --language option on the command line takes precedence over the
  // language setting in the awakening_config file.
  def initialLanguage(args: Seq[String]): Option[String] = {
    import java.util.Properties
    val fromArgs = args.zipWithIndex.collectFirst {
      case (arg, _) if arg.startsWith("--language=") => arg.drop("--language=".length)
      case ("--language", i) if i + 1 < args.size    => args(i + 1)
    }
    def fromConfig = findConfigFile().flatMap { path =>
      try {
        val props = new Properties()
        path.reader { r => props.load(r) }
        Option(props.getProperty("language")).map(_.trim)
      }
      catch { case _: Throwable => None }
    }
    fromArgs.orElse(fromConfig).map(_.toLowerCase).filter(I18n.isValidLanguage)
  }

  def loadParamsFile(initialParams: UserParams, showConfigLoc: Boolean): UserParams = {
    import java.util.Properties
    import scala.util.Properties.userHome

    def readConfig(path: Pathname): UserParams = {
      try {
        var params = initialParams
        val props = new Properties()
        def propValue(name: String): Option[String] =
          Option(props.getProperty(name)).map(_.trim) match {
            case Some("") => None  // Treat empty values a non-existent
            case x        => x
          }
        path.reader { r => props.load(r) }

        propValue("scenario") foreach { value =>
          if (isValidScenario(value))
            params = params.copy(scenarioName = Some(value))
          else
            println(tr"Ignoring invalid scenario name ($value) in awakening_config file")
        }

        propValue("side") foreach { value =>
          value.toLowerCase match {
            case "jihadist" => params = params.copy(side = Some(Jihadist))
            case "us"       => params = params.copy(side = Some(US))
            case _ => println(tr"Ignoring invalid side name ($value) in awakening_config file")
          }
        }

        propValue("level") foreach { value =>
          if (List("1","2","3","4","5","6") contains value)
            params = params.copy(level = Some(value.toInt))
          else
            println(tr"Ignoring invalid level ($value) in awakening_config file")
        }

        propValue("dice") foreach { value =>
          value.toLowerCase match {
            case "auto"  => params = params.copy(autoDice = Some(true))
            case "human" => params = params.copy(autoDice = Some(false))
            case _ => println(tr"Ignoring invalid dice value ($value) in awakening_config file")
          }
        }

        propValue("ideology") foreach { value =>
          val tokens = value.split(",")
            .toList
            .map(_.trim)
            .filterNot(_ == "")
          if (tokens forall isValidIdeology)
            params = params.copy(ideology = tokens.distinct.map(BotDifficulty.apply).sorted)
          else
            println(tr"Ignoring invalid ideology value ($value) in awakening_config file")
        }

        propValue("us-resolve") foreach { value =>
          val tokens = value.split(",")
            .toList
            .map(_.trim)
            .filterNot(_ == "")
          if (tokens forall isValidUsResolve)
            params = params.copy(usResolve = tokens.distinct.map(BotDifficulty.apply).sorted)
          else
            println(tr"Ignoring invalid us-resolve value ($value) in awakening_config file")
        }

        propValue("color") foreach { value =>
          value.toLowerCase match {
            case "yes" => params = params.copy(showColor = Some(true))
            case "no"  => params = params.copy(showColor = Some(false))
            case _ => println(tr"Ignoring invalid color value ($value) in awakening_config file")
          }
        }

        propValue("enhanced-bot") foreach { value =>
          value.toLowerCase match {
            case "yes" => params = params.copy(enhancedBot = Some(true))
            case "no"  => params = params.copy(enhancedBot = Some(false))
            case _ => println(tr"Ignoring invalid enhanced-bot value ($value) in awakening_config file")
          }
        }

        propValue("language") foreach { value =>
          if (I18n.isValidLanguage(value))
            params = params.copy(language = Some(value.toLowerCase))
          else
            println(tr"Ignoring invalid language value ($value) in awakening_config file")
        }

        propValue("enhanced-bot-difficulty") foreach { value =>
          EnhBotDifficulty.fromStringOpt(value.toLowerCase) match {
            case Some(difficulty) => params = params.copy(enhBotDifficulty = Some(difficulty))
            case None =>println(tr"Ignoring invalid enhanced-bot value ($value) in awakening_config file")
          }
        }

        params
      }
      catch {
        case e: Throwable =>
          println(tr"Error reading $path: ${e.getMessage}")
          initialParams
      }
    }

    // Use the first config file that we find or return the
    // initial params there isn't any.
    findConfigFile()
      .map { path =>
        configPath = Some(path)
        if (showConfigLoc)
          displayLine(tr"\nUsing configuration file: [$path]", Some(Color.Yellow))
        readConfig(path)
      }
      .getOrElse {
        if (showConfigLoc)
          displayLine(tr"\nNo configuration file found", Some(Color.Red))
        initialParams
      }
  }

  val AllUSLevels = List(OffGuard,Competent,Adept,Vigilant,Ruthless,NoMercy)
  val AllJihadistLevels  = List(Muddled,Coherent,Attractive,Potent,Infectious,Virulent)

  val USLevels = Map(
    OffGuard.name  -> List(OffGuard),
    Competent.name -> List(OffGuard,Competent),
    Adept.name     -> List(OffGuard,Competent,Adept),
    Vigilant.name  -> List(OffGuard,Competent,Adept,Vigilant),
    Ruthless.name  -> List(OffGuard,Competent,Adept,Vigilant,Ruthless),
    NoMercy.name   -> List(OffGuard,Competent,Adept,Vigilant,Ruthless,NoMercy))

  val JihadistLevels = Map(
    Muddled.name    -> List(Muddled),
    Coherent.name   -> List(Muddled,Coherent),
    Attractive.name -> List(Muddled,Coherent,Attractive),
    Potent.name     -> List(Muddled,Coherent,Attractive,Potent),
    Infectious.name -> List(Muddled,Coherent,Attractive,Potent,Infectious),
    Virulent.name   -> List(Muddled,Coherent,Attractive,Potent,Infectious,Virulent))

  def askDifficulties(botRole: Role): List[BotDifficulty] = {
    val levels = if (botRole == US) AllUSLevels else AllJihadistLevels
    val fmt = "%%-%ds".format(longestString(levels.map(_.name)))

    def nextChoice(num: Int, prev: Option[BotDifficulty], levels: List[BotDifficulty]): List[(String, String)] =
      (prev, levels) match {
        case (_, Nil) => Nil
        case (None, (d@BotDifficulty(_, name, desc)) :: rest) =>
          (num.toString -> tr"${fmt.format(name)}: ${tr(desc)}") :: nextChoice(num+1, Some(d), rest)
        case (Some(BotDifficulty(_, pname, _)), (d@BotDifficulty(_, name, desc)) :: rest) =>
          (num.toString -> tr"${fmt.format(name)}: $pname plus ${tr(desc)}") :: nextChoice(num+1, Some(d), rest)
      }

    levels.take(askMenu(tr"Choose a difficulty level:", nextChoice(1, None, levels), allowAbort = false).head.toInt)
  }

  def isValidIdeology(name: String) =
    JihadistLevels.keys
      .exists(_.toLowerCase == name.toLowerCase)

  def isValidUsResolve(name: String) =
    USLevels.keys
      .exists(_.toLowerCase == name.toLowerCase)


  // Check to see if any automatic victory condition has been met.
  // Note: The WMD resolved in United States condition is checked by resolvePlots()
  def checkAutomaticVictory(oilPriceRole: Option[Role] = None): Unit = {
    def gameOver(victor: Role, reason: String): Unit = {
      val summary = tr"Victory condition met - $victor automatic victory!"
      log()
      log(separator())
      log(summary, Color.Info)
      log(reason, Color.Info)

      if (askExitAfterWin()) {
        // game = game.copy(turnActions = Nil)
        saveGameState(Some(summary))
        throw QuitGame
      }
      else {
        game = game.copy(ignoreVictory = true)
        log(tr"\nIgnoring $victor automatic victory.", Color.Info)
      }
    }

    // When victory Occurs as a result of Oil Price Spike being played, and both sides victory
    // conditon is met.  The side that played the card wins.
    if (!game.ignoreVictory) {
      val usVictoryMet = game.goodResources >= 12
      val jihadistVictoryMet = game.islamistResources >= 6 && (game.islamistAdjacency || isBot(Jihadist))
      val usHasMoreThanTwice = game.goodResources > game.islamistResources * 2
      val jihadistWinMsg = if (isBot(Jihadist))
        tr"${game.islamistResources} resources controlled by countries with Islamist Rule governance."
      else
        tr"${game.islamistResources} resources controlled by countries with Islamist Rule governance\n" +
          tr"and at least two of the countries are adjacent."

      if (oilPriceRole == Some(US) && usVictoryMet)
        gameOver(US, tr"${game.goodResources} resources controlled by countries with Good governance.")
      else if (oilPriceRole == Some(Jihadist) && jihadistVictoryMet) {
        gameOver(Jihadist, jihadistWinMsg)
      }
      else if (usVictoryMet && (!jihadistVictoryMet || usHasMoreThanTwice)) {
        val msg = if (jihadistVictoryMet)
          tr"${game.goodResources} resources controlled by countries with Good governance and this more\n" +
          tr"than twice the resources controlled by countries with Islamist Rule."
        else
          tr"${game.goodResources} resources controlled by countries with Good governance."
        gameOver(US, msg)
      }
      else if (jihadistVictoryMet)
        gameOver(Jihadist, jihadistWinMsg)
      else if (game.numGoodOrFair >= 15)
        gameOver(US, tr"${game.numGoodOrFair} Muslim countries have Fair or Good governance.")
      else if (game.totalCellsOnMap == 0 && isHuman(Jihadist))
        gameOver(US, tr"There are no cells on the map.")
      else if (game.numPoorOrIslamic >= 15 && game.prestige == 1) {
        val reason = tr"${game.numPoorOrIslamic} Muslim countries have Poor or Islamist rule governance " +
                      tr"and US prestige is 1."
        gameOver(Jihadist, reason)
      }
    }
  }

  def numUnresolvedPlots: Int = game.countries.foldLeft(0) { (sum, c) => sum + c.plots.size }


  sealed trait UserAction {
    def perform(param: Option[String]): Unit
  }

  case object PlayCard extends UserAction {
    override def perform(param: Option[String]): Unit =
      getActiveRole() match {
        case US => usCardPlay(param)
        case Jihadist => jihadistCardPlay(param)
      }
  }

  // This action is only take by the Human US player
  case object DiscardLast extends UserAction {
    override def perform(param: Option[String]): Unit = {
      askCardNumber(FromRole(US)::Nil, tr"Card # to discard (blank to cancel): ", param, allowAbort = false)
        .foreach { cardNumber =>
          val card = deck(cardNumber)
          decreaseCardsInHand(US, 1)
          // Auto-trigger events will trigger
          if (card.autoTrigger) {
            log(tr"\n\"${card.cardName}\" is being discarded, so the event triggers", Color.Event)
            log(separator())
            card.executeEvent(US)  // Role does not matter
          }
          addCardToDiscardPile(cardNumber)
          game = game.copy(turnActions = USDiscardedLastCard(cardNumber)::game.turnActions)
          saveGameState(Some(tr"US player discards last card [${cardNumAndName(cardNumber)}]"))
      }
    }
  }

  case class EndPhase(holdLastCard: Boolean) extends UserAction {
    override def perform(param: Option[String]): Unit = {
      val activeRole = getActiveRole()
      val phaseNum = actionPhaseCount(activeRole) + 1
      val bothHandsEmpty = numCardsInHand(US) == 0 && numCardsInHand(Jihadist) == 0
      val holdMsg = if (holdLastCard)
        tr", holding last card"
      else
        ""
      val endMsg = tr"End of ${ordinal(phaseNum)} $activeRole action phase$holdMsg"

      log(tr"\n$endMsg", Color.Info)
      // We resolve plots at the end of Jihadist action phase
      // only if both players have no cards left
      val numPlots = if (activeRole == US || bothHandsEmpty)
        resolvePlots()
      else
        0

      val endPhase = EndOfActionPhase(activeRole, phaseNum, numPlots)
      game = game.copy(
        targetsLastPhase = game.targetsThisPhase,
        targetsThisPhase = PhaseTargets(),
        turnActions = endPhase::game.turnActions
      )
      saveGameState(Some(endPhase.toString))


      if (bothHandsEmpty || (numCardsInHand(Jihadist) == 0 && holdLastCard))
        endTurn()
    }
  }

  case object RemoveCadre extends UserAction {
    override def perform(param: Option[String]): Unit = {
      val numRemoved = humanVoluntarilyRemoveCadre()
      if (numRemoved > 0) {
        game = game.copy(turnActions = VoluntaryCadreRemoval(numRemoved)::game.turnActions)
        saveGameState()
      }
    }
  }

  case object ShowState extends UserAction {
    override def perform(param: Option[String]): Unit = {
      showCommand(param)
    }
  }

  case object History extends UserAction {
    override def perform(param: Option[String]): Unit = {
      historyCommand(param)
    }
  }

  case object Rollback extends UserAction {
    override def perform(param: Option[String]): Unit = {
      rollback()
    }
  }

  case object Inspect extends UserAction {
    override def perform(param: Option[String]): Unit = {
      inspect()
    }
  }

  case object Adjust extends UserAction {
    override def perform(param: Option[String]): Unit = {
      adjustCommand(param)
    }
  }

  case object Quit extends UserAction {
    override def perform(param: Option[String]): Unit =
      throw QuitGame
  }

  case object Help extends UserAction {
    override def perform(param: Option[String]): Unit = {
      val help = tr"""|
        |Action prompt help
        |-----------------------------------------------------------------------------
        |This prompt shows the actions that can be taken during the current
        |action phase.  The action(s) above the dividing line pertain to game play
        |and those below the line allow you to view and manage the state of the game.
        |
        |To execute an action you simply type the name of the action.
        |For simplcity you actually only have to type the first character of the name.
        |After entering an action you will be prompted for the information needed to
        |complete that action.
        |
        |To avoid these extra prompts you can follow the action with an argument.
        |For example to play card #35 you would type:
        |p 35<enter>
        |
        |And because playing a card is done so often, for this action only you can
        |omit the action name and simply enter the card number:
        |35<enter>
        |
        |Entering Show, History, or Adjust will display a menu of options.
        |Once you become familiar with these actions you may want to skip the menu
        |by following the action with an argument.
        |
        |Use the argument 'help' or '?' to see help for the specific action.
        |For example, to see help for the show command, you would enter:
        |s ?<enter>
        |-----------------------------------------------------------------------------
        """.stripMargin
      displayLine(help)
    }
  }

  def getActiveRole(): Role = {
    game.turnActions
      .collect { case eoap: EndOfActionPhase => eoap.role.opponent }
      .headOption
      .getOrElse(Jihadist)
  }

  def getCurrentPhaseCardPlays(): List[CardPlay] =
    game.turnActions
      .takeWhile {
        case _: EndOfActionPhase => false
        case _ => true
      }
      .collect { case a: CardPlay => a }

  def numCardsPlayedInCurrentPhase() = {
    getCurrentPhaseCardPlays()
      .map(_.numCards)
      .sum
  }

  def actionPhaseCount(role: Role) = {
    game.turnActions
      .count {
        case EndOfActionPhase(`role`, _, _) => true
        case _ => false
      }
  }


  // ---------------------------------------------------
  // This is the main prompt for taking an action during
  // the game.
  def actionPhasePrompt(): (UserAction, Option[String]) = {
    // The action names are typed by the user, so they are not translated.
    val PlayCardName = "Play card"
    def getResponse(prompt: String, options: Seq[String], allowInt: Boolean, allow2Ints: Boolean): Option[(String, Option[String])] = {
      val HELP = raw"(?i)(?:\?|he|hel|help)".r
      val TWO_INTS = raw"(\d+)(?:,\s*|\s+,?\s*)(\d+)".r
      readLine(prompt) match {
        case null | "" => None
        case TWO_INTS(i, j) if allow2Ints =>
          Some((PlayCardName, Some(s"$i $j")))
        case TWO_INTS(_, _) =>
          println(tr"You cannot play 2 cards at this time.")
          getResponse(prompt, options, allowInt, allow2Ints)
        case INTEGER(i) if allowInt =>
          Some((PlayCardName, Some(i)))
        case INTEGER(_) =>
          println(tr"You cannot play a card at this time.")
          getResponse(prompt, options, allowInt, allow2Ints)
        case input =>
          val (cmd::param) = input.trim.split(" ", 2).toList
          cmd match {
            case "" =>
              None
            case HELP() =>
              Some(("?", None))
            case s =>
              matchOne(s.trim, options) match {
                case Some(c) => Some((c, param.lastOption))
                case _ => getResponse(prompt, options, allowInt, allow2Ints)
              }
          }
      }
    }

    val activeRole = getActiveRole()
    val numCardsPlayed = numCardsPlayedInCurrentPhase()
    val numInHand = numCardsInHand(activeRole)
    val isUSHuman = activeRole == US && isHuman(US)
    val isJihadistHuman = activeRole == Jihadist && isHuman(Jihadist)
    val isEnhJihadistBot = activeRole == Jihadist && isBot(Jihadist) && game.botEnhancements
    val canPlay = numCardsPlayed < 2 && numInHand > 0
    val canPlay2 = numCardsPlayed == 0 && numInHand > 1 && isEnhJihadistBot && game.enhBotDifficulty == EnhBotNormal
    val canDiscard = isUSHuman && numInHand == 1 && !game.jihadistIdeology(Infectious)
    val canEndPhase = numCardsPlayed == 2 || numInHand == 0 ||
      (isUSHuman && numInHand == 1 && !game.jihadistIdeology(Infectious))
    val canCadre = isJihadistHuman && game.hasCountry(_.hasCadre)
    val canRoll = mostRecentSaveNumber(game.saveName).getOrElse(0) > 0

    def choice(test: Boolean, name: String, action: UserAction) = if (test)
      Some((name, action))
    else
      None
    val (holdLast, holdMsg) = if (isUSHuman && numInHand == 1)
      (true, " (holding last card)")
    else
      (false, "")
    val mainChoices = ListMap(List(
      choice(canPlay,     PlayCardName, PlayCard),
      choice(canDiscard,  "Discard last card (with no effect)", DiscardLast),
      choice(canCadre,    "Volunatary cadre removal", RemoveCadre),
      choice(canEndPhase, s"End action phase$holdMsg", EndPhase(holdLast)),
    ).flatten:_*)

    val otherChoices = ListMap(List(
      choice(true,    "Show", ShowState),
      choice(true,    "History", History),
      choice(canRoll, "Rollback", Rollback),
      choice(canRoll, "Inspect", Inspect),
      choice(true,    "Adjust", Adjust),
      choice(true,    "Quit", Quit),
      choice(true,    "?", Help),
    ).flatten:_*)

    val options = (mainChoices.keysIterator ++ otherChoices.keysIterator).toSeq
    val reserves = if (activeRole == Jihadist)
      tr"${amountOf(game.reserves.jihadist, "Op")} in reserve"
    else
        tr"${amountOf(game.reserves.us, "Op")} in reserve"
    val phaseNum = actionPhaseCount(activeRole) + 1
    val phase = if (isHuman(activeRole))
      tr"$activeRole Player's ${ordinal(phaseNum)} action phase"
    else
      tr"$activeRole Bot's ${ordinal(phaseNum)} action phase"
    val turn = tr"Turn ${game.turn}"
    val played = if (numCardsPlayed == 1) tr"$numCardsPlayed Card played" else tr"$numCardsPlayed Cards played"
    val drawPile = tr"${numCardsInDrawPile()} in draw pile"
    val inHand = tr"$numInHand in hand"
    val lineLen = 56

    def formatLine(left: String, right: String): String = {
      val padLen = lineLen - 4 - left.length - right.length
      val pad = " " * padLen
      tr"| $left$pad$right |"

    }

    displayLine()
    displayLine(separator(lineLen, char = '='), Color.Info)
    displayLine(formatLine(phase, turn), Color.Info)
    displayLine(formatLine(played, inHand), Color.Info)
    displayLine(formatLine(reserves, drawPile), Color.Info)
    displayLine(separator(lineLen, char = '='), Color.Info)
    displayLine()
    for (display <- mainChoices.keysIterator)
      displayLine(display)
    displayLine(separator(lineLen), Color.Info)
    displayLine(otherChoices.keysIterator.mkString(" | "))
    displayLine(separator(lineLen, char = '='), Color.Info)
    getResponse(tr"Action: ", options, canPlay, canPlay2) match {
      case Some((actionName, param)) =>
        val action = mainChoices.getOrElse(actionName, otherChoices(actionName))
        (action, param)
      case None => actionPhasePrompt()
    }
  }

  def askEndTruce(): Unit = {
    game.muslims.find(_.truce)
      .foreach { truceCountry =>
        val name = truceCountry.name
        val cost = truceCountry.resourceValue
        val (hasResources, resourceName) = game.humanRole match {
          case US => (game.prestige >= cost, "prestige")
          case Jihadist => (game.funding >= cost, "funding")
        }
        val prompt = tr"\nDo you wish to decrease $resourceName by $cost to end the TRUCE in $name? (y/n) "
        if (hasResources && askYorN(prompt)) {
            log(tr"\nThe $US chooses to end the TRUCE in $name.")
            if (isHuman(Jihadist))
              decreaseFunding(cost)
            else
              decreasePrestige(cost)
            removeTruceMarker(name)
            pause()
        }
      }
  }

  // ---------------------------------------------
  // Process user actions until the user quits the game
  // Assumes the global `game` variable has been initialized!
  def playGame(): Unit = {

    @tailrec def actionLoop(lastAction: Option[UserAction]): Unit = {
      val activeRole = getActiveRole()

      checkAutomaticVictory() // Will Exit game if auto victory has been achieved

      if (game.muslims.exists(_.truce)) {
        // The #239 Truce card does not specify
        // that the Truce must be ended on the
        // player's own turn so we check at the
        // start of any turn.
        // First we give the Bot a chance to end the Truce
        // (Currently only the Enhanced Jihadist Bot will do so)
        // Then we ask the Human player.
        if (isBot(Jihadist) && game.botEnhancements) {
          // The Enhanced Bot must know the Major Jihad Priority
          // when determining if it wants to end the truce
          // so we all resetStaticData()
          JihadistBot.resetStaticData()
          JihadistBot.endTruceInMajorJihadPriority()
        }

        // If there is still a truce in effect then give the user
        // a chance to end it.
        askEndTruce()
      }

      // If it is the Jihadist Bot's turn it may
      // voluntarily remove cadres
      if (activeRole == Jihadist && isBot(Jihadist))
        JihadistBot.voluntaryCadreRemoval()

      // If we are at the end of the action phase allow the user
      // to bypass the menu
      val numCardsPlayed = numCardsPlayedInCurrentPhase()
      val numInHand = numCardsInHand(activeRole)
      val owner = if (isHuman(activeRole))
        tr"your"
      else
        tr"$activeRole Bot's"
      val isUSHuman = activeRole == US && isHuman(US)
      val canEndPhase = numCardsPlayed == 2 || numInHand == 0
      val promptCanFollowAction =
        lastAction == Some(PlayCard) ||
        lastAction == Some(DiscardLast) ||
        lastAction == Some(EndPhase(false))

      val promptLine1 = if (numCardsPlayed == 2)
        tr"Two cards have been played."
      else
        tr"No cards remaining in $owner hand."
      val endPrompt =
        tr"""|
            |$promptLine1
            |End the current $activeRole action phase? (y/n) """.stripMargin

      if (canEndPhase && promptCanFollowAction && askYorN(endPrompt)) {
        val action = EndPhase(false)
        action.perform(None)
        actionLoop(Some(action))
      }
      else {
        val (action, param) = actionPhasePrompt()
        action.perform(param)
        actionLoop(Some(action))
      }
    }

    try actionLoop(None)
    catch {
      // Expected exception, all others bubble up
      case QuitGame =>
    }
  }

  // The Jihadist play can voluntarily remove cadre markers on the map
  // (To avoid giving the US an easy prestige bump)
  // Returns number of cadres removed
  def humanVoluntarilyRemoveCadre(): Int = {
    var firstOne = true
    def nextCadre(): Int = {
      val candidates = countryNames(game.countries.filter(_.hasCadre))
      if (candidates.nonEmpty) {
        sealed trait Choice
        case class Target(name: String) extends Choice
        case object Cancel extends Choice
        val choices = candidates.map(n => Target(n) -> n) :+
          (Cancel -> tr"Finished removing cadres")
        askMenu(tr"Remove cadre in which country: ", choices, allowAbort = false).head match {
          case Cancel =>
            0
          case Target(target) =>
            val num = askInt(tr"\nRemove how many cadres from $target:", 0, game.getCountry(target).cadres)
            if (num > 0) {
              if (firstOne) {
                log(tr"\n$Jihadist voluntary cadre removal", Color.Info)
                log(separator(), Color.Info)
              }
              firstOne = false
              removeCadresFromCountry(target, num)
            }
            num + nextCadre()
        }
      }
      else
        0
    }

    if (game.hasCountry(_.hasCadre))
      nextCadre()
    else {
      displayLine(tr"\nThere are no cadres on the map.", Color.Info)
      pause()
      0
    }
  }

  // If there is a param, then we process the param and return.
  // If there is no param, then we loop showing a menu of options
  // until the user exits the menu with no action.
  def showCommand(param: Option[String]): Unit = {
    def displayHelp(): Unit = {
      val help = tr"""|
        |Show command help
        |-----------------------------------------------------------------------------
        |If you enter the 'show' command with no arguments you will see a menu.
        |
        |You can bypass the menu by following the command with an argument.
        |The argument can be shortend to it a unique prefix of the argument.
        |For example: 's sum'  is equivalent to 'show summary'
        |
        |s summary   -- Game summary including score
        |s <country> -- Show status of a the named country
        |s actions   -- The list of actions for the current turn
        |s scenario  -- Scenario information and difficulty level
        |s caliphate -- Countries that are part of the caliphate
        |s civil war -- Countries in civil war
        |s targets   -- Countries targeted this/last action phase
        |s draw pile -- Cards in the draw pile (or in US/Jihadist hand)
        |s discarded -- Cards in the discard pile
        |s removed   -- Cards removed from the game
        |s all       -- Entire game state
        |s help      -- Show this help message
        |
        |When showing the status of countries you can specify multiple names
        |separated by commas.
        |For example: s syr,egy,iraq  would show the status Syria, Egypt and Iraq.
        |-----------------------------------------------------------------------------
      """.stripMargin
      displayLine(help)
  }

    val options = List(
      "all", "actions", "summary", "scenario", "caliphate", "civil war",
      "targets", "draw pile", "discarded", "removed", "help"
    ) ::: countryNames(game.countries)
    val menuChoices = List(
      choice(true, Some("summary"),    tr"Game summary and score"),
      choice(true, Some("country"),    "Countries"),
      choice(true, Some("actions"),    tr"Actions this turn"),
      choice(true, Some("scenario"),   tr"Scenario information"),
      choice(true, Some("caliphate"),  tr"Calipate countries"),
      choice(true, Some("civil war"),  tr"Countries in Civil War"),
      choice(true, Some("targets"),    tr"Countries targeted this/last action phase"),
      choice(true, Some("draw pile"),  tr"Cards in draw pile (or hands)"),
      choice(true, Some("discarded"),  tr"Cards in discard pile"),
      choice(true, Some("removed"),    tr"Cards removed from the game"),
      choice(true, Some("all"),        tr"Entire game state"),
      choice(true, None,               "Finished"),
    ).flatten

    // This function assumes entity is valid!
    def showEntity(entity: String): Unit = {
      entity match {
        case "summary"    => printSummary(game.scoringSummary); printSummary(game.statusSummary)
        case "actions"    => printSummary(game.actionSummary)
        case "scenario"   => printSummary(game.scenarioSummary)
        case "caliphate"  => printSummary(game.caliphateSummary)
        case "civil war"  => printSummary(game.civilWarSummary)
        case "targets"     => printSummary(game.targetSummary)
        case "draw pile"  => printSummary(game.deckSummary)
        case "discarded"  => printSummary(game.discardedCardsSummary)
        case "removed"    => printSummary(game.removedCardsSummary)
        case "all"        => printGameState()
        case "help"       => displayHelp()
        case name         => printSummary(game.countrySummary(name))
      }
    }

    def showCountries(): Unit = {
      val prompt = tr"\nShow which country (blank to cancel): "
      val candidates = countryNames(game.countries)
      askOneOf(prompt, candidates, None, true, false, CountryAbbreviations)
        .foreach { name =>
          printSummary(game.countrySummary(name))
          showCountries()
        }
    }


    def showMenu(): Unit = {
      askMenu(tr"Show Game Information", menuChoices, allowAbort = false).head match {
        case Some("country") =>
          showCountries()
          showMenu()

        case Some(option) =>
          showEntity(option)
          pause()
          showMenu()

        case None =>
      }
    }

    val HELP  = """(?:\?|--help|-h)""".r
    param.map(_.trim) match {
      case Some(param) if HELP.matches(param) =>
        showEntity("help")

      case Some(param) if param.contains(",") =>
        param.split(raw"\s*,\s*").filter(_ != "").toList match {
          case Nil =>
            displayLine(tr"Invalid input.")
          case paramEntries =>
            paramEntries
              .foreach { possibleName =>
                matchOneCL(possibleName, countryNames(game.countries), CountryAbbreviations) match {
                  case Right(name) =>
                    printSummary(game.countrySummary(name))
                  case Left(MatchOneError(msg, ambiguous)) =>
                    displayLine()
                    displayLine(msg)
                    if (ambiguous.nonEmpty) {
                      displayLine(tr"Can be one of: ${ambiguous.mkString(", ")}")
                    }
                }
              }
        }

      case Some(param) if param != "" =>
        askOneOf(tr"Show: ", options, Some(param), true, false, CountryAbbreviations)
          .foreach(showEntity)

      case _ =>
        showMenu()
    }
  }

  // Print the entire game state to stdout
  def printGameState(): Unit = {
    def printCountries(title: String, countries: List[String]): Unit = {
      println()
      displayLine(title, Color.Info)
      displayLine(separator(char = '='), Color.Info)
      if (countries.isEmpty)
        println(tr"none")
      else
        for (name <- countries; SummaryEntry(text, color) <- game.countrySummary(name).entries)
          displayLine(text, color)
    }

    printSummary(game.scenarioSummary)
    printCountries(tr"Muslim Countries with Good Governance",  countryNames(game.muslims.filter(_.isGood)))
    printCountries(tr"Muslim Countries with Fair Governance",  countryNames(game.muslims.filter(_.isFair)))
    printCountries(tr"Muslim Countries with Poor Governance",  countryNames(game.muslims.filter(_.isPoor)))
    printCountries(tr"Muslim Countries under Islamic Rule",    countryNames(game.muslims.filter(_.isIslamistRule)))
    printCountries(tr"Untested Muslim Countries",    countryNames(game.muslims.filter(_.isUntested)))
    printCountries(tr"Non-Muslim Countries with Hard Posture", countryNames(game.nonMuslims.filter(_.isHard)))
    printCountries(tr"Non-Muslim Countries with Soft Posture", countryNames(game.nonMuslims.filter(_.isSoft)))
    printCountries(tr"Untested Non-Muslim Countries", countryNames(game.nonMuslims.filter(_.isUntested)))
    val iranSpecial = game.nonMuslims.find(_.iranSpecialCase).map(_.name)
    if (iranSpecial.nonEmpty)
      printCountries(tr"Iran Special Case", iranSpecial.toList)
    printSummary(game.scoringSummary)
    printSummary(game.statusSummary)
    printSummary(game.targetSummary)
    if (game.useExpansionRules) {
      printSummary(game.civilWarSummary)
      printSummary(game.caliphateSummary)
    }
    printSummary(game.removedCardsSummary)
  }



  // Test to see if the event should trigger and if so
  // perform the event.
  def performTriggeredEvent(opponentRole: Role, card: Card): Unit = {
    if (card.autoTrigger)
      performCardEvent(card, opponentRole, triggered = true)
    else if (card.eventWillTrigger(opponentRole))
      opponentRole match {
        case Jihadist => JihadistBot.performTriggeredEvent(card)
        case US       => USBot.performTriggeredEvent(card)
      }
    else
      log(tr"\n%s event \"%s\" has no effect".format(card.association, card.cardName), Color.Event)
    pause()
  }

  // The Intel Community event allows the US to play an additional card during
  // the action phase.  Hence the `additional` parameter.
  def usCardPlay(param: Option[String], additional: Boolean = false): Unit = {

    askCardNumber(FromRole(US)::Nil, tr"US Card # ", param, allowAbort = false) foreach { cardNumber =>
      val card = deck(cardNumber)
      val savedState = game

      decreaseCardsInHand(US, 1)
      if (additional)
        addAdditionalCardToPlayedCard(card.number)  // Add card to most recent PlayedCard
      else
        addPlayedCard(US, card.number)  // Add the card to the list of plays for the turn.

      cachedEventPlayableAnswer = None

      logCardPlay(US, card)
      try {
        def cancelForFerguson = if (isBot(Jihadist))
          JihadistBot.willCancelUSEventForFerguson(card)
        else
          askYorN(tr"Do you wish to cancel the play of this US associated card? (y/n) ")

        // When the Ferguson event is in effect, the Jihadist player
        // may cancel the play of any US associated card.
        // If the JihadistBot is playing it will cancel the next one played by the US.
        if (lapsingEventInPlay(Ferguson) && card.association == US && cancelForFerguson) {
          log(tr"\nThe Jihadist chooses to use Ferguson to cancel ${card.numAndName}.", Color.Info)
          log(tr"It is discarded without effect.", Color.Info)
          addCardToDiscardPile(card.number)
          removeLapsingEvent(Ferguson)
        }
        else
          game.humanRole match {
            case US => humanUsCardPlay(card, ignoreEvent = false)
            case _  => USBot.cardPlay(card, ignoreEvent = false)
          }

        // Note: There currently no events that allow the US player to return
        // the card to hand. But we account for this in case it becomes
        //  possible in future expansion
        if (ignoreDiscardAtEndOfTurn()) {
          increaseCardsInHand(US, 1)
        }
        else {
          // If Reassessment was done, or if a seond card was used by the evnet
          // then there is a second card to discard.
          // Note: A second card being used by an event is NOT the same
          // as an event allowing an additional card to be played.
          // An additional card will come through here on its own and be
          // discarded at that time.
          // If we are processing an "additional" card then there will
          // never be another card to discard.
          val toDiscard = if (additional)
            List(cardNumber)
          else
            cardsInPlay(ignoreAdditional = true)

          for (n <- toDiscard) {
            // The discard process is a bit complicated because
            // some when an event is played the card may have been removed from the game
            // moved to the lapsing box/1st plot box, kept in the user's hand, etc.
            if (!game.cardsRemoved.contains(n) &&
                !game.cardsLapsing().contains(n) &&
                !game.isFirstPlot(n)) {
              addCardToDiscardPile(n)
            }
          }
        }


        setIgnoreDiscardAtEndOfTurn(false)  // Reset for next turn
        // When an additional card is played it will be saved as part
        // of the primary card play.
        if (!additional)
          saveGameState()
      }
      catch {
        case AbortAction if additional => throw AbortAction // Abort back to the original card.
        case AbortAction =>
          println(tr"\n>>>> Aborting the current card play <<<<")
          println(separator())
          displayGameStateDifferences(game, savedState)
          game = savedState
      }
    }
  }


  // Once the user enters a valid command (other than using reserves), then in order to
  // abort the command in progress they must type 'abort' at any prompt during the turn.
  // We will then roll back to the game state as it was before the card play.
  def humanUsCardPlay(card: Card, ignoreEvent: Boolean): Unit = {
    val maxOps        = (card.ops + game.reserves.us) min 3
    val ExecuteEvent  = tr"Execute event"
    val WarOfIdeas    = "War of ideas"
    val Deploy        = "Deploy"
    val RegimeChg     = "Regime change"
    val RegimeChgDisp = if (card.ops == 3) RegimeChg else tr"$RegimeChg (using reserves)"
    val Withdraw      = "Withdraw"
    val WithdrawDisp = if (card.ops == 3) Withdraw else tr"$Withdraw (using reserves)"
    val Disrupt       = "Disrupt"
    val Alert         = "Alert"
    val AlertDisp     = if (card.ops == 3) Alert else tr"$Alert (using reserves)"
    val Reassess      = "Reassessment"
    val AddReserves   = tr"Add to reserves"
    val AbortCard     = tr"Abort card"

    var reservesUsed  = 0
    var secondCard: Option[Card] = None  // For reassessment only
    def opsAvailable = (card.ops + reservesUsed) min 3


    def promptForSecondCard(): Card = {
      println(tr"\nYou must play a second 3 Ops card.")
      askCardNumber(FromRole(US)::Nil, tr"Enter # of second 3 Ops card: ", allowNone = true, opsRequired = Set(3)) match {
        case None =>
          throw AbortAction
        case Some(cardNum) =>
          val card2 = deck(cardNum)
          if (lapsingEventInPlay(Ferguson) && card2.association == US) {
            displayLine(tr"\nFerguson is in effect, so the Jihadist will cancel any US associated card.", Color.Info)
            sealed trait Choice
            case object Another extends Choice
            case object Abort extends Choice
            case object Proceed extends Choice
            val choices = List(
              Another -> tr"Choose another 3 Ops card",
              Abort   -> tr"Abort the Reassessment action",
              Proceed -> tr"Play this card anyway")
            askMenu(tr"What do you wish to do:", choices).head match {
              case Another => promptForSecondCard()
              case Abort   => throw AbortAction
              case Proceed =>
                log(tr"${card2.numAndName} is discarded without effect due to Ferguson being in effect", Color.Event)
                log(tr"The reassessment action is cancelled", Color.Event)
                addPlayedCard(US, cardNum)
                addCardToDiscardPile(cardNum)
                removeLapsingEvent(Ferguson)
                throw CancelledByFerguson
            }
          }

          decreaseCardsInHand(US, 1)
          // Replace the head card play with a reassessment
          game = game.copy(turnActions = PlayedReassement(card.number, card2.number) :: game.turnActions.tail)
          logCardPlay(US, card2, opsOnly = true)
          card2
      }
    }

    // Prompt for which activity the US player wishes to conduct.
    // Event (if possible) or a specific type of Operation.
    @tailrec def getCardActivity(): String = {
      val oppOrAutoTrigger = card.eventWillTrigger(Jihadist) || card.autoTrigger
      val eventPlayable = !ignoreEvent && card.eventIsPlayable(US)
      val showDeploy = game.deployPossible(maxOps) || oppOrAutoTrigger
      val showRegimeChange = maxOps >= 3 && ((game.usPosture == Hard && game.regimeChangeTargets.nonEmpty) || oppOrAutoTrigger)
      val showWithdraw = maxOps >= 3 && ((game.usPosture == Soft && game.withdrawFromTargets.nonEmpty) || oppOrAutoTrigger)
      val showDisrupt = game.disruptTargets(maxOps).nonEmpty || oppOrAutoTrigger
      val showAlert = maxOps >= 3 && (game.alertTargets.nonEmpty || oppOrAutoTrigger)
      val showReassess = firstCardOfPhase(US) && card.ops == 3 && hasCardInHand(US)
      val showAddReserves = card.ops < 3 && game.reserves.us < 2
      val actions = List(
        choice(eventPlayable,    ExecuteEvent, ExecuteEvent),
        choice(true,             WarOfIdeas, WarOfIdeas),
        choice(showDeploy,       Deploy, Deploy),
        choice(showRegimeChange, RegimeChg, RegimeChgDisp),
        choice(showWithdraw,     Withdraw, WithdrawDisp),
        choice(showDisrupt,      Disrupt, Disrupt),
        choice(showAlert,        Alert, AlertDisp),
        choice(showReassess,     Reassess, Reassess),
        choice(showAddReserves,  AddReserves, AddReserves),
        choice(true,             AbortCard, AbortCard),
      ).flatten

      println(tr"\nYou have ${opsString(opsAvailable)} available and ${opsString(game.reserves.us)} in reserve")
      askMenu(tr"$US action: ", actions).head match {
        case AbortCard =>
          if (askYorN(tr"Really abort? (y/n) "))
            throw AbortAction
          else
            getCardActivity()

        case Reassess =>
            secondCard = Some(promptForSecondCard())
            Reassess

        case action =>
          action
      }
    }

    def performCardActivity(activity: String): Boolean = {
      def doit(condition: Boolean, msg: String)(code: => Unit): Boolean = {
        if (condition)
          code
        else
          log(msg, Color.Info)

        condition
      }

      val result = activity match {
        case AddReserves =>
          addToReserves(US, card.ops)
          true
        case ExecuteEvent =>
          performCardEvent(card, US)
          true
        case WarOfIdeas =>
          humanWarOfIdeas(opsAvailable)
          true
        case Deploy =>
          doit(
            game.deployPossible(opsAvailable),
            tr"\nA deploy operation is not currently possible with ${opsString(opsAvailable)}."
          ) {
            humanDeploy(opsAvailable)
          }
        case Disrupt =>
          doit(
            game.disruptTargets(opsAvailable).nonEmpty,
            tr"\nA disrupt operation is not currently possible with ${opsString(opsAvailable)}."
          ) {
            humanDisrupt(opsAvailable)
          }
        case Reassess =>
          humanReassess()
          true
        case RegimeChg =>
          doit(
            game.regimeChangePossible(opsAvailable),
            tr"\nA regime change operation is not currently possible."
          ) {
            humanRegimeChange()
          }
        case Withdraw =>
          doit(
            game.withdrawPossible(opsAvailable),
            tr"\nA withdraw operation is not currently possible."
          ) {
            humanWithdraw()
          }
        case Alert =>
          doit(
            game.alertPossible(opsAvailable),
            tr"\nAn alert operation is not currently possible with ${opsString(opsAvailable)}."
          ) {
            humanAlert()
          }
        case _ =>
          throw new IllegalStateException(s"performCardActivity() - Invalid US activity: $activity")
      }
      pause()
      result
    }

    sealed trait PerformOption {
      def isPrimary: Boolean
      def menuText: String
    }
    case class PerformCardActivity(action: String) extends PerformOption {
      override def isPrimary = true
      override def menuText = if (action == ExecuteEvent)
        tr"Execute the ${card.cardName} event"
      else
        tr"Perform $action operation with ${opsString(opsAvailable)}"
    }
    case object UseReserves extends PerformOption {
      override def isPrimary = true
      override def menuText = tr"Expend reserves (${opsString(game.reserves.us)})"
    }
    case class TriggerCardEvent(card: Card) extends PerformOption {
      override def isPrimary = true
      override def menuText = if (card.association == Jihadist)
        tr"Trigger $Jihadist event [${card.cardName}]"
      else
        tr"Trigger automatic event [${card.cardName}]"

    }
    case object AbortOption extends PerformOption {
      override def isPrimary = false
      override def menuText = tr"Abort card"
    }

    def processOptions(options: List[PerformOption]): Unit = {
      // If there is only 1 primary then set the options to
      // a single entry so the menu is not displayed.
      val choices = {
        val primary = options.filter(_.isPrimary)
        if (primary.size == 1)
          primary.map(o => o -> o.menuText)
        else
          options.map(o => o -> o.menuText)
      }
      // Ask what happens next
      val option = askMenu(tr"What happens next:", choices).head

      val updatedOptions = option match {
        case PerformCardActivity(activity) =>
          // If the activity was peformed or if there is no trigger option
          // then remove this option
          val haveTrigger = options.exists {
            case TriggerCardEvent(_) => true
            case _ => false
          }
          if (performCardActivity(activity) || !haveTrigger)
            options.filterNot(opt => opt == option || opt == UseReserves)
          else
            options

        case TriggerCardEvent(c) =>
          performTriggeredEvent(Jihadist, c)
          options.filterNot(_ == option)

        case UseReserves =>
          reservesUsed = game.reserves.us
          log(tr"\n$US player expends their reserves of ${opsString(reservesUsed)}", Color.Info)
          game = game.copy(reserves = game.reserves.copy(us = 0))
          options.filterNot(_ == option)

        case AbortOption =>
          if (askYorN(tr"Really abort? (y/n) "))
            throw AbortAction
          options
      }

      // If only abort is left then we are finished.
      if (updatedOptions.exists(_.isPrimary))
          processOptions(updatedOptions)
    }

    val activity = getCardActivity()

    // Regime Change and Alert always require 3 Ops.
    // If the card does not have three Ops then we go ahead and
    // and have the player expend the reserves as a convenience.

    if ((activity == RegimeChg || activity == Alert || activity == Withdraw) && card.ops < 3) {
      displayLine(tr"\nThe $activity operation requires 3 Ops.", Color.Info)
      reservesUsed = game.reserves.us
      log(tr"$US player expends their reserves of ${opsString(reservesUsed)}", Color.Info)
      game = game.copy(reserves = game.reserves.copy(us = 0))
    }


    val initialOptions = new ListBuffer[PerformOption]

    initialOptions += PerformCardActivity(activity)
    if (opsAvailable < 3 && game.reserves.us > 0 && activity != ExecuteEvent && activity != AddReserves)
      initialOptions += UseReserves
    if (card.autoTrigger || card.association  == Jihadist)
      initialOptions += TriggerCardEvent(card)
    secondCard.foreach { card =>
      if (card.autoTrigger || card.association  == Jihadist)
        initialOptions += TriggerCardEvent(card)
    }
    if (initialOptions.size > 1)
      initialOptions += AbortOption

    try processOptions(initialOptions.toList)
    catch {
      // If cancelled then we just return from this function.
      case CancelledByFerguson =>
    }
  }

  // This method allows the human player to execute an operation with the
  // given number of Ops.  This is called by some event card actions.
  def humanExecuteOperation(ops: Int): Unit = {
    val WarOfIdeas   = "War of Ideas"
    val Deploy       = "Deploy"
    val RegimeChg    = "Regime change"
    val Withdraw     = "Withdraw"
    val Disrupt      = "Disrupt"
    val Alert        = "Alert"
    val Reserves     = tr"Add 1 OP to reserves"
    val actions = List(
      choice(true,                              WarOfIdeas, WarOfIdeas),
      choice(game.deployPossible(ops),          Deploy, Deploy),
      choice(game.regimeChangePossible(ops),    RegimeChg, RegimeChg),
      choice(game.withdrawPossible(ops),        Withdraw, Withdraw),
      choice(game.disruptTargets(ops).nonEmpty, Disrupt, Disrupt),
      choice(game.alertPossible(ops),           Alert, Alert),
      choice(game.reserves.us < 2,              Reserves, Reserves)
    ).flatten
    askMenu(tr"$US action:", actions).head match {
      case WarOfIdeas => humanWarOfIdeas(ops)
      case Deploy     => humanDeploy(ops)
      case RegimeChg  => humanRegimeChange()
      case Withdraw   => humanWithdraw()
      case Disrupt    => humanDisrupt(ops)
      case Alert      => humanAlert()
      case _          => addToReserves(US, 1)
    }
  }

  def humanWarOfIdeas(ops: Int): Unit = {
    log()
    log(tr"$US attempts War of Ideas operation with ${opsString(ops)}")
    val target = askCountry(tr"War of Ideas in which country: ", game.warOfIdeasTargets(ops))
    addOpsTarget(target)
    performWarOfIdeas(target, ops)
  }

  // Troops can always deploy to the track.

  def humanDeploy(ops: Int): Unit = {
    log()
    log(tr"\n$US performs a Deploy operation")
    log(separator())
    // If the only
    val (from, to) = game.deployTargets(ops).get
    val source     = askCountry(tr"Deploy troops from: ", from)
    val (maxCanLeave, troopCubesPresent) = if (source == "track")
      (game.troopsAvailable, game.troopsAvailable)
    else
      (game.getCountry(source).maxDeployFrom, game.getCountry(source).pieces.usTroops)

    // If th NATO or NATO-2 marker is present, the player has the option
    // of deploying it out of the country and removing it from the game.
    val (markersRemoved, markersValue): (List[String], Int) = if (source == "track")
      (Nil, 0)
    else {
      val src = game.getCountry(source)
      val markers = src.troopsMarkers.filter(m => m.canDeploy)
      // If the source is in regime change then we must take care not to allow too many
      // markers to be removed so that we do not leave enough troops/militia behind.
      val regimeChange = game.isMuslim(source) && game.getMuslim(source).inRegimeChange
      val canRemoveAll: List[TroopsMarker] => Boolean = if (regimeChange)
        markerList => markerList.map(_.num).sum <= maxCanLeave
      else
        _ => true  // Always possible if not in regime change

      val combos = for {
        i <- 1 to markers.size
        combo <- markers.combinations(i).toList if canRemoveAll(combo)
        names = combo.map(_.name)
      } yield (names.mkString(",") -> andList(names))

      if (combos.isEmpty)
        (Nil, 0)
      else {
        val choices = ("none" -> tr"Do not deploy any markers") :: combos.toList
        val markerNames = askMenu(tr"Which troop markers will deploy out of $source", choices).head match {
          case "none" => Nil
          case str    => str.split(",").toList
        }
        val value = markerNames
          .foldLeft(0) { (sum, name) =>
            sum + markers.find(_.name == name).map(_.num).getOrElse(0)
          }
        (markerNames, value)
      }
    }

    val maxTroops  = (maxCanLeave - markersValue) min troopCubesPresent
    val minTroops  = if (markersRemoved.isEmpty) 1 min maxTroops else 0
    val numTroops  = askInt(tr"Deploy how many troops: ", minTroops, maxTroops)

    if (numTroops > 0) {
      val dest = askCountry(tr"Deploy troops to: ", to.filterNot(_ == source))
      addOpsTarget(dest)
      moveTroops(source, dest, numTroops)
    }
    // Troops markers that deploy are simply removed
    removeEventMarkersFromCountry(source, markersRemoved.map(name => CountryMarker(name)):_*)
  }

  def humanRegimeChange(): Unit = {
    log(tr"\n$US performs a Regime Change operation")
    log(separator())
    val dest      = askCountry(tr"Regime change in which country: ", game.regimeChangeTargets)
    val source    = askCountry(tr"Deploy troops from: ", game.regimeChangeSourcesFor(dest))
    val maxTroops = if (source == "track") game.troopsAvailable
                    else game.getCountry(source).maxDeployFrom
    val numTroops = askInt(tr"How many troops: ", 6, maxTroops)
    addOpsTarget(dest)
    performRegimeChange(source, dest, numTroops)
  }

  def humanWithdraw(): Unit = {
    log(tr"\n$US performs a Withdraw operation")
    log(separator())
    val source = askCountry(tr"Withdraw troops from which country: ", game.withdrawFromTargets)
    val dest   = askCountry(tr"Deploy withdrawn troops to: ", game.withdrawToTargets.filter(_ != source))
    val numTroops = askInt(tr"How many troops: ", 1, game.getCountry(source).pieces.usTroops)
    addOpsTarget(source)
    performWithdraw(source, dest, numTroops)
  }

  def humanDisrupt(ops: Int): Unit = {
    log(tr"\n$US performs a Disrupt operation")
    log(separator())
    val target = askCountry(tr"Disrupt in which country: ", game.disruptTargets(ops))
    addOpsTarget(target)
    performDisrupt(target)
  }

  // Pick a random plot in the country.
  // If any are backlashed, then don't add them to the list unless that is all there is.
  def humanPickPlotToAlert(countryName: String): PlotOnMap = {
    val c = game.getCountry(countryName)
    assert(c.hasPlots, s"humanPickPlotToAlert(): $countryName has no plots")
    if (c.plots.exists(_.backlashed) && c.plots.exists(p => !p.backlashed))
      shuffle(c.plots.filterNot(_.backlashed)).head
    else
      shuffle(c.plots).head
  }

  def humanAlert(): Unit = {
    log(tr"\n$US performs an Alert operation")
    log(separator())
    val name = askCountry(tr"Alert plot in which country: ", game.alertTargets)
    addOpsTarget(name)
    performAlert(name, humanPickPlotToAlert(name))
  }

  def humanReassess(): Unit = {
    log(tr"\n$US performs a Reassessment operation")
    log(separator())

    setUSPosture(oppositePosture(game.usPosture))
}

  // Return true if this is the first card played by the give role in the
  // current action phase.
  // IMPORTANT: This function assumes that the current card has already been added to
  //            the list of plays for the turn.
  def firstCardOfPhase(role: Role): Boolean =
    role == getActiveRole() && numCardsPlayedInCurrentPhase() == 1


  // With the Enhanced Bot then we allow for the param to
  // have two card numbers if this is the first play of the Jihadist
  // turn and the Bot has another card in hand.
  // The card numbers must be separated by by whitespace and/or a comma.
  def enhancedJihadistBotCardDraw(param: Option[String]): List[Int] = {
    val TwoParams = """\s*([^\s,]+)\s*,?\s*([^\s,]+)?\s*""".r
    val (firstParam, secondParam) = param match {
      case Some(TwoParams(first, null)) => (Some(first), None)
      case Some(TwoParams(first, second)) => (Some(first), Some(second))
      case _ => (None, None)
    }

    askCardNumber(FromRole(Jihadist)::Nil, tr"1st Jihadist Card # ", firstParam, allowAbort = false) match {
      case None =>
        Nil
      case Some(firstNumber) =>
        askCardNumber(FromRole(Jihadist)::Nil, tr"2nd Jihadist Card # ", secondParam, except = Set(firstNumber), allowAbort = false) match {
          case None =>
            Nil
          case Some(secondNumber) =>
            List(firstNumber, secondNumber)
        }
    }
  }

  // The Enhanced Jihadist Bot will consider two
  // cards during its action phase is possible.
  // This variable is used to store that second card along
  // with its intended usage.  It is possible that the second
  // card will have to be returned to the Jihadist hand
  // by the the event of the first card being played.
  private var enhJihadistBotSecondCard: Option[JihadistBot.CardWithUsage] = None

  def setEnhJihadistBotSecondCard(card: JihadistBot.CardWithUsage): Unit =
    enhJihadistBotSecondCard = Some(card)

  def clearEnhJihadistBotSecondCard(): Unit =
    enhJihadistBotSecondCard = None

  def getEnhJihadistBotHasSecondCard() = enhJihadistBotSecondCard

  // This function should be called by any code that is going to
  // allow a card to be drawn from the Jihadist hand.
  // It ensures that any cached second card is returned to the hand
  // before a card is selected.
  def returnAnyEnhJihadistBotSecondCardToHand(): Unit = {
    if (isBot(Jihadist) && game.botEnhancements)
      getEnhJihadistBotHasSecondCard() match {
        case Some(JihadistBot.CardWithUsage(num, _)) =>
          displayLine(tr"\nShuffle ${cardNumAndName(num)} back into the Jihadist Bot's hand", Color.Info)
          clearEnhJihadistBotSecondCard()
        case _ =>
      }
  }

  // Since the Enhance Jihadist Bot prompts for two cards up front  and
  // plays them both during an action phase, the processing of each card
  // is encapsulated in this function.
  def processJihadistCardUsage(cardWithUsage: JihadistBot.CardWithUsage): Unit = {
    val savedState = game
    val card = deck(cardWithUsage.cardNum)
    val botUsage = cardWithUsage.usage

    try {
      decreaseCardsInHand(Jihadist, 1)
      // Add the card to the list of plays for the turn.
      addPlayedCard(Jihadist, card.number)

      cachedEventPlayableAnswer = None
      // If TheDoorOfItjihad lapsing card is in effect,
      // then Jihadist cannot play any events (except autoTrigger events)
      logCardPlay(Jihadist, card)

      // When the Ferguson event is in effect, the Jihadist player
      // may cancel the play of any US associated card.
      // If the JihadistBot is playing it will only cancel those played by the US.
      if (lapsingEventInPlay(Ferguson) &&
          card.association == US       &&
          isHuman(Jihadist)            &&
          askYorN(tr"Do you wish to cancel the play of this US associated card? (y/n) ")) {
        log(tr"${card.numAndName} is discarded without effect due to Ferguson being in effect", Color.Event)
        removeLapsingEvent(Ferguson)
      }
      else
        game.humanRole match {
          case Jihadist => humanJihadistCardPlay(card, ignoreEvent = false)
          case _        => JihadistBot.cardPlay(card, botUsage)
        }

      // Boko Haram allows the card to be returned to hand
      if (ignoreDiscardAtEndOfTurn()) {
        increaseCardsInHand(Jihadist, 1)
      }
      else {
        // some events allow the use of a second card
        // so we discard all cards in play for the current action
        // rather than just use the `cardNumber` variable.
        // Note: A `second` card is not the same as an `additional` card.
        //        Curently no event playablle by the Jihadist allows
        //        for an `additional` card to be played.
        for (n <- cardsInPlay(ignoreAdditional = true)) {
          // The discard process is a bit complicated because
          // some when an event is played the card may have been removed from the game
          // moved to the lapsing box/1st plot box, kept in the user's hand, etc.
          if (!game.cardsRemoved.contains(n) &&
              !game.cardsLapsing().contains(n) &&
              !game.isFirstPlot(n)) {
            addCardToDiscardPile(n)
          }
        }
      }
      setIgnoreDiscardAtEndOfTurn(false)  // Reset for next turn
      saveGameState()

      // Process the Enh Bot has a second card if there is one.
      getEnhJihadistBotHasSecondCard() match {
        case Some(secondCard) =>
          clearEnhJihadistBotSecondCard()
          processJihadistCardUsage(secondCard)
        case _ =>
      }
    }
    catch {
      case AbortAction =>
        println(tr"\n>>>> Aborting the current card play <<<<")
        println(separator())
        displayGameStateDifferences(game, savedState)
        game = savedState
    }
  }

  def jihadistCardPlay(param: Option[String]): Unit = {
    import JihadistBot.CardWithUsage
    val enhBot2Cards =
      isBot(Jihadist) &&
      game.botEnhancements &&
      game.enhBotDifficulty == EnhBotNormal &&
      numCardsPlayedInCurrentPhase() == 0 &&
      numCardsInHand(Jihadist) > 1
    val cards = if (enhBot2Cards)
      enhancedJihadistBotCardDraw(param)
    else
      askCardNumber(FromRole(Jihadist)::Nil, tr"Jihadist Card # ", param, allowAbort = false).toList

    clearEnhJihadistBotSecondCard()

      // User can cancel the card play by entering a blank card number
    if (cards.nonEmpty) {
      // usages are only used by the Bot
      // Only the enhanced Bot will have two cards here
      val firstCard = if (cards.size == 2) {
        val first::second::Nil = JihadistBot.determineCardUsage(cards)
        setEnhJihadistBotSecondCard(second)
        first
      }
      else
        CardWithUsage(cards.head, JihadistBot.UseCardNormally)

      // Process the first card (and possibly a second card)
      processJihadistCardUsage(firstCard)
    }
  }

  // Once the user enters a valid command (other than using reserves), then in order to
  // abort the command in progress they must type 'abort' at any prompt during the turn.
  // We will then roll back to the game state as it was before the card play.
  def humanJihadistCardPlay(card: Card, ignoreEvent: Boolean): Unit = {
    val maxOps       = (card.ops + game.reserves.jihadist) min 3
    val ExecuteEvent = tr"Execute event"
    val Recruit      = "Recruit"
    val Travel       = "Travel"
    val Jihad        = "Jihad"
    val PlotAction   = "Plot"
    val AddReserves  = tr"Add to reserves"
    val RemoveCadre  = tr"Remove cadre"
    val AbortCard    = tr"Abort Card"
    var reservesUsed = 0
    var firstPlotUsed = false
    def opsAvailable = (card.ops + reservesUsed) min 3

    @tailrec def getCardActivity(): String = {
      val oppEventCanTrigger = card.eventWillTrigger(US)
      val eventPlayable =
        !ignoreEvent &&
        lapsingEventNotInPlay(TheDoorOfItjihad) &&  // Blocks al Non-US events
        card.eventIsPlayable(Jihadist)
      val showRecruit = game.recruitPossible || oppEventCanTrigger
      val showTravel = game.travelSources.nonEmpty || oppEventCanTrigger
      val showJihad = game.jihadPossible || oppEventCanTrigger
      val showPlot = game.plotPossible(maxOps) || oppEventCanTrigger
      val showAddReserves = card.ops < 3 && game.reserves.jihadist < 2
      val showRemoveCadre = game.hasCountry(_.hasCadre)
      val actions = List(
        choice(eventPlayable,   ExecuteEvent, ExecuteEvent),
        choice(showRecruit,     Recruit, Recruit),
        choice(showTravel,      Travel, Travel),
        choice(showJihad,       Jihad, Jihad),
        choice(showPlot,        PlotAction, PlotAction),
        choice(showAddReserves, AddReserves, AddReserves),
        choice(showRemoveCadre, RemoveCadre, RemoveCadre),
        choice(true,            AbortCard, AbortCard),
      ).flatten

      println(tr"\nYou have ${opsString(opsAvailable)} available and ${opsString(game.reserves.jihadist)} in reserve")
      askMenu(tr"$Jihadist action: ", actions).head match {
        case AbortCard =>
            if (askYorN(tr"Really abort? (y/n) "))
              throw AbortAction
            else
              getCardActivity()

        case RemoveCadre =>
          humanVoluntarilyRemoveCadre()
          getCardActivity()

        case action =>
          action
      }
    }

    def performCardActivity(activity: String): Boolean = {
      def doit(condition: Boolean, msg: String)(code: => Unit): Boolean = {
        if (condition)
          code
        else
          log(msg, Color.Info)

        condition
      }

      val result = activity match {
        case AddReserves =>
          addToReserves(Jihadist, card.ops)
          true
        case ExecuteEvent =>
          performCardEvent(card, Jihadist)
          true
        case Recruit =>
          doit(
            game.recruitPossible,
            tr"A recruit operation is not currently possible."
          ) {
            humanRecruit(opsAvailable)
          }
        case Travel =>
          doit(
            game.travelSources.nonEmpty,
            tr"A travel operation is not currently possible."
          ) {
            humanTravel(opsAvailable)
          }

        case Jihad =>
          doit(
            game.jihadPossible,
            tr"A jihad operation is not currently possible."
          ) {
            humanJihad(opsAvailable)
          }
        case PlotAction =>
          doit(
            game.plotPossible(maxOps),
            tr"A plot operation is not currently possible with ${opsString(opsAvailable)}."
          ) {
            humanPlot(opsAvailable)
            // The first plot used in a turn is placed in the 1st plot box
            // The Ruthless US bot resolve does not allow this.
            if (game.firstPlotEntry.isEmpty && !game.usResolve(Ruthless)) {
              firstPlotUsed = true
              log(tr"\nPlace the $card card in the first plot box", Color.Info)
              game = game.copy(firstPlotEntry = Some(LapsingEntry(card.number)))
            }
          }

        case _ => throw new IllegalStateException(s"Invalid Jihadist action: $activity")
      }
      pause()
      result
    }

    sealed trait PerformOption {
      def isPrimary: Boolean
      def menuText: String
    }
    case class PerformCardActivity(action: String) extends PerformOption {
      override def isPrimary = true
      override def menuText = if (action == ExecuteEvent)
        tr"Execute the ${card.cardName} event"
      else
        tr"Perform $action operation with ${opsString(opsAvailable)}"
    }
    case object UseReserves extends PerformOption {
      override def isPrimary = true
      override def menuText = tr"Expend reserves (${opsString(game.reserves.jihadist)})"
    }
    case class TriggerCardEvent(card: Card) extends PerformOption {
      override def isPrimary = true
      override def menuText = if (card.association == US)
        tr"Trigger $US event [${card.cardName}]"
      else
        tr"Trigger automatic event [${card.cardName}]"
    }
    case object CadreOption extends PerformOption {
      override def isPrimary = true
      override def menuText = tr"Remove cadre"
    }
    case object FinishedOption extends PerformOption {
      override def isPrimary = true
      override def menuText = tr"Finished with card"
    }
    case object AbortOption extends PerformOption {
      override def isPrimary = false
      override def menuText = tr"Abort card"
    }

    // If there is only one option in the list then it is the AbortOption
    // so we are finished.
    def processOptions(options: List[PerformOption]): Unit = {
      // If there is only 1 primary then set the options to
      // a single entry so the menu is not displayed.
      val choices = {
        val primary = options.filter(_.isPrimary)
        if (primary.size == 1)
          primary.map(o => o -> o.menuText)
        else
          options.map(o => o -> o.menuText)
      }
      val option = askMenu(tr"What happens next:", choices).head

      val updatedOptions = option match {
        case PerformCardActivity(activity) =>
          // If the activity was peformed or if there is no trigger option
          // then remove this option
          val haveTrigger = options.exists {
            case TriggerCardEvent(_) => true
            case _ => false
          }
          if (performCardActivity(activity) || !haveTrigger)
            options.filterNot(opt => opt == option || opt == UseReserves)
          else
            options

        case CadreOption =>
          humanVoluntarilyRemoveCadre()
          if (game.hasCountry(_.hasCadre))
            options
          else
            options.filterNot(opt => opt == option || opt == FinishedOption)

        case TriggerCardEvent(c) =>
          if (firstPlotUsed)
            log(tr"\nThe First plot option prevents the US associated \"${card.cardName}\" event from triggering", Color.Info)
          else
            performTriggeredEvent(US, card)
          options.filterNot(_ == option)

        case UseReserves =>
          reservesUsed = game.reserves.jihadist
          log(tr"$Jihadist player expends their reserves of ${opsString(reservesUsed)}", Color.Info)
          game = game.copy(reserves = game.reserves.copy(jihadist = 0))
          options.filterNot(_ == option)

        case FinishedOption =>
          Nil

        case AbortOption =>
          if (askYorN(tr"Really abort? (y/n) "))
            throw AbortAction
          options
      }

      // If the only options remaining are CadreOption and AbortOption
      // Then insert a Finished Option
      val finalOptions = if (updatedOptions == List(CadreOption, AbortOption))
        List(FinishedOption, CadreOption, AbortOption)
      else
        updatedOptions

      // If only abort is left then we are finished.
      if (updatedOptions.exists(_.isPrimary))
        processOptions(finalOptions)
    }

    val activity = getCardActivity()

    val initialOptions = new ListBuffer[PerformOption]

    initialOptions += PerformCardActivity(activity)
    if (opsAvailable < 3 && game.reserves.jihadist > 0 && activity != ExecuteEvent && activity != AddReserves)
      initialOptions += UseReserves
    if (card.autoTrigger || card.association  == US)
      initialOptions += TriggerCardEvent(card)
    if (game.hasCountry(_.hasCadre))
      initialOptions += CadreOption
    if (initialOptions.size > 1)
      initialOptions += AbortOption

    processOptions(initialOptions.toList)
  }

  def humanRecruit(ops: Int, ignoreFunding: Boolean = false, madrassas: Boolean = false): Unit = {
    val recruitCells = if (ignoreFunding) game.cellsAvailable else game.cellsToRecruit
    log(tr"\n$Jihadist performs a Recruit operation with ${opsString(ops)}")
    log(separator())
    if (recruitCells == 1)
      log(tr"There is 1 cell available for recruitment")
    else
      log(tr"There are $recruitCells cells available for recruitment")
    // All of the target destinations must be declared before rolling any dice.
    val targets = for (i <- 1 to ops) yield {
      val ord  = ordinal(i)
      val dest = askCountry(tr"$ord Recruit destination: ", game.recruitTargets(madrassas))
      (ord, dest)
    }

    val results = for ((ord, dest) <- targets) yield {
      testCountry(dest)  // It is possible that the country was reverted to untested by an event.
      addOpsTarget(dest)
      val c = game.getCountry(dest)
      if (c.autoRecruit) {
        log(tr"$ord Recruit automatically succeeds in $dest")
        (dest, true)
      }
      else {
        if (game.usResolve(Vigilant) && (game isMuslim dest)) {
          val m = game getMuslim dest
          if (m.civilWar)
            log(tr"$US Bot with Vigilant prevents auto recruit in Civil War country", Color.Event)
          else if (m.inRegimeChange)
            log(tr"$US Bot with Vigilant prevents auto recruit in Regime Change country", Color.Event)
        }
        val die     = getDieRoll(tr"Enter $ord recruit die roll in $dest: ", Some(Jihadist))
        val success = c.recruitSucceeds(die)
        val result  = if (success) tr"succeeds" else tr"fails"
        log(tr"$ord Recruit $result in $dest with a roll of $die")
        (dest, success)
      }
    }
    println()
    val successes = (for ((dest, success) <- results; if success) yield dest).toList
    def allTheSame(l: List[String]) = l match {
      case Nil => false
      case x::xs => xs forall (_ == x)
    }
    // If we have more successes than there are available cells, then we must
    // allow the user to choose where to put the cells.
    if (successes.size > recruitCells) {
        // But if all of the success targets are the same country, then
        // just add all available cell there without asking.
      if (allTheSame(successes))
        addSleeperCellsToCountry(successes.head, recruitCells)
      else {
        log(tr"${successes.size} successful recruits, but only $recruitCells available cells")
        println(tr"Specify where to put the cells:")
        def ask(dest: String) = askOneOf(tr"1 cell in $dest (place or skip): ", Seq("place", "skip")).get
        // Keep asking until all of the available cells have been placed or until
        // the remaining target destination are all the same.
        @tailrec def placeNext(dests: List[String], skipped: List[String], cellsLeft: Int): Unit =
          if (cellsLeft != 0)
            (dests, skipped) match {
              case (Nil, Nil)                  =>  // should not get here
              case (Nil, sk) if allTheSame(sk) => addSleeperCellsToCountry(sk.head, cellsLeft)
              case (Nil, sk)                   => placeNext(sk.reverse, Nil, cellsLeft) // Go around again
              case (ds, _) if allTheSame(ds)   => addSleeperCellsToCountry(ds.head, cellsLeft)
              case (d :: ds, sk)               => ask(d) match {
                                                    case "place" => addSleeperCellsToCountry(d, 1)
                                                                    placeNext(ds, sk, cellsLeft - 1)
                                                    case _       => placeNext(ds, d :: sk, cellsLeft)
                                                  }
            }
        placeNext(successes, Nil, recruitCells)
      }
    }
    else // We have enough cells to place one in all destinations
      for ((dest, successesInDest) <- successes.groupBy(dest => dest))
        addSleeperCellsToCountry(dest, successesInDest.size)
  }

  def travelIsAutomatic(src: String, dest: String): Boolean = {
    if (lapsingEventInPlay(IslamicMaghreb) && Schengen.contains(dest))
      false
    else if (game.getCountry(dest).isIslamistRule || src == dest)
      true
    else if (lapsingEventInPlay(Biometrics))
      (areAdjacent(src, dest) && !game.getCountry(dest).isGood)
    else
      areAdjacent(src, dest)
  }

  def humanTravel(ops: Int): Unit = {
    log(tr"\n$Jihadist performs a Travel operation with ${opsString(ops)}")
    log(separator())
    log(tr"There are ${{amountOf(game.cellsOnMap, "cell")}} on the map")
    val maxRolls    = ops min game.cellsOnMap
    val numAttempts = askInt(tr"How many attempts do you wish to make?", 1, maxRolls, Some(maxRolls))
    // Keep track of where cells have been selected. They can only be selected once!
    case class Source(name: String, sleepers: Int, actives: Int)
    var sourceCountries = game.travelSources
      .map(c => c.name -> Source(c.name, c.pieces.sleeperCells, c.pieces.activeCells))
      .toMap

    // All of the travelling cells must be declared before rolling any dice.
    val attempts = for (i <- 1 to numAttempts) yield {
      println()
      val ord        = ordinal(i)
      val candidates = sourceCountries.keys.toList.sorted
      val src        = sourceCountries(askCountry(tr"$ord Travel from which country: ", candidates))
      val active     = if (src.sleepers > 0 && src.actives > 0)
        askCellsNotSadr(src.name, 1, sleeperFocus = false).has(ActiveCells)
      else {
        println(tr"Travel cell will be ${if (src.actives > 0) tr"an active cell" else tr"a sleeper cell"}")
        src.actives > 0
      }

      val destCandidates = {
        val uk = game.getNonMuslim(UnitedKingdom)
        var names = if (lapsingEventInPlay(Biometrics))
          src.name :: getAdjacent(src.name)
        else
          countryNames(game.countries)

        if (Schengen.contains(src.name) && uk.hasMarker(BREXIT) && uk.isHard)
          names = names.filterNot(_ == UnitedKingdom)

        if (isTravelBanCountry(src.name))
          names = names.filterNot(_ == UnitedStates)

        names.filter(!underTruce(_))
      }

      val dest = askCountry(tr"$ord Travel to which destination country: ", destCandidates.sorted)
      // Remove the selected cell so that it cannot be selected twice.
      if (src.sleepers + src.actives == 1)
        sourceCountries -= src.name
      else if (active)
        sourceCountries += src.name -> src.copy(actives = src.actives - 1)
      else
        sourceCountries += src.name -> src.copy(sleepers = src.sleepers - 1)

      TravelAttempt(src.name, dest, active)
    }
    for (a <- attempts)
      addOpsTarget(a.to)
    performTravels(attempts.toList)
  }

  // All of the jihad cells must be declared before rolling any dice.
  // Note: According to Volko, the player does not have to choose enough
  // countires to ensure all Ops are used.  For example, the player may not
  // wish to perform Jihads in Poor countries where it risks losing the cell
  // to failure.
  def getHumanJihadTargets(totalDice: Int, candidates: List[String]): List[JihadTarget] = if (candidates.nonEmpty) {
    val maxCountries = totalDice min candidates.size
    val countryDisp = (name: String) => {
      val numCells = game.getCountry(name).totalCells
      tr"$name (${amountOf(numCells, "cell")})"
    }
    val targetCountries = if (candidates.size > 1) {
      // Ask which countries will be targeted.  They must select at least one and can
      // select up to as many as there are dice to roll.
      def nextCountry(candidatesRemaining: List[String], targets: Vector[String]): List[String] = {
        if (targets.size == maxCountries || candidatesRemaining.isEmpty)
          targets.toList
        else {
          val countryChoices = candidatesRemaining.map(name => Some(name) -> countryDisp(name))
          // If at least one target has been selected, then allow the user to stop.
          val choices = if (targets.isEmpty)
            countryChoices
          else
            countryChoices :+ (None -> tr"Finished selecting countries")
          val prompt = if (totalDice == 1)
            tr"Select Jihad target:"
          else
            tr"Select next Jihad target:"
          askMenu(prompt, choices).head match {
            case None =>
              targets.toList
            case Some(name) =>
              nextCountry(candidatesRemaining.filterNot(_ == name), targets :+ name)
          }
        }
      }

      nextCountry(candidates.sorted, Vector.empty)
        .map(game.getMuslim)
    }
    else
      candidates.sorted
        .map(game.getMuslim)


    // Next we must determine which cells will be used in each target country
    // At least one cell must be used in each country.  If there are more Ops (dice rolls) than
    // there are countries, then one of the countries must must the excess dice unless none
    // of the countries has more than one cell.
    val totalCells = targetCountries.map(_.totalCells).sum

    case class TargetRolls(country: MuslimCountry, numRolls: Int)
    val targetRolls = if (targetCountries.size == 1)
      targetCountries.map(country => TargetRolls(country, country.totalCells min totalDice))
    else if (totalCells <= totalDice)
      targetCountries.map(country => TargetRolls(country, country.totalCells))
    else if (targetCountries.size == totalDice)
      targetCountries.map(country => TargetRolls(country, 1))
    else {
      val (single, multi) = targetCountries.partition(_.totalCells == 1)
      val singles = single.map(TargetRolls(_, 1))
      val multis = if (multi.size == 1)
        multi.map(TargetRolls(_, 2))
      else {
        val choices = multi.map(c => c -> c.name)
        val two = askMenu(tr"Roll two dice in which country:", choices).head
        multi.map(c => if (c.name == two.name) TargetRolls(c, 2) else TargetRolls(c, 1))
      }
      singles ::: multis
    }

    for (TargetRolls(country, numRolls) <- targetRolls) yield {
      val name = country.name
      val major = country.majorJihadOK(numRolls) && askYorN(tr"\nConduct Major Jihad in $name? (y/n) ")
      val (cells, sadr) = if (major)
        (Pieces(activeCells = numRolls), country.hasSadr)  // All sleeping will be active
      else if (country.totalCells == numRolls)
        (country.pieces.only(Cells), country.hasSadr)
      else if (country.pieces.activeCells == 0 && !country.hasSadr)
        (Pieces(sleeperCells = numRolls), false)
      else if (country.pieces.sleeperCells == 0 && !country.hasSadr)
        (Pieces(activeCells = numRolls), false)
      else
        askCells(name, numRolls, sleeperFocus = false)

      JihadTarget(name, major, cells, sadr)
    }
  }
  else
    Nil

  // When ever a country is targeted and is a candidate for Major Jihad
  // ask the user if they want to do Major Jihad.
  def humanJihad(ops: Int): Unit = {
    val Active  = true
    log(tr"\n$Jihadist performs a Jihad operation with ${opsString(ops)}")
    log(separator())
    val jihadCountries = game.getMuslims(game.jihadTargets)
    val maxDice = ops min jihadCountries.map(_.totalCells).sum
    var candidates = countryNames(jihadCountries)

    val targets = getHumanJihadTargets(maxDice, candidates)
    for (t <- targets)
      addOpsTarget(t.name)
    performJihads(targets)
  }

  // Can only Plots with number <= ops or WMD Plot
  def humanPlot(ops: Int): Unit = {
    val numPlots = game.plotsAvailableWith(ops).size
    val maxCells = game.plotTargets.map(name => game.getCountry(name).totalCells).sum
    val maxRolls = ops min maxCells
    log(tr"\n$Jihadist performs a Plot operation with ${opsString(ops)}")
    log(separator())
    val cellDisp = if (maxCells == 1) tr"There is one cell on the map that can plot"
                   else              tr"There are $maxCells cells on the map that can plot"
    val plotDisp = if (numPlots == 1) tr"There is 1 plot available for this operation"
    else                              tr"There are $numPlots plots available for this operation"
    println(cellDisp)
    println(plotDisp)
    val numAttempts = askInt(tr"How many attempts do you wish to make?", 1, maxRolls, Some(maxRolls))
    // Keep track of where cells have been selected. They can only be selected once!
    case class Target(name: String, actives: Int, sleepers: Int)
    var targetCountries = (for (name <- game.plotTargets; c = game.getCountry(name))
      yield name -> Target(name, c.pieces.activeCells + (if (c.hasSadr) 1 else 0), c.pieces.sleeperCells)).toMap
    // All of the plotting cells must be declared before rolling any dice.
    val attempts = for (i <- (1 to numAttempts).toList) yield {
      println()
      val ord        = ordinal(i)
      val candidates = targetCountries.keys.toList.sorted
      val target     = targetCountries(askCountry(tr"$ord Plot attempt in which country: ", candidates))
      val active     = if (target.sleepers > 0 && target.actives > 0) {
        askCells(target.name, 1, sleeperFocus = false) match {
          case (_, true) => true  // Sadr treated as an active cell
          case (p, _)    => p.has(ActiveCells)
        }
      }
      else {
        println(tr"$ord Plot cell will be ${if (target.actives > 0) tr"an active cell" else tr"a sleeper cell"}")
        target.actives > 0
      }
      // Remove the selected cell so that it cannot be selected twice.
      if (target.sleepers + target.actives == 1)
        targetCountries -= target.name
      else if (active)
        targetCountries += target.name -> target.copy(actives = target.actives - 1)
      else
        targetCountries += target.name -> target.copy(sleepers = target.sleepers - 1)
      PlotAttempt(target.name, active)
    }
    for (a <- attempts)
      addOpsTarget(a.name)
    performPlots(ops, attempts)
  }

  def addAvailablePlotToCountry(name: String, plot: Plot, visible: Boolean = false, ignoreAbuSayyaf: Boolean = false): Unit = {
    val index = game.availablePlots.indexOf(plot)
    assert(index >= 0, s"addAvailablePlotToCountry(): $plot is not available")
    val updatedPlots = game.plotData.copy(
      availablePlots = game.availablePlots.take(index) ::: game.availablePlots.drop(index + 1)
    )
    testCountry(name)
    game = game.copy(plotData = updatedPlots)
    game.getCountry(name) match {
      case m: MuslimCountry    => game = game.updateCountry(m.copy(plots = PlotOnMap(plot) :: m.plots))
      case n: NonMuslimCountry => game = game.updateCountry(n.copy(plots = PlotOnMap(plot) :: n.plots))
    }
    if (isHuman(Jihadist) ||
       visible ||
       (name == UnitedStates && (game getCountry UnitedStates).hasMarker(NEST)))
      log(tr"Add $plot to $name", Color.MapPieces)
    else
      log(tr"Add a hidden plot to $name", Color.MapPieces)

    if (!ignoreAbuSayyaf && name == Philippines && countryEventInPlay(Philippines, AbuSayyaf)) {
      val p = game getNonMuslim Philippines
      if (p.totalCells >= p.totalTroops) {
        log(tr"Decrease prestige by 1 because Abu Sayyaf is in effect", Color.Event)
        decreasePrestige(1)
      }
    }
  }

  // For adjustment only
  def addResolvledPlotToCountry(name: String, plot: Plot): Unit = {
    val index = game.resolvedPlots.indexOf(plot)
    assert(index >= 0, s"addResolvledPlotToCountry(): $plot is not in the resolved box")
    val updatedPlots = game.plotData.copy(
      resolvedPlots = game.resolvedPlots.take(index) ::: game.resolvedPlots.drop(index + 1)
    )
    testCountry(name)
    game = game.copy(plotData = updatedPlots)
    game.getCountry(name) match {
      case m: MuslimCountry    => game = game.updateCountry(m.copy(plots = PlotOnMap(plot) :: m.plots))
      case n: NonMuslimCountry => game = game.updateCountry(n.copy(plots = PlotOnMap(plot) :: n.plots))
    }
    if (isHuman(Jihadist) ||
       (name == UnitedStates && (game getCountry UnitedStates).hasMarker(NEST)))
      log(tr"Add $plot to $name", Color.MapPieces)
    else
      log(tr"Add a $plot to $name (hidden)", Color.MapPieces)
  }

  // For adjustment only
  def addRemovedPlotToCountry(name: String, plot: Plot): Unit = {
    val index = game.removedPlots.indexOf(plot)
    assert(game.removedPlots.nonEmpty, s"addRemovedPlotToCountry(): $plot is not in the removed box")
    val updatedPlots = game.plotData.copy(
      removedPlots = game.removedPlots.tail
    )
    testCountry(name)
    game = game.copy(plotData = updatedPlots)
    game.getCountry(name) match {
      case m: MuslimCountry    => game = game.updateCountry(m.copy(plots = PlotOnMap(plot) :: m.plots))
      case n: NonMuslimCountry => game = game.updateCountry(n.copy(plots = PlotOnMap(plot) :: n.plots))
    }
    if (isHuman(Jihadist) ||
       (name == UnitedStates && (game getCountry UnitedStates).hasMarker(NEST)))
      log(tr"Add $plot to $name", Color.MapPieces)
    else
      log(tr"Add a $plot to $name (hidden)", Color.MapPieces)
  }
  // The plot will be moved to the resolved plots box unless toAvailable is true
  def removePlotFromCountry(name: String, mapPlot: PlotOnMap, toAvailable: Boolean = false): Unit = {
    val c = game.getCountry(name)
    val index = c.plots.indexOf(mapPlot)
    assert(index >= 0, s"removePlotFromCountry(): $mapPlot is not present in $name")
    val newPlots = c.plots.take(index) ::: c.plots.drop(index + 1)
    c match {
      case m: MuslimCountry    => game = game.updateCountry(m.copy(plots = newPlots))
      case n: NonMuslimCountry => game = game.updateCountry(n.copy(plots = newPlots))
    }
    if (toAvailable) {
      val updatedPlots = game.plotData.copy(availablePlots = mapPlot.plot :: game.availablePlots)
      game = game.copy(plotData = updatedPlots)
      log(tr"Move $mapPlot from $name to the available plots box", Color.MapPieces)
    }
    else {
      val updatedPlots = game.plotData.copy(resolvedPlots = mapPlot.plot :: game.resolvedPlots)
      game = game.copy(plotData = updatedPlots)
      log(tr"Move $mapPlot from $name to the resolved plots box", Color.MapPieces)
    }
  }

    // For adjustment only
  def removeWMDPlotFromCountry(name: String, mapPlot: PlotOnMap): Unit = {
    val c = game.getCountry(name)
    val index = c.plots.indexOf(mapPlot)
    assert(index >= 0, s"removeWMDPlotFromCountry(): $mapPlot is not present in $name")
    val newPlots = c.plots.take(index) ::: c.plots.drop(index + 1)
    c match {
      case m: MuslimCountry    => game = game.updateCountry(m.copy(plots = newPlots))
      case n: NonMuslimCountry => game = game.updateCountry(n.copy(plots = newPlots))
    }

    val updatedPlots = game.plotData.copy(removedPlots = mapPlot.plot :: game.removedPlots)
    game = game.copy(plotData = updatedPlots)
    log(tr"Move $mapPlot from $name to out of play", Color.MapPieces)
  }

  def jihadistChoosesToDeclareCaliphate(countryName: String, numCells: Int): Boolean =
    numCells >= 3 &&
    canDeclareCaliphate(countryName) &&
    ((isHuman(Jihadist) && askDeclareCaliphate(countryName)) ||
     (isBot(Jihadist)   && JihadistBot.willDeclareCaliphate(countryName)))

  def saveAdjustment(desc: String): Unit = {
    game = game.copy(turnActions = AdjustmentMade(desc) :: game.turnActions)
    saveGameState()
  }
  def saveAdjustment(country: String, desc: String): Unit = {
    game = game.copy(turnActions = AdjustmentMade(s"$country -> $desc") :: game.turnActions)
    saveGameState()
  }

  def adjustCommand(param: Option[String]): Unit = {
    def displayHelp(): Unit = {
      val help = tr"""|
        |Adjust command help
        |-----------------------------------------------------------------------------
        |There is no menu for the adjust command.
        |
        |To adjust some state within the game use the 'adjust' command followed by
        |a argument specifying what you want to adjust.
        |The argument can be shortend to it a unique prefix of the argument.
        |For example: 'a pre'  is equivalent to 'adjust prestige'
        |
        |a <country>   -- Settings for the named country
        |a prestige    -- US prestige level
        |a posture     -- US posture
        |a funding     -- Jihadist funding level
        |a reserves    -- US/Jihadist reserves
        |a cards       -- Move cards between draw pile/discard/removed
        |                 and the number of cards in player/bot hand
        |a troops      -- Number of troops in the Offmap box
        |a plots       -- Available/resolved plots
        |a resolved    -- Countries where a plot was resolved in the plot resolution
        |a events      -- Global events that are in play
        |a markers     -- Marker for discarded Lapsing event/1st plot
        |a difficulty  -- Jihadist ideology/US resolve
        |a game length -- Game length in decks (not available in campaign game)
        |a color       -- Toggle color in logs
        |                 (Does not work with Windows 10.0 or older)
        |a enhanced    -- Toggle enhanced Bot implementation (Jihadist Bot only)
        |a enhlevel    -- Enhanced Bot difficultly level
        |a auto roll   -- Toggle auto rolling for Player dice rolls
        |a manual roll -- Toggle manual dice rolls for all rolls
        |a bot log     -- Toggle bot log entries for debugging
        |a help        -- Show this help message
        |-----------------------------------------------------------------------------
        """.stripMargin
      displayLine(help)
    }

    val options = (List(
      "prestige", "funding", "difficulty", "cards", "game length",
      "markers", "events" , "reserves",
      "plots", "troops", "posture", "auto roll",
      "bot logging", "enhanced", "enhlevel", "manual roll", "color",
      "resolved", "help"
    ).sorted:::countryNames(game.countries).sorted)
      .filter {
        case "game length" => !game.campaign && game.deckNumber < 3
        case _ => true
      }

    def adjustEntity(entity: String): Unit = {
      entity match {
        case "prestige"    => adjustPrestige()
        case "posture"     => adjustUsPosture()
        case "funding"     => adjustFunding()
        case "troops"      => adjustOffmapTroops()
        case "auto roll"   => adjustAutoRoll()
        case "resolved"    => adjustPlotTargets()
        case "difficulty"  => adjustDifficulty()
        case "game length" => adjustGameLength()
        case "bot logging" => adjustBotLogging()
        case "enhanced"    => adjustBotEnhancements()
        case "enhlevel"    => adjustEnhBotDifficulty()
        case "manual roll" => adjustBotManualDieRolls()
        case "color"       => adjustShowColor()
        case "cards"       => adjustCardLocations()
        case "markers"     => adjustLapsingMarkers()
        case "events"      => adjustEventMarkers()
        case "reserves"    => adjustReserves()
        case "plots"       => adjustPlots()
        case "help" =>
          displayHelp()
          adjustCommand(None)
        case name          => adjustCountry(name)
      }
    }

    val prompt = tr"[Adjust] (h for help, blank to cancel): "
    val HELP  = """(?:\?|--help|-h)""".r
    param.map(_.trim) match {
      case Some(param) if HELP.matches(param) =>
        displayHelp()

      case _ =>
        askOneOf(prompt, options, param, true, false, CountryAbbreviations)
          .foreach(adjustEntity)
    }
  }

  def adjustInt(name: String, current: Int, range: Range): Option[Int] = {
    val prompt = tr"$name is $current.  Enter new value (${range.min} - ${range.max}) "
    @tailrec def getResponse(): Option[Int] =
      readLine(prompt) match {
        case null | "" => None
        case INTEGER(x) if range contains x.toInt => Some(x.toInt)
        case input =>
          println(tr"$input is not valid")
          getResponse()
      }
    getResponse()
  }

  def adjustPrestige(): Unit = {
    adjustInt(tr"Prestige", game.prestige, 1 to MaxPrestige) foreach { value =>
      logAdjustment(tr"Prestige", game.prestige, value)
      game = game.copy(prestige = value)
      saveAdjustment(tr"Prestige")
    }
  }

  def adjustUsPosture(): Unit = {
    val newValue = oppositePosture(game.usPosture)
    logAdjustment(tr"US posture", game.usPosture, newValue)
    game = game.copy(usPosture = newValue)
    saveAdjustment(tr"US posture")
  }

  def adjustFunding(): Unit = {
    adjustInt(tr"Funding", game.funding, 1 to MaxFunding) foreach { value =>
      logAdjustment(tr"Funding", game.funding, value)
      game = game.copy(funding = value)
      saveAdjustment(tr"Funding")
    }
  }

  def adjustOffmapTroops(): Unit = {
    adjustInt(tr"Offmap troops", game.offMapTroops, 0 to (game.offMapTroops + game.troopsAvailable)) foreach { value =>
      logAdjustment(tr"Offmap troops", game.offMapTroops, value)
      game = game.copy(offMapTroops = value)
      saveAdjustment(tr"Offmap troops")
    }
  }

  def adjustAutoRoll(): Unit = {
    logAdjustment(tr"Human auto roll", game.humanAutoRoll, !game.humanAutoRoll)
    game = game.copy(humanAutoRoll = !game.humanAutoRoll)
    saveAdjustment(tr"Human auto roll")
  }

  def adjustReserves(): Unit = {
    val choices = List(US.toString, Jihadist.toString)
    for {
      roleName <- askOneOf(tr"Which side (${orList(choices)}): ", choices, allowNone = true, allowAbort = false)
      role     = Role(roleName)
      current  = if (role == US) game.reserves.us else game.reserves.jihadist
      value    <- adjustInt(tr"$role reserves", current, 0 to 2)
    } {
      logAdjustment(tr"$role reserves", current, value)
      role match {
        case US       => game = game.copy(reserves = game.reserves.copy(us = value))
        case Jihadist => game = game.copy(reserves = game.reserves.copy(jihadist = value))
      }
      saveAdjustment(tr"$role reserves")
    }
  }

  def adjustDifficulty(): Unit = {
    val AllLevels = if (isBot(US)) AllUSLevels
    else AllJihadistLevels
    val AllNames = AllLevels.map(_.name)
    var inEffect = game.botDifficulties.map(_.name)

    val label = if (isBot(US)) tr"US resolve" else tr"Jihadist ideology"
    val standard = for (num <- 1 to AllNames.size; included = AllNames.take(num))
      yield tr"$num) ${included.mkString(", ")}"
    // Don't allow the first name as a choice, as it represents the base
    // line difficulty and cannot be removed.
    val choices = List.range(1, 7) ::: AllNames.drop(1)

    @tailrec def getNextResponse(): Unit = {
      val current = tr"Current $label: ${inEffect.mkString(", ")}"
      val help1 = "" :: current :: separator(current.length) ::
                  tr"Select a number for standard $label combinations" :: standard.toList

      val help2 = "" :: tr"Or enter the name of a $label to toggle its inclusion" ::
                     AllLevels.map(_.toString)

      help1 foreach println
      help2 foreach println
      askOneOf(tr"$label: ", choices, allowNone = true, allowAbort = false) match {
        case None =>
        case Some(INTEGER(x)) =>
          inEffect = AllNames.take(x.toInt)
          getNextResponse()
        case Some(name) if inEffect contains name =>
          inEffect = inEffect.filterNot(_ == name)
          getNextResponse()
        case Some(name) =>
          inEffect = AllNames.filter(n => (inEffect contains n) || n == name) // Maintain standard order.
          getNextResponse()
      }
    }
    getNextResponse()
    val updated = inEffect.map(BotDifficulty.apply)
    if (updated != game.botDifficulties) {
      logAdjustment(tr"$label", game.botDifficulties.map(_.name), updated.map(_.name))
      game = game.copy(botDifficulties = updated)
      saveAdjustment(tr"Bot difficulty")
    }
  }

  def adjustGameLength(): Unit = {
    adjustInt(tr"Game length", game.gameLength, game.deckNumber to 3) foreach { value =>
      logAdjustment(tr"Game length", game.gameLength, value)
      game = game.copy(gameLength = value)
      saveAdjustment(tr"Game length")
    }
  }

  //  Whether or not to log dice rolls in Trung decisions
  def adjustShowColor(): Unit = {
    val newValue = !game.showColor
    logAdjustment(tr"Show color", game.showColor, newValue)
    game = game.copy(showColor = newValue)
    saveAdjustment(tr"Show Color")
  }

  def adjustBotLogging(): Unit = {
    val newValue = !game.botLogging
    logAdjustment(tr"Bot logging", game.botLogging, newValue)
    game = game.copy(botLogging = newValue)
    saveAdjustment(tr"Bot logging")
  }

  def adjustBotEnhancements(): Unit = {
    val newValue = !game.botEnhancements
    logAdjustment(tr"Bot enhancements", game.botEnhancements, newValue)
    game = game.copy(botEnhancements = newValue)
    saveAdjustment(tr"Bot enhancements")
  }

  def adjustEnhBotDifficulty(): Unit = {
    val choices = EnhBotDifficulty.All.map(d => d -> d.name)
    val newValue = askMenu(tr"Enhanced Bot difficulty level:", choices).head
    logAdjustment(tr"Enh Bot difficulty", game.enhBotDifficulty, newValue)
    game = game.copy(enhBotDifficulty = newValue)
    saveAdjustment(tr"Enh Bot difficulty")
  }

  def adjustBotManualDieRolls(): Unit = {
    val newValue = !game.manualDieRolls
    logAdjustment(tr"Manual die rolls", game.manualDieRolls, newValue)
    game = game.copy(manualDieRolls = newValue)
    saveAdjustment(tr"Manual die rolls")
  }

  // This is a helper function for adjustCardLocations()
  // For a card in the first plot box there is no need to
  // prompt.
  // For the others we present a menu if the number of availble
  // cards is less than 25,
  // otherwise we prompt for the card number.
  // Returns None if the use changes their mind.
  private def getCardToMove(source: CardDrawSource): Option[Int] = {
    source match {
      case From1stPlot => game.firstPlotEntry.map(_.cardNumber)
      case source =>
        val candidates = cardsInSource(source)
        candidates.size match {
          case 0 => None
          case 1 => candidates.headOption
          case n if n < 25 =>
            val choices = candidates.sorted.map(n => Some(n) -> cardNumAndName(n)) :+
              (None -> tr"Do not select a card.")
            askMenu(tr"Select which card in the ${source.name}:", choices).head
          case _ =>
            println(tr"\nThese cards are in the ${source.name}:")
            println(separator())
            wrapInColumns(tr"", candidates.sorted.map(cardNumAndName))
              .foreach(println)
            askCardNumber(source::Nil, tr"Enter # of card in the ${source.name} (blank for none): ", allowAbort = false)
        }
    }
  }

  val OutOfPlayTroopsLapsingEvents = Map(
    KoreanCrisis -> 2, EbolaScare -> 1, USBorderCrisis -> 1
  ).withDefaultValue(0)

  def countLapsingOopTroops(lapsingEvents: List[LapsingEntry]): Int =
    lapsingEvents.foldLeft(0)((sum, e) => sum + OutOfPlayTroopsLapsingEvents(e.cardNumber))

  // This function allows the user to move a card between one of the
  // following locations:
  // the deck, the discard pile, lapsing box, 1st plot box, or removed
  // Note: Currently we do not track the card numbers of cards in hand
  // (we only track the number of cards in hand)
  def adjustCardLocations(): Unit = {
    // Some lapsing cards affect the number of out of play troops that can be on the map.
    val sources = FromDrawPile::FromDiscard::FromLapsing::From1stPlot::FromRemoved::Nil
    val movedCards = new ListBuffer[Int]()
    val origOopTroops = countLapsingOopTroops(game.eventsLapsing)
    val origCardsInHand = game.cardsInHand

    def nextAdjustment(): Unit = {
      val choices = List(
        choice(cardsInSource(FromDrawPile).nonEmpty, Some(Left(FromDrawPile)), tr"Move card from the draw pile"),
        choice(cardsInSource(FromDiscard).nonEmpty,  Some(Left(FromDiscard)),  tr"Move card from the discard pile"),
        choice(cardsInSource(FromLapsing).nonEmpty,  Some(Left(FromLapsing)),  tr"Move card from the lapsing box"),
        choice(cardsInSource(From1stPlot).nonEmpty,  Some(Left(From1stPlot)),  tr"Move card from the 1st plot box"),
        choice(cardsInSource(FromRemoved).nonEmpty,  Some(Left(FromRemoved)),  tr"Move card from the removed pile"),
        choice(true,                                 Some(Right(US)),          tr"Change # of cards in US hand"),
        choice(true,                                 Some(Right(Jihadist)),    tr"Change # of cards in Jihadist hand"),
        choice(true, None, tr"Finished moving cards"),
      ).flatten

      askMenu(tr"Adjust cards:", choices, allowAbort = false).head match {
        case None => // Exit function
        case Some(Left(from)) =>
          getCardToMove(from) match {
          case None =>
            nextAdjustment()
          case Some(cardNum) =>
            val canLapse = deck(cardNum).lapsing != NoLapsing
            val canRemove = deck(cardNum).remove != NoRemove
            val destChoices = sources
              .filter { s =>
                s != from &&
                (s != FromLapsing || canLapse) &&
                (s != From1stPlot || game.firstPlotEntry.isEmpty) &&
                (s != FromRemoved || canRemove)
              }
              .map(s => s -> s.name) :+ (from -> tr"Do not move the card")
            val to = askMenu(tr"Choose new location for [${cardNumAndName(cardNum)}]:", destChoices).head
            if (from != to) {
              movedCards += cardNum
              // Remove the card from its current location
              from match {
                case FromDiscard =>
                  game = game.copy(cardsDiscarded = game.cardsDiscarded.filterNot(_ == cardNum))
                case FromLapsing =>
                  val newLapsing = game.eventsLapsing.filterNot(_.cardNumber == cardNum)
                  game = game.copy(eventsLapsing = newLapsing)
                  if (cardNum == Truce) {
                    game.countries
                      .find(_.truce)
                      .foreach(muslim => removeTruceMarker(muslim.name))
                  }
                case From1stPlot =>
                  game = game.copy(firstPlotEntry = None)
                case FromRemoved =>
                  game = game.copy(cardsRemoved = game.cardsRemoved.filterNot(_ == cardNum))
                case _ => // FromDrawPile nothing to do
              }
              // Put it in its new location.
              to match {
                case FromDiscard =>
                  game = game.copy(cardsDiscarded = cardNum::game.cardsDiscarded)
                case FromLapsing =>
                  game = game.copy(eventsLapsing = LapsingEntry(cardNum)::game.eventsLapsing)
                  if (cardNum == Truce) {
                    val target = askCountry(tr"\nSelect country for Truce: ", countryNames(game.muslims))
                    placeTruceMarker(target)
                  }
                case From1stPlot =>
                  game = game.copy(firstPlotEntry = Some(LapsingEntry(cardNum)))
                case FromRemoved =>
                  game = game.copy(cardsRemoved = cardNum::game.cardsRemoved)
                case _ => // FromDrawPile nothing to do
              }
            }
            nextAdjustment()
        }

      case Some(Right(US)) =>
        val maximum = 20 min (numCardsInDrawPile() + game.cardsInHand.us)
        displayLine(tr"\nCards in US hand: ${game.cardsInHand.us}, Cards in Draw pile: ${numCardsInDrawPile()}")
        val newNum = askInt(tr"\nNew number of cards in hand: ", 0, maximum)
        game = game.copy(cardsInHand = game.cardsInHand.copy(us = newNum))
        nextAdjustment()

      case Some(Right(Jihadist)) =>
        val maximum = 20 min (numCardsInDrawPile() + game.cardsInHand.jihadist)
        displayLine(tr"\nCards in Jihadist hand: ${game.cardsInHand.jihadist}, Cards in Draw pile: ${numCardsInDrawPile()}")
        val newNum = askInt(tr"\nNew number of cards in hand: ", 0, maximum)
        game = game.copy(cardsInHand = game.cardsInHand.copy(jihadist = newNum))
        nextAdjustment()
    }

    }

    nextAdjustment()

    val moved = movedCards.sorted.distinct
    if (moved.nonEmpty || origCardsInHand != game.cardsInHand) {
      val desc = new ListBuffer[String]
      if (moved.nonEmpty) {
        logAdjustment(tr"Location of cards [${moved.map(cardNumAndName).mkString(", ")}]")
        desc += tr"card locations"
      }
      if (origCardsInHand.us != game.cardsInHand.us) {
        logAdjustment(tr"Number of cards in US hand changed from ${origCardsInHand.us} to ${game.cardsInHand.us}")
        desc += tr"cards in US hand"
      }
      if (origCardsInHand.jihadist != game.cardsInHand.jihadist) {
        logAdjustment(tr"Number of cards in Jihadist hand changed from ${origCardsInHand.jihadist} to ${game.cardsInHand.jihadist}")
        desc += tr"cards in Jihadist hand"
      }
      // Check to see if we need to move troops to/from the out of play box
      val newOopTroops = countLapsingOopTroops(game.eventsLapsing)
      val delta = newOopTroops - origOopTroops
      if (delta > 0) {
        val items = selectTroopsToPutOffMap(newOopTroops - newOopTroops)
        for (MapItem(name, num) <- items)
          putTroopsInOffMapBox(name, num)
      }
      else if (delta < 0)
        moveOfMapTroopsToTrack(newOopTroops - newOopTroops)
      saveAdjustment(desc.toList.mkString(", "))
    }
  }


  // Lapsing cards and the first plot card can be removed by events.
  // When this happens, the lapsing event/first plot is marked because
  // its effect remains until the end of the current turn.
  def adjustLapsingMarkers(): Unit = {
    val movedLapsing = new ListBuffer[Int]()
    val canChangeFirstPlot = game.firstPlotEntry.map(_.discarded).getOrElse(true)
    val origFirstPlot = game.firstPlotEntry
    val origOopTroops = countLapsingOopTroops(game.eventsLapsing)

    def nextAdjustment(): Unit = {
      val (lapsing, notLapsing) = LapsingCards
        .filter(n =>
            game.cardsInUse.contains(n) &&
            !game.isFirstPlot(n) &&
            !game.cardsRemoved.contains(n)
        )
        .partition(lapsingEventInPlay)
      val canAdd1stPlot = canChangeFirstPlot && game.firstPlotEntry.isEmpty
      val canRemove1stPlot = canChangeFirstPlot && game.firstPlotEntry.nonEmpty
      sealed trait Choice
      case object AddLapsing extends Choice
      case object RemoveLapsing extends Choice
      case object Add1stPlot extends Choice
      case object Remove1stPlot extends Choice
      case object Finished extends Choice
      val choices = List(
        choice(notLapsing.nonEmpty, AddLapsing,     tr"Add lapsing marker"),
        choice(lapsing.nonEmpty,    RemoveLapsing,  tr"Remove lapsing marker"),
        choice(canAdd1stPlot,       Add1stPlot,    tr"Add 1st plot marker"),
        choice(canRemove1stPlot,    Remove1stPlot, tr"Remove 1st plot marker"),
        choice(true,                Finished,        tr"Finished adjusting lapsing/1st plot markers")
      ).flatten

      askMenu(tr"Choose one:", choices).head match {
        case AddLapsing =>
          val choices = notLapsing.map(n => n -> cardNumAndName(n)) :+
            (0 -> tr"Do not add a lapsing marker")

          askMenu(tr"Chose the card associated with the marker to add:", choices).head match {
            case 0 =>
            case n =>
              movedLapsing += n
              val marker = LapsingEntry(n, true)
              game = game.copy(eventsLapsing = marker::game.eventsLapsing)
              displayLine(tr"\n$marker added", Color.Info)
              if (n == Truce) {
                val target = askCountry(tr"\nSelect country for Truce: ", countryNames(game.muslims))
                placeTruceMarker(target)
              }
          }
          nextAdjustment()

        case RemoveLapsing =>
          val choices = lapsing.map(n => n -> cardNumAndName(n)) :+
            (0 -> tr"Do not remove a lapsing marker")
          askMenu(tr"Chose the card associated with the marker to remove:", choices).head match {
            case 0 =>
            case n =>
              movedLapsing += n
              val marker = LapsingEntry(n, true)
              game = game.copy(eventsLapsing = game.eventsLapsing.filterNot(_ == marker))
              displayLine(tr"\n$marker removed", Color.Info)
              if (n == Truce) {
                game.countries
                  .find(_.truce)
                  .foreach(muslim => removeTruceMarker(muslim.name))
              }
          }
          nextAdjustment()

        case Add1stPlot =>
          // The card number is irrelevant
            // Card number of zero used for 1st Plot marker
            game = game.copy(firstPlotEntry = Some(LapsingEntry(0, true)))
            displayLine(tr"\nFirst plot marker added", Color.Info)
            nextAdjustment()

        case Remove1stPlot =>
            game = game.copy(firstPlotEntry = None)
            displayLine(tr"\nFirst plot marker removed", Color.Info)
            nextAdjustment()

        case Finished =>
      }
    }

    displayLine(tr"\nAdjust which event markers are in lapsing boxes and whether or not", Color.Info)
    displayLine(tr"there is a marker in the 1st plot box.", Color.Info)
    displayLine(tr"\nIf you want to place/remove the actual cards in these boxes then", Color.Info)
    displayLine(tr"you should use the 'adjust cards' command.", Color.Info)

    nextAdjustment()

    val firstPlotChanged = canChangeFirstPlot && origFirstPlot.isEmpty != game.firstPlotEntry.isEmpty
    val moved = movedLapsing.sorted.distinct

    if (firstPlotChanged || moved.nonEmpty) {
      if (firstPlotChanged)
        logAdjustment(tr"1st plot marker")
      if (moved.nonEmpty) {
        logAdjustment(tr"Location of lapsing/1st plot markers for cards [${moved.map(cardNumAndName).mkString(", ")}]")
        // Check to see if we need to move troops to/from the out of play box
        val newOopTroops = countLapsingOopTroops(game.eventsLapsing)
        val delta = newOopTroops - origOopTroops
        if (delta > 0) {
          val items = selectTroopsToPutOffMap(delta)
          for (MapItem(name, num) <- items)
            putTroopsInOffMapBox(name, num)
        }
        else if (delta < 0)
          moveOfMapTroopsToTrack(delta.abs)
      }
      saveAdjustment(tr"lapsing/1st plot markers")
    }
  }

  def adjustEventMarkers(): Unit = {
    case class OopTroops(marker: GlobalMarker, numTroops: Int)
    val OutOfPlayTroops = List(OopTroops(Sequestration, 3), OopTroops(SouthChinaSeaCrisis, 2))
    def countOopTrrops(inplayMarkers: List[GlobalMarker]): Int =
      inplayMarkers.foldLeft(0) { (sum, marker) =>
        sum + OutOfPlayTroops
          .find(_.marker == marker)
          .map(_.numTroops)
          .getOrElse(0)
      }

    val AllMarkers = GlobalMarkers.keys.toList.sorted
    var inPlay = game.markers
    val priorGameState = game
    def available = AllMarkers.filterNot(inPlay.contains)
    def showColums(xs: List[GlobalMarker]): Unit = {
      if (xs.isEmpty) println(tr"none")
      else columnFormat(xs.map(_.name), 4) foreach println
    }
    @tailrec def getNextResponse(): Unit = {
      println()
      println(separator())
      println(tr"Global markers that are currently in play:")
      showColums(inPlay)
      println()
      println(tr"Global markers that are out of play:")
      showColums(available)
      println()
      println(tr"Enter a marker name to move it between in play and out of play.")
      askOneOf(tr"Marker: ", AllMarkers, allowNone = true, allowAbort = false) match {
        case None =>
        case Some(name) if inPlay.contains(GlobalMarker(name)) =>
          inPlay = inPlay.filterNot(_.name == name)
          getNextResponse()
        case Some(name) =>
          val marker = GlobalMarker(name)
          inPlay = marker :: inPlay
          if (marker == TrumpTweetsON)
            inPlay = inPlay.filterNot(_ == TrumpTweetsOFF)
          else if (marker == TrumpTweetsOFF)
            inPlay = inPlay.filterNot(_ == TrumpTweetsON)
          getNextResponse()
      }
    }
    getNextResponse()
    inPlay = inPlay.sorted
    if (inPlay != game.markers) {
      logAdjustment(tr"Global Markers", game.markers, inPlay)
      // Check to see if we need to move troops to/from the out of play box
      val oldOop = countOopTrrops(game.markers)
      val newOop = countOopTrrops(inPlay)
      if (oldOop > newOop)
        moveOfMapTroopsToTrack(oldOop - newOop)
      else if (newOop > oldOop) {
        val items = selectTroopsToPutOffMap(newOop - oldOop)
        for (MapItem(name, num) <- items)
          putTroopsInOffMapBox(name, num)
      }

      game = game.copy(markers = inPlay)
      saveAdjustment(tr"Global Markers")

      logExtraCellCapacityChange(priorGameState)
    }
  }

  def adjustPlotTargets(): Unit = {
    val origTargetNames = game.plotData.resolvedTargets.map(_.name)
    var targetNames = origTargetNames

    def nextAction(): Unit = {
      val nonTargets = countryNames(game.countries).filterNot(targetNames.apply)
      sealed trait Choice
      case object Add extends Choice
      case object Delete extends Choice
      case object Done extends Choice
      val choices = List(
        choice(nonTargets.nonEmpty,  Add,    tr"Add a country to the resolved plot targets"),
        choice(targetNames.nonEmpty, Delete, tr"Remove a country from the resolved plot targets"),
        choice(true,                 Done,   "Finished")
      ).flatten
      println(tr"\nCountries where plots were resolved in the last plot resolution phase:")
      if (targetNames.isEmpty)
        println(tr"none")
      else
        println(targetNames.toList.sorted.mkString(", "))
      askMenu(tr"Choose one: ", choices, allowAbort = false).head  match {
        case Add  =>
          val name = askCountry(tr"Select country to add: ", nonTargets.sorted, allowAbort = false)
          targetNames = targetNames + name
          nextAction()
        case Delete =>
          val name = askCountry(tr"Select country to remove: ", targetNames.toList.sorted, allowAbort = false)
          targetNames = targetNames - name
          nextAction()
        case Done =>
      }
    }

    nextAction()
    if (targetNames != origTargetNames) {
      val targets = targetNames.map(name => PlotTarget(name, game.getCountry(name).isMuslim))
      logAdjustment(
        tr"Resolved plot targets", origTargetNames.toList.sorted, targetNames.toList.sorted)
      val updatedPlots = game.plotData.copy(resolvedTargets = targets)
      game = game.copy(plotData = updatedPlots)
      saveAdjustment(tr"Resolved plot targets")
    }
  }

  def adjustPlots(): Unit = {
    class Location(val name: String, var plots: Vector[Plot])

    val Avail = new Location(tr"Available Box", game.availablePlots.toVector)
    val Resolved = new Location(tr"Resolved Box", game.resolvedPlots.toVector)
    val Removed = new Location(tr"Removed WMD", game.removedPlots.toVector)
    val locations = List(Avail, Resolved, Removed)

    def showAll(): Unit = {
      val width = longestString(locations.map(_.name))
      println()
      for (loc <- locations)
        println(tr"${padLeft(loc.name,  width)}: ${plotsDisplay(loc.plots.toList)}")
    }

    def askPlot(source: Location): Option[Plot] =
      source.plots match {
        case Nil => None
        case _ =>
          val choices = source.plots.toList.sorted.map(p => Some(p) -> p.toString) :+
            (None, tr("Cancel"))
          askMenu(tr"Move which plot:", choices, allowAbort = false).head
      }

    def moveFrom(source: Location): Unit = {
      askPlot(source) match {
        case None =>
        case Some(plot) =>
          val dests = if (plot == PlotWMD)
            List(Avail, Removed).filter(l => l != source)
          else
            List(Avail, Resolved).filter(l => l != source)
          val locChoices = dests.map(l => Some(l) -> l.name)
          val choices = locChoices ::: List(None ->tr("Cancel"))
          askMenu(tr"Move $plot to: ", choices, allowAbort = false).head match {
            case None =>
            case Some(dest) =>
              val index = source.plots.indexOf(plot)
              source.plots = source.plots.patch(index, Vector.empty, 1)
              dest.plots = dest.plots :+ plot
          }
      }
    }


    def nextAction(): Unit = {
      val locChoices = locations
        .filter(_.plots.nonEmpty)
        .map(l => Some(l) -> l.name)
      val choices = locChoices ::: List(None ->tr("Finished"))

      showAll()
      askMenu(tr"Move a plot from: ", choices, allowAbort = false).head match {
        case None =>
        case Some(source)  =>
          moveFrom(source)
          nextAction()
      }
    }

    if (locations.map(_.plots.size).sum == 0)
      println(tr"Nothing to adjust, all plots are on the map")
    else {
      nextAction()

      val availableChanged = Avail.plots.toList.sorted != game.plotData.availablePlots.sorted
      val resolvedChanged = Resolved.plots.toList.sorted != game.plotData.resolvedPlots.sorted
      val removedChanged = Removed.plots.toList.sorted != game.plotData.removedPlots.sorted

      if (availableChanged || resolvedChanged || removedChanged) {
        if (availableChanged)
          logAdjustment(tr"Available plots", plotsDisplay(game.availablePlots), plotsDisplay(Avail.plots.toList))
        if (resolvedChanged)
          logAdjustment(tr"Resolved plots", plotsDisplay(game.resolvedPlots), plotsDisplay(Resolved.plots.toList))
        if (removedChanged)
          logAdjustment(tr"Removed plots", plotsDisplay(game.removedPlots), plotsDisplay(Removed.plots.toList))

        val updatedPlots = game.plotData.copy(
         availablePlots = Avail.plots.toList,
         resolvedPlots  = Resolved.plots.toList,
         removedPlots   = Removed.plots.toList)
        game = game.copy(plotData = updatedPlots)
        saveAdjustment(tr"Available, resolved, removed plots")
      }
    }
  }


  def adjustCountry(name: String): Unit = {
    @tailrec def getNextResponse(): Unit = {
      val (actions, choices) = if (game.isMuslim(name)) {
        val actions = ListMap(
          "active cells"       -> adjustActiveCells _,
          "advisors"           -> adjustCountryAdvisors _,
          "aid"                -> adjustAid _,
          "awakening"          -> adjustAwakening _,
          "alignment"          -> adjustAlignment _,
          "besieged regime"    -> adjustBesiegedRegime _,
          "cadre"              -> adjustCadres _,
          "caliphate capital"  -> adjustCaliphateCapital _,
          "civil war"          -> adjustCivilWar _,
          "flip to non-Muslim" -> adjustToNonMuslim _,
          "governance"         -> adjustGovernance _,
          "markers"            -> adjustCountryMarkers _,
          "militia"            -> adjustMilitia _,
          "plots"              -> adJustCountryPlots _,
          "reaction"           -> adjustReaction _,
          "regime change"      -> adjustRegimeChange _,
          "sleeper cells"      -> adjustSleeperCells _,
          "troops"             -> adjustTroops _,
          "wmd cache"          -> adjustCountryWMDCache _,
        )
        var choices = actions.keysIterator.toList
          .filter {
            case "flip to non-Muslim" => (name == Iran || name == Nigeria)
            case _ => true
          }
        (actions, choices)
      }
      else {
        val actions = ListMap(
          "active cells"   -> adjustActiveCells _,
          "cadre"          -> adjustCadres _,
          "flip to muslim" -> adjustToMuslim _,
          "markers"        -> adjustCountryMarkers _,
          "plots"          -> adJustCountryPlots _,
          "posture"        -> adjustCountryPosture _,
          "sleeper cells"  -> adjustSleeperCells _,
          "troops"         -> adjustTroops _, // Valid in Philippines if Abu Sayyaf
        )
        var choices = actions.keysIterator.toList
          .filter {
            case "posture" => !List(Israel, Iran).contains(name)
            case "flip to muslim" => (name == Iran || name == Nigeria)
            case _ => true
          }
        (actions, choices)
      }

      for (SummaryEntry(text, color) <- game.countrySummary(name).entries)
        displayLine(text, color)
      displayLine(separator(54))

      askOneOf(tr"[$name attribute] (? for list): ", choices, allowNone = true, allowAbort = false) match {
        case None        =>
        case Some(selected) =>
          actions(selected)(name)
          getNextResponse()
      }

    }
    // Start response loop
    getNextResponse()
  }


  def adjustCountryPosture(name: String): Unit = {
    game.getCountry(name) match {
      case _: MuslimCountry =>
        throw new IllegalArgumentException(s"Cannot set posture of Muslim country: $name")
      case n: NonMuslimCountry if n.iranSpecialCase =>
        println(tr"Iran is a special case that does not have a posture.")
        pause()
      case n: NonMuslimCountry if name == UnitedStates =>
        val newValue = oppositePosture(game.usPosture)
        logAdjustment(tr"US posture", game.usPosture, newValue)
        game = game.copy(usPosture = newValue)
        saveAdjustment(tr"US posture")

      case n: NonMuslimCountry =>
        val choices = (PostureUntested::Soft::Hard::Nil).filterNot(_ == n.posture)
        val prompt = tr"New posture (${orList(choices)}): "
        askOneOf(prompt, choices, allowNone = true, allowAbort = false) foreach { newPosture =>
          logAdjustment(name, "Posture", n.posture, newPosture)
          if (name == UnitedStates)
            game = game.copy(usPosture = newPosture)
          else
            game = game.updateCountry(n.copy(postureValue = newPosture))
          saveAdjustment(name, "Posture")
        }
    }
  }

  def adjustAlignment(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot set alignment of non-Muslim country: $name")
      case m: MuslimCountry if m.isUntested =>
        println(tr"$name is untested. Set the governance first.")
        pause()
      case m: MuslimCountry =>
        val choices = (Ally::Neutral::Adversary::Nil).filterNot(_ == m.alignment)
        val prompt = tr"New alignment (${orList(choices)}): "
        askOneOf(prompt, choices, allowNone = true, allowAbort = false) foreach { newAlignment =>
          logAdjustment(name, "Alignment", m.alignment, newAlignment)
          game = game.updateCountry(m.copy(alignment = newAlignment))
          checkTehranBeirutLandCorridor()
          saveAdjustment(name, "Alignment")
        }
    }
  }

  def adjustGovernance(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot set governance of non-Muslim country: $name")
      case m: MuslimCountry =>
        val choices = List(GovernanceUntested, Good, Fair, Poor, IslamistRule)
          .filterNot(_ == m.governance)
          .map(govToString)
        val prompt = tr"New governance (${orList(choices)}): "
        val choice = askOneOf(prompt, choices, allowNone = true, allowAbort = false)
        choice.map(govFromString).foreach { newGov =>
          // When a country becomes Good or Islamist Rule, the country cannot contain:
          //  aid, besiege regime, civil war, regime change, awakening, reaction
          // Further when the country becomes Good, it cannot be the Caliphate Capital.
          val goodOrIslamist = newGov == Good || newGov == IslamistRule
          val nixAid          = goodOrIslamist && m.aidMarkers != 0
          val nixBesieged     = goodOrIslamist && m.besiegedRegime
          val nixCivilWar     = goodOrIslamist && m.civilWar
          val nixRegimeChange = goodOrIslamist && m.inRegimeChange
          val nixCapital      = game.isCaliphateCapital(name) && (nixCivilWar || nixRegimeChange || newGov != IslamistRule)
          val nixMember       = game.isCaliphateMember(name) && (nixCivilWar || nixRegimeChange || newGov != IslamistRule)
          val nixAwakening    = goodOrIslamist && m.awakening != 0
          val nixReaction     = goodOrIslamist && m.reaction != 0
          val nixTrainingCamps= newGov == Good && m.hasMarker(TrainingCamps)
          val anyWarnings     = nixCapital || nixAid || nixBesieged || nixCivilWar ||
                                nixRegimeChange || nixAwakening || nixRegimeChange || nixTrainingCamps
          def warn(condition: Boolean, message: String): Unit = if (condition) println(message)

          warn(nixAid, tr"The aid markers will be removed.")
          warn(nixBesieged, tr"The besieged regime marker will be removed.")
          warn(nixCivilWar, tr"The civil war marker will be removed.")
          warn(nixRegimeChange, tr"The regime change marker will be removed.")
          if (nixCapital)
            tr"$name will no longer be the Caliphate Capital and the Caliphate will be removed completely."
          else if (nixMember)
            tr"$name will no longer be a member of the Caliphate."
          warn(nixAwakening, tr"The awakening markers will be removed.")
          warn(nixReaction, tr"The reaction markers will be removed.")
          warn(nixTrainingCamps, tr"The Training Camps marker will be removed")
          if (!anyWarnings || askYorN(tr"Do you wish to continue? (y/n) ")) {
            var updated = m
            logAdjustment(name, "Governance", govToString(updated.governance), govToString(newGov))
            updated = updated.copy(governance = newGov)
            if (updated.governance == IslamistRule && updated.alignment != Adversary) {
              logAdjustment(name, "Alignment", updated.alignment, Adversary)
              updated = updated.copy(alignment = Adversary)
            }
            if (nixAid) {
              logAdjustment(name, "Aid", updated.aidMarkers, 0)
              updated = updated.copy(aidMarkers = 0)
            }
            if (nixBesieged) {
              logAdjustment(name, tr"Besieged regime", updated.besiegedRegime, false)
              updated = updated.copy(besiegedRegime = false)
            }
            if (nixCivilWar) {
              logAdjustment(name, tr"Civil War", updated.civilWar, false)
              endCivilWar(name)
            }
            if (nixRegimeChange) {
              logAdjustment(name, tr"Regime change", updated.regimeChange, NoRegimeChange)
              updated = updated.copy(regimeChange = NoRegimeChange)
            }
            if (nixAwakening) {
              logAdjustment(name, tr"Awakening markers", updated.awakening, 0)
              updated = updated.copy(awakening = 0)
            }
            if (nixReaction) {
              logAdjustment(name, tr"Reaction markers", updated.reaction, 0)
              updated = updated.copy(reaction = 0)
            }
            evaluateCaliphateChanges {
              game = game.updateCountry(updated)
              removeTrainingCamp_?(name)
            }
            saveAdjustment(name, "Governance")
          }
        }
    }
  }

  def adjustActiveCells(name: String): Unit = {
    val c = game.getCountry(name)
    val origActive = c.pieces.activeCells
    val maxCells = origActive + game.cellsAvailable
    if (maxCells == 0) {
      println(tr"There are no cells available to add to this country.")
      pause()
    }
    else
      adjustInt(tr"Active cells", origActive, 0 to maxCells) foreach { value =>
        if (value < origActive)
          removeCellsFromCountry(name, Pieces(activeCells = origActive - value), false, addCadre = false, tr"$name adjusted: ")
        else if (value > origActive)
          addActiveCellsToCountry(name, value - origActive, tr"$name adjusted: ")
        saveAdjustment(name, tr"Active cells")
      }
  }

  def adjustSleeperCells(name: String): Unit = {
    val c = game.getCountry(name)
    val origSleepers = c.pieces.sleeperCells
    val maxCells = origSleepers + game.cellsAvailable
    if (game.isCaliphateMember(name)) {
      println(tr"$name is a Caliphate member and therefore cannot have sleeper cells.")
      pause()

    }
    else if (maxCells == 0) {
      println(tr"There a no cells available to add to this country.")
      pause()
    }
    else
      adjustInt(tr"Sleeper cells", origSleepers, 0 to maxCells) foreach { value =>
        if (value < origSleepers)
          removeCellsFromCountry(name, Pieces(sleeperCells = origSleepers - value), false, addCadre = false, tr"$name adjusted: ")
        else if (value > origSleepers)
          addSleeperCellsToCountry(name, value - origSleepers, tr"$name adjusted: ")
        saveAdjustment(name, tr"Sleeper cells")
      }
  }

  def adjustCadres(name: String): Unit = {
    val c = game.getCountry(name)
    adjustInt(tr"Cadres", c.cadres, 0 to 5) foreach { value =>
      logAdjustment(name, "Cadres", c.cadres, value)
      c match {
        case m: MuslimCountry    => game = game.updateCountry(m.copy(cadres = value))
        case n: NonMuslimCountry => game = game.updateCountry(n.copy(cadres = value))
      }
      saveAdjustment(name, "Cadres")
    }
  }

  def adjustTroops(name: String): Unit = {
    val c = game.getCountry(name)
    val maxTroops = c.pieces.usTroops + game.troopsAvailable
    if (maxTroops == 0) {
      println(tr"There are no troops available to add to this country.")
      pause()
    }
    else {
      adjustInt(tr"Troops", c.pieces.usTroops, 0 to maxTroops) foreach { value =>
        logAdjustment(name, "Troops", c.pieces.usTroops, value)
        val updated = c match {
          case m: MuslimCountry =>
            m.removePieces(c.pieces.only(USTroops)).addPieces(Pieces(usTroops = value))
          case n: NonMuslimCountry =>
            n.removePieces(c.pieces.only(USTroops)).addPieces(Pieces(usTroops = value))
        }
        game.updateCountry(updated)
        saveAdjustment(name, "Troops")
      }
    }
  }

  def adjustMilitia(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot add militia to non-Muslim country: $name")
      case m: MuslimCountry =>
        val maxMilitia = m.pieces.militia + game.militiaAvailable
        if (maxMilitia == 0) {
          println(tr"There are no troops available to add to this country.")
          pause()
        }
        else {
          adjustInt(tr"Militia", m.pieces.militia, 0 to maxMilitia) foreach { value =>
            logAdjustment(name, "Militia", m.pieces.militia, value)
            game = game.updateCountry(
              m.removePieces(m.pieces.only(Militia)).addPieces(Pieces(militia = value))
            )
          }
          saveAdjustment(name, "Militia")
        }
    }
  }

  def adjustAid(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot add aid to non-Muslim country: $name")
      case m: MuslimCountry if m.isGood =>
        println(tr"Cannot add aid to a country with Good governance")
        pause()
      case m: MuslimCountry if m.isIslamistRule =>
        println(tr"Cannot add aid to a country under Islamist Rule")
        pause()
      case m: MuslimCountry =>
        adjustInt(tr"Aid", m.aidMarkers, 0 to 10) foreach { value =>
          logAdjustment(name, "Aid", m.aidMarkers, value)
          game = game.updateCountry(m.copy(aidMarkers = value))
          saveAdjustment(name, "Aid")
        }
    }
  }

  def adjustAwakening(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot add awakening markers to non-Muslim country: $name")
      case m: MuslimCountry if m.isGood =>
        println(tr"Cannot add awakening markers to a country with Good governance")
        pause()
      case m: MuslimCountry if m.isIslamistRule =>
        println(tr"Cannot add awakening markers to a country under Islamist Rule")
        pause()
      case m: MuslimCountry if m.civilWar =>
        println(tr"Cannot add awakening markers to a country in Civil War")
        pause()
      case m: MuslimCountry =>
        adjustInt(tr"Awakening markers", m.awakening, 0 to 10) foreach { value =>
          logAdjustment(name, tr"Awakening markers", m.awakening, value)
          game = game.updateCountry(m.copy(awakening = value))
          saveAdjustment(name, tr"Awakening markers")
        }
    }
  }

  def adjustReaction(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot add reaction markers to non-Muslim country: $name")
      case m: MuslimCountry if m.isGood =>
        println(tr"Cannot add reaction markers to a country with Good governance")
        pause()
      case m: MuslimCountry if m.isIslamistRule =>
        println(tr"Cannot add reaction markers to a country under Islamist Rule")
        pause()
      case m: MuslimCountry if m.civilWar =>
        println(tr"Cannot add reaction markers to a country in Civil War")
        pause()
      case m: MuslimCountry =>
        adjustInt(tr"Reaction markers", m.reaction, 0 to 10) foreach { value =>
          logAdjustment(name, tr"Reaction markers", m.reaction, value)
          game = game.updateCountry(m.copy(reaction = value))
          saveAdjustment(name, tr"Reaction markers")
        }
    }
  }

  def adjustBesiegedRegime(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot add besieged regime to non-Muslim country: $name")
      case m: MuslimCountry if m.isGood =>
        println(tr"Cannot add besieged regime to a country with Good governance")
        pause()
      case m: MuslimCountry if m.isIslamistRule =>
        println(tr"Cannot add besieged regime to a country under Islamist Rule")
        pause()
      case m: MuslimCountry =>
        val newValue = !m.besiegedRegime
        logAdjustment(name, tr"Besieged regime", m.besiegedRegime, newValue)
        game = game.updateCountry(m.copy(besiegedRegime = newValue))
        saveAdjustment(name, tr"Besieged regime")
    }
  }

  def adjustRegimeChange(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot add Regime Change to non-Muslim country: $name")
      case m: MuslimCountry if m.isGood =>
        println(tr"Cannot add Regime Change to a country with Good governance")
        pause()
      case m: MuslimCountry if m.isIslamistRule =>
        println(tr"Cannot add Regime Change to a country under Islamist Rule")
        pause()
      case m: MuslimCountry =>
        val choices = (NoRegimeChange::GreenRegimeChange::TanRegimeChange::Nil).filterNot(_ == m.regimeChange)
        val prompt = tr"New regime change value (${orList(choices)}): "
        askOneOf(prompt, choices, allowNone = true, allowAbort = false) foreach { newValue =>
          val nixCapital = newValue == NoRegimeChange && game.isCaliphateCapital(name)
          if (nixCapital)
            displayLine(tr"\n$name will no longer be the Caliphate Capital and the Caliphate will be removed completely.", Color.Info)
          if (!nixCapital || askYorN(tr"Do you wish continue? (y/n) ")) {
            logAdjustment(name, tr"Regime change", m.regimeChange, newValue)
            evaluateCaliphateChanges {
              var updated = m.copy(regimeChange = newValue)
              game = game.updateCountry(updated)
            }
            saveAdjustment(name, tr"Regime Change")
          }
        }
    }
  }

  def adjustCivilWar(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Cannot add Civil War to non-Muslim country: $name")
      case m: MuslimCountry if m.isGood =>
        println(tr"Cannot add Civil War to a country with Good governance")
        pause()
      case m: MuslimCountry if m.isIslamistRule =>
        println(tr"Cannot add Civil War to a country under Islamist Rule")
        pause()
      case m: MuslimCountry =>
        val newValue = !m.civilWar
        logAdjustment(name, tr"Civil War", m.civilWar, newValue)
        if (newValue)
          startCivilWar(name)
        else
          endCivilWar(name)
        saveAdjustment(name, tr"Civil War")
    }
  }

  def adjustCaliphateCapital(name: String): Unit = {
    game.getCountry(name) match {
      case _: NonMuslimCountry =>
        throw new IllegalArgumentException(s"Non-Muslim cannot be the Caliphate capital: $name")
      case m: MuslimCountry if !m.caliphateCandidate =>
        println(tr"$name is not a valid Caliphate country.  Must be one of: Islamist Rule, Regime Change, Civil War")
        pause()
      case m: MuslimCountry =>
        (game.isCaliphateCapital(name), game.caliphateCapital) match {
          case (true, _) =>
            logAdjustment(name, tr"Caliphate Capital", true, false)
            game = game.copy(caliphateCapital = None)
          case (false, None) =>
            logAdjustment(name, tr"Caliphate Capital", false, true)
            game = game.copy(caliphateCapital = Some(name))
            for (member <- game.allCaliphateMembers) {
              if (member == name)
                log(tr"Place Caliphate capital marker in $member.")
                else
                  log(tr"Place Caliphate member marker in $member.")
              flipAllSleepersCells(member)
            }

          case (false, Some(previousCapitalName)) =>
            logAdjustment(previousCapitalName, tr"Caliphate Capital", true, false)
            logAdjustment(name, tr"Caliphate Capital", false, true)
            val oldCaliphate = game.allCaliphateMembers.toSet
            game = game.copy(caliphateCapital = Some(name))
            val newCaliphate = game.allCaliphateMembers.toSet
            val removedMembers = (oldCaliphate -- newCaliphate)
              .toSeq
              .sorted(CaliphateOrdering)
            val addedMembers = (newCaliphate -- oldCaliphate - name)
              .toSeq
              .sorted(CaliphateOrdering)

            for (member <- removedMembers) {
              if (member == previousCapitalName)
                log(tr"Remove Caliphate capital marker from $member.")
              else
                log(tr"Remove Caliphate member marker from $member.")
            }
            if (oldCaliphate.contains(name))
                log(tr"Remove Caliphate member marker from $name.")
            log(tr"Place Caliphate capital marker in $name.")
            flipAllSleepersCells(name)

            for (member <- addedMembers) {
              log(tr"Place Caliphate member marker in $member.")
              flipAllSleepersCells(member)
            }
        }
        saveAdjustment(name, tr"Caliphate Capital")
    }
  }

  // Move plots between country and available/resolved
  def adJustCountryPlots(name: String): Unit = {
    sealed trait Action {
      def perform(): Unit
    }
    sealed trait AddAction extends Action {
      def candidates: List[Plot]
      def ok = candidates.nonEmpty
    }
    sealed trait RemoveAction extends Action {
      def candidates: List[PlotOnMap]
      def ok = candidates.nonEmpty
    }
    case object FromAvail extends AddAction {
      def candidates = game.availablePlots.sorted
      def perform(): Unit = {
        val plot = askPlots(candidates, 1, allowAbort = false).head
        addAvailablePlotToCountry(name, plot, ignoreAbuSayyaf = true)
      }
    }
    case object FromResolved extends AddAction {
      def candidates = game.resolvedPlots.sorted
      def perform(): Unit = {
        val plot = askPlots(candidates, 1, allowAbort = false).head
        addResolvledPlotToCountry(name, plot)
      }
    }
    case object FromRemoved extends AddAction {
      def candidates = game.removedPlots.sorted
      def perform(): Unit = {
        addRemovedPlotToCountry(name, PlotWMD)
      }
    }
    case object ToAvail extends RemoveAction {
      def candidates = game.getCountry(name).plots.sorted
      def perform(): Unit = {
        val plot = askMapPlots(candidates, 1, allowAbort = false).head
        removePlotFromCountry(name, plot, toAvailable = true)
      }
    }
    case object ToResolved extends RemoveAction {
      def candidates = game.getCountry(name).plots.filter(_.plot != PlotWMD).sorted
      def perform(): Unit = {
        val plot = askMapPlots(candidates, 1, allowAbort = false).head
        removePlotFromCountry(name, plot, toAvailable = false)
      }
    }
    case object ToRemoved extends RemoveAction {
      def candidates = game.getCountry(name).plots.filter(_.plot == PlotWMD).sorted
      def perform(): Unit = {
        // Unless one is backlashed, then all WMD are identical
        val plot = if (candidates.forall(_ == candidates.head))
          candidates.head
        else
          askMapPlots(candidates, 1, allowAbort = false).head
        removeWMDPlotFromCountry(name, plot)
      }
    }

    def nextAction(): Unit = {
      val choices = List(
        choice(ToAvail.ok,      Some(ToAvail),   tr"Remove to available"),
        choice(ToResolved.ok,   Some(ToResolved), tr"Remove to resolved"),
        choice(ToRemoved.ok,    Some(ToRemoved),  tr"Remove WMD to out of play"),
        choice(FromAvail.ok,    Some(FromAvail),  tr"Add from available"),
        choice(FromResolved.ok, Some(FromResolved),  tr"Add from resolved"),
        choice(FromRemoved.ok,  Some(FromRemoved),  tr"Add WMD from out of play"),
        choice(true,            None, "Finished")
      ).flatten

      displayLine(tr"\n$name")
      displayLine(separator())
      displayLine(tr"In country   : ${mapPlotsDisplay(ToAvail.candidates)}")
      displayLine(tr"Available box: ${plotsDisplay(FromAvail.candidates)}")
      displayLine(tr"Resolved box : ${plotsDisplay(FromResolved.candidates)}")
      displayLine(tr"Out of play  : ${plotsDisplay(FromRemoved.candidates)}")

      askMenu(tr"Choose plot adjustment: ", choices, allowAbort = false).head  match {
        case Some(action) =>
          action.perform()
          nextAction()
        case None =>
      }
    }

    val origCountry  = ToAvail.candidates
    val origAvail    = FromAvail.candidates
    val origResolved = FromResolved.candidates
    val origRemoved  = FromRemoved.candidates

    if (origCountry.isEmpty && origAvail.isEmpty && origResolved.isEmpty && origRemoved.isEmpty)
      displayLine(tr"Nothing to adjust, there are no plots", Color.Info) // Should never happen!
    else {
      nextAction()

      val countryChanged = origCountry != ToAvail.candidates
      val availableChanged = origAvail != FromAvail.candidates
      val resolvedChanged = origResolved != FromResolved.candidates
      val removedChanged = origRemoved != FromRemoved.candidates
      if (countryChanged || availableChanged || resolvedChanged || removedChanged) {
        if (countryChanged)
          logAdjustment(name, "plots", mapPlotsDisplay(origCountry), mapPlotsDisplay(ToAvail.candidates))
        if (availableChanged)
          logAdjustment(tr"Available plots", plotsDisplay(origAvail), plotsDisplay(FromAvail.candidates))
        if (resolvedChanged)
          logAdjustment(tr"Resolved plots", plotsDisplay(origResolved), plotsDisplay(FromResolved.candidates))
        if (removedChanged)
          logAdjustment(tr"Removed plots", plotsDisplay(origRemoved), plotsDisplay(FromRemoved.candidates))

        saveAdjustment(name, "Plots")
      }
    }
  }

  // Note: Advisors are not handled by this function because a country can contain
  //       multiple Advisors markers.  Set adjustCountryAdvisors()
  def adjustCountryMarkers(name: String): Unit = {
    val country = game.getCountry(name)
    val priorGameState = game
    var inPlay = country.markers
    val AllMarkers = CountryMarkers.keys.toList.sorted
    def available = AllMarkers.filterNot(inPlay.contains)
    def showColums(xs: List[CountryMarker]): Unit = {
      if (xs.isEmpty) println(tr"none")
      else columnFormat(xs.map(_.name), 4) foreach println
    }
    @tailrec def getNextResponse(): Unit = {
      println()
      println(tr"$name markers:")
      showColums(inPlay)
      println()
      println(tr"Country markers that are out of play:")
      showColums(available)
      println()
      println(tr"Enter a marker name to move it between $name and out of play.")
      askOneOf(tr"Marker: ", AllMarkers, allowNone = true, allowAbort = false) match {
        case None =>
        case Some(Advisors.name) =>
          println(tr"use 'adjust advisors' to adjust Advisors Markers")
          getNextResponse()
        case Some(name) if inPlay.contains(GlobalMarker(name)) =>
          inPlay = inPlay.filterNot(_.name == name)
          getNextResponse()
        case Some(name) =>
          inPlay = CountryMarker(name) :: inPlay
          getNextResponse()
      }
    }
    getNextResponse()
    inPlay = inPlay.sorted
    if (inPlay != country.markers) {

      logAdjustment(name, "Markers", country.markers, inPlay)
      country match {
        case m: MuslimCountry    => game = game.updateCountry(m.copy(markers = inPlay))
        case n: NonMuslimCountry => game = game.updateCountry(n.copy(markers = inPlay))
      }

      logExtraCellCapacityChange(priorGameState)
      saveAdjustment(name, "Markers")
    }
  }

  def adjustCountryAdvisors(name: String): Unit = {
    val numInOtherCountries = game.muslims.map(m => if (m.name == name) 0 else m.numAdvisors).sum
    val m = game.getMuslim(name)
    var inPlace = m.markers.filter(_ == Advisors)
    val origNumAdvisors = inPlace.size
    var available = List.fill(Manifest.Advisors - numInOtherCountries - inPlace.size)(Advisors)

    if (inPlace.isEmpty && available.isEmpty)
      println(tr"All of the Advisors markers are in other countries")
    else {
      def getNextResponse(): Unit = {
        println()
        println(tr"$name now contains ${amountOf(inPlace.size, "Advisors marker")}")
        println(tr"There are ${amountOf(available.size, "available Advisors marker")}")
        sealed trait Choice
        case object Place extends Choice
        case object Remove extends Choice
        case object Done extends Choice
        val choices = List(
          choice(available.nonEmpty, Place,  tr"Add an Advisors marker"),
          choice(inPlace.nonEmpty,   Remove, tr"Remove an Advisors marker"),
          choice(true,               Done,   "Finished")
        ).flatten
        askMenu(tr"Choose one:", choices, allowAbort = false).head match {
          case Place =>
            inPlace = Advisors :: inPlace
            available = available.tail
            getNextResponse()

          case Remove =>
            available = Advisors :: available
            inPlace = inPlace.tail
            getNextResponse()

          case Done =>
        }
      }
      getNextResponse()

      if (inPlace.size != origNumAdvisors) {
        val newMarkers = inPlace ::: (m.markers.filterNot(_ == Advisors))
        logAdjustment(name, "Markers", m.markers, newMarkers)
        game = game.updateCountry(m.copy(markers = newMarkers))
        saveAdjustment(name, "Markers")
      }
    }
  }

  def adjustCountryWMDCache(name: String): Unit = {
    val origCache = game.getCountry(name).wmdCache
    val origAvail = game.plotData.numAvailWMD
    val origRemoved = game.plotData.numRemovedWMD

    def nextAction(): Unit = {
      val numCache = game.getCountry(name).wmdCache
      val numAvail = game.plotData.numAvailWMD
      val numRemoved = game.plotData.numRemovedWMD
      sealed trait Choice
      case object DelAvail extends Choice
      case object DelRemoved extends Choice
      case object AddAvail extends Choice
      case object AddRemoved extends Choice
      case object Done extends Choice
      val choices = List(
        choice(numCache > 0,   DelAvail,   tr"Remove to available box"),
        choice(numCache > 0,   DelRemoved, tr"Remove out of the game"),
        choice(numAvail > 0,   AddAvail,   tr"Add from available box"),
        choice(numRemoved > 0, AddRemoved, tr"Add from out of play"),
        choice(true,           Done,       "Finished")
      ).flatten

      displayLine(tr"\n$name")
      displayLine(separator())
      displayLine(tr"WMD Cache   : $numCache")
      displayLine(tr"Available   : $numAvail")
      displayLine(tr"Out of play : $numRemoved")
      askMenu(tr"Adjust WMD cache in $name:", choices).head match {
        case DelAvail   =>
          val num = askInt(tr"\nRemove how many to available?", 0, numCache)
          moveWMDCacheToAvailable(name, num)
          nextAction()
        case DelRemoved =>
          val num = askInt(tr"\nRemove how many out of the game?", 0, numCache)
          removeCachedWMD(name, num, bumpPrestige = false)
          nextAction()
        case AddAvail   =>
          val num = askInt(tr"\nAdd how many from available?", 0, numAvail)
          addAvailableWMDToCache(name, num)
          nextAction()
        case AddRemoved =>
          val num = askInt(tr"\nAdd how many from out of play?", 0, numRemoved)
          addRemovedWMDToCache(name, num)
          nextAction()
        case Done =>
      }
    }

    nextAction()

    val cacheChanged = origCache != game.getCountry(name).wmdCache
    val availChanged = origAvail != game.plotData.numAvailWMD
    val removedChanged = origRemoved != game.plotData.numRemovedWMD

    if (cacheChanged || availChanged || removedChanged) {
      if (cacheChanged)
        logAdjustment(name, tr"WMD cache", origCache, game.getCountry(name).wmdCache)
      if (availChanged)
        logAdjustment(name, tr"Available WMD", origAvail, game.plotData.numAvailWMD)
      if (removedChanged)
        logAdjustment(name, tr"Removed WMD", removedChanged, game.plotData.numRemovedWMD)
      saveAdjustment(name, tr"WMD cache")
    }
  }

  def adjustToNonMuslim(name: String): Unit = {
    assert(name == Iran || name == Nigeria, s"Cannot flip $name to non-Muslim")
    if (game isMuslim name) {
      game = game.updateCountry(if (name == Iran) DefaultIran else DefaultNigeria)
      logAdjustment(name, "Flipped", "Muslim", "non-Muslim")
      saveAdjustment(name, "Flipped")
    }
  }

  def adjustToMuslim(name: String): Unit = {
    assert(name == Iran || name == Nigeria, s"Cannot flip $name to muslim")
    if (game isNonMuslim name) {
      game = game.updateCountry(if (name == Iran) DefaultMuslimIran else DefaultMuslimNigeria)
      logAdjustment(name, "Flipped", "non-Muslim", "Muslim")
      saveAdjustment(name, "Flipped")
    }
  }
}

