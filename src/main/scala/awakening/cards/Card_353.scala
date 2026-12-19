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

package awakening.cards

import scala.util.Random.shuffle
import awakening.LabyrinthAwakening._
import awakening.JihadistBot

// Card Text:
// ------------------------------------------------------------------
// Play if there is a Lapsing or Marked event in play.
// Immediately end that Event and Discard or Remove it as appropriate.
// Draw a Card.
// Cannot be played in a Caliphate country.
// ------------------------------------------------------------------
object Card_353 extends Card(353, "Bowling Green Massacre", Unassociated, 3, NoRemove, NoLapsing, NoAutoTrigger) {
  // Used by the US Bot to determine if the executing the event would alert a plot
  // in the given country
  override
  def eventAlertsPlot(countryName: String, plot: Plot): Boolean = false

  // Used by the US Bot to determine if the executing the event would remove
  // the last cell on the map resulting in victory.
  override
  def eventRemovesLastCell(): Boolean = false

  def removingHormuzIsJihadistVictory = {
    val newLapsing = game.eventsLapsing.filterNot(e => e.cardNumber == StraitofHormuz)
    val newGame = game.copy(eventsLapsing = newLapsing)
    newGame.islamistResources >= 6
  }

  def removingOPECProductionCutIsJihadistVictory = {
    val newLapsing = game.eventsLapsing.filterNot(e => e.cardNumber == OPECProductionCut)
    val newGame = game.copy(eventsLapsing = newLapsing)
    newGame.islamistResources >= 6
  }

  // Has country marker and can be targeted (not truce or caliphate member)
  def hasCountryMarker(marker: CountryMarker) = (c: Country) =>
    c.hasMarker(marker) &&
    !c.truce &&
    !game.isCaliphateMember(c.name)

  def lapsingCandidates = game.eventsLapsing
    .filter { entry => entry.cardNumber != Truce }


  def bowlingGreenTargetEventInPlay: Boolean =
    game.markers.nonEmpty ||
    game.countries.exists(c => c.markers.nonEmpty && !c.truce && !game.isCaliphateMember(c.name)) ||
    lapsingCandidates.nonEmpty

  def bowlingGreenBotMarkers(role: Role): List[EventMarker] = {
    val globalMarkers: List[EventMarker] = game.markers
      .filter(GlobalMarkers(_) == role.opponent)
    val countryMarkers: List[EventMarker] =
      game.countries
      .filterNot(c => c.truce || game.isCaliphateMember(c.name))
      .flatMap(_.markers)
      .filter(CountryMarkers(_) == role.opponent)
    (globalMarkers ::: countryMarkers).sorted.distinct
  }

  def bowlingGreenBotLapsing(role: Role): List[Int] =
    lapsingCandidates
      .filter { event =>
        val card = deck(event.cardNumber)
        (role == US && card.association == Jihadist || card.lapsing == JihadistLapsing) ||
        (role == Jihadist && card.association == US || card.lapsing == USLapsing)
      }
      .map(_.cardNumber)

  // Enhanced Jihadist Bot Priority to the following events (if active):
  // 1. Strait of Homuz if cancelling it would end the game via Jihadist resource victory (Lapsing)
  // 2. OPEC Production Cut if cancellling it would end game via Jihadist resource victory (Lapsing)
  // 3. US China Trade War (Global Marker)
  // 4. Siege of Mosul (Lapsing)
  // 5. Fully Reserved Coin (Lapsing)
  // 6. Trump Tweets (Global Marker)
  // 7. Expanded ROE (Lapsing)
  // 8. Advisors. (Country Marker)
  def enhJihadBotPriorityEvent: Option[Either[EventMarker, Int]] = {
    if (lapsingEventInPlay(StraitofHormuz) && removingHormuzIsJihadistVictory)
      Some(Right(StraitofHormuz))
    else if (lapsingEventInPlay(OPECProductionCut) && removingOPECProductionCutIsJihadistVictory)
      Some(Right(OPECProductionCut))
    else if (globalEventInPlay(USChinaTradeWar))
      Some(Left(USChinaTradeWar))
    else if (lapsingEventInPlay(SiegeofMosul))
      Some(Right(SiegeofMosul))
    else if (lapsingEventInPlay(FullyResourcedCOIN))
      Some(Right(FullyResourcedCOIN))
    else if (globalEventInPlay(TrumpTweetsON))
      Some(Left(TrumpTweetsON))
    else if (lapsingEventInPlay(ExpandedROE))
      Some(Right(ExpandedROE))
    else if (game.countries.exists(hasCountryMarker(Advisors)))
      Some(Left(Advisors))
    else
      None
  }

  // Returns true if the printed conditions of the event are satisfied
  override
  def eventConditionsMet(role: Role) = bowlingGreenTargetEventInPlay

  override
  def eventWouldResultInVictoryFor(role: Role): Boolean = role match {
    case Jihadist => removingHormuzIsJihadistVictory || removingOPECProductionCutIsJihadistVictory
    case US => false
  }

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = role match {
    case Jihadist if game.botEnhancements =>
      enhJihadBotPriorityEvent.nonEmpty
    case _ =>
      bowlingGreenBotMarkers(role).nonEmpty ||
      bowlingGreenBotLapsing(role).nonEmpty
  }

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    val countryMarkers: List[EventMarker] = game.countries
      .filterNot(c => game.isCaliphateMember(c.name))
      .flatMap (_.markers)
    val markerChoices = (game.markers ::: countryMarkers)
      .sorted
      .distinct
      .map(m => m -> m.name)
    val lapsingChoices = lapsingCandidates
      .map(event => event.cardNumber -> deck(event.cardNumber).numAndName)
    sealed trait Choice
    case object Marker extends Choice
    case object Lapsing extends Choice
    val eventTypechoices = List(
      choice(markerChoices.nonEmpty, Marker,  tr"Remove an event marker"),
      choice(lapsingChoices.nonEmpty, Lapsing, tr"Remove a lapsing card")
    ).flatten

    // Left: marker name, Right: Lapsing card number
    val eventSelection: Either[EventMarker, Int] = if (isHuman(role)) {
      askMenu(tr"Choose one:", eventTypechoices).head match {
        case Marker =>
          Left(askMenu(tr"Remove which event marker:", markerChoices).head)
        case Lapsing =>
          Right(askMenu[Int](tr"Remove which lapsing card: ", lapsingChoices).head)
      }
    }
    else if (role == Jihadist && game.botEnhancements && enhJihadBotPriorityEvent.nonEmpty)
      enhJihadBotPriorityEvent.get
    else { // Bot will choose event marker first, then lapsing event
      val markers = bowlingGreenBotMarkers(role)
      val lapsing = bowlingGreenBotLapsing(role)
      if (markers.nonEmpty)
        Left(shuffle(markers).head)
      else
        Right(shuffle(lapsing).head)
    }

    eventSelection match {
      case Left(marker: GlobalMarker) =>
        removeGlobalEventMarker(marker)

      case Left(marker: CountryMarker) =>
        // Advisors marker can exist in multiple countries
        val target = countryNames(game.countries.filter(hasCountryMarker(marker))) match {
          case single::Nil => single
          case candidates if isHuman(role) => askCountry(tr"""Remove "$marker" from which country: """, candidates)
          case candidates => JihadistBot.troopsMilitiaTarget(candidates).get
        }
        addEventTarget(target)
        removeEventMarkersFromCountry(target, marker)

      case Right(lapsingCardNum) =>
        removeLapsingEvent(lapsingCardNum)
    }

    log(tr"\n$role player draws a card.", Color.Event)
    askCardDrawnFromDrawPile(role)
      .map(deck(_).numAndName)
      .foreach { cardDisplay =>
        if (isHuman(role))
          log(tr"\nAdd $cardDisplay to your ($role) hand.", Color.Event)
        else if (game.botEnhancements)
          log(tr"\nShuffle $cardDisplay into the $role Bot's hand of cards.", Color.Event)
        else
          log(tr"\nPlace $cardDisplay on top of the $role Bot's hand of cards.", Color.Event)
      }
  }
}
