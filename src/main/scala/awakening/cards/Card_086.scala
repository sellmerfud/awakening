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

import awakening.LabyrinthAwakening._
import awakening.JihadistBot

// Card Text:
// ------------------------------------------------------------------
// US discards a random card. -1 Prestige.
// Place a cell in a Shia-Mix country.
// ------------------------------------------------------------------
object Card_086 extends Card(86, "Lebanon War", Jihadist, 3, NoRemove, NoLapsing, NoAutoTrigger) {
  // Used by the US Bot to determine if the executing the event would alert a plot
  // in the given country
  override
  def eventAlertsPlot(countryName: String, plot: Plot): Boolean = false

  // Used by the US Bot to determine if the executing the event would remove
  // the last cell on the map resulting in victory.
  override
  def eventRemovesLastCell(): Boolean = false

  // Returns true if the printed conditions of the event are satisfied
  override
  def eventConditionsMet(role: Role) = true

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = if (game.botEnhancements)
    hasCardInHand(US)
  else
    hasCardInHand(US) || game.prestige > 1 || game.cellsAvailable > 0

  val isCandidate = (m: MuslimCountry) => !m.truce && m.isShiaMix

  // Place cell in Good Muslim without troops, if possible (priority to highest res*).
  // Otherwise choose among all Shia-Mix countries using Recruit/Travel To priorities
  def enhBotShiaMixTarget: String = {
    import JihadistBot.{ HighestPrintedResourcePriority, recruitAndTravelToPriorities}
    val goodNoTroopsCandidates = game.muslims
      .filter { m =>
        isCandidate(m) &&
        m.isGood &&
        m.totalTroops == 0 &&
        !(m.name == Pakistan && m.hasMarker(BenazirBhutto))
      }
    val allCanididates = game.muslims
      .filter(isCandidate)

    if (goodNoTroopsCandidates.nonEmpty)
      JihadistBot.topPriority(goodNoTroopsCandidates, HighestPrintedResourcePriority::Nil)
        .map(_.name)
        .get
    else
      JihadistBot.topPriority(allCanididates, recruitAndTravelToPriorities)
        .map(_.name)
        .get
  }
  
  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    if (hasCardInHand(US)) {
      if (isHuman(role))
        log(tr"\nDiscard the top card of the $US Bot's hand", Color.Event)
      else
        log(tr"\nYou ($US) must randomly discard one card", Color.Event)
      askCardsDiscarded(US, 1)
    }
    else
      log(tr"\nThe $US does not have a card to discard.", Color.Event)
    decreasePrestige(1)

    if (game.cellsAvailable > 0) {
      val candidates = countryNames(game.muslims.filter(isCandidate))
      val name = if (isHuman(role))
        askCountry(tr"Select a Shia-Mix country: ", candidates)
      else if (game.botEnhancements)
        enhBotShiaMixTarget
      else
        JihadistBot.cellPlacementPriority(false)(candidates).get

      addEventTarget(name)
      testCountry(name)
      addSleeperCellsToCountry(name, 1)
    }
    else
      log(tr"\nNo cells available to place in a Shia-Mix country", Color.Event)
  }
}
