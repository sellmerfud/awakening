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
// Play in a country that is Poor, or in Civil War, or in any
// untested Muslim country in Africa.
// Place up to three Cells there.
// ------------------------------------------------------------------
object Card_321 extends Card(321, "Ungoverned Spaces", Jihadist, 3, NoRemove, NoLapsing, NoAutoTrigger) {
  // Used by the US Bot to determine if the executing the event would alert a plot
  // in the given country
  override
  def eventAlertsPlot(countryName: String, plot: Plot): Boolean = false

  // Used by the US Bot to determine if the executing the event would remove
  // the last cell on the map resulting in victory.
  override
  def eventRemovesLastCell(): Boolean = false

  def getCandidates = countryNames(
    game.countries.filter(c => !c.truce && c.isPoor) :::
    game.muslims.filter(m => !m.truce && m.civilWar) :::
    game.getCountries(African).filter(c => !c.truce && c.isMuslim && c.isUntested)
  )

  // Returns true if the printed conditions of the event are satisfied
  override
  def eventConditionsMet(role: Role) = getCandidates.nonEmpty

  def newCaliphateCandidates = if (game.cellsAvailable >= 3)
    getCandidates.filter(canDeclareCaliphate)
  else
    Nil

  def mjpCandidate = JihadistBot.majorJihadPriorityCountry
    .filter(getCandidates.contains)

  override
  def eventWouldResultInVictoryFor(role: Role): Boolean = role match {
    case Jihadist =>
      !game.caliphateDeclared &&
      newCaliphateCandidates.nonEmpty &&
      game.cellsAvailable >= 3
      game.islamistResources == 5 &&
      (game.islamistAdjacency || isBot(Jihadist))

    case _ => false
  }
  
  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = if (game.botEnhancements) {
    // Playable if 3+ cells available and if the placement of those cells would either
    // establish the Caliphate Capital, or if they would be put in the current MJP.
    game.cellsAvailable >= 3 &&
    (newCaliphateCandidates.nonEmpty || mjpCandidate.nonEmpty)
  }
  else
    game.cellsAvailable > 0

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    if (game.cellsAvailable > 0) {
      val (target, num) = if (isHuman(role)) {
        val target = askCountry(tr"Which country: ", getCandidates)
        val num = askInt(tr"Place how many cells", 1, game.cellsAvailable min 3)
        (target, num)
      }
      else if (game.botEnhancements && game.cellsAvailable >= 3 && (newCaliphateCandidates.nonEmpty || mjpCandidate.nonEmpty)) {
        val target = JihadistBot.caliphatePriorityTarget(newCaliphateCandidates)
          .orElse(mjpCandidate)
          .get
        (target, 3)
      }
      else if (game.cellsAvailable >= 3 && game.islamistResources == 5) {
          // If we are placing 3 cells and we can declare caliphate then
          // select that country
          val target = JihadistBot.cellPlacementPriority(true)(getCandidates).get
          (target, 3)
        }
      else
        (JihadistBot.cellPlacementPriority(false)(getCandidates).get, game.cellsAvailable min 3)

      addEventTarget(target)
      addSleeperCellsToCountry(target, num)

      if (jihadistChoosesToDeclareCaliphate(target, num))
        declareCaliphate(target)
    }
    else
      log(tr"\nThere are no available cells. The event has no effect.", Color.Event)
  }
}
