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
// Play in a Muslim country with 2 or more Cells that is both Ally
// and Poor (or adjacent to a Civil War and not Good).
// Activate all Cells and place the country in Civil War.
// ------------------------------------------------------------------
object Card_293 extends Card(293, "Attempted Coup", Jihadist, 2, NoRemove, NoLapsing, NoAutoTrigger) {
  // Used by the US Bot to determine if the executing the event would alert a plot
  // in the given country
  override
  def eventAlertsPlot(countryName: String, plot: Plot): Boolean = false

  // Used by the US Bot to determine if the executing the event would remove
  // the last cell on the map resulting in victory.
  override
  def eventRemovesLastCell(): Boolean = false

  val isCandidate = (m: MuslimCountry) =>
    !m.truce &&
    !m.civilWar &&
    m.totalCells >= 2 &&
    ((m.isAlly && m.isPoor) || (game.adjacentToCivilWar(m.name) && !m.isGood))

  def getCandidates = countryNames(game.muslims.filter(isCandidate))

  // Playable in non-auto recruit countries with r-a<2
  val isEnhBotPreferred = (m: MuslimCountry) =>
    isCandidate(m) &&
    !m.autoRecruit &&
    (m.reaction - m.awakening < 2)

  def getEnhBotPreferred = countryNames(game.muslims.filter(isEnhBotPreferred))

  // Priority to highest res*, then highest a-r, then Fair.
  def enhBotTarget(candidates: List[String]): String = {
    val priorities = List(
      JihadistBot.HighestPrintedResourcePriority,
      JihadistBot.HighestAwakeningMinusReactionPriority,
      JihadistBot.FairMuslimFilter,
    )
    JihadistBot.topPriority(game.getCountries(candidates), priorities)
      .map(_.name)
      .get
  }

  // Returns true if the printed conditions of the event are satisfied
  override
  def eventConditionsMet(role: Role) = getCandidates.nonEmpty

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = if (game.botEnhancements)
    getEnhBotPreferred.nonEmpty
  else
    true

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    val target = if (isHuman(role))
      askCountry(tr"Place which country into Civil War: ", getCandidates)
    else
      getEnhBotPreferred match {
        // When triggered during US turn preferred candidates may be empty
        case Nil => JihadistBot.fewestCellsPriority(getCandidates).get
        case preferred => enhBotTarget(preferred)
      }

    addEventTarget(target)
    flipAllSleepersCells(target)
    startCivilWar(target)
  }
}
