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
// Play if a 1 Resource value country has 2 or more Cells.
// Place a Civil War and Besieged Regime marker there.
// ------------------------------------------------------------------
object Card_165 extends Card(165, "Coup", Jihadist, 1, NoRemove, NoLapsing, NoAutoTrigger) {
  // Used by the US Bot to determine if the executing the event would alert a plot
  // in the given country
  override
  def eventAlertsPlot(countryName: String, plot: Plot): Boolean = false

  // Used by the US Bot to determine if the executing the event would remove
  // the last cell on the map resulting in victory.
  override
  def eventRemovesLastCell(): Boolean = false

  def isCandidate = (m: MuslimCountry) =>
    !m.truce &&
    m.resourceValue == 1 &&
    m.totalCells >= 2

  def isBotCandidate = (m: MuslimCountry) =>
    isCandidate(m) &&
    !(m.civilWar && m.besiegedRegime) &&
    !m.isIslamistRule &&
    !(game.botEnhancements && m.inRegimeChange) // Enhanced Bot does not play in regime change country

  // Playable in non-RC, non-IR countries with r-a<1
  def isEnhBotCandidate = (m: MuslimCountry) =>
    isCandidate(m) &&
    !(m.civilWar && m.besiegedRegime) &&
    !m.inRegimeChange &&
    !m.isIslamistRule &&
    (m.reaction - m.awakening < 1)

  def getCandidates = countryNames(game.muslims.filter(isCandidate))

  def getBotCandidates = countryNames(game.muslims.filter(isBotCandidate))

  def getEnhBotCandidates = countryNames(game.muslims.filter(isEnhBotCandidate))

  // Returns true if the printed conditions of the event are satisfied
  override
  def eventConditionsMet(role: Role) = getCandidates.nonEmpty

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = if (game.botEnhancements)
    getEnhBotCandidates.nonEmpty
  else
    getBotCandidates.nonEmpty

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    // The Bots preferred candidate may be empty if the event
    // was triggere during the US player's turn.
    val target = if (isHuman(role))
      askCountry(tr"Select country: ", getCandidates)
    else if (game.botEnhancements && getEnhBotCandidates.nonEmpty)
      JihadistBot.goodThenFairThenPoorPriority(getEnhBotCandidates).get
    else if (getBotCandidates.nonEmpty)
      JihadistBot.goodThenFairThenPoorPriority(getBotCandidates).get
    else
      JihadistBot.goodThenFairThenPoorPriority(getCandidates).get

    addEventTarget(target)
    val m = game.getMuslim(target)
    if (m.civilWar && m.besiegedRegime)
      log(tr"\n$target already a besieged regime in Civil War.  The event has no effect.", Color.Event)
    else {
      if (!m.civilWar)
        startCivilWar(target)
      addBesiegedRegimeMarker(target)
    }
  }
}
