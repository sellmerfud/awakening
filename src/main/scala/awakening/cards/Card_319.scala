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

// Card Text:
// ------------------------------------------------------------------
// Play if the following countries are Tested and not Ally and not
// in Civil War: Iran, Syria, Lebanon, and either Iraq or Turkey.
// +3 Funding. Make Iran a 3 Resource Country
// (remove marker if corridor as defined above is disrupted).
// MARK & REMOVE
// ------------------------------------------------------------------
object Card_319 extends Card(319, "Tehran-Beirut Land Corridor", Jihadist, 3, Remove, NoLapsing, NoAutoTrigger) {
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
  def eventConditionsMet(role: Role) = tehranBeirutLandCorridorSatisfied


  override
  def eventWouldResultInVictoryFor(role: Role): Boolean = if (!underTruce(Iran) && isMuslim(Iran)) {
    val iran = game.getMuslim(Iran)
    role match {
      case Jihadist if iran.isIslamistRule =>
      game.islamistResources + 1 >= 6 && (game.islamistAdjacency || isBot(Jihadist))

      case US if iran.isGood =>
        game.goodResources + 1 >= 12

      case _ =>
        false
    }
  }
  else
    false

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = {
    val iran = game.getCountry(Iran)
    val iranPoorMuslimOrIR = if (iran.isMuslim) {
      val muslim = game.getMuslim(Iran)
      muslim.isPoor || muslim.isIslamistRule
    }
    else
      false

    // Plyable if either Iran Special case and Funding <7, or Iran Poor Muslim or IR.
    if (game.botEnhancements)
      eventWouldResultInVictoryFor(Jihadist) ||
      (!iran.truce && ((isIranSpecialCase && game.funding < 7) || iranPoorMuslimOrIR) && !eventWouldResultInVictoryFor(US))
    else
      (!iran.truce || game.funding < MaxFunding && !eventWouldResultInVictoryFor(US))
  }

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    increaseFunding(3)
    if (game.getCountry(Iran).truce)
      log(tr"\nCannot modify Iran because it is under TRUCE.", Color.Event)
    else {
      addEventTarget(Iran)
      addEventMarkersToCountry(Iran, TehranBeirutLandCorridor)
      log(tr"\nIran is now a 3 Resource country and will remain so as long as", Color.Event)
      log(tr"none of Iran, Syria nor Lebanon become Ally or Civil War", Color.Event)
      log(tr"and at least one of Iraq and Turkey are not Ally or Civil War", Color.Event)
    }
  }
}
