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
// Place Besieged Regime in Afghanistan and a cell each there and in Pakistan.
// -1 Prestige or -3 Prestige if either at Islamist Rule.
// ------------------------------------------------------------------
object Card_093 extends Card(93, "Taliban", Jihadist, 3, NoRemove, NoLapsing, NoAutoTrigger) {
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

  def prestigeBump = if (game.getMuslim(Afghanistan).isIslamistRule || game.getMuslim(Pakistan).isIslamistRule)
    3
  else
    1

  def eventEffective =
    game.cellsAvailable > 0 ||
    game.prestige > 1       ||
    !game.getMuslim(Afghanistan).besiegedRegime

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  //
  override
  def botWillPlayEvent(role: Role): Boolean = if (game.botEnhancements) {
    // Playable if [any IR on board] or [Prestige bonus would change (i.e. very high--> high, high-->medium, or medium-->low)]
    val newPrestige = (game.prestige - prestigeBump) max 0

    prestigeBump == 3 || // IR on the board
    getPrestigeLevel(game.prestige) != getPrestigeLevel(newPrestige)
  }
  else
    eventEffective

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    if (!eventEffective)
      log(tr"\nThe event has no effect.", Color.Event)
    else {
      val afghanistan = game.getMuslim(Afghanistan)
      val pakistan    = game.getMuslim(Pakistan)

      if (!afghanistan.truce) {
        addEventTarget(Afghanistan)
        if (!afghanistan.besiegedRegime)
          addBesiegedRegimeMarker(Afghanistan)
      }

      if (!pakistan.truce)
        addEventTarget(Pakistan)

      val cellTargets = List(Afghanistan, Pakistan)
        .filter(name => !game.getCountry(name).truce)

      if (game.cellsAvailable == 0)
        log(tr"\nNo cells available for placement", Color.Event)
      else if (game.cellsAvailable >= cellTargets.size) {
        for (target <- cellTargets)
        addSleeperCellsToCountry(target, 1)
      }
      else if (isHuman(role)) {
        displayLine(tr"There is only 1 cell available for placement", Color.Event)
        val name = askCountry(tr"Place a cell in which country: ", Afghanistan::Pakistan::Nil)
        addSleeperCellsToCountry(name, 1)
      }
      else {
        val name = JihadistBot.cellPlacementPriority(false)(Afghanistan::Pakistan::Nil).get
        addSleeperCellsToCountry(name, 1)
      }

      decreasePrestige(prestigeBump)
    }
  }
}
