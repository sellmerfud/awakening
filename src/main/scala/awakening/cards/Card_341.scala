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
// Allows play of Turkish Coup.
// If US play: Place an Awakening marker in Turkey.
// If Jihadist: Place up to 2 Cells in Turkey.
// ------------------------------------------------------------------
object Card_341 extends Card(341, "Gulen Movement", Unassociated, 2, NoRemove, NoLapsing, NoAutoTrigger) {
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
  def botWillPlayEvent(role: Role): Boolean = role match {
    case US =>
      !underTruce(Turkey) &&
      globalEventNotInPlay(GulenMovement) &&
      lapsingEventNotInPlay(ArabWinter) &&
      game.getMuslim(Turkey).canTakeAwakeningOrReactionMarker
    case Jihadist if game.botEnhancements =>
      // Play if Turkey Good or Poor and 2+ cells available.      
      !underTruce(Turkey) &&
      game.cellsAvailable > 1 &&
      (game.getMuslim(Turkey).isGood || game.getMuslim(Turkey).isPoor)
    case Jihadist =>
      !underTruce(Turkey) &&
      globalEventNotInPlay(GulenMovement) &&
      game.cellsAvailable > 0
  }

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    addGlobalEventMarker(GulenMovement)
    if (underTruce(Turkey))
      log(tr"\nCannot modify $Turkey because it is under TRUCE.", Color.Event)
    else {
      addEventTarget(Turkey)
  
      if (role == US)
        addAwakeningMarker(Turkey)
      else if (game.cellsAvailable > 0) {
        // Jihadist
        val maxNum = 2 min game.cellsAvailable
        val num = if (isHuman(role))
          askInt(tr"Place how many cells", 0, maxNum, Some(maxNum))
        else
          maxNum
        addSleeperCellsToCountry(Turkey, num)
      }
      else
        log(tr"\nThere are no available cells to place in Turkey.", Color.Event)
    }
  }
}
