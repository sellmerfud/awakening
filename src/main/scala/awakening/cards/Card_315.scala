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
// Test Turkey. Test Saudi Arabia.
// Then, either Shift Saudi Arabia Alignment 1 box toward Adversary OR
// -2 Prestige
// REMOVE
// ------------------------------------------------------------------
object Card_315 extends Card(315, "Khashoggi Crisis", Jihadist, 3, Remove, NoLapsing, NoAutoTrigger) {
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
  def botWillPlayEvent(role: Role): Boolean = {
    val saudi = game.getMuslim(SaudiArabia)

    // If Saudi Arabia [ally] or [adversary] AND prestige >2, drop prestige.
    // If Saudi Arabia [neutral], shift alignment.
    // Else unplayable.
    if (game.botEnhancements)
      ((saudi.isAlly || saudi.isAdversary) && game.prestige > 2) ||
      (saudi.isUntested || (saudi.isNeutral && !saudi.truce))    
    else
      game.prestige > 3 || (!saudi.truce && !saudi.isAdversary)
  }

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    if (!game.getCountry(Turkey).truce) {
      addEventTarget(Turkey)
      testCountry(Turkey) // Event specifically says to test
    }

    val saudiTruce = game.getCountry(SaudiArabia).truce
    if (!saudiTruce) {
      addEventTarget(SaudiArabia)
      testCountry(SaudiArabia) // Event specifically says to test
    }

    val saudi = game.getMuslim(SaudiArabia)

    if (isHuman(role)) {
      sealed trait Choice
      case object Shift extends Choice
      case object Prestige extends Choice
      val choices = List(
        choice(!saudiTruce, Shift, tr"Shift alignment of Saudi Arabia toward Adversary"),
        choice(true, Prestige, tr"Decrease prestige by 2"),
      ).flatten
      askMenu(tr"Choose one:", choices).head match {
        case Shift    => shiftAlignmentRight(SaudiArabia)
        case Prestige => decreasePrestige(2)
      }
    }
    else if (saudiTruce)
      decreasePrestige(2)
    else if (game.botEnhancements) {
      if (game.prestige > 2 && (saudi.isAlly || saudi.isAdversary))
        decreasePrestige(2)
      else
        shiftAlignmentRight(SaudiArabia)
    }
    else if (game.prestige > 3)
      decreasePrestige(2)
    else
      shiftAlignmentRight(SaudiArabia)
  }
}
