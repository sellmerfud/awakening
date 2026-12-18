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
// Play if Syria already Tested.
// Place Syria into Civil War.
// Place either 2 Militia or 2 Cells there, and then 1 of the other type.
// Place 1 Aid marker in Turkey,
// REMOVE
// ------------------------------------------------------------------
object Card_234 extends Card(234, "Free Syrian Army", Unassociated, 3, Remove, NoLapsing, NoAutoTrigger) {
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
  def eventConditionsMet(role: Role) = game.getCountry(Syria).isTested

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = {
    val syria = game getMuslim Syria

    role match {
      case US =>
        !syria.truce &&
        !syria.isGood &&
        syria.awakening <= syria.reaction &&
        !(game.militiaAvailable == 0 && game.cellsAvailable > 0)
      case Jihadist if game.botEnhancements =>
        !syria.truce && (
          syria.isGood ||
          (syria.isPoor && !syria.autoRecruit && syria.awakening - syria.reaction > 1) ||
          (syria.isFair && !syria.autoRecruit && syria.awakening - syria.reaction > 0)
        )
      case Jihadist =>
        !syria.truce &&
        !syria.isIslamistRule &&
        syria.reaction <= syria.awakening &&
        !(game.cellsAvailable == 0 && game.militiaAvailable > 0)
    }
  }

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    sealed trait Choice
    case object Cells extends Choice
    case object Militia extends Choice
    val choices = List(
      Militia -> tr"Place 2 militia and 1 cell in Syria",
      Cells   -> tr"Place 2 cells and 1 militia in Syria",
    )
    val orderedChoices = if (role == US) choices else choices.reverse

    if (underTruce(Syria))
      log(tr"\nbCannot modify $Syria because it is under TRUCE.", Color.Event)
    else {
      addEventTarget(Syria)
      startCivilWar(Syria)
  
      val (cells, militia) = role match {
        case _ if isHuman(role) =>
          if (askMenu(tr"Choose one:", choices).head == Cells)
            (2, 1)
          else
            (1, 2)
  
        case US => (1, 2)
        case Jihadist => (2, 1)
      }
  
      addSleeperCellsToCountry(Syria, cells min game.cellsAvailable)
      addMilitiaToCountry(Syria, militia min game.militiaAvailable)
    }
    
    if (underTruce(Turkey))
      log(tr"\nbCannot modify $Turkey because it is under TRUCE.", Color.Event)
    else {
      addEventTarget(Turkey)
      addAidMarker(Turkey)
    }
  }
}
