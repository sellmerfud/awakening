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
import awakening.{ USBot, JihadistBot }

// Card Text:
// ------------------------------------------------------------------
// Select posture for either India or Thailand.
// OR
// Place a Cell in either country.
// ------------------------------------------------------------------
object Card_335 extends Card(335, "Rohingya Genocide", Unassociated, 1, NoRemove, NoLapsing, NoAutoTrigger) {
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

  val Countries = List(India, Thailand)

  def getBotPostureCandidates(role: Role) = {
    val badPosture = role match {
      case US => oppositePosture(game.usPosture)
      case Jihadist => game.usPosture
    }
    Countries.filter { name =>
      val n = game.getNonMuslim(name)
      n.isUntested || n.posture == badPosture
    }
  }

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = role match {
    case US =>
      getBotPostureCandidates(US).nonEmpty

    case Jihadist if game.botEnhancements => 
      // Playable if US hard AND
      // at least one of India's/Thailand's posture is hard or unmarked AND
      // GWOT marker would move. 
      game.usPosture == Hard &&
      Countries.exists(name => game.getNonMuslim(name).posture != Soft) &&
      postureChangeWouldMoveGwot

    case Jihadist =>
      game.cellsAvailable > 0 || getBotPostureCandidates(Jihadist).nonEmpty
  }

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    sealed trait Choice
    case object Posture extends Choice
    case object Cell extends Choice
    val choices = List(
      choice(true,                    Posture, tr"Set posture of India or Thailand"),
      choice(game.cellsAvailable > 0, Cell,    tr"Place a Cell in India or Thailand")
    ).flatten

    val (action, target, posture) = role match {
      case _ if isHuman(role) =>
        val action = askMenu(tr"Choose one:", choices).head
        val name = askCountry(tr"Which country: ", Countries)
        val posture = if (action == Posture)
          askPosture(name)
        else
          ""
        (action, name, posture)

      case US =>
        (Posture, USBot.posturePriority(getBotPostureCandidates(US)).get, game.usPosture)

      case Jihadist if game.botEnhancements => 
        // Always select posture, never place cell. Priority to biggest shift of GWOT marker, then Thailand.
        val thailand = game.getNonMuslim(Thailand)
        val india = game.getNonMuslim(India)
        val target = if (thailand.isHard)
          Thailand
        else if (india.isHard)
          India
        else if (thailand.isUntested)
          Thailand
        else
          India
        (Posture, target, Soft)

      case Jihadist if game.cellsAvailable > 0 =>
        (Cell, JihadistBot.cellPlacementPriority(false)(Countries).get, "")

      case Jihadist =>
        (Posture, JihadistBot.posturePriority(getBotPostureCandidates(Jihadist)).get, oppositePosture(game.usPosture))
    }

    addEventTarget(target)
    if (action == Posture)
      setCountryPosture(target, posture)
    else
      addSleeperCellsToCountry(target, 1)
  }
}
