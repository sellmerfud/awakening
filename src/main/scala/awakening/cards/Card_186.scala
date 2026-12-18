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
// In Nigeria: Place a level 2 or 3 Plot, or place up to 3 Cells.
// Each time this event is played, the Jihadist player may return this
// card to hand by discarding a non-US Associated 3 Ops card.
// ------------------------------------------------------------------
object Card_186 extends Card(186, "Boko Haram", Jihadist, 3, NoRemove, NoLapsing, NoAutoTrigger) {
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
  def eventConditionsMet(role: Role) = !game.getCountry(Nigeria).truce

  def havePlots = game.availablePlots.exists(p => p == Plot2 || p == Plot3)
  def havePlot3 = game.availablePlots.exists(_ == Plot3)
  def haveCells = game.cellsAvailable > 0

  def enhBotWillPlaceCells = if (game.getCountry(Nigeria).isMuslim) {
    val nigeria = game.getMuslim(Nigeria)
    game.cellsAvailable >= 3 && (JihadistBot.willDeclareCaliphate(Nigeria) || !nigeria.isIslamistRule)
  }
  else
    false

  def enhBotWillPLot = havePlots && game.funding < 8

  override
  def eventWouldResultInVictoryFor(role: Role): Boolean = role match {
    case Jihadist =>
      !game.caliphateDeclared &&
      enhBotWillPlaceCells &&
      game.islamistResources == 5 &&
      (game.islamistAdjacency || isBot(Jihadist))

    case _ => false
  }

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.

  override
  def botWillPlayEvent(role: Role): Boolean = if (game.botEnhancements)
    enhBotWillPlaceCells || enhBotWillPLot
  else
     havePlots || haveCells

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    sealed trait Choice
    case object PlacePlot extends Choice
    case object PlaceCells extends Choice

    addEventTarget(Nigeria)
    if (havePlots || haveCells) {
      if (isHuman(role)) {
        val choices = List(
          choice(havePlots, PlacePlot,  tr"Place a level 2 or level 3 Plot in Nigeria"),
          choice(haveCells, PlaceCells, tr"Place up to 3 cells in Nigeria")
        ).flatten

        askMenu(tr"Choose one:", choices).head match {
          case PlacePlot =>
            val options = List(Plot2, Plot3).filter(game.availablePlots.contains)
            val plot = if (options.size == 1)
              options.head
            else
              askSimpleMenu(tr"Place which plot:", options)

            addAvailablePlotToCountry(Nigeria, plot)

          case PlaceCells =>
            val maxCells = 3 min game.cellsAvailable
            val num = askInt(tr"\nPlace how many cells", 1, maxCells, Some(maxCells))
            addSleeperCellsToCountry(Nigeria, num)

            if (jihadistChoosesToDeclareCaliphate(Nigeria, num))
              declareCaliphate(Nigeria)
        }
      }
      else {
        // Bot
        // Enhanced Bot:
        // If Nigeria is muslim and we can establish a Caliphate, then place cells.
        // else If Nigeria non-Muslim and Funding <8, place plot.
        // else if If Nigeria Muslim and non-IR and 3+ cells on  track, place cells.
        // Else unplayable.
        val action = if (game.botEnhancements && enhBotWillPlaceCells)
          PlaceCells
        else if (game.botEnhancements && enhBotWillPLot)
          PlacePlot
        else if (game.getCountry(Nigeria).isNonMuslim) {
          if (havePlots)
            PlacePlot
          else
            PlaceCells
        }
        else { // Muslim
          if (haveCells)
            PlaceCells
          else
            PlacePlot
        }

        action match {
          case PlacePlot =>
            val plot = if (havePlot3) Plot3 else Plot2
            addAvailablePlotToCountry(Nigeria, plot)

          case PlaceCells =>
            val num = 3 min game.cellsAvailable
            addSleeperCellsToCountry(Nigeria, num)
            if (jihadistChoosesToDeclareCaliphate(Nigeria, num))
              declareCaliphate(Nigeria)
        }
      }
    }
    else
      log(tr"No available $Plot2, $Plot3, or cells.  The event has no effect. ", Color.Event)

    if (isHuman(role)) {
      if (hasCardInHand(role)) {
        log(tr"\nJihadist player may return Boko Haram to hand by discarding", Color.Event)
        log(tr"a non-US associated 3 Ops card", Color.Event)
          if (askYorN(tr"\nDo you wish to discard a non-US associated 3 Ops card? (y/n) ")) {
          if (askCardsDrawnFull(
            role, 1, List(FromDiscard), lessOk = true, opsRequired = Set(3), assocRequired = Set(Jihadist, Unassociated)).nonEmpty)
              setIgnoreDiscardAtEndOfTurn(true)
        }
      }
      else
        log(tr"\nThe Jihadist player does not have a card to discard")
    }
    else
      log(tr"\nThe Jihadist Bot does not return the Boko Haram card to hand.", Color.Event)
  }
}
