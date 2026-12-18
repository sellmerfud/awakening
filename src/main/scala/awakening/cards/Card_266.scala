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
// Play if US Troops are not in a Regime Change or Civil War country.
// Search through the Discard pile and return to your hand either
// Trump Tweets or any other card that has a prerequisite that Trump
// Tweets is ON.
// ------------------------------------------------------------------
object Card_266 extends Card(266, "Presidential Reality Show", US, 2, NoRemove, NoLapsing, NoAutoTrigger) {
  val TargetCards = List(251, 252, 253, 254, 272, 297, 305, 326, 336, 337, 348, 355, 360)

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
  def eventConditionsMet(role: Role) =
    !(game.hasMuslim(m => m.totalTroops > 0 && (m.civilWar || m.inRegimeChange))) &&
    candidateCards().nonEmpty


  def candidateCards() = {
    game.cardsDiscarded.filter(TargetCards.contains)
  }
  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = true

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    log(tr"\nThe $role player from the discard pile either Trump Tweets or", Color.Event)
    log(tr"any card with a prerequisite that Trump Tweets is ON.", Color.Event)
    if (isHuman(role))
      askCardDrawnFromDiscardPile(role, only = candidateCards().toSet)
        .map(deck(_).numAndName)
        .foreach { cardDisplay =>
          log(tr"\nAdd $cardDisplay to your hand.", Color.Event)
        }
    else {
      // If Trump Tweet is of the Bot will take the Trump Tweets card closest
      // to the bottom of the pile if possible,  otherise it will take any
      // candidate card closeest to the bottom.
      val AllCandidates = candidateCards().toSet
      val TrumpTweetsCandidates = Set(251, 252, 253).intersect(AllCandidates)
      val cardNum = if (!trumpTweetsON && TrumpTweetsCandidates.nonEmpty)
        game.cardsDiscarded.reverse.find(TrumpTweetsCandidates.contains).get
      else
        game.cardsDiscarded.reverse.find(AllCandidates.contains).get
      processCardDrawn(role, cardNum, FromDiscard)
      log(tr"\nTake ${cardNumAndName(cardNum)} from the discard pile and", Color.Event)
      log(tr"place it ob top of the $US Bot's hand.", Color.Event)
    }
  }
}
