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
// Search through the REMOVED cards and Select, reveal and draw 1 of
// Ayman al-Zawabiri, Abu Bakr al-Baghdadi, Abu Sayyaf (ISIL),
// Jihadi John, or Osama bin Ladin into hand.
// -1 Prestige.
// REMOVE
// ------------------------------------------------------------------
object Card_197 extends Card(197, "Unconfirmed", Jihadist, 3, Remove, NoLapsing, NoAutoTrigger) {
  val AbuBakralBaghdadi = 215
  val AbuSayyafISIL = 216
  val AymanalZawahiri = 219
  val JihadiJohn = 225
  val OsamaBinLadin = 237

  // This list order is significant as it is the priority order
  // used by the enhanced Bot:
  // Enhanced draws using this priority: Abu Bakr al-Baghdadi-->Osama Bin Ladin-->Jihadi John-->Ayman al-Zawahiri-->Abu Sayyaf (ISIL)
  // In  campaign game there may be other "personality" cards from other decks.  In that case we will select
  // the card closest to the top of the discard pile.
  val UnconfirmedCandidates = List(
    AbuBakralBaghdadi,
    OsamaBinLadin,
    JihadiJohn,
    AymanalZawahiri,
    AbuSayyafISIL,
  )



  // This returns the cards such that the most recently removed are at the
  // front of the list.
  def getRemovedCandidates = game.cardsRemoved.filter(PersonalityCards.contains)

  // This should not be called if getRemovedCandidates returns an empty list!
  // Returns the first entry in the PersonalityCards list that 
  def enhBotCardPick(candidates: List[Int]) = UnconfirmedCandidates
    .find(candidates.contains)
    .getOrElse(getRemovedCandidates.head)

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
  def botWillPlayEvent(role: Role): Boolean = getRemovedCandidates.nonEmpty || game.prestige > 1

  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    // See Event Instructions table
    if (getRemovedCandidates.isEmpty && game.prestige == 1) {
      log(tr"\nNone of the listed cards is in the removed cards pile and US prestige is 1.", Color.Event)
      log(tr"The event has no effect.", Color.Event)
    }
    else {
      if (getRemovedCandidates.nonEmpty) {
        log(tr"\nThe $role player draws one of the listed cards from the removed pile:", Color.Event)
        if (isHuman(role)) {
          askCardDrawnFromRemovedPile(role, only = getRemovedCandidates.toSet)
            .map(deck(_).numAndName)
            .foreach { cardDisplay =>
              log(tr"\nAdd $cardDisplay to your hand.", Color.Event)
            }
        }
        else {
          val cardNum = if (game.botEnhancements)
            enhBotCardPick(getRemovedCandidates)
          else
            getRemovedCandidates.head // Standard Bot takes the card closest to the top of the removed pile.
          processCardDrawn(role, cardNum, FromRemoved)       
          log(tr"\nTake [${cardNumAndName(cardNum)}] from the removed pile and", Color.Event)
          if (role == Jihadist && game.botEnhancements)
            log(tr"shuffle it into the $role hand.", Color.Event)
          else
            log(tr"place it on top of the $role hand.", Color.Event)
        }
      }
      else
        log(tr"\nNone of the listed cards is in the removed cards pile.", Color.Event)

      decreasePrestige(1)
    }
  }
}
