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
// If CTR marker in Russia, remove it.
// If not, set Caucasus to opposite Posture of US or test and shift
// Central Asia 1 box toward Adversary.
// ------------------------------------------------------------------
object Card_062 extends Card(62, "Ex-KGB", Jihadist, 2, NoRemove, NoLapsing, NoAutoTrigger) {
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

  def willHaveEffect =
    countryEventInPlay(Russia, CTR) ||
    game.getNonMuslim(Caucasus).isUntested ||
    game.getNonMuslim(Caucasus).posture == game.usPosture ||
    (!game.getMuslim(CentralAsia).truce && !game.getMuslim(CentralAsia).isAdversary)

  // Shift Central Asia if [Fair ally], then Set Caucasus to Soft if [US hard and Caucasus not soft], else unplayable
  def enhBotWillWillPlay = {
    val cAsia = game.getMuslim(CentralAsia)
    val caucasus = game.getNonMuslim(Caucasus)
    !countryEventInPlay(Russia, CTR) && (
      (!cAsia.truce && cAsia.isFair && cAsia.isAlly) || (!caucasus.isSoft && game.usPosture == Hard)
    )
  }

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = if (game.botEnhancements)
    enhBotWillWillPlay
  else
    willHaveEffect
  
  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    if (willHaveEffect) {
      val cAsia = game.getMuslim(CentralAsia)
      val caucasus = game.getNonMuslim(Caucasus)
      val canShift = !cAsia.truce && !cAsia.isAdversary
      val canPosture = caucasus.isUntested || caucasus.posture == game.usPosture
      val botWillShift = if (game.botEnhancements)
        (!cAsia.truce && cAsia.isFair && cAsia.isAlly) || (canShift && !canPosture)
      else
        canShift

      val target = if (countryEventInPlay(Russia, CTR))
        Russia
      else if (isHuman(role)) {
        val choices = List(
          choice(canShift,   CentralAsia, tr"Shift Central Asia 1 box toward Adversary"),
          choice(canPosture, Caucasus,    tr"Set Caucasus to opposite posture of the US")
        ).flatten
        askMenu(tr"Choose one:", choices).head
      }
      else if (botWillShift)
        CentralAsia
      else
        Caucasus
      
      addEventTarget(target)
      target match {
        case Russia => 
          removeEventMarkersFromCountry(Russia, CTR)
        case Caucasus => 
          setCountryPosture(Caucasus, oppositePosture(game.usPosture))
        case _  => 
          testCountry(CentralAsia)
          shiftAlignmentRight(CentralAsia)
      }
    }
    else
      log(tr"\nThe event has no effect", Color.Event)
  }
}
