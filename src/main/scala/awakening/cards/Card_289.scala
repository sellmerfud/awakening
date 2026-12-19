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
// Play if Iran Adversary or a Special Case country
// Reduce by 1 the Resource value of all Oil Exporter nations within
// the Persian Gulf (Saudi Arabia, Gulf States, Iraq and Iran) and
// increase by 1 the Resource value of all Oil Exporter countries
// outside the Persian Gulf (all the rest).
// ------------------------------------------------------------------
object Card_289 extends Card(289, "Strait of Hormuz", Jihadist, 1, NoRemove, Lapsing, NoAutoTrigger) {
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
  def eventConditionsMet(role: Role) = isIranSpecialCase || game.getMuslim(Iran).isAdversary

  def wouldCauseJihadistWin = {    
    val irGulfExporters = game.muslims.count(m => m.isIslamistRule && m.oilExporter && isPersionGulflExporter(m.name))
    val irOtherExporters = game.muslims.count(m => m.isIslamistRule && m.oilExporter && isNonPersionGulflExporter(m.name))
    game.islamistResources - irGulfExporters + irOtherExporters >= 6 && (game.islamistAdjacency || isBot(Jihadist))

  }

  def wouldCauseUSWin = {
    val goodGulfExporters = game.muslims.count(m => m.isGood && m.oilExporter && isPersionGulflExporter(m.name))
    val goodOtherExporters = game.muslims.count(m => m.isGood && m.oilExporter && isNonPersionGulflExporter(m.name))
    game.goodResources - goodGulfExporters + goodOtherExporters >= 12
  }

  override
  def eventWouldResultInVictoryFor(role: Role): Boolean = role match {
    case Jihadist => wouldCauseJihadistWin
    case US => wouldCauseUSWin

  }

  // Returns true if the Bot associated with the given role will execute the event
  // on its turn.  This implements the special Bot instructions for the event.
  // When the event is triggered as part of the Human players turn, this is NOT used.
  override
  def botWillPlayEvent(role: Role): Boolean = {
    val irDown = persianGulfExporters.count(_.isIslamistRule)
    val goodDown = persianGulfExporters.count(_.isGood)
    val irUp = nonPersianGulfExporters.count(_.isIslamistRule)
    val goodUp = nonPersianGulfExporters.count(_.isGood)

    if (game.botEnhancements)  // Playable if triggering the event would result in an instant game win.
      wouldCauseJihadistWin
    else
      // Bot only plays if it would increase IR resources and not increase Good resources
      (irUp - irDown) > 0 && (goodUp - goodDown) <= 0
  }


  // Carry out the event for the given role.
  // forTrigger will be true if the event was triggered during the human player's turn
  // and it associated with the Bot player.
  override
  def executeEvent(role: Role): Unit = {
    val gulf = countryNames(persianGulfExporters)
    log(tr"\nResource value of ${andList(gulf)}", Color.Event)
    log(tr"is decreased by 1 until the end of turn.", Color.Event)
    log(tr"\nResource value of all other oil exporters", Color.Event)
    log(tr"is increased by 1 until the end of turn.", Color.Event)
  }
}
